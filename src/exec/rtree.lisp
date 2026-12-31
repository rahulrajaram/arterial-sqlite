(in-package #:asql.exec)

;;;; ===========================================================================
;;;; R-Tree virtual tables (P1-RTREE: rtree and rtree_i32)
;;;; ===========================================================================
;;;
;;; Reuses the catalog's virtual-table registry (DB-FTS-TABLES) and table row
;;; storage so SELECT, WHERE, ORDER BY, COUNT, DROP TABLE, and file persistence
;;; across close/reopen work automatically.  Validates SQLite 3.53.1 R-Tree
;;; schema rules (odd column count 3..11: id + 1..5 coordinate pairs) and
;;; min <= max coordinate constraints on INSERT and UPDATE.

(defun rtree-module-p (module)
  (and (stringp module)
       (or (string-equal module "rtree")
           (string-equal module "rtree_i32"))))

(defun rtree-register-table (db name module columns)
  (let ((ft (make-fts-table :name name
                            :module (string-downcase module)
                            :columns (coerce (mapcar #'string-downcase columns) 'vector))))
    (setf (gethash name (db-fts-tables db)) ft)
    ft))

(defun exec-create-rtree-table (db name module cols ine)
  "Execute CREATE VIRTUAL TABLE [IF NOT EXISTS] name USING rtree|rtree_i32(id, minX, maxX, ...)."
  (when (position #\. name)
    (error 'sql-unsupported-error
           :message "schema-qualified virtual table names are not supported"))
  (let ((existing (or (find-table db name)
                      (gethash name (db-temp-tables db))
                      (gethash name (db-main-views db))
                      (gethash name (db-temp-views db)))))
    (when existing
      (if ine
          (return-from exec-create-rtree-table
            (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name)))))
  (let ((ncols (length cols)))
    (when (or (< ncols 3) (> ncols 11) (evenp ncols))
      (error 'sql-runtime-error :code "42601"
             :message (format nil "Wrong number of columns for an rtree table: ~D (expected odd 3..11)"
                              ncols)))
    (let ((seen (make-hash-table :test 'equal))
          (infos nil)
          (names nil)
          (key (db-catalog-key db name))
          (coord-type (if (string-equal module "rtree_i32") "INTEGER" "REAL"))
          (idx 0))
      (dolist (c cols)
        (let ((cn (string-downcase c)))
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          (push cn names)
          (if (= idx 0)
              (push (make-colinfo :name cn :type "INTEGER" :not-null t :primary-key t
                                  :unique nil :default nil :type-given t
                                  :not-null-declared nil :pk-ordinal 1)
                    infos)
              (push (make-colinfo :name cn :type coord-type :not-null nil :primary-key nil
                                  :unique nil :default nil :type-given t
                                  :not-null-declared nil)
                    infos))
          (incf idx)))
      (setq infos (nreverse infos)
            names (nreverse names))
      (setf (gethash key (asql-db-tables db))
            (make-asql-table :name key
                             :columns (coerce infos 'vector)
                             :rows nil))
      (rtree-register-table db key module names)
      (db-mark-schema-dirty db)
      (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))))

(defun rtree-coerce-coord (val i32p)
  (cond
    ((sql-null-p val) (if i32p 0 0.0d0))
    ((integerp val)
     (if i32p
         (progn
           (when (or (< val -2147483648) (> val 2147483647))
             (error 'sql-runtime-error :code "22003"
                    :message (format nil "rtree_i32 coordinate ~D out of 32-bit range" val)))
           val)
         (float val 1.0d0)))
    ((floatp val)
     (if i32p
         (let ((iv (truncate val)))
           (when (or (< iv -2147483648) (> iv 2147483647))
             (error 'sql-runtime-error :code "22003"
                    :message (format nil "rtree_i32 coordinate ~D out of 32-bit range" iv)))
           iv)
         (float val 1.0d0)))
    ((stringp val)
     (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) val))
            (len (length trimmed))
            (chars-ok (and (> len 0)
                           (every (lambda (ch)
                                    (or (digit-char-p ch)
                                        (find ch "+-.eE")))
                                  trimmed))))
       (unless chars-ok
         (error 'sql-runtime-error :code "22P02"
                :message (format nil "invalid rtree coordinate: ~S" val)))
       (multiple-value-bind (parsed end)
           (handler-case
               (let ((*read-eval* nil)
                     (*read-default-float-format* 'double-float))
                 (read-from-string trimmed nil nil))
             (error () (values nil 0)))
         (if (and (realp parsed) (= end len))
             (rtree-coerce-coord parsed i32p)
             (error 'sql-runtime-error :code "22P02"
                    :message (format nil "invalid rtree coordinate: ~S" val))))))
    (t (error 'sql-runtime-error :code "22P02"
              :message (format nil "invalid rtree coordinate: ~S" val)))))

(defun exec-with-rtree-check (db name fn)
  "Run DML mutator FN; if NAME is an R-Tree table, validate min<=max and restore
prior rows on any error so invalid rows are never left behind."
  (let* ((key (and name (db-catalog-key db name)))
         (ht (db-fts-tables db))
         (ft (and key ht (gethash key ht))))
    (if (not (and ft (rtree-module-p (fts-table-module ft))))
        (funcall fn)
        (let* ((tbl (find-table db key))
               (snap (and tbl (mapcar #'vec-copy (asql-table-rows tbl)))))
          (handler-case
              (let ((res (funcall fn)))
                (rtree-validate-table db key ft)
                res)
            (error (e)
              (when tbl
                (setf (asql-table-rows tbl) snap)
                (clear-table-row-caches tbl))
              (error e)))))))

(defun rtree-validate-table (db key ft)
  "Validate and normalize coordinate pairs (min <= max) for every row of R-Tree table KEY."
  (let* ((tbl (find-table db key))
         (rows (and tbl (asql-table-rows tbl)))
         (i32p (string-equal (fts-table-module ft) "rtree_i32"))
         (ncols (length (fts-table-columns ft))))
    (dolist (row rows)
      (let ((i 1))
        (do () ((>= (1+ i) ncols))
          (let ((lo (rtree-coerce-coord (aref row i) i32p))
                (hi (rtree-coerce-coord (aref row (1+ i)) i32p)))
            (when (> lo hi)
              (error 'sql-runtime-error :code "23514"
                     :message (format nil "rtree constraint failed: ~A > ~A" lo hi)))
            (setf (aref row i) lo
                  (aref row (1+ i)) hi))
          (incf i 2)))))
  t)

;;;; ===========================================================================
;;;; R-Tree auxiliary scalar functions (rtreedepth, rtreenode, rtreecheck)
;;;; ===========================================================================
;;;
;;; Exported entry point: (rtree-scalar-func name e ec) -> (values val handled-p)
;;; matching FTS5-SCALAR-FUNCTION for wiring into EVAL-FUNC in operators.lisp.

(defun rtree-i64be-ref (buf off)
  "Read a signed 64-bit big-endian integer from byte vector BUF at OFF."
  (let ((u (logior (ash (u32be-ref buf off) 32)
                   (u32be-ref buf (+ off 4)))))
    (if (>= u #x8000000000000000)
        (- u #x10000000000000000)
        u)))

(defun rtree-nan-p (x)
  "True when X is an IEEE-754 NaN float (false for finite floats and +/-Inf)."
  (and (floatp x)
       (let ((bits (double-to-u64-bits (float x 1.0d0))))
         (and (= #x7ff (logand (ash bits -52) #x7ff))
              (/= 0 (logand bits #xfffffffffffff))))))

(defun rtree-format-f32-g6 (u)
  "Format raw IEEE-754 big-endian binary32 word U matching SQLite rtreenode()'s
C %.6g output (round half-away-from-zero, exact integer math, -0.0 -> \"0\")."
  (let* ((sign (logand (ash u -31) 1))
         (exp2 (logand (ash u -23) #xff))
         (frac (logand u #x7fffff)))
    (cond
      ((= exp2 #xff)
       (cond ((/= frac 0) "NaN")
             ((= sign 1) "-Inf")
             (t "Inf")))
      ((and (= exp2 0) (= frac 0)) "0")
      (t
       (let* ((neg (= sign 1))
              (sig (if (= exp2 0) frac (logior #x800000 frac)))
              (e2 (if (= exp2 0) -149 (- exp2 150)))
              (num (if (>= e2 0) (ash sig e2) sig))
              (den (if (>= e2 0) 1 (ash 1 (- e2))))
              (exp10 0))
         ;; Find unique exp10 such that 10^exp10 <= num/den < 10^(exp10+1).
         (let ((tnum num)
               (tden den))
           (if (>= tnum tden)
               (progn
                 (do () ((< tnum (* tden 100000000)))
                   (setq tden (* tden 100000000))
                   (incf exp10 8))
                 (do () ((< tnum (* tden 10)))
                   (setq tden (* tden 10))
                   (incf exp10)))
               (progn
                 (do () ((>= (* tnum 10000000) tden))
                   (setq tnum (* tnum 100000000))
                   (decf exp10 8))
                 (do () ((>= tnum tden))
                   (setq tnum (* tnum 10))
                   (decf exp10)))))
         ;; Scale exact rational num/den by 10^(5-exp10) and round half-away-from-zero.
         (let* ((s (- 5 exp10))
                (snum (if (>= s 0) (* num (expt 10 s)) num))
                (sden (if (>= s 0) den (* den (expt 10 (- s)))))
                (scaled (floor (+ (* 2 snum) sden) (* 2 sden))))
           (when (>= scaled 1000000)
             (setq scaled 100000)
             (incf exp10))
           (let ((digs (make-string 6))
                 (tmp scaled))
             (do ((i 5 (1- i)))
                 ((< i 0))
               (setf (char digs i) (digit-char (rem tmp 10)))
               (setq tmp (floor tmp 10)))
             (let ((last 5))
               (do ()
                   ((or (<= last 0) (char/= (char digs last) #\0)))
                 (decf last))
               (with-output-to-string (out)
                 (when neg (write-char #\- out))
                 (if (and (>= exp10 -4) (< exp10 6))
                     (if (>= exp10 0)
                         (let ((int-digs (1+ exp10)))
                           (dotimes (i int-digs)
                             (write-char (if (<= i last) (char digs i) #\0) out))
                           (when (> last exp10)
                             (write-char #\. out)
                             (do ((i int-digs (1+ i)))
                                 ((> i last))
                               (write-char (char digs i) out))))
                         (progn
                           (write-string "0." out)
                           (dotimes (i (- -1 exp10))
                             (write-char #\0 out))
                           (dotimes (i (1+ last))
                             (write-char (char digs i) out))))
                     (progn
                       (write-char (char digs 0) out)
                       (when (> last 0)
                         (write-char #\. out)
                         (do ((i 1 (1+ i)))
                             ((> i last))
                           (write-char (char digs i) out)))
                       (write-char #\e out)
                       (write-char (if (< exp10 0) #\- #\+) out)
                       (let ((ae (abs exp10)))
                         (when (< ae 10) (write-char #\0 out))
                         (write-string (format nil "~D" ae) out)))))))))))))

(defun rtree-blob-to-ndim (buf)
  "Parse leading SQLite integer prefix from raw byte vector BUF without UTF-8
decoding, so invalid UTF-8 blobs return 0 (leading to NULL) instead of 22021."
  (let ((n (length buf))
        (i 0)
        (neg nil)
        (acc 0))
    (do () ((>= i n))
      (let ((b (aref buf i)))
        (if (or (= b 32) (= b 9) (= b 10) (= b 11) (= b 12) (= b 13))
            (incf i)
            (return))))
    (when (< i n)
      (let ((b (aref buf i)))
        (cond ((= b 45) (setq neg t) (incf i))
              ((= b 43) (incf i)))))
    (do () ((>= i n))
      (let ((b (aref buf i)))
        (if (and (>= b 48) (<= b 57))
            (progn
              (setq acc (+ (* acc 10) (- b 48)))
              (when (> acc 6)
                (return-from rtree-blob-to-ndim (if neg (- acc) acc)))
              (incf i))
            (return))))
    (if neg (- acc) acc)))

(defun rtree-arg-to-ndim (val)
  "Convert rtreenode()'s first argument to an integer dimension count."
  (cond
    ((sql-null-p val) 0)
    ((integerp val) val)
    ((floatp val)
     (if (and (finite-double-p val) (>= val 1.0d0) (< val 6.0d0))
         (truncate val)
         0))
    ((sql-blob-p val) (rtree-blob-to-ndim val))
    (t (sql-to-integer val))))

(defun rtree-eval-depth (e ec)
  "Evaluate rtreedepth(blob): returns big-endian unsigned 16-bit depth at byte 0."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 1)
      (wrong-arg-count "rtreedepth"))
    (let ((blob (eval-expr (first args) ec)))
      (unless (and (sql-blob-p blob) (>= (length blob) 2))
        (error 'sql-runtime-error :code "22023"
               :message "Invalid argument to rtreedepth()"))
      (u16be-ref blob 0))))

(defun rtree-eval-node (e ec)
  "Evaluate rtreenode(nDim, blob): format SQLite R-Tree node blob cells."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 2)
      (wrong-arg-count "rtreenode"))
    (let* ((ndim-val (eval-expr (first args) ec))
           (blob (eval-expr (second args) ec))
           (ndim (rtree-arg-to-ndim ndim-val)))
      (when (or (< ndim 1) (> ndim 5)
                (not (sql-blob-p blob))
                (< (length blob) 4))
        (return-from rtree-eval-node +sql-null+))
      (let* ((ncell (u16be-ref blob 2))
             (ncoord (* 2 ndim))
             (cell-bytes (+ 8 (* 4 ncoord))))
        (when (or (= ncell 0)
                  (< (length blob) (+ 4 (* ncell cell-bytes))))
          (return-from rtree-eval-node +sql-null+))
        (with-output-to-string (out)
          (dotimes (c ncell)
            (when (> c 0) (write-char #\Space out))
            (write-char #\{ out)
            (let ((off (+ 4 (* c cell-bytes))))
              (write-string (format nil "~D" (rtree-i64be-ref blob off)) out)
              (dotimes (d ncoord)
                (write-char #\Space out)
                (write-string (rtree-format-f32-g6
                               (u32be-ref blob (+ off 8 (* d 4))))
                              out)))
            (write-char #\} out)))))))

(defun rtree-check-table-data (tbl ft)
  "Validate R-Tree metadata FT and table rows of TBL.
Returns \"ok\" or a SQLite-style corruption diagnostic string."
  (when (or (null tbl) (null ft) (not (rtree-module-p (fts-table-module ft))))
    (return-from rtree-check-table-data "Schema corrupt or not an rtree"))
  (let* ((cols (fts-table-columns ft))
         (ncols (length cols))
         (tcols (asql-table-columns tbl))
         (i32p (string-equal (fts-table-module ft) "rtree_i32")))
    (when (or (< ncols 3) (> ncols 11) (evenp ncols)
              (null tcols) (/= ncols (length tcols)))
      (return-from rtree-check-table-data "Schema corrupt or not an rtree"))
    (let ((cell-idx 0))
      (dolist (row (asql-table-rows tbl))
        (when (< (length row) ncols)
          (return-from rtree-check-table-data
            (format nil "Dimension 0 of cell ~D on node 1 is corrupt" cell-idx)))
        (unless (integerp (aref row 0))
          (return-from rtree-check-table-data
            (format nil "Cell ~D on node 1 has invalid rowid" cell-idx)))
        (let ((dim 0)
              (i 1))
          (do () ((>= (1+ i) ncols))
            (let ((lo (aref row i))
                  (hi (aref row (1+ i))))
              (cond
                ((or (not (sql-number-p lo))
                     (not (sql-number-p hi)))
                 (return-from rtree-check-table-data
                   (format nil "Dimension ~D of cell ~D on node 1 is corrupt" dim cell-idx)))
                (i32p
                 (when (or (not (integerp lo)) (not (integerp hi))
                           (< lo -2147483648) (> lo 2147483647)
                           (< hi -2147483648) (> hi 2147483647)
                           (> lo hi))
                   (return-from rtree-check-table-data
                     (format nil "Dimension ~D of cell ~D on node 1 is corrupt" dim cell-idx))))
                (t
                 (when (and (not (rtree-nan-p lo))
                            (not (rtree-nan-p hi))
                            (> lo hi))
                   (return-from rtree-check-table-data
                     (format nil "Dimension ~D of cell ~D on node 1 is corrupt" dim cell-idx))))))
            (incf dim)
            (incf i 2)))
        (incf cell-idx))))
  "ok")

(defun rtree-eval-check (e ec)
  "Evaluate rtreecheck(tbl) or rtreecheck(schema, tbl)."
  (let* ((args (func-expr-args e))
         (n (length args)))
    (unless (or (= n 1) (= n 2))
      (wrong-arg-count "rtreecheck"))
    (let ((schema-val (if (= n 2) (eval-expr (first args) ec) "main"))
          (tbl-val (eval-expr (if (= n 2) (second args) (first args)) ec)))
      (when (or (sql-null-p schema-val) (sql-null-p tbl-val))
        (error 'sql-runtime-error :code "HY000" :message "SQL logic error"))
      (let* ((db (ectx-db ec))
             (schema (string-downcase (sql-to-text schema-val)))
             (tname (string-downcase (sql-to-text tbl-val))))
        (unless db
          (error 'sql-runtime-error :code "HY000" :message "SQL logic error"))
        (let ((tbl nil)
              (vw nil)
              (ft nil)
              (fts-ht (db-fts-tables db)))
          (cond
            ((string= schema "main")
             (setq tbl (gethash tname (asql-db-tables db))
                   vw (gethash tname (db-main-views db))
                   ft (and fts-ht (gethash tname fts-ht))))
            ((string= schema "temp")
             (setq tbl (gethash tname (db-temp-tables db))
                   vw (gethash tname (db-temp-views db))
                   ft nil))
            (t
             (let ((sc (attached-schema db schema)))
               (unless sc
                 (error 'sql-runtime-error :code "HY000" :message "SQL logic error"))
               (let ((key (concatenate 'string schema "." tname)))
                 (setq tbl (gethash key (attached-schema-tables sc))
                       vw nil
                       ft (and fts-ht (gethash key fts-ht)))))))
          (when (and (null tbl) (null vw) (null ft))
            (error 'sql-runtime-error :code "HY000" :message "SQL logic error"))
          (if (or (null ft) (not (rtree-module-p (fts-table-module ft))))
              "Schema corrupt or not an rtree"
              (rtree-check-table-data tbl ft)))))))

(defun rtree-scalar-func (name e ec)
  "Evaluate the R-Tree auxiliary function call E when NAME is rtreedepth,
rtreenode, or rtreecheck.  Returns (values VALUE T) when handled and
(values NIL NIL) otherwise, matching FTS5-SCALAR-FUNCTION for EVAL-FUNC wiring."
  (let ((nm (string-downcase (string name))))
    (cond
      ((string= nm "rtreedepth") (values (rtree-eval-depth e ec) t))
      ((string= nm "rtreenode") (values (rtree-eval-node e ec) t))
      ((string= nm "rtreecheck") (values (rtree-eval-check e ec) t))
      (t (values nil nil)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'rtree-scalar-func '#:asql.exec))
