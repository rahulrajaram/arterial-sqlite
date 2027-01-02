(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; Persistence (file-backed databases)
;;;; ---------------------------------------------------------------------------
;;;
;;; A file-backed database keeps its durable image in 4 KiB pages: every table
;;; lives in a slotted-page heap, every index in a persistent B+tree, and the
;;; catalog (tables, columns, constraints, defaults, heap pages, index roots) in
;;; a catalog page chain rooted at the meta page.  Statements in autocommit mode
;;; and COMMIT rewrite that image through the pager, so the file always matches
;;; the last committed state; ROLLBACK simply never publishes memory to disk.
;;; :memory: databases never touch the pager and keep the in-memory fast path.

(defun string-replace-all (s from to)
  (let ((out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t))
        (flen (length from))
        (tlen (length to))
        (i 0)
        (n (length s)))
    (loop while (< i n)
          do (if (and (> flen 0) (<= (+ i flen) n)
                      (string= from s :start1 0 :end1 flen :start2 i :end2 (+ i flen)))
                 (progn (dotimes (j tlen) (vector-push-extend (char to j) out))
                        (incf i flen))
                 (progn (vector-push-extend (char s i) out)
                        (incf i))))
    (let ((res (make-string (length out))))
      (dotimes (k (length out) res)
        (setf (char res k) (aref out k))))))

(defun binop-text (op)
  (case op
    (:add "+") (:sub "-") (:mul "*") (:div "/") (:mod "%") (:concat "||")
    (:eq "=") (:ne "<>") (:lt "<") (:le "<=") (:gt ">") (:ge ">=")
    (:and "AND") (:or "OR")
    (t nil)))

(defun expr->text (e)
  "SQL source text for expression E (used to persist column DEFAULTs)."
  (cond
    ((lit-expr-p e)
     (let ((v (lit-expr-value e)))
       (cond ((eq v :null) "NULL")
             ((integerp v) (format nil "~D" v))
             ((floatp v) (format nil "~F" v))
             ((stringp v) (concatenate 'string "'" (string-replace-all v "'" "''") "'"))
             ((and (arrayp v) (not (stringp v)))
              (concatenate 'string "X'" (bytes-to-hex v) "'"))
             (t (error 'sql-unsupported-error
                       :message "this DEFAULT literal cannot be persisted in a catalog")))))
    ((unary-expr-p e)
     (let ((op (case (unary-expr-op e) (:neg "-") (:plus "+") (:not "NOT ") (t nil))))
       (unless op
         (error 'sql-unsupported-error :message "this DEFAULT operator cannot be persisted"))
       (format nil "(~A~A)" op (expr->text (unary-expr-arg e)))))
    ((binary-expr-p e)
     (let ((op (binop-text (binary-expr-op e))))
       (unless op
         (error 'sql-unsupported-error :message "this DEFAULT operator cannot be persisted"))
       (format nil "(~A ~A ~A)"
               (expr->text (binary-expr-left e)) op (expr->text (binary-expr-right e)))))
    ((func-expr-p e)
     (let ((parts nil))
       (dolist (a (func-expr-args e)) (push (expr->text a) parts))
       (format nil "~A(~{~A~^, ~})" (func-expr-name e) (nreverse parts))))
    ((cast-expr-p e)
     (format nil "CAST(~A AS ~A)" (expr->text (cast-expr-arg e)) (cast-expr-type e)))
    ((is-null-expr-p e)
     (if (is-null-expr-not-p e)
         (format nil "(~A IS NOT NULL)" (expr->text (is-null-expr-arg e)))
         (format nil "(~A IS NULL)" (expr->text (is-null-expr-arg e)))))
    ((col-expr-p e)
     (if (col-expr-table e)
         (format nil "~A.~A" (col-expr-table e) (col-expr-name e))
         (col-expr-name e)))
    ((between-expr-p e)
     (format nil "(~A ~ABETWEEN ~A AND ~A)"
             (expr->text (between-expr-arg e))
             (if (between-expr-not-p e) "NOT " "")
             (expr->text (between-expr-low e))
             (expr->text (between-expr-high e))))
    ((in-expr-p e)
     (if (in-expr-query e)
         (error 'sql-unsupported-error
                :message "a subquery cannot be persisted in a catalog")
         (let ((parts nil))
           (dolist (x (in-expr-items e)) (push (expr->text x) parts))
           (format nil "(~A ~AIN (~{~A~^, ~}))"
                   (expr->text (in-expr-arg e))
                   (if (in-expr-not-p e) "NOT " "")
                   (nreverse parts)))))
    ((like-expr-p e)
     (if (like-expr-escape e)
         (format nil "(~A ~A~A ~A ESCAPE ~A)"
                 (expr->text (like-expr-arg e))
                 (if (like-expr-not-p e) "NOT " "")
                 (cond ((like-expr-glob-p e) "GLOB")
                       ((like-expr-ilike-p e) "ILIKE")
                       (t "LIKE"))
                 (expr->text (like-expr-pattern e))
                 (expr->text (like-expr-escape e)))
         (format nil "(~A ~A~A ~A)"
                 (expr->text (like-expr-arg e))
                 (if (like-expr-not-p e) "NOT " "")
                 (cond ((like-expr-glob-p e) "GLOB")
                       ((like-expr-ilike-p e) "ILIKE")
                       (t "LIKE"))
                 (expr->text (like-expr-pattern e)))))
    ((match-expr-p e)
     (format nil "(~A MATCH ~A)"
             (expr->text (match-expr-left e))
             (expr->text (match-expr-right e))))
    ((is-distinct-expr-p e)
     (format nil "(~A IS ~ADISTINCT FROM ~A)"
             (expr->text (is-distinct-expr-left e))
             (if (is-distinct-expr-not-p e) "NOT " "")
             (expr->text (is-distinct-expr-right e))))
    ((collate-expr-p e)
     (format nil "(~A COLLATE ~A)" (expr->text (collate-expr-arg e))
             (collate-expr-collation e)))
    (t (error 'sql-unsupported-error
              :message "this constraint expression cannot be persisted in a catalog"))))

(defun load-expr-text (text what)
  "Re-parse a persisted constraint / DEFAULT expression, refusing a corrupt one."
  (when (and text (> (length text) 0))
    (handler-case (parse-expr-string text)
      (error (e)
        (error 'io-error
               :message (format nil "corrupt catalog: cannot parse ~A ~S: ~A"
                                what text e))))))

(defun load-default-expr (text)
  (load-expr-text text "DEFAULT"))


(defun index-key-for-row (row positions)
  (let* ((n (length positions))
         (key (make-array n)))
    (dotimes (i n key)
      (setf (aref key i) (aref row (nth i positions))))))



(defun sorted-hash-keys (ht)
  "Every key of HT in ascending string order."
  (let ((keys nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k keys)) ht)
    (sort keys #'string<)))

(defstruct (heap-snap (:conc-name hs-))
  pager
  rows-head
  layout
  catalog-root
  n-pages
  free-head
  count
  row-vecs
  row-pids
  row-slots
  row-lens
  cell-idx
  (has-tombstones nil)
  (serial-seqs nil))

(defun %serial-seqs-same-p (a b)
  "True when two SERIAL sequence alists contain identical (COL . VAL) entries."
  (cond
    ((equal a b) t)
    ((or (null a) (null b)) nil)
    ((not (= (length a) (length b))) nil)
    (t (every (lambda (pair)
                (let ((match (assoc (car pair) b :test #'string=)))
                  (and match (eql (cdr pair) (cdr match)))))
              a))))

(defvar *persist-heap-cache* (make-hash-table :test 'eq))
(defvar *persist-stage-buf-pool* nil)
(defvar *persist-stage-buf-pool-count* 0)
(defconstant +persist-stage-buf-pool-max+ 64)

(defun %pop-stage-buf ()
  (let ((buf (pop *persist-stage-buf-pool*)))
    (if buf
        (progn
          (decf *persist-stage-buf-pool-count*)
          buf)
        (asql.storage::make-octet-vec asql.storage::+page-size+))))

(defun %push-stage-buf (buf)
  (when (and buf
             (< *persist-stage-buf-pool-count* +persist-stage-buf-pool-max+)
             (= (length buf) asql.storage::+page-size+))
    (push buf *persist-stage-buf-pool*)
    (incf *persist-stage-buf-pool-count*))
  (values))

(defun %fast-stage-frame (pager f)
  "Flush dirty frame F into PAGER's staging table, reusing a recycled 4 KiB
staging buffer when possible.  Returns the pre-commit committed-staging image
for this pid if it may be recycled after a successful COMMIT-TX, else NIL."
  (let ((pid (asql.storage::bframe-page-id f))
        (tab (asql.storage::pg-staging pager)))
    (when (and pid tab (asql.storage::bframe-dirty f)
               (< pid (asql.storage::pg-n-pages pager))
               (asql.storage::pg-file pager)
               (null (gethash pid tab)))
      (let* ((ctab (asql.storage::pg-committed-staging pager))
             (old-ctab (and ctab (gethash pid ctab)))
             (data (asql.storage::bframe-data f))
             (dst (%pop-stage-buf)))
        (asql.storage::%copy-octets dst 0 data 0 asql.storage::+page-size+)
        (setf (gethash pid tab) dst)
        (asql.storage::%pager-mark-dirty-since-commit pager pid)
        (if (eql (hash-table-count tab) 1)
            (setf (asql.storage::pg-staging-last-pid pager) pid
                  (asql.storage::pg-staging-last-img pager) dst)
            (setf (asql.storage::pg-staging-last-pid pager) nil
                  (asql.storage::pg-staging-last-img pager) nil))
        (setf (asql.storage::bframe-dirty f) nil)
        (return-from %fast-stage-frame
          (if (and old-ctab (not (eq old-ctab data)))
              (cons pid old-ctab)
              nil)))))
  (asql.storage::%pager-flush-frame pager f)
  nil)

(defun %clear-heap-snaps (pager)
  (when pager
    (remhash pager *persist-heap-cache*))
  (values))

(defun %get-heap-snap (pager name)
  (let ((tab (gethash pager *persist-heap-cache*)))
    (and tab (gethash name tab))))

(defun %store-heap-snaps (pager snaps)
  (when (and pager snaps)
    (when (>= (hash-table-count *persist-heap-cache*) 64)
      (clrhash *persist-heap-cache*))
    (let ((tab (or (gethash pager *persist-heap-cache*)
                   (setf (gethash pager *persist-heap-cache*)
                         (make-hash-table :test 'equal))))
          (cat-root (asql.storage::pg-catalog-root pager))
          (n-pages (asql.storage::pg-n-pages pager))
          (free-head (asql.storage::pg-free-head pager)))
      (dolist (pair snaps)
        (let ((name (car pair))
              (snap (cdr pair)))
          (setf (hs-catalog-root snap) cat-root
                (hs-n-pages snap) n-pages
                (hs-free-head snap) free-head
                (gethash name tab) snap)))))
  (values))

(defun persist-db-full (db pager)
  "Rebuild the whole database image from scratch: every heap, every B+tree and
the catalog chain, laid out from page 1.  Used for the first schema write (and
whenever no prior page mapping exists)."
  (let ((heap-pages (make-hash-table :test 'equal))
        (btree-roots (make-hash-table :test 'equal))
        (rowids (make-hash-table :test 'equal))
        (built-snaps nil))
    ;; Checkpoint any uncheckpointed lazy-WAL pages before resetting layout to page 1,
    ;; so pg-committed-staging never leaves stale baseline images across a shrink.
    (when (and (asql-db-wal db)
               (asql.storage::pager-has-pending-p pager))
      (asql.wal::wal-checkpoint (asql-db-wal db) pager))
    (%clear-heap-snaps pager)
    (asql.storage::pager-reset pager)
    ;; 1. heaps (they hand out the row ids the indexes refer to)
    (dolist (name (sorted-hash-keys (asql-db-tables db)))
      (let ((tbl (gethash name (asql-db-tables db))))
        (multiple-value-bind (first-pid last-pid ids snap)
            (%fast-heap-build pager (asql-table-rows tbl) t)
          (let ((pair (cons first-pid last-pid)))
            (setf (gethash name heap-pages) pair
                  (gethash name rowids) ids)
            (when snap
              (setf (hs-layout snap) pair
                    (hs-serial-seqs snap) (%copy-serial-seqs (asql-table-serial-seqs tbl)))
              (push (cons name snap) built-snaps))))))
    ;; 2. persistent B+tree indexes
    (dolist (iname (sorted-hash-keys (asql-db-indexes db)))
      (let* ((ix (gethash iname (asql-db-indexes db)))
             (tname (asql-index-table ix))
             (tbl (find-table db tname))
             (entries (when (and tbl (null (asql-index-key-exprs ix)))
                        (index-entries-for ix tbl (gethash tname rowids)))))
        (setf (asql-index-entries ix) entries
              (gethash iname btree-roots) (asql.storage::btree-build pager entries))))
    ;; 3. catalog chain + meta page
    (asql.storage::catalog-write pager (db->catalog db heap-pages btree-roots))
    (pager-flush-all pager)
    ;; 4. durably publish: WAL-log and fsync the new image, then
    ;;    checkpoint the data file behind that durable log record.
    (commit-tx (asql-db-txm db))
    ;; 5. the layout that was just published becomes the incremental baseline
    (setf (asql-db-layout db) heap-pages
          (asql-db-btree-roots db) btree-roots
          (asql-db-persist-valid db) t)
    (%store-heap-snaps pager built-snaps)
    (db-clear-dirty db)
    t))

(defun %fast-put-u32-le (buf pos val)
  "Write 32-bit little-endian VAL into BUF at POS without positive ASH."
  (setf (aref buf pos) (logand val #xff)
        (aref buf (+ pos 1)) (logand (ash val -8) #xff)
        (aref buf (+ pos 2)) (logand (ash val -16) #xff)
        (aref buf (+ pos 3)) (logand (ash val -24) #xff))
  (+ pos 4))

(defun %fast-put-u64-le (buf pos val)
  "Write 64-bit little-endian VAL into BUF at POS using 32-bit lo/hi split
to avoid allocating a 64-bit unsigned mask/bignum on Arterial c55."
  (let ((lo (logand val #xffffffff))
        (hi (logand (ash val -32) #xffffffff)))
    (setf (aref buf pos) (logand lo #xff)
          (aref buf (+ pos 1)) (logand (ash lo -8) #xff)
          (aref buf (+ pos 2)) (logand (ash lo -16) #xff)
          (aref buf (+ pos 3)) (logand (ash lo -24) #xff)
          (aref buf (+ pos 4)) (logand hi #xff)
          (aref buf (+ pos 5)) (logand (ash hi -8) #xff)
          (aref buf (+ pos 6)) (logand (ash hi -16) #xff)
          (aref buf (+ pos 7)) (logand (ash hi -24) #xff)))
  (+ pos 8))

(defun %fast-put-value (buf pos v)
  "Write typed tuple value V into BUF at POS; returns next offset.
Fast-paths NULL and INTEGER inline; delegates REAL/TEXT/BLOB to storage codec."
  (cond
    ((or (null v) (eq v :sql-null))
     (setf (aref buf pos) asql.storage::+tv-null+)
     (1+ pos))
    ((integerp v)
     (setf (aref buf pos) asql.storage::+tv-int+)
     (%fast-put-u64-le buf (1+ pos) v))
    (t
     (asql.storage::%put-value buf pos v))))

(defun %fast-row-encoded-length (row)
  "Exact encoded tuple byte length for vector or list ROW."
  (let ((total 0))
    (if (vectorp row)
        (dotimes (i (length row) total)
          (let ((v (aref row i)))
            (incf total
                  (cond
                    ((or (null v) (eq v :sql-null)) 1)
                    ((integerp v) 9)
                    ((floatp v) 9)
                    ((stringp v) (+ 5 (asql.storage::%utf8-length v)))
                    ((arrayp v) (+ 5 (length v)))
                    (t (asql.storage::%value-encoded-length v))))))
        (dolist (v row total)
          (incf total
                (cond
                  ((or (null v) (eq v :sql-null)) 1)
                  ((integerp v) 9)
                  ((floatp v) 9)
                  ((stringp v) (+ 5 (asql.storage::%utf8-length v)))
                  ((arrayp v) (+ 5 (length v)))
                  (t (asql.storage::%value-encoded-length v))))))))

(defun %fast-encode-row-into (buf pos row)
  "Encode vector or list ROW directly into BUF at POS; returns end offset."
  (if (vectorp row)
      (dotimes (i (length row) pos)
        (setq pos (%fast-put-value buf pos (aref row i))))
      (dolist (v row pos)
        (setq pos (%fast-put-value buf pos v)))))

(defun %fast-heap-build (pager rows &optional record-snap-p)
  "Build a fresh slotted-page heap holding ROWS with the exact same layout and
rowids as ASQL.STORAGE::HEAP-BUILD, avoiding make-heap allocation and per-value
multi-level codec dispatch for NULL/INTEGER columns.
Returns (values first-page last-page rowids snap)."
  (multiple-value-bind (f pid) (asql.storage::%pager-alloc-and-pin pager asql.storage::+pt-heap+)
    (let ((first-pid pid)
          (last-pid pid)
          (ids nil)
          (max-cell (- asql.storage::+page-size+ asql.storage::+page-header-size+))
          (snap-vecs nil)
          (snap-pids nil)
          (snap-slots nil)
          (snap-lens nil)
          (snap-idx 0))
      (when (null rows)
        (asql.storage::pager-unpin-frame pager f)
        (return-from %fast-heap-build (values first-pid last-pid nil nil)))
      (when record-snap-p
        (let ((cnt (length rows)))
          (setq snap-vecs (make-array cnt)
                snap-pids (make-array cnt)
                snap-slots (make-array cnt)
                snap-lens (make-array cnt))))
      (let ((buf (asql.storage::bframe-data f))
            (pid-base (* pid 65536))
            (nslots 0)
            (free-start asql.storage::+page-header-size+)
            (free-end asql.storage::+page-size+)
            (built-heap-pids (list pid))
            (built-ov-pids nil)
            (build-ok nil))
        (unwind-protect
             (progn
               (dolist (r rows)
                 (let* ((len (%fast-row-encoded-length r))
                        (overflow-p (> (+ asql.storage::+slot-size+ len) max-cell))
                        (cell-len (if overflow-p
                                      asql.storage::+heap-overflow-cell-size+
                                      len))
                        (need (+ asql.storage::+slot-size+ cell-len)))
                   (when (and overflow-p (> len #xffffffff))
                     (error 'sql-runtime-error
                            :message (format nil "row of ~D bytes exceeds maximum overflow row size"
                                             len)))
                   (when (> need (- free-end free-start))
                     ;; Flush & unpin current page before allocating/linking the next
                     ;; so at most 1 frame is pinned at any instant.
                     (let ((prev-pid pid)
                           (npid nil))
                       (asql.storage::page-set-nslots buf nslots)
                       (asql.storage::page-set-free-start buf free-start)
                       (asql.storage::page-set-free-end buf free-end)
                       (setf (asql.storage::bframe-dirty f) t)
                       (asql.storage::pager-unpin-frame pager f)
                       (setq f nil buf nil)
                       (multiple-value-bind (nf new-pid)
                           (asql.storage::%pager-alloc-and-pin pager asql.storage::+pt-heap+)
                         (unwind-protect
                              (progn
                                (setq npid new-pid)
                                (push npid built-heap-pids)
                                (asql.storage::page-set-extra (asql.storage::bframe-data nf) prev-pid)
                                (setf (asql.storage::bframe-dirty nf) t))
                           (asql.storage::pager-unpin-frame pager nf)))
                       (let ((pf (asql.storage::pager-pin-frame pager prev-pid)))
                         (unwind-protect
                              (progn
                                (asql.storage::page-set-next (asql.storage::bframe-data pf) npid)
                                (setf (asql.storage::bframe-dirty pf) t))
                           (asql.storage::pager-unpin-frame pager pf)))
                       (setq last-pid npid
                             f (asql.storage::pager-pin-frame pager npid)
                             pid npid
                             buf (asql.storage::bframe-data f)
                             pid-base (* npid 65536)
                             nslots 0
                             free-start asql.storage::+page-header-size+
                             free-end asql.storage::+page-size+)))
                   (let ((end (- free-end cell-len)))
                     (if overflow-p
                         (let* ((bytes (asql.storage::make-octet-vec len))
                                (end-pos (%fast-encode-row-into bytes 0 r))
                                (ov-pid nil))
                           (unless (= end-pos len)
                             (error 'io-error
                                    :message (format nil "overflow row encoding length mismatch (~D vs ~D)"
                                                     end-pos len)))
                           ;; Flush & unpin heap page around %overflow-write-chain so at most
                           ;; 1 frame is pinned at any instant.
                           (asql.storage::page-set-nslots buf nslots)
                           (asql.storage::page-set-free-start buf free-start)
                           (asql.storage::page-set-free-end buf free-end)
                           (setf (asql.storage::bframe-dirty f) t)
                           (asql.storage::pager-unpin-frame pager f)
                           (setq f nil buf nil)
                           (setq ov-pid (asql.storage::%overflow-write-chain pager bytes len))
                           (push ov-pid built-ov-pids)
                           (setq f (asql.storage::pager-pin-frame pager pid)
                                 buf (asql.storage::bframe-data f))
                           (asql.storage::%encode-overflow-cell buf end len ov-pid)
                           (setf (aref buf free-start) (logand end #xff)
                                 (aref buf (+ free-start 1)) (logand (ash end -8) #xff)
                                 (aref buf (+ free-start 2)) (logand cell-len #xff)
                                 (aref buf (+ free-start 3)) (logand (ash cell-len -8) #xff))
                           (setf (asql.storage::bframe-dirty f) t))
                         (progn
                           (%fast-encode-row-into buf end r)
                           (setf (aref buf free-start) (logand end #xff)
                                 (aref buf (+ free-start 1)) (logand (ash end -8) #xff)
                                 (aref buf (+ free-start 2)) (logand cell-len #xff)
                                 (aref buf (+ free-start 3)) (logand (ash cell-len -8) #xff))))
                     (push (+ pid-base nslots) ids)
                     (when record-snap-p
                       (setf (aref snap-vecs snap-idx) r
                             (aref snap-pids snap-idx) pid
                             (aref snap-slots snap-idx) nslots
                             ;; -1 sentinel marks overflow rows so in-place/delete fast paths
                             ;; fail closed to persist-db-incremental (which frees overflow chains).
                             (aref snap-lens snap-idx) (if overflow-p -1 len))
                       (incf snap-idx))
                     (incf nslots)
                     (setq free-end end)
                     (incf free-start asql.storage::+slot-size+))))
               (setq build-ok t))
          (when f
            (asql.storage::page-set-nslots buf nslots)
            (asql.storage::page-set-free-start buf free-start)
            (asql.storage::page-set-free-end buf free-end)
            (setf (asql.storage::bframe-dirty f) t)
            (asql.storage::pager-unpin-frame pager f)
            (setq f nil))
          (unless build-ok
            (dolist (ov built-ov-pids)
              (ignore-errors (asql.storage::%overflow-free-chain pager ov)))
            ;; Free heap pages directly (not heap-free-chain) to avoid double-freeing
            ;; overflow chains already tracked in BUILT-OV-PIDS.
            (dolist (hp built-heap-pids)
              (ignore-errors (asql.storage::pager-free-page pager hp))))))
      (values first-pid last-pid (nreverse ids)
              (when record-snap-p
                (make-heap-snap :pager pager
                                :rows-head rows
                                :count snap-idx
                                :row-vecs snap-vecs
                                :row-pids snap-pids
                                :row-slots snap-slots
                                :row-lens snap-lens))))))

(defun %fast-int1-entry-less-p (a b)
  "Comparator for B+tree entries guaranteed to have 1-column integer keys."
  (let ((xa (aref (car a) 0))
        (xb (aref (car b) 0)))
    (cond ((< xa xb) t)
          ((> xa xb) nil)
          (t (< (cdr a) (cdr b))))))

(defun %fast-index-entries-for (ix tbl rowids)
  "Fast equivalent of INDEX-ENTRIES-FOR for persistence builds.
Specializes 1-column unpredicated indexes to avoid per-row NTH/DOTIMES.
Returns (values entries all-int1-p)."
  (if (null (asql-index-predicate ix))
      (let* ((positions (index-positions ix tbl))
             (entries nil)
             (all-int1 t))
        (if (and positions (null (cdr positions)))
            (let ((p0 (car positions)))
              (do ((rs (asql-table-rows tbl) (cdr rs))
                   (ids rowids (cdr ids)))
                  ((or (null rs) (null ids)))
                (let ((v (aref (car rs) p0))
                      (key (make-array 1)))
                  (unless (integerp v) (setq all-int1 nil))
                  (setf (aref key 0) v)
                  (push (cons key (car ids)) entries)))
              (values (nreverse entries) all-int1))
            (values (index-entries-for ix tbl rowids) nil)))
      (values (index-entries-for ix tbl rowids) nil)))

(defun %fast-encode-int1-key-bytes (k-int1)
  "Encode a single-column integer key into a fresh 9-byte tuple vector."
  (let ((kb (asql.storage::make-octet-vec 9)))
    (setf (aref kb 0) asql.storage::+tv-int+)
    (%fast-put-u64-le kb 1 k-int1)
    kb))

(defun %fast-write-int1-leaf-cell (buf end lo hi rowid)
  "Write a 19-byte B+tree leaf cell for a 1-column integer key at BUF[END..].
Layout: [u16le len=9][u8 tag=1][u64le key][u64le rowid]."
  (let ((b0 (logand lo #xff))
        (b1 (logand (ash lo -8) #xff))
        (b2 (logand (ash lo -16) #xff))
        (b3 (logand (ash lo -24) #xff))
        (b4 (logand hi #xff))
        (b5 (logand (ash hi -8) #xff))
        (b6 (logand (ash hi -16) #xff))
        (b7 (logand (ash hi -24) #xff)))
    (setf (aref buf end) 9
          (aref buf (+ end 1)) 0
          (aref buf (+ end 2)) asql.storage::+tv-int+
          (aref buf (+ end 3)) b0
          (aref buf (+ end 4)) b1
          (aref buf (+ end 5)) b2
          (aref buf (+ end 6)) b3
          (aref buf (+ end 7)) b4
          (aref buf (+ end 8)) b5
          (aref buf (+ end 9)) b6
          (aref buf (+ end 10)) b7)
    (%fast-put-u64-le buf (+ end 11) rowid)))

(defun %fast-bulk-leaf-pages (pager sorted)
  "Pack SORTED entries into fresh chained B+tree leaf pages, byte-identical to
ASQL.STORAGE::%BULK-LEAF-PAGES.  For single-column integer keys, encodes
directly into pinned page buffers without per-entry ENCODE-TUPLE allocations or
%COPY-OCTETS calls; allocates the 9-byte separator key only once per leaf page."
  (let ((budget (- asql.storage::+page-size+ asql.storage::+page-header-size+))
        (nodes nil)
        (cur sorted))
    (multiple-value-bind (f pid)
        (asql.storage::%pager-alloc-and-pin pager asql.storage::+pt-btree-leaf+)
      (let ((buf (asql.storage::bframe-data f))
            (nslots 0)
            (free-start asql.storage::+page-header-size+)
            (free-end asql.storage::+page-size+)
            (used 0)
            (first-key nil))
        (unwind-protect
             (loop while cur
                   do (let* ((e0 (car cur))
                             (k (car e0))
                             (run-end (cdr cur))
                             (k-int1 (when (and (= (length k) 1) (integerp (aref k 0)))
                                       (aref k 0))))
                        (if k-int1
                            ;; Fast path: 1-column integer key -> cell-len=19, need=23.
                            (let ((cell-len 19)
                                  (need 23)
                                  (run-count 1)
                                  (lo (logand k-int1 #xffffffff))
                                  (hi (logand (ash k-int1 -32) #xffffffff)))
                              (loop while (and run-end
                                               (let ((rk (caar run-end)))
                                                 (and (= (length rk) 1)
                                                      (integerp (aref rk 0))
                                                      (= (aref rk 0) k-int1))))
                                    do (incf run-count)
                                       (setq run-end (cdr run-end)))
                              (let ((rbytes (* run-count need)))
                                (when (and (> nslots 0) (<= rbytes budget) (> (+ used rbytes) budget))
                                  (asql.storage::page-set-nslots buf nslots)
                                  (asql.storage::page-set-free-start buf free-start)
                                  (asql.storage::page-set-free-end buf free-end)
                                  (push (cons first-key pid) nodes)
                                  (multiple-value-bind (nf npid)
                                      (asql.storage::%pager-alloc-and-pin
                                       pager asql.storage::+pt-btree-leaf+)
                                    (asql.storage::page-set-next buf npid)
                                    (setf (asql.storage::bframe-dirty f) t)
                                    (asql.storage::pager-unpin-frame pager f)
                                    (setq f nf pid npid buf (asql.storage::bframe-data nf)
                                          nslots 0 free-start asql.storage::+page-header-size+
                                          free-end asql.storage::+page-size+ used 0 first-key nil)))
                                (do ((p cur (cdr p)))
                                    ((eq p run-end))
                                  (when (and (> nslots 0) (> (+ used need) budget))
                                    (asql.storage::page-set-nslots buf nslots)
                                    (asql.storage::page-set-free-start buf free-start)
                                    (asql.storage::page-set-free-end buf free-end)
                                    (push (cons first-key pid) nodes)
                                    (multiple-value-bind (nf npid)
                                        (asql.storage::%pager-alloc-and-pin
                                         pager asql.storage::+pt-btree-leaf+)
                                      (asql.storage::page-set-next buf npid)
                                      (setf (asql.storage::bframe-dirty f) t)
                                      (asql.storage::pager-unpin-frame pager f)
                                      (setq f nf pid npid buf (asql.storage::bframe-data nf)
                                            nslots 0 free-start asql.storage::+page-header-size+
                                            free-end asql.storage::+page-size+ used 0 first-key nil)))
                                  (when (zerop nslots)
                                    (setq first-key (%fast-encode-int1-key-bytes k-int1)))
                                  (let ((end (- free-end cell-len)))
                                    (%fast-write-int1-leaf-cell buf end lo hi (cdar p))
                                    (setf (aref buf free-start) (logand end #xff)
                                          (aref buf (+ free-start 1)) (logand (ash end -8) #xff)
                                          (aref buf (+ free-start 2)) 19
                                          (aref buf (+ free-start 3)) 0)
                                    (incf nslots)
                                    (setq free-end end)
                                    (incf free-start asql.storage::+slot-size+)
                                    (incf used need)))))
                            ;; General path: preserve exact encoding for REAL/TEXT/BLOB/NULL/composite keys.
                            (let* ((kb (asql.storage::encode-tuple k))
                                   (kl (length kb))
                                   (cell-len (+ 2 kl 8))
                                   (need (+ asql.storage::+slot-size+ cell-len)))
                              (when (> need budget)
                                (error 'io-error
                                       :message "B+tree key too large to fit in a page"))
                              (let ((items (list (cons kb (cdr e0))))
                                    (rbytes need))
                                (loop while (and run-end (= 0 (asql.storage::key-compare (caar run-end) k)))
                                      do (let* ((ekb (asql.storage::encode-tuple (caar run-end)))
                                                (ekl (length ekb))
                                                (eneed (+ asql.storage::+slot-size+ 2 ekl 8)))
                                           (when (> eneed budget)
                                             (error 'io-error
                                                    :message "B+tree key too large to fit in a page"))
                                           (incf rbytes eneed)
                                           (push (cons ekb (cdar run-end)) items)
                                           (setq run-end (cdr run-end))))
                                (setq items (nreverse items))
                                (when (and (> nslots 0) (<= rbytes budget) (> (+ used rbytes) budget))
                                  (asql.storage::page-set-nslots buf nslots)
                                  (asql.storage::page-set-free-start buf free-start)
                                  (asql.storage::page-set-free-end buf free-end)
                                  (push (cons first-key pid) nodes)
                                  (multiple-value-bind (nf npid)
                                      (asql.storage::%pager-alloc-and-pin
                                       pager asql.storage::+pt-btree-leaf+)
                                    (asql.storage::page-set-next buf npid)
                                    (setf (asql.storage::bframe-dirty f) t)
                                    (asql.storage::pager-unpin-frame pager f)
                                    (setq f nf pid npid buf (asql.storage::bframe-data nf)
                                          nslots 0 free-start asql.storage::+page-header-size+
                                          free-end asql.storage::+page-size+ used 0 first-key nil)))
                                (dolist (it items)
                                  (let* ((ekb (car it))
                                         (ekl (length ekb))
                                         (ecell-len (+ 2 ekl 8))
                                         (eneed (+ asql.storage::+slot-size+ ecell-len)))
                                    (when (and (> nslots 0) (> (+ used eneed) budget))
                                      (asql.storage::page-set-nslots buf nslots)
                                      (asql.storage::page-set-free-start buf free-start)
                                      (asql.storage::page-set-free-end buf free-end)
                                      (push (cons first-key pid) nodes)
                                      (multiple-value-bind (nf npid)
                                          (asql.storage::%pager-alloc-and-pin
                                           pager asql.storage::+pt-btree-leaf+)
                                        (asql.storage::page-set-next buf npid)
                                        (setf (asql.storage::bframe-dirty f) t)
                                        (asql.storage::pager-unpin-frame pager f)
                                        (setq f nf pid npid buf (asql.storage::bframe-data nf)
                                              nslots 0 free-start asql.storage::+page-header-size+
                                              free-end asql.storage::+page-size+ used 0 first-key nil)))
                                    (when (zerop nslots)
                                      (setq first-key ekb))
                                    (let ((end (- free-end ecell-len)))
                                      (asql.storage::u16le-set buf end ekl)
                                      (asql.storage::%copy-octets buf (+ end 2) ekb 0 ekl)
                                      (asql.storage::u64le-set buf (+ end 2 ekl) (cdr it))
                                      (asql.storage::page-set-slot buf nslots end ecell-len)
                                      (incf nslots)
                                      (setq free-end end)
                                      (incf free-start asql.storage::+slot-size+)
                                      (incf used eneed)))))))
                        (setq cur run-end)))
          (when f
            (asql.storage::page-set-nslots buf nslots)
            (asql.storage::page-set-free-start buf free-start)
            (asql.storage::page-set-free-end buf free-end)
            (setf (asql.storage::bframe-dirty f) t)
            (asql.storage::pager-unpin-frame pager f)))
        (when (> nslots 0)
          (push (cons first-key pid) nodes))))
    (nreverse nodes)))

(defun %fast-btree-build (pager entries &optional all-int1-p)
  "Build a B+tree from fresh ENTRIES using %FAST-BULK-LEAF-PAGES.
Sorts ENTRIES in place (caller supplies a fresh list) and returns
(values root-pid sorted-entries)."
  (when (null entries)
    (return-from %fast-btree-build (values (asql.storage::btree-create pager) nil)))
  (let* ((sorted (sort entries (if all-int1-p
                                   #'%fast-int1-entry-less-p
                                   #'asql.storage::%entry-less-p)))
         (level (%fast-bulk-leaf-pages pager sorted)))
    (loop
      (when (= (length level) 1)
        (return (values (cdar level) sorted)))
      (let ((up (asql.storage::%bulk-internal-pages pager level)))
        (when (>= (length up) (length level))
          (error 'io-error
                 :message "B+tree bulk build cannot shrink a level (keys too large)"))
        (setq level up)))))

(defun %index-columns-unchanged-p (positions old-row new-row)
  "T when every column position in POSITIONS is EQUAL between OLD-ROW and NEW-ROW."
  (dolist (p positions t)
    (unless (and (vectorp old-row) (vectorp new-row)
                 (equal (aref old-row p) (aref new-row p)))
      (return-from %index-columns-unchanged-p nil))))

(defun %ensure-heap-snap-cell-idx (snap)
  "Lazily populate SNAP's EQ hash table mapping row cons cell -> row index."
  (let ((cur (hs-cell-idx snap)))
    (if (hash-table-p cur)
        cur
        (let ((ht (make-hash-table :test 'eq))
              (i 0))
          (do ((cell (hs-rows-head snap) (cdr cell)))
              ((null cell))
            (setf (gethash cell ht) i)
            (incf i))
          (setf (hs-cell-idx snap) ht)))))

(defun %single-pass-cell-indices (snap cells &optional alist-p)
  "Resolve row indices for CELLS in a single walk of SNAP's row list without
building a full N-entry EQ hash table.  When ALIST-P is true, each element of
CELLS is a (table-name . row-cons) entry.  Returns an EQ hash table cell -> index."
  (let ((want (make-hash-table :test 'eq))
        (remaining 0))
    (if alist-p
        (dolist (e cells)
          (let ((c (cdr e)))
            (unless (gethash c want)
              (setf (gethash c want) -1)
              (incf remaining))))
        (dolist (c cells)
          (unless (gethash c want)
            (setf (gethash c want) -1)
            (incf remaining))))
    (let ((i 0))
      (do ((node (hs-rows-head snap) (cdr node)))
          ((or (null node) (zerop remaining)))
        (let ((v (gethash node want)))
          (when (and v (= v -1))
            (setf (gethash node want) i)
            (decf remaining)))
        (incf i)))
    want))

(defun %persist-try-dirty-delete-fast (db pager layout roots dirty-tables single-tname cell)
  "O(1) fast path for a single-row DELETE tracked by %EXEC-DELETE-PK-FAST.
Tombstones the row's heap slot in place (len=0), deletes its entry from each
plain secondary B+tree index via BTREE-DELETE, and WAL-commits only the dirtied
page(s) without rebuilding the heap, B+trees, or catalog.  Returns T when
handled, NIL to fall back to the full incremental rebuild."
  (when (or (not (consp cell))
            (not (= (hash-table-count dirty-tables) 1))
            (not (gethash single-tname dirty-tables)))
    (return-from %persist-try-dirty-delete-fast nil))
  (let* ((cat-root (asql.storage::pg-catalog-root pager))
         (n-pages (asql.storage::pg-n-pages pager))
         (free-head (asql.storage::pg-free-head pager))
         (heap-tab (gethash pager *persist-heap-cache*))
         (old (gethash single-tname layout))
         (tbl (gethash single-tname (asql-db-tables db)))
         (snap (and heap-tab (gethash single-tname heap-tab))))
    (unless (and old tbl snap
                 (let ((rows (asql-table-rows tbl)))
                   (and rows
                        (eq (hs-pager snap) pager)
                        (or (eq (hs-rows-head snap) rows)
                            (eq (cdr cell) rows))
                        (equal (hs-layout snap) old)
                        (eql (hs-catalog-root snap) cat-root)
                        (eql (hs-n-pages snap) n-pages)
                        (eql (hs-free-head snap) free-head))))
      (return-from %persist-try-dirty-delete-fast nil))
    ;; Preflight all indexes on SINGLE-TNAME: must be persisted plain indexes.
    (let ((idx-info-list nil)
          (ih (asql-db-indexes db)))
      (when (and ih (> (hash-table-count ih) 0))
        (maphash (lambda (iname ix)
                   (when (string= (asql-index-table ix) single-tname)
                     (let ((root (gethash iname roots)))
                       (when (or (null root)
                                 (asql-index-key-exprs ix)
                                 (asql-index-predicate ix))
                         (return-from %persist-try-dirty-delete-fast nil))
                       (let ((positions (index-positions ix tbl)))
                         (when (or (null positions) (member nil positions))
                           (return-from %persist-try-dirty-delete-fast nil))
                         (push (list ix positions root) idx-info-list)))))
                 ih))
      (let* ((rows (asql-table-rows tbl))
             (cnt (hs-count snap))
             (rvecs (hs-row-vecs snap))
             (rlens (hs-row-lens snap))
             (rpids (hs-row-pids snap))
             (rslots (hs-row-slots snap))
             (old-row (car cell))
             (cell-idx-raw (hs-cell-idx snap))
             (built-cell-idx nil)
             (del-idx nil))
        (cond
          ((hash-table-p cell-idx-raw)
           (setq del-idx (gethash cell cell-idx-raw)))
          ((hs-has-tombstones snap)
           (return-from %persist-try-dirty-delete-fast nil))
          (t
           ;; First delete on this snap: locate OLD-ROW in rvecs and build
           ;; cell-idx for all remaining live rows so subsequent ops are O(1).
           (dotimes (i cnt)
             (when (eq (aref rvecs i) old-row)
               (setq del-idx i)
               (return)))
           (unless del-idx
             (return-from %persist-try-dirty-delete-fast nil))
           (let ((ht (make-hash-table :test 'eq :size (max 16 cnt)))
                 (i 0))
             (do ((node rows (cdr node)))
                 ((null node))
               (when (= i del-idx) (incf i))
               (when (>= i cnt)
                 (return-from %persist-try-dirty-delete-fast nil))
               (setf (gethash node ht) i)
               (incf i))
             (when (= i del-idx) (incf i))
             (unless (= i cnt)
               (return-from %persist-try-dirty-delete-fast nil))
             (setq built-cell-idx ht))))
        (unless (and del-idx (>= del-idx 0) (< del-idx cnt)
                     (> (aref rlens del-idx) 0)
                     (eq (aref rvecs del-idx) old-row))
          (return-from %persist-try-dirty-delete-fast nil))
        (let* ((pid (aref rpids del-idx))
               (slot (aref rslots del-idx))
               (rowid (+ (* pid 65536) slot))
               (tm (asql-db-txm db))
               (wal (asql-db-wal db))
               (ok nil)
               (recyclable nil))
          (unwind-protect
               (progn
                 ;; 1. Tombstone the heap slot (len = 0).
                 (let ((f (asql.storage::pager-pin-frame pager pid)))
                   (unwind-protect
                        (let ((buf (asql.storage::bframe-data f)))
                          (when (zerop (asql.storage::page-slot-length buf slot))
                            (error "in-place heap delete slot already dead"))
                          (asql.storage::page-set-slot buf slot 0 0)
                          (setf (asql.storage::bframe-dirty f) t))
                     (asql.storage::pager-unpin-frame pager f)))
                 ;; 2. Delete entry from each plain secondary B+tree index.
                 (dolist (info idx-info-list)
                   (let* ((positions (second info))
                          (root (third info))
                          (klen (length positions))
                          (key (make-array klen))
                          (ki 0))
                     (dolist (p positions)
                       (setf (aref key ki) (aref old-row p))
                       (incf ki))
                     (asql.storage::btree-delete pager root key rowid)))
                 ;; 3. Update heap snapshot metadata & tombstones.
                 (when built-cell-idx
                   (setf (hs-cell-idx snap) built-cell-idx))
                 (when (hash-table-p (hs-cell-idx snap))
                   (remhash cell (hs-cell-idx snap)))
                 (setf (aref rvecs del-idx) nil
                       (aref rlens del-idx) 0
                       (hs-has-tombstones snap) t
                       (hs-rows-head snap) rows)
                 ;; 4. Stage only dirty frames (heap page + touched index leaves) & WAL-commit.
                 (let ((frames (asql.storage::pg-frames pager)))
                   (dotimes (fi (length frames))
                     (let ((df (aref frames fi)))
                       (when (and df (asql.storage::bframe-page-id df)
                                  (asql.storage::bframe-dirty df))
                         (let ((rec (%fast-stage-frame pager df)))
                           (when rec (push rec recyclable)))))))
                 (commit-tx tm)
                 (when (null wal)
                   (asql.storage::pager-fsync-file pager))
                 (when recyclable
                   (let ((ctab (asql.storage::pg-committed-staging pager)))
                     (dolist (rec recyclable)
                       (let ((rpid (car rec))
                             (old-buf (cdr rec)))
                         (when (or (null ctab)
                                   (not (eq old-buf (gethash rpid ctab))))
                           (%push-stage-buf old-buf))))))
                 (setf (asql-db-persist-valid db) t)
                 (db-clear-dirty db)
                 (setq ok t))
            (unless ok
              (%clear-heap-snaps pager)))
          ok)))))

(defun %persist-try-dirty-rows-fast (db pager layout roots dirty-tables dirty-indexes)
  "O(K) fast path for in-place UPDATE/DELETE commits tracked by
%EXEC-UPDATE-PK-FAST and %EXEC-DELETE-PK-FAST.
Avoids calling SORTED-HASH-KEYS and walking every row of a dirty table when
dirty-rows holds the exact mutated (table-name . row-cons) pairs and no affected
secondary index needs rebuilding.  Returns T when handled, NIL to fall back."
  (let ((dirty-rows (asql-db-dirty-rows db)))
    (when (or (not (consp dirty-rows))
              (asql.storage::pg-meta-dirty pager)
              (> (hash-table-count dirty-indexes) 0))
      (return-from %persist-try-dirty-rows-fast nil))
    ;; Single-row DELETE fast path.
    (when (and (null (cdr dirty-rows))
               (consp (cdar dirty-rows))
               (eq (cadar dirty-rows) :delete))
      (return-from %persist-try-dirty-rows-fast
        (%persist-try-dirty-delete-fast db pager layout roots dirty-tables
                                        (caar dirty-rows) (cddar dirty-rows))))
    ;; Multi-row / mixed DELETE falls back safely to full rebuild.
    (dolist (entry dirty-rows)
      (when (and (consp (cdr entry))
                 (eq (cadr entry) :delete))
        (return-from %persist-try-dirty-rows-fast nil)))
    (let ((dt-count (hash-table-count dirty-tables)))
      (when (zerop dt-count)
        (return-from %persist-try-dirty-rows-fast nil))
      (let* ((cat-root (asql.storage::pg-catalog-root pager))
             (n-pages (asql.storage::pg-n-pages pager))
             (free-head (asql.storage::pg-free-head pager))
             (heap-tab (gethash pager *persist-heap-cache*))
             (tables (asql-db-tables db))
             (single-tname (caar dirty-rows)))
        (unless (and heap-tab (gethash single-tname dirty-tables))
          (return-from %persist-try-dirty-rows-fast nil))
        ;; Check if all dirty rows belong to the single table SINGLE-TNAME.
        (let ((all-same t))
          (dolist (entry (cdr dirty-rows))
            (unless (string= (car entry) single-tname)
              (setq all-same nil)
              (return)))
          (when (and all-same (= dt-count 1))
            ;; Fast single-table path: validate table/snap metadata once.
            (let* ((old (gethash single-tname layout))
                   (tbl (gethash single-tname tables))
                   (snap (gethash single-tname heap-tab)))
              (unless (and old tbl snap
                           (let ((rows (asql-table-rows tbl)))
                             (and rows
                                  (eq (hs-pager snap) pager)
                                  (eq (hs-rows-head snap) rows)
                                  (equal (hs-layout snap) old)
                                  (eql (hs-catalog-root snap) cat-root)
                                  (eql (hs-n-pages snap) n-pages)
                                  (eql (hs-free-head snap) free-head))))
                (return-from %persist-try-dirty-rows-fast nil))
              ;; Collect column positions of any persisted plain indexes on SINGLE-TNAME.
              (let ((idx-pos-list nil)
                    (ih (asql-db-indexes db)))
                (when (and ih (> (hash-table-count ih) 0))
                  (maphash (lambda (iname ix)
                             (when (string= (asql-index-table ix) single-tname)
                               (when (or (null (gethash iname roots))
                                         (asql-index-key-exprs ix)
                                         (asql-index-predicate ix))
                                 (return-from %persist-try-dirty-rows-fast nil))
                               (let ((positions (index-positions ix tbl)))
                                 (when (or (null positions) (member nil positions))
                                   (return-from %persist-try-dirty-rows-fast nil))
                                 (push positions idx-pos-list))))
                           ih))
                (let* ((cnt (hs-count snap))
                     (rvecs (hs-row-vecs snap))
                     (rlens (hs-row-lens snap))
                     (rpids (hs-row-pids snap))
                     (rslots (hs-row-slots snap))
                     (cell-idx-raw (hs-cell-idx snap)))
                ;; Ultra-fast zero-alloc path for single dirty row (autocommit UPDATE).
                (when (null (cdr dirty-rows))
                  (let* ((cell (cdar dirty-rows))
                         (idx (cond
                                ((hash-table-p cell-idx-raw)
                                 (gethash cell cell-idx-raw))
                                ((eq cell-idx-raw :deferred)
                                 (gethash cell (%ensure-heap-snap-cell-idx snap)))
                                (t
                                 (setf (hs-cell-idx snap) :deferred)
                                 (let ((found nil) (i 0))
                                   (do ((node (hs-rows-head snap) (cdr node)))
                                       ((null node) found)
                                     (when (eq node cell)
                                       (setq found i)
                                       (return found))
                                     (incf i)))))))
                    (unless (and idx (>= idx 0) (< idx cnt))
                      (return-from %persist-try-dirty-rows-fast nil))
                    (let ((new-row (car cell))
                          (old-r (aref rvecs idx)))
                      (when (eq new-row old-r)
                        (return-from %persist-try-dirty-rows-fast nil))
                      (dolist (positions idx-pos-list)
                        (unless (%index-columns-unchanged-p positions old-r new-row)
                          (return-from %persist-try-dirty-rows-fast nil)))
                      (let ((new-len (%fast-row-encoded-length new-row)))
                        (when (> new-len (aref rlens idx))
                          (return-from %persist-try-dirty-rows-fast nil))
                        (let* ((pid (aref rpids idx))
                               (slot (aref rslots idx))
                               (tm (asql-db-txm db))
                               (wal (asql-db-wal db))
                               (tab (asql.storage::pg-staging pager))
                               (ctab (asql.storage::pg-committed-staging pager))
                               (direct-ok (and wal tm ctab tab
                                               (eq (asql.wal::tx-manager-wal tm) wal)
                                               (eq (asql.wal::tx-manager-pager tm) pager)
                                               (zerop (hash-table-count tab))
                                               (< pid (asql.storage::pg-n-pages pager))
                                               (asql.storage::pg-file pager)))
                               (ok nil)
                               (rec nil)
                               (old-ctab nil)
                               (f (asql.storage::pager-pin-frame pager pid)))
                          (unwind-protect
                               (progn
                                 (unwind-protect
                                      (let* ((buf (asql.storage::bframe-data f))
                                             (old-slot-len (asql.storage::page-slot-length buf slot)))
                                        (when (or (zerop old-slot-len) (> new-len old-slot-len))
                                          (error "in-place heap patch slot mismatch"))
                                        (let ((off (asql.storage::page-slot-offset buf slot)))
                                          (%fast-encode-row-into buf off new-row)
                                          (when (< new-len old-slot-len)
                                            (asql.storage::page-set-slot buf slot off new-len))
                                          (setf (asql.storage::bframe-dirty f) t
                                                (aref rvecs idx) new-row
                                                (aref rlens idx) new-len)
                                          (if direct-ok
                                              (let* ((can-patch (and (= new-len old-slot-len)
                                                                     (<= new-len 512)))
                                                     (dst (if (and can-patch
                                                                   (not (asql.wal::wal-should-checkpoint-p wal))
                                                                   (gethash pid ctab))
                                                              nil
                                                              (%pop-stage-buf))))
                                                (multiple-value-bind (txid prev)
                                                    (if can-patch
                                                        (asql.wal::tx-commit-single-frame tm pid buf dst off new-len)
                                                        (asql.wal::tx-commit-single-frame tm pid buf dst))
                                                  (declare (ignore txid))
                                                  (setf (asql.storage::bframe-dirty f) nil)
                                                  (when (and prev (not (eq prev buf)))
                                                    (setq old-ctab prev))))
                                              (setq rec (%fast-stage-frame pager f)))))
                                   (asql.storage::pager-unpin-frame pager f))
                                 (if direct-ok
                                     (when (and old-ctab
                                                (not (eq old-ctab (gethash pid ctab))))
                                       (%push-stage-buf old-ctab))
                                     (progn
                                       (commit-tx tm)
                                       (when (null wal)
                                         (asql.storage::pager-fsync-file pager))
                                       (when rec
                                         (let ((cur-ctab (asql.storage::pg-committed-staging pager)))
                                           (when (or (null cur-ctab)
                                                     (not (eq (cdr rec) (gethash (car rec) cur-ctab))))
                                             (%push-stage-buf (cdr rec)))))))
                                 (setf (asql-db-persist-valid db) t)
                                 (db-clear-dirty db)
                                 (setq ok t))
                            (unless ok
                              (%clear-heap-snaps pager)))
                          (return-from %persist-try-dirty-rows-fast ok))))))
                ;; Multi-row single-table path.
                (let* ((cell-idx (cond
                                   ((hash-table-p cell-idx-raw) cell-idx-raw)
                                   ((eq cell-idx-raw :deferred)
                                    (%ensure-heap-snap-cell-idx snap))
                                   (t
                                    (setf (hs-cell-idx snap) :deferred)
                                    (%single-pass-cell-indices snap dirty-rows t))))
                       (tm (asql-db-txm db))
                       (wal (asql-db-wal db))
                       (tab (asql.storage::pg-staging pager))
                       (ctab (asql.storage::pg-committed-staging pager))
                       (all-same-size (and #+arterial t #-arterial nil
                                           wal tm ctab tab
                                           (eq (asql.wal::tx-manager-wal tm) wal)
                                           (eq (asql.wal::tx-manager-pager tm) pager)
                                           (zerop (hash-table-count tab))
                                           (not (asql.storage::pg-meta-dirty pager))
                                           (asql.storage::pg-file pager)))
                       (patches nil))
                ;; Preflight every dirty row before mutating any page buffer.
                (dolist (entry dirty-rows)
                  (let* ((cell (cdr entry))
                         (idx (gethash cell cell-idx)))
                    (unless (and idx (>= idx 0) (< idx cnt))
                      (return-from %persist-try-dirty-rows-fast nil))
                    (let ((r (car cell))
                          (old-r (aref rvecs idx)))
                      (unless (eq r old-r)
                        (dolist (positions idx-pos-list)
                          (unless (%index-columns-unchanged-p positions old-r r)
                            (return-from %persist-try-dirty-rows-fast nil)))
                        (let ((nlen (%fast-row-encoded-length r))
                              (old-len (aref rlens idx)))
                          (when (> nlen old-len)
                            (return-from %persist-try-dirty-rows-fast nil))
                          (when (and all-same-size
                                     (or (not (= nlen old-len))
                                         (<= nlen 0)
                                         (> nlen 512)
                                         (>= (aref rpids idx) n-pages)))
                            (setq all-same-size nil))
                          (push (list idx r nlen) patches))))))
                (when (null patches)
                  (return-from %persist-try-dirty-rows-fast nil))
                ;; Apply patches while pinning & flushing each unique pid ONCE.
                (let ((ok nil)
                      (patch-ok nil)
                      (patched-any nil)
                      (row-patch-committed nil)
                      (fallback-stage nil)
                      (last-pid nil)
                      (last-frame nil)
                      (dirty-frames nil)
                      (touched-pages nil)
                      (row-patches nil)
                      (recyclable nil))
                  (unwind-protect
                       (progn
                         (unwind-protect
                              (progn
                                (dolist (p patches)
                                  (let* ((idx (car p))
                                         (new-row (cadr p))
                                         (new-len (caddr p)))
                                    (unless (eq new-row (aref rvecs idx))
                                      (let* ((pid (aref rpids idx))
                                             (slot (aref rslots idx))
                                             (f (cond
                                                  ((eql pid last-pid) last-frame)
                                                  (t
                                                   (let ((found nil))
                                                     (dolist (df dirty-frames)
                                                       (when (eql (asql.storage::bframe-page-id df) pid)
                                                         (setq found df)
                                                         (return)))
                                                     (unless found
                                                       (setq found (asql.storage::pager-pin-frame pager pid))
                                                       (push found dirty-frames)
                                                       (when all-same-size
                                                         (push (cons pid (asql.storage::bframe-data found))
                                                               touched-pages)))
                                                     (setq last-pid pid
                                                           last-frame found)
                                                     found))))
                                             (buf (asql.storage::bframe-data f))
                                             (old-slot-len (asql.storage::page-slot-length buf slot)))
                                        (when (or (zerop old-slot-len) (> new-len old-slot-len))
                                          (error "in-place heap patch slot mismatch"))
                                        (let ((off (asql.storage::page-slot-offset buf slot)))
                                          (%fast-encode-row-into buf off new-row)
                                          (if (< new-len old-slot-len)
                                              (progn
                                                (asql.storage::page-set-slot buf slot off new-len)
                                                (setq all-same-size nil))
                                              (when all-same-size
                                                (push (list pid off new-len buf) row-patches)))
                                          (setf (asql.storage::bframe-dirty f) t
                                                (aref rvecs idx) new-row
                                                (aref rlens idx) new-len
                                                patched-any t))))))
                                (setq patch-ok t)
                                #+arterial
                                (when (and all-same-size row-patches touched-pages)
                                  (if (asql.wal::tx-commit-row-patches tm touched-pages (nreverse row-patches))
                                      (progn
                                        (dolist (df dirty-frames)
                                          (setf (asql.storage::bframe-dirty df) nil))
                                        (setq row-patch-committed t))
                                      (setq fallback-stage t)))
                                (when (and patch-ok (not row-patch-committed))
                                  (setq fallback-stage t)))
                           ;; Flush each dirty frame once on fallback, always unpin all frames.
                           (dolist (df dirty-frames)
                             (unwind-protect
                                  (when fallback-stage
                                    (let ((rec (%fast-stage-frame pager df)))
                                      (when rec (push rec recyclable))))
                               (asql.storage::pager-unpin-frame pager df))))
                         (unless row-patch-committed
                           (commit-tx tm)
                           (when (and patched-any (null wal))
                             (asql.storage::pager-fsync-file pager))
                           ;; Recycle evicted committed-staging buffers after successful commit.
                           (when recyclable
                             (let ((cur-ctab (asql.storage::pg-committed-staging pager)))
                               (dolist (rec recyclable)
                                 (let ((rpid (car rec))
                                       (old-buf (cdr rec)))
                                   (when (or (null cur-ctab)
                                             (not (eq old-buf (gethash rpid cur-ctab))))
                                     (%push-stage-buf old-buf)))))))
                         (setf (asql-db-persist-valid db) t)
                         (db-clear-dirty db)
                         (setq ok t))
                    (unless ok
                      (%clear-heap-snaps pager)))
                  (return-from %persist-try-dirty-rows-fast ok)))))))
          ;; Multi-table fallback path (only when no secondary indexes exist).
          (when (> (hash-table-count (asql-db-indexes db)) 0)
            (return-from %persist-try-dirty-rows-fast nil))
          (let ((patches nil)
                (first-tname nil)
                (covered-tables nil)
                (covered-count 0))
            (dolist (entry dirty-rows)
              (let ((tname (car entry))
                    (cell (cdr entry)))
                (unless (gethash tname dirty-tables)
                  (return-from %persist-try-dirty-rows-fast nil))
                (cond
                  ((null first-tname)
                   (setq first-tname tname
                         covered-count 1))
                  ((string= tname first-tname) nil)
                  ((and covered-tables (member tname covered-tables :test #'string=)) nil)
                  (t
                   (push tname covered-tables)
                   (incf covered-count)))
                (let ((old (gethash tname layout))
                      (tbl (gethash tname tables))
                      (snap (gethash tname heap-tab)))
                  (unless (and old tbl snap
                               (let ((rows (asql-table-rows tbl)))
                                 (and rows
                                      (eq (hs-pager snap) pager)
                                      (eq (hs-rows-head snap) rows)
                                      (equal (hs-layout snap) old)
                                      (eql (hs-catalog-root snap) cat-root)
                                      (eql (hs-n-pages snap) n-pages)
                                      (eql (hs-free-head snap) free-head))))
                    (return-from %persist-try-dirty-rows-fast nil))
                  (let* ((cell-idx (%ensure-heap-snap-cell-idx snap))
                         (idx (gethash cell cell-idx)))
                    (unless (and idx (< idx (hs-count snap)))
                      (return-from %persist-try-dirty-rows-fast nil))
                    (let ((r (car cell))
                          (old-r (aref (hs-row-vecs snap) idx)))
                      (unless (eq r old-r)
                        (let ((nlen (%fast-row-encoded-length r)))
                          (when (> nlen (aref (hs-row-lens snap) idx))
                            (return-from %persist-try-dirty-rows-fast nil))
                          (push (list snap idx r nlen) patches))))))))
            (unless (= covered-count dt-count)
              (return-from %persist-try-dirty-rows-fast nil))
            (when (null patches)
              (return-from %persist-try-dirty-rows-fast nil))
            (let ((ok nil)
                  (patch-ok nil)
                  (patched-any nil)
                  (dirty-frames nil)
                  (recyclable nil))
              (unwind-protect
                   (progn
                     (unwind-protect
                          (progn
                            (dolist (p patches)
                              (let* ((snap (first p))
                                     (idx (second p))
                                     (new-row (third p))
                                     (new-len (fourth p))
                                     (rvecs (hs-row-vecs snap)))
                                (unless (eq new-row (aref rvecs idx))
                                  (let* ((pid (aref (hs-row-pids snap) idx))
                                         (slot (aref (hs-row-slots snap) idx))
                                         (rlens (hs-row-lens snap))
                                         (f (let ((found nil))
                                              (dolist (df dirty-frames)
                                                (when (eql (asql.storage::bframe-page-id df) pid)
                                                  (setq found df)
                                                  (return)))
                                              (unless found
                                                (setq found (asql.storage::pager-pin-frame pager pid))
                                                (push found dirty-frames))
                                              found))
                                         (buf (asql.storage::bframe-data f))
                                         (old-slot-len (asql.storage::page-slot-length buf slot)))
                                    (when (or (zerop old-slot-len) (> new-len old-slot-len))
                                      (error "in-place heap patch slot mismatch"))
                                    (let ((off (asql.storage::page-slot-offset buf slot)))
                                      (%fast-encode-row-into buf off new-row)
                                      (when (< new-len old-slot-len)
                                        (asql.storage::page-set-slot buf slot off new-len))
                                      (setf (asql.storage::bframe-dirty f) t
                                            (aref rvecs idx) new-row
                                            (aref rlens idx) new-len
                                            patched-any t))))))
                            (setq patch-ok t))
                       (dolist (df dirty-frames)
                         (unwind-protect
                              (when patch-ok
                                (let ((rec (%fast-stage-frame pager df)))
                                  (when rec (push rec recyclable))))
                           (asql.storage::pager-unpin-frame pager df))))
                     (commit-tx (asql-db-txm db))
                     (when (and patched-any (null (asql-db-wal db)))
                       (asql.storage::pager-fsync-file pager))
                     (when recyclable
                       (let ((ctab (asql.storage::pg-committed-staging pager)))
                         (dolist (rec recyclable)
                           (let ((rpid (car rec))
                                 (old-buf (cdr rec)))
                             (when (or (null ctab)
                                       (not (eq old-buf (gethash rpid ctab))))
                               (%push-stage-buf old-buf))))))
                     (setf (asql-db-persist-valid db) t)
                     (db-clear-dirty db)
                     (setq ok t))
                (unless ok
                  (%clear-heap-snaps pager)))
              ok)))))))

(defun %persist-try-inplace-fast (db pager layout roots dirty-tables dirty-indexes names inames)
  "Fast path for in-place single/small-row UPDATE commits: when every dirty table
retains its exact row-list spine and row count, every modified row vector fits
inside its existing slotted-page slot, no index needs rebuilding, and no layout,
catalog, or meta metadata changed, patch only the modified slot(s) directly in
the pinned heap page(s), skip heap-free/heap-build/cat-free/cat-write/write-meta,
and WAL-log only the dirtied page(s).  Returns T when handled, NIL to fall back
to the full incremental rebuild."
  (when (or (asql.storage::pg-meta-dirty pager)
            (> (hash-table-count dirty-indexes) 0))
    (return-from %persist-try-inplace-fast nil))
  (let ((cat-root (asql.storage::pg-catalog-root pager))
        (n-pages (asql.storage::pg-n-pages pager))
        (free-head (asql.storage::pg-free-head pager))
        (table-patches nil)
        (dirty-count 0))
    ;; Preflight every table and index before mutating any page buffer.
    (dolist (name names)
      (let ((old (gethash name layout)))
        (when (null old)
          (return-from %persist-try-inplace-fast nil))
        (when (gethash name dirty-tables)
          (incf dirty-count)
          (let* ((tbl (gethash name (asql-db-tables db)))
                 (rows (asql-table-rows tbl))
                 (snap (%get-heap-snap pager name)))
            (unless (and snap
                         rows
                         (eq (hs-pager snap) pager)
                         (eq (hs-rows-head snap) rows)
                         (not (hs-has-tombstones snap))
                         (equal (hs-layout snap) old)
                         (eql (hs-catalog-root snap) cat-root)
                         (eql (hs-n-pages snap) n-pages)
                         (eql (hs-free-head snap) free-head))
              (return-from %persist-try-inplace-fast nil))
            (let ((cnt (hs-count snap))
                  (rvecs (hs-row-vecs snap))
                  (rlens (hs-row-lens snap))
                  (changed nil)
                  (i 0))
              (do ((cell rows (cdr cell)))
                  ((null cell))
                (when (>= i cnt)
                  (return-from %persist-try-inplace-fast nil))
                (let ((r (car cell))
                      (old-r (aref rvecs i)))
                  (unless (eq r old-r)
                    (let ((nlen (%fast-row-encoded-length r)))
                      (when (> nlen (aref rlens i))
                        (return-from %persist-try-inplace-fast nil))
                      (push (list i old-r r nlen) changed))))
                (incf i))
              (unless (= i cnt)
                (return-from %persist-try-inplace-fast nil))
              ;; Verify no index over this table is affected by the changed rows.
              (when (and changed inames)
                (dolist (iname inames)
                  (let ((ix (gethash iname (asql-db-indexes db))))
                    (when (string= (asql-index-table ix) name)
                      (when (or (null (gethash iname roots))
                                (asql-index-key-exprs ix)
                                (asql-index-predicate ix))
                        (return-from %persist-try-inplace-fast nil))
                      (let ((positions (index-positions ix tbl)))
                        (dolist (ch changed)
                          (unless (%index-columns-unchanged-p positions (second ch) (third ch))
                            (return-from %persist-try-inplace-fast nil))))))))
              (when changed
                (push (cons snap changed) table-patches)))))))
    ;; Make sure every index already has a persisted root.
    (when inames
      (dolist (iname inames)
        (when (null (gethash iname roots))
          (return-from %persist-try-inplace-fast nil))))
    (when (zerop dirty-count)
      (return-from %persist-try-inplace-fast nil))
    ;; Apply patches directly into pinned page buffers, then flush only those frames.
    (let ((ok nil)
          (patched-any nil))
      (unwind-protect
           (progn
             (dolist (tp table-patches)
               (let* ((snap (car tp))
                      (changes (cdr tp))
                      (rvecs (hs-row-vecs snap))
                      (rpids (hs-row-pids snap))
                      (rslots (hs-row-slots snap))
                      (rlens (hs-row-lens snap)))
                 (dolist (ch changes)
                   (let* ((idx (first ch))
                          (new-row (third ch))
                          (new-len (fourth ch))
                          (pid (aref rpids idx))
                          (slot (aref rslots idx))
                          (f (asql.storage::pager-pin-frame pager pid)))
                     (unwind-protect
                          (let* ((buf (asql.storage::bframe-data f))
                                 (old-slot-len (asql.storage::page-slot-length buf slot)))
                            (when (or (zerop old-slot-len) (> new-len old-slot-len))
                              (error "in-place heap patch slot mismatch"))
                            (let ((off (asql.storage::page-slot-offset buf slot)))
                              (%fast-encode-row-into buf off new-row)
                              (when (< new-len old-slot-len)
                                (asql.storage::page-set-slot buf slot off new-len))
                              (setf (asql.storage::bframe-dirty f) t)
                              (asql.storage::%pager-flush-frame pager f)
                              (setf (aref rvecs idx) new-row
                                    (aref rlens idx) new-len
                                    patched-any t)))
                       (asql.storage::pager-unpin-frame pager f))))))
             ;; Durably publish (only the dirtied heap page(s) are staged & WAL-logged).
             (commit-tx (asql-db-txm db))
             (when (and patched-any (null (asql-db-wal db)))
               (asql.storage::pager-fsync-file pager))
             (setf (asql-db-persist-valid db) t)
             (db-clear-dirty db)
             (setq ok t))
        (unless ok
          (%clear-heap-snaps pager)))
      ok)))

(defun %ensure-snap-capacity (snap need)
  "Grow SNAP's parallel row arrays by doubling when capacity < NEED."
  (let* ((vecs (hs-row-vecs snap))
         (cap (length vecs)))
    (when (< cap need)
      (let* ((new-cap (max need (* 2 (max 8 cap))))
             (cnt (hs-count snap))
             (nvecs (make-array new-cap))
             (npids (make-array new-cap))
             (nslots (make-array new-cap))
             (nlens (make-array new-cap))
             (pids (hs-row-pids snap))
             (slots (hs-row-slots snap))
             (lens (hs-row-lens snap)))
        (dotimes (i cnt)
          (setf (aref nvecs i) (aref vecs i)
                (aref npids i) (aref pids i)
                (aref nslots i) (aref slots i)
                (aref nlens i) (aref lens i)))
        (setf (hs-row-vecs snap) nvecs
              (hs-row-pids snap) npids
              (hs-row-slots snap) nslots
              (hs-row-lens snap) nlens)))))

(defun %persist-try-incr-append-fast (db pager layout roots dirty-tables dirty-indexes)
  "Incremental fast path for pure INSERT appends and/or tracked unindexed
in-place UPDATEs across 1 or more dirty tables (including tables with plain
non-expression, non-partial secondary indexes).

For each dirty table, verifies that every existing row 0..(cnt-1) is either
pointer-EQ to its heap snapshot entry or is a tracked in-place UPDATE cell
fitting its existing slot with indexed columns unchanged.  Appended rows are
written directly onto the table's tail heap page (allocating a new tail page
only when full) and inserted into each plain secondary B+tree index via
BTREE-INSERT.

Rewrites the catalog only when a heap tail pid or B+tree root changes, and
writes the meta page only when n-pages or free-head changes.  Returns T when
handled, NIL to fall back cleanly to the full incremental rebuild."
  (when (or (asql.storage::pg-meta-dirty pager)
            (> (hash-table-count dirty-indexes) 0))
    (return-from %persist-try-incr-append-fast nil))
  (let ((dt-count (hash-table-count dirty-tables)))
    (when (zerop dt-count)
      (return-from %persist-try-incr-append-fast nil)))
  (let ((dirty-rows (asql-db-dirty-rows db)))
    ;; Fail closed on any structural row mutation (delete, reorder, replace,
    ;; FK cascade, schema change, rollback-to).  Pure INSERT+UPDATE overflow
    ;; (dirty-rows = :overflow with dirty-structural-p = NIL) is sound because
    ;; the preflight loop below verifies pointer-EQ or in-slot unindexed patch
    ;; for every existing row 0..(cnt-1) before appending new rows.
    (when (asql-db-dirty-structural-p db)
      (return-from %persist-try-incr-append-fast nil))
    (let* ((cat-root (asql.storage::pg-catalog-root pager))
           (n-pages (asql.storage::pg-n-pages pager))
           (free-head (asql.storage::pg-free-head pager))
           (heap-tab (gethash pager *persist-heap-cache*))
           (tables (asql-db-tables db))
           (indexes (asql-db-indexes db))
           (max-cell (- asql.storage::+page-size+ asql.storage::+page-header-size+))
           (hinted-by-table nil)
           (plans nil)
           (has-any-change nil))
      (unless heap-tab
        (return-from %persist-try-incr-append-fast nil))
      ;; Collect any tracked in-place UPDATE cells; bail out on DELETE entries.
      (when (consp dirty-rows)
        (setq hinted-by-table (make-hash-table :test 'equal))
        (dolist (entry dirty-rows)
          (when (and (consp (cdr entry))
                     (eq (cadr entry) :delete))
            (return-from %persist-try-incr-append-fast nil))
          (let* ((tname (car entry))
                 (cell (cdr entry))
                 (ht (or (gethash tname hinted-by-table)
                         (setf (gethash tname hinted-by-table)
                               (make-hash-table :test 'eq)))))
            (setf (gethash cell ht) t))))
      ;; Preflight every dirty table and its indexes before mutating any page buffer.
      (maphash
       (lambda (tname dv)
         (declare (ignore dv))
         (let* ((old (gethash tname layout))
                (tbl (gethash tname tables))
                (snap (gethash tname heap-tab)))
           (unless (and old (consp old)
                        (integerp (car old)) (> (car old) 0)
                        (integerp (cdr old)) (> (cdr old) 0) (< (cdr old) n-pages)
                        tbl (not (asql-table-without-rowid tbl))
                        snap
                        (let ((rows (asql-table-rows tbl)))
                          (and rows
                               (eq (hs-pager snap) pager)
                               (not (hs-has-tombstones snap))
                               (equal (hs-layout snap) old)
                               (eql (hs-catalog-root snap) cat-root)
                               (eql (hs-n-pages snap) n-pages)
                               (eql (hs-free-head snap) free-head)
                               (> (hs-count snap) 0))))
             (return-from %persist-try-incr-append-fast nil))
           ;; Preflight all indexes on TNAME: must be plain persisted indexes.
           (let ((idx-info-list nil))
             (when (and indexes (> (hash-table-count indexes) 0))
               (maphash
                (lambda (iname ix)
                  (when (string= (asql-index-table ix) tname)
                    (let ((root (gethash iname roots)))
                      (when (or (null root)
                                (asql-index-key-exprs ix)
                                (asql-index-predicate ix))
                        (return-from %persist-try-incr-append-fast nil))
                      (let ((positions (index-positions ix tbl)))
                        (when (or (null positions) (member nil positions))
                          (return-from %persist-try-incr-append-fast nil))
                        (push (list iname ix positions root) idx-info-list)))))
                indexes))
             ;; Walk existing rows 0..(cnt-1) with pointer-EQ verification, then collect appends.
             ;; When the list spine was replaced (e.g., general UPDATE ... WHERE id IN (...)),
             ;; allow modified rows only when indexed columns are unchanged and they fit their
             ;; existing slots; refresh hs-rows-head and clear hs-cell-idx on commit.
             (let* ((rows (asql-table-rows tbl))
                    (same-spine (eq (hs-rows-head snap) rows))
                    (cnt (hs-count snap))
                    (rvecs (hs-row-vecs snap))
                    (rlens (hs-row-lens snap))
                    (hinted (and same-spine hinted-by-table (gethash tname hinted-by-table)))
                    (cell rows)
                    (patches nil)
                    (patch-count 0)
                    (appends nil))
               (dotimes (i cnt)
                 (when (null cell)
                   (return-from %persist-try-incr-append-fast nil))
                 (let ((r (car cell))
                       (old-r (aref rvecs i)))
                   (unless (eq r old-r)
                     (when (and same-spine hinted (not (gethash cell hinted)))
                       (return-from %persist-try-incr-append-fast nil))
                     (incf patch-count)
                     ;; Bail out if too many rows changed (bulk rewrite is faster).
                     (when (> patch-count 64)
                       (return-from %persist-try-incr-append-fast nil))
                     (dolist (info idx-info-list)
                       (unless (%index-columns-unchanged-p (third info) old-r r)
                         (return-from %persist-try-incr-append-fast nil)))
                     (let ((nlen (%fast-row-encoded-length r)))
                       (when (> nlen (aref rlens i))
                         (return-from %persist-try-incr-append-fast nil))
                       (push (list i r nlen) patches))))
                 (setq cell (cdr cell)))
               (do ((ac cell (cdr ac)))
                   ((null ac))
                 (let* ((ar (car ac))
                        (alen (%fast-row-encoded-length ar)))
                   (when (> (+ asql.storage::+slot-size+ alen) max-cell)
                     (return-from %persist-try-incr-append-fast nil))
                   (push (list ac ar alen) appends)))
               (setq appends (nreverse appends))
               (when (or patches appends)
                 (setq has-any-change t)
                 (push (list tname snap old idx-info-list patches appends rows same-spine) plans))))))
       dirty-tables)
      (unless has-any-change
        (return-from %persist-try-incr-append-fast nil))
      ;; Apply phase: mutate pinned frames, update snaps & B+trees, stage & commit.
      (let ((tm (asql-db-txm db))
            (wal (asql-db-wal db))
            (changed-layouts nil)
            (changed-roots nil)
            (pending-ix-entries nil)
            (ok nil)
            (recyclable nil))
        (unwind-protect
             (progn
               ;; 1. Apply in-place updates (if any).
               (dolist (plan plans)
                 (let* ((snap (second plan))
                        (patches (fifth plan)))
                   (when patches
                     (let ((rvecs (hs-row-vecs snap))
                           (rlens (hs-row-lens snap))
                           (rpids (hs-row-pids snap))
                           (rslots (hs-row-slots snap))
                           (dirty-frames nil)
                           (last-pid nil)
                           (last-frame nil))
                       (unwind-protect
                            (dolist (p patches)
                              (let* ((idx (first p))
                                     (new-row (second p))
                                     (new-len (third p))
                                     (pid (aref rpids idx))
                                     (slot (aref rslots idx))
                                     (f (cond
                                          ((eql pid last-pid) last-frame)
                                          (t
                                           (let ((found nil))
                                             (dolist (df dirty-frames)
                                               (when (eql (asql.storage::bframe-page-id df) pid)
                                                 (setq found df)
                                                 (return)))
                                             (unless found
                                               (setq found (asql.storage::pager-pin-frame pager pid))
                                               (push found dirty-frames))
                                             (setq last-pid pid last-frame found)
                                             found))))
                                     (buf (asql.storage::bframe-data f))
                                     (old-slot-len (asql.storage::page-slot-length buf slot)))
                                (when (or (zerop old-slot-len) (> new-len old-slot-len))
                                  (error "in-place heap patch slot mismatch"))
                                (let ((off (asql.storage::page-slot-offset buf slot)))
                                  (%fast-encode-row-into buf off new-row)
                                  (when (< new-len old-slot-len)
                                    (asql.storage::page-set-slot buf slot off new-len))
                                  (setf (asql.storage::bframe-dirty f) t
                                        (aref rvecs idx) new-row
                                        (aref rlens idx) new-len))))
                         (dolist (df dirty-frames)
                           (asql.storage::pager-unpin-frame pager df)))))))
               ;; 2. Apply appends to tail heap page(s) and secondary B+tree indexes.
               (dolist (plan plans)
                 (let* ((tname (first plan))
                        (snap (second plan))
                        (old-layout (third plan))
                        (idx-info-list (fourth plan))
                        (appends (sixth plan)))
                   (when appends
                     (let* ((cnt (hs-count snap))
                            (nadd (length appends))
                            (appended-rowids nil)
                            (cur-last-pid (cdr old-layout)))
                       (%ensure-snap-capacity snap (+ cnt nadd))
                       (let* ((rvecs (hs-row-vecs snap))
                              (rpids (hs-row-pids snap))
                              (rslots (hs-row-slots snap))
                              (rlens (hs-row-lens snap))
                              (cell-idx (let ((ci (hs-cell-idx snap)))
                                          (and (hash-table-p ci) ci)))
                              (snap-idx cnt)
                              (f (asql.storage::pager-pin-frame pager cur-last-pid))
                              (buf (asql.storage::bframe-data f))
                              (nslots (asql.storage::page-nslots buf))
                              (free-start (asql.storage::page-free-start buf))
                              (free-end (asql.storage::page-free-end buf)))
                         (unwind-protect
                              (dolist (ap appends)
                                (let* ((ac (first ap))
                                       (row (second ap))
                                       (len (third ap))
                                       (need (+ asql.storage::+slot-size+ len)))
                                  (when (> need (- free-end free-start))
                                    (asql.storage::page-set-nslots buf nslots)
                                    (asql.storage::page-set-free-start buf free-start)
                                    (asql.storage::page-set-free-end buf free-end)
                                    (multiple-value-bind (nf npid)
                                        (asql.storage::%pager-alloc-and-pin pager asql.storage::+pt-heap+)
                                      (let ((nbuf (asql.storage::bframe-data nf)))
                                        (asql.storage::page-set-next buf npid)
                                        (asql.storage::page-set-extra nbuf cur-last-pid)
                                        (setf (asql.storage::bframe-dirty f) t)
                                        (asql.storage::pager-unpin-frame pager f)
                                        (setq f nf
                                              buf nbuf
                                              cur-last-pid npid
                                              nslots 0
                                              free-start asql.storage::+page-header-size+
                                              free-end asql.storage::+page-size+))))
                                  (let ((end (- free-end len))
                                        (slot nslots))
                                    (%fast-encode-row-into buf end row)
                                    (asql.storage::page-set-slot buf slot end len)
                                    (setf (aref rvecs snap-idx) row
                                          (aref rpids snap-idx) cur-last-pid
                                          (aref rslots snap-idx) slot
                                          (aref rlens snap-idx) len)
                                    (when cell-idx
                                      (setf (gethash ac cell-idx) snap-idx))
                                    (push (cons row (+ (* cur-last-pid 65536) slot))
                                          appended-rowids)
                                    (incf snap-idx)
                                    (incf nslots)
                                    (setq free-end end)
                                    (incf free-start asql.storage::+slot-size+))))
                           (when f
                             (asql.storage::page-set-nslots buf nslots)
                             (asql.storage::page-set-free-start buf free-start)
                             (asql.storage::page-set-free-end buf free-end)
                             (setf (asql.storage::bframe-dirty f) t)
                             (asql.storage::pager-unpin-frame pager f)))
                         (setf (hs-count snap) snap-idx)
                         (unless (eql cur-last-pid (cdr old-layout))
                           (let ((new-pair (cons (car old-layout) cur-last-pid)))
                             (setf (hs-layout snap) new-pair)
                             (push (cons tname new-pair) changed-layouts)))
                         (setq appended-rowids (nreverse appended-rowids))
                         ;; Insert each appended row into every plain secondary B+tree index.
                         (dolist (info idx-info-list)
                           (let* ((iname (first info))
                                  (ix (second info))
                                  (positions (third info))
                                  (old-root (fourth info))
                                  (cur-root old-root)
                                  (klen (length positions)))
                             (dolist (pair appended-rowids)
                               (let ((row (car pair))
                                     (rowid (cdr pair))
                                     (key (make-array klen))
                                     (ki 0))
                                 (dolist (p positions)
                                   (setf (aref key ki) (aref row p))
                                   (incf ki))
                                 (setq cur-root
                                       (asql.storage::btree-insert pager cur-root key rowid))
                                 (when (asql-index-entries ix)
                                   (push (list ix key rowid) pending-ix-entries))))
                             (unless (eql cur-root old-root)
                               (push (cons iname cur-root) changed-roots)))))))))
               ;; 3. Defer spine metadata updates until after commit-tx (Astra #1/#2/#4).
               ;; 4. Persist catalog/meta ONLY when needed; otherwise stage dirty frames directly.
               (let ((serial-changed-p nil)
                     (serial-changed-snaps nil))
                 (maphash
                  (lambda (tname dv)
                    (declare (ignore dv))
                    (let ((tbl (gethash tname tables))
                          (snap (gethash tname heap-tab)))
                      (when tbl
                        (let ((cur-seqs (asql-table-serial-seqs tbl)))
                          (if snap
                              (unless (%serial-seqs-same-p cur-seqs (hs-serial-seqs snap))
                                (setq serial-changed-p t)
                                (push (cons snap (%copy-serial-seqs cur-seqs))
                                      serial-changed-snaps))
                              (when cur-seqs
                                (setq serial-changed-p t)))))))
                  dirty-tables)
                 (let* ((catalog-changed (or changed-layouts
                                             changed-roots
                                             serial-changed-p))
                        (meta-changed (or (not (eql (asql.storage::pg-n-pages pager) n-pages))
                                        (not (eql (asql.storage::pg-free-head pager) free-head))))
                      (new-heaps (when catalog-changed
                                   (let ((ht (make-hash-table :test 'equal)))
                                     (maphash (lambda (k v) (setf (gethash k ht) v)) layout)
                                     (dolist (p changed-layouts)
                                       (setf (gethash (car p) ht) (cdr p)))
                                     ht)))
                      (new-roots (when catalog-changed
                                   (let ((ht (make-hash-table :test 'equal)))
                                     (maphash (lambda (k v) (setf (gethash k ht) v)) roots)
                                     (dolist (p changed-roots)
                                       (setf (gethash (car p) ht) (cdr p)))
                                     ht))))
                 (if catalog-changed
                     (progn
                       (asql.storage::heap-free-chain pager (asql.storage::pg-catalog-root pager))
                       (asql.storage::catalog-write pager (db->catalog db new-heaps new-roots))
                       (asql.storage::pager-flush-all pager))
                     (let ((frames (asql.storage::pg-frames pager)))
                       (dotimes (fi (length frames))
                         (let ((df (aref frames fi)))
                           (when (and df (asql.storage::bframe-page-id df)
                                      (asql.storage::bframe-dirty df))
                             (let ((rec (%fast-stage-frame pager df)))
                               (when rec (push rec recyclable))))))
                       (when meta-changed
                         (asql.storage::%pager-write-meta pager))))
                 (commit-tx tm)
                 ;; Publish all in-memory state immediately after commit-tx (before
                 ;; non-WAL fsync or staging buffer recycling) so a post-commit error
                 ;; cannot leave layout/roots/index-entries/dirty flags stale.
                 (dolist (entry pending-ix-entries)
                   (let ((ix (first entry)))
                     (when (asql-index-entries ix)
                       (push (cons (second entry) (third entry))
                             (asql-index-entries ix)))))
                 (dolist (plan plans)
                   (let ((snap (second plan))
                         (appends (sixth plan))
                         (rows (seventh plan))
                         (same-spine (eighth plan)))
                     (when (or appends (not same-spine))
                       (setf (hs-cell-idx snap) nil))
                     (unless same-spine
                       (setf (hs-rows-head snap) rows))))
                 (when catalog-changed
                   (setf (asql-db-layout db) new-heaps
                         (asql-db-btree-roots db) new-roots)
                   (dolist (sc serial-changed-snaps)
                     (setf (hs-serial-seqs (car sc)) (cdr sc))))
                 (when (or catalog-changed meta-changed)
                   (let ((new-cat (asql.storage::pg-catalog-root pager))
                         (new-np (asql.storage::pg-n-pages pager))
                         (new-fh (asql.storage::pg-free-head pager)))
                     (maphash (lambda (k snap)
                                (declare (ignore k))
                                (when snap
                                  (setf (hs-catalog-root snap) new-cat
                                        (hs-n-pages snap) new-np
                                        (hs-free-head snap) new-fh)))
                              heap-tab)))
                 (setf (asql-db-persist-valid db) t)
                 (db-clear-dirty db)
                 (setq ok t)
                 (when (null wal)
                   (asql.storage::pager-fsync-file pager))
                 (when recyclable
                   (let ((ctab (asql.storage::pg-committed-staging pager)))
                     (dolist (rec recyclable)
                       (let ((rpid (car rec))
                             (old-buf (cdr rec)))
                         (when (or (null ctab)
                                   (not (eq old-buf (gethash rpid ctab))))
                           (%push-stage-buf old-buf)))))))))
          (unless ok
            (%clear-heap-snaps pager)))
        ok))))

(defun persist-db-incremental (db pager)
  "Publish only what changed since the last persist: the dirty tables get a
fresh heap (their old chain is recycled onto the free list), the indexes built
over those tables get a fresh B+tree, the catalog chain is rewritten, and every
untouched heap/B+tree page is left exactly as it is.
For small in-place UPDATEs that keep row count and fit in existing slots, patches
only the modified heap page(s) directly without rebuilding the table or catalog."
  (let* ((layout (asql-db-layout db))
         (roots (asql-db-btree-roots db))
         (dirty-tables (asql-db-dirty-tables db))
         (dirty-indexes (asql-db-dirty-indexes db)))
    (when (%persist-try-dirty-rows-fast db pager layout roots dirty-tables dirty-indexes)
      (return-from persist-db-incremental t))
    (when (%persist-try-incr-append-fast db pager layout roots dirty-tables dirty-indexes)
      (return-from persist-db-incremental t))
    (let ((names (sorted-hash-keys (asql-db-tables db)))
          (inames (if (> (hash-table-count (asql-db-indexes db)) 0)
                      (sorted-hash-keys (asql-db-indexes db))
                      nil)))
      (when (%persist-try-inplace-fast db pager layout roots dirty-tables dirty-indexes names inames)
        (return-from persist-db-incremental t))
    (let ((new-heaps (make-hash-table :test 'equal))
          (new-roots (make-hash-table :test 'equal))
          (rowids (make-hash-table :test 'equal))
          (rebuild (make-hash-table :test 'equal))
          (built-snaps nil)
          (ok nil))
      (unwind-protect
           (progn
             ;; a table needs a fresh heap when its rows changed, when it has no page
             ;; mapping yet, or when one of its indexes needs a rebuild anyway
             (dolist (iname inames)
               (let ((ix (gethash iname (asql-db-indexes db))))
                 (when (or (gethash iname dirty-indexes)
                           (null (gethash iname roots)))
                   (setf (gethash (asql-index-table ix) rebuild) t))))
             (dolist (name names)
               (when (or (gethash name dirty-tables)
                         (null (gethash name layout)))
                 (setf (gethash name rebuild) t)))
             ;; 1. heaps: rebuild the dirty ones, re-attach the rest
             (dolist (name names)
               (let* ((tbl (gethash name (asql-db-tables db)))
                      (old (gethash name layout)))
                 (if (gethash name rebuild)
                     (progn
                       (when old
                         (asql.storage::heap-free-chain pager (car old)))
                       (multiple-value-bind (first-pid last-pid ids snap)
                           (%fast-heap-build pager (asql-table-rows tbl) t)
                         (let ((pair (cons first-pid last-pid)))
                           (setf (gethash name new-heaps) pair
                                 (gethash name rowids) ids)
                           (when snap
                             (setf (hs-layout snap) pair
                                   (hs-serial-seqs snap) (%copy-serial-seqs (asql-table-serial-seqs tbl)))
                             (push (cons name snap) built-snaps)))))
                     (setf (gethash name new-heaps) old))))
             ;; 2. indexes: rebuild those over a rebuilt table, reuse every other root
             (dolist (iname inames)
               (let* ((ix (gethash iname (asql-db-indexes db)))
                      (tname (asql-index-table ix))
                      (tbl (find-table db tname)))
                 (if (or (gethash tname rebuild)
                         (gethash iname dirty-indexes))
                     (multiple-value-bind (entries all-int1)
                         (if (and tbl (null (asql-index-key-exprs ix)))
                             (%fast-index-entries-for ix tbl (gethash tname rowids))
                             (values nil nil))
                       (let ((old-root (gethash iname roots)))
                         (when old-root
                           (asql.storage::btree-free-tree pager old-root))
                         (multiple-value-bind (new-root sorted-entries)
                             (%fast-btree-build pager entries all-int1)
                           (when tbl (setf (asql-index-entries ix) sorted-entries))
                           (setf (gethash iname new-roots) new-root))))
                     (setf (gethash iname new-roots) (gethash iname roots)))))
             ;; 3. recycle the old catalog chain and lay down the new one
             (asql.storage::heap-free-chain pager (asql.storage::pg-catalog-root pager))
             (asql.storage::catalog-write pager (db->catalog db new-heaps new-roots))
             (pager-flush-all pager)
             ;; 4. durably publish (only changed pages are logged and rewritten)
             (commit-tx (asql-db-txm db))
             (setf (asql-db-layout db) new-heaps
                   (asql-db-btree-roots db) new-roots
                   (asql-db-persist-valid db) t)
             ;; Refresh cached snaps for rebuilt tables; update metadata on untouched ones.
             (let ((tab (gethash pager *persist-heap-cache*))
                   (cat-root (asql.storage::pg-catalog-root pager))
                   (n-pages (asql.storage::pg-n-pages pager))
                   (free-head (asql.storage::pg-free-head pager)))
               (when tab
                 (dolist (name names)
                   (let ((snap (gethash name tab)))
                     (cond
                       ((gethash name rebuild) (remhash name tab))
                       (snap
                        (let ((tbl (gethash name (asql-db-tables db))))
                          (setf (hs-catalog-root snap) cat-root
                                (hs-n-pages snap) n-pages
                                (hs-free-head snap) free-head
                                (hs-serial-seqs snap)
                                (when tbl (%copy-serial-seqs (asql-table-serial-seqs tbl)))))))))))
             (%store-heap-snaps pager built-snaps)
             (db-clear-dirty db)
             (setq ok t))
        (unless ok
          (%clear-heap-snaps pager)))
      ok))))

(defun db-incremental-capable-p (db)
  "T when DB owns the incremental-persistence bookkeeping: the dirty mark sets,
the on-disk page layout and the B+tree roots.  A per-connection view built by
the pgwire server only shares the catalog and the pager, so it has no baseline
of its own and must always republish the whole image."
  (and (asql-db-dirty-tables db)
       (asql-db-dirty-indexes db)
       (asql-db-layout db)
       (asql-db-btree-roots db)))

(defun db-end-empty-tx (db)
  "Close DB's open transaction manager without publishing any page.  A COMMIT
that changed nothing still has to end its transaction, otherwise the next BEGIN
would be refused as nested."
  (let ((tm (asql-db-txm db)))
    (when (and tm (asql.wal::tx-manager-active tm))
      (commit-tx tm)))
  (values))

(defvar *tier-b-wal-autocheckpoint-bound* nil)
(defvar *tier-b-journal-size-limit-bound* nil)

(defun %db-wal-checkpoint-bytes (db)
  "Byte threshold from PRAGMA wal_autocheckpoint (pages * 4096; 0 disables),
or NIL when Tier-B PRAGMAs are not loaded."
  (when (or *tier-b-wal-autocheckpoint-bound*
            (when (fboundp 'tier-b-wal-autocheckpoint)
              (setq *tier-b-wal-autocheckpoint-bound* t)))
    (let ((pages (funcall 'tier-b-wal-autocheckpoint db)))
      (when (integerp pages)
        (if (<= pages 0) 0 (* pages 4096))))))

(defun %db-wal-retire-bytes (db)
  "Byte limit from PRAGMA journal_size_limit when non-negative, else NIL
so *WAL-RETIRE-BYTES* continues to govern log retirement."
  (when (or *tier-b-journal-size-limit-bound*
            (when (fboundp 'tier-b-journal-size-limit)
              (setq *tier-b-journal-size-limit-bound* t)))
    (let ((lim (funcall 'tier-b-journal-size-limit db)))
      (when (and (integerp lim) (>= lim 0))
        lim))))

(defun persist-db (db)
  "Publish DB's state to the database file.  Only the tables, indexes and pages
that actually changed since the last commit are rebuilt, WAL-logged and written
back; a schema change (or a database without a prior page mapping) still
rebuilds the whole image.  A statement that changed nothing writes nothing."
  (let ((pager (asql-db-pager db)))
    (when pager
      (let ((asql.wal::*wal-checkpoint-bytes-override* (%db-wal-checkpoint-bytes db))
            (asql.wal::*wal-retire-bytes-override* (%db-wal-retire-bytes db)))
        (handler-case
            (cond
              ((or (asql-db-schema-dirty db)
                   (not (asql-db-persist-valid db))
                   (not (db-incremental-capable-p db)))
               (persist-db-full db pager))
              ((not (db-dirty-p db))
               ;; nothing changed since the last commit: no page is rewritten, no
               ;; log record appended and nothing is fsynced -- but the open
               ;; transaction still ends here.
               (db-end-empty-tx db)
               nil)
              (t (persist-db-incremental db pager)))
          (asql-error (e) (error e))
          (error (e)
            (error 'io-error :message (format nil "persistence failed: ~A" e))))))))



(defun maybe-persist (db)
  "Publish the in-memory state when the database is file-backed and autocommit.
A :memory: database has nothing to publish, but an autocommit statement still
ends any transaction the statement opened.  A pgwire session view publishes
through the shared database so the whole server keeps one durable baseline."
  (when (not (asql-db-tx-active db))
    (let ((shared (asql-db-shared db)))
      (cond
        (shared
         (when (asql-db-pager shared)
           (persist-db shared)))
        ((asql-db-pager db)
         (persist-db db))
        (t
         (db-end-empty-tx db)))))
  (values))

