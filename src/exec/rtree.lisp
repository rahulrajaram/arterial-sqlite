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
