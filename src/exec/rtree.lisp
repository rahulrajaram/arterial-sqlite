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
    ((sql-null-p val) 0.0d0)
    ((numberp val)
     (if i32p
         (truncate val)
         (float val 1.0d0)))
    (t (let ((num (sql-to-number val)))
         (if i32p (truncate num) (float num 1.0d0))))))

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
