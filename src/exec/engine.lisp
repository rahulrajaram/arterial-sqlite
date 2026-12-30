(in-package #:asql.exec)
;;; Embedded DB handle, catalog and statement execution (M1)
;;;
;;; In-memory catalog: tables (column defs + row vectors) and index metadata.
;;; Transactions are implemented with whole-table undo snapshots.

;;;; ---------------------------------------------------------------------------
;;;; Catalog structures
;;;; ---------------------------------------------------------------------------

(defstruct colinfo name type not-null primary-key unique default)
(defstruct asql-table name columns rows)      ; columns: vector of colinfo, rows: list of vectors
(defstruct asql-index name table columns unique)
(defstruct exec-result columns rows tag command-p)
(defstruct snapshot tables indexes)

(defun result-columns (r) (exec-result-columns r))
(defun result-rows (r) (exec-result-rows r))
(defun result-tag (r) (exec-result-tag r))
(defun result-command-p (r) (exec-result-command-p r))

(defstruct (asql-db (:constructor %make-asql-db))
  path
  (tables nil)
  (indexes nil)
  (tx-active nil)
  (tx-snapshot nil)
  (savepoints nil))

;;;; ---------------------------------------------------------------------------
;;;; Open / close
;;;; ---------------------------------------------------------------------------

(defun open-db (&optional path)
  "Open an embedded database handle.  PATH is \":memory:\" or a file path."
  (%make-asql-db :path (or path :memory)
                 :tables (make-hash-table :test 'equal)
                 :indexes (make-hash-table :test 'equal)))

(defun close-db (db)
  (when db
    (setf (asql-db-tx-active db) nil
          (asql-db-savepoints db) nil))
  (values))

(defun find-table (db name)
  (gethash name (asql-db-tables db)))

(defun require-table (db name)
  (or (find-table db name)
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: ~A" name))))

;;;; ---------------------------------------------------------------------------
;;;; Constraint validation
;;;; ---------------------------------------------------------------------------

(defun validate-rows (tbl rows)
  "Validate NOT NULL / PRIMARY KEY / UNIQUE constraints for ROWS of TBL."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols)))
    (dolist (r rows)
      (dotimes (i ncols)
        (let ((c (aref cols i)))
          (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
            (error 'sql-runtime-error :code "23502"
                   :message (format nil "NOT NULL constraint failed: ~A.~A"
                                    (asql-table-name tbl) (colinfo-name c)))))))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (when (or (colinfo-primary-key c) (colinfo-unique c))
          (let ((seen (make-hash-table :test 'equal)))
            (dolist (r rows)
              (let ((v (aref r i)))
                (unless (sql-null-p v)
                  (let ((k (sql-value-key v)))
                    (when (nth-value 1 (gethash k seen))
                      (error 'sql-runtime-error :code "23505"
                             :message (format nil "UNIQUE constraint failed: ~A.~A"
                                              (asql-table-name tbl) (colinfo-name c))))
                    (setf (gethash k seen) t))))))))))
  t)

(defun table-col-names (tbl)
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (out nil))
    (do ((i (1- n) (1- i)))
        ((< i 0) out)
      (push (colinfo-name (aref cols i)) out))))

(defun make-default-row (tbl db params)
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (row (make-array n :initial-element +sql-null+))
         (ec (make-ectx :frame (make-rowframe :groups nil) :db db :params params)))
    (dotimes (i n row)
      (let ((d (colinfo-default (aref cols i))))
        (when d (setf (aref row i) (eval-expr d ec)))))))

;;;; ---------------------------------------------------------------------------
;;;; Snapshots (transaction undo)
;;;; ---------------------------------------------------------------------------

(defun copy-db-tables (db)
  (let ((out nil))
    (maphash (lambda (k v)
               (push (cons k (make-asql-table
                              :name (asql-table-name v)
                              :columns (asql-table-columns v)
                              :rows (copy-list (asql-table-rows v))))
                     out))
             (asql-db-tables db))
    out))

(defun copy-db-indexes (db)
  (let ((new (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k new) v)) (asql-db-indexes db))
    new))

(defun take-snapshot (db)
  (make-snapshot :tables (copy-db-tables db) :indexes (copy-db-indexes db)))

(defun restore-snapshot (db snap)
  (let ((new (make-hash-table :test 'equal)))
    (dolist (p (snapshot-tables snap))
      (setf (gethash (car p) new)
            (make-asql-table :name (asql-table-name (cdr p))
                             :columns (asql-table-columns (cdr p))
                             :rows (copy-list (asql-table-rows (cdr p))))))
    (setf (asql-db-tables db) new)
    (setf (asql-db-indexes db) (copy-db-indexes-of (snapshot-indexes snap))))
  (values))

(defun copy-db-indexes-of (ht)
  (let ((new (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k new) v)) ht)
    new))

;;;; ---------------------------------------------------------------------------
;;;; DDL
;;;; ---------------------------------------------------------------------------

(defun exec-create-table (db stmt)
  (let ((name (stmt-create-table-name stmt)))
    (when (find-table db name)
      (if (stmt-create-table-if-not-exists stmt)
          (return-from exec-create-table
            (make-exec-result :command-p t :tag "CREATE TABLE"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name))))
    (let ((defs (stmt-create-table-columns stmt))
          (infos nil)
          (seen (make-hash-table :test 'equal)))
      (dolist (cd defs)
        (let ((cn (col-def-name cd)))
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          (push (make-colinfo :name cn
                              :type (col-def-type cd)
                              :not-null (col-def-not-null cd)
                              :primary-key (col-def-primary-key cd)
                              :unique (col-def-unique cd)
                              :default (col-def-default cd))
                infos)))
      (setf (gethash name (asql-db-tables db))
            (make-asql-table :name name
                             :columns (coerce (nreverse infos) 'vector)
                             :rows nil))
      (make-exec-result :command-p t :tag "CREATE TABLE"))))

(defun exec-drop-table (db stmt)
  (let ((name (stmt-drop-table-name stmt)))
    (cond ((find-table db name)
           (remhash name (asql-db-tables db))
           ;; drop dependent indexes
           (let ((dead nil))
             (maphash (lambda (k v)
                        (when (string= (asql-index-table v) name) (push k dead)))
                      (asql-db-indexes db))
             (dolist (k dead) (remhash k (asql-db-indexes db))))
           (make-exec-result :command-p t :tag "DROP TABLE"))
          ((stmt-drop-table-if-exists stmt)
           (make-exec-result :command-p t :tag "DROP TABLE"))
          (t (error 'sql-runtime-error :code "42P01"
                    :message (format nil "no such table: ~A" name))))))

(defun exec-create-index (db stmt)
  (let ((iname (stmt-create-index-name stmt))
        (tname (stmt-create-index-table stmt)))
    (when (nth-value 1 (gethash iname (asql-db-indexes db)))
      (if (stmt-create-index-if-not-exists stmt)
          (return-from exec-create-index
            (make-exec-result :command-p t :tag "CREATE INDEX"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "index ~A already exists" iname))))
    (let* ((tbl (require-table db tname))
           (cnames (table-col-names tbl)))
      (dolist (c (stmt-create-index-columns stmt))
        (unless (member c cnames :test #'string=)
          (error 'sql-runtime-error :code "42703"
                 :message (format nil "no such column: ~A" c))))
      (setf (gethash iname (asql-db-indexes db))
            (make-asql-index :name iname :table tname
                             :columns (stmt-create-index-columns stmt)
                             :unique (stmt-create-index-unique stmt)))
      (make-exec-result :command-p t :tag "CREATE INDEX"))))

(defun exec-drop-index (db stmt)
  (let ((iname (stmt-drop-index-name stmt)))
    (cond ((nth-value 1 (gethash iname (asql-db-indexes db)))
           (remhash iname (asql-db-indexes db))
           (make-exec-result :command-p t :tag "DROP INDEX"))
          ((stmt-drop-index-if-exists stmt)
           (make-exec-result :command-p t :tag "DROP INDEX"))
          (t (error 'sql-runtime-error :code "42704"
                    :message (format nil "no such index: ~A" iname))))))

;;;; ---------------------------------------------------------------------------
;;;; DML
;;;; ---------------------------------------------------------------------------

(defun eval-row-values (exprs ec)
  (let ((out nil))
    (dolist (e exprs (nreverse out))
      (push (eval-expr e ec) out))))

(defun exec-insert (db stmt params)
  (let* ((name (stmt-insert-table stmt))
         (tbl (require-table db name))
         (cols (asql-table-columns tbl))
         (ncols (length cols))
         (cnames (table-col-names tbl))
         (stmt-cols (stmt-insert-columns stmt))
         (idxs (if stmt-cols
                   (mapcar (lambda (cn)
                             (let ((pos (position cn cnames :test #'string=)))
                               (unless pos
                                 (error 'sql-runtime-error :code "42703"
                                        :message (format nil "no such column: ~A" cn)))
                               pos))
                           stmt-cols)
                   (let ((l nil)) (dotimes (i ncols (nreverse l)) (push i l)))))
         (new-rows nil))
    (cond
      ((stmt-insert-rows stmt)
       (let ((ec (make-ectx :frame (make-rowframe :groups nil) :db db :params params)))
         (dolist (rexprs (stmt-insert-rows stmt))
           (unless (= (length rexprs) (length idxs))
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "INSERT has ~D values for ~D columns"
                                     (length rexprs) (length idxs))))
           (let ((vals (eval-row-values rexprs ec))
                 (row (make-default-row tbl db params)))
             (do ((is idxs (cdr is))
                  (vs vals (cdr vs)))
                 ((null is))
               (setf (aref row (car is)) (car vs)))
             (push row new-rows)))))
      ((stmt-insert-query stmt)
       (multiple-value-bind (qcols qrows)
           (exec-select (stmt-insert-query stmt) db params nil)
         (declare (ignore qcols))
         (dolist (r qrows)
           (unless (= (length r) (length idxs))
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "INSERT has ~D values for ~D columns"
                                     (length r) (length idxs))))
           (let ((row (make-default-row tbl db params)))
             (do ((is idxs (cdr is))
                  (i 0 (1+ i)))
                 ((null is))
               (setf (aref row (car is)) (aref r i)))
             (push row new-rows)))))
      (t (error 'sql-syntax-error :message "INSERT requires VALUES or SELECT")))
    (setq new-rows (nreverse new-rows))
    (let ((all (append (asql-table-rows tbl) new-rows)))
      (validate-rows tbl all)
      (setf (asql-table-rows tbl) all))
    (make-exec-result :command-p t :tag (format nil "INSERT 0 ~D" (length new-rows)))))

(defun exec-update (db stmt params)
  (let* ((tname (stmt-update-table stmt))
         (tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (cnames (table-col-names tbl))
         (alias (or (stmt-update-alias stmt) tname))
         (groups (list (cons alias (coerce cnames 'vector))))
         (sets (stmt-update-sets stmt))
         (where (stmt-update-where stmt))
         (new-rows nil)
         (count 0))
    ;; resolve target columns eagerly
    (let ((resolved
           (mapcar (lambda (s)
                     (let ((pos (position (car s) cnames :test #'string=)))
                       (unless pos
                         (error 'sql-runtime-error :code "42703"
                                :message (format nil "no such column: ~A" (car s))))
                       (cons pos (cdr s))))
                   sets)))
      (dolist (r (asql-table-rows tbl))
        (let* ((frame (row->frame groups r))
               (ec (make-ectx :frame frame :outers nil :db db :params params)))
          (if (or (null where) (sql-truthy-p (eval-expr where ec)))
              (let ((nr (vec-copy r)))
                (dolist (s resolved)
                  (setf (aref nr (car s)) (eval-expr (cdr s) ec)))
                (incf count)
                (push nr new-rows))
              (push r new-rows)))))
    (setq new-rows (nreverse new-rows))
    (validate-rows tbl new-rows)
    (setf (asql-table-rows tbl) new-rows)
    (make-exec-result :command-p t :tag (format nil "UPDATE ~D" count))))

(defun exec-delete (db stmt params)
  (let* ((tname (stmt-delete-table stmt))
         (tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (cnames (table-col-names tbl))
         (alias (or (stmt-delete-alias stmt) tname))
         (groups (list (cons alias (coerce cnames 'vector))))
         (where (stmt-delete-where stmt))
         (new-rows nil)
         (count 0))
    (dolist (r (asql-table-rows tbl))
      (let* ((frame (row->frame groups r))
             (ec (make-ectx :frame frame :outers nil :db db :params params)))
        (if (or (null where) (sql-truthy-p (eval-expr where ec)))
            (incf count)
            (push r new-rows))))
    (setf (asql-table-rows tbl) (nreverse new-rows))
    (make-exec-result :command-p t :tag (format nil "DELETE ~D" count))))

;;;; ---------------------------------------------------------------------------
;;;; Transactions
;;;; ---------------------------------------------------------------------------

(defun exec-begin (db)
  (when (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25001"
           :message "cannot start a transaction within a transaction"))
  (setf (asql-db-tx-active db) t
        (asql-db-tx-snapshot db) (take-snapshot db)
        (asql-db-savepoints db) nil)
  (make-exec-result :command-p t :tag "BEGIN"))

(defun exec-commit (db)
  (unless (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25P01"
           :message "cannot commit - no transaction is active"))
  (setf (asql-db-tx-active db) nil
        (asql-db-tx-snapshot db) nil
        (asql-db-savepoints db) nil)
  (make-exec-result :command-p t :tag "COMMIT"))

(defun exec-rollback (db)
  (unless (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25P01"
           :message "cannot rollback - no transaction is active"))
  (restore-snapshot db (asql-db-tx-snapshot db))
  (setf (asql-db-tx-active db) nil
        (asql-db-tx-snapshot db) nil
        (asql-db-savepoints db) nil)
  (make-exec-result :command-p t :tag "ROLLBACK"))

(defun exec-savepoint (db name)
  (unless (asql-db-tx-active db)
    (setf (asql-db-tx-active db) t
          (asql-db-tx-snapshot db) (take-snapshot db)))
  (push (cons name (take-snapshot db)) (asql-db-savepoints db))
  (make-exec-result :command-p t :tag "SAVEPOINT"))

(defun find-savepoint (db name)
  (dolist (sp (asql-db-savepoints db))
    (when (string= (car sp) name) (return sp))))

(defun exec-release (db name)
  (unless (find-savepoint db name)
    (error 'sql-runtime-error :code "3B001"
           :message (format nil "no such savepoint: ~A" name)))
  ;; drop NAME and every savepoint created after it
  (setf (asql-db-savepoints db)
        (cdr (member name (asql-db-savepoints db) :key #'car :test #'string=)))
  (make-exec-result :command-p t :tag "RELEASE"))

(defun exec-rollback-to (db name)
  (let ((sp (find-savepoint db name)))
    (unless sp
      (error 'sql-runtime-error :code "3B001"
             :message (format nil "no such savepoint: ~A" name)))
    (restore-snapshot db (cdr sp))
    ;; discard savepoints created after SP, keep SP itself
    (setf (asql-db-savepoints db)
          (member name (asql-db-savepoints db) :key #'car :test #'string=)))
  (make-exec-result :command-p t :tag "ROLLBACK"))

;;;; ---------------------------------------------------------------------------
;;;; Statement dispatch
;;;; ---------------------------------------------------------------------------

(defun exec-statement (db stmt params)
  (let ((pv (cond ((null params) nil)
                  ((vectorp params) params)
                  (t (coerce params 'vector)))))
    (cond
      ((stmt-select-p stmt)
       (multiple-value-bind (cols rows) (exec-select stmt db pv nil)
         (make-exec-result :columns (vec-to-list cols)
                           :rows (mapcar (lambda (r) (vec-to-list r)) rows)
                           :command-p nil
                           :tag (format nil "SELECT ~D" (length rows)))))
      ((stmt-insert-p stmt) (exec-insert db stmt pv))
      ((stmt-update-p stmt) (exec-update db stmt pv))
      ((stmt-delete-p stmt) (exec-delete db stmt pv))
      ((stmt-create-table-p stmt) (exec-create-table db stmt))
      ((stmt-drop-table-p stmt) (exec-drop-table db stmt))
      ((stmt-create-index-p stmt) (exec-create-index db stmt))
      ((stmt-drop-index-p stmt) (exec-drop-index db stmt))
      ((stmt-begin-p stmt) (exec-begin db))
      ((stmt-commit-p stmt) (exec-commit db))
      ((stmt-rollback-p stmt) (exec-rollback db))
      ((stmt-rollback-to-p stmt) (exec-rollback-to db (stmt-rollback-to-name stmt)))
      ((stmt-savepoint-p stmt) (exec-savepoint db (stmt-savepoint-name stmt)))
      ((stmt-release-p stmt) (exec-release db (stmt-release-name stmt)))
      (t (error 'sql-unsupported-error
                :message (format nil "unsupported statement ~S" stmt))))))

(defun exec-statement-safe (db stmt params)
  "exec-statement with a safety net: no non-ASQL condition escapes."
  (handler-case (exec-statement db stmt params)
    (asql-error (e) (error e))
    (error (e)
      (error 'sql-runtime-error :message (format nil "~A" e)))))

(defun execute-sql (db sql &optional params)
  "Execute SQL text (one or more statements); return the last statement's result."
  (let ((stmts (parse-sql-all sql)))
    (if (null stmts)
        (make-exec-result :command-p t :tag "")
        (let ((res nil))
          (dolist (s stmts res)
            (setq res (exec-statement-safe db s params)))))))

(defun execute-sql-multi (db sql &optional params)
  "Execute SQL text; return the list of per-statement results."
  (mapcar (lambda (s) (exec-statement-safe db s params))
          (parse-sql-all sql)))

(defun execute-sql-params (db sql params)
  "Execute SQL with $1..$n parameter values; return the last result."
  (execute-sql db sql (when params (coerce params 'vector))))
