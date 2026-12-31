(in-package #:asql.exec)

;;;; ===========================================================================
;;;; P1-DDL-CORE: views, TEMP tables, AUTOINCREMENT, composite UNIQUE,
;;;; partial indexes.  Later definitions intentionally replace the earlier
;;;; versions in this file (CL top-level function redefinition).
;;;; ===========================================================================

(defvar *view-stack* nil)
(defparameter *max-view-depth* 64)

(defun unique-constraint-columns (tbl)
  (let* ((cols (asql-table-columns tbl))
         (cnames (table-col-names tbl))
         (n (length cols))
         (pk nil)
         (out nil))
    (dotimes (i n)
      (let ((c (aref cols i)))
        (when (colinfo-primary-key c)
          (push (cons (if (> (colinfo-pk-ordinal c) 0) (colinfo-pk-ordinal c) 1) i) pk))
        (when (colinfo-unique c) (push (list i) out))))
    (when pk (push (mapcar #'cdr (sort pk #'< :key #'car)) out))
    (dolist (uc (asql-table-uniques tbl))
      (let ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) uc)))
        (when (every #'integerp idxs) (push idxs out))))
    (nreverse out)))

(defun table-indexes (db tbl)
  (let* ((key (asql-table-name tbl))
         (temp (table-temp-p db tbl))
         (ih (if temp (db-temp-indexes db) (db-index-hash-for-table db key)))
         (out nil))
    (when (and ih (> (hash-table-count ih) 0))
      (maphash (lambda (k v) (declare (ignore k))
                 (when (string= (asql-index-table v) key) (push v out)))
               ih))
    out))

(defun index-positions (ix tbl)
  (let ((cnames (table-col-names tbl)))
    (mapcar (lambda (cn) (position cn cnames :test #'string=))
            (asql-index-columns ix))))

(defun index-predicate-matches-p (ix tbl row db params)
  (let ((pred (asql-index-predicate ix)))
    (if (null pred)
        t
        (let* ((groups (list (cons (base-table-name (asql-table-name tbl))
                                   (table-col-name-vec tbl))))
               (ec (make-ectx :frame (row->frame groups row) :db db :params params)))
          (sql-truthy-p (eval-expr pred ec))))))

(defconstant +sqlite-max-rowid+ 9223372036854775807)

(defun index-key-expr-collation (e tbl db)
  "Collation name governing index key expression E on TBL."
  (cond ((collate-expr-p e) (collate-expr-collation e))
        ((col-expr-p e)
         (let* ((cols (asql-table-columns tbl))
                (pos (position (col-expr-name e) (table-col-names tbl) :test #'string=)))
           (if pos
               (or (colinfo-collation (aref cols pos)) "BINARY")
               (or (expr-collation-name e db) "BINARY"))))
        (t "BINARY")))

(defun index-key-tuple (row positions &optional cols)
  (let ((out nil))
    (dolist (p positions (nreverse out))
      (let ((v (aref row p)))
        (when (sql-null-p v) (return-from index-key-tuple :null))
        (let ((coll (and cols (colinfo-collation (aref cols p)))))
          (push (if coll (sql-collate-key v coll) (sql-value-key v)) out))))))

(defun index-eval-key-tuple (ix tbl row db params)
  "Evaluate index IX's key tuple on ROW, respecting expression keys and
collation (NOCASE / RTRIM / BINARY).  Returns :NULL if any key part is NULL."
  (let ((kexprs (asql-index-key-exprs ix)))
    (if kexprs
        (let* ((cnamev (table-col-name-vec tbl))
               (bname (base-table-name (asql-table-name tbl)))
               (ec (make-ectx :frame (row->frame (list (cons bname cnamev)) row)
                              :db db :params params))
               (out nil))
          (dolist (e kexprs (nreverse out))
            (let ((v (eval-expr e ec)))
              (when (sql-null-p v) (return-from index-eval-key-tuple :null))
              (push (sql-collate-key v (index-key-expr-collation e tbl db)) out))))
        (let ((positions (index-positions ix tbl)))
          (if (and positions (every #'integerp positions))
              (index-key-tuple row positions (asql-table-columns tbl))
              :null)))))

(defun unique-index-violation-message (ix tbl)
  (if (asql-index-key-exprs ix)
      (format nil "UNIQUE constraint failed: index '~A'" (asql-index-name ix))
      (let ((acc nil))
        (dolist (cn (asql-index-columns ix))
          (push (concatenate 'string (asql-table-name tbl) "." cn) acc))
        (format nil "UNIQUE constraint failed: ~{~A~^, ~}" (nreverse acc)))))

(defun validate-unique-index-on-rows (ix tbl rows db params)
  (when (asql-index-unique ix)
    (let ((seen (make-hash-table :test 'equal)))
      (dolist (r rows)
        (when (index-predicate-matches-p ix tbl r db params)
          (let ((k (index-eval-key-tuple ix tbl r db params)))
            (unless (eq k :null)
              (when (nth-value 1 (gethash k seen))
                (error 'sql-runtime-error :code "23505"
                       :message (unique-index-violation-message ix tbl)))
              (setf (gethash k seen) t)))))))
  t)

(defun row-unique-index-violation (tbl row others db params)
  (dolist (ix (table-indexes db tbl))
    (when (and (asql-index-unique ix)
               (index-predicate-matches-p ix tbl row db params))
      (let ((k (index-eval-key-tuple ix tbl row db params)))
        (unless (eq k :null)
          (dolist (r others)
            (when (and (not (eq r row))
                       (index-predicate-matches-p ix tbl r db params)
                       (equal k (index-eval-key-tuple ix tbl r db params)))
              (return-from row-unique-index-violation
                (cons "23505" (unique-index-violation-message ix tbl)))))))))
  nil)

(defun validate-unique-indexes (tbl rows db params)
  (dolist (ix (table-indexes db tbl))
    (validate-unique-index-on-rows ix tbl rows db params))
  t)

(defun check-partial-index-predicate (expr)
  (when expr
    (let ((bad nil))
      (walk-expr
       (lambda (x)
         (cond ((or (asql.sql::in-expr-p x) (asql.sql::exists-expr-p x)
                    (asql.sql::subquery-expr-p x))
                (setq bad "subqueries"))
               ((asql.sql::func-expr-p x)
                (let ((nm (string-downcase (asql.sql::func-expr-name x))))
                  (when (member nm '("random" "randomblob" "changes" "last_insert_rowid"
                                     "total_changes" "sqlite_version" "current_timestamp"
                                     "current_date" "current_time")
                                :test #'string=)
                    (setq bad nm))
                  (when (member nm '("date" "time" "datetime" "julianday" "strftime")
                                :test #'string=)
                    (dolist (a (asql.sql::func-expr-args x))
                      (when (and (asql.sql::lit-expr-p a)
                                 (stringp (asql.sql::lit-expr-value a))
                                 (string-equal (asql.sql::lit-expr-value a) "now"))
                        (setq bad nm))))))))
       expr)
      (when bad
        (error 'sql-unsupported-error
               :message (format nil "non-deterministic partial index predicate (~A) is not supported" bad))))))

(defun relation-resolve (db schema name)
  (let* ((s (and schema (string-downcase schema)))
         (allow-temp (or (null s) (string= s "temp")))
         (allow-main (or (null s) (string= s "main") (string= s "public")))
         (attached-p (and s (not allow-temp) (not allow-main)
                          (attached-schema db s)))
         (tt (and allow-temp (gethash name (db-temp-tables db))))
         (tv (and allow-temp (gethash name (db-temp-views db))))
         (mv (and allow-main (gethash name (db-main-views db))))
         (mt (cond (allow-main (and db (find-table db name)))
                   (attached-p (and db (find-table db (concatenate 'string s "." name))))
                   (t nil))))
    (cond (tt (values :table tt))
          (tv (values :view tv))
          (mv (values :view mv))
          (mt (values :table mt))
          (t (values nil nil)))))

(defun expand-view-source (db view alias params)
  (when (member (asql-view-name view) *view-stack* :test #'string=)
    (error 'sql-runtime-error :code "42P17"
           :message (format nil "view ~A is circularly defined" (asql-view-name view))))
  (when (>= (length *view-stack*) *max-view-depth*)
    (error 'sql-runtime-error :code "42P17"
           :message (format nil "view ~A nesting is too deep" (asql-view-name view))))
  (let* ((*view-stack* (cons (asql-view-name view) *view-stack*))
         (q (view-parse-query view))
         (vcols (asql-view-columns view)))
    (multiple-value-bind (cols rows) (exec-select q db params nil)
      (when vcols
        (unless (= (length vcols) (length cols))
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "expected ~D columns for '~A' but got ~D"
                                  (length vcols) (asql-view-name view) (length cols))))
        (setq cols (list-to-vec vcols)))
      (make-rsource :groups (list (cons (or alias (asql-view-name view)) (vec-copy cols)))
                    :rows rows))))

(defun prepare-view-cols (db view)
  (when (member (asql-view-name view) *view-stack* :test #'string=)
    (error 'sql-runtime-error :code "42P17"
           :message (format nil "view ~A is circularly defined" (asql-view-name view))))
  (when (>= (length *view-stack*) *max-view-depth*)
    (error 'sql-runtime-error :code "42P17"
           :message (format nil "view ~A nesting is too deep" (asql-view-name view))))
  (let* ((*view-stack* (cons (asql-view-name view) *view-stack*))
         (q (view-parse-query view))
         (vcols (asql-view-columns view))
         (qcols (prepare-query q db nil nil)))
    (when vcols
      (unless (= (length vcols) (length qcols))
        (error 'sql-runtime-error :code "42601"
               :message (format nil "expected ~D columns for '~A' but got ~D"
                                (length vcols) (asql-view-name view) (length qcols))))
      (return-from prepare-view-cols vcols))
    qcols))

(defun require-table (db name)
  (let ((tbl (find-table-for-query db name)))
    (if tbl
        tbl
        (if (db-lookup-view db nil name)
            (error 'sql-runtime-error :code "42809"
                   :message (format nil "cannot modify view ~A" name))
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "no such table: ~A" name))))))

(defun db-mark-table-dirty (db name)
  (if (and (stringp name) (gethash name (db-temp-tables db)))
      name
      (progn
        (let ((n name))
          (let ((dot (position #\. n)))
            (when dot
              (let ((s (string-downcase (subseq n 0 dot)))
                    (b (subseq n (1+ dot))))
                (if (or (string= s "main") (string= s "public"))
                    (setq n b)
                    (progn
                      (when (attached-schema db s)
                        (when (fboundp 'attach-mark-table-dirty)
                          (funcall 'attach-mark-table-dirty db s b))
                        ;; Attached schema tables live in the child DB, never in main's dirty-tables.
                        (return-from db-mark-table-dirty name))
                      (setq n (concatenate 'string s "." b)))))))
          (let ((ht (asql-db-dirty-tables db)))
            (when ht (setf (gethash n ht) t)))
          (let* ((shared (asql-db-shared db))
                 (sht (and shared (not (db-isolated-p db)) (asql-db-dirty-tables shared))))
            (when sht (setf (gethash n sht) t))))
        name)))

(defun exec-create-table-as (db stmt params)
  (let ((name (stmt-create-table-as-name stmt))
        (temp (stmt-create-table-as-temp stmt)))
    (let ((existing (if temp
                        (or (gethash name (db-temp-tables db))
                            (gethash name (db-temp-views db)))
                        (or (find-table db name)
                            (gethash (db-catalog-key db name) (db-main-views db))))))
      (when existing
        (if (stmt-create-table-as-if-not-exists stmt)
            (return-from exec-create-table-as
              (make-exec-result :command-p t :tag "CREATE TABLE"))
            (error 'sql-runtime-error :code "42P07"
                   :message (format nil "table ~A already exists" name)))))
    (multiple-value-bind (qcols qrows)
        (exec-select (stmt-create-table-as-query stmt) db params nil)
      (let ((n (length qcols)) (infos nil) (seen (make-hash-table :test 'equal)))
        (when (zerop n)
          (error 'sql-unsupported-error
                 :message "CREATE TABLE ... AS SELECT needs at least one output column"))
        (dotimes (i n)
          (let ((cn (aref qcols i)))
            (when (nth-value 1 (gethash cn seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "duplicate column name: ~A" cn)))
            (setf (gethash cn seen) t)
            (push (make-colinfo :name cn :type (ctas-column-type qrows i)
                                :not-null nil :primary-key nil :unique nil :default nil)
                  infos)))
        (let ((key (if temp name (db-catalog-key db name))))
          (setf (gethash key (if temp (db-temp-tables db) (db-tables-for db name)))
                (make-asql-table :name key
                                 :columns (coerce (nreverse infos) 'vector)
                                 :rows (mapcar #'vec-copy qrows))))
        (unless temp (db-mark-schema-dirty db))
        (make-exec-result :command-p t :tag "CREATE TABLE")))))

(defun exec-create-view (db stmt)
  (let* ((name (stmt-create-view-name stmt))
         (temp (stmt-create-view-temp stmt))
         (text (stmt-create-view-query-text stmt))
         (cols (asql.sql::stmt-create-view-columns stmt))
         (existing (if temp
                       (or (gethash name (db-temp-views db))
                           (gethash name (db-temp-tables db)))
                       (or (gethash name (db-main-views db))
                           (gethash name (db-tables-for db name))))))
    (when existing
      (if (stmt-create-view-if-not-exists stmt)
          (return-from exec-create-view
            (make-exec-result :command-p t :tag "CREATE VIEW"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name))))
    (handler-case
        (let ((qs (asql.sql:parse-sql-all text)))
          (unless (and qs (null (cdr qs)))
            (error 'sql-syntax-error :message "CREATE VIEW requires one SELECT")))
      (sql-syntax-error (e) (error e))
      (asql-error (e) (error e))
      (error (e) (error 'sql-syntax-error :message (format nil "~A" e))))
    (setf (gethash name (if temp (db-temp-views db) (db-main-views db)))
          (if cols
              (make-asql-view :name name :query-text text :temp temp :columns cols)
              (make-asql-view :name name :query-text text :temp temp)))
    (unless temp (db-mark-schema-dirty db))
    (make-exec-result :command-p t :tag "CREATE VIEW")))

(defun exec-drop-view (db stmt)
  (let* ((name (stmt-drop-view-name stmt))
         (tv (gethash name (db-temp-views db))))
    (cond
      (tv (remhash name (db-temp-views db))
          (make-exec-result :command-p t :tag "DROP VIEW"))
      ((gethash name (db-main-views db))
       (remhash name (db-main-views db))
       (db-mark-schema-dirty db)
       (make-exec-result :command-p t :tag "DROP VIEW"))
      ((or (find-table db name) (gethash name (db-temp-tables db)))
       (error 'sql-runtime-error :code "42809"
              :message (format nil "use DROP TABLE to delete table ~A" name)))
      ((stmt-drop-view-if-exists stmt)
       (make-exec-result :command-p t :tag "DROP VIEW"))
      (t (error 'sql-runtime-error :code "42P01"
                :message (format nil "no such view: ~A" name))))))

(defun fk-enforce-drop-table (db pkey ptbl)
  "Enforce child FOREIGN KEYs referencing PKEY/PTBL on DROP TABLE when
PRAGMA foreign_keys is ON.  Self-references are ignored (matching SQLite).
Restores all table rows if any constraint fails."
  (when (and db (asql-db-foreign-keys db) ptbl (asql-table-rows ptbl))
    (let* ((specs (remove-if (lambda (spec) (eq (first spec) ptbl))
                             (fk-child-specs-referencing db pkey)))
           (orig-rows (asql-table-rows ptbl)))
      (when specs
        (let ((snap (snapshot-all-table-rows db)))
          (unwind-protect
               (handler-case
                   (progn
                     ;; Hide PTBL's own rows while enforcing so self-referencing
                     ;; FKs are ignored and cascading back into PTBL is a no-op.
                     (setf (asql-table-rows ptbl) nil)
                     (fk-enforce-parent-change db pkey orig-rows nil nil))
                 (error (e)
                   (restore-table-rows-snapshot snap)
                   (error e)))
            (when (eq (asql-table-rows ptbl) nil)
              (setf (asql-table-rows ptbl) orig-rows)))))))
  t)

(defun exec-drop-table (db stmt)
  (let* ((name (stmt-drop-table-name stmt))
         (key (db-catalog-key db name))
         (tt (gethash name (db-temp-tables db))))
    (cond
      (tt
       (remhash name (db-temp-tables db))
       (let ((dead nil))
         (maphash (lambda (k v) (when (string= (asql-index-table v) name) (push k dead)))
                  (db-temp-indexes db))
         (dolist (k dead) (remhash k (db-temp-indexes db))))
       (remhash name (db-temp-autoinc db))
       (drop-triggers-for-table (asql-db-temp-triggers db) name)
       (fts5-drop-table db name)
       (make-exec-result :command-p t :tag "DROP TABLE"))
      ((find-table db name)
       (fk-enforce-drop-table db key (find-table db name))
       (remhash key (db-tables-for db name))
       (dolist (ih (db-index-hashes db))
         (let ((dead nil))
           (maphash (lambda (k v) (when (string= (asql-index-table v) key) (push k dead))) ih)
           (dolist (k dead) (remhash k ih))))
       (remhash key (db-main-autoinc db))
       (drop-triggers-for-table (%main-trigger-hash db) key)
       (fts5-drop-table db key)
       (db-mark-schema-dirty db)
       (make-exec-result :command-p t :tag "DROP TABLE"))
      ((db-lookup-view db nil name)
       (error 'sql-runtime-error :code "42809"
              :message (format nil "use DROP VIEW to delete view ~A" name)))
      ((stmt-drop-table-if-exists stmt)
       (make-exec-result :command-p t :tag "DROP TABLE"))
      (t (error 'sql-runtime-error :code "42P01"
                :message (format nil "no such table: ~A" name))))))

(defun validate-create-index-target (db stmt)
  (let* ((iname (stmt-create-index-name stmt))
         (tname (stmt-create-index-table stmt))
         (tbl (or (find-table-for-query db tname)
                  (error 'sql-runtime-error :code "42P01"
                         :message (format nil "no such table: ~A" tname))))
         (temp (table-temp-p db tbl))
         (key (if temp (asql-table-name tbl) (db-catalog-key db tname)))
         (ih (if temp (db-temp-indexes db) (db-index-hash-for-table db key))))
    (when (nth-value 1 (gethash iname ih))
      (if (stmt-create-index-if-not-exists stmt)
          (return-from validate-create-index-target (values nil nil nil temp))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "index ~A already exists" iname))))
    (let* ((cnames (table-col-names tbl))
           (kexprs (asql.sql::stmt-create-index-key-exprs stmt))
           (seen (make-hash-table :test 'equal)))
      (if kexprs
          (dolist (e kexprs)
            (validate-key-expression e (base-table-name key) cnames "index expression" iname))
          (dolist (c (stmt-create-index-columns stmt))
            (when (nth-value 1 (gethash c seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "duplicate column name: ~A" c)))
            (setf (gethash c seen) t)
            (unless (member c cnames :test #'string=)
              (error 'sql-runtime-error :code "42703"
                     :message (format nil "no such column: ~A" c)))))
      (let ((pred (stmt-create-index-predicate stmt)))
        (when pred
          (check-partial-index-predicate pred)
          (prepare-expr pred (list (list (cons (base-table-name key) (table-col-name-vec tbl))))
                        nil db)))
      (values ih key tbl temp))))

(defun exec-create-index (db stmt)
  (multiple-value-bind (ih key tbl temp)
      (validate-create-index-target db stmt)
    (when ih
      (let ((ix (make-asql-index :name (stmt-create-index-name stmt)
                                 :table (if temp (asql-table-name tbl) key)
                                 :columns (stmt-create-index-columns stmt)
                                 :unique (stmt-create-index-unique stmt)
                                 :predicate (stmt-create-index-predicate stmt)
                                 :predicate-text (stmt-create-index-predicate-text stmt)
                                 :seq (incf (asql-db-index-seq db))
                                 :key-exprs (asql.sql::stmt-create-index-key-exprs stmt)
                                 :key-texts (asql.sql::stmt-create-index-key-texts stmt))))
        (when (asql-index-unique ix)
          (validate-unique-index-on-rows ix tbl (asql-table-rows tbl) db nil))
        (setf (gethash (stmt-create-index-name stmt) ih) ix)
        (unless temp (db-mark-schema-dirty db))))
    (make-exec-result :command-p t :tag "CREATE INDEX")))

(defun validate-drop-index-target (db stmt)
  (let ((name (stmt-drop-index-name stmt)))
    (cond ((gethash name (db-temp-indexes db)) (values (db-temp-indexes db) name))
          (t (multiple-value-bind (ih key) (index-location db name)
               (cond ((nth-value 1 (gethash key ih)) (values ih key))
                     ((stmt-drop-index-if-exists stmt) nil)
                     (t (error 'sql-runtime-error :code "42704"
                               :message (format nil "no such index: ~A" name)))))))))

(defun db-main-or-temp-autoinc (db tbl)
  (if (table-temp-p db tbl) (db-temp-autoinc db) (db-main-autoinc db)))

(defun table-autoincrement-colidx (tbl)
  (let ((cols (asql-table-columns tbl)))
    (dotimes (i (length cols) nil)
      (when (colinfo-autoincrement (aref cols i)) (return i)))))

(defun table-integer-pk-colidx (tbl)
  (let ((idxs (pk-column-indices tbl))
        (cols (asql-table-columns tbl)))
    (when (and (= (length idxs) 1)
               (string-equal (colinfo-type (aref cols (first idxs))) "INTEGER"))
      (first idxs))))

(defun current-max-col-int (tbl colidx)
  (let ((mx 0))
    (dolist (r (asql-table-rows tbl) mx)
      (let ((v (aref r colidx)))
        (when (integerp v) (when (> v mx) (setq mx v)))))))

(defun prepare-autoincrement-rows (db tbl rows)
  "Assign implicit rowids.  Returns (values NEW-MARK CHANGED AUTO-P)."
  (let* ((auto-idx (table-autoincrement-colidx tbl))
         (idx (or auto-idx (table-integer-pk-colidx tbl))))
    (if (null idx)
        (values nil nil nil)
        (let* ((h (db-main-or-temp-autoinc db tbl))
               (nm (asql-table-name tbl))
               (old (or (gethash nm h) 0))
               (next (max (if auto-idx old 0) (current-max-col-int tbl idx)))
               (changed nil))
          (dolist (r rows)
            (let ((v (aref r idx)))
              (cond ((sql-null-p v)
                     (when (and auto-idx (>= next +sqlite-max-rowid+))
                       (error 'sql-runtime-error :code "53000"
                              :message "database or disk is full"))
                     (incf next)
                     (setf (aref r idx) next)
                     (setq changed t))
                    ((integerp v)
                     (when (> v next)
                       (setq next v)
                       (setq changed t))))))
          (when (and auto-idx changed)
            (when (> next old) (setf (gethash nm h) next)))
          (values (if auto-idx next old) changed auto-idx)))))

(defun %record-inserted-rowid (db tbl row &optional (count 1) fallback-len)
  "Record LAST_INSERT_ROWID after actually inserting COUNT rows into TBL (last
inserted row is ROW)."
  (when (and db tbl row (> count 0))
    (let ((pk-idx (or (table-autoincrement-colidx tbl)
                      (table-integer-pk-colidx tbl))))
      (cond
        ((and pk-idx (integerp (aref row pk-idx)))
         (setf (asql-db-last-insert-rowid db) (aref row pk-idx)))
        (t
         (let* ((mx (asql-table-max-rowid tbl))
                (rid (if (> mx 0)
                         (+ mx count)
                         (or fallback-len (length (asql-table-rows tbl))))))
           (setf (asql-table-max-rowid tbl) rid
                 (asql-db-last-insert-rowid db) rid))))))
  (values))

(defun fts5-reject-locale-blob (db tbl new-rows)
  "Refuse fts5_locale()-tagged blobs inserted into a non-locale FTS5 table,
matching SQLite 3.53.1 (fts5_locale() requires locale=1)."
  (let ((magic *fts5-locale-magic*))
    (when (and magic new-rows (gethash (asql-table-name tbl) (db-fts-tables db)))
      (let ((mlen (length magic)))
        (dolist (r new-rows)
          (dotimes (i (length r))
            (let ((v (aref r i)))
              (when (and (sql-blob-p v) (> (length v) mlen))
                (let ((match t))
                  (dotimes (j mlen)
                    (unless (= (aref v j) (aref magic j))
                      (setq match nil)
                      (return)))
                  (when match
                    (error 'sql-runtime-error :code "23000"
                           :message "fts5_locale() requires locale=1"))))))))))
  t)

(defvar *insert-0-0-tag* "INSERT 0 0")
(defvar *insert-0-1-tag* "INSERT 0 1")
(defvar *select-0-tag* "SELECT 0")
(defvar *select-1-tag* "SELECT 1")

(defun %insert-tag (n)
  (cond ((= n 1) *insert-0-1-tag*)
        ((= n 0) *insert-0-0-tag*)
        (t (format nil "INSERT 0 ~D" n))))

(defun %select-tag (n)
  (cond ((= n 1) *select-1-tag*)
        ((= n 0) *select-0-tag*)
        (t (format nil "SELECT ~D" n))))

(defun %db-has-fts-tables-p (db)
  (let* ((shared (asql-db-shared db))
         (ht (if (and shared (not (db-isolated-p db)))
                 (asql-db-fts-tables shared)
                 (asql-db-fts-tables db))))
    (and ht (> (hash-table-count ht) 0))))

(defun %db-has-triggers-p (db)
  (let* ((shared (asql-db-shared db))
         (mh (if (and shared (not (db-isolated-p db)))
                 (asql-db-triggers shared)
                 (asql-db-triggers db)))
         (th (asql-db-temp-triggers db)))
    (or (and mh (> (hash-table-count mh) 0))
        (and th (> (hash-table-count th) 0)))))

(defun %table-rowid-col-info (tbl)
  "Return (values AUTO-IDX PK-IDX) scanning TBL's columns at most once."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (auto-idx nil)
         (pk-idx nil)
         (pk-count 0))
    (dotimes (i n)
      (let ((c (aref cols i)))
        (when (colinfo-autoincrement c)
          (setq auto-idx i))
        (when (colinfo-primary-key c)
          (incf pk-count)
          (setq pk-idx i))))
    (values auto-idx
            (or auto-idx
                (when (and (= pk-count 1)
                           (string-equal (colinfo-type (aref cols pk-idx)) "INTEGER"))
                  pk-idx)))))

(defun exec-insert (db stmt params)
  (let* ((name (stmt-insert-table stmt))
         (tbl (or (find-table-for-query db name) (find-table db name))))
    (unless tbl
      (multiple-value-bind (schema base) (db-schema-qualifier name)
        (let ((view (db-lookup-view db schema base)))
          (when view
            (return-from exec-insert (exec-insert-view-instead-of db stmt params view))))))
    (let* ((tbl (or tbl (require-table db name)))
           (stmt-cols (stmt-insert-columns stmt))
           (or-clause (stmt-insert-or-clause stmt))
           (upsert-action (stmt-insert-upsert-action stmt))
           (returning (stmt-insert-returning stmt))
           (idxs (resolve-insert-columns tbl stmt-cols)))
      (validate-insert-values-arity stmt (length idxs))
      (let* ((has-fts-ht (%db-has-fts-tables-p db))
             (is-fts-p (and has-fts-ht
                            (gethash (asql-table-name tbl) (db-fts-tables db))))
             (conflict-p (or (not (or (null or-clause) (eq or-clause :abort)))
                             upsert-action))
             (triggered-p (and (not conflict-p)
                               (%db-has-triggers-p db)
                               (trigger-fire-enabled-p db (asql-table-name tbl) :insert))))
        ;; Pre-check FTS5 inserts before side effects (triggers, OR IGNORE/REPLACE,
        ;; UPSERT); fts5-reject-locale-blob checks *fts5-locale-magic* AFTER
        ;; insert-candidate-rows evaluates fts5_locale() (which initializes it).
        (when (and is-fts-p (or triggered-p conflict-p))
          (fts5-reject-locale-blob db tbl (insert-candidate-rows db stmt tbl idxs params)))
        (when triggered-p
          (return-from exec-insert (exec-insert-triggered db stmt params)))
        (if conflict-p
            (exec-insert-conflicts db stmt tbl name idxs params)
            (let ((new-rows (insert-candidate-rows db stmt tbl idxs params)))
              (when is-fts-p
                (fts5-reject-locale-blob db tbl new-rows))
              (let ((nrows (if (null new-rows)
                               0
                               (if (null (cdr new-rows))
                                   1
                                   (length new-rows)))))
                (when (> nrows 0)
                  (multiple-value-bind (auto-idx idx) (%table-rowid-col-info tbl)
                    (if idx
                        (let ((need-max (or auto-idx
                                            (if (= nrows 1)
                                                (sql-null-p (aref (car new-rows) idx))
                                                (some (lambda (r) (sql-null-p (aref r idx)))
                                                      new-rows)))))
                          (if need-max
                              (let* ((h (db-main-or-temp-autoinc db tbl))
                                     (nm (asql-table-name tbl))
                                     (next (max (if auto-idx (or (gethash nm h) 0) 0)
                                                (current-max-col-int tbl idx)))
                                     (newmark nil))
                                (dolist (r new-rows)
                                  (let ((v (aref r idx)))
                                    (cond ((sql-null-p v)
                                           (when (and auto-idx (>= next +sqlite-max-rowid+))
                                             (error 'sql-runtime-error :code "53000"
                                                    :message "database or disk is full"))
                                           (incf next) (setf (aref r idx) next)
                                           (when auto-idx (setq newmark next)))
                                          ((integerp v) (when (> v next) (setq next v))
                                           (when auto-idx (setq newmark next))))))
                                (insert-append-rows-fast tbl new-rows db params)
                                (when (and auto-idx newmark (> newmark (or (gethash nm h) 0)))
                                  (setf (gethash nm h) newmark)))
                              (insert-append-rows-fast tbl new-rows db params)))
                        (insert-append-rows-fast tbl new-rows db params))
                    (when (and (asql-table-without-rowid tbl)
                               (fboundp 'sort-without-rowid-rows))
                      (funcall 'sort-without-rowid-rows tbl))
                    (let ((last-row (if (= nrows 1) (car new-rows) (first (last new-rows)))))
                      (cond
                        ((and idx (integerp (aref last-row idx)))
                         (setf (asql-db-last-insert-rowid db) (aref last-row idx)))
                        (t
                         (let* ((mx (asql-table-max-rowid tbl))
                                (rid (if (> mx 0)
                                         (+ mx nrows)
                                         (length (asql-table-rows tbl)))))
                           (setf (asql-table-max-rowid tbl) rid
                                 (asql-db-last-insert-rowid db) rid))))))
                  (unless (table-temp-p db tbl)
                    (db-mark-table-dirty db name)))
                (if returning
                    (let* ((cnamev (table-col-name-vec tbl))
                           (plan (returning-plan returning name cnamev)))
                      (multiple-value-bind (rcnames rrows)
                          (returning-result plan name cnamev new-rows db params)
                        (make-exec-result :columns rcnames :rows rrows :command-p t
                                          :tag (%insert-tag nrows))))
                    (make-exec-result :command-p t
                                      :tag (%insert-tag nrows))))))))))

(defun %reindex-owner-info (db ih tname)
  "Resolve index hash IH and table TNAME to (values SCHEMA-KIND SCHEMA-NAME TBL)."
  (when (and (asql-db-temp-indexes db) (eq ih (asql-db-temp-indexes db)))
    (let ((ht (asql-db-temp-tables db)))
      (return-from %reindex-owner-info
        (values :temp nil (and ht (or (gethash tname ht)
                                      (gethash (base-table-name tname) ht)))))))
  (let ((att (asql-db-attached db)))
    (when att
      (maphash (lambda (sc-name sc)
                 (when (eq ih (attached-schema-indexes sc))
                   (let* ((ht (attached-schema-tables sc))
                          (base (base-table-name tname))
                          (tbl (and ht
                                    (or (gethash tname ht)
                                        (gethash (concatenate 'string sc-name "." base) ht)
                                        (gethash base ht)))))
                     (return-from %reindex-owner-info
                       (values :attached sc-name tbl)))))
               att)))
  (let ((ht (asql-db-tables db)))
    (values :main nil (and ht
                           (multiple-value-bind (schema base) (db-schema-qualifier tname)
                             (if (null (db-normal-schema-name schema))
                                 (or (gethash tname ht) (gethash base ht))
                                 (gethash tname ht)))))))

(defun reindex-index-in (db ih key ix)
  (let ((tname (asql-index-table ix)))
    (multiple-value-bind (owner sc-name tbl) (%reindex-owner-info db ih tname)
      (let ((entries nil))
        (when (and tbl (null (asql-index-key-exprs ix)))
          (let ((ids nil))
            (dotimes (i (length (asql-table-rows tbl))) (push (1+ i) ids))
            (setq ids (nreverse ids))
            (setq entries (index-entries-for ix tbl ids db))
            (setf (asql-table-col-hash tbl) nil)))
        (let ((newix (make-asql-index :name (asql-index-name ix)
                                      :table tname
                                      :columns (asql-index-columns ix)
                                      :unique (asql-index-unique ix)
                                      :predicate (asql-index-predicate ix)
                                      :predicate-text (asql-index-predicate-text ix)
                                      :entries entries
                                      :seq (asql-index-seq ix)
                                      :key-exprs (asql-index-key-exprs ix)
                                      :key-texts (asql-index-key-texts ix))))
          (setf (gethash key ih) newix)
          (cond
            ((eq owner :temp) nil)
            ((eq owner :attached)
             (when (fboundp 'attach-mark-schema-dirty)
               (funcall 'attach-mark-schema-dirty db sc-name)))
            (t (db-mark-index-dirty db key)))
          newix)))))

(defun index-entries-for (ix tbl rowids &optional db)
  (let* ((positions (index-positions ix tbl))
         (entries nil))
    (do ((rs (asql-table-rows tbl) (cdr rs))
         (ids rowids (cdr ids)))
        ((or (null rs) (null ids)))
      (when (or (null (asql-index-predicate ix))
                (index-predicate-matches-p ix tbl (car rs) db nil))
        (push (cons (index-key-for-row (car rs) positions) (car ids)) entries)))
    (nreverse entries)))

(defun verify-index (ix tbl heap)
  (let* ((entries (asql-index-entries ix))
         (positions (index-positions ix tbl))
         (matching 0))
    (dolist (r (asql-table-rows tbl))
      (when (or (null (asql-index-predicate ix))
                (index-predicate-matches-p ix tbl r nil nil))
        (incf matching)))
    (unless (= (length entries) matching)
      (error 'io-error
             :message (format nil "index ~A holds ~D entries but table ~A has ~D matching rows"
                              (asql-index-name ix) (length entries)
                              (asql-index-table ix) matching)))
    (dolist (e entries)
      (let ((row (heap-get heap (cdr e))))
        (unless row
          (error 'io-error
                 :message (format nil "index ~A references dead row id ~D"
                                  (asql-index-name ix) (cdr e))))
        (let ((key (car e)))
          (dotimes (i (length positions))
            (unless (sql-null-equal-p (aref key i) (aref row (nth i positions)))
              (error 'io-error
                     :message (format nil "index ~A entry disagrees with heap row ~D"
                                      (asql-index-name ix) (cdr e))))))))
    t))

(defun db->catalog (db heap-pages btree-roots)
  (let ((tables nil) (indexes nil) (inames nil))
    (dolist (name (sorted-hash-keys (asql-db-tables db)))
      (let* ((tbl (gethash name (asql-db-tables db)))
             (cols (asql-table-columns tbl))
             (colpl nil)
             (hp (gethash name heap-pages)))
        (dotimes (i (length cols))
          (let ((c (aref cols i)))
            (push (list :name (colinfo-name c)
                        :type (colinfo-type c)
                        :type-given (colinfo-type-given c)
                        :not-null (colinfo-not-null c)
                        :not-null-declared (colinfo-not-null-declared c)
                        :primary-key (colinfo-primary-key c)
                        :pk-ordinal (colinfo-pk-ordinal c)
                        :pk-desc (colinfo-pk-desc c)
                        :autoincrement (colinfo-autoincrement c)
                        :unique (colinfo-unique c)
                        :default (let ((d (colinfo-default c))) (when d (expr->text d)))
                        :default-text (colinfo-default-text c)
                        :checks (mapcar #'expr->text (colinfo-checks c))
                        :fks (mapcar (lambda (fk)
                                       (if (fk-def-p fk)
                                           (list (fk-def-parent fk) (copy-list (fk-def-cols fk)))
                                           (list (car fk) (mapcar #'identity (cdr fk)))))
                                     (colinfo-fks c)))
                  colpl)))
        (push (list :name name
                    :columns (nreverse colpl)
                    :uniques (asql-table-uniques tbl)
                    :checks (mapcar #'expr->text (asql-table-checks tbl))
                    :heap-first (or (car hp) 0)
                    :heap-last (or (cdr hp) 0))
              tables)))
    (maphash (lambda (k v) (declare (ignore v)) (push k inames)) (asql-db-indexes db))
    (dolist (iname (sort inames #'string<))
      (let ((ix (gethash iname (asql-db-indexes db))))
        (push (list :name iname
                    :table (asql-index-table ix)
                    :columns (asql-index-columns ix)
                    :unique (asql-index-unique ix)
                    :predicate-text (asql-index-predicate-text ix)
                    :seq (asql-index-seq ix)
                    :btree-root (or (gethash iname btree-roots) 0))
              indexes)))
    (let ((views nil) (vnames nil) (ainc nil) (triggers nil) (tnames nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k vnames)) (db-main-views db))
      (dolist (vn (sort vnames #'string<))
        (let ((v (gethash vn (db-main-views db))))
          (push (list :name vn :query-text (asql-view-query-text v)
                      :columns (asql-view-columns v))
                views)))
      (maphash (lambda (k v) (push (list :name k :value (format nil "~D" v)) ainc))
               (db-main-autoinc db))
      (maphash (lambda (k v) (declare (ignore v)) (push k tnames)) (db-main-triggers db))
      (dolist (tn (sort tnames #'string<))
        (let ((tr (gethash tn (db-main-triggers db))))
          (push (list :name tn
                      :table (asql-trigger-table tr)
                      :text (asql-trigger-body-text tr)
                      :seq (asql-trigger-seq tr))
                triggers)))
      (list :tables (nreverse tables) :indexes (nreverse indexes)
            :views (nreverse views) :autoinc ainc :triggers (nreverse triggers)
            :virtual-tables (fts5-catalog-entries db)))))

(defun p1-catalog-encode (catalog)
  (let ((out (make-array 512 :element-type '(unsigned-byte 8)
                             :fill-pointer 0 :adjustable t))
        (tables (getf catalog :tables))
        (indexes (getf catalog :indexes))
        (views (getf catalog :views))
        (ainc (getf catalog :autoinc)))
    (asql.storage::%cat-u32 out (length tables))
    (dolist (tbl tables)
      (asql.storage::%cat-str out (getf tbl :name))
      (asql.storage::%cat-u32 out (or (getf tbl :heap-first) 0))
      (asql.storage::%cat-u32 out (or (getf tbl :heap-last) 0))
      (let ((cols (getf tbl :columns)))
        (asql.storage::%cat-u32 out (length cols))
        (dolist (c cols)
          (asql.storage::%cat-str out (getf c :name))
          (asql.storage::%cat-str out (getf c :type))
          (asql.storage::%cat-u8 out (if (getf c :not-null) 1 0))
          (asql.storage::%cat-u8 out (if (getf c :primary-key) 1 0))
          (asql.storage::%cat-u8 out (if (getf c :unique) 1 0))
          (asql.storage::%cat-str out (getf c :default))
          (let ((checks (getf c :checks)))
            (asql.storage::%cat-u32 out (length checks))
            (dolist (s checks) (asql.storage::%cat-str out s)))
          (let ((fks (getf c :fks)))
            (asql.storage::%cat-u32 out (length fks))
            (dolist (fk fks)
              (asql.storage::%cat-str out (first fk))
              (let ((pcols (second fk)))
                (asql.storage::%cat-u32 out (length pcols))
                (dolist (p pcols) (asql.storage::%cat-str out p)))))
          (asql.storage::%cat-u32 out (or (getf c :pk-ordinal) 0))
          (asql.storage::%cat-u8 out (if (getf c :autoincrement) 1 0))
          (asql.storage::%cat-u8 out (if (getf c :not-null-declared) 1 0))
          (asql.storage::%cat-u8 out (if (getf c :type-given) 1 0))
          (asql.storage::%cat-str out (getf c :default-text))))
      (let ((us (getf tbl :uniques)))
        (asql.storage::%cat-u32 out (length us))
        (dolist (u us)
          (asql.storage::%cat-u32 out (length u))
          (dolist (cn u) (asql.storage::%cat-str out cn))))
      (let ((checks (getf tbl :checks)))
        (asql.storage::%cat-u32 out (length checks))
        (dolist (s checks) (asql.storage::%cat-str out s))))
    (asql.storage::%cat-u32 out (length indexes))
    (dolist (ix indexes)
      (asql.storage::%cat-str out (getf ix :name))
      (asql.storage::%cat-str out (getf ix :table))
      (asql.storage::%cat-u8 out (if (getf ix :unique) 1 0))
      (asql.storage::%cat-u32 out (or (getf ix :btree-root) 0))
      (let ((cols (getf ix :columns)))
        (asql.storage::%cat-u32 out (length cols))
        (dolist (c cols) (asql.storage::%cat-str out c)))
      (asql.storage::%cat-str out (getf ix :predicate-text)))
    (asql.storage::%cat-u32 out (length views))
    (dolist (v views)
      (asql.storage::%cat-str out (getf v :name))
      (asql.storage::%cat-str out (getf v :query-text)))
    (asql.storage::%cat-u32 out (length ainc))
    (dolist (a ainc)
      (asql.storage::%cat-str out (getf a :name))
      (asql.storage::%cat-str out (getf a :value)))
    (let ((triggers (getf catalog :triggers)))
      (asql.storage::%cat-u32 out (length triggers))
      (dolist (tr triggers)
        (asql.storage::%cat-str out (getf tr :name))
        (asql.storage::%cat-str out (getf tr :table))
        (asql.storage::%cat-str out (getf tr :text))
        (asql.storage::%cat-u32 out (or (getf tr :seq) 0))))
    (let ((vtabs (getf catalog :virtual-tables)))
      (asql.storage::%cat-u32 out (length vtabs))
      (dolist (v vtabs)
        (asql.storage::%cat-str out (getf v :name))
        (asql.storage::%cat-str out (or (getf v :module) "fts5"))
        (let ((cols (getf v :columns)))
          (asql.storage::%cat-u32 out (length cols))
          (dolist (c cols) (asql.storage::%cat-str out c)))))
    (let ((vcols-entries (remove-if-not (lambda (v) (getf v :columns)) views))
          (pkdesc-entries nil))
      (dolist (tbl tables)
        (let ((tname (getf tbl :name))
              (idxs nil)
              (ci 0))
          (dolist (c (getf tbl :columns))
            (when (getf c :pk-desc) (push ci idxs))
            (incf ci))
          (when idxs
            (push (cons tname (nreverse idxs)) pkdesc-entries))))
      (setq pkdesc-entries (nreverse pkdesc-entries))
      (when (or vcols-entries pkdesc-entries)
        ;; Always emit the view-columns count header when any later trailing
        ;; section is present so decoders distinguish vcols from pk-desc.
        (asql.storage::%cat-u32 out (length vcols-entries))
        (dolist (v vcols-entries)
          (asql.storage::%cat-str out (getf v :name))
          (let ((cols (getf v :columns)))
            (asql.storage::%cat-u32 out (length cols))
            (dolist (c cols) (asql.storage::%cat-str out c))))
        (when pkdesc-entries
          (asql.storage::%cat-u32 out (length pkdesc-entries))
          (dolist (e pkdesc-entries)
            (asql.storage::%cat-str out (car e))
            (let ((idxs (cdr e)))
              (asql.storage::%cat-u32 out (length idxs))
              (dolist (ci idxs) (asql.storage::%cat-u32 out ci)))))))
    (let ((res (make-octet-vec (length out))))
      (dotimes (i (length out) res) (setf (aref res i) (aref out i))))))

(defun p1-catalog-decode (bytes)
  (let* ((r (asql.storage::make-cat-rdr :buf bytes :pos 0 :end (length bytes)))
         (ntables (asql.storage::%rd-u32 r))
         (tables nil) (indexes nil) (views nil) (ainc nil))
    (dotimes (i ntables)
      (let* ((name (asql.storage::%rd-str r))
             (hf (asql.storage::%rd-u32 r))
             (hl (asql.storage::%rd-u32 r))
             (ncols (asql.storage::%rd-u32 r))
             (cols nil))
        (dotimes (j ncols)
          (let* ((cn (asql.storage::%rd-str r))
                 (ct (asql.storage::%rd-str r))
                 (nn (= 1 (asql.storage::%rd-u8 r)))
                 (pk (= 1 (asql.storage::%rd-u8 r)))
                 (uq (= 1 (asql.storage::%rd-u8 r)))
                 (df (asql.storage::%rd-str r))
                 (nchk (asql.storage::%rd-u32 r)) (checks nil)
                 (nfk (asql.storage::%rd-u32 r)) (fks nil))
            (dotimes (k nchk) (push (asql.storage::%rd-str r) checks))
            (dotimes (k nfk)
              (let* ((pt (asql.storage::%rd-str r))
                     (np (asql.storage::%rd-u32 r)) (pcols nil))
                (dotimes (m np) (push (asql.storage::%rd-str r) pcols))
                (push (list pt (nreverse pcols)) fks)))
            (let ((pko (asql.storage::%rd-u32 r))
                  (ai (= 1 (asql.storage::%rd-u8 r)))
                  (nnd (= 1 (asql.storage::%rd-u8 r)))
                  (tg (= 1 (asql.storage::%rd-u8 r)))
                  (dt (asql.storage::%rd-str r)))
              (push (list :name cn :type ct :not-null nn :primary-key pk :unique uq
                          :default df :checks (nreverse checks) :fks (nreverse fks)
                          :pk-ordinal pko :autoincrement ai :not-null-declared nnd
                          :type-given tg :default-text dt)
                    cols))))
        (let ((nu (asql.storage::%rd-u32 r)) (us nil))
          (dotimes (k nu)
            (let ((nc (asql.storage::%rd-u32 r)) (u nil))
              (dotimes (m nc) (push (asql.storage::%rd-str r) u))
              (push (nreverse u) us)))
          (let ((nchk (asql.storage::%rd-u32 r)) (tchecks nil))
            (dotimes (k nchk) (push (asql.storage::%rd-str r) tchecks))
            (push (list :name name :columns (nreverse cols) :uniques (nreverse us)
                        :checks (nreverse tchecks) :heap-first hf :heap-last hl)
                  tables)))))
    (let ((nidx (asql.storage::%rd-u32 r)))
      (dotimes (i nidx)
        (let* ((name (asql.storage::%rd-str r))
               (table (asql.storage::%rd-str r))
               (uq (= 1 (asql.storage::%rd-u8 r)))
               (root (asql.storage::%rd-u32 r))
               (ncols (asql.storage::%rd-u32 r)) (cols nil))
          (dotimes (j ncols) (push (asql.storage::%rd-str r) cols))
          (let ((ptext (asql.storage::%rd-str r)))
            (push (list :name name :table table :unique uq :btree-root root
                        :columns (nreverse cols) :predicate-text ptext)
                  indexes)))))
    (let ((nv (asql.storage::%rd-u32 r)))
      (dotimes (i nv)
        (let ((n (asql.storage::%rd-str r))
              (tq (asql.storage::%rd-str r)))
          (push (list :name n :query-text tq) views))))
    (let ((na (asql.storage::%rd-u32 r)))
      (dotimes (i na)
        (let ((n (asql.storage::%rd-str r))
              (v (asql.storage::%rd-str r)))
          (push (list :name n :value v) ainc))))
    ;; the trigger and virtual table sections are trailing: a catalog written
    ;; before they existed simply ends here and decodes as zero entries
    (let ((triggers nil)
          (vtabs nil))
      (unless (>= (asql.storage::cat-rdr-pos r) (asql.storage::cat-rdr-end r))
        (let ((ntr (asql.storage::%rd-u32 r)))
          (dotimes (i ntr)
            (let ((n (asql.storage::%rd-str r))
                  (tb (asql.storage::%rd-str r))
                  (tx (asql.storage::%rd-str r))
                  (sq (asql.storage::%rd-u32 r)))
              (push (list :name n :table tb :text tx :seq sq) triggers)))))
      (unless (>= (asql.storage::cat-rdr-pos r) (asql.storage::cat-rdr-end r))
        (let ((nvt (asql.storage::%rd-u32 r)))
          (dotimes (i nvt)
            (let* ((vn (asql.storage::%rd-str r))
                   (vm (asql.storage::%rd-str r))
                   (nc (asql.storage::%rd-u32 r))
                   (cs nil))
              (dotimes (j nc) (push (asql.storage::%rd-str r) cs))
              (push (list :name vn :module vm :columns (nreverse cs)) vtabs)))))
      (unless (>= (asql.storage::cat-rdr-pos r) (asql.storage::cat-rdr-end r))
        (let ((nvc (asql.storage::%rd-u32 r))
              (vc-map (make-hash-table :test 'equal)))
          (dotimes (i nvc)
            (let* ((vn (asql.storage::%rd-str r))
                   (nc (asql.storage::%rd-u32 r))
                   (cs nil))
              (dotimes (j nc) (push (asql.storage::%rd-str r) cs))
              (setf (gethash vn vc-map) (nreverse cs))))
          (setq views
                (mapcar (lambda (v)
                          (let ((cs (gethash (getf v :name) vc-map)))
                            (if cs
                                (append v (list :columns cs))
                                v)))
                        views))))
      (unless (>= (asql.storage::cat-rdr-pos r) (asql.storage::cat-rdr-end r))
        (let ((npd (asql.storage::%rd-u32 r))
              (pd-map (make-hash-table :test 'equal)))
          (dotimes (i npd)
            (let* ((tn (asql.storage::%rd-str r))
                   (ni (asql.storage::%rd-u32 r))
                   (idxs nil))
              (dotimes (j ni) (push (asql.storage::%rd-u32 r) idxs))
              (setf (gethash tn pd-map) (nreverse idxs))))
          (setq tables
                (mapcar (lambda (tbl)
                          (let ((idxs (gethash (getf tbl :name) pd-map)))
                            (if (null idxs)
                                tbl
                                (let ((newcols nil)
                                      (ci 0))
                                  (dolist (c (getf tbl :columns))
                                    (push (if (member ci idxs :test #'=)
                                              (append c (list :pk-desc t))
                                              c)
                                          newcols)
                                    (incf ci))
                                  (let ((copy (copy-list tbl)))
                                    (setf (getf copy :columns) (nreverse newcols))
                                    copy)))))
                        tables))))
      (list :tables (nreverse tables) :indexes (nreverse indexes)
            :views (nreverse views) :autoinc (nreverse ainc)
            :triggers (nreverse triggers)
            :virtual-tables (nreverse vtabs)))))

(setf (symbol-function 'asql.storage::catalog-encode)
      (lambda (catalog) (p1-catalog-encode catalog)))
(setf (symbol-function 'asql.storage::catalog-decode)
      (lambda (bytes) (p1-catalog-decode bytes)))

(defun load-db (db pager)
  (let ((catalog (asql.storage::catalog-read pager (asql.storage::pg-catalog-root pager))))
    (when catalog
      (let ((heaps (make-hash-table :test 'equal))
            (layout (asql-db-layout db))
            (roots (asql-db-btree-roots db)))
        (when layout (clrhash layout))
        (when roots (clrhash roots))
        (dolist (tspec (getf catalog :tables))
          (let* ((name (getf tspec :name))
                 (heap (asql.storage::heap-open pager (getf tspec :heap-first)
                                                (getf tspec :heap-last)))
                 (cols nil))
            (dolist (cspec (getf tspec :columns))
              (push (make-colinfo :name (getf cspec :name)
                                  :type (getf cspec :type)
                                  :not-null (getf cspec :not-null)
                                  :primary-key (getf cspec :primary-key)
                                  :pk-ordinal (or (getf cspec :pk-ordinal)
                                                  (if (getf cspec :primary-key) 1 0))
                                  :pk-desc (getf cspec :pk-desc)
                                  :autoincrement (getf cspec :autoincrement)
                                  :unique (getf cspec :unique)
                                  :default (load-default-expr (getf cspec :default))
                                  :default-text (getf cspec :default-text)
                                  :not-null-declared (getf cspec :not-null-declared)
                                  :type-given (getf cspec :type-given)
                                  :checks (mapcar (lambda (s) (load-expr-text s "CHECK"))
                                                  (getf cspec :checks))
                                  :fks (mapcar (lambda (fk)
                                                 (if (fk-def-p fk)
                                                     fk
                                                     (asql.sql::make-fk-def
                                                      :parent (first fk)
                                                      :cols (copy-list (second fk)))))
                                               (getf cspec :fks)))
                    cols))
            (setf (gethash name (asql-db-tables db))
                  (make-asql-table :name name
                                   :columns (coerce (nreverse cols) 'vector)
                                   :rows (heap-scan heap)
                                   :uniques (getf tspec :uniques)
                                   :checks (mapcar (lambda (s) (load-expr-text s "CHECK"))
                                                   (getf tspec :checks)))
                  (gethash name heaps) heap)
            (when layout
              (setf (gethash name layout)
                    (cons (or (getf tspec :heap-first) 0)
                          (or (getf tspec :heap-last) 0))))))
        (dolist (ispec (getf catalog :indexes))
          (let* ((name (getf ispec :name))
                 (ptext (getf ispec :predicate-text))
                 (pred (and ptext (load-expr-text ptext "INDEX WHERE")))
                 (ix (make-asql-index :name name
                                      :table (getf ispec :table)
                                      :columns (getf ispec :columns)
                                      :unique (getf ispec :unique)
                                      :predicate pred
                                      :predicate-text ptext
                                      :seq (or (getf ispec :seq) 0)))
                 (entries nil))
            (when (> (asql-index-seq ix) (asql-db-index-seq db))
              (setf (asql-db-index-seq db) (asql-index-seq ix)))
            (btree-range-scan pager (getf ispec :btree-root) nil nil
                              (lambda (k rowid) (push (cons k rowid) entries)))
            (setf (asql-index-entries ix) (nreverse entries))
            (let ((tbl (find-table db (asql-index-table ix)))
                  (heap (gethash (asql-index-table ix) heaps)))
              (when (and tbl heap) (verify-index ix tbl heap)))
            (setf (gethash name (asql-db-indexes db)) ix)
            (when roots
              (setf (gethash name roots) (or (getf ispec :btree-root) 0)))))
        (dolist (vspec (getf catalog :views))
          (let ((vn (getf vspec :name))
                (vt (getf vspec :query-text))
                (vc (getf vspec :columns)))
            (handler-case
                (let ((qs (asql.sql:parse-sql-all vt)))
                  (unless (and qs (null (cdr qs)))
                    (error "view text does not hold exactly one query")))
              (error (e)
                (error 'io-error
                       :message (format nil "corrupt catalog: cannot parse view ~A: ~A" vn e))))
            (setf (gethash vn (db-main-views db))
                  (if vc
                      (make-asql-view :name vn :query-text vt :temp nil :columns vc)
                      (make-asql-view :name vn :query-text vt :temp nil)))))
        (dolist (tspec (getf catalog :triggers))
          (let ((tn (getf tspec :name))
                (ttext (getf tspec :text))
                (tseq (getf tspec :seq)))
            (handler-case
                (let ((sts (asql.sql:parse-sql-all ttext)))
                  (unless (and sts (null (cdr sts))
                               (asql.sql::stmt-create-trigger-p (first sts)))
                    (error "trigger text does not hold exactly one CREATE TRIGGER"))
                  (let ((st (first sts)))
                    (setf (gethash tn (db-main-triggers db))
                          (make-asql-trigger
                           :name tn
                           :table (getf tspec :table)
                           :timing (asql.sql::stmt-create-trigger-timing st)
                           :event (asql.sql::stmt-create-trigger-event st)
                           :of-columns (asql.sql::stmt-create-trigger-of-columns st)
                           :when (asql.sql::stmt-create-trigger-when st)
                           :body-stmts (asql.sql::stmt-create-trigger-body-stmts st)
                           :body-text ttext
                           :temp nil
                           :seq (or tseq 0)))
                    (when (and tseq (> tseq (asql-db-trigger-seq db)))
                      (setf (asql-db-trigger-seq db) tseq))))
              (error (e)
                (error 'io-error
                       :message (format nil "corrupt catalog: cannot parse trigger ~A: ~A"
                                        tn e))))))
        (dolist (aspec (getf catalog :autoinc))
          (let ((an (getf aspec :name))
                (av (getf aspec :value)))
            (handler-case
                (setf (gethash an (db-main-autoinc db))
                      (if (stringp av) (parse-integer av) av))
              (error (e)
                (error 'io-error
                       :message (format nil "corrupt catalog: bad AUTOINCREMENT mark for ~A: ~A" an e))))))
        (dolist (vspec (getf catalog :virtual-tables))
          (let ((vname (getf vspec :name))
                (vmod (getf vspec :module))
                (vcols (getf vspec :columns)))
            (when (find-table db vname)
              (if (rtree-module-p vmod)
                  (rtree-register-table db vname vmod vcols)
                  (fts5-register-table db vname vmod vcols)))))
        (setf (asql-db-persist-valid db) t)
        (db-clear-dirty db))))
  db)

(defun stmt-schema-mutating-p (stmt)
  (or (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-create-view-p stmt) (stmt-drop-view-p stmt)
      (stmt-create-trigger-p stmt) (stmt-drop-trigger-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)
      (stmt-create-virtual-table-p stmt)
      (stmt-pragma-p stmt)
      (asql.sql::stmt-analyze-p stmt)
      (asql.sql::stmt-attach-p stmt) (asql.sql::stmt-detach-p stmt)))

(defun tx-replayable-p (stmt)
  (or (stmt-insert-p stmt) (stmt-update-p stmt) (stmt-delete-p stmt)
      (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-create-view-p stmt) (stmt-drop-view-p stmt)
      (stmt-create-trigger-p stmt) (stmt-drop-trigger-p stmt)
      (stmt-create-virtual-table-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)))

(defun stmt-touches-temp-p (db stmt)
  (cond
    ((and (stmt-create-table-p stmt) (stmt-create-table-temp stmt)) t)
    ((and (stmt-create-view-p stmt) (stmt-create-view-temp stmt)) t)
    ((stmt-insert-p stmt) (and (find-table-for-query db (stmt-insert-table stmt))
                               (table-temp-p db (find-table-for-query db (stmt-insert-table stmt)))))
    ((stmt-update-p stmt) (and (find-table-for-query db (stmt-update-table stmt))
                               (table-temp-p db (find-table-for-query db (stmt-update-table stmt)))))
    ((stmt-delete-p stmt) (and (find-table-for-query db (stmt-delete-table stmt))
                               (table-temp-p db (find-table-for-query db (stmt-delete-table stmt)))))
    ((stmt-drop-table-p stmt) (and (gethash (stmt-drop-table-name stmt) (db-temp-tables db)) t))
    ((stmt-drop-view-p stmt) (and (gethash (stmt-drop-view-name stmt) (db-temp-views db)) t))
    ((stmt-create-trigger-p stmt) (and (stmt-create-trigger-temp stmt) t))
    ((stmt-drop-trigger-p stmt)
     (and (nth-value 1 (gethash (stmt-drop-trigger-name stmt) (db-temp-triggers db))) t))
    (t nil)))

(defun tx-log-record (db stmt params)
  (when (and (db-isolated-p db) (asql-db-tx-active db)
             (tx-replayable-p stmt)
             (not (stmt-touches-temp-p db stmt)))
    (push (cons stmt params) (asql-db-txlog db)))
  (values))

(defun %parse-dml-count (tag)
  (cond ((or (eq tag *insert-0-1-tag*) (equal tag "INSERT 0 1")) 1)
        ((or (eq tag *insert-0-0-tag*) (equal tag "INSERT 0 0")) 0)
        (t
         (let ((sp (and (stringp tag) (position #\Space tag :from-end t))))
           (if sp
               (handler-case (parse-integer tag :start (1+ sp)) (error () 0))
               0)))))

(defun %record-dml-counters (db stmt res)
  (declare (ignore stmt))
  (when (and db (exec-result-p res))
    (let ((n (%parse-dml-count (exec-result-tag res))))
      (setf (asql-db-last-changes db) n
            (asql-db-total-changes db) (+ (or (asql-db-total-changes db) 0) n)))))

(defun %exec-dml-with-counters (db stmt fn)
  (handler-case
      (let ((res (funcall fn)))
        (%record-dml-counters db stmt res)
        res)
    (error (e)
      (when (= *trigger-depth* 0)
        (setf (asql-db-last-changes db) 0))
      (error e))))

(defun %call-with-ctes (ctes db params fn)
  "Materialize CTES in order (matching EXEC-WITH) and call FN with *CTE-ENV* bound."
  (if (null ctes)
      (funcall fn)
      (let ((env *cte-env*))
        (dolist (c ctes)
          (let ((*cte-env* env))
            (multiple-value-bind (cols rows) (exec-cte-def c db params env)
              (let ((names (cte-def-columns c)))
                (when names
                  (let ((nv (list-to-vec names)))
                    (unless (= (length nv) (length cols))
                      (error 'sql-runtime-error :code "42601"
                             :message (format nil "table ~A has ~D values for ~D columns"
                                              (cte-def-name c) (length cols)
                                              (length nv))))
                    (setq cols nv))))
              (setq env (acons (cte-def-name c)
                               (cons (vec-copy cols) (mapcar #'vec-copy rows))
                               env)))))
        (let ((*cte-env* env))
          (funcall fn)))))

(defun exec-statement-1 (db stmt params)
  (let* ((*current-exec-db* db)
         (att (asql-db-attached db))
         (has-att (and att (> (hash-table-count att) 0)))
         (pv (cond ((null params) nil)
                   ((vectorp params) params)
                   (t (coerce params 'vector)))))
    ;; Zero-closure, zero-unwind-protect fast path for read-only queries
    ;; when no ATTACHed databases are active.
    (when (and (not has-att)
               (or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
                   (stmt-values-p stmt)))
      (multiple-value-bind (cols rows) (exec-select stmt db pv nil)
        (return-from exec-statement-1
          (make-exec-result :columns (vec-to-list cols)
                            :rows (mapcar #'vec-to-list rows)
                            :command-p nil
                            :tag (%select-tag (length rows))))))
    ;; Zero-closure fast path for INSERT when no ATTACH, no CTEs, and no FTS/R-Tree.
    (when (and (not has-att)
               (stmt-insert-p stmt)
               (null (asql.sql::stmt-insert-ctes stmt))
               (not (%db-has-fts-tables-p db)))
      (handler-case
          (let ((res (exec-insert db stmt pv)))
            (%record-dml-counters db stmt res)
            (return-from exec-statement-1 res))
        (error (e)
          (when (= *trigger-depth* 0)
            (setf (asql-db-last-changes db) 0))
          (error e))))
    (let ((was-tx-active (asql-db-tx-active db)))
      (when (and has-att
                 (not was-tx-active)
                 (not (asql.sql::stmt-attach-p stmt))
                 (not (asql.sql::stmt-detach-p stmt))
                 (fboundp 'attach-refresh-attached-dbs))
        (funcall 'attach-refresh-attached-dbs db))
      (unwind-protect
           (let ((res
                   (cond
                     ((or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
                          (stmt-values-p stmt))
                      (multiple-value-bind (cols rows) (exec-select stmt db pv nil)
                        (make-exec-result :columns (vec-to-list cols)
                                          :rows (mapcar #'vec-to-list rows)
                                          :command-p nil
                                          :tag (%select-tag (length rows)))))
                     ((stmt-insert-p stmt)
                      (%exec-dml-with-counters
                       db stmt
                       (lambda ()
                         (%call-with-ctes
                          (asql.sql::stmt-insert-ctes stmt) db pv
                          (lambda ()
                            (exec-with-rtree-check db (stmt-insert-table stmt)
                                                   (lambda () (exec-insert db stmt pv))))))))
                     ((stmt-update-p stmt)
                      (%exec-dml-with-counters
                       db stmt
                       (lambda ()
                         (%call-with-ctes
                          (asql.sql::stmt-update-ctes stmt) db pv
                          (lambda ()
                            (exec-with-rtree-check db (stmt-update-table stmt)
                                                   (lambda () (exec-update db stmt pv))))))))
                     ((stmt-delete-p stmt)
                      (%exec-dml-with-counters
                       db stmt
                       (lambda ()
                         (%call-with-ctes
                          (asql.sql::stmt-delete-ctes stmt) db pv
                          (lambda () (exec-delete db stmt pv))))))
                     ((stmt-create-table-p stmt) (exec-create-table db stmt))
                     ((stmt-create-table-as-p stmt) (exec-create-table-as db stmt pv))
                     ((stmt-create-virtual-table-p stmt) (exec-create-virtual-table db stmt))
                     ((stmt-create-view-p stmt) (exec-create-view db stmt))
                     ((stmt-drop-view-p stmt) (exec-drop-view db stmt))
                     ((stmt-create-trigger-p stmt) (exec-create-trigger db stmt))
                     ((stmt-drop-trigger-p stmt) (exec-drop-trigger db stmt))
                     ((stmt-alter-add-p stmt) (exec-alter-add-column db stmt))
                     ((stmt-alter-drop-column-p stmt) (exec-alter-drop-column db stmt))
                     ((stmt-pragma-p stmt) (exec-pragma db stmt))
                     ((asql.sql::stmt-explain-p stmt) (exec-explain db stmt pv))
                     ((asql.sql::stmt-vacuum-p stmt) (exec-vacuum db stmt))
                     ((asql.sql::stmt-reindex-p stmt) (exec-reindex db stmt))
                     ((asql.sql::stmt-analyze-p stmt)
                      (exec-analyze db (asql.sql::stmt-analyze-schema stmt)
                                    (asql.sql::stmt-analyze-name stmt)))
                     ((asql.sql::stmt-attach-p stmt) (exec-attach db stmt pv))
                     ((asql.sql::stmt-detach-p stmt) (exec-detach db stmt))
                     ((stmt-alter-rename-table-p stmt) (exec-alter-rename-table db stmt))
                     ((stmt-alter-rename-column-p stmt) (exec-alter-rename-column db stmt))
                     ((stmt-drop-table-p stmt) (exec-drop-table db stmt))
                     ((stmt-create-index-p stmt) (exec-create-index db stmt))
                     ((stmt-drop-index-p stmt) (exec-drop-index db stmt))
                     ((stmt-begin-p stmt) (exec-begin db))
                     ((stmt-commit-p stmt)
                      ;; Persist attached dirty DBs BEFORE exec-commit clears tx-active /
                      ;; tx-snapshot, so a 40001/55P03/I/O failure on aux leaves main
                      ;; rollbackable (no 2PC super-journal if main later fails).
                      (when (and has-att was-tx-active
                                 (fboundp 'attach-persist-attached-dbs))
                        (funcall 'attach-persist-attached-dbs db))
                      (exec-commit db))
                     ((stmt-rollback-p stmt) (exec-rollback db))
                     ((stmt-rollback-to-p stmt) (exec-rollback-to db (stmt-rollback-to-name stmt)))
                     ((stmt-savepoint-p stmt) (exec-savepoint db (stmt-savepoint-name stmt)))
                     ((stmt-release-p stmt) (exec-release db (stmt-release-name stmt)))
                     ((asql.sql::stmt-set-p stmt) (exec-set db stmt))
                     ((asql.sql::stmt-show-p stmt) (exec-show db stmt))
                     ((asql.sql::stmt-reset-p stmt) (exec-reset db stmt))
                     (t (error 'sql-unsupported-error
                               :message (format nil "unsupported statement ~S" stmt))))))
             (when has-att
               (cond
                 ((stmt-begin-p stmt)
                  (when (fboundp 'attach-begin-snapshot)
                    (funcall 'attach-begin-snapshot db)))
                 ((stmt-savepoint-p stmt)
                  (when (and (not was-tx-active) (asql-db-tx-active db)
                             (fboundp 'attach-begin-snapshot))
                    (funcall 'attach-begin-snapshot db))
                  (when (fboundp 'attach-savepoint)
                    (funcall 'attach-savepoint db (stmt-savepoint-name stmt))))
                 ((stmt-release-p stmt)
                  (when (fboundp 'attach-release-savepoint)
                    (funcall 'attach-release-savepoint db (stmt-release-name stmt))))
                 ((stmt-rollback-to-p stmt)
                  (when (fboundp 'attach-rollback-to-savepoint)
                    (funcall 'attach-rollback-to-savepoint db (stmt-rollback-to-name stmt))))
                 ((stmt-rollback-p stmt)
                  (when (fboundp 'attach-rollback-attached-dbs)
                    (funcall 'attach-rollback-attached-dbs db)))
                 ((stmt-commit-p stmt)
                  nil)
                 ((and (not (asql.sql::stmt-attach-p stmt))
                       (not (asql.sql::stmt-detach-p stmt)))
                  (when (fboundp 'attach-record-stmt-dirty)
                    (funcall 'attach-record-stmt-dirty db stmt))
                  (when (and (not (asql-db-tx-active db))
                             (fboundp 'attach-persist-attached-dbs))
                    (funcall 'attach-persist-attached-dbs db)))))
             res)
        (when (stmt-schema-mutating-p stmt)
          (db-clear-parse-cache db))
        ;; keep the FTS5 inverted index of a virtual table in sync with its rows
        (when (%db-has-fts-tables-p db)
          (fts5-sync-statement db stmt))))))

;;;; ---------------------------------------------------------------------------
;;;; Catalog virtual tables (sqlite_master/sqlite_schema/sqlite_sequence/
;;;; pragma_database_list), implicit rowid augmentation, REINDEX collations
;;;; ---------------------------------------------------------------------------

(defun %reindex-collation-p (name)
  "True when NAME is a built-in SQLite collation name accepted by REINDEX."
  (and (stringp name)
       (member (string-upcase name) '("BINARY" "NOCASE" "RTRIM") :test #'string=)))

(defun %reindex-collation (db coll-name)
  "Rebuild every main-schema index referencing collation COLL-NAME."
  (let ((target (string-upcase coll-name))
        (ih (asql-db-indexes db))
        (keys nil))
    (when ih
      (maphash (lambda (k ix)
                 (let ((tbl (find-table db (asql-index-table ix))))
                   (when tbl
                     (let ((matched nil)
                           (kexprs (asql-index-key-exprs ix)))
                       (if kexprs
                           (dolist (e kexprs)
                             (when (string-equal (index-key-expr-collation e tbl db) target)
                               (setq matched t)))
                           (let ((cols (asql-table-columns tbl))
                                 (cnames (table-col-names tbl)))
                             (dolist (cn (asql-index-columns ix))
                               (let ((pos (position cn cnames :test #'string=)))
                                 (when (and pos
                                            (string-equal
                                             (or (colinfo-collation (aref cols pos)) "BINARY")
                                             target))
                                   (setq matched t))))))
                       (when matched (push k keys))))))
               ih)
      (dolist (k keys)
        (reindex-index-in db ih k (gethash k ih))))))

(defun %catalog-sorted-entries (ht)
  "Return ((KEY . VALUE) ...) from hash table HT sorted by KEY."
  (let ((out nil))
    (when ht
      (maphash (lambda (k v) (push (cons k v) out)) ht))
    (sort out #'string< :key #'car)))

(defun %catalog-col-sql (ci &optional suppress-pk-p)
  "Reconstruct one column definition fragment for sqlite_schema.sql."
  (with-output-to-string (s)
    (write-string (colinfo-name ci) s)
    (when (and (colinfo-type-given ci) (colinfo-type ci) (> (length (colinfo-type ci)) 0))
      (write-char #\Space s)
      (write-string (colinfo-type ci) s))
    (when (and (colinfo-primary-key ci) (not suppress-pk-p))
      (write-string " PRIMARY KEY" s)
      (when (colinfo-autoincrement ci)
        (write-string " AUTOINCREMENT" s)))
    (when (colinfo-not-null-declared ci)
      (write-string " NOT NULL" s))
    (when (colinfo-unique ci)
      (write-string " UNIQUE" s))
    (when (colinfo-default-text ci)
      (write-string " DEFAULT " s)
      (write-string (colinfo-default-text ci) s))
    (when (and (colinfo-collation ci)
               (not (string-equal (colinfo-collation ci) "BINARY")))
      (write-string " COLLATE " s)
      (write-string (colinfo-collation ci) s))
    (when (colinfo-generated-text ci)
      (write-string " AS (" s)
      (write-string (colinfo-generated-text ci) s)
      (write-string (if (colinfo-generated-stored-p ci) ") STORED" ") VIRTUAL") s))))

(defun %catalog-table-sql (name tbl)
  "Reconstruct CREATE TABLE SQL for sqlite_schema.sql."
  (let* ((cols (asql-table-columns tbl))
         (pk-idxs (pk-column-indices tbl))
         (multi-pk-p (> (length pk-idxs) 1))
         (parts nil))
    (dotimes (i (length cols))
      (push (%catalog-col-sql (aref cols i) multi-pk-p) parts))
    (when multi-pk-p
      (push (format nil "PRIMARY KEY(~{~A~^, ~})"
                    (mapcar (lambda (idx) (colinfo-name (aref cols idx))) pk-idxs))
            parts))
    (dolist (uc (asql-table-uniques tbl))
      (push (format nil "UNIQUE(~{~A~^, ~})" uc) parts))
    (with-output-to-string (s)
      (format s "CREATE TABLE ~A (~{~A~^, ~})" name (nreverse parts))
      (when (asql-table-strict tbl)
        (write-string " STRICT" s))
      (when (asql-table-without-rowid tbl)
        (write-string " WITHOUT ROWID" s)))))

(defun %catalog-vtab-sql (name ft)
  "Reconstruct CREATE VIRTUAL TABLE SQL for sqlite_schema.sql."
  (format nil "CREATE VIRTUAL TABLE ~A USING ~A(~{~A~^, ~})"
          name (fts-table-module ft) (vec-to-list (fts-table-columns ft))))

(defun %catalog-index-sql (ix)
  "Reconstruct CREATE [UNIQUE ]INDEX SQL for sqlite_schema.sql."
  (let ((keys (or (asql-index-key-texts ix) (asql-index-columns ix)))
        (pred (asql-index-predicate-text ix)))
    (with-output-to-string (s)
      (format s "CREATE ~AINDEX ~A ON ~A(~{~A~^, ~})"
              (if (asql-index-unique ix) "UNIQUE " "")
              (asql-index-name ix)
              (base-table-name (asql-index-table ix))
              keys)
      (when pred
        (write-string " WHERE " s)
        (write-string pred s)))))

(defun %catalog-view-sql (v)
  "Reconstruct CREATE VIEW SQL for sqlite_schema.sql."
  (let ((cols (asql-view-columns v)))
    (if cols
        (format nil "CREATE VIEW ~A(~{~A~^, ~}) AS ~A"
                (asql-view-name v) cols (asql-view-query-text v))
        (format nil "CREATE VIEW ~A AS ~A"
                (asql-view-name v) (asql-view-query-text v)))))

(defun %sqlite-schema-rootpage (ht key default-page)
  (let ((entry (and ht (gethash key ht))))
    (cond ((consp entry) (car entry))
          ((integerp entry) entry)
          (t default-page))))

(defun %sqlite-schema-rows (db mode)
  "Return 5-column vectors #(type name tbl_name rootpage sql) for MODE:
:MAIN, :TEMP, or an ATTACHED-SCHEMA struct."
  (let ((rows nil)
        (next-page 2)
        (fts-ht (cond ((eq mode :main) (db-fts-tables db))
                      ((and (attached-schema-p mode) (attached-schema-db mode))
                       (db-fts-tables (attached-schema-db mode)))
                      (t nil)))
        (tbl-ht (cond ((eq mode :main) (asql-db-tables db))
                      ((eq mode :temp) (db-temp-tables db))
                      ((attached-schema-p mode) (attached-schema-tables mode))
                      (t nil)))
        (idx-ht (cond ((eq mode :main) (asql-db-indexes db))
                      ((eq mode :temp) (db-temp-indexes db))
                      ((attached-schema-p mode) (attached-schema-indexes mode))
                      (t nil)))
        (view-ht (cond ((eq mode :main) (db-main-views db))
                       ((eq mode :temp) (db-temp-views db))
                       ((and (attached-schema-p mode) (attached-schema-db mode))
                        (db-main-views (attached-schema-db mode)))
                       (t nil)))
        (trig-ht (cond ((eq mode :main) (%main-trigger-hash db))
                       ((eq mode :temp) (db-temp-triggers db))
                       ((and (attached-schema-p mode) (attached-schema-db mode))
                        (%main-trigger-hash (attached-schema-db mode)))
                       (t nil)))
        (auto-ht (cond ((eq mode :main) (db-main-autoinc db))
                       ((eq mode :temp) (db-temp-autoinc db))
                       ((and (attached-schema-p mode) (attached-schema-db mode))
                        (db-main-autoinc (attached-schema-db mode)))
                       (t nil)))
        (layout (cond ((eq mode :main) (asql-db-layout db))
                      ((and (attached-schema-p mode) (attached-schema-db mode))
                       (asql-db-layout (attached-schema-db mode)))
                      (t nil)))
        (broots (cond ((eq mode :main) (asql-db-btree-roots db))
                      ((and (attached-schema-p mode) (attached-schema-db mode))
                       (asql-db-btree-roots (attached-schema-db mode)))
                      (t nil))))
    ;; 1. Tables (regular + virtual)
    (let ((has-autoinc (and auto-ht (> (hash-table-count auto-ht) 0)))
          (attached-p (attached-schema-p mode)))
      (dolist (pair (%catalog-sorted-entries tbl-ht))
        (let* ((k (car pair))
               (tbl (cdr pair))
               (bname (base-table-name k))
               (ft (and fts-ht
                        (or (gethash k fts-ht)
                            (gethash (string-downcase k) fts-ht)
                            (and attached-p
                                 (or (gethash bname fts-ht)
                                     (gethash (string-downcase bname) fts-ht)))))))
          (multiple-value-bind (sc base) (db-schema-qualifier k)
            (declare (ignore base))
            (when (or (not (eq mode :main))
                      (null (db-normal-schema-name sc)))
              (if ft
                  (push (vector "table" bname bname 0 (%catalog-vtab-sql bname ft)) rows)
                  (let ((rp (%sqlite-schema-rootpage
                             layout (if attached-p bname k) next-page)))
                    (when (= rp next-page) (incf next-page))
                    (push (vector "table" bname bname rp (%catalog-table-sql bname tbl)) rows)
                    (when (table-autoincrement-colidx tbl)
                      (setq has-autoinc t))
                    ;; Implicit sqlite_autoindex_<table>_<n> entries for UNIQUE / non-IPK PK.
                    ;; WITHOUT ROWID skips emitting the PK autoindex but still reserves its slot.
                    (let ((ai 0)
                          (cols (asql-table-columns tbl))
                          (pk-idxs (pk-column-indices tbl)))
                      (when (and pk-idxs (null (table-integer-pk-colidx tbl)))
                        (incf ai)
                        (unless (asql-table-without-rowid tbl)
                          (let ((arp next-page))
                            (incf next-page)
                            (push (vector "index" (format nil "sqlite_autoindex_~A_~D" bname ai)
                                          bname arp +sql-null+)
                                  rows))))
                      (dotimes (i (length cols))
                        (when (colinfo-unique (aref cols i))
                          (incf ai)
                          (let ((arp next-page))
                            (incf next-page)
                            (push (vector "index" (format nil "sqlite_autoindex_~A_~D" bname ai)
                                          bname arp +sql-null+)
                                  rows))))
                      (dolist (uc (asql-table-uniques tbl))
                        (declare (ignore uc))
                        (incf ai)
                        (let ((arp next-page))
                          (incf next-page)
                          (push (vector "index" (format nil "sqlite_autoindex_~A_~D" bname ai)
                                        bname arp +sql-null+)
                                rows))))))))))
      ;; 2. Implicit sqlite_sequence entry when any table uses AUTOINCREMENT
      (when has-autoinc
        (let ((rp next-page))
          (incf next-page)
          (push (vector "table" "sqlite_sequence" "sqlite_sequence" rp
                        "CREATE TABLE sqlite_sequence(name,seq)")
                rows))))
    ;; 3. Indexes
    (dolist (pair (%catalog-sorted-entries idx-ht))
      (let* ((ix (cdr pair))
             (iname (asql-index-name ix))
             (tname (base-table-name (asql-index-table ix)))
             (rp (%sqlite-schema-rootpage broots (car pair) next-page)))
        (when (= rp next-page) (incf next-page))
        (push (vector "index" iname tname rp (%catalog-index-sql ix)) rows)))
    ;; 4. Views
    (dolist (pair (%catalog-sorted-entries view-ht))
      (let* ((v (cdr pair))
             (vname (asql-view-name v)))
        (push (vector "view" vname vname 0 (%catalog-view-sql v)) rows)))
    ;; 5. Triggers
    (dolist (pair (%catalog-sorted-entries trig-ht))
      (let* ((tr (cdr pair))
             (trname (asql-trigger-name tr))
             (tname (base-table-name (asql-trigger-table tr))))
        (push (vector "trigger" trname tname 0 (asql-trigger-body-text tr)) rows)))
    (nreverse rows)))

(defun %schema-has-autoinc-table-p (tbl-ht)
  "True when any table in hash table TBL-HT declares an AUTOINCREMENT column."
  (when tbl-ht
    (maphash (lambda (k tbl)
               (declare (ignore k))
               (when (table-autoincrement-colidx tbl)
                 (return-from %schema-has-autoinc-table-p t)))
             tbl-ht))
  nil)

(defun %sqlite-sequence-rows (db mode)
  "Return 2-column vectors #(name seq) from DB's AUTOINCREMENT state for MODE
(:MAIN, :TEMP, :UNQUAL, or an ATTACHED-SCHEMA struct)."
  (let* ((ht (cond
               ((eq mode :temp) (asql-db-temp-autoinc db))
               ((eq mode :main) (db-main-autoinc db))
               ((attached-schema-p mode)
                (and (attached-schema-db mode)
                     (db-main-autoinc (attached-schema-db mode))))
               ((eq mode :unqual)
                (if (or (and (asql-db-temp-autoinc db)
                             (> (hash-table-count (asql-db-temp-autoinc db)) 0))
                        (%schema-has-autoinc-table-p (asql-db-temp-tables db)))
                    (asql-db-temp-autoinc db)
                    (db-main-autoinc db)))
               (t nil)))
         (rows nil))
    (dolist (pair (%catalog-sorted-entries ht))
      (push (vector (base-table-name (car pair)) (cdr pair)) rows))
    (nreverse rows)))

(defun %pragma-database-list-rows (db)
  "Return 3-column vectors #(seq name file) reusing EXEC-PRAGMA \"database_list\"."
  (let ((res (exec-pragma db (make-stmt-pragma :name "database_list"))))
    (mapcar #'list-to-vec (exec-result-rows res))))

(defun %catalog-virtual-source (db schema name)
  "If SCHEMA.NAME names sqlite_master/sqlite_schema/sqlite_temp_master/
sqlite_temp_schema/sqlite_sequence/pragma_database_list, return
(values COLS-VEC ROWS-LIST T); otherwise NIL."
  (let ((lc (string-downcase name))
        (s (and schema (string-downcase schema))))
    (cond
      ((or (string= lc "sqlite_master") (string= lc "sqlite_schema"))
       (let ((mode (cond
                     ((or (null s) (string= s "main") (string= s "public")) :main)
                     ((string= s "temp") :temp)
                     (t (or (attached-schema db s)
                            (error 'sql-runtime-error :code "HY000"
                                   :message (format nil "unknown database ~A" schema)))))))
         (values (vector "type" "name" "tbl_name" "rootpage" "sql")
                 (%sqlite-schema-rows db mode)
                 t)))
      ((or (string= lc "sqlite_temp_master") (string= lc "sqlite_temp_schema"))
       (when (or (null s) (string= s "temp"))
         (values (vector "type" "name" "tbl_name" "rootpage" "sql")
                 (%sqlite-schema-rows db :temp)
                 t)))
      ((string= lc "sqlite_sequence")
       (let ((mode (cond
                     ((null s) :unqual)
                     ((or (string= s "main") (string= s "public")) :main)
                     ((string= s "temp") :temp)
                     (t (or (attached-schema db s)
                            (error 'sql-runtime-error :code "HY000"
                                   :message (format nil "unknown database ~A" schema)))))))
         (values (vector "name" "seq")
                 (%sqlite-sequence-rows db mode)
                 t)))
      ((string= lc "pragma_database_list")
       (when (or (null s) (string= s "main") (string= s "public") (string= s "temp"))
         (values (vector "seq" "name" "file")
                 (%pragma-database-list-rows db)
                 t)))
      (t (values nil nil nil)))))

(defun %table-missing-rowid-aliases (orig-cols)
  "Return the subset of (\"rowid\" \"_rowid_\" \"oid\") not present in ORIG-COLS."
  (let ((extras nil))
    (dolist (cand '("rowid" "_rowid_" "oid"))
      (let ((exists nil))
        (dotimes (i (length orig-cols))
          (when (string-equal (aref orig-cols i) cand)
            (setq exists t)
            (return)))
        (unless exists (push cand extras))))
    (nreverse extras)))

(defun %augment-col-names-with-rowid (tbl)
  "Return augmented column-name vector for TBL with missing rowid/_rowid_/oid
aliases appended (and registered in *IMPLICIT-ROWID-ORIG-COLS*), or the
original vector when WITHOUT ROWID or when all three aliases are real columns."
  (let ((orig-cols (table-col-name-vec tbl)))
    (when (asql-table-without-rowid tbl)
      (return-from %augment-col-names-with-rowid (values orig-cols nil)))
    (let ((extras (%table-missing-rowid-aliases orig-cols)))
      (if (null extras)
          (values orig-cols nil)
          (let* ((n-orig (length orig-cols))
                 (n-total (+ n-orig (length extras)))
                 (aug-cols (make-array n-total)))
            (dotimes (i n-orig) (setf (aref aug-cols i) (aref orig-cols i)))
            (let ((j n-orig))
              (dolist (ex extras)
                (setf (aref aug-cols j) ex)
                (incf j)))
            (when *implicit-rowid-orig-cols*
              (setf (gethash aug-cols *implicit-rowid-orig-cols*) orig-cols))
            (values aug-cols extras))))))

(defun %augment-table-with-rowid (tbl alias)
  "Return an RSOURCE for TBL with missing rowid/_rowid_/oid aliases appended.
Leaves WITHOUT ROWID tables and real columns named rowid/_rowid_/oid untouched."
  (let ((rows (asql-table-rows tbl)))
    (multiple-value-bind (aug-cols extras) (%augment-col-names-with-rowid tbl)
      (if (null extras)
          (make-rsource :groups (list (cons alias aug-cols))
                        :rows (copy-list rows))
          (let* ((n-total (length aug-cols))
                 (n-extra (length extras))
                 (n-orig (- n-total n-extra))
                 (ipk-idx (table-integer-pk-colidx tbl))
                 (aug-rows nil)
                 (idx 0))
            (dolist (r rows)
              (incf idx)
              (let ((rid (if (and ipk-idx (integerp (aref r ipk-idx)))
                             (aref r ipk-idx)
                             idx))
                    (nr (make-array n-total)))
                (dotimes (i n-orig) (setf (aref nr i) (aref r i)))
                (dotimes (j n-extra) (setf (aref nr (+ n-orig j)) rid))
                (push nr aug-rows)))
            (make-rsource :groups (list (cons alias aug-cols))
                          :rows (nreverse aug-rows)))))))

(defun %strip-rowid-groups (groups)
  "Return GROUPS with synthetic rowid alias vectors mapped back to originals."
  (if (and *implicit-rowid-orig-cols*
           (> (hash-table-count *implicit-rowid-orig-cols*) 0))
      (mapcar (lambda (g)
                (let ((orig (gethash (cdr g) *implicit-rowid-orig-cols*)))
                  (if orig (cons (car g) orig) g)))
              groups)
      groups))

(defun %strip-rowid-rsource (rs)
  "Return a shallow RSOURCE whose group name vectors strip synthetic rowid
aliases (for NATURAL JOIN column matching)."
  (if (and *implicit-rowid-orig-cols*
           (> (hash-table-count *implicit-rowid-orig-cols*) 0))
      (make-rsource :groups (%strip-rowid-groups (rsource-groups rs))
                    :rows (rsource-rows rs))
      rs))

(defun build-from (ref db params outers)
  (cond
    ((table-ref-p ref)
     (let* ((name (table-ref-name ref))
            (schema (asql.sql::table-ref-schema ref))
            (alias (or (table-ref-alias ref) name))
            (cte (and (pg-real-schema-name-p schema) (cte-lookup name))))
       (if cte
           (make-rsource :groups (list (cons alias (vec-copy (car cte))))
                         :rows (copy-list (cdr cte)))
           (multiple-value-bind (kind obj) (relation-resolve db schema name)
             (cond
               ((eq kind :view) (expand-view-source db obj alias params))
               ((eq kind :table)
                (if *implicit-rowid-active*
                    (%augment-table-with-rowid obj alias)
                    (make-rsource :groups (list (cons alias (table-col-name-vec obj)))
                                  :rows (copy-list (asql-table-rows obj)))))
               (t (multiple-value-bind (ccols crows cfound)
                      (%catalog-virtual-source db schema name)
                    (cond
                      (cfound
                       (make-rsource :groups (list (cons alias ccols))
                                     :rows crows))
                      ((pg-catalog-ref-p schema name)
                       (multiple-value-bind (cols rows) (pg-catalog-table db name)
                         (if cols
                             (make-rsource :groups (list (cons alias (list-to-vec cols)))
                                           :rows (copy-list rows))
                             (error 'sql-runtime-error :code "42P01"
                                    :message (format nil "no such table: pg_catalog.~A" name)))))
                      (t (error 'sql-runtime-error :code "42P01"
                                :message (format nil "no such table: ~A"
                                                 (if (or (null schema) (string= schema "public"))
                                                     name
                                                     (concatenate 'string schema "." name)))))))))))))
    ((subquery-ref-p ref)
     (let ((inner (make-ectx :frame (make-rowframe :groups nil) :outers outers
                             :db db :params params)))
       (multiple-value-bind (cols rws)
           (exec-select (subquery-ref-query ref) db params inner)
         (make-rsource :groups (list (cons (subquery-ref-alias ref) (vec-copy cols)))
                       :rows rws))))
    ((join-ref-p ref)
     (let* ((l (build-from (join-ref-left ref) db params outers))
            (r (build-from (join-ref-right ref) db params outers))
            (jtype (join-ref-type ref))
            (natural (join-ref-natural ref))
            (using (join-ref-using ref))
            (lgroups (rsource-groups l))
            (rgroups (rsource-groups r))
            (groups (append lgroups rgroups))
            (lrows (rsource-rows l))
            (rrows (rsource-rows r))
            (lwidth (rsource-width l))
            (rwidth (rsource-width r))
            (on (join-ref-on ref))
            (keys nil) (residual nil) (plan nil) (rows nil))
       (when natural
         (setq using (natural-join-columns (%strip-rowid-rsource l)
                                           (%strip-rowid-rsource r))))
       (cond
         ((eq jtype :cross)
          (let ((acc nil))
            (dolist (lr lrows)
              (dolist (rr rrows) (push (concat-rows lr rr) acc)))
            (setq rows (nreverse acc))))
         (t
          (when using (setq keys (using-join-keys l r using)))
          (unless keys
            (setq plan (when on (analyze-join-on on groups (combined-group-offsets groups) lwidth))
                  keys (car plan) residual (cadr plan)))
          (setq rows (if (and keys (not (nocase-join-p on using db)))
                         (hash-join-rows lrows rrows keys residual groups outers db params
                                         jtype lwidth rwidth)
                         (let ((eff-on (if (and (null on) using)
                                           (let ((eqs nil))
                                             (dolist (col using)
                                               (let ((la (car (find-if (lambda (g) (find col (cdr g) :test #'string=)) lgroups)))
                                                     (ra (car (find-if (lambda (g) (find col (cdr g) :test #'string=)) rgroups))))
                                                 (push (make-binary-expr
                                                        :op :eq
                                                        :left (make-col-expr :table la :name col)
                                                        :right (make-col-expr :table ra :name col))
                                                       eqs)))
                                             (reduce (lambda (a b)
                                                       (make-binary-expr :op :and :left a :right b))
                                                     (nreverse eqs)))
                                           on)))
                           (nested-loop-join lrows rrows eff-on groups outers db params
                                             jtype lwidth rwidth))))
          (when using
            (multiple-value-setq (rows groups)
              (add-using-group rows lwidth lgroups rgroups using keys)))))
       (make-rsource :groups groups :rows rows)))
    (t (error 'sql-unsupported-error
              :message (format nil "unsupported FROM item ~S" ref)))))

(defun prepare-from (ref db env frames)
  (cond
    ((null ref) nil)
    ((asql.sql::table-ref-p ref)
     (let* ((name (asql.sql::table-ref-name ref))
            (schema (asql.sql::table-ref-schema ref))
            (alias (or (asql.sql::table-ref-alias ref) name))
            (cte (and (pg-real-schema-name-p schema) (prepare-cte-lookup env name))))
       (cond
         (cte (list (cons alias cte)))
         (t (multiple-value-bind (kind obj) (relation-resolve db schema name)
              (cond
                ((eq kind :view)
                 (list (cons alias (coerce (prepare-view-cols db obj) 'vector))))
                ((eq kind :table)
                 (if *implicit-rowid-active*
                     (list (cons alias (nth-value 0 (%augment-col-names-with-rowid obj))))
                     (list (cons alias (table-col-name-vec obj)))))
                (t (multiple-value-bind (ccols crows cfound)
                       (%catalog-virtual-source db schema name)
                     (declare (ignore crows))
                     (cond
                       (cfound
                        (list (cons alias ccols)))
                       ((pg-catalog-ref-p schema name)
                        (multiple-value-bind (cols rows) (pg-catalog-table db name)
                          (declare (ignore rows))
                          (if cols
                              (list (cons alias (list-to-vec cols)))
                              (error 'sql-runtime-error :code "42P01"
                                     :message (format nil "no such table: pg_catalog.~A" name)))))
                       (t (error 'sql-runtime-error :code "42P01"
                                 :message (format nil "no such table: ~A"
                                                  (if (or (null schema) (string= schema "public"))
                                                      name
                                                      (concatenate 'string schema "." name))))))))))))))
    ((asql.sql::subquery-ref-p ref)
     (let ((cols (prepare-query (asql.sql::subquery-ref-query ref) db env frames)))
       (list (cons (asql.sql::subquery-ref-alias ref) (list-to-vec cols)))))
    ((asql.sql::join-ref-p ref)
     (let* ((l (prepare-from (asql.sql::join-ref-left ref) db env frames))
            (r (prepare-from (asql.sql::join-ref-right ref) db env frames))
            (combined (append l r))
            (on (asql.sql::join-ref-on ref))
            (using (asql.sql::join-ref-using ref))
            (natural (asql.sql::join-ref-natural ref)))
       (when natural
         (setq using (prepare-natural-using (%strip-rowid-groups l)
                                            (%strip-rowid-groups r))))
       (when on (prepare-expr on (cons combined frames) env db))
       (when using
         (dolist (c using)
           (unless (and (prepare-groups-have-col-p l c)
                        (prepare-groups-have-col-p r c))
             (error 'sql-runtime-error :code "42703"
                    :message (format nil "cannot join using column ~A - column not present in both tables" c))))
         (setq combined (append combined
                                (list (cons *using-group-alias* (list-to-vec using))))))
       combined))
    (t (error 'sql-unsupported-error
              :message (format nil "unsupported FROM item ~S" ref)))))

(defvar *orig-prepare-query* (symbol-function 'prepare-query))
(defvar *orig-prepare-star-names* (symbol-function 'prepare-star-names))

(defun prepare-star-names (groups tbl)
  (funcall *orig-prepare-star-names* (%strip-rowid-groups groups) tbl))

(defun prepare-query (stmt db env frames)
  (let* ((use-rowid (%stmt-uses-implicit-rowid-p stmt))
         (*implicit-rowid-active* use-rowid)
         (*implicit-rowid-orig-cols* (when use-rowid (make-hash-table :test 'eq))))
    (funcall *orig-prepare-query* stmt db env frames)))

;;;; ===========================================================================
;;;; P1-ENGINE-DDL-FIXES: attached-schema hash init, expression/collation
;;;; unique indexes, ALTER TABLE ADD/DROP COLUMN validation.
;;;; ===========================================================================

(defun %attached-tables (sc)
  (or (attached-schema-tables sc)
      (setf (attached-schema-tables sc) (make-hash-table :test 'equal))))

(defun %attached-indexes (sc)
  (or (attached-schema-indexes sc)
      (setf (attached-schema-indexes sc) (make-hash-table :test 'equal))))

(defun db-tables-for (db name)
  "The table hash an object named NAME lives in: its ATTACHed schema or main.
An unknown schema qualifier is refused loudly (SQLite's unknown database)."
  (multiple-value-bind (schema base) (db-schema-qualifier name)
    (declare (ignore base))
    (let ((ns (db-normal-schema-name schema)))
      (cond
        ((null ns) (asql-db-tables db))
        (t (let ((sc (attached-schema db ns)))
             (cond (sc (%attached-tables sc))
                   (t (error 'sql-runtime-error :code "HY000"
                             :message (format nil "unknown database ~A" schema))))))))))

(defun db-index-hashes (db)
  "Every index hash of DB: main first, then each ATTACHed schema."
  (let ((out (list (asql-db-indexes db)))
        (h (asql-db-attached db)))
    (when h
      (maphash (lambda (k v) (declare (ignore k)) (push (%attached-indexes v) out)) h))
    out))

(defun db-index-hash-for-table (db table-key)
  "The index hash owning indexes over TABLE-KEY: its ATTACHed schema or main."
  (multiple-value-bind (schema base) (db-schema-qualifier table-key)
    (declare (ignore base))
    (let ((ns (db-normal-schema-name schema)))
      (if ns
          (let ((sc (attached-schema db ns)))
            (if sc (%attached-indexes sc) (asql-db-indexes db)))
          (asql-db-indexes db)))))

(defun find-table (db name)
  "The table NAME names (schema-qualified through an ATTACHed schema or main)."
  (when (stringp name)
    (multiple-value-bind (schema base) (db-schema-qualifier name)
      (let ((ns (db-normal-schema-name schema)))
        (cond
          ((null ns) (gethash base (asql-db-tables db)))
          (t (let ((sc (attached-schema db ns)))
               (cond (sc (let ((ht (attached-schema-tables sc)))
                           (and ht (gethash (concatenate 'string ns "." base) ht))))
                     (t (gethash name (asql-db-tables db)))))))))))

(defun exec-attach (db stmt params)
  "ATTACH [DATABASE] target AS name: delegates to EXEC-ATTACH-IMPL when loaded;
otherwise falls back to `:memory:'-only attach."
  (when (fboundp 'exec-attach-impl)
    (return-from exec-attach (funcall 'exec-attach-impl db stmt params)))
  (let* ((raw-name (asql.sql::stmt-attach-name stmt))
         (name (string-downcase raw-name))
         (target (eval-expr (asql.sql::stmt-attach-target stmt)
                            (make-ectx :frame (make-rowframe :groups nil)
                                       :db db :params params))))
    (when (asql-db-tx-active db)
      (error 'sql-runtime-error :code "25001"
             :message "cannot ATTACH database within transaction"))
    (cond
      ((member name '("main" "temp") :test #'string=)
       (error 'sql-runtime-error :code "HY000"
              :message (format nil "database ~A is already in use" raw-name)))
      ((attached-schema db name)
       (error 'sql-runtime-error :code "HY000"
              :message (format nil "database ~A is already in use" raw-name)))
      ((not (and (stringp target) (string= target ":memory:")))
       (error 'sql-unsupported-error
              :message (format nil "ATTACH of ~A is not supported: only ':memory:' databases can be attached"
                               (if (stringp target) target (format nil "~S" target)))))
      (t
       (let ((h (or (asql-db-attached db)
                    (setf (asql-db-attached db) (make-hash-table :test 'equal)))))
         (setf (gethash name h)
               (make-attached-schema :name name
                                     :tables (make-hash-table :test 'equal)
                                     :indexes (make-hash-table :test 'equal)))
         (make-exec-result :command-p t :tag "ATTACH"))))))

(defun check-expression-indexes (tbl all-rows db params)
  "Enforce the UNIQUE constraint of every expression/collation index of TBL,
respecting partial index predicates and attached/temp index hashes."
  (dolist (ix (table-indexes db tbl))
    (when (and (asql-index-unique ix)
               (asql-index-key-exprs ix))
      (validate-unique-index-on-rows ix tbl all-rows db params)))
  t)

(defun sqlite-const-default-expr-p (e)
  "T when E is a constant DEFAULT permitted by SQLite on ALTER TABLE ADD COLUMN
for a non-empty table (literal, or unary +/- numeric literal)."
  (cond ((lit-expr-p e) t)
        ((unary-expr-p e)
         (and (member (unary-expr-op e) '(:neg :plus))
              (lit-expr-p (unary-expr-arg e))
              (numberp (lit-expr-value (unary-expr-arg e)))))
        (t nil)))

(defun exec-alter-add-column (db stmt)
  "ALTER TABLE tbl ADD [COLUMN] col type [DEFAULT expr] [NOT NULL].
Existing rows are populated with the evaluated DEFAULT (or NULL).  Matches
SQLite by refusing non-constant DEFAULT expressions on non-empty tables."
  (let* ((name (stmt-alter-add-table stmt))
         (tbl (require-table db name))
         (cd (stmt-alter-add-col stmt))
         (cname (col-def-name cd))
         (cols (asql-table-columns tbl))
         (ncols (length cols))
         (cnames (table-col-names tbl)))
    (when (member cname cnames :test #'string=)
      (error 'sql-runtime-error :code "42701"
             :message (format nil "duplicate column name: ~A" cname)))
    (when (col-def-primary-key cd)
      (error 'sql-unsupported-error
             :message "ALTER TABLE ADD COLUMN ... PRIMARY KEY is not supported"))
    (when (col-def-unique cd)
      (error 'sql-unsupported-error
             :message "ALTER TABLE ADD COLUMN ... UNIQUE is not supported"))
    (when (and (asql-table-strict tbl)
               (let ((tp (col-def-type cd)))
                 (not (and (stringp tp)
                           (member (string-upcase (string-trim '(#\Space #\Tab) tp))
                                   *strict-types* :test #'string=)))))
      (error 'sql-runtime-error :code "42000"
             :message (format nil "unknown datatype for ~A.~A: ~A"
                              name cname (or (col-def-type cd) ""))))
    (when (and (asql.sql::col-def-generated-expr cd)
               (asql.sql::col-def-generated-stored-p cd))
      (error 'sql-runtime-error :code "42000"
             :message "cannot add a STORED generated column"))
    (let ((dflt (col-def-default cd)))
      (when (and dflt
                 (asql-table-rows tbl)
                 (not (sqlite-const-default-expr-p dflt)))
        (error 'sql-runtime-error :code "42000"
               :message "Cannot add a column with non-constant default"))
      (let* ((ec (make-ectx :frame (make-rowframe :groups nil) :db db :params nil))
             (dval (if dflt (eval-expr dflt ec) +sql-null+)))
        (when (and (col-def-not-null cd) (sql-null-p dval))
          (error 'sql-runtime-error :code "23502"
                 :message (format nil "Cannot add a NOT NULL column with default value NULL: ~A"
                                  cname)))
        (let ((newcols (make-array (1+ ncols)))
              (newrows nil))
          (dotimes (i ncols) (setf (aref newcols i) (aref cols i)))
          (setf (aref newcols ncols)
                (make-colinfo :name cname
                              :type (col-def-type cd)
                              :not-null (col-def-not-null cd)
                              :primary-key nil
                              :unique nil
                              :default dflt
                              :default-text (asql.sql::col-def-default-text cd)
                              :not-null-declared (asql.sql::col-def-not-null-declared cd)
                              :type-given (asql.sql::col-def-type-given cd)
                              :collation (string-upcase
                                          (or (asql.sql::col-def-collation cd) "BINARY"))
                              :generated-expr (asql.sql::col-def-generated-expr cd)
                              :generated-text (asql.sql::col-def-generated-text cd)
                              :generated-stored-p (asql.sql::col-def-generated-stored-p cd)
                              :pk-ordinal 0
                              :checks (col-def-checks cd)
                              :fks (col-def-references cd)))
          (dolist (r (asql-table-rows tbl))
            (let ((nr (make-array (1+ ncols))))
              (dotimes (i ncols) (setf (aref nr i) (aref r i)))
              (setf (aref nr ncols) dval)
              (push nr newrows)))
          (setq newrows (nreverse newrows))
          (when (asql.sql::col-def-generated-expr cd)
            (let ((probe (make-asql-table :name name :columns newcols :rows nil)))
              (dolist (r newrows) (compute-generated-columns probe r db nil))))
          (when (or (col-def-checks cd) (col-def-references cd))
            (let ((probe (make-asql-table :name name
                                          :columns newcols
                                          :rows newrows
                                          :checks (asql-table-checks tbl))))
              (validate-checks probe newrows db nil)
              (validate-foreign-keys probe newrows db)))
          (setf (asql-table-columns tbl) newcols
                (asql-table-rows tbl) newrows
                (asql-table-col-names-cache tbl) nil)
          (clear-table-row-caches tbl))))
    (db-mark-table-dirty db name)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defun %check-views-survive-drop-column (db tbl newcols)
  "Refuse DROP COLUMN if any currently valid view (main or temp) fails to
prepare against TBL with NEWCOLS installed."
  (let ((valid-views nil))
    (dolist (ht (list (db-main-views db) (db-temp-views db)))
      (when ht
        (maphash (lambda (k v)
                   (declare (ignore k))
                   (when (handler-case (progn (prepare-view-cols db v) t)
                           (error () nil))
                     (push v valid-views)))
                 ht)))
    (when valid-views
      (let ((saved-cols (asql-table-columns tbl))
            (saved-cache (asql-table-col-names-cache tbl)))
        (unwind-protect
             (progn
               (setf (asql-table-columns tbl) newcols
                     (asql-table-col-names-cache tbl) nil)
               (dolist (v valid-views)
                 (handler-case (prepare-view-cols db v)
                   (error (e)
                     (error 'sql-runtime-error :code "42000"
                            :message (format nil "error in view ~A after drop column: ~A"
                                             (asql-view-name v) e))))))
          (setf (asql-table-columns tbl) saved-cols
                (asql-table-col-names-cache tbl) saved-cache)))))
  t)

(defun exec-alter-drop-column (db stmt)
  "ALTER TABLE tbl DROP COLUMN col: remove the column from the catalog and project
every stored row onto the remaining columns.  Refuses dropping a column still
referenced by a constraint, generated column, index, trigger, or view."
  (let* ((tname (stmt-alter-drop-column-table stmt))
         (cname (stmt-alter-drop-column-col stmt))
         (tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (n (length cols))
         (pos nil))
    (dotimes (i n)
      (when (string= (colinfo-name (aref cols i)) cname) (setq pos i)))
    (unless pos
      (error 'sql-runtime-error :code "42703"
             :message (format nil "no such column: ~A" cname)))
    (when (= n 1)
      (error 'sql-unsupported-error
             :message (format nil "cannot drop column ~S: no other columns exist"
                              cname)))
    (let ((c (aref cols pos)))
      (when (colinfo-primary-key c)
        (error 'sql-unsupported-error
               :message (format nil "cannot drop column ~S: it is a PRIMARY KEY" cname)))
      (when (colinfo-unique c)
        (error 'sql-unsupported-error
               :message (format nil "cannot drop column ~S: it is UNIQUE" cname)))
      (when (colinfo-fks c)
        (error 'sql-unsupported-error
               :message (format nil "cannot drop column ~S: it carries a FOREIGN KEY" cname))))
    (dolist (tfk (asql-table-foreign-keys tbl))
      (when (member cname (first tfk) :test #'string=)
        (error 'sql-unsupported-error
               :message (format nil "cannot drop column ~S: it carries a FOREIGN KEY" cname))))
    (dotimes (i n)
      (unless (= i pos)
        (let ((ge (colinfo-generated-expr (aref cols i))))
          (when (and ge (expr-mentions-column-p ge cname))
            (error 'sql-runtime-error :code "42000"
                   :message (format nil "error in table ~A after drop column: no such column: ~A"
                                    tname cname))))
        (dolist (ck (colinfo-checks (aref cols i)))
          (when (expr-mentions-column-p ck cname)
            (error 'sql-unsupported-error
                   :message (format nil "cannot drop column ~S: a CHECK constraint refers to it"
                                    cname))))))
    (dolist (ck (asql-table-checks tbl))
      (when (expr-mentions-column-p ck cname)
        (error 'sql-unsupported-error
               :message (format nil "cannot drop column ~S: a CHECK constraint refers to it"
                                cname))))
    (dolist (spec (fk-child-specs-referencing db tname))
      (let* ((pcols (fk-parent-col-names db (third spec)))
             (ctbl (first spec))
             (cidx (second spec))
             (cname-desc (if (listp cidx)
                             (format nil "(~{~A~^, ~})"
                                     (mapcar (lambda (i)
                                               (colinfo-name (aref (asql-table-columns ctbl) i)))
                                             cidx))
                             (colinfo-name (aref (asql-table-columns ctbl) cidx)))))
        (when (and pcols (member cname pcols :test #'string=))
          (error 'sql-unsupported-error
                 :message (format nil "cannot drop column ~S: FOREIGN KEY ~A.~A references it"
                                  cname (asql-table-name ctbl) cname-desc)))))
    (let ((inames nil))
      (dolist (ix (table-indexes db tbl))
        (when (or (member cname (asql-index-columns ix) :test #'string=)
                  (some (lambda (e) (expr-mentions-column-p e cname))
                        (asql-index-key-exprs ix))
                  (let ((p (asql-index-predicate ix)))
                    (and p (expr-mentions-column-p p cname))))
          (push (asql-index-name ix) inames)))
      (when inames
        (error 'sql-runtime-error :code "42000"
               :message (format nil "cannot drop column ~S: index ~A refers to it"
                                cname (first inames)))))
    (check-trigger-column-drop db tname cname)
    (let ((newcols (make-array (1- n))))
      (do ((i 0 (1+ i)) (j 0))
          ((>= i n))
        (unless (= i pos)
          (setf (aref newcols j) (aref cols i))
          (incf j)))
      (%check-views-survive-drop-column db tbl newcols)
      (setf (asql-table-columns tbl) newcols))
    (let ((newrows nil))
      (dolist (r (asql-table-rows tbl))
        (let ((nr (make-array (1- n))))
          (do ((i 0 (1+ i)) (j 0))
              ((>= i n))
            (unless (= i pos)
              (setf (aref nr j) (aref r i))
              (incf j)))
          (push nr newrows)))
      (setf (asql-table-rows tbl) (nreverse newrows))
      (clear-table-row-caches tbl))
    (setf (asql-table-col-hash tbl) nil
          (asql-table-col-names-cache tbl) nil)
    (db-mark-table-dirty db tname)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))
