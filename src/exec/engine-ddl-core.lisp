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
         (allow-temp (or (null s) (string= s "temp") (string= s "pg_temp")))
         (allow-main (or (null s) (string= s "main") (string= s "public")))
         (attached-p (and s (not allow-temp) (not allow-main)
                          (attached-schema db s)))
         (pg-schema-p (and s (not allow-temp) (not allow-main) (not attached-p)
                           (postgres-dialect-p)
                           (fboundp 'schema-exists-p)
                           (funcall 'schema-exists-p db s)))
         (tt (and allow-temp (gethash name (db-temp-tables db))))
         (tv (and allow-temp (gethash name (db-temp-views db))))
         (mv (cond (allow-main (gethash name (db-main-views db)))
                   (pg-schema-p (gethash (concatenate 'string s "." name)
                                         (db-main-views db)))
                   (t nil)))
         (mt (cond (allow-main (and db (find-table db name)))
                   ((or attached-p pg-schema-p)
                    (and db (find-table db (concatenate 'string s "." name))))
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

(defun %sql-name-has-dot-p (s)
  (and (stringp s)
       (let ((len (length s)))
         (dotimes (i len nil)
           (when (char= (char s i) #\.)
             (return t))))))

(defun db-mark-table-dirty (db name)
  (let ((tt (asql-db-temp-tables db)))
    (if (and tt (> (hash-table-count tt) 0) (stringp name) (gethash name tt))
        name
        (let ((has-dot (%sql-name-has-dot-p name)))
          (when (and (not has-dot)
                     (null (asql-db-pager db))
                     (null (asql-db-shared db)))
            (return-from db-mark-table-dirty name))
          (let ((n name))
            (when has-dot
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
                          (setq n (concatenate 'string s "." b))))))))
            (let ((ht (asql-db-dirty-tables db)))
              (when (and ht (not (gethash n ht)))
                (setf (gethash n ht) t)))
            (let* ((shared (asql-db-shared db))
                   (sht (and shared (not (db-isolated-p db)) (asql-db-dirty-tables shared))))
              (when (and sht (not (gethash n sht)))
                (setf (gethash n sht) t))))
          name))))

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

(defun %prepare-view-col-names (db view)
  "Return the output column name list for VIEW, or NIL if preparation cannot resolve it."
  (multiple-value-bind (cols err)
      (handler-case (values (prepare-view-cols db view) nil)
        (sql-runtime-error (e)
          (if (member (asql-error-code e) '("42601" "42P17") :test #'string=)
              (error e)
              (values nil e)))
        (error (e) (values nil e)))
    (declare (ignore err))
    (cond ((vectorp cols) (vec-to-list cols))
          ((listp cols) cols)
          (t nil))))

(defun %infer-view-col-types (db view)
  "Best-effort list of canonical PG column type strings for VIEW's SELECT list,
or NIL when type info cannot be determined."
  (handler-case
      (let ((q (view-parse-query view)))
        (when (stmt-select-p q)
          (let ((items (stmt-select-columns q))
                (from (stmt-select-from q)))
            (when (and items (every #'select-item-p items))
              (mapcar (lambda (item)
                        (let ((e (select-item-expr item)))
                          (%pg-canon-col-type
                           (cond
                            ((col-expr-p e)
                             (when from
                               (let ((tbl (col-expr-table e))
                                     (col (col-expr-name e)))
                                 (if tbl
                                     (%from-find-alias-col-type from tbl col db)
                                     (%from-find-col-type from col db)))))
                            ((and (lit-expr-p e)
                                  (not (lit-expr-bool-p e))
                                  (integerp (lit-expr-value e)))
                             (let ((v (lit-expr-value e)))
                               (cond ((<= -2147483648 v 2147483647) "integer")
                                     ((<= -9223372036854775808 v 9223372036854775807) "bigint")
                                     (t "numeric"))))
                             (t (%pg-infer-scalar-type e nil))))))
                      items)))))
    (error () nil)))

(defun %validate-view-replace-columns (db name existing-view new-view)
  "Enforce PostgreSQL CREATE OR REPLACE VIEW column-list rules:
existing columns cannot be dropped, renamed, reordered, or change data type;
new columns may only be appended at the end.  Signals SQLSTATE 42P16 on violation."
  (let ((old-cols (or (%prepare-view-col-names db existing-view)
                      (asql-view-columns existing-view)))
        (new-cols (let ((cols (handler-case (prepare-view-cols db new-view)
                                (sql-runtime-error (e)
                                  (if (postgres-dialect-p)
                                      (error e)
                                      (if (member (asql-error-code e) '("42601" "42P17")
                                                  :test #'string=)
                                          (error e)
                                          (asql-view-columns new-view))))
                                (error (e)
                                  (if (postgres-dialect-p)
                                      (error e)
                                      (asql-view-columns new-view))))))
                    (cond ((vectorp cols) (vec-to-list cols))
                          ((listp cols) cols)
                          (t nil)))))
    (declare (ignore name))
    (when (and old-cols new-cols)
      (when (< (length new-cols) (length old-cols))
        (error 'sql-runtime-error :code "42P16"
               :message "cannot drop columns from view"))
      (loop for oc in old-cols
            for nc in new-cols
            unless (string= oc nc)
              do (error 'sql-runtime-error :code "42P16"
                        :message (format nil "cannot change name of view column \"~A\" to \"~A\""
                                         oc nc)))
      (when (postgres-dialect-p)
        (let ((old-types (%infer-view-col-types db existing-view))
              (new-types (%infer-view-col-types db new-view)))
          (when (and old-types new-types
                     (<= (length old-cols) (length old-types))
                     (<= (length old-cols) (length new-types)))
            (loop for oc in old-cols
                  for ot in old-types
                  for nt in new-types
                  when (and ot nt (not (string= ot nt)))
                    do (error 'sql-runtime-error :code "42P16"
                              :message (format nil "cannot change data type of view column \"~A\" from ~A to ~A"
                                               oc ot nt)))))))))

(defun exec-create-view (db stmt)
  (let* ((name (stmt-create-view-name stmt))
         (temp (stmt-create-view-temp stmt))
         (text (stmt-create-view-query-text stmt))
         (cols (asql.sql::stmt-create-view-columns stmt))
         (or-replace (asql.sql::stmt-create-view-or-replace stmt))
         (if-not-exists (stmt-create-view-if-not-exists stmt))
         (existing-view (if temp
                            (gethash name (db-temp-views db))
                            (gethash name (db-main-views db))))
         (existing-table (if temp
                             (gethash name (db-temp-tables db))
                             (gethash name (db-tables-for db name)))))
    (when (and if-not-exists or-replace)
      (error 'sql-syntax-error
             :message "CREATE OR REPLACE VIEW cannot specify IF NOT EXISTS"))
    (cond
      (existing-table
       (if if-not-exists
           (return-from exec-create-view
             (make-exec-result :command-p t :tag "CREATE VIEW"))
           (if or-replace
               (error 'sql-runtime-error :code "42809"
                      :message (format nil "\"~A\" is not a view" name))
               (error 'sql-runtime-error :code "42P07"
                      :message (format nil "table ~A already exists" name)))))
      (existing-view
       (cond
         (if-not-exists
          (return-from exec-create-view
            (make-exec-result :command-p t :tag "CREATE VIEW")))
         ((not or-replace)
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name))))))
    (handler-case
        (let ((qs (asql.sql:parse-sql-all text)))
          (unless (and qs (null (cdr qs)))
            (error 'sql-syntax-error :message "CREATE VIEW requires one SELECT")))
      (sql-syntax-error (e) (error e))
      (asql-error (e) (error e))
      (error (e) (error 'sql-syntax-error :message (format nil "~A" e))))
    (let ((new-view (if cols
                        (make-asql-view :name name :query-text text :temp temp :columns cols)
                        (make-asql-view :name name :query-text text :temp temp))))
      (when (and or-replace existing-view)
        (%validate-view-replace-columns db name existing-view new-view))
      (setf (gethash name (if temp (db-temp-views db) (db-main-views db)))
            new-view))
    (unless temp (db-mark-schema-dirty db))
    (make-exec-result :command-p t :tag "CREATE VIEW")))

(defun exec-truncate (db stmt)
  "TRUNCATE [TABLE] tbl [, ...] [RESTART IDENTITY | CONTINUE IDENTITY] [CASCADE | RESTRICT]."
  (let ((names (asql.sql::stmt-truncate-tables stmt))
        (restart-id (asql.sql::stmt-truncate-restart-identity stmt))
        (cascade (asql.sql::stmt-truncate-cascade stmt))
        (targets nil)
        (seen (make-hash-table :test 'eq))
        (queue nil))
    (dolist (raw names)
      (let* ((tbl (require-table db raw))
             (key (if (table-temp-p db tbl) raw (db-catalog-key db raw))))
        (unless (gethash tbl seen)
          (setf (gethash tbl seen) t)
          (let ((entry (cons key tbl)))
            (push entry targets)
            (push entry queue)))))
    (when (asql-db-foreign-keys db)
      (loop while queue do
        (let* ((entry (pop queue))
               (tname (car entry))
               (tbl (cdr entry)))
          (dolist (spec (fk-child-specs-referencing db tname tbl))
            (let ((child-tbl (first spec)))
              (unless (gethash child-tbl seen)
                (if cascade
                    (let ((ckey (asql-table-name child-tbl)))
                      (setf (gethash child-tbl seen) t)
                      (let ((ce (cons ckey child-tbl)))
                        (push ce targets)
                        (push ce queue)))
                    (error 'sql-runtime-error :code "0A000"
                           :message (format nil "cannot truncate a table referenced in a foreign key constraint: ~A"
                                            tname)))))))))
    (let ((touched-perm nil))
      (dolist (entry (nreverse targets))
        (let* ((tname (car entry))
               (tbl (cdr entry))
               (is-temp (table-temp-p db tbl)))
          (setf (asql-table-rows tbl) nil
                (asql-table-max-rowid tbl) 0)
          (when restart-id
            (if (asql-db-tx-active db)
                ;; Keep pre-truncate sequence advancement in SERIAL-SEQS-RETIRED
                ;; and bump generations/epochs so ROLLBACK preserves pre-truncate
                ;; sequence values (matching PostgreSQL's transactional TRUNCATE
                ;; RESTART IDENTITY) without conflating post-truncate counters.
                (let ((old-seqs (asql-table-serial-seqs tbl)))
                  (dolist (pair old-seqs)
                    (%retire-serial-seq tbl (car pair))
                    (%bump-serial-col-gen tbl (car pair))
                    (%bump-serial-col-epoch tbl (car pair)))
                  (dolist (col (coerce (asql-table-columns tbl) 'list))
                    (let ((cn (colinfo-name col)))
                      (unless (assoc cn old-seqs :test #'string=)
                        (%bump-serial-col-gen tbl cn)
                        (%bump-serial-col-epoch tbl cn))))
                  ;; Clear any pre-truncate rename lineage even for columns that
                  ;; had no active counter yet, so post-truncate inserts cannot
                  ;; leak back to the original column name on ROLLBACK.
                  (setf (asql-table-serial-col-aliases tbl) nil))
                (progn
                  (setf (asql-table-serial-seqs tbl) nil
                        (asql-table-serial-seqs-retired tbl) nil
                        (asql-table-serial-col-gens tbl) nil
                        (asql-table-serial-col-aliases tbl) nil
                        (asql-table-serial-gen-next tbl) 1)
                  (dolist (col (coerce (asql-table-columns tbl) 'list))
                    (%bump-serial-col-epoch tbl (colinfo-name col)))))
            (remhash tname (if is-temp (db-temp-autoinc db) (db-main-autoinc db))))
          (clear-table-row-caches tbl)
          (unless is-temp
            (setq touched-perm t)
            (db-mark-table-dirty db tname))))
      (when touched-perm
        (db-mark-dirty-structural db t)))
    (make-exec-result :command-p t :tag "TRUNCATE TABLE")))

(defun exec-drop-view (db stmt)
  (let* ((name (stmt-drop-view-name stmt))
         (tv (gethash name (db-temp-views db))))
    (cond
      (tv (remhash name (db-temp-views db))
          (%pg-w54-drop-rel-meta db :view (concatenate 'string "pg_temp." name))
          (make-exec-result :command-p t :tag "DROP VIEW"))
      ((gethash name (db-main-views db))
       (remhash name (db-main-views db))
       (%pg-w54-drop-rel-meta db :view name)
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
                             (fk-child-specs-referencing db pkey ptbl)))
           (orig-rows (asql-table-rows ptbl)))
      (when specs
        (let ((snap (snapshot-all-table-rows db)))
          (unwind-protect
               (handler-case
                   (progn
                     ;; Hide PTBL's own rows while enforcing so self-referencing
                     ;; FKs are ignored and cascading back into PTBL is a no-op.
                     (setf (asql-table-rows ptbl) nil)
                     (fk-enforce-parent-change db pkey orig-rows nil nil :delete nil ptbl))
                 (error (e)
                   (restore-table-rows-snapshot snap)
                   (error e)))
            (when (eq (asql-table-rows ptbl) nil)
              (setf (asql-table-rows ptbl) orig-rows)))))))
  t)

(defun %view-direct-rel-refs (view)
  "Return a list of (SCHEMA . NAME) relation references found in VIEW's query AST."
  (let ((refs nil))
    (labels ((visit-expr (e ctes)
               (when e
                 (cond
                   ((asql.sql::subquery-expr-p e)
                    (visit-query (asql.sql::subquery-expr-query e) ctes))
                   ((asql.sql::exists-expr-p e)
                    (visit-query (asql.sql::exists-expr-query e) ctes))
                   ((asql.sql::in-expr-p e)
                    (visit-expr (asql.sql::in-expr-arg e) ctes)
                    (dolist (it (asql.sql::in-expr-items e)) (visit-expr it ctes))
                    (when (asql.sql::in-expr-query e)
                      (visit-query (asql.sql::in-expr-query e) ctes)))
                   ((asql.sql::quantified-expr-p e)
                    (visit-expr (asql.sql::quantified-expr-left e) ctes)
                    (when (asql.sql::quantified-expr-query e)
                      (visit-query (asql.sql::quantified-expr-query e) ctes)))
                   (t (dolist (c (asql.sql::expr-subexprs e)) (visit-expr c ctes))))))
             (visit-from (ref ctes)
               (when ref
                 (cond
                   ((consp ref)
                    (dolist (f ref) (visit-from f ctes)))
                   ((asql.sql::table-ref-p ref)
                    (let* ((nm (asql.sql::table-ref-name ref))
                           (sc (asql.sql::table-ref-schema ref))
                           (nsc (and sc (string-downcase sc))))
                      (unless (and nm (null nsc)
                                   (member (string-downcase nm) ctes :test #'string=))
                        (when nm (push (cons nsc nm) refs)))))
                   ((asql.sql::subquery-ref-p ref)
                    (visit-query (asql.sql::subquery-ref-query ref) ctes))
                   ((asql.sql::join-ref-p ref)
                    (visit-from (asql.sql::join-ref-left ref) ctes)
                    (visit-from (asql.sql::join-ref-right ref) ctes)
                    (visit-expr (asql.sql::join-ref-on ref) ctes)))))
             (visit-query (q ctes)
               (when q
                 (cond
                   ((stmt-select-p q)
                    (visit-from (stmt-select-from q) ctes)
                    (dolist (si (stmt-select-columns q))
                      (visit-expr (select-item-expr si) ctes))
                    (visit-expr (stmt-select-where q) ctes)
                    (dolist (g (stmt-select-group-by q)) (visit-expr g ctes))
                    (visit-expr (stmt-select-having q) ctes)
                    (dolist (oi (stmt-select-order-by q))
                      (visit-expr (order-item-expr oi) ctes)))
                   ((stmt-setop-p q)
                    (visit-query (stmt-setop-left q) ctes)
                    (visit-query (stmt-setop-right q) ctes))
                   ((stmt-with-p q)
                    (let ((seen ctes))
                      (dolist (c (stmt-with-ctes q))
                        (let* ((nm (string-downcase (asql.sql::cte-def-name c)))
                               (qs (if (asql.sql::cte-def-recursive c)
                                       (cons nm seen)
                                       seen)))
                          (visit-query (asql.sql::cte-def-query c) qs)
                          (push nm seen)))
                      (visit-query (stmt-with-query q) seen)))))))
      (let ((q (view-parse-query view)))
        (visit-query q nil)))
    refs))

(defun %ref-matches-target-p (db ref target-name target-temp-p view-temp-p)
  "T when (SCHEMA . NAME) REF inside a view (VIEW-TEMP-P) resolves to
TARGET-NAME (with TARGET-TEMP-P).  Permanent views resolve permanent targets
only; TEMP views resolve TEMP first (shadowing permanent).
Per S222's canonical-lowercase schema catalog invariant, schema qualifiers are
folded once with STRING-DOWNCASE and compared strictly with STRING=."
  (let* ((sc (car ref))
         (sc-lc (and (stringp sc) (string-downcase sc)))
         (nm (cdr ref))
         (target-sc (and (not target-temp-p)
                         (multiple-value-bind (ts tb) (db-schema-qualifier target-name)
                           (declare (ignore tb))
                           (db-normal-schema-name ts))))
         (bname (base-table-name target-name)))
    (and (stringp nm)
         (string= nm bname)
         (cond
           ((and sc-lc (or (string= sc-lc "temp") (string= sc-lc "pg_temp")))
            target-temp-p)
           ((and sc-lc (or (string= sc-lc "main") (string= sc-lc "public")))
            (and (not target-temp-p) (null target-sc)))
           ((null sc-lc)
            (and (null target-sc)
                 (cond
                   (view-temp-p
                    (if target-temp-p
                        t
                        (and (not (gethash bname (db-temp-tables db)))
                             (not (gethash bname (db-temp-views db))))))
                   (t (not target-temp-p)))))
           (t
            (and (not target-temp-p)
                 target-sc
                 (string= sc-lc target-sc)))))))

(defun %collect-dependent-views (db target-specs)
  "Return (values MAIN-VIEW-NAMES TEMP-VIEW-NAMES) transitively depending on
TARGET-SPECS (list of (NAME . TEMP-P))."
  (let ((main-deps (make-hash-table :test 'equal))
        (temp-deps (make-hash-table :test 'equal))
        (queue (copy-list target-specs))
        (main-views (db-main-views db))
        (temp-views (db-temp-views db)))
    (labels ((scan-views (ht target-name target-temp-p out-ht out-temp-p)
               (when ht
                 (maphash (lambda (vname v)
                            (unless (gethash vname out-ht)
                              (when (some (lambda (ref)
                                            (%ref-matches-target-p db ref target-name target-temp-p out-temp-p))
                                          (%view-direct-rel-refs v))
                                (setf (gethash vname out-ht) t)
                                (push (cons vname out-temp-p) queue))))
                          ht))))
      (loop while queue do
        (let* ((cur (pop queue))
               (cname (car cur))
               (ctemp (cdr cur)))
          (unless ctemp
            (scan-views main-views cname nil main-deps nil))
          (scan-views temp-views cname ctemp temp-deps t))))
    (let ((mn nil) (tn nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k mn)) main-deps)
      (maphash (lambda (k v) (declare (ignore v)) (push k tn)) temp-deps)
      (values (nreverse mn) (nreverse tn)))))

(defun %drop-table-strip-child-fks (db dropped-keys)
  "Remove FOREIGN KEY definitions referencing any table in DROPPED-KEYS from all
remaining permanent tables (used by DROP TABLE ... CASCADE)."
  (let ((all-tables (asql-db-tables db)))
    (when all-tables
      (maphash (lambda (tname tbl)
                 (unless (member tname dropped-keys :test #'string=)
                   (let ((cols (asql-table-columns tbl))
                         (changed nil))
                     (dotimes (i (length cols))
                       (let* ((c (aref cols i))
                              (fks (colinfo-fks c)))
                         (when fks
                           (let ((kept (remove-if
                                        (lambda (fk)
                                          (member (db-catalog-key db (asql.sql::fk-def-parent fk))
                                                  dropped-keys :test #'string=))
                                        fks)))
                             (when (/= (length kept) (length fks))
                               (let ((nc (copy-colinfo c)))
                                 (setf (colinfo-fks nc) kept
                                       (aref cols i) nc
                                       changed t)))))))
                     (let ((tfks (asql-table-foreign-keys tbl)))
                       (when tfks
                         (let ((kept (remove-if
                                      (lambda (entry)
                                        (member (db-catalog-key db (asql.sql::fk-def-parent (second entry)))
                                                dropped-keys :test #'string=))
                                      tfks)))
                           (when (/= (length kept) (length tfks))
                             (setf (asql-table-foreign-keys tbl) kept
                                   changed t)))))
                     (when changed
                       (clear-table-row-caches tbl)
                       (db-mark-table-dirty db tname)))))
               all-tables))))

(defvar *in-pg-drop-table* nil
  "Re-entrancy guard when EXEC-DROP-TABLE delegates to EXEC-PG-DROP-TABLE.")

(defvar *deferred-fts5-drops* nil
  "When bound to a cons cell (T . keys-list) by an enclosing atomic DDL
statement (e.g. EXEC-DROP-SCHEMA), EXEC-DROP-TABLE appends FTS5 table keys
to its cdr instead of invoking FTS5-DROP-TABLE before the outer commit.")

(defun %holding-type-catalog-lock-p ()
  "Return T if the current thread already holds *DB-TYPE-CATALOG-LOCK*."
  #+sbcl (and (boundp '*db-type-catalog-lock*)
              (eq (sb-thread:mutex-owner *db-type-catalog-lock*)
                  sb-thread:*current-thread*))
  #-sbcl nil)

(defun %pg-drop-table-has-partition-entries-p (db raw-names)
  "Return T when in PG dialect and any table in RAW-NAMES is either a
partitioned parent or a child partition in S151's catalog."
  (when (and (postgres-dialect-p)
             (or (and (boundp '*db-partitions*)
                      (> (hash-table-count *db-partitions*) 0))
                 (and (boundp '*db-temp-partitions*)
                      (> (hash-table-count *db-temp-partitions*) 0))))
    (with-type-catalog-lock
      (let ((perm-cat (gethash db *db-partitions*))
            (temp-cat (gethash db *db-temp-partitions*)))
        (when (or (and perm-cat (> (hash-table-count perm-cat) 0))
                  (and temp-cat (> (hash-table-count temp-cat) 0)))
          (dolist (name raw-names nil)
            (multiple-value-bind (tbl tbl-temp-p tbl-lc)
                (%pg-lookup-part-table db name)
              (when (and tbl tbl-lc)
                (let ((cat (if tbl-temp-p temp-cat perm-cat)))
                  (when (or (and cat (gethash tbl-lc cat))
                            (%pg-find-child-owner-locked db tbl-lc (not (null tbl-temp-p))))
                    (return t)))))))))))

(defun %inherits-snapshot-pair-available-p ()
  "True when a usable catalog snapshot/restore pair is bound for the current
*DB-TYPE-CATALOG-LOCK* ownership state."
  (if (%holding-type-catalog-lock-p)
      (and (fboundp '%type-catalog-snapshot-locked)
           (fboundp '%type-catalog-restore-locked))
      (and (fboundp '%type-catalog-snapshot)
           (fboundp '%type-catalog-restore))))

(defun %inherits-helpers-available-p ()
  "True when all four S216 table inheritance catalog helpers and a usable
snapshot/restore pair for the active locking context are bound."
  (and (fboundp 'merge-inherited-columns)
       (fboundp 'register-inherits)
       (fboundp 'collect-inherits-descendants)
       (fboundp 'cleanup-inherits-on-drop)
       (%inherits-snapshot-pair-available-p)))

(defun %inherits-helpers-partial-p ()
  "True when only a subset of S216 table inheritance helpers are bound."
  (let ((any (or (fboundp 'merge-inherited-columns)
                 (fboundp 'register-inherits)
                 (fboundp 'collect-inherits-descendants)
                 (fboundp 'cleanup-inherits-on-drop))))
    (and any (not (%inherits-helpers-available-p)))))

(defun %require-inherits-helpers ()
  "Fail explicitly before mutating state if S216 inheritance helpers are missing
or only partially loaded."
  (unless (%inherits-helpers-available-p)
    (error 'sql-unsupported-error
           :message "table inheritance catalog helpers are incomplete or unavailable")))

(defun %inherits-catalog-nonempty-p (db)
  "True when DB has any registered permanent or temp inheritance entries."
  (or (and (boundp '*db-inherits*)
           (let ((ht (gethash db (symbol-value '*db-inherits*))))
             (and ht (> (hash-table-count ht) 0))))
      (and (boundp '*db-temp-inherits*)
           (let ((ht (gethash db (symbol-value '*db-temp-inherits*))))
             (and ht (> (hash-table-count ht) 0))))))

(defun %safe-type-catalog-snapshot (db)
  "Capture DB's type/domain/partition/function/inherits catalog snapshot without
re-acquiring *DB-TYPE-CATALOG-LOCK* when already held by the current thread.
Returns (VALUES snapshot captured-p)."
  (when (and (postgres-dialect-p)
             (%inherits-snapshot-pair-available-p))
    (if (%holding-type-catalog-lock-p)
        (values (funcall '%type-catalog-snapshot-locked db) t)
        (values (funcall '%type-catalog-snapshot db) t))))

(defun %safe-type-catalog-restore (db snap)
  "Restore DB's type/domain/partition/function/inherits catalog from SNAP
without deadlocking if *DB-TYPE-CATALOG-LOCK* is already held."
  (when (and (postgres-dialect-p)
             (%inherits-snapshot-pair-available-p))
    (if (%holding-type-catalog-lock-p)
        (funcall '%type-catalog-restore-locked db snap)
        (funcall '%type-catalog-restore db snap))))

(defun %canonical-drop-id (name temp-p)
  "Canonical identity (TEMP-P . LOWER-KEY) for DROP TABLE and INHERITS."
  (cons (not (null temp-p)) (string-downcase name)))

(defun %drop-target-key-and-temp (tgt)
  "Return (VALUES key temp-p) for an EXEC-DROP-TABLE target entry TGT."
  (if (eq (first tgt) :temp)
      (values (second tgt) t)
      (values (third tgt) nil)))

(defun %drop-target-canonical-id (tgt)
  "Return canonical (TEMP-P . LOWER-KEY) identity for EXEC-DROP-TABLE target TGT."
  (multiple-value-bind (tkey ttemp) (%drop-target-key-and-temp tgt)
    (%canonical-drop-id tkey ttemp)))

(defun %inherits-spec->drop-target (db spec seen)
  "Resolve an inheritance descendant SPEC (LOWER-NAME . TEMP-P) to an
EXEC-DROP-TABLE target entry when it still exists and is not yet in SEEN.
Uses canonical (TEMP-P . LOWER-KEY) keys in SEEN.
Returns (VALUES target-entry perm-p)."
  (let* ((dname (string-downcase (car spec)))
         (dtemp (not (null (cdr spec))))
         (cid (%canonical-drop-id dname dtemp)))
    (unless (gethash cid seen)
      (if dtemp
          (let ((tbl (gethash dname (db-temp-tables db))))
            (when tbl
              (setf (gethash cid seen) t)
              (values (list :temp dname tbl) nil)))
          (let* ((key (db-catalog-key db dname))
                 (tbl (find-table db dname)))
            (when tbl
              (let ((kcid (%canonical-drop-id key nil)))
                (unless (gethash kcid seen)
                  (setf (gethash cid seen) t
                        (gethash kcid seen) t)
                  (values (list :main dname key tbl) t)))))))))

(defun %inherits-drop-preflight (db targets seen cascade)
  "Phase 1b for EXEC-DROP-TABLE in PostgreSQL dialect.
Finalizes the complete deduplicated target set before Phase 2 (views) and
validates RESTRICT across ALL targets before any Phase 4 mutation:
- Without CASCADE: if any target has a descendant whose canonical ID is not in
  TARGETS, signals SQLSTATE 2BP01 immediately with zero mutation. Otherwise
  records covered canonical IDs in COVERAGE-HT so Phase 4a cleans up safely.
- With CASCADE: appends all resolved descendant tables to TARGETS (deduped via
  canonical SEEN IDs) so Phase 2 and Phase 4 operate on a fixed target set.
Returns (VALUES finalized-targets added-perm-p coverage-ht)."
  (when (postgres-dialect-p)
    (cond
      ((%inherits-helpers-available-p)
       (let ((explicit-ids (make-hash-table :test 'equal))
             (coverage-ht (make-hash-table :test 'equal))
             (added-perm nil)
             (expanded (copy-list targets)))
         (dolist (tgt targets)
           (setf (gethash (%drop-target-canonical-id tgt) explicit-ids) t))
         (if cascade
             (let ((extra nil))
               (dolist (tgt targets)
                 (multiple-value-bind (tkey ttemp) (%drop-target-key-and-temp tgt)
                   (dolist (spec (funcall 'collect-inherits-descendants db tkey :temp ttemp))
                     (multiple-value-bind (dtgt dperm)
                         (%inherits-spec->drop-target db spec seen)
                       (when dtgt
                         (when dperm (setq added-perm t))
                         (push dtgt extra))))))
               (setq expanded (nconc expanded (nreverse extra)))
               (return-from %inherits-drop-preflight (values expanded added-perm nil)))
             (dolist (tgt targets)
               (multiple-value-bind (tkey ttemp) (%drop-target-key-and-temp tgt)
                 (let ((descs (funcall 'collect-inherits-descendants db tkey :temp ttemp)))
                   (when descs
                     (dolist (spec descs)
                       (let ((dcid (%canonical-drop-id (car spec) (cdr spec))))
                         (unless (gethash dcid explicit-ids)
                           (error 'sql-runtime-error :code "2BP01"
                                  :message (format nil "cannot drop table ~A because other objects depend on it"
                                                   (second tgt))))))
                     (setf (gethash (%drop-target-canonical-id tgt) coverage-ht) t))))))
         (return-from %inherits-drop-preflight (values expanded added-perm coverage-ht))))
      ((or (%inherits-catalog-nonempty-p db)
           (%inherits-helpers-partial-p))
       (%require-inherits-helpers))))
  (values targets nil nil))

(defun exec-drop-table (db stmt)
  (let* ((raw-names (cons (stmt-drop-table-name stmt)
                          (asql.sql::stmt-drop-table-extra-names stmt)))
         (if-exists (stmt-drop-table-if-exists stmt))
         (cascade (asql.sql::stmt-drop-table-cascade stmt))
         (seen (make-hash-table :test 'equal))
         (targets nil)
         (has-perm nil))
    (when (and (postgres-dialect-p)
               (not *in-pg-drop-table*)
               (not (%holding-type-catalog-lock-p))
               (%pg-drop-table-has-partition-entries-p db raw-names))
      (let ((*in-pg-drop-table* t))
        (return-from exec-drop-table (exec-pg-drop-table db stmt))))
    ;; Phase 1: resolve and validate every target atomically before mutating.
    (dolist (name raw-names)
      (let* ((key (db-catalog-key db name))
             (tt (let ((len (if (stringp name) (length name) 0)))
                   (cond
                     ((and (>= len 5) (string-equal (subseq name 0 5) "temp."))
                      (let ((b (subseq name 5)))
                        (and (gethash b (db-temp-tables db)) b)))
                     ((and (>= len 8) (string-equal (subseq name 0 8) "pg_temp."))
                      (let ((b (subseq name 8)))
                        (and (gethash b (db-temp-tables db)) b)))
                     (t (and (gethash name (db-temp-tables db)) name)))))
             (mt (and (not tt) (find-table db name))))
        (cond
          (tt
           (let ((id (%canonical-drop-id tt t)))
             (unless (gethash id seen)
               (setf (gethash id seen) t)
               (push (list :temp tt (gethash tt (db-temp-tables db))) targets))))
          (mt
           (let ((id (%canonical-drop-id key nil)))
             (unless (gethash id seen)
               (setf (gethash id seen) t)
               (setq has-perm t)
               (push (list :main name key mt) targets))))
          ((multiple-value-bind (sc base) (db-schema-qualifier name)
             (db-lookup-view db sc base))
           (error 'sql-runtime-error :code "42809"
                  :message (format nil "use DROP VIEW to delete view ~A" name)))
          (if-exists nil)
          (t
           (error 'sql-runtime-error :code "42P01"
                  :message (format nil "no such table: ~A" name))))))
    (setq targets (nreverse targets))
    (unless targets
      (return-from exec-drop-table (make-exec-result :command-p t :tag "DROP TABLE")))
    ;; Phase 1b: PostgreSQL INHERITS dependency check / CASCADE descendant expansion.
    (let ((inherits-coverage nil))
      (multiple-value-bind (exp-targets added-perm cov)
          (%inherits-drop-preflight db targets seen cascade)
        (setq targets exp-targets
              inherits-coverage cov)
        (when added-perm (setq has-perm t)))
    ;; Phase 2: check dependent views (PG RESTRICT raises 2BP01; CASCADE drops them).
    (let ((target-specs (mapcar (lambda (tgt)
                                  (if (eq (first tgt) :temp)
                                      (cons (second tgt) t)
                                      (cons (third tgt) nil)))
                                targets)))
      (multiple-value-bind (dep-main dep-temp)
          (%collect-dependent-views db target-specs)
        (when (and (or dep-main dep-temp)
                   (not cascade)
                   (postgres-dialect-p))
          (let ((first-tbl (let ((tgt (first targets)))
                             (if (eq (first tgt) :temp) (second tgt) (second tgt)))))
            (error 'sql-runtime-error :code "2BP01"
                   :message (format nil "cannot drop table ~A because other objects depend on it"
                                    first-tbl))))
        ;; Phase 3: FK enforcement (when not CASCADE).
        (unless cascade
          (let ((dropped-keys (loop for tgt in targets
                                    when (eq (first tgt) :main)
                                    collect (third tgt)))
                (snap (and has-perm (asql-db-foreign-keys db)
                           (snapshot-all-table-rows db))))
            (handler-case
                (dolist (tgt targets)
                  (when (eq (first tgt) :main)
                    (let ((key (third tgt))
                          (tbl (fourth tgt))
                          (removed-others nil))
                      ;; Temporarily remove other dropped tables from the catalog
                      ;; so FK-ENFORCE-DROP-TABLE ignores FKs from children that
                      ;; are being dropped in the same DROP TABLE statement.
                      (unwind-protect
                           (progn
                             (dolist (dk dropped-keys)
                               (unless (string= dk key)
                                 (let ((ht (db-tables-for db dk)))
                                   (multiple-value-bind (val found) (gethash dk ht)
                                     (when found
                                       (push (list ht dk val) removed-others)
                                       (remhash dk ht))))))
                             (let ((other-specs (remove-if
                                                 (lambda (spec) (eq (first spec) tbl))
                                                 (fk-child-specs-referencing db key tbl))))
                               (when other-specs
                                 (if (postgres-dialect-p)
                                     (error 'sql-runtime-error :code "2BP01"
                                            :message (format nil "cannot drop table ~A because other objects depend on it"
                                                             (second tgt)))
                                     (fk-enforce-drop-table db key tbl)))))
                        (dolist (ent removed-others)
                          (setf (gethash (second ent) (first ent)) (third ent)))))))
              (error (e)
                (when snap (restore-table-rows-snapshot snap))
                (error e)))))
        ;; Phase 4: perform all drops atomically on the fixed TARGETS set
        ;; finalized in Phase 1b (no late target expansion).
        (multiple-value-bind (type-snap take-type-snap)
            (%safe-type-catalog-snapshot db)
          (let ((phase4-ok nil)
                (undo-ops nil)
                (dropped-perm-keys nil)
                (pending-fts5-drops nil))
            (flet ((snapshot-triggers (ht tbl-name)
                     (when ht
                       (let ((saved nil))
                         (maphash (lambda (k v)
                                    (when (string= (asql-trigger-table v) tbl-name)
                                      (push (cons k v) saved)))
                                  ht)
                         (when saved
                           (push (lambda ()
                                   (dolist (kv saved)
                                     (setf (gethash (car kv) ht) (cdr kv))))
                                 undo-ops)))))
                   (snapshot-child-fks (excluded-keys)
                     (let ((all-tables (asql-db-tables db)))
                       (when all-tables
                         (let ((saved nil))
                           (maphash (lambda (tn tbl)
                                      (unless (member tn excluded-keys :test #'string=)
                                        (let* ((cols (asql-table-columns tbl))
                                               (col-copy (make-array (length cols))))
                                          (dotimes (i (length cols))
                                            (setf (aref col-copy i) (aref cols i)))
                                          (push (list tbl col-copy (asql-table-foreign-keys tbl))
                                                saved))))
                                    all-tables)
                           (when saved
                             (push (lambda ()
                                     (dolist (ent saved)
                                       (let ((tbl (first ent))
                                             (col-copy (second ent))
                                             (orig-tfks (third ent)))
                                         (let ((cols (asql-table-columns tbl)))
                                           (dotimes (i (length col-copy))
                                             (setf (aref cols i) (aref col-copy i))))
                                         (setf (asql-table-foreign-keys tbl) orig-tfks)
                                         (clear-table-row-caches tbl))))
                                   undo-ops)))))))
              (unwind-protect
                   (progn
                     ;; Phase 4a: clean up S216 inheritance catalog entries.
                     (when (and (postgres-dialect-p)
                                (%inherits-helpers-available-p))
                       (dolist (tgt targets)
                         (multiple-value-bind (tkey ttemp) (%drop-target-key-and-temp tgt)
                           (let* ((cid (%drop-target-canonical-id tgt))
                                  (eff-cascade (or cascade
                                                   (and inherits-coverage
                                                        (gethash cid inherits-coverage)
                                                        t))))
                             (funcall 'cleanup-inherits-on-drop
                                      db tkey :temp ttemp :cascade eff-cascade)))))
                     ;; Phase 4b: physical drops (with undo closures for atomicity).
                     ;; FTS5 drops are deferred until after Phase 4a+4b succeed.
                     (dolist (tgt targets)
                       (if (eq (first tgt) :temp)
                           (let* ((name (second tgt))
                                  (tbl-ht (db-temp-tables db))
                                  (idx-ht (db-temp-indexes db))
                                  (ai-ht (db-temp-autoinc db))
                                  (trig-ht (asql-db-temp-triggers db)))
                             (multiple-value-bind (val found) (gethash name tbl-ht)
                               (when found
                                 (push (lambda () (setf (gethash name tbl-ht) val)) undo-ops)
                                 (remhash name tbl-ht)))
                             (let ((dead nil))
                               (maphash (lambda (k v)
                                          (when (string= (asql-index-table v) name)
                                            (push (cons k v) dead)))
                                        idx-ht)
                               (dolist (kv dead)
                                 (let ((k (car kv)) (v (cdr kv)))
                                   (push (lambda () (setf (gethash k idx-ht) v)) undo-ops)
                                   (remhash k idx-ht))))
                             (multiple-value-bind (val found) (gethash name ai-ht)
                               (when found
                                 (push (lambda () (setf (gethash name ai-ht) val)) undo-ops)
                                 (remhash name ai-ht)))
                             (snapshot-triggers trig-ht name)
                             (drop-triggers-for-table trig-ht name)
                             (let ((tkey (concatenate 'string "pg_temp." name)))
                               (multiple-value-bind (sv sf)
                                   (with-type-catalog-lock
                                     (let ((ht (gethash db *db-col-storage*)))
                                       (if ht
                                           (multiple-value-bind (v f) (gethash tkey ht)
                                             (when f (remhash tkey ht))
                                             (values v f))
                                           (values nil nil))))
                                 (when sf
                                   (push (lambda ()
                                           (with-type-catalog-lock
                                             (let ((ht (or (gethash db *db-col-storage*)
                                                           (setf (gethash db *db-col-storage*)
                                                                 (make-hash-table :test 'equal)))))
                                               (setf (gethash tkey ht) sv))))
                                         undo-ops)))
                               (multiple-value-bind (nv nf)
                                   (with-type-catalog-lock
                                     (let ((ht (gethash db *db-unique-nnd*)))
                                       (if ht
                                           (multiple-value-bind (v f) (gethash tkey ht)
                                             (when f (remhash tkey ht))
                                             (values v f))
                                           (values nil nil))))
                                 (when nf
                                   (push (lambda ()
                                           (with-type-catalog-lock
                                             (let ((ht (or (gethash db *db-unique-nnd*)
                                                           (setf (gethash db *db-unique-nnd*)
                                                                 (make-hash-table :test 'equal)))))
                                               (setf (gethash tkey ht) nv))))
                                         undo-ops)))
                               (multiple-value-bind (uv uf)
                                   (%unique-deferrable-take-table db tkey)
                                 (when uf
                                   (push (lambda () (%unique-deferrable-put-table db tkey uv))
                                         undo-ops)))
                               (dolist (u (%pg-w54-drop-rel-meta db :table tkey))
                                 (push u undo-ops)))
                             (push name pending-fts5-drops))
                           (let* ((name (second tgt))
                                  (key (third tgt))
                                  (tbl-ht (db-tables-for db name))
                                  (ai-ht (db-main-autoinc db))
                                  (trig-ht (%main-trigger-hash db)))
                             (push key dropped-perm-keys)
                             (multiple-value-bind (val found) (gethash key tbl-ht)
                               (when found
                                 (push (lambda () (setf (gethash key tbl-ht) val)) undo-ops)
                                 (remhash key tbl-ht)))
                             (dolist (ih (db-index-hashes db))
                               (let ((dead nil))
                                 (maphash (lambda (k v)
                                            (when (string= (asql-index-table v) key)
                                              (push (cons k v) dead)))
                                          ih)
                                 (dolist (kv dead)
                                   (let ((k (car kv)) (v (cdr kv)) (h ih))
                                     (push (lambda () (setf (gethash k h) v)) undo-ops)
                                     (remhash k h)))))
                             (multiple-value-bind (val found) (gethash key ai-ht)
                               (when found
                                 (push (lambda () (setf (gethash key ai-ht) val)) undo-ops)
                                 (remhash key ai-ht)))
                             (snapshot-triggers trig-ht key)
                             (drop-triggers-for-table trig-ht key)
                             (multiple-value-bind (sv sf)
                                 (with-type-catalog-lock
                                   (let ((ht (gethash db *db-col-storage*)))
                                     (if ht
                                         (multiple-value-bind (v f) (gethash key ht)
                                           (when f (remhash key ht))
                                           (values v f))
                                         (values nil nil))))
                               (when sf
                                 (push (lambda ()
                                         (with-type-catalog-lock
                                           (let ((ht (or (gethash db *db-col-storage*)
                                                         (setf (gethash db *db-col-storage*)
                                                               (make-hash-table :test 'equal)))))
                                             (setf (gethash key ht) sv))))
                                       undo-ops)))
                             (multiple-value-bind (nv nf)
                                 (with-type-catalog-lock
                                   (let ((ht (gethash db *db-unique-nnd*)))
                                     (if ht
                                         (multiple-value-bind (v f) (gethash key ht)
                                           (when f (remhash key ht))
                                           (values v f))
                                         (values nil nil))))
                               (when nf
                                 (push (lambda ()
                                         (with-type-catalog-lock
                                           (let ((ht (or (gethash db *db-unique-nnd*)
                                                         (setf (gethash db *db-unique-nnd*)
                                                               (make-hash-table :test 'equal)))))
                                             (setf (gethash key ht) nv))))
                                       undo-ops)))
                             (multiple-value-bind (uv uf)
                                 (%unique-deferrable-take-table db key)
                               (when uf
                                 (push (lambda () (%unique-deferrable-put-table db key uv))
                                       undo-ops)))
                             (dolist (u (%pg-w54-drop-rel-meta db :table key))
                               (push u undo-ops))
                             (push key pending-fts5-drops))))
                     (when cascade
                       (when dropped-perm-keys
                         (snapshot-child-fks dropped-perm-keys)
                         (%drop-table-strip-child-fks db dropped-perm-keys))
                       (let ((mv (db-main-views db))
                             (tv (db-temp-views db)))
                         (dolist (vn dep-main)
                           (multiple-value-bind (val found) (gethash vn mv)
                             (when found
                               (push (lambda () (setf (gethash vn mv) val)) undo-ops)
                               (remhash vn mv)))
                           (dolist (u (%pg-w54-drop-rel-meta db :view vn))
                             (push u undo-ops)))
                         (dolist (vn dep-temp)
                           (multiple-value-bind (val found) (gethash vn tv)
                             (when found
                               (push (lambda () (setf (gethash vn tv) val)) undo-ops)
                               (remhash vn tv)))
                           (dolist (u (%pg-w54-drop-rel-meta db :view (concatenate 'string "pg_temp." vn)))
                             (push u undo-ops)))))
                     (setq phase4-ok t))
                (unless phase4-ok
                  (dolist (undo undo-ops)
                    (handler-case (funcall undo) (error () nil)))
                  (when take-type-snap
                    (handler-case (%safe-type-catalog-restore db type-snap)
                      (error () nil)))
                  (handler-case (%invalidate-index-flags-cache) (error () nil))
                  (handler-case (clrhash *prepared-insert-cache*) (error () nil)))))
            ;; Defer FTS5 drops until after Phase 4a+4b succeed cleanly.
            ;; When inside an outer atomic DDL (e.g. EXEC-DROP-SCHEMA), record
            ;; keys so FTS5 metadata is only removed after the outer commit.
            (let ((fts-keys (nreverse pending-fts5-drops)))
              (if (consp *deferred-fts5-drops*)
                  (dolist (fkey fts-keys)
                    (push fkey (cdr *deferred-fts5-drops*)))
                  (dolist (fkey fts-keys)
                    (fts5-drop-table db fkey))))
            (when (and (postgres-dialect-p) (fboundp 'pg-identity-drop-table))
              (dolist (tgt targets)
                (let ((id-tkey (if (eq (first tgt) :temp)
                                   (concatenate 'string "pg_temp." (second tgt))
                                   (third tgt))))
                  (funcall 'pg-identity-drop-table db id-tkey)))))
          (%invalidate-index-flags-cache)
          (clrhash *prepared-insert-cache*)
          (when (or has-perm dep-main)
            (db-mark-schema-dirty db))
          (make-exec-result :command-p t :tag "DROP TABLE")))))))

(defun %copy-index-key-meta (vals)
  "Deep-copy optional per-key index metadata list VALS, copying each non-NIL string."
  (when vals
    (mapcar (lambda (s) (and s (copy-seq s))) vals)))

(defun %validate-index-key-meta (vals label nkeys)
  "Validate optional per-key index metadata list VALS (collations or opclasses).
When non-NIL, must be a finite proper list of length NKEYS whose elements are
NIL or non-empty non-whitespace strings. Signals SQLSTATE 22023 otherwise."
  (when vals
    (unless (%pg-proper-list-p vals)
      (error 'sql-runtime-error :code "22023"
             :message (format nil "index ~A must be a proper list" label)))
    (let ((len (length vals)))
      (unless (= len nkeys)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "index ~A length (~D) does not match key count (~D)"
                                label len nkeys))))
    (loop for v in vals
          for idx from 0
          do (unless (or (null v) (and (stringp v) (> (length (pg-trim-ws v)) 0)))
               (error 'sql-runtime-error :code "22023"
                      :message (format nil "invalid index ~A entry at position ~D" label idx)))))
  t)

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
           (kcolls (and (fboundp 'asql.sql::stmt-create-index-key-colls)
                        (funcall 'asql.sql::stmt-create-index-key-colls stmt)))
           (kops (and (fboundp 'asql.sql::stmt-create-index-key-opclasses)
                      (funcall 'asql.sql::stmt-create-index-key-opclasses stmt)))
           (nkeys (if kexprs (length kexprs) (length (stmt-create-index-columns stmt))))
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
      (%validate-index-key-meta kcolls "key collations" nkeys)
      (%validate-index-key-meta kops "key opclasses" nkeys)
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
      (let* ((kcolls (and (fboundp 'asql.sql::stmt-create-index-key-colls)
                          (funcall 'asql.sql::stmt-create-index-key-colls stmt)))
             (kops (and (fboundp 'asql.sql::stmt-create-index-key-opclasses)
                        (funcall 'asql.sql::stmt-create-index-key-opclasses stmt)))
             (ix (make-asql-index :name (stmt-create-index-name stmt)
                                  :table (if temp (asql-table-name tbl) key)
                                  :columns (stmt-create-index-columns stmt)
                                  :unique (stmt-create-index-unique stmt)
                                  :predicate (stmt-create-index-predicate stmt)
                                  :predicate-text (stmt-create-index-predicate-text stmt)
                                  :seq (incf (asql-db-index-seq db))
                                  :key-exprs (asql.sql::stmt-create-index-key-exprs stmt)
                                  :key-texts (asql.sql::stmt-create-index-key-texts stmt)
                                  :key-colls (%copy-index-key-meta kcolls)
                                  :key-opclasses (%copy-index-key-meta kops))))
        (when (asql-index-unique ix)
          (validate-unique-index-on-rows ix tbl (asql-table-rows tbl) db nil))
        (setf (gethash (stmt-create-index-name stmt) ih) ix)
        (%invalidate-index-flags-cache)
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
(defvar *insert-0-1-result* (make-exec-result :command-p t :tag *insert-0-1-tag*))
(defvar *select-0-tag* "SELECT 0")
(defvar *select-1-tag* "SELECT 1")

(defvar *prepared-insert-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping a single-row prepared INSERT stmt (EQ identity) to a
plan vector when all columns are simple $1..$N params, single-column INTEGER
PK (no AUTOINCREMENT/UNIQUE extras/NOT NULL/CHECK/DEFAULT/generated/STRICT/
WITHOUT ROWID/unique or expression indexes).
  0: tbl       (asql-table struct, EQ checked)
  1: cols      (column vector, EQ checked; ALTER TABLE replaces it)
  2: ih        (db-indexes hash table, EQ checked)
  3: idx-gen   (*index-flags-gen* value checked)
  4: icount    (hash-table-count of ih checked)
  5: ncols     (column count 1..4)
  6: pk-col    (single INTEGER PRIMARY KEY column index)
  7: affs      (affinity vector from %cached-table-col-meta)")

(defun %val-matches-aff-fast-p (v aff)
  (or (eq aff :blob)
      (and (integerp v) (or (eq aff :integer) (eq aff :numeric)))
      (and (stringp v) (eq aff :text))
      (and (floatp v) (eq aff :real))))

(defun %try-build-prepared-insert-plan (db stmt tbl cols)
  "Build and cache a fast-path plan for simple single-row $1..$N INSERT into a
single-column INTEGER PRIMARY KEY table, or return NIL if not eligible."
  (let* ((srows (stmt-insert-rows stmt))
         (or-clause (stmt-insert-or-clause stmt)))
    (when (and srows (null (cdr srows))
               (not (stmt-insert-default-values stmt))
               (or (null or-clause) (eq or-clause :abort))
               (null (stmt-insert-upsert-action stmt))
               (null (stmt-insert-returning stmt))
               (not (asql-table-strict tbl))
               (not (asql-table-without-rowid tbl)))
      (let* ((ncols (length cols))
             (rexprs (car srows)))
        (when (and (>= ncols 1) (<= ncols 4) (= (length rexprs) ncols))
          (let* ((meta (%cached-table-col-meta cols))
                 (affs (svref meta 0))
                 (any-nn (svref meta 1))
                 (has-chk (svref meta 2))
                 (has-dg (svref meta 3)))
            (when (and (not has-chk) (not (asql-table-checks tbl)) (not has-dg))
              (multiple-value-bind (auto-idx pk-idx) (%table-rowid-col-info tbl)
                (when (and (null auto-idx) pk-idx)
                  ;; Allow NOT NULL on pk-col (guaranteed integerp in fast path),
                  ;; reject NOT NULL on any other column.
                  (let ((other-nn nil))
                    (when any-nn
                      (dotimes (i ncols)
                        (when (and (/= i pk-idx) (colinfo-not-null (aref cols i)))
                          (setq other-nn t)
                          (return))))
                    (when (not other-nn)
                      (let ((idxs (resolve-insert-columns tbl (stmt-insert-columns stmt)))
                            (ok t)
                            (k 0))
                        ;; Require identity column order 0..ncols-1 and params $1..$ncols.
                        (do ((is idxs (cdr is))
                             (es rexprs (cdr es)))
                            ((null is) (when es (setq ok nil)))
                          (when (or (null es)
                                    (/= (car is) k)
                                    (not (param-expr-p (car es)))
                                    (not (eql (param-expr-index (car es)) (1+ k))))
                            (setq ok nil)
                            (return))
                          (incf k))
                        (when (and ok (= k ncols))
                          (let ((ucs (unique-constraint-columns tbl)))
                            (when (and ucs (null (cdr ucs))
                                       (consp (car ucs)) (null (cdar ucs))
                                       (= (caar ucs) pk-idx))
                              (multiple-value-bind (has-uniq-ix has-expr-ix)
                                  (%table-has-unique-or-expr-index-p db tbl)
                                (when (and (not has-uniq-ix) (not has-expr-ix))
                                  (let* ((ih (asql-db-indexes db))
                                         (icount (if ih (hash-table-count ih) 0))
                                         (plan (make-array 8)))
                                    (setf (aref plan 0) tbl
                                          (aref plan 1) cols
                                          (aref plan 2) ih
                                          (aref plan 3) *index-flags-gen*
                                          (aref plan 4) icount
                                          (aref plan 5) ncols
                                          (aref plan 6) pk-idx
                                          (aref plan 7) affs)
                                    (when (>= (hash-table-count *prepared-insert-cache*) 1024)
                                      (clrhash *prepared-insert-cache*))
                                    (setf (gethash stmt *prepared-insert-cache*) plan)
                                    plan))))))))))))))))))

(defun %exec-prepared-insert-fast (db plan tbl name params)
  "Execute a cached single-row $1..$N INSERT with zero closure/list/struct
overhead.  Returns *INSERT-0-1-RESULT* on success, or NIL to fall back to the
general EXEC-INSERT path without mutating TBL."
  (let* ((ncols (svref plan 5))
         (pk-col (svref plan 6))
         (affs (svref plan 7)))
    (when (and params (>= (length params) ncols))
      (let ((pk-val (aref params pk-col)))
        (when (integerp pk-val)
          (let ((aff-ok nil)
                (v0 nil) (v1 nil) (v2 nil) (v3 nil))
            (cond
              ((= ncols 3)
               (setq v0 (aref params 0) v1 (aref params 1) v2 (aref params 2))
               (setq aff-ok (and (%val-matches-aff-fast-p v0 (aref affs 0))
                                 (%val-matches-aff-fast-p v1 (aref affs 1))
                                 (%val-matches-aff-fast-p v2 (aref affs 2)))))
              ((= ncols 2)
               (setq v0 (aref params 0) v1 (aref params 1))
               (setq aff-ok (and (%val-matches-aff-fast-p v0 (aref affs 0))
                                 (%val-matches-aff-fast-p v1 (aref affs 1)))))
              ((= ncols 1)
               (setq v0 (aref params 0))
               (setq aff-ok (%val-matches-aff-fast-p v0 (aref affs 0))))
              ((= ncols 4)
               (setq v0 (aref params 0) v1 (aref params 1)
                     v2 (aref params 2) v3 (aref params 3))
               (setq aff-ok (and (%val-matches-aff-fast-p v0 (aref affs 0))
                                 (%val-matches-aff-fast-p v1 (aref affs 1))
                                 (%val-matches-aff-fast-p v2 (aref affs 2))
                                 (%val-matches-aff-fast-p v3 (aref affs 3))))))
            (when aff-ok
              (let ((uc (asql-table-unique-cache tbl))
                    (old (asql-table-rows tbl)))
                (when (and uc old (eq (car uc) old)
                           (consp (cdr uc)) (null (cddr uc)))
                  (let* ((ent (cadr uc))
                         (cs (first ent))
                         (node (third ent)))
                    (when (and (consp cs) (null (cdr cs)) (= (car cs) pk-col)
                               (uc-node-p node))
                      (when (uc-node-has-key-p node pk-val)
                        (error 'sql-runtime-error :code "23505"
                               :message (unique-violation-message tbl cs)))
                      (let ((row (make-array ncols)))
                        (cond
                          ((= ncols 3)
                           (setf (aref row 0) v0 (aref row 1) v1 (aref row 2) v2))
                          ((= ncols 2)
                           (setf (aref row 0) v0 (aref row 1) v1))
                          ((= ncols 1)
                           (setf (aref row 0) v0))
                          ((= ncols 4)
                           (setf (aref row 0) v0 (aref row 1) v1
                                 (aref row 2) v2 (aref row 3) v3)))
                        (let ((m (uc-node-ensure-mutable node 1)))
                          (uc-node-add-key m pk-val)
                          (setf (third ent) m))
                        (let ((cell (cons row nil))
                              (rt (asql-table-rows-tail tbl)))
                          (if (and rt (eq (car rt) old))
                              (setf (cdr (cdr rt)) cell
                                    (cdr rt) cell)
                              (let ((tail (last old)))
                                (setf (cdr tail) cell
                                      (asql-table-rows-tail tbl) (cons old cell)))))
                        (when (asql-table-col-hash tbl)
                          (setf (asql-table-col-hash tbl) nil))
                        (setf (asql-db-last-insert-rowid db) pk-val)
                        (when (or (asql-db-pager db) (asql-db-shared db))
                          (let ((dt (asql-db-dirty-tables db)))
                            (when (and dt (not (gethash name dt)))
                              (setf (gethash name dt) t))
                            (let* ((shared (asql-db-shared db))
                                   (sht (and shared (not (db-isolated-p db))
                                             (asql-db-dirty-tables shared))))
                              (when (and sht (not (gethash name sht)))
                                (setf (gethash name sht) t)))))
                        (return-from %exec-prepared-insert-fast *insert-0-1-result*)))))))))))))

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

(defvar *rowid-col-info-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping a table's column vector (EQ identity) to
(AUTO-IDX . PK-IDX).  ALTER TABLE installs a fresh column vector, so entries
invalidate automatically.")

(defun %table-rowid-col-info (tbl)
  "Return (values AUTO-IDX PK-IDX), cached by TBL's column vector identity."
  (let* ((cols (asql-table-columns tbl))
         (cached (gethash cols *rowid-col-info-cache*)))
    (when cached
      (return-from %table-rowid-col-info (values (car cached) (cdr cached))))
    (let ((n (length cols))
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
      (let ((resolved-pk (or auto-idx
                             (when (and (= pk-count 1)
                                        (string-equal (colinfo-type (aref cols pk-idx)) "INTEGER"))
                               pk-idx))))
        (when (>= (hash-table-count *rowid-col-info-cache*) 4096)
          (clrhash *rowid-col-info-cache*))
        (setf (gethash cols *rowid-col-info-cache*) (cons auto-idx resolved-pk))
        (values auto-idx resolved-pk)))))

(defun exec-insert (db stmt params)
  (when (stmt-insert-returning stmt)
    (dolist (it (stmt-insert-returning stmt))
      (window-check-misuse (select-item-expr it) "RETURNING")))
  (let* ((name (stmt-insert-table stmt))
         (tt (asql-db-temp-tables db))
         (has-tt (and tt (> (hash-table-count tt) 0)))
         (att (asql-db-attached db))
         (has-att (and att (> (hash-table-count att) 0)))
         (has-dot (%sql-name-has-dot-p name))
         (simple-name-p (and (not has-tt) (not has-att) (not has-dot)))
         (tbl (if simple-name-p
                  (gethash name (asql-db-tables db))
                  (or (find-table-for-query db name) (find-table db name)))))
    (when (and (db-isolated-p db)
               (asql-db-tx-active db)
               (or has-tt
                   (let ((tv (asql-db-temp-views db)))
                     (and tv (> (hash-table-count tv) 0)))))
      (if (and tbl (not (table-temp-p db tbl)))
          (multiple-value-bind (cte-hit cte-names)
              (%ctes-touch-temp-p db (asql.sql::stmt-insert-ctes stmt))
            (when (or cte-hit
                      (and (stmt-insert-query stmt)
                           (%query-touches-temp-p db (stmt-insert-query stmt) cte-names))
                      (some (lambda (row)
                              (some (lambda (e) (%expr-touches-temp-p db e cte-names)) row))
                            (stmt-insert-rows stmt)))
              (error 'sql-runtime-error :code "0A000"
                     :message "cannot execute INSERT referencing a temporary table against a permanent table in an isolated transaction")))
          (when (null tbl)
            (multiple-value-bind (schema base) (db-schema-qualifier name)
              (let ((view (db-lookup-view db schema base)))
                (when view
                  (let ((temp-view-p (asql-view-temp view)))
                    (multiple-value-bind (cte-hit cte-names)
                        (%ctes-touch-temp-p db (asql.sql::stmt-insert-ctes stmt))
                      (when (or temp-view-p
                                cte-hit
                                (and (stmt-insert-query stmt)
                                     (%query-touches-temp-p db (stmt-insert-query stmt) cte-names))
                                (some (lambda (row)
                                        (some (lambda (e) (%expr-touches-temp-p db e cte-names)) row))
                                      (stmt-insert-rows stmt))
                                (let ((vq (view-parse-query view)))
                                  (and vq (%query-touches-temp-p db vq nil))))
                        (error 'sql-runtime-error :code "0A000"
                               :message "cannot execute INSERT through a view involving a temporary object in an isolated transaction"))))))))))
    (let ((plan-valid-p nil))
      ;; Ultra-fast cached path for simple single-row $1..$N prepared INSERT.
      (when (and simple-name-p tbl
                 (null (asql-db-foreign-keys db))
                 (not (%db-has-fts-tables-p db))
                 (not (%db-has-triggers-p db))
                 (not (and (fboundp '%pg-identity-table-has-p)
                           (funcall '%pg-identity-table-has-p db
                                    (%pg-identity-table-key db tbl)))))
        (let ((plan (gethash stmt *prepared-insert-cache*)))
          (when plan
            (let ((ih (asql-db-indexes db)))
              (when (and (eq tbl (svref plan 0))
                         (eq (asql-table-columns tbl) (svref plan 1))
                         (eq ih (svref plan 2))
                         (= *index-flags-gen* (svref plan 3))
                         (= (if ih (hash-table-count ih) 0) (svref plan 4)))
                (setq plan-valid-p t)
                (let ((fast-res (%exec-prepared-insert-fast db plan tbl name params)))
                  (when fast-res
                    (return-from exec-insert fast-res))))))))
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
           (idxs (resolve-insert-columns tbl stmt-cols))
           (nidxs (length idxs)))
      (validate-insert-values-arity stmt nidxs)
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
          (db-mark-dirty-structural db t)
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
                  (if simple-name-p
                      (when (or (asql-db-pager db) (asql-db-shared db))
                        (let ((dt (asql-db-dirty-tables db)))
                          (when (and dt (not (gethash name dt)))
                            (setf (gethash name dt) t))
                          (let* ((shared (asql-db-shared db))
                                 (sht (and shared (not (db-isolated-p db)) (asql-db-dirty-tables shared))))
                            (when (and sht (not (gethash name sht)))
                              (setf (gethash name sht) t)))))
                      (unless (table-temp-p db tbl)
                        (db-mark-table-dirty db name))))
                (if returning
                    (let* ((cnamev (table-col-name-vec tbl))
                           (ret-name (or (asql.sql::stmt-insert-alias stmt) name))
                           (plan (returning-plan returning ret-name cnamev)))
                      (multiple-value-bind (rcnames rrows)
                          (returning-result plan ret-name cnamev new-rows db params)
                        (make-exec-result :columns rcnames :rows rrows :command-p t
                                          :tag (%insert-tag nrows))))
                    (progn
                      (when (and simple-name-p (= nrows 1)
                                 (not plan-valid-p)
                                 (null (asql-db-foreign-keys db))
                                 (not has-fts-ht)
                                 (not (%db-has-triggers-p db)))
                        (%try-build-prepared-insert-plan db stmt tbl (asql-table-columns tbl)))
                      (if (= nrows 1)
                          *insert-0-1-result*
                          (make-exec-result :command-p t
                                            :tag (%insert-tag nrows)))))))))))))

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
                                      :key-texts (asql-index-key-texts ix)
                                      :key-colls (%copy-index-key-meta (asql-index-key-colls ix))
                                      :key-opclasses (%copy-index-key-meta (asql-index-key-opclasses ix)))))
          (setf (gethash key ih) newix)
          (%invalidate-index-flags-cache)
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

(defun %fk-def->catalog-entry (fk)
  "Encode an FK-DEF struct (or legacy cons) for catalog serialization.
Emits the compact 2-element (PARENT COLS) form when all options are default,
and the 7-element (PARENT COLS ON-DELETE ON-UPDATE DEFERRABLE INITIALLY-DEFERRED MATCH-TYPE)
form otherwise."
  (if (fk-def-p fk)
      (let ((od (or (fk-def-on-delete fk) :no-action))
            (ou (or (fk-def-on-update fk) :no-action))
            (def (and (fk-def-deferrable fk) t))
            (id (and (fk-def-initially-deferred fk) t))
            (mt (or (fk-def-match-type fk) :simple)))
        (if (and (eq od :no-action) (eq ou :no-action) (null def) (null id) (eq mt :simple))
            (list (fk-def-parent fk) (copy-list (fk-def-cols fk)))
            (list (fk-def-parent fk) (copy-list (fk-def-cols fk)) od ou def id mt)))
      (list (car fk) (mapcar #'identity (cdr fk)))))

(defun %catalog-entry->fk-def (fk)
  "Restore an FK-DEF struct from a catalog entry (2-element legacy list,
6-element extended list, or 7-element extended list with MATCH-TYPE)."
  (if (fk-def-p fk)
      fk
      (asql.sql::make-fk-def
       :parent (first fk)
       :cols (copy-list (second fk))
       :on-delete (or (third fk) :no-action)
       :on-update (or (fourth fk) :no-action)
       :deferrable (and (fifth fk) t)
       :initially-deferred (and (sixth fk) t)
       :match-type (or (seventh fk) :simple))))

(defun %fk-action->str (act)
  (string-downcase (symbol-name (or act :no-action))))

(defun %str->fk-action (s)
  (cond ((string= s "cascade") :cascade)
        ((string= s "restrict") :restrict)
        ((string= s "set-null") :set-null)
        ((string= s "set-default") :set-default)
        (t :no-action)))

(defun %fk-flags->u8 (def id &optional (match-type :simple))
  (logior (if def 1 0)
          (if id 2 0)
          (case match-type
            (:full 4)
            (:partial 8)
            (otherwise 0))))

(defun %u8->fk-match-type (fl)
  "Decode MATCH-TYPE from FK flags byte FL (bits 2-3), rejecting invalid bit combos."
  (unless (zerop (logand fl #xF0))
    (error 'io-error
           :message (format nil "corrupt catalog: invalid FK flags #x~X" fl)))
  (let ((mt (logand fl 12)))
    (cond ((= mt 0) :simple)
          ((= mt 4) :full)
          ((= mt 8) :partial)
          (t (error 'io-error
                    :message (format nil "corrupt catalog: invalid FK match flags #x~X" fl))))))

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
                        :fks (mapcar #'%fk-def->catalog-entry (colinfo-fks c)))
                  colpl)))
        (push (list :name name
                    :columns (nreverse colpl)
                    :uniques (asql-table-uniques tbl)
                    :checks (mapcar #'expr->text (asql-table-checks tbl))
                    :foreign-keys (when (fboundp 'asql-table-foreign-keys)
                                    (mapcar (lambda (entry)
                                              (list (copy-list (first entry))
                                                    (%fk-def->catalog-entry (second entry))))
                                            (funcall 'asql-table-foreign-keys tbl)))
                    :heap-first (or (car hp) 0)
                    :heap-last (or (cdr hp) 0)
                    :serial-seqs (%copy-serial-seqs (asql-table-serial-seqs tbl)))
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
          (pkdesc-entries nil)
          (fk-meta-entries nil)
          (tfk-entries nil)
          (serial-seq-entries nil))
      (dolist (tbl tables)
        (let ((tname (getf tbl :name))
              (idxs nil)
              (ci 0))
          (dolist (c (getf tbl :columns))
            (when (getf c :pk-desc) (push ci idxs))
            (let ((fi 0))
              (dolist (fk (getf c :fks))
                (when (cddr fk)
                  (push (list tname ci fi
                              (or (third fk) :no-action)
                              (or (fourth fk) :no-action)
                              (and (fifth fk) t)
                              (and (sixth fk) t)
                              (or (seventh fk) :simple))
                        fk-meta-entries))
                (incf fi)))
            (incf ci))
          (when idxs
            (push (cons tname (nreverse idxs)) pkdesc-entries))
          (when (getf tbl :foreign-keys)
            (push (cons tname (getf tbl :foreign-keys)) tfk-entries))
          (when (getf tbl :serial-seqs)
            (push (cons tname (getf tbl :serial-seqs)) serial-seq-entries))))
      (setq pkdesc-entries (nreverse pkdesc-entries)
            fk-meta-entries (nreverse fk-meta-entries)
            tfk-entries (nreverse tfk-entries)
            serial-seq-entries (nreverse serial-seq-entries))
      (when (or vcols-entries pkdesc-entries fk-meta-entries tfk-entries serial-seq-entries)
        ;; Always emit earlier trailing count headers whenever any later trailing
        ;; section is present so decoders stay positionally synchronized.
        (asql.storage::%cat-u32 out (length vcols-entries))
        (dolist (v vcols-entries)
          (asql.storage::%cat-str out (getf v :name))
          (let ((cols (getf v :columns)))
            (asql.storage::%cat-u32 out (length cols))
            (dolist (c cols) (asql.storage::%cat-str out c))))
        (when (or pkdesc-entries fk-meta-entries tfk-entries serial-seq-entries)
          (asql.storage::%cat-u32 out (length pkdesc-entries))
          (dolist (e pkdesc-entries)
            (asql.storage::%cat-str out (car e))
            (let ((idxs (cdr e)))
              (asql.storage::%cat-u32 out (length idxs))
              (dolist (ci idxs) (asql.storage::%cat-u32 out ci)))))
        (when (or fk-meta-entries tfk-entries serial-seq-entries)
          (asql.storage::%cat-u32 out (length fk-meta-entries))
          (dolist (m fk-meta-entries)
            (asql.storage::%cat-str out (first m))
            (asql.storage::%cat-u32 out (second m))
            (asql.storage::%cat-u32 out (third m))
            (asql.storage::%cat-str out (%fk-action->str (fourth m)))
            (asql.storage::%cat-str out (%fk-action->str (fifth m)))
            (asql.storage::%cat-u8 out (%fk-flags->u8 (sixth m) (seventh m) (eighth m)))))
        (when (or tfk-entries serial-seq-entries)
          (asql.storage::%cat-u32 out (length tfk-entries))
          (dolist (te tfk-entries)
            (asql.storage::%cat-str out (car te))
            (let ((entries (cdr te)))
              (asql.storage::%cat-u32 out (length entries))
              (dolist (entry entries)
                (let ((ccols (first entry))
                      (fk (second entry)))
                  (asql.storage::%cat-u32 out (length ccols))
                  (dolist (cn ccols) (asql.storage::%cat-str out cn))
                  (asql.storage::%cat-str out (first fk))
                  (let ((pcols (second fk)))
                    (asql.storage::%cat-u32 out (length pcols))
                    (dolist (pn pcols) (asql.storage::%cat-str out pn)))
                  (asql.storage::%cat-str out (%fk-action->str (third fk)))
                  (asql.storage::%cat-str out (%fk-action->str (fourth fk)))
                  (asql.storage::%cat-u8 out (%fk-flags->u8 (fifth fk) (sixth fk) (seventh fk)))))))
          (when serial-seq-entries
            (asql.storage::%cat-u32 out (length serial-seq-entries))
            (dolist (se serial-seq-entries)
              (asql.storage::%cat-str out (car se))
              (let ((seqs (cdr se)))
                (asql.storage::%cat-u32 out (length seqs))
                (dolist (pair seqs)
                  (asql.storage::%cat-str out (car pair))
                  (asql.storage::%cat-str out (format nil "~D" (cdr pair))))))))))
    (let ((res (make-octet-vec (length out))))
      (dotimes (i (length out) res) (setf (aref res i) (aref out i))))))

(defun %cat-serial-max-val (type-str)
  "Maximum valid counter for a persisted PG SERIAL column type string, or NIL."
  (when (stringp type-str)
    (let ((u (string-upcase (string-trim '(#\Space #\Tab) type-str))))
      (cond ((or (string= u "SMALLSERIAL") (string= u "SERIAL2")) 32767)
            ((or (string= u "BIGSERIAL") (string= u "SERIAL8")) 9223372036854775807)
            ((or (string= u "SERIAL") (string= u "SERIAL4")) 2147483647)
            (t nil)))))

(defun %cat-next-section-p (r)
  "T when at least 4 bytes remain for the next trailing section count; NIL on
exact EOF (legacy catalog).  Signals IO-ERROR [58030] on a 1-3 byte truncated tail."
  (let ((rem (- (asql.storage::cat-rdr-end r) (asql.storage::cat-rdr-pos r))))
    (cond ((zerop rem) nil)
          ((< rem 4)
           (error 'io-error :message "truncated catalog: u32 past end"))
          (t t))))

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
                 (nchk (asql.storage::%rd-u32 r)) (checks nil))
            (dotimes (k nchk) (push (asql.storage::%rd-str r) checks))
            (let ((nfk (asql.storage::%rd-u32 r)) (fks nil))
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
                      cols)))))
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
      (when (%cat-next-section-p r)
        (let ((ntr (asql.storage::%rd-u32 r)))
          (dotimes (i ntr)
            (let ((n (asql.storage::%rd-str r))
                  (tb (asql.storage::%rd-str r))
                  (tx (asql.storage::%rd-str r))
                  (sq (asql.storage::%rd-u32 r)))
              (push (list :name n :table tb :text tx :seq sq) triggers)))))
      (when (%cat-next-section-p r)
        (let ((nvt (asql.storage::%rd-u32 r)))
          (dotimes (i nvt)
            (let* ((vn (asql.storage::%rd-str r))
                   (vm (asql.storage::%rd-str r))
                   (nc (asql.storage::%rd-u32 r))
                   (cs nil))
              (dotimes (j nc) (push (asql.storage::%rd-str r) cs))
              (push (list :name vn :module vm :columns (nreverse cs)) vtabs)))))
      (when (%cat-next-section-p r)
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
      (when (%cat-next-section-p r)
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
      (when (%cat-next-section-p r)
        (let ((nfm (asql.storage::%rd-u32 r))
              (fm-map (make-hash-table :test 'equal)))
          (dotimes (i nfm)
            (let* ((tn (asql.storage::%rd-str r))
                   (ci (asql.storage::%rd-u32 r))
                   (fi (asql.storage::%rd-u32 r))
                   (od (%str->fk-action (asql.storage::%rd-str r)))
                   (ou (%str->fk-action (asql.storage::%rd-str r)))
                   (fl (asql.storage::%rd-u8 r))
                   (def (not (zerop (logand fl 1))))
                   (id (not (zerop (logand fl 2))))
                   (mt (%u8->fk-match-type fl)))
              (push (list ci fi od ou def id mt) (gethash tn fm-map))))
          (when (> nfm 0)
            (setq tables
                  (mapcar (lambda (tbl)
                            (let ((metas (gethash (getf tbl :name) fm-map)))
                              (if (null metas)
                                  tbl
                                  (let ((newcols nil)
                                        (ci 0))
                                    (dolist (c (getf tbl :columns))
                                      (let ((cmetas (remove-if-not (lambda (m) (= (first m) ci)) metas)))
                                        (if (null cmetas)
                                            (push c newcols)
                                            (let ((newfks nil)
                                                  (fi 0))
                                              (dolist (fk (getf c :fks))
                                                (let ((m (find fi cmetas :key #'second :test #'=)))
                                                  (push (if m
                                                            (list (first fk) (second fk)
                                                                  (third m) (fourth m)
                                                                  (fifth m) (sixth m)
                                                                  (seventh m))
                                                            fk)
                                                        newfks))
                                                (incf fi))
                                              (let ((ccopy (copy-list c)))
                                                (setf (getf ccopy :fks) (nreverse newfks))
                                                (push ccopy newcols)))))
                                      (incf ci))
                                    (let ((tcopy (copy-list tbl)))
                                      (setf (getf tcopy :columns) (nreverse newcols))
                                      tcopy)))))
                          tables)))))
      (when (%cat-next-section-p r)
        (let ((ntfk (asql.storage::%rd-u32 r))
              (tfk-map (make-hash-table :test 'equal)))
          (dotimes (i ntfk)
            (let* ((tn (asql.storage::%rd-str r))
                   (ne (asql.storage::%rd-u32 r))
                   (entries nil))
              (dotimes (j ne)
                (let* ((nc (asql.storage::%rd-u32 r))
                       (ccols nil))
                  (dotimes (k nc) (push (asql.storage::%rd-str r) ccols))
                  (let* ((pt (asql.storage::%rd-str r))
                         (np (asql.storage::%rd-u32 r))
                         (pcols nil))
                    (dotimes (k np) (push (asql.storage::%rd-str r) pcols))
                    (let* ((od (%str->fk-action (asql.storage::%rd-str r)))
                           (ou (%str->fk-action (asql.storage::%rd-str r)))
                           (fl (asql.storage::%rd-u8 r))
                           (def (not (zerop (logand fl 1))))
                           (id (not (zerop (logand fl 2))))
                           (mt (%u8->fk-match-type fl)))
                      (push (list (nreverse ccols)
                                  (if (and (eq od :no-action) (eq ou :no-action)
                                           (null def) (null id) (eq mt :simple))
                                      (list pt (nreverse pcols))
                                      (list pt (nreverse pcols) od ou def id mt)))
                            entries)))))
              (setf (gethash tn tfk-map) (nreverse entries))))
          (when (> ntfk 0)
            (setq tables
                  (mapcar (lambda (tbl)
                            (let ((tfks (gethash (getf tbl :name) tfk-map)))
                              (if (null tfks)
                                  tbl
                                  (let ((tcopy (copy-list tbl)))
                                    (setf (getf tcopy :foreign-keys) tfks)
                                    tcopy))))
                          tables)))))
      (when (%cat-next-section-p r)
        (let ((nss (asql.storage::%rd-u32 r))
              (ss-map (make-hash-table :test 'equal)))
          (dotimes (i nss)
            (let* ((tn (asql.storage::%rd-str r))
                   (np (asql.storage::%rd-u32 r))
                   (seqs nil))
              (dotimes (j np)
                (let* ((cname (asql.storage::%rd-str r))
                       (vstr (asql.storage::%rd-str r))
                       (val (and (stringp vstr) (> (length vstr) 0)
                                 (handler-case (parse-integer vstr :junk-allowed nil)
                                   (error () nil)))))
                  (unless (and (stringp cname) (> (length cname) 0)
                               (integerp val) (>= val 1))
                    (error 'io-error
                           :message (format nil "corrupt catalog: invalid serial sequence entry (~S . ~S)"
                                            cname vstr)))
                  (push (cons cname val) seqs)))
              (when seqs
                (setf (gethash tn ss-map) (nreverse seqs)))))
          (when (> nss 0)
            (setq tables
                  (mapcar (lambda (tbl)
                            (let ((seqs (gethash (getf tbl :name) ss-map)))
                              (if (null seqs)
                                  tbl
                                  (progn
                                    (dolist (pair seqs)
                                      (let* ((cname (car pair))
                                             (val (cdr pair))
                                             (col (find-if (lambda (c)
                                                             (string= (getf c :name) cname))
                                                           (getf tbl :columns)))
                                             (maxv (and col (%cat-serial-max-val (getf col :type)))))
                                        (when (and maxv (> val maxv))
                                          (error 'io-error
                                                 :message (format nil "corrupt catalog: serial sequence ~A.~A=~D exceeds max ~D"
                                                                  (getf tbl :name) cname val maxv)))))
                                    (let ((tcopy (copy-list tbl)))
                                      (setf (getf tcopy :serial-seqs) seqs)
                                      tcopy)))))
                          tables)))))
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
                                  :fks (mapcar #'%catalog-entry->fk-def
                                               (getf cspec :fks)))
                    cols))
            (setf (gethash name (asql-db-tables db))
                  (make-asql-table :name name
                                   :columns (coerce (nreverse cols) 'vector)
                                   :rows (heap-scan heap)
                                   :uniques (getf tspec :uniques)
                                   :checks (mapcar (lambda (s) (load-expr-text s "CHECK"))
                                                   (getf tspec :checks))
                                   :foreign-keys (mapcar (lambda (entry)
                                                           (list (copy-list (first entry))
                                                                 (%catalog-entry->fk-def (second entry))))
                                                         (getf tspec :foreign-keys))
                                   :serial-seqs (%copy-serial-seqs (getf tspec :serial-seqs)))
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
            (%invalidate-index-flags-cache)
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

(defun %stmt-create-type-p (stmt)
  (and (fboundp 'asql.sql::stmt-create-type-p)
       (funcall 'asql.sql::stmt-create-type-p stmt)))

(defun %stmt-drop-type-p (stmt)
  (and (fboundp 'asql.sql::stmt-drop-type-p)
       (funcall 'asql.sql::stmt-drop-type-p stmt)))

(defun %stmt-create-domain-p (stmt)
  (and (fboundp 'asql.sql::stmt-create-domain-p)
       (funcall 'asql.sql::stmt-create-domain-p stmt)))

(defun %stmt-drop-domain-p (stmt)
  (and (fboundp 'asql.sql::stmt-drop-domain-p)
       (funcall 'asql.sql::stmt-drop-domain-p stmt)))

(defun %stmt-create-sequence-p (stmt)
  (and (fboundp 'asql.sql::stmt-create-sequence-p)
       (funcall 'asql.sql::stmt-create-sequence-p stmt)))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL sequences (W50 S246): CREATE [TEMP] SEQUENCE + nextval/currval/lastval
;;;; ---------------------------------------------------------------------------

(defconstant +pg-seq-int2-min+ -32768)
(defconstant +pg-seq-int2-max+ 32767)
(defconstant +pg-seq-int4-min+ -2147483648)
(defconstant +pg-seq-int4-max+ 2147483647)
(defconstant +pg-seq-int8-min+ -9223372036854775808)
(defconstant +pg-seq-int8-max+ 9223372036854775807)

(defstruct asql-pg-sequence
  name
  (schema "public")
  (temp nil)
  (start 1)
  (increment 1)
  (minvalue 1)
  (maxvalue +pg-seq-int8-max+)
  (cycle nil)
  (cache 1)
  (owned-by nil)
  (last-value nil)
  (called-p nil))

(defstruct pg-seq-session-state
  (lastval nil)
  (lastval-set-p nil)
  (last-seq nil)
  (currvals (make-hash-table :test 'eq)))

(defstruct pg-seq-tx-state
  (snapshot nil)
  (savepoints nil))

(defvar *db-pg-sequences* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table((schema-lc . base-lc) -> ASQL-PG-SEQUENCE) for permanent sequences.")

(defvar *db-temp-pg-sequences* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table((\"pg_temp\" . base-lc) -> ASQL-PG-SEQUENCE) for pg_temp/temp sequences.")

(defvar *db-pg-seq-session* (%make-weak-db-table)
  "Weak map ASQL-DB -> PG-SEQ-SESSION-STATE for per-session currval/lastval.")

(defvar *pg-seq-commit-added* nil
  "When non-NIL during an isolated session COMMIT replay, holds (shared-db . entries)
where each entry is (target-ht key seq-obj) inserted into SHARED-DB by this replay,
so a failed COMMIT removes only its own sequences without touching concurrent commits.")

(defvar *db-pg-seq-tx-state* (%make-weak-db-table)
  "Weak map ASQL-DB -> PG-SEQ-TX-STATE holding catalog-membership snapshots (never rolling back nextval).")

(defun %pg-seq-display-name (seq)
  "Human-readable name for sequence error messages."
  (let ((sc (asql-pg-sequence-schema seq))
        (bn (asql-pg-sequence-name seq)))
    (if (or (string= sc "public") (string= sc "pg_temp"))
        bn
        (concatenate 'string sc "." bn))))

(defun %copy-seq-catalog-ht (ht)
  "Return a shallow copy of sequence catalog HT (preserving ASQL-PG-SEQUENCE object
identity so sequence advancements survive ROLLBACK), or NIL when HT is NIL."
  (when ht
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v) (setf (gethash k copy) v)) ht)
      copy)))

(defun %pg-seq-catalog-snap (db)
  (cons (%copy-seq-catalog-ht (gethash db *db-pg-sequences*))
        (%copy-seq-catalog-ht (gethash db *db-temp-pg-sequences*))))

(defun %pg-seq-invalidate-rolled-back (db pre-main pre-temp post-main post-temp)
  "Remove sequence identities present in PRE-* but absent in POST-* from DB's
session currvals and clear lastval if it pointed to a rolled-back sequence.
Caller must hold *DB-TYPE-CATALOG-LOCK*."
  (let ((sess (gethash db *db-pg-seq-session*)))
    (when (and sess (or pre-main pre-temp))
      (let ((surviving (make-hash-table :test 'eq))
            (currvals (pg-seq-session-state-currvals sess)))
        (when post-main
          (maphash (lambda (k v) (declare (ignore k)) (setf (gethash v surviving) t))
                   post-main))
        (when post-temp
          (maphash (lambda (k v) (declare (ignore k)) (setf (gethash v surviving) t))
                   post-temp))
        (flet ((prune-from (ht)
                 (when ht
                   (maphash (lambda (k v)
                              (declare (ignore k))
                              (unless (gethash v surviving)
                                (remhash v currvals)
                                (when (eq (pg-seq-session-state-last-seq sess) v)
                                  (setf (pg-seq-session-state-lastval sess) nil
                                        (pg-seq-session-state-lastval-set-p sess) nil
                                        (pg-seq-session-state-last-seq sess) nil))))
                            ht))))
          (prune-from pre-main)
          (prune-from pre-temp))))))

(defun %pg-seq-catalog-restore (db snap)
  (let ((pre-main (gethash db *db-pg-sequences*))
        (pre-temp (gethash db *db-temp-pg-sequences*))
        (m (and (car snap) (%copy-seq-catalog-ht (car snap))))
        (tmp (and (cdr snap) (%copy-seq-catalog-ht (cdr snap)))))
    (if m
        (setf (gethash db *db-pg-sequences*) m)
        (remhash db *db-pg-sequences*))
    (if tmp
        (setf (gethash db *db-temp-pg-sequences*) tmp)
        (remhash db *db-temp-pg-sequences*))
    (%pg-seq-invalidate-rolled-back db pre-main pre-temp m tmp)))

(defun %pg-seq-tx-begin (db)
  (when db
    (with-type-catalog-lock
      (setf (gethash db *db-pg-seq-tx-state*)
            (make-pg-seq-tx-state :snapshot (%pg-seq-catalog-snap db))))))

(defun %pg-seq-reconcile-local-to-shared (db shared)
  "Publish or reconcile any permanent sequences created in isolated session DB into
SHARED's sequence catalog so all sessions share a single ASQL-PG-SEQUENCE identity,
preserving DB's session-local currval/lastval across identity replacement.
Caller must hold *DB-TYPE-CATALOG-LOCK*."
  (let ((local-ht (gethash db *db-pg-sequences*)))
    (when (and local-ht (> (hash-table-count local-ht) 0))
      (let ((shared-ht (or (gethash shared *db-pg-sequences*)
                           (setf (gethash shared *db-pg-sequences*)
                                 (make-hash-table :test 'equal))))
            (sess (gethash db *db-pg-seq-session*)))
        (maphash (lambda (key local-seq)
                   (let ((shared-seq (gethash key shared-ht)))
                     (cond
                       ((null shared-seq)
                        (setf (gethash key shared-ht) local-seq))
                       ((not (eq shared-seq local-seq))
                        ;; Reconcile counter advancement from local-seq into shared-seq
                        ;; (when local-seq was published by tx replay with uncalled shared-seq,
                        ;; or when local-seq advanced further on a monotonic non-cycle sequence).
                        (when (and (asql-pg-sequence-called-p local-seq)
                                   (or (not (asql-pg-sequence-called-p shared-seq))
                                       (and (not (asql-pg-sequence-cycle local-seq))
                                            (if (> (asql-pg-sequence-increment local-seq) 0)
                                                (> (asql-pg-sequence-last-value local-seq)
                                                   (asql-pg-sequence-last-value shared-seq))
                                                (< (asql-pg-sequence-last-value local-seq)
                                                   (asql-pg-sequence-last-value shared-seq))))))
                          (setf (asql-pg-sequence-last-value shared-seq)
                                (asql-pg-sequence-last-value local-seq)
                                (asql-pg-sequence-called-p shared-seq) t))
                        ;; Re-key session currvals & last-seq to canonical shared-seq.
                        (when sess
                          (let ((cv (pg-seq-session-state-currvals sess)))
                            (multiple-value-bind (val found) (gethash local-seq cv)
                              (when found
                                (remhash local-seq cv)
                                (setf (gethash shared-seq cv) val))))
                          (when (eq (pg-seq-session-state-last-seq sess) local-seq)
                            (setf (pg-seq-session-state-last-seq sess) shared-seq)))))))
                 local-ht)
        (remhash db *db-pg-sequences*)))))

(defun %pg-seq-tx-commit (db)
  (when db
    (let ((shared (asql-db-shared db)))
      (with-type-catalog-lock
        (when shared
          (%pg-seq-reconcile-local-to-shared db shared))
        (remhash db *db-pg-seq-tx-state*)))))

(defun %pg-seq-tx-rollback (db)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-seq-tx-state*)))
        (when (and st (pg-seq-tx-state-snapshot st))
          (%pg-seq-catalog-restore db (pg-seq-tx-state-snapshot st)))
        (remhash db *db-pg-seq-tx-state*)))))

(defun %pg-seq-tx-savepoint (db name)
  (when db
    (with-type-catalog-lock
      (let ((st (or (gethash db *db-pg-seq-tx-state*)
                    (setf (gethash db *db-pg-seq-tx-state*)
                          (make-pg-seq-tx-state :snapshot (%pg-seq-catalog-snap db))))))
        (push (cons name (%pg-seq-catalog-snap db))
              (pg-seq-tx-state-savepoints st))))))

(defun %pg-seq-tx-release (db name)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-seq-tx-state*)))
        (when st
          (let ((tail (member name (pg-seq-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (setf (pg-seq-tx-state-savepoints st) (cdr tail)))))))))

(defun %pg-seq-tx-rollback-to (db name)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-seq-tx-state*)))
        (when st
          (let ((tail (member name (pg-seq-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (setf (pg-seq-tx-state-savepoints st) tail)
              (%pg-seq-catalog-restore db (cdar tail)))))))))

(defun %pg-seq-name-temp-p (raw-name)
  "T when RAW-NAME explicitly specifies the temp or pg_temp schema."
  (when (stringp raw-name)
    (multiple-value-bind (sc base) (db-schema-qualifier (pg-trim-ws raw-name))
      (declare (ignore base))
      (and sc (member (string-downcase sc) '("temp" "pg_temp") :test #'string=) t))))

(defun %parse-pg-seq-ident-part (s start end)
  "Parse one identifier segment S[START..END), handling optional double-quotes
and returning (values NORMALIZED-STR OK-P)."
  (let ((trimmed (pg-trim-ws (subseq s start end))))
    (when (= (length trimmed) 0)
      (return-from %parse-pg-seq-ident-part (values nil nil)))
    (if (char= (char trimmed 0) #\")
        (let ((len (length trimmed))
              (out (make-string-output-stream))
              (i 1))
          (unless (and (>= len 2) (char= (char trimmed (1- len)) #\"))
            (return-from %parse-pg-seq-ident-part (values nil nil)))
          (loop while (< i (1- len)) do
            (let ((ch (char trimmed i)))
              (if (char= ch #\")
                  (if (and (< (1+ i) (1- len)) (char= (char trimmed (1+ i)) #\"))
                      (progn (write-char #\" out) (incf i 2))
                      (return-from %parse-pg-seq-ident-part (values nil nil)))
                  (progn (write-char ch out) (incf i)))))
          (let ((res (get-output-stream-string out)))
            (if (> (length res) 0)
                (values (string-downcase res) t)
                (values nil nil))))
        (if (find #\" trimmed)
            (values nil nil)
            (values (string-downcase trimmed) t)))))

(defun %split-pg-seq-name (raw-name)
  "Split RAW-NAME into (values SCHEMA-LC-OR-NIL BASE-LC OK-P), supporting
optional double-quoted identifiers and rejecting empty names or >1 unquoted dots."
  (unless (stringp raw-name)
    (return-from %split-pg-seq-name (values nil nil nil)))
  (let* ((s (pg-trim-ws raw-name))
         (len (length s))
         (dot-pos nil)
         (in-q nil))
    (when (= len 0)
      (return-from %split-pg-seq-name (values nil nil nil)))
    (dotimes (i len)
      (let ((ch (char s i)))
        (cond
          ((char= ch #\") (setq in-q (not in-q)))
          ((and (char= ch #\.) (not in-q))
           (if dot-pos
               (return-from %split-pg-seq-name (values nil nil nil))
               (setq dot-pos i))))))
    (when in-q
      (return-from %split-pg-seq-name (values nil nil nil)))
    (if dot-pos
        (multiple-value-bind (sc ok1) (%parse-pg-seq-ident-part s 0 dot-pos)
          (multiple-value-bind (bn ok2) (%parse-pg-seq-ident-part s (1+ dot-pos) len)
            (if (and ok1 ok2)
                (values sc bn t)
                (values nil nil nil))))
        (multiple-value-bind (bn ok) (%parse-pg-seq-ident-part s 0 len)
          (if ok
              (values nil bn t)
              (values nil nil nil))))))

(defun %find-pg-sequence (db raw-name)
  "Look up an ASQL-PG-SEQUENCE by RAW-NAME in DB (and DB's shared catalog if
DB is an isolated session view) using structured (schema-lc . base-lc) keys.
Returns the sequence struct or NIL."
  (when (and db (stringp raw-name))
    (multiple-value-bind (schema-lc base-lc ok) (%split-pg-seq-name raw-name)
      (when ok
        (let ((shared (asql-db-shared db)))
          (with-type-catalog-lock
            (cond
              ((null schema-lc)
               (let ((tkey (cons "pg_temp" base-lc))
                     (pkey (cons "public" base-lc)))
                 (or (let ((tht (gethash db *db-temp-pg-sequences*)))
                       (and tht (gethash tkey tht)))
                     (let ((mht (gethash db *db-pg-sequences*)))
                       (and mht (gethash pkey mht)))
                     (and shared
                          (let ((smht (gethash shared *db-pg-sequences*)))
                            (and smht (gethash pkey smht)))))))
              ((or (string= schema-lc "temp") (string= schema-lc "pg_temp"))
               (let ((tht (gethash db *db-temp-pg-sequences*)))
                 (and tht (gethash (cons "pg_temp" base-lc) tht))))
              ((or (string= schema-lc "main") (string= schema-lc "public"))
               (let ((pkey (cons "public" base-lc)))
                 (or (let ((mht (gethash db *db-pg-sequences*)))
                       (and mht (gethash pkey mht)))
                     (and shared
                          (let ((smht (gethash shared *db-pg-sequences*)))
                            (and smht (gethash pkey smht)))))))
              (t
               (let ((key (cons schema-lc base-lc)))
                 (or (let ((mht (gethash db *db-pg-sequences*)))
                       (and mht (gethash key mht)))
                     (and shared
                          (let ((smht (gethash shared *db-pg-sequences*)))
                            (and smht (gethash key smht))))))))))))))

(defun %pg-sequence-nextval (db seq)
  "Advance SEQ atomically (non-transactionally), record per-session currval/lastval/last-seq
on DB, and return the generated integer value. Signals 2200H when exhausted and NO CYCLE."
  (with-type-catalog-lock
    (let* ((inc (asql-pg-sequence-increment seq))
           (minv (asql-pg-sequence-minvalue seq))
           (maxv (asql-pg-sequence-maxvalue seq))
           (next
             (if (not (asql-pg-sequence-called-p seq))
                 (asql-pg-sequence-start seq)
                 (let ((cand (+ (asql-pg-sequence-last-value seq) inc)))
                   (cond
                     ((> inc 0)
                      (cond
                        ((<= cand maxv) cand)
                        ((asql-pg-sequence-cycle seq) minv)
                        (t (error 'sql-runtime-error :code "2200H"
                                  :message (format nil "nextval: reached maximum value of sequence \"~A\" (~D)"
                                                   (%pg-seq-display-name seq) maxv)))))
                     (t
                      (cond
                        ((>= cand minv) cand)
                        ((asql-pg-sequence-cycle seq) maxv)
                        (t (error 'sql-runtime-error :code "2200H"
                                  :message (format nil "nextval: reached minimum value of sequence \"~A\" (~D)"
                                                   (%pg-seq-display-name seq) minv))))))))))
      (setf (asql-pg-sequence-last-value seq) next
            (asql-pg-sequence-called-p seq) t)
      (let ((sess (or (gethash db *db-pg-seq-session*)
                      (setf (gethash db *db-pg-seq-session*)
                            (make-pg-seq-session-state)))))
        (setf (pg-seq-session-state-lastval sess) next
              (pg-seq-session-state-lastval-set-p sess) t
              (pg-seq-session-state-last-seq sess) seq
              (gethash seq (pg-seq-session-state-currvals sess)) next))
      next)))

(defun %pg-sequence-currval (db seq raw-name)
  "Return the last value obtained by NEXTVAL on SEQ in this session, or signal 55000."
  (with-type-catalog-lock
    (let ((sess (gethash db *db-pg-seq-session*)))
      (if sess
          (multiple-value-bind (val found)
              (gethash seq (pg-seq-session-state-currvals sess))
            (if found
                val
                (error 'sql-runtime-error :code "55000"
                       :message (format nil "currval of sequence \"~A\" is not yet defined in this session"
                                        raw-name))))
          (error 'sql-runtime-error :code "55000"
                 :message (format nil "currval of sequence \"~A\" is not yet defined in this session"
                                  raw-name))))))

(defun %pg-sequence-lastval (db)
  "Return the last value obtained by any surviving NEXTVAL in this session, or signal 55000."
  (with-type-catalog-lock
    (let ((sess (gethash db *db-pg-seq-session*)))
      (if (and sess (pg-seq-session-state-lastval-set-p sess))
          (pg-seq-session-state-lastval sess)
          (error 'sql-runtime-error :code "55000"
                 :message "lastval is not yet defined in this session")))))

(defun %pg-seq-type-bounds (raw-type)
  "Return (values MIN MAX) for PostgreSQL sequence AS type specifier."
  (let ((tname (cond ((stringp raw-type) (string-downcase (pg-trim-ws raw-type)))
                     ((symbolp raw-type) (string-downcase (symbol-name raw-type)))
                     (t ""))))
    (cond
      ((member tname '("smallint" "int2") :test #'string=)
       (values +pg-seq-int2-min+ +pg-seq-int2-max+))
      ((member tname '("integer" "int" "int4") :test #'string=)
       (values +pg-seq-int4-min+ +pg-seq-int4-max+))
      ((member tname '("bigint" "int8") :test #'string=)
       (values +pg-seq-int8-min+ +pg-seq-int8-max+))
      (t (let ((*print-circle* t))
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "sequence type must be smallint, integer, or bigint, not ~S"
                                   raw-type)))))))

(defun %parse-pg-sequence-options (opts)
  "Validate and resolve S245's STMT-CREATE-SEQUENCE-OPTIONS plist into
(values START INCREMENT MINVALUE MAXVALUE CYCLE CACHE OWNED-BY).
Supported plist keys (matching S245 `parse-create-sequence'):
  :as <type-str>, :increment <int>, :minvalue <int|:none>,
  :maxvalue <int|:none>, :start <int>, :cache <int>,
  :cycle <t|nil>, :owned-by <str|:none>."
  (unless (%pg-proper-list-p opts)
    (error 'sql-runtime-error :code "42601"
           :message "sequence options must be a proper plist"))
  (let ((seen-inc nil) (inc 1)
        (seen-start nil) (start nil)
        (seen-min nil) (minv nil)
        (seen-max nil) (maxv nil)
        (seen-cycle nil) (cycle nil)
        (seen-cache nil) (cache 1)
        (seen-as nil) (type-min +pg-seq-int8-min+) (type-max +pg-seq-int8-max+)
        (seen-owned nil) (owned-by nil))
    (loop for tail on opts by #'cddr do
      (unless (consp (cdr tail))
        (error 'sql-runtime-error :code "42601"
               :message "sequence options plist must have even length"))
      (let ((k (car tail))
            (v (cadr tail)))
        (case k
          (:increment
           (when seen-inc
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (unless (integerp v)
             (error 'sql-runtime-error :code "22023" :message "INCREMENT must be an integer"))
           (setq seen-inc t inc v))
          (:start
           (when seen-start
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (unless (integerp v)
             (error 'sql-runtime-error :code "22023" :message "START value must be an integer"))
           (setq seen-start t start v))
          (:minvalue
           (when seen-min
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (cond
             ((eq v :none) (setq seen-min t minv nil))
             ((integerp v) (setq seen-min t minv v))
             (t (error 'sql-runtime-error :code "22023" :message "MINVALUE must be an integer or :NONE"))))
          (:maxvalue
           (when seen-max
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (cond
             ((eq v :none) (setq seen-max t maxv nil))
             ((integerp v) (setq seen-max t maxv v))
             (t (error 'sql-runtime-error :code "22023" :message "MAXVALUE must be an integer or :NONE"))))
          (:cycle
           (when seen-cycle
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (unless (or (eq v t) (null v))
             (error 'sql-runtime-error :code "22023" :message "CYCLE option must be T or NIL"))
           (setq seen-cycle t cycle v))
          (:cache
           (when seen-cache
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (unless (and (integerp v) (>= v 1))
             (let ((*print-circle* t))
               (error 'sql-runtime-error :code "22023"
                      :message (format nil "CACHE (~S) must be at least 1" v))))
           (setq seen-cache t cache v))
          (:as
           (when seen-as
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (multiple-value-bind (lo hi) (%pg-seq-type-bounds v)
             (setq seen-as t type-min lo type-max hi)))
          (:owned-by
           (when seen-owned
             (error 'sql-runtime-error :code "42601" :message "conflicting or redundant options"))
           (cond
             ((eq v :none) (setq seen-owned t owned-by nil))
             ((and (stringp v) (> (length (pg-trim-ws v)) 0))
              (setq seen-owned t owned-by (copy-seq v)))
             (t (error 'sql-runtime-error :code "22023" :message "OWNED BY must be a non-empty string or :NONE"))))
          (otherwise
           (let ((*print-circle* t))
             (error 'sql-unsupported-error
                    :message (format nil "unsupported CREATE SEQUENCE option: ~S" k)))))))
    (when (zerop inc)
      (error 'sql-runtime-error :code "22023" :message "INCREMENT must not be zero"))
    (when (or (< inc type-min) (> inc type-max))
      (error 'sql-runtime-error :code "22023"
             :message (format nil "INCREMENT (~D) is out of range for sequence data type" inc)))
    (let ((eff-min (if minv minv (if (> inc 0) 1 type-min)))
          (eff-max (if maxv maxv (if (> inc 0) type-max -1))))
      (when (or (< eff-min type-min) (> eff-min type-max))
        (error 'sql-runtime-error :code "22023"
               :message (format nil "MINVALUE (~D) is out of range for sequence data type" eff-min)))
      (when (or (< eff-max type-min) (> eff-max type-max))
        (error 'sql-runtime-error :code "22023"
               :message (format nil "MAXVALUE (~D) is out of range for sequence data type" eff-max)))
      (unless (< eff-min eff-max)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "MINVALUE (~D) must be less than MAXVALUE (~D)"
                                eff-min eff-max)))
      (let ((eff-start (if seen-start start (if (> inc 0) eff-min eff-max))))
        (when (< eff-start eff-min)
          (error 'sql-runtime-error :code "22023"
                 :message (format nil "START value (~D) cannot be less than MINVALUE (~D)"
                                  eff-start eff-min)))
        (when (> eff-start eff-max)
          (error 'sql-runtime-error :code "22023"
                 :message (format nil "START value (~D) cannot be more than MAXVALUE (~D)"
                                  eff-start eff-max)))
        (values eff-start inc eff-min eff-max cycle cache owned-by)))))

(defun exec-create-sequence (db stmt)
  "Execute PostgreSQL CREATE [TEMP|TEMPORARY] SEQUENCE [IF NOT EXISTS] [schema.]name [options...]."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE SEQUENCE is only supported in PostgreSQL dialect"))
  (when (%holding-type-catalog-lock-p)
    (error 'sql-unsupported-error
           :message "CREATE SEQUENCE cannot run while holding the type catalog lock"))
  (let ((raw-name (and (fboundp 'asql.sql::stmt-create-sequence-name)
                       (funcall 'asql.sql::stmt-create-sequence-name stmt)))
        (temp-flag (and (fboundp 'asql.sql::stmt-create-sequence-temp)
                        (funcall 'asql.sql::stmt-create-sequence-temp stmt)))
        (if-not-exists (and (fboundp 'asql.sql::stmt-create-sequence-if-not-exists)
                            (funcall 'asql.sql::stmt-create-sequence-if-not-exists stmt)))
        (opts (and (fboundp 'asql.sql::stmt-create-sequence-options)
                   (funcall 'asql.sql::stmt-create-sequence-options stmt))))
    (multiple-value-bind (schema-lc base-lc ok) (%split-pg-seq-name raw-name)
      (unless ok
        (let ((*print-circle* t))
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "invalid sequence name: ~S" raw-name))))
      (let ((eff-temp nil)
            (eff-schema "public")
            (rel-key base-lc))
        (cond
          ((and schema-lc (member schema-lc '("temp" "pg_temp") :test #'string=))
           (setq eff-temp t eff-schema "pg_temp" rel-key base-lc))
          ((and temp-flag schema-lc)
           (error 'sql-runtime-error :code "42P16"
                  :message (format nil "cannot create temporary sequence in non-temporary schema \"~A\""
                                   schema-lc)))
          (temp-flag
           (setq eff-temp t eff-schema "pg_temp" rel-key base-lc))
          ((or (null schema-lc) (string= schema-lc "main") (string= schema-lc "public"))
           (setq eff-temp nil eff-schema "public" rel-key base-lc))
          (t
           (unless (and (fboundp 'schema-exists-p)
                        (funcall 'schema-exists-p db schema-lc))
             (error 'sql-runtime-error :code "3F000"
                    :message (format nil "schema \"~A\" does not exist" schema-lc)))
           (setq eff-temp nil
                 eff-schema schema-lc
                 rel-key (concatenate 'string schema-lc "." base-lc))))
        ;; Validate all options before touching the catalog (even for IF NOT EXISTS).
        (multiple-value-bind (start inc minv maxv cycle cache owned-by)
            (%parse-pg-sequence-options opts)
          (let* ((key (cons eff-schema base-lc))
                 (created-p nil)
                 (shared (and (not eff-temp) (asql-db-shared db)))
                 ;; Non-tx permanent CREATE SEQUENCE on a session view publishes directly
                 ;; to SHARED so all sessions observe one canonical sequence object.
                 (direct-owner (if (and shared (not (asql-db-tx-active db)))
                                   shared
                                   db)))
            (with-type-catalog-lock
              (let* ((target-ht (if eff-temp
                                    (or (gethash direct-owner *db-temp-pg-sequences*)
                                        (setf (gethash direct-owner *db-temp-pg-sequences*)
                                              (make-hash-table :test 'equal)))
                                    (or (gethash direct-owner *db-pg-sequences*)
                                        (setf (gethash direct-owner *db-pg-sequences*)
                                              (make-hash-table :test 'equal)))))
                     (shared-ht (and shared (not (eq direct-owner shared))
                                     (gethash shared *db-pg-sequences*)))
                     (rel-ht (if eff-temp (db-temp-tables db) (asql-db-tables db)))
                     (dup-p (or (nth-value 1 (gethash key target-ht))
                                (and shared-ht (nth-value 1 (gethash key shared-ht)))
                                (and rel-ht (nth-value 1 (gethash rel-key rel-ht))))))
                (cond
                  ((and dup-p if-not-exists) nil)
                  (dup-p
                   (error 'sql-runtime-error :code "42P07"
                          :message (format nil "relation \"~A\" already exists" raw-name)))
                  (t
                   (let ((seq-obj (make-asql-pg-sequence
                                   :name base-lc
                                   :schema eff-schema
                                   :temp eff-temp
                                   :start start
                                   :increment inc
                                   :minvalue minv
                                   :maxvalue maxv
                                   :cycle cycle
                                   :cache cache
                                   :owned-by owned-by)))
                     (setf (gethash key target-ht) seq-obj)
                     (when (and (not eff-temp)
                                (consp *pg-seq-commit-added*)
                                (eq direct-owner (car *pg-seq-commit-added*)))
                       (push (list target-ht key seq-obj)
                             (cdr *pg-seq-commit-added*)))
                     (setq created-p t))))))
            (when (and created-p (not eff-temp))
              (db-mark-schema-dirty direct-owner))
            (make-exec-result :command-p t :tag "CREATE SEQUENCE")))))))

(defvar *orig-eval-func* (symbol-function 'eval-func))

(defun eval-func (e ec)
  "Extend EVAL-FUNC with PostgreSQL sequence catalog lookup for nextval/currval/lastval
while delegating all other calls and error cases to the original EVAL-FUNC."
  (when (and (postgres-dialect-p)
             (not (func-expr-over e))
             (ectx-db ec))
    (let ((raw-name (string-downcase (func-expr-name e)))
          (args (func-expr-args e))
          (db (ectx-db ec)))
      (cond
        ((and (string= raw-name "nextval") (= (length args) 1))
         (let ((arg (eval-expr (first args) ec)))
           (when (sql-null-p arg)
             (return-from eval-func +sql-null+))
           (let* ((name (sql-to-text arg))
                  (seq (%find-pg-sequence db name)))
             (if seq
                 (return-from eval-func (%pg-sequence-nextval db seq))
                 (error 'sql-runtime-error :code "42P01"
                        :message (format nil "relation \"~A\" does not exist" name))))))
        ((and (string= raw-name "currval") (= (length args) 1))
         (let ((arg (eval-expr (first args) ec)))
           (when (sql-null-p arg)
             (return-from eval-func +sql-null+))
           (let* ((name (sql-to-text arg))
                  (seq (%find-pg-sequence db name)))
             (if seq
                 (return-from eval-func (%pg-sequence-currval db seq name))
                 (error 'sql-runtime-error :code "42P01"
                        :message (format nil "relation \"~A\" does not exist" name))))))
        ((and (string= raw-name "lastval") (null args))
         (return-from eval-func (%pg-sequence-lastval db))))))
  (funcall *orig-eval-func* e ec))

(defun %alter-multi-stmt-p (stmt)
  "T when STMT is a multi-action ALTER TABLE node: (cons :alter-multi actions)."
  (and (consp stmt) (eq (car stmt) :alter-multi)))

(defun %alter-drop-constraint-stmt-p (stmt)
  "T when STMT is (:alter-drop-constraint tname cname if-exists cascade)."
  (and (consp stmt) (eq (car stmt) :alter-drop-constraint)))

(defun %alter-col-set-not-null-stmt-p (stmt)
  "T when STMT is (:alter-col-set-not-null tname col)."
  (and (consp stmt) (eq (car stmt) :alter-col-set-not-null)))

(defun %alter-col-drop-not-null-stmt-p (stmt)
  "T when STMT is (:alter-col-drop-not-null tname col)."
  (and (consp stmt) (eq (car stmt) :alter-col-drop-not-null)))

(defun %alter-constraint-stmt-p (stmt)
  "T when STMT is (:alter-constraint tname cname deferrable-p init-deferred-p)."
  (and (consp stmt) (eq (car stmt) :alter-constraint)))

(defun %alter-col-set-default-stmt-p (stmt)
  "T when STMT is (:set-default tname col expr expr-text)."
  (and (consp stmt) (eq (car stmt) :set-default)))

(defun %alter-col-drop-default-stmt-p (stmt)
  "T when STMT is (:drop-default tname col)."
  (and (consp stmt) (eq (car stmt) :drop-default)))

(defun %alter-col-type-stmt-p (stmt)
  "T when STMT is (:alter-type tname col new-type-str using-expr)."
  (and (consp stmt) (eq (car stmt) :alter-type)))

(defun %alter-col-set-storage-stmt-p (stmt)
  "T when STMT is (:alter-col-set-storage tname col mode)."
  (and (consp stmt) (eq (car stmt) :alter-col-set-storage)))

(defun %create-policy-stmt-p (stmt)
  "T when STMT is (:create-policy name table permissive-p cmd roles using-expr with-check-expr)."
  (and (consp stmt) (eq (car stmt) :create-policy)))

(defun %drop-policy-stmt-p (stmt)
  "T when STMT is (:drop-policy name table if-exists)."
  (and (consp stmt) (eq (car stmt) :drop-policy)))

(defun %comment-on-stmt-p (stmt)
  "T when STMT is (:comment-on obj-kind target comment-text)."
  (and (consp stmt) (eq (car stmt) :comment-on)))

(defun %drop-cast-stmt-p (stmt)
  "T when STMT is (:drop-cast src-type dst-type if-exists cascade-p)."
  (and (consp stmt) (eq (car stmt) :drop-cast)))

(defun stmt-schema-mutating-p (stmt)
  (or (%alter-multi-stmt-p stmt)
      (%alter-drop-constraint-stmt-p stmt)
      (%alter-col-set-not-null-stmt-p stmt)
      (%alter-col-drop-not-null-stmt-p stmt)
      (%alter-constraint-stmt-p stmt)
      (%alter-col-set-default-stmt-p stmt)
      (%alter-col-drop-default-stmt-p stmt)
      (%alter-col-type-stmt-p stmt)
      (%alter-col-set-storage-stmt-p stmt)
      (%create-policy-stmt-p stmt)
      (%drop-policy-stmt-p stmt)
      (%comment-on-stmt-p stmt)
      (%drop-cast-stmt-p stmt)
      (and (consp stmt) (eq (car stmt) :create-index-on-only))
      (asql.sql::stmt-create-role-p stmt)
      (asql.sql::stmt-drop-role-p stmt)
      (asql.sql::stmt-grant-p stmt)
      (asql.sql::stmt-revoke-p stmt)
      (asql.sql::stmt-create-aggregate-p stmt)
      (asql.sql::stmt-create-rule-p stmt)
      (asql.sql::stmt-drop-rule-p stmt)
      (asql.sql:stmt-create-cast-p stmt)
      (asql.sql:stmt-create-enum-p stmt)
      (asql.sql:stmt-create-operator-p stmt)
      (asql.sql:stmt-alter-index-p stmt)
      (asql.sql:stmt-declare-cursor-p stmt)
      (asql.sql:stmt-merge-p stmt)
      (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-create-view-p stmt) (stmt-drop-view-p stmt)
      (stmt-create-schema-p stmt) (stmt-drop-schema-p stmt)
      (%stmt-create-type-p stmt) (%stmt-drop-type-p stmt)
      (%stmt-create-domain-p stmt) (%stmt-drop-domain-p stmt)
      (%stmt-create-sequence-p stmt)
      (asql.sql::stmt-attach-partition-p stmt)
      (asql.sql::stmt-detach-partition-p stmt)
      (asql.sql::stmt-create-function-p stmt)
      (asql.sql::stmt-drop-function-p stmt)
      (stmt-create-trigger-p stmt) (stmt-drop-trigger-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)
      (asql.sql::stmt-alter-add-constraint-p stmt)
      (stmt-create-virtual-table-p stmt)
      (stmt-pragma-p stmt)
      (asql.sql::stmt-analyze-p stmt)
      (asql.sql::stmt-attach-p stmt) (asql.sql::stmt-detach-p stmt)))

(defun tx-replayable-p (stmt)
  (or (%alter-multi-stmt-p stmt)
      (%alter-drop-constraint-stmt-p stmt)
      (%alter-col-set-not-null-stmt-p stmt)
      (%alter-col-drop-not-null-stmt-p stmt)
      (%alter-constraint-stmt-p stmt)
      (%alter-col-set-default-stmt-p stmt)
      (%alter-col-drop-default-stmt-p stmt)
      (%alter-col-type-stmt-p stmt)
      (%alter-col-set-storage-stmt-p stmt)
      (%create-policy-stmt-p stmt)
      (%drop-policy-stmt-p stmt)
      (%comment-on-stmt-p stmt)
      (%drop-cast-stmt-p stmt)
      (and (consp stmt) (eq (car stmt) :create-index-on-only))
      (asql.sql::stmt-create-role-p stmt)
      (asql.sql::stmt-drop-role-p stmt)
      (asql.sql::stmt-grant-p stmt)
      (asql.sql::stmt-revoke-p stmt)
      (asql.sql::stmt-create-aggregate-p stmt)
      (asql.sql::stmt-create-rule-p stmt)
      (asql.sql::stmt-drop-rule-p stmt)
      (asql.sql:stmt-create-cast-p stmt)
      (asql.sql:stmt-create-enum-p stmt)
      (asql.sql:stmt-create-operator-p stmt)
      (asql.sql:stmt-alter-index-p stmt)
      ;; Note: stmt-declare-cursor-p is session-local (NOT replayed on isolated tx COMMIT).
      (asql.sql:stmt-merge-p stmt)
      (stmt-insert-p stmt)
      (and (fboundp '%insert-overriding-stmt-p) (funcall '%insert-overriding-stmt-p stmt))
      (stmt-update-p stmt) (stmt-delete-p stmt)
      (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-create-view-p stmt) (stmt-drop-view-p stmt)
      (stmt-create-schema-p stmt) (stmt-drop-schema-p stmt)
      (%stmt-create-type-p stmt) (%stmt-drop-type-p stmt)
      (%stmt-create-domain-p stmt) (%stmt-drop-domain-p stmt)
      (%stmt-create-sequence-p stmt)
      (asql.sql::stmt-attach-partition-p stmt)
      (asql.sql::stmt-detach-partition-p stmt)
      (asql.sql::stmt-create-function-p stmt)
      (asql.sql::stmt-drop-function-p stmt)
      (stmt-create-trigger-p stmt) (stmt-drop-trigger-p stmt)
      (stmt-create-virtual-table-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)
      (asql.sql::stmt-alter-add-constraint-p stmt)
      (asql.sql::stmt-truncate-p stmt)))

(defun stmt-declares-temp-p (stmt)
  "T when STMT intrinsically declares a session-local TEMP object (safe to skip
during tx-replay-into-shared regardless of later shadowing)."
  (or (and (stmt-create-table-p stmt) (stmt-create-table-temp stmt))
      (and (stmt-create-table-as-p stmt) (stmt-create-table-as-temp stmt))
      (and (stmt-create-view-p stmt) (stmt-create-view-temp stmt))
      (and (%stmt-create-type-p stmt)
           (fboundp 'asql.sql::stmt-create-type-temp)
           (funcall 'asql.sql::stmt-create-type-temp stmt))
      (and (%stmt-create-domain-p stmt)
           (fboundp 'asql.sql::stmt-create-domain-temp)
           (funcall 'asql.sql::stmt-create-domain-temp stmt))
      (and (%stmt-create-sequence-p stmt)
           (or (and (fboundp 'asql.sql::stmt-create-sequence-temp)
                    (funcall 'asql.sql::stmt-create-sequence-temp stmt))
               (and (fboundp 'asql.sql::stmt-create-sequence-name)
                    (%pg-seq-name-temp-p
                     (funcall 'asql.sql::stmt-create-sequence-name stmt)))))
      (and (stmt-create-trigger-p stmt) (stmt-create-trigger-temp stmt))
      (and (asql.sql::stmt-create-function-p stmt)
           (asql.sql::stmt-create-function-temp-p stmt))
      (and (stmt-create-virtual-table-p stmt) (stmt-create-virtual-table-temp stmt))))

(defun %stmt-target-temp-p (db name)
  (let ((tbl (and name (find-table-for-query db name))))
    (and tbl (table-temp-p db tbl) t)))

(defun stmt-touches-temp-p (db stmt)
  (cond
    ((%alter-multi-stmt-p stmt)
     (let ((actions (cdr stmt)))
       (and actions (every (lambda (act) (stmt-touches-temp-p db act)) actions))))
    ((or (%alter-drop-constraint-stmt-p stmt)
         (%alter-col-set-not-null-stmt-p stmt)
         (%alter-col-drop-not-null-stmt-p stmt)
         (%alter-constraint-stmt-p stmt)
         (%alter-col-set-default-stmt-p stmt)
         (%alter-col-drop-default-stmt-p stmt)
         (%alter-col-type-stmt-p stmt)
         (%alter-col-set-storage-stmt-p stmt))
     (%stmt-target-temp-p db (second stmt)))
    ((or (%create-policy-stmt-p stmt)
         (%drop-policy-stmt-p stmt))
     (and (%drop-schema-proper-list-p (cdr stmt))
          (stringp (third stmt))
          (%stmt-target-temp-p db (third stmt))))
    ((%comment-on-stmt-p stmt)
     (and (%drop-schema-proper-list-p (cdr stmt))
          (= (length (cdr stmt)) 3)
          (stringp (third stmt))
          (%pg-w55-comment-target-temp-p db (second stmt) (third stmt))))
    ((stmt-declares-temp-p stmt) t)
    ((stmt-insert-p stmt) (%stmt-target-temp-p db (stmt-insert-table stmt)))
    ((and (fboundp '%insert-overriding-stmt-p) (funcall '%insert-overriding-stmt-p stmt))
     (stmt-touches-temp-p db (third stmt)))
    ((stmt-update-p stmt) (%stmt-target-temp-p db (stmt-update-table stmt)))
    ((stmt-delete-p stmt) (%stmt-target-temp-p db (stmt-delete-table stmt)))
    ((stmt-alter-add-p stmt) (%stmt-target-temp-p db (stmt-alter-add-table stmt)))
    ((asql.sql::stmt-alter-add-constraint-p stmt)
     (%stmt-target-temp-p db (asql.sql::stmt-alter-add-constraint-table stmt)))
    ((asql.sql::stmt-attach-partition-p stmt)
     (%stmt-target-temp-p db (asql.sql::stmt-attach-partition-parent stmt)))
    ((asql.sql::stmt-detach-partition-p stmt)
     (%stmt-target-temp-p db (asql.sql::stmt-detach-partition-parent stmt)))
    ((stmt-alter-drop-column-p stmt) (%stmt-target-temp-p db (stmt-alter-drop-column-table stmt)))
    ((stmt-alter-rename-column-p stmt) (%stmt-target-temp-p db (stmt-alter-rename-column-table stmt)))
    ((stmt-alter-rename-table-p stmt) (%stmt-target-temp-p db (stmt-alter-rename-table-table stmt)))
    ((stmt-create-index-p stmt) (%stmt-target-temp-p db (stmt-create-index-table stmt)))
    ((stmt-drop-index-p stmt) (and (gethash (stmt-drop-index-name stmt) (db-temp-indexes db)) t))
    ((asql.sql:stmt-alter-index-p stmt)
     (let ((iname (asql.sql:stmt-alter-index-name stmt)))
       (and (stringp iname)
            (let ((base (nth-value 1 (db-schema-qualifier (pg-trim-ws iname)))))
              (and (gethash base (db-temp-indexes db)) t)))))
    ((asql.sql:stmt-create-enum-p stmt)
     (let ((nm (asql.sql:stmt-create-enum-name stmt)))
       (and (stringp nm) (%type-name-temp-p db nm))))
    ((asql.sql:stmt-merge-p stmt)
     (let ((tn (%pg-w56-merge-target-name (asql.sql:stmt-merge-target stmt))))
       (and tn (%stmt-target-temp-p db tn))))
    ((stmt-drop-table-p stmt)
     (let ((names (cons (stmt-drop-table-name stmt)
                        (asql.sql::stmt-drop-table-extra-names stmt))))
       (and names (every (lambda (tn)
                           (let* ((len (if (stringp tn) (length tn) 0))
                                  (b (cond
                                       ((and (>= len 5) (string-equal (subseq tn 0 5) "temp."))
                                        (subseq tn 5))
                                       ((and (>= len 8) (string-equal (subseq tn 0 8) "pg_temp."))
                                        (subseq tn 8))
                                       (t tn))))
                             (and (gethash b (db-temp-tables db)) t)))
                         names))))
    ((stmt-drop-view-p stmt) (and (gethash (stmt-drop-view-name stmt) (db-temp-views db)) t))
    ((%stmt-drop-type-p stmt)
     (let ((names (and (fboundp 'asql.sql::stmt-drop-type-names)
                       (funcall 'asql.sql::stmt-drop-type-names stmt))))
       (and names
            (every (lambda (tn) (%type-name-temp-p db tn))
                   names))))
    ((%stmt-drop-domain-p stmt)
     (let ((names (and (fboundp 'asql.sql::stmt-drop-domain-names)
                       (funcall 'asql.sql::stmt-drop-domain-names stmt))))
       (and names
            (every (lambda (dn) (%domain-name-temp-p db dn))
                   names))))
    ((stmt-create-trigger-p stmt)
     (or (and (stmt-create-trigger-temp stmt) t)
         (%stmt-target-temp-p db (stmt-create-trigger-table stmt))))
    ((stmt-drop-trigger-p stmt)
     (and (nth-value 1 (gethash (stmt-drop-trigger-name stmt) (db-temp-triggers db))) t))
    ((asql.sql::stmt-truncate-p stmt)
     (let ((tbls (asql.sql::stmt-truncate-tables stmt)))
       (and tbls (every (lambda (tn) (%stmt-target-temp-p db tn)) tbls))))
    (t nil)))

(defun %table-ref-temp-p (db ref &optional ctes)
  "T when TABLE-REF node REF resolves to a session-local TEMP table or TEMP view."
  (when (asql.sql::table-ref-p ref)
    (let* ((schema (asql.sql::table-ref-schema ref))
           (name (asql.sql::table-ref-name ref))
           (ns (and schema (string-downcase schema))))
      (cond
        ((and ns (or (string= ns "temp") (string= ns "pg_temp"))) t)
        ((and ns (or (string= ns "main") (string= ns "public"))) nil)
        ((and ns (attached-schema db ns)) nil)
        ((and name (member (string-downcase name) ctes :test #'string=)) nil)
        ((and name (%stmt-target-temp-p db name)) t)
        ((and name (let ((v (db-lookup-view db schema name)))
                     (and v (asql-view-temp v))))
         t)
        (t nil)))))

(defun %from-touches-temp-p (db from ctes)
  "T when FROM-clause AST node FROM references any session-local TEMP table or view."
  (when from
    (cond
      ((consp from) (some (lambda (f) (%from-touches-temp-p db f ctes)) from))
      ((asql.sql::table-ref-p from) (%table-ref-temp-p db from ctes))
      ((asql.sql::subquery-ref-p from)
       (%query-touches-temp-p db (asql.sql::subquery-ref-query from) ctes))
      ((asql.sql::join-ref-p from)
       (or (%from-touches-temp-p db (asql.sql::join-ref-left from) ctes)
           (%from-touches-temp-p db (asql.sql::join-ref-right from) ctes)
           (%expr-touches-temp-p db (asql.sql::join-ref-on from) ctes)))
      (t nil))))

(defun %expr-touches-temp-p (db expr ctes)
  "T when expression AST node EXPR contains a subquery referencing a TEMP table or view."
  (when expr
    (let ((found nil))
      (labels ((scan (e)
                 (when (and e (not found))
                   (cond
                     ((asql.sql::subquery-expr-p e)
                      (when (%query-touches-temp-p db (asql.sql::subquery-expr-query e) ctes)
                        (setq found t)))
                     ((asql.sql::exists-expr-p e)
                      (when (%query-touches-temp-p db (asql.sql::exists-expr-query e) ctes)
                        (setq found t)))
                     ((asql.sql::in-expr-p e)
                      (scan (asql.sql::in-expr-arg e))
                      (dolist (it (asql.sql::in-expr-items e)) (scan it))
                      (when (and (asql.sql::in-expr-query e)
                                 (%query-touches-temp-p db (asql.sql::in-expr-query e) ctes))
                        (setq found t)))
                     ((asql.sql::quantified-expr-p e)
                      (scan (asql.sql::quantified-expr-left e))
                      (when (and (asql.sql::quantified-expr-query e)
                                 (%query-touches-temp-p db (asql.sql::quantified-expr-query e) ctes))
                        (setq found t)))
                     (t (dolist (c (asql.sql::expr-subexprs e)) (scan c)))))))
        (scan expr))
      found)))

(defun %ctes-touch-temp-p (db ctes &optional outer-ctes)
  "Walk CTES in declaration order; return (values HIT-P ALL-CTE-NAMES).
Each CTE query is checked with earlier CTE names (plus itself when recursive)
so a CTE shadowing a temp table name is not misclassified, while a CTE whose
own definition reads a temp table IS caught."
  (let ((seen outer-ctes)
        (hit nil))
    (dolist (c ctes (values hit seen))
      (let* ((nm (string-downcase (asql.sql::cte-def-name c)))
             (qscope (if (asql.sql::cte-def-recursive c)
                         (cons nm seen)
                         seen)))
        (when (and (not hit)
                   (%query-touches-temp-p db (asql.sql::cte-def-query c) qscope))
          (setq hit t))
        (push nm seen)))))

(defun %query-touches-temp-p (db query ctes)
  "T when SELECT / SETOP / WITH query AST node QUERY references a TEMP table or view."
  (when query
    (cond
      ((stmt-select-p query)
       (or (%from-touches-temp-p db (stmt-select-from query) ctes)
           (some (lambda (si) (%expr-touches-temp-p db (select-item-expr si) ctes))
                 (stmt-select-columns query))
           (%expr-touches-temp-p db (stmt-select-where query) ctes)
           (some (lambda (e) (%expr-touches-temp-p db e ctes))
                 (stmt-select-group-by query))
           (%expr-touches-temp-p db (stmt-select-having query) ctes)
           (some (lambda (oi) (%expr-touches-temp-p db (order-item-expr oi) ctes))
                 (stmt-select-order-by query))))
      ((stmt-setop-p query)
       (or (%query-touches-temp-p db (stmt-setop-left query) ctes)
           (%query-touches-temp-p db (stmt-setop-right query) ctes)))
      ((stmt-with-p query)
       (multiple-value-bind (cte-hit inner) (%ctes-touch-temp-p db (stmt-with-ctes query) ctes)
         (or cte-hit
             (%query-touches-temp-p db (stmt-with-query query) inner))))
      (t nil))))

(defun %type-name-temp-p (db tn)
  "T when type name TN is pg_temp./temp.-qualified or resolves to a TEMP composite type in DB."
  (when (stringp tn)
    (or (eq (%pg-parse-type-name tn) :temp)
        (let ((ty (find-composite-type db tn)))
          (and ty (asql-type-temp ty) t)))))

(defun %domain-name-temp-p (db tn)
  "T when domain name TN is pg_temp./temp.-qualified or resolves to a TEMP domain in DB."
  (when (stringp tn)
    (or (eq (%pg-parse-type-name tn) :temp)
        (let ((dom (find-domain db tn)))
          (and dom (asql-domain-temp dom) t)))))

(defvar *tx-drop-type-perm-names* (%make-weak-db-table)
  "Weak map ASQL-DB -> (stmt . perm-names) captured pre-drop for mixed DROP TYPE replay.")

(defvar *tx-drop-domain-perm-names* (%make-weak-db-table)
  "Weak map ASQL-DB -> (stmt . perm-names) captured pre-drop for mixed DROP DOMAIN replay.")

(defun %tx-rewrite-drop-type-perm (db stmt)
  "For STMT-DROP-TYPE in an isolated tx, return NIL if all targets are temp,
the original STMT if all targets are permanent, or a rewritten STMT-DROP-TYPE
containing only permanent target names when mixed."
  (multiple-value-bind (saved saved-found)
      (with-type-catalog-lock
        (let ((entry (gethash db *tx-drop-type-perm-names*)))
          (remhash db *tx-drop-type-perm-names*)
          (if (and entry (eq (car entry) stmt))
              (values (cdr entry) t)
              (values nil nil))))
    (let* ((names (and (fboundp 'asql.sql::stmt-drop-type-names)
                       (funcall 'asql.sql::stmt-drop-type-names stmt)))
           (perm-names (if saved-found
                           saved
                           (remove-if (lambda (tn) (%type-name-temp-p db tn)) names))))
      (cond
        ((null perm-names) nil)
        ((= (length perm-names) (length names)) stmt)
        (t (asql.sql::make-stmt-drop-type
            :names perm-names
            :if-exists (and (fboundp 'asql.sql::stmt-drop-type-if-exists)
                            (funcall 'asql.sql::stmt-drop-type-if-exists stmt))
            :cascade (and (fboundp 'asql.sql::stmt-drop-type-cascade)
                          (funcall 'asql.sql::stmt-drop-type-cascade stmt))))))))

(defun %tx-rewrite-drop-domain-perm (db stmt)
  "For STMT-DROP-DOMAIN in an isolated tx, return NIL if all targets are temp,
the original STMT if all targets are permanent, or a rewritten STMT-DROP-DOMAIN
containing only permanent target names when mixed."
  (multiple-value-bind (saved saved-found)
      (with-type-catalog-lock
        (let ((entry (gethash db *tx-drop-domain-perm-names*)))
          (remhash db *tx-drop-domain-perm-names*)
          (if (and entry (eq (car entry) stmt))
              (values (cdr entry) t)
              (values nil nil))))
    (let* ((names (and (fboundp 'asql.sql::stmt-drop-domain-names)
                       (funcall 'asql.sql::stmt-drop-domain-names stmt)))
           (perm-names (if saved-found
                           saved
                           (remove-if (lambda (dn) (%domain-name-temp-p db dn)) names))))
      (cond
        ((null perm-names) nil)
        ((= (length perm-names) (length names)) stmt)
        (t (funcall 'asql.sql::make-stmt-drop-domain
                    :names perm-names
                    :if-exists (and (fboundp 'asql.sql::stmt-drop-domain-if-exists)
                                    (funcall 'asql.sql::stmt-drop-domain-if-exists stmt))
                    :cascade (and (fboundp 'asql.sql::stmt-drop-domain-cascade)
                                  (funcall 'asql.sql::stmt-drop-domain-cascade stmt))))))))

(defun %tx-rewrite-truncate-perm (db stmt)
  "For STMT-TRUNCATE in an isolated tx, return NIL if all targets are temp,
the original STMT if all targets are permanent, or a rewritten STMT-TRUNCATE
containing only resolved permanent target names when mixed."
  (let ((tbls (asql.sql::stmt-truncate-tables stmt))
        (has-temp nil)
        (perm-keys nil))
    (dolist (raw tbls)
      (if (%stmt-target-temp-p db raw)
          (setq has-temp t)
          (push (db-catalog-key db raw) perm-keys)))
    (cond
      ((null perm-keys) nil)
      ((not has-temp) stmt)
      (t (asql.sql::make-stmt-truncate
          :tables (nreverse perm-keys)
          :restart-identity (asql.sql::stmt-truncate-restart-identity stmt)
          :cascade (asql.sql::stmt-truncate-cascade stmt))))))

(defun tx-log-record (db stmt params)
  (when (and (db-isolated-p db) (asql-db-tx-active db)
             (tx-replayable-p stmt)
             (not (stmt-touches-temp-p db stmt)))
    (let ((rec-stmt (cond
                      ((asql.sql::stmt-truncate-p stmt)
                       (%tx-rewrite-truncate-perm db stmt))
                      ((%stmt-drop-type-p stmt)
                       (%tx-rewrite-drop-type-perm db stmt))
                      ((%stmt-drop-domain-p stmt)
                       (%tx-rewrite-drop-domain-perm db stmt))
                      (t stmt))))
      (when rec-stmt
        (let ((serials (and (consp *tx-serial-allocs*)
                            (cdr *tx-serial-allocs*)
                            (nreverse (cdr *tx-serial-allocs*)))))
          (push (list rec-stmt params serials) (asql-db-txlog db))))))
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

(defun %type-tx-begin (db)
  (db-ensure-type-tx-state db))

(defun %type-tx-commit (db)
  (with-type-catalog-lock
    (remhash db *db-type-tx-state*)
    (remhash db *tx-drop-type-perm-names*)
    (remhash db *tx-drop-domain-perm-names*)))

(defun %type-tx-rollback (db)
  (with-type-catalog-lock
    (multiple-value-bind (state present-p) (gethash db *db-type-tx-state*)
      (when present-p
        (%type-catalog-restore-locked db (car state))
        (remhash db *db-type-tx-state*)))
    (remhash db *tx-drop-type-perm-names*)
    (remhash db *tx-drop-domain-perm-names*)))

(defun %type-tx-savepoint (db name)
  (let* ((key (string-downcase name))
         (state (db-ensure-type-tx-state db))
         (snap (%type-catalog-snapshot db)))
    (with-type-catalog-lock
      (push (cons key snap) (cdr state)))))

(defun %type-tx-release (db name)
  (let ((key (string-downcase name)))
    (with-type-catalog-lock
      (let ((state (gethash db *db-type-tx-state*)))
        (when state
          (let ((tail (member key (cdr state) :key #'car :test #'string=)))
            (when tail
              (setf (cdr state) (cdr tail)))))))))

(defun %type-tx-rollback-to (db name)
  (let* ((key (string-downcase name))
         (snap (with-type-catalog-lock
                 (let ((state (gethash db *db-type-tx-state*)))
                   (when state
                     (let ((tail (member key (cdr state) :key #'car :test #'string=)))
                       (when tail
                         (setf (cdr state) tail)
                         (cons t (cdar tail)))))))))
    (when snap
      (%type-catalog-restore db (cdr snap)))))

(defun exec-statement-1 (db stmt params)
  (when (and (fboundp '%insert-overriding-stmt-p) (funcall '%insert-overriding-stmt-p stmt))
    (multiple-value-bind (inner overriding) (funcall '%unwrap-insert-overriding stmt)
      (let ((*current-insert-overriding* (when overriding (cons inner overriding))))
        (return-from exec-statement-1 (exec-statement-1 db inner params)))))
  (let* ((*current-exec-db* db)
         (att (asql-db-attached db))
         (has-att (and att (> (hash-table-count att) 0)))
         (pv (cond ((null params) nil)
                   ((vectorp params) params)
                   (t (coerce params 'vector)))))
    ;; Zero-closure, zero-unwind-protect fast path for read-only SELECT
    ;; when no ATTACHed databases are active.
    (when (and (not has-att) (stmt-select-p stmt))
      (multiple-value-bind (cols rows) (exec-select stmt db pv nil)
        (let* ((ncols (length cols))
               (norm-mask (%pg-top-level-float-agg-mask stmt ncols db))
               (rlist nil)
               (nrows 0))
          (when norm-mask
            (dolist (r rows)
              (dotimes (i ncols)
                (when (aref norm-mask i)
                  (let ((v (aref r i)))
                    (when (floatp v)
                      (setf (aref r i) (pg-maybe-int v))))))))
          (dolist (r rows)
            (incf nrows)
            (push (vec-to-list r) rlist))
          (return-from exec-statement-1
            (make-exec-result :columns (vec-to-list cols)
                              :rows (nreverse rlist)
                              :command-p nil
                              :tag (%select-tag nrows))))))
    ;; Zero-closure fast path for INSERT when no ATTACH, no CTEs, no FTS/R-Tree, and no NND UNIQUE.
    (when (and (not has-att)
               (stmt-insert-p stmt)
               (null (asql.sql::stmt-insert-ctes stmt))
               (not (%db-has-fts-tables-p db))
               (not (with-type-catalog-lock
                      (let ((ht (gethash db *db-unique-nnd*)))
                        (and ht (> (hash-table-count ht) 0))))))
      (handler-case
          (let ((res (exec-insert db stmt pv)))
            (if (eq res *insert-0-1-result*)
                (setf (asql-db-last-changes db) 1
                      (asql-db-total-changes db) (+ (or (asql-db-total-changes db) 0) 1))
                (%record-dml-counters db stmt res))
            (return-from exec-statement-1 res))
        (error (e)
          (when (= *trigger-depth* 0)
            (setf (asql-db-last-changes db) 0))
          (error e))))
    ;; Zero-closure, zero-unwind-protect fast path for other read-only queries
    ;; when no ATTACHed databases are active.
    (when (and (not has-att)
               (or (stmt-setop-p stmt) (stmt-with-p stmt)
                   (stmt-values-p stmt)))
      (multiple-value-bind (cols rows) (exec-select stmt db pv nil)
        (let* ((ncols (length cols))
               (norm-mask (%pg-top-level-float-agg-mask stmt ncols db))
               (rlist nil)
               (nrows 0))
          (when norm-mask
            (dolist (r rows)
              (dotimes (i ncols)
                (when (aref norm-mask i)
                  (let ((v (aref r i)))
                    (when (floatp v)
                      (setf (aref r i) (pg-maybe-int v))))))))
          (dolist (r rows)
            (incf nrows)
            (push (vec-to-list r) rlist))
          (return-from exec-statement-1
            (make-exec-result :columns (vec-to-list cols)
                              :rows (nreverse rlist)
                              :command-p nil
                              :tag (%select-tag nrows))))))
    (let ((was-tx-active (asql-db-tx-active db)))
      (when (and has-att
                 (not was-tx-active)
                 (not (asql.sql::stmt-attach-p stmt))
                 (not (asql.sql::stmt-detach-p stmt))
                 (fboundp 'attach-refresh-attached-dbs))
        (funcall 'attach-refresh-attached-dbs db)
        (%invalidate-index-flags-cache))
      (unwind-protect
           (let ((res
                   (cond
                     ((or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
                          (stmt-values-p stmt))
                      (multiple-value-bind (cols rows) (exec-select stmt db pv nil)
                        (let* ((ncols (length cols))
                               (norm-mask (%pg-top-level-float-agg-mask stmt ncols db))
                               (rlist nil)
                               (nrows 0))
                          (when norm-mask
                            (dolist (r rows)
                              (dotimes (i ncols)
                                (when (aref norm-mask i)
                                  (let ((v (aref r i)))
                                    (when (floatp v)
                                      (setf (aref r i) (pg-maybe-int v))))))))
                          (dolist (r rows)
                            (incf nrows)
                            (push (vec-to-list r) rlist))
                          (make-exec-result :columns (vec-to-list cols)
                                            :rows (nreverse rlist)
                                            :command-p nil
                                            :tag (%select-tag nrows)))))
                     ((stmt-insert-p stmt)
                      (%exec-dml-with-counters
                       db stmt
                       (lambda ()
                         (%call-with-ctes
                          (asql.sql::stmt-insert-ctes stmt) db pv
                          (lambda ()
                            (exec-with-rtree-check
                             db (stmt-insert-table stmt)
                             (lambda ()
                               (%exec-with-unique-nnd-check
                                db (stmt-insert-table stmt)
                                (lambda (&optional (eff-stmt stmt))
                                  (exec-insert db eff-stmt pv))
                                stmt pv))))))))
                     ((stmt-update-p stmt)
                      (%exec-dml-with-counters
                       db stmt
                       (lambda ()
                         (%call-with-ctes
                          (asql.sql::stmt-update-ctes stmt) db pv
                          (lambda ()
                            (exec-with-rtree-check
                             db (stmt-update-table stmt)
                             (lambda ()
                               (%exec-with-unique-nnd-check
                                db (stmt-update-table stmt)
                                (lambda () (exec-update db stmt pv))))))))))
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
                     ((stmt-create-schema-p stmt) (exec-create-schema db stmt))
                     ((stmt-drop-schema-p stmt) (exec-drop-schema db stmt))
                     ((%stmt-create-type-p stmt)
                      (unless (postgres-dialect-p)
                        (error 'sql-unsupported-error
                               :message "CREATE TYPE is only supported in PostgreSQL dialect"))
                      (let ((kind (and (fboundp 'asql.sql::stmt-create-type-kind)
                                       (funcall 'asql.sql::stmt-create-type-kind stmt))))
                        (unless (or (null kind) (eq kind :composite))
                          (error 'sql-unsupported-error
                                 :message (format nil "CREATE TYPE kind ~S is not supported" kind)))
                        (exec-create-type-composite
                         db
                         (funcall 'asql.sql::stmt-create-type-name stmt)
                         (funcall 'asql.sql::stmt-create-type-fields stmt)
                         :temp (and (fboundp 'asql.sql::stmt-create-type-temp)
                                    (funcall 'asql.sql::stmt-create-type-temp stmt))
                         :if-not-exists (and (fboundp 'asql.sql::stmt-create-type-if-not-exists)
                                             (funcall 'asql.sql::stmt-create-type-if-not-exists stmt)))))
                     ((%stmt-drop-type-p stmt)
                      (%exec-drop-types-with-enums db stmt))
                     ((%stmt-create-domain-p stmt)
                      (unless (postgres-dialect-p)
                        (error 'sql-unsupported-error
                               :message "CREATE DOMAIN is only supported in PostgreSQL dialect"))
                      (exec-create-domain
                       db
                       (funcall 'asql.sql::stmt-create-domain-name stmt)
                       (funcall 'asql.sql::stmt-create-domain-base-type stmt)
                       :temp (and (fboundp 'asql.sql::stmt-create-domain-temp)
                                  (funcall 'asql.sql::stmt-create-domain-temp stmt))
                       :not-null (and (fboundp 'asql.sql::stmt-create-domain-not-null)
                                      (funcall 'asql.sql::stmt-create-domain-not-null stmt))
                       :default (and (fboundp 'asql.sql::stmt-create-domain-default)
                                     (funcall 'asql.sql::stmt-create-domain-default stmt))
                       :default-text (and (fboundp 'asql.sql::stmt-create-domain-default-text)
                                          (funcall 'asql.sql::stmt-create-domain-default-text stmt))
                       :checks (and (fboundp 'asql.sql::stmt-create-domain-checks)
                                    (funcall 'asql.sql::stmt-create-domain-checks stmt))))
                     ((%stmt-drop-domain-p stmt)
                      (unless (postgres-dialect-p)
                        (error 'sql-unsupported-error
                               :message "DROP DOMAIN is only supported in PostgreSQL dialect"))
                      (let* ((names (funcall 'asql.sql::stmt-drop-domain-names stmt))
                             (isolated-tx-p (and (db-isolated-p db) (asql-db-tx-active db)))
                             (perm-names (when isolated-tx-p
                                           (with-type-catalog-lock
                                             (remhash db *tx-drop-domain-perm-names*))
                                           (remove-if (lambda (dn) (%domain-name-temp-p db dn)) names)))
                             (res (exec-drop-domains-multi
                                   db
                                   names
                                   :if-exists (and (fboundp 'asql.sql::stmt-drop-domain-if-exists)
                                                   (funcall 'asql.sql::stmt-drop-domain-if-exists stmt))
                                   :cascade (and (fboundp 'asql.sql::stmt-drop-domain-cascade)
                                                 (funcall 'asql.sql::stmt-drop-domain-cascade stmt)))))
                        (when (and isolated-tx-p (< (length perm-names) (length names)))
                          (with-type-catalog-lock
                            (setf (gethash db *tx-drop-domain-perm-names*)
                                  (cons stmt perm-names))))
                        res))
                     ((%stmt-create-sequence-p stmt) (exec-create-sequence db stmt))
                     ((stmt-create-trigger-p stmt) (exec-create-trigger db stmt))
                     ((stmt-drop-trigger-p stmt) (exec-drop-trigger db stmt))
                     ((%alter-multi-stmt-p stmt)
                      (exec-alter-table-actions db (cdr stmt) pv))
                     ((%alter-drop-constraint-stmt-p stmt)
                      (destructuring-bind (tname cname &optional if-exists cascade) (cdr stmt)
                        (unwind-protect
                             (exec-alter-drop-constraint db tname cname
                                                         :if-exists if-exists
                                                         :cascade cascade)
                          (%invalidate-index-flags-cache))))
                     ((%alter-col-set-not-null-stmt-p stmt)
                      (destructuring-bind (tname col) (cdr stmt)
                        (unwind-protect
                             (exec-alter-column-set-not-null db tname col)
                          (%invalidate-index-flags-cache))))
                     ((%alter-col-drop-not-null-stmt-p stmt)
                      (destructuring-bind (tname col) (cdr stmt)
                        (unwind-protect
                             (exec-alter-column-drop-not-null db tname col)
                          (%invalidate-index-flags-cache))))
                     ((%alter-constraint-stmt-p stmt)
                      (destructuring-bind (tname cname deferrable-p init-deferred-p) (cdr stmt)
                        (unwind-protect
                             (exec-alter-constraint db tname cname deferrable-p init-deferred-p)
                          (%invalidate-index-flags-cache))))
                     ((%alter-col-set-default-stmt-p stmt)
                      (destructuring-bind (tname col expr expr-text) (cdr stmt)
                        (unwind-protect
                             (exec-alter-column-set-default db tname col expr expr-text)
                          (%invalidate-index-flags-cache))))
                     ((%alter-col-drop-default-stmt-p stmt)
                      (destructuring-bind (tname col) (cdr stmt)
                        (unwind-protect
                             (exec-alter-column-drop-default db tname col)
                          (%invalidate-index-flags-cache))))
                     ((%alter-col-type-stmt-p stmt)
                      (destructuring-bind (tname col new-type-str using-expr) (cdr stmt)
                        (unwind-protect
                             (exec-alter-column-type db tname col new-type-str using-expr pv)
                          (%invalidate-index-flags-cache))))
                     ((%alter-col-set-storage-stmt-p stmt)
                      (destructuring-bind (tname col mode) (cdr stmt)
                        (unwind-protect
                             (exec-alter-column-set-storage db tname col mode)
                          (%invalidate-index-flags-cache))))
                     ((stmt-alter-add-p stmt)
                      (unwind-protect (exec-alter-add-column db stmt) (%invalidate-index-flags-cache)))
                     ((asql.sql::stmt-alter-add-constraint-p stmt)
                      (unwind-protect (exec-alter-add-constraint db stmt) (%invalidate-index-flags-cache)))
                     ((asql.sql::stmt-attach-partition-p stmt)
                      (let* ((parent (asql.sql::stmt-attach-partition-parent stmt))
                             (child (asql.sql::stmt-attach-partition-child stmt))
                             (bound (%ast-partition-bound->asql-bound
                                     (asql.sql::stmt-attach-partition-bound stmt)
                                     child parent)))
                        (exec-pg-attach-partition db parent child bound)))
                     ((asql.sql::stmt-detach-partition-p stmt)
                      (exec-pg-detach-partition db
                                                (asql.sql::stmt-detach-partition-parent stmt)
                                                (asql.sql::stmt-detach-partition-child stmt)))
                     ((asql.sql::stmt-create-function-p stmt)
                      (let ((lang (asql.sql::stmt-create-function-language stmt))
                            (body (asql.sql::stmt-create-function-body stmt))
                            (vol (asql.sql::stmt-create-function-volatility stmt)))
                        (exec-create-function db
                                              (asql.sql::stmt-create-function-name stmt)
                                              (%ast-func-arg-types
                                               (asql.sql::stmt-create-function-args stmt))
                                              (asql.sql::stmt-create-function-return-type stmt)
                                              :language (or lang "sql")
                                              :body (or body "")
                                              :volatility (or vol :volatile)
                                              :strict-p (asql.sql::stmt-create-function-strict-p stmt)
                                              :or-replace-p (asql.sql::stmt-create-function-or-replace-p stmt)
                                              :temp-p (asql.sql::stmt-create-function-temp-p stmt))))
                     ((asql.sql::stmt-drop-function-p stmt)
                      (if (asql.sql::stmt-drop-function-arg-types-p stmt)
                          (exec-drop-function db
                                              (asql.sql::stmt-drop-function-name stmt)
                                              :arg-types (asql.sql::stmt-drop-function-arg-types stmt)
                                              :if-exists (asql.sql::stmt-drop-function-if-exists stmt)
                                              :cascade (asql.sql::stmt-drop-function-cascade stmt))
                          (exec-drop-function db
                                              (asql.sql::stmt-drop-function-name stmt)
                                              :if-exists (asql.sql::stmt-drop-function-if-exists stmt)
                                              :cascade (asql.sql::stmt-drop-function-cascade stmt))))
                     ((stmt-alter-drop-column-p stmt)
                      (unwind-protect (exec-alter-drop-column db stmt) (%invalidate-index-flags-cache)))
                     ((stmt-pragma-p stmt) (exec-pragma db stmt))
                     ((asql.sql::stmt-explain-p stmt) (exec-explain db stmt pv))
                     ((asql.sql::stmt-vacuum-p stmt) (exec-vacuum db stmt))
                     ((asql.sql::stmt-reindex-p stmt)
                      (unwind-protect (exec-reindex db stmt) (%invalidate-index-flags-cache)))
                     ((asql.sql::stmt-analyze-p stmt)
                      (exec-analyze db (asql.sql::stmt-analyze-schema stmt)
                                    (asql.sql::stmt-analyze-name stmt)))
                     ((asql.sql::stmt-attach-p stmt)
                      (unwind-protect (exec-attach db stmt pv) (%invalidate-index-flags-cache)))
                     ((asql.sql::stmt-detach-p stmt)
                      (unwind-protect (exec-detach db stmt) (%invalidate-index-flags-cache)))
                     ((stmt-alter-rename-table-p stmt)
                      (unwind-protect
                           (let* ((old-name (stmt-alter-rename-table-table stmt))
                                  (new-name (stmt-alter-rename-table-new-name stmt))
                                  (old-tbl (find-table-for-query db old-name))
                                  (old-temp-p (and old-tbl (table-temp-p db old-tbl)))
                                  (old-tkey (and old-tbl (%table-constraint-key db old-tbl)))
                                  (res (exec-alter-rename-table db stmt)))
                             (when old-tkey
                               (let ((new-tkey (if old-temp-p
                                                   (concatenate 'string "pg_temp." new-name)
                                                   (db-catalog-key db new-name))))
                                 (%ddl-side-rename-table db old-tkey new-tkey)))
                             res)
                        (%invalidate-index-flags-cache)))
                     ((stmt-alter-rename-column-p stmt)
                      (unwind-protect
                           (let ((res (exec-alter-rename-column db stmt)))
                             (%col-storage-rename-column
                              db
                              (stmt-alter-rename-column-table stmt)
                              (stmt-alter-rename-column-old-name stmt)
                              (stmt-alter-rename-column-new-name stmt))
                             (%pg-w55-comment-rename-column
                              db
                              (stmt-alter-rename-column-table stmt)
                              (stmt-alter-rename-column-old-name stmt)
                              (stmt-alter-rename-column-new-name stmt))
                             res)
                        (%invalidate-index-flags-cache)))
                     ((stmt-drop-table-p stmt) (exec-drop-table db stmt))
                     ((asql.sql::stmt-truncate-p stmt) (exec-truncate db stmt))
                     ((stmt-create-index-p stmt) (exec-create-index db stmt))
                     ((stmt-drop-index-p stmt)
                      (unwind-protect (exec-drop-index db stmt) (%invalidate-index-flags-cache)))
                     ((stmt-begin-p stmt)
                      (prog1 (exec-begin db)
                        (%type-tx-begin db)
                        (%deferred-constraints-tx-begin db)
                        (%pg-seq-tx-begin db)
                        (%pg-role-tx-begin db)
                        (%pg-ddl-side-tx-begin db)
                        (when (fboundp 'pg-identity-on-tx-begin)
                          (funcall 'pg-identity-on-tx-begin db))))
                     ((or (stmt-commit-p stmt)
                          (and (consp stmt) (eq (car stmt) :commit-chain)))
                      (let ((chain-p (and (consp stmt) (eq (car stmt) :commit-chain)))
                            (saved-iso (when (and (consp stmt) (eq (car stmt) :commit-chain))
                                         (setting-get db "transaction_isolation")))
                            (saved-ro (when (and (consp stmt) (eq (car stmt) :commit-chain))
                                        (setting-get db "transaction_read_only")))
                            (saved-def (when (and (consp stmt) (eq (car stmt) :commit-chain))
                                         (setting-get db "transaction_deferrable"))))
                      (when (and chain-p (not was-tx-active))
                        (error 'sql-runtime-error :code "25P01"
                               :message "COMMIT AND CHAIN can only be used in transaction blocks"))
                      ;; Persist attached dirty DBs BEFORE exec-commit clears tx-active /
                      ;; tx-snapshot, so a 40001/55P03/I/O failure on aux leaves main
                      ;; rollbackable (no 2PC super-journal if main later fails).
                      (when (and has-att was-tx-active
                                 (fboundp 'attach-persist-attached-dbs))
                        (funcall 'attach-persist-attached-dbs db))
                      (let* ((shared (asql-db-shared db))
                             (*pg-seq-commit-added* (when (and shared was-tx-active)
                                                      (cons shared nil)))
                             (committed-p nil))
                        (prog1
                            (unwind-protect
                                 (prog1 (exec-commit db)
                                   (setq committed-p t)
                                   (when was-tx-active
                                     (%type-tx-commit db)
                                     (%deferred-constraints-tx-commit db)
                                     (%pg-seq-tx-commit db)
                                     (%pg-role-tx-commit db)
                                     (%pg-ddl-side-tx-commit db)
                                     (when (fboundp 'pg-cursor-on-tx-commit)
                                       (funcall 'pg-cursor-on-tx-commit db))
                                     (when (fboundp 'pg-identity-on-tx-commit)
                                       (funcall 'pg-identity-on-tx-commit db))))
                              (when (and *pg-seq-commit-added*
                                         (not committed-p)
                                         (cdr *pg-seq-commit-added*))
                                (with-type-catalog-lock
                                  (dolist (entry (cdr *pg-seq-commit-added*))
                                    (destructuring-bind (ht key seq-obj) entry
                                      (when (eq (gethash key ht) seq-obj)
                                        (remhash key ht)))))))
                          (when (and chain-p committed-p)
                            (exec-begin db)
                            (when saved-iso
                              (setting-set db "transaction_isolation" saved-iso)
                              (setf (asql-db-tx-isolation db) saved-iso))
                            (when saved-ro
                              (setting-set db "transaction_read_only" saved-ro)
                              (setf (asql-db-query-only db) (string-equal saved-ro "on")))
                            (when saved-def
                              (setting-set db "transaction_deferrable" saved-def))
                            (%type-tx-begin db)
                            (%deferred-constraints-tx-begin db)
                            (%pg-seq-tx-begin db)
                            (%pg-role-tx-begin db)
                            (%pg-ddl-side-tx-begin db)
                            (when (fboundp 'pg-identity-on-tx-begin)
                              (funcall 'pg-identity-on-tx-begin db)))))))
                     ((or (stmt-rollback-p stmt)
                          (and (consp stmt) (eq (car stmt) :rollback-chain)))
                      (let ((chain-p (and (consp stmt) (eq (car stmt) :rollback-chain)))
                            (saved-iso (when (and (consp stmt) (eq (car stmt) :rollback-chain))
                                         (setting-get db "transaction_isolation")))
                            (saved-ro (when (and (consp stmt) (eq (car stmt) :rollback-chain))
                                        (setting-get db "transaction_read_only")))
                            (saved-def (when (and (consp stmt) (eq (car stmt) :rollback-chain))
                                         (setting-get db "transaction_deferrable"))))
                      (when (and chain-p (not was-tx-active))
                        (error 'sql-runtime-error :code "25P01"
                               :message "ROLLBACK AND CHAIN can only be used in transaction blocks"))
                      (prog1
                          (unwind-protect
                               (prog1 (exec-rollback db)
                                 (when was-tx-active
                                   (%type-tx-rollback db)
                                   (%deferred-constraints-tx-rollback db)
                                   (%pg-seq-tx-rollback db)
                                   (%pg-role-tx-rollback db)
                                   (%pg-ddl-side-tx-rollback db)
                                   (when (fboundp 'pg-cursor-on-tx-rollback)
                                     (funcall 'pg-cursor-on-tx-rollback db))
                                   (when (fboundp 'pg-identity-on-tx-rollback)
                                     (funcall 'pg-identity-on-tx-rollback db))))
                            (%invalidate-index-flags-cache))
                        (when chain-p
                          (exec-begin db)
                          (when saved-iso
                            (setting-set db "transaction_isolation" saved-iso)
                            (setf (asql-db-tx-isolation db) saved-iso))
                          (when saved-ro
                            (setting-set db "transaction_read_only" saved-ro)
                            (setf (asql-db-query-only db) (string-equal saved-ro "on")))
                          (when saved-def
                            (setting-set db "transaction_deferrable" saved-def))
                          (%type-tx-begin db)
                          (%deferred-constraints-tx-begin db)
                          (%pg-seq-tx-begin db)
                          (%pg-role-tx-begin db)
                          (%pg-ddl-side-tx-begin db)
                          (when (fboundp 'pg-identity-on-tx-begin)
                            (funcall 'pg-identity-on-tx-begin db))))))
                     ((stmt-rollback-to-p stmt)
                      (unwind-protect
                           (prog1 (exec-rollback-to db (stmt-rollback-to-name stmt))
                             (%type-tx-rollback-to db (stmt-rollback-to-name stmt))
                             (%deferred-constraints-tx-rollback-to db (stmt-rollback-to-name stmt))
                             (%pg-seq-tx-rollback-to db (stmt-rollback-to-name stmt))
                             (%pg-role-tx-rollback-to db (stmt-rollback-to-name stmt))
                             (%pg-ddl-side-tx-rollback-to db (stmt-rollback-to-name stmt))
                             (when (fboundp 'pg-cursor-on-savepoint-rollback)
                               (funcall 'pg-cursor-on-savepoint-rollback db (stmt-rollback-to-name stmt)))
                             (when (fboundp 'pg-identity-on-savepoint-rollback)
                               (funcall 'pg-identity-on-savepoint-rollback db (stmt-rollback-to-name stmt))))
                        (%invalidate-index-flags-cache)))
                     ((stmt-savepoint-p stmt)
                      (prog1 (exec-savepoint db (stmt-savepoint-name stmt))
                        (%type-tx-savepoint db (stmt-savepoint-name stmt))
                        (%deferred-constraints-tx-savepoint db (stmt-savepoint-name stmt))
                        (%pg-seq-tx-savepoint db (stmt-savepoint-name stmt))
                        (%pg-role-tx-savepoint db (stmt-savepoint-name stmt))
                        (%pg-ddl-side-tx-savepoint db (stmt-savepoint-name stmt))
                        (when (fboundp 'pg-cursor-on-savepoint)
                          (funcall 'pg-cursor-on-savepoint db (stmt-savepoint-name stmt)))
                        (when (fboundp 'pg-identity-on-savepoint)
                          (funcall 'pg-identity-on-savepoint db (stmt-savepoint-name stmt)))))
                     ((stmt-release-p stmt)
                      (prog1 (exec-release db (stmt-release-name stmt))
                        (%type-tx-release db (stmt-release-name stmt))
                        (%deferred-constraints-tx-release db (stmt-release-name stmt))
                        (%pg-seq-tx-release db (stmt-release-name stmt))
                        (%pg-role-tx-release db (stmt-release-name stmt))
                        (%pg-ddl-side-tx-release db (stmt-release-name stmt))
                        (when (fboundp 'pg-cursor-on-release-savepoint)
                          (funcall 'pg-cursor-on-release-savepoint db (stmt-release-name stmt)))
                        (when (fboundp 'pg-identity-on-release-savepoint)
                          (funcall 'pg-identity-on-release-savepoint db (stmt-release-name stmt)))))
                     ((asql.sql::stmt-set-p stmt) (exec-set db stmt))
                     ((and (consp stmt) (eq (car stmt) :set-transaction))
                      (exec-set-transaction db stmt))
                     ((asql.sql::stmt-set-constraints-p stmt) (exec-set-constraints db stmt))
                     ((asql.sql::stmt-create-role-p stmt) (exec-create-role db stmt))
                     ((asql.sql::stmt-drop-role-p stmt) (exec-drop-role db stmt))
                     ((asql.sql::stmt-set-role-p stmt) (exec-set-role db stmt))
                     ((asql.sql::stmt-grant-p stmt) (exec-grant db stmt))
                     ((asql.sql::stmt-revoke-p stmt) (exec-revoke db stmt))
                     ((asql.sql::stmt-create-aggregate-p stmt) (exec-create-aggregate db stmt))
                     ((asql.sql::stmt-create-rule-p stmt) (exec-create-rule db stmt))
                     ((asql.sql::stmt-drop-rule-p stmt) (exec-drop-rule db stmt))
                     ((asql.sql::stmt-create-cast-p stmt) (exec-create-cast db stmt))
                     ((asql.sql:stmt-create-enum-p stmt) (exec-create-enum db stmt))
                     ((asql.sql:stmt-create-operator-p stmt) (exec-create-operator db stmt))
                     ((asql.sql:stmt-alter-index-p stmt)
                      (unwind-protect (exec-alter-index db stmt) (%invalidate-index-flags-cache)))
                     ((asql.sql:stmt-declare-cursor-p stmt) (exec-declare-cursor db stmt params))
                     ((and (consp stmt) (eq (car stmt) :fetch))
                      (funcall 'exec-fetch db stmt params))
                     ((and (consp stmt) (eq (car stmt) :move))
                      (funcall 'exec-move db stmt params))
                     ((and (consp stmt) (eq (car stmt) :close))
                      (funcall 'exec-close db stmt))
                     ((asql.sql:stmt-merge-p stmt) (exec-merge db stmt))
                     ((%create-policy-stmt-p stmt) (exec-create-policy db stmt))
                     ((%drop-policy-stmt-p stmt) (exec-drop-policy db stmt))
                     ((%comment-on-stmt-p stmt) (exec-comment-on db stmt))
                     ((%drop-cast-stmt-p stmt) (exec-drop-cast db stmt))
                     ((and (consp stmt) (eq (car stmt) :create-index-on-only))
                      (exec-statement-1 db (second stmt) params))
                     ((and (consp stmt) (eq (car stmt) :for-lock))
                      (let ((inner (second stmt))
                            (locks (third stmt)))
                        (when (and (stmt-select-p inner) locks)
                          (dolist (lc locks)
                            (dolist (tn (second lc))
                              (when (some (lambda (fr)
                                            (and (asql.sql::join-ref-p fr)
                                                 (let ((al (asql.sql::join-ref-using-alias fr)))
                                                   (and al (string-equal al tn)))))
                                          (asql.sql::stmt-select-from inner))
                                (error 'sql-unsupported-error
                                       :message "FOR UPDATE cannot be applied to a join")))))
                        (exec-statement-1 db inner params)))
                     ((and (consp stmt) (eq (car stmt) :order-by-using))
                      (error 'sql-unsupported-error
                             :message "ORDER BY ... USING operator is not supported"))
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

(defun %catalog-sorted-entries (ht)
  "Return ((KEY . VALUE) ...) from hash table HT sorted by KEY."
  (let ((out nil))
    (when ht
      (maphash (lambda (k v) (push (cons k v) out)) ht))
    (sort out #'string< :key #'car)))

(defun %catalog-col-sql (ci &optional suppress-pk-p)
  "Reconstruct one column definition fragment for sqlite_schema.sql."
  (with-output-to-string (s)
    (write-string (%sql-quote-ident (colinfo-name ci)) s)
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
      (write-string " GENERATED ALWAYS AS (" s)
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
                    (mapcar (lambda (idx) (%sql-quote-ident (colinfo-name (aref cols idx)))) pk-idxs))
            parts))
    (dolist (uc (asql-table-uniques tbl))
      (push (format nil "UNIQUE(~{~A~^, ~})" (mapcar #'%sql-quote-ident uc)) parts))
    (with-output-to-string (s)
      (format s "CREATE TABLE ~A (~{~A~^, ~})" (%sql-quote-ident name) (nreverse parts))
      (when (asql-table-strict tbl)
        (write-string " STRICT" s))
      (when (asql-table-without-rowid tbl)
        (write-string " WITHOUT ROWID" s)))))

(defun %catalog-vtab-sql (name ft)
  "Reconstruct CREATE VIRTUAL TABLE SQL for sqlite_schema.sql."
  (format nil "CREATE VIRTUAL TABLE ~A USING ~A(~{~A~^, ~})"
          (%sql-quote-ident name)
          (%sql-quote-ident (fts-table-module ft))
          (mapcar #'%sql-quote-ident (vec-to-list (fts-table-columns ft)))))

(defun %catalog-index-sql (ix)
  "Reconstruct CREATE [UNIQUE ]INDEX SQL for sqlite_schema.sql."
  (let ((keys (or (asql-index-key-texts ix)
                  (mapcar #'%sql-quote-ident (asql-index-columns ix))))
        (pred (asql-index-predicate-text ix)))
    (with-output-to-string (s)
      (format s "CREATE ~AINDEX ~A ON ~A(~{~A~^, ~})"
              (if (asql-index-unique ix) "UNIQUE " "")
              (%sql-quote-ident (asql-index-name ix))
              (%sql-quote-ident (base-table-name (asql-index-table ix)))
              keys)
      (when pred
        (write-string " WHERE " s)
        (write-string pred s)))))

(defun %catalog-view-sql (v)
  "Reconstruct CREATE VIEW SQL for sqlite_schema.sql."
  (let ((cols (asql-view-columns v)))
    (if cols
        (format nil "CREATE VIEW ~A(~{~A~^, ~}) AS ~A"
                (%sql-quote-ident (asql-view-name v))
                (mapcar #'%sql-quote-ident cols)
                (asql-view-query-text v))
        (format nil "CREATE VIEW ~A AS ~A"
                (%sql-quote-ident (asql-view-name v))
                (asql-view-query-text v)))))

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

(defun %pg-unwrap-col-alias-subquery (q)
  "If Q is the parser sentinel wrapping a derived-table column alias list,
return (values INNER-QUERY COL-ALIASES T); otherwise (values Q NIL NIL)."
  (if (and (postgres-dialect-p)
           (stmt-with-p q)
           (= (length (stmt-with-ctes q)) 1)
           (eq (asql.sql::cte-def-query (first (stmt-with-ctes q)))
               asql.sql::*pg-col-alias-sentinel-query*))
      (values (stmt-with-query q)
              (cte-def-columns (first (stmt-with-ctes q)))
              t)
      (values q nil nil)))

(defun %pg-apply-subquery-col-aliases (cols col-aliases alias)
  "Validate COL-ALIASES against COLS length (42P10) and return renamed copy."
  (let ((ncols (length cols))
        (ncal (length col-aliases)))
    (when (> ncal ncols)
      (error 'sql-runtime-error :code "42P10"
             :message (format nil "table ~S has ~D columns available but ~D columns specified"
                              alias ncols ncal)))
    (let ((out (vec-copy cols))
          (i 0))
      (dolist (ca col-aliases out)
        (setf (aref out i) ca)
        (incf i)))))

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
                      ((information-schema-ref-p schema name)
                       (multiple-value-bind (cols rows) (information-schema-table db name)
                         (if cols
                             (make-rsource :groups (list (cons alias (list-to-vec cols)))
                                           :rows (copy-list rows))
                             (error 'sql-runtime-error :code "42P01"
                                    :message (format nil "no such table: information_schema.~A" name)))))
                      (t (error 'sql-runtime-error :code "42P01"
                                :message (format nil "no such table: ~A"
                                                 (if (or (null schema) (string= schema "public"))
                                                     name
                                                     (concatenate 'string schema "." name)))))))))))))
    ((subquery-ref-p ref)
     (multiple-value-bind (subq col-aliases wrapped-p)
         (%pg-unwrap-col-alias-subquery (subquery-ref-query ref))
       (let ((inner (make-ectx :frame (make-rowframe :groups nil) :outers outers
                               :db db :params params)))
         (multiple-value-bind (cols rws)
             (exec-select subq db params inner)
           (let ((out-cols (if wrapped-p
                               (%pg-apply-subquery-col-aliases cols col-aliases (subquery-ref-alias ref))
                               (vec-copy cols))))
             (make-rsource :groups (list (cons (subquery-ref-alias ref) out-cols))
                           :rows rws))))))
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
          (setq rows (if (and keys
                              (not (nocase-join-p on using db))
                              (not (%mixed-affinity-join-p on using lgroups rgroups db)))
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

(defun %prepare-gs-lateral-subquery-p (q)
  "True only when Q matches the exact parser-synthesized generate_series()
WITH-CTE shape (__asql_gs_p calling __asql_gs_step, recursive __asql_gs_r
UNION ALL using __asql_gs_in_range/__asql_gs_can_step, selecting from
__asql_gs_r). Avoids granting implicit LATERAL scope to user CTEs that happen
to be named __asql_gs_p. (Follow-up: have parser.lisp emit :LATERAL T directly
in Wave 40 so this recognizer can be removed.)"
  (when (asql.sql::stmt-with-p q)
    (let ((ctes (asql.sql::stmt-with-ctes q))
          (main (asql.sql::stmt-with-query q)))
      (when (and (= (length ctes) 2)
                 (asql.sql::stmt-select-p main))
        (let ((c1 (first ctes))
              (c2 (second ctes)))
          (let ((q1 (asql.sql::cte-def-query c1))
                (q2 (asql.sql::cte-def-query c2))
                (mfrom (asql.sql::stmt-select-from main)))
            (and (not (asql.sql::cte-def-recursive c1))
                 (asql.sql::cte-def-recursive c2)
                 (string= (asql.sql::cte-def-name c1) "__asql_gs_p")
                 (string= (asql.sql::cte-def-name c2) "__asql_gs_r")
                 (equal (asql.sql::cte-def-columns c1) '("s" "e" "st"))
                 (equal (asql.sql::cte-def-columns c2) '("v" "e" "st"))
                 (asql.sql::stmt-select-p q1)
                 (null (asql.sql::stmt-select-from q1))
                 (let ((items (asql.sql::stmt-select-columns q1)))
                   (and (= (length items) 3)
                        (let ((e3 (asql.sql::select-item-expr (third items))))
                          (and (asql.sql::func-expr-p e3)
                               (string= (asql.sql::func-expr-name e3) "__asql_gs_step")))))
                 (asql.sql::stmt-setop-p q2)
                 (eq (asql.sql::stmt-setop-op q2) :union-all)
                 (let ((anchor (asql.sql::stmt-setop-left q2))
                       (step-arm (asql.sql::stmt-setop-right q2)))
                   (and (asql.sql::stmt-select-p anchor)
                        (asql.sql::stmt-select-p step-arm)
                        (let ((afrom (asql.sql::stmt-select-from anchor))
                              (awhere (asql.sql::stmt-select-where anchor))
                              (sfrom (asql.sql::stmt-select-from step-arm))
                              (swhere (asql.sql::stmt-select-where step-arm)))
                          (and (asql.sql::table-ref-p afrom)
                               (string= (asql.sql::table-ref-name afrom) "__asql_gs_p")
                               (asql.sql::binary-expr-p awhere)
                               (eq (asql.sql::binary-expr-op awhere) :eq)
                               (asql.sql::func-expr-p (asql.sql::binary-expr-left awhere))
                               (string= (asql.sql::func-expr-name (asql.sql::binary-expr-left awhere))
                                        "__asql_gs_in_range")
                               (asql.sql::lit-expr-p (asql.sql::binary-expr-right awhere))
                               (eql (asql.sql::lit-expr-value (asql.sql::binary-expr-right awhere)) 1)
                               (asql.sql::table-ref-p sfrom)
                               (string= (asql.sql::table-ref-name sfrom) "__asql_gs_r")
                               (asql.sql::binary-expr-p swhere)
                               (eq (asql.sql::binary-expr-op swhere) :eq)
                               (asql.sql::func-expr-p (asql.sql::binary-expr-left swhere))
                               (string= (asql.sql::func-expr-name (asql.sql::binary-expr-left swhere))
                                        "__asql_gs_can_step")
                               (asql.sql::lit-expr-p (asql.sql::binary-expr-right swhere))
                               (eql (asql.sql::lit-expr-value (asql.sql::binary-expr-right swhere)) 1)))))
                 (asql.sql::table-ref-p mfrom)
                 (string= (asql.sql::table-ref-name mfrom) "__asql_gs_r")
                 t)))))))

(defun prepare-from (ref db env frames &optional lateral-frames)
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
                       ((information-schema-ref-p schema name)
                        (multiple-value-bind (cols rows) (information-schema-table db name)
                          (declare (ignore rows))
                          (if cols
                              (list (cons alias (list-to-vec cols)))
                              (error 'sql-runtime-error :code "42P01"
                                     :message (format nil "no such table: information_schema.~A" name)))))
                       (t (error 'sql-runtime-error :code "42P01"
                                 :message (format nil "no such table: ~A"
                                                  (if (or (null schema) (string= schema "public"))
                                                      name
                                                      (concatenate 'string schema "." name))))))))))))))
    ((asql.sql::subquery-ref-p ref)
     (multiple-value-bind (subq col-aliases wrapped-p)
         (%pg-unwrap-col-alias-subquery (asql.sql::subquery-ref-query ref))
       (let* ((lat-p (or (asql.sql::subquery-ref-lateral ref)
                         (%prepare-gs-lateral-subquery-p subq)))
              (sub-frames (if (and lat-p lateral-frames)
                              (append lateral-frames frames)
                              frames))
              (cols (prepare-query subq db env sub-frames))
              (cv (list-to-vec cols))
              (out-cols (if wrapped-p
                            (%pg-apply-subquery-col-aliases cv col-aliases (asql.sql::subquery-ref-alias ref))
                            cv)))
         (list (cons (asql.sql::subquery-ref-alias ref) out-cols)))))
    ((asql.sql::tvf-ref-p ref)
     (let ((arg-frames (if lateral-frames
                           (append lateral-frames frames)
                           frames)))
       (dolist (a (asql.sql::tvf-ref-args ref))
         (prepare-expr a arg-frames env db)))
     (%tvf-static-out-groups ref db))
    ((asql.sql::join-ref-p ref)
     (let* ((l (prepare-from (asql.sql::join-ref-left ref) db env frames lateral-frames))
            (rref (asql.sql::join-ref-right ref))
            (r-lateral-frames (if l (cons l lateral-frames) lateral-frames))
            (r (prepare-from rref db env frames r-lateral-frames))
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

(defvar *orig-exec-alter-rename-table* (symbol-function 'exec-alter-rename-table))

(defun %copy-fk-def-with-parent (fk new-parent)
  (let ((nf (asql.sql::copy-fk-def fk)))
    (setf (asql.sql::fk-def-parent nf) new-parent)
    nf))

(defun exec-alter-rename-table (db stmt)
  "Handle ALTER TABLE tbl RENAME TO new-name on TEMP tables (including explicit
temp./pg_temp. qualifiers) without leaking them into the permanent catalog hash;
atomically rewrites TEMP indexes, TEMP triggers, TEMP FK parent references,
TEMP views, and TEMP autoinc entries.  Delegates permanent tables to ddl.lisp."
  (multiple-value-bind (schema base-old)
      (db-schema-qualifier (stmt-alter-rename-table-table stmt))
    (let* ((schema-lc (and schema (string-downcase schema)))
           (temp-qual-p (and schema-lc
                             (or (string= schema-lc "temp")
                                 (string= schema-lc "pg_temp"))))
           (old (if temp-qual-p base-old (stmt-alter-rename-table-table stmt)))
           (new (stmt-alter-rename-table-new-name stmt))
           (tbl (if temp-qual-p
                    (gethash base-old (db-temp-tables db))
                    (find-table-for-query db old))))
      (when (and temp-qual-p (null tbl))
        (error 'sql-runtime-error :code "42P01"
               :message (format nil "no such table: ~A"
                                (stmt-alter-rename-table-table stmt))))
      (if (and tbl (table-temp-p db tbl))
          (progn
            (when (or (gethash new (db-temp-tables db))
                      (nth-value 1 (gethash new (db-temp-views db)))
                      (nth-value 1 (gethash new (db-temp-indexes db))))
              (error 'sql-runtime-error :code "42P07"
                     :message (format nil "there is already another relation or index with this name: ~A"
                                      new)))
            ;; Stage all rewritten structures before mutating any temp hash so a
            ;; failure mid-rewrite leaves the temp catalog unchanged.
            (let ((idx-updates nil)
                  (trg-updates nil)
                  (fk-updates nil)
                  (view-updates nil)
                  (ti (db-temp-indexes db))
                  (tt (db-temp-tables db))
                  (tv (db-temp-views db))
                  (ttrg (asql-db-temp-triggers db)))
              (maphash (lambda (k ix)
                         (when (string= (asql-index-table ix) old)
                           (push (cons k
                                       (make-asql-index
                                        :name (asql-index-name ix)
                                        :table new
                                        :columns (asql-index-columns ix)
                                        :unique (asql-index-unique ix)
                                        :predicate (let ((p (asql-index-predicate ix)))
                                                     (and p (rename-table-in-expr p old new)))
                                        :predicate-text (asql-index-predicate-text ix)
                                        :entries (asql-index-entries ix)
                                        :seq (asql-index-seq ix)
                                        :key-exprs (let ((ks (asql-index-key-exprs ix)))
                                                     (and ks
                                                          (mapcar (lambda (e)
                                                                    (rename-table-in-expr e old new))
                                                                  ks)))
                                        :key-texts (asql-index-key-texts ix)
                                        :key-colls (%copy-index-key-meta (asql-index-key-colls ix))
                                        :key-opclasses (%copy-index-key-meta (asql-index-key-opclasses ix))))
                                 idx-updates)))
                       ti)
              (when ttrg
                (maphash (lambda (k v)
                           (let* ((rw (if (fboundp 'rewrite-trigger-struct)
                                          (funcall 'rewrite-trigger-struct v (list (cons old new)))
                                          v))
                                  (needs-target (string= (asql-trigger-table rw) old)))
                             (cond
                               (needs-target
                                (push (cons k
                                            (make-asql-trigger
                                             :name (asql-trigger-name rw) :table new
                                             :timing (asql-trigger-timing rw)
                                             :event (asql-trigger-event rw)
                                             :of-columns (asql-trigger-of-columns rw)
                                             :when (asql-trigger-when rw)
                                             :body-stmts (asql-trigger-body-stmts rw)
                                             :body-text (asql-trigger-body-text rw)
                                             :temp (asql-trigger-temp rw)
                                             :seq (asql-trigger-seq rw)))
                                      trg-updates))
                               ((not (eq rw v))
                                (push (cons k rw) trg-updates)))))
                         ttrg))
              (maphash (lambda (k ctbl)
                         (declare (ignore k))
                         (let* ((cols (asql-table-columns ctbl))
                                (n (length cols))
                                (cols-changed nil)
                                (new-cols nil)
                                (comp (asql-table-foreign-keys ctbl))
                                (comp-changed nil)
                                (new-comp nil))
                           (dotimes (i n)
                             (let* ((c (aref cols i))
                                    (fks (colinfo-fks c)))
                               (when (some (lambda (fk) (string= (asql.sql::fk-def-parent fk) old)) fks)
                                 (unless cols-changed
                                   (setq cols-changed t
                                         new-cols (vec-copy cols)))
                                 (let ((nc (copy-colinfo c)))
                                   (setf (colinfo-fks nc)
                                         (mapcar (lambda (fk)
                                                   (if (string= (asql.sql::fk-def-parent fk) old)
                                                       (%copy-fk-def-with-parent fk new)
                                                       fk))
                                                 fks))
                                   (setf (aref new-cols i) nc)))))
                           (when (some (lambda (entry)
                                         (string= (asql.sql::fk-def-parent (second entry)) old))
                                       comp)
                             (setq comp-changed t
                                   new-comp (mapcar (lambda (entry)
                                                      (let ((fk (second entry)))
                                                        (if (string= (asql.sql::fk-def-parent fk) old)
                                                            (list (first entry) (%copy-fk-def-with-parent fk new))
                                                            entry)))
                                                    comp)))
                           (when (or cols-changed comp-changed)
                             (push (list ctbl cols-changed new-cols comp-changed new-comp)
                                   fk-updates))))
                       tt)
              (when tv
                (maphash (lambda (k v)
                           (let* ((qtxt (asql-view-query-text v))
                                  (ntxt (%rewrite-view-table-refs qtxt old new)))
                             (unless (string= ntxt qtxt)
                               (let ((qs (handler-case (asql.sql:parse-sql-all ntxt)
                                           (error (e)
                                             (error 'sql-runtime-error :code "XX000"
                                                    :message (format nil "failed to rewrite temp view \"~A\" for rename of \"~A\" to \"~A\": ~A"
                                                                     k old new e))))))
                                 (unless (and qs (null (cdr qs)))
                                   (error 'sql-runtime-error :code "XX000"
                                          :message (format nil "failed to rewrite temp view \"~A\" into a single statement for rename of \"~A\" to \"~A\""
                                                           k old new)))
                                 (push (cons k
                                             (if (asql-view-columns v)
                                                 (make-asql-view :name (asql-view-name v)
                                                                 :query-text ntxt
                                                                 :temp (asql-view-temp v)
                                                                 :columns (asql-view-columns v))
                                                 (make-asql-view :name (asql-view-name v)
                                                                 :query-text ntxt
                                                                 :temp (asql-view-temp v))))
                                       view-updates)))))
                         tv))
              ;; Commit all staged updates atomically; if validating any rewritten
              ;; TEMP view fails, restore the entire rename and propagate the error.
              (let ((committed nil)
                    (old-autoinc-val nil)
                    (old-autoinc-present nil)
                    (orig-idxs (mapcar (lambda (u) (cons (car u) (gethash (car u) ti)))
                                       idx-updates))
                    (orig-trgs (mapcar (lambda (u) (cons (car u) (gethash (car u) ttrg)))
                                       trg-updates))
                    (orig-fks (mapcar (lambda (u)
                                        (let ((ctbl (first u)))
                                          (list ctbl
                                                (second u) (asql-table-columns ctbl)
                                                (fourth u) (asql-table-foreign-keys ctbl))))
                                      fk-updates))
                    (orig-views (mapcar (lambda (u) (cons (car u) (gethash (car u) tv)))
                                        view-updates)))
                (multiple-value-bind (av present) (gethash old (db-temp-autoinc db))
                  (setq old-autoinc-val av
                        old-autoinc-present present))
                (unwind-protect
                     (progn
                       (remhash old tt)
                       (setf (asql-table-name tbl) new)
                       (setf (gethash new tt) tbl)
                       (when old-autoinc-present
                         (remhash old (db-temp-autoinc db))
                         (setf (gethash new (db-temp-autoinc db)) old-autoinc-val))
                       (dolist (u idx-updates)
                         (setf (gethash (car u) ti) (cdr u)))
                       (dolist (u trg-updates)
                         (setf (gethash (car u) ttrg) (cdr u)))
                       (dolist (u fk-updates)
                         (destructuring-bind (ctbl cc nc fcc nfc) u
                           (when cc (setf (asql-table-columns ctbl) nc))
                           (when fcc (setf (asql-table-foreign-keys ctbl) nfc))))
                       (dolist (u view-updates)
                         (setf (gethash (car u) tv) (cdr u)))
                       (dolist (u view-updates)
                         (prepare-view-cols db (cdr u)))
                       (setq committed t))
                  (unless committed
                    (remhash new tt)
                    (setf (asql-table-name tbl) old)
                    (setf (gethash old tt) tbl)
                    (when old-autoinc-present
                      (remhash new (db-temp-autoinc db))
                      (setf (gethash old (db-temp-autoinc db)) old-autoinc-val))
                    (dolist (o orig-idxs)
                      (setf (gethash (car o) ti) (cdr o)))
                    (dolist (o orig-trgs)
                      (setf (gethash (car o) ttrg) (cdr o)))
                    (dolist (o orig-fks)
                      (destructuring-bind (ctbl cc oc fcc ofc) o
                        (when cc (setf (asql-table-columns ctbl) oc))
                        (when fcc (setf (asql-table-foreign-keys ctbl) ofc))))
                    (dolist (o orig-views)
                      (setf (gethash (car o) tv) (cdr o)))))))
            (make-exec-result :command-p t :tag "ALTER TABLE"))
          (funcall *orig-exec-alter-rename-table* db stmt)))))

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
  "The table hash an object named NAME lives in: its ATTACHed schema, a
registered PostgreSQL schema (stored in main under its qualified key), or main.
An unknown schema qualifier is refused loudly (SQLite's unknown database)."
  (multiple-value-bind (schema base) (db-schema-qualifier name)
    (declare (ignore base))
    (let ((ns (db-normal-schema-name schema)))
      (cond
        ((null ns) (asql-db-tables db))
        (t (let ((sc (attached-schema db ns)))
             (cond (sc (%attached-tables sc))
                   ((and (postgres-dialect-p)
                         (fboundp 'schema-exists-p)
                         (funcall 'schema-exists-p db ns))
                    (asql-db-tables db))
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
  "The table NAME names (schema-qualified through an ATTACHed schema, a
registered PostgreSQL schema, or main)."
  (when (stringp name)
    (multiple-value-bind (schema base) (db-schema-qualifier name)
      (let ((ns (db-normal-schema-name schema)))
        (cond
          ((null ns) (gethash base (asql-db-tables db)))
          (t (let ((sc (attached-schema db ns)))
               (cond (sc (let ((ht (attached-schema-tables sc)))
                           (and ht (gethash (concatenate 'string ns "." base) ht))))
                     (t (or (gethash name (asql-db-tables db))
                            (and (postgres-dialect-p)
                                 (fboundp 'schema-exists-p)
                                 (funcall 'schema-exists-p db ns)
                                 (gethash (concatenate 'string ns "." base)
                                          (asql-db-tables db)))))))))))))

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
    (let ((dflt (col-def-default cd))
          (is-serial (and (postgres-dialect-p)
                          (asql.sql::col-def-type-given cd)
                          (stringp (col-def-type cd))
                          (member (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                                (col-def-type cd)))
                                  '("serial" "bigserial" "smallserial" "serial2" "serial4" "serial8")
                                  :test #'string=)
                          t)))
      (when (and dflt
                 (asql-table-rows tbl)
                 (not (sqlite-const-default-expr-p dflt)))
        (error 'sql-runtime-error :code "42000"
               :message "Cannot add a column with non-constant default"))
      (let* ((ec (make-ectx :frame (make-rowframe :groups nil) :db db :params nil))
             (dval (if dflt (eval-expr dflt ec) +sql-null+))
             (backfill-serial-p (and is-serial (null dflt)))
             (seq-val 0))
        (when (and (col-def-not-null cd) (sql-null-p dval) (not backfill-serial-p))
          (error 'sql-runtime-error :code "23502"
                 :message (format nil "Cannot add a NOT NULL column with default value NULL: ~A"
                                  cname)))
        (let* ((newcols (make-array (1+ ncols)))
               (newrows nil)
               (newcol (make-colinfo :name cname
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
               (max-serial (when backfill-serial-p (%pg-serial-max-val newcol))))
          (dotimes (i ncols) (setf (aref newcols i) (aref cols i)))
          (setf (aref newcols ncols) newcol)
          (dolist (r (asql-table-rows tbl))
            (let ((nr (make-array (1+ ncols))))
              (dotimes (i ncols) (setf (aref nr i) (aref r i)))
              (if backfill-serial-p
                  (progn
                    (incf seq-val)
                    (when (> seq-val max-serial)
                      (error 'sql-runtime-error :code "2200H"
                             :message (format nil "nextval: reached maximum value of sequence \"~A_~A_seq\" (~D)"
                                              (asql-table-name tbl) cname max-serial)))
                    (setf (aref nr ncols) seq-val))
                  (setf (aref nr ncols) dval))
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
          (if (asql-db-tx-active db)
              (progn
                (%retire-serial-seq tbl cname)
                (%bump-serial-col-gen tbl cname))
              (when (asql-table-serial-seqs tbl)
                (setf (asql-table-serial-seqs tbl)
                      (remove cname (asql-table-serial-seqs tbl) :key #'car :test #'string=))))
          (%bump-serial-col-epoch tbl cname)
          (when (and backfill-serial-p (> seq-val 0))
            (push (cons cname seq-val) (asql-table-serial-seqs tbl)))
          (clear-table-row-caches tbl))))
    (db-mark-table-dirty db name)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defvar *db-table-constraints* (%make-weak-db-table)
  "Weak map DB -> hash-table mapping constraint-table-key -> list of (CNAME KIND PAYLOAD).")

;;;; ---------------------------------------------------------------------------
;;;; Wave 52 S256: UNIQUE NULLS NOT DISTINCT side table, column SET STORAGE
;;;; metadata, DDL side-table TX state, and PostgreSQL roles/auth catalog
;;;; ---------------------------------------------------------------------------

(defvar *db-unique-nnd* (%make-weak-db-table)
  "Weak map DB -> hash-table(table-key -> list of exact UC cons lists from ASQL-TABLE-UNIQUES)
marking UNIQUE constraints created with NULLS NOT DISTINCT.")

(defvar *db-unique-deferrable* (%make-weak-db-table)
  "Weak map DB -> hash-table(canon-table-key -> hash-table(sorted-col-idxs -> list of plist(:name ... :deferrable t :initially-deferred ... [:kind :pk|:unique])))
storing DEFERRABLE / INITIALLY DEFERRED metadata for UNIQUE and PRIMARY KEY constraints.")

(defvar *db-col-storage* (%make-weak-db-table)
  "Weak map DB -> hash-table(table-key -> alist ((col-name . mode-str) ...))
storing column TOAST storage modes (PLAIN, EXTERNAL, EXTENDED, MAIN).")

;;;; ---------------------------------------------------------------------------
;;;; Wave 54 S264: PostgreSQL ACLs, aggregates, rules, and casts catalogs
;;;; ---------------------------------------------------------------------------

(defstruct pg-acl-entry
  (obj-kind :table :type symbol)
  (object "" :type string)
  (grantee "" :type string)
  (privilege "" :type string)
  (grantor "postgres" :type string)
  (grant-option-p nil))

(defstruct pg-aggregate-def
  (name "" :type string)
  (args nil)
  (sfunc "" :type string)
  (stype "" :type string)
  (finalfunc nil)
  (initcond nil)
  (options nil))

(defstruct pg-rule-def
  (name "" :type string)
  (table "" :type string)
  (event :select :type symbol)
  (where-expr nil)
  (instead-p nil)
  (actions nil))

(defstruct pg-cast-def
  (src-type "" :type string)
  (dst-type "" :type string)
  (func nil)
  (context :explicit :type symbol)
  (inout-p nil))

(defstruct pg-policy-def
  (name "" :type string)
  (table "" :type string)
  (permissive-p t)
  (cmd :all :type symbol)
  (roles nil)
  (using-expr nil)
  (with-check-expr nil))

(defstruct pg-enum-def
  (name "" :type string)
  (labels nil))

(defstruct pg-operator-def
  (name "" :type string)
  (function nil)
  (leftarg nil)
  (rightarg nil)
  (options nil))

(defstruct pg-cursor-def
  (name "" :type string)
  (options nil)
  (query nil))

(defvar *db-pg-acls* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table((obj-kind . canon-obj-key) -> list of PG-ACL-ENTRY).")

(defvar *db-pg-aggregates* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table((norm-name . norm-args) -> PG-AGGREGATE-DEF).")

(defvar *db-pg-rules* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(canon-table-key -> list of PG-RULE-DEF).")

(defvar *db-pg-casts* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table((norm-src . norm-dst) -> PG-CAST-DEF).")

(defvar *db-pg-policies* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(canon-table-key -> list of PG-POLICY-DEF).")

(defvar *db-pg-comments* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table((obj-kind . canon-target) -> comment-text).")

(defvar *db-pg-enums* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(canon-type-key -> PG-ENUM-DEF).")

(defvar *db-pg-operators* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table((canon-op-name leftarg rightarg) -> PG-OPERATOR-DEF).")

(defvar *db-pg-cursors* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(canon-cursor-name -> PG-CURSOR-DEF).")

(defun %copy-acl-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash k copy) (mapcar #'copy-pg-acl-entry v)))
               ht)
      copy)))

(defun %copy-aggregate-def (def)
  (let ((c (copy-pg-aggregate-def def)))
    (setf (pg-aggregate-def-args c) (copy-list (pg-aggregate-def-args def))
          (pg-aggregate-def-options c) (copy-alist (pg-aggregate-def-options def)))
    c))

(defun %copy-aggregates-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash k copy) (%copy-aggregate-def v)))
               ht)
      copy)))

(defun %copy-rule-def (def)
  (let ((c (copy-pg-rule-def def)))
    (setf (pg-rule-def-actions c) (copy-list (pg-rule-def-actions def)))
    c))

(defun %copy-rules-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash k copy) (mapcar #'%copy-rule-def v)))
               ht)
      copy)))

(defun %copy-casts-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash k copy) (copy-pg-cast-def v)))
               ht)
      copy)))

(defun %pg-w55-deep-copy-value (val &optional seen)
  "Deep-copy lists, strings, and simple vectors in VAL so callers and snapshots
cannot mutate shared catalog definitions. Cycle-safe via SEEN alist."
  (cond
    ((stringp val) (copy-seq val))
    ((consp val)
     (let ((hit (and seen (assoc val seen :test #'eq))))
       (if hit
           (cdr hit)
           (let* ((cell (cons nil nil))
                  (next-seen (cons (cons val cell) seen)))
             (setf (car cell) (%pg-w55-deep-copy-value (car val) next-seen)
                   (cdr cell) (%pg-w55-deep-copy-value (cdr val) next-seen))
             cell))))
    ((vectorp val)
     (let ((hit (and seen (assoc val seen :test #'eq))))
       (if hit
           (cdr hit)
           (let* ((len (length val))
                  (copy (make-array len))
                  (next-seen (cons (cons val copy) seen)))
             (dotimes (i len copy)
               (setf (aref copy i) (%pg-w55-deep-copy-value (aref val i) next-seen)))))))
    (t val)))

(defun %copy-policy-def (def)
  (let ((c (copy-pg-policy-def def)))
    (setf (pg-policy-def-name c) (copy-seq (pg-policy-def-name def))
          (pg-policy-def-table c) (copy-seq (pg-policy-def-table def))
          (pg-policy-def-roles c)
          (mapcar (lambda (r) (if (stringp r) (copy-seq r) r))
                  (pg-policy-def-roles def))
          (pg-policy-def-using-expr c)
          (%pg-w55-deep-copy-value (pg-policy-def-using-expr def))
          (pg-policy-def-with-check-expr c)
          (%pg-w55-deep-copy-value (pg-policy-def-with-check-expr def)))
    c))

(defun %copy-policies-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash (if (stringp k) (copy-seq k) k) copy)
                       (mapcar #'%copy-policy-def v)))
               ht)
      copy)))

(defun %copy-comments-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash (cons (car k)
                                      (if (stringp (cdr k)) (copy-seq (cdr k)) (cdr k)))
                                copy)
                       (if (stringp v) (copy-seq v) v)))
               ht)
      copy)))

(defun %copy-enum-def (def)
  (let ((c (copy-pg-enum-def def)))
    (setf (pg-enum-def-name c) (copy-seq (pg-enum-def-name def))
          (pg-enum-def-labels c)
          (mapcar (lambda (l) (if (stringp l) (copy-seq l) l))
                  (pg-enum-def-labels def)))
    c))

(defun %copy-enums-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash (if (stringp k) (copy-seq k) k) copy)
                       (%copy-enum-def v)))
               ht)
      copy)))

(defun %copy-operator-def (def)
  (let ((c (copy-pg-operator-def def)))
    (setf (pg-operator-def-name c) (copy-seq (pg-operator-def-name def))
          (pg-operator-def-function c) (if (stringp (pg-operator-def-function def))
                                           (copy-seq (pg-operator-def-function def))
                                           (pg-operator-def-function def))
          (pg-operator-def-leftarg c) (if (stringp (pg-operator-def-leftarg def))
                                          (copy-seq (pg-operator-def-leftarg def))
                                          (pg-operator-def-leftarg def))
          (pg-operator-def-rightarg c) (if (stringp (pg-operator-def-rightarg def))
                                           (copy-seq (pg-operator-def-rightarg def))
                                           (pg-operator-def-rightarg def))
          (pg-operator-def-options c) (%pg-w55-deep-copy-value (pg-operator-def-options def)))
    c))

(defun %copy-operators-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash (%pg-w55-deep-copy-value k) copy)
                       (%copy-operator-def v)))
               ht)
      copy)))

(defun %copy-cursor-def (def)
  (let ((c (copy-pg-cursor-def def)))
    (setf (pg-cursor-def-name c) (copy-seq (pg-cursor-def-name def))
          (pg-cursor-def-options c) (%pg-w55-deep-copy-value (pg-cursor-def-options def))
          (pg-cursor-def-query c) (%pg-w55-deep-copy-value (pg-cursor-def-query def)))
    c))

(defun %copy-cursors-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash (if (stringp k) (copy-seq k) k) copy)
                       (%copy-cursor-def v)))
               ht)
      copy)))

(defstruct pg-ddl-side-tx-state
  (nnd-snap nil)
  (storage-snap nil)
  (acl-snap nil)
  (agg-snap nil)
  (rule-snap nil)
  (cast-snap nil)
  (policy-snap nil)
  (comment-snap nil)
  (enum-snap nil)
  (operator-snap nil)
  (cursor-snap nil)
  (unique-def-snap nil)
  (savepoints nil))

(defvar *db-pg-ddl-side-tx-state* (%make-weak-db-table)
  "Weak map DB -> PG-DDL-SIDE-TX-STATE snapshotting NND, column storage, ACL, aggregate, rule, cast, policy, comment, enum, operator, cursor, and unique-deferrable catalogs.")

(defun %unique-deferrable-norm-kind (kind)
  (case kind
    ((:pk :primary-key) :pk)
    (:unique :unique)
    (otherwise nil)))

(defun %copy-unique-deferrable-plist (plist)
  "Copy public deferrable info plist (:name ... :deferrable ... :initially-deferred ...)."
  (when plist
    (let ((nm (getf plist :name)))
      (list :name (if (stringp nm) (copy-seq nm) nm)
            :deferrable (getf plist :deferrable)
            :initially-deferred (getf plist :initially-deferred)))))

(defun %copy-unique-deferrable-entry (entry)
  "Copy internal bucket entry plist (preserving optional :kind and copying :name)."
  (when entry
    (let ((nm (getf entry :name))
          (kind (%unique-deferrable-norm-kind (getf entry :kind))))
      (nconc (list :name (if (stringp nm) (copy-seq nm) nm)
                   :deferrable (getf entry :deferrable)
                   :initially-deferred (getf entry :initially-deferred))
             (when kind (list :kind kind))))))

(defun %copy-unique-deferrable-bucket (bucket)
  (when bucket
    (mapcar #'%copy-unique-deferrable-entry bucket)))

(defun %copy-unique-deferrable-ht (ht)
  "Deep copy HT mapping canon-table-key -> inner-ht(sorted-col-idxs -> list of plists), or NIL when empty."
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (tkey inner)
                 (when (and inner (> (hash-table-count inner) 0))
                   (let ((icopy (make-hash-table :test 'equal)))
                     (maphash (lambda (idxs bucket)
                                (when bucket
                                  (setf (gethash (copy-list idxs) icopy)
                                        (%copy-unique-deferrable-bucket bucket))))
                              inner)
                     (when (> (hash-table-count icopy) 0)
                       (setf (gethash (if (stringp tkey) (copy-seq tkey) tkey) copy)
                             icopy)))))
               ht)
      (when (> (hash-table-count copy) 0)
        copy))))

(defun %snapshot-unique-deferrable (db)
  (with-type-catalog-lock
    (%copy-unique-deferrable-ht (gethash db *db-unique-deferrable*))))

(defun %restore-unique-deferrable (db snap)
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-unique-deferrable*) (%copy-unique-deferrable-ht snap))
        (remhash db *db-unique-deferrable*))))

(defun %copy-list-map-ht (ht)
  "Return a fresh shallow copy of HT (copying each list value), or NIL when HT is NIL/empty."
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v) (setf (gethash k copy) (copy-list v))) ht)
      copy)))

(defun %snapshot-unique-nnd (db)
  (with-type-catalog-lock
    (%copy-list-map-ht (gethash db *db-unique-nnd*))))

(defun %restore-unique-nnd (db snap)
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-unique-nnd*) (%copy-list-map-ht snap))
        (remhash db *db-unique-nnd*))))

(defun %snapshot-col-storage (db)
  (with-type-catalog-lock
    (%copy-list-map-ht (gethash db *db-col-storage*))))

(defun %restore-col-storage (db snap)
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-col-storage*) (%copy-list-map-ht snap))
        (remhash db *db-col-storage*))))

(defun %restore-pg-ddl-side-maps-locked (db nnd-s st-s acl-s agg-s rule-s cast-s policy-s comment-s
                                            &optional enum-s op-s cur-s udef-s)
  (if nnd-s
      (setf (gethash db *db-unique-nnd*) (%copy-list-map-ht nnd-s))
      (remhash db *db-unique-nnd*))
  (if st-s
      (setf (gethash db *db-col-storage*) (%copy-list-map-ht st-s))
      (remhash db *db-col-storage*))
  (if acl-s
      (setf (gethash db *db-pg-acls*) (%copy-acl-ht acl-s))
      (remhash db *db-pg-acls*))
  (if agg-s
      (setf (gethash db *db-pg-aggregates*) (%copy-aggregates-ht agg-s))
      (remhash db *db-pg-aggregates*))
  (if rule-s
      (setf (gethash db *db-pg-rules*) (%copy-rules-ht rule-s))
      (remhash db *db-pg-rules*))
  (if cast-s
      (setf (gethash db *db-pg-casts*) (%copy-casts-ht cast-s))
      (remhash db *db-pg-casts*))
  (if policy-s
      (setf (gethash db *db-pg-policies*) (%copy-policies-ht policy-s))
      (remhash db *db-pg-policies*))
  (if comment-s
      (setf (gethash db *db-pg-comments*) (%copy-comments-ht comment-s))
      (remhash db *db-pg-comments*))
  (if enum-s
      (setf (gethash db *db-pg-enums*) (%copy-enums-ht enum-s))
      (remhash db *db-pg-enums*))
  (if op-s
      (setf (gethash db *db-pg-operators*) (%copy-operators-ht op-s))
      (remhash db *db-pg-operators*))
  (if cur-s
      (setf (gethash db *db-pg-cursors*) (%copy-cursors-ht cur-s))
      (remhash db *db-pg-cursors*))
  (if udef-s
      (setf (gethash db *db-unique-deferrable*) (%copy-unique-deferrable-ht udef-s))
      (remhash db *db-unique-deferrable*)))

(defun %pg-ddl-side-tx-begin (db)
  (when db
    (with-type-catalog-lock
      (setf (gethash db *db-pg-ddl-side-tx-state*)
            (make-pg-ddl-side-tx-state
             :nnd-snap (%copy-list-map-ht (gethash db *db-unique-nnd*))
             :storage-snap (%copy-list-map-ht (gethash db *db-col-storage*))
             :acl-snap (%copy-acl-ht (gethash db *db-pg-acls*))
             :agg-snap (%copy-aggregates-ht (gethash db *db-pg-aggregates*))
             :rule-snap (%copy-rules-ht (gethash db *db-pg-rules*))
             :cast-snap (%copy-casts-ht (gethash db *db-pg-casts*))
             :policy-snap (%copy-policies-ht (gethash db *db-pg-policies*))
             :comment-snap (%copy-comments-ht (gethash db *db-pg-comments*))
             :enum-snap (%copy-enums-ht (gethash db *db-pg-enums*))
             :operator-snap (%copy-operators-ht (gethash db *db-pg-operators*))
             :cursor-snap (%copy-cursors-ht (gethash db *db-pg-cursors*))
             :unique-def-snap (%copy-unique-deferrable-ht (gethash db *db-unique-deferrable*)))))))

(defun %pg-w56-cursor-hold-p (options)
  "Return T when cursor OPTIONS plist specifies WITH HOLD (and not WITHOUT HOLD)."
  (and (consp options)
       (evenp (length options))
       (let ((hold (getf options :hold))
             (no-hold (getf options :without-hold)))
         (and hold (not no-hold) t))))

(defun %pg-ddl-side-tx-commit (db)
  (when db
    (with-type-catalog-lock
      (let ((cur (gethash db *db-pg-cursors*)))
        (when cur
          (let ((kept nil))
            (maphash (lambda (k v)
                       (when (%pg-w56-cursor-hold-p (pg-cursor-def-options v))
                         (unless kept (setq kept (make-hash-table :test 'equal)))
                         (setf (gethash (if (stringp k) (copy-seq k) k) kept)
                               (%copy-cursor-def v))))
                     cur)
            (if kept
                (setf (gethash db *db-pg-cursors*) kept)
                (remhash db *db-pg-cursors*)))))
      (remhash db *db-pg-ddl-side-tx-state*))))

(defun %pg-ddl-side-tx-rollback (db)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-ddl-side-tx-state*)))
        (when st
          (%restore-pg-ddl-side-maps-locked
           db
           (pg-ddl-side-tx-state-nnd-snap st)
           (pg-ddl-side-tx-state-storage-snap st)
           (pg-ddl-side-tx-state-acl-snap st)
           (pg-ddl-side-tx-state-agg-snap st)
           (pg-ddl-side-tx-state-rule-snap st)
           (pg-ddl-side-tx-state-cast-snap st)
           (pg-ddl-side-tx-state-policy-snap st)
           (pg-ddl-side-tx-state-comment-snap st)
           (pg-ddl-side-tx-state-enum-snap st)
           (pg-ddl-side-tx-state-operator-snap st)
           (pg-ddl-side-tx-state-cursor-snap st)
           (pg-ddl-side-tx-state-unique-def-snap st)))
        (remhash db *db-pg-ddl-side-tx-state*)))))

(defun %pg-ddl-side-tx-savepoint (db name)
  (when db
    (with-type-catalog-lock
      (let* ((nnd-s (%copy-list-map-ht (gethash db *db-unique-nnd*)))
             (st-s (%copy-list-map-ht (gethash db *db-col-storage*)))
             (acl-s (%copy-acl-ht (gethash db *db-pg-acls*)))
             (agg-s (%copy-aggregates-ht (gethash db *db-pg-aggregates*)))
             (rule-s (%copy-rules-ht (gethash db *db-pg-rules*)))
             (cast-s (%copy-casts-ht (gethash db *db-pg-casts*)))
             (policy-s (%copy-policies-ht (gethash db *db-pg-policies*)))
             (comment-s (%copy-comments-ht (gethash db *db-pg-comments*)))
             (enum-s (%copy-enums-ht (gethash db *db-pg-enums*)))
             (op-s (%copy-operators-ht (gethash db *db-pg-operators*)))
             (cur-s (%copy-cursors-ht (gethash db *db-pg-cursors*)))
             (udef-s (%copy-unique-deferrable-ht (gethash db *db-unique-deferrable*)))
             (st (or (gethash db *db-pg-ddl-side-tx-state*)
                     (setf (gethash db *db-pg-ddl-side-tx-state*)
                           (make-pg-ddl-side-tx-state :nnd-snap nnd-s
                                                      :storage-snap st-s
                                                      :acl-snap acl-s
                                                      :agg-snap agg-s
                                                      :rule-snap rule-s
                                                      :cast-snap cast-s
                                                      :policy-snap policy-s
                                                      :comment-snap comment-s
                                                      :enum-snap enum-s
                                                      :operator-snap op-s
                                                      :cursor-snap cur-s
                                                      :unique-def-snap udef-s)))))
        (push (cons name (list nnd-s st-s acl-s agg-s rule-s cast-s policy-s comment-s
                               enum-s op-s cur-s udef-s))
              (pg-ddl-side-tx-state-savepoints st))))))

(defun %pg-ddl-side-tx-release (db name)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-ddl-side-tx-state*)))
        (when st
          (let ((tail (member name (pg-ddl-side-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (setf (pg-ddl-side-tx-state-savepoints st) (cdr tail)))))))))

(defun %pg-ddl-side-tx-rollback-to (db name)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-ddl-side-tx-state*)))
        (when st
          (let ((tail (member name (pg-ddl-side-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (let ((snap (cdar tail)))
                (setf (pg-ddl-side-tx-state-savepoints st) tail)
                (apply #'%restore-pg-ddl-side-maps-locked db snap)))))))))

(defun %unique-nnd-register (db tbl uc)
  "Mark exact UNIQUE constraint column-list UC on TBL as NULLS NOT DISTINCT."
  (when (and db tbl uc)
    (with-type-catalog-lock
      (let* ((ht (or (gethash db *db-unique-nnd*)
                     (setf (gethash db *db-unique-nnd*)
                           (make-hash-table :test 'equal))))
             (tkey (%table-constraint-key db tbl))
             (entries (gethash tkey ht)))
        (unless (member uc entries :test #'eq)
          (setf (gethash tkey ht) (cons uc entries)))))))

(defun %unique-nnd-unregister (db tbl uc)
  "Remove NULLS NOT DISTINCT marker matching exact UC cell on TBL."
  (when (and db tbl uc)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-unique-nnd*))
             (tkey (%table-constraint-key db tbl))
             (entries (and ht (gethash tkey ht))))
        (when entries
          (let ((kept (remove uc entries :test #'eq :count 1)))
            (if kept
                (setf (gethash tkey ht) kept)
                (remhash tkey ht))))))))

(defun %unique-nnd-entries (db tbl)
  "Return a snapshot list of active NULLS NOT DISTINCT UC lists on TBL, or NIL."
  (when (and db tbl)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-unique-nnd*))
             (entries (and ht (gethash (%table-constraint-key db tbl) ht))))
        (when entries
          (let ((live (asql-table-uniques tbl)))
            (remove-if-not (lambda (uc) (member uc live :test #'eq))
                           entries)))))))

(defun %unique-nnd-p (db tbl uc)
  "True when UC on TBL is registered as UNIQUE NULLS NOT DISTINCT."
  (and (not (null (member uc (%unique-nnd-entries db tbl) :test #'eq))) t))

(defun %unique-deferrable-tkey (db tbl)
  "Canonical table key for TBL inside *DB-UNIQUE-DEFERRABLE*."
  (let ((raw (%table-constraint-key db tbl)))
    (if (stringp raw)
        (%pg-w54-norm-ident-key raw)
        raw)))

(defun %unique-deferrable-sort-idxs (col-idxs)
  "Return a fresh sorted list of integer column indices from COL-IDXS, or NIL."
  (cond
    ((null col-idxs) nil)
    ((integerp col-idxs) (list col-idxs))
    ((consp col-idxs)
     (when (every #'integerp col-idxs)
       (sort (copy-list col-idxs) #'<)))
    ((vectorp col-idxs)
     (let ((lst (coerce col-idxs 'list)))
       (when (and lst (every #'integerp lst))
         (sort lst #'<))))
    (t nil)))

(defun %unique-deferrable-take-table (db raw-tkey)
  "Remove RAW-TKEY's deferrable UNIQUE/PK metadata from DB (CoW). Returns (values inner-ht found-p)."
  (let ((canon (and (stringp raw-tkey) (%pg-w54-norm-ident-key raw-tkey))))
    (if (and db canon)
        (with-type-catalog-lock
          (let ((ht (gethash db *db-unique-deferrable*)))
            (if ht
                (multiple-value-bind (val found) (gethash canon ht)
                  (if found
                      (let ((ht-copy (%copy-unique-deferrable-ht ht)))
                        (remhash canon ht-copy)
                        (if (> (hash-table-count ht-copy) 0)
                            (setf (gethash db *db-unique-deferrable*) ht-copy)
                            (remhash db *db-unique-deferrable*))
                        (values val t))
                      (values nil nil)))
                (values nil nil))))
        (values nil nil))))

(defun %unique-deferrable-put-table (db raw-tkey inner-ht)
  "Restore INNER-HT for RAW-TKEY in DB's *DB-UNIQUE-DEFERRABLE* (CoW, for DROP TABLE undo)."
  (let ((canon (and (stringp raw-tkey) (%pg-w54-norm-ident-key raw-tkey))))
    (when (and db canon inner-ht (> (hash-table-count inner-ht) 0))
      (with-type-catalog-lock
        (let* ((old (gethash db *db-unique-deferrable*))
               (ht-copy (or (%copy-unique-deferrable-ht old)
                            (make-hash-table :test 'equal)))
               (icopy (make-hash-table :test 'equal)))
          (maphash (lambda (idxs bucket)
                     (when bucket
                       (setf (gethash (copy-list idxs) icopy)
                             (%copy-unique-deferrable-bucket bucket))))
                   inner-ht)
          (when (> (hash-table-count icopy) 0)
            (setf (gethash canon ht-copy) icopy)
            (setf (gethash db *db-unique-deferrable*) ht-copy)))))))

(defun %unique-deferrable-register (db tbl col-idxs &key name kind deferrable initially-deferred)
  "Register or update DEFERRABLE / INITIALLY DEFERRED metadata for UNIQUE/PK COL-IDXS on TBL.
Uses list-buckets keyed by sorted column indices so overlapping PK and UNIQUE constraints
on the same column-set coexist without overwriting each other, with copy-on-write on both
outer and inner hash tables for safe TX/savepoint rollback.
KIND is normalized to :PK or :UNIQUE when supplied.
When DEFERRABLE is NIL, unregisters matching NAME (or one unnamed entry matching KIND)."
  (when (and db tbl)
    (let ((sorted (%unique-deferrable-sort-idxs col-idxs))
          (norm-kind (%unique-deferrable-norm-kind kind)))
      (when sorted
        (if (not deferrable)
            (if (stringp name)
                (%unique-deferrable-unregister-by-name db tbl name)
                (%unique-deferrable-unregister-unnamed db tbl sorted :kind norm-kind))
            (let ((canon (%unique-deferrable-tkey db tbl)))
              (when canon
                (with-type-catalog-lock
                  (let* ((old (gethash db *db-unique-deferrable*))
                         (ht-copy (or (%copy-unique-deferrable-ht old)
                                      (make-hash-table :test 'equal)))
                         (inner (or (gethash canon ht-copy)
                                    (setf (gethash canon ht-copy)
                                          (make-hash-table :test 'equal))))
                         (bucket (gethash sorted inner))
                         (name-copy (and (stringp name) (copy-seq name)))
                         (entry (nconc (list :name name-copy
                                             :deferrable t
                                             :initially-deferred (and initially-deferred t))
                                       (when norm-kind (list :kind norm-kind))))
                         (kept (cond
                                 ((stringp name-copy)
                                  (remove-if (lambda (p)
                                               (let ((n (getf p :name)))
                                                 (and (stringp n)
                                                      (string= n name-copy))))
                                             bucket))
                                 (norm-kind
                                  (remove-if (lambda (p)
                                               (and (null (getf p :name))
                                                    (eq (%unique-deferrable-norm-kind (getf p :kind))
                                                        norm-kind)))
                                             bucket))
                                 (t bucket))))
                    (setf (gethash sorted inner) (cons entry kept))
                    (setf (gethash db *db-unique-deferrable*) ht-copy))))))))))

(defun %unique-deferrable-unregister (db tbl col-idxs)
  "Remove all DEFERRABLE metadata entries for UNIQUE/PK COL-IDXS on TBL (CoW)."
  (when (and db tbl)
    (let ((sorted (%unique-deferrable-sort-idxs col-idxs))
          (canon (%unique-deferrable-tkey db tbl)))
      (when (and sorted canon)
        (with-type-catalog-lock
          (let ((old (gethash db *db-unique-deferrable*)))
            (when (and old (gethash canon old))
              (let* ((ht-copy (%copy-unique-deferrable-ht old))
                     (inner (gethash canon ht-copy)))
                (when inner
                  (remhash sorted inner)
                  (when (= (hash-table-count inner) 0)
                    (remhash canon ht-copy))
                  (if (> (hash-table-count ht-copy) 0)
                      (setf (gethash db *db-unique-deferrable*) ht-copy)
                      (remhash db *db-unique-deferrable*)))))))))))

(defun %unique-deferrable-unregister-unnamed (db tbl col-idxs &key kind)
  "Remove one unnamed (:NAME NIL) DEFERRABLE metadata entry for COL-IDXS on TBL (CoW).
When KIND (:PK or :UNIQUE) is supplied, matches only entries with that :KIND (or legacy
entries stored without :KIND).  Returns T when an entry was removed, NIL otherwise."
  (when (and db tbl)
    (let ((sorted (%unique-deferrable-sort-idxs col-idxs))
          (canon (%unique-deferrable-tkey db tbl))
          (norm-kind (%unique-deferrable-norm-kind kind)))
      (when (and sorted canon)
        (with-type-catalog-lock
          (let ((old (gethash db *db-unique-deferrable*)))
            (when (and old (gethash canon old))
              (let* ((ht-copy (%copy-unique-deferrable-ht old))
                     (inner (gethash canon ht-copy))
                     (bucket (and inner (gethash sorted inner))))
                (when bucket
                  (let ((kept (remove-if (lambda (p)
                                           (and (null (getf p :name))
                                                (or (null norm-kind)
                                                    (null (getf p :kind))
                                                    (eq (%unique-deferrable-norm-kind (getf p :kind))
                                                        norm-kind))))
                                         bucket :count 1)))
                    (when (< (length kept) (length bucket))
                      (if kept
                          (setf (gethash sorted inner) kept)
                          (remhash sorted inner))
                      (when (= (hash-table-count inner) 0)
                        (remhash canon ht-copy))
                      (if (> (hash-table-count ht-copy) 0)
                          (setf (gethash db *db-unique-deferrable*) ht-copy)
                          (remhash db *db-unique-deferrable*))
                      t)))))))))))

(defun %unique-deferrable-unregister-by-name (db tbl cname)
  "Remove any DEFERRABLE metadata entry matching constraint name CNAME on TBL (CoW).
Returns T when at least one entry was removed, NIL otherwise."
  (when (and db tbl (stringp cname))
    (let ((canon (%unique-deferrable-tkey db tbl)))
      (when canon
        (with-type-catalog-lock
          (let ((old (gethash db *db-unique-deferrable*)))
            (when (and old (gethash canon old))
              (let* ((ht-copy (%copy-unique-deferrable-ht old))
                     (inner (gethash canon ht-copy))
                     (removed-p nil)
                     (empty-keys nil))
                (when inner
                  (maphash (lambda (idxs bucket)
                             (let ((kept (remove-if (lambda (p)
                                                      (let ((n (getf p :name)))
                                                        (and (stringp n)
                                                             (string= n cname))))
                                                    bucket)))
                               (when (< (length kept) (length bucket))
                                 (setq removed-p t)
                                 (if kept
                                     (setf (gethash idxs inner) kept)
                                     (push idxs empty-keys)))))
                           inner)
                  (when removed-p
                    (dolist (idxs empty-keys)
                      (remhash idxs inner))
                    (when (= (hash-table-count inner) 0)
                      (remhash canon ht-copy))
                    (if (> (hash-table-count ht-copy) 0)
                        (setf (gethash db *db-unique-deferrable*) ht-copy)
                        (remhash db *db-unique-deferrable*))
                    t))))))))))

(defun %unique-deferrable-on-drop-column (db tbl dropped-pos)
  "Shift stored column indices after dropping column DROPPED-POS on TBL (CoW)."
  (when (and db tbl (integerp dropped-pos))
    (let ((canon (%unique-deferrable-tkey db tbl)))
      (when canon
        (with-type-catalog-lock
          (let ((old (gethash db *db-unique-deferrable*)))
            (when (and old (gethash canon old))
              (let* ((ht-copy (%copy-unique-deferrable-ht old))
                     (inner (gethash canon ht-copy))
                     (new-inner (make-hash-table :test 'equal)))
                (when inner
                  (maphash (lambda (idxs bucket)
                             (unless (member dropped-pos idxs :test #'=)
                               (let* ((shifted (sort (mapcar (lambda (i)
                                                               (if (> i dropped-pos) (1- i) i))
                                                             idxs)
                                                     #'<))
                                      (copied (%copy-unique-deferrable-bucket bucket)))
                                 (when copied
                                   (setf (gethash shifted new-inner)
                                         (append copied (gethash shifted new-inner)))))))
                           inner)
                  (if (> (hash-table-count new-inner) 0)
                      (setf (gethash canon ht-copy) new-inner)
                      (remhash canon ht-copy))
                  (if (> (hash-table-count ht-copy) 0)
                      (setf (gethash db *db-unique-deferrable*) ht-copy)
                      (remhash db *db-unique-deferrable*)))))))))))

(defun pg-unique-constraint-deferrable-entries (db tbl col-idxs)
  "Return a fresh list of copied deferrable entry plists
(:name ... :deferrable t :initially-deferred ... [:kind :pk|:unique]) for all
overlapping DEFERRABLE UNIQUE/PRIMARY KEY constraints on (DB, TBL, COL-IDXS),
or NIL otherwise (including in SQLite dialect mode)."
  (when (and (postgres-dialect-p) db tbl)
    (let ((sorted (%unique-deferrable-sort-idxs col-idxs))
          (canon (%unique-deferrable-tkey db tbl)))
      (when (and sorted canon)
        (with-type-catalog-lock
          (let* ((ht (gethash db *db-unique-deferrable*))
                 (inner (and ht (gethash canon ht)))
                 (bucket (and inner (gethash sorted inner))))
            (when bucket
              (%copy-unique-deferrable-bucket bucket))))))))

(defun pg-unique-constraint-deferrable-info (db tbl col-idxs)
  "Return a fresh plist (:name ... :deferrable t :initially-deferred ...) when
a UNIQUE/PRIMARY KEY constraint on (DB, TBL, COL-IDXS) is registered DEFERRABLE,
or NIL otherwise (including in SQLite dialect mode).  When multiple overlapping
constraints share COL-IDXS, prefers an :INITIALLY-DEFERRED entry."
  (when (and (postgres-dialect-p) db tbl)
    (let ((sorted (%unique-deferrable-sort-idxs col-idxs))
          (canon (%unique-deferrable-tkey db tbl)))
      (when (and sorted canon)
        (with-type-catalog-lock
          (let* ((ht (gethash db *db-unique-deferrable*))
                 (inner (and ht (gethash canon ht)))
                 (bucket (and inner (gethash sorted inner))))
            (when bucket
              (%copy-unique-deferrable-plist
               (or (find-if (lambda (p) (getf p :initially-deferred)) bucket)
                   (first bucket))))))))))

(export '(pg-unique-constraint-deferrable-info
          pg-unique-constraint-deferrable-entries)
        '#:asql.exec)

(defun %unwrap-create-table-nnd-uniques (raw-uniques)
  "Separate tagged (:unique-nnd col-list) / (:nulls-not-distinct col-list) entries
from plain UNIQUE column lists and deferred (:inherited-pk ...) entries.
Returns (VALUES clean-uniques nnd-uniques) where every element of NND-UNIQUES
is EQ to its unwrapped column-name list in CLEAN-UNIQUES."
  (let ((clean nil)
        (nnd nil))
    (dolist (entry raw-uniques (values (nreverse clean) (nreverse nnd)))
      (cond
        ((and (consp entry)
              (member (first entry) '(:unique-nnd :nulls-not-distinct) :test #'eq))
         (unless (and (consp (cdr entry))
                      (null (cddr entry))
                      (consp (second entry))
                      (every #'stringp (second entry)))
           (error 'sql-runtime-error :code "42601"
                  :message "invalid UNIQUE NULLS NOT DISTINCT column list"))
         (let ((uc (copy-list (second entry))))
           (push uc clean)
           (push uc nnd)))
        (t
         (push entry clean))))))

(defun %validate-table-unique-nnd (tbl nnd-entries)
  "Verify every active NULLS NOT DISTINCT unique constraint on TBL holds over
all current rows, treating NULL values as equal (SQLSTATE 23505 on duplicate)."
  (when (and tbl nnd-entries)
    (let ((cols (asql-table-columns tbl))
          (cnames (table-col-names tbl))
          (rows (asql-table-rows tbl)))
      (dolist (uc nnd-entries)
        (let ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) uc)))
          (when (every #'integerp idxs)
            (let ((colls (mapcar (lambda (i) (colinfo-collation (aref cols i))) idxs))
                  (seen (make-hash-table :test 'equal)))
              (dolist (r rows)
                (let ((key (mapcar (lambda (i coll)
                                     (let ((v (aref r i)))
                                       (if (sql-null-p v)
                                           :sql-null
                                           (sql-collate-key v coll))))
                                   idxs colls)))
                  (when (nth-value 1 (gethash key seen))
                    (error 'sql-runtime-error :code "23505"
                           :message (format nil "duplicate key value violates unique constraint on table \"~A\""
                                            (asql-table-name tbl))))
                  (setf (gethash key seen) t))))))))))

(defun %nnd-val->lit-expr (v)
  (cond
    ((sql-null-p v) (asql.sql::make-lit-expr :value :null))
    ((or (eq v t) (eq v nil)) (asql.sql::make-lit-expr :value v :bool-p t))
    (t (asql.sql::make-lit-expr :value v))))

(defun %nnd-row-key (row idxs colls)
  (mapcar (lambda (i coll)
            (let ((v (aref row i)))
              (if (sql-null-p v)
                  :sql-null
                  (sql-collate-key v coll))))
          idxs colls))

(defun %nnd-ordinary-row-key (row idxs colls)
  "Return collation-normalized key list for ordinary UNIQUE/PK, or :NULL if any part is NULL."
  (let ((out nil))
    (loop for i in idxs
          for coll in colls
          do (let ((v (aref row i)))
               (when (sql-null-p v)
                 (return-from %nnd-ordinary-row-key :null))
               (push (sql-collate-key v coll) out)))
    (nreverse out)))

(defun %nnd-matching-do-nothing-entries (db tbl stmt nnd-entries)
  "Partition NND-ENTRIES on TBL into
(VALUES covered-nnd uncovered-nnd cover-all-p cs-list ix-list)
for an INSERT ... ON CONFLICT DO NOTHING statement STMT."
  (let* ((target (asql.sql::stmt-insert-upsert-target stmt))
         (alias (or (asql.sql::stmt-insert-alias stmt) (asql.sql::stmt-insert-table stmt)))
         (cnames (table-col-names tbl)))
    (if (or (null target) (eq target :any))
        (values nnd-entries nil t nil nil)
        (let* ((resolved (resolve-upsert-target tbl target db :nothing alias))
               (cs-list (cond
                          ((and (consp resolved) (eq (first resolved) :arbiter))
                           (mapcar (lambda (cs) (sort (copy-list cs) #'<))
                                   (getf (cdr resolved) :constraints)))
                          ((and (consp resolved) (every #'integerp resolved))
                           (list (sort (copy-list resolved) #'<)))
                          (t nil)))
               (ix-list (when (and (consp resolved) (eq (first resolved) :arbiter))
                          (getf (cdr resolved) :indexes)))
               (covered nil)
               (uncovered nil))
          (dolist (uc nnd-entries (values (nreverse covered) (nreverse uncovered) nil cs-list ix-list))
            (let* ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) uc))
                   (sorted (when (every #'integerp idxs) (sort (copy-list idxs) #'<))))
              (if (and sorted (member sorted cs-list :test #'equal))
                  (push uc covered)
                  (push uc uncovered))))))))

(defun %take-stmt-rollback-snapshot (db)
  "Capture a full statement-level rollback snapshot for DB, including main tables
even when DB is a pgwire session view sharing ASQL-DB-SHARED.
TAKE-SESSION-SNAPSHOT omits main tables and leaves failed autocommit writes
live on statement-level rollback."
  (let ((snap (take-snapshot db)))
    (if (asql-db-shared db)
        (let ((dt (asql-db-dirty-tables db))
              (di (asql-db-dirty-indexes db))
              (dr (asql-db-dirty-rows db)))
          (list :shared-stmt-snap snap
                :views (asql-db-views db)
                :autoinc (asql-db-autoinc db)
                :triggers (asql-db-triggers db)
                :dirty-tables (and dt (copy-hash-shallow dt))
                :dirty-indexes (and di (copy-hash-shallow di))
                :dirty-rows-present-p (not (null dr))
                :dirty-structural-p (asql-db-dirty-structural-p db)))
        snap)))

(defun %restore-stmt-rollback-snapshot (db rec)
  "Restore a snapshot captured by %TAKE-STMT-ROLLBACK-SNAPSHOT.
For shared session views, restores main tables/indexes in place (preserving
the shared hash-table identity so autocommit views stay attached to SHARED and
rolled-back rows are not left visible in SHARED), restores temp catalogs, and
preserves un-detached session pointers and conservative dirty state."
  (if (and (consp rec) (eq (first rec) :shared-stmt-snap))
      (let ((snap (second rec)))
        (restore-snapshot-in-place db snap)
        (let ((old-temps (asql-db-temp-tables db))
              (new-temps (make-hash-table :test 'equal))
              (snap-temps (snapshot-temp-tables snap)))
          (when snap-temps
            (maphash (lambda (k src)
                       (let* ((live (and old-temps (gethash k old-temps)))
                              (merged-seqs (if live
                                               (%merge-serial-seqs
                                                (asql-table-columns src)
                                                (asql-table-serial-seqs src)
                                                (asql-table-serial-seqs live)
                                                (asql-table-serial-seqs-retired live)
                                                (asql-table-serial-seqs-retired src)
                                                src live)
                                               (%copy-serial-seqs
                                                (asql-table-serial-seqs src)))))
                         (setf (gethash k new-temps)
                               (%clone-table-cow
                                src
                                :serial-seqs merged-seqs
                                :serial-gen-next
                                (if live
                                    (max (asql-table-serial-gen-next src)
                                         (asql-table-serial-gen-next live))
                                    (asql-table-serial-gen-next src))))))
                     snap-temps))
          (setf (asql-db-temp-tables db) new-temps))
        (setf (asql-db-temp-indexes db) (copy-hash-shallow (snapshot-temp-indexes snap))
              (asql-db-temp-views db) (copy-hash-shallow (snapshot-temp-views snap))
              (asql-db-temp-autoinc db) (copy-hash-shallow (snapshot-temp-autoinc snap))
              (asql-db-views db) (getf rec :views)
              (asql-db-autoinc db) (getf rec :autoinc)
              (asql-db-triggers db) (getf rec :triggers)
              (asql-db-dirty-tables db) (getf rec :dirty-tables)
              (asql-db-dirty-indexes db) (getf rec :dirty-indexes)
              (asql-db-dirty-structural-p db) (getf rec :dirty-structural-p))
        (if (getf rec :dirty-rows-present-p)
            (setf (asql-db-dirty-rows db) :overflow
                  (asql-db-dirty-rows-count db) 0)
            (setf (asql-db-dirty-rows db) nil
                  (asql-db-dirty-rows-count db) 0)))
      (restore-snapshot db rec))
  (values))

(defun %exec-insert-nnd-do-nothing (db tbl stmt params nnd-entries thunk)
  "Handle INSERT ... ON CONFLICT DO NOTHING when active UNIQUE NULLS NOT DISTINCT
constraints exist on TBL. Resolves each candidate row atomically against all
covered NND constraints, ordinary PK/UNIQUE constraints, and unique indexes
before reserving any key (preventing premature NND key reservation when a row
conflicts on another constraint)."
  (multiple-value-bind (covered uncovered cover-all-p cs-list ix-list)
      (%nnd-matching-do-nothing-entries db tbl stmt nnd-entries)
    (when (null covered)
      (return-from %exec-insert-nnd-do-nothing
        (let ((snap (%take-stmt-rollback-snapshot db))
              (txlog-len (length (asql-db-txlog db))))
          (%ensure-table-rows-owned tbl db)
          (handler-case
              (let ((res (funcall thunk stmt)))
                (let ((live-tbl (find-table-for-query db (asql.sql::stmt-insert-table stmt))))
                  (when live-tbl
                    (%validate-table-unique-nnd live-tbl uncovered)))
                res)
            (error (e)
              (%restore-stmt-rollback-snapshot db snap)
              (tx-log-truncate db txlog-len)
              (error e))))))
    (let* ((cols (asql-table-columns tbl))
           (cnames (table-col-names tbl))
           (existing-rows (asql-table-rows tbl))
           (stmt-idxs (resolve-insert-columns tbl (asql.sql::stmt-insert-columns stmt)))
           (cand-rows (insert-candidate-rows db stmt tbl stmt-idxs params))
           (nnd-sorted-sets nil)
           (check-specs nil)
           (kept nil))
      ;; 1. Covered NND constraints (NULL == :sql-null).
      (dolist (uc covered)
        (let ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) uc)))
          (when (every #'integerp idxs)
            (push (sort (copy-list idxs) #'<) nnd-sorted-sets)
            (let ((colls (mapcar (lambda (i) (colinfo-collation (aref cols i))) idxs))
                  (ht (make-hash-table :test 'equal)))
              (dolist (r existing-rows)
                (setf (gethash (%nnd-row-key r idxs colls) ht) t))
              (push (list :nnd idxs colls ht) check-specs)))))
      (dolist (uc uncovered)
        (let ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) uc)))
          (when (every #'integerp idxs)
            (push (sort (copy-list idxs) #'<) nnd-sorted-sets))))
      ;; 2. Covered ordinary PK / UNIQUE constraints (NULLs ignored).
      (dolist (cs (unique-constraint-columns tbl))
        (let ((sorted (sort (copy-list cs) #'<)))
          (when (and (not (member sorted nnd-sorted-sets :test #'equal))
                     (or cover-all-p (member sorted cs-list :test #'equal)))
            (let ((colls (mapcar (lambda (i) (colinfo-collation (aref cols i))) cs))
                  (ht (make-hash-table :test 'equal)))
              (dolist (r existing-rows)
                (let ((k (%nnd-ordinary-row-key r cs colls)))
                  (unless (eq k :null)
                    (setf (gethash k ht) t))))
              (push (list :ord cs colls ht) check-specs)))))
      ;; 3. Covered unique indexes (respecting partial predicates & expression keys).
      (dolist (ix (table-indexes db tbl))
        (when (and (asql-index-unique ix)
                   (or cover-all-p (member ix ix-list :test #'eq)))
          (let ((ht (make-hash-table :test 'equal)))
            (dolist (r existing-rows)
              (when (index-predicate-matches-p ix tbl r db params)
                (let ((k (index-eval-key-tuple ix tbl r db params)))
                  (unless (eq k :null)
                    (setf (gethash k ht) t)))))
            (push (list :idx ix nil ht) check-specs))))
      ;; 4. Check each candidate row atomically: only reserve keys for surviving rows.
      (dolist (r cand-rows)
        (let ((dup nil)
              (row-keys nil))
          (dolist (sp check-specs)
            (let* ((kind (first sp))
                   (k (ecase kind
                        (:nnd (%nnd-row-key r (second sp) (third sp)))
                        (:ord (%nnd-ordinary-row-key r (second sp) (third sp)))
                        (:idx (if (index-predicate-matches-p (second sp) tbl r db params)
                                  (index-eval-key-tuple (second sp) tbl r db params)
                                  :null)))))
              (when (and (not (eq k :null))
                         (nth-value 1 (gethash k (fourth sp))))
                (setq dup t)
                (return))
              (push (cons (fourth sp) k) row-keys)))
          (unless dup
            (dolist (hk row-keys)
              (unless (eq (cdr hk) :null)
                (setf (gethash (cdr hk) (car hk)) t)))
            (push r kept))))
      (setq kept (nreverse kept))
      (when (null kept)
        (let ((ret (asql.sql::stmt-insert-returning stmt)))
          (return-from %exec-insert-nnd-do-nothing
            (if ret
                (let* ((alias (or (asql.sql::stmt-insert-alias stmt)
                                  (asql.sql::stmt-insert-table stmt)))
                       (plan (returning-plan ret alias (table-col-name-vec tbl))))
                  (make-exec-result :columns (mapcar #'cdr plan)
                                    :rows nil
                                    :command-p t
                                    :tag "INSERT 0 0"))
                (make-exec-result :command-p t :tag "INSERT 0 0")))))
      (let* ((non-gen-idxs (loop for i below (length cols)
                                 unless (colinfo-generated-expr (aref cols i))
                                   collect i))
             (non-gen-names (mapcar (lambda (i) (colinfo-name (aref cols i))) non-gen-idxs))
             (lit-rows (mapcar (lambda (r)
                                 (mapcar (lambda (i) (%nnd-val->lit-expr (aref r i)))
                                         non-gen-idxs))
                               kept))
             (rewritten (asql.sql::copy-stmt-insert stmt))
             (snap (%take-stmt-rollback-snapshot db))
             (txlog-len (length (asql-db-txlog db))))
        (setf (asql.sql::stmt-insert-columns rewritten) non-gen-names
              (asql.sql::stmt-insert-rows rewritten) lit-rows
              (asql.sql::stmt-insert-query rewritten) nil
              (asql.sql::stmt-insert-default-values rewritten) nil)
        (%ensure-table-rows-owned tbl db)
        (handler-case
            (let ((res (funcall thunk rewritten)))
              (when uncovered
                (let ((live-tbl (find-table-for-query db (asql.sql::stmt-insert-table stmt))))
                  (when live-tbl
                    (%validate-table-unique-nnd live-tbl uncovered))))
              res)
          (error (e)
            (%restore-stmt-rollback-snapshot db snap)
            (tx-log-truncate db txlog-len)
            (error e)))))))

(defun %exec-with-unique-nnd-check (db tname thunk &optional stmt params)
  "Run DML THUNK with atomic rollback if any active UNIQUE NULLS NOT DISTINCT
constraint on TNAME is violated post-statement. For INSERT ... ON CONFLICT DO NOTHING,
suppresses rows colliding on covered NND constraints instead of raising 23505."
  (let ((nnd-ht (with-type-catalog-lock (gethash db *db-unique-nnd*))))
    (unless (and nnd-ht (> (hash-table-count nnd-ht) 0))
      (return-from %exec-with-unique-nnd-check (funcall thunk)))
    (let* ((tbl (and tname (find-table-for-query db tname)))
           (entries (and tbl (%unique-nnd-entries db tbl))))
      (unless entries
        (return-from %exec-with-unique-nnd-check (funcall thunk)))
      (when (and stmt (stmt-insert-p stmt)
                 (eq (asql.sql::stmt-insert-upsert-action stmt) :nothing)
                 (null (asql.sql::stmt-insert-extra-conflicts stmt)))
        (return-from %exec-with-unique-nnd-check
          (%exec-insert-nnd-do-nothing db tbl stmt params entries thunk)))
      (let ((snap (%take-stmt-rollback-snapshot db))
            (txlog-len (length (asql-db-txlog db))))
        (%ensure-table-rows-owned tbl db)
        (handler-case
            (let ((res (funcall thunk)))
              (let ((live-tbl (find-table-for-query db tname)))
                (when live-tbl
                  (%validate-table-unique-nnd live-tbl entries)))
              res)
          (error (e)
            (%restore-stmt-rollback-snapshot db snap)
            (tx-log-truncate db txlog-len)
            (error e)))))))

(defparameter *pg-valid-storage-modes* '("PLAIN" "EXTERNAL" "EXTENDED" "MAIN"))

(defun %normalize-storage-mode (mode)
  "Validate and normalize MODE to uppercase storage string in *PG-VALID-STORAGE-MODES*."
  (let ((raw (cond
               ((stringp mode) mode)
               ((and (symbolp mode) (not (null mode))) (symbol-name mode))
               (t (error 'sql-runtime-error :code "42601"
                         :message (format nil "invalid storage mode specification: ~S" mode))))))
    (let ((up (string-upcase raw)))
      (unless (member up *pg-valid-storage-modes* :test #'string=)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid storage type \"~A\"" (string-downcase raw))))
      up)))

(defun pg-column-storage (db tname cname)
  "Return the configured TOAST storage mode string for TNAME.CNAME on DB, or NIL."
  (let ((tbl (and db tname (find-table-for-query db tname))))
    (when (and tbl cname)
      (with-type-catalog-lock
        (let* ((ht (gethash db *db-col-storage*))
               (entries (and ht (gethash (%table-constraint-key db tbl) ht))))
          (cdr (assoc cname entries :test #'string=)))))))

(defun %col-storage-drop-column (db tbl cname)
  "Remove CNAME's stored TOAST storage metadata from TBL on DB."
  (when (and db tbl cname)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-col-storage*))
             (tkey (and ht (%table-constraint-key db tbl)))
             (entries (and ht (gethash tkey ht))))
        (when entries
          (let ((kept (remove cname entries :key #'car :test #'string=)))
            (if kept
                (setf (gethash tkey ht) kept)
                (remhash tkey ht))))))))

(defun %col-storage-rename-column (db tname old-col new-col)
  "Rename OLD-COL -> NEW-COL in TBL's stored TOAST storage metadata on DB."
  (let ((tbl (and db tname (find-table-for-query db tname))))
    (when (and tbl old-col new-col (not (string= old-col new-col)))
      (with-type-catalog-lock
        (let* ((ht (gethash db *db-col-storage*))
               (tkey (and ht (%table-constraint-key db tbl)))
               (entries (and ht (gethash tkey ht))))
          (when entries
            (let ((found (assoc old-col entries :test #'string=)))
              (when found
                (setf (gethash tkey ht)
                      (cons (cons new-col (cdr found))
                            (remove old-col entries :key #'car :test #'string=)))))))))))

(defun %ddl-side-rename-table (db old-tkey new-tkey)
  "Move side-table entries (*DB-COL-STORAGE*, *DB-UNIQUE-NND*, *DB-PG-POLICIES*,
and :table/:column/:policy entries in *DB-PG-COMMENTS*) from OLD-TKEY to NEW-TKEY."
  (when (and db old-tkey new-tkey (not (string= old-tkey new-tkey)))
    (with-type-catalog-lock
      (dolist (side (list *db-col-storage* *db-unique-nnd* *db-table-constraints*))
        (let ((ht (gethash db side)))
          (when ht
            (multiple-value-bind (val found) (gethash old-tkey ht)
              (when found
                (remhash old-tkey ht)
                (setf (gethash new-tkey ht) val))))))
      (let ((old-canon (%pg-w54-norm-ident-key old-tkey))
            (new-canon (%pg-w54-norm-ident-key new-tkey)))
        (when (and old-canon new-canon (not (string= old-canon new-canon)))
          (let ((udef-ht (%copy-unique-deferrable-ht (gethash db *db-unique-deferrable*))))
            (when udef-ht
              (multiple-value-bind (val found) (gethash old-canon udef-ht)
                (when found
                  (remhash old-canon udef-ht)
                  (setf (gethash new-canon udef-ht) val)
                  (setf (gethash db *db-unique-deferrable*) udef-ht)))))
          (let ((pol-ht (%copy-policies-ht (gethash db *db-pg-policies*))))
            (when pol-ht
              (multiple-value-bind (val found) (gethash old-canon pol-ht)
                (when found
                  (remhash old-canon pol-ht)
                  (setf (gethash new-canon pol-ht)
                        (mapcar (lambda (p)
                                  (let ((c (%copy-policy-def p)))
                                    (setf (pg-policy-def-table c) (copy-seq new-canon))
                                    c))
                                val))
                  (setf (gethash db *db-pg-policies*) pol-ht)))))
          (let ((cmt-ht (%copy-comments-ht (gethash db *db-pg-comments*))))
            (when cmt-ht
              (let ((changed nil)
                    (prefix (concatenate 'string old-canon "."))
                    (on-suffix (concatenate 'string " ON " old-canon))
                    (moves nil))
                (let ((old-tk (cons :table old-canon)))
                  (multiple-value-bind (v f) (gethash old-tk cmt-ht)
                    (when f
                      (push (list old-tk (cons :table new-canon) v) moves)
                      (setq changed t))))
                (maphash (lambda (k v)
                           (cond
                             ((and (eq (car k) :column)
                                   (stringp (cdr k))
                                   (> (length (cdr k)) (length prefix))
                                   (string= (cdr k) prefix :end1 (length prefix))
                                   (not (position #\. (cdr k) :start (length prefix))))
                              (let ((col (subseq (cdr k) (length prefix))))
                                (push (list k
                                            (cons :column (concatenate 'string new-canon "." col))
                                            v)
                                      moves)
                                (setq changed t)))
                             ((and (member (car k) '(:policy :constraint) :test #'eq)
                                   (stringp (cdr k))
                                   (> (length (cdr k)) (length on-suffix))
                                   (let ((start (- (length (cdr k)) (length on-suffix))))
                                     (string= (cdr k) on-suffix :start1 start)))
                              (let* ((start (- (length (cdr k)) (length on-suffix)))
                                     (pname (subseq (cdr k) 0 start)))
                                (push (list k
                                            (cons (car k) (concatenate 'string pname " ON " new-canon))
                                            v)
                                      moves)
                                (setq changed t)))))
                         cmt-ht)
                (when changed
                  (dolist (m moves)
                    (remhash (first m) cmt-ht))
                  (dolist (m moves)
                    (setf (gethash (second m) cmt-ht) (third m)))
                  (setf (gethash db *db-pg-comments*) cmt-ht))))))))
    (when (and (postgres-dialect-p) (fboundp 'pg-identity-rename-table))
      (funcall 'pg-identity-rename-table db old-tkey new-tkey))))

(defun exec-alter-column-set-storage (db tname cname mode)
  "ALTER TABLE tname ALTER [COLUMN] cname SET STORAGE mode.
Requires table (42P01), column (42703), and mode in PLAIN/EXTERNAL/EXTENDED/MAIN
case-insensitive (22023 invalid mode, 42601 malformed spec)."
  (%call-with-alter-multi-lock
   (lambda ()
     (let* ((tbl (require-table db tname))
            (pos (position cname (table-col-names tbl) :test #'string=)))
       (unless pos
         (error 'sql-runtime-error :code "42703"
                :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                                 cname tname)))
       (let ((norm (%normalize-storage-mode mode)))
         (with-type-catalog-lock
           (let* ((ht (or (gethash db *db-col-storage*)
                          (setf (gethash db *db-col-storage*)
                                (make-hash-table :test 'equal))))
                  (tkey (%table-constraint-key db tbl))
                  (entries (remove cname (gethash tkey ht) :key #'car :test #'string=)))
             (setf (gethash tkey ht) (cons (cons cname norm) entries))))
         (db-mark-table-dirty db tname)
         (db-mark-schema-dirty db)
         (make-exec-result :command-p t :tag "ALTER TABLE"))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL roles & authorization (Wave 52 S256)
;;;; ---------------------------------------------------------------------------

(defstruct pg-role-entry
  (name "" :type string)
  (superuser-p nil)
  (createdb-p nil)
  (createrole-p nil)
  (inherit-p t)
  (login-p nil)
  (replication-p nil)
  (bypassrls-p nil)
  (connlimit -1)
  (memberships nil))  ; immutable alist: ((member-name . admin-option-p) ...)

(defstruct pg-role-session-state
  (authenticated-user "postgres" :type string)
  (session-user "postgres" :type string)
  (current-role "postgres" :type string))

(defstruct pg-role-tx-state
  (catalog-snap nil)
  (session-snap nil)
  (savepoints nil))

(defvar *db-pg-roles* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(role-name -> PG-ROLE-ENTRY).")

(defvar *db-pg-role-session* (%make-weak-db-table)
  "Weak map ASQL-DB -> PG-ROLE-SESSION-STATE.")

(defvar *db-pg-role-tx-state* (%make-weak-db-table)
  "Weak map ASQL-DB -> PG-ROLE-TX-STATE.")

(defun %pg-make-default-superuser ()
  (make-pg-role-entry :name "postgres"
                      :superuser-p t
                      :createdb-p t
                      :createrole-p t
                      :inherit-p t
                      :login-p t
                      :replication-p t
                      :bypassrls-p t
                      :connlimit -1))

(defun %pg-roles-ensure-ht-locked (db)
  "Return DB's role hash-table (seeded with superuser \"postgres\").
Caller must hold *DB-TYPE-CATALOG-LOCK*."
  (or (gethash db *db-pg-roles*)
      (let ((ht (make-hash-table :test 'equal)))
        (setf (gethash "postgres" ht) (%pg-make-default-superuser))
        (setf (gethash db *db-pg-roles*) ht)
        ht)))

(defun %pg-role-session-ensure-locked (db)
  "Return DB's PG-ROLE-SESSION-STATE (defaulting to \"postgres\").
Caller must hold *DB-TYPE-CATALOG-LOCK*."
  (or (gethash db *db-pg-role-session*)
      (setf (gethash db *db-pg-role-session*)
            (make-pg-role-session-state))))

(defun %copy-role-catalog-ht (ht)
  (when ht
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v) (setf (gethash k copy) (copy-pg-role-entry v))) ht)
      copy)))

(defun %pg-role-tx-begin (db)
  (when db
    (with-type-catalog-lock
      (let ((cat (%copy-role-catalog-ht (gethash db *db-pg-roles*)))
            (sess (let ((s (gethash db *db-pg-role-session*)))
                    (when s (copy-pg-role-session-state s)))))
        (setf (gethash db *db-pg-role-tx-state*)
              (make-pg-role-tx-state :catalog-snap cat :session-snap sess))))))

(defun %pg-role-tx-commit (db)
  (when db
    (with-type-catalog-lock
      (remhash db *db-pg-role-tx-state*))))

(defun %pg-role-tx-rollback (db)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-role-tx-state*)))
        (when st
          (if (pg-role-tx-state-catalog-snap st)
              (setf (gethash db *db-pg-roles*)
                    (%copy-role-catalog-ht (pg-role-tx-state-catalog-snap st)))
              (remhash db *db-pg-roles*))
          (if (pg-role-tx-state-session-snap st)
              (setf (gethash db *db-pg-role-session*)
                    (copy-pg-role-session-state (pg-role-tx-state-session-snap st)))
              (remhash db *db-pg-role-session*)))
        (remhash db *db-pg-role-tx-state*)))))

(defun %pg-role-tx-savepoint (db name)
  (when db
    (with-type-catalog-lock
      (let* ((cat (%copy-role-catalog-ht (gethash db *db-pg-roles*)))
             (sess (let ((s (gethash db *db-pg-role-session*)))
                     (when s (copy-pg-role-session-state s))))
             (st (or (gethash db *db-pg-role-tx-state*)
                     (setf (gethash db *db-pg-role-tx-state*)
                           (make-pg-role-tx-state :catalog-snap cat :session-snap sess)))))
        (push (cons name (cons cat sess)) (pg-role-tx-state-savepoints st))))))

(defun %pg-role-tx-release (db name)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-role-tx-state*)))
        (when st
          (let ((tail (member name (pg-role-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (setf (pg-role-tx-state-savepoints st) (cdr tail)))))))))

(defun %pg-role-tx-rollback-to (db name)
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-role-tx-state*)))
        (when st
          (let ((tail (member name (pg-role-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (let ((snap (cdar tail)))
                (setf (pg-role-tx-state-savepoints st) tail)
                (if (car snap)
                    (setf (gethash db *db-pg-roles*) (%copy-role-catalog-ht (car snap)))
                    (remhash db *db-pg-roles*))
                (if (cdr snap)
                    (setf (gethash db *db-pg-role-session*)
                          (copy-pg-role-session-state (cdr snap)))
                    (remhash db *db-pg-role-session*))))))))))

(defun pg-current-role (db)
  "Return the active CURRENT_ROLE / CURRENT_USER name on DB (default \"postgres\")."
  (if (null db)
      "postgres"
      (with-type-catalog-lock
        (let ((s (gethash db *db-pg-role-session*)))
          (if s (pg-role-session-state-current-role s) "postgres")))))

(defun pg-session-user (db)
  "Return the active SESSION_USER name on DB (default \"postgres\")."
  (if (null db)
      "postgres"
      (with-type-catalog-lock
        (let ((s (gethash db *db-pg-role-session*)))
          (if s (pg-role-session-state-session-user s) "postgres")))))

(defun pg-lookup-role (db name)
  "Return a copy of PG-ROLE-ENTRY for exact NAME on DB, or NIL."
  (when (and db (stringp name))
    (with-type-catalog-lock
      (let* ((ht (%pg-roles-ensure-ht-locked db))
             (entry (gethash name ht)))
        (when entry (copy-pg-role-entry entry))))))

(defun pg-role-exists-p (db name)
  "True when role NAME exists in DB's role catalog."
  (not (null (pg-lookup-role db name))))

(defun pg-list-roles (db)
  "Return sorted list of all role names in DB's role catalog."
  (when db
    (with-type-catalog-lock
      (let ((ht (%pg-roles-ensure-ht-locked db))
            (names nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k names)) ht)
        (sort names #'string<)))))

(defun %pg-role-opt-key (raw)
  (cond
    ((keywordp raw) (string-downcase (symbol-name raw)))
    ((symbolp raw) (string-downcase (symbol-name raw)))
    ((stringp raw) (string-downcase raw))
    (t (error 'sql-runtime-error :code "42601"
              :message (format nil "invalid role option key: ~S" raw)))))

(defun %role-set-membership-locked (ht target-name member-name admin-p set-p)
  "Grant MEMBER-NAME membership in TARGET-NAME (upgrading ADMIN-P and SET-P with OR).
Entries are immutable lists (member-name admin-p set-p).
Replaces TARGET-NAME's entry with a fresh copy and fresh list spine so
%COPY-ROLE-CATALOG-HT snapshots stay immutable. Caller holds *DB-TYPE-CATALOG-LOCK*."
  (let ((target (gethash target-name ht)))
    (when target
      (let* ((old-m (pg-role-entry-memberships target))
             (existing (assoc member-name old-m :test #'string=))
             (eff-admin (or (and existing (second existing)) (not (null admin-p))))
             (eff-set (or (and existing (third existing)) (not (null set-p))))
             (new-m (cons (list member-name eff-admin eff-set)
                          (remove member-name old-m :key #'first :test #'string=)))
             (new-entry (copy-pg-role-entry target)))
        (setf (pg-role-entry-memberships new-entry) new-m
              (gethash target-name ht) new-entry)))))

(defun %role-is-member-p-locked (ht member target &optional require-set-p)
  "True when MEMBER equals TARGET or is directly/transitively a member of TARGET.
When REQUIRE-SET-P is true (for SET ROLE), only follows edges where SET-P is true.
Cycle-safe. Caller holds *DB-TYPE-CATALOG-LOCK*."
  (when (and (stringp member) (stringp target))
    (when (string= member target)
      (return-from %role-is-member-p-locked t))
    (let ((visited (make-hash-table :test 'equal))
          (queue (list target)))
      (setf (gethash target visited) t)
      (loop while queue do
        (let* ((cur (pop queue))
               (entry (gethash cur ht)))
          (when entry
            (dolist (m (pg-role-entry-memberships entry))
              (when (or (not require-set-p) (third m))
                (let ((mn (first m)))
                  (when (string= mn member)
                    (return-from %role-is-member-p-locked t))
                  (unless (gethash mn visited)
                    (setf (gethash mn visited) t)
                    (push mn queue))))))))))
  nil)

(defun %role-has-admin-p-locked (ht role target)
  "True when ROLE is superuser or holds ADMIN OPTION directly/transitively on TARGET.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (let ((caller (gethash role ht)))
    (when (and caller (pg-role-entry-superuser-p caller))
      (return-from %role-has-admin-p-locked t))
    (let ((target-entry (gethash target ht)))
      (when target-entry
        (dolist (m (pg-role-entry-memberships target-entry))
          (when (and (second m) (%role-is-member-p-locked ht role (first m) t))
            (return-from %role-has-admin-p-locked t))))))
  nil)

(defun %role-prune-memberships-locked (ht dropped-names)
  "Remove every name in DROPPED-NAMES from remaining roles' memberships immutably.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (when dropped-names
    (let ((updates nil))
      (maphash (lambda (k entry)
                 (let ((old-m (pg-role-entry-memberships entry)))
                   (when (some (lambda (m) (member (first m) dropped-names :test #'string=))
                               old-m)
                     (let ((ne (copy-pg-role-entry entry)))
                       (setf (pg-role-entry-memberships ne)
                             (remove-if (lambda (m)
                                          (member (first m) dropped-names :test #'string=))
                                        old-m))
                       (push (cons k ne) updates)))))
               ht)
      (dolist (u updates)
        (setf (gethash (car u) ht) (cdr u))))))

(defun pg-role-members (db name)
  "Return a copy of the membership list ((member admin-p set-p) ...) for role NAME on DB."
  (when (and db (stringp name))
    (with-type-catalog-lock
      (let* ((ht (%pg-roles-ensure-ht-locked db))
             (entry (gethash name ht)))
        (when entry (mapcar #'copy-list (pg-role-entry-memberships entry)))))))

(defun pg-role-admin-p (db role target)
  "True when ROLE is superuser or holds ADMIN OPTION on TARGET on DB."
  (when (and db (stringp role) (stringp target))
    (with-type-catalog-lock
      (%role-has-admin-p-locked (%pg-roles-ensure-ht-locked db) role target))))

(defun %parse-pg-role-options (name options)
  "Parse CREATE ROLE OPTIONS (alist, plist, or keyword flag list) into
(VALUES entry in-role-names member-names admin-names).
Rejects malformed, conflicting/redundant, or unknown options (42601)
and invalid option values (22023)."
  (let ((entry (make-pg-role-entry :name name))
        (in-role-names nil)
        (member-names nil)
        (admin-names nil)
        (seen nil))
    (labels ((mark-seen (slot)
             (when (member slot seen :test #'eq)
               (error 'sql-runtime-error :code "42601"
                      :message "conflicting or redundant options"))
             (push slot seen))
           (apply-opt (raw-key val)
             (let ((k (%pg-role-opt-key raw-key)))
               (cond
                 ((string= k "superuser")
                  (mark-seen :superuser)
                  (setf (pg-role-entry-superuser-p entry) (not (null val))))
                 ((string= k "nosuperuser")
                  (mark-seen :superuser)
                  (setf (pg-role-entry-superuser-p entry) nil))
                 ((string= k "createdb")
                  (mark-seen :createdb)
                  (setf (pg-role-entry-createdb-p entry) (not (null val))))
                 ((string= k "nocreatedb")
                  (mark-seen :createdb)
                  (setf (pg-role-entry-createdb-p entry) nil))
                 ((string= k "createrole")
                  (mark-seen :createrole)
                  (setf (pg-role-entry-createrole-p entry) (not (null val))))
                 ((string= k "nocreaterole")
                  (mark-seen :createrole)
                  (setf (pg-role-entry-createrole-p entry) nil))
                 ((string= k "inherit")
                  (mark-seen :inherit)
                  (setf (pg-role-entry-inherit-p entry) (not (null val))))
                 ((string= k "noinherit")
                  (mark-seen :inherit)
                  (setf (pg-role-entry-inherit-p entry) nil))
                 ((string= k "login")
                  (mark-seen :login)
                  (setf (pg-role-entry-login-p entry) (not (null val))))
                 ((string= k "nologin")
                  (mark-seen :login)
                  (setf (pg-role-entry-login-p entry) nil))
                 ((string= k "replication")
                  (mark-seen :replication)
                  (setf (pg-role-entry-replication-p entry) (not (null val))))
                 ((string= k "noreplication")
                  (mark-seen :replication)
                  (setf (pg-role-entry-replication-p entry) nil))
                 ((string= k "bypassrls")
                  (mark-seen :bypassrls)
                  (setf (pg-role-entry-bypassrls-p entry) (not (null val))))
                 ((string= k "nobypassrls")
                  (mark-seen :bypassrls)
                  (setf (pg-role-entry-bypassrls-p entry) nil))
                 ((or (string= k "connection-limit") (string= k "connlimit"))
                  (mark-seen :connlimit)
                  (unless (and (integerp val) (>= val -1))
                    (error 'sql-runtime-error :code "22023"
                           :message (format nil "invalid connection limit: ~S" val)))
                  (setf (pg-role-entry-connlimit entry) val))
                 ((string= k "password")
                  (mark-seen :password)
                  (unless (or (null val) (stringp val))
                    (error 'sql-runtime-error :code "22023"
                           :message "password must be a string or NULL")))
                 ((string= k "valid-until")
                  (mark-seen :valid-until)
                  (unless (or (null val) (stringp val))
                    (error 'sql-runtime-error :code "22023"
                           :message "VALID UNTIL must be a string")))
                 ((string= k "sysid")
                  (mark-seen :sysid)
                  (unless (integerp val)
                    (error 'sql-runtime-error :code "22023"
                           :message (format nil "invalid sysid: ~S" val))))
                 ((member k '("in-role" "role" "admin" "user") :test #'string=)
                  (mark-seen (intern (string-upcase k) :keyword))
                  (unless (or (stringp val)
                              (and (%drop-schema-proper-list-p val)
                                   (every #'stringp val)))
                    (error 'sql-runtime-error :code "22023"
                           :message (format nil "invalid ~A option value" k)))
                  (let ((lst (if (stringp val) (list val) (copy-list val))))
                    (cond
                      ((string= k "in-role")
                       (setq in-role-names (append in-role-names lst)))
                      ((string= k "admin")
                       (setq admin-names (append admin-names lst)))
                      (t
                       (setq member-names (append member-names lst))))))
                 (t
                  (error 'sql-runtime-error :code "42601"
                         :message (format nil "unrecognized role option: ~S" raw-key)))))))
      (when options
        (unless (%drop-schema-proper-list-p options)
          (error 'sql-runtime-error :code "42601"
                 :message "CREATE ROLE options must be a proper list"))
        (cond
          ((consp (car options))
           (dolist (pair options)
             (unless (consp pair)
               (error 'sql-runtime-error :code "42601"
                      :message "malformed CREATE ROLE option entry"))
             (apply-opt (car pair) (cdr pair))))
          (t
           (let ((bool-keys '("superuser" "createdb" "createrole" "inherit"
                              "login" "replication" "bypassrls"))
                 (neg-keys '("nosuperuser" "nocreatedb" "nocreaterole" "noinherit"
                             "nologin" "noreplication" "nobypassrls"))
                 (val-keys '("connection-limit" "connlimit" "password"
                             "valid-until" "sysid" "in-role" "role" "admin" "user"))
                 (cur options))
             (loop while cur do
               (let* ((raw-k (pop cur))
                      (k (%pg-role-opt-key raw-k)))
                 (cond
                   ((member k val-keys :test #'string=)
                    (unless cur
                      (error 'sql-runtime-error :code "42601"
                             :message (format nil "role option ~S requires a value" raw-k)))
                    (apply-opt raw-k (pop cur)))
                   ((member k neg-keys :test #'string=)
                    (if (and cur (or (eq (car cur) t) (eq (car cur) nil)))
                        (apply-opt raw-k (pop cur))
                        (apply-opt raw-k nil)))
                   ((member k bool-keys :test #'string=)
                    (if (and cur (or (eq (car cur) t) (eq (car cur) nil)))
                        (apply-opt raw-k (pop cur))
                        (apply-opt raw-k t)))
                   (t
                    (error 'sql-runtime-error :code "42601"
                           :message (format nil "unrecognized role option: ~S" raw-k)))))))))))
    (values entry in-role-names member-names admin-names)))

(defun exec-create-role (db stmt)
  "Execute PostgreSQL CREATE ROLE / CREATE USER.
Rejects duplicate role (42710), missing membership target (42704),
attribute escalation / unprivileged caller (42501), malformed options (42601/22023).
Matches PG 17.12: non-superuser CREATEROLE receives automatic ADMIN OPTION on
the newly created role."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE ROLE is only supported in PostgreSQL dialect"))
  (let ((name (asql.sql::stmt-create-role-name stmt))
        (options (asql.sql::stmt-create-role-options stmt)))
    (unless (and (stringp name) (> (length name) 0))
      (error 'sql-runtime-error :code "42601"
             :message "CREATE ROLE requires a non-empty role name"))
    (multiple-value-bind (entry in-role-names member-names admin-names)
        (%parse-pg-role-options name options)
      (with-type-catalog-lock
        (let* ((ht (%pg-roles-ensure-ht-locked db))
               (sess (%pg-role-session-ensure-locked db))
               (cur-role (pg-role-session-state-current-role sess))
               (caller (gethash cur-role ht))
               (caller-super-p (and caller (pg-role-entry-superuser-p caller)))
               (caller-createrole-p (and caller (pg-role-entry-createrole-p caller)))
               (caller-createdb-p (and caller (pg-role-entry-createdb-p caller)))
               (caller-replication-p (and caller (pg-role-entry-replication-p caller)))
               (caller-bypassrls-p (and caller (pg-role-entry-bypassrls-p caller))))
          (unless (or caller-super-p caller-createrole-p)
            (error 'sql-runtime-error :code "42501"
                   :message "permission denied to create role"))
          (when (and (not caller-super-p)
                     (pg-role-entry-superuser-p entry))
            (error 'sql-runtime-error :code "42501"
                   :message "permission denied to create role"))
          (when (and (not caller-super-p)
                     (pg-role-entry-createdb-p entry)
                     (not caller-createdb-p))
            (error 'sql-runtime-error :code "42501"
                   :message "permission denied to create role"))
          (when (and (not caller-super-p)
                     (pg-role-entry-replication-p entry)
                     (not caller-replication-p))
            (error 'sql-runtime-error :code "42501"
                   :message "permission denied to create role"))
          (when (and (not caller-super-p)
                     (pg-role-entry-bypassrls-p entry)
                     (not caller-bypassrls-p))
            (error 'sql-runtime-error :code "42501"
                   :message "permission denied to create role"))
          (when (nth-value 1 (gethash name ht))
            (error 'sql-runtime-error :code "42710"
                   :message (format nil "role \"~A\" already exists" name)))
          ;; Validate all referenced membership roles exist atomically before mutating.
          (dolist (ref (append in-role-names member-names admin-names))
            (unless (gethash ref ht)
              (error 'sql-runtime-error :code "42704"
                     :message (format nil "role \"~A\" does not exist" ref))))
          ;; Non-superuser callers must hold ADMIN OPTION on every IN ROLE target
          ;; and may never grant membership in a superuser role (PG 17: 42501).
          (unless caller-super-p
            (dolist (g in-role-names)
              (let ((g-entry (gethash g ht)))
                (when (or (pg-role-entry-superuser-p g-entry)
                          (not (%role-has-admin-p-locked ht cur-role g)))
                  (error 'sql-runtime-error :code "42501"
                         :message (format nil "permission denied to grant role \"~A\"" g))))))
          ;; Reject circular role memberships (PG 17: 0LP01).
          (dolist (g in-role-names)
            (dolist (m (append member-names admin-names))
              (when (%role-is-member-p-locked ht g m nil)
                (error 'sql-runtime-error :code "0LP01"
                       :message (format nil "role \"~A\" is a member of role \"~A\"" name g)))))
          (setf (gethash name ht) entry)
          ;; Non-superuser creator automatically holds ADMIN OPTION with SET FALSE (PG 17).
          (unless caller-super-p
            (%role-set-membership-locked ht name cur-role t nil))
          (dolist (g in-role-names)
            (%role-set-membership-locked ht g name nil t))
          (dolist (m member-names)
            (%role-set-membership-locked ht name m nil t))
          (dolist (m admin-names)
            (%role-set-membership-locked ht name m t t))))
      (make-exec-result :command-p t :tag "CREATE ROLE"))))

(defun exec-drop-role (db stmt)
  "Execute PostgreSQL DROP ROLE / DROP USER [IF EXISTS] name [, ...].
Validates all names atomically before deleting any role. Rejects missing roles
with 42704 (unless IF EXISTS), current/session/postgres role with 55006, and
unprivileged callers with 42501."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP ROLE is only supported in PostgreSQL dialect"))
  (let ((names (asql.sql::stmt-drop-role-names stmt))
        (if-exists (asql.sql::stmt-drop-role-if-exists stmt)))
    (unless (and (%drop-schema-proper-list-p names) (consp names)
                 (every (lambda (n) (and (stringp n) (> (length n) 0))) names))
      (error 'sql-runtime-error :code "42601"
             :message "DROP ROLE requires a non-empty list of role names"))
    (with-type-catalog-lock
      (let* ((ht (%pg-roles-ensure-ht-locked db))
             (sess (%pg-role-session-ensure-locked db))
             (cur-role (pg-role-session-state-current-role sess))
             (sess-user (pg-role-session-state-session-user sess))
             (auth-user (pg-role-session-state-authenticated-user sess))
             (caller (gethash cur-role ht))
             (caller-super-p (and caller (pg-role-entry-superuser-p caller)))
             (caller-createrole-p (and caller (pg-role-entry-createrole-p caller)))
             (to-drop nil))
        (unless (or caller-super-p caller-createrole-p)
          (error 'sql-runtime-error :code "42501"
                 :message "permission denied to drop role"))
        ;; Phase 1: validate every target atomically before mutating.
        (dolist (rname names)
          (let ((entry (gethash rname ht)))
            (cond
              ((null entry)
               (unless if-exists
                 (error 'sql-runtime-error :code "42704"
                        :message (format nil "role \"~A\" does not exist" rname))))
              ((string= rname cur-role)
               (error 'sql-runtime-error :code "55006"
                      :message "current user cannot be dropped"))
              ((string= rname sess-user)
               (error 'sql-runtime-error :code "55006"
                      :message "session user cannot be dropped"))
              ((or (string= rname auth-user) (string= rname "postgres"))
               (error 'sql-runtime-error :code "55006"
                      :message (format nil "role \"~A\" cannot be dropped" rname)))
              ((and (pg-role-entry-superuser-p entry) (not caller-super-p))
               (error 'sql-runtime-error :code "42501"
                      :message "must be superuser to drop superusers"))
              ((and (not caller-super-p)
                    (not (%role-has-admin-p-locked ht cur-role rname)))
               (error 'sql-runtime-error :code "42501"
                      :message (format nil "permission denied to drop role \"~A\"" rname)))
              (t
               (pushnew rname to-drop :test #'string=)))))
        ;; Reject dropping any role referenced by an active policy (PG 2BP01).
        (%pg-w55-check-role-policy-deps-locked db to-drop)
        ;; Phase 2: delete validated roles and prune stale memberships, ACLs, and role comments.
        (dolist (rname to-drop)
          (remhash rname ht))
        (%role-prune-memberships-locked ht to-drop)
        (%pg-w54-prune-role-acls-locked db to-drop)
        (%pg-w55-prune-role-comments-locked db to-drop)))
    (make-exec-result :command-p t :tag "DROP ROLE")))

(defun exec-set-role (db stmt)
  "Execute PostgreSQL SET ROLE / RESET ROLE / SET SESSION AUTHORIZATION /
RESET SESSION AUTHORIZATION.
Matches PG 17.12 SQLSTATEs: missing role 22023, permission denied 42501,
invalid syntax/kind 42601."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "SET ROLE is only supported in PostgreSQL dialect"))
  (let ((name (asql.sql::stmt-set-role-name stmt))
        (kind (asql.sql::stmt-set-role-kind stmt))
        (reset-p (asql.sql::stmt-set-role-reset-p stmt)))
    (unless (member kind '(:role :session-authorization) :test #'eq)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "invalid SET ROLE kind: ~S" kind)))
    (with-type-catalog-lock
      (let* ((ht (%pg-roles-ensure-ht-locked db))
             (sess (%pg-role-session-ensure-locked db))
             (sess-user (pg-role-session-state-session-user sess))
             (auth-user (pg-role-session-state-authenticated-user sess))
             (sess-entry (gethash sess-user ht))
             (sess-super-p (and sess-entry (pg-role-entry-superuser-p sess-entry)))
             (auth-entry (gethash auth-user ht))
             (auth-super-p (and auth-entry (pg-role-entry-superuser-p auth-entry))))
        (ecase kind
          (:role
           (cond
             ((or reset-p
                  (null name)
                  (eq name :none)
                  (and (stringp name) (string-equal name "NONE")))
              (setf (pg-role-session-state-current-role sess) sess-user)
              (make-exec-result :command-p t :tag (if reset-p "RESET" "SET")))
             ((eq name :default)
              (error 'sql-runtime-error :code "42601"
                     :message "syntax error at or near \"DEFAULT\""))
             ((not (and (stringp name) (> (length name) 0)))
              (error 'sql-runtime-error :code "42601"
                     :message "SET ROLE requires a role name or NONE"))
             ((null (gethash name ht))
              (error 'sql-runtime-error :code "22023"
                     :message (format nil "role \"~A\" does not exist" name)))
             ((not (or sess-super-p
                       (%role-is-member-p-locked ht sess-user name t)))
              (error 'sql-runtime-error :code "42501"
                     :message (format nil "permission denied to set role \"~A\"" name)))
             (t
              (setf (pg-role-session-state-current-role sess) name)
              (make-exec-result :command-p t :tag "SET"))))
          (:session-authorization
           (cond
             ((or reset-p
                  (null name)
                  (eq name :default)
                  (and (stringp name) (string-equal name "DEFAULT")))
              (setf (pg-role-session-state-session-user sess) auth-user
                    (pg-role-session-state-current-role sess) auth-user)
              (make-exec-result :command-p t :tag (if reset-p "RESET" "SET")))
             ((eq name :none)
              (error 'sql-runtime-error :code "22023"
                     :message "role \"none\" does not exist"))
             ((not (and (stringp name) (> (length name) 0)))
              (error 'sql-runtime-error :code "42601"
                     :message "SET SESSION AUTHORIZATION requires a role name or DEFAULT"))
             ((null (gethash name ht))
              (error 'sql-runtime-error :code "22023"
                     :message (format nil "role \"~A\" does not exist" name)))
             ((not (or auth-super-p (string= name auth-user)))
              (error 'sql-runtime-error :code "42501"
                     :message "permission denied to set session authorization"))
              (t
               (setf (pg-role-session-state-session-user sess) name
                     (pg-role-session-state-current-role sess) name)
               (make-exec-result :command-p t :tag "SET")))))))))

;;;; ---------------------------------------------------------------------------
;;;; Wave 54 S264: GRANT/REVOKE, CREATE AGGREGATE, CREATE/DROP RULE, CREATE CAST
;;;; ---------------------------------------------------------------------------

(defun %pg-w54-norm-ident-key (raw)
  "Trim RAW, fold schema prefix to lowercase, strip public./main. prefix,
and map temp. -> pg_temp.  Returns canonical lowercase string or NIL."
  (when (and (stringp raw) (> (length (pg-trim-ws raw)) 0))
    (multiple-value-bind (sc base) (db-schema-qualifier (pg-trim-ws raw))
      (let ((sc-lc (and sc (string-downcase (pg-trim-ws sc))))
            (b-lc (string-downcase (pg-trim-ws base))))
        (when (> (length b-lc) 0)
          (cond
            ((or (null sc-lc) (string= sc-lc "public") (string= sc-lc "main"))
             b-lc)
            ((or (string= sc-lc "temp") (string= sc-lc "pg_temp"))
             (concatenate 'string "pg_temp." b-lc))
            (t
             (concatenate 'string sc-lc "." b-lc))))))))

(defun %pg-w54-norm-kw (raw allowed err-msg)
  "Normalize keyword/string RAW to one of ALLOWED keywords, or signal 42601."
  (let* ((s (cond ((symbolp raw) (string-downcase (symbol-name raw)))
                  ((stringp raw) (string-downcase (pg-trim-ws raw)))
                  (t nil)))
         (kw (and s (> (length s) 0) (find s allowed :key (lambda (k) (string-downcase (symbol-name k))) :test #'string=))))
    (unless kw
      (error 'sql-runtime-error :code "42601" :message err-msg))
    kw))

(defun %pg-w54-snapshot-acls (db)
  (with-type-catalog-lock
    (%copy-acl-ht (gethash db *db-pg-acls*))))

(defun %pg-w54-restore-acls (db snap)
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-pg-acls*) (%copy-acl-ht snap))
        (remhash db *db-pg-acls*))))

(defun %pg-w54-snapshot-rules (db)
  (with-type-catalog-lock
    (%copy-rules-ht (gethash db *db-pg-rules*))))

(defun %pg-w54-restore-rules (db snap)
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-pg-rules*) (%copy-rules-ht snap))
        (remhash db *db-pg-rules*))))

(defun %pg-w55-snapshot-policies (db)
  (with-type-catalog-lock
    (%copy-policies-ht (gethash db *db-pg-policies*))))

(defun %pg-w55-restore-policies (db snap)
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-pg-policies*) (%copy-policies-ht snap))
        (remhash db *db-pg-policies*))))

(defun %pg-w55-snapshot-comments (db)
  (with-type-catalog-lock
    (%copy-comments-ht (gethash db *db-pg-comments*))))

(defun %pg-w55-restore-comments (db snap)
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-pg-comments*) (%copy-comments-ht snap))
        (remhash db *db-pg-comments*))))

(defun %pg-w55-rel-comment-key-p (k obj-kind canon prefix)
  (let ((ok (car k))
        (nm (cdr k)))
    (or (and (eq ok obj-kind) (stringp nm) (string= nm canon))
        (and (member obj-kind '(:table :view) :test #'eq)
             (eq ok :column)
             (stringp nm)
             (> (length nm) (length prefix))
             (string= nm prefix :end1 (length prefix))
             (not (position #\. nm :start (length prefix))))
        (and (eq obj-kind :table)
             (member ok '(:policy :constraint) :test #'eq)
             (stringp nm)
             (let ((on-suffix (concatenate 'string " ON " canon)))
               (and (> (length nm) (length on-suffix))
                    (string= nm on-suffix
                             :start1 (- (length nm) (length on-suffix)))))))))

(defun %pg-w55-check-role-policy-deps-locked (db to-drop)
  "Signal 2BP01 if any role in TO-DROP is referenced by an active policy on DB.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (when (and db to-drop)
    (let ((pol-ht (gethash db *db-pg-policies*)))
      (when pol-ht
        (maphash (lambda (tkey entries)
                   (declare (ignore tkey))
                   (dolist (p entries)
                     (dolist (r (pg-policy-def-roles p))
                       (when (member r to-drop :test #'string=)
                         (error 'sql-runtime-error :code "2BP01"
                                :message (format nil "role \"~A\" cannot be dropped because some objects depend on it"
                                                 r))))))
                 pol-ht)))))

(defun %pg-w55-prune-role-comments-locked (db dropped-roles)
  "Remove :role comments for any role in DROPPED-ROLES (copy-on-write).
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (when (and db dropped-roles)
    (let ((cur (gethash db *db-pg-comments*)))
      (when cur
        (let ((dead nil))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (when (and (eq (car k) :role)
                                (stringp (cdr k))
                                (member (cdr k) dropped-roles :test #'string=))
                       (push k dead)))
                   cur)
          (when dead
            (let ((ht (%copy-comments-ht cur)))
              (dolist (k dead) (remhash k ht))
              (if (> (hash-table-count ht) 0)
                  (setf (gethash db *db-pg-comments*) ht)
                  (remhash db *db-pg-comments*)))))))))

(defun %pg-w55-comment-drop-column (db tbl cname)
  "Remove CNAME's :column comment from TBL on DB (copy-on-write)."
  (when (and db tbl (stringp cname) (> (length (pg-trim-ws cname)) 0))
    (let ((tcanon (%pg-w54-norm-ident-key (%table-constraint-key db tbl))))
      (when tcanon
        (let ((ckey (cons :column
                          (concatenate 'string tcanon "."
                                       (string-downcase (pg-trim-ws cname))))))
          (with-type-catalog-lock
            (let ((cur (gethash db *db-pg-comments*)))
              (when (and cur (nth-value 1 (gethash ckey cur)))
                (let ((ht (%copy-comments-ht cur)))
                  (remhash ckey ht)
                  (if (> (hash-table-count ht) 0)
                      (setf (gethash db *db-pg-comments*) ht)
                      (remhash db *db-pg-comments*)))))))))))

(defun %pg-w55-comment-rename-column (db tname old-col new-col)
  "Move OLD-COL -> NEW-COL :column comment for TNAME on DB (copy-on-write)."
  (let ((tbl (and db tname (find-table-for-query db tname))))
    (when (and tbl
               (stringp old-col) (> (length (pg-trim-ws old-col)) 0)
               (stringp new-col) (> (length (pg-trim-ws new-col)) 0))
      (let* ((tcanon (%pg-w54-norm-ident-key (%table-constraint-key db tbl)))
             (old-lc (string-downcase (pg-trim-ws old-col)))
             (new-lc (string-downcase (pg-trim-ws new-col))))
        (when (and tcanon (not (string= old-lc new-lc)))
          (let ((old-key (cons :column (concatenate 'string tcanon "." old-lc)))
                (new-key (cons :column (concatenate 'string tcanon "." new-lc))))
            (with-type-catalog-lock
              (let ((cur (gethash db *db-pg-comments*)))
                (when cur
                  (multiple-value-bind (v f) (gethash old-key cur)
                    (when f
                      (let ((ht (%copy-comments-ht cur)))
                        (remhash old-key ht)
                        (setf (gethash new-key ht) (if (stringp v) (copy-seq v) v))
                        (setf (gethash db *db-pg-comments*) ht)))))))))))))

(defun %pg-w54-drop-rel-meta (db obj-kind raw-key)
  "Remove ACL, rule, policy, and comment metadata for OBJ-KIND/RAW-KEY from DB.
Returns a list of undo closures suitable for PUSH onto UNDO-OPS."
  (let ((canon (%pg-w54-norm-ident-key raw-key))
        (undos nil))
    (when (and db canon)
      (let ((acl-key (cons obj-kind canon)))
        (multiple-value-bind (av af)
            (with-type-catalog-lock
              (let ((ht (gethash db *db-pg-acls*)))
                (if ht
                    (multiple-value-bind (v f) (gethash acl-key ht)
                      (when f (remhash acl-key ht))
                      (values (when f (mapcar #'copy-pg-acl-entry v)) f))
                    (values nil nil))))
          (when af
            (push (lambda ()
                    (with-type-catalog-lock
                      (let ((ht (or (gethash db *db-pg-acls*)
                                    (setf (gethash db *db-pg-acls*)
                                          (make-hash-table :test 'equal)))))
                        (setf (gethash acl-key ht) (mapcar #'copy-pg-acl-entry av)))))
                  undos))))
      (multiple-value-bind (rv rf)
          (with-type-catalog-lock
            (let ((ht (gethash db *db-pg-rules*)))
              (if ht
                  (multiple-value-bind (v f) (gethash canon ht)
                    (when f (remhash canon ht))
                    (values (when f (mapcar #'%copy-rule-def v)) f))
                  (values nil nil))))
        (when rf
          (push (lambda ()
                  (with-type-catalog-lock
                    (let ((ht (or (gethash db *db-pg-rules*)
                                  (setf (gethash db *db-pg-rules*)
                                        (make-hash-table :test 'equal)))))
                      (setf (gethash canon ht) (mapcar #'%copy-rule-def rv)))))
                undos)))
      (when (eq obj-kind :table)
        (multiple-value-bind (pv pf)
            (with-type-catalog-lock
              (let ((ht (%copy-policies-ht (gethash db *db-pg-policies*))))
                (if ht
                    (multiple-value-bind (v f) (gethash canon ht)
                      (when f
                        (remhash canon ht)
                        (if (> (hash-table-count ht) 0)
                            (setf (gethash db *db-pg-policies*) ht)
                            (remhash db *db-pg-policies*)))
                      (values (when f (mapcar #'%copy-policy-def v)) f))
                    (values nil nil))))
          (when pf
            (push (lambda ()
                    (with-type-catalog-lock
                      (let ((ht (or (%copy-policies-ht (gethash db *db-pg-policies*))
                                    (make-hash-table :test 'equal))))
                        (setf (gethash canon ht) (mapcar #'%copy-policy-def pv))
                        (setf (gethash db *db-pg-policies*) ht))))
                  undos))))
      (let ((prefix (concatenate 'string canon "."))
            (removed-comments nil))
        (with-type-catalog-lock
          (let ((ht (%copy-comments-ht (gethash db *db-pg-comments*))))
            (when ht
              (maphash (lambda (k v)
                         (when (%pg-w55-rel-comment-key-p k obj-kind canon prefix)
                           (push (cons k v) removed-comments)))
                       ht)
              (when removed-comments
                (dolist (pair removed-comments)
                  (remhash (car pair) ht))
                (if (> (hash-table-count ht) 0)
                    (setf (gethash db *db-pg-comments*) ht)
                    (remhash db *db-pg-comments*))))))
        (when removed-comments
          (push (lambda ()
                  (with-type-catalog-lock
                    (let ((ht (or (%copy-comments-ht (gethash db *db-pg-comments*))
                                  (make-hash-table :test 'equal))))
                      (dolist (pair removed-comments)
                        (setf (gethash (cons (caar pair)
                                             (if (stringp (cdar pair))
                                                 (copy-seq (cdar pair))
                                                 (cdar pair)))
                                       ht)
                              (if (stringp (cdr pair))
                                  (copy-seq (cdr pair))
                                  (cdr pair))))
                      (setf (gethash db *db-pg-comments*) ht))))
                undos))))
    undos))

(defun %pg-w54-prune-role-acls-locked (db dropped-roles)
  "Remove all ACL entries granted to any role in DROPPED-ROLES (and :role ACL
keys for dropped roles).  Caller holds *DB-TYPE-CATALOG-LOCK*."
  (when (and db dropped-roles)
    (let ((ht (gethash db *db-pg-acls*)))
      (when ht
        (let ((dead-keys nil)
              (updates nil))
          (maphash (lambda (k entries)
                     (cond
                       ((and (eq (car k) :role)
                             (member (cdr k) dropped-roles :test #'string=))
                        (push k dead-keys))
                       (t
                        (let ((kept (remove-if (lambda (e)
                                                 (or (member (pg-acl-entry-grantee e)
                                                             dropped-roles :test #'string=)
                                                     (member (pg-acl-entry-grantor e)
                                                             dropped-roles :test #'string=)))
                                               entries)))
                          (when (/= (length kept) (length entries))
                            (if kept
                                (push (cons k kept) updates)
                                (push k dead-keys)))))))
                   ht)
          (dolist (k dead-keys) (remhash k ht))
          (dolist (u updates) (setf (gethash (car u) ht) (cdr u))))))))

(defun %pg-w54-key-in-any-schema-p (key schemas)
  (some (lambda (sc)
          (let ((dot (position #\. key)))
            (if dot
                (string= (subseq key 0 dot) sc)
                (string= sc "public"))))
        schemas))

(defun %pg-w54-prune-schema-meta (db schemas)
  "Remove ACL, rule, policy, and comment metadata belonging to any schema in SCHEMAS."
  (when (and db schemas)
    (with-type-catalog-lock
      (let ((acl-ht (gethash db *db-pg-acls*)))
        (when acl-ht
          (let ((dead nil))
            (maphash (lambda (k v)
                       (declare (ignore v))
                       (let ((ok (car k))
                             (nm (cdr k)))
                         (cond
                           ((and (eq ok :schema) (member nm schemas :test #'string=))
                            (push k dead))
                           ((and (member ok '(:table :view :sequence :function :procedure :routine :type :domain)
                                         :test #'eq)
                                 (%pg-w54-key-in-any-schema-p nm schemas))
                            (push k dead)))))
                     acl-ht)
            (dolist (k dead) (remhash k acl-ht)))))
      (let ((rule-ht (gethash db *db-pg-rules*)))
        (when rule-ht
          (let ((dead nil))
            (maphash (lambda (k v)
                       (declare (ignore v))
                       (when (%pg-w54-key-in-any-schema-p k schemas)
                         (push k dead)))
                     rule-ht)
            (dolist (k dead) (remhash k rule-ht)))))
      (let ((pol-ht (%copy-policies-ht (gethash db *db-pg-policies*))))
        (when pol-ht
          (let ((dead nil))
            (maphash (lambda (k v)
                       (declare (ignore v))
                       (when (%pg-w54-key-in-any-schema-p k schemas)
                         (push k dead)))
                     pol-ht)
            (when dead
              (dolist (k dead) (remhash k pol-ht))
              (if (> (hash-table-count pol-ht) 0)
                  (setf (gethash db *db-pg-policies*) pol-ht)
                  (remhash db *db-pg-policies*))))))
      (let ((enum-ht (%copy-enums-ht (gethash db *db-pg-enums*))))
        (when enum-ht
          (let ((dead nil))
            (maphash (lambda (k v)
                       (declare (ignore v))
                       (when (%pg-w54-key-in-any-schema-p k schemas)
                         (push k dead)))
                     enum-ht)
            (when dead
              (dolist (k dead) (remhash k enum-ht))
              (if (> (hash-table-count enum-ht) 0)
                  (setf (gethash db *db-pg-enums*) enum-ht)
                  (remhash db *db-pg-enums*))))))
      (let ((op-ht (%copy-operators-ht (gethash db *db-pg-operators*))))
        (when op-ht
          (let ((dead nil))
            (maphash (lambda (k v)
                       (declare (ignore v))
                       (when (and (consp k)
                                  (stringp (first k))
                                  (%pg-w54-key-in-any-schema-p (first k) schemas))
                         (push k dead)))
                     op-ht)
            (when dead
              (dolist (k dead) (remhash k op-ht))
              (if (> (hash-table-count op-ht) 0)
                  (setf (gethash db *db-pg-operators*) op-ht)
                  (remhash db *db-pg-operators*))))))
      (let ((cmt-ht (%copy-comments-ht (gethash db *db-pg-comments*))))
        (when cmt-ht
          (let ((dead nil))
            (maphash (lambda (k v)
                       (declare (ignore v))
                       (let ((ok (car k))
                             (nm (cdr k)))
                         (when (stringp nm)
                           (cond
                             ((and (eq ok :schema) (member nm schemas :test #'string=))
                              (push k dead))
                             ((and (member ok '(:table :view :sequence :function :procedure :routine :type :domain :index)
                                           :test #'eq)
                                   (%pg-w54-key-in-any-schema-p nm schemas))
                              (push k dead))
                             ((and (eq ok :column)
                                   (let ((dot (position #\. nm :from-end t)))
                                     (and dot (%pg-w54-key-in-any-schema-p (subseq nm 0 dot) schemas))))
                              (push k dead))
                             ((and (member ok '(:policy :constraint) :test #'eq)
                                   (let ((pos-dom (and (eq ok :constraint)
                                                       (search " ON DOMAIN " nm :from-end t)))
                                         (pos (search " ON " nm :from-end t)))
                                     (cond
                                       ((and pos-dom (< (+ pos-dom 11) (length nm)))
                                        (%pg-w54-key-in-any-schema-p (subseq nm (+ pos-dom 11)) schemas))
                                       ((and pos (< (+ pos 4) (length nm)))
                                        (%pg-w54-key-in-any-schema-p (subseq nm (+ pos 4)) schemas))
                                       (t nil))))
                              (push k dead))))))
                     cmt-ht)
            (when dead
              (dolist (k dead) (remhash k cmt-ht))
              (if (> (hash-table-count cmt-ht) 0)
                  (setf (gethash db *db-pg-comments*) cmt-ht)
                  (remhash db *db-pg-comments*)))))))))

(defparameter *pg-w54-valid-obj-kinds*
  '(:table :view :sequence :schema :database
    :function :procedure :routine :type :domain :role
    :all-tables-in-schema :all-sequences-in-schema
    :all-functions-in-schema :all-procedures-in-schema :all-routines-in-schema))

(defun %pg-w54-allowed-privs-for-kind (obj-kind)
  (case obj-kind
    ((:table :view :all-tables-in-schema)
     '("SELECT" "INSERT" "UPDATE" "DELETE" "TRUNCATE" "REFERENCES" "TRIGGER"))
    ((:sequence :all-sequences-in-schema)
     '("USAGE" "SELECT" "UPDATE"))
    (:schema '("USAGE" "CREATE"))
    (:database '("CREATE" "CONNECT" "TEMPORARY"))
    ((:function :procedure :routine
      :all-functions-in-schema :all-procedures-in-schema :all-routines-in-schema)
     '("EXECUTE"))
    ((:type :domain) '("USAGE"))
    (:role '("USAGE" "ADMIN" "SET" "INHERIT"))
    (otherwise nil)))

(defun %pg-w54-norm-single-priv (raw obj-kind)
  (let ((s (cond ((stringp raw) (string-upcase (pg-trim-ws raw)))
                 ((symbolp raw) (string-upcase (symbol-name raw)))
                 (t nil))))
    (unless (and s (> (length s) 0))
      (error 'sql-runtime-error :code "42601"
             :message (format nil "invalid privilege name: ~S" raw)))
    (cond
      ((or (string= s "ALL") (string= s "ALL PRIVILEGES") (string= s "ALL-PRIVILEGES"))
       :all)
      ((and (eq obj-kind :database) (string= s "TEMP"))
       "TEMPORARY")
      (t s))))

(defun %pg-w54-expand-privileges (raw-privs obj-kind)
  "Validate and expand RAW-PRIVS for OBJ-KIND.
Supports column-level privileges (cons kw col-names) on relations, and expands
ALL / ALL PRIVILEGES to the canonical privilege list for OBJ-KIND."
  (let ((allowed (%pg-w54-allowed-privs-for-kind obj-kind))
        (out nil))
    (dolist (item raw-privs (nreverse out))
      (cond
        ((consp item)
         (unless (member obj-kind '(:table :view :all-tables-in-schema) :test #'eq)
           (error 'sql-runtime-error :code "0LP01"
                  :message (format nil "column-level privileges are not valid for ~A" obj-kind)))
         (unless (%drop-schema-proper-list-p (cdr item))
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "malformed column privilege item: ~S" item)))
         (let ((base (%pg-w54-norm-single-priv (car item) obj-kind))
               (cols (cdr item)))
           (when (eq base :all)
             (error 'sql-runtime-error :code "0LP01"
                    :message "ALL cannot have column list"))
           (unless (member base '("SELECT" "INSERT" "UPDATE" "REFERENCES") :test #'string=)
             (error 'sql-runtime-error :code "0LP01"
                    :message (format nil "invalid column privilege type ~A" base)))
           (unless (and (consp cols)
                        (every (lambda (c) (and (stringp c) (> (length (pg-trim-ws c)) 0))) cols))
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "privilege ~A requires non-empty column names" base)))
           (dolist (c cols)
             (push (format nil "~A(~A)" base (string-downcase (pg-trim-ws c))) out))))
        (t
         (let ((p (%pg-w54-norm-single-priv item obj-kind)))
           (cond
             ((eq p :all)
              (if (eq obj-kind :role)
                  (push "USAGE" out)
                  (dolist (ap allowed) (push ap out))))
             ((not (member p allowed :test #'string=))
              (error 'sql-runtime-error :code "0LP01"
                     :message (format nil "invalid privilege type ~A for ~A" p obj-kind)))
             (t
              (push p out)))))))))

(defun %pg-w54-norm-obj-kind (raw)
  (let ((kw (cond
              ((null raw) :table)
              ((keywordp raw) raw)
              ((symbolp raw) (intern (string-upcase (symbol-name raw)) :keyword))
              ((and (stringp raw) (> (length (pg-trim-ws raw)) 0))
               (intern (string-upcase (pg-trim-ws raw)) :keyword))
              (t (error 'sql-runtime-error :code "42601"
                        :message (format nil "invalid object kind: ~S" raw))))))
    (unless (member kw *pg-w54-valid-obj-kinds* :test #'eq)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "invalid object kind: ~S" raw)))
    kw))

(defun %pg-w54-resolve-rel (db raw-name)
  "Resolve relation RAW-NAME via RELATION-RESOLVE.
Returns (values KIND OBJ CANON-KEY) or (values NIL NIL NIL)."
  (when (and db (stringp raw-name) (> (length (pg-trim-ws raw-name)) 0))
    (multiple-value-bind (sc base) (db-schema-qualifier (pg-trim-ws raw-name))
      (let ((sc-t (and sc (pg-trim-ws sc)))
            (b-t (pg-trim-ws base)))
        (multiple-value-bind (kind obj) (relation-resolve db sc-t b-t)
          (when kind
            (let* ((is-temp (and sc-t (or (string-equal sc-t "temp")
                                          (string-equal sc-t "pg_temp"))))
                   (raw-canon (cond
                                ((eq kind :table)
                                 (let ((tn (asql-table-name obj)))
                                   (if (or is-temp (table-temp-p db obj))
                                       (concatenate 'string "pg_temp." tn)
                                       tn)))
                                ((eq kind :view)
                                 (let ((vn (asql-view-name obj)))
                                   (if (or is-temp (asql-view-temp obj))
                                       (concatenate 'string "pg_temp." vn)
                                       vn)))
                                (t b-t))))
              (values kind obj (%pg-w54-norm-ident-key raw-canon)))))))))

(defun %pg-w54-canon-acl-target (db obj-kind raw-obj)
  "Canonicalize (OBJ-KIND RAW-OBJ) into (values RESOLVED-KIND CANON-KEY).
Views always resolve to :view even when addressed via :table."
  (case obj-kind
    ((:table :view)
     (multiple-value-bind (kind obj canon) (%pg-w54-resolve-rel db raw-obj)
       (declare (ignore obj))
       (if kind
           (values kind canon)
           (values obj-kind (%pg-w54-norm-ident-key raw-obj)))))
    (:sequence
     (let ((seq (%find-pg-sequence db raw-obj)))
       (values :sequence
               (if seq
                   (let ((sc (asql-pg-sequence-schema seq))
                         (bn (asql-pg-sequence-name seq)))
                     (if (string= sc "public")
                         bn
                         (concatenate 'string sc "." bn)))
                   (%pg-w54-norm-ident-key raw-obj)))))
    (:schema (values :schema (string-downcase (pg-trim-ws raw-obj))))
    (:role (values :role (pg-trim-ws raw-obj)))
    ((:function :procedure :routine)
     (values :routine (%pg-w54-norm-ident-key raw-obj)))
    (otherwise (values obj-kind (%pg-w54-norm-ident-key raw-obj)))))

(defun %pg-w54-expand-schema-targets (db obj-kind schema-lc)
  "Expand :all-*-in-schema into list of (resolved-kind raw-name canon-key) triples."
  (let ((out nil))
    (case obj-kind
      (:all-tables-in-schema
       (let ((is-temp (or (string= schema-lc "temp") (string= schema-lc "pg_temp"))))
         (if is-temp
             (progn
               (maphash (lambda (k v)
                          (declare (ignore v))
                          (push (list :table k (%pg-w54-norm-ident-key (concatenate 'string "pg_temp." k))) out))
                        (db-temp-tables db))
               (maphash (lambda (k v)
                          (declare (ignore v))
                          (push (list :view k (%pg-w54-norm-ident-key (concatenate 'string "pg_temp." k))) out))
                        (db-temp-views db)))
             (progn
               (maphash (lambda (k v)
                          (declare (ignore v))
                          (when (%pg-w54-key-in-any-schema-p (%pg-w54-norm-ident-key k) (list schema-lc))
                            (push (list :table k (%pg-w54-norm-ident-key k)) out)))
                        (asql-db-tables db))
               (maphash (lambda (k v)
                          (declare (ignore v))
                          (when (%pg-w54-key-in-any-schema-p (%pg-w54-norm-ident-key k) (list schema-lc))
                            (push (list :view k (%pg-w54-norm-ident-key k)) out)))
                        (db-main-views db))))))
      (:all-sequences-in-schema
       (with-type-catalog-lock
         (let ((ht (if (or (string= schema-lc "temp") (string= schema-lc "pg_temp"))
                       (gethash db *db-temp-pg-sequences*)
                       (gethash db *db-pg-sequences*))))
           (when ht
             (maphash (lambda (k v)
                        (declare (ignore k))
                        (let ((sc (asql-pg-sequence-schema v))
                              (bn (asql-pg-sequence-name v)))
                          (when (or (string= sc schema-lc)
                                    (and (string= schema-lc "temp") (string= sc "pg_temp")))
                            (let ((ck (if (string= sc "public") bn (concatenate 'string sc "." bn))))
                              (push (list :sequence ck ck) out)))))
                      ht)))))
      ((:all-functions-in-schema :all-procedures-in-schema :all-routines-in-schema)
       (with-type-catalog-lock
         (let ((ht (gethash db *db-functions*)))
           (when ht
             (maphash (lambda (k defs)
                        (declare (ignore k))
                        (dolist (d defs)
                          (when (string-equal (asql-func-def-schema d) schema-lc)
                            (let ((ck (%pg-w54-norm-ident-key
                                       (if (string-equal (asql-func-def-schema d) "public")
                                           (asql-func-def-name d)
                                           (concatenate 'string (asql-func-def-schema d) "." (asql-func-def-name d))))))
                              (push (list :routine ck ck) out)))))
                      ht))))))
    (nreverse out)))

(defun %pg-w54-validate-acl-objects (db obj-kind objects)
  "Validate all ACL target objects outside *DB-TYPE-CATALOG-LOCK*.
Signals 42P01 for missing tables/views/sequences/schemas.
Returns list of (resolved-kind raw . canon-key) entries (and schema-list for re-check)."
  (let ((out nil)
        (schemas-to-recheck nil))
    (dolist (raw objects)
      (unless (and (stringp raw) (> (length (pg-trim-ws raw)) 0))
        (error 'sql-runtime-error :code "42601"
               :message "GRANT/REVOKE requires non-empty object names"))
      (case obj-kind
        (:table
         (multiple-value-bind (kind obj ck) (%pg-w54-resolve-rel db raw)
           (declare (ignore obj))
           (unless kind
             (error 'sql-runtime-error :code "42P01"
                    :message (format nil "relation \"~A\" does not exist" raw)))
           ;; Canonicalize views to :view so GRANT ON TABLE v and REVOKE ON VIEW v match.
           (push (list kind raw ck) out)))
        (:view
         (multiple-value-bind (kind obj ck) (%pg-w54-resolve-rel db raw)
           (declare (ignore obj))
           (unless (eq kind :view)
             (error 'sql-runtime-error :code "42P01"
                    :message (format nil "relation \"~A\" does not exist" raw)))
           (push (list :view raw ck) out)))
        (:sequence
         (let ((seq (%find-pg-sequence db raw)))
           (unless seq
             (error 'sql-runtime-error :code "42P01"
                    :message (format nil "relation \"~A\" does not exist" raw)))
           (let* ((sc (asql-pg-sequence-schema seq))
                  (bn (asql-pg-sequence-name seq))
                  (ck (if (string= sc "public") bn (concatenate 'string sc "." bn))))
             (push (list :sequence raw ck) out))))
        (:schema
         (let ((sn (string-downcase (pg-trim-ws raw))))
           (unless (schema-exists-p db sn)
             (error 'sql-runtime-error :code "42P01"
                    :message (format nil "schema \"~A\" does not exist" raw)))
           (push (cons raw sn) schemas-to-recheck)
           (push (list :schema raw sn) out)))
        ((:all-tables-in-schema :all-sequences-in-schema
          :all-functions-in-schema :all-procedures-in-schema :all-routines-in-schema)
         (let ((sn (string-downcase (pg-trim-ws raw))))
           (unless (schema-exists-p db sn)
             (error 'sql-runtime-error :code "42P01"
                    :message (format nil "schema \"~A\" does not exist" raw)))
           (push (cons raw sn) schemas-to-recheck)
           (dolist (tgt (%pg-w54-expand-schema-targets db obj-kind sn))
             (push tgt out))))
        (:role
         (push (list :role raw (pg-trim-ws raw)) out))
        ((:function :procedure :routine)
         (push (list :routine raw (%pg-w54-norm-ident-key raw)) out))
        (otherwise
         (push (list obj-kind raw (%pg-w54-norm-ident-key raw)) out))))
    (values (nreverse out) (nreverse schemas-to-recheck))))

(defun %pg-w54-validate-acl-stmt (db stmt op-name)
  (let* ((raw-privs (if (eq op-name :grant)
                        (asql.sql::stmt-grant-privileges stmt)
                        (asql.sql::stmt-revoke-privileges stmt)))
         (raw-kind (if (eq op-name :grant)
                       (asql.sql::stmt-grant-obj-kind stmt)
                       (asql.sql::stmt-revoke-obj-kind stmt)))
         (objects (if (eq op-name :grant)
                      (asql.sql::stmt-grant-objects stmt)
                      (asql.sql::stmt-revoke-objects stmt)))
         (grantees (if (eq op-name :grant)
                       (asql.sql::stmt-grant-grantees stmt)
                       (asql.sql::stmt-revoke-grantees stmt)))
         (label (if (eq op-name :grant) "GRANT" "REVOKE")))
    (unless (and (%drop-schema-proper-list-p raw-privs) (consp raw-privs))
      (error 'sql-runtime-error :code "42601"
             :message (format nil "~A requires a non-empty privilege list" label)))
    (unless (and (%drop-schema-proper-list-p objects) (consp objects))
      (error 'sql-runtime-error :code "42601"
             :message (format nil "~A requires a non-empty object list" label)))
    (unless (and (%drop-schema-proper-list-p grantees) (consp grantees)
                 (every (lambda (g) (and (stringp g) (> (length (pg-trim-ws g)) 0))) grantees))
      (error 'sql-runtime-error :code "42601"
             :message (format nil "~A requires a non-empty grantee list" label)))
    (let* ((obj-kind (%pg-w54-norm-obj-kind raw-kind))
           (privs (%pg-w54-expand-privileges raw-privs obj-kind)))
      (multiple-value-bind (targets schemas-to-recheck)
          (%pg-w54-validate-acl-objects db obj-kind objects)
        (values privs obj-kind targets schemas-to-recheck grantees)))))

(defun %pg-w54-resolve-grantees-locked (role-ht sess raw-grantees)
  "Resolve pseudo-roles (PUBLIC, current_user, current_role, session_user) and
validate all named roles exist (42704).  Caller holds *DB-TYPE-CATALOG-LOCK*."
  (let ((out nil))
    (dolist (g raw-grantees (nreverse out))
      (let* ((gt (pg-trim-ws g))
             (resolved (cond
                         ((string-equal gt "PUBLIC") "PUBLIC")
                         ((or (string-equal gt "current_user")
                              (string-equal gt "current_role"))
                          (pg-role-session-state-current-role sess))
                         ((string-equal gt "session_user")
                          (pg-role-session-state-session-user sess))
                         (t gt))))
        (unless (or (string= resolved "PUBLIC") (gethash resolved role-ht))
          (error 'sql-runtime-error :code "42704"
                 :message (format nil "role \"~A\" does not exist" resolved)))
        (push resolved out)))))

(defun %pg-w54-validate-schemas-and-roles-locked (db role-ht schemas-to-recheck targets)
  (dolist (pair schemas-to-recheck)
    (unless (%pg-schema-exists-locked db (cdr pair))
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "schema \"~A\" does not exist" (car pair)))))
  (dolist (tgt targets)
    (when (eq (first tgt) :role)
      (unless (gethash (third tgt) role-ht)
        (error 'sql-runtime-error :code "42704"
               :message (format nil "role \"~A\" does not exist" (second tgt)))))))

(defun %pg-w54-priv-matches-p (entry-priv revoke-priv)
  "True when ENTRY-PRIV matches REVOKE-PRIV exactly, or is a column-level
privilege of REVOKE-PRIV (e.g. UPDATE(a) revoked by UPDATE)."
  (or (string= entry-priv revoke-priv)
      (let ((rl (length revoke-priv)))
        (and (not (position #\( revoke-priv))
             (> (length entry-priv) (1+ rl))
             (string= entry-priv revoke-priv :end1 rl)
             (char= (char entry-priv rl) #\()))))

(defun exec-grant (db stmt)
  "Execute PostgreSQL GRANT privileges ON [obj-kind] objects TO grantees [WITH GRANT OPTION].
Rejects non-PG dialect with sql-unsupported-error, missing roles with 42704,
missing table/view/sequence/schema targets with 42P01, invalid privilege/kind
with 0LP01/42601, and PUBLIC WITH GRANT OPTION with 0LP01."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "GRANT is only supported in PostgreSQL dialect"))
  (let ((wgo (not (null (asql.sql::stmt-grant-with-grant-option stmt)))))
    (multiple-value-bind (privs obj-kind targets schemas-to-recheck raw-grantees)
        (%pg-w54-validate-acl-stmt db stmt :grant)
      (declare (ignore obj-kind))
      (with-type-catalog-lock
        (let* ((role-ht (%pg-roles-ensure-ht-locked db))
               (sess (%pg-role-session-ensure-locked db))
               (grantor (pg-role-session-state-current-role sess)))
          (%pg-w54-validate-schemas-and-roles-locked db role-ht schemas-to-recheck targets)
          (let ((canon-grantees (%pg-w54-resolve-grantees-locked role-ht sess raw-grantees)))
            (when (and wgo (member "PUBLIC" canon-grantees :test #'string=))
              (error 'sql-runtime-error :code "0LP01"
                     :message "privileges cannot be granted to PUBLIC WITH GRANT OPTION"))
            (let ((acl-ht (or (gethash db *db-pg-acls*)
                              (setf (gethash db *db-pg-acls*)
                                    (make-hash-table :test 'equal)))))
              (dolist (tgt targets)
                (let* ((rk (first tgt))
                       (ck (third tgt))
                       (key (cons rk ck))
                       (entries (copy-list (gethash key acl-ht))))
                  (dolist (g canon-grantees)
                    (dolist (p privs)
                      (let ((existing (find-if (lambda (e)
                                                 (and (string= (pg-acl-entry-grantee e) g)
                                                      (string= (pg-acl-entry-privilege e) p)))
                                               entries)))
                        (if existing
                            (let ((updated (copy-pg-acl-entry existing)))
                              (when (and wgo (not (pg-acl-entry-grant-option-p updated)))
                                (setf (pg-acl-entry-grant-option-p updated) t
                                      (pg-acl-entry-grantor updated) grantor))
                              (setq entries (cons updated (remove existing entries :test #'eq :count 1))))
                            (push (make-pg-acl-entry :obj-kind rk
                                                     :object ck
                                                     :grantee g
                                                     :privilege p
                                                     :grantor grantor
                                                     :grant-option-p wgo)
                                  entries)))))
                  (setf (gethash key acl-ht) entries)))))))
      (make-exec-result :command-p t :tag "GRANT"))))

(defun exec-revoke (db stmt)
  "Execute PostgreSQL REVOKE [GRANT OPTION FOR] privileges ON [obj-kind] objects FROM grantees.
Rejects non-PG dialect with sql-unsupported-error, missing roles with 42704,
missing table/view/sequence/schema targets with 42P01, and invalid privilege/kind
with 0LP01/42601."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "REVOKE is only supported in PostgreSQL dialect"))
  (let ((gof (not (null (asql.sql::stmt-revoke-grant-option-for stmt)))))
    (multiple-value-bind (privs obj-kind targets schemas-to-recheck raw-grantees)
        (%pg-w54-validate-acl-stmt db stmt :revoke)
      (declare (ignore obj-kind))
      (with-type-catalog-lock
        (let* ((role-ht (%pg-roles-ensure-ht-locked db))
               (sess (%pg-role-session-ensure-locked db)))
          (%pg-w54-validate-schemas-and-roles-locked db role-ht schemas-to-recheck targets)
          (let ((canon-grantees (%pg-w54-resolve-grantees-locked role-ht sess raw-grantees))
                (acl-ht (gethash db *db-pg-acls*)))
            (when acl-ht
              (dolist (tgt targets)
                (let* ((key (cons (first tgt) (third tgt)))
                       (entries (gethash key acl-ht)))
                  (when entries
                    (let ((next (copy-list entries)))
                      (dolist (g canon-grantees)
                        (dolist (p privs)
                          (if gof
                              (setq next
                                    (mapcar (lambda (e)
                                              (if (and (string= (pg-acl-entry-grantee e) g)
                                                       (%pg-w54-priv-matches-p (pg-acl-entry-privilege e) p))
                                                  (let ((c (copy-pg-acl-entry e)))
                                                    (setf (pg-acl-entry-grant-option-p c) nil)
                                                    c)
                                                  e))
                                            next))
                              (setq next
                                    (remove-if (lambda (e)
                                                 (and (string= (pg-acl-entry-grantee e) g)
                                                      (%pg-w54-priv-matches-p (pg-acl-entry-privilege e) p)))
                                               next)))))
                      (if next
                          (setf (gethash key acl-ht) next)
                          (remhash key acl-ht))))))))))
      (make-exec-result :command-p t :tag "REVOKE"))))

(defun pg-lookup-acls (db obj-kind object &optional grantee)
  "Return fresh copies of PG-ACL-ENTRY structs for OBJ-KIND and OBJECT on DB
(optionally filtered to GRANTEE, matching pseudo-roles PUBLIC, current_user,
current_role, and session_user)."
  (when (and db (stringp object) (> (length (pg-trim-ws object)) 0))
    (multiple-value-bind (rk canon)
        (%pg-w54-canon-acl-target db (%pg-w54-norm-obj-kind obj-kind) object)
      (with-type-catalog-lock
        (let* ((sess (%pg-role-session-ensure-locked db))
               (g-norm (when grantee
                         (let ((gt (pg-trim-ws grantee)))
                           (cond
                             ((string-equal gt "PUBLIC") "PUBLIC")
                             ((or (string-equal gt "current_user")
                                  (string-equal gt "current_role"))
                              (pg-role-session-state-current-role sess))
                             ((string-equal gt "session_user")
                              (pg-role-session-state-session-user sess))
                             (t gt)))))
               (ht (gethash db *db-pg-acls*))
               (entries (and ht (gethash (cons rk canon) ht))))
          (when entries
            (let ((matched (if g-norm
                               (remove-if-not (lambda (e)
                                                (string= (pg-acl-entry-grantee e) g-norm))
                                              entries)
                               entries)))
              (mapcar #'copy-pg-acl-entry matched))))))))

(defun %pg-w54-parse-agg-options (raw-options)
  "Normalize aggregate options (alist or plist) into an ordered alist of
(keyword . value) pairs.  Validates SFUNC and STYPE are present and non-empty (42P17)."
  (let ((pairs nil))
    (cond
      ((null raw-options) nil)
      ((and (consp raw-options) (consp (car raw-options)))
       (dolist (cell raw-options)
         (unless (and (consp cell) (or (symbolp (car cell)) (stringp (car cell))))
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "malformed aggregate option: ~S" cell)))
         (let ((k (intern (string-upcase (if (symbolp (car cell))
                                             (symbol-name (car cell))
                                             (pg-trim-ws (car cell))))
                          :keyword)))
           (push (cons k (cdr cell)) pairs))))
      ((consp raw-options)
       (let ((cur raw-options))
         (loop while cur do
           (let ((kraw (pop cur)))
             (unless (or (symbolp kraw) (stringp kraw))
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "malformed aggregate option key: ~S" kraw)))
             (unless cur
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "missing value for aggregate option: ~S" kraw)))
             (let ((k (intern (string-upcase (if (symbolp kraw)
                                                 (symbol-name kraw)
                                                 (pg-trim-ws kraw)))
                              :keyword))
                   (v (pop cur)))
               (push (cons k v) pairs))))))
      (t
       (error 'sql-runtime-error :code "42601"
              :message (format nil "invalid aggregate options: ~S" raw-options))))
    (setq pairs (nreverse pairs))
    (let ((sfunc (cdr (assoc :sfunc pairs :test #'eq)))
          (stype (cdr (assoc :stype pairs :test #'eq)))
          (finalfunc (cdr (assoc :finalfunc pairs :test #'eq)))
          (initcond (cdr (assoc :initcond pairs :test #'eq))))
      (unless (and (stringp sfunc) (> (length (pg-trim-ws sfunc)) 0))
        (error 'sql-runtime-error :code "42P17"
               :message "aggregate transition function (SFUNC) must be specified"))
      (unless (and (stringp stype) (> (length (pg-trim-ws stype)) 0))
        (error 'sql-runtime-error :code "42P17"
               :message "aggregate transition data type (STYPE) must be specified"))
      (when (and finalfunc (not (and (stringp finalfunc) (> (length (pg-trim-ws finalfunc)) 0))))
        (error 'sql-runtime-error :code "42P17"
               :message "aggregate FINALFUNC must be a non-empty string"))
      (values (pg-trim-ws sfunc)
              (%pg-normalize-func-type stype)
              (and finalfunc (pg-trim-ws finalfunc))
              initcond
              pairs))))

(defun %pg-w54-norm-agg-arg (a)
  (cond
    ((stringp a)
     (let ((s (pg-trim-ws a)))
       (if (string= s "*") "*" (%pg-normalize-func-type s))))
    ((eq a :star) "*")
    ((symbolp a)
     (let ((s (string-downcase (symbol-name a))))
       (if (string= s "*") "*" (%pg-normalize-func-type s))))
    ((and (consp a) (getf a :type))
     (let ((ty (getf a :type)))
       (if (and (stringp ty) (> (length (pg-trim-ws ty)) 0))
           (%pg-normalize-func-type (pg-trim-ws ty))
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "invalid aggregate argument type: ~S" a)))))
    (t
     (error 'sql-runtime-error :code "42601"
            :message (format nil "invalid aggregate argument type: ~S" a)))))

(defun %pg-w54-norm-agg-args (raw-args)
  (cond
    ((null raw-args) nil)
    ((and (stringp raw-args) (string= (pg-trim-ws raw-args) "*")) '("*"))
    ((equal raw-args '(:star)) '("*"))
    ((and (consp raw-args) (eq (car raw-args) :direct))
     (append (mapcar #'%pg-w54-norm-agg-arg (getf raw-args :direct))
             (mapcar #'%pg-w54-norm-agg-arg (getf raw-args :order-by))))
    ((consp raw-args)
     (mapcar #'%pg-w54-norm-agg-arg raw-args))
    (t
     (error 'sql-runtime-error :code "42601"
            :message (format nil "invalid aggregate argument list: ~S" raw-args)))))

(defun exec-create-aggregate (db stmt)
  "Execute PostgreSQL CREATE [OR REPLACE] AGGREGATE name (args) (options...).
Requires SFUNC and STYPE (42P17 if missing) and rejects duplicates without
OR REPLACE (42723)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE AGGREGATE is only supported in PostgreSQL dialect"))
  (let* ((raw-name (asql.sql::stmt-create-aggregate-name stmt))
         (norm-name (%pg-w54-norm-ident-key raw-name))
         (or-replace (not (null (asql.sql::stmt-create-aggregate-or-replace stmt)))))
    (unless norm-name
      (error 'sql-runtime-error :code "42601"
             :message "CREATE AGGREGATE requires a non-empty name"))
    (let ((norm-args (%pg-w54-norm-agg-args (asql.sql::stmt-create-aggregate-args stmt))))
      (multiple-value-bind (sfunc stype finalfunc initcond norm-opts)
          (%pg-w54-parse-agg-options (asql.sql::stmt-create-aggregate-options stmt))
        (let ((def (make-pg-aggregate-def :name norm-name
                                          :args norm-args
                                          :sfunc sfunc
                                          :stype stype
                                          :finalfunc finalfunc
                                          :initcond initcond
                                          :options norm-opts))
              (key (cons norm-name norm-args)))
          (with-type-catalog-lock
            (let ((ht (or (gethash db *db-pg-aggregates*)
                          (setf (gethash db *db-pg-aggregates*)
                                (make-hash-table :test 'equal)))))
              (when (and (nth-value 1 (gethash key ht)) (not or-replace))
                (error 'sql-runtime-error :code "42723"
                       :message (format nil "function \"~A\" already exists with same argument types"
                                        (%pg-format-func-sig norm-name norm-args))))
              (setf (gethash key ht) def)))))
      (make-exec-result :command-p t :tag "CREATE AGGREGATE"))))

(defun pg-lookup-aggregate (db name &optional (args nil args-p))
  "Return a fresh copy of PG-AGGREGATE-DEF for NAME (and optional ARGS) on DB, or NIL."
  (when db
    (let ((norm-name (%pg-w54-norm-ident-key name)))
      (when norm-name
        (let ((norm-args (when args-p (%pg-w54-norm-agg-args args))))
          (with-type-catalog-lock
            (let ((ht (gethash db *db-pg-aggregates*)))
              (when ht
                (if args-p
                    (let ((def (gethash (cons norm-name norm-args) ht)))
                      (when def (%copy-aggregate-def def)))
                    (block found
                      (maphash (lambda (k v)
                                 (when (string= (car k) norm-name)
                                   (return-from found (%copy-aggregate-def v))))
                               ht)
                      nil))))))))))

(defun exec-create-rule (db stmt)
  "Execute PostgreSQL CREATE [OR REPLACE] RULE name AS ON event TO table ...
Requires target table/view exists (42P01) and rejects duplicate rule name on
that table without OR REPLACE (42710)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE RULE is only supported in PostgreSQL dialect"))
  (let* ((raw-name (asql.sql::stmt-create-rule-name stmt))
         (norm-name (and (stringp raw-name)
                         (> (length (pg-trim-ws raw-name)) 0)
                         (string-downcase (pg-trim-ws raw-name))))
         (raw-table (asql.sql::stmt-create-rule-table stmt))
         (event (%pg-w54-norm-kw (asql.sql::stmt-create-rule-event stmt)
                                 '(:select :insert :update :delete)
                                 "CREATE RULE requires event SELECT, INSERT, UPDATE, or DELETE"))
         (where-expr (asql.sql::stmt-create-rule-where-expr stmt))
         (instead-p (not (null (asql.sql::stmt-create-rule-instead-p stmt))))
         (actions (asql.sql::stmt-create-rule-actions stmt))
         (or-replace (not (null (asql.sql::stmt-create-rule-or-replace stmt)))))
    (unless norm-name
      (error 'sql-runtime-error :code "42601"
             :message "CREATE RULE requires a non-empty rule name"))
    (unless (and (stringp raw-table) (> (length (pg-trim-ws raw-table)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "CREATE RULE requires a non-empty table name"))
    (unless (%drop-schema-proper-list-p actions)
      (error 'sql-runtime-error :code "42601"
             :message "CREATE RULE actions must be a list"))
    (multiple-value-bind (kind obj tkey) (%pg-w54-resolve-rel db raw-table)
      (declare (ignore obj))
      (unless kind
        (error 'sql-runtime-error :code "42P01"
               :message (format nil "relation \"~A\" does not exist" raw-table)))
      (let ((def (make-pg-rule-def :name norm-name
                                   :table tkey
                                   :event event
                                   :where-expr where-expr
                                   :instead-p instead-p
                                   :actions (copy-list actions))))
        (with-type-catalog-lock
          (let* ((ht (or (gethash db *db-pg-rules*)
                         (setf (gethash db *db-pg-rules*)
                               (make-hash-table :test 'equal))))
                 (entries (gethash tkey ht))
                 (existing (find norm-name entries :key #'pg-rule-def-name :test #'string=)))
            (cond
              ((and existing (not or-replace))
               (error 'sql-runtime-error :code "42710"
                      :message (format nil "rule \"~A\" for relation \"~A\" already exists"
                                       norm-name raw-table)))
              (existing
               (setf (gethash tkey ht)
                     (mapcar (lambda (r) (if (eq r existing) def r)) entries)))
              (t
               (setf (gethash tkey ht)
                     (append entries (list def))))))))
      (make-exec-result :command-p t :tag "CREATE RULE"))))

(defun exec-drop-rule (db stmt)
  "Execute PostgreSQL DROP RULE [IF EXISTS] name ON table [CASCADE | RESTRICT].
Requires target table/view exists (42P01) and rejects missing rule without
IF EXISTS (42704)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP RULE is only supported in PostgreSQL dialect"))
  (let* ((raw-name (asql.sql::stmt-drop-rule-name stmt))
         (norm-name (and (stringp raw-name)
                         (> (length (pg-trim-ws raw-name)) 0)
                         (string-downcase (pg-trim-ws raw-name))))
         (raw-table (asql.sql::stmt-drop-rule-table stmt))
         (if-exists (not (null (asql.sql::stmt-drop-rule-if-exists stmt)))))
    (unless norm-name
      (error 'sql-runtime-error :code "42601"
             :message "DROP RULE requires a non-empty rule name"))
    (unless (and (stringp raw-table) (> (length (pg-trim-ws raw-table)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "DROP RULE requires a non-empty table name"))
    (multiple-value-bind (kind obj tkey) (%pg-w54-resolve-rel db raw-table)
      (declare (ignore obj))
      (unless kind
        (error 'sql-runtime-error :code "42P01"
               :message (format nil "relation \"~A\" does not exist" raw-table)))
      (with-type-catalog-lock
        (let* ((ht (gethash db *db-pg-rules*))
               (entries (and ht (gethash tkey ht)))
               (existing (find norm-name entries :key #'pg-rule-def-name :test #'string=)))
          (cond
            ((null existing)
             (unless if-exists
               (error 'sql-runtime-error :code "42704"
                      :message (format nil "rule \"~A\" for relation \"~A\" does not exist"
                                       norm-name raw-table))))
            (t
             (let ((kept (remove existing entries :test #'eq :count 1)))
               (if kept
                   (setf (gethash tkey ht) kept)
                   (remhash tkey ht)))))))
      (make-exec-result :command-p t :tag "DROP RULE"))))

(defun pg-lookup-rules (db table &optional event)
  "Return a fresh list of copied PG-RULE-DEF structs for TABLE on DB,
optionally filtered by EVENT (:select, :insert, :update, :delete)."
  (when (and db (stringp table) (> (length (pg-trim-ws table)) 0))
    (let ((ev (when event
                (%pg-w54-norm-kw event
                                 '(:select :insert :update :delete)
                                 "invalid rule event")))
          (tkey (multiple-value-bind (kind obj ck) (%pg-w54-resolve-rel db table)
                  (declare (ignore kind obj))
                  (or ck (%pg-w54-norm-ident-key table)))))
      (with-type-catalog-lock
        (let* ((ht (gethash db *db-pg-rules*))
               (entries (and ht (gethash tkey ht))))
          (when entries
            (let ((matched (if ev
                               (remove-if-not (lambda (r) (eq (pg-rule-def-event r) ev))
                                              entries)
                               entries)))
              (mapcar #'%copy-rule-def matched))))))))

(defun exec-create-cast (db stmt)
  "Execute PostgreSQL CREATE CAST (src AS dst) ...
Rejects empty types (42601), self-casts (42P17), duplicate casts (42710),
and invalid context or conflicting WITH FUNCTION / WITH INOUT (42601)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE CAST is only supported in PostgreSQL dialect"))
  (let* ((raw-src (asql.sql::stmt-create-cast-src-type stmt))
         (raw-dst (asql.sql::stmt-create-cast-dst-type stmt))
         (func (asql.sql::stmt-create-cast-func stmt))
         (raw-ctx (asql.sql::stmt-create-cast-context stmt))
         (inout-p (not (null (asql.sql::stmt-create-cast-inout-p stmt)))))
    (unless (and (stringp raw-src) (> (length (pg-trim-ws raw-src)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "CREATE CAST requires a non-empty source type"))
    (unless (and (stringp raw-dst) (> (length (pg-trim-ws raw-dst)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "CREATE CAST requires a non-empty target type"))
    (when (and func inout-p)
      (error 'sql-runtime-error :code "42601"
             :message "CREATE CAST cannot specify both WITH FUNCTION and WITH INOUT"))
    (when (and func (not (and (stringp func) (> (length (pg-trim-ws func)) 0))))
      (error 'sql-runtime-error :code "42601"
             :message "CREATE CAST WITH FUNCTION requires a non-empty function name"))
    (let* ((src (%pg-normalize-func-type raw-src))
           (dst (%pg-normalize-func-type raw-dst))
           (ctx (if raw-ctx
                    (%pg-w54-norm-kw raw-ctx
                                     '(:explicit :assignment :implicit)
                                     "CREATE CAST context must be :explicit, :assignment, or :implicit")
                    :explicit))
           (func-clean (and func (pg-trim-ws func))))
      (when (string= src dst)
        (error 'sql-runtime-error :code "42P17"
               :message (format nil "source data type and target data type are the same: ~A" src)))
      (let ((key (cons src dst))
            (def (make-pg-cast-def :src-type src
                                   :dst-type dst
                                   :func func-clean
                                   :context ctx
                                   :inout-p inout-p)))
        (with-type-catalog-lock
          (let ((ht (or (gethash db *db-pg-casts*)
                        (setf (gethash db *db-pg-casts*)
                              (make-hash-table :test 'equal)))))
            (when (nth-value 1 (gethash key ht))
              (error 'sql-runtime-error :code "42710"
                     :message (format nil "cast from type ~A to type ~A already exists"
                                      src dst)))
            (setf (gethash key ht) def)))))
    (make-exec-result :command-p t :tag "CREATE CAST")))

(defun pg-lookup-cast (db src-type dst-type)
  "Return a fresh copy of PG-CAST-DEF for (SRC-TYPE -> DST-TYPE) on DB, or NIL."
  (when (and db
             (stringp src-type) (> (length (pg-trim-ws src-type)) 0)
             (stringp dst-type) (> (length (pg-trim-ws dst-type)) 0))
    (let ((src (%pg-normalize-func-type src-type))
          (dst (%pg-normalize-func-type dst-type)))
      (with-type-catalog-lock
        (let* ((ht (gethash db *db-pg-casts*))
               (def (and ht (gethash (cons src dst) ht))))
          (when def (copy-pg-cast-def def)))))))

;;;; ---------------------------------------------------------------------------
;;;; Wave 55 S268: CREATE/DROP POLICY, COMMENT ON, DROP CAST
;;;; ---------------------------------------------------------------------------

(defun %pg-w55-norm-policy-roles (raw-roles)
  (cond
    ((null raw-roles) (list "PUBLIC"))
    ((not (%drop-schema-proper-list-p raw-roles))
     (error 'sql-runtime-error :code "42601"
            :message "CREATE POLICY roles must be a list of role names"))
    (t
     (let ((out nil))
       (dolist (r raw-roles (nreverse out))
         (unless (and (stringp r) (> (length (pg-trim-ws r)) 0))
           (error 'sql-runtime-error :code "42601"
                  :message "CREATE POLICY role name must be a non-empty string"))
         (push (copy-seq (pg-trim-ws r)) out))))))

(defun exec-create-policy (db stmt)
  "Execute (:create-policy name table permissive-p cmd roles using-expr with-check-expr).
Requires target table exists (42P01; 42809 for view), validates all non-PUBLIC
roles exist (42704, resolving current_user/current_role/session_user), and
rejects duplicate policy name on the same table (42710)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE POLICY is only supported in PostgreSQL dialect"))
  (unless (and (%drop-schema-proper-list-p (cdr stmt))
               (= (length (cdr stmt)) 7))
    (error 'sql-runtime-error :code "42601"
           :message (format nil "malformed CREATE POLICY statement: ~S" stmt)))
  (destructuring-bind (raw-name raw-table permissive-p raw-cmd raw-roles using-expr with-check-expr)
      (cdr stmt)
    (let ((norm-name (and (stringp raw-name)
                          (> (length (pg-trim-ws raw-name)) 0)
                          (string-downcase (pg-trim-ws raw-name)))))
      (unless norm-name
        (error 'sql-runtime-error :code "42601"
               :message "CREATE POLICY requires a non-empty policy name"))
      (unless (and (stringp raw-table) (> (length (pg-trim-ws raw-table)) 0))
        (error 'sql-runtime-error :code "42601"
               :message "CREATE POLICY requires a non-empty table name"))
      (let ((cmd (if raw-cmd
                     (%pg-w54-norm-kw raw-cmd
                                      '(:all :select :insert :update :delete)
                                      "CREATE POLICY command must be ALL, SELECT, INSERT, UPDATE, or DELETE")
                     :all))
            (roles (%pg-w55-norm-policy-roles raw-roles)))
        (multiple-value-bind (kind obj tkey) (%pg-w54-resolve-rel db raw-table)
          (declare (ignore obj))
          (unless kind
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "relation \"~A\" does not exist" raw-table)))
          (unless (eq kind :table)
            (error 'sql-runtime-error :code "42809"
                   :message (format nil "\"~A\" is not a table" raw-table)))
          (with-type-catalog-lock
            (let* ((role-ht (%pg-roles-ensure-ht-locked db))
                   (sess (%pg-role-session-ensure-locked db))
                   (resolved-roles (%pg-w54-resolve-grantees-locked role-ht sess roles))
                   (cur (gethash db *db-pg-policies*))
                   (cur-entries (and cur (gethash tkey cur)))
                   (existing (find norm-name cur-entries :key #'pg-policy-def-name :test #'string=)))
              (when existing
                (error 'sql-runtime-error :code "42710"
                       :message (format nil "policy \"~A\" for table \"~A\" already exists"
                                        norm-name raw-table)))
              (let ((ht (or (%copy-policies-ht cur)
                            (make-hash-table :test 'equal)))
                    (def (make-pg-policy-def
                          :name (copy-seq norm-name)
                          :table (copy-seq tkey)
                          :permissive-p (not (null permissive-p))
                          :cmd cmd
                          :roles (mapcar #'copy-seq resolved-roles)
                          :using-expr (%pg-w55-deep-copy-value using-expr)
                          :with-check-expr (%pg-w55-deep-copy-value with-check-expr))))
                (setf (gethash tkey ht) (append (gethash tkey ht) (list def))
                      (gethash db *db-pg-policies*) ht))))))
      (make-exec-result :command-p t :tag "CREATE POLICY"))))

(defun exec-drop-policy (db stmt)
  "Execute (:drop-policy name table if-exists).
Requires target table exists (42P01; 42809 for view), rejects missing policy
without IF EXISTS (42704), and cleans up any :policy comment for the dropped policy."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP POLICY is only supported in PostgreSQL dialect"))
  (unless (and (%drop-schema-proper-list-p (cdr stmt))
               (<= 2 (length (cdr stmt)) 3))
    (error 'sql-runtime-error :code "42601"
           :message (format nil "malformed DROP POLICY statement: ~S" stmt)))
  (destructuring-bind (raw-name raw-table &optional if-exists) (cdr stmt)
    (let ((norm-name (and (stringp raw-name)
                          (> (length (pg-trim-ws raw-name)) 0)
                          (string-downcase (pg-trim-ws raw-name)))))
      (unless norm-name
        (error 'sql-runtime-error :code "42601"
               :message "DROP POLICY requires a non-empty policy name"))
      (unless (and (stringp raw-table) (> (length (pg-trim-ws raw-table)) 0))
        (error 'sql-runtime-error :code "42601"
               :message "DROP POLICY requires a non-empty table name"))
      (multiple-value-bind (kind obj tkey) (%pg-w54-resolve-rel db raw-table)
        (declare (ignore obj))
        (unless kind
          (error 'sql-runtime-error :code "42P01"
                 :message (format nil "relation \"~A\" does not exist" raw-table)))
        (unless (eq kind :table)
          (error 'sql-runtime-error :code "42809"
                 :message (format nil "\"~A\" is not a table" raw-table)))
        (let ((pol-cmt-key (cons :policy (concatenate 'string norm-name " ON " tkey))))
          (with-type-catalog-lock
            (let* ((cur (gethash db *db-pg-policies*))
                   (entries (and cur (gethash tkey cur)))
                   (existing (find norm-name entries :key #'pg-policy-def-name :test #'string=)))
              (cond
                ((null existing)
                 (unless if-exists
                   (error 'sql-runtime-error :code "42704"
                          :message (format nil "policy \"~A\" for table \"~A\" does not exist"
                                           norm-name raw-table))))
                (t
                 (let* ((ht (%copy-policies-ht cur))
                        (kept (remove norm-name (gethash tkey ht)
                                      :key #'pg-policy-def-name :test #'string= :count 1)))
                   (if kept
                       (setf (gethash tkey ht) kept)
                       (remhash tkey ht))
                   (if (> (hash-table-count ht) 0)
                       (setf (gethash db *db-pg-policies*) ht)
                       (remhash db *db-pg-policies*)))
                 (let ((cmt-cur (gethash db *db-pg-comments*)))
                   (when (and cmt-cur (nth-value 1 (gethash pol-cmt-key cmt-cur)))
                     (let ((cmt-ht (%copy-comments-ht cmt-cur)))
                       (remhash pol-cmt-key cmt-ht)
                       (if (> (hash-table-count cmt-ht) 0)
                           (setf (gethash db *db-pg-comments*) cmt-ht)
                           (remhash db *db-pg-comments*)))))))))))
      (make-exec-result :command-p t :tag "DROP POLICY"))))

(defun pg-lookup-policies (db table &optional name)
  "Return a fresh list of copied PG-POLICY-DEF structs for TABLE on DB,
optionally filtered by policy NAME (case-insensitive)."
  (when (and db (stringp table) (> (length (pg-trim-ws table)) 0))
    (let ((norm-name (when name
                       (and (stringp name)
                            (> (length (pg-trim-ws name)) 0)
                            (string-downcase (pg-trim-ws name)))))
          (tkey (multiple-value-bind (kind obj ck) (%pg-w54-resolve-rel db table)
                  (declare (ignore kind obj))
                  (or ck (%pg-w54-norm-ident-key table)))))
      (with-type-catalog-lock
        (let* ((ht (gethash db *db-pg-policies*))
               (entries (and ht (gethash tkey ht))))
          (when entries
            (let ((matched (if norm-name
                               (remove-if-not (lambda (p) (string= (pg-policy-def-name p) norm-name))
                                              entries)
                               entries)))
              (mapcar #'%copy-policy-def matched))))))))

(defun %pg-w55-norm-comment-obj-kind (raw &optional error-p)
  (let ((s (cond
             ((keywordp raw) (string-downcase (symbol-name raw)))
             ((symbolp raw) (when raw (string-downcase (symbol-name raw))))
             ((stringp raw) (string-downcase (pg-trim-ws raw)))
             (t nil))))
    (cond
      ((and s (> (length s) 0))
       (let ((norm (substitute #\- #\Space (substitute #\- #\Tab s))))
         (intern (string-upcase norm) :keyword)))
      (error-p
       (error 'sql-runtime-error :code "42601"
              :message (format nil "invalid COMMENT ON object kind: ~S" raw)))
      (t nil))))

(defun %pg-w55-split-ws-kw (str kw)
  "Split STR at the last whitespace-delimited occurrence of KW (case-insensitive).
Returns (values BEFORE AFTER) or NIL."
  (let* ((len (length str))
         (klen (length kw)))
    (flet ((ws-p (ch) (or (char= ch #\Space) (char= ch #\Tab)
                          (char= ch #\Newline) (char= ch #\Return))))
      (loop for i from (- len klen 1) downto 1
            when (and (ws-p (char str (1- i)))
                      (ws-p (char str (+ i klen)))
                      (string-equal str kw :start1 i :end1 (+ i klen)))
              do (return-from %pg-w55-split-ws-kw
                   (values (pg-trim-ws (subseq str 0 (1- i)))
                           (pg-trim-ws (subseq str (+ i klen 1))))))))
  nil)

(defun %pg-w55-norm-cast-comment-key (raw-target)
  (let ((s (pg-trim-ws raw-target)))
    (when (and (>= (length s) 2)
               (char= (char s 0) #\()
               (char= (char s (1- (length s))) #\)))
      (setq s (pg-trim-ws (subseq s 1 (1- (length s))))))
    (multiple-value-bind (lhs rhs) (%pg-w55-split-ws-kw s "AS")
      (if (and lhs rhs (> (length lhs) 0) (> (length rhs) 0))
          (concatenate 'string
                       (%pg-normalize-func-type lhs)
                       " AS "
                       (%pg-normalize-func-type rhs))
          (string-downcase (pg-trim-ws raw-target))))))

(defun %pg-w55-norm-policy-comment-key (db raw-target &optional error-p)
  (multiple-value-bind (pname tname) (%pg-w55-split-ws-kw (pg-trim-ws raw-target) "ON")
    (cond
      ((and pname tname (> (length pname) 0) (> (length tname) 0))
       (multiple-value-bind (kind obj tcanon) (%pg-w54-resolve-rel db tname)
         (declare (ignore obj))
         (cond
           ((eq kind :table)
            (concatenate 'string (string-downcase pname) " ON " tcanon))
           (error-p
            (if kind
                (error 'sql-runtime-error :code "42809"
                       :message (format nil "\"~A\" is not a table" tname))
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "relation \"~A\" does not exist" tname))))
           (t
            (concatenate 'string (string-downcase pname) " ON "
                         (or tcanon (%pg-w54-norm-ident-key tname)))))))
      (t
       (or (%pg-w54-norm-ident-key raw-target)
           (string-downcase (pg-trim-ws raw-target)))))))

(defun %pg-w55-comment-target-temp-p (db raw-kind target)
  (let ((kind (%pg-w55-norm-comment-obj-kind raw-kind nil)))
    (cond
      ((member kind '(:table :view) :test #'eq)
       (multiple-value-bind (rk obj ck) (%pg-w54-resolve-rel db target)
         (declare (ignore obj))
         (and rk ck
              (>= (length ck) 8)
              (string= ck "pg_temp." :end1 8))))
      ((eq kind :column)
       (let ((dot (position #\. (pg-trim-ws target) :from-end t)))
         (when (and dot (> dot 0))
           (let ((tbl-part (subseq (pg-trim-ws target) 0 dot)))
             (multiple-value-bind (rk obj ck) (%pg-w54-resolve-rel db tbl-part)
               (declare (ignore obj))
               (and rk ck
                    (>= (length ck) 8)
                    (string= ck "pg_temp." :end1 8)))))))
      ((eq kind :policy)
       (multiple-value-bind (pname tname) (%pg-w55-split-ws-kw (pg-trim-ws target) "ON")
         (declare (ignore pname))
         (when (and tname (> (length tname) 0))
           (multiple-value-bind (rk obj ck) (%pg-w54-resolve-rel db tname)
             (declare (ignore obj))
             (and rk ck
                  (>= (length ck) 8)
                  (string= ck "pg_temp." :end1 8))))))
      ((eq kind :constraint)
       (multiple-value-bind (cname rhs) (%pg-w55-split-ws-kw (pg-trim-ws target) "ON")
         (declare (ignore cname))
         (when (and rhs (> (length rhs) 0))
           (let ((rt (pg-trim-ws rhs)))
             (cond
               ((and (>= (length rt) 7)
                     (string-equal rt "DOMAIN" :end1 6)
                     (member (char rt 6) '(#\Space #\Tab #\Newline #\Return)))
                (%domain-name-temp-p db (pg-trim-ws (subseq rt 7))))
               (t
                (multiple-value-bind (rk obj ck) (%pg-w54-resolve-rel db rt)
                  (declare (ignore obj))
                  (and rk ck
                       (>= (length ck) 8)
                       (string= ck "pg_temp." :end1 8)))))))))
      (t nil))))

(defun %pg-w55-canon-comment-key (db obj-kind raw-target &optional error-p)
  (let ((trimmed (and (stringp raw-target) (pg-trim-ws raw-target))))
    (unless (and trimmed (> (length trimmed) 0))
      (if error-p
          (error 'sql-runtime-error :code "42601"
                 :message "COMMENT ON requires a non-empty target name")
          (return-from %pg-w55-canon-comment-key (values nil nil))))
    (case obj-kind
      (:table
       (multiple-value-bind (kind obj canon) (%pg-w54-resolve-rel db trimmed)
         (declare (ignore obj))
         (cond
           ((eq kind :table) (values :table canon))
           (error-p
            (if kind
                (error 'sql-runtime-error :code "42809"
                       :message (format nil "\"~A\" is not a table" trimmed))
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "relation \"~A\" does not exist" trimmed))))
           (t (values :table (%pg-w54-norm-ident-key trimmed))))))
      (:view
       (multiple-value-bind (kind obj canon) (%pg-w54-resolve-rel db trimmed)
         (declare (ignore obj))
         (cond
           ((eq kind :view) (values :view canon))
           (error-p
            (if kind
                (error 'sql-runtime-error :code "42809"
                       :message (format nil "\"~A\" is not a view" trimmed))
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "relation \"~A\" does not exist" trimmed))))
           (t (values :view (%pg-w54-norm-ident-key trimmed))))))
      (:column
       (let ((dot (position #\. trimmed :from-end t)))
         (unless (and dot (> dot 0) (< (1+ dot) (length trimmed)))
           (if error-p
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "COMMENT ON COLUMN requires table.column target, got ~S"
                                       raw-target))
               (return-from %pg-w55-canon-comment-key (values nil nil))))
         (let* ((tbl-raw (pg-trim-ws (subseq trimmed 0 dot)))
                (col-raw (pg-trim-ws (subseq trimmed (1+ dot)))))
           (unless (and (> (length tbl-raw) 0) (> (length col-raw) 0))
             (if error-p
                 (error 'sql-runtime-error :code "42601"
                        :message (format nil "COMMENT ON COLUMN requires table.column target, got ~S"
                                         raw-target))
                 (return-from %pg-w55-canon-comment-key (values nil nil))))
           (multiple-value-bind (kind obj ck) (%pg-w54-resolve-rel db tbl-raw)
             (when error-p
               (unless kind
                 (error 'sql-runtime-error :code "42P01"
                        :message (format nil "relation \"~A\" does not exist" tbl-raw)))
               (let ((cols (if (eq kind :table)
                               (table-col-names obj)
                               (prepare-view-cols db obj))))
                 (unless (find col-raw cols :test #'string-equal)
                   (error 'sql-runtime-error :code "42703"
                          :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                                           col-raw tbl-raw)))))
             (let ((tcanon (or ck (%pg-w54-norm-ident-key tbl-raw))))
               (unless tcanon
                 (if error-p
                     (error 'sql-runtime-error :code "42601"
                            :message (format nil "COMMENT ON COLUMN requires table.column target, got ~S"
                                             raw-target))
                     (return-from %pg-w55-canon-comment-key (values nil nil))))
               (values :column (concatenate 'string tcanon "." (string-downcase col-raw))))))))
      (:sequence
       (let ((seq (%find-pg-sequence db trimmed)))
         (when (and error-p (null seq))
           (error 'sql-runtime-error :code "42P01"
                  :message (format nil "relation \"~A\" does not exist" trimmed)))
         (values :sequence
                 (if seq
                     (let ((sc (asql-pg-sequence-schema seq))
                           (bn (asql-pg-sequence-name seq)))
                       (if (string= sc "public")
                           bn
                           (concatenate 'string sc "." bn)))
                     (%pg-w54-norm-ident-key trimmed)))))
      (:schema
       (let ((sn (string-downcase trimmed)))
         (when (and error-p (not (schema-exists-p db sn)))
           (error 'sql-runtime-error :code "42P01"
                  :message (format nil "schema \"~A\" does not exist" trimmed)))
         (values :schema sn)))
      (:role
       (when (and error-p (not (pg-role-exists-p db trimmed)))
         (error 'sql-runtime-error :code "42704"
                :message (format nil "role \"~A\" does not exist" trimmed)))
       (values :role trimmed))
      (:cast
       (let ((ck (%pg-w55-norm-cast-comment-key trimmed)))
         (when error-p
           (let ((sep (search " AS " ck)))
             (unless (and sep (pg-lookup-cast db (subseq ck 0 sep) (subseq ck (+ sep 4))))
               (error 'sql-runtime-error :code "42704"
                      :message (format nil "cast \"~A\" does not exist" trimmed)))))
         (values :cast ck)))
      (:policy
       (let ((pk (%pg-w55-norm-policy-comment-key db trimmed error-p)))
         (when error-p
           (let* ((sep (search " ON " pk))
                  (pname (and sep (subseq pk 0 sep)))
                  (tcanon (and sep (subseq pk (+ sep 4))))
                  (found (and sep
                              (with-type-catalog-lock
                                (let* ((ht (gethash db *db-pg-policies*))
                                       (defs (and ht (gethash tcanon ht))))
                                  (some (lambda (d)
                                          (string-equal (pg-policy-def-name d) pname))
                                        defs))))))
             (unless found
               (error 'sql-runtime-error :code "42704"
                      :message (format nil "policy \"~A\" does not exist" trimmed)))))
         (values :policy pk)))
      (:constraint
       (values :constraint (%pg-w56-norm-constraint-comment-key db trimmed error-p)))
      ((:database :extension :language :tablespace)
       (values obj-kind (string-downcase trimmed)))
      (otherwise
       (values obj-kind (or (%pg-w54-norm-ident-key trimmed)
                            (string-downcase trimmed)))))))

(defun exec-comment-on (db stmt)
  "Execute (:comment-on obj-kind target comment-text).
Stores COMMENT-TEXT in *DB-PG-COMMENTS* (TX/savepoint rollback safe);
NIL deletes the comment matching PostgreSQL IS NULL."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "COMMENT ON is only supported in PostgreSQL dialect"))
  (unless (and (%drop-schema-proper-list-p (cdr stmt))
               (= (length (cdr stmt)) 3))
    (error 'sql-runtime-error :code "42601"
           :message (format nil "malformed COMMENT ON statement: ~S" stmt)))
  (destructuring-bind (raw-kind raw-target comment-text) (cdr stmt)
    (unless (or (null comment-text) (stringp comment-text))
      (error 'sql-runtime-error :code "42601"
             :message "COMMENT text must be a string or NULL"))
    (let ((obj-kind (%pg-w55-norm-comment-obj-kind raw-kind t)))
      (multiple-value-bind (rk ck)
          (%pg-w55-canon-comment-key db obj-kind raw-target t)
        (let ((key (cons rk ck)))
          (with-type-catalog-lock
            (let ((cur (gethash db *db-pg-comments*)))
              (cond
                ((null comment-text)
                 (when (and cur (nth-value 1 (gethash key cur)))
                   (let ((ht (%copy-comments-ht cur)))
                     (remhash key ht)
                     (if (> (hash-table-count ht) 0)
                         (setf (gethash db *db-pg-comments*) ht)
                         (remhash db *db-pg-comments*)))))
                (t
                 (let ((ht (or (%copy-comments-ht cur)
                               (make-hash-table :test 'equal))))
                   (setf (gethash key ht) (copy-seq comment-text)
                         (gethash db *db-pg-comments*) ht)))))))))
    (make-exec-result :command-p t :tag "COMMENT")))

(defun pg-lookup-comment (db obj-kind target)
  "Return a copied comment string for (OBJ-KIND TARGET) on DB, or NIL."
  (when (and db (stringp target) (> (length (pg-trim-ws target)) 0))
    (let ((norm-kind (%pg-w55-norm-comment-obj-kind obj-kind nil)))
      (when norm-kind
        (multiple-value-bind (rk ck)
            (%pg-w55-canon-comment-key db norm-kind target nil)
          (when (and rk ck)
            (with-type-catalog-lock
              (let* ((ht (gethash db *db-pg-comments*))
                     (val (and ht (gethash (cons rk ck) ht))))
                (when (stringp val) (copy-seq val))))))))))

(defun exec-drop-cast (db stmt)
  "Execute (:drop-cast src-type dst-type if-exists cascade-p).
Removes normalized (src . dst) entry from *DB-PG-CASTS* (TX/savepoint rollback
safe). Missing cast without IF EXISTS raises 42704."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP CAST is only supported in PostgreSQL dialect"))
  (unless (and (%drop-schema-proper-list-p (cdr stmt))
               (<= 2 (length (cdr stmt)) 4))
    (error 'sql-runtime-error :code "42601"
           :message (format nil "malformed DROP CAST statement: ~S" stmt)))
  (destructuring-bind (raw-src raw-dst &optional if-exists cascade-p) (cdr stmt)
    (declare (ignore cascade-p))
    (unless (and (stringp raw-src) (> (length (pg-trim-ws raw-src)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "DROP CAST requires a non-empty source type"))
    (unless (and (stringp raw-dst) (> (length (pg-trim-ws raw-dst)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "DROP CAST requires a non-empty target type"))
    (let* ((src (%pg-normalize-func-type raw-src))
           (dst (%pg-normalize-func-type raw-dst))
           (key (cons src dst)))
      (with-type-catalog-lock
        (let* ((cur (gethash db *db-pg-casts*))
               (found (and cur (nth-value 1 (gethash key cur)))))
          (cond
            ((not found)
             (unless if-exists
               (error 'sql-runtime-error :code "42704"
                      :message (format nil "cast from type ~A to type ~A does not exist"
                                       src dst))))
            (t
             (let ((ht (%copy-casts-ht cur)))
               (remhash key ht)
               (if (> (hash-table-count ht) 0)
                   (setf (gethash db *db-pg-casts*) ht)
                   (remhash db *db-pg-casts*)))
             (let ((cmt-cur (gethash db *db-pg-comments*))
                   (cast-cmt-key (cons :cast (concatenate 'string src " AS " dst))))
               (when (and cmt-cur (nth-value 1 (gethash cast-cmt-key cmt-cur)))
                 (let ((cmt-ht (%copy-comments-ht cmt-cur)))
                   (remhash cast-cmt-key cmt-ht)
                   (if (> (hash-table-count cmt-ht) 0)
                       (setf (gethash db *db-pg-comments*) cmt-ht)
                       (remhash db *db-pg-comments*))))))))))
    (make-exec-result :command-p t :tag "DROP CAST")))

;;;; ---------------------------------------------------------------------------
;;;; Wave 56 S271: CREATE ENUM, CREATE OPERATOR, ALTER INDEX, DECLARE CURSOR,
;;;; MERGE, and COMMENT ON CONSTRAINT validation
;;;; ---------------------------------------------------------------------------

(defun %pg-w56-table-constraint-exists-p (db tbl cname)
  "Return T when named or default constraint CNAME exists on TBL (case-insensitive)."
  (when (and db tbl (stringp cname) (> (length cname) 0))
    (let ((lc (string-downcase cname)))
      (or (%lookup-table-constraint db tbl cname)
          (%lookup-table-constraint db tbl lc)
          (%find-default-constraint db tbl cname)
          (%find-default-constraint db tbl lc)
          (%find-unnamed-table-level-default-constraint db tbl cname)
          (%find-unnamed-table-level-default-constraint db tbl lc)
          (with-type-catalog-lock
            (let* ((ht (gethash db *db-table-constraints*))
                   (entries (and ht (gethash (%table-constraint-key db tbl) ht))))
              (some (lambda (e) (and (stringp (first e)) (string-equal (first e) cname)))
                    entries)))))))

(defun %pg-w56-named-domain-check-name (ck)
  "Return the constraint name string if CK is a named domain check entry, else NIL."
  (cond
    ((and (consp ck) (stringp (car ck))) (car ck))
    ((and (consp ck) (eq (car ck) :named) (stringp (second ck))) (second ck))
    (t nil)))

(defun %pg-w56-domain-constraint-exists-p (dom cname)
  "Return T when constraint CNAME exists on domain DOM (case-insensitive)."
  (when (and dom (stringp cname) (> (length cname) 0))
    (let* ((dname (string-downcase (asql-domain-name dom)))
           (lc (string-downcase cname))
           (checks (asql-domain-checks dom)))
      (or (and (asql-domain-not-null dom)
               (string= lc (concatenate 'string dname "_not_null")))
          (and (some (lambda (ck) (null (%pg-w56-named-domain-check-name ck))) checks)
               (string= lc (concatenate 'string dname "_check")))
          (some (lambda (ck)
                  (let ((nm (%pg-w56-named-domain-check-name ck)))
                    (and nm (string-equal nm cname))))
                checks)))))

(defun %pg-w56-norm-constraint-comment-key (db raw-target &optional error-p)
  "Validate and canonicalize `<cname> ON [DOMAIN] <target>' for COMMENT ON CONSTRAINT.
Signals 42P01 for missing table, 42809 for non-table relation, and 42704 for
missing domain or missing constraint when ERROR-P is true."
  (multiple-value-bind (cname rhs) (%pg-w55-split-ws-kw (pg-trim-ws raw-target) "ON")
    (unless (and cname rhs (> (length cname) 0) (> (length rhs) 0))
      (if error-p
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "COMMENT ON CONSTRAINT requires constraint ON [DOMAIN] target, got ~S"
                                  raw-target))
          (return-from %pg-w56-norm-constraint-comment-key
            (string-downcase (pg-trim-ws raw-target)))))
    (let* ((rt (pg-trim-ws rhs))
           (dom-p (and (>= (length rt) 7)
                       (string-equal rt "DOMAIN" :end1 6)
                       (member (char rt 6) '(#\Space #\Tab #\Newline #\Return)))))
      (cond
        (dom-p
         (let ((dname (pg-trim-ws (subseq rt 7))))
           (unless (> (length dname) 0)
             (if error-p
                 (error 'sql-runtime-error :code "42601"
                        :message "COMMENT ON CONSTRAINT ON DOMAIN requires a domain name")
                 (return-from %pg-w56-norm-constraint-comment-key
                   (string-downcase (pg-trim-ws raw-target)))))
           (let ((dom (find-domain db dname)))
             (when error-p
               (unless dom
                 (error 'sql-runtime-error :code "42704"
                        :message (format nil "type \"~A\" does not exist" dname)))
               (unless (%pg-w56-domain-constraint-exists-p dom cname)
                 (error 'sql-runtime-error :code "42704"
                        :message (format nil "constraint \"~A\" for domain \"~A\" does not exist"
                                         cname dname))))
             (let ((dcanon (if dom
                               (let ((sc (asql-domain-schema dom))
                                     (bn (asql-domain-name dom)))
                                 (cond
                                   ((asql-domain-temp dom) (concatenate 'string "pg_temp." bn))
                                   ((or (null sc) (string= sc "public")) bn)
                                   (t (concatenate 'string sc "." bn))))
                               (or (%pg-w54-norm-ident-key dname) (string-downcase dname)))))
               (concatenate 'string (string-downcase cname) " ON DOMAIN " dcanon)))))
        (t
         (multiple-value-bind (kind obj tcanon) (%pg-w54-resolve-rel db rt)
           (when error-p
             (unless kind
               (if (string-equal rt "DOMAIN")
                   (error 'sql-runtime-error :code "42601"
                          :message "COMMENT ON CONSTRAINT ON DOMAIN requires a domain name")
                   (error 'sql-runtime-error :code "42P01"
                          :message (format nil "relation \"~A\" does not exist" rt))))
             (unless (eq kind :table)
               (error 'sql-runtime-error :code "42809"
                      :message (format nil "\"~A\" is not a table" rt)))
             (unless (%pg-w56-table-constraint-exists-p db obj cname)
               (error 'sql-runtime-error :code "42704"
                      :message (format nil "constraint \"~A\" for table \"~A\" does not exist"
                                       (string-downcase cname) (or tcanon (string-downcase rt))))))
           (concatenate 'string (string-downcase cname) " ON "
                        (or tcanon (%pg-w54-norm-ident-key rt) (string-downcase rt)))))))))

(defun %pg-w56-parse-kv-options (raw-options label)
  "Normalize an alist or plist RAW-OPTIONS into a list of (KEYWORD . VALUE) pairs."
  (let ((pairs nil))
    (cond
      ((null raw-options) nil)
      ((and (consp raw-options) (consp (car raw-options)))
       (dolist (cell raw-options)
         (unless (and (consp cell) (or (symbolp (car cell)) (stringp (car cell))))
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "malformed ~A option: ~S" label cell)))
         (let ((k (intern (string-upcase (if (symbolp (car cell))
                                             (symbol-name (car cell))
                                             (pg-trim-ws (car cell))))
                          :keyword)))
           (push (cons k (cdr cell)) pairs))))
      ((consp raw-options)
       (let ((cur raw-options))
         (loop while cur do
           (let ((kraw (pop cur)))
             (unless (or (symbolp kraw) (stringp kraw))
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "malformed ~A option key: ~S" label kraw)))
             (unless cur
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "missing value for ~A option: ~S" label kraw)))
             (let ((k (intern (string-upcase (if (symbolp kraw)
                                                 (symbol-name kraw)
                                                 (pg-trim-ws kraw)))
                              :keyword))
                   (v (pop cur)))
               (push (cons k v) pairs))))))
      (t
       (error 'sql-runtime-error :code "42601"
              :message (format nil "invalid ~A options: ~S" label raw-options))))
    (nreverse pairs)))

(defun %pg-w56-norm-op-name (raw)
  "Normalize operator name preserving symbol characters while folding schema prefix."
  (when (and (stringp raw) (> (length (pg-trim-ws raw)) 0))
    (let* ((tr (pg-trim-ws raw))
           (dot (position #\. tr :from-end t)))
      (if dot
          (let ((sc (string-downcase (pg-trim-ws (subseq tr 0 dot))))
                (op (pg-trim-ws (subseq tr (1+ dot)))))
            (when (> (length op) 0)
              (cond
                ((or (string= sc "public") (string= sc "main")) op)
                ((or (string= sc "temp") (string= sc "pg_temp"))
                 (concatenate 'string "pg_temp." op))
                (t (concatenate 'string sc "." op)))))
          tr))))

(defun exec-create-enum (db stmt)
  "Execute PostgreSQL CREATE TYPE [schema.]name AS ENUM ('label' [, ...]).
Validates non-empty name (42601), schema existence (3F000), unique labels (42710),
and duplicate type name (42710). Stores copy-on-write in *DB-PG-ENUMS*."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE TYPE ... AS ENUM is only supported in PostgreSQL dialect"))
  (let* ((raw-name (asql.sql:stmt-create-enum-name stmt))
         (raw-labels (asql.sql:stmt-create-enum-labels stmt)))
    (unless (and (stringp raw-name) (> (length (pg-trim-ws raw-name)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "CREATE TYPE AS ENUM requires a non-empty type name"))
    (unless (%drop-schema-proper-list-p raw-labels)
      (error 'sql-runtime-error :code "42601"
             :message "CREATE TYPE AS ENUM labels must be a proper list"))
    (let ((seen (make-hash-table :test 'equal))
          (labels-copy nil)
          (temp-p nil))
      (dolist (lbl raw-labels)
        (unless (stringp lbl)
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "enum label must be a string, got ~S" lbl)))
        (when (nth-value 1 (gethash lbl seen))
          (error 'sql-runtime-error :code "42710"
                 :message (format nil "enum label \"~A\" specified more than once" lbl)))
        (setf (gethash lbl seen) t)
        (push (copy-seq lbl) labels-copy))
      (setq labels-copy (nreverse labels-copy))
      (with-type-catalog-lock
        (multiple-value-bind (skind key-lc local-lc raw-schema)
            (%pg-parse-relation-schema-locked db raw-name)
          (when (= (length local-lc) 0)
            (error 'sql-runtime-error :code "42601"
                   :message "CREATE TYPE AS ENUM requires a non-empty type name"))
          (when (eq skind :pg-catalog)
            (error 'sql-runtime-error :code "42501"
                   :message (format nil "permission denied to create \"pg_catalog.~A\"" local-lc)))
          (when (eq skind :unknown)
            (error 'sql-runtime-error :code "3F000"
                   :message (format nil "schema \"~A\" does not exist" raw-schema)))
          (when (eq skind :temp)
            (setq temp-p t))
          (let* ((store-key (if temp-p
                                (concatenate 'string "pg_temp." local-lc)
                                key-lc))
                 (cur (gethash db *db-pg-enums*))
                 (comp-ht (gethash db (if temp-p *db-temp-composite-types* *db-composite-types*)))
                 (dom-ht (gethash db (if temp-p *db-temp-domains* *db-domains*)))
                 (cmp-key (if temp-p local-lc key-lc)))
            (when (or (and cur (nth-value 1 (gethash store-key cur)))
                      (and comp-ht (nth-value 1 (gethash cmp-key comp-ht)))
                      (and dom-ht (nth-value 1 (gethash cmp-key dom-ht))))
              (error 'sql-runtime-error :code "42710"
                     :message (format nil "type \"~A\" already exists" store-key)))
            (let ((ht (or (%copy-enums-ht cur)
                          (make-hash-table :test 'equal)))
                  (def (make-pg-enum-def :name (copy-seq store-key)
                                         :labels labels-copy)))
              (setf (gethash store-key ht) def
                    (gethash db *db-pg-enums*) ht)))))
      (unless temp-p
        (db-mark-schema-dirty db)))
    (make-exec-result :command-p t :tag "CREATE TYPE")))

(defun pg-lookup-enum (db name)
  "Return a fresh copy of PG-ENUM-DEF for NAME on DB, or NIL."
  (when (and db (stringp name) (> (length (pg-trim-ws name)) 0))
    (let ((canon (%pg-w54-norm-ident-key name)))
      (when canon
        (with-type-catalog-lock
          (let* ((ht (gethash db *db-pg-enums*))
                 (def (and ht (gethash canon ht))))
            (when def (%copy-enum-def def))))))))

(defun %exec-drop-types-with-enums (db stmt)
  "Handle DROP TYPE for both composite types (delegating to EXEC-DROP-TYPES-MULTI)
and enum types stored in *DB-PG-ENUMS*."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP TYPE is only supported in PostgreSQL dialect"))
  (let* ((names (funcall 'asql.sql::stmt-drop-type-names stmt))
         (if-exists (and (fboundp 'asql.sql::stmt-drop-type-if-exists)
                         (funcall 'asql.sql::stmt-drop-type-if-exists stmt)))
         (cascade (and (fboundp 'asql.sql::stmt-drop-type-cascade)
                       (funcall 'asql.sql::stmt-drop-type-cascade stmt)))
         (enum-keys nil)
         (other-names nil))
    (with-type-catalog-lock
      (let ((eht (gethash db *db-pg-enums*)))
        (dolist (nm names)
          (let ((ck (and (stringp nm) (%pg-w54-norm-ident-key nm))))
            (if (and eht ck (nth-value 1 (gethash ck eht)))
                (pushnew ck enum-keys :test #'string=)
                (push nm other-names))))))
    (setq other-names (nreverse other-names)
          enum-keys (nreverse enum-keys))
    (let* ((isolated-tx-p (and (db-isolated-p db) (asql-db-tx-active db)))
           (perm-names (when isolated-tx-p
                         (with-type-catalog-lock
                           (remhash db *tx-drop-type-perm-names*))
                         (remove-if (lambda (tn) (%type-name-temp-p db tn)) names)))
           (res (if other-names
                    (exec-drop-types-multi db other-names :if-exists if-exists :cascade cascade)
                    (make-exec-result :command-p t :tag "DROP TYPE"))))
      (when (and isolated-tx-p (< (length perm-names) (length names)))
        (with-type-catalog-lock
          (setf (gethash db *tx-drop-type-perm-names*)
                (cons stmt perm-names))))
      (when enum-keys
        (with-type-catalog-lock
          (let ((cur (gethash db *db-pg-enums*)))
            (when cur
              (let ((ht (%copy-enums-ht cur)))
                (dolist (ek enum-keys) (remhash ek ht))
                (if (> (hash-table-count ht) 0)
                    (setf (gethash db *db-pg-enums*) ht)
                    (remhash db *db-pg-enums*)))))
          (let ((cmt-cur (gethash db *db-pg-comments*)))
            (when cmt-cur
              (let ((cmt-ht (%copy-comments-ht cmt-cur))
                    (changed nil))
                (dolist (ek enum-keys)
                  (let ((ck (cons :type ek)))
                    (when (nth-value 1 (gethash ck cmt-ht))
                      (remhash ck cmt-ht)
                      (setq changed t))))
                (when changed
                  (if (> (hash-table-count cmt-ht) 0)
                      (setf (gethash db *db-pg-comments*) cmt-ht)
                      (remhash db *db-pg-comments*)))))))
        (db-mark-schema-dirty db))
      res)))

(defun exec-create-operator (db stmt)
  "Execute PostgreSQL CREATE OPERATOR [schema.]name (option = value [, ...]).
Requires non-empty name (42601), existing schema when qualified (3F000; 42501 for
pg_catalog), and :function/:procedure option (42P17); rejects duplicate operator
signature (42723). Copy-on-write in *DB-PG-OPERATORS*."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE OPERATOR is only supported in PostgreSQL dialect"))
  (let* ((raw-name (asql.sql:stmt-create-operator-name stmt))
         (norm-name (%pg-w56-norm-op-name raw-name)))
    (unless norm-name
      (error 'sql-runtime-error :code "42601"
             :message "CREATE OPERATOR requires a non-empty operator name"))
    (let* ((pairs (%pg-w56-parse-kv-options (asql.sql:stmt-create-operator-options stmt)
                                            "operator"))
           (fn (or (cdr (assoc :function pairs :test #'eq))
                   (cdr (assoc :procedure pairs :test #'eq))))
           (raw-left (cdr (assoc :leftarg pairs :test #'eq)))
           (raw-right (cdr (assoc :rightarg pairs :test #'eq))))
      (unless (and (stringp fn) (> (length (pg-trim-ws fn)) 0))
        (error 'sql-runtime-error :code "42P17"
               :message "operator function must be specified"))
      (let* ((tr (pg-trim-ws raw-name))
             (dot (position #\. tr :from-end t))
             (sc-lc (when dot (string-downcase (pg-trim-ws (subseq tr 0 dot)))))
             (op-part (if dot (pg-trim-ws (subseq tr (1+ dot))) tr))
             (temp-p (and sc-lc (or (string= sc-lc "temp") (string= sc-lc "pg_temp"))))
             (fn-clean (copy-seq (pg-trim-ws fn)))
             (left-norm (when (and (stringp raw-left) (> (length (pg-trim-ws raw-left)) 0)
                                   (not (string-equal (pg-trim-ws raw-left) "NONE")))
                          (%pg-normalize-func-type raw-left)))
             (right-norm (when (and (stringp raw-right) (> (length (pg-trim-ws raw-right)) 0)
                                    (not (string-equal (pg-trim-ws raw-right) "NONE")))
                           (%pg-normalize-func-type raw-right)))
             (key (list norm-name left-norm right-norm))
             (def (make-pg-operator-def :name (copy-seq norm-name)
                                        :function fn-clean
                                        :leftarg (and left-norm (copy-seq left-norm))
                                        :rightarg (and right-norm (copy-seq right-norm))
                                        :options (%pg-w55-deep-copy-value pairs))))
        (with-type-catalog-lock
          (when sc-lc
            (cond
              ((string= sc-lc "pg_catalog")
               (error 'sql-runtime-error :code "42501"
                      :message (format nil "permission denied to create \"pg_catalog.~A\"" op-part)))
              ((or temp-p (string= sc-lc "main")) nil)
              ((not (%pg-schema-known-locked-p db sc-lc))
               (error 'sql-runtime-error :code "3F000"
                      :message (format nil "schema \"~A\" does not exist" sc-lc)))))
          (let ((cur (gethash db *db-pg-operators*)))
            (when (and cur (nth-value 1 (gethash key cur)))
              (error 'sql-runtime-error :code "42723"
                     :message (format nil "operator \"~A\" already exists" norm-name)))
            (let ((ht (or (%copy-operators-ht cur)
                          (make-hash-table :test 'equal))))
              (setf (gethash key ht) def
                    (gethash db *db-pg-operators*) ht))))
        (unless temp-p
          (db-mark-schema-dirty db))))
    (make-exec-result :command-p t :tag "CREATE OPERATOR")))

(defun pg-lookup-operator (db name &optional leftarg rightarg)
  "Return a fresh copy of PG-OPERATOR-DEF for (NAME LEFTARG RIGHTARG) on DB, or NIL."
  (when (and db (stringp name) (> (length (pg-trim-ws name)) 0))
    (let ((norm-name (%pg-w56-norm-op-name name))
          (ln (when (and (stringp leftarg) (> (length (pg-trim-ws leftarg)) 0))
                (%pg-normalize-func-type leftarg)))
          (rn (when (and (stringp rightarg) (> (length (pg-trim-ws rightarg)) 0))
                (%pg-normalize-func-type rightarg))))
      (when norm-name
        (with-type-catalog-lock
          (let* ((ht (gethash db *db-pg-operators*))
                 (def (and ht (gethash (list norm-name ln rn) ht))))
            (when def (%copy-operator-def def))))))))

(defun %pg-w56-resolve-index (db raw-name)
  "Resolve index RAW-NAME to (values INDEX-HASH KEY INDEX TEMP-P) or (values NIL NIL NIL NIL)."
  (when (and db (stringp raw-name) (> (length (pg-trim-ws raw-name)) 0))
    (let ((trimmed (pg-trim-ws raw-name)))
      (multiple-value-bind (sc base) (db-schema-qualifier trimmed)
        (let* ((tht (db-temp-indexes db))
               (mht (asql-db-indexes db))
               (temp-qual (and sc (or (string-equal sc "temp") (string-equal sc "pg_temp"))))
               (main-qual (and sc (or (string-equal sc "public") (string-equal sc "main")))))
          (cond
            (temp-qual
             (let ((ix (and tht (gethash base tht))))
               (when ix (values tht base ix t))))
            ((and (null sc) tht (nth-value 1 (gethash base tht)))
             (values tht base (gethash base tht) t))
            (main-qual
             (let ((ix (and mht (gethash base mht))))
               (when ix (values mht base ix nil))))
            ((and sc
                  (not (and (asql-db-attached db) (attached-schema db (string-downcase sc))))
                  (schema-exists-p db (string-downcase sc)))
             (let ((ix (and mht (gethash trimmed mht))))
               (when ix (values mht trimmed ix nil))))
            (t
             (multiple-value-bind (ih key) (index-location db trimmed)
               (let ((ix (and ih (gethash key ih))))
                 (when ix (values ih key ix nil)))))))))))

(defun %pg-w56-norm-alter-index-action (raw)
  (cond
    ((keywordp raw) raw)
    ((symbolp raw) (when raw (intern (string-upcase (symbol-name raw)) :keyword)))
    ((stringp raw)
     (let ((s (pg-trim-ws raw)))
       (when (> (length s) 0)
         (intern (string-upcase (substitute #\- #\Space (substitute #\- #\Tab s))) :keyword))))
    (t nil)))

(defun %pg-w56-first-str-arg (args)
  (cond
    ((stringp args) (pg-trim-ws args))
    ((and (consp args) (stringp (car args))) (pg-trim-ws (car args)))
    (t nil)))

(defun exec-alter-index (db stmt)
  "Execute PostgreSQL ALTER INDEX [IF EXISTS] name action [args ...].
Missing index raises 42P01 unless IF EXISTS is set. Implements :rename-to
preserving schema prefix and atomically migrating :index comments; validates
args and refuses unimplemented actions loudly with SQL-UNSUPPORTED-ERROR (0A000)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "ALTER INDEX is only supported in PostgreSQL dialect"))
  (let ((raw-name (asql.sql:stmt-alter-index-name stmt))
        (raw-action (asql.sql:stmt-alter-index-action stmt))
        (args (asql.sql:stmt-alter-index-args stmt))
        (if-exists (asql.sql:stmt-alter-index-if-exists stmt)))
    (unless (and (stringp raw-name) (> (length (pg-trim-ws raw-name)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "ALTER INDEX requires a non-empty index name"))
    (multiple-value-bind (ih old-key ix temp-p)
        (%pg-w56-resolve-index db raw-name)
      (unless ix
        (if if-exists
            (return-from exec-alter-index
              (make-exec-result :command-p t :tag "ALTER INDEX"))
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "relation \"~A\" does not exist" raw-name))))
      (let ((action (%pg-w56-norm-alter-index-action raw-action)))
        (unless action
          (error 'sql-runtime-error :code "42601"
                 :message "ALTER INDEX requires an action"))
        (case action
          (:rename-to
           (let ((new-name (%pg-w56-first-str-arg args)))
             (unless (and new-name (> (length new-name) 0))
               (error 'sql-runtime-error :code "42601"
                      :message "ALTER INDEX RENAME TO requires a non-empty new name"))
             (when (position #\. new-name)
               (error 'sql-runtime-error :code "42601"
                      :message "ALTER INDEX RENAME TO new name must not be schema-qualified"))
             (let* ((dot (position #\. old-key :from-end t))
                    (new-key (if dot
                                 (concatenate 'string (subseq old-key 0 (1+ dot)) new-name)
                                 new-name)))
               (when (nth-value 1 (gethash new-key ih))
                 (error 'sql-runtime-error :code "42P07"
                        :message (format nil "relation \"~A\" already exists" new-key)))
               (let* ((new-ix (copy-asql-index ix))
                      (old-ck (cons :index (if temp-p
                                               (concatenate 'string "pg_temp." (string-downcase old-key))
                                               (%pg-w54-norm-ident-key old-key))))
                      (new-ck (cons :index (if temp-p
                                               (concatenate 'string "pg_temp." (string-downcase new-key))
                                               (%pg-w54-norm-ident-key new-key))))
                      (committed nil))
                 (setf (asql-index-name new-ix) (copy-seq new-key))
                 (unwind-protect
                      (progn
                        (remhash old-key ih)
                        (setf (gethash new-key ih) new-ix)
                        (with-type-catalog-lock
                          (let ((cur (gethash db *db-pg-comments*)))
                            (when cur
                              (multiple-value-bind (v f) (gethash old-ck cur)
                                (when f
                                  (let ((ht (%copy-comments-ht cur)))
                                    (remhash old-ck ht)
                                    (setf (gethash new-ck ht) (if (stringp v) (copy-seq v) v))
                                    (setf (gethash db *db-pg-comments*) ht)))))))
                        (setq committed t))
                   (unless committed
                     (remhash new-key ih)
                     (setf (gethash old-key ih) ix)))
                 (%invalidate-index-flags-cache)
                 (unless temp-p (db-mark-schema-dirty db))))))
          (:attach-partition
           (let ((part-name (%pg-w56-first-str-arg args)))
             (unless (and part-name (> (length part-name) 0))
               (error 'sql-runtime-error :code "42601"
                      :message "ALTER INDEX ATTACH PARTITION requires a partition index name"))
             (multiple-value-bind (pih pkey pix ptemp)
                 (%pg-w56-resolve-index db part-name)
               (declare (ignore pih pkey ptemp))
               (unless pix
                 (error 'sql-runtime-error :code "42P01"
                        :message (format nil "relation \"~A\" does not exist" part-name)))))
           (error 'sql-unsupported-error
                  :message "ALTER INDEX ATTACH PARTITION is not supported"))
          ((:set :reset)
           (unless args
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "ALTER INDEX ~A requires parameter arguments" action)))
           (error 'sql-unsupported-error
                  :message (format nil "ALTER INDEX ~A is not supported" action)))
          (:set-tablespace
           (let ((ts (%pg-w56-first-str-arg args)))
             (unless (and ts (> (length ts) 0))
               (error 'sql-runtime-error :code "42601"
                      :message "ALTER INDEX SET TABLESPACE requires a tablespace name")))
           (error 'sql-unsupported-error
                  :message "ALTER INDEX SET TABLESPACE is not supported"))
          (:set-schema
           (let ((sc (%pg-w56-first-str-arg args)))
             (unless (and sc (> (length sc) 0))
               (error 'sql-runtime-error :code "42601"
                      :message "ALTER INDEX SET SCHEMA requires a schema name"))
             (unless (schema-exists-p db (string-downcase sc))
               (error 'sql-runtime-error :code "3F000"
                      :message (format nil "schema \"~A\" does not exist" sc))))
           (error 'sql-unsupported-error
                  :message "ALTER INDEX SET SCHEMA is not supported"))
          ((:owner-to :depends-on-extension :no-depends-on-extension)
           (let ((arg (%pg-w56-first-str-arg args)))
             (unless (and arg (> (length arg) 0))
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "ALTER INDEX ~A requires an argument" action))))
           (error 'sql-unsupported-error
                  :message (format nil "ALTER INDEX ~A is not supported" action)))
          (otherwise
           (error 'sql-unsupported-error
                  :message (format nil "ALTER INDEX action ~S is not supported" action))))))
    (make-exec-result :command-p t :tag "ALTER INDEX")))

(defun exec-declare-cursor (db stmt &optional params)
  "Execute PostgreSQL DECLARE name [options] CURSOR [WITH|WITHOUT HOLD] FOR query.
Validates non-empty name & query (42601), requires an active transaction for
non-HOLD cursors (25P01), and delegates atomic snapshot + registration to
PG-CURSOR-ON-DECLARE (from src/exec/pg-cursors.lisp)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DECLARE CURSOR is only supported in PostgreSQL dialect"))
  (let* ((raw-name (asql.sql:stmt-declare-cursor-name stmt))
         (options (asql.sql:stmt-declare-cursor-options stmt))
         (query (asql.sql:stmt-declare-cursor-query stmt)))
    (unless (and (stringp raw-name) (> (length (pg-trim-ws raw-name)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "DECLARE CURSOR requires a non-empty cursor name"))
    (unless query
      (error 'sql-runtime-error :code "42601"
             :message "DECLARE CURSOR requires a query"))
    (unless (or (%pg-w56-cursor-hold-p options) (asql-db-tx-active db))
      (error 'sql-runtime-error :code "25P01"
             :message "DECLARE CURSOR can only be used in transaction blocks"))
    (if (fboundp 'pg-cursor-on-declare)
        (funcall 'pg-cursor-on-declare db raw-name options query params)
        (let ((key (string-downcase (pg-trim-ws raw-name))))
          (with-type-catalog-lock
            (let ((cur (gethash db *db-pg-cursors*)))
              (when (and cur (nth-value 1 (gethash key cur)))
                (error 'sql-runtime-error :code "42P03"
                       :message (format nil "cursor \"~A\" already exists" key)))
              (let ((ht (or (%copy-cursors-ht cur)
                            (make-hash-table :test 'equal)))
                    (def (make-pg-cursor-def :name (copy-seq key)
                                             :options (%pg-w55-deep-copy-value options)
                                             :query (%pg-w55-deep-copy-value query))))
                (setf (gethash key ht) def
                      (gethash db *db-pg-cursors*) ht))))))
    (make-exec-result :command-p t :tag "DECLARE CURSOR")))

(defun pg-lookup-cursor (db name)
  "Return a fresh copy of PG-CURSOR-DEF for NAME on DB, or NIL."
  (when (and db (stringp name) (> (length (pg-trim-ws name)) 0))
    (let ((key (string-downcase (pg-trim-ws name))))
      (with-type-catalog-lock
        (let* ((ht (gethash db *db-pg-cursors*))
               (def (and ht (gethash key ht))))
          (when def (%copy-cursor-def def)))))))

(defun %pg-w56-merge-target-name (raw)
  "Unwrap MERGE target string or (:only \"[schema.]table\") form; return trimmed string or NIL."
  (let ((name (cond
                ((stringp raw) raw)
                ((and (consp raw) (eq (car raw) :only) (stringp (second raw)) (null (cddr raw)))
                 (second raw))
                (t nil))))
    (when (and name (> (length (pg-trim-ws name)) 0))
      (pg-trim-ws name))))

(defun exec-merge (db stmt)
  "Validate MERGE INTO [ONLY] target USING source ON cond WHEN ... and report 0A000.
Validates non-empty target (42601), target table exists (42P01; 42809 for non-table),
non-nil source (42601), and string source relation exists (42P01)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "MERGE is only supported in PostgreSQL dialect"))
  (let ((target (%pg-w56-merge-target-name (asql.sql:stmt-merge-target stmt)))
        (source (asql.sql:stmt-merge-source stmt)))
    (unless target
      (error 'sql-runtime-error :code "42601"
             :message "MERGE requires a non-empty target table name"))
    (multiple-value-bind (kind obj canon) (%pg-w54-resolve-rel db target)
      (declare (ignore obj canon))
      (unless kind
        (error 'sql-runtime-error :code "42P01"
               :message (format nil "relation \"~A\" does not exist" target)))
      (unless (eq kind :table)
        (error 'sql-runtime-error :code "42809"
               :message (format nil "\"~A\" is not a table" target))))
    (unless source
      (error 'sql-runtime-error :code "42601"
             :message "MERGE requires a USING source"))
    (when (stringp source)
      (unless (> (length (pg-trim-ws source)) 0)
        (error 'sql-runtime-error :code "42601"
               :message "MERGE requires a non-empty USING source"))
      (multiple-value-bind (skind sobj scanon) (%pg-w54-resolve-rel db source)
        (declare (ignore sobj scanon))
        (unless skind
          (error 'sql-runtime-error :code "42P01"
                 :message (format nil "relation \"~A\" does not exist" source)))))
    (error 'sql-runtime-error :code "0A000"
           :message "MERGE statement is not supported")))

(defun %table-constraint-key (db tbl)
  "Stable key for TBL inside *DB-TABLE-CONSTRAINTS*, isolating TEMP tables."
  (if (table-temp-p db tbl)
      (concatenate 'string "pg_temp." (asql-table-name tbl))
      (asql-table-name tbl)))

(defun %lookup-table-constraint (db tbl cname)
  "Return (CNAME KIND PAYLOAD) registered for CNAME on TBL, or NIL."
  (when (and db tbl cname)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-table-constraints*))
             (entries (and ht (gethash (%table-constraint-key db tbl) ht))))
        (find cname entries :key #'first :test #'string=)))))

(defun %register-table-constraint (db tbl cname kind payload)
  "Record named constraint (CNAME KIND PAYLOAD) for TBL on DB."
  (when (and db tbl cname)
    (with-type-catalog-lock
      (let* ((ht (or (gethash db *db-table-constraints*)
                     (setf (gethash db *db-table-constraints*)
                           (make-hash-table :test 'equal))))
             (tkey (%table-constraint-key db tbl))
             (entries (gethash tkey ht)))
        (setf (gethash tkey ht)
              (cons (list cname kind payload) entries))))))

(defun %unregister-table-constraint (db tbl cname)
  "Remove named constraint CNAME from TBL's registry on DB."
  (when (and db tbl cname)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-table-constraints*))
             (tkey (%table-constraint-key db tbl))
             (entries (and ht (gethash tkey ht))))
        (when entries
          (let ((kept (remove cname entries :key #'first :test #'string=)))
            (if kept
                (setf (gethash tkey ht) kept)
                (remhash tkey ht))))))))

(defun %snapshot-table-constraints (db)
  "Copy DB's *DB-TABLE-CONSTRAINTS* table for atomic multi-action rollback."
  (with-type-catalog-lock
    (let ((ht (gethash db *db-table-constraints*)))
      (when ht
        (let ((copy (make-hash-table :test 'equal)))
          (maphash (lambda (k v) (setf (gethash k copy) (copy-list v))) ht)
          copy)))))

(defun %restore-table-constraints (db snap)
  "Restore DB's *DB-TABLE-CONSTRAINTS* table from SNAP."
  (with-type-catalog-lock
    (if snap
        (setf (gethash db *db-table-constraints*) snap)
        (remhash db *db-table-constraints*))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL SET CONSTRAINTS (Wave 49 S243)
;;;; ---------------------------------------------------------------------------

(defstruct deferred-constraints-state
  (all-mode nil)      ; NIL, :deferred, or :immediate
  (modes nil)         ; NIL or hash-table (equal): (table-key . cname) -> :deferred/:immediate
  (savepoints nil))   ; alist: ((sp-name all-mode . modes-copy) ...)

(defvar *db-deferred-constraints* (%make-weak-db-table)
  "Weak map ASQL-DB -> DEFERRED-CONSTRAINTS-STATE holding tx-scoped SET CONSTRAINTS modes.")

(defun %copy-deferred-modes-ht (ht)
  "Return a fresh shallow copy of HT, or NIL if HT is NIL or empty."
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v) (setf (gethash k copy) v)) ht)
      copy)))

(defun %deferred-constraints-tx-begin (db)
  (with-type-catalog-lock
    (remhash db *db-deferred-constraints*)))

(defun %deferred-constraints-tx-commit (db)
  (with-type-catalog-lock
    (remhash db *db-deferred-constraints*)))

(defun %deferred-constraints-tx-rollback (db)
  (with-type-catalog-lock
    (remhash db *db-deferred-constraints*)))

(defun %deferred-constraints-tx-savepoint (db name)
  (with-type-catalog-lock
    (let* ((st (or (gethash db *db-deferred-constraints*)
                   (setf (gethash db *db-deferred-constraints*)
                         (make-deferred-constraints-state))))
           (snap (cons (deferred-constraints-state-all-mode st)
                       (%copy-deferred-modes-ht (deferred-constraints-state-modes st)))))
      (push (cons name snap) (deferred-constraints-state-savepoints st)))))

(defun %deferred-constraints-tx-release (db name)
  (with-type-catalog-lock
    (let ((st (gethash db *db-deferred-constraints*)))
      (when st
        (let ((tail (member name (deferred-constraints-state-savepoints st)
                            :key #'car :test #'string=)))
          (when tail
            (setf (deferred-constraints-state-savepoints st) (cdr tail))))))))

(defun %deferred-constraints-tx-rollback-to (db name)
  (with-type-catalog-lock
    (let ((st (gethash db *db-deferred-constraints*)))
      (when st
        (let ((tail (member name (deferred-constraints-state-savepoints st)
                            :key #'car :test #'string=)))
          (when tail
            (let ((snap (cdar tail)))
              (setf (deferred-constraints-state-savepoints st) tail
                    (deferred-constraints-state-all-mode st) (car snap)
                    (deferred-constraints-state-modes st) (%copy-deferred-modes-ht (cdr snap))))))))))

(defun %deferred-constraint-mode (db constraint-key)
  "Return the active tx-scoped SET CONSTRAINTS mode (:deferred or :immediate)
for CONSTRAINT-KEY on DB, falling back to the tx-scoped ALL mode, or NIL if unset."
  (when db
    (with-type-catalog-lock
      (let ((st (gethash db *db-deferred-constraints*)))
        (when st
          (or (let ((ht (deferred-constraints-state-modes st)))
                (and ht constraint-key (gethash constraint-key ht)))
              (deferred-constraints-state-all-mode st)))))))

(defun %find-table-level-default-constraint (tbl cname)
  "Infer (CNAME KIND PAYLOAD) for table-level composite UNIQUE / FOREIGN KEY
constraints on TBL using PostgreSQL's default <table>_<c1>_..._key / _fkey names."
  (let ((base (base-table-name (asql-table-name tbl))))
    (dolist (uc (asql-table-uniques tbl))
      (when (and (consp uc) (every #'stringp uc)
                 (string= cname (format nil "~A~{_~A~}_key" base uc)))
        (return-from %find-table-level-default-constraint
          (list cname :unique uc))))
    (dolist (entry (asql-table-foreign-keys tbl))
      (when (and (consp entry) (consp (first entry)) (every #'stringp (first entry))
                 (string= cname (format nil "~A~{_~A~}_fkey" base (first entry))))
        (return-from %find-table-level-default-constraint
          (list cname :foreign-key entry))))
    nil))

(defun %table-matches-constraint-schema-p (is-temp-p tkey req-schema)
  "T when a table with key TKEY (temp if IS-TEMP-P) belongs to REQ-SCHEMA.
REQ-SCHEMA is NIL (match any schema), \"temp\"/\"pg_temp\", \"main\"/\"public\",
or a lowercased user schema name."
  (cond
    ((null req-schema) t)
    ((or (string= req-schema "temp") (string= req-schema "pg_temp")) is-temp-p)
    ((or (string= req-schema "main") (string= req-schema "public"))
     (and (not is-temp-p)
          (null (db-normal-schema-name (db-schema-qualifier tkey)))))
    (t
     (and (not is-temp-p)
          (let ((ts (db-normal-schema-name (db-schema-qualifier tkey))))
            (and ts (string= ts req-schema)))))))

(defun %find-matching-constraints (db raw-name)
  "Return a list of (TBL . ENTRY) matching constraint RAW-NAME (optionally
schema-qualified as schema.constraint).  Checks registered constraints first,
then column-level and table-level PostgreSQL default constraint names.
For unqualified names, checks pg_temp first and returns only pg_temp matches if
any exist; otherwise checks only public/main (never merging unrelated user schemas)."
  (unless (and (stringp raw-name) (> (length raw-name) 0))
    (return-from %find-matching-constraints nil))
  (multiple-value-bind (raw-schema req-cname) (db-schema-qualifier raw-name)
    (let ((req-schema (and raw-schema (string-downcase raw-schema))))
      (flet ((collect-from (ht is-temp-p match-schema)
               (let ((out nil))
                 (when ht
                   (maphash (lambda (tkey tbl)
                              (when (%table-matches-constraint-schema-p is-temp-p tkey match-schema)
                                (let ((entry (or (%lookup-table-constraint db tbl req-cname)
                                                 (%find-default-constraint db tbl req-cname)
                                                 (%find-table-level-default-constraint tbl req-cname))))
                                  (when entry
                                    (push (cons tbl entry) out)))))
                            ht))
                 (nreverse out))))
        (cond
          ((null req-schema)
           (or (collect-from (db-temp-tables db) t "pg_temp")
               (collect-from (asql-db-tables db) nil "public")))
          ((or (string= req-schema "temp") (string= req-schema "pg_temp"))
           (collect-from (db-temp-tables db) t req-schema))
          (t
           (collect-from (asql-db-tables db) nil req-schema)))))))

(defun %resolve-single-fk-binding (tbl payload)
  "Resolve a :foreign-key constraint PAYLOAD on TBL to (values FK-DEF COL-IDX TFK-ENTRY).
Always identifies exactly one FK-DEF object (never aggregates across multiple FKs
on the same column):
  - (:col-fk . idx)    -> first FK-DEF on column IDX (values fk idx nil)
  - (col-names fk-def) -> table-level FK entry (values fk-def nil payload)
  - bare fk-def        -> located by EQ in colinfo-fks or asql-table-foreign-keys
                          (values fk-def col-idx-or-nil tfk-entry-or-nil).
Returns (values NIL NIL NIL) when PAYLOAD does not identify a single FK-DEF."
  (let ((cols (asql-table-columns tbl)))
    (cond
      ((and (consp payload) (eq (car payload) :col-fk) (integerp (cdr payload)))
       (let ((idx (cdr payload)))
         (if (and (>= idx 0) (< idx (length cols)))
             (let ((fk (first (colinfo-fks (aref cols idx)))))
               (if (fk-def-p fk)
                   (values fk idx nil)
                   (values nil nil nil)))
             (values nil nil nil))))
      ((and (consp payload) (consp (cdr payload)) (fk-def-p (second payload)))
       (values (second payload) nil payload))
      ((fk-def-p payload)
       (dotimes (i (length cols))
         (when (member payload (colinfo-fks (aref cols i)) :test #'eq)
           (return-from %resolve-single-fk-binding (values payload i nil))))
       (dolist (tfk (asql-table-foreign-keys tbl))
         (when (and (consp tfk) (consp (cdr tfk)) (eq (second tfk) payload))
           (return-from %resolve-single-fk-binding (values payload nil tfk))))
       (values payload nil nil))
      (t
       (values nil nil nil)))))

(defun %constraint-check-deferrable (tbl entry raw-name)
  "Verify ENTRY on TBL is deferrable for SET CONSTRAINTS ... DEFERRED.
Signals SQLSTATE 55000 for non-deferrable FOREIGN KEY and CHECK constraints.
PRIMARY KEY and UNIQUE constraints are accepted because parse-col-def,
parse-table-constraint, and exec-alter-add-constraint currently discard their
DEFERRABLE flag rather than storing it on colinfo/asql-table."
  (let ((kind (second entry))
        (payload (third entry)))
    (ecase kind
      (:check
       (error 'sql-runtime-error :code "55000"
              :message (format nil "constraint \"~A\" is not deferrable" raw-name)))
      (:foreign-key
       (let ((fk (nth-value 0 (%resolve-single-fk-binding tbl payload))))
         (unless (and fk (fk-def-deferrable fk))
           (error 'sql-runtime-error :code "55000"
                  :message (format nil "constraint \"~A\" is not deferrable" raw-name)))))
      ((:primary-key :unique)
       ;; Do not raise false 55000 until DEFERRABLE is preserved on PK/UNIQUE catalog structs.
       t))))

(defun %validate-single-fk-immediate (db tbl entry)
  "Validate the single :foreign-key ENTRY on TBL immediately (with force-deferred=T).
Resolves the exact FK-DEF via %RESOLVE-SINGLE-FK-BINDING so sibling FKs on the same
column or table are never validated prematurely.  For permanent tables, validates
against a probe struct; for session-private TEMP tables, temporarily scopes TBL's
FK slots under UNWIND-PROTECT so TABLE-TEMP-P stays true."
  (let ((rows (asql-table-rows tbl))
        (payload (third entry)))
    (when (and rows (asql-db-foreign-keys db))
      (multiple-value-bind (fk col-idx tfk-entry)
          (%resolve-single-fk-binding tbl payload)
        (when (and fk (or col-idx tfk-entry))
          (let* ((cols (asql-table-columns tbl))
                 (bare-cols (make-array (length cols)))
                 (single-tfks (when tfk-entry (list tfk-entry))))
            (dotimes (i (length cols))
              (let ((nc (copy-colinfo (aref cols i))))
                (setf (colinfo-fks nc) nil)
                (setf (aref bare-cols i) nc)))
            (when col-idx
              (setf (colinfo-fks (aref bare-cols col-idx)) (list fk)))
            (if (table-temp-p db tbl)
                (let ((orig-cols cols)
                      (orig-tfks (asql-table-foreign-keys tbl)))
                  (unwind-protect
                       (progn
                         (setf (asql-table-columns tbl) bare-cols
                               (asql-table-foreign-keys tbl) single-tfks)
                         (validate-foreign-keys tbl rows db t))
                    (setf (asql-table-columns tbl) orig-cols
                          (asql-table-foreign-keys tbl) orig-tfks)))
                (let ((probe (make-asql-table :name (asql-table-name tbl)
                                              :columns bare-cols
                                              :rows rows
                                              :foreign-keys single-tfks)))
                  (validate-foreign-keys probe rows db t)))))))))

(defun exec-set-constraints (db stmt)
  "Execute PostgreSQL SET CONSTRAINTS { ALL | name [, ...] } { DEFERRED | IMMEDIATE }.
Rejects non-PG dialects with SQL-UNSUPPORTED-ERROR.  Validates named constraints
exist (42704) and, for DEFERRED, rejects known non-deferrable constraints (55000)
atomically before updating transaction-scoped state.  Outside a transaction block,
validates names/deferrability as PostgreSQL does and returns without persisting state."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "SET CONSTRAINTS is only supported in PostgreSQL dialect"))
  (let* ((all-p (asql.sql::stmt-set-constraints-all-p stmt))
         (names (asql.sql::stmt-set-constraints-names stmt))
         (deferred-p (asql.sql::stmt-set-constraints-deferred-p stmt))
         (mode (if deferred-p :deferred :immediate))
         (resolved nil))
    (unless all-p
      (unless (and (%drop-schema-proper-list-p names) (consp names))
        (error 'sql-runtime-error :code "42601"
               :message "SET CONSTRAINTS requires ALL or a proper list of constraint names")))
    ;; Phase 1: validate every named constraint atomically before checking rows or mutating state.
    (unless all-p
      (dolist (raw-name names)
        (let ((matches (%find-matching-constraints db raw-name)))
          (unless matches
            (error 'sql-runtime-error :code "42704"
                   :message (format nil "constraint \"~A\" does not exist" raw-name)))
          (dolist (m matches)
            (when deferred-p
              (%constraint-check-deferrable (car m) (cdr m) raw-name))
            (push m resolved))))
      (setq resolved (nreverse resolved)))
    ;; Phase 2: inside an active tx, switching to IMMEDIATE retroactively validates deferred FKs
    ;; (and deferred UNIQUE/PK constraints when S288's UNIQUE-DEFERRED-COMMIT is bound).
    (when (and (asql-db-tx-active db) (not deferred-p))
      (if all-p
          (progn
            (fk-deferred-commit db)
            (when (fboundp 'unique-deferred-commit)
              (funcall 'unique-deferred-commit db)))
          (when (and (asql-db-deferred-fk-pending db) (asql-db-foreign-keys db))
            (dolist (m resolved)
              (when (eq (second (cdr m)) :foreign-key)
                (%validate-single-fk-immediate db (car m) (cdr m)))))))
    ;; Phase 3: record tx-scoped mode only inside an active transaction block.
    (when (asql-db-tx-active db)
      (let ((keys (unless all-p
                    (mapcar (lambda (m)
                              (cons (%table-constraint-key db (car m))
                                    (first (cdr m))))
                            resolved))))
        (with-type-catalog-lock
          (let ((st (or (gethash db *db-deferred-constraints*)
                        (setf (gethash db *db-deferred-constraints*)
                              (make-deferred-constraints-state)))))
            (if all-p
                (progn
                  (setf (deferred-constraints-state-all-mode st) mode)
                  (when (deferred-constraints-state-modes st)
                    (clrhash (deferred-constraints-state-modes st))))
                (let ((ht (or (deferred-constraints-state-modes st)
                              (setf (deferred-constraints-state-modes st)
                                    (make-hash-table :test 'equal)))))
                  (dolist (k keys)
                    (setf (gethash k ht) mode))))))))
    (make-exec-result :command-p t :tag "SET CONSTRAINTS")))

(defvar *db-alter-multi-lock*
  #+sbcl (sb-thread:make-mutex :name "asql-alter-multi-lock")
  #-sbcl nil
  "Outer lock serializing ALTER constraint/multi-action DDL (strictly outside *DB-TYPE-CATALOG-LOCK*).")

(defvar *in-alter-multi-lock* nil)

(defun %call-with-alter-multi-lock (fn)
  (if *in-alter-multi-lock*
      (funcall fn)
      (let ((*in-alter-multi-lock* t))
        #+sbcl (sb-thread:with-mutex (*db-alter-multi-lock*) (funcall fn))
        #-sbcl (funcall fn))))

(defun exec-alter-add-constraint (db stmt)
  "ALTER TABLE tbl ADD [CONSTRAINT cname] (PRIMARY KEY | UNIQUE | CHECK | FOREIGN KEY) ...
Validates existing rows (unless NOT VALID), updates catalog metadata, and clears caches."
  (%call-with-alter-multi-lock
   (lambda ()
     (let* ((tname (asql.sql::stmt-alter-add-constraint-table stmt))
         (cname (asql.sql::stmt-alter-add-constraint-cname stmt))
         (kind (asql.sql::stmt-alter-add-constraint-kind stmt))
         (req-cols (asql.sql::stmt-alter-add-constraint-columns stmt))
         (fk-def (asql.sql::stmt-alter-add-constraint-fk-def stmt))
         (check-expr (asql.sql::stmt-alter-add-constraint-check-expr stmt))
         (not-valid (asql.sql::stmt-alter-add-constraint-not-valid stmt))
         (nnd (asql.sql::stmt-alter-add-constraint-nulls-not-distinct stmt))
         (deferrable (asql.sql::stmt-alter-add-constraint-deferrable stmt))
         (init-deferred (asql.sql::stmt-alter-add-constraint-initially-deferred stmt))
         (tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (cnames (table-col-names tbl))
         (rows (asql-table-rows tbl))
         (reg-payload nil)
         (nnd-uc nil)
         (def-col-idxs nil))
    (when (and (postgres-dialect-p) (not deferrable) init-deferred)
      (error 'sql-runtime-error :code "42601"
             :message "constraint declared INITIALLY DEFERRED must be DEFERRABLE"))
    (when (and cname (postgres-dialect-p) (%lookup-table-constraint db tbl cname))
      (error 'sql-runtime-error :code "42710"
             :message (format nil "constraint \"~A\" for relation \"~A\" already exists"
                              cname tname)))
    (labels ((resolve-col-idxs (names)
               (let ((seen (make-hash-table :test 'equal))
                     (idxs nil))
                 (dolist (cn names (nreverse idxs))
                   (let ((pos (position cn cnames :test #'string=)))
                     (unless pos
                       (error 'sql-runtime-error :code "42703"
                              :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                                               cn tname)))
                     (when (gethash cn seen)
                       (error 'sql-runtime-error :code "42701"
                              :message (format nil "column \"~A\" appears twice in constraint" cn)))
                     (setf (gethash cn seen) t)
                     (push pos idxs)))))
             (validate-unique-on-rows (idxs nulls-not-distinct-p err-label)
               (let ((seen (make-hash-table :test 'equal)))
                 (dolist (r rows)
                   (let ((key (mapcar (lambda (i) (aref r i)) idxs)))
                     (unless (and (not nulls-not-distinct-p)
                                  (some #'sql-null-p key))
                       (when (nth-value 1 (gethash key seen))
                         (error 'sql-runtime-error :code "23505"
                                :message (format nil "duplicate key value violates ~A constraint~@[ \"~A\"~]"
                                                 err-label cname)))
                       (setf (gethash key seen) t)))))))
      (ecase kind
        (:primary-key
         (when not-valid
           (error 'sql-runtime-error :code "0A000"
                  :message "PRIMARY KEY constraints cannot be marked NOT VALID"))
         (when (some #'colinfo-primary-key cols)
           (error 'sql-runtime-error :code "42P16"
                  :message (format nil "multiple primary keys for table \"~A\" are not allowed"
                                   tname)))
         (let ((idxs (resolve-col-idxs req-cols)))
           (dolist (r rows)
             (dolist (idx idxs)
               (when (sql-null-p (aref r idx))
                 (error 'sql-runtime-error :code "23502"
                        :message (format nil "column \"~A\" contains null values"
                                         (colinfo-name (aref cols idx)))))))
           (validate-unique-on-rows idxs t "primary key")
           (let ((newcols (make-array (length cols))))
             (dotimes (i (length cols))
               (setf (aref newcols i) (copy-colinfo (aref cols i))))
             (let ((ord 1))
               (dolist (idx idxs)
                 (let ((ci (aref newcols idx)))
                   (setf (colinfo-primary-key ci) t
                         (colinfo-not-null ci) t
                         (colinfo-pk-ordinal ci) ord)
                   (incf ord))))
             (setf (asql-table-columns tbl) newcols)
             (when (and (postgres-dialect-p) deferrable)
               (setq def-col-idxs idxs))
             (setq reg-payload (copy-list req-cols)))))
        (:unique
         (when not-valid
           (error 'sql-runtime-error :code "0A000"
                  :message "UNIQUE constraints cannot be marked NOT VALID"))
         (let ((idxs (resolve-col-idxs req-cols))
               (uc (copy-list req-cols)))
           (validate-unique-on-rows idxs nnd "unique")
           (push uc (asql-table-uniques tbl))
           (when nnd (setq nnd-uc uc))
           (when (and (postgres-dialect-p) deferrable)
             (setq def-col-idxs idxs))
           (setq reg-payload uc)))
        (:check
         (unless check-expr
           (error 'sql-runtime-error :code "42601"
                  :message "CHECK constraint missing expression"))
         (%pg-validate-check-expr-syscols check-expr cnames)
         (let ((bare-cols (make-array (length cols))))
           (dotimes (i (length cols))
             (let ((nc (copy-colinfo (aref cols i))))
               (setf (colinfo-checks nc) nil)
               (setf (aref bare-cols i) nc)))
           (let ((probe (make-asql-table :name (asql-table-name tbl)
                                         :columns bare-cols
                                         :rows rows
                                         :checks (list check-expr))))
             (unless not-valid
               (validate-checks probe rows db nil))))
         (push check-expr (asql-table-checks tbl))
         (setq reg-payload check-expr))
        (:foreign-key
         (unless fk-def
           (error 'sql-runtime-error :code "42601"
                  :message "FOREIGN KEY constraint missing REFERENCES clause"))
         (let* ((idxs (resolve-col-idxs req-cols))
                (ptname (asql.sql::fk-def-parent fk-def))
                (ptbl (or (find-table-for-query db ptname)
                          (error 'sql-runtime-error :code "42P01"
                                 :message (format nil "relation \"~A\" does not exist" ptname))))
                (pcols-req (asql.sql::fk-def-cols fk-def))
                (pcols-eff (or pcols-req
                               (let ((pk nil))
                                 (dotimes (i (length (asql-table-columns ptbl)))
                                   (let ((c (aref (asql-table-columns ptbl) i)))
                                     (when (colinfo-primary-key c)
                                       (push (cons (if (> (colinfo-pk-ordinal c) 0)
                                                       (colinfo-pk-ordinal c) 1)
                                                   (colinfo-name c))
                                             pk))))
                                 (mapcar #'cdr (sort pk #'< :key #'car)))))
                (pcnames (table-col-names ptbl)))
           (declare (ignore idxs))
           (unless pcols-eff
             (error 'sql-runtime-error :code (if (postgres-dialect-p) "42704" "42830")
                    :message (format nil "there is no primary key for referenced table \"~A\"" ptname)))
           (unless (= (length req-cols) (length pcols-eff))
             (error 'sql-runtime-error :code "42830"
                    :message "number of referencing and referenced columns for foreign key disagrees"))
           (dolist (pc pcols-eff)
             (unless (member pc pcnames :test #'string=)
               (error 'sql-runtime-error :code "42703"
                      :message (format nil "column \"~A\" referenced in foreign key constraint does not exist" pc))))
           (let* ((fk-entry (list (copy-list req-cols) fk-def))
                  (bare-cols (make-array (length cols))))
             (dotimes (i (length cols))
               (let ((nc (copy-colinfo (aref cols i))))
                 (setf (colinfo-fks nc) nil)
                 (setf (aref bare-cols i) nc)))
             (let ((probe (make-asql-table :name (asql-table-name tbl)
                                           :columns bare-cols
                                           :rows rows
                                           :foreign-keys (list fk-entry))))
               (unless not-valid
                 (let ((prev-fk (asql-db-foreign-keys db)))
                   (unwind-protect
                        (progn
                          (when (postgres-dialect-p)
                            (setf (asql-db-foreign-keys db) t))
                          (let ((*fk-validation-child-temp-p* (table-temp-p db tbl)))
                            (validate-foreign-keys probe rows db t)))
                     (setf (asql-db-foreign-keys db) prev-fk))))
               (push fk-entry (asql-table-foreign-keys tbl))
               (setq reg-payload fk-entry))))))
      (when nnd-uc
        (%unique-nnd-register db tbl nnd-uc))
      (when (and (postgres-dialect-p) deferrable def-col-idxs)
        (%unique-deferrable-register db tbl def-col-idxs
                                     :name cname
                                     :kind (if (eq kind :primary-key) :pk :unique)
                                     :deferrable t
                                     :initially-deferred (and init-deferred t)))
      (when cname
        (%register-table-constraint db tbl cname kind reg-payload))
      (setf (asql-table-col-hash tbl) nil
            (asql-table-col-names-cache tbl) nil)
      (clear-table-row-caches tbl)
      (db-mark-table-dirty db tname)
      (db-mark-schema-dirty db)
      (make-exec-result :command-p t :tag "ALTER TABLE"))))))

(defun %clone-table-columns (cols)
  "Return a fresh vector of copied COLINFO structs."
  (let ((newcols (make-array (length cols))))
    (dotimes (i (length cols) newcols)
      (setf (aref newcols i) (copy-colinfo (aref cols i))))))

(defun %has-registered-constraint-kind-p (db tbl kind)
  "T when TBL has any explicitly registered constraint of KIND on DB."
  (when (and db tbl)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-table-constraints*))
             (entries (and ht (gethash (%table-constraint-key db tbl) ht))))
        (not (null (find kind entries :key #'second :test #'eq)))))))

(defun %unregister-table-constraints-matching (db tbl pred)
  "Remove all registered constraints on TBL for which (funcall PRED entry) is true."
  (when (and db tbl)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-table-constraints*))
             (tkey (%table-constraint-key db tbl))
             (entries (and ht (gethash tkey ht))))
        (when entries
          (let ((kept (remove-if pred entries)))
            (if kept
                (setf (gethash tkey ht) kept)
                (remhash tkey ht))))))))

(defun %find-default-constraint (db tbl cname)
  "Infer (CNAME KIND PAYLOAD) for PostgreSQL default constraint names on TBL:
<table>_pkey (only if no explicit :primary-key name is registered),
<table>_<col>_key, <table>_<col>_fkey."
  (let* ((base (base-table-name (asql-table-name tbl)))
         (cols (asql-table-columns tbl)))
    (when (and (some #'colinfo-primary-key cols)
               (string= cname (concatenate 'string base "_pkey"))
               (not (%has-registered-constraint-kind-p db tbl :primary-key)))
      (return-from %find-default-constraint (list cname :primary-key :default-pk)))
    (dotimes (i (length cols))
      (let* ((ci (aref cols i))
             (col (colinfo-name ci)))
        (when (and (colinfo-unique ci)
                   (string= cname (concatenate 'string base "_" col "_key")))
          (return-from %find-default-constraint (list cname :unique (cons :col-unique i))))
        (when (and (colinfo-fks ci)
                   (string= cname (concatenate 'string base "_" col "_fkey")))
          (return-from %find-default-constraint (list cname :foreign-key (cons :col-fk i))))))
    nil))

(defun %alter-same-col-set-p (cols-a cols-b)
  "T when COLS-A and COLS-B contain the exact same set of column names."
  (and (= (length cols-a) (length cols-b))
       (every (lambda (c) (member c cols-b :test #'string=)) cols-a)))

(defun %fk-def-matches-parent-pk-p (db ptbl ctbl fk-def pk-cols)
  "T when FK-DEF on CTBL resolves directly to PTBL and matches its exact PK-COLS set."
  (when fk-def
    (let* ((pname (asql.sql::fk-def-parent fk-def))
           (resolved (if (table-temp-p db ctbl)
                         (find-table-for-query db pname)
                         (find-table db pname))))
      (when (eq resolved ptbl)
        (let ((pcols (or (asql.sql::fk-def-cols fk-def) pk-cols)))
          (%alter-same-col-set-p pk-cols pcols))))))

(defun %drop-dependent-pk-fks (db pkey ptbl pk-cols)
  "Remove all FOREIGN KEY constraints (including self-references) referencing
PKEY/PTBL's exact PK-COLS set.  Marks modified child tables dirty."
  (let ((targets nil))
    (dolist (spec (fk-child-specs-referencing db pkey ptbl))
      (let* ((ctbl (first spec))
             (pcols (fk-parent-col-names db (third spec) (asql-table-name ctbl))))
        (when (%alter-same-col-set-p pk-cols pcols)
          (pushnew ctbl targets :test #'eq))))
    (dolist (ctbl targets)
      (let ((newcols (%clone-table-columns (asql-table-columns ctbl)))
            (changed nil)
            (removed-fks nil))
        (dotimes (i (length newcols))
          (let* ((ci (aref newcols i))
                 (fks (colinfo-fks ci)))
            (when fks
              (let ((kept nil))
                (dolist (fk fks)
                  (if (%fk-def-matches-parent-pk-p db ptbl ctbl fk pk-cols)
                      (progn
                        (push fk removed-fks)
                        (setq changed t))
                      (push fk kept)))
                (setf (colinfo-fks ci) (nreverse kept))))))
        (let ((tfks (asql-table-foreign-keys ctbl)))
          (when tfks
            (let ((kept nil))
              (dolist (entry tfks)
                (if (%fk-def-matches-parent-pk-p db ptbl ctbl (second entry) pk-cols)
                    (progn
                      (push entry removed-fks)
                      (setq changed t))
                    (push entry kept)))
              (when removed-fks
                (setf (asql-table-foreign-keys ctbl) (nreverse kept))))))
        (when changed
          (setf (asql-table-columns ctbl) newcols)
          (when removed-fks
            (%unregister-table-constraints-matching
             db ctbl
             (lambda (ent)
               (and (eq (second ent) :foreign-key)
                    (or (member (third ent) removed-fks :test #'eq)
                        (and (consp (third ent))
                             (member (second (third ent)) removed-fks :test #'eq)))))))
          (setf (asql-table-col-hash ctbl) nil
                (asql-table-col-names-cache ctbl) nil)
          (clear-table-row-caches ctbl)
          (db-mark-table-dirty db (asql-table-name ctbl)))))))

(defun %find-unnamed-table-level-default-constraint (db tbl cname)
  "Infer (CNAME KIND PAYLOAD) for an unnamed table-level UNIQUE / FOREIGN KEY
constraint on TBL matching PostgreSQL's default <table>_<c1>_..._key / _fkey name.
Skips any payload EQ to an entry explicitly registered in *DB-TABLE-CONSTRAINTS*,
and searches from the end so original CREATE TABLE constraints take precedence
over later unnamed ALTER TABLE additions."
  (let* ((base (base-table-name (asql-table-name tbl)))
         (con-entries (with-type-catalog-lock
                        (let ((ht (gethash db *db-table-constraints*)))
                          (and ht (copy-list (gethash (%table-constraint-key db tbl) ht)))))))
    (flet ((registered-p (kind payload)
             (some (lambda (ce)
                     (and (eq (second ce) kind)
                          (eq (third ce) payload)))
                   con-entries)))
      (let ((uc (find-if (lambda (u)
                           (and (consp u) (every #'stringp u)
                                (string= cname (format nil "~A~{_~A~}_key" base u))
                                (not (registered-p :unique u))))
                         (asql-table-uniques tbl)
                         :from-end t)))
        (when uc
          (return-from %find-unnamed-table-level-default-constraint
            (list cname :unique uc))))
      (let ((fk (find-if (lambda (e)
                           (and (consp e) (consp (first e)) (every #'stringp (first e))
                                (string= cname (format nil "~A~{_~A~}_fkey" base (first e)))
                                (not (registered-p :foreign-key e))))
                         (asql-table-foreign-keys tbl)
                         :from-end t)))
        (when fk
          (return-from %find-unnamed-table-level-default-constraint
            (list cname :foreign-key fk)))))
    nil))

(defun exec-alter-drop-constraint (db tname cname &key if-exists cascade)
  "ALTER TABLE tname DROP CONSTRAINT [IF EXISTS] cname [CASCADE | RESTRICT].
Removes named constraints (or PG default *_pkey / *_key / *_fkey names),
clearing caches and marking the table and schema dirty."
  (%call-with-alter-multi-lock
   (lambda ()
     (let* ((tbl (require-table db tname))
            (named-entry (%lookup-table-constraint db tbl cname))
            (entry (or named-entry
                       (%find-default-constraint db tbl cname)
                       (%find-unnamed-table-level-default-constraint db tbl cname))))
       (unless entry
         (when if-exists
           (return-from exec-alter-drop-constraint
             (make-exec-result :command-p t :tag "ALTER TABLE")))
         (error 'sql-runtime-error :code "42704"
                :message (format nil "constraint \"~A\" of relation \"~A\" does not exist"
                                 cname tname)))
       (let ((kind (second entry))
             (payload (third entry))
             (cols (asql-table-columns tbl)))
         (ecase kind
           (:primary-key
            (let ((pk-idxs (loop for i below (length cols)
                                 when (colinfo-primary-key (aref cols i))
                                   collect i)))
              (when (postgres-dialect-p)
                (let ((pkey (if (table-temp-p db tbl) tname (db-catalog-key db tname)))
                      (pk-cols (mapcar (lambda (i) (colinfo-name (aref cols i))) pk-idxs)))
                  (if cascade
                      (%drop-dependent-pk-fks db pkey tbl pk-cols)
                      (dolist (spec (fk-child-specs-referencing db pkey tbl))
                        (let* ((ctbl (first spec))
                               (pcols (fk-parent-col-names db (third spec) (asql-table-name ctbl))))
                          (when (%alter-same-col-set-p pk-cols pcols)
                            (error 'sql-runtime-error :code "2BP01"
                                   :message (format nil "cannot drop constraint ~A on table ~A because other objects depend on it"
                                                    cname tname))))))))
              (let ((newcols (%clone-table-columns (asql-table-columns tbl))))
                (dotimes (i (length newcols))
                  (let ((ci (aref newcols i)))
                    (when (colinfo-primary-key ci)
                      (setf (colinfo-primary-key ci) nil
                            (colinfo-pk-ordinal ci) 0
                            (colinfo-pk-desc ci) nil
                            (colinfo-autoincrement ci) nil))))
                (setf (asql-table-columns tbl) newcols))
              (if named-entry
                  (%unique-deferrable-unregister-by-name db tbl cname)
                  (unless (%unique-deferrable-unregister-by-name db tbl cname)
                    (when pk-idxs
                      (%unique-deferrable-unregister-unnamed db tbl pk-idxs :kind :pk))))))
           (:unique
            (cond
              ((and (consp payload) (eq (car payload) :col-unique))
               (let ((newcols (%clone-table-columns cols)))
                 (setf (colinfo-unique (aref newcols (cdr payload))) nil)
                 (setf (asql-table-columns tbl) newcols))
               (if named-entry
                   (%unique-deferrable-unregister-by-name db tbl cname)
                   (unless (%unique-deferrable-unregister-by-name db tbl cname)
                     (%unique-deferrable-unregister-unnamed db tbl (list (cdr payload))
                                                            :kind :unique))))
              (t
               (let* ((us (asql-table-uniques tbl))
                      (target (or (find payload us :test #'eq)
                                  (find payload us :test #'equal))))
                 (when target
                   (%unique-nnd-unregister db tbl target)
                   (setf (asql-table-uniques tbl) (remove target us :test #'eq :count 1)))
                 (if named-entry
                     (%unique-deferrable-unregister-by-name db tbl cname)
                     (unless (%unique-deferrable-unregister-by-name db tbl cname)
                       (when target
                         (let* ((cnames (table-col-names tbl))
                                (idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) target)))
                           (when (and idxs (every #'integerp idxs))
                             (%unique-deferrable-unregister-unnamed db tbl idxs
                                                                    :kind :unique))))))))))
           (:check
            (let* ((cks (asql-table-checks tbl))
                   (target (or (find payload cks :test #'eq)
                               (find payload cks :test #'equal))))
              (when target
                (setf (asql-table-checks tbl) (remove target cks :test #'eq :count 1)))))
           (:foreign-key
            (cond
              ((and (consp payload) (eq (car payload) :col-fk))
               (let ((newcols (%clone-table-columns cols)))
                 (setf (colinfo-fks (aref newcols (cdr payload))) nil)
                 (setf (asql-table-columns tbl) newcols)))
              (t
               (let* ((fks (asql-table-foreign-keys tbl))
                      (target (or (find payload fks :test #'eq)
                                  (find payload fks :test #'equal))))
                 (when target
                   (setf (asql-table-foreign-keys tbl) (remove target fks :test #'eq :count 1))))))))
         (%unregister-table-constraint db tbl cname)
         (setf (asql-table-col-hash tbl) nil
               (asql-table-col-names-cache tbl) nil)
         (clear-table-row-caches tbl)
         (db-mark-table-dirty db tname)
         (db-mark-schema-dirty db)
         (make-exec-result :command-p t :tag "ALTER TABLE"))))))

(defun exec-alter-column-set-not-null (db tname cname)
  "ALTER TABLE tname ALTER COLUMN cname SET NOT NULL.
Refuses with SQLSTATE 23502 if any existing row contains NULL in CNAME."
  (let* ((tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (pos (position cname (table-col-names tbl) :test #'string=)))
    (unless pos
      (error 'sql-runtime-error :code "42703"
             :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                              cname tname)))
    (dolist (r (asql-table-rows tbl))
      (when (sql-null-p (aref r pos))
        (error 'sql-runtime-error :code "23502"
               :message (format nil "column \"~A\" of relation \"~A\" contains null values"
                                cname tname))))
    (let ((newcols (%clone-table-columns cols)))
      (setf (colinfo-not-null (aref newcols pos)) t
            (colinfo-not-null-declared (aref newcols pos)) t)
      (setf (asql-table-columns tbl) newcols))
    (setf (asql-table-col-hash tbl) nil
          (asql-table-col-names-cache tbl) nil)
    (clear-table-row-caches tbl)
    (db-mark-table-dirty db tname)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defun exec-alter-column-drop-not-null (db tname cname)
  "ALTER TABLE tname ALTER COLUMN cname DROP NOT NULL.
Refuses with SQLSTATE 42P16 if CNAME belongs to a PRIMARY KEY."
  (let* ((tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (pos (position cname (table-col-names tbl) :test #'string=)))
    (unless pos
      (error 'sql-runtime-error :code "42703"
             :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                              cname tname)))
    (when (colinfo-primary-key (aref cols pos))
      (error 'sql-runtime-error :code "42P16"
             :message (format nil "column \"~A\" is in a primary key" cname)))
    (let ((newcols (%clone-table-columns cols)))
      (setf (colinfo-not-null (aref newcols pos)) nil
            (colinfo-not-null-declared (aref newcols pos)) nil)
      (setf (asql-table-columns tbl) newcols))
    (setf (asql-table-col-hash tbl) nil
          (asql-table-col-names-cache tbl) nil)
    (clear-table-row-caches tbl)
    (db-mark-table-dirty db tname)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defun %replace-table-constraint-fk (db tbl old-fk old-tfk new-fk new-tfk)
  "Replace registered :FOREIGN-KEY entries referencing OLD-FK / OLD-TFK on TBL
with fresh entry lists pointing to NEW-FK / NEW-TFK.  Never mutates existing
entry lists in place so %SNAPSHOT-TABLE-CONSTRAINTS stays rollback-safe."
  (when (and db tbl)
    (with-type-catalog-lock
      (let* ((ht (gethash db *db-table-constraints*))
             (tkey (%table-constraint-key db tbl))
             (entries (and ht (gethash tkey ht))))
        (when entries
          (let ((changed nil)
                (updated nil))
            (dolist (ent entries)
              (let ((ename (first ent))
                    (kind (second ent))
                    (payload (third ent)))
                (cond
                  ((and (eq kind :foreign-key)
                        old-tfk
                        (or (eq payload old-tfk)
                            (and (consp payload) (consp (cdr payload))
                                 (eq (second payload) old-fk))))
                   (setq changed t)
                   (push (list ename kind new-tfk) updated))
                  ((and (eq kind :foreign-key) (eq payload old-fk))
                   (setq changed t)
                   (push (list ename kind new-fk) updated))
                  (t
                   (push ent updated)))))
            (when changed
              (setf (gethash tkey ht) (nreverse updated)))))))))

(defun exec-alter-constraint (db tname cname deferrable-p init-deferred-p)
  "ALTER TABLE tname ALTER CONSTRAINT cname [NOT] DEFERRABLE [INITIALLY DEFERRED|IMMEDIATE].
Looks up CNAME on TNAME via %FIND-MATCHING-CONSTRAINTS, rejects non-PG dialects
with SQL-UNSUPPORTED-ERROR, missing constraints with 42704, and non-FK constraints
with 55000 (PK/UNIQUE do not yet persist DEFERRABLE on catalog structs).
Updates a fresh copied FK-DEF atomically across COLINFO-FKS,
ASQL-TABLE-FOREIGN-KEYS, and *DB-TABLE-CONSTRAINTS*."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "ALTER TABLE ... ALTER CONSTRAINT is only supported in PostgreSQL dialect"))
  (when (and (not deferrable-p) init-deferred-p)
    (error 'sql-runtime-error :code "42601"
           :message "constraint declared INITIALLY DEFERRED must be DEFERRABLE"))
  (%call-with-alter-multi-lock
   (lambda ()
     (let* ((tbl (require-table db tname))
            (tbl-schema (cond ((table-temp-p db tbl) "pg_temp")
                              ((db-schema-qualifier (asql-table-name tbl)))
                              (t "public")))
            (qname (if (and (stringp cname) (not (position #\. cname)))
                       (concatenate 'string tbl-schema "." cname)
                       cname))
            (matches (remove-if-not (lambda (m) (eq (car m) tbl))
                                    (%find-matching-constraints db qname))))
       (unless matches
         (error 'sql-runtime-error :code "42704"
                :message (format nil "constraint \"~A\" of relation \"~A\" does not exist"
                                 cname tname)))
       (let* ((entry (cdr (first matches)))
              (kind (second entry))
              (payload (third entry)))
         (unless (eq kind :foreign-key)
           (if (eq kind :check)
               (error 'sql-runtime-error :code "55000"
                      :message (format nil "constraint \"~A\" of relation \"~A\" is not deferrable"
                                       cname tname))
               (error 'sql-runtime-error :code "55000"
                      :message (format nil "constraint \"~A\" of relation \"~A\" deferrability cannot be altered (only FOREIGN KEY constraints persist DEFERRABLE)"
                                       cname tname))))
         (multiple-value-bind (fk col-idx tfk-entry)
             (%resolve-single-fk-binding tbl payload)
           (unless (and fk (or col-idx tfk-entry))
             (error 'sql-runtime-error :code "42704"
                    :message (format nil "constraint \"~A\" of relation \"~A\" does not exist"
                                     cname tname)))
           (let ((new-fk (asql.sql::copy-fk-def fk))
                 (newcols nil)
                 (new-tfk-entry nil)
                 (new-tfks nil))
             (setf (asql.sql::fk-def-deferrable new-fk) (and deferrable-p t)
                   (asql.sql::fk-def-initially-deferred new-fk) (and deferrable-p init-deferred-p t))
             (when col-idx
               (setq newcols (%clone-table-columns (asql-table-columns tbl)))
               (setf (colinfo-fks (aref newcols col-idx))
                     (mapcar (lambda (x) (if (eq x fk) new-fk x))
                             (colinfo-fks (aref newcols col-idx)))))
             (when tfk-entry
               (setq new-tfk-entry (list (copy-list (first tfk-entry)) new-fk)
                     new-tfks (mapcar (lambda (x) (if (eq x tfk-entry) new-tfk-entry x))
                                      (asql-table-foreign-keys tbl))))
             (when newcols
               (setf (asql-table-columns tbl) newcols))
             (when tfk-entry
               (setf (asql-table-foreign-keys tbl) new-tfks))
             (%replace-table-constraint-fk db tbl fk tfk-entry new-fk new-tfk-entry)
             (setf (asql-table-col-hash tbl) nil
                   (asql-table-col-names-cache tbl) nil)
             (clear-table-row-caches tbl)
             (db-mark-table-dirty db tname)
             (db-mark-schema-dirty db)
             (make-exec-result :command-p t :tag "ALTER TABLE"))))))))

(defun %pg-check-alter-expr-restrictions (expr allow-cols-p context-label)
  "Reject subqueries (and optionally column references) inside EXPR with 0A000."
  (when expr
    (walk-expr
     (lambda (x)
       (cond
         ((and (not allow-cols-p) (asql.sql::col-expr-p x))
          (error 'sql-runtime-error :code "0A000"
                 :message (format nil "cannot use column reference in ~A" context-label)))
         ((or (asql.sql::subquery-expr-p x)
              (asql.sql::exists-expr-p x)
              (and (asql.sql::in-expr-p x) (asql.sql::in-expr-query x)))
          (error 'sql-runtime-error :code "0A000"
                 :message (format nil "cannot use subquery in ~A" context-label)))))
     expr)))

(defun exec-alter-column-set-default (db tname cname expr expr-text)
  "ALTER TABLE tname ALTER COLUMN cname SET DEFAULT expr.
Rejects non-PG dialects, missing columns (42703), generated columns (42601),
and column/subquery references (0A000).  Copies COLINFO cleanly without
mutating existing rows."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "ALTER TABLE ... ALTER COLUMN ... SET DEFAULT is only supported in PostgreSQL dialect"))
  (%call-with-alter-multi-lock
   (lambda ()
     (let* ((tbl (require-table db tname))
            (cols (asql-table-columns tbl))
            (pos (position cname (table-col-names tbl) :test #'string=)))
       (unless pos
         (error 'sql-runtime-error :code "42703"
                :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                                 cname tname)))
       (when (colinfo-generated-expr (aref cols pos))
         (error 'sql-runtime-error :code "42601"
                :message (format nil "column \"~A\" of relation \"~A\" is a generated column"
                                 cname tname)))
       (unless expr
         (error 'sql-runtime-error :code "42601"
                :message "DEFAULT expression is missing"))
       (%pg-check-alter-expr-restrictions expr nil "DEFAULT expression")
       (let ((newcols (%clone-table-columns cols))
             (txt (if (and (stringp expr-text) (> (length expr-text) 0))
                      expr-text
                      (expr->text expr))))
         (setf (colinfo-default (aref newcols pos)) expr
               (colinfo-default-text (aref newcols pos)) txt)
         (setf (asql-table-columns tbl) newcols))
       (setf (asql-table-col-hash tbl) nil
             (asql-table-col-names-cache tbl) nil)
       (clear-table-row-caches tbl)
       (db-mark-table-dirty db tname)
       (db-mark-schema-dirty db)
       (make-exec-result :command-p t :tag "ALTER TABLE")))))

(defun exec-alter-column-drop-default (db tname cname)
  "ALTER TABLE tname ALTER COLUMN cname DROP DEFAULT.
Rejects non-PG dialects, missing columns (42703), and generated columns (42601).
Copies COLINFO cleanly without mutating existing rows."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "ALTER TABLE ... ALTER COLUMN ... DROP DEFAULT is only supported in PostgreSQL dialect"))
  (%call-with-alter-multi-lock
   (lambda ()
     (let* ((tbl (require-table db tname))
            (cols (asql-table-columns tbl))
            (pos (position cname (table-col-names tbl) :test #'string=)))
       (unless pos
         (error 'sql-runtime-error :code "42703"
                :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                                 cname tname)))
       (when (colinfo-generated-expr (aref cols pos))
         (error 'sql-runtime-error :code "42601"
                :message (format nil "column \"~A\" of relation \"~A\" is a generated column"
                                 cname tname)))
       (let ((newcols (%clone-table-columns cols)))
         (setf (colinfo-default (aref newcols pos)) nil
               (colinfo-default-text (aref newcols pos)) nil)
         (setf (asql-table-columns tbl) newcols))
       (setf (asql-table-col-hash tbl) nil
             (asql-table-col-names-cache tbl) nil)
       (clear-table-row-caches tbl)
       (db-mark-table-dirty db tname)
       (db-mark-schema-dirty db)
       (make-exec-result :command-p t :tag "ALTER TABLE")))))

(defun %pg-default-type-family (type-str)
  "Canonical PG type family for TYPE-STR (reusing %PG-FK-TYPE-FAMILY-NAME)."
  (when (stringp type-str)
    (let* ((raw (pg-trim-ws type-str))
           (len (length raw)))
      (cond
        ((zerop len) nil)
        ((and (>= len 2) (string= (subseq raw (- len 2)) "[]"))
         (let ((efam (%pg-fk-type-family-name (%pg-base-type-name (subseq raw 0 (- len 2))))))
           (and efam (cons :array efam))))
        (t (%pg-fk-type-family-name (%pg-base-type-name raw)))))))

(defun %pg-default-expr-type-family (dflt orig-type-str)
  "Determine the effective PG type family of column default AST DFLT on a column
whose original declared type is ORIG-TYPE-STR.  Returns (values FAM NULL-LIT-P EFF-TYPE-STR).
Never evaluates DFLT (so volatile defaults like NEXTVAL are never consumed)."
  (cond
    ((and (asql.sql::lit-expr-p dflt)
          (let ((lv (asql.sql::lit-expr-value dflt)))
            (or (eq lv :null) (sql-null-p lv))))
     (values nil t nil))
    ((asql.sql::cast-expr-p dflt)
     (let* ((ct (asql.sql::cast-expr-type dflt))
            (cf (%pg-default-type-family ct)))
       (if cf
           (values cf nil ct)
           (if (and (stringp ct) (> (length (pg-trim-ws ct)) 0))
               (values nil nil ct)
               (values (%pg-default-type-family orig-type-str) nil orig-type-str)))))
    ((and (asql.sql::lit-expr-p dflt)
          (integerp (asql.sql::lit-expr-value dflt)))
     (values (or (%pg-default-type-family orig-type-str) :int) nil (or orig-type-str "INTEGER")))
    ((and (asql.sql::lit-expr-p dflt)
          (floatp (asql.sql::lit-expr-value dflt)))
     (values (or (%pg-default-type-family orig-type-str) :float) nil (or orig-type-str "DOUBLE PRECISION")))
    (t
     (values (%pg-default-type-family orig-type-str) nil orig-type-str))))

(defun %pg-default-norm-type-name (type-str)
  "Normalized uppercase base type name preserving [] array suffix, or \"\"."
  (if (not (stringp type-str))
      ""
      (let* ((raw (pg-trim-ws type-str))
             (len (length raw)))
        (if (and (>= len 2) (string= (subseq raw (- len 2)) "[]"))
            (concatenate 'string (%pg-base-type-name (subseq raw 0 (- len 2))) "[]")
            (%pg-base-type-name raw)))))

(defun %pg-default-assignment-compatible-p (src-fam dst-fam &optional src-type-str dst-type-str)
  "T when PostgreSQL 17 permits automatic/assignment conversion of an existing
column DEFAULT from SRC-FAM to DST-FAM during ALTER COLUMN ... TYPE.
Matches live PG 17.12:
  - identical family: OK (e.g. int2/4/8, varchar/text, time/timetz, timestamp/timestamptz)
  - any type -> :text: OK (assignment cast via type output)
  - (:array . e1) -> (:array . e2): recurse element-wise
  - numeric <-> numeric (:int, :numeric, :float): OK
  - :date <-> :timestamp, :timestamp -> :time: OK
  - :time -> :date/:timestamp, :date -> :time: REJECT (42804)
  - :json <-> :jsonb, :cidr <-> :inet: OK
  - :text -> non-:text (e.g. int/numeric/bool/date/json/bytea): REJECT (42804)
  - :int <-> :bool, :int -> :date: REJECT (42804)
  - unknown types (either family NIL): fail closed unless normalized base names match."
  (cond
    ((eq dst-fam :text) t)
    ((or (null src-fam) (null dst-fam))
     (let ((sb (%pg-default-norm-type-name src-type-str))
           (db (%pg-default-norm-type-name dst-type-str)))
       (and (> (length sb) 0) (string= sb db))))
    ((and (consp src-fam) (eq (car src-fam) :array)
          (consp dst-fam) (eq (car dst-fam) :array))
     (flet ((strip-arr (s)
              (let ((tr (and (stringp s) (pg-trim-ws s))))
                (and tr (>= (length tr) 2)
                     (string= (subseq tr (- (length tr) 2)) "[]")
                     (subseq tr 0 (- (length tr) 2))))))
       (%pg-default-assignment-compatible-p
        (cdr src-fam) (cdr dst-fam) (strip-arr src-type-str) (strip-arr dst-type-str))))
    ((equal src-fam dst-fam) t)
    ((and (member src-fam '(:int :numeric :float))
          (member dst-fam '(:int :numeric :float)))
     t)
    ((and (member src-fam '(:date :timestamp))
          (member dst-fam '(:date :timestamp)))
     t)
    ((and (eq src-fam :timestamp) (eq dst-fam :time))
     t)
    ((and (member src-fam '(:json :jsonb))
          (member dst-fam '(:json :jsonb)))
     t)
    ((and (member src-fam '(:cidr :inet))
          (member dst-fam '(:cidr :inet)))
     t)
    (t nil)))

(defun %pg-collect-dependent-gen-cols (newcols root-cname)
  "Return the fixed-point list of generated column names transitively depending on ROOT-CNAME."
  (let ((affected (list root-cname))
        (dep-gens nil)
        (changed t))
    (loop while changed do
      (setq changed nil)
      (dotimes (i (length newcols))
        (let* ((ci (aref newcols i))
               (gname (colinfo-name ci))
               (ge (colinfo-generated-expr ci)))
          (when (and ge
                     (not (member gname affected :test #'string=))
                     (some (lambda (an) (expr-mentions-column-p ge an)) affected))
            (push gname affected)
            (push gname dep-gens)
            (setq changed t)))))
    (nreverse dep-gens)))

(defun %pg-validate-fk-types-for-type-change (db orig-tbl target newcols affected-cols)
  "Check outgoing and incoming (including self-referencing) FK column-type
compatibility (42804) against candidate NEWCOLS on TARGET before any row-level
FK checks run (so type mismatches report 42804 instead of 23503, including on
empty tables)."
  (let* ((cols (asql-table-columns target))
         (tnames (table-col-names target))
         (orig-is-temp (table-temp-p db orig-tbl))
         (pkey (if orig-is-temp
                   (asql-table-name orig-tbl)
                   (db-catalog-key db (asql-table-name orig-tbl))))
         (out-specs nil))
    ;; Outgoing FKs (column-level + table-level) touching AFFECTED-COLS.
    (dotimes (i (length cols))
      (let* ((ci (aref cols i))
             (cn (colinfo-name ci))
             (fks (colinfo-fks ci)))
        (when (and fks (member cn affected-cols :test #'string=))
          (dolist (fk fks)
            (when (fk-def-p fk)
              (push (cons (list cn) fk) out-specs))))))
    (dolist (tfk (asql-table-foreign-keys target))
      (when (and (consp tfk)
                 (some (lambda (cn) (member cn affected-cols :test #'string=))
                       (first tfk)))
        (push (cons (first tfk) (second tfk)) out-specs)))
    (dolist (pair (nreverse out-specs))
      (let* ((child-cnames (car pair))
             (fk (cdr pair))
             (ptname (asql.sql::fk-def-parent fk))
             (resolved (if orig-is-temp
                           (find-table-for-query db ptname)
                           (find-table db ptname)))
             (ptbl (if (eq resolved orig-tbl) target resolved)))
        (when (and ptbl (fk-def-p fk))
          (let ((pcols (or (asql.sql::fk-def-cols fk) (%fk-parent-pk-cols ptbl)))
                (pcol-vec (asql-table-columns ptbl))
                (pnames (table-col-names ptbl)))
            (when (and pcols (= (length child-cnames) (length pcols)))
              (loop for ccn in child-cnames
                    for pcn in pcols
                    do (let ((cpos (position ccn tnames :test #'string=))
                             (ppos (position pcn pnames :test #'string=)))
                         (when (and cpos ppos
                                    (not (%pg-fk-types-compatible-p
                                          (aref cols cpos) (aref pcol-vec ppos))))
                           (error 'sql-runtime-error :code "42804"
                                  :message (format nil "foreign key constraint on \"~A\" cannot be implemented: incompatible types for column \"~A\""
                                                   (asql-table-name target) ccn))))))))))
    ;; Incoming FKs (including self-referencing FKs) referencing AFFECTED-COLS.
    (let ((pnames (table-col-names orig-tbl)))
      (dolist (spec (fk-child-specs-referencing db pkey orig-tbl))
        (let* ((ctbl (first spec))
               (cidx (second spec))
               (fk-spec (third spec))
               (pcols (fk-parent-col-names db fk-spec (asql-table-name ctbl)))
               (cidxs (if (listp cidx) cidx (list cidx))))
          (when (and pcols
                     (= (length pcols) (length cidxs))
                     (some (lambda (pc) (member pc affected-cols :test #'string=)) pcols))
            (let ((ccols (if (eq ctbl orig-tbl) newcols (asql-table-columns ctbl))))
              (loop for pc in pcols
                    for ci in cidxs
                    when (member pc affected-cols :test #'string=)
                    do (let ((ppos (position pc pnames :test #'string=)))
                         (when (and ppos
                                    (not (%pg-fk-types-compatible-p
                                          (aref ccols ci) (aref newcols ppos))))
                           (error 'sql-runtime-error :code "42804"
                                  :message (format nil "foreign key constraint on \"~A\" cannot be implemented: incompatible types for column \"~A\""
                                                   (asql-table-name ctbl) pc))))))))))))

(defun %pg-validate-col-fks-immediate (db target affected-cols newrows)
  "Immediately validate (with force-deferred=T) only the outgoing FKs on TARGET
that involve any column in AFFECTED-COLS, leaving unrelated deferred FKs untouched."
  (let* ((cols (asql-table-columns target))
         (affected-idxs nil)
         (tbl-fks (remove-if-not (lambda (tfk)
                                   (and (consp tfk)
                                        (some (lambda (cn) (member cn affected-cols :test #'string=))
                                              (first tfk))))
                                 (asql-table-foreign-keys target))))
    (dotimes (i (length cols))
      (let* ((ci (aref cols i))
             (cn (colinfo-name ci)))
        (when (and (colinfo-fks ci) (member cn affected-cols :test #'string=))
          (push i affected-idxs))))
    (setq affected-idxs (nreverse affected-idxs))
    (when (and newrows (or affected-idxs tbl-fks))
      (let ((bare-cols (make-array (length cols)))
            (prev-fk (asql-db-foreign-keys db)))
        (dotimes (i (length cols))
          (let ((nc (copy-colinfo (aref cols i))))
            (setf (colinfo-fks nc) nil)
            (setf (aref bare-cols i) nc)))
        (dolist (idx affected-idxs)
          (setf (colinfo-fks (aref bare-cols idx)) (colinfo-fks (aref cols idx))))
        (unwind-protect
             (progn
               (when (postgres-dialect-p)
                 (setf (asql-db-foreign-keys db) t))
               (if (table-temp-p db target)
                   (let ((orig-cols cols)
                         (orig-tfks (asql-table-foreign-keys target)))
                     (unwind-protect
                          (progn
                            (setf (asql-table-columns target) bare-cols
                                  (asql-table-foreign-keys target) tbl-fks)
                            (validate-foreign-keys target newrows db t :replace newrows))
                       (setf (asql-table-columns target) orig-cols
                             (asql-table-foreign-keys target) orig-tfks)))
                   (let ((probe (make-asql-table :name (asql-table-name target)
                                                 :columns bare-cols
                                                 :rows newrows
                                                 :foreign-keys tbl-fks)))
                     (validate-foreign-keys probe newrows db t :replace newrows))))
          (setf (asql-db-foreign-keys db) prev-fk))))))

(defun %pg-validate-incoming-fks-for-type-change (db tbl affected-cols newrows)
  "Check incoming child FK referential integrity (including self-referencing FKs)
against NEWROWS (23503) for FKs referencing any column in AFFECTED-COLS on TBL."
  (let* ((pkey (if (table-temp-p db tbl)
                   (asql-table-name tbl)
                   (db-catalog-key db (asql-table-name tbl))))
         (pnames (table-col-names tbl)))
    (dolist (spec (fk-child-specs-referencing db pkey tbl))
      (let* ((ctbl (first spec))
             (cidx (second spec))
             (fk-spec (third spec))
             (pcols (fk-parent-col-names db fk-spec (asql-table-name ctbl)))
             (cidxs (if (listp cidx) cidx (list cidx))))
        (when (and pcols
                   (= (length pcols) (length cidxs))
                   (some (lambda (pc) (member pc affected-cols :test #'string=)) pcols))
          (let ((pidxs (mapcar (lambda (pc) (position pc pnames :test #'string=)) pcols))
                (crows (if (eq ctbl tbl) newrows (asql-table-rows ctbl))))
            (when (every #'integerp pidxs)
              (let ((pkeys (make-hash-table :test 'equal)))
                (dolist (r newrows)
                  (let ((k (%fk-row-key r pidxs)))
                    (when k (setf (gethash k pkeys) t))))
                (dolist (cr crows)
                  (let ((ck (%fk-row-key cr cidxs)))
                    (when (and ck (not (nth-value 1 (gethash ck pkeys))))
                      (error 'sql-runtime-error :code "23503"
                             :message (format nil "update or delete on table \"~A\" violates foreign key constraint on table \"~A\""
                                              (asql-table-name tbl) (asql-table-name ctbl))))))))))))))

(defun exec-alter-column-type (db tname cname new-type-str using-expr &optional params)
  "ALTER TABLE tname ALTER COLUMN cname [SET DATA] TYPE new-type-str [USING using-expr].
Coerces every existing row value via EVAL-EXPR / SQL-CAST-PG into fresh row
vectors, verifies any existing DEFAULT expression coerces to NEW-TYPE-STR (42804),
recomputes dependent generated columns, and validates FK type compatibility (42804),
NOT NULL, CHECK, UNIQUE/PK, unique/expression indexes, outgoing FKs (including empty
tables), and incoming FKs (including self-referencing FKs) before committing atomically."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "ALTER TABLE ... ALTER COLUMN ... TYPE is only supported in PostgreSQL dialect"))
  (%call-with-alter-multi-lock
   (lambda ()
     (let* ((tbl (require-table db tname))
            (cols (asql-table-columns tbl))
            (pos (position cname (table-col-names tbl) :test #'string=)))
       (unless pos
         (error 'sql-runtime-error :code "42703"
                :message (format nil "column \"~A\" of relation \"~A\" does not exist"
                                 cname tname)))
       (unless (and (stringp new-type-str) (> (length (pg-trim-ws new-type-str)) 0))
         (error 'sql-runtime-error :code "42601"
                :message "ALTER COLUMN TYPE requires a valid type name"))
       (when (colinfo-generated-expr (aref cols pos))
         (error 'sql-runtime-error :code "42601"
                :message (format nil "cannot alter type of generated column \"~A\"" cname)))
       (%pg-check-alter-expr-restrictions using-expr t "transform expression")
       (let* ((newcols (%clone-table-columns cols))
              (orig-type (colinfo-type (aref cols pos)))
              (newcol (aref newcols pos))
              (dflt (colinfo-default newcol))
              (dep-gen-names (%pg-collect-dependent-gen-cols newcols cname))
              (affected-cols (cons cname dep-gen-names))
              (groups (list (cons (base-table-name (asql-table-name tbl))
                                  (table-col-name-vec tbl))))
              (cast-ast (asql.sql::make-cast-expr
                         :arg (or using-expr (asql.sql::make-col-expr :name cname))
                         :type new-type-str))
              (newrows nil))
         (setf (colinfo-type newcol) new-type-str
               (colinfo-type-given newcol) t)
         ;; Phase 0: verify existing DEFAULT has an automatic/assignment cast to NEW-TYPE-STR
         ;; (never evaluates DFLT, so explicit-only casts like text '42' -> int fail with 42804
         ;; and volatile sequence defaults like nextval() are never consumed).
         (when dflt
           (multiple-value-bind (src-fam null-lit-p eff-src-type)
               (%pg-default-expr-type-family dflt orig-type)
             (let ((dst-fam (%pg-default-type-family new-type-str)))
               (unless (or null-lit-p
                           (%pg-default-assignment-compatible-p
                            src-fam dst-fam eff-src-type new-type-str))
                 (error 'sql-runtime-error :code "42804"
                        :message (format nil "default for column \"~A\" cannot be cast automatically to type ~A"
                                         cname new-type-str))))))
         ;; Phase 1: coerce every existing row into a fresh vector (zero mutation of TBL).
         (dolist (r (asql-table-rows tbl))
           (let* ((ec (make-ectx :frame (row->frame groups r) :db db :params params))
                  (val (eval-expr cast-ast ec))
                  (nr (copy-seq r)))
             (setf (aref nr pos) val)
             (push nr newrows)))
         (setq newrows (nreverse newrows))
         ;; Phase 2: validate FK type compatibility (42804), recompute dependent generated
         ;; columns, and validate row-level constraints & FK integrity (23503).
         (flet ((validate-on (target)
                  (%pg-validate-fk-types-for-type-change db tbl target newcols affected-cols)
                  (when dep-gen-names
                    (dolist (nr newrows)
                      (compute-generated-columns target nr db params)))
                  (validate-rows target newrows db params)
                  (%pg-validate-col-fks-immediate db target affected-cols newrows)
                  (%pg-validate-incoming-fks-for-type-change db tbl affected-cols newrows)))
           (if (table-temp-p db tbl)
               (let ((orig-cols cols)
                     (orig-rows (asql-table-rows tbl))
                     (orig-shared (asql-table-rows-shared-p tbl))
                     (orig-col-hash (asql-table-col-hash tbl))
                     (orig-col-names-cache (asql-table-col-names-cache tbl))
                     (committed nil))
                 (unwind-protect
                      (progn
                        (setf (asql-table-columns tbl) newcols
                              (asql-table-rows tbl) newrows
                              (asql-table-rows-shared-p tbl) nil
                              (asql-table-col-hash tbl) nil
                              (asql-table-col-names-cache tbl) nil)
                        (clear-table-row-caches tbl)
                        (validate-on tbl)
                        (setq committed t))
                   (unless committed
                     (setf (asql-table-columns tbl) orig-cols
                           (asql-table-rows tbl) orig-rows
                           (asql-table-rows-shared-p tbl) orig-shared
                           (asql-table-col-hash tbl) orig-col-hash
                           (asql-table-col-names-cache tbl) orig-col-names-cache)
                     (clear-table-row-caches tbl))))
               (let ((probe (make-asql-table :name (asql-table-name tbl)
                                             :columns newcols
                                             :rows newrows
                                             :uniques (asql-table-uniques tbl)
                                             :checks (asql-table-checks tbl)
                                             :foreign-keys (asql-table-foreign-keys tbl)
                                             :strict (asql-table-strict tbl)
                                             :without-rowid (asql-table-without-rowid tbl))))
                 (validate-on probe)
                 ;; Phase 3: commit atomically after every check succeeded.
                 (setf (asql-table-columns tbl) newcols
                       (asql-table-rows tbl) newrows
                       (asql-table-rows-shared-p tbl) nil
                       (asql-table-col-hash tbl) nil
                       (asql-table-col-names-cache tbl) nil)
                 (clear-table-row-caches tbl))))
         (db-mark-table-dirty db tname)
         (db-mark-schema-dirty db)
         (make-exec-result :command-p t :tag "ALTER TABLE"))))))

(defun exec-alter-table-actions (db actions &optional params)
  "Execute a sequence of ALTER TABLE ACTIONS atomically.
Each action may be either a callable (lambda () ...) or a parsed statement AST
dispatched via EXEC-STATEMENT-1.  If any action signals an error, the database
snapshot and constraint-name registry are restored before re-signaling."
  (%call-with-alter-multi-lock
   (lambda ()
     (let ((snap (%take-stmt-rollback-snapshot db))
           (con-snap (%snapshot-table-constraints db))
           (nnd-snap (%snapshot-unique-nnd db))
           (udef-snap (%snapshot-unique-deferrable db))
           (storage-snap (%snapshot-col-storage db))
           (acl-snap (%pg-w54-snapshot-acls db))
           (rule-snap (%pg-w54-snapshot-rules db))
           (policy-snap (%pg-w55-snapshot-policies db))
           (comment-snap (%pg-w55-snapshot-comments db))
           (txlog-len (length (asql-db-txlog db))))
       (handler-case
           (progn
             (dolist (act actions)
               (unwind-protect
                    (if (functionp act)
                        (funcall act)
                        (exec-statement-1 db act params))
                 (%invalidate-index-flags-cache)))
             (db-clear-parse-cache db)
             (make-exec-result :command-p t :tag "ALTER TABLE"))
         (error (e)
           (%restore-stmt-rollback-snapshot db snap)
           (%restore-table-constraints db con-snap)
           (%restore-unique-nnd db nnd-snap)
           (%restore-unique-deferrable db udef-snap)
           (%restore-col-storage db storage-snap)
           (%pg-w54-restore-acls db acl-snap)
           (%pg-w54-restore-rules db rule-snap)
           (%pg-w55-restore-policies db policy-snap)
           (%pg-w55-restore-comments db comment-snap)
           (tx-log-truncate db txlog-len)
           (db-mark-dirty-structural db t)
           (%invalidate-index-flags-cache)
           (db-clear-parse-cache db)
           (error e)))))))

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
    (dolist (spec (fk-child-specs-referencing db tname tbl))
      (let* ((pcols (fk-parent-col-names db (third spec) (first spec)))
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
      (setf (asql-table-columns tbl) newcols)
      (if (asql-db-tx-active db)
          (progn
            (%retire-serial-seq tbl cname)
            (%bump-serial-col-gen tbl cname))
          (when (asql-table-serial-seqs tbl)
            (setf (asql-table-serial-seqs tbl)
                  (remove cname (asql-table-serial-seqs tbl) :key #'car :test #'string=))))
      (%bump-serial-col-epoch tbl cname))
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
    (%col-storage-drop-column db tbl cname)
    (%unique-deferrable-on-drop-column db tbl pos)
    (%pg-w55-comment-drop-column db tbl cname)
    (when (and (postgres-dialect-p) (fboundp 'pg-identity-drop-column))
      (funcall 'pg-identity-drop-column db (%table-constraint-key db tbl) cname))
    (setf (asql-table-col-hash tbl) nil
          (asql-table-col-names-cache tbl) nil)
    (db-mark-table-dirty db tname)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defun %pg-system-col-name-p (name)
  "T when NAME matches a PostgreSQL system column name."
  (and (stringp name)
       (member (string-downcase name)
               '("tableoid" "ctid" "xmin" "cmin" "xmax" "cmax")
               :test #'string=)))

(defun %pg-check-sys-col-name-p (name)
  "T when NAME matches a PostgreSQL system column forbidden in CHECK constraints.
PG 17 allows tableoid in CHECK constraints, but rejects ctid/xmin/cmin/xmax/cmax (42P10)."
  (and (stringp name)
       (member (string-downcase name)
               '("ctid" "xmin" "cmin" "xmax" "cmax")
               :test #'string=)))

(defun %pg-find-forbidden-check-syscol (expr user-cnames)
  "Return the first forbidden PG system column name referenced in EXPR that is
not shadowed by USER-CNAMES, or NIL.  Checks both unqualified and table-qualified
references (e.g. ctid and t.ctid)."
  (when expr
    (let ((found nil))
      (labels ((scan (e)
                 (when (and e (not found))
                   (cond
                     ((asql.sql::col-expr-p e)
                      (let ((cn (asql.sql::col-expr-name e)))
                        (when (and (%pg-check-sys-col-name-p cn)
                                   (not (member cn user-cnames :test #'string=)))
                          (setq found cn))))
                     (t (dolist (c (asql.sql::expr-subexprs e)) (scan c)))))))
        (scan expr))
      found)))

(defun %pg-validate-check-expr-syscols (expr user-cnames)
  "Raise SQLSTATE 42P10 when CHECK expression EXPR references a forbidden PG system column."
  (when (postgres-dialect-p)
    (let ((bad (%pg-find-forbidden-check-syscol expr user-cnames)))
      (when bad
        (error 'sql-runtime-error :code "42P10"
               :message (format nil "system column \"~A\" reference in check constraint is invalid"
                                (string-downcase bad)))))))

(defun %pg-fk-type-family-name (base)
  "Map an uppercase PG base type name BASE to its FK equality family keyword, or NIL."
  (cond
    ((zerop (length base)) nil)
    ((member base '("INT" "INTEGER" "INT2" "INT4" "INT8"
                    "BIGINT" "SMALLINT" "SERIAL" "BIGSERIAL" "SMALLSERIAL")
             :test #'string=)
     :int)
    ((member base '("NUMERIC" "DECIMAL") :test #'string=) :numeric)
    ((member base '("REAL" "FLOAT4" "DOUBLE PRECISION" "FLOAT8" "FLOAT")
             :test #'string=)
     :float)
    ((member base '("TEXT" "VARCHAR" "CHARACTER VARYING" "CHAR" "CHARACTER" "BPCHAR" "NAME")
             :test #'string=)
     :text)
    ((member base '("BOOL" "BOOLEAN") :test #'string=) :bool)
    ((string= base "INET") :inet)
    ((string= base "CIDR") :cidr)
    ((member base '("MACADDR" "MACADDR8") :test #'string=) :macaddr)
    ((string= base "UUID") :uuid)
    ((string= base "BYTEA") :bytea)
    ((string= base "JSONB") :jsonb)
    ((string= base "JSON") :json)
    ((string= base "DATE") :date)
    ((member base '("TIMESTAMP" "TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE"
                    "TIMESTAMP WITHOUT TIME ZONE")
             :test #'string=)
     :timestamp)
    ((member base '("TIME" "TIMETZ" "TIME WITH TIME ZONE" "TIME WITHOUT TIME ZONE")
             :test #'string=)
     :time)
    ((string= base "INTERVAL") :interval)
    (t nil)))

(defun %pg-fk-array-elem-type (base)
  "Map an uppercase PG array element base type name BASE to its exact canonical
element type key for PG 17 array_eq FK checking.  Returns a keyword for known
built-in types and a lowercased trimmed string for all other non-empty types so
array FK compatibility fails closed on unrecognized element types (e.g. oid[] vs
integer[]), returning NIL only for an empty type name."
  (let* ((trimmed (pg-trim-ws (if (stringp base) base "")))
         (norm (if (and (>= (length trimmed) 11)
                        (string= (subseq trimmed 0 11) "PG_CATALOG."))
                   (pg-trim-ws (subseq trimmed 11))
                   trimmed)))
    (cond
      ((zerop (length norm)) nil)
      ((member norm '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=) :int2)
      ((member norm '("INT" "INTEGER" "INT4" "SERIAL") :test #'string=) :int4)
      ((member norm '("INT8" "BIGINT" "BIGSERIAL") :test #'string=) :int8)
      ((member norm '("REAL" "FLOAT4") :test #'string=) :float4)
      ((member norm '("DOUBLE PRECISION" "FLOAT8" "FLOAT") :test #'string=) :float8)
      ((member norm '("NUMERIC" "DECIMAL") :test #'string=) :numeric)
      ((string= norm "TEXT") :text)
      ((member norm '("VARCHAR" "CHARACTER VARYING") :test #'string=) :varchar)
      ((member norm '("CHAR" "CHARACTER" "BPCHAR") :test #'string=) :bpchar)
      ((string= norm "NAME") :name)
      ((member norm '("BOOL" "BOOLEAN") :test #'string=) :bool)
      ((string= norm "INET") :inet)
      ((string= norm "CIDR") :cidr)
      ((string= norm "MACADDR") :macaddr)
      ((string= norm "MACADDR8") :macaddr8)
      ((string= norm "UUID") :uuid)
      ((string= norm "BYTEA") :bytea)
      ((string= norm "JSONB") :jsonb)
      ((string= norm "JSON") :json)
      ((string= norm "DATE") :date)
      ((member norm '("TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE") :test #'string=) :timestamp)
      ((member norm '("TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE") :test #'string=) :timestamptz)
      ((member norm '("TIME" "TIME WITHOUT TIME ZONE") :test #'string=) :time)
      ((member norm '("TIMETZ" "TIME WITH TIME ZONE") :test #'string=) :timetz)
      ((string= norm "INTERVAL") :interval)
      (t (string-downcase norm)))))

(defun %pg-fk-type-family (col)
  "Return a canonical PG type family for COL's declared type, or NIL if unknown/untyped.
Scalar families reflect PG 17 cross-type btree equality operators (e.g. int2/int4/int8 share
:int), while array types encode the exact canonical element type key (keyword for built-ins,
lowercased string for any other type, so int4[] /= int8[], inet[] /= cidr[], and oid[] /=
integer[])."
  (when (and col (colinfo-type-given col) (stringp (colinfo-type col)))
    (let* ((raw (pg-trim-ws (colinfo-type col)))
           (len (length raw)))
      (cond
        ((zerop len) nil)
        ((and (>= len 2) (string= (subseq raw (- len 2)) "[]"))
         (let ((elem raw))
           (loop while (and (>= (length elem) 2)
                            (string= (subseq elem (- (length elem) 2)) "[]"))
                 do (setq elem (pg-trim-ws (subseq elem 0 (- (length elem) 2)))))
           (let ((etype (%pg-fk-array-elem-type (%pg-base-type-name elem))))
             (and etype (cons :array etype)))))
        (t (%pg-fk-type-family-name (%pg-base-type-name raw)))))))

(defun %pg-fk-types-compatible-p (child-col parent-col)
  "T when CHILD-COL and PARENT-COL can participate in a PG 17 foreign key.
Conservative: returns T when either column type is omitted or unrecognized.
Allows PG 17 implicit-cast / cross-type-opfamily FK pairs (int->numeric,
int->float, numeric->float, date<->timestamp, inet<->cidr) while rejecting
incompatible pairs such as numeric->int, float->int, float->numeric, inet<->int,
and mismatched array element types (e.g. int4[]<->int8[], inet[]<->cidr[])."
  (let ((cf (%pg-fk-type-family child-col))
        (pf (%pg-fk-type-family parent-col)))
    (or (null cf)
        (null pf)
        (equal cf pf)
        (and (eq cf :int) (member pf '(:numeric :float)))
        (and (eq cf :numeric) (eq pf :float))
        (and (eq cf :date) (eq pf :timestamp))
        (and (eq cf :timestamp) (eq pf :date))
        (and (eq cf :cidr) (eq pf :inet))
        (and (eq cf :inet) (eq pf :cidr)))))

(defun %pg-validate-create-table-fks (db new-tbl temp)
  "Validate FOREIGN KEY definitions at CREATE TABLE time in PostgreSQL dialect.
Checks parent relation existence (42P01), temp-to-permanent restriction (42P16),
system columns when not shadowed by a real user column (0A000), child and parent
column existence (42703), omitted parent column list requires PRIMARY KEY
(42704), matching column counts (42830), parent PRIMARY KEY / UNIQUE
constraint coverage (42830), and referencing/referenced column type compatibility
(42804).  Handles self-referencing FKs against NEW-TBL before catalog registration.
Preserves SQLite dialect behavior untouched."
  (when (postgres-dialect-p)
    (let* ((cols (asql-table-columns new-tbl))
           (child-cnames (table-col-names new-tbl))
           (tname (asql-table-name new-tbl))
           (entries nil))
      (dotimes (i (length cols))
        (let* ((c (aref cols i))
               (cn (colinfo-name c)))
          (dolist (fk (colinfo-fks c))
            (when (fk-def-p fk)
              (push (cons (list cn) fk) entries)))))
      (dolist (tfk (asql-table-foreign-keys new-tbl))
        (when (and (consp tfk) (fk-def-p (second tfk)))
          (push (cons (first tfk) (second tfk)) entries)))
      (dolist (pair (nreverse entries))
        (let* ((child-cols (car pair))
               (fk-def (cdr pair))
               (ptname (asql.sql::fk-def-parent fk-def))
               (pcols-req (asql.sql::fk-def-cols fk-def))
               (dot (and (stringp ptname) (position #\. ptname)))
               (schema (and dot (string-downcase (subseq ptname 0 dot))))
               (base (if dot (subseq ptname (1+ dot)) ptname))
               (is-temp-schema (and schema
                                    (or (string= schema "temp")
                                        (string= schema "pg_temp"))))
               (is-self (if temp
                            (and (or (null schema) is-temp-schema)
                                 (string= base tname))
                            (and (not is-temp-schema)
                                 (string= (db-catalog-key db ptname) tname))))
               (temp-shadow (and (not temp)
                                 (not dot)
                                 (gethash base (db-temp-tables db))))
               (ptbl (cond
                       (is-self new-tbl)
                       (temp (find-table-for-query db ptname))
                       (t (find-table db ptname)))))
          ;; PG 17 forbids TEMP tables referencing permanent tables (42P16).
          (when (and temp ptbl (not is-self) (not (table-temp-p db ptbl)))
            (error 'sql-runtime-error :code "42P16"
                   :message "constraints on temporary tables may reference only temporary tables"))
          ;; Preserve existing S67 test contract: a permanent child referencing
          ;; a TEMP-only table defers the 42P16 cross-persistence error to
          ;; INSERT-time XX000, but still validate columns/keys against that
          ;; TEMP table so invalid FK definitions are never silently bypassed.
          (let ((vptbl (or ptbl temp-shadow)))
            (when (null vptbl)
              (error 'sql-runtime-error :code "42P01"
                     :message (format nil "relation \"~A\" does not exist" ptname)))
            (dolist (cc child-cols)
              (unless (member cc child-cnames :test #'string=)
                (if (%pg-system-col-name-p cc)
                    (error 'sql-runtime-error :code "0A000"
                           :message "system columns cannot be used in foreign keys")
                    (error 'sql-runtime-error :code "42703"
                           :message (format nil "column \"~A\" referenced in foreign key constraint does not exist"
                                            cc)))))
            (let* ((pcnames (table-col-names vptbl))
                   (pcols (asql-table-columns vptbl))
                   (pcols-eff
                     (if pcols-req
                         (progn
                           (dolist (pc pcols-req)
                             (unless (member pc pcnames :test #'string=)
                               (if (%pg-system-col-name-p pc)
                                   (error 'sql-runtime-error :code "0A000"
                                          :message "system columns cannot be used in foreign keys")
                                   (error 'sql-runtime-error :code "42703"
                                          :message (format nil "column \"~A\" referenced in foreign key constraint does not exist"
                                                           pc)))))
                           pcols-req)
                         (let ((pk (%fk-parent-pk-cols vptbl)))
                           (unless pk
                             (error 'sql-runtime-error :code "42704"
                                    :message (format nil "there is no primary key for referenced table \"~A\""
                                                     ptname)))
                           pk))))
              (unless (= (length child-cols) (length pcols-eff))
                (error 'sql-runtime-error :code "42830"
                       :message "number of referencing and referenced columns for foreign key disagree"))
              (let ((positions (mapcar (lambda (cn) (position cn pcnames :test #'string=))
                                       pcols-eff)))
                (unless (fk-parent-key-ok-p (if (eq vptbl new-tbl) nil db) vptbl positions)
                  (error 'sql-runtime-error :code "42830"
                         :message (format nil "there is no unique constraint matching given keys for referenced table \"~A\""
                                          ptname)))
                (loop for cc in child-cols
                      for pidx in positions
                      for cidx = (position cc child-cnames :test #'string=)
                      do (let ((child-col (aref cols cidx))
                               (parent-col (aref pcols pidx)))
                           (unless (%pg-fk-types-compatible-p child-col parent-col)
                             (error 'sql-runtime-error :code "42804"
                                    :message (format nil "foreign key constraint \"~A_~{~A~^_~}_fkey\" cannot be implemented"
                                                     tname child-cols)))))))))))))

(defun %ast-bound-value->asql-value (v)
  "Normalize a parsed S183 partition bound element (:SQL-NULL -> +SQL-NULL+)."
  (if (eq v :sql-null) +sql-null+ v))

(defun %ast-partition-bound->asql-bound (raw-bound child parent &optional child-temp-p)
  "Convert an S171/S183 partition-bound plist (or existing ASQL-PARTITION-BOUND)
into an ASQL-PARTITION-BOUND struct for S182/S151 partition DDL helpers."
  (cond
    ((asql-partition-bound-p raw-bound) raw-bound)
    ((null raw-bound)
     (error 'sql-runtime-error :code "42P17"
            :message "partition bound specification is required"))
    ((listp raw-bound)
     (let ((kind (getf raw-bound :kind)))
       (case kind
         (:default
          (make-asql-partition-bound :child child
                                     :child-temp-p (not (null child-temp-p))
                                     :parent parent
                                     :kind :default))
         ((:in :values)
          (make-asql-partition-bound :child child
                                     :child-temp-p (not (null child-temp-p))
                                     :parent parent
                                     :kind :values
                                     :values (mapcar #'%ast-bound-value->asql-value
                                                     (getf raw-bound :values))))
         ((:from-to :range)
          (make-asql-partition-bound :child child
                                     :child-temp-p (not (null child-temp-p))
                                     :parent parent
                                     :kind :range
                                     :from (mapcar #'%ast-bound-value->asql-value
                                                   (getf raw-bound :from))
                                     :to (mapcar #'%ast-bound-value->asql-value
                                                 (getf raw-bound :to))))
         ((:modulus-remainder :hash)
          (make-asql-partition-bound :child child
                                     :child-temp-p (not (null child-temp-p))
                                     :parent parent
                                     :kind :hash
                                     :modulus (getf raw-bound :modulus)
                                     :remainder (getf raw-bound :remainder)))
         (t
          (error 'sql-runtime-error :code "42P17"
                 :message (format nil "unrecognized partition bound kind ~S" kind))))))
    (t
     (error 'sql-runtime-error :code "42P17"
            :message (format nil "invalid partition bound specification ~S" raw-bound)))))

(defun %ast-func-arg-types (args)
  "Extract type name strings from STMT-CREATE-FUNCTION-ARGS entries.
Accepts S183 plists (:mode ... :name ... :type str :default ...),
bare type strings, (name . type) conses, or (name type ...) lists."
  (if (not (listp args))
      args
      (mapcar (lambda (a)
                (cond
                  ((stringp a) a)
                  ((and (consp a) (keywordp (first a)))
                   (or (getf a :type) a))
                  ((and (consp a) (stringp (cdr a))) (cdr a))
                  ((and (consp a) (consp (cdr a)) (stringp (second a))) (second a))
                  (t a)))
              args)))

(defun %stmt-create-table-inherits (stmt)
  "Return the INHERITS parent table name list from STMT when S214's accessor is
present, or NIL otherwise."
  (when (and (stmt-create-table-p stmt)
             (fboundp 'asql.sql::stmt-create-table-inherits))
    (funcall 'asql.sql::stmt-create-table-inherits stmt)))

(defun %inherits-resolve-parents (db child-name parent-names child-temp-p)
  "Resolve each table name in PARENT-NAMES for CREATE TABLE ... INHERITS using
exact schema/temp namespace identity (pg_temp shadows public only for
unqualified names; explicit public./main. never resolves temp and explicit
pg_temp./temp. never resolves permanent).
Signals:
- 42809 if the target resolves to a view rather than a table.
- 42P16 if a permanent child attempts to inherit from a temporary parent.
- 42P01 if any parent table does not exist.
Returns a list of ASQL-TABLE objects in declaration order."
  (let ((parents nil))
    (dolist (pname parent-names (nreverse parents))
      (let* ((dot (and (stringp pname) (position #\. pname)))
             (schema (and dot (string-downcase (subseq pname 0 dot))))
             (local (if dot (subseq pname (1+ dot)) pname))
             (ptbl nil)
             (parent-temp-p nil))
        (cond
          ((and schema (or (string= schema "temp") (string= schema "pg_temp")))
           (setq ptbl (gethash local (db-temp-tables db))
                 parent-temp-p t)
           (when (and (null ptbl) (gethash local (db-temp-views db)))
             (error 'sql-runtime-error :code "42809"
                    :message (format nil "\"~A\" is not a table" pname))))
          ((and schema (or (string= schema "main") (string= schema "public")))
           (setq ptbl (find-table db pname)
                 parent-temp-p nil)
           (when (and (null ptbl) (db-lookup-view db schema local))
             (error 'sql-runtime-error :code "42809"
                    :message (format nil "\"~A\" is not a table" pname))))
          (schema
           (setq ptbl (find-table db pname)
                 parent-temp-p nil)
           (when (and (null ptbl) (db-lookup-view db schema local))
             (error 'sql-runtime-error :code "42809"
                    :message (format nil "\"~A\" is not a table" pname))))
          (t
           (let ((tt (gethash pname (db-temp-tables db))))
             (if tt
                 (setq ptbl tt
                       parent-temp-p t)
                 (cond
                   ((gethash pname (db-temp-views db))
                    (error 'sql-runtime-error :code "42809"
                           :message (format nil "\"~A\" is not a table" pname)))
                   ((let ((mt (find-table db pname)))
                      (when mt
                        (setq ptbl mt
                              parent-temp-p nil)
                        t)))
                   ((db-lookup-view db nil pname)
                    (error 'sql-runtime-error :code "42809"
                           :message (format nil "\"~A\" is not a table" pname))))))))
        (unless ptbl
          (error 'sql-runtime-error :code "42P01"
                 :message (format nil "relation \"~A\" does not exist" pname)))
        (when (and (not child-temp-p) parent-temp-p)
          (error 'sql-runtime-error :code "42P16"
                 :message (format nil "permanent relation \"~A\" cannot inherit from temporary relation \"~A\""
                                  child-name pname)))
        (push ptbl parents)))))

(defun %inherits-apply-deferred-constraints (tname infos raw-uniques)
  "Decode S215's deferred (:INHERITED-PK col-list) entries alongside plain UNIQUE
column-name lists in RAW-UNIQUES against the merged column list INFOS.
Validates column existence (42703), duplicate columns in PK/UNIQUE lists (42701),
and multiple primary keys (42P16). Applies PK metadata (COLINFO-PRIMARY-KEY,
COLINFO-NOT-NULL, COLINFO-PK-ORDINAL) onto fresh COPY-COLINFO entries and strips
(:INHERITED-PK ...) tags from the returned UNIQUE list.
Returns (VALUES updated-infos clean-uniques)."
  (let* ((cnames (mapcar #'colinfo-name infos))
         (inherited-pks nil)
         (plain-uniques nil)
         (updated (mapcar #'copy-colinfo infos)))
    (dolist (entry raw-uniques)
      (if (and (consp entry) (eq (first entry) :inherited-pk))
          (push (second entry) inherited-pks)
          (push entry plain-uniques)))
    (setq inherited-pks (nreverse inherited-pks)
          plain-uniques (nreverse plain-uniques))
    ;; Validate plain UNIQUE lists against merged columns and reject duplicates.
    (dolist (ulist plain-uniques)
      (let ((seen (make-hash-table :test 'equal)))
        (dolist (cn ulist)
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          (unless (member cn cnames :test #'string=)
            (error 'sql-runtime-error :code "42703"
                   :message (format nil "column \"~A\" named in key does not exist" cn))))))
    ;; Decode and apply deferred (:INHERITED-PK col-list).
    (when inherited-pks
      (when (or (> (length inherited-pks) 1)
                (some #'colinfo-primary-key updated))
        (error 'sql-runtime-error :code "42P16"
               :message (format nil "multiple primary keys for table \"~A\" are not allowed"
                                tname)))
      (let ((pk-cols (first inherited-pks))
            (seen (make-hash-table :test 'equal))
            (ord 0))
        (unless (and (consp pk-cols) (every #'stringp pk-cols))
          (error 'sql-runtime-error :code "42601"
                 :message "invalid PRIMARY KEY column list"))
        (dolist (cn pk-cols)
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          (let ((ci (find cn updated :key #'colinfo-name :test #'string=)))
            (unless ci
              (error 'sql-runtime-error :code "42703"
                     :message (format nil "column \"~A\" named in key does not exist" cn)))
            (incf ord)
            (setf (colinfo-primary-key ci) t
                  (colinfo-not-null ci) t
                  (colinfo-pk-ordinal ci) ord)))))
    (values updated plain-uniques)))

(defun exec-create-table (db stmt)
  (let ((pby (asql.sql::stmt-create-table-partition-by stmt))
        (pof (asql.sql::stmt-create-table-partition-of stmt))
        (inherits (%stmt-create-table-inherits stmt)))
    (when inherits
      (unless (postgres-dialect-p)
        (error 'sql-unsupported-error
               :message "table inheritance (INHERITS) is only supported in PostgreSQL dialect"))
      (when (or pby pof)
        (error 'sql-unsupported-error
               :message "INHERITS cannot be combined with PARTITION BY or PARTITION OF")))
    (when pof
      (let* ((name (stmt-create-table-name stmt))
             (temp (stmt-create-table-temp stmt))
             (if-not-exists (stmt-create-table-if-not-exists stmt))
             (bound (%ast-partition-bound->asql-bound
                     (asql.sql::stmt-create-table-partition-bound stmt)
                     name pof temp)))
        (unless pby
          (return-from exec-create-table
            (exec-pg-create-partition-of db name pof bound
                                         :temp temp
                                         :if-not-exists if-not-exists)))
        ;; Sub-partitioned table: CREATE TABLE p PARTITION OF parent FOR VALUES ... PARTITION BY ...
        (unless (postgres-dialect-p)
          (error 'sql-unsupported-error
                 :message "CREATE TABLE ... PARTITION OF is only supported in PostgreSQL dialect"))
        (multiple-value-bind (cskind clocal)
            (%pg-parse-type-name name)
          (let* ((child-temp-p (or (eq cskind :temp) (not (null temp))))
                 (lookup-name (if (and cskind clocal
                                       (member cskind '(:temp :main :unqualified) :test #'eq))
                                  (concatenate 'string
                                               (if child-temp-p "pg_temp." "public.")
                                               clocal)
                                  name)))
            (with-pg-partition-create-lock
              (let ((pre-exists-p
                      (when (and cskind clocal
                                 (member cskind '(:temp :main :unqualified) :test #'eq))
                        (let ((cat-ht (if child-temp-p (asql-db-temp-tables db) (asql-db-tables db)))
                              (cat-key (if child-temp-p clocal (db-catalog-key db clocal))))
                          (with-type-catalog-lock
                            (and cat-ht (not (null (gethash cat-key cat-ht)))))))))
                (let ((res (exec-pg-create-partition-of db name pof bound
                                                        :temp temp
                                                        :if-not-exists if-not-exists)))
                  (when (and pre-exists-p if-not-exists)
                    (return-from exec-create-table res))
                  (let ((ok nil)
                        (orig-err nil))
                    (unwind-protect
                         (handler-case
                             (progn
                               (register-partitioned-table db lookup-name
                                                           (getf pby :strategy)
                                                           (getf pby :keys)
                                                           :temp child-temp-p)
                               (setq ok t)
                               (return-from exec-create-table res))
                           (error (e)
                             (setq orig-err e)
                             (error e)))
                      (unless ok
                        (if orig-err
                            (handler-case
                                (exec-pg-drop-table
                                 db
                                 (make-stmt-drop-table :name lookup-name :if-exists t))
                              (error () nil))
                            (exec-pg-drop-table
                             db
                             (make-stmt-drop-table :name lookup-name :if-exists t)))))))))))))
    (when pby
      (let ((plain (asql.sql::copy-stmt-create-table stmt)))
        (setf (asql.sql::stmt-create-table-partition-by plain) nil)
        (return-from exec-create-table
          (exec-pg-create-partitioned-table db plain
                                            (getf pby :strategy)
                                            (getf pby :keys)))))
  (let* ((name (stmt-create-table-name stmt))
         (temp (stmt-create-table-temp stmt))
         (key (if temp name (db-catalog-key db name)))
         (strict (asql.sql::stmt-create-table-strict stmt))
         (without-rowid (asql.sql::stmt-create-table-without-rowid stmt))
         (existing (if temp
                       (or (gethash key (db-temp-tables db))
                           (gethash key (db-temp-views db)))
                       (or (gethash key (db-tables-for db name))
                           (gethash key (db-main-views db))))))
    (when existing
      (if (stmt-create-table-if-not-exists stmt)
          (return-from exec-create-table
            (make-exec-result :command-p t :tag "CREATE TABLE"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name))))
    (when inherits
      (%require-inherits-helpers))
    (let ((parent-tbls (when inherits
                         (%inherits-resolve-parents db name inherits temp)))
          (table-checks (mapcar (lambda (c)
                                  (if (and (consp c) (eq (car c) :no-inherit))
                                      (second c)
                                      c))
                                (stmt-create-table-checks stmt)))
          (table-uniques nil)
          (nnd-uniques nil)
          (identity-defs nil)
          (defs (stmt-create-table-columns stmt))
          (infos nil)
          (seen (make-hash-table :test 'equal)))
      (multiple-value-setq (table-uniques nnd-uniques)
        (%unwrap-create-table-nnd-uniques (stmt-create-table-uniques stmt)))
      ;; WITHOUT ROWID requires an explicit PRIMARY KEY and forbids AUTOINCREMENT
      (when (and without-rowid
                 (not (some (lambda (cd) (col-def-primary-key cd)) defs)))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "PRIMARY KEY missing on table ~A" name)))
      (when (and without-rowid
                 (some (lambda (cd) (asql.sql::col-def-autoincrement cd)) defs))
        (error 'sql-runtime-error :code "42000"
               :message "AUTOINCREMENT not allowed on WITHOUT ROWID tables"))
      (dolist (cd defs)
        (let ((cn (col-def-name cd)))
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          (when (asql.sql::col-def-type-given cd)
            (%pg-validate-column-array-type db (col-def-type cd)))
          ;; STRICT: every column must declare one of the six legal datatypes
          ;; (in PG dialect mode, also accept PG declared type names).
          (when strict
            (let ((raw (if (asql.sql::col-def-type-given cd) (col-def-type cd) "")))
              (unless (if (postgres-dialect-p)
                          (pg-allowed-type-p raw)
                          (member (string-upcase raw) *strict-types* :test #'string=))
                (error 'sql-runtime-error :code "42000"
                       :message (format nil "unknown datatype for ~A.~A: ~S"
                                        name cn raw)))))
          (push (make-colinfo :name cn
                              :type (col-def-type cd)
                              :not-null (col-def-not-null cd)
                              :primary-key (col-def-primary-key cd)
                              :pk-ordinal (or (asql.sql::col-def-pk-ordinal cd)
                                              (if (col-def-primary-key cd) 1 0))
                              :pk-desc (asql.sql::col-def-pk-desc cd)
                              :autoincrement (asql.sql::col-def-autoincrement cd)
                              :unique (col-def-unique cd)
                              :default (col-def-default cd)
                              :default-text (asql.sql::col-def-default-text cd)
                              :not-null-declared (asql.sql::col-def-not-null-declared cd)
                              :type-given (asql.sql::col-def-type-given cd)
                              :collation (string-upcase
                                          (or (asql.sql::col-def-collation cd) "BINARY"))
                              :generated-expr (let ((ge (asql.sql::col-def-generated-expr cd)))
                                                (cond
                                                  ((and (consp ge) (eq (car ge) :identity))
                                                   (unless (postgres-dialect-p)
                                                     (error 'sql-unsupported-error
                                                            :message "GENERATED AS IDENTITY columns are not supported"))
                                                   (push (list cn (second ge) (third ge)) identity-defs)
                                                   nil)
                                                  (t ge)))
                              :generated-text (let ((ge (asql.sql::col-def-generated-expr cd)))
                                                (if (and (consp ge) (eq (car ge) :identity))
                                                    nil
                                                    (asql.sql::col-def-generated-text cd)))
                              :generated-stored-p (asql.sql::col-def-generated-stored-p cd)
                              :checks (mapcar (lambda (c)
                                                (if (and (consp c) (eq (car c) :no-inherit))
                                                    (second c)
                                                    c))
                                              (col-def-checks cd))
                              :fks (col-def-references cd))
                infos)))
      (setq infos (nreverse infos))
      (when inherits
        (multiple-value-bind (merged-infos inherited-checks)
            (funcall 'merge-inherited-columns db infos parent-tbls)
          (setq infos (if (vectorp merged-infos)
                          (coerce merged-infos 'list)
                          merged-infos))
          (setq table-checks (append inherited-checks table-checks))))
      (when (or inherits
                (some (lambda (u) (and (consp u) (eq (first u) :inherited-pk)))
                      table-uniques))
        (multiple-value-bind (updated-infos clean-uniques)
            (%inherits-apply-deferred-constraints name infos table-uniques)
          (setq infos updated-infos
                table-uniques clean-uniques)))
      (when (and nnd-uniques (not inherits))
        (let ((cnames (mapcar #'colinfo-name infos)))
          (dolist (uc nnd-uniques)
            (let ((useen (make-hash-table :test 'equal)))
              (dolist (cn uc)
                (when (nth-value 1 (gethash cn useen))
                  (error 'sql-runtime-error :code "42701"
                         :message (format nil "duplicate column name: ~A" cn)))
                (setf (gethash cn useen) t)
                (unless (member cn cnames :test #'string=)
                  (error 'sql-runtime-error :code "42703"
                         :message (format nil "column \"~A\" named in key does not exist" cn))))))))
      (validate-generated-columns name infos)
      (let ((new-tbl (make-asql-table :name key
                                      :columns (coerce infos 'vector)
                                      :rows nil
                                      :uniques table-uniques
                                      :checks table-checks
                                      :foreign-keys (asql.sql::stmt-create-table-foreign-keys stmt)
                                      :strict strict
                                      :without-rowid without-rowid)))
        (let ((cnames (table-col-names new-tbl)))
          (dolist (ci infos)
            (dolist (cexpr (colinfo-checks ci))
              (%pg-validate-check-expr-syscols cexpr cnames)))
          (dolist (cexpr (asql-table-checks new-tbl))
            (%pg-validate-check-expr-syscols cexpr cnames)))
        (%pg-validate-create-table-fks db new-tbl temp)
        (let ((target-ht (if temp (db-temp-tables db) (db-tables-for db name)))
              (id-tkey (if temp
                           (if (nth-value 0 (db-schema-qualifier key))
                               key
                               (concatenate 'string "pg_temp." key))
                           key)))
          (multiple-value-bind (type-snap take-type-snap)
              (when inherits (%safe-type-catalog-snapshot db))
            (setf (gethash key target-ht) new-tbl)
            (let ((reg-ok nil)
                  (registered-nnd nil)
                  (registered-identities nil))
              (unwind-protect
                   (progn
                     (when inherits
                       (funcall 'register-inherits db key inherits :temp (not (null temp))))
                     (dolist (uc nnd-uniques)
                       (%unique-nnd-register db new-tbl uc)
                       (push uc registered-nnd))
                     (when identity-defs
                       (unless (fboundp 'pg-identity-register-column)
                         (error 'sql-unsupported-error
                                :message "GENERATED AS IDENTITY columns are not supported"))
                       (dolist (id-spec (nreverse identity-defs))
                         (destructuring-bind (icn imode iseq-opts) id-spec
                           (funcall 'pg-identity-register-column db id-tkey icn imode iseq-opts)
                           (push icn registered-identities))))
                     (setq reg-ok t))
                (unless reg-ok
                  (when (and registered-identities (fboundp 'pg-identity-drop-column))
                    (dolist (icn registered-identities)
                      (handler-case (funcall 'pg-identity-drop-column db id-tkey icn)
                        (error () nil))))
                  (dolist (uc registered-nnd)
                    (handler-case (%unique-nnd-unregister db new-tbl uc)
                      (error () nil)))
                  (remhash key target-ht)
                  (when take-type-snap
                    (%safe-type-catalog-restore db type-snap))
                  (clear-table-row-caches new-tbl)
                  (%invalidate-index-flags-cache)))))))
      (unless temp (db-mark-schema-dirty db))
      (make-exec-result :command-p t :tag "CREATE TABLE")))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL CREATE SCHEMA (Wave 46 S223)
;;;; ---------------------------------------------------------------------------

(defun %schema-helpers-available-p ()
  "True when S222's schema catalog helpers (REGISTER-SCHEMA and SCHEMA-EXISTS-P)
and a usable catalog snapshot/restore pair for the active
*DB-TYPE-CATALOG-LOCK* ownership state are bound."
  (and (fboundp 'register-schema)
       (fboundp 'schema-exists-p)
       (%inherits-snapshot-pair-available-p)))

(defun %require-schema-helpers ()
  "Fail explicitly before mutating state if S222 schema catalog helpers or
snapshot/restore hooks are missing or only partially loaded."
  (unless (%schema-helpers-available-p)
    (error 'sql-unsupported-error
           :message "schema catalog helpers are incomplete or unavailable")))

(defun %schema-qualify-name (schema-lc name)
  "Qualify unqualified NAME with SCHEMA-LC prefix (`schema.name').
Already schema-qualified names, non-strings, and objects in `public'/`main'
are returned unchanged."
  (if (and (stringp name)
           (> (length name) 0)
           (not (%sql-name-has-dot-p name))
           (db-normal-schema-name schema-lc))
      (concatenate 'string schema-lc "." name)
      name))

(defun %schema-qualify-fk-def (schema-lc fk)
  "Return a fresh FK-DEF copy with unqualified PARENT qualified by SCHEMA-LC,
without mutating FK."
  (if (and (fk-def-p fk)
           (stringp (asql.sql::fk-def-parent fk))
           (not (%sql-name-has-dot-p (asql.sql::fk-def-parent fk)))
           (db-normal-schema-name schema-lc))
      (let ((nfk (asql.sql::copy-fk-def fk)))
        (setf (asql.sql::fk-def-parent nfk)
              (%schema-qualify-name schema-lc (asql.sql::fk-def-parent fk)))
        nfk)
      fk))

(defun %schema-qualify-col-def (schema-lc cd)
  "Return a COL-DEF copy with unqualified FK REFERENCES qualified by SCHEMA-LC,
without mutating CD or its FK-DEF entries."
  (if (col-def-p cd)
      (let ((refs (col-def-references cd)))
        (if (and refs (db-normal-schema-name schema-lc)
                 (some (lambda (fk)
                         (and (fk-def-p fk)
                              (stringp (asql.sql::fk-def-parent fk))
                              (not (%sql-name-has-dot-p (asql.sql::fk-def-parent fk)))))
                       refs))
            (let ((ncd (asql.sql::copy-col-def cd)))
              (setf (col-def-references ncd)
                    (mapcar (lambda (fk) (%schema-qualify-fk-def schema-lc fk)) refs))
              ncd)
            cd))
      cd))

(defun %schema-reject-attached-target (db obj-name)
  "Reject OBJ-NAME if it qualifies an ATTACHed database schema, because
CREATE SCHEMA rollback covers main/temp catalogs only (not attached DBs)."
  (when (and (stringp obj-name) (asql-db-attached db))
    (multiple-value-bind (sc base) (db-schema-qualifier obj-name)
      (declare (ignore base))
      (let ((ns (db-normal-schema-name sc)))
        (when (and ns (attached-schema db ns))
          (error 'sql-runtime-error :code "0A000"
                 :message (format nil "cannot target attached database \"~A\" inside CREATE SCHEMA"
                                  ns)))))))

(defun %schema-preflight-elements (db elements)
  "Validate all CREATE SCHEMA ELEMENTS before registering the schema or
mutating any catalog state: reject unsupported element kinds (42601) and any
target (including TEMP elements, trigger tables, and partition parents)
referencing an ATTACHed database (0A000)."
  (dolist (el elements)
    (cond
      ((stmt-create-table-p el)
       (%schema-reject-attached-target db (stmt-create-table-name el))
       (when (asql.sql::stmt-create-table-partition-of el)
         (%schema-reject-attached-target db (asql.sql::stmt-create-table-partition-of el))))
      ((stmt-create-table-as-p el)
       (%schema-reject-attached-target db (stmt-create-table-as-name el)))
      ((stmt-create-view-p el)
       (%schema-reject-attached-target db (stmt-create-view-name el)))
      ((stmt-create-index-p el)
       (%schema-reject-attached-target db (stmt-create-index-name el))
       (%schema-reject-attached-target db (stmt-create-index-table el)))
      ((stmt-create-trigger-p el)
       (%schema-reject-attached-target db (stmt-create-trigger-name el))
       (%schema-reject-attached-target db (stmt-create-trigger-table el)))
      (t
       (error 'sql-runtime-error :code "42601"
              :message (format nil "unsupported element in CREATE SCHEMA: ~S" el))))))

(defun %schema-local-name-of (el)
  "Return the lowercased unqualified object name created by permanent element EL,
or NIL when EL is temp, unnamed, or already schema-qualified."
  (let ((nm (cond
              ((and (stmt-create-table-p el) (not (stmt-create-table-temp el)))
               (stmt-create-table-name el))
              ((and (stmt-create-table-as-p el) (not (stmt-create-table-as-temp el)))
               (stmt-create-table-as-name el))
              ((and (stmt-create-view-p el) (not (stmt-create-view-temp el)))
               (stmt-create-view-name el))
              (t nil))))
    (when (and (stringp nm) (> (length nm) 0) (not (%sql-name-has-dot-p nm)))
      (string-downcase nm))))

(defun %schema-qualify-window-spec (schema-lc local-names w ctes)
  (when w
    (let ((nw (asql.sql::copy-window-spec w)))
      (setf (asql.sql::window-spec-partition nw)
            (mapcar (lambda (e) (%schema-qualify-expr schema-lc local-names e ctes))
                    (asql.sql::window-spec-partition w))
            (asql.sql::window-spec-order-by nw)
            (mapcar (lambda (oi) (%schema-qualify-order-item schema-lc local-names oi ctes))
                    (asql.sql::window-spec-order-by w)))
      nw)))

(defun %schema-qualify-order-item (schema-lc local-names oi ctes)
  (if (asql.sql::order-item-p oi)
      (let ((noi (asql.sql::copy-order-item oi)))
        (setf (asql.sql::order-item-expr noi)
              (%schema-qualify-expr schema-lc local-names (asql.sql::order-item-expr oi) ctes))
        noi)
      oi))

(defun %schema-qualify-select-item (schema-lc local-names si ctes)
  (if (asql.sql::select-item-p si)
      (let ((nsi (asql.sql::copy-select-item si)))
        (setf (asql.sql::select-item-expr nsi)
              (%schema-qualify-expr schema-lc local-names (asql.sql::select-item-expr si) ctes))
        nsi)
      si))

(defun %schema-qualify-expr (schema-lc local-names e ctes)
  "Return a non-mutating copy of expression E with any unqualified table-refs
matching LOCAL-NAMES (and not shadowed by CTES) qualified to SCHEMA-LC."
  (when e
    (cond
      ((asql.sql::subquery-expr-p e)
       (let ((ne (asql.sql::copy-subquery-expr e)))
         (setf (asql.sql::subquery-expr-query ne)
               (%schema-qualify-query-ast schema-lc local-names
                                          (asql.sql::subquery-expr-query e) ctes))
         ne))
      ((asql.sql::exists-expr-p e)
       (let ((ne (asql.sql::copy-exists-expr e)))
         (setf (asql.sql::exists-expr-query ne)
               (%schema-qualify-query-ast schema-lc local-names
                                          (asql.sql::exists-expr-query e) ctes))
         ne))
      ((asql.sql::in-expr-p e)
       (let ((ne (asql.sql::copy-in-expr e)))
         (setf (asql.sql::in-expr-arg ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::in-expr-arg e) ctes)
               (asql.sql::in-expr-items ne)
               (mapcar (lambda (it) (%schema-qualify-expr schema-lc local-names it ctes))
                       (asql.sql::in-expr-items e))
               (asql.sql::in-expr-query ne)
               (%schema-qualify-query-ast schema-lc local-names
                                          (asql.sql::in-expr-query e) ctes))
         ne))
      ((asql.sql::quantified-expr-p e)
       (let ((ne (asql.sql::copy-quantified-expr e)))
         (setf (asql.sql::quantified-expr-left ne)
               (%schema-qualify-expr schema-lc local-names
                                     (asql.sql::quantified-expr-left e) ctes)
               (asql.sql::quantified-expr-query ne)
               (%schema-qualify-query-ast schema-lc local-names
                                          (asql.sql::quantified-expr-query e) ctes))
         ne))
      ((asql.sql::unary-expr-p e)
       (let ((ne (asql.sql::copy-unary-expr e)))
         (setf (asql.sql::unary-expr-arg ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::unary-expr-arg e) ctes))
         ne))
      ((asql.sql::binary-expr-p e)
       (let ((ne (asql.sql::copy-binary-expr e)))
         (setf (asql.sql::binary-expr-left ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::binary-expr-left e) ctes)
               (asql.sql::binary-expr-right ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::binary-expr-right e) ctes))
         ne))
      ((asql.sql::func-expr-p e)
       (let ((ne (asql.sql::copy-func-expr e)))
         (setf (asql.sql::func-expr-args ne)
               (mapcar (lambda (a) (%schema-qualify-expr schema-lc local-names a ctes))
                       (asql.sql::func-expr-args e))
               (asql.sql::func-expr-filter ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::func-expr-filter e) ctes)
               (asql.sql::func-expr-over ne)
               (%schema-qualify-window-spec schema-lc local-names
                                            (asql.sql::func-expr-over e) ctes)
               (asql.sql::func-expr-order-by ne)
               (mapcar (lambda (oi) (%schema-qualify-order-item schema-lc local-names oi ctes))
                       (asql.sql::func-expr-order-by e)))
         ne))
      ((asql.sql::case-expr-p e)
       (let ((ne (asql.sql::copy-case-expr e)))
         (setf (asql.sql::case-expr-operand ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::case-expr-operand e) ctes)
               (asql.sql::case-expr-whens ne)
               (mapcar (lambda (p)
                         (cons (%schema-qualify-expr schema-lc local-names (car p) ctes)
                               (%schema-qualify-expr schema-lc local-names (cdr p) ctes)))
                       (asql.sql::case-expr-whens e))
               (asql.sql::case-expr-else ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::case-expr-else e) ctes))
         ne))
      ((asql.sql::cast-expr-p e)
       (let ((ne (asql.sql::copy-cast-expr e)))
         (setf (asql.sql::cast-expr-arg ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::cast-expr-arg e) ctes))
         ne))
      ((asql.sql::between-expr-p e)
       (let ((ne (asql.sql::copy-between-expr e)))
         (setf (asql.sql::between-expr-arg ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::between-expr-arg e) ctes)
               (asql.sql::between-expr-low ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::between-expr-low e) ctes)
               (asql.sql::between-expr-high ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::between-expr-high e) ctes))
         ne))
      ((asql.sql::like-expr-p e)
       (let ((ne (asql.sql::copy-like-expr e)))
         (setf (asql.sql::like-expr-arg ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::like-expr-arg e) ctes)
               (asql.sql::like-expr-pattern ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::like-expr-pattern e) ctes)
               (asql.sql::like-expr-escape ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::like-expr-escape e) ctes))
         ne))
      ((asql.sql::is-null-expr-p e)
       (let ((ne (asql.sql::copy-is-null-expr e)))
         (setf (asql.sql::is-null-expr-arg ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::is-null-expr-arg e) ctes))
         ne))
      ((asql.sql::is-distinct-expr-p e)
       (let ((ne (asql.sql::copy-is-distinct-expr e)))
         (setf (asql.sql::is-distinct-expr-left ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::is-distinct-expr-left e) ctes)
               (asql.sql::is-distinct-expr-right ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::is-distinct-expr-right e) ctes))
         ne))
      ((asql.sql::collate-expr-p e)
       (let ((ne (asql.sql::copy-collate-expr e)))
         (setf (asql.sql::collate-expr-arg ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::collate-expr-arg e) ctes))
         ne))
      ((asql.sql::match-expr-p e)
       (let ((ne (asql.sql::copy-match-expr e)))
         (setf (asql.sql::match-expr-left ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::match-expr-left e) ctes)
               (asql.sql::match-expr-right ne)
               (%schema-qualify-expr schema-lc local-names (asql.sql::match-expr-right e) ctes))
         ne))
      ((asql.sql::row-expr-p e)
       (let ((ne (asql.sql::copy-row-expr e)))
         (setf (asql.sql::row-expr-items ne)
               (mapcar (lambda (it) (%schema-qualify-expr schema-lc local-names it ctes))
                       (asql.sql::row-expr-items e)))
         ne))
      ((asql.sql::raise-expr-p e)
       (let ((ne (asql.sql::copy-raise-expr e)))
         (setf (asql.sql::raise-expr-message-expr ne)
               (%schema-qualify-expr schema-lc local-names
                                     (asql.sql::raise-expr-message-expr e) ctes))
         ne))
      (t e))))

(defun %schema-qualify-from-ref (schema-lc local-names ref ctes)
  "Return a non-mutating copy of FROM clause node REF with unqualified
table-refs matching LOCAL-NAMES (and not shadowed by CTES) qualified to SCHEMA-LC."
  (when ref
    (cond
      ((consp ref)
       (mapcar (lambda (f) (%schema-qualify-from-ref schema-lc local-names f ctes)) ref))
      ((asql.sql::table-ref-p ref)
       (let ((sc (asql.sql::table-ref-schema ref))
             (nm (asql.sql::table-ref-name ref)))
         (if (and (null sc)
                  (stringp nm)
                  (not (%sql-name-has-dot-p nm))
                  local-names
                  (not (member (string-downcase nm) ctes :test #'string=))
                  (gethash (string-downcase nm) local-names))
             (let ((nr (asql.sql::copy-table-ref ref)))
               (setf (asql.sql::table-ref-schema nr) schema-lc)
               nr)
             ref)))
      ((asql.sql::subquery-ref-p ref)
       (let ((nr (asql.sql::copy-subquery-ref ref)))
         (setf (asql.sql::subquery-ref-query nr)
               (%schema-qualify-query-ast schema-lc local-names
                                          (asql.sql::subquery-ref-query ref) ctes))
         nr))
      ((asql.sql::join-ref-p ref)
       (let ((nr (asql.sql::copy-join-ref ref)))
         (setf (asql.sql::join-ref-left nr)
               (%schema-qualify-from-ref schema-lc local-names
                                         (asql.sql::join-ref-left ref) ctes)
               (asql.sql::join-ref-right nr)
               (%schema-qualify-from-ref schema-lc local-names
                                         (asql.sql::join-ref-right ref) ctes)
               (asql.sql::join-ref-on nr)
               (%schema-qualify-expr schema-lc local-names
                                     (asql.sql::join-ref-on ref) ctes))
         nr))
      ((asql.sql::tvf-ref-p ref)
       (let ((nr (asql.sql::copy-tvf-ref ref)))
         (setf (asql.sql::tvf-ref-args nr)
               (mapcar (lambda (a) (%schema-qualify-expr schema-lc local-names a ctes))
                       (asql.sql::tvf-ref-args ref)))
         nr))
      (t ref))))

(defun %schema-qualify-query-ast (schema-lc local-names q &optional ctes)
  "Return a non-mutating copy of query AST Q with unqualified table-refs
matching LOCAL-NAMES (and not shadowed by CTES) qualified to SCHEMA-LC.
Returns Q unchanged when rewriting does not apply."
  (if (not (and q local-names (> (hash-table-count local-names) 0)
                (db-normal-schema-name schema-lc)))
      q
      (cond
      ((stmt-select-p q)
       (let ((nq (asql.sql::copy-stmt-select q)))
         (setf (stmt-select-columns nq)
               (mapcar (lambda (si) (%schema-qualify-select-item schema-lc local-names si ctes))
                       (stmt-select-columns q))
               (stmt-select-from nq)
               (%schema-qualify-from-ref schema-lc local-names (stmt-select-from q) ctes)
               (stmt-select-where nq)
               (%schema-qualify-expr schema-lc local-names (stmt-select-where q) ctes)
               (stmt-select-group-by nq)
               (mapcar (lambda (g) (%schema-qualify-expr schema-lc local-names g ctes))
                       (stmt-select-group-by q))
               (stmt-select-having nq)
               (%schema-qualify-expr schema-lc local-names (stmt-select-having q) ctes)
               (stmt-select-order-by nq)
               (mapcar (lambda (oi) (%schema-qualify-order-item schema-lc local-names oi ctes))
                       (stmt-select-order-by q))
               (asql.sql::stmt-select-distinct-on nq)
               (mapcar (lambda (d) (%schema-qualify-expr schema-lc local-names d ctes))
                       (asql.sql::stmt-select-distinct-on q))
               (asql.sql::stmt-select-windows nq)
               (mapcar (lambda (entry)
                         (if (and (consp entry) (asql.sql::window-spec-p (cdr entry)))
                             (cons (car entry)
                                   (%schema-qualify-window-spec schema-lc local-names (cdr entry) ctes))
                             entry))
                       (asql.sql::stmt-select-windows q)))
         nq))
      ((stmt-setop-p q)
       (let ((nq (asql.sql::copy-stmt-setop q)))
         (setf (stmt-setop-left nq)
               (%schema-qualify-query-ast schema-lc local-names (stmt-setop-left q) ctes)
               (stmt-setop-right nq)
               (%schema-qualify-query-ast schema-lc local-names (stmt-setop-right q) ctes)
               (stmt-setop-order-by nq)
               (mapcar (lambda (oi) (%schema-qualify-order-item schema-lc local-names oi ctes))
                       (stmt-setop-order-by q)))
         nq))
      ((stmt-with-p q)
       (let ((nq (asql.sql::copy-stmt-with q))
             (seen ctes)
             (new-ctes nil))
         (dolist (c (stmt-with-ctes q))
           (let* ((nm (string-downcase (asql.sql::cte-def-name c)))
                  (qs (if (asql.sql::cte-def-recursive c) (cons nm seen) seen))
                  (nc (asql.sql::copy-cte-def c)))
             (setf (asql.sql::cte-def-query nc)
                   (%schema-qualify-query-ast schema-lc local-names
                                              (asql.sql::cte-def-query c) qs))
             (push nc new-ctes)
             (push nm seen)))
         (setf (stmt-with-ctes nq) (nreverse new-ctes)
               (stmt-with-query nq)
               (%schema-qualify-query-ast schema-lc local-names (stmt-with-query q) seen))
         nq))
      (t q))))

(defun %schema-token-start-pos (sql tok)
  "Compute the start character index of identifier token TOK in SQL from
TOKEN-POS (which the lexer records as the exclusive end index)."
  (let* ((end (asql.sql::token-pos tok))
         (kind (asql.sql::token-kind tok))
         (val (asql.sql::token-val tok)))
    (cond
      ((eq kind :ident)
       (- end (length val)))
      ((and (eq kind :qident) (> end 0))
       (let* ((close-ch (char sql (1- end)))
              (open-ch (if (char= close-ch #\]) #\[ close-ch))
              (pos (- end 2)))
         (loop while (>= pos 0) do
           (cond
             ((and (char= (char sql pos) close-ch)
                   (> pos 0)
                   (char= (char sql (1- pos)) close-ch)
                   (char/= open-ch #\[))
              (decf pos 2))
             ((char= (char sql pos) open-ch)
              (return pos))
             (t (decf pos))))
         (max 0 pos)))
      (t end))))

(defun %schema-qualify-view-sql (schema-lc local-names sql)
  "Rewrite SQL text so unqualified FROM/JOIN relation references matching
LOCAL-NAMES (and not shadowed by CTEs, string literals, comments, or function
FROM clauses) are prefixed with `SCHEMA-LC.'."
  (if (not (and (stringp sql) local-names (> (hash-table-count local-names) 0)
                (db-normal-schema-name schema-lc)))
      sql
      (let* ((toks (asql.sql::tokenize-vec sql))
             (n (length toks))
             (prefix (concatenate 'string schema-lc "."))
             (insertions nil)
             ;; Each frame: (list in-from expect-rel from-fn-p)
             (frames (list (list nil nil nil)))
             ;; CTE names active at or inside their defining depth: (depth . name-lc)
             (ctes nil)
             ;; Depth -> (list state recursive-p pending-cte-name)
             ;; state: :expect-name | :after-name | :expect-body | :in-body | :after-body
             (with-states (make-hash-table :test 'eql))
             (depth 0))
        (flet ((active-cte-p (nm)
                 (some (lambda (pair) (string= (cdr pair) nm)) ctes))
               (tok-punct-p (tok ch)
                 (and tok (eq (asql.sql::token-kind tok) :punct)
                      (string= (asql.sql::token-val tok) ch)))
               (tok-ident-like-p (tok)
                 (and tok (member (asql.sql::token-kind tok) '(:ident :qident) :test #'eq)))
               (tok-kw-p (tok w)
                 (and tok (eq (asql.sql::token-kind tok) :ident)
                      (string= (asql.sql::token-val tok) w))))
          (dotimes (i n)
            (let* ((tok (svref toks i))
                   (kind (asql.sql::token-kind tok))
                   (val (asql.sql::token-val tok))
                   (prev (and (> i 0) (svref toks (1- i))))
                   (next (and (< (1+ i) n) (svref toks (1+ i))))
                   (frame (first frames))
                   (winfo (gethash depth with-states))
                   (wstate (first winfo)))
              (when (eq kind :eof) (return))
              (cond
                ;; Track WITH [RECURSIVE] name [(cols)] AS (...) [, ...]
                ;; Non-recursive CTE names become active only after their own body closes.
                ((tok-punct-p tok "(")
                 (when (eq wstate :expect-body)
                   (setf (first winfo) :in-body))
                 (let ((fn-from-p (and prev (eq (asql.sql::token-kind prev) :ident)
                                       (member (asql.sql::token-val prev)
                                               '("extract" "substring" "trim" "position" "overlay")
                                               :test #'string=))))
                   (setf (second frame) nil)
                   (incf depth)
                   (push (list nil nil fn-from-p) frames)))
                ((tok-punct-p tok ")")
                 (when (and frames (cdr frames))
                   (pop frames)
                   (remhash depth with-states)
                   (setq ctes (remove-if (lambda (pair) (> (car pair) (1- depth))) ctes))
                   (decf depth)
                   (let ((pw (gethash depth with-states)))
                     (when (and pw (eq (first pw) :in-body))
                       (when (third pw)
                         (push (cons depth (third pw)) ctes)
                         (setf (third pw) nil))
                       (setf (first pw) :after-body)))))
                ((eq wstate :expect-name)
                 (cond
                   ((tok-kw-p tok "recursive")
                    (setf (second winfo) t))
                   ((tok-ident-like-p tok)
                    (let ((lc (string-downcase val)))
                      (if (second winfo)
                          (push (cons depth lc) ctes)
                          (setf (third winfo) lc)))
                    (setf (first winfo) :after-name))))
                ((eq wstate :after-name)
                 (when (tok-kw-p tok "as")
                   (setf (first winfo) :expect-body)))
                ((eq wstate :after-body)
                 (cond
                   ((tok-punct-p tok ",")
                    (setf (first winfo) :expect-name))
                   ((tok-kw-p tok "with")
                    (setf (gethash depth with-states) (list :expect-name nil nil)))
                   (t
                    (remhash depth with-states)
                    ;; Re-evaluate this token as main query (handles SELECT/VALUES)
                    (when (tok-kw-p tok "from")
                      (setf (first frame) t (second frame) t)))))
                ((and (null wstate) (tok-kw-p tok "with"))
                 (setf (gethash depth with-states) (list :expect-name nil nil)))
                ((and (not (third frame))
                      (or (tok-kw-p tok "from") (tok-kw-p tok "join")))
                 (setf (first frame) t (second frame) t))
                ((second frame)
                 (cond
                   ((or (tok-kw-p tok "only") (tok-kw-p tok "lateral")) nil)
                   ((tok-ident-like-p tok)
                    (let ((lc (string-downcase val)))
                      (when (and (not (tok-punct-p prev "."))
                                 (not (tok-punct-p next "."))
                                 (not (tok-punct-p next "("))
                                 (not (active-cte-p lc))
                                 (gethash lc local-names))
                        (push (cons (%schema-token-start-pos sql tok) prefix) insertions)))
                    (unless (tok-punct-p next ".")
                      (setf (second frame) nil)))
                   ((tok-punct-p tok ".") nil)
                   (t
                    (setf (second frame) nil))))
                ((first frame)
                 (cond
                   ((tok-punct-p tok ",")
                    (setf (second frame) t))
                   ((or (tok-kw-p tok "where") (tok-kw-p tok "group")
                        (tok-kw-p tok "having") (tok-kw-p tok "order")
                        (tok-kw-p tok "limit") (tok-kw-p tok "offset")
                        (tok-kw-p tok "union") (tok-kw-p tok "intersect")
                        (tok-kw-p tok "except") (tok-kw-p tok "window")
                        (tok-kw-p tok "fetch") (tok-kw-p tok "for")
                        (tok-punct-p tok ";"))
                    (setf (first frame) nil (second frame) nil)))))))
        (if (null insertions)
            sql
            (let ((out sql))
              (dolist (ins (sort insertions #'> :key #'car) out)
                (let ((pos (car ins))
                      (pfx (cdr ins)))
                  (setq out (concatenate 'string
                                         (subseq out 0 pos)
                                         pfx
                                         (subseq out pos)))))))))))

(defun %schema-qualify-element (schema-lc el &optional local-names)
  "Return a fresh copy of schema element AST EL with unqualified object and
reference names qualified by SCHEMA-LC, without mutating EL.
When LOCAL-NAMES is supplied, unqualified source table references in CREATE VIEW
and CREATE TABLE AS matching LOCAL-NAMES are also qualified (respecting CTEs).
Signals SQLSTATE 42601 for statements that are not valid CREATE SCHEMA elements."
  (cond
    ((stmt-create-table-p el)
     (let ((copy (asql.sql::copy-stmt-create-table el))
           (temp (stmt-create-table-temp el)))
       (unless temp
         (setf (stmt-create-table-name copy)
               (%schema-qualify-name schema-lc (stmt-create-table-name el)))
         (setf (stmt-create-table-columns copy)
               (mapcar (lambda (cd) (%schema-qualify-col-def schema-lc cd))
                       (stmt-create-table-columns el)))
         (when (asql.sql::stmt-create-table-foreign-keys el)
           (setf (asql.sql::stmt-create-table-foreign-keys copy)
                 (mapcar (lambda (entry)
                           (if (and (consp entry) (fk-def-p (second entry)))
                               (list (first entry)
                                     (%schema-qualify-fk-def schema-lc (second entry)))
                               entry))
                         (asql.sql::stmt-create-table-foreign-keys el))))
         (when (asql.sql::stmt-create-table-partition-of el)
           (setf (asql.sql::stmt-create-table-partition-of copy)
                 (%schema-qualify-name schema-lc
                                       (asql.sql::stmt-create-table-partition-of el))))
         (let ((inh (%stmt-create-table-inherits el)))
           (when (and inh (fboundp '(setf asql.sql::stmt-create-table-inherits)))
             (funcall (fdefinition '(setf asql.sql::stmt-create-table-inherits))
                      (mapcar (lambda (p) (%schema-qualify-name schema-lc p)) inh)
                      copy))))
       copy))
    ((stmt-create-table-as-p el)
     (let ((copy (asql.sql::copy-stmt-create-table-as el)))
       (unless (stmt-create-table-as-temp el)
         (setf (stmt-create-table-as-name copy)
               (%schema-qualify-name schema-lc (stmt-create-table-as-name el)))
         (when (and local-names (stmt-create-table-as-query el))
           (setf (stmt-create-table-as-query copy)
                 (%schema-qualify-query-ast schema-lc local-names
                                            (stmt-create-table-as-query el)))))
       copy))
    ((stmt-create-view-p el)
     (let ((copy (asql.sql::copy-stmt-create-view el)))
       (unless (stmt-create-view-temp el)
         (setf (stmt-create-view-name copy)
               (%schema-qualify-name schema-lc (stmt-create-view-name el)))
         (when (and local-names (stmt-create-view-query-text el))
           (setf (stmt-create-view-query-text copy)
                 (%schema-qualify-view-sql schema-lc local-names
                                           (stmt-create-view-query-text el)))))
       copy))
    ((stmt-create-index-p el)
     (let ((copy (asql.sql::copy-stmt-create-index el)))
       (setf (stmt-create-index-name copy)
             (%schema-qualify-name schema-lc (stmt-create-index-name el)))
       (setf (stmt-create-index-table copy)
             (%schema-qualify-name schema-lc (stmt-create-index-table el)))
       copy))
    ((stmt-create-trigger-p el)
     (let ((copy (asql.sql::copy-stmt-create-trigger el)))
       (unless (stmt-create-trigger-temp el)
         (setf (stmt-create-trigger-name copy)
               (%schema-qualify-name schema-lc (stmt-create-trigger-name el)))
         (setf (stmt-create-trigger-table copy)
               (%schema-qualify-name schema-lc (stmt-create-trigger-table el))))
       copy))
    (t
     (error 'sql-runtime-error :code "42601"
            :message (format nil "unsupported element in CREATE SCHEMA: ~S" el)))))

(defun %snapshot-ht-for-undo (ht restore-slot-fn)
  "Return a rollback closure that restores both the original slot reference HT
(via RESTORE-SLOT-FN) and HT's exact entries while preserving HT object identity
(for DB-ISOLATED-P and shared catalog refs)."
  (let ((saved (make-hash-table :test (hash-table-test ht)
                                :size (hash-table-count ht))))
    (maphash (lambda (k v) (setf (gethash k saved) v)) ht)
    (lambda ()
      (funcall restore-slot-fn ht)
      (clrhash ht)
      (maphash (lambda (k v) (setf (gethash k ht) v)) saved))))

(defun %capture-schema-undo-ops (db)
  "Capture rollback closures covering all catalog hash tables (restoring both
slot references and entries) and dirty/sequence flags that CREATE SCHEMA
elements may mutate."
  (let* ((shared (asql-db-shared db))
         (use-shared (and shared (not (db-isolated-p db))))
         (views-owner (if use-shared shared db))
         (triggers-owner (if use-shared shared db))
         (orig-tables (asql-db-tables db))
         (orig-indexes (asql-db-indexes db))
         (orig-views (asql-db-views views-owner))
         (orig-triggers (asql-db-triggers triggers-owner))
         (orig-temp-tables (asql-db-temp-tables db))
         (orig-temp-indexes (asql-db-temp-indexes db))
         (orig-temp-views (asql-db-temp-views db))
         (orig-temp-triggers (asql-db-temp-triggers db))
         (orig-schema-dirty (asql-db-schema-dirty db))
         (orig-dirty-struct (asql-db-dirty-structural-p db))
         (orig-dirty-rows (asql-db-dirty-rows db))
         (orig-dirty-rows-cnt (asql-db-dirty-rows-count db))
         (orig-index-seq (asql-db-index-seq db))
         (orig-trigger-seq (asql-db-trigger-seq db))
         (orig-sh-schema-dirty (and use-shared (asql-db-schema-dirty shared)))
         (orig-sh-dirty-struct (and use-shared (asql-db-dirty-structural-p shared)))
         (orig-sh-dirty-rows (and use-shared (asql-db-dirty-rows shared)))
         (orig-sh-dirty-rows-cnt (and use-shared (asql-db-dirty-rows-count shared)))
         (ops nil))
    (push (if orig-tables
              (%snapshot-ht-for-undo orig-tables (lambda (h) (setf (asql-db-tables db) h)))
              (lambda () (setf (asql-db-tables db) nil)))
          ops)
    (push (if orig-indexes
              (%snapshot-ht-for-undo orig-indexes (lambda (h) (setf (asql-db-indexes db) h)))
              (lambda () (setf (asql-db-indexes db) nil)))
          ops)
    (push (if orig-views
              (%snapshot-ht-for-undo orig-views (lambda (h) (setf (asql-db-views views-owner) h)))
              (lambda () (setf (asql-db-views views-owner) nil)))
          ops)
    (push (if orig-triggers
              (%snapshot-ht-for-undo orig-triggers (lambda (h) (setf (asql-db-triggers triggers-owner) h)))
              (lambda () (setf (asql-db-triggers triggers-owner) nil)))
          ops)
    (push (if orig-temp-tables
              (%snapshot-ht-for-undo orig-temp-tables (lambda (h) (setf (asql-db-temp-tables db) h)))
              (lambda () (setf (asql-db-temp-tables db) nil)))
          ops)
    (push (if orig-temp-indexes
              (%snapshot-ht-for-undo orig-temp-indexes (lambda (h) (setf (asql-db-temp-indexes db) h)))
              (lambda () (setf (asql-db-temp-indexes db) nil)))
          ops)
    (push (if orig-temp-views
              (%snapshot-ht-for-undo orig-temp-views (lambda (h) (setf (asql-db-temp-views db) h)))
              (lambda () (setf (asql-db-temp-views db) nil)))
          ops)
    (push (if orig-temp-triggers
              (%snapshot-ht-for-undo orig-temp-triggers (lambda (h) (setf (asql-db-temp-triggers db) h)))
              (lambda () (setf (asql-db-temp-triggers db) nil)))
          ops)
    (push (lambda ()
            (setf (asql-db-schema-dirty db) orig-schema-dirty
                  (asql-db-dirty-structural-p db) orig-dirty-struct
                  (asql-db-dirty-rows db) orig-dirty-rows
                  (asql-db-dirty-rows-count db) orig-dirty-rows-cnt
                  (asql-db-index-seq db) orig-index-seq
                  (asql-db-trigger-seq db) orig-trigger-seq)
            (when use-shared
              (setf (asql-db-schema-dirty shared) orig-sh-schema-dirty
                    (asql-db-dirty-structural-p shared) orig-sh-dirty-struct
                    (asql-db-dirty-rows shared) orig-sh-dirty-rows
                    (asql-db-dirty-rows-count shared) orig-sh-dirty-rows-cnt)))
          ops)
    ops))

(defun exec-create-schema (db stmt)
  "Execute PostgreSQL CREATE SCHEMA [IF NOT EXISTS] [name] [AUTHORIZATION role]
[schema_element ...].  Atomically registers the schema and runs inline DDL
elements with unqualified names qualified to `<schema>.'; on any failure,
rolls back the schema catalog entry and all objects created in this call."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE SCHEMA is only supported in PostgreSQL dialect"))
  (%require-schema-helpers)
  (let* ((raw-name (stmt-create-schema-name stmt))
         (auth (stmt-create-schema-authorization stmt))
         (if-not-exists (stmt-create-schema-if-not-exists stmt))
         (elements (stmt-create-schema-elements stmt))
         (schema-name (or raw-name auth)))
    (unless (and (stringp schema-name) (> (length (pg-trim-ws schema-name)) 0))
      (error 'sql-runtime-error :code "42601"
             :message "schema name or AUTHORIZATION role is required"))
    (let* ((schema-lc (string-downcase (pg-trim-ws schema-name)))
           (pre-exists-p (funcall 'schema-exists-p db schema-lc)))
      (when (and pre-exists-p if-not-exists)
        (return-from exec-create-schema
          (make-exec-result :command-p t :tag "CREATE SCHEMA")))
      (%schema-preflight-elements db elements)
      (multiple-value-bind (type-snap take-type-snap)
          (%safe-type-catalog-snapshot db)
        (unless take-type-snap
          (error 'sql-unsupported-error
                 :message "failed to capture catalog snapshot before CREATE SCHEMA"))
        (let ((undo-ops (%capture-schema-undo-ops db))
              (local-names (make-hash-table :test 'equal))
              (ok nil))
          (unwind-protect
               (progn
                 (funcall 'register-schema db schema-lc
                          :if-not-exists if-not-exists
                          :authorization auth)
                 (when (and pre-exists-p (not if-not-exists))
                   (error 'sql-runtime-error :code "42P06"
                          :message (format nil "schema \"~A\" already exists" schema-lc)))
                 (dolist (el elements)
                   (let ((lname (%schema-local-name-of el)))
                     (when lname
                       (setf (gethash lname local-names) t)))
                   (exec-statement-1 db (%schema-qualify-element schema-lc el local-names) nil))
                 (db-mark-schema-dirty db)
                 (setq ok t))
            (unless ok
              (dolist (undo undo-ops)
                (handler-case (funcall undo) (error () nil)))
              (when take-type-snap
                (handler-case (%safe-type-catalog-restore db type-snap)
                  (error () nil)))
              (handler-case (%invalidate-index-flags-cache) (error () nil))
              (handler-case (clrhash *prepared-insert-cache*) (error () nil))))))
      (make-exec-result :command-p t :tag "CREATE SCHEMA"))))

(defun %drop-schema-helpers-available-p ()
  "True when S222 DROP SCHEMA catalog helpers and a usable snapshot/restore pair
for the active *DB-TYPE-CATALOG-LOCK* ownership state are bound."
  (and (fboundp 'drop-schema)
       (fboundp 'schema-exists-p)
       (%inherits-snapshot-pair-available-p)))

(defun %require-drop-schema-helpers ()
  "Fail explicitly before mutating state if S222 drop-schema helpers or
snapshot/restore hooks are missing or only partially loaded."
  (unless (%drop-schema-helpers-available-p)
    (error 'sql-unsupported-error
           :message "schema catalog helpers are incomplete or unavailable")))

(defun %drop-schema-proper-list-p (obj)
  "Return T if OBJ is a finite proper list (NIL or non-circular cons chain ending in NIL)."
  (cond
    ((null obj) t)
    ((not (consp obj)) nil)
    (t
     (loop for slow = obj then (cdr slow)
           for fast = (cdr obj) then (cddr fast)
           do (cond
                ((null fast) (return t))
                ((not (consp fast)) (return nil))
                ((null (cdr fast)) (return t))
                ((not (consp (cdr fast))) (return nil))
                ((eq slow fast) (return nil))
                ((eq slow (cdr fast)) (return nil)))))))

(defun %drop-schema-key-in-schema-p (key schema-lc)
  "True when catalog KEY belongs to canonical lowercased schema SCHEMA-LC.
S222's schema catalog always stores canonical lowercased schema names
((string-downcase (pg-trim-ws raw))).  Matches `<schema-lc>.' prefix after
folding KEY's qualifier once with STRING-DOWNCASE and comparing with STRING=;
for `public', also matches unqualified keys (no `.' separator)."
  (when (and (stringp key) (stringp schema-lc))
    (let ((dot (position #\. key)))
      (if dot
          (and (= dot (length schema-lc))
               (string= (string-downcase (subseq key 0 dot)) schema-lc))
          (string= schema-lc "public")))))

(defun %drop-schema-system-schema-p (schema-lc)
  "True when SCHEMA-LC names a protected PostgreSQL system schema."
  (let ((sys (if (boundp '*pg-system-schemas*)
                 (symbol-value '*pg-system-schemas*)
                 '("information_schema" "pg_catalog" "pg_temp"))))
    (not (null (member schema-lc sys :test #'string=)))))

(defun %capture-drop-schema-extra-undo-ops (db)
  "Capture additional rollback closures beyond %CAPTURE-SCHEMA-UNDO-OPS for
state mutated by DROP SCHEMA ... CASCADE (autoinc, FTS5 metadata, dirty-tables,
and surviving tables' column FK vectors / table-level FK lists)."
  (let* ((shared (asql-db-shared db))
         (use-shared (and shared (not (db-isolated-p db))))
         (owner (if use-shared shared db))
         (orig-autoinc (asql-db-autoinc owner))
         (orig-temp-autoinc (asql-db-temp-autoinc db))
         (orig-fts (asql-db-fts-tables owner))
         (orig-dirty-tables (asql-db-dirty-tables db))
         (orig-sh-dirty-tables (and use-shared (asql-db-dirty-tables shared)))
         (all-tables (asql-db-tables db))
         (ops nil))
    (push (if orig-autoinc
              (%snapshot-ht-for-undo orig-autoinc (lambda (h) (setf (asql-db-autoinc owner) h)))
              (lambda () (setf (asql-db-autoinc owner) nil)))
          ops)
    (push (if orig-temp-autoinc
              (%snapshot-ht-for-undo orig-temp-autoinc (lambda (h) (setf (asql-db-temp-autoinc db) h)))
              (lambda () (setf (asql-db-temp-autoinc db) nil)))
          ops)
    (push (if orig-fts
              (%snapshot-ht-for-undo orig-fts (lambda (h) (setf (asql-db-fts-tables owner) h)))
              (lambda () (setf (asql-db-fts-tables owner) nil)))
          ops)
    (let ((acl-snap (%pg-w54-snapshot-acls db))
          (rule-snap (%pg-w54-snapshot-rules db))
          (policy-snap (%pg-w55-snapshot-policies db))
          (comment-snap (%pg-w55-snapshot-comments db)))
      (push (lambda ()
              (%pg-w54-restore-acls db acl-snap)
              (%pg-w54-restore-rules db rule-snap)
              (%pg-w55-restore-policies db policy-snap)
              (%pg-w55-restore-comments db comment-snap))
            ops))
    (push (if orig-dirty-tables
              (%snapshot-ht-for-undo orig-dirty-tables (lambda (h) (setf (asql-db-dirty-tables db) h)))
              (lambda () (setf (asql-db-dirty-tables db) nil)))
          ops)
    (when use-shared
      (push (if orig-sh-dirty-tables
                (%snapshot-ht-for-undo orig-sh-dirty-tables (lambda (h) (setf (asql-db-dirty-tables shared) h)))
                (lambda () (setf (asql-db-dirty-tables shared) nil)))
            ops))
    (when all-tables
      (maphash (lambda (tn tbl)
                 (declare (ignore tn))
                 (let* ((t-ref tbl)
                        (col-copy (map 'vector #'copy-colinfo (asql-table-columns tbl)))
                        (orig-tfks (copy-list (asql-table-foreign-keys tbl))))
                   (push (lambda ()
                           (let ((cols (asql-table-columns t-ref)))
                             (dotimes (i (length col-copy))
                               (setf (aref cols i) (copy-colinfo (aref col-copy i)))))
                           (setf (asql-table-foreign-keys t-ref) (copy-list orig-tfks))
                           (clear-table-row-caches t-ref))
                         ops)))
               all-tables))
    ops))

(defun %drop-literal-public-tables (db literal-keys)
  "Drop literal `public.<key>' entries stored verbatim in ASQL-DB-TABLES with
full permanent-table dependency cleanup: inheritance/partition catalog cleanup,
dependent main/temp views, table removal, indexes, autoinc, triggers, deferred
FTS5 metadata drop, and cross-schema child FK stripping on surviving tables."
  (when literal-keys
    (let* ((tbls (asql-db-tables db))
           (mv (db-main-views db))
           (tv (db-temp-views db))
           (ai-ht (db-main-autoinc db))
           (trig-ht (%main-trigger-hash db))
           (literal-lc (mapcar #'string-downcase literal-keys)))
      ;; 1. Clean up inheritance & partition metadata for each literal key.
      (dolist (lk literal-keys)
        (when (and (postgres-dialect-p) (%inherits-helpers-available-p))
          (funcall 'cleanup-inherits-on-drop db lk :temp nil :cascade t))
        (when (and (postgres-dialect-p) (fboundp 'pg-cleanup-partition-on-drop))
          (funcall 'pg-cleanup-partition-on-drop db lk :temp nil)))
      ;; 2. Collect and drop dependent main/temp views.
      (multiple-value-bind (dep-main dep-temp)
          (%collect-dependent-views
           db
           (mapcar (lambda (lk) (cons lk nil)) literal-keys))
        (dolist (vn dep-main)
          (remhash vn mv))
        (dolist (vn dep-temp)
          (remhash vn tv)))
      ;; 3. Remove physical table entries, indexes, autoinc, triggers, and defer FTS5 drops.
      (dolist (lk literal-keys)
        (when tbls (remhash lk tbls))
        (dolist (ih (db-index-hashes db))
          (let ((dead nil))
            (maphash (lambda (k v)
                       (when (string= (asql-index-table v) lk)
                         (push k dead)))
                     ih)
            (dolist (k dead)
              (remhash k ih))))
        (when ai-ht (remhash lk ai-ht))
        (when trig-ht (drop-triggers-for-table trig-ht lk))
        (if (consp *deferred-fts5-drops*)
            (push lk (cdr *deferred-fts5-drops*))
            (fts5-drop-table db lk)))
      ;; 4. Strip child FKs from surviving tables referencing any dropped literal public key.
      (when tbls
        (flet ((fk-parent-dropped-p (child-schema parent)
                 (let ((p-lc (and (stringp parent) (string-downcase parent))))
                   (and p-lc
                        (or (member p-lc literal-lc :test #'string=)
                            ;; An unqualified FK parent resolves against the surviving
                            ;; child's own schema; only treat it as `public.<p>' when
                            ;; the child itself is in `public' (child-schema is NIL).
                            (and (null child-schema)
                                 (not (%sql-name-has-dot-p parent))
                                 (not (gethash parent tbls))
                                 (member (concatenate 'string "public." p-lc)
                                         literal-lc :test #'string=)))))))
          (maphash (lambda (tname tbl)
                     (let* ((child-sc (multiple-value-bind (sc base) (db-schema-qualifier tname)
                                        (declare (ignore base))
                                        (db-normal-schema-name sc)))
                            (cols (asql-table-columns tbl))
                            (changed nil))
                       (dotimes (i (length cols))
                         (let* ((c (aref cols i))
                                (fks (colinfo-fks c)))
                           (when fks
                             (let ((kept (remove-if
                                          (lambda (fk)
                                            (fk-parent-dropped-p child-sc
                                                                 (asql.sql::fk-def-parent fk)))
                                          fks)))
                               (when (/= (length kept) (length fks))
                                 (let ((nc (copy-colinfo c)))
                                   (setf (colinfo-fks nc) kept
                                         (aref cols i) nc
                                         changed t)))))))
                       (let ((tfks (asql-table-foreign-keys tbl)))
                         (when tfks
                           (let ((kept (remove-if
                                        (lambda (entry)
                                          (fk-parent-dropped-p child-sc
                                                               (asql.sql::fk-def-parent (second entry))))
                                        tfks)))
                             (when (/= (length kept) (length tfks))
                               (setf (asql-table-foreign-keys tbl) kept
                                     changed t)))))
                       (when changed
                         (clear-table-row-caches tbl)
                         (db-mark-table-dirty db tname))))
                   tbls))))))

(defun %collect-schema-physical-keys (ht target-schemas)
  "Collect sorted keys in hash table HT belonging to any schema in TARGET-SCHEMAS."
  (let ((matched nil))
    (when ht
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (when (some (lambda (sc) (%drop-schema-key-in-schema-p k sc))
                             target-schemas)
                   (push (copy-seq k) matched)))
               ht))
    (sort matched #'string<)))

(defun exec-drop-schema (db stmt)
  "Execute PostgreSQL DROP SCHEMA [IF EXISTS] name [, ...] [CASCADE | RESTRICT].
Validates dialect, required helpers, and all schema names before any mutation.
For RESTRICT, delegates directly to S222's DROP-SCHEMA (2BP01 on any dependent
object with zero mutation).  For CASCADE, drops all physical tables and views
belonging to target schemas (plus transitive dependent views and cross-schema
FK references) and calls S222's DROP-SCHEMA atomically under a full
statement-level snapshot + undo rollback boundary."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP SCHEMA is only supported in PostgreSQL dialect"))
  (%require-drop-schema-helpers)
  (let ((raw-names (stmt-drop-schema-names stmt))
        (if-exists (stmt-drop-schema-if-exists stmt))
        (cascade (stmt-drop-schema-cascade stmt)))
    (unless (and (%drop-schema-proper-list-p raw-names) (consp raw-names))
      (error 'sql-runtime-error :code "42601"
             :message "schema names must be a non-empty proper list"))
    (let ((normalized nil))
      (dolist (raw raw-names)
        (unless (and (stringp raw) (> (length (pg-trim-ws raw)) 0))
          (error 'sql-runtime-error :code "42601"
                 :message "schema name must be a non-empty string"))
        (let ((lower (string-downcase (pg-trim-ws raw))))
          (when (position #\. lower)
            (error 'sql-runtime-error :code "42601"
                   :message (format nil "invalid schema name \"~A\"" lower)))
          (push lower normalized)))
      (setq normalized (nreverse normalized))
      ;; Refuse to deadlock if caller already holds *db-type-catalog-lock*.
      (when (%holding-type-catalog-lock-p)
        (error 'sql-unsupported-error
               :message "DROP SCHEMA cannot run while holding the type catalog lock"))
      ;; Phase 1: validate every target schema before mutating anything.
      (let ((targets nil)
            (seen (make-hash-table :test 'equal)))
        (dolist (lower normalized)
          (when (%drop-schema-system-schema-p lower)
            (error 'sql-runtime-error :code "42501"
                   :message (format nil "permission denied to drop schema \"~A\"" lower)))
          (cond
            ((not (funcall 'schema-exists-p db lower))
             (unless if-exists
               (error 'sql-runtime-error :code "3F000"
                      :message (format nil "schema \"~A\" does not exist" lower))))
            ((and (asql-db-attached db) (attached-schema db lower))
             (error 'sql-runtime-error :code "0A000"
                    :message (format nil "cannot drop schema \"~A\" because it shadows an attached database"
                                     lower)))
            ((not (gethash lower seen))
             (setf (gethash lower seen) t)
             (push lower targets))))
        (setq targets (nreverse targets))
        (unless targets
          (return-from exec-drop-schema
            (make-exec-result :command-p t :tag "DROP SCHEMA")))
        ;; Phase 2: RESTRICT delegates straight to S222 DROP-SCHEMA (raises 2BP01 with zero mutation).
        (unless cascade
          (funcall 'drop-schema db targets :if-exists if-exists :cascade nil)
          (db-mark-schema-dirty db)
          (%invalidate-index-flags-cache)
          (clrhash *prepared-insert-cache*)
          (return-from exec-drop-schema
            (make-exec-result :command-p t :tag "DROP SCHEMA")))
        ;; Phase 3: CASCADE drops all physical tables/views and catalog entries atomically.
        (multiple-value-bind (type-snap take-type-snap)
            (%safe-type-catalog-snapshot db)
          (unless take-type-snap
            (error 'sql-unsupported-error
                   :message "failed to capture catalog snapshot before DROP SCHEMA"))
          (let ((undo-ops (nconc (%capture-drop-schema-extra-undo-ops db)
                                 (%capture-schema-undo-ops db)))
                (*deferred-fts5-drops* (cons t nil))
                (ok nil))
            (unwind-protect
                 (progn
                   ;; 3a: Drop all physical tables belonging to target schemas in a single
                   ;; CASCADE DROP TABLE so cross-schema FKs, partitions, inheritance,
                   ;; indexes, triggers, and dependent views are handled together.
                   ;; Qualify unqualified `public' keys as `public.<key>' so a shadowing
                   ;; TEMP table is never dropped by mistake.
                   (let* ((table-keys (%collect-schema-physical-keys (asql-db-tables db) targets))
                          (drop-table-names nil)
                          (literal-public-keys nil))
                     (dolist (tk table-keys)
                       (let ((qual (if (%sql-name-has-dot-p tk)
                                       tk
                                       (concatenate 'string "public." tk))))
                         (if (and (%sql-name-has-dot-p tk)
                                  (%drop-schema-key-in-schema-p tk "public"))
                             (push tk literal-public-keys)
                             (push qual drop-table-names))))
                     (setq drop-table-names (nreverse drop-table-names)
                           literal-public-keys (nreverse literal-public-keys))
                     (when drop-table-names
                       (exec-drop-table db
                                        (make-stmt-drop-table :name (first drop-table-names)
                                                              :extra-names (rest drop-table-names)
                                                              :if-exists nil
                                                              :cascade t)))
                     (when literal-public-keys
                       (%drop-literal-public-tables db literal-public-keys)))
                   ;; 3b: Drop any remaining permanent views belonging to target schemas
                   ;; plus any surviving main/temp views transitively depending on them.
                   (let* ((mv (db-main-views db))
                          (tv (db-temp-views db))
                          (view-keys (%collect-schema-physical-keys mv targets)))
                     (when view-keys
                       (multiple-value-bind (dep-main dep-temp)
                           (%collect-dependent-views
                            db
                            (mapcar (lambda (vk) (cons vk nil)) view-keys))
                         (dolist (vk view-keys)
                           (remhash vk mv)
                           (%pg-w54-drop-rel-meta db :view vk))
                         (dolist (vn dep-main)
                           (remhash vn mv)
                           (%pg-w54-drop-rel-meta db :view vn))
                         (dolist (vn dep-temp)
                           (remhash vn tv)
                           (%pg-w54-drop-rel-meta db :view (concatenate 'string "pg_temp." vn))))))
                   ;; 3c: Remove remaining catalog-owned entries and schema entries via S222.
                   (funcall 'drop-schema db targets :if-exists if-exists :cascade t)
                   (%pg-w54-prune-schema-meta db targets)
                   (db-mark-schema-dirty db)
                   (%invalidate-index-flags-cache)
                   (clrhash *prepared-insert-cache*)
                   (setq ok t))
              (unless ok
                (dolist (undo undo-ops)
                  (handler-case (funcall undo) (error () nil)))
                (when take-type-snap
                  (handler-case (%safe-type-catalog-restore db type-snap)
                    (error () nil)))
                (handler-case (%invalidate-index-flags-cache) (error () nil))
                (handler-case (clrhash *prepared-insert-cache*) (error () nil))))
            ;; Flush deferred FTS5 drops only after the outer statement commits.
            (when ok
              (dolist (fkey (nreverse (cdr *deferred-fts5-drops*)))
                (fts5-drop-table db fkey)))))
        (make-exec-result :command-p t :tag "DROP SCHEMA")))))
