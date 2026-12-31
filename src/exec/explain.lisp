(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; EXPLAIN / EXPLAIN QUERY PLAN
;;;; ---------------------------------------------------------------------------
;;;
;;; EXPLAIN prepares the inner statement (validating every name it mentions) but
;;; never runs it.  EXPLAIN QUERY PLAN reports the access path the executor will
;;; really use: a full table scan unless the WHERE clause has an equality or
;;; range term on an indexed column or on the INTEGER PRIMARY KEY.

(defun explain-params (params)
  (cond ((null params) (make-array 0))
        ((vectorp params) params)
        (t (coerce params 'vector))))

(defun explain-table-key (ref)
  "Lookup name of the base table a FROM ref names."
  (let ((name (table-ref-name ref))
        (schema (asql.sql::table-ref-schema ref)))
    (if (or (null schema) (string= schema "public") (string= schema "main")
            (string= schema "pg_catalog"))
        name
        (concatenate 'string schema "." name))))

(defun explain-require-table (db key)
  (or (find-table db key)
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: ~A" key))))

(defun explain-check-columns (tbl cnames)
  "Refuse a column list naming a column TBL does not have."
  (let ((want (table-col-names tbl)))
    (dolist (c cnames)
      (unless (member c want :test #'string=)
        (error 'sql-runtime-error :code "42703"
               :message (format nil "no such column: ~A" c))))))

(defparameter *explain-recognized-pragmas*
  '("foreign_keys" "table_info" "index_list" "user_version" "journal_mode"))

(defun prepare-cte-lookup (env name)
  (let ((p (assoc name env :test #'string-equal)))
    (and p (cdr p))))

(defun prepare-find-col (groups table name)
  "Mimic FRAME-LOOKUP on one frame of (ALIAS . NAMES) groups."
  (let ((matches 0)
        (merged nil))
    (dolist (g groups)
      (let ((alias (car g))
            (names (cdr g)))
        (when (or (null table) (and alias (string= alias table)))
          (when (position name names :test #'string=)
            (if (and (null table) (stringp alias)
                     (string= alias *using-group-alias*))
                (setq merged t)
                (incf matches))))))
    (cond (merged :found)
          ((= matches 0) nil)
          ((= matches 1) :found)
          (t (error 'sql-runtime-error :code "42702"
                    :message (format nil "ambiguous column name: ~A" name))))))

(defun prepare-resolve-col (frames table name)
  (dolist (frame frames)
    (when (prepare-find-col frame table name)
      (return-from prepare-resolve-col t)))
  (error 'sql-runtime-error :code "42703"
         :message (format nil "no such column: ~A"
                          (if table (concatenate 'string table "." name) name))))

(defun prepare-expr (e frames env db)
  "Validate expression E against the frame stack FRAMES without evaluating it."
  (cond
    ((or (asql.sql::lit-expr-p e) (asql.sql::param-expr-p e)) nil)
    ((asql.sql::col-expr-p e)
     (prepare-resolve-col frames (asql.sql::col-expr-table e)
                          (asql.sql::col-expr-name e)))
    ((asql.sql::star-expr-p e) nil)
    ((asql.sql::in-expr-p e)
     (prepare-expr (asql.sql::in-expr-arg e) frames env db)
     (dolist (x (asql.sql::in-expr-items e))
       (prepare-expr x frames env db))
     (let ((q (asql.sql::in-expr-query e)))
       (when q (prepare-query q db env frames))))
    ((asql.sql::exists-expr-p e)
     (prepare-query (asql.sql::exists-expr-query e) db env frames))
    ((asql.sql::subquery-expr-p e)
     (prepare-query (asql.sql::subquery-expr-query e) db env frames))
    (t (dolist (c (asql.sql::expr-subexprs e))
         (prepare-expr c frames env db))))
  t)

(defun prepare-values-columns (n)
  (let ((out nil))
    (do ((i n (1- i)))
        ((<= i 0) out)
      (push (format nil "column~D" i) out))))

(defun prepare-limit-offset (limit offset frames env db)
  (let ((eframes (cons nil frames)))
    (when limit (prepare-expr limit eframes env db))
    (when offset (prepare-expr offset eframes env db))))

(defun prepare-groups-have-col-p (groups name)
  (dolist (g groups nil)
    (when (position name (cdr g) :test #'string=)
      (return t))))

(defun prepare-natural-using (l r)
  (let ((out nil))
    (dolist (g l)
      (dotimes (i (length (cdr g)))
        (let ((nm (aref (cdr g) i)))
          (when (and (prepare-groups-have-col-p r nm)
                     (not (member nm out :test #'string=)))
            (push nm out)))))
    (nreverse out)))

(defun prepare-star-names (groups tbl)
  "Output column names of a `*' / `tbl.*' item over GROUPS."
  (let ((merged (make-hash-table :test 'equal))
        (emitted (make-hash-table :test 'equal))
        (out nil)
        (match nil))
    (dolist (g groups)
      (when (and (stringp (car g)) (string= (car g) *using-group-alias*))
        (dotimes (i (length (cdr g)))
          (setf (gethash (aref (cdr g) i) merged) t))))
    (dolist (g groups)
      (let ((alias (car g))
            (names (cdr g)))
        (when (or (null tbl)
                  (and alias (stringp alias) (string= alias tbl)
                       (not (string= alias *using-group-alias*))))
          (setq match t)
          (dotimes (i (length names))
            (let ((nm (aref names i)))
              (if (and (null tbl) (nth-value 1 (gethash nm merged)))
                  (unless (nth-value 1 (gethash nm emitted))
                    (setf (gethash nm emitted) t)
                    (push nm out))
                  (push nm out)))))))
    (when (and tbl (null match))
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: ~A" tbl)))
    (nreverse out)))

(defun prepare-from (ref db env frames)
  "Validate FROM item REF and return its (ALIAS . COLUMN-NAME-VECTOR) groups."
  (cond
    ((null ref) nil)
    ((asql.sql::table-ref-p ref)
     (let* ((name (asql.sql::table-ref-name ref))
            (schema (asql.sql::table-ref-schema ref))
            (alias (or (asql.sql::table-ref-alias ref) name))
            (cte (and (pg-real-schema-name-p schema)
                      (prepare-cte-lookup env name))))
       (cond
         (cte (list (cons alias cte)))
         (t
          (let ((tbl (and (db-schema-visible-p db schema)
                          (find-table db (db-qual-name schema name)))))
            (cond
              (tbl (list (cons alias (table-col-name-vec tbl))))
              ((pg-catalog-ref-p schema name)
               (multiple-value-bind (cols rows) (pg-catalog-table db name)
                 (declare (ignore rows))
                 (if cols
                     (list (cons alias (list-to-vec cols)))
                     (error 'sql-runtime-error :code "42P01"
                            :message (format nil "no such table: pg_catalog.~A" name)))))
              (t (error 'sql-runtime-error :code "42P01"
                        :message (format nil "no such table: ~A"
                                         (if (or (null schema)
                                                 (string= schema "public"))
                                             name
                                             (concatenate 'string schema "." name)))))))))))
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
         (setq using (prepare-natural-using l r)))
       (when on
         (prepare-expr on (cons combined frames) env db))
       (when using
         (dolist (c using)
           (unless (and (prepare-groups-have-col-p l c)
                        (prepare-groups-have-col-p r c))
             (error 'sql-runtime-error :code "42703"
                    :message (format nil "cannot join using column ~A - column not present in both tables" c))))
         (setq combined
               (append combined
                       (list (cons *using-group-alias* (list-to-vec using))))))
       combined))
    (t (error 'sql-unsupported-error
              :message (format nil "unsupported FROM item ~S" ref)))))

(defun prepare-cte (def db env frames)
  "Validate CTE DEF and return its output column names as a vector."
  (let* ((name (asql.sql::cte-def-name def))
         (body (asql.sql::cte-def-query def))
         (decl (asql.sql::cte-def-columns def))
         (recursive (asql.sql::cte-def-recursive def))
         (cols nil))
    (cond
      ((and recursive (asql.sql::stmt-setop-p body))
       (let* ((split (flatten-union-arms body))
              (arms (first split))
              (ops (second split)))
         (if (null arms)
             (setq cols (prepare-query body db env frames))
             (let* ((first-cols (prepare-query (first arms) db env frames))
                    (self-cols (if decl
                                   (list-to-vec decl)
                                   (list-to-vec first-cols)))
                    (env2 (acons name self-cols env)))
               (dolist (a (cdr arms))
                 (let ((ac (prepare-query a db env2 frames)))
                   (unless (= (length ac) (length first-cols))
                     (error 'sql-runtime-error :code "42601"
                            :message (format nil "SELECTs to the left and right of ~A do not have the same number of result columns"
                                             (setop-name (or (car ops) :union)))))))
               (setq cols first-cols)))))
      ((and recursive decl (stmt-references-name-p body name))
       (let ((env2 (acons name (list-to-vec decl) env)))
         (setq cols (prepare-query body db env2 frames))))
      (t (setq cols (prepare-query body db env frames))))
    (when decl
      (let ((nv (list-to-vec decl)))
        (unless (= (length nv) (length cols))
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "table ~A has ~D values for ~D columns"
                                  name (length cols) (length nv))))
        (setq cols decl)))
    (coerce cols 'vector)))

(defun prepare-query (stmt db env frames)
  "Validate query STMT without evaluating expressions or materializing rows.
Returns its output column names as a list."
  (cond
    ((asql.sql::stmt-values-p stmt)
     (let* ((rows (asql.sql::stmt-values-rows stmt))
            (ncols (if rows (length (first rows)) 0)))
       (dolist (r rows)
         (unless (= (length r) ncols)
           (error 'sql-runtime-error :code "42601"
                  :message "all VALUES must have the same number of terms"))
         (dolist (e r) (prepare-expr e frames env db)))
       (prepare-values-columns ncols)))
    ((asql.sql::stmt-with-p stmt)
     (let ((env2 env))
       (dolist (c (asql.sql::stmt-with-ctes stmt))
         (let ((cols (prepare-cte c db env2 frames)))
           (push (cons (asql.sql::cte-def-name c) cols) env2)))
       (prepare-query (asql.sql::stmt-with-query stmt) db env2 frames)))
    ((asql.sql::stmt-setop-p stmt)
     (let* ((lc (prepare-query (asql.sql::stmt-setop-left stmt) db env frames))
            (rc (prepare-query (asql.sql::stmt-setop-right stmt) db env frames)))
       (unless (= (length lc) (length rc))
         (error 'sql-runtime-error :code "42601"
                :message (format nil "SELECTs to the left and right of ~A do not have the same number of result columns"
                                 (setop-name (asql.sql::stmt-setop-op stmt)))))
       (let ((outnames (list-to-vec lc)))
         (when (asql.sql::stmt-setop-order-by stmt)
           (let ((oframes (cons (list (cons nil outnames)) frames)))
             (dolist (oi (asql.sql::stmt-setop-order-by stmt))
               (let ((e (asql.sql::order-item-expr oi)))
                 (unless (order-positional-index e outnames)
                   (prepare-expr e oframes env db))))))
         (prepare-limit-offset (asql.sql::stmt-setop-limit stmt)
                               (asql.sql::stmt-setop-offset stmt)
                               frames env db)
         lc)))
    ((asql.sql::stmt-select-p stmt)
     (let* ((groups (prepare-from (asql.sql::stmt-select-from stmt) db env frames))
            (full (cons groups frames))
            (items (asql.sql::stmt-select-columns stmt))
            (outnames nil))
       (dolist (it items)
         (let ((e (asql.sql::select-item-expr it)))
           (if (asql.sql::star-expr-p e)
               (dolist (nm (prepare-star-names groups (asql.sql::star-expr-table e)))
                 (push nm outnames))
               (progn
                 (prepare-expr e full env db)
                 (push (select-item-outname it) outnames)))))
       (setq outnames (nreverse outnames))
       (when (asql.sql::stmt-select-where stmt)
         (prepare-expr (asql.sql::stmt-select-where stmt) full env db))
       (when (asql.sql::stmt-select-group-by stmt)
         (dolist (e (expand-group-by (asql.sql::stmt-select-group-by stmt) stmt))
           (prepare-expr e full env db)))
       (when (asql.sql::stmt-select-having stmt)
         (prepare-expr (asql.sql::stmt-select-having stmt)
                       (append (list groups
                                     (list (cons nil (list-to-vec outnames))))
                               frames)
                       env db))
       (when (asql.sql::stmt-select-order-by stmt)
         (let ((outv (list-to-vec outnames))
               (oframes (cons (list (cons nil (list-to-vec outnames)))
                              (cons groups frames))))
           (dolist (oi (asql.sql::stmt-select-order-by stmt))
             (let ((e (asql.sql::order-item-expr oi)))
               (unless (order-positional-index e outv)
                 (prepare-expr e oframes env db))))))
       (prepare-limit-offset (asql.sql::stmt-select-limit stmt)
                             (asql.sql::stmt-select-offset stmt)
                             frames env db)
       outnames))
    (t (error 'sql-unsupported-error
              :message "EXPLAIN of this statement is not supported"))))

(defun explain-prepare (db stmt params)
  "Prepare STMT the way SQLite does for EXPLAIN: every referenced name must
resolve and every statement shape must be valid, but no expression is
evaluated, no row is materialized and nothing is written."
  (declare (ignore params))
  (cond
    ((or (asql.sql::stmt-select-p stmt) (asql.sql::stmt-setop-p stmt)
         (asql.sql::stmt-with-p stmt) (asql.sql::stmt-values-p stmt))
     (prepare-query stmt db nil nil))
    ((asql.sql::stmt-insert-p stmt)
     (let* ((tname (asql.sql::stmt-insert-table stmt))
            (tbl (require-table db tname))
            (cnames (table-col-name-vec tbl))
            (idxs (resolve-insert-columns tbl (asql.sql::stmt-insert-columns stmt)))
            (q (asql.sql::stmt-insert-query stmt)))
       (validate-insert-values-arity stmt (length idxs))
       (when q
         (let ((qc (prepare-query q db nil nil)))
           (unless (= (length qc) (length idxs))
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "INSERT has ~D values for ~D columns"
                                     (length qc) (length idxs))))))
       (dolist (rexprs (asql.sql::stmt-insert-rows stmt))
         (dolist (e rexprs) (prepare-expr e nil nil db)))
       (when (asql.sql::stmt-insert-upsert-action stmt)
         (resolve-upsert-target tbl (asql.sql::stmt-insert-upsert-target stmt))
         (let* ((sets (resolve-assignment-columns
                       tbl (asql.sql::stmt-insert-upsert-sets stmt)))
                (fgroups (list (cons tname cnames) (cons "excluded" cnames))))
           (dolist (s sets)
             (prepare-expr (cdr s) (list fgroups) nil db))
           (let ((uw (asql.sql::stmt-insert-upsert-where stmt)))
             (when uw (prepare-expr uw (list fgroups) nil db)))))
       (dolist (it (asql.sql::stmt-insert-returning stmt))
         (let ((e (asql.sql::select-item-expr it)))
           (if (asql.sql::star-expr-p e)
               (let ((st (asql.sql::star-expr-table e)))
                 (unless (or (null st) (string= st tname))
                   (error 'sql-runtime-error :code "42P01"
                          :message (format nil "no such table: ~A" st))))
               (prepare-expr e (list (list (cons tname cnames))) nil db)))))
     t)
    ((asql.sql::stmt-update-p stmt)
     (let* ((tname (asql.sql::stmt-update-table stmt))
            (tbl (require-table db tname))
            (cnames (table-col-name-vec tbl))
            (alias (or (asql.sql::stmt-update-alias stmt) tname))
            (groups (list (cons alias cnames)))
            (sets (resolve-assignment-columns tbl (asql.sql::stmt-update-sets stmt)))
            (from (asql.sql::stmt-update-from stmt))
            (allgroups (if from
                           (append groups (prepare-from from db nil nil))
                           groups)))
       (dolist (s sets)
         (prepare-expr (cdr s) (list allgroups) nil db))
       (let ((w (asql.sql::stmt-update-where stmt)))
         (when w (prepare-expr w (list allgroups) nil db)))
       (dolist (it (asql.sql::stmt-update-returning stmt))
         (let ((e (asql.sql::select-item-expr it)))
           (if (asql.sql::star-expr-p e)
               (let ((st (asql.sql::star-expr-table e)))
                 (unless (or (null st) (string= st alias))
                   (error 'sql-runtime-error :code "42P01"
                          :message (format nil "no such table: ~A" st))))
               (prepare-expr e (list groups) nil db)))))
     t)
    ((asql.sql::stmt-delete-p stmt)
     (let* ((tname (asql.sql::stmt-delete-table stmt))
            (tbl (require-table db tname))
            (cnames (table-col-name-vec tbl))
            (alias (or (asql.sql::stmt-delete-alias stmt) tname))
            (groups (list (cons alias cnames))))
       (let ((w (asql.sql::stmt-delete-where stmt)))
         (when w (prepare-expr w (list groups) nil db)))
       (dolist (it (asql.sql::stmt-delete-returning stmt))
         (let ((e (asql.sql::select-item-expr it)))
           (if (asql.sql::star-expr-p e)
               (let ((st (asql.sql::star-expr-table e)))
                 (unless (or (null st) (string= st alias))
                   (error 'sql-runtime-error :code "42P01"
                          :message (format nil "no such table: ~A" st))))
               (prepare-expr e (list groups) nil db)))))
     t)
    ((asql.sql::stmt-create-table-p stmt)
     (let ((name (asql.sql::stmt-create-table-name stmt))
           (seen (make-hash-table :test 'equal)))
       (db-tables-for db name)
       (when (and (find-table db name)
                  (not (asql.sql::stmt-create-table-if-not-exists stmt)))
         (error 'sql-runtime-error :code "42P07"
                :message (format nil "table ~A already exists" name)))
       (dolist (cd (asql.sql::stmt-create-table-columns stmt))
         (let ((cn (asql.sql::col-def-name cd)))
           (when (nth-value 1 (gethash cn seen))
             (error 'sql-runtime-error :code "42701"
                    :message (format nil "duplicate column name: ~A" cn)))
           (setf (gethash cn seen) t)))
       t))
    ((asql.sql::stmt-create-table-as-p stmt)
     (let ((name (asql.sql::stmt-create-table-as-name stmt)))
       (db-tables-for db name)
       (when (and (find-table db name)
                  (not (asql.sql::stmt-create-table-as-if-not-exists stmt)))
         (error 'sql-runtime-error :code "42P07"
                :message (format nil "table ~A already exists" name)))
       (prepare-query (asql.sql::stmt-create-table-as-query stmt) db nil nil)
       t))
    ((asql.sql::stmt-create-index-p stmt)
     (validate-create-index-target db stmt)
     t)
    ((asql.sql::stmt-drop-table-p stmt)
     (let ((name (asql.sql::stmt-drop-table-name stmt)))
       (unless (or (find-table db name)
                   (asql.sql::stmt-drop-table-if-exists stmt))
         (error 'sql-runtime-error :code "42P01"
                :message (format nil "no such table: ~A" name)))
       t))
    ((asql.sql::stmt-drop-index-p stmt)
     (validate-drop-index-target db stmt)
     t)
    ((asql.sql::stmt-alter-add-p stmt)
     (let* ((tname (asql.sql::stmt-alter-add-table stmt))
            (tbl (require-table db tname))
            (cd (asql.sql::stmt-alter-add-col stmt))
            (cname (asql.sql::col-def-name cd)))
       (when (member cname (table-col-names tbl) :test #'string=)
         (error 'sql-runtime-error :code "42701"
                :message (format nil "duplicate column name: ~A" cname)))
       (when (asql.sql::col-def-primary-key cd)
         (error 'sql-unsupported-error
                :message "ALTER TABLE ADD COLUMN ... PRIMARY KEY is not supported"))
       (when (asql.sql::col-def-unique cd)
         (error 'sql-unsupported-error
                :message "ALTER TABLE ADD COLUMN ... UNIQUE is not supported"))
       t))
    ((asql.sql::stmt-alter-rename-table-p stmt)
     (let ((old (asql.sql::stmt-alter-rename-table-table stmt))
           (new (asql.sql::stmt-alter-rename-table-new-name stmt)))
       (require-table db old)
       (when (or (find-table db new)
                 (nth-value 1 (gethash new (asql-db-indexes db))))
         (error 'sql-runtime-error :code "42P07"
                :message (format nil "there is already another table or index with this name: ~A" new)))
       t))
    ((or (asql.sql::stmt-alter-rename-column-p stmt)
         (asql.sql::stmt-alter-drop-column-p stmt))
     (let* ((rename-p (asql.sql::stmt-alter-rename-column-p stmt))
            (tname (if rename-p
                       (asql.sql::stmt-alter-rename-column-table stmt)
                       (asql.sql::stmt-alter-drop-column-table stmt)))
            (cname (if rename-p
                       (asql.sql::stmt-alter-rename-column-old-name stmt)
                       (asql.sql::stmt-alter-drop-column-col stmt)))
            (tbl (require-table db tname)))
       (unless (member cname (table-col-names tbl) :test #'string=)
         (error 'sql-runtime-error :code "42703"
                :message (format nil "no such column: ~A" cname)))
       t))
    ((asql.sql::stmt-pragma-p stmt)
     (multiple-value-bind (schema pname)
         (pragma-split-name (asql.sql::stmt-pragma-name stmt))
       (unless (member pname *explain-recognized-pragmas* :test #'string=)
         (error 'sql-unsupported-error
                :message (format nil "PRAGMA ~A is not supported"
                                 (asql.sql::stmt-pragma-name stmt))))
       (when (and (string= pname "user_version") (string= (or schema "") "temp"))
         (error 'sql-unsupported-error
                :message "PRAGMA temp.user_version is not supported"))
       (when schema (pragma-resolve-schema db schema))
       t))
    ((asql.sql::stmt-vacuum-p stmt)
     (when (asql.sql::stmt-vacuum-into stmt)
       (error 'sql-unsupported-error :message "VACUUM INTO is not supported"))
     (let ((schema (asql.sql::stmt-vacuum-schema stmt)))
       (when (and schema (not (string-equal schema "main")))
         (error 'sql-unsupported-error
                :message (format nil "VACUUM of schema ~A is not supported" schema))))
     t)
    ((asql.sql::stmt-reindex-p stmt)
     (let* ((schema (asql.sql::stmt-reindex-schema stmt))
            (name (asql.sql::stmt-reindex-name stmt))
            (ns (db-normal-schema-name schema)))
       (cond
         ((and (null ns) (null name)) t)
         ((and (null ns) name (attached-schema db name)) t)
         (t
          (unless (or (null ns) (string= ns "temp") (attached-schema db ns))
            (error 'sql-runtime-error :code "HY000"
                   :message (format nil "unknown database ~A" schema)))
          (when name
            (unless (or (and ns (string= ns "temp"))
                        (let ((ih (reindex-resolve-schema db ns)))
                          (and ih (nth-value 1 (gethash name ih))))
                        (find-table db (if ns
                                           (concatenate 'string ns "." name)
                                           name)))
              (error 'sql-runtime-error :code "42704"
                     :message "unable to identify the object to be reindexed")))
          t))))
    ((asql.sql::stmt-attach-p stmt)
     (error 'sql-unsupported-error
            :message "EXPLAIN of ATTACH is not supported"))
    ((asql.sql::stmt-detach-p stmt)
     (error 'sql-unsupported-error
            :message "EXPLAIN of DETACH is not supported"))
    ((asql.sql::stmt-explain-p stmt)
     (error 'sql-unsupported-error :message "nested EXPLAIN is not supported"))
    (t (error 'sql-unsupported-error
              :message "EXPLAIN of this statement is not supported")))
  t)

(defun explain-tag (stmt)
  "A short SQLite-style name for STMT."
  (cond ((or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
             (stmt-values-p stmt)) "SELECT")
        ((stmt-insert-p stmt) "INSERT")
        ((stmt-update-p stmt) "UPDATE")
        ((stmt-delete-p stmt) "DELETE")
        ((or (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)) "CREATE TABLE")
        ((stmt-drop-table-p stmt) "DROP TABLE")
        ((stmt-create-index-p stmt) "CREATE INDEX")
        ((stmt-drop-index-p stmt) "DROP INDEX")
        ((or (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
             (asql.sql::stmt-alter-rename-column-p stmt)
             (stmt-alter-drop-column-p stmt)) "ALTER TABLE")
        ((stmt-pragma-p stmt) "PRAGMA")
        ((or (stmt-begin-p stmt) (stmt-commit-p stmt) (stmt-rollback-p stmt)) "TRANSACTION")
        ((asql.sql::stmt-explain-p stmt) "EXPLAIN")
        ((asql.sql::stmt-vacuum-p stmt) "VACUUM")
        ((asql.sql::stmt-reindex-p stmt) "REINDEX")
        ((asql.sql::stmt-attach-p stmt) "ATTACH")
        ((asql.sql::stmt-detach-p stmt) "DETACH")
        (t "SQL")))

(defun explain-opcode (stmt)
  "The engine operation that will run for STMT."
  (cond ((or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
             (stmt-values-p stmt)) "Rewind")
        ((stmt-insert-p stmt) "Insert")
        ((stmt-update-p stmt) "Update")
        ((stmt-delete-p stmt) "Delete")
        ((or (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)) "CreateBtree")
        ((stmt-drop-table-p stmt) "Clear")
        ((stmt-create-index-p stmt) "CreateIndex")
        ((stmt-drop-index-p stmt) "Destroy")
        (t "Noop")))

(defun explain-flat-refs (ref)
  "Every base-table ref of a FROM clause, in order."
  (cond
    ((null ref) nil)
    ((table-ref-p ref) (list ref))
    ((subquery-ref-p ref) nil)
    ((join-ref-p ref)
     (append (explain-flat-refs (join-ref-left ref))
             (explain-flat-refs (join-ref-right ref))))
    (t nil)))

(defun explain-target-tables (stmt)
  "The tables a statement names, in order."
  (cond
    ((stmt-select-p stmt)
     (mapcar #'explain-table-key (explain-flat-refs (stmt-select-from stmt))))
    ((stmt-with-p stmt) (explain-target-tables (stmt-with-query stmt)))
    ((stmt-setop-p stmt)
     (append (explain-target-tables (stmt-setop-left stmt))
             (explain-target-tables (stmt-setop-right stmt))))
    ((stmt-insert-p stmt) (list (stmt-insert-table stmt)))
    ((stmt-update-p stmt) (list (stmt-update-table stmt)))
    ((stmt-delete-p stmt) (list (stmt-delete-table stmt)))
    ((stmt-create-table-p stmt) (list (stmt-create-table-name stmt)))
    ((stmt-create-table-as-p stmt) (list (stmt-create-table-as-name stmt)))
    ((stmt-drop-table-p stmt) (list (stmt-drop-table-name stmt)))
    ((stmt-create-index-p stmt) (list (stmt-create-index-table stmt)))
    (t nil)))

(defun exec-explain-plain (db inner params)
  "EXPLAIN <stmt>: a truthful outline of what the engine would do, no execution."
  (explain-prepare db inner params)
  (let ((rows nil)
        (addr 1)
        (tables (explain-target-tables inner)))
    (push (list 0 "Init" 0 1 0 "" 0
                (format nil "Start at 1: ~A" (explain-tag inner)))
          rows)
    (dolist (tname tables)
      (let ((tbl (find-table db tname)))
        (push (list addr "OpenRead" 0 0 0 tname 0
                    (format nil "~D columns of table ~A"
                            (if tbl (length (asql-table-columns tbl)) 0)
                            tname))
              rows))
      (incf addr))
    (push (list addr (explain-opcode inner) 0 0 0
                (explain-tag inner) 0 (explain-tag inner))
          rows)
    (incf addr)
    (push (list addr "Halt" 0 0 0 "" 0 "") rows)
    (make-exec-result :columns '("addr" "opcode" "p1" "p2" "p3" "p4" "p5" "comment")
                      :rows (nreverse rows)
                      :command-p nil
                      :tag "EXPLAIN")))

(defun eqp-op-text (op)
  (case op (:lt "<") (:le "<=") (:gt ">") (:ge ">=") (t "=")))

(defun eqp-named-index (db tbl-key colname)
  "An explicit index of TBL-KEY whose leading column is COLNAME, if any."
  (let ((found nil))
    (dolist (h (db-index-hashes db) found)
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (when (and (string= (asql-index-table v) tbl-key)
                            (let ((cols (asql-index-columns v)))
                              (and cols (string= (first cols) colname))))
                   (when (or (null found) (> (asql-index-seq v) (asql-index-seq found)))
                     (setq found v))))
               h))))

(defun eqp-table-detail (db ref where params)
  "The query-plan line for one table of a FROM clause."
  (declare (ignore params))
  (let* ((name (table-ref-name ref))
         (alias (or (table-ref-alias ref) name))
         (key (explain-table-key ref))
         (tbl (find-table db key)))
    (if (null tbl)
        (format nil "SCAN ~A" alias)
        (let* ((cnames (table-col-name-vec tbl))
               (hit nil))
          (when where
            (dolist (c (conjuncts where))
              (when (and (null hit) (binary-expr-p c))
                (let ((h (index-cmp-hit c cnames alias)))
                  (when h (setq hit h))))))
          (if (null hit)
              (format nil "SCAN ~A" alias)
              (let* ((colidx (first hit))
                     (op (second hit))
                     (colname (aref cnames colidx))
                     (ix (eqp-named-index db key colname)))
                (cond
                  (ix (format nil "SEARCH ~A USING INDEX ~A (~A~A?)"
                              alias (asql-index-name ix) colname
                              (eqp-op-text op)))
                  ((integer-primary-key-p (aref (asql-table-columns tbl) colidx))
                   (format nil "SEARCH ~A USING INTEGER PRIMARY KEY (rowid~A?)"
                           alias (eqp-op-text op)))
                  (t (format nil "SCAN ~A" alias)))))))))

(defun eqp-detail-strings (db ref where params single)
  "Detailed plan strings for one FROM item REF."
  (cond
    ((null ref) nil)
    ((asql.sql::table-ref-p ref)
     (list (eqp-table-detail db ref (if single where nil) params)))
    ((asql.sql::subquery-ref-p ref)
     (mapcar (lambda (row) (or (fourth row) ""))
             (eqp-rows db (asql.sql::subquery-ref-query ref) params)))
    ((asql.sql::join-ref-p ref)
     (append (eqp-detail-strings db (asql.sql::join-ref-left ref) nil params nil)
             (eqp-detail-strings db (asql.sql::join-ref-right ref) nil params nil)))
    (t nil)))

(defun eqp-rows (db stmt params)
  "The EXPLAIN QUERY PLAN detail lines for STMT.  Statements without an
access path return zero rows rather than a fabricated plan line."
  (cond
    ((asql.sql::stmt-with-p stmt)
     (append
      (let ((out nil))
        (dolist (c (asql.sql::stmt-with-ctes stmt))
          (setq out (append out
                            (eqp-rows db (asql.sql::cte-def-query c) params))))
        out)
      (eqp-rows db (asql.sql::stmt-with-query stmt) params)))
    ((asql.sql::stmt-setop-p stmt)
     (append (eqp-rows db (asql.sql::stmt-setop-left stmt) params)
             (eqp-rows db (asql.sql::stmt-setop-right stmt) params)))
    (t
     (let ((details nil))
       (cond
         ((asql.sql::stmt-select-p stmt)
          (let ((from (asql.sql::stmt-select-from stmt))
                (where (asql.sql::stmt-select-where stmt)))
            (if from
                (let ((single (asql.sql::table-ref-p from)))
                  (dolist (d (eqp-detail-strings db from where params single))
                    (push d details)))
                (push "SCAN CONSTANT ROW" details))))
         ((asql.sql::stmt-insert-p stmt)
          (let ((q (asql.sql::stmt-insert-query stmt)))
            (when q
              (dolist (row (eqp-rows db q params))
                (push (or (fourth row) "") details)))))
         ((asql.sql::stmt-update-p stmt)
          (push (format nil "SCAN ~A" (asql.sql::stmt-update-table stmt)) details))
         ((asql.sql::stmt-delete-p stmt)
          (push (format nil "SCAN ~A" (asql.sql::stmt-delete-table stmt)) details)))
       (let ((rows nil)
             (i 0))
         (dolist (d (nreverse details))
           (push (list i 0 0 d) rows)
           (incf i))
         (nreverse rows))))))

(defun exec-explain (db stmt params)
  (let ((inner (asql.sql::stmt-explain-inner stmt)))
    (if (asql.sql::stmt-explain-query-plan stmt)
        (progn
          (explain-prepare db inner params)
          (make-exec-result :columns '("id" "parent" "notused" "detail")
                            :rows (eqp-rows db inner params)
                            :command-p nil
                            :tag "EXPLAIN"))
        (exec-explain-plain db inner params))))

(defun exec-statement-1 (db stmt params)
  (unwind-protect
       (let ((pv (cond ((null params) nil)
                       ((vectorp params) params)
                       (t (coerce params 'vector)))))
         (cond
           ((or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
                (stmt-values-p stmt))
            (multiple-value-bind (cols rows) (exec-select stmt db pv nil)
              (make-exec-result :columns (vec-to-list cols)
                                :rows (mapcar (lambda (r) (vec-to-list r)) rows)
                                :command-p nil
                                :tag (format nil "SELECT ~D" (length rows)))))
           ((stmt-insert-p stmt) (exec-insert db stmt pv))
           ((stmt-update-p stmt) (exec-update db stmt pv))
           ((stmt-delete-p stmt) (exec-delete db stmt pv))
           ((stmt-create-table-p stmt) (exec-create-table db stmt))
           ((stmt-create-table-as-p stmt) (exec-create-table-as db stmt pv))
           ((stmt-alter-add-p stmt) (exec-alter-add-column db stmt))
           ((stmt-alter-drop-column-p stmt) (exec-alter-drop-column db stmt))
           ((stmt-pragma-p stmt) (exec-pragma db stmt))
           ((asql.sql::stmt-explain-p stmt) (exec-explain db stmt pv))
           ((asql.sql::stmt-vacuum-p stmt) (exec-vacuum db stmt))
           ((asql.sql::stmt-reindex-p stmt) (exec-reindex db stmt))
           ((asql.sql::stmt-attach-p stmt) (exec-attach db stmt pv))
           ((asql.sql::stmt-detach-p stmt) (exec-detach db stmt))
           ((stmt-alter-rename-table-p stmt) (exec-alter-rename-table db stmt))
           ((stmt-alter-rename-column-p stmt) (exec-alter-rename-column db stmt))
           ((stmt-drop-table-p stmt) (exec-drop-table db stmt))
           ((stmt-create-index-p stmt) (exec-create-index db stmt))
           ((stmt-drop-index-p stmt) (exec-drop-index db stmt))
           ((stmt-begin-p stmt) (exec-begin db))
           ((stmt-commit-p stmt) (exec-commit db))
           ((stmt-rollback-p stmt) (exec-rollback db))
           ((stmt-rollback-to-p stmt) (exec-rollback-to db (stmt-rollback-to-name stmt)))
           ((stmt-savepoint-p stmt) (exec-savepoint db (stmt-savepoint-name stmt)))
           ((stmt-release-p stmt) (exec-release db (stmt-release-name stmt)))
           ((asql.sql::stmt-set-p stmt) (exec-set db stmt))
           ((asql.sql::stmt-show-p stmt) (exec-show db stmt))
           ((asql.sql::stmt-reset-p stmt) (exec-reset db stmt))
           (t (error 'sql-unsupported-error
                     :message (format nil "unsupported statement ~S" stmt)))))
    (when (stmt-schema-mutating-p stmt)
      (db-clear-parse-cache db))))

(defun exec-statement-safe (db stmt params)
  "exec-statement with a safety net: no non-ASQL condition escapes."
  (let ((res (handler-case (exec-statement db stmt params)
               (asql-error (e) (error e))
               (error (e)
                 (error 'sql-runtime-error :message (format nil "~A" e))))))
    ;; deterministic fault hook: crash while a transaction is still open
    (when (and (asql-db-tx-active db) (not (stmt-begin-p stmt)))
      (asql.wal::crash-point "mid-tx"))
    res))

(defun parse-sql-text (sql)
  "Parse SQL text holding any number of statements into a list of ASTs.
A statement ends at \";\" or at end of input; anything else is a syntax error."
  (asql.sql::with-tokens (sql)
    (let ((stmts nil)
          (done nil))
      (do ()
          (done (nreverse stmts))
        (asql.sql::skip-semicolons)
        (if (eof-p (asql.sql::peek))
            (setq done t)
            (progn
              (push (asql.sql::parse-statement) stmts)
              (unless (or (eof-p (asql.sql::peek))
                          (punct-p (asql.sql::peek) ";"))
                (asql.sql::syntax-err "expected \";\" or end of input"))))))))

(defun parse-sql-text-cached (db sql)
  "Parse SQL text through DB's bounded parsed-statement cache.
The returned statement list is shared and must be treated as read-only."
  (if (or (null db) (not (stringp sql))
          (> (length sql) *parse-cache-max-sql-length*))
      (parse-sql-text sql)
      (let ((cache (or (asql-db-stmt-cache db)
                       (setf (asql-db-stmt-cache db)
                             (make-hash-table :test 'equal)))))
        (multiple-value-bind (hit found) (gethash sql cache)
          (if found
              hit
              (let ((stmts (parse-sql-text sql)))
                (when (>= (hash-table-count cache) *parse-cache-max-entries*)
                  (clrhash cache))
                (setf (gethash sql cache) stmts)
                stmts))))))

(defun execute-sql (db sql &optional params)
  "Execute SQL text (one or more statements); return the last statement's result."
  (let ((stmts (parse-sql-text-cached db sql)))
    (if (null stmts)
        (make-exec-result :command-p t :tag "")
        (let ((res nil))
          (dolist (s stmts res)
            (setq res (exec-statement-safe db s params)))))))

(defun execute-sql-multi (db sql &optional params)
  "Execute SQL text; return the list of per-statement results."
  (mapcar (lambda (s) (exec-statement-safe db s params))
          (parse-sql-text-cached db sql)))

(defun execute-sql-params (db sql params)
  "Execute SQL with $1..$n parameter values; return the last result."
  (execute-sql db sql (when params (coerce params 'vector))))

