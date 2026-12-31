(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; PRAGMA (SQLite compatibility)
;;;; ---------------------------------------------------------------------------

(defun pragma-boolean (text name)
  "Parse a boolean PRAGMA value: ON/OFF, TRUE/FALSE or 1/0."
  (let ((s (string-downcase (string-trim-ws text))))
    (cond ((member s '("on" "true" "yes" "1") :test #'string=) t)
          ((member s '("off" "false" "no" "0") :test #'string=) nil)
          (t (error 'sql-runtime-error :code "22023"
                    :message (format nil "invalid value for PRAGMA ~A: ~S"
                                     name text))))))

(defun pragma-split-name (raw)
  "Split a possibly schema-qualified PRAGMA name into (values SCHEMA NAME)."
  (let ((dot (position #\. raw :from-end t)))
    (if dot
        (values (subseq raw 0 dot) (subseq raw (1+ dot)))
        (values nil raw))))

(defun pragma-resolve-schema (db schema)
  "The ATTACHed schema record addressed by SCHEMA, NIL for main, or :TEMP.
Schema names match case-insensitively; an unknown one is refused loudly."
  (let ((ns (db-normal-schema-name schema)))
    (cond
      ((null ns) nil)
      ((string= ns "temp") :temp)
      (t (or (attached-schema db ns)
             (error 'sql-runtime-error :code "HY000"
                    :message (format nil "unknown database ~A" schema)))))))

(defun pragma-table-key (db schema arg)
  "Canonical catalog key of the table a schema-qualified PRAGMA argument names.
An argument that already carries a dot is never double-qualified."
  (when arg
    (let ((sc (pragma-resolve-schema db schema)))
      (cond
        ((eq sc :temp) nil)
        ((position #\. arg) (db-catalog-key db arg))
        ((null sc) (db-catalog-key db arg))
        (t (db-catalog-key
            db (concatenate 'string (attached-schema-name sc) "." arg)))))))

(defun integer-primary-key-p (c)
  "True when column C is an INTEGER PRIMARY KEY: SQLite's rowid alias, which
reports no index row in PRAGMA index_list.  The declared type must be exactly
INTEGER (case-insensitive): INT PRIMARY KEY is not a rowid alias."
  (and (colinfo-primary-key c)
       (let ((tp (colinfo-type c)))
         (and (stringp tp) (string-equal tp "INTEGER")))))

(defun pragma-default-text (c)
  "The declared DEFAULT's source text for column C, or NIL when it has none.
A declared default that cannot be rendered is a loud error, never NULL."
  (cond
    ((colinfo-default-text c) (colinfo-default-text c))
    ((null (colinfo-default c)) nil)
    (t (expr->text (colinfo-default c)))))

(defun exec-pragma-table-info (db schema arg)
  "PRAGMA [schema.]table_info(tbl): (cid name type notnull dflt_value pk)."
  (let ((rows nil)
        (key (pragma-table-key db schema arg))
        (tbl nil))
    (setq tbl (and key (find-table db key)))
    (when tbl
      (let* ((cv (asql-table-columns tbl))
             (n (length cv)))
        (dotimes (i n)
          (let* ((c (aref cv i))
                 (dflt (pragma-default-text c))
                 (nn (if (or (colinfo-not-null-declared c)
                             (and (colinfo-not-null c) (not (colinfo-primary-key c))))
                         1 0))
                 (pk (if (colinfo-primary-key c)
                         (if (> (colinfo-pk-ordinal c) 0) (colinfo-pk-ordinal c) 1)
                         0)))
            (push (list i
                        (colinfo-name c)
                        (if (colinfo-type-given c) (colinfo-type c) "")
                        nn
                        (if dflt (sql-to-text dflt) "NULL")
                        pk)
                  rows)))))
    (make-exec-result :columns '("cid" "name" "type" "notnull" "dflt_value" "pk")
                      :rows (nreverse rows)
                      :command-p nil
                      :tag "PRAGMA")))

(defun base-table-name (name)
  (let ((dot (and (stringp name) (position #\. name))))
    (if dot (subseq name (1+ dot)) name)))

(defun table-autoindexes (tbl)
  "The implicit indexes SQLite would list for TBL's UNIQUE and non-INTEGER
PRIMARY KEY constraints, as (NAME UNIQUE ORIGIN) lists in report order."
  (let* ((cols (asql-table-columns tbl))
         (base (base-table-name (asql-table-name tbl)))
         (pk (pk-column-indices tbl))
         (n 0)
         (out nil))
    (unless (or (null pk)
                (and (= (length pk) 1)
                     (integer-primary-key-p (aref cols (first pk)))))
      (incf n)
      (push (list (format nil "sqlite_autoindex_~A_~D" base n) 1 "pk") out))
    (dotimes (i (length cols))
      (when (colinfo-unique (aref cols i))
        (incf n)
        (push (list (format nil "sqlite_autoindex_~A_~D" base n) 1 "u") out)))
    (nreverse out)))

(defun exec-pragma-index-list (db schema arg)
  "PRAGMA [schema.]index_list(tbl): (seq name unique origin partial)."
  (let* ((key (pragma-table-key db schema arg))
         (tbl (and key (find-table db key)))
         (details nil)
         (rows nil)
         (seq 0))
    (when tbl
      ;; explicit indexes of the addressed schema, most recently created first
      (let ((ih (db-index-hash-for-table db key))
            (ixs nil))
        (maphash (lambda (k v)
                   (declare (ignore k))
                   (when (string= (asql-index-table v) key) (push v ixs)))
                 ih)
        (dolist (ix (stable-sort ixs #'> :key #'asql-index-seq))
          (push (list (asql-index-name ix)
                      (if (asql-index-unique ix) 1 0) "c"
                      (if (asql-index-predicate ix) 1 0))
                details)))
      ;; implicit UNIQUE / non-INTEGER PRIMARY KEY indexes
      (dolist (ai (table-autoindexes tbl))
        (push (list (first ai) (second ai) (third ai) 0) details)))
    (dolist (d (nreverse details))
      (push (list seq (first d) (second d) (third d) (fourth d)) rows)
      (incf seq))
    (make-exec-result :columns '("seq" "name" "unique" "origin" "partial")
                      :rows (nreverse rows)
                      :command-p nil
                      :tag "PRAGMA")))

(defun pragma-parse-int (text name)
  "Parse PRAGMA integer TEXT, refusing anything that is not a whole number."
  (let* ((s (and text (string-trim-ws text)))
         (n (if s (length s) 0))
         (i 0)
         (ok t))
    (when (and (>= n 1)
               (or (char= (char s 0) #\-) (char= (char s 0) #\+)))
      (setq i 1))
    (when (>= i n) (setq ok nil))
    (do ((k i (1+ k)))
        ((or (not ok) (>= k n)))
      (unless (digit-char-p (char s k)) (setq ok nil)))
    (unless ok
      (error 'sql-runtime-error :code "22023"
             :message (format nil "invalid value for PRAGMA ~A: ~S" name text)))
    (handler-case (parse-integer s)
      (error ()
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for PRAGMA ~A: ~S" name text))))))

(defun exec-pragma-user-version (db schema value)
  "PRAGMA [schema.]user_version [= n]: per-database integer, default 0."
  (let ((sc (pragma-resolve-schema db schema)))
    (when (eq sc :temp)
      (error 'sql-unsupported-error :message "PRAGMA temp.user_version is not supported"))
    (if value
        (let ((v (pragma-parse-int value "user_version")))
          (unless (and (>= v -2147483648) (<= v 2147483647))
            (error 'sql-runtime-error :code "22023"
                   :message (format nil "invalid value for PRAGMA user_version: ~S"
                                    value)))
          (if sc
              (setf (attached-schema-user-version sc) v)
              (setf (asql-db-user-version db) v))
          (make-exec-result :command-p t :tag "PRAGMA"))
        (let ((v (if sc (attached-schema-user-version sc) (asql-db-user-version db))))
          (make-exec-result :columns (list "user_version")
                            :rows (list (list (or v 0)))
                            :command-p nil
                            :tag "PRAGMA")))))

(defparameter *journal-modes*
  '("delete" "truncate" "persist" "memory" "wal" "off")
  "The journal modes SQLite recognizes.")

(defun db-journal-mode (db)
  "The journal mode of DB's main database: :memory: or WAL for this pager."
  (if (null (asql-db-pager db))
      "memory"
      (or (asql-db-journal-mode db) "wal")))

(defun exec-pragma-journal-mode (db schema value)
  "PRAGMA [schema.]journal_mode [= mode]: always answers with one row."
  (let* ((sc (pragma-resolve-schema db schema))
         (target (cond ((null sc) (db-journal-mode db))
                       ((eq sc :temp) "memory")
                       (t (attached-schema-journal-mode sc)))))
    (when value
      (let ((m (string-downcase (string-trim-ws (or value "")))))
        (unless (member m *journal-modes* :test #'string=)
          (error 'sql-runtime-error :code "22023"
                 :message (format nil "unknown journal mode: ~A" value)))
        (cond
          ((eq sc :temp) nil)
          ;; SQLite ignores journal_mode changes made inside a transaction
          ;; (the same rule PRAGMA foreign_keys follows): no state is mutated
          (sc (unless (asql-db-tx-active db)
                (setf (attached-schema-journal-mode sc) "memory")))
          ;; an in-memory database always reports "memory", even when WAL is
          ;; requested: SQLite succeeds here and still answers "memory"
          ((null (asql-db-pager db)) nil)
          ((string= m "wal")
           (unless (asql-db-tx-active db)
             (setf (asql-db-journal-mode db) "wal")))
          (t (error 'sql-unsupported-error
                    :message (format nil "journal_mode ~A is not supported by this pager (only WAL)"
                                     m))))
        (setq target (cond ((null sc) (db-journal-mode db))
                           ((eq sc :temp) "memory")
                           (t (attached-schema-journal-mode sc))))))
    (make-exec-result :columns (list "journal_mode")
                      :rows (list (list target))
                      :command-p nil
                      :tag "PRAGMA")))

(defun exec-pragma (db stmt)
  "PRAGMA name = value sets, PRAGMA name returns one row.  Only the pragmas this
engine can honour are accepted; anything else is refused loudly."
  (multiple-value-bind (schema name) (pragma-split-name (stmt-pragma-name stmt))
    (let ((value (stmt-pragma-value stmt)))
      (cond
        ((string= name "foreign_keys")
         (if value
             (let ((on (pragma-boolean value name)))
               ;; SQLite keeps this setting strictly per connection (never
               ;; shared with other sessions) and ignores changes made while a
               ;; transaction is open.
               (unless (asql-db-tx-active db)
                 (setf (asql-db-foreign-keys db) on))
               (make-exec-result :command-p t :tag "PRAGMA"))
             (make-exec-result :columns (list "foreign_keys")
                               :rows (list (list (if (asql-db-foreign-keys db) 1 0)))
                               :command-p nil
                               :tag "PRAGMA")))
        ((string= name "table_info") (exec-pragma-table-info db schema value))
        ((string= name "index_list") (exec-pragma-index-list db schema value))
        ((string= name "user_version") (exec-pragma-user-version db schema value))
        ((string= name "journal_mode") (exec-pragma-journal-mode db schema value))
        ((string= name "recursive_triggers")
         (if value
             (let ((on (pragma-boolean value name)))
               ;; per-connection setting, like foreign_keys; ignored inside a tx
               (unless (asql-db-tx-active db)
                 (setf (asql-db-recursive-triggers db) on))
               (make-exec-result :command-p t :tag "PRAGMA"))
             (make-exec-result :columns (list "recursive_triggers")
                               :rows (list (list (if (asql-db-recursive-triggers db) 1 0)))
                               :command-p nil
                               :tag "PRAGMA")))
        ((string= name "busy_timeout")
         (when value
           (let ((ms (handler-case (parse-integer (string-trim-ws value))
                       (error ()
                         (error 'sql-runtime-error :code "22023"
                                :message (format nil "invalid value for PRAGMA busy_timeout: ~S" value))))))
             (setf (asql-db-busy-timeout db) (max 0 ms))))
         (make-exec-result :columns (list "timeout")
                           :rows (list (list (or (asql-db-busy-timeout db) 0)))
                           :command-p nil
                           :tag "PRAGMA"))
        ((string= name "database_list")
         (let ((rows (list (list 0 "main" (if (eq (asql-db-path db) :memory) "" (or (asql-db-path db) "")))))
               (seq 1))
           (when (asql-db-attached db)
             (maphash (lambda (k v)
                        (declare (ignore v))
                        (push (list seq k "") rows)
                        (incf seq))
                      (asql-db-attached db)))
           (make-exec-result :columns '("seq" "name" "file")
                             :rows (nreverse rows) :command-p nil :tag "PRAGMA")))
        ((string= name "collation_list")
         (make-exec-result :columns '("seq" "name")
                           :rows '((0 "RTRIM") (1 "NOCASE") (2 "BINARY"))
                           :command-p nil :tag "PRAGMA"))
        ((string= name "module_list")
         (make-exec-result :columns '("name")
                           :rows '(("fts5") ("rtree") ("rtree_i32"))
                           :command-p nil :tag "PRAGMA"))
        ((string= name "compile_options")
         (make-exec-result :columns '("compile_options")
                           :rows '(("ENABLE_FTS5") ("ENABLE_JSON1") ("ENABLE_RTREE") ("THREADSAFE=1"))
                           :command-p nil :tag "PRAGMA"))
        ((string= name "page_size")
         (pragma-resolve-schema db schema)
         (when value
           (let ((sz (handler-case (parse-integer (string-trim-ws value))
                       (error () (error 'sql-runtime-error :code "22023"
                                        :message (format nil "invalid page_size: ~S" value))))))
             (unless (= sz 4096)
               (error 'sql-unsupported-error
                      :message "only page_size=4096 is supported by this pager"))))
         (if value
             (make-exec-result :command-p t :tag "PRAGMA")
             (make-exec-result :columns '("page_size")
                               :rows '((4096)) :command-p nil :tag "PRAGMA")))
        ((string= name "page_count")
         (pragma-resolve-schema db schema)
         (let ((p (asql-db-pager db)))
           (make-exec-result :columns '("page_count")
                             :rows (list (list (if p (asql.storage::pager-page-count p) 0)))
                             :command-p nil :tag "PRAGMA")))
        ((string= name "cache_size")
         (pragma-resolve-schema db schema)
         (if value
             (let ((cs (handler-case (parse-integer (string-trim-ws value))
                         (error () (error 'sql-runtime-error :code "22023"
                                          :message (format nil "invalid cache_size: ~S" value))))))
               (setf (asql-db-cache-size db) cs)
               (make-exec-result :command-p t :tag "PRAGMA"))
             (make-exec-result :columns '("cache_size")
                               :rows (list (list (or (asql-db-cache-size db) -2000)))
                               :command-p nil :tag "PRAGMA")))
        ((string= name "synchronous")
         (pragma-resolve-schema db schema)
         (if value
             (let ((sv (string-downcase (string-trim-ws value))))
               (unless (member sv '("2" "full") :test #'string=)
                 (error 'sql-unsupported-error
                        :message (format nil "synchronous=~A is not supported (only FULL/2)" value)))
               (make-exec-result :command-p t :tag "PRAGMA"))
             (make-exec-result :columns '("synchronous")
                               :rows '((2)) :command-p nil :tag "PRAGMA")))
        ((string= name "application_id")
         (let ((sc (pragma-resolve-schema db schema)))
           (when sc
             (error 'sql-unsupported-error
                    :message "PRAGMA application_id on non-main schemas is not supported")))
         (if value
             (let ((aid (handler-case (parse-integer (string-trim-ws value))
                          (error () (error 'sql-runtime-error :code "22023"
                                           :message (format nil "invalid application_id: ~S" value))))))
               (when (or (< aid -2147483648) (> aid 2147483647))
                 (error 'sql-runtime-error :code "22003"
                        :message "application_id out of signed 32-bit range"))
               (setf (asql-db-application-id db) aid)
               (make-exec-result :command-p t :tag "PRAGMA"))
             (make-exec-result :columns '("application_id")
                               :rows (list (list (or (asql-db-application-id db) 0)))
                               :command-p nil :tag "PRAGMA")))
        ((string= name "data_version")
         (pragma-resolve-schema db schema)
         (make-exec-result :columns '("data_version")
                           :rows (list (list (1+ (or (asql-db-lock-gen db) 0))))
                           :command-p nil :tag "PRAGMA"))
        ((string= name "schema_version")
         (pragma-resolve-schema db schema)
         (make-exec-result :columns '("schema_version")
                           :rows '((0)) :command-p nil :tag "PRAGMA"))
        ((or (string= name "integrity_check") (string= name "quick_check"))
         (let* ((sc (pragma-resolve-schema db schema))
                (th (cond ((eq sc :temp) (db-temp-tables db))
                          (sc (attached-schema-tables sc))
                          (t (asql-db-tables db))))
                (errs nil))
           (when th
             (handler-case
                 (maphash (lambda (tn tbl)
                            (declare (ignore tn))
                            (validate-unique-indexes tbl (asql-table-rows tbl) db nil))
                          th)
               (error (e) (push (format nil "~A" e) errs))))
           (make-exec-result :columns (list name)
                             :rows (if errs
                                       (mapcar #'list (nreverse errs))
                                       '(("ok")))
                             :command-p nil :tag "PRAGMA")))
        ((string= name "table_xinfo")
         (let* ((sc (pragma-resolve-schema db schema))
                (tbl (cond ((eq sc :temp) (and value (gethash value (db-temp-tables db))))
                           (value (let ((k (pragma-table-key db schema value)))
                                    (and k (find-table db k))))
                           (t nil)))
                (rows nil))
           (when tbl
             (let ((cv (asql-table-columns tbl)))
               (dotimes (i (length cv))
                 (let* ((c (aref cv i))
                        (dflt (pragma-default-text c))
                        (nn (if (or (colinfo-not-null-declared c)
                                    (and (colinfo-not-null c) (not (colinfo-primary-key c))))
                                1 0))
                        (pk (if (colinfo-primary-key c)
                                (if (> (colinfo-pk-ordinal c) 0) (colinfo-pk-ordinal c) 1)
                                0))
                        (hid (cond ((and (colinfo-generated-expr c) (colinfo-generated-stored-p c)) 3)
                                   ((colinfo-generated-expr c) 2)
                                   (t 0))))
                   (push (list i (colinfo-name c) (if (colinfo-type-given c) (colinfo-type c) "")
                               nn (if dflt (sql-to-text dflt) "NULL") pk hid)
                         rows)))))
           (make-exec-result :columns '("cid" "name" "type" "notnull" "dflt_value" "pk" "hidden")
                             :rows (nreverse rows) :command-p nil :tag "PRAGMA")))
        ((string= name "index_info")
         (let* ((sc (pragma-resolve-schema db schema))
                (ih (cond ((eq sc :temp) (db-temp-indexes db))
                          (sc (attached-schema-indexes sc))
                          (t (asql-db-indexes db))))
                (ix (and value ih (gethash value ih)))
                (rows nil))
           (when ix
             (let* ((tbl (find-table-for-query db (asql-index-table ix)))
                    (cnames (and tbl (table-col-names tbl)))
                    (seq 0))
               (dolist (cn (asql-index-columns ix))
                 (let ((cid (or (and cnames (position cn cnames :test #'string=)) -1)))
                   (push (list seq cid cn) rows)
                   (incf seq)))))
           (make-exec-result :columns '("seqno" "cid" "name")
                             :rows (nreverse rows) :command-p nil :tag "PRAGMA")))
        ((string= name "foreign_key_list")
         (let* ((sc (pragma-resolve-schema db schema))
                (tbl (cond ((eq sc :temp) (and value (gethash value (db-temp-tables db))))
                           (value (let ((k (pragma-table-key db schema value)))
                                    (and k (find-table db k))))
                           (t nil)))
                (rows nil)
                (id 0))
           (when tbl
             (let ((cv (asql-table-columns tbl)))
               (dotimes (i (length cv))
                 (let ((c (aref cv i)))
                   (dolist (fk (colinfo-fks c))
                     (let ((od (case (asql.sql::fk-def-on-delete fk)
                                 (:cascade "CASCADE")
                                 (:set-null "SET NULL")
                                 (:restrict "RESTRICT")
                                 (:set-default "SET DEFAULT")
                                 (t "NO ACTION"))))
                       (push (list id 0 (asql.sql::fk-def-parent fk) (colinfo-name c)
                                   (or (first (asql.sql::fk-def-cols fk)) :null)
                                   "NO ACTION" od "NONE")
                             rows)
                       (incf id)))))))
           (make-exec-result :columns '("id" "seq" "table" "from" "to" "on_update" "on_delete" "match")
                             :rows (nreverse rows) :command-p nil :tag "PRAGMA")))
        (t (error 'sql-unsupported-error
                  :message (format nil "PRAGMA ~A is not supported" name)))))))

;;;; ---------------------------------------------------------------------------
;;;; SQLite administrative statements: VACUUM / REINDEX / ATTACH / DETACH
;;;; ---------------------------------------------------------------------------

(defun exec-vacuum (db stmt)
  "VACUUM [main]: a clean no-op on :memory:, a full image rebuild on a file db."
  (when (asql.sql::stmt-vacuum-into stmt)
    (error 'sql-unsupported-error :message "VACUUM INTO is not supported"))
  (when (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25001"
           :message "cannot VACUUM from within a transaction"))
  (let ((schema (asql.sql::stmt-vacuum-schema stmt)))
    (when (and schema (not (string-equal schema "main")))
      (error 'sql-unsupported-error
             :message (format nil "VACUUM of schema ~A is not supported" schema))))
  ;; a :memory: database has nothing to compact; a file database republishes
  ;; its whole image (heaps, B+trees and catalog) from memory at the next persist
  (when (asql-db-pager db)
    (db-mark-schema-dirty db))
  (make-exec-result :command-p t :tag "VACUUM"))


(defun reindex-schema (db ih table-key)
  "Rebuild every index in index hash IH (only those over TABLE-KEY when non-NIL)."
  (let ((keys nil))
    (maphash (lambda (k v)
               (when (or (null table-key)
                         (string= (asql-index-table v) table-key))
                 (push k keys)))
             ih)
    (dolist (k keys)
      (reindex-index-in db ih k (gethash k ih)))))

(defun reindex-resolve-schema (db schema)
  "Index hash for REINDEX's optional SCHEMA (NIL/main/temp/ATTACHed)."
  (let ((ns (db-normal-schema-name schema)))
    (cond
      ((null ns) (asql-db-indexes db))
      ((string= ns "temp") nil)
      (t (let ((sc (attached-schema db ns)))
           (if sc (attached-schema-indexes sc)
               (error 'sql-runtime-error :code "HY000"
                      :message (format nil "unknown database ~A" schema))))))))

(defun exec-reindex (db stmt)
  "REINDEX [[schema.]name]: rebuild secondary indexes from the heap rows.
Bare REINDEX touches the main schema only; an attached schema is addressed as
`REINDEX aux' or `REINDEX aux.name' and resolved strictly inside it."
  (let* ((schema (asql.sql::stmt-reindex-schema stmt))
         (name (asql.sql::stmt-reindex-name stmt)))
    (cond
      ((and (null schema) (null name))
       (reindex-schema db (asql-db-indexes db) nil))
      ((and (null schema) name (attached-schema db name))
       (reindex-schema db (attached-schema-indexes (attached-schema db name)) nil))
      (t
       (let* ((ns (db-normal-schema-name schema))
              (ih (reindex-resolve-schema db ns)))
         (cond
           ((null ih) nil)                    ; temp schema: no indexes
           ((null name)
            (reindex-schema db ih nil))
           (t
            (let* ((qual (if ns (concatenate 'string ns "." name) name))
                   (ix (gethash name ih))
                   (tbl-key (if (find-table db qual)
                                (db-catalog-key db qual)
                                nil)))
              (cond
                (ix (reindex-index-in db ih name ix))
                (tbl-key (reindex-schema db ih tbl-key))
                (t (error 'sql-runtime-error :code "42704"
                          :message "unable to identify the object to be reindexed"))))))))))
  (make-exec-result :command-p t :tag "REINDEX"))

(defun exec-attach (db stmt params)
  "ATTACH [DATABASE] ':memory:' AS name: register one attached schema.
Schema names are case-insensitive; `main' and `temp' are always in use."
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
         (setf (gethash name h) (make-attached-schema :name name))
         (make-exec-result :command-p t :tag "ATTACH"))))))

(defun exec-detach (db stmt)
  "DETACH [DATABASE] name: drop an attached schema and everything in it."
  (let* ((raw-name (asql.sql::stmt-detach-name stmt))
         (name (string-downcase raw-name)))
    (when (asql-db-tx-active db)
      (error 'sql-runtime-error :code "25001"
             :message "cannot DETACH database within transaction"))
    (unless (attached-schema db name)
      (error 'sql-runtime-error :code "HY000"
             :message (format nil "no such database: ~A" raw-name)))
    (remhash name (asql-db-attached db))
    (make-exec-result :command-p t :tag "DETACH")))

