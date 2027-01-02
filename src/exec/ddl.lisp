(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; DDL
;;;; ---------------------------------------------------------------------------

(defparameter *pg-extra-array-elem-types*
  '("NAME" "OID" "INT2VECTOR" "OIDVECTOR" "REGCLASS" "REGPROC" "REGPROCEDURE"
    "REGOPER" "REGOPERATOR" "REGTYPE" "REGROLE" "REGNAMESPACE" "INTERVAL"
    "CID" "TID" "XID" "XID8" "BIT" "VARBIT" "INET" "CIDR" "MACADDR" "MACADDR8"
    "POINT" "LINE" "LSEG" "BOX" "PATH" "POLYGON" "CIRCLE" "MONEY"
    "TSVECTOR" "TSQUERY" "XML"
    "INT4RANGE" "INT8RANGE" "NUMRANGE" "TSRANGE" "TSTZRANGE" "DATERANGE")
  "Additional builtin PostgreSQL element types allowed in `elem[]' column DDL.")

(defparameter *pg-underscore-array-type-aliases*
  '(("_INT2" . "smallint[]")
    ("_INT4" . "integer[]")
    ("_INT8" . "bigint[]")
    ("_FLOAT4" . "real[]")
    ("_FLOAT8" . "double precision[]")
    ("_TEXT" . "text[]")
    ("_BOOL" . "boolean[]")
    ("_NUMERIC" . "numeric[]")
    ("_VARCHAR" . "varchar[]")
    ("_CHAR" . "char[]")
    ("_BYTEA" . "bytea[]")
    ("_DATE" . "date[]")
    ("_TIMESTAMP" . "timestamp[]")
    ("_TIMESTAMPTZ" . "timestamptz[]")
    ("_UUID" . "uuid[]")
    ("_JSON" . "json[]")
    ("_JSONB" . "jsonb[]"))
  "PostgreSQL internal underscore array type aliases mapped to canonical array types.")

(defun %pg-normalize-underscore-array-type (raw)
  "If RAW (optionally qualified with `pg_catalog.') names a known PostgreSQL
internal underscore array alias (e.g. `_int4', `_text'), return its canonical
array type string (e.g. `integer[]', `text[]'); otherwise return NIL."
  (when (stringp raw)
    (let* ((trimmed (pg-trim-ws raw))
           (dot (position #\. trimmed))
           (schema (and dot (string-downcase (pg-trim-ws (subseq trimmed 0 dot)))))
           (unqual (if dot (pg-trim-ws (subseq trimmed (1+ dot))) trimmed)))
      (when (or (null dot) (string= schema "pg_catalog"))
        (cdr (assoc (string-upcase unqual) *pg-underscore-array-type-aliases*
                    :test #'string=))))))

(defun %pg-strip-all-array-suffixes (raw)
  "Strip trailing `[]' pairs (allowing inner whitespace) from RAW.
Returns (VALUES base-type array-p)."
  (let ((s (pg-trim-ws raw))
        (arr-p nil))
    (loop
      (let ((n (length s)))
        (unless (and (>= n 2) (char= (char s (1- n)) #\]))
          (return))
        (let ((lb (position #\[ s :from-end t)))
          (unless (and lb
                       (loop for i from (1+ lb) below (1- n)
                             always (sql-ws-p (char s i))))
            (return))
          (setq arr-p t
                s (pg-trim-ws (subseq s 0 lb))))))
    (values s arr-p)))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL Composite Type Catalog (Wave 30 S115)
;;;; ---------------------------------------------------------------------------

(defstruct asql-type
  name
  (schema "public")
  (temp nil)
  (fields nil)          ; list of (field-name . declared-type-str)
  (deps nil)            ; resolved composite deps: list of (target-local-lc . target-temp-p)
  (kind :composite))

(defun %make-weak-db-table ()
  ;; Non-SBCL fallback uses a plain :test 'eq hash table without weak keys;
  ;; entries persist until explicitly dropped/cleared via tx cleanup.
  #+sbcl (make-hash-table :test 'eq :weakness :key)
  #-sbcl (make-hash-table :test 'eq))

(defvar *db-type-catalog-lock*
  #+sbcl (sb-thread:make-mutex :name "asql-type-catalog-lock")
  #-sbcl nil
  "Serializes lazy initialization and snapshot/restore on global type weak tables.")

(defmacro with-type-catalog-lock (&body body)
  #+sbcl `(sb-thread:with-mutex (*db-type-catalog-lock*) ,@body)
  #-sbcl `(progn ,@body))

(defvar *db-composite-types* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> ASQL-TYPE) for main/public.")

(defvar *db-temp-composite-types* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> ASQL-TYPE) for pg_temp/temp.")

(defvar *db-type-tx-state* (%make-weak-db-table)
  "Weak map ASQL-DB -> (tx-snapshot . savepoint-alist) for atomic ROLLBACK/SAVEPOINT.")

(defun db-main-types (db &optional (create-p t))
  "Return the main/public composite type hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-composite-types*)
        (when create-p
          (setf (gethash db *db-composite-types*)
                (make-hash-table :test 'equal))))))

(defun db-temp-types (db &optional (create-p t))
  "Return the pg_temp/temp composite type hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-temp-composite-types*)
        (when create-p
          (setf (gethash db *db-temp-composite-types*)
                (make-hash-table :test 'equal))))))

(defun %copy-type-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal :size (hash-table-count ht))))
      (maphash (lambda (k v) (setf (gethash k copy) v)) ht)
      copy)))

(defun %type-catalog-snapshot (db)
  "Return a lightweight snapshot of DB's composite type catalogs, or NIL if empty."
  (with-type-catalog-lock
    (let ((m (%copy-type-ht (gethash db *db-composite-types*)))
          (tp (%copy-type-ht (gethash db *db-temp-composite-types*))))
      (when (or m tp)
        (cons m tp)))))

(defun %type-catalog-restore-locked (db snap)
  "Restore DB's composite type catalogs from SNAP (caller holds *DB-TYPE-CATALOG-LOCK*)."
  (let ((m (and snap (car snap)))
        (tp (and snap (cdr snap))))
    (if m
        (setf (gethash db *db-composite-types*) (%copy-type-ht m))
        (remhash db *db-composite-types*))
    (if tp
        (setf (gethash db *db-temp-composite-types*) (%copy-type-ht tp))
        (remhash db *db-temp-composite-types*))))

(defun %type-catalog-restore (db snap)
  "Restore DB's composite type catalogs from SNAP (NIL clears both catalogs)."
  (with-type-catalog-lock
    (%type-catalog-restore-locked db snap)))

(defun db-ensure-type-tx-state (db)
  "Return DB's (tx-snapshot . savepoint-alist), initializing under lock if absent."
  (with-type-catalog-lock
    (or (gethash db *db-type-tx-state*)
        (setf (gethash db *db-type-tx-state*)
              (let ((m (%copy-type-ht (gethash db *db-composite-types*)))
                    (tp (%copy-type-ht (gethash db *db-temp-composite-types*))))
                (cons (when (or m tp) (cons m tp)) nil))))))

(defun %pg-parse-type-name (name)
  "Parse optional schema qualifier on TYPE NAME.
Returns (VALUES schema-kind local-lc raw-schema)."
  (let* ((s (pg-trim-ws name))
         (dot (position #\. s)))
    (if (null dot)
        (values :unqualified (string-downcase s) nil)
        (let ((schema (string-downcase (pg-trim-ws (subseq s 0 dot))))
              (unqual (string-downcase (pg-trim-ws (subseq s (1+ dot))))))
          (cond
            ((or (string= schema "pg_temp") (string= schema "temp"))
             (values :temp unqual schema))
            ((or (string= schema "public") (string= schema "main"))
             (values :main unqual schema))
            ((string= schema "pg_catalog")
             (values :pg-catalog unqual schema))
            (t
             (values :unknown unqual schema)))))))

(defun find-composite-type (db name)
  "Look up composite type NAME in DB respecting PostgreSQL search order
(pg_temp shadows public for unqualified names)."
  (multiple-value-bind (skind local-lc) (%pg-parse-type-name name)
    (let ((mht (db-main-types db nil))
          (tht (db-temp-types db nil)))
      (case skind
        (:unqualified
         (or (and tht (gethash local-lc tht))
             (and mht (gethash local-lc mht))))
        (:temp (and tht (gethash local-lc tht)))
        (:main (and mht (gethash local-lc mht)))
        (otherwise nil)))))

(defun resolve-composite-type-fields (db type-name)
  "Resolve TYPE-NAME to `(:composite ((col . type) ...))' for JSON/record helpers,
or NIL when TYPE-NAME is not a registered composite type."
  (let ((ty (find-composite-type db type-name)))
    (when ty
      (list :composite (asql-type-fields ty)))))

(defun %pg-type-ref-matches-p (raw target-lc target-temp-p owner-temp-p)
  "True when declared type RAW (possibly with trailing `[]') refers to
the composite type (TARGET-LC . TARGET-TEMP-P) from an owner in OWNER-TEMP-P."
  (when (stringp raw)
    (multiple-value-bind (elem arr-p) (%pg-strip-all-array-suffixes raw)
      (declare (ignore arr-p))
      (multiple-value-bind (skind local-lc) (%pg-parse-type-name elem)
        (when (string= local-lc target-lc)
          (case skind
            (:temp target-temp-p)
            (:main (not target-temp-p))
            (:unqualified (eq owner-temp-p target-temp-p))
            (otherwise nil)))))))

(defun %pg-resolve-composite-dep-spec (db elem)
  "Resolve ELEM using PG search path to `(target-local-lc . target-temp-p)' if
it names an existing registered composite type, or NIL otherwise."
  (multiple-value-bind (skind local-lc) (%pg-parse-type-name elem)
    (let ((mht (db-main-types db nil))
          (tht (db-temp-types db nil)))
      (case skind
        (:unqualified
         (cond ((and tht (gethash local-lc tht)) (cons local-lc t))
               ((and mht (gethash local-lc mht)) (cons local-lc nil))
               (t nil)))
        (:temp (when (and tht (gethash local-lc tht)) (cons local-lc t)))
        (:main (when (and mht (gethash local-lc mht)) (cons local-lc nil)))
        (otherwise nil)))))

(defun %pg-type-has-cycle-p (db target-lc target-temp-p initial-deps)
  "True when starting from INITIAL-DEPS (list of `(local-lc . temp-p)') can
reach `(TARGET-LC . TARGET-TEMP-P)' transitively through registered types."
  (let ((visited (make-hash-table :test 'equal))
        (queue (copy-list initial-deps))
        (mht (db-main-types db nil))
        (tht (db-temp-types db nil)))
    (loop while queue do
      (let* ((spec (pop queue))
             (lc (car spec))
             (tp (cdr spec)))
        (when (and (string= lc target-lc) (eq tp target-temp-p))
          (return-from %pg-type-has-cycle-p t))
        (unless (gethash spec visited)
          (setf (gethash spec visited) t)
          (let* ((ht (if tp tht mht))
                 (ty (and ht (gethash lc ht))))
            (when ty
              (dolist (next (asql-type-deps ty))
                (unless (gethash next visited)
                  (push next queue))))))))
    nil))

(defun %pg-collect-type-dependents (db target-specs)
  "Given TARGET-SPECS (list of `(local-lc . temp-p)'), compute transitive
dependent composite types and dependent table columns.
Returns (VALUES dep-type-specs dep-table-refs), where each element of
DEP-TABLE-REFS is `(table-key temp-p table-obj drop-col-names)'."
  (let ((dropped (make-hash-table :test 'equal))
        (dep-types nil)
        (queue (copy-list target-specs))
        (mht (db-main-types db nil))
        (tht (db-temp-types db nil)))
    (dolist (spec target-specs)
      (setf (gethash spec dropped) t))
    (flet ((scan-type-ht (ht owner-temp-p cur)
             (when ht
               (maphash
                (lambda (k ty)
                  (let ((spec (cons k owner-temp-p)))
                    (unless (gethash spec dropped)
                      (when (member cur (asql-type-deps ty) :test #'equal)
                        (setf (gethash spec dropped) t)
                        (push spec dep-types)
                        (push spec queue)))))
                ht))))
      (loop while queue do
        (let ((cur (pop queue)))
          (scan-type-ht mht nil cur)
          (scan-type-ht tht t cur))))
    (let ((dep-tables nil))
      (flet ((scan-tbl-ht (ht owner-temp-p)
               (when ht
                 (maphash
                  (lambda (tkey tbl)
                    (let ((drop-cols nil)
                          (cols (asql-table-columns tbl)))
                      (dotimes (i (length cols))
                        (let* ((ci (aref cols i))
                               (ct (colinfo-type ci)))
                          (when (and (colinfo-type-given ci)
                                     (stringp ct)
                                     (some (lambda (spec)
                                             (%pg-type-ref-matches-p
                                              ct (car spec) (cdr spec) owner-temp-p))
                                           (loop for s being the hash-keys of dropped
                                                 collect s)))
                            (push (colinfo-name ci) drop-cols))))
                      (when drop-cols
                        (push (list tkey owner-temp-p tbl (nreverse drop-cols))
                              dep-tables))))
                  ht))))
        (scan-tbl-ht (asql-db-tables db) nil)
        (scan-tbl-ht (asql-db-temp-tables db) t))
      (values (nreverse dep-types) (nreverse dep-tables)))))

(defun %pg-strip-table-cols (tbl drop-col-names)
  "Remove columns named in DROP-COL-NAMES from TBL in place (rebuilding rows)."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (keep-idxs nil)
         (keep-cols nil))
    (dotimes (i n)
      (let ((ci (aref cols i)))
        (unless (member (colinfo-name ci) drop-col-names :test #'string=)
          (push i keep-idxs)
          (push ci keep-cols))))
    (setq keep-idxs (nreverse keep-idxs)
          keep-cols (nreverse keep-cols))
    (let ((new-cols (coerce keep-cols 'vector))
          (m (length keep-idxs)))
      (setf (asql-table-columns tbl) new-cols
            (asql-table-col-names-cache tbl) nil
            (asql-table-col-hash tbl) nil
            (asql-table-unique-cache tbl) nil
            (asql-table-rows tbl)
            (mapcar (lambda (row)
                      (let ((nr (make-array m)))
                        (loop for j from 0 below m
                              for idx in keep-idxs
                              do (setf (aref nr j) (aref row idx)))
                        nr))
                    (asql-table-rows tbl))))))

(defun exec-create-type-composite (db name fields &key temp if-not-exists)
  "Create a PostgreSQL composite type `CREATE [TEMP] TYPE [IF NOT EXISTS] name AS (col type, ...)'.
FIELDS is a list of `(col-name . declared-type-str)' cons pairs."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE TYPE is only supported in PostgreSQL dialect"))
  (multiple-value-bind (skind local-lc raw-schema) (%pg-parse-type-name name)
    (when (eq skind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied to create \"pg_catalog.~A\"" local-lc)))
    (when (eq skind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-schema)))
    (when (and temp (eq skind :main))
      (error 'sql-runtime-error :code "42601"
             :message "cannot create temporary type in non-temporary schema"))
    (let* ((temp-p (or (eq skind :temp) (not (null temp))))
           (schema-name (if temp-p "pg_temp" "public"))
           (target-ht (if temp-p (db-temp-types db) (db-main-types db)))
           (tbl-ht (if temp-p (asql-db-temp-tables db) (asql-db-tables db)))
           (view-ht (if temp-p (asql-db-temp-views db) (asql-db-views db)))
           (existing (or (gethash local-lc target-ht)
                         (and tbl-ht (gethash local-lc tbl-ht))
                         (and view-ht (gethash local-lc view-ht)))))
      (when existing
        (if if-not-exists
            (return-from exec-create-type-composite
              (make-exec-result :command-p t :tag "CREATE TYPE"))
            (error 'sql-runtime-error :code "42710"
                   :message (format nil "type \"~A\" already exists" local-lc))))
      ;; Validate all fields before mutating catalog (atomic on error).
      (let ((seen (make-hash-table :test 'equal))
            (clean-fields nil)
            (resolved-deps nil)
            (dep-seen (make-hash-table :test 'equal)))
        (dolist (fld fields)
          (let* ((cn (string-downcase (pg-trim-ws (car fld))))
                 (ct (pg-trim-ws (cdr fld))))
            (when (nth-value 1 (gethash cn seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "column name \"~A\" specified more than once" cn)))
            (setf (gethash cn seen) t)
            (multiple-value-bind (elem arr-p) (%pg-strip-all-array-suffixes ct)
              (let ((alias-ct (and (not arr-p)
                                   (%pg-normalize-underscore-array-type elem))))
                (when alias-ct
                  (setq ct alias-ct)
                  (multiple-value-setq (elem arr-p)
                    (%pg-strip-all-array-suffixes ct))))
              (let ((dep-spec (%pg-resolve-composite-dep-spec db elem)))
                (when (and (not arr-p)
                           (if dep-spec
                               (and (string= (car dep-spec) local-lc)
                                    (eq (cdr dep-spec) temp-p))
                               (%pg-type-ref-matches-p elem local-lc temp-p temp-p)))
                  (error 'sql-runtime-error :code "42P16"
                         :message (format nil "composite type ~A cannot be made a member of itself"
                                          local-lc)))
                (unless (%pg-valid-array-elem-type-p db elem)
                  (error 'sql-runtime-error :code "42704"
                         :message (format nil "type \"~A\" does not exist"
                                          (string-downcase ct))))
                (when dep-spec
                  (unless (gethash dep-spec dep-seen)
                    (setf (gethash dep-spec dep-seen) t)
                    (push dep-spec resolved-deps)))))
            (push (cons cn ct) clean-fields)))
        (setq resolved-deps (nreverse resolved-deps))
        (when (%pg-type-has-cycle-p db local-lc temp-p resolved-deps)
          (error 'sql-runtime-error :code "42P16"
                 :message (format nil "composite type ~A cannot be made a member of itself"
                                  local-lc)))
        (setf (gethash local-lc target-ht)
              (make-asql-type :name local-lc
                              :schema schema-name
                              :temp temp-p
                              :fields (nreverse clean-fields)
                              :deps resolved-deps
                              :kind :composite))
        (unless temp-p
          (db-mark-schema-dirty db))
        (make-exec-result :command-p t :tag "CREATE TYPE")))))

(defun exec-drop-types-multi (db names &key if-exists cascade)
  "Drop one or more PostgreSQL composite types atomically:
`DROP TYPE [IF EXISTS] name1, name2, ... [CASCADE | RESTRICT]'."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP TYPE is only supported in PostgreSQL dialect"))
  (let ((targets nil)
        (seen (make-hash-table :test 'equal)))
    ;; Phase 1: validate every target name before mutating anything.
    (dolist (name names)
      (multiple-value-bind (skind local-lc raw-schema) (%pg-parse-type-name name)
        (cond
          ((eq skind :unknown)
           (if if-exists
               nil
               (error 'sql-runtime-error :code "3F000"
                      :message (format nil "schema \"~A\" does not exist" raw-schema))))
          ((eq skind :pg-catalog)
           (if if-exists
               nil
               (error 'sql-runtime-error :code "42704"
                      :message (format nil "type \"pg_catalog.~A\" does not exist" local-lc))))
          (t
           (let* ((mht (db-main-types db nil))
                  (tht (db-temp-types db nil))
                  (found-temp-p
                    (case skind
                      (:unqualified
                       (cond ((and tht (gethash local-lc tht)) :temp)
                             ((and mht (gethash local-lc mht)) :main)
                             (t nil)))
                      (:temp (when (and tht (gethash local-lc tht)) :temp))
                      (:main (when (and mht (gethash local-lc mht)) :main)))))
             (if (null found-temp-p)
                 (unless if-exists
                   (error 'sql-runtime-error :code "42704"
                          :message (format nil "type \"~A\" does not exist" local-lc)))
                 (let ((spec (cons local-lc (eq found-temp-p :temp))))
                   (unless (gethash spec seen)
                     (setf (gethash spec seen) t)
                     (push spec targets)))))))))
    (setq targets (nreverse targets))
    (when targets
      ;; Phase 2: check dependents across types and table columns.
      (multiple-value-bind (dep-types dep-table-refs)
          (%pg-collect-type-dependents db targets)
        (when (and (not cascade) (or dep-types dep-table-refs))
          (error 'sql-runtime-error :code "2BP01"
                 :message (format nil "cannot drop type ~A because other objects depend on it"
                                  (caar targets))))
        ;; Phase 3: apply drops atomically (restore catalogs & tables on error).
        (let ((mht (db-main-types db nil))
              (tht (db-temp-types db nil))
              (type-snap (%type-catalog-snapshot db))
              (tbl-snaps (mapcar (lambda (tref)
                                   (let ((tbl (third tref)))
                                     (list tbl
                                           (asql-table-columns tbl)
                                           (asql-table-col-names-cache tbl)
                                           (asql-table-col-hash tbl)
                                           (asql-table-unique-cache tbl)
                                           (copy-list (asql-table-rows tbl)))))
                                 dep-table-refs))
              (committed nil)
              (main-dirty nil))
          (unwind-protect
               (progn
                 (dolist (spec (append targets dep-types))
                   (if (cdr spec)
                       (when tht (remhash (car spec) tht))
                       (when mht
                         (remhash (car spec) mht)
                         (setq main-dirty t))))
                 (dolist (tref dep-table-refs)
                   (destructuring-bind (tkey owner-temp-p tbl drop-cols) tref
                     (declare (ignore tkey))
                     (%pg-strip-table-cols tbl drop-cols)
                     (unless owner-temp-p
                       (setq main-dirty t))))
                 (when main-dirty
                   (db-mark-schema-dirty db))
                 (setq committed t))
            (unless committed
              (%type-catalog-restore db type-snap)
              (dolist (ts tbl-snaps)
                (destructuring-bind (tbl cols cache chash ucache rows) ts
                  (setf (asql-table-columns tbl) cols
                        (asql-table-col-names-cache tbl) cache
                        (asql-table-col-hash tbl) chash
                        (asql-table-unique-cache tbl) ucache
                        (asql-table-rows tbl) rows))))))))
    (make-exec-result :command-p t :tag "DROP TYPE")))

(defun exec-drop-type (db name &key if-exists cascade)
  "Drop a single PostgreSQL composite type: `DROP TYPE [IF EXISTS] name [CASCADE | RESTRICT]'."
  (exec-drop-types-multi db (list name) :if-exists if-exists :cascade cascade))

(defun %pg-valid-array-elem-type-p (db elem)
  "True when ELEM names a known builtin type, composite type, or existing relation (including TEMP)."
  (let* ((dot (position #\. elem))
         (schema (and dot (string-downcase (pg-trim-ws (subseq elem 0 dot)))))
         (unqual (if dot (pg-trim-ws (subseq elem (1+ dot))) elem))
         (unqual-lc (string-downcase unqual)))
    (cond
      ((null dot)
       (or (pg-allowed-type-p elem)
           (member (%pg-base-type-name elem) *pg-extra-array-elem-types* :test #'string=)
           (not (null (find-composite-type db elem)))
           (not (null (gethash unqual-lc (db-temp-tables db))))
           (not (null (find-table db unqual-lc)))))
      ((string= schema "pg_catalog")
       (or (pg-allowed-type-p unqual)
           (member (%pg-base-type-name unqual) *pg-extra-array-elem-types* :test #'string=)))
      ((or (string= schema "pg_temp") (string= schema "temp"))
       (or (not (null (find-composite-type db elem)))
           (not (null (gethash unqual-lc (db-temp-tables db))))))
      ((or (string= schema "public") (string= schema "main"))
       (or (not (null (find-composite-type db elem)))
           (not (null (find-table db unqual-lc)))))
      (t
       (not (null (find-table db (concatenate 'string schema "." unqual-lc))))))))

(defun %pg-validate-column-array-type (db raw)
  "In PostgreSQL dialect mode, reject column declarations like `int8_tbl[]' when
the element type is neither a known builtin type nor an existing relation."
  (when (and (postgres-dialect-p) (stringp raw))
    (multiple-value-bind (elem arr-p) (%pg-strip-all-array-suffixes raw)
      (when arr-p
        (unless (%pg-valid-array-elem-type-p db elem)
          (error 'sql-runtime-error :code "42704"
                 :message (format nil "type \"~A\" does not exist"
                                  (string-downcase (pg-trim-ws raw)))))))))

(defun exec-create-table (db stmt)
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
    (let ((defs (stmt-create-table-columns stmt))
          (infos nil)
          (seen (make-hash-table :test 'equal)))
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
                              :generated-expr (asql.sql::col-def-generated-expr cd)
                              :generated-text (asql.sql::col-def-generated-text cd)
                              :generated-stored-p (asql.sql::col-def-generated-stored-p cd)
                              :checks (col-def-checks cd)
                              :fks (col-def-references cd))
                infos)))
      (setq infos (nreverse infos))
      (validate-generated-columns name infos)
      (setf (gethash key (if temp (db-temp-tables db) (db-tables-for db name)))
            (make-asql-table :name key
                             :columns (coerce infos 'vector)
                             :rows nil
                             :uniques (stmt-create-table-uniques stmt)
                             :checks (stmt-create-table-checks stmt)
                             :foreign-keys (asql.sql::stmt-create-table-foreign-keys stmt)
                             :strict strict
                             :without-rowid without-rowid))
      (unless temp (db-mark-schema-dirty db))
      (make-exec-result :command-p t :tag "CREATE TABLE"))))

(defun ctas-column-type (rows colidx)
  "Inferred column type for column COLIDX of a CREATE TABLE ... AS SELECT.
SQLite leaves the declared type empty; we record the type of the first
non-NULL value so the catalog stays informative, defaulting to BLOB."
  (dolist (r rows "BLOB")
    (let ((v (aref r colidx)))
      (unless (sql-null-p v)
        (return-from ctas-column-type
          (cond ((integerp v) "INTEGER")
                ((floatp v) "REAL")
                ((stringp v) "TEXT")
                ((sql-blob-p v) "BLOB")
                (t "BLOB")))))))


(defun %sql-skip-ws-and-comments (seg)
  "Index in SEG after leading whitespace and SQL comments (-- ... / /* ... */)."
  (let ((len (length seg))
        (i 0))
    (loop while (< i len) do
      (let ((ch (char seg i)))
        (cond
          ((or (char= ch #\Space) (char= ch #\Tab)
               (char= ch #\Newline) (char= ch #\Return))
           (incf i))
          ((and (char= ch #\-) (< (1+ i) len) (char= (char seg (1+ i)) #\-))
           (incf i 2)
           (loop while (and (< i len) (char/= (char seg i) #\Newline)) do (incf i)))
          ((and (char= ch #\/) (< (1+ i) len) (char= (char seg (1+ i)) #\*))
           (incf i 2)
           (loop while (and (< (1+ i) len)
                            (not (and (char= (char seg i) #\*)
                                      (char= (char seg (1+ i)) #\/))))
                 do (incf i))
           (when (< (1+ i) len) (incf i 2)))
          (t (return i)))))
    i))

(defun %sql-quote-ident (name)
  "Return NAME formatted as an SQL identifier, double-quoting if it contains
non-identifier characters, starts with a digit, is empty, or is a SQL keyword."
  (let ((len (length name)))
    (if (and (> len 0)
             (let ((c0 (char name 0)))
               (or (alpha-char-p c0) (char= c0 #\_)))
             (let ((ok t))
               (dotimes (i len ok)
                 (let ((ch (char name i)))
                   (unless (or (and (char>= ch #\a) (char<= ch #\z))
                               (and (char>= ch #\A) (char<= ch #\Z))
                               (and (char>= ch #\0) (char<= ch #\9))
                               (char= ch #\_))
                     (setq ok nil)
                     (return nil)))))
             (not (asql.sql::keyword-p name)))
        name
        (with-output-to-string (s)
          (write-char #\" s)
          (dotimes (i len)
            (let ((ch (char name i)))
              (when (char= ch #\") (write-char #\" s))
              (write-char ch s)))
          (write-char #\" s)))))

(defun %sql-main-schema-tok-p (tok)
  "T when TOK names the main/public schema (unquoted or quoted)."
  (and tok
       (or (eq (token-kind tok) :ident) (eq (token-kind tok) :qident))
       (member (token-val tok) '("main" "public") :test #'string=)))

(defun %sql-from-clause-end-p (tok)
  (and (eq (token-kind tok) :ident)
       (member (token-val tok)
               '("where" "group" "having" "order" "limit" "offset"
                 "union" "intersect" "except")
               :test #'string=)))

(defun %sql-join-kw-p (tok)
  (and (eq (token-kind tok) :ident)
       (member (token-val tok)
               '("join" "inner" "left" "right" "full" "outer" "cross" "natural")
               :test #'string=)))

(defun %rewrite-view-table-refs (sql old new)
  "Rewrite table references and qualifier references to OLD in view query SQL
to NEW (quoted when needed), with per-SELECT/subquery alias shadowing so
`FROM other AS old' or `FROM other old' only shadows OLD in its own scope."
  (handler-case
      (let* ((toks (coerce (tokenize sql) 'simple-vector))
             (n (length toks))
             (old-l (string-downcase old))
             (new-sql (%sql-quote-ident new))
             ;; Each scope entry is (list id parent has-table-ref aliased-other)
             (scopes nil)
             (tok-scope (make-array n :initial-element nil))
             (tok-table-replace (make-array n :initial-element nil)))
        (labels ((new-scope (parent)
                   (let ((sc (list (length scopes) parent nil nil)))
                     (push sc scopes)
                     sc))
                 (scope-resolves-to-old-p (sc)
                   (loop while sc do
                     (when (fourth sc) (return nil))
                     (when (third sc) (return t))
                     (setq sc (second sc)))))
          ;; Pass 1: assign each token a scope and mark table slots / alias shadows.
          (let ((cur-scope (new-scope nil))
                (depth 0)
                ;; Stack of (depth cur-scope from-stack) saved at `('
                (paren-stack nil)
                ;; Stack of (cons depth state) for active FROM clauses
                (from-stack nil))
            (dotimes (i n)
              (let ((tok (aref toks i)))
                (when (eq (token-kind tok) :eof) (return))
                (setf (aref tok-scope i) cur-scope)
                (let* ((prev (and (> i 0) (aref toks (1- i))))
                       (prev2 (and (> i 1) (aref toks (- i 2))))
                       (top-from (car from-stack))
                       (in-from (and top-from (= (car top-from) depth)))
                       (fstate (and in-from (cdr top-from)))
                       (is-ident (or (eq (token-kind tok) :ident)
                                     (eq (token-kind tok) :qident)))
                       (is-old (and is-ident (string= (token-val tok) old-l))))
                  (cond
                    ((punct-p tok "(")
                     (push (list depth cur-scope from-stack) paren-stack)
                     (incf depth)
                     (let ((next (and (< (1+ i) n) (aref toks (1+ i)))))
                       (when (and next (eq (token-kind next) :ident)
                                  (member (token-val next) '("select" "with") :test #'string=))
                         (setq cur-scope (new-scope cur-scope)
                               from-stack nil))))
                    ((punct-p tok ")")
                     (when paren-stack
                       (let ((saved (pop paren-stack)))
                         (setq depth (first saved)
                               cur-scope (second saved)
                               from-stack (third saved))
                         ;; Closing a derived table `(SELECT ...) alias' puts the
                         ;; enclosing FROM clause in :after-table state.
                         (when (and from-stack (= (caar from-stack) depth)
                                    (eq (cdar from-stack) :expect-table))
                           (setf (cdr (car from-stack)) :after-table)))))
                    ((and (eq (token-kind tok) :ident)
                          (string= (token-val tok) "union")
                          (not in-from))
                     (setq cur-scope (new-scope nil)
                           from-stack nil))
                    ((and (eq (token-kind tok) :ident)
                          (member (token-val tok) '("intersect" "except") :test #'string=)
                          (not in-from))
                     (setq cur-scope (new-scope nil)
                           from-stack nil))
                    ((and (eq (token-kind tok) :ident)
                          (string= (token-val tok) "from"))
                     (push (cons depth :expect-table) from-stack))
                    ((and in-from (%sql-from-clause-end-p tok))
                     (pop from-stack)
                     (when (member (token-val tok) '("union" "intersect" "except") :test #'string=)
                       (setq cur-scope (new-scope nil))))
                    (in-from
                     (cond
                       ((eq fstate :expect-table)
                        (cond
                          ((and prev (punct-p prev "."))
                           (when (and is-old (%sql-main-schema-tok-p prev2))
                             (setf (third cur-scope) t)
                             (setf (aref tok-table-replace i) t))
                           (setf (cdr top-from) :after-table))
                          ((and prev (punct-p prev "."))
                           (setf (cdr top-from) :after-table))
                          (is-ident
                           (let ((next (and (< (1+ i) n) (aref toks (1+ i)))))
                             (cond
                               ((and next (punct-p next "."))
                                ;; Schema qualifier, wait for `.table'.
                                nil)
                               (t
                                (when is-old
                                  (setf (third cur-scope) t)
                                  (setf (aref tok-table-replace i) t))
                                (setf (cdr top-from) :after-table)))))))
                       ((eq fstate :after-table)
                        (cond
                          ((and (eq (token-kind tok) :ident)
                                (string= (token-val tok) "as"))
                           (setf (cdr top-from) :after-as))
                          ((punct-p tok ",")
                           (setf (cdr top-from) :expect-table))
                          ((%sql-join-kw-p tok)
                           (when (string= (token-val tok) "join")
                             (setf (cdr top-from) :expect-table)))
                          ((and (eq (token-kind tok) :ident)
                                (member (token-val tok) '("on" "using") :test #'string=))
                           (setf (cdr top-from) :in-on))
                          (is-ident
                           ;; Implicit table alias without AS (e.g. `FROM other t1')
                           (when is-old
                             (setf (fourth cur-scope) t))
                           (setf (cdr top-from) :after-alias))))
                       ((eq fstate :after-as)
                        (when is-ident
                          (when is-old
                            (setf (fourth cur-scope) t))
                          (setf (cdr top-from) :after-alias)))
                       ((eq fstate :after-alias)
                        (cond
                          ((punct-p tok ",")
                           (setf (cdr top-from) :expect-table))
                          ((%sql-join-kw-p tok)
                           (when (string= (token-val tok) "join")
                             (setf (cdr top-from) :expect-table)))
                          ((and (eq (token-kind tok) :ident)
                                (member (token-val tok) '("on" "using") :test #'string=))
                           (setf (cdr top-from) :in-on))))
                       ((eq fstate :in-on)
                        (cond
                          ((punct-p tok ",")
                           (setf (cdr top-from) :expect-table))
                          ((%sql-join-kw-p tok)
                           (when (string= (token-val tok) "join")
                             (setf (cdr top-from) :expect-table))))))))))))
          ;; Quick bail if OLD never appeared as a table anywhere.
          (unless (some #'third scopes)
            (return-from %rewrite-view-table-refs sql))
          ;; Pass 2: emit SQL replacing table slots and unshadowed qualifier slots.
          (let ((out (make-array (length sql) :element-type 'character
                                              :fill-pointer 0 :adjustable t))
                (prev-pos 0)
                (changed nil))
            (dotimes (i n)
              (let* ((tok (aref toks i))
                     (end (token-pos tok)))
                (when (eq (token-kind tok) :eof) (return))
                (let* ((prev (and (> i 0) (aref toks (1- i))))
                       (prev2 (and (> i 1) (aref toks (- i 2))))
                       (next (and (< (1+ i) n) (aref toks (1+ i))))
                       (sc (aref tok-scope i))
                       (is-ident (or (eq (token-kind tok) :ident)
                                     (eq (token-kind tok) :qident)))
                       (replace-p
                         (or (aref tok-table-replace i)
                             (and is-ident
                                  (string= (token-val tok) old-l)
                                  (or (not (and prev (punct-p prev ".")))
                                      (%sql-main-schema-tok-p prev2))
                                  next (punct-p next ".")
                                  (scope-resolves-to-old-p sc))))
                       (seg (subseq sql prev-pos end)))
                  (if replace-p
                      (let ((lead (%sql-skip-ws-and-comments seg)))
                        (setq changed t)
                        (dotimes (k lead) (vector-push-extend (char seg k) out))
                        (dotimes (k (length new-sql))
                          (vector-push-extend (char new-sql k) out)))
                      (dotimes (k (length seg)) (vector-push-extend (char seg k) out))))
                (setq prev-pos end)))
            (if (not changed)
                sql
                (let ((tail (subseq sql prev-pos)))
                  (dotimes (k (length tail)) (vector-push-extend (char tail k) out))
                  (coerce out 'string))))))
    (error () sql)))

(defun %views-rename-table (db old new)
  "Rewrite view query text in main and temp view catalogs when table OLD is
renamed to NEW, validating every rewritten view with PREPARE-VIEW-COLS and
rolling back any candidate that fails to prepare."
  (dolist (ht (list (db-main-views db) (db-temp-views db)))
    (when ht
      (let ((originals nil))
        (maphash (lambda (k v)
                   (let* ((qtxt (asql-view-query-text v))
                          (ntxt (%rewrite-view-table-refs qtxt old new)))
                     (unless (string= ntxt qtxt)
                       (let ((qs (handler-case (asql.sql:parse-sql-all ntxt)
                                   (error () nil))))
                         (when (and qs (null (cdr qs)))
                           (push (cons k v) originals)
                           (setf (gethash k ht)
                                 (if (asql-view-columns v)
                                     (make-asql-view :name (asql-view-name v)
                                                     :query-text ntxt
                                                     :temp (asql-view-temp v)
                                                     :columns (asql-view-columns v))
                                     (make-asql-view :name (asql-view-name v)
                                                     :query-text ntxt
                                                     :temp (asql-view-temp v)))))))))
                 ht)
        ;; Roll back any rewritten view that fails PREPARE-VIEW-COLS (repeat
        ;; until fixed point in case another view depended on a reverted view).
        (loop with reverted-any = t
              while reverted-any do
          (setq reverted-any nil)
          (dolist (orig originals)
            (let* ((k (car orig))
                   (old-v (cdr orig))
                   (cur-v (gethash k ht)))
              (unless (eq cur-v old-v)
                (unless (handler-case (progn (prepare-view-cols db cur-v) t)
                          (error () nil))
                  (setf (gethash k ht) old-v
                        reverted-any t))))))))))

(defun rename-table-in-expr (e old new)
  "A non-mutating copy of expression E with col-expr table qualifiers matching
OLD rewritten to NEW."
  (cond
    ((col-expr-p e)
     (if (and (col-expr-table e) (string= (col-expr-table e) old))
         (make-col-expr :table new :name (col-expr-name e))
         e))
    ((unary-expr-p e)
     (make-unary-expr :op (unary-expr-op e)
                      :arg (rename-table-in-expr (unary-expr-arg e) old new)))
    ((binary-expr-p e)
     (make-binary-expr :op (binary-expr-op e)
                       :left (rename-table-in-expr (binary-expr-left e) old new)
                       :right (rename-table-in-expr (binary-expr-right e) old new)))
    ((func-expr-p e)
     (make-func-expr :name (func-expr-name e)
                     :args (mapcar (lambda (a) (rename-table-in-expr a old new))
                                   (func-expr-args e))
                     :distinct (func-expr-distinct e)
                     :star (func-expr-star e)
                     :filter (let ((f (func-expr-filter e)))
                               (and f (rename-table-in-expr f old new)))
                     :over (let ((w (func-expr-over e)))
                             (when w
                               (make-window-spec
                                :partition (mapcar
                                            (lambda (x) (rename-table-in-expr x old new))
                                            (window-spec-partition w))
                                :order-by (mapcar
                                           (lambda (oi)
                                             (make-order-item
                                              :expr (rename-table-in-expr
                                                     (order-item-expr oi) old new)
                                              :dir (order-item-dir oi)
                                              :nulls (order-item-nulls oi)))
                                           (window-spec-order-by w))
                                :frame-kind (window-spec-frame-kind w)
                                :start (window-spec-start w)
                                :end (window-spec-end w)
                                :frame-exclude (window-spec-frame-exclude w)
                                :base-name (window-spec-base-name w)
                                :paren-p (window-spec-paren-p w))))))
    ((case-expr-p e)
     (let ((operand (case-expr-operand e))
           (els (case-expr-else e)))
       (make-case-expr
        :operand (and operand (rename-table-in-expr operand old new))
        :whens (mapcar (lambda (p)
                         (cons (rename-table-in-expr (car p) old new)
                               (rename-table-in-expr (cdr p) old new)))
                       (case-expr-whens e))
        :else (and els (rename-table-in-expr els old new)))))
    ((cast-expr-p e)
     (make-cast-expr :arg (rename-table-in-expr (cast-expr-arg e) old new)
                     :type (cast-expr-type e)))
    ((between-expr-p e)
     (make-between-expr :arg (rename-table-in-expr (between-expr-arg e) old new)
                        :low (rename-table-in-expr (between-expr-low e) old new)
                        :high (rename-table-in-expr (between-expr-high e) old new)
                        :not-p (between-expr-not-p e)))
    ((in-expr-p e)
     (make-in-expr :arg (rename-table-in-expr (in-expr-arg e) old new)
                   :items (mapcar (lambda (x) (rename-table-in-expr x old new))
                                  (in-expr-items e))
                   :query (in-expr-query e)
                   :not-p (in-expr-not-p e)))
    ((like-expr-p e)
     (let ((esc (like-expr-escape e)))
       (make-like-expr :arg (rename-table-in-expr (like-expr-arg e) old new)
                       :pattern (rename-table-in-expr (like-expr-pattern e) old new)
                       :escape (and esc (rename-table-in-expr esc old new))
                       :not-p (like-expr-not-p e)
                       :glob-p (like-expr-glob-p e)
                       :ilike-p (like-expr-ilike-p e))))
    ((is-null-expr-p e)
     (make-is-null-expr :arg (rename-table-in-expr (is-null-expr-arg e) old new)
                        :not-p (is-null-expr-not-p e)))
    ((is-distinct-expr-p e)
     (make-is-distinct-expr
      :left (rename-table-in-expr (is-distinct-expr-left e) old new)
      :right (rename-table-in-expr (is-distinct-expr-right e) old new)
      :not-p (is-distinct-expr-not-p e)))
    ((collate-expr-p e)
     (make-collate-expr :arg (rename-table-in-expr (collate-expr-arg e) old new)
                        :collation (collate-expr-collation e)))
    ((match-expr-p e)
     (make-match-expr :left (rename-table-in-expr (match-expr-left e) old new)
                      :right (rename-table-in-expr (match-expr-right e) old new)))
    (t e)))

(defun exec-alter-rename-table (db stmt)
  "ALTER TABLE tbl RENAME TO new-name: rename the table in the catalog and
repoint every index, trigger, and view built over it."
  (let ((old (stmt-alter-rename-table-table stmt))
        (new (stmt-alter-rename-table-new-name stmt)))
    (let ((tbl (require-table db old)))
      (when (or (find-table db new)
                (nth-value 1 (gethash new (asql-db-indexes db))))
        (error 'sql-runtime-error :code "42P07"
               :message (format nil "there is already another table or index with this name: ~A"
                                new)))
      (remhash old (asql-db-tables db))
      (setf (asql-table-name tbl) new)
      (setf (gethash new (asql-db-tables db)) tbl)
      (let ((inames nil))
        (maphash (lambda (k v)
                   (when (string= (asql-index-table v) old) (push k inames)))
                 (asql-db-indexes db))
        (dolist (k inames)
          (let ((ix (gethash k (asql-db-indexes db))))
            ;; a fresh struct: transaction snapshots share the old one
            (setf (gethash k (asql-db-indexes db))
                  (make-asql-index :name (asql-index-name ix)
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
                                   :key-texts (asql-index-key-texts ix))))))
      (%views-rename-table db old new)
      (triggers-rename-table db old new)
      (db-mark-schema-dirty db))
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defun rename-col-in-expr (e old new tname)
  "A copy of expression E with references to column OLD of table TNAME renamed
to NEW.  The original AST is left untouched because transaction snapshots share
it."
  (cond
    ((col-expr-p e)
     (if (and (string= (col-expr-name e) old)
              (or (null (col-expr-table e))
                  (string= (col-expr-table e) tname)))
         (make-col-expr :table (col-expr-table e) :name new)
         e))
    ((unary-expr-p e)
     (make-unary-expr :op (unary-expr-op e)
                      :arg (rename-col-in-expr (unary-expr-arg e) old new tname)))
    ((binary-expr-p e)
     (make-binary-expr :op (binary-expr-op e)
                       :left (rename-col-in-expr (binary-expr-left e) old new tname)
                       :right (rename-col-in-expr (binary-expr-right e) old new tname)))
    ((func-expr-p e)
     (make-func-expr :name (func-expr-name e)
                     :args (mapcar (lambda (a) (rename-col-in-expr a old new tname))
                                   (func-expr-args e))
                     :distinct (func-expr-distinct e)
                     :star (func-expr-star e)
                     :filter (let ((f (func-expr-filter e)))
                               (and f (rename-col-in-expr f old new tname)))
                     :over (let ((w (func-expr-over e)))
                             (when w
                               (make-window-spec
                                :partition (mapcar
                                            (lambda (x)
                                              (rename-col-in-expr x old new tname))
                                            (window-spec-partition w))
                                :order-by (mapcar
                                           (lambda (oi)
                                             (make-order-item
                                              :expr (rename-col-in-expr
                                                     (order-item-expr oi) old new tname)
                                              :dir (order-item-dir oi)
                                              :nulls (order-item-nulls oi)))
                                           (window-spec-order-by w))
                                :frame-kind (window-spec-frame-kind w)
                                :start (window-spec-start w)
                                :end (window-spec-end w)
                                :frame-exclude (window-spec-frame-exclude w)
                                :base-name (window-spec-base-name w)
                                :paren-p (window-spec-paren-p w))))))
    ((case-expr-p e)
     (let ((operand (case-expr-operand e))
           (els (case-expr-else e)))
       (make-case-expr
        :operand (and operand (rename-col-in-expr operand old new tname))
        :whens (mapcar (lambda (p)
                         (cons (rename-col-in-expr (car p) old new tname)
                               (rename-col-in-expr (cdr p) old new tname)))
                       (case-expr-whens e))
        :else (and els (rename-col-in-expr els old new tname)))))
    ((cast-expr-p e)
     (make-cast-expr :arg (rename-col-in-expr (cast-expr-arg e) old new tname)
                     :type (cast-expr-type e)))
    ((between-expr-p e)
     (make-between-expr :arg (rename-col-in-expr (between-expr-arg e) old new tname)
                        :low (rename-col-in-expr (between-expr-low e) old new tname)
                        :high (rename-col-in-expr (between-expr-high e) old new tname)
                        :not-p (between-expr-not-p e)))
    ((in-expr-p e)
     (make-in-expr :arg (rename-col-in-expr (in-expr-arg e) old new tname)
                   :items (mapcar (lambda (x) (rename-col-in-expr x old new tname))
                                  (in-expr-items e))
                   :query (in-expr-query e)
                   :not-p (in-expr-not-p e)))
    ((like-expr-p e)
     (let ((esc (like-expr-escape e)))
       (make-like-expr :arg (rename-col-in-expr (like-expr-arg e) old new tname)
                       :pattern (rename-col-in-expr (like-expr-pattern e) old new tname)
                       :escape (and esc (rename-col-in-expr esc old new tname))
                       :not-p (like-expr-not-p e)
                       :glob-p (like-expr-glob-p e)
                       :ilike-p (like-expr-ilike-p e))))
    ((is-null-expr-p e)
     (make-is-null-expr :arg (rename-col-in-expr (is-null-expr-arg e) old new tname)
                        :not-p (is-null-expr-not-p e)))
    ((is-distinct-expr-p e)
     (make-is-distinct-expr
      :left (rename-col-in-expr (is-distinct-expr-left e) old new tname)
      :right (rename-col-in-expr (is-distinct-expr-right e) old new tname)
      :not-p (is-distinct-expr-not-p e)))
    ((collate-expr-p e)
     (make-collate-expr :arg (rename-col-in-expr (collate-expr-arg e) old new tname)
                        :collation (collate-expr-collation e)))
    ((match-expr-p e)
     (make-match-expr :left (rename-col-in-expr (match-expr-left e) old new tname)
                      :right (rename-col-in-expr (match-expr-right e) old new tname)))
    (t e)))

(defun rename-parent-col-in-fks (fks old new tname)
  "Copy FOREIGN KEY specs FKS, renaming parent column OLD to NEW in every spec
whose parent table is TNAME while preserving all other FK attributes."
  (mapcar (lambda (fk)
            (if (string= (fk-def-parent fk) tname)
                (let ((nf (asql.sql::copy-fk-def fk)))
                  (setf (fk-def-cols nf)
                        (mapcar (lambda (cn) (if (string= cn old) new cn))
                                (fk-def-cols fk)))
                  nf)
                fk))
          fks))

(defun table-references-parent-col-p (tbl ptable pcol)
  "T when one of TBL's FOREIGN KEYs explicitly references PTABLE(PCOL)."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols)))
    (dotimes (i n nil)
      (dolist (fk (colinfo-fks (aref cols i)))
        (when (and (string= (fk-def-parent fk) ptable)
                   (member pcol (fk-def-cols fk) :test #'string=))
          (return-from table-references-parent-col-p t)))))
  (dolist (entry (asql-table-foreign-keys tbl))
    (let ((fk (second entry)))
      (when (and fk
                 (string= (fk-def-parent fk) ptable)
                 (member pcol (fk-def-cols fk) :test #'string=))
        (return-from table-references-parent-col-p t)))))

(defun %rewrite-col-in-sql-expr (sql old new tname)
  "Rewrite column references to OLD (unqualified or qualified with TNAME) in
expression SQL text to NEW, quoting NEW when needed.  String literals, partial
identifier matches, function names, and COLLATE names are left untouched."
  (handler-case
      (let* ((toks (coerce (tokenize sql) 'simple-vector))
             (n (length toks))
             (old-l (string-downcase old))
             (tname-l (string-downcase tname))
             (new-sql (%sql-quote-ident new))
             (out (make-array (length sql) :element-type 'character
                                           :fill-pointer 0 :adjustable t))
             (prev-pos 0)
             (changed nil))
        (dotimes (i n)
          (let* ((tok (aref toks i))
                 (end (token-pos tok)))
            (when (eq (token-kind tok) :eof) (return))
            (let* ((prev (and (> i 0) (aref toks (1- i))))
                   (prev2 (and (> i 1) (aref toks (- i 2))))
                   (next (and (< (1+ i) n) (aref toks (1+ i))))
                   (is-ident (or (eq (token-kind tok) :ident)
                                 (eq (token-kind tok) :qident)))
                   (replace-p
                     (and is-ident
                          (string= (token-val tok) old-l)
                          (not (and next (punct-p next "(")))
                          (not (and next (punct-p next ".")))
                          (not (and prev (eq (token-kind prev) :ident)
                                    (string= (token-val prev) "collate")))
                          (or (not (and prev (punct-p prev ".")))
                              (and prev2
                                   (or (eq (token-kind prev2) :ident)
                                       (eq (token-kind prev2) :qident))
                                   (string= (token-val prev2) tname-l)))))
                   (seg (subseq sql prev-pos end)))
              (if replace-p
                  (let ((lead (%sql-skip-ws-and-comments seg)))
                    (setq changed t)
                    (dotimes (k lead) (vector-push-extend (char seg k) out))
                    (dotimes (k (length new-sql))
                      (vector-push-extend (char new-sql k) out)))
                  (dotimes (k (length seg)) (vector-push-extend (char seg k) out))))
            (setq prev-pos end)))
        (if (not changed)
            sql
            (let ((tail (subseq sql prev-pos)))
              (dotimes (k (length tail)) (vector-push-extend (char tail k) out))
              (coerce out 'string))))
    (error () sql)))

(defun exec-alter-rename-column (db stmt)
  "ALTER TABLE tbl RENAME COLUMN old TO new: rename the column in the catalog,
in every CHECK constraint, generated column expression, and FOREIGN KEY that
names it, and in every index whose column list names it."
  (let* ((tname (stmt-alter-rename-column-table stmt))
         (old (stmt-alter-rename-column-old-name stmt))
         (new (stmt-alter-rename-column-new-name stmt))
         (tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (n (length cols))
         (pos nil))
    (dotimes (i n)
      (when (string= (colinfo-name (aref cols i)) old) (setq pos i)))
    (unless pos
      (error 'sql-runtime-error :code "42703"
             :message (format nil "no such column: ~A" old)))
    (dotimes (i n)
      (when (string= (colinfo-name (aref cols i)) new)
        (error 'sql-runtime-error :code "42701"
               :message (format nil "duplicate column name: ~A" new))))
    ;; install a fresh column vector with fresh COLINFOs: transaction snapshots
    ;; share the old structs and must still see the old names / constraints.
    ;; CHECK expressions are rewritten to follow the new name.
    (let ((newcols (make-array n)))
      (dotimes (i n)
        (let ((c (aref cols i)))
          (setf (aref newcols i)
                (make-colinfo
                 :name (if (= i pos) new (colinfo-name c))
                 :type (colinfo-type c)
                 :not-null (colinfo-not-null c)
                 :primary-key (colinfo-primary-key c)
                 :unique (colinfo-unique c)
                 :default (colinfo-default c)
                 :checks (mapcar (lambda (e)
                                   (rename-col-in-expr e old new tname))
                                 (colinfo-checks c))
                 :fks (rename-parent-col-in-fks (colinfo-fks c) old new tname)
                 :default-text (colinfo-default-text c)
                 :not-null-declared (colinfo-not-null-declared c)
                 :type-given (colinfo-type-given c)
                 :pk-ordinal (colinfo-pk-ordinal c)
                 :pk-desc (colinfo-pk-desc c)
                 :autoincrement (colinfo-autoincrement c)
                 :collation (colinfo-collation c)
                 :generated-expr (let ((ge (colinfo-generated-expr c)))
                                   (and ge (rename-col-in-expr ge old new tname)))
                 :generated-text (let ((gt (colinfo-generated-text c)))
                                   (and gt (%rewrite-col-in-sql-expr gt old new tname)))
                 :generated-stored-p (colinfo-generated-stored-p c)))))
      (setf (asql-table-columns tbl) newcols
            (asql-table-col-names-cache tbl) nil)
      (let ((old-epoch (%serial-col-epoch tbl old)))
        (when (asql-db-tx-active db)
          (let* ((old-key (list old (%serial-col-gen tbl old) old-epoch))
                 (old-cell (assoc old (asql-table-serial-seqs tbl) :test #'string=))
                 (aliases (asql-table-serial-col-aliases tbl))
                 (old-ancs (cdr (assoc old aliases :test #'string=)))
                 (new-ancs (cons old-key old-ancs)))
            (when old-cell
              (%retire-key-val tbl old-key (cdr old-cell))
              (dolist (akey old-ancs)
                (%retire-key-val tbl akey (cdr old-cell))))
            (let ((cleaned (remove old (remove new aliases :key #'car :test #'string=)
                                   :key #'car :test #'string=)))
              (setf (asql-table-serial-col-aliases tbl)
                    (cons (cons new new-ancs) cleaned))))
          (%bump-serial-col-gen tbl old)
          (%bump-serial-col-gen tbl new))
        (%set-serial-col-epoch tbl new old-epoch)
        (%bump-serial-col-epoch tbl old))
      (when (asql-table-serial-seqs tbl)
        (let ((old-cell (assoc old (asql-table-serial-seqs tbl) :test #'string=)))
          (setf (asql-table-serial-seqs tbl)
                (let ((rest (remove old (remove new (asql-table-serial-seqs tbl)
                                                :key #'car :test #'string=)
                                    :key #'car :test #'string=)))
                  (if old-cell
                      (cons (cons new (cdr old-cell)) rest)
                      rest))))))
    (triggers-rename-column db tname old new)
    ;; table-level CHECK expressions mentioning OLD follow the new name too
    (let ((tchecks (asql-table-checks tbl)))
      (when tchecks
        (setf (asql-table-checks tbl)
              (mapcar (lambda (e) (rename-col-in-expr e old new tname)) tchecks))))
    ;; table-level / ADD CONSTRAINT FOREIGN KEYs on TBL itself (child col
    ;; and/or self-referencing parent col) follow the new name too
    (when (asql-table-foreign-keys tbl)
      (setf (asql-table-foreign-keys tbl)
            (mapcar (lambda (entry)
                      (let* ((ccols (first entry))
                             (fk (second entry))
                             (new-ccols (mapcar (lambda (cn)
                                                  (if (string= cn old) new cn))
                                                ccols))
                             (new-fk (if fk
                                         (car (rename-parent-col-in-fks (list fk) old new tname))
                                         fk)))
                        (if (and (equal ccols new-ccols) (eq fk new-fk))
                            entry
                            (list new-ccols new-fk))))
                    (asql-table-foreign-keys tbl))))
    ;; every table whose FOREIGN KEY points at TNAME(OLD) now points at TNAME(NEW)
    (let ((others nil))
      (maphash (lambda (k v)
                 (unless (string= k tname)
                   (when (table-references-parent-col-p v tname old)
                     (push v others))))
               (asql-db-tables db))
      (dolist (otbl others)
        (let* ((ocols (asql-table-columns otbl))
               (on (length ocols))
               (newocols (make-array on))
               (cols-changed nil))
          (dotimes (i on)
            (let ((c (aref ocols i)))
              (if (some (lambda (fk)
                          (and (string= (fk-def-parent fk) tname)
                               (member old (fk-def-cols fk) :test #'string=)))
                        (colinfo-fks c))
                  (progn
                    (setq cols-changed t)
                    (setf (aref newocols i)
                          (make-colinfo
                           :name (colinfo-name c)
                           :type (colinfo-type c)
                           :not-null (colinfo-not-null c)
                           :primary-key (colinfo-primary-key c)
                           :unique (colinfo-unique c)
                           :default (colinfo-default c)
                           :checks (colinfo-checks c)
                           :fks (rename-parent-col-in-fks (colinfo-fks c)
                                                          old new tname)
                           :default-text (colinfo-default-text c)
                           :not-null-declared (colinfo-not-null-declared c)
                           :type-given (colinfo-type-given c)
                           :pk-ordinal (colinfo-pk-ordinal c)
                           :pk-desc (colinfo-pk-desc c)
                           :autoincrement (colinfo-autoincrement c)
                           :collation (colinfo-collation c)
                           :generated-expr (colinfo-generated-expr c)
                           :generated-text (colinfo-generated-text c)
                           :generated-stored-p (colinfo-generated-stored-p c))))
                  (setf (aref newocols i) c))))
          (when cols-changed
            (setf (asql-table-columns otbl) newocols
                  (asql-table-col-names-cache otbl) nil))
          (when (asql-table-foreign-keys otbl)
            (setf (asql-table-foreign-keys otbl)
                  (mapcar (lambda (entry)
                            (let* ((ccols (first entry))
                                   (fk (second entry))
                                   (new-fk (if (and fk
                                                    (string= (fk-def-parent fk) tname)
                                                    (member old (fk-def-cols fk) :test #'string=))
                                               (car (rename-parent-col-in-fks (list fk) old new tname))
                                               fk)))
                              (if (eq fk new-fk) entry (list ccols new-fk))))
                          (asql-table-foreign-keys otbl)))))))
    ;; repoint every index over TBL that names OLD (fresh structs again)
    (let ((inames nil))
      (maphash (lambda (k v)
                 (when (and (string= (asql-index-table v) tname)
                            (member old (asql-index-columns v) :test #'string=))
                   (push k inames)))
               (asql-db-indexes db))
      (dolist (k inames)
        (let ((ix (gethash k (asql-db-indexes db))))
          (setf (gethash k (asql-db-indexes db))
                (make-asql-index :name (asql-index-name ix)
                                 :table (asql-index-table ix)
                                 :columns (substitute new old (asql-index-columns ix)
                                                      :test #'string=)
                                 :unique (asql-index-unique ix)
                                 :predicate (asql-index-predicate ix)
                                 :predicate-text (asql-index-predicate-text ix)
                                 :entries (asql-index-entries ix)
                                 :seq (asql-index-seq ix)
                                 :key-exprs (asql-index-key-exprs ix)
                                 :key-texts (asql-index-key-texts ix))))))
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))




(defun index-location (db name)
  "Resolve a possibly schema-qualified index NAME to (values INDEX-HASH KEY)."
  (multiple-value-bind (schema base) (db-schema-qualifier name)
    (let ((ns (db-normal-schema-name schema)))
      (if ns
          (let ((sc (attached-schema db ns)))
            (if sc (values (attached-schema-indexes sc) base)
                (error 'sql-runtime-error :code "HY000"
                       :message (format nil "unknown database ~A" schema))))
          (values (asql-db-indexes db) base)))))


(defun exec-drop-index (db stmt)
  (multiple-value-bind (ih key) (validate-drop-index-target db stmt)
    (when ih
      (remhash key ih)
      (unless (eq ih (asql-db-temp-indexes db))
        (db-mark-schema-dirty db)))
    (make-exec-result :command-p t :tag "DROP INDEX")))

