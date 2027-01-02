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
    ;; _CHAR (oid 1002) is PostgreSQL's internal "char"[] (elem oid 18), NOT
    ;; bpchar[] (oid 1014). Omit until internal "char" is supported so CREATE TYPE
    ;; rejects it with 42704 rather than silently mis-typing it as char[]/bpchar[].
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
  (domain-deps nil)     ; resolved domain deps: list of (target-local-lc . target-temp-p)
  (kind :composite))

(defstruct asql-domain
  name
  (schema "public")
  (temp nil)
  (base-type nil)       ; normalized base type string (e.g. "int4[]" or "text")
  (base-dep nil)        ; resolved (kind local-lc temp-p) where kind is :domain/:composite, or NIL
  (not-null nil)        ; T when NOT NULL declared on the domain
  (default nil)         ; optional default value/expr
  (default-text nil)    ; optional default SQL text
  (checks nil)          ; optional list of CHECK constraints
  (check-fn nil))       ; optional (lambda (val) ...) predicate signaling 23514 on violation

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

(defvar *db-domains* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> ASQL-DOMAIN) for main/public.")

(defvar *db-temp-domains* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> ASQL-DOMAIN) for pg_temp/temp.")

(defstruct asql-partition-def
  parent
  strategy        ; :range, :list, or :hash
  key-cols        ; non-empty list of lowercased partition key column names
  (children nil)) ; list of ASQL-PARTITION-BOUND structs

(defstruct asql-partition-bound
  child
  (child-temp-p nil)
  parent
  kind            ; :values, :range, :hash, or :default
  (values nil)    ; for :values (LIST): list of literal values (may include +sql-null+)
  (from nil)      ; for :range: list of lower bound values (:minvalue/:maxvalue allowed)
  (to nil)        ; for :range: list of upper bound values (:minvalue/:maxvalue allowed)
  (modulus nil)   ; for :hash: positive integer
  (remainder nil)); for :hash: integer in [0, modulus)

(defvar *db-partitions* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> ASQL-PARTITION-DEF) for main/public.")

(defvar *db-temp-partitions* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> ASQL-PARTITION-DEF) for pg_temp/temp.")

(defstruct asql-func-def
  name
  (schema "public")
  (arg-types nil)       ; list of normalized arg type strings
  (return-type nil)     ; normalized return type string
  (language "sql")      ; lowercased language name (e.g. "sql", "plpgsql")
  (body "")             ; function body text
  (volatility :volatile); :immutable, :stable, or :volatile
  (strict-p nil)        ; T when STRICT / RETURNS NULL ON NULL INPUT
  (or-replace-p nil)    ; T when created/replaced via CREATE OR REPLACE
  (temp-p nil))         ; T when defined in pg_temp

(defvar *db-functions* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> list of ASQL-FUNC-DEF) for main/public.")

(defvar *db-temp-functions* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> list of ASQL-FUNC-DEF) for pg_temp/temp.")

(defvar *db-inherits* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-child-name -> list of (parent-lc . parent-temp-p)) for main/public.")

(defvar *db-temp-inherits* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-child-name -> list of (parent-lc . parent-temp-p)) for pg_temp/temp.")

(defvar *db-schemas* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(lower-name -> plist (:name canon-lower :authorization auth-str-or-nil))
for user-defined schemas (and internal :dropped t tombstones for dropped built-in `public').")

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

(defun db-main-domains (db &optional (create-p t))
  "Return the main/public domain hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-domains*)
        (when create-p
          (setf (gethash db *db-domains*)
                (make-hash-table :test 'equal))))))

(defun db-temp-domains (db &optional (create-p t))
  "Return the pg_temp/temp domain hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-temp-domains*)
        (when create-p
          (setf (gethash db *db-temp-domains*)
                (make-hash-table :test 'equal))))))

(defun db-main-partitions (db &optional (create-p t))
  "Return the main/public declarative partition catalog hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-partitions*)
        (when create-p
          (setf (gethash db *db-partitions*)
                (make-hash-table :test 'equal))))))

(defun db-temp-partitions (db &optional (create-p t))
  "Return the pg_temp/temp declarative partition catalog hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-temp-partitions*)
        (when create-p
          (setf (gethash db *db-temp-partitions*)
                (make-hash-table :test 'equal))))))

(defun db-main-functions (db &optional (create-p t))
  "Return the main/public user-defined function catalog hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-functions*)
        (when create-p
          (setf (gethash db *db-functions*)
                (make-hash-table :test 'equal))))))

(defun db-temp-functions (db &optional (create-p t))
  "Return the pg_temp/temp user-defined function catalog hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-temp-functions*)
        (when create-p
          (setf (gethash db *db-temp-functions*)
                (make-hash-table :test 'equal))))))

(defun db-main-inherits (db &optional (create-p t))
  "Return the main/public table inheritance catalog hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-inherits*)
        (when create-p
          (setf (gethash db *db-inherits*)
                (make-hash-table :test 'equal))))))

(defun db-temp-inherits (db &optional (create-p t))
  "Return the pg_temp/temp table inheritance catalog hash table for DB."
  (with-type-catalog-lock
    (or (gethash db *db-temp-inherits*)
        (when create-p
          (setf (gethash db *db-temp-inherits*)
                (make-hash-table :test 'equal))))))

(defun %db-main-schemas-locked (db &optional (create-p t))
  "Return the main schema catalog hash table for DB.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (or (gethash db *db-schemas*)
      (when create-p
        (setf (gethash db *db-schemas*)
              (make-hash-table :test 'equal)))))

(defun %copy-type-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal :size (hash-table-count ht))))
      (maphash (lambda (k v) (setf (gethash k copy) v)) ht)
      copy)))

(defun %copy-inherits-parents (parents)
  "Deep-copy an inheritance parent-spec list, duplicating every cons and string."
  (when parents
    (mapcar (lambda (pspec)
              (cons (if (stringp (car pspec))
                        (copy-seq (car pspec))
                        (car pspec))
                    (not (null (cdr pspec)))))
            parents)))

(defun %copy-inherits-ht (ht)
  "Deep-copy an inheritance catalog hash table (keys, parent-spec conses, and strings)."
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal :size (hash-table-count ht))))
      (maphash (lambda (k v)
                 (setf (gethash (if (stringp k) (copy-seq k) k) copy)
                       (%copy-inherits-parents v)))
               ht)
      copy)))

(defun %copy-schema-entry (entry)
  "Deep-copy a schema plist entry, duplicating the plist spine and all strings."
  (when entry
    (let ((name (getf entry :name))
          (auth (getf entry :authorization))
          (dropped (getf entry :dropped)))
      (if dropped
          (list :name (if (stringp name) (copy-seq name) name)
                :authorization (if (stringp auth) (copy-seq auth) auth)
                :dropped t)
          (list :name (if (stringp name) (copy-seq name) name)
                :authorization (if (stringp auth) (copy-seq auth) auth))))))

(defun %copy-schema-ht (ht)
  "Deep-copy a schema catalog hash table (keys, plists, and strings)."
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal :size (hash-table-count ht))))
      (maphash (lambda (k v)
                 (setf (gethash (if (stringp k) (copy-seq k) k) copy)
                       (%copy-schema-entry v)))
               ht)
      copy)))

(defun %type-catalog-snapshot-locked (db)
  "Return a lightweight snapshot of DB's composite type, domain, partition,
function, table-inheritance, and schema catalogs, or NIL if all are empty.
Caller holds *DB-TYPE-CATALOG-LOCK*. Returns an 11-element list when schema
entries exist, a 10-element list when inheritance entries exist (and schemas
are empty), or an 8-element list otherwise for backwards compatibility."
  (let ((m (%copy-type-ht (gethash db *db-composite-types*)))
        (tp (%copy-type-ht (gethash db *db-temp-composite-types*)))
        (dm (%copy-type-ht (gethash db *db-domains*)))
        (dtp (%copy-type-ht (gethash db *db-temp-domains*)))
        (pm (%copy-type-ht (gethash db *db-partitions*)))
        (ptp (%copy-type-ht (gethash db *db-temp-partitions*)))
        (fm (%copy-type-ht (gethash db *db-functions*)))
        (ftp (%copy-type-ht (gethash db *db-temp-functions*)))
        (im (%copy-inherits-ht (gethash db *db-inherits*)))
        (itp (%copy-inherits-ht (gethash db *db-temp-inherits*)))
        (sm (%copy-schema-ht (gethash db *db-schemas*))))
    (cond
      (sm
       (list m tp dm dtp pm ptp fm ftp im itp sm))
      ((or im itp)
       (list m tp dm dtp pm ptp fm ftp im itp))
      ((or m tp dm dtp pm ptp fm ftp)
       (list m tp dm dtp pm ptp fm ftp))
      (t nil))))

(defun %type-catalog-snapshot (db)
  "Return a lightweight snapshot of DB's composite type, domain, partition,
function, table-inheritance, and schema catalogs, or NIL if empty."
  (with-type-catalog-lock
    (%type-catalog-snapshot-locked db)))

(defun %type-catalog-restore-locked (db snap)
  "Restore DB's composite type, domain, partition, function, table-inheritance,
and schema catalogs from SNAP (caller holds *DB-TYPE-CATALOG-LOCK*). Backwards
compatible with 2/4/6/8/10/11-element snapshots (ignoring any trailing elements
beyond slot 11) and legacy dotted pairs."
  (let* ((list4-p (and (consp snap) (consp (cdr snap))))
         (m (and snap (car snap)))
         (tp (and snap (if list4-p (second snap) (cdr snap))))
         (dm (and list4-p (third snap)))
         (dtp (and list4-p (fourth snap)))
         (pm (and list4-p (fifth snap)))
         (ptp (and list4-p (sixth snap)))
         (fm (and list4-p (seventh snap)))
         (ftp (and list4-p (eighth snap)))
         (im (and list4-p (ninth snap)))
         (itp (and list4-p (tenth snap)))
         (sm (and list4-p (nth 10 snap))))
    (if m
        (setf (gethash db *db-composite-types*) (%copy-type-ht m))
        (remhash db *db-composite-types*))
    (if tp
        (setf (gethash db *db-temp-composite-types*) (%copy-type-ht tp))
        (remhash db *db-temp-composite-types*))
    (if dm
        (setf (gethash db *db-domains*) (%copy-type-ht dm))
        (remhash db *db-domains*))
    (if dtp
        (setf (gethash db *db-temp-domains*) (%copy-type-ht dtp))
        (remhash db *db-temp-domains*))
    (if pm
        (setf (gethash db *db-partitions*) (%copy-type-ht pm))
        (remhash db *db-partitions*))
    (if ptp
        (setf (gethash db *db-temp-partitions*) (%copy-type-ht ptp))
        (remhash db *db-temp-partitions*))
    (if fm
        (setf (gethash db *db-functions*) (%copy-type-ht fm))
        (remhash db *db-functions*))
    (if ftp
        (setf (gethash db *db-temp-functions*) (%copy-type-ht ftp))
        (remhash db *db-temp-functions*))
    (if im
        (setf (gethash db *db-inherits*) (%copy-inherits-ht im))
        (remhash db *db-inherits*))
    (if itp
        (setf (gethash db *db-temp-inherits*) (%copy-inherits-ht itp))
        (remhash db *db-temp-inherits*))
    (if sm
        (setf (gethash db *db-schemas*) (%copy-schema-ht sm))
        (remhash db *db-schemas*))))

(defun %type-catalog-restore (db snap)
  "Restore DB's composite type and domain catalogs from SNAP (NIL clears all)."
  (with-type-catalog-lock
    (%type-catalog-restore-locked db snap)))

(defun db-ensure-type-tx-state (db)
  "Return DB's (tx-snapshot . savepoint-alist), initializing under lock if absent."
  (with-type-catalog-lock
    (or (gethash db *db-type-tx-state*)
        (setf (gethash db *db-type-tx-state*)
              (cons (%type-catalog-snapshot-locked db) nil)))))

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

(defun %pg-schema-known-locked-p (db raw-schema)
  "True when RAW-SCHEMA names an active built-in or user-registered schema in DB.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (and (stringp raw-schema)
       (> (length raw-schema) 0)
       (%pg-schema-exists-locked db (string-downcase (pg-trim-ws raw-schema)))))

(defun %pg-parse-relation-schema-locked (db name)
  "Parse optional schema qualifier on relation NAME against DB's schema catalog.
Caller holds *DB-TYPE-CATALOG-LOCK*.
Returns (VALUES skind key-lc local-lc raw-schema), where SKIND is one of
:unqualified, :temp, :main, :pg-catalog, :user, or :unknown; KEY-LC is
`local-lc' for unqualified/public/temp and `<schema>.<local>' for :user.
When `public' carries a `:dropped t' tombstone, `public.<rel>' resolves to
:unknown (while `main.<rel>' remains :main)."
  (multiple-value-bind (skind local-lc raw-schema) (%pg-parse-type-name name)
    (cond
      ((and (eq skind :main)
            raw-schema
            (string= raw-schema "public")
            (not (%pg-schema-known-locked-p db "public")))
       (values :unknown local-lc local-lc raw-schema))
      ((and (eq skind :unknown)
            raw-schema
            (not (string= raw-schema "information_schema"))
            (%pg-schema-known-locked-p db raw-schema))
       (values :user
               (concatenate 'string raw-schema "." local-lc)
               local-lc
               raw-schema))
      (t
       (values skind local-lc local-lc raw-schema)))))

(defun %pg-parse-relation-schema (db name)
  "Locked wrapper around %PG-PARSE-RELATION-SCHEMA-LOCKED."
  (with-type-catalog-lock
    (%pg-parse-relation-schema-locked db name)))

(defun %pg-qualify-perm-key (key)
  "Return a schema-qualified name for permanent catalog KEY (preserving
already-qualified user-schema keys like `fkpart0.fk_part', and prefixing
unqualified keys with `public.')."
  (if (and (stringp key) (position #\. key))
      key
      (concatenate 'string "public." key)))

(defun %pg-parse-relation-schema-with-public-check (db name temp-p)
  "Parse NAME against DB's schema catalog under *DB-TYPE-CATALOG-LOCK*.
Returns (VALUES skind key-lc local-lc raw-schema public-known-p), where
PUBLIC-KNOWN-P is false only when TEMP-P is nil, SKIND is :unqualified, and
built-in `public' has been dropped."
  (with-type-catalog-lock
    (multiple-value-bind (skind key-lc local-lc raw-schema)
        (%pg-parse-relation-schema-locked db name)
      (values skind key-lc local-lc raw-schema
              (or temp-p
                  (not (eq skind :unqualified))
                  (%pg-schema-known-locked-p db "public"))))))

(defun find-composite-type (db name)
  "Look up composite type NAME in DB respecting PostgreSQL search order.
For unqualified names, pg_temp shadows public — including when pg_temp.<name>
is a domain (do not fall through to public.<name>)."
  (with-type-catalog-lock
    (multiple-value-bind (skind key-lc) (%pg-parse-relation-schema-locked db name)
      (let ((mht (gethash db *db-composite-types*))
            (tht (gethash db *db-temp-composite-types*))
            (dtht (gethash db *db-temp-domains*)))
        (case skind
          (:unqualified
           (cond
             ((and tht (gethash key-lc tht)))
             ((and dtht (gethash key-lc dtht)) nil)
             ((and mht (gethash key-lc mht)))
             (t nil)))
          (:temp (and tht (gethash key-lc tht)))
          ((:main :user) (and mht (gethash key-lc mht)))
          (otherwise nil))))))

(defun resolve-composite-type-fields (db type-name)
  "Resolve TYPE-NAME to `(:composite ((col . type) ...))' for JSON/record helpers,
or NIL when TYPE-NAME is not a registered composite type."
  (let ((ty (find-composite-type db type-name)))
    (when ty
      (list :composite (asql-type-fields ty)))))

(defun %domain-effective-check-fn (dom)
  "Return the single-domain check closure for DOM combining NOT NULL (23502)
and CHECK-FN (23514), or NIL if neither is set."
  (let ((nn (asql-domain-not-null dom))
        (cfn (asql-domain-check-fn dom))
        (dname (asql-domain-name dom)))
    (cond
      ((and nn cfn)
       (lambda (val)
         (when (sql-null-p val)
           (error 'sql-runtime-error :code "23502"
                  :message (format nil "domain ~A does not allow null values" dname)))
         (funcall cfn val)))
      (nn
       (lambda (val)
         (when (sql-null-p val)
           (error 'sql-runtime-error :code "23502"
                  :message (format nil "domain ~A does not allow null values" dname)))))
      (t cfn))))

(defun find-domain (db name)
  "Look up domain NAME in DB respecting PostgreSQL search order.
For unqualified names, pg_temp shadows public — including when pg_temp.<name>
is a composite type (do not fall through to public.<name>)."
  (with-type-catalog-lock
    (multiple-value-bind (skind key-lc) (%pg-parse-relation-schema-locked db name)
      (let ((mht (gethash db *db-domains*))
            (tht (gethash db *db-temp-domains*))
            (ttht (gethash db *db-temp-composite-types*)))
        (case skind
          (:unqualified
           (cond
             ((and ttht (gethash key-lc ttht)) nil)
             ((and tht (gethash key-lc tht)))
             ((and mht (gethash key-lc mht)))
             (t nil)))
          (:temp (and tht (gethash key-lc tht)))
          ((:main :user) (and mht (gethash key-lc mht)))
          (otherwise nil))))))

(defun resolve-domain-type (db type-name)
  "Resolve TYPE-NAME to `(:domain base-type check-fn)' for JSON/record helpers,
or NIL when TYPE-NAME is not a registered domain.
Follows pinned `asql-domain-base-dep' transitively across derived domains
(so later pg_temp shadowing cannot redirect a base domain) and composes
all NOT NULL / CHECK predicates from base domain to derived domain."
  (let ((dom (find-domain db type-name)))
    (when dom
      (let ((dmht (db-main-domains db nil))
            (dtht (db-temp-domains db nil))
            (visited (make-hash-table :test 'equal))
            (checks nil)
            (cur dom)
            (ultimate-base (asql-domain-base-type dom)))
        (loop while cur do
          (let ((key (list (asql-domain-schema cur)
                           (asql-domain-name cur)
                           (asql-domain-temp cur))))
            (when (gethash key visited) (return))
            (setf (gethash key visited) t))
          (setq ultimate-base (asql-domain-base-type cur))
          (let ((ef (%domain-effective-check-fn cur)))
            (when ef (push ef checks)))
          (let ((bd (asql-domain-base-dep cur)))
            (setq cur
                  (when (and bd (eq (first bd) :domain))
                    (let ((ht (if (third bd) dtht dmht)))
                      (and ht (gethash (second bd) ht)))))))
        (let ((composed-fn
                (cond
                  ((null checks) nil)
                  ((null (cdr checks)) (car checks))
                  (t (let ((fns checks)) ; base-to-derived order (pushed derived->base)
                       (lambda (val)
                         (dolist (fn fns)
                           (funcall fn val))))))))
          (list :domain ultimate-base composed-fn))))))

(defun %pg-resolve-type-or-domain-spec (db elem)
  "Resolve ELEM using PG search path across composite types and domains.
Returns `(VALUES kind key-lc temp-p)' where KIND is :COMPOSITE, :DOMAIN, or NIL."
  (with-type-catalog-lock
    (multiple-value-bind (skind key-lc) (%pg-parse-relation-schema-locked db elem)
      (let ((tmht (gethash db *db-composite-types*))
            (ttht (gethash db *db-temp-composite-types*))
            (dmht (gethash db *db-domains*))
            (dtht (gethash db *db-temp-domains*)))
        (case skind
          (:unqualified
           (cond ((and ttht (gethash key-lc ttht)) (values :composite key-lc t))
                 ((and dtht (gethash key-lc dtht)) (values :domain key-lc t))
                 ((and tmht (gethash key-lc tmht)) (values :composite key-lc nil))
                 ((and dmht (gethash key-lc dmht)) (values :domain key-lc nil))
                 (t (values nil nil nil))))
          (:temp
           (cond ((and ttht (gethash key-lc ttht)) (values :composite key-lc t))
                 ((and dtht (gethash key-lc dtht)) (values :domain key-lc t))
                 (t (values nil nil nil))))
          ((:main :user)
           (cond ((and tmht (gethash key-lc tmht)) (values :composite key-lc nil))
                 ((and dmht (gethash key-lc dmht)) (values :domain key-lc nil))
                 (t (values nil nil nil))))
          (otherwise (values nil nil nil)))))))

(defun %pg-type-ref-matches-p (raw target-lc target-temp-p owner-temp-p)
  "True when declared type RAW (possibly with trailing `[]') refers to
the composite type (TARGET-LC . TARGET-TEMP-P) from an owner in OWNER-TEMP-P."
  (when (stringp raw)
    (multiple-value-bind (elem arr-p) (%pg-strip-all-array-suffixes raw)
      (declare (ignore arr-p))
      (multiple-value-bind (skind local-lc raw-schema) (%pg-parse-type-name elem)
        (let ((dot (and (stringp target-lc) (position #\. target-lc))))
          (if dot
              (and (not target-temp-p)
                   (eq skind :unknown)
                   raw-schema
                   (string= raw-schema (subseq target-lc 0 dot))
                   (string= local-lc (subseq target-lc (1+ dot))))
              (when (string= local-lc target-lc)
                (case skind
                  (:temp target-temp-p)
                  (:main (not target-temp-p))
                  (:unqualified (eq owner-temp-p target-temp-p))
                  (otherwise nil)))))))))

(defun %pg-resolve-composite-dep-spec (db elem)
  "Resolve ELEM using PG search path to `(target-key-lc . target-temp-p)' if
it names an existing registered composite type, or NIL otherwise.
For unqualified names, a pg_temp domain shadows public.<name>."
  (with-type-catalog-lock
    (multiple-value-bind (skind key-lc) (%pg-parse-relation-schema-locked db elem)
      (let ((mht (gethash db *db-composite-types*))
            (tht (gethash db *db-temp-composite-types*))
            (dtht (gethash db *db-temp-domains*)))
        (case skind
          (:unqualified
           (cond ((and tht (gethash key-lc tht)) (cons key-lc t))
                 ((and dtht (gethash key-lc dtht)) nil)
                 ((and mht (gethash key-lc mht)) (cons key-lc nil))
                 (t nil)))
          (:temp (when (and tht (gethash key-lc tht)) (cons key-lc t)))
          ((:main :user) (when (and mht (gethash key-lc mht)) (cons key-lc nil)))
          (otherwise nil))))))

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
dependent composite types, dependent domains, and dependent table columns.
Returns (VALUES dep-type-specs dep-table-refs dep-dom-specs), where each element of
DEP-TABLE-REFS is `(table-key temp-p table-obj drop-col-names)'."
  (let ((dropped (make-hash-table :test 'equal))
        (dropped-doms (make-hash-table :test 'equal))
        (dep-types nil)
        (dep-doms nil)
        (queue (copy-list target-specs))
        (dom-queue nil)
        (mht (db-main-types db nil))
        (tht (db-temp-types db nil))
        (dmht (db-main-domains db nil))
        (dtht (db-temp-domains db nil)))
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
                ht)))
           (scan-type-ht-for-dom (ht owner-temp-p cur)
             (when ht
               (maphash
                (lambda (k ty)
                  (let ((spec (cons k owner-temp-p)))
                    (unless (gethash spec dropped)
                      (when (member cur (asql-type-domain-deps ty) :test #'equal)
                        (setf (gethash spec dropped) t)
                        (push spec dep-types)
                        (push spec queue)))))
                ht)))
           (scan-dom-ht (ht owner-temp-p cur-kind cur-lc cur-tp)
             (when ht
               (maphash
                (lambda (k dom)
                  (let ((spec (cons k owner-temp-p))
                        (bd (asql-domain-base-dep dom)))
                    (unless (gethash spec dropped-doms)
                      (when (and bd
                                 (eq (first bd) cur-kind)
                                 (string= (second bd) cur-lc)
                                 (eq (third bd) cur-tp))
                        (setf (gethash spec dropped-doms) t)
                        (push spec dep-doms)
                        (push spec dom-queue)))))
                ht))))
      (loop while (or queue dom-queue) do
        (if queue
            (let ((cur (pop queue)))
              (scan-type-ht mht nil cur)
              (scan-type-ht tht t cur)
              (scan-dom-ht dmht nil :composite (car cur) (cdr cur))
              (scan-dom-ht dtht t :composite (car cur) (cdr cur)))
            (let ((cur (pop dom-queue)))
              (scan-dom-ht dmht nil :domain (car cur) (cdr cur))
              (scan-dom-ht dtht t :domain (car cur) (cdr cur))
              (scan-type-ht-for-dom mht nil cur)
              (scan-type-ht-for-dom tht t cur)))))
    (let ((all-dropped (append (loop for s being the hash-keys of dropped collect s)
                               (loop for s being the hash-keys of dropped-doms collect s)))
          (dep-tables nil))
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
                                           all-dropped))
                            (push (colinfo-name ci) drop-cols))))
                      (when drop-cols
                        (push (list tkey owner-temp-p tbl (nreverse drop-cols))
                              dep-tables))))
                  ht))))
        (scan-tbl-ht (asql-db-tables db) nil)
        (scan-tbl-ht (asql-db-temp-tables db) t))
      (values (nreverse dep-types) (nreverse dep-tables) (nreverse dep-doms)))))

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
  (multiple-value-bind (skind key-lc local-lc raw-schema public-known-p)
      (%pg-parse-relation-schema-with-public-check db name temp)
    (when (eq skind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied to create \"pg_catalog.~A\"" local-lc)))
    (when (eq skind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-schema)))
    (when (not public-known-p)
      (error 'sql-runtime-error :code "3F000"
             :message "schema \"public\" does not exist"))
    (when (and temp (member skind '(:main :user) :test #'eq))
      (error 'sql-runtime-error :code "42601"
             :message "cannot create temporary type in non-temporary schema"))
    (when (= (length local-lc) 0)
      (error 'sql-runtime-error :code "42601"
             :message "type name must be non-empty"))
    (let* ((temp-p (or (eq skind :temp) (not (null temp))))
           (schema-name (cond (temp-p "pg_temp")
                              ((eq skind :user) raw-schema)
                              (t "public")))
           (store-key (if temp-p local-lc key-lc))
           (target-ht (if temp-p (db-temp-types db nil) (db-main-types db nil)))
           (dom-ht (if temp-p (db-temp-domains db nil) (db-main-domains db nil)))
           (tbl-ht (if temp-p (asql-db-temp-tables db) (asql-db-tables db)))
           (view-ht (if temp-p (asql-db-temp-views db) (asql-db-views db)))
           (existing (or (and target-ht (gethash store-key target-ht))
                         (and dom-ht (gethash store-key dom-ht))
                         (and tbl-ht (gethash store-key tbl-ht))
                         (and view-ht (gethash store-key view-ht)))))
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
            (dep-seen (make-hash-table :test 'equal))
            (resolved-domain-deps nil)
            (dom-dep-seen (make-hash-table :test 'equal)))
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
              (multiple-value-bind (rkind rlc rtp)
                  (%pg-resolve-type-or-domain-spec db elem)
                (let ((dep-spec (when (eq rkind :composite) (cons rlc rtp)))
                      (dom-spec (when (eq rkind :domain) (cons rlc rtp))))
                  (when (and (not arr-p)
                             (if rkind
                                 (and (eq rkind :composite)
                                      (string= rlc store-key)
                                      (eq rtp temp-p))
                                 (%pg-type-ref-matches-p elem store-key temp-p temp-p)))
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
                      (push dep-spec resolved-deps)))
                  (when dom-spec
                    (unless (gethash dom-spec dom-dep-seen)
                      (setf (gethash dom-spec dom-dep-seen) t)
                      (push dom-spec resolved-domain-deps))))))
            (push (cons cn ct) clean-fields)))
        (setq resolved-deps (nreverse resolved-deps)
              resolved-domain-deps (nreverse resolved-domain-deps))
        (when (%pg-type-has-cycle-p db store-key temp-p resolved-deps)
          (error 'sql-runtime-error :code "42P16"
                 :message (format nil "composite type ~A cannot be made a member of itself"
                                  local-lc)))
        (with-type-catalog-lock
          ;; Revalidate schema existence and collision checks atomically under
          ;; the lock so concurrent DROP SCHEMA / CREATE cannot race past them.
          (multiple-value-bind (cur-skind cur-key-lc cur-local-lc cur-raw-schema)
              (%pg-parse-relation-schema-locked db name)
            (declare (ignore cur-key-lc cur-local-lc))
            (when (eq cur-skind :unknown)
              (error 'sql-runtime-error :code "3F000"
                     :message (format nil "schema \"~A\" does not exist" cur-raw-schema)))
            (when (and (not temp-p)
                       (eq cur-skind :unqualified)
                       (not (%pg-schema-known-locked-p db "public")))
              (error 'sql-runtime-error :code "3F000"
                     :message "schema \"public\" does not exist")))
          (let* ((cat (if temp-p *db-temp-composite-types* *db-composite-types*))
                 (cur-ht (gethash db cat))
                 (cur-dom-ht (gethash db (if temp-p *db-temp-domains* *db-domains*)))
                 (cur-tbl-ht (if temp-p (asql-db-temp-tables db) (asql-db-tables db)))
                 (cur-view-ht (if temp-p (asql-db-temp-views db) (asql-db-views db)))
                 (cur-existing (or (and cur-ht (gethash store-key cur-ht))
                                   (and cur-dom-ht (gethash store-key cur-dom-ht))
                                   (and cur-tbl-ht (gethash store-key cur-tbl-ht))
                                   (and cur-view-ht (gethash store-key cur-view-ht)))))
            (when cur-existing
              (if if-not-exists
                  (return-from exec-create-type-composite
                    (make-exec-result :command-p t :tag "CREATE TYPE"))
                  (error 'sql-runtime-error :code "42710"
                         :message (format nil "type \"~A\" already exists" local-lc))))
            (let ((write-ht (or cur-ht
                                (setf (gethash db cat)
                                      (make-hash-table :test 'equal)))))
              (setf (gethash store-key write-ht)
                    (make-asql-type :name local-lc
                                    :schema schema-name
                                    :temp temp-p
                                    :fields (nreverse clean-fields)
                                    :deps resolved-deps
                                    :domain-deps resolved-domain-deps
                                    :kind :composite))))
          (unless temp-p
            (db-mark-schema-dirty db)))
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
      (multiple-value-bind (skind key-lc local-lc raw-schema)
          (%pg-parse-relation-schema db name)
        (cond
          ((= (length local-lc) 0)
           (error 'sql-runtime-error :code "42601"
                  :message "type name must be non-empty"))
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
                       (cond ((and tht (gethash key-lc tht)) :temp)
                             ((and mht (gethash key-lc mht)) :main)
                             (t nil)))
                      (:temp (when (and tht (gethash key-lc tht)) :temp))
                      ((:main :user) (when (and mht (gethash key-lc mht)) :main)))))
             (if (null found-temp-p)
                 (unless if-exists
                   (error 'sql-runtime-error :code "42704"
                          :message (format nil "type \"~A\" does not exist" key-lc)))
                 (let ((spec (cons key-lc (eq found-temp-p :temp))))
                   (unless (gethash spec seen)
                     (setf (gethash spec seen) t)
                     (push spec targets)))))))))
    (setq targets (nreverse targets))
    (when targets
      ;; Phase 2: check dependents across types, domains, and table columns.
      (multiple-value-bind (dep-types dep-table-refs dep-doms)
          (%pg-collect-type-dependents db targets)
        (when (and (not cascade) (or dep-types dep-doms dep-table-refs))
          (error 'sql-runtime-error :code "2BP01"
                 :message (format nil "cannot drop type ~A because other objects depend on it"
                                  (caar targets))))
        ;; Phase 3: apply drops atomically (restore catalogs & tables on error).
        (let ((mht (db-main-types db nil))
              (tht (db-temp-types db nil))
              (dmht (db-main-domains db nil))
              (dtht (db-temp-domains db nil))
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
                 (dolist (spec dep-doms)
                   (if (cdr spec)
                       (when dtht (remhash (car spec) dtht))
                       (when dmht
                         (remhash (car spec) dmht)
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

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL Domain Catalog (Wave 34 S137)
;;;; ---------------------------------------------------------------------------

(defun %pg-collect-domain-dependents (db target-dom-specs)
  "Given TARGET-DOM-SPECS (list of `(local-lc . temp-p)'), compute transitive
dependent domains, composite types, and table columns.
Returns (VALUES dep-dom-specs dep-type-specs dep-table-refs)."
  (let ((dropped-doms (make-hash-table :test 'equal))
        (dropped-types (make-hash-table :test 'equal))
        (dep-doms nil)
        (dep-types nil)
        (dom-queue (copy-list target-dom-specs))
        (type-queue nil)
        (dmht (db-main-domains db nil))
        (dtht (db-temp-domains db nil))
        (tmht (db-main-types db nil))
        (ttht (db-temp-types db nil)))
    (dolist (spec target-dom-specs)
      (setf (gethash spec dropped-doms) t))
    (flet ((scan-dom-ht (ht owner-temp-p cur-kind cur-lc cur-tp)
             (when ht
               (maphash
                (lambda (k dom)
                  (let ((spec (cons k owner-temp-p))
                        (bd (asql-domain-base-dep dom)))
                    (unless (gethash spec dropped-doms)
                      (when (and bd
                                 (eq (first bd) cur-kind)
                                 (string= (second bd) cur-lc)
                                 (eq (third bd) cur-tp))
                        (setf (gethash spec dropped-doms) t)
                        (push spec dep-doms)
                        (push spec dom-queue)))))
                ht)))
           (scan-type-ht-for-dom (ht owner-temp-p cur)
             (when ht
               (maphash
                (lambda (k ty)
                  (let ((spec (cons k owner-temp-p)))
                    (unless (gethash spec dropped-types)
                      (when (member cur (asql-type-domain-deps ty) :test #'equal)
                        (setf (gethash spec dropped-types) t)
                        (push spec dep-types)
                        (push spec type-queue)))))
                ht)))
           (scan-type-ht-for-type (ht owner-temp-p cur)
             (when ht
               (maphash
                (lambda (k ty)
                  (let ((spec (cons k owner-temp-p)))
                    (unless (gethash spec dropped-types)
                      (when (member cur (asql-type-deps ty) :test #'equal)
                        (setf (gethash spec dropped-types) t)
                        (push spec dep-types)
                        (push spec type-queue)))))
                ht))))
      (loop while (or dom-queue type-queue) do
        (if dom-queue
            (let ((cur (pop dom-queue)))
              (scan-dom-ht dmht nil :domain (car cur) (cdr cur))
              (scan-dom-ht dtht t :domain (car cur) (cdr cur))
              (scan-type-ht-for-dom tmht nil cur)
              (scan-type-ht-for-dom ttht t cur))
            (let ((cur (pop type-queue)))
              (scan-dom-ht dmht nil :composite (car cur) (cdr cur))
              (scan-dom-ht dtht t :composite (car cur) (cdr cur))
              (scan-type-ht-for-type tmht nil cur)
              (scan-type-ht-for-type ttht t cur)))))
    (let ((all-dropped (append (loop for s being the hash-keys of dropped-doms collect s)
                               (loop for s being the hash-keys of dropped-types collect s)))
          (dep-tables nil))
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
                                           all-dropped))
                            (push (colinfo-name ci) drop-cols))))
                      (when drop-cols
                        (push (list tkey owner-temp-p tbl (nreverse drop-cols))
                              dep-tables))))
                  ht))))
        (scan-tbl-ht (asql-db-tables db) nil)
        (scan-tbl-ht (asql-db-temp-tables db) t))
      (values (nreverse dep-doms) (nreverse dep-types) (nreverse dep-tables)))))

(defun %domain-ast-check-p (ck)
  "True when CK is a parsed SQL AST expression node rather than legacy metadata."
  (and ck (fboundp 'asql.sql::expr-node-p) (funcall 'asql.sql::expr-node-p ck)))

(defun %resolve-domain-composite-fields (db base-dep)
  "Follow BASE-DEP transitively through domains and return the underlying
composite type's field alist ((name . type) ...), or NIL if not composite."
  (with-type-catalog-lock
    (let ((dmht (gethash db *db-domains*))
          (dtht (gethash db *db-temp-domains*))
          (tmht (gethash db *db-composite-types*))
          (ttht (gethash db *db-temp-composite-types*))
          (visited (make-hash-table :test 'equal))
          (cur base-dep))
      (loop while cur do
        (let ((kind (first cur))
              (local-lc (second cur))
              (temp-p (third cur)))
          (cond
            ((eq kind :composite)
             (let* ((ht (if temp-p ttht tmht))
                    (ty (and ht (gethash local-lc ht))))
               (return (and ty (asql-type-fields ty)))))
            ((eq kind :domain)
             (let ((key (cons local-lc temp-p)))
               (when (gethash key visited) (return nil))
               (setf (gethash key visited) t)
               (let* ((ht (if temp-p dtht dmht))
                      (d (and ht (gethash local-lc ht))))
                 (setq cur (and d (asql-domain-base-dep d))))))
            (t (return nil))))))))

(defun %domain-coerce-composite-values (fields val)
  "Extract a vector of coerced field values matching composite FIELDS from VAL.
VAL may be a PG composite literal string, a sequence/vector, or SQL NULL."
  (let* ((n (length fields))
         (out (make-array n :initial-element +sql-null+))
         (raw-elems
           (cond
             ((sql-null-p val) nil)
             ((stringp val)
              (when (fboundp '%pg-json-parse-composite-literal)
                (funcall '%pg-json-parse-composite-literal val)))
             ((and (vectorp val) (not (sql-blob-p val)))
              (coerce val 'list))
             ((listp val) val)
             (t nil))))
    (loop for i from 0 below n
          for f in fields
          for raw = (if raw-elems (pop raw-elems) nil)
          do (setf (aref out i)
                   (cond
                     ((or (null raw) (sql-null-p raw)) +sql-null+)
                     ((and (stringp raw) (fboundp '%pg-json-coerce-scalar-text))
                      (let ((ftype (cdr f)))
                        (if (and (stringp ftype) (> (length ftype) 0))
                            (funcall '%pg-json-coerce-scalar-text raw ftype)
                            raw)))
                     (t raw))))
    out))

(defun %domain-compile-check-fn (db local-lc base-dep checks)
  "Compile declarative AST CHECK constraints on domain LOCAL-LC into a
`(lambda (val) ...)' predicate signaling SQLSTATE 23514 on violation, or NIL
when CHECKS contains no AST expressions."
  (let ((ast-checks (remove-if-not #'%domain-ast-check-p checks)))
    (when ast-checks
      (let* ((comp-fields (%resolve-domain-composite-fields db base-dep))
             (comp-names (when comp-fields
                           (map 'vector (lambda (f) (string-downcase (car f)))
                                comp-fields))))
        (lambda (val)
          (let* ((groups
                   (if comp-fields
                       (let ((fvals (%domain-coerce-composite-values comp-fields val)))
                         (list (make-colgroup :alias "value"
                                              :names comp-names
                                              :values fvals)
                               (make-colgroup :alias nil
                                              :names #("value")
                                              :values (vector val))))
                       (list (make-colgroup :alias nil
                                            :names #("value")
                                            :values (vector val)))))
                 (ec (make-ectx :frame (make-rowframe :groups groups)
                                :db db)))
            (dolist (ck ast-checks)
              (let ((v (eval-expr ck ec)))
                (when (and (not (sql-null-p v)) (not (sql-truthy-p v)))
                  (error 'sql-runtime-error :code "23514"
                         :message (format nil
                                          "value for domain ~A violates check constraint \"~A_check\""
                                          local-lc local-lc)))))))))))

(defun exec-create-domain (db name base-type &key temp if-not-exists not-null
                                              default default-text checks check-fn)
  "Create a PostgreSQL domain:
`CREATE [TEMP] DOMAIN [IF NOT EXISTS] name AS base_type [NOT NULL] [DEFAULT ...] [CHECK ...]'."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE DOMAIN is only supported in PostgreSQL dialect"))
  (multiple-value-bind (skind key-lc local-lc raw-schema public-known-p)
      (%pg-parse-relation-schema-with-public-check db name temp)
    (when (eq skind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied to create \"pg_catalog.~A\"" local-lc)))
    (when (eq skind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-schema)))
    (when (not public-known-p)
      (error 'sql-runtime-error :code "3F000"
             :message "schema \"public\" does not exist"))
    (when (and temp (member skind '(:main :user) :test #'eq))
      (error 'sql-runtime-error :code "42601"
             :message "cannot create temporary domain in non-temporary schema"))
    (when (= (length local-lc) 0)
      (error 'sql-runtime-error :code "42601"
             :message "domain name must be non-empty"))
    (let* ((temp-p (or (eq skind :temp) (not (null temp))))
           (schema-name (cond (temp-p "pg_temp")
                              ((eq skind :user) raw-schema)
                              (t "public")))
           (store-key (if temp-p local-lc key-lc))
           (target-ht (if temp-p (db-temp-domains db nil) (db-main-domains db nil)))
           (type-ht (if temp-p (db-temp-types db nil) (db-main-types db nil)))
           (tbl-ht (if temp-p (asql-db-temp-tables db) (asql-db-tables db)))
           (view-ht (if temp-p (asql-db-temp-views db) (asql-db-views db)))
           (existing (or (and target-ht (gethash store-key target-ht))
                         (and type-ht (gethash store-key type-ht))
                         (and tbl-ht (gethash store-key tbl-ht))
                         (and view-ht (gethash store-key view-ht)))))
      (when existing
        (if if-not-exists
            (return-from exec-create-domain
              (make-exec-result :command-p t :tag "CREATE DOMAIN"))
            (error 'sql-runtime-error :code "42710"
                   :message (format nil "type \"~A\" already exists" local-lc))))
      ;; Validate base type before mutating catalog (atomic on error).
      (unless (and (stringp base-type) (> (length (pg-trim-ws base-type)) 0))
        (error 'sql-runtime-error :code "42704"
               :message (format nil "type \"~A\" does not exist"
                                (if (stringp base-type)
                                    (string-downcase (pg-trim-ws base-type))
                                    ""))))
      (let ((ct (pg-trim-ws base-type))
            (base-dep nil))
        (multiple-value-bind (elem arr-p) (%pg-strip-all-array-suffixes ct)
          (let ((alias-ct (and (not arr-p)
                               (%pg-normalize-underscore-array-type elem))))
            (when alias-ct
              (setq ct alias-ct)
              (multiple-value-setq (elem arr-p)
                (%pg-strip-all-array-suffixes ct))))
          (multiple-value-bind (rkind rlc rtp)
              (%pg-resolve-type-or-domain-spec db elem)
            (when rkind
              (setq base-dep (list rkind rlc rtp))))
          (unless (%pg-valid-array-elem-type-p db elem)
            (error 'sql-runtime-error :code "42704"
                   :message (format nil "type \"~A\" does not exist"
                                    (string-downcase ct)))))
        (let ((effective-check-fn
                (or check-fn
                    (and checks
                         (%domain-compile-check-fn db local-lc base-dep checks)))))
          (with-type-catalog-lock
            ;; Revalidate schema existence and collision checks atomically under
            ;; the lock so concurrent DROP SCHEMA / CREATE cannot race past them.
            (multiple-value-bind (cur-skind cur-key-lc cur-local-lc cur-raw-schema)
                (%pg-parse-relation-schema-locked db name)
              (declare (ignore cur-key-lc cur-local-lc))
              (when (eq cur-skind :unknown)
                (error 'sql-runtime-error :code "3F000"
                       :message (format nil "schema \"~A\" does not exist" cur-raw-schema)))
              (when (and (not temp-p)
                         (eq cur-skind :unqualified)
                         (not (%pg-schema-known-locked-p db "public")))
                (error 'sql-runtime-error :code "3F000"
                       :message "schema \"public\" does not exist")))
            (let* ((cat (if temp-p *db-temp-domains* *db-domains*))
                   (cur-ht (gethash db cat))
                   (cur-type-ht (gethash db (if temp-p *db-temp-composite-types* *db-composite-types*)))
                   (cur-tbl-ht (if temp-p (asql-db-temp-tables db) (asql-db-tables db)))
                   (cur-view-ht (if temp-p (asql-db-temp-views db) (asql-db-views db)))
                   (cur-existing (or (and cur-ht (gethash store-key cur-ht))
                                     (and cur-type-ht (gethash store-key cur-type-ht))
                                     (and cur-tbl-ht (gethash store-key cur-tbl-ht))
                                     (and cur-view-ht (gethash store-key cur-view-ht)))))
              (when cur-existing
                (if if-not-exists
                    (return-from exec-create-domain
                      (make-exec-result :command-p t :tag "CREATE DOMAIN"))
                    (error 'sql-runtime-error :code "42710"
                           :message (format nil "type \"~A\" already exists" local-lc))))
              (let ((write-ht (or cur-ht
                                  (setf (gethash db cat)
                                        (make-hash-table :test 'equal)))))
                (setf (gethash store-key write-ht)
                      (make-asql-domain :name local-lc
                                        :schema schema-name
                                        :temp temp-p
                                        :base-type ct
                                        :base-dep base-dep
                                        :not-null (not (null not-null))
                                        :default default
                                        :default-text default-text
                                        :checks checks
                                        :check-fn effective-check-fn))))
            (unless temp-p
              (db-mark-schema-dirty db)))
          (make-exec-result :command-p t :tag "CREATE DOMAIN"))))))

(defun exec-drop-domains-multi (db names &key if-exists cascade)
  "Drop one or more PostgreSQL domains atomically:
`DROP DOMAIN [IF EXISTS] name1, name2, ... [CASCADE | RESTRICT]'."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP DOMAIN is only supported in PostgreSQL dialect"))
  (let ((targets nil)
        (seen (make-hash-table :test 'equal)))
    ;; Phase 1: validate every target name before mutating anything.
    (dolist (name names)
      (multiple-value-bind (skind key-lc local-lc raw-schema)
          (%pg-parse-relation-schema db name)
        (cond
          ((= (length local-lc) 0)
           (error 'sql-runtime-error :code "42601"
                  :message "domain name must be non-empty"))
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
           (multiple-value-bind (rkind rlc rtp)
               (%pg-resolve-type-or-domain-spec db name)
             (cond
               ((eq rkind :domain)
                (let ((spec (cons rlc rtp)))
                  (unless (gethash spec seen)
                    (setf (gethash spec seen) t)
                    (push spec targets))))
               ((eq rkind :composite)
                (error 'sql-runtime-error :code "42809"
                       :message (format nil "\"~A\" is not a domain" rlc)))
               (t
                (unless if-exists
                  (error 'sql-runtime-error :code "42704"
                         :message (format nil "type \"~A\" does not exist" key-lc))))))))))
    (setq targets (nreverse targets))
    (when targets
      ;; Phase 2: check dependents across domains, composite types, and table columns.
      (multiple-value-bind (dep-doms dep-types dep-table-refs)
          (%pg-collect-domain-dependents db targets)
        (when (and (not cascade) (or dep-doms dep-types dep-table-refs))
          (error 'sql-runtime-error :code "2BP01"
                 :message (format nil "cannot drop domain ~A because other objects depend on it"
                                  (caar targets))))
        ;; Phase 3: apply drops atomically under a single catalog lock
        ;; so no concurrent CREATE can interleave between snapshot, remhash,
        ;; dependent-table mutations, dirty-marking, and rollback restore.
        (let ((dmht (db-main-domains db nil))
              (dtht (db-temp-domains db nil))
              (tmht (db-main-types db nil))
              (ttht (db-temp-types db nil)))
          (with-type-catalog-lock
            (let ((type-snap (%type-catalog-snapshot-locked db))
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
                     (dolist (spec (append targets dep-doms))
                       (if (cdr spec)
                           (when dtht (remhash (car spec) dtht))
                           (when dmht
                             (remhash (car spec) dmht)
                             (setq main-dirty t))))
                     (dolist (spec dep-types)
                       (if (cdr spec)
                           (when ttht (remhash (car spec) ttht))
                           (when tmht
                             (remhash (car spec) tmht)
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
                  (%type-catalog-restore-locked db type-snap)
                  (dolist (ts tbl-snaps)
                    (destructuring-bind (tbl cols cache chash ucache rows) ts
                      (setf (asql-table-columns tbl) cols
                            (asql-table-col-names-cache tbl) cache
                            (asql-table-col-hash tbl) chash
                            (asql-table-unique-cache tbl) ucache
                            (asql-table-rows tbl) rows))))))))))
    (make-exec-result :command-p t :tag "DROP DOMAIN")))

(defun exec-drop-domain (db name &key if-exists cascade)
  "Drop a single PostgreSQL domain: `DROP DOMAIN [IF EXISTS] name [CASCADE | RESTRICT]'."
  (exec-drop-domains-multi db (list name) :if-exists if-exists :cascade cascade))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL Declarative Partitioning Catalog (Wave 36 S151)
;;;; ---------------------------------------------------------------------------

(defun %pg-lookup-part-table-locked (db name)
  "Resolve relation NAME for declarative partitioning respecting PG search order.
Caller holds *DB-TYPE-CATALOG-LOCK*.
Returns (VALUES table-obj temp-p key-lc skind)."
  (multiple-value-bind (skind key-lc local-lc raw-schema)
      (%pg-parse-relation-schema-locked db name)
    (declare (ignore local-lc raw-schema))
    (let ((tht (asql-db-temp-tables db))
          (mht (asql-db-tables db)))
      (case skind
        (:unqualified
         (let ((ttbl (and tht (gethash key-lc tht))))
           (if ttbl
               (values ttbl t key-lc skind)
               (values (and mht (gethash key-lc mht)) nil key-lc skind))))
        (:temp
         (values (and tht (gethash key-lc tht)) t key-lc skind))
        ((:main :user)
         (values (and mht (gethash key-lc mht)) nil key-lc skind))
        (otherwise
         (values nil nil key-lc skind))))))

(defun %pg-lookup-part-table (db name)
  "Resolve relation NAME for declarative partitioning respecting PG search order.
Returns (VALUES table-obj temp-p key-lc skind)."
  (with-type-catalog-lock
    (%pg-lookup-part-table-locked db name)))

(defun %pg-range-elem-compare (a b)
  "Compare two range partition bound elements, supporting :MINVALUE and :MAXVALUE."
  (cond
    ((and (eq a :minvalue) (eq b :minvalue)) 0)
    ((eq a :minvalue) -1)
    ((eq b :minvalue) 1)
    ((and (eq a :maxvalue) (eq b :maxvalue)) 0)
    ((eq a :maxvalue) 1)
    ((eq b :maxvalue) -1)
    (t (sql-value-compare a b))))

(defun %pg-range-tuple-compare (ta tb)
  "Lexicographically compare two equal-length range partition bound tuples."
  (loop for a in ta
        for b in tb
        for cmp = (%pg-range-elem-compare a b)
        when (/= cmp 0) do (return cmp)
        finally (return 0)))

(defun %pg-partition-hash-value (key-vals)
  "Compute a deterministic non-negative integer hash for partition KEY-VALS.
SQL NULL elements are skipped so an all-NULL key hashes to seed 0 (remainder 0).
Numerically equal integers and floats share the same canonical hash."
  (let ((h 0))
    (flet ((mix-byte (b)
             (setq h (logand (* (logxor (logand (+ h 2166136261) #x7fffffff)
                                        (logand b #xff))
                                16777619)
                             #x7fffffff)))
           (mix-int (n)
             (let ((x (if (< n 0) (- (logxor n -1) -1) n)))
               (setq h (logand (+ (* (logand (+ h 17) #x7fffffff) 1315423911)
                                  (logand x #x3fffffff))
                               #x7fffffff)))))
      (dolist (v key-vals h)
        (cond
          ((sql-null-p v) nil)
          ((or (integerp v) (floatp v))
           (let ((k (sql-value-key v)))
             (cond
               ((integerp k) (mix-byte 1) (mix-int k))
               (t (mix-byte 2) (mix-int (sxhash k))))))
          ((stringp v)
           (mix-byte 3)
           (dotimes (i (length v))
             (mix-byte (char-code (char v i)))))
          ((sql-blob-p v)
           (mix-byte 4)
           (dotimes (i (length v))
             (mix-byte (aref v i))))
          (t
           (mix-byte 5)
           (mix-int (sxhash v))))))))

(defun %pg-row-key-indices (tbl key-cols)
  "Return list of column indices in TBL matching KEY-COLS (lowercased)."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols)))
    (mapcar (lambda (kc)
              (let ((idx nil))
                (dotimes (i n)
                  (when (string-equal (colinfo-name (aref cols i)) kc)
                    (setq idx i)
                    (return)))
                (unless idx
                  (error 'sql-runtime-error :code "42703"
                         :message (format nil "column \"~A\" named in key does not exist" kc)))
                idx))
            key-cols)))

(defun %pg-extract-key-vals (tbl key-cols row)
  "Extract partition key values from ROW (either a table row vector or a list
of already-extracted key values)."
  (cond
    ((vectorp row)
     (mapcar (lambda (idx)
               (when (>= idx (length row))
                 (error 'sql-runtime-error :code "22023"
                        :message "row vector shorter than partition key column index"))
               (aref row idx))
             (%pg-row-key-indices tbl key-cols)))
    ((listp row)
     (unless (= (length row) (length key-cols))
       (error 'sql-runtime-error :code "22023"
              :message (format nil "expected ~D partition key value(s), got ~D"
                               (length key-cols) (length row))))
     row)
    (t
     (error 'sql-runtime-error :code "22023"
            :message "partition row must be a vector or list of key values"))))

(defun %pg-partition-bound-matches-vals-p (bound key-vals)
  "Return T if KEY-VALS (a list of length equal to key-cols) matches BOUND.
Returns NIL for :DEFAULT bounds (handled as fallback)."
  (case (asql-partition-bound-kind bound)
    (:values
     (let ((v (first key-vals)))
       (not (null (some (lambda (bv) (sql-null-equal-p v bv))
                        (asql-partition-bound-values bound))))))
    (:range
     (and (not (some #'sql-null-p key-vals))
          (>= (%pg-range-tuple-compare key-vals (asql-partition-bound-from bound)) 0)
          (< (%pg-range-tuple-compare key-vals (asql-partition-bound-to bound)) 0)))
    (:hash
     (let ((m (asql-partition-bound-modulus bound))
           (r (asql-partition-bound-remainder bound)))
       (= (mod (%pg-partition-hash-value key-vals) m) r)))
    (otherwise nil)))

(defun %pg-partition-bounds-overlap-p (b1 b2)
  "Return T if two partition bounds B1 and B2 overlap."
  (let ((k1 (asql-partition-bound-kind b1))
        (k2 (asql-partition-bound-kind b2)))
    (cond
      ((and (eq k1 :default) (eq k2 :default)) t)
      ((or (eq k1 :default) (eq k2 :default)) nil)
      ((and (eq k1 :values) (eq k2 :values))
       (not (null (some (lambda (v1)
                          (some (lambda (v2) (sql-null-equal-p v1 v2))
                                (asql-partition-bound-values b2)))
                        (asql-partition-bound-values b1)))))
      ((and (eq k1 :range) (eq k2 :range))
       (and (< (%pg-range-tuple-compare (asql-partition-bound-from b1)
                                        (asql-partition-bound-to b2))
               0)
            (< (%pg-range-tuple-compare (asql-partition-bound-from b2)
                                        (asql-partition-bound-to b1))
               0)))
      ((and (eq k1 :hash) (eq k2 :hash))
       (let* ((m1 (asql-partition-bound-modulus b1))
              (r1 (asql-partition-bound-remainder b1))
              (m2 (asql-partition-bound-modulus b2))
              (r2 (asql-partition-bound-remainder b2))
              (g (gcd m1 m2)))
         (= (rem (- r1 r2) g) 0)))
      (t nil))))

(defun %pg-normalize-col-type-for-part (ci)
  (if (and (colinfo-type-given ci) (stringp (colinfo-type ci)))
      (string-downcase (pg-trim-ws (colinfo-type ci)))
      ""))

(defun %pg-check-partition-columns-compatible (parent-tbl child-tbl parent-name child-name)
  "Validate that CHILD-TBL has the same columns, compatible types, and compatible
NOT NULL constraints as PARENT-TBL."
  (let* ((pcols (asql-table-columns parent-tbl))
         (ccols (asql-table-columns child-tbl))
         (pn (length pcols))
         (cn (length ccols)))
    (unless (= pn cn)
      (error 'sql-runtime-error :code "42804"
             :message (format nil "child table \"~A\" has different number of columns than parent table \"~A\""
                              child-name parent-name)))
    (dotimes (i pn)
      (let* ((pc (aref pcols i))
             (pname (colinfo-name pc))
             (cc nil))
        (dotimes (j cn)
          (when (string-equal (colinfo-name (aref ccols j)) pname)
            (setq cc (aref ccols j))
            (return)))
        (unless cc
          (error 'sql-runtime-error :code "42804"
                 :message (format nil "child table \"~A\" is missing column \"~A\""
                                  child-name pname)))
        (let ((pt (%pg-normalize-col-type-for-part pc))
              (ct (%pg-normalize-col-type-for-part cc)))
          (unless (string= pt ct)
            (error 'sql-runtime-error :code "42804"
                   :message (format nil "child table \"~A\" has different type for column \"~A\" (expected ~A, got ~A)"
                                    child-name pname pt ct))))
        (when (and (colinfo-not-null pc) (not (colinfo-not-null cc)))
          (error 'sql-runtime-error :code "42P17"
                 :message (format nil "column \"~A\" in child table \"~A\" must be marked NOT NULL"
                                  pname child-name)))))))

(defun %pg-validate-range-sentinels (tuple child-name)
  "Enforce PG's rule that once :MINVALUE or :MAXVALUE appears in a multi-column
RANGE bound tuple, all subsequent elements must repeat that same sentinel."
  (let ((sentinel nil))
    (dolist (elem tuple)
      (cond
        ((null sentinel)
         (when (or (eq elem :minvalue) (eq elem :maxvalue))
           (setq sentinel elem)))
        ((not (eq elem sentinel))
         (error 'sql-runtime-error :code "42P17"
                :message (format nil "range bound cannot contain ~S after ~S in partition \"~A\""
                                 elem sentinel child-name)))))))

(defun %pg-validate-partition-bound (pdef bound child-name)
  "Validate BOUND kind and shape against parent partition definition PDEF."
  (let ((strategy (asql-partition-def-strategy pdef))
        (nkeys (length (asql-partition-def-key-cols pdef)))
        (kind (asql-partition-bound-kind bound)))
    (cond
      ((eq kind :default)
       (when (eq strategy :hash)
         (error 'sql-runtime-error :code "42P17"
                :message "a hash-partitioned table may not have a default partition")))
      ((and (eq strategy :list) (eq kind :values))
       (when (null (asql-partition-bound-values bound))
         (error 'sql-runtime-error :code "42P17"
                :message (format nil "LIST partition \"~A\" requires at least one value" child-name))))
      ((and (eq strategy :range) (eq kind :range))
       (let ((from (asql-partition-bound-from bound))
             (to (asql-partition-bound-to bound)))
         (unless (and (listp from) (= (length from) nkeys)
                      (listp to) (= (length to) nkeys))
           (error 'sql-runtime-error :code "42P17"
                  :message (format nil "RANGE partition \"~A\" bound arity must match key column count ~D"
                                   child-name nkeys)))
         (when (or (some #'sql-null-p from) (some #'sql-null-p to))
           (error 'sql-runtime-error :code "42P17"
                  :message (format nil "cannot specify NULL in range bound of partition \"~A\""
                                   child-name)))
         (%pg-validate-range-sentinels from child-name)
         (%pg-validate-range-sentinels to child-name)
         (unless (< (%pg-range-tuple-compare from to) 0)
           (error 'sql-runtime-error :code "42P17"
                  :message (format nil "empty range bound specified for partition \"~A\""
                                   child-name)))))
      ((and (eq strategy :hash) (eq kind :hash))
       (let ((m (asql-partition-bound-modulus bound))
             (r (asql-partition-bound-remainder bound)))
         (unless (and (integerp m) (>= m 1))
           (error 'sql-runtime-error :code "42P17"
                  :message (format nil "modulus for hash partition \"~A\" must be an integer >= 1"
                                   child-name)))
         (unless (and (integerp r) (>= r 0) (< r m))
           (error 'sql-runtime-error :code "42P17"
                  :message (format nil "remainder for hash partition \"~A\" must satisfy 0 <= remainder < modulus"
                                   child-name)))))
      (t
       (error 'sql-runtime-error :code "42P17"
              :message (format nil "invalid bound specification ~S for ~A partition \"~A\""
                               kind strategy child-name))))))

(defun %pg-copy-partition-bound (bound &optional child child-temp-p parent)
  (make-asql-partition-bound
   :child (or child (asql-partition-bound-child bound))
   :child-temp-p (if child
                     (not (null child-temp-p))
                     (not (null (asql-partition-bound-child-temp-p bound))))
   :parent (or parent (asql-partition-bound-parent bound))
   :kind (asql-partition-bound-kind bound)
   :values (copy-list (asql-partition-bound-values bound))
   :from (copy-list (asql-partition-bound-from bound))
   :to (copy-list (asql-partition-bound-to bound))
   :modulus (asql-partition-bound-modulus bound)
   :remainder (asql-partition-bound-remainder bound)))

(defun %pg-find-partition-def-locked (db parent)
  "Resolve PARENT partition definition while holding *DB-TYPE-CATALOG-LOCK*.
For unqualified names, an unpartitioned pg_temp table shadows public and
prevents falling through to *DB-PARTITIONS*.
Returns (VALUES pdef temp-p key-lc)."
  (multiple-value-bind (skind key-lc) (%pg-parse-relation-schema-locked db parent)
    (let ((mht (gethash db *db-partitions*))
          (tht (gethash db *db-temp-partitions*))
          (ttbl-ht (asql-db-temp-tables db)))
      (case skind
        (:unqualified
         (cond
           ((and tht (gethash key-lc tht))
            (values (gethash key-lc tht) t key-lc))
           ((and ttbl-ht (gethash key-lc ttbl-ht))
            (values nil nil key-lc))
           ((and mht (gethash key-lc mht))
            (values (gethash key-lc mht) nil key-lc))
           (t (values nil nil key-lc))))
        (:temp
         (if (and tht (gethash key-lc tht))
             (values (gethash key-lc tht) t key-lc)
             (values nil nil key-lc)))
        ((:main :user)
         (if (and mht (gethash key-lc mht))
             (values (gethash key-lc mht) nil key-lc)
             (values nil nil key-lc)))
        (otherwise (values nil nil key-lc))))))

(defun %pg-find-child-owner-locked (db child-lc child-temp-p)
  "Scan both partition catalogs for any parent that currently owns
(CHILD-LC . CHILD-TEMP-P). Returns (VALUES parent-lc parent-temp-p) or NIL."
  (flet ((scan-ht (ht parent-temp-p)
           (when ht
             (maphash (lambda (plc pdef)
                        (when (some (lambda (b)
                                      (and (string= (asql-partition-bound-child b) child-lc)
                                           (eq (not (null (asql-partition-bound-child-temp-p b)))
                                               (not (null child-temp-p)))))
                                    (asql-partition-def-children pdef))
                          (return-from %pg-find-child-owner-locked
                            (values plc parent-temp-p))))
                      ht))))
    (scan-ht (gethash db *db-partitions*) nil)
    (scan-ht (gethash db *db-temp-partitions*) t)
    nil))

(defun %pg-collect-partition-rows-locked (db rel-lc rel-temp-p &optional visited)
  "Recursively collect (table-obj . row) pairs from (REL-LC . REL-TEMP-P) and
all descendant partitions in the partition catalogs. Caller holds
*DB-TYPE-CATALOG-LOCK*."
  (let* ((seen (or visited (make-hash-table :test 'equal)))
         (tp (not (null rel-temp-p)))
         (key (cons rel-lc tp)))
    (when (gethash key seen)
      (return-from %pg-collect-partition-rows-locked nil))
    (setf (gethash key seen) t)
    (let* ((ht (if tp (asql-db-temp-tables db) (asql-db-tables db)))
           (tbl (and ht (gethash rel-lc ht)))
           (acc nil))
      (when tbl
        (dolist (row (asql-table-rows tbl))
          (push (cons tbl row) acc)))
      (let* ((cat (gethash db (if tp *db-temp-partitions* *db-partitions*)))
             (sub-pdef (and cat (gethash rel-lc cat))))
        (when sub-pdef
          (dolist (cb (asql-partition-def-children sub-pdef))
            (setq acc (nconc (%pg-collect-partition-rows-locked
                              db
                              (asql-partition-bound-child cb)
                              (asql-partition-bound-child-temp-p cb)
                              seen)
                             acc)))))
      acc)))

(defun %pg-partition-ancestor-p-locked (db target-lc target-temp-p start-lc start-temp-p)
  "True when (TARGET-LC . TARGET-TEMP-P) equals or is an ancestor of
(START-LC . START-TEMP-P) in the partition catalogs."
  (let ((visited (make-hash-table :test 'equal))
        (cur-lc start-lc)
        (cur-tp (not (null start-temp-p))))
    (loop while cur-lc do
      (when (and (string= cur-lc target-lc) (eq cur-tp (not (null target-temp-p))))
        (return-from %pg-partition-ancestor-p-locked t))
      (let ((key (cons cur-lc cur-tp)))
        (when (gethash key visited) (return))
        (setf (gethash key visited) t))
      (multiple-value-bind (owner-lc owner-tp)
          (%pg-find-child-owner-locked db cur-lc cur-tp)
        (setq cur-lc owner-lc
              cur-tp (not (null owner-tp)))))
    nil))

(defun find-partition-def (db parent)
  "Look up declarative partition definition for PARENT in DB respecting
PostgreSQL search order (pg_temp shadows public for unqualified names,
including unpartitioned TEMP tables)."
  (with-type-catalog-lock
    (values (%pg-find-partition-def-locked db parent))))

(defun register-partitioned-table (db parent strategy key-cols &key temp)
  "Register an existing table PARENT as declaratively partitioned in DB.
STRATEGY is :RANGE, :LIST, or :HASH; KEY-COLS is a non-empty list of column names."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "declarative partitioning is only supported in PostgreSQL dialect"))
  (multiple-value-bind (skind key-lc local-lc raw-schema)
      (%pg-parse-relation-schema db parent)
    (declare (ignore key-lc))
    (when (eq skind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied for schema \"pg_catalog\" (~A)" local-lc)))
    (when (eq skind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-schema)))
    (when (and temp (member skind '(:main :user) :test #'eq))
      (error 'sql-runtime-error :code "42601"
             :message "cannot create temporary partitioned table in non-temporary schema"))
    (unless (member strategy '(:range :list :hash) :test #'eq)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "unrecognized partitioning strategy ~S" strategy)))
    (unless (and (listp key-cols) (> (length key-cols) 0)
                 (every (lambda (c) (and (stringp c) (> (length (pg-trim-ws c)) 0)))
                        key-cols))
      (error 'sql-runtime-error :code "42601"
             :message "partition key must contain at least one column name"))
    (let ((clean-keys (mapcar (lambda (c) (string-downcase (pg-trim-ws c))) key-cols)))
      (when (and (eq strategy :list) (/= (length clean-keys) 1))
        (error 'sql-runtime-error :code "42601"
               :message "cannot use \"list\" partition strategy with more than one column"))
      (let ((lookup-name (if (and temp (eq skind :unqualified))
                             (concatenate 'string "pg_temp." local-lc)
                             parent)))
        (multiple-value-bind (tbl tbl-temp-p tbl-lc) (%pg-lookup-part-table db lookup-name)
          (unless tbl
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "relation \"~A\" does not exist" local-lc)))
          (when (and (or (eq skind :temp) temp) (not tbl-temp-p))
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "relation \"~A\" does not exist" local-lc)))
          (%pg-row-key-indices tbl clean-keys)
          (let ((temp-p (not (null tbl-temp-p))))
            (with-type-catalog-lock
              (let* ((catalog (if temp-p *db-temp-partitions* *db-partitions*))
                     (target-ht (or (gethash db catalog)
                                    (setf (gethash db catalog)
                                          (make-hash-table :test 'equal)))))
                (when (gethash tbl-lc target-ht)
                  (error 'sql-runtime-error :code "42P17"
                         :message (format nil "relation \"~A\" is already partitioned" tbl-lc)))
                (let ((pdef (make-asql-partition-def :parent tbl-lc
                                                     :strategy strategy
                                                     :key-cols clean-keys
                                                     :children nil)))
                  (setf (gethash tbl-lc target-ht) pdef)
                  (unless temp-p
                    (db-mark-schema-dirty db))
                  pdef)))))))))

(defun %exec-attach-partition-locked (db parent child bound)
  "Locked body of EXEC-ATTACH-PARTITION. Caller must hold *DB-TYPE-CATALOG-LOCK*."
  (multiple-value-bind (pdef parent-temp-p pl-lc)
      (%pg-find-partition-def-locked db parent)
    (unless pdef
      (error 'sql-runtime-error :code "42P17"
             :message (format nil "\"~A\" is not partitioned" pl-lc)))
    (let ((target-ht (gethash db (if parent-temp-p *db-temp-partitions* *db-partitions*)))
          (pht (if parent-temp-p (asql-db-temp-tables db) (asql-db-tables db))))
      (let ((ptbl (and pht (gethash pl-lc pht))))
        (unless ptbl
          (error 'sql-runtime-error :code "42P01"
                 :message (format nil "relation \"~A\" does not exist" pl-lc)))
        (multiple-value-bind (ctbl c-tbl-temp cl-lc)
            (%pg-lookup-part-table-locked db child)
          (unless ctbl
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "relation \"~A\" does not exist" cl-lc)))
          (let ((child-temp-p (not (null c-tbl-temp))))
            (unless (eq (not (null parent-temp-p)) child-temp-p)
              (error 'sql-runtime-error :code "42P17"
                     :message (if child-temp-p
                                  (format nil "cannot attach temporary table \"~A\" as partition of permanent table \"~A\""
                                          cl-lc pl-lc)
                                  (format nil "cannot attach permanent table \"~A\" as partition of temporary table \"~A\""
                                          cl-lc pl-lc))))
            (when (and (string= pl-lc cl-lc)
                       (eq (not (null parent-temp-p)) child-temp-p))
              (error 'sql-runtime-error :code "42P17"
                     :message (format nil "cannot attach relation \"~A\" to itself" cl-lc)))
            (multiple-value-bind (existing-owner existing-owner-temp)
                (%pg-find-child-owner-locked db cl-lc child-temp-p)
              (declare (ignore existing-owner-temp))
              (when existing-owner
                (error 'sql-runtime-error :code "42P17"
                       :message (format nil "relation \"~A\" is already a partition of \"~A\""
                                        cl-lc existing-owner))))
            (when (%pg-partition-ancestor-p-locked db cl-lc child-temp-p pl-lc parent-temp-p)
              (error 'sql-runtime-error :code "42P17"
                     :message (format nil "circular partition inheritance: \"~A\" is an ancestor of \"~A\""
                                      cl-lc pl-lc)))
            (%pg-check-partition-columns-compatible ptbl ctbl pl-lc cl-lc)
            (%pg-validate-partition-bound pdef bound cl-lc)
            (let ((new-bound (%pg-copy-partition-bound bound cl-lc child-temp-p pl-lc))
                  (existing-children (asql-partition-def-children pdef)))
              (dolist (eb existing-children)
                (when (and (eq (asql-partition-def-strategy pdef) :hash)
                           (eq (asql-partition-bound-kind new-bound) :hash)
                           (eq (asql-partition-bound-kind eb) :hash))
                  (let* ((m1 (asql-partition-bound-modulus new-bound))
                         (m2 (asql-partition-bound-modulus eb))
                         (lo (min m1 m2))
                         (hi (max m1 m2)))
                    (unless (= (mod hi lo) 0)
                      (error 'sql-runtime-error :code "42P17"
                             :message (format nil "every hash partition modulus must divide the largest modulus (incompatible moduli ~D and ~D)"
                                              m1 m2)))))
                (when (%pg-partition-bounds-overlap-p new-bound eb)
                  (error 'sql-runtime-error :code "42P17"
                         :message (if (and (eq (asql-partition-bound-kind new-bound) :default)
                                           (eq (asql-partition-bound-kind eb) :default))
                                      (format nil "partition \"~A\" cannot be attached as default because default partition \"~A\" already exists"
                                              cl-lc (asql-partition-bound-child eb))
                                      (format nil "partition \"~A\" would overlap partition \"~A\""
                                              cl-lc (asql-partition-bound-child eb))))))
              ;; Check existing rows in child (and any descendant partitions) satisfy the new bound.
              (let ((key-cols (asql-partition-def-key-cols pdef))
                    (non-default-children
                      (remove :default existing-children :key #'asql-partition-bound-kind)))
                (dolist (pair (%pg-collect-partition-rows-locked db cl-lc child-temp-p))
                  (let ((kvals (%pg-extract-key-vals (car pair) key-cols (cdr pair))))
                    (if (eq (asql-partition-bound-kind new-bound) :default)
                        (when (some (lambda (eb) (%pg-partition-bound-matches-vals-p eb kvals))
                                    non-default-children)
                          (error 'sql-runtime-error :code "23514"
                                 :message (format nil "partition constraint of relation \"~A\" is violated by some row"
                                                  cl-lc)))
                        (unless (%pg-partition-bound-matches-vals-p new-bound kvals)
                          (error 'sql-runtime-error :code "23514"
                                 :message (format nil "partition constraint of relation \"~A\" is violated by some row"
                                                  cl-lc))))))
                ;; If attaching a non-default partition and a default partition exists,
                ;; ensure no row in the default partition (or its descendants) now belongs
                ;; to the new child.
                (unless (eq (asql-partition-bound-kind new-bound) :default)
                  (let ((def-bound (find :default existing-children
                                         :key #'asql-partition-bound-kind)))
                    (when def-bound
                      (let ((dname (asql-partition-bound-child def-bound))
                            (dtp (asql-partition-bound-child-temp-p def-bound)))
                        (dolist (pair (%pg-collect-partition-rows-locked db dname dtp))
                          (let ((kvals (%pg-extract-key-vals (car pair) key-cols (cdr pair))))
                            (when (%pg-partition-bound-matches-vals-p new-bound kvals)
                              (error 'sql-runtime-error :code "23514"
                                     :message (format nil "updated partition constraint for default partition \"~A\" would be violated by some row"
                                                      dname))))))))))
              ;; Install a fresh ASQL-PARTITION-DEF copy so tx snapshots stay immutable.
              (setf (gethash pl-lc target-ht)
                    (make-asql-partition-def
                     :parent pl-lc
                     :strategy (asql-partition-def-strategy pdef)
                     :key-cols (copy-list (asql-partition-def-key-cols pdef))
                     :children (append existing-children (list new-bound))))
              (unless parent-temp-p
                (db-mark-schema-dirty db)))))))))

(defun exec-attach-partition (db parent child bound)
  "Attach existing table CHILD as a partition of partitioned table PARENT with
BOUND (an ASQL-PARTITION-BOUND struct). Validates compatibility, bound shape,
bound overlaps (42P17), modulus divisibility (42P17), cross-persistence (42P17),
cycles / double-attach (42P17), and existing row constraints (23514) atomically."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "ATTACH PARTITION is only supported in PostgreSQL dialect"))
  (unless (asql-partition-bound-p bound)
    (error 'sql-runtime-error :code "42P17"
           :message "partition bound must be an ASQL-PARTITION-BOUND struct"))
  (multiple-value-bind (pskind pkey plocal raw-pschema)
      (%pg-parse-relation-schema db parent)
    (declare (ignore pkey))
    (when (eq pskind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-pschema)))
    (when (eq pskind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied for schema \"pg_catalog\" (~A)" plocal))))
  (multiple-value-bind (cskind ckey clocal raw-cschema)
      (%pg-parse-relation-schema db child)
    (declare (ignore ckey))
    (when (eq cskind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-cschema)))
    (when (eq cskind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied for schema \"pg_catalog\" (~A)" clocal))))
  (with-type-catalog-lock
    (%exec-attach-partition-locked db parent child bound))
  (make-exec-result :command-p t :tag "ALTER TABLE"))

(defun %exec-detach-partition-locked (db parent child cskind clocal)
  "Locked body of EXEC-DETACH-PARTITION. Caller must hold *DB-TYPE-CATALOG-LOCK*."
  (multiple-value-bind (pdef parent-temp-p pl-lc)
      (%pg-find-partition-def-locked db parent)
    (unless pdef
      (error 'sql-runtime-error :code "42P17"
             :message (format nil "\"~A\" is not partitioned" pl-lc)))
    (let* ((target-ht (gethash db (if parent-temp-p *db-temp-partitions* *db-partitions*)))
           (children (asql-partition-def-children pdef))
           (ttbl-ht (asql-db-temp-tables db))
           (child-temp-p
             (case cskind
               (:temp t)
               ((:main :user) nil)
               (:unqualified (not (null (and ttbl-ht (gethash clocal ttbl-ht)))))
               (otherwise nil)))
           (match-fn (lambda (b)
                       (and (string= (asql-partition-bound-child b) clocal)
                            (eq (not (null (asql-partition-bound-child-temp-p b)))
                                child-temp-p)))))
      (unless (some match-fn children)
        (error 'sql-runtime-error :code "42P17"
               :message (format nil "relation \"~A\" is not a partition of relation \"~A\""
                                clocal pl-lc)))
      (setf (gethash pl-lc target-ht)
            (make-asql-partition-def
             :parent pl-lc
             :strategy (asql-partition-def-strategy pdef)
             :key-cols (copy-list (asql-partition-def-key-cols pdef))
             :children (remove-if match-fn children)))
      (unless parent-temp-p
        (db-mark-schema-dirty db)))))

(defun exec-detach-partition (db parent child)
  "Detach partition CHILD from partitioned table PARENT in DB."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DETACH PARTITION is only supported in PostgreSQL dialect"))
  (multiple-value-bind (pskind pkey plocal raw-pschema)
      (%pg-parse-relation-schema db parent)
    (declare (ignore pkey))
    (when (eq pskind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-pschema)))
    (when (eq pskind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied for schema \"pg_catalog\" (~A)" plocal))))
  (multiple-value-bind (cskind ckey clocal raw-cschema)
      (%pg-parse-relation-schema db child)
    (when (eq cskind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-cschema)))
    (when (eq cskind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied for schema \"pg_catalog\" (~A)" clocal)))
    (with-type-catalog-lock
      (%exec-detach-partition-locked db parent child cskind ckey)))
  (make-exec-result :command-p t :tag "ALTER TABLE"))

(defun find-partition-for-row (db parent row)
  "Route ROW (a table row vector or list of key-column values) to the matching
child partition name of PARENT. Checks non-default partitions for LIST, RANGE,
and HASH strategies first, falls back to DEFAULT if present, and signals
SQLSTATE 23514 if no partition matches."
  (let ((pdef (find-partition-def db parent)))
    (unless pdef
      (error 'sql-runtime-error :code "42P17"
             :message (format nil "\"~A\" is not partitioned"
                              (string-downcase (pg-trim-ws parent)))))
    (let* ((key-cols (asql-partition-def-key-cols pdef))
           (key-vals (if (listp row)
                         (%pg-extract-key-vals nil key-cols row)
                         (let ((ptbl (%pg-lookup-part-table db parent)))
                           (unless ptbl
                             (error 'sql-runtime-error :code "42P01"
                                    :message (format nil "relation \"~A\" does not exist"
                                                     (asql-partition-def-parent pdef))))
                           (%pg-extract-key-vals ptbl key-cols row))))
           (default-child nil))
      (dolist (bound (asql-partition-def-children pdef))
        (if (eq (asql-partition-bound-kind bound) :default)
            (setq default-child (asql-partition-bound-child bound))
            (when (%pg-partition-bound-matches-vals-p bound key-vals)
              (return-from find-partition-for-row
                (asql-partition-bound-child bound)))))
      (when default-child
        (return-from find-partition-for-row default-child))
      (error 'sql-runtime-error :code "23514"
             :message (format nil "no partition of relation \"~A\" found for row"
                              (asql-partition-def-parent pdef))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL Transactional Partition DDL Execution Helpers (Wave 38 S182)
;;;; ---------------------------------------------------------------------------

(defvar *pg-partition-create-lock*
  #+sbcl (sb-thread:make-mutex :name "asql-pg-partition-create-lock")
  #-sbcl nil
  "Serializes EXEC-PG-CREATE-PARTITIONED-TABLE's pre-check, CREATE TABLE,
registration, and rollback. Always acquired outside *DB-TYPE-CATALOG-LOCK*
to preserve a strict lock order.")

(defmacro with-pg-partition-create-lock (&body body)
  #+sbcl `(sb-thread:with-mutex (*pg-partition-create-lock*) ,@body)
  #-sbcl `(progn ,@body))

(defun %pg-assert-partitioned-parent-locked (db parent)
  "Verify PARENT exists (42P01) and is a partitioned table (42809).
Caller must hold *DB-TYPE-CATALOG-LOCK*.
Returns (VALUES parent-tbl parent-temp-p parent-key-lc pdef)."
  (multiple-value-bind (ptbl parent-temp-p pl-lc) (%pg-lookup-part-table-locked db parent)
    (unless ptbl
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "relation \"~A\" does not exist" pl-lc)))
    (let ((pdef (%pg-find-partition-def-locked db parent)))
      (unless pdef
        (error 'sql-runtime-error :code "42809"
               :message (format nil "\"~A\" is not partitioned" pl-lc)))
      (values ptbl (not (null parent-temp-p)) pl-lc pdef))))

(defun %pg-validate-part-parent-schema-locked (db parent)
  "Validate PARENT schema prefix (3F000 unknown, 42501 pg_catalog).
Caller holds *DB-TYPE-CATALOG-LOCK*. Returns (VALUES schema-kind key-lc local-lc)."
  (multiple-value-bind (pskind pkey plocal raw-pschema)
      (%pg-parse-relation-schema-locked db parent)
    (when (eq pskind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-pschema)))
    (when (eq pskind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied for schema \"pg_catalog\" (~A)" plocal)))
    (values pskind pkey plocal)))

(defun %pg-validate-part-parent-schema (db parent)
  "Validate PARENT schema prefix (3F000 unknown, 42501 pg_catalog)."
  (with-type-catalog-lock
    (%pg-validate-part-parent-schema-locked db parent)))

(defun %pg-validate-part-child-schema-locked (db child &optional temp-p)
  "Validate CHILD schema prefix (3F000 unknown, 42501 pg_catalog, 42601 temp in non-temp schema).
Caller holds *DB-TYPE-CATALOG-LOCK*. Returns (VALUES schema-kind key-lc local-lc raw-schema)."
  (multiple-value-bind (cskind ckey clocal raw-cschema)
      (%pg-parse-relation-schema-locked db child)
    (when (eq cskind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-cschema)))
    (when (eq cskind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied for schema \"pg_catalog\" (~A)" clocal)))
    (when (and temp-p (member cskind '(:main :user) :test #'eq))
      (error 'sql-runtime-error :code "42601"
             :message "cannot create temporary partition in non-temporary schema"))
    (values cskind ckey clocal raw-cschema)))

(defun %pg-validate-part-child-schema (db child &optional temp-p)
  "Validate CHILD schema prefix (3F000 unknown, 42501 pg_catalog, 42601 temp in non-temp schema)."
  (with-type-catalog-lock
    (%pg-validate-part-child-schema-locked db child temp-p)))

(defun exec-pg-create-partitioned-table (db stmt strategy key-cols)
  "Atomically execute CREATE TABLE STMT and register it as declaratively
partitioned in DB's S151 catalog with STRATEGY (:RANGE, :LIST, :HASH) and
KEY-COLS. If partition registration fails, only the exact table object created
by this call is removed (never a concurrent creator's table). Respects IF NOT EXISTS."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "declarative partitioning is only supported in PostgreSQL dialect"))
  (unless (member strategy '(:range :list :hash) :test #'eq)
    (error 'sql-runtime-error :code "42601"
           :message (format nil "unrecognized partitioning strategy ~S" strategy)))
  (unless (and (listp key-cols) (> (length key-cols) 0)
               (every (lambda (c) (and (stringp c) (> (length (pg-trim-ws c)) 0)))
                      key-cols))
    (error 'sql-runtime-error :code "42601"
           :message "partition key must contain at least one column name"))
  (when (and (eq strategy :list) (/= (length key-cols) 1))
    (error 'sql-runtime-error :code "42601"
           :message "cannot use \"list\" partition strategy with more than one column"))
  (let* ((raw-name (stmt-create-table-name stmt))
         (temp (not (null (stmt-create-table-temp stmt))))
         (if-not-exists (stmt-create-table-if-not-exists stmt)))
    (multiple-value-bind (skind key-lc local-lc raw-schema)
        (with-type-catalog-lock
          (multiple-value-bind (s k l r) (%pg-parse-relation-schema-locked db raw-name)
            (when (eq s :pg-catalog)
              (error 'sql-runtime-error :code "42501"
                     :message (format nil "permission denied for schema \"pg_catalog\" (~A)" l)))
            (when (eq s :unknown)
              (error 'sql-runtime-error :code "3F000"
                     :message (format nil "schema \"~A\" does not exist" r)))
            (when (and temp (member s '(:main :user) :test #'eq))
              (error 'sql-runtime-error :code "42601"
                     :message "cannot create temporary partitioned table in non-temporary schema"))
            ;; Unqualified permanent relations belong to `public'; reject with 3F000
            ;; if `public' has been dropped (matching PG 17.12).
            (when (and (not temp)
                       (eq s :unqualified)
                       (not (%pg-schema-known-locked-p db "public")))
              (error 'sql-runtime-error :code "3F000"
                     :message "schema \"public\" does not exist"))
            (values s k l r)))
      (let* ((is-temp (or temp (eq skind :temp)))
             (cat-ht (if is-temp (asql-db-temp-tables db) (asql-db-tables db)))
             (cat-key (cond
                        (is-temp local-lc)
                        ((eq skind :user) key-lc)
                        (t (db-catalog-key db local-lc))))
             (lookup-name (cond
                            (is-temp (concatenate 'string "pg_temp." local-lc))
                            ((eq skind :user) key-lc)
                            ((eq skind :main) (concatenate 'string raw-schema "." local-lc))
                            (t (concatenate 'string "public." local-lc)))))
        ;; Serialize pre-tbl -> exec-create-table -> register -> rollback outside
        ;; *db-type-catalog-lock* so exec-create-table can acquire the catalog lock
        ;; freely while preventing a concurrent creator from racing post-tbl.
        (with-pg-partition-create-lock
          (let ((pre-tbl (with-type-catalog-lock
                           (and cat-ht (gethash cat-key cat-ht)))))
            (when (and pre-tbl if-not-exists)
              (return-from exec-pg-create-partitioned-table
                (values (make-exec-result :command-p t :tag "CREATE TABLE")
                        (find-partition-def db lookup-name))))
            (let ((res (exec-create-table db stmt))
                  (created-tbl nil)
                  (ok nil))
              (setq created-tbl
                    (with-type-catalog-lock
                      (let ((post-tbl (and cat-ht (gethash cat-key cat-ht))))
                        (when (and (null pre-tbl) post-tbl)
                          post-tbl))))
              (unwind-protect
                   (let ((pdef (register-partitioned-table db lookup-name strategy key-cols
                                                           :temp is-temp)))
                     (setq ok t)
                     (values res pdef))
                (when (and (not ok) created-tbl)
                  (with-type-catalog-lock
                    (let ((ht (if is-temp (asql-db-temp-tables db) (asql-db-tables db))))
                      (when (and ht (eq (gethash cat-key ht) created-tbl))
                        (remhash cat-key ht)))))))))))))

(defun exec-pg-create-partition-of (db name parent bound &key temp if-not-exists)
  "Atomically execute CREATE TABLE NAME PARTITION OF PARENT FOR VALUES BOUND.
Checks IF NOT EXISTS destination existence before parent/persistence validation.
Clones PARENT's column definitions into a new table and attaches it via S151's
%EXEC-ATTACH-PARTITION-LOCKED under a single *DB-TYPE-CATALOG-LOCK*. Signals
42P01 (missing parent), 42809 (parent not partitioned), 42P07 (child exists),
and 42P17 (bound/persistence)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE TABLE ... PARTITION OF is only supported in PostgreSQL dialect"))
  (unless (asql-partition-bound-p bound)
    (error 'sql-runtime-error :code "42P17"
           :message "partition bound must be an ASQL-PARTITION-BOUND struct"))
  (with-type-catalog-lock
    (multiple-value-bind (cskind ckey clocal raw-cschema)
        (%pg-validate-part-child-schema-locked db name temp)
      (when (= (length clocal) 0)
        (error 'sql-runtime-error :code "42601"
               :message "partition table name must be non-empty"))
      (let* ((child-temp-p (or (eq cskind :temp) (not (null temp))))
             (cat-ht (if child-temp-p (asql-db-temp-tables db) (asql-db-tables db)))
             (cat-key (cond
                        (child-temp-p clocal)
                        ((eq cskind :user) ckey)
                        (t (db-catalog-key db clocal))))
             (lookup-child (cond
                             (child-temp-p (concatenate 'string "pg_temp." clocal))
                             ((eq cskind :user) ckey)
                             ((eq cskind :main) (concatenate 'string raw-cschema "." clocal))
                             (t (concatenate 'string "public." clocal)))))
        ;; Unqualified permanent partitions belong to `public'; reject with 3F000
        ;; if `public' has been dropped (matching PG 17.12).
        (when (and (not child-temp-p)
                   (eq cskind :unqualified)
                   (not (%pg-schema-known-locked-p db "public")))
          (error 'sql-runtime-error :code "3F000"
                 :message "schema \"public\" does not exist"))
        ;; Check destination existence FIRST for IF NOT EXISTS so an existing
        ;; relation succeeds as a no-op even if parent is missing/unpartitioned.
        (when (and cat-ht (gethash cat-key cat-ht))
          (if if-not-exists
              (return-from exec-pg-create-partition-of
                (make-exec-result :command-p t :tag "CREATE TABLE"))
              (error 'sql-runtime-error :code "42P07"
                     :message (format nil "relation \"~A\" already exists" clocal))))
        (%pg-validate-part-parent-schema-locked db parent)
        (multiple-value-bind (ptbl parent-temp-p pl-lc)
            (%pg-assert-partitioned-parent-locked db parent)
          (unless (eq (not (null parent-temp-p)) child-temp-p)
            (error 'sql-runtime-error :code "42P17"
                   :message (if child-temp-p
                                (format nil "cannot create temporary partition \"~A\" of permanent table \"~A\""
                                        clocal pl-lc)
                                (format nil "cannot create permanent partition \"~A\" of temporary table \"~A\""
                                        clocal pl-lc))))
          (let* ((pcols (asql-table-columns ptbl))
                 (ccols (make-array (length pcols))))
            (dotimes (i (length pcols))
              (setf (aref ccols i) (copy-colinfo (aref pcols i))))
            (let ((ctbl (make-asql-table :name clocal :columns ccols :rows nil))
                  (ok nil))
              (setf (gethash cat-key cat-ht) ctbl)
              (unwind-protect
                   (progn
                     (%exec-attach-partition-locked db parent lookup-child bound)
                     (setq ok t)
                     (make-exec-result :command-p t :tag "CREATE TABLE"))
                (when (and (not ok) (eq (gethash cat-key cat-ht) ctbl))
                  (remhash cat-key cat-ht))))))))))

(defun exec-pg-attach-partition (db parent child bound)
  "Wave 39-ready wrapper over S151 EXEC-ATTACH-PARTITION with exact PostgreSQL
SQLSTATEs: 42P01 when PARENT or CHILD does not exist, 42809 when PARENT is not
a partitioned table, 42804 on column mismatch, 42P17 on cycles/overlaps/invalid
bounds/cross-persistence, and 23514 on existing row violations. Holds a single
*DB-TYPE-CATALOG-LOCK* across parent validation and attachment."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "ATTACH PARTITION is only supported in PostgreSQL dialect"))
  (unless (asql-partition-bound-p bound)
    (error 'sql-runtime-error :code "42P17"
           :message "partition bound must be an ASQL-PARTITION-BOUND struct"))
  (with-type-catalog-lock
    (%pg-validate-part-parent-schema-locked db parent)
    (%pg-validate-part-child-schema-locked db child)
    (%pg-assert-partitioned-parent-locked db parent)
    (%exec-attach-partition-locked db parent child bound))
  (make-exec-result :command-p t :tag "ALTER TABLE"))

(defun exec-pg-detach-partition (db parent child)
  "Wave 39-ready wrapper over S151 EXEC-DETACH-PARTITION with exact PostgreSQL
SQLSTATEs: 42P01 when PARENT does not exist, 42809 when PARENT is not a
partitioned table, and 42P17 when CHILD is not a partition of PARENT. Holds a
single *DB-TYPE-CATALOG-LOCK* across schema validation, parent validation, and
detachment."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DETACH PARTITION is only supported in PostgreSQL dialect"))
  (with-type-catalog-lock
    (%pg-validate-part-parent-schema-locked db parent)
    (multiple-value-bind (cskind ckey)
        (%pg-validate-part-child-schema-locked db child)
      (%pg-assert-partitioned-parent-locked db parent)
      (%exec-detach-partition-locked db parent child cskind ckey)))
  (make-exec-result :command-p t :tag "ALTER TABLE"))

(defun %pg-collect-partition-descendants-locked (db rel-lc rel-temp-p &optional visited)
  "Recursively collect all descendant partition specs (CHILD-LC . CHILD-TEMP-P)
below (REL-LC . REL-TEMP-P) in post-order (deepest descendants first, excluding
the root itself). Cycle-safe. Caller must hold *DB-TYPE-CATALOG-LOCK*."
  (let* ((seen (or visited (make-hash-table :test 'equal)))
         (tp (not (null rel-temp-p)))
         (key (cons rel-lc tp)))
    (when (gethash key seen)
      (return-from %pg-collect-partition-descendants-locked nil))
    (setf (gethash key seen) t)
    (let* ((cat (gethash db (if tp *db-temp-partitions* *db-partitions*)))
           (pdef (and cat (gethash rel-lc cat)))
           (acc nil))
      (when pdef
        (dolist (bound (asql-partition-def-children pdef))
          (let* ((clc (asql-partition-bound-child bound))
                 (ctp (not (null (asql-partition-bound-child-temp-p bound))))
                 (ckey (cons clc ctp)))
            (unless (gethash ckey seen)
              (setq acc (nconc (%pg-collect-partition-descendants-locked db clc ctp seen)
                               (list ckey)
                               acc))))))
      acc)))

(defun %pg-drop-partition-entries-locked (db rel-lc rel-temp-p)
  "Clean up S151 partition catalog entries when relation (REL-LC . REL-TEMP-P)
is dropped, matching PostgreSQL 17.12 DROP TABLE semantics:
- If it is a child partition, detach it immutably from its parent (no CASCADE
  required) by installing a fresh ASQL-PARTITION-DEF copy without that child.
- If it is a partitioned parent (or sub-partitioned child), remove its own
  ASQL-PARTITION-DEF entry and all descendant partition catalog entries.
Marks schema dirty if any permanent catalog entry changes. Caller must hold
*DB-TYPE-CATALOG-LOCK*. Returns the list of descendant (CHILD-LC . CHILD-TEMP-P)
pairs that were removed."
  (let* ((tp (not (null rel-temp-p)))
         (descendants (%pg-collect-partition-descendants-locked db rel-lc tp))
         (dirty-p nil))
    ;; Detach from parent if this relation is currently a child partition.
    (multiple-value-bind (owner-lc owner-tp)
        (%pg-find-child-owner-locked db rel-lc tp)
      (when owner-lc
        (let* ((owner-ht (gethash db (if owner-tp *db-temp-partitions* *db-partitions*)))
               (owner-pdef (and owner-ht (gethash owner-lc owner-ht))))
          (when owner-pdef
            (let ((match-fn (lambda (b)
                              (and (string= (asql-partition-bound-child b) rel-lc)
                                   (eq (not (null (asql-partition-bound-child-temp-p b)))
                                       tp)))))
              (when (some match-fn (asql-partition-def-children owner-pdef))
                (setf (gethash owner-lc owner-ht)
                      (make-asql-partition-def
                       :parent owner-lc
                       :strategy (asql-partition-def-strategy owner-pdef)
                       :key-cols (copy-list (asql-partition-def-key-cols owner-pdef))
                       :children (remove-if match-fn (asql-partition-def-children owner-pdef))))
                (unless owner-tp
                  (setq dirty-p t))))))))
    ;; Remove partition definitions for this relation and all descendants.
    (dolist (spec (cons (cons rel-lc tp) descendants))
      (let* ((slc (car spec))
             (stp (cdr spec))
             (cat (gethash db (if stp *db-temp-partitions* *db-partitions*))))
        (when (and cat (gethash slc cat))
          (remhash slc cat)
          (unless stp
            (setq dirty-p t)))))
    (when dirty-p
      (db-mark-schema-dirty db))
    descendants))

(defun %pg-resolve-part-drop-target (db rel-name temp temp-p-supplied-p)
  "Resolve REL-NAME to (VALUES local-lc temp-p) for partition drop cleanup.
When TEMP-P-SUPPLIED-P is true, honors TEMP explicitly (useful when the table
hash entry has already been removed by EXEC-DROP-TABLE). Otherwise follows
PostgreSQL search order (pg_temp shadows public, including unpartitioned temp
tables)."
  (multiple-value-bind (skind key-lc) (%pg-parse-relation-schema db rel-name)
    (case skind
      (:temp (values key-lc t))
      ((:main :user) (values key-lc nil))
      (:unqualified
       (if temp-p-supplied-p
           (values key-lc (not (null temp)))
           (multiple-value-bind (tbl tbl-temp-p tbl-lc) (%pg-lookup-part-table db rel-name)
             (declare (ignore tbl))
             (values tbl-lc (not (null tbl-temp-p))))))
      (otherwise (values nil nil)))))

(defun pg-collect-partition-descendants (db rel-name &key (temp nil temp-p-supplied-p))
  "Return all descendant partition specs (CHILD-LC . CHILD-TEMP-P) for REL-NAME
in DB (post-order, deepest first), or NIL if not partitioned or non-PG dialect."
  (unless (postgres-dialect-p)
    (return-from pg-collect-partition-descendants nil))
  (multiple-value-bind (rel-lc rel-temp-p)
      (%pg-resolve-part-drop-target db rel-name temp temp-p-supplied-p)
    (unless rel-lc
      (return-from pg-collect-partition-descendants nil))
    (with-type-catalog-lock
      (%pg-collect-partition-descendants-locked db rel-lc rel-temp-p))))

(defun pg-cleanup-partition-on-drop (db rel-name &key (temp nil temp-p-supplied-p))
  "Clean up S151 partition catalog entries for dropped relation REL-NAME under
*DB-TYPE-CATALOG-LOCK*. Detaches child partitions immutably from their parent
and removes partition definitions for partitioned parents and all descendants.
Returns the list of removed descendant (CHILD-LC . CHILD-TEMP-P) specs."
  (unless (postgres-dialect-p)
    (return-from pg-cleanup-partition-on-drop nil))
  (multiple-value-bind (rel-lc rel-temp-p)
      (%pg-resolve-part-drop-target db rel-name temp temp-p-supplied-p)
    (unless rel-lc
      (return-from pg-cleanup-partition-on-drop nil))
    (with-type-catalog-lock
      (%pg-drop-partition-entries-locked db rel-lc rel-temp-p))))

(defun %pg-expand-drop-table-names-locked (db raw-names)
  "Resolve RAW-NAMES to unique (LOCAL-LC . TEMP-P) specs and expand any
partitioned parents to include their descendant partition table names without
duplicating targets already listed in RAW-NAMES. Caller must hold
*DB-TYPE-CATALOG-LOCK*.
Returns (VALUES resolved-targets expanded-names)."
  (let ((resolved-targets nil)
        (expanded-names (copy-list raw-names))
        (seen-expanded (make-hash-table :test 'equal)))
    ;; First pass: register every explicitly named raw target so descendant
    ;; expansion never duplicates a child also listed in RAW-NAMES (e.g.
    ;; DROP TABLE parent, child).
    (dolist (name raw-names)
      (multiple-value-bind (tbl tbl-temp-p tbl-lc) (%pg-lookup-part-table-locked db name)
        (when tbl
          (let ((spec (cons tbl-lc (not (null tbl-temp-p)))))
            (unless (gethash spec seen-expanded)
              (setf (gethash spec seen-expanded) t)
              (push spec resolved-targets))))))
    (setq resolved-targets (nreverse resolved-targets))
    ;; Second pass: append any descendant partition tables not already seen.
    (dolist (spec resolved-targets)
      (dolist (dspec (%pg-collect-partition-descendants-locked db (car spec) (cdr spec)))
        (unless (gethash dspec seen-expanded)
          (setf (gethash dspec seen-expanded) t)
          (push (if (cdr dspec)
                    (concatenate 'string "pg_temp." (car dspec))
                    (%pg-qualify-perm-key (car dspec)))
                expanded-names))))
    (values resolved-targets expanded-names)))

(defun exec-pg-drop-table (db stmt)
  "Wave 39-ready wrapper over EXEC-DROP-TABLE with PostgreSQL 17.12 partition
DROP TABLE semantics:
- Dropping a partitioned parent also drops all descendant partition tables and
  removes their S151 partition catalog entries (without requiring CASCADE).
- Dropping a child partition detaches it immutably from its parent without
  requiring CASCADE, leaving the parent intact.
- If EXEC-DROP-TABLE fails (e.g. 42P01, 2BP01, FK error), the S151 partition
  catalog is left completely untouched.
- Holds a single *DB-TYPE-CATALOG-LOCK* across descendant expansion, physical
  EXEC-DROP-TABLE, and S151 catalog cleanup so concurrent ATTACH/DETACH cannot
  introduce an un-dropped descendant between phases. EXEC-DROP-TABLE does not
  acquire *DB-TYPE-CATALOG-LOCK*, so lock order stays strictly acyclic.
- All catalog mutations use immutable ASQL-PARTITION-DEF replacement so
  BEGIN / SAVEPOINT / ROLLBACK TO SAVEPOINT / ROLLBACK remain atomic."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "partition-aware DROP TABLE is only supported in PostgreSQL dialect"))
  (let ((raw-names (cons (stmt-drop-table-name stmt)
                         (asql.sql::stmt-drop-table-extra-names stmt))))
    (with-type-catalog-lock
      (multiple-value-bind (resolved-targets expanded-names)
          (%pg-expand-drop-table-names-locked db raw-names)
        ;; Execute the physical table/view/FK drop first. If it signals an error
        ;; (42P01, 2BP01, 42809, FK violation), S151 catalogs are untouched.
        (let* ((expanded-stmt (make-stmt-drop-table
                               :name (first expanded-names)
                               :extra-names (rest expanded-names)
                               :if-exists (stmt-drop-table-if-exists stmt)
                               :cascade (stmt-drop-table-cascade stmt)))
               (res (exec-drop-table db expanded-stmt)))
          ;; Clean up S151 partition catalog entries while still holding the lock.
          (dolist (spec resolved-targets)
            (%pg-drop-partition-entries-locked db (car spec) (cdr spec)))
          res)))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL User-Defined Function Catalog (Wave 37 S169)
;;;; ---------------------------------------------------------------------------

(defun %pg-normalize-func-type (raw)
  "Normalize a PostgreSQL function argument or return type string for canonical
signature comparison (lowercases, collapses whitespace, strips pg_catalog. prefix,
and folds common type aliases)."
  (unless (and (stringp raw) (> (length (pg-trim-ws raw)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "function type name must be a non-empty string"))
  (multiple-value-bind (base arr-p) (%pg-strip-all-array-suffixes raw)
    (let* ((trimmed (string-downcase (pg-trim-ws base)))
           (dot (position #\. trimmed))
           (schema (and dot (pg-trim-ws (subseq trimmed 0 dot))))
           (unqual (if (and dot (string= schema "pg_catalog"))
                       (pg-trim-ws (subseq trimmed (1+ dot)))
                       trimmed))
           ;; Collapse runs of internal whitespace to single spaces.
           (collapsed (with-output-to-string (out)
                        (let ((in-ws nil))
                          (dotimes (i (length unqual))
                            (let ((ch (char unqual i)))
                              (if (sql-ws-p ch)
                                  (unless in-ws
                                    (write-char #\Space out)
                                    (setq in-ws t))
                                  (progn
                                    (write-char ch out)
                                    (setq in-ws nil))))))))
           (canon (cond
                    ((or (string= collapsed "int") (string= collapsed "int4")) "integer")
                    ((string= collapsed "int2") "smallint")
                    ((string= collapsed "int8") "bigint")
                    ((string= collapsed "bool") "boolean")
                    ((string= collapsed "float4") "real")
                    ((or (string= collapsed "float8") (string= collapsed "double precision"))
                     "double precision")
                    ((string= collapsed "decimal") "numeric")
                    ((or (string= collapsed "varchar") (string= collapsed "character varying"))
                     "character varying")
                    ((or (string= collapsed "char") (string= collapsed "bpchar")
                         (string= collapsed "character"))
                     "character")
                    ((string= collapsed "timestamptz") "timestamp with time zone")
                    ((string= collapsed "timestamp without time zone") "timestamp")
                    ((string= collapsed "timetz") "time with time zone")
                    ((string= collapsed "time without time zone") "time")
                    (t collapsed))))
      (if arr-p
          (concatenate 'string canon "[]")
          canon))))

(defun %pg-format-func-sig (name arg-types)
  (format nil "~A(~{~A~^, ~})" name arg-types))

(defun find-function-def (db name &optional (arg-types-or-count nil match-p))
  "Look up a PostgreSQL user-defined function NAME in DB respecting search order
(pg_temp shadows public for unqualified names).
When ARG-TYPES-OR-COUNT is an integer, matches by argument count.
When ARG-TYPES-OR-COUNT is a list (including NIL), matches by normalized arg-types.
When omitted, returns the first registered overload in the winning schema."
  (let ((want-count (and match-p (integerp arg-types-or-count) arg-types-or-count))
        (want-types (and match-p (listp arg-types-or-count)
                         (mapcar #'%pg-normalize-func-type arg-types-or-count))))
    (with-type-catalog-lock
      (multiple-value-bind (skind key-lc) (%pg-parse-relation-schema-locked db name)
        (flet ((match-in-ht (ht)
                 (when ht
                   (let ((defs (gethash key-lc ht)))
                     (cond
                       ((not match-p) (first defs))
                       (want-count
                        (find want-count defs
                              :key (lambda (d) (length (asql-func-def-arg-types d)))
                              :test #'=))
                       (t
                        (find want-types defs
                              :key #'asql-func-def-arg-types
                              :test #'equal)))))))
          (let ((mht (gethash db *db-functions*))
                (tht (gethash db *db-temp-functions*)))
            (case skind
              (:unqualified
               (or (match-in-ht tht) (match-in-ht mht)))
              (:temp (match-in-ht tht))
              ((:main :user) (match-in-ht mht))
              (otherwise nil))))))))

(defun exec-create-function (db name arg-types return-type
                             &key (language "sql") (body "")
                                  (volatility :volatile) strict-p
                                  or-replace-p temp-p)
  "Register or replace a PostgreSQL user-defined function in DB's catalog.
Signals 42723 on duplicate signature (without OR REPLACE), 42P13 when OR REPLACE
changes the return type, 42501 for pg_catalog, 3F000 for unknown schema, and
42601 for invalid options or temp-in-public."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE FUNCTION is only supported in PostgreSQL dialect"))
  (unless (and (stringp name) (> (length (pg-trim-ws name)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "function name must be a non-empty string"))
  (unless (listp arg-types)
    (error 'sql-runtime-error :code "42601"
           :message "function argument types must be a list"))
  (unless (and (stringp language) (> (length (pg-trim-ws language)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "function language must be a non-empty string"))
  (unless (stringp body)
    (error 'sql-runtime-error :code "42601"
           :message "function body must be a string"))
  (unless (member volatility '(:immutable :stable :volatile) :test #'eq)
    (error 'sql-runtime-error :code "42601"
           :message (format nil "unrecognized function volatility ~S" volatility)))
  (multiple-value-bind (skind key-lc local-lc raw-schema public-known-p)
      (%pg-parse-relation-schema-with-public-check db name temp-p)
    (when (eq skind :pg-catalog)
      (error 'sql-runtime-error :code "42501"
             :message (format nil "permission denied to create \"pg_catalog.~A\"" local-lc)))
    (when (eq skind :unknown)
      (error 'sql-runtime-error :code "3F000"
             :message (format nil "schema \"~A\" does not exist" raw-schema)))
    (when (not public-known-p)
      (error 'sql-runtime-error :code "3F000"
             :message "schema \"public\" does not exist"))
    (when (and temp-p (member skind '(:main :user) :test #'eq))
      (error 'sql-runtime-error :code "42601"
             :message "cannot create temporary function in non-temporary schema"))
    (when (= (length local-lc) 0)
      (error 'sql-runtime-error :code "42601"
             :message "function name must be non-empty"))
    (let* ((is-temp (or (eq skind :temp) (not (null temp-p))))
           (schema-name (cond (is-temp "pg_temp")
                              ((eq skind :user) raw-schema)
                              (t "public")))
           (store-key (if is-temp local-lc key-lc))
           (norm-args (mapcar #'%pg-normalize-func-type arg-types))
           (norm-ret (%pg-normalize-func-type return-type))
           (norm-lang (string-downcase (pg-trim-ws language)))
           (fn-def (make-asql-func-def
                    :name local-lc
                    :schema schema-name
                    :arg-types norm-args
                    :return-type norm-ret
                    :language norm-lang
                    :body body
                    :volatility volatility
                    :strict-p (not (null strict-p))
                    :or-replace-p (not (null or-replace-p))
                    :temp-p is-temp)))
      (with-type-catalog-lock
        ;; Revalidate schema existence atomically under the lock so concurrent
        ;; DROP SCHEMA cannot leave an orphaned function.
        (multiple-value-bind (cur-skind cur-key-lc cur-local-lc cur-raw-schema)
            (%pg-parse-relation-schema-locked db name)
          (declare (ignore cur-key-lc cur-local-lc))
          (when (eq cur-skind :unknown)
            (error 'sql-runtime-error :code "3F000"
                   :message (format nil "schema \"~A\" does not exist" cur-raw-schema)))
          (when (and (not is-temp)
                     (eq cur-skind :unqualified)
                     (not (%pg-schema-known-locked-p db "public")))
            (error 'sql-runtime-error :code "3F000"
                   :message "schema \"public\" does not exist")))
        (let* ((catalog (if is-temp *db-temp-functions* *db-functions*))
               (target-ht (or (gethash db catalog)
                              (setf (gethash db catalog)
                                    (make-hash-table :test 'equal))))
               (existing-list (gethash store-key target-ht))
               (existing (find norm-args existing-list
                               :key #'asql-func-def-arg-types
                               :test #'equal)))
          (cond
            ((and existing (not or-replace-p))
             (error 'sql-runtime-error :code "42723"
                    :message (format nil "function \"~A\" already exists with same argument types"
                                     (%pg-format-func-sig local-lc norm-args))))
            (existing
             (unless (string= (asql-func-def-return-type existing) norm-ret)
               (error 'sql-runtime-error :code "42P13"
                      :message (format nil "cannot change return type of existing function \"~A\""
                                       (%pg-format-func-sig local-lc norm-args))))
             ;; Copy-on-write list replacement so tx snapshots remain intact.
             (setf (gethash store-key target-ht)
                   (cons fn-def (remove existing existing-list :test #'eq))))
            (t
             (setf (gethash store-key target-ht)
                   (cons fn-def existing-list)))))
        (unless is-temp
          (db-mark-schema-dirty db))))
    (make-exec-result :command-p t :tag "CREATE FUNCTION")))

(defun exec-drop-function (db name &key (arg-types nil arg-types-p) if-exists cascade)
  "Drop a PostgreSQL user-defined function from DB's catalog.
When ARG-TYPES is supplied (including NIL for 0-arg), drops that exact signature.
When omitted, drops the unique overload or signals 42725 if ambiguous.
Signals 42883 when missing unless IF-EXISTS is true."
  (declare (ignore cascade))
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP FUNCTION is only supported in PostgreSQL dialect"))
  (with-type-catalog-lock
    (multiple-value-bind (skind key-lc local-lc raw-schema)
        (%pg-parse-relation-schema-locked db name)
      (cond
        ((= (length local-lc) 0)
         (error 'sql-runtime-error :code "42601"
                :message "function name must be non-empty"))
        ((eq skind :unknown)
         (if if-exists
             (return-from exec-drop-function
               (make-exec-result :command-p t :tag "DROP FUNCTION"))
             (error 'sql-runtime-error :code "3F000"
                    :message (format nil "schema \"~A\" does not exist" raw-schema))))
        ((eq skind :pg-catalog)
         (if if-exists
             (return-from exec-drop-function
               (make-exec-result :command-p t :tag "DROP FUNCTION"))
             (error 'sql-runtime-error :code "42883"
                    :message (format nil "function pg_catalog.~A does not exist" local-lc)))))
      (let ((norm-args (when arg-types-p
                         (unless (listp arg-types)
                           (error 'sql-runtime-error :code "42601"
                                  :message "function argument types must be a list"))
                         (mapcar #'%pg-normalize-func-type arg-types))))
        (labels ((pick-target (ht)
                   (when ht
                     (let ((defs (gethash key-lc ht)))
                       (when defs
                         (if arg-types-p
                             (find norm-args defs
                                   :key #'asql-func-def-arg-types
                                   :test #'equal)
                             (if (= (length defs) 1)
                                 (first defs)
                                 (error 'sql-runtime-error :code "42725"
                                        :message (format nil "function name \"~A\" is not unique"
                                                         local-lc)))))))))
          (let* ((mht (gethash db *db-functions*))
                 (tht (gethash db *db-temp-functions*))
                 (target-ht nil)
                 (target-def nil)
                 (is-temp nil))
            (case skind
              (:unqualified
               (when (and (not arg-types-p)
                          tht (gethash key-lc tht)
                          mht (gethash key-lc mht))
                 (error 'sql-runtime-error :code "42725"
                        :message (format nil "function name \"~A\" is not unique"
                                         local-lc)))
               (let ((td (pick-target tht)))
                 (if td
                     (setq target-ht tht target-def td is-temp t)
                     (let ((md (pick-target mht)))
                       (when md
                         (setq target-ht mht target-def md is-temp nil))))))
              (:temp
               (let ((td (pick-target tht)))
                 (when td
                   (setq target-ht tht target-def td is-temp t))))
              ((:main :user)
               (let ((md (pick-target mht)))
                 (when md
                   (setq target-ht mht target-def md is-temp nil)))))
            (unless target-def
              (if if-exists
                  (return-from exec-drop-function
                    (make-exec-result :command-p t :tag "DROP FUNCTION"))
                  (error 'sql-runtime-error :code "42883"
                         :message (format nil "function ~A does not exist"
                                          (if arg-types-p
                                              (%pg-format-func-sig key-lc norm-args)
                                              key-lc)))))
            (let ((remaining (remove target-def (gethash key-lc target-ht) :test #'eq)))
              (if remaining
                  (setf (gethash key-lc target-ht) remaining)
                  (remhash key-lc target-ht)))
            (unless is-temp
              (db-mark-schema-dirty db)))))))
  (make-exec-result :command-p t :tag "DROP FUNCTION"))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL Table Inheritance Catalog (Wave 45 S216)
;;;; ---------------------------------------------------------------------------

(defun %pg-resolve-inherits-target-locked (db rel-name temp temp-p-supplied-p)
  "Resolve REL-NAME to (VALUES key-lc temp-p skind raw-schema local-lc) for the
table inheritance catalog. Caller holds *DB-TYPE-CATALOG-LOCK*. When
TEMP-P-SUPPLIED-P is true, honors TEMP for unqualified names; otherwise follows
PostgreSQL search order (pg_temp shadows public when a temp table, temp view,
or temp inheritance entry exists)."
  (multiple-value-bind (skind key-lc local-lc raw-schema)
      (%pg-parse-relation-schema-locked db rel-name)
    (case skind
      (:temp (values key-lc t skind raw-schema local-lc))
      ((:main :user) (values key-lc nil skind raw-schema local-lc))
      (:pg-catalog (values key-lc nil skind raw-schema local-lc))
      (:unknown (values key-lc nil skind raw-schema local-lc))
      (:unqualified
       (if temp-p-supplied-p
           (values key-lc (not (null temp)) skind raw-schema local-lc)
           (let ((tht (asql-db-temp-tables db))
                 (tvht (asql-db-temp-views db))
                 (tiht (gethash db *db-temp-inherits*)))
             (if (or (and tht (gethash key-lc tht))
                     (and tvht (gethash key-lc tvht))
                     (and tiht (gethash key-lc tiht)))
                 (values key-lc t skind raw-schema local-lc)
                 (values key-lc nil skind raw-schema local-lc))))))))

(defun %pg-inherits-ancestor-p-locked (db target-lc target-temp-p start-lc start-temp-p
                                       &optional visited)
  "Return T if (TARGET-LC . TARGET-TEMP-P) is equal to or reachable as an
ancestor of (START-LC . START-TEMP-P). Cycle-safe. Caller holds
*DB-TYPE-CATALOG-LOCK*."
  (let* ((stp (not (null start-temp-p)))
         (ttp (not (null target-temp-p)))
         (key (cons start-lc stp))
         (seen (or visited (make-hash-table :test 'equal))))
    (when (and (string= start-lc target-lc) (eq stp ttp))
      (return-from %pg-inherits-ancestor-p-locked t))
    (when (gethash key seen)
      (return-from %pg-inherits-ancestor-p-locked nil))
    (setf (gethash key seen) t)
    (let* ((cat (gethash db (if stp *db-temp-inherits* *db-inherits*)))
           (parents (and cat (gethash start-lc cat))))
      (dolist (pspec parents nil)
        (when (%pg-inherits-ancestor-p-locked db target-lc ttp
                                              (car pspec) (cdr pspec) seen)
          (return-from %pg-inherits-ancestor-p-locked t))))))

(defun %pg-collect-inherits-descendants-locked (db rel-lc rel-temp-p)
  "Collect all descendant relation specs (CHILD-LC . CHILD-TEMP-P) below
(REL-LC . REL-TEMP-P) in strict topological post-order (every descendant strictly
precedes all of its ancestors; root excluded). Cycle-safe and handles
cross-persistence (temp inheriting from permanent). Caller holds
*DB-TYPE-CATALOG-LOCK*. Returned specs use freshly copied name strings."
  (let ((seen (make-hash-table :test 'equal))
        (result nil)
        (root-key (cons (copy-seq rel-lc) (not (null rel-temp-p)))))
    (labels ((direct-children-of (plc ptp)
               (let ((children nil))
                 (flet ((scan-cat (cat ctp)
                          (when cat
                            (maphash (lambda (child-lc parents)
                                       (when (some (lambda (pspec)
                                                     (and (string= (car pspec) plc)
                                                          (eq (not (null (cdr pspec))) ptp)))
                                                   parents)
                                         (push (cons (copy-seq child-lc) ctp) children)))
                                     cat))))
                   (scan-cat (gethash db *db-inherits*) nil)
                   (scan-cat (gethash db *db-temp-inherits*) t))
                 children))
             (dfs (lc tp)
               (let ((key (cons lc tp)))
                 (unless (gethash key seen)
                   (setf (gethash key seen) t)
                   (dolist (ckey (direct-children-of lc tp))
                     (dfs (car ckey) (cdr ckey)))
                   (unless (equal key root-key)
                     (push key result))))))
      (dfs (car root-key) (cdr root-key)))
    (nreverse result)))

(defun register-inherits (db child-name parent-names &key (temp nil temp-p-supplied-p))
  "Register inheritance edges for CHILD-NAME inheriting from PARENT-NAMES in DB.
All validation completes before any catalog mutation (atomic):
- schema scoping (42501/3F000/42601)
- missing parent relation (42P01)
- non-table parent (views, partitioned tables -> 42809)
- cross-persistence (permanent cannot inherit from temp -> 42P16)
- duplicate parent (42710)
- self-inheritance / multi-hop cycles (42P17)
Stores a deep-copied parent-spec list (PARENT-LC . PARENT-TEMP-P), marks schema
dirty for permanent entries, and returns a fresh deep copy."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "table inheritance is only supported in PostgreSQL dialect"))
  (unless (and (stringp child-name) (> (length (pg-trim-ws child-name)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "child table name must be a non-empty string"))
  (unless (listp parent-names)
    (error 'sql-runtime-error :code "42601"
           :message "INHERITS parent names must be a list"))
  (when (null parent-names)
    (return-from register-inherits nil))
  (with-type-catalog-lock
    (multiple-value-bind (child-lc child-temp-p cskind craw-schema child-local-lc)
        (%pg-resolve-inherits-target-locked db child-name temp temp-p-supplied-p)
      (cond
        ((eq cskind :pg-catalog)
         (error 'sql-runtime-error :code "42501"
                :message "permission denied for schema \"pg_catalog\""))
        ((eq cskind :unknown)
         (error 'sql-runtime-error :code "3F000"
                :message (format nil "schema \"~A\" does not exist" craw-schema)))
        ((and temp (member cskind '(:main :user) :test #'eq))
         (error 'sql-runtime-error :code "42601"
                :message "cannot create temporary relation in non-temporary schema"))
        ((or (zerop (length child-lc)) (zerop (length child-local-lc)))
         (error 'sql-runtime-error :code "42601"
                :message "child table name must be non-empty")))
      (let* ((child-spec (cons child-lc child-temp-p))
             (parent-specs nil)
             (tht (asql-db-temp-tables db))
             (mht (asql-db-tables db))
             (tvht (asql-db-temp-views db))
             (mvht (asql-db-views db)))
        (dolist (pname parent-names)
          (unless (and (stringp pname) (> (length (pg-trim-ws pname)) 0))
            (error 'sql-runtime-error :code "42601"
                   :message "parent table name must be a non-empty string"))
          (multiple-value-bind (plc ptemp-p pskind praw-schema p-local-lc)
              (%pg-resolve-inherits-target-locked db pname nil nil)
            (cond
              ((eq pskind :pg-catalog)
               (error 'sql-runtime-error :code "42501"
                      :message "permission denied for schema \"pg_catalog\""))
              ((eq pskind :unknown)
               (error 'sql-runtime-error :code "3F000"
                      :message (format nil "schema \"~A\" does not exist" praw-schema)))
              ((or (zerop (length plc)) (zerop (length p-local-lc)))
               (error 'sql-runtime-error :code "42601"
                      :message "parent table name must be non-empty")))
            ;; Parent relation must exist and be a regular (non-partitioned) table.
            (let* ((ptbl-ht (if ptemp-p tht mht))
                   (pview-ht (if ptemp-p tvht mvht))
                   (ptbl (and ptbl-ht (gethash plc ptbl-ht)))
                   (pview (and pview-ht (gethash plc pview-ht)))
                   (part-ht (gethash db (if ptemp-p *db-temp-partitions* *db-partitions*)))
                   (pdef (and part-ht (gethash plc part-ht))))
              (cond
                ((and (null ptbl) pview)
                 (error 'sql-runtime-error :code "42809"
                        :message (format nil "\"~A\" is not a table" plc)))
                ((null ptbl)
                 (error 'sql-runtime-error :code "42P01"
                        :message (format nil "relation \"~A\" does not exist" plc)))
                (pdef
                 (error 'sql-runtime-error :code "42809"
                        :message (format nil "cannot inherit from partitioned table \"~A\"" plc)))))
            ;; Permanent relations may not inherit from temporary relations.
            (when (and (not child-temp-p) ptemp-p)
              (error 'sql-runtime-error :code "42P16"
                     :message (format nil "permanent relation \"~A\" cannot inherit from temporary relation \"~A\""
                                      child-lc plc)))
            (let ((pspec (cons (copy-seq plc) (not (null ptemp-p)))))
              (when (member pspec parent-specs :test #'equal)
                (error 'sql-runtime-error :code "42710"
                       :message (format nil "relation \"~A\" appears more than once in inheritance list"
                                        plc)))
              (when (equal pspec child-spec)
                (error 'sql-runtime-error :code "42P17"
                       :message (format nil "table \"~A\" cannot inherit from itself"
                                        child-lc)))
              (when (%pg-inherits-ancestor-p-locked db child-lc child-temp-p plc ptemp-p)
                (error 'sql-runtime-error :code "42P17"
                       :message (format nil "circular inheritance involving \"~A\" and \"~A\""
                                        child-lc plc)))
              (push pspec parent-specs))))
        (let* ((immutable (%copy-inherits-parents (nreverse parent-specs)))
               (catalog (if child-temp-p *db-temp-inherits* *db-inherits*))
               (target-ht (or (gethash db catalog)
                              (setf (gethash db catalog)
                                    (make-hash-table :test 'equal)))))
          ;; Copy-on-write replacement keeps tx snapshots isolated.
          (setf (gethash (copy-seq child-lc) target-ht) immutable)
          (unless child-temp-p
            (db-mark-schema-dirty db))
          (%copy-inherits-parents immutable))))))

(defun find-inherits-parents (db rel-name &key (temp nil temp-p-supplied-p))
  "Return a deep-copied parent-spec list ((PARENT-LC . PARENT-TEMP-P) ...)
for REL-NAME in DB, or NIL if none or non-PG dialect."
  (unless (postgres-dialect-p)
    (return-from find-inherits-parents nil))
  (unless (and (stringp rel-name) (> (length (pg-trim-ws rel-name)) 0))
    (return-from find-inherits-parents nil))
  (with-type-catalog-lock
    (multiple-value-bind (rel-lc rel-temp-p skind)
        (%pg-resolve-inherits-target-locked db rel-name temp temp-p-supplied-p)
      (when (and rel-lc (not (member skind '(:unknown :pg-catalog))))
        (let ((cat (gethash db (if rel-temp-p *db-temp-inherits* *db-inherits*))))
          (when cat
            (%copy-inherits-parents (gethash rel-lc cat))))))))

(defun collect-inherits-descendants (db rel-name &key (temp nil temp-p-supplied-p))
  "Return all descendant relation specs (CHILD-LC . CHILD-TEMP-P) for REL-NAME
in DB via cycle-safe topological post-order DFS (every descendant precedes all
ancestors; root excluded), or NIL if none or non-PG dialect."
  (unless (postgres-dialect-p)
    (return-from collect-inherits-descendants nil))
  (unless (and (stringp rel-name) (> (length (pg-trim-ws rel-name)) 0))
    (return-from collect-inherits-descendants nil))
  (with-type-catalog-lock
    (multiple-value-bind (rel-lc rel-temp-p skind)
        (%pg-resolve-inherits-target-locked db rel-name temp temp-p-supplied-p)
      (when (and rel-lc (not (member skind '(:unknown :pg-catalog))))
        (%pg-collect-inherits-descendants-locked db rel-lc rel-temp-p)))))

(defun %pg-inherits-collapse-ws (s)
  (with-output-to-string (out)
    (let ((in-ws nil))
      (dotimes (i (length s))
        (let ((ch (char s i)))
          (if (sql-ws-p ch)
              (unless in-ws
                (write-char #\Space out)
                (setq in-ws t))
              (progn
                (write-char ch out)
                (setq in-ws nil))))))))

(defun %pg-split-type-typmod (s)
  "Split S (trimmed, uppercased) into (VALUES base-no-typmod typmod-or-nil).
Handles trailing `VARCHAR(10)' and infix `TIMESTAMP(3) WITH TIME ZONE'."
  (let* ((lp (position #\( s))
         (rp (and lp (position #\) s :start lp))))
    (if (and lp rp (> rp lp))
        (let* ((prefix (pg-trim-ws (subseq s 0 lp)))
               (inner-raw (subseq s (1+ lp) rp))
               (suffix (pg-trim-ws (subseq s (1+ rp))))
               (base (%pg-inherits-collapse-ws
                      (if (> (length suffix) 0)
                          (concatenate 'string prefix " " suffix)
                          prefix)))
               (typmod (with-output-to-string (out)
                         (let ((in-ws nil)
                               (seen-char nil)
                               (after-comma nil))
                           (dotimes (i (length inner-raw))
                             (let ((ch (char inner-raw i)))
                               (cond
                                 ((sql-ws-p ch)
                                  (when (and seen-char (not after-comma))
                                    (setq in-ws t)))
                                 ((char= ch #\,)
                                  (write-char #\, out)
                                  (setq in-ws nil seen-char t after-comma t))
                                 (t
                                  (when in-ws (write-char #\Space out))
                                  (write-char ch out)
                                  (setq in-ws nil seen-char t after-comma nil)))))))))
          (values base (if (> (length typmod) 0) typmod nil)))
        (values (%pg-inherits-collapse-ws s) nil))))

(defun %pg-inherits-canonical-base (base)
  "Map an uppercase PG base type name BASE to its canonical PG 17.12 type keyword
(or uppercase string for custom/unknown types), or NIL if empty."
  (cond
    ((zerop (length base)) nil)
    ((member base '("INT" "INTEGER" "INT4" "SERIAL" "SERIAL4") :test #'string=) :int4)
    ((member base '("INT2" "SMALLINT" "SMALLSERIAL" "SERIAL2") :test #'string=) :int2)
    ((member base '("INT8" "BIGINT" "BIGSERIAL" "SERIAL8") :test #'string=) :int8)
    ((member base '("NUMERIC" "DECIMAL") :test #'string=) :numeric)
    ((member base '("REAL" "FLOAT4") :test #'string=) :float4)
    ((member base '("DOUBLE PRECISION" "FLOAT8" "FLOAT") :test #'string=) :float8)
    ((string= base "TEXT") :text)
    ((member base '("VARCHAR" "CHARACTER VARYING") :test #'string=) :varchar)
    ((member base '("CHAR" "CHARACTER" "BPCHAR") :test #'string=) :bpchar)
    ((string= base "NAME") :name)
    ((member base '("BOOL" "BOOLEAN") :test #'string=) :bool)
    ((string= base "INET") :inet)
    ((string= base "CIDR") :cidr)
    ((string= base "MACADDR") :macaddr)
    ((string= base "MACADDR8") :macaddr8)
    ((string= base "UUID") :uuid)
    ((string= base "BYTEA") :bytea)
    ((string= base "JSONB") :jsonb)
    ((string= base "JSON") :json)
    ((string= base "DATE") :date)
    ((member base '("TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE") :test #'string=) :timestamp)
    ((member base '("TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE") :test #'string=) :timestamptz)
    ((member base '("TIME" "TIME WITHOUT TIME ZONE") :test #'string=) :time)
    ((member base '("TIMETZ" "TIME WITH TIME ZONE") :test #'string=) :timetz)
    ((string= base "INTERVAL") :interval)
    (t base)))

(defun %pg-parse-pos-int-typmod (typmod)
  "If TYPMOD is a pure decimal integer string, return its integer value; else NIL."
  (when (and (stringp typmod)
             (> (length typmod) 0)
             (every #'digit-char-p typmod))
    (parse-integer typmod)))

(defun %pg-inherits-type-key (ci)
  "Return strict canonical PG 17.12 type key (base . typmod) or (:array base . typmod)
for COLINFO CI, or NIL if untyped.
- Bare CHAR / CHARACTER default to typmod \"1\"; bare BPCHAR keeps NIL typmod.
- NUMERIC(p) / DECIMAL(p) normalize to typmod \"p,0\".
- FLOAT(p) maps 1..24 -> :float4 and 25..53 -> :float8 (with NIL typmod)."
  (when (and ci (stringp (colinfo-type ci)))
    (let ((trimmed (pg-trim-ws (colinfo-type ci))))
      (when (> (length trimmed) 0)
        (let ((norm (or (%pg-normalize-underscore-array-type trimmed) trimmed)))
          (multiple-value-bind (elem arr-p) (%pg-strip-all-array-suffixes norm)
            (let* ((dot (position #\. elem))
                   (schema (and dot (string-downcase (pg-trim-ws (subseq elem 0 dot)))))
                   (unqual (if (and dot (string= schema "pg_catalog"))
                               (pg-trim-ws (subseq elem (1+ dot)))
                               elem)))
              (multiple-value-bind (base typmod)
                  (%pg-split-type-typmod (string-upcase (pg-trim-ws unqual)))
                (let ((canon (%pg-inherits-canonical-base base))
                      (eff-typmod typmod))
                  (cond
                    ;; Only bare CHAR / CHARACTER default to length 1; bare BPCHAR does not.
                    ((and (null eff-typmod)
                          (member base '("CHAR" "CHARACTER") :test #'string=))
                     (setq eff-typmod "1"))
                    ;; NUMERIC(p) == NUMERIC(p,0).
                    ((and (eq canon :numeric)
                          eff-typmod
                          (not (position #\, eff-typmod))
                          (%pg-parse-pos-int-typmod eff-typmod))
                     (setq eff-typmod (concatenate 'string eff-typmod ",0")))
                    ;; FLOAT(p): 1..24 -> real (:float4), 25..53 -> double precision (:float8).
                    ((and (string= base "FLOAT") eff-typmod)
                     (let ((p (%pg-parse-pos-int-typmod eff-typmod)))
                       (when p
                         (cond
                           ((and (>= p 1) (<= p 24))
                            (setq canon :float4 eff-typmod nil))
                           ((and (>= p 25) (<= p 53))
                            (setq canon :float8 eff-typmod nil)))))))
                  (cond
                    ((null canon) nil)
                    (arr-p (list* :array canon eff-typmod))
                    (t (cons canon eff-typmod))))))))))))

(defun %pg-colinfo-has-default-p (ci)
  (or (not (null (colinfo-default ci)))
      (and (stringp (colinfo-default-text ci))
           (> (length (pg-trim-ws (colinfo-default-text ci))) 0))))

(defun %pg-colinfo-generated-p (ci)
  (or (not (null (colinfo-generated-expr ci)))
      (and (stringp (colinfo-generated-text ci))
           (> (length (pg-trim-ws (colinfo-generated-text ci))) 0))))

(defun %pg-ast-equal-p (a b)
  "Case-sensitive structural equality for SQL AST expressions and literals.
Avoids EQUALP's case-insensitive string/character comparison (and 1 == 1.0) so
'Foo' and 'foo' never falsely match."
  (cond
    ((eq a b) t)
    ((stringp a) (and (stringp b) (string= a b)))
    ((characterp a) (and (characterp b) (char= a b)))
    ((numberp a) (and (numberp b) (eql a b)))
    ((symbolp a) nil)
    ((consp a)
     (and (consp b)
          (%pg-ast-equal-p (car a) (car b))
          (%pg-ast-equal-p (cdr a) (cdr b))))
    ((vectorp a)
     (and (vectorp b)
          (not (stringp b))
          (= (length a) (length b))
          (dotimes (i (length a) t)
            (unless (%pg-ast-equal-p (aref a i) (aref b i))
              (return nil)))))
    ((equal a b) t)
    ((not (eq (type-of a) (type-of b))) nil)
    ((lit-expr-p a)
     (and (eq (not (null (lit-expr-bool-p a)))
              (not (null (lit-expr-bool-p b))))
          (%pg-ast-equal-p (lit-expr-value a) (lit-expr-value b))))
    ((col-expr-p a)
     (and (%pg-ast-equal-p (col-expr-table a) (col-expr-table b))
          (%pg-ast-equal-p (col-expr-name a) (col-expr-name b))))
    ((star-expr-p a)
     (%pg-ast-equal-p (star-expr-table a) (star-expr-table b)))
    ((unary-expr-p a)
     (and (eq (unary-expr-op a) (unary-expr-op b))
          (%pg-ast-equal-p (unary-expr-arg a) (unary-expr-arg b))))
    ((binary-expr-p a)
     (and (eq (binary-expr-op a) (binary-expr-op b))
          (%pg-ast-equal-p (binary-expr-left a) (binary-expr-left b))
          (%pg-ast-equal-p (binary-expr-right a) (binary-expr-right b))))
    ((func-expr-p a)
     (and (%pg-ast-equal-p (func-expr-name a) (func-expr-name b))
          (eq (not (null (func-expr-distinct a)))
              (not (null (func-expr-distinct b))))
          (eq (not (null (func-expr-star a)))
              (not (null (func-expr-star b))))
          (%pg-ast-equal-p (func-expr-args a) (func-expr-args b))
          (%pg-ast-equal-p (func-expr-filter a) (func-expr-filter b))
          (%pg-ast-equal-p (func-expr-over a) (func-expr-over b))
          (%pg-ast-equal-p (func-expr-order-by a) (func-expr-order-by b))))
    ((case-expr-p a)
     (and (%pg-ast-equal-p (case-expr-operand a) (case-expr-operand b))
          (%pg-ast-equal-p (case-expr-whens a) (case-expr-whens b))
          (%pg-ast-equal-p (case-expr-else a) (case-expr-else b))))
    ((cast-expr-p a)
     (and (%pg-ast-equal-p (cast-expr-arg a) (cast-expr-arg b))
          (%pg-ast-equal-p (cast-expr-type a) (cast-expr-type b))))
    ((between-expr-p a)
     (and (eq (not (null (between-expr-not-p a)))
              (not (null (between-expr-not-p b))))
          (%pg-ast-equal-p (between-expr-arg a) (between-expr-arg b))
          (%pg-ast-equal-p (between-expr-low a) (between-expr-low b))
          (%pg-ast-equal-p (between-expr-high a) (between-expr-high b))))
    ((in-expr-p a)
     (and (eq (not (null (in-expr-not-p a)))
              (not (null (in-expr-not-p b))))
          (null (in-expr-query a))
          (null (in-expr-query b))
          (%pg-ast-equal-p (in-expr-arg a) (in-expr-arg b))
          (%pg-ast-equal-p (in-expr-items a) (in-expr-items b))))
    ((like-expr-p a)
     (and (eq (not (null (like-expr-not-p a)))
              (not (null (like-expr-not-p b))))
          (eq (not (null (like-expr-glob-p a)))
              (not (null (like-expr-glob-p b))))
          (eq (not (null (like-expr-ilike-p a)))
              (not (null (like-expr-ilike-p b))))
          (%pg-ast-equal-p (like-expr-arg a) (like-expr-arg b))
          (%pg-ast-equal-p (like-expr-pattern a) (like-expr-pattern b))
          (%pg-ast-equal-p (like-expr-escape a) (like-expr-escape b))))
    ((match-expr-p a)
     (and (%pg-ast-equal-p (match-expr-left a) (match-expr-left b))
          (%pg-ast-equal-p (match-expr-right a) (match-expr-right b))))
    ((is-null-expr-p a)
     (and (eq (not (null (is-null-expr-not-p a)))
              (not (null (is-null-expr-not-p b))))
          (%pg-ast-equal-p (is-null-expr-arg a) (is-null-expr-arg b))))
    ((is-distinct-expr-p a)
     (and (eq (not (null (is-distinct-expr-not-p a)))
              (not (null (is-distinct-expr-not-p b))))
          (%pg-ast-equal-p (is-distinct-expr-left a) (is-distinct-expr-left b))
          (%pg-ast-equal-p (is-distinct-expr-right a) (is-distinct-expr-right b))))
    ((row-expr-p a)
     (%pg-ast-equal-p (row-expr-items a) (row-expr-items b)))
    ((collate-expr-p a)
     (and (%pg-ast-equal-p (collate-expr-arg a) (collate-expr-arg b))
          (%pg-ast-equal-p (collate-expr-collation a) (collate-expr-collation b))))
    ((param-expr-p a)
     (eql (param-expr-index a) (param-expr-index b)))
    (t nil)))

(defun %pg-colinfo-defaults-equal-p (a b)
  (if (and (not (null (colinfo-default a)))
           (not (null (colinfo-default b))))
      (%pg-ast-equal-p (colinfo-default a) (colinfo-default b))
      (let ((ta (and (stringp (colinfo-default-text a)) (pg-trim-ws (colinfo-default-text a))))
            (tb (and (stringp (colinfo-default-text b)) (pg-trim-ws (colinfo-default-text b)))))
        (and ta tb (> (length ta) 0) (string= ta tb)))))

(defun %pg-colinfo-gen-equal-p (a b)
  (and (eq (not (null (colinfo-generated-stored-p a)))
           (not (null (colinfo-generated-stored-p b))))
       (if (and (not (null (colinfo-generated-expr a)))
                (not (null (colinfo-generated-expr b))))
           (%pg-ast-equal-p (colinfo-generated-expr a) (colinfo-generated-expr b))
           (let ((ta (and (stringp (colinfo-generated-text a))
                          (pg-trim-ws (colinfo-generated-text a))))
                 (tb (and (stringp (colinfo-generated-text b))
                          (pg-trim-ws (colinfo-generated-text b)))))
             (and ta tb (> (length ta) 0) (string= ta tb))))))

(defun %pg-merge-checks (existing-checks new-checks)
  "Return a new list combining EXISTING-CHECKS and NEW-CHECKS without EQUAL duplicates.
Scope note: named-constraint identity and same-name/different-expression conflict
detection are unavailable because colinfo-checks and asql-table-checks store
unnamed AST expression lists."
  (let ((acc (copy-list existing-checks)))
    (dolist (chk new-checks acc)
      (unless (member chk acc :test #'equal)
        (setq acc (nconc acc (list chk)))))))

(defun %pg-check-inherits-col-compat (existing incoming)
  (let ((ek (%pg-inherits-type-key existing))
        (ik (%pg-inherits-type-key incoming)))
    (when (and ek ik (not (equal ek ik)))
      (error 'sql-runtime-error :code "42804"
             :message (format nil "column \"~A\" has a type conflict (~A versus ~A)"
                              (colinfo-name existing)
                              (or (colinfo-type existing) "")
                              (or (colinfo-type incoming) "")))))
  (let ((ec (string-upcase (or (colinfo-collation existing) "BINARY")))
        (ic (string-upcase (or (colinfo-collation incoming) "BINARY"))))
    (unless (string= ec ic)
      (error 'sql-runtime-error :code "42P21"
             :message (format nil "column \"~A\" has a collation conflict (~A versus ~A)"
                              (colinfo-name existing) ec ic)))))

(defun %pg-copy-inherited-colinfo (pc)
  "Copy parent COLINFO for inheritance without inheriting PK/UNIQUE/FK/identity constraints."
  (let ((c (copy-colinfo pc)))
    (setf (colinfo-primary-key c) nil
          (colinfo-pk-ordinal c) 0
          (colinfo-pk-desc c) nil
          (colinfo-autoincrement c) nil
          (colinfo-unique c) nil
          (colinfo-fks c) nil
          (colinfo-checks c) (copy-list (colinfo-checks pc)))
    (when (%pg-colinfo-generated-p c)
      (setf (colinfo-default c) nil
            (colinfo-default-text c) nil))
    c))

(defun %pg-copy-own-colinfo (cc)
  (let ((c (copy-colinfo cc)))
    (setf (colinfo-checks c) (copy-list (colinfo-checks cc))
          (colinfo-fks c) (copy-list (colinfo-fks cc)))
    (when (and (%pg-colinfo-generated-p c) (%pg-colinfo-has-default-p c))
      (error 'sql-runtime-error :code "42P16"
             :message (format nil "column \"~A\" cannot have both a DEFAULT and a GENERATED expression"
                              (colinfo-name c))))
    c))

(defun merge-inherited-columns (db child-cols parent-tbls)
  "Merge parent columns (from PARENT-TBLS) with CHILD-COLS (list or vector of
COLINFO) following PostgreSQL 17.12 inheritance rules:
- Rejects NIL parent entries (42P01) and non-table parent entries (42809).
- Parent columns appear before child's own new columns.
- Matching column names (case-insensitive) across parents or parent+child are
  merged: canonical types and typmods must match (42804), collations must match
  (42P21), NOT NULL is OR'd, and column CHECKs are merged without duplicates.
- Conflicting inherited DEFAULTs or generation expressions raise 42P16 unless
  explicitly overridden by the child column.
- Generated columns and DEFAULTs cannot be combined on the same column (42P16).
- Parent PK/UNIQUE/FK/identity metadata are not inherited; child declarations apply.
Returns (VALUES merged-colinfo-list inherited-check-exprs)."
  (declare (ignore db))
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "table inheritance is only supported in PostgreSQL dialect"))
  (let ((col-map (make-hash-table :test 'equal))
        (seen-child (make-hash-table :test 'equal))
        (default-conflicts (make-hash-table :test 'equal))
        (gen-conflicts (make-hash-table :test 'equal))
        (order nil)
        (inherited-checks nil)
        (child-list (if (vectorp child-cols)
                        (coerce child-cols 'list)
                        child-cols))
        (parent-list (if (vectorp parent-tbls)
                         (coerce parent-tbls 'list)
                         parent-tbls)))
    ;; 1. Walk parent tables in declared INHERITS order.
    (dolist (ptbl parent-list)
      (when (null ptbl)
        (error 'sql-runtime-error :code "42P01"
               :message "inherited parent relation does not exist"))
      (unless (asql-table-p ptbl)
        (error 'sql-runtime-error :code "42809"
               :message "inherited parent is not a table"))
      (setq inherited-checks
            (%pg-merge-checks inherited-checks (asql-table-checks ptbl)))
      (let ((pcols (asql-table-columns ptbl)))
        (dotimes (i (length pcols))
          (let* ((pc (aref pcols i))
                 (pname (colinfo-name pc)))
            (unless (and (stringp pname) (> (length pname) 0))
              (error 'sql-runtime-error :code "42601"
                     :message "parent column name must be a non-empty string"))
            (when (and (%pg-colinfo-generated-p pc)
                       (%pg-colinfo-has-default-p pc))
              (error 'sql-runtime-error :code "42P16"
                     :message (format nil "column \"~A\" cannot have both a DEFAULT and a GENERATED expression"
                                      pname)))
            (let* ((ckey (string-downcase pname))
                   (existing (gethash ckey col-map)))
              (if (null existing)
                  (progn
                    (setf (gethash ckey col-map) (%pg-copy-inherited-colinfo pc))
                    (push ckey order))
                (let ((ex-gen-p (%pg-colinfo-generated-p existing))
                      (pc-gen-p (%pg-colinfo-generated-p pc))
                      (ex-def-p (%pg-colinfo-has-default-p existing))
                      (pc-def-p (%pg-colinfo-has-default-p pc)))
                  (%pg-check-inherits-col-compat existing pc)
                  (setf (colinfo-not-null existing)
                        (or (colinfo-not-null existing) (colinfo-not-null pc))
                        (colinfo-not-null-declared existing)
                        (or (colinfo-not-null-declared existing)
                            (colinfo-not-null-declared pc))
                        (colinfo-checks existing)
                        (%pg-merge-checks (colinfo-checks existing)
                                          (colinfo-checks pc)))
                  (when (and (not (colinfo-type-given existing))
                             (colinfo-type-given pc))
                    (setf (colinfo-type existing) (colinfo-type pc)
                          (colinfo-type-given existing) t))
                  (cond
                    ((and ex-gen-p pc-gen-p)
                     (unless (%pg-colinfo-gen-equal-p existing pc)
                       (setf (gethash ckey gen-conflicts) t)))
                    ((or (and ex-gen-p pc-def-p)
                         (and pc-gen-p ex-def-p))
                     (error 'sql-runtime-error :code "42P16"
                            :message (format nil "column \"~A\" mixes generated and default inheritance"
                                             (colinfo-name existing))))
                    (pc-gen-p
                     (setf (colinfo-generated-expr existing) (colinfo-generated-expr pc)
                           (colinfo-generated-text existing) (colinfo-generated-text pc)
                           (colinfo-generated-stored-p existing) (colinfo-generated-stored-p pc)
                           (colinfo-default existing) nil
                           (colinfo-default-text existing) nil))
                    ((and ex-def-p pc-def-p)
                     (unless (%pg-colinfo-defaults-equal-p existing pc)
                       (setf (gethash ckey default-conflicts) t)))
                    ((and (not ex-def-p) pc-def-p (not ex-gen-p))
                     (setf (colinfo-default existing) (colinfo-default pc)
                           (colinfo-default-text existing) (colinfo-default-text pc)))))))))))
    ;; 2. Walk child's own columns, merging with inherited columns or appending.
    (dolist (cc child-list)
      (let ((cname (colinfo-name cc)))
        (unless (and (stringp cname) (> (length cname) 0))
          (error 'sql-runtime-error :code "42601"
                 :message "child column name must be a non-empty string"))
        (let ((ckey (string-downcase cname)))
        (when (gethash ckey seen-child)
          (error 'sql-runtime-error :code "42701"
                 :message (format nil "duplicate column name: ~A" cname)))
        (setf (gethash ckey seen-child) t)
        (let ((existing (gethash ckey col-map)))
          (if (null existing)
              (progn
                (setf (gethash ckey col-map) (%pg-copy-own-colinfo cc))
                (push ckey order))
              (let ((ex-gen-p (%pg-colinfo-generated-p existing))
                    (cc-gen-p (%pg-colinfo-generated-p cc))
                    (cc-def-p (%pg-colinfo-has-default-p cc)))
                (when (and cc-gen-p cc-def-p)
                  (error 'sql-runtime-error :code "42P16"
                         :message (format nil "column \"~A\" cannot have both a DEFAULT and a GENERATED expression"
                                          (colinfo-name cc))))
                (%pg-check-inherits-col-compat existing cc)
                (setf (colinfo-not-null existing)
                      (or (colinfo-not-null existing) (colinfo-not-null cc))
                      (colinfo-not-null-declared existing)
                      (or (colinfo-not-null-declared existing)
                          (colinfo-not-null-declared cc))
                      (colinfo-checks existing)
                      (%pg-merge-checks (colinfo-checks existing)
                                        (colinfo-checks cc))
                      (colinfo-primary-key existing) (colinfo-primary-key cc)
                      (colinfo-pk-ordinal existing) (colinfo-pk-ordinal cc)
                      (colinfo-pk-desc existing) (colinfo-pk-desc cc)
                      (colinfo-autoincrement existing) (colinfo-autoincrement cc)
                      (colinfo-unique existing) (colinfo-unique cc)
                      (colinfo-fks existing) (copy-list (colinfo-fks cc)))
                (when (colinfo-type-given cc)
                  (setf (colinfo-type existing) (colinfo-type cc)
                        (colinfo-type-given existing) t))
                (cond
                  (cc-gen-p
                   (setf (colinfo-generated-expr existing) (colinfo-generated-expr cc)
                         (colinfo-generated-text existing) (colinfo-generated-text cc)
                         (colinfo-generated-stored-p existing) (colinfo-generated-stored-p cc)
                         (colinfo-default existing) nil
                         (colinfo-default-text existing) nil)
                   (remhash ckey default-conflicts)
                   (remhash ckey gen-conflicts))
                  (cc-def-p
                   (when ex-gen-p
                     (error 'sql-runtime-error :code "42P16"
                            :message (format nil "column \"~A\" inherits from generated column but specifies default"
                                             (colinfo-name existing))))
                   (setf (colinfo-default existing) (colinfo-default cc)
                         (colinfo-default-text existing) (colinfo-default-text cc))
                   (remhash ckey default-conflicts)))))))))
    ;; 3. Enforce unresolved parent conflicts and final invariants.
    (let ((merged (mapcar (lambda (ckey)
                            (let ((col (gethash ckey col-map)))
                              (when (gethash ckey default-conflicts)
                                (error 'sql-runtime-error :code "42P16"
                                       :message (format nil "column \"~A\" inherits conflicting default values"
                                                        (colinfo-name col))))
                              (when (gethash ckey gen-conflicts)
                                (error 'sql-runtime-error :code "42P16"
                                       :message (format nil "column \"~A\" inherits conflicting generation expressions"
                                                        (colinfo-name col))))
                              (when (and (%pg-colinfo-generated-p col)
                                         (%pg-colinfo-has-default-p col))
                                (error 'sql-runtime-error :code "42P16"
                                       :message (format nil "column \"~A\" cannot have both a DEFAULT and a GENERATED expression"
                                                        (colinfo-name col))))
                              col))
                          (nreverse order))))
      (values merged inherited-checks))))

(defun cleanup-inherits-on-drop (db rel-name &key (temp nil temp-p-supplied-p) cascade)
  "Clean up table inheritance catalog entries when REL-NAME is dropped in DB.
Raises SQLSTATE 2BP01 if REL-NAME still has child tables and CASCADE is nil.
Removes REL-NAME's own child entry (and all descendant entries when CASCADE is
true), marks schema dirty if any permanent entry changes, and returns the list
of descendant (LOWER-NAME . TEMP-P) conses when CASCADE is true (NIL otherwise)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "table inheritance is only supported in PostgreSQL dialect"))
  (unless (and (stringp rel-name) (> (length (pg-trim-ws rel-name)) 0))
    (return-from cleanup-inherits-on-drop nil))
  (with-type-catalog-lock
    (multiple-value-bind (rel-lc rel-temp-p skind)
        (%pg-resolve-inherits-target-locked db rel-name temp temp-p-supplied-p)
      (when (or (null rel-lc) (member skind '(:unknown :pg-catalog)))
        (return-from cleanup-inherits-on-drop nil))
      (let ((descendants (%pg-collect-inherits-descendants-locked db rel-lc rel-temp-p)))
        (when (and descendants (not cascade))
          (error 'sql-runtime-error :code "2BP01"
                 :message (format nil "cannot drop table ~A because other objects depend on it"
                                  rel-lc)))
        (let ((dirty-p nil))
          (flet ((drop-entry (lc tp)
                   (let ((cat (gethash db (if tp *db-temp-inherits* *db-inherits*))))
                     (when (and cat (gethash lc cat))
                       (remhash lc cat)
                       (unless tp
                         (setq dirty-p t))))))
            (drop-entry rel-lc rel-temp-p)
            (when cascade
              (dolist (dspec descendants)
                (drop-entry (car dspec) (cdr dspec)))))
          (when dirty-p
            (db-mark-schema-dirty db)))
        (when cascade
          descendants)))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL Schema Catalog (Wave 46 S222)
;;;; ---------------------------------------------------------------------------

(defparameter *pg-builtin-schemas*
  '("information_schema" "pg_catalog" "pg_temp" "public")
  "Built-in PostgreSQL schemas recognized by the schema catalog.")

(defparameter *pg-system-schemas*
  '("information_schema" "pg_catalog" "pg_temp")
  "System PostgreSQL schemas that cannot be dropped.")

(defun %pg-schema-reserved-prefix-p (lower-name)
  "True when LOWER-NAME begins with the reserved PostgreSQL `pg_' prefix."
  (and (stringp lower-name)
       (>= (length lower-name) 3)
       (string= lower-name "pg_" :end1 3)))

(defun %pg-schema-exists-locked (db lower-name)
  "Return T if LOWER-NAME is an active built-in or registered schema in DB.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (let* ((ht (gethash db *db-schemas*))
         (entry (and ht (gethash lower-name ht))))
    (if entry
        (not (getf entry :dropped))
        (not (null (member lower-name *pg-builtin-schemas* :test #'string=))))))

(defun %pg-key-in-schema-p (key schema-lc)
  "True when catalog KEY belongs to schema SCHEMA-LC.
Matches `<schema-lc>.' prefix (case-insensitive); for `public', also matches
unqualified keys (no `.' separator)."
  (when (stringp key)
    (let ((dot (position #\. key)))
      (if dot
          (and (= dot (length schema-lc))
               (string-equal key schema-lc :end1 dot))
          (string= schema-lc "public")))))

(defun %pg-proper-list-p (obj)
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

(defun %pg-sequence-catalog-map-locked ()
  "Return the `*db-pg-sequences*' weak hash table when bound, or NIL.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (when (boundp '*db-pg-sequences*)
    (let ((m (symbol-value '*db-pg-sequences*)))
      (when (hash-table-p m) m))))

(defun %pg-sequence-key-in-schema-p (key schema-lc)
  "True when structured sequence catalog KEY (SCHEMA . BASE) belongs to SCHEMA-LC."
  (and (consp key)
       (stringp (car key))
       (stringp (cdr key))
       (string-equal (car key) schema-lc)))

(defun %pg-collect-schema-dependents-locked (db schema-lc)
  "Collect dependent (KIND . NAME) specs belonging to SCHEMA-LC in DB across
main tables, views, composite types, domains, partitions, functions, inherits,
and permanent sequences (when `*db-pg-sequences*' is bound). Returns freshly
copied name strings in deterministic sorted order per kind.
Caller holds *DB-TYPE-CATALOG-LOCK*."
  (let ((deps nil))
    (flet ((scan-ht (ht kind)
             (when ht
               (let ((matched nil))
                 (maphash (lambda (k v)
                            (declare (ignore v))
                            (when (%pg-key-in-schema-p k schema-lc)
                              (push (copy-seq k) matched)))
                          ht)
                 (dolist (k (sort matched #'string<))
                   (push (cons kind k) deps))))))
      (scan-ht (asql-db-tables db) :table)
      (scan-ht (asql-db-views db) :view)
      (scan-ht (gethash db *db-composite-types*) :type)
      (scan-ht (gethash db *db-domains*) :domain)
      (scan-ht (gethash db *db-partitions*) :partition)
      (scan-ht (gethash db *db-functions*) :function)
      (scan-ht (gethash db *db-inherits*) :inherits))
    (let* ((seq-map (%pg-sequence-catalog-map-locked))
           (seq-ht (and seq-map (gethash db seq-map))))
      (when (hash-table-p seq-ht)
        (let ((matched nil))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (when (%pg-sequence-key-in-schema-p k schema-lc)
                       (push (concatenate 'string (car k) "." (cdr k)) matched)))
                   seq-ht)
          (dolist (name (sort matched #'string<))
            (push (cons :sequence name) deps)))))
    (nreverse deps)))

(defun register-schema (db name &key if-not-exists authorization)
  "Register a PostgreSQL schema NAME in DB.
Validates non-empty string NAME (42601), rejects schema-qualified names (42601),
rejects reserved `pg_' prefix (42939), and validates optional non-empty string
AUTHORIZATION (42601). If the schema already exists (built-in or registered),
returns NIL when IF-NOT-EXISTS is true, otherwise raises 42P06. Stores a
deep-copied plist (:name canon-lower :authorization auth-str-or-nil), calls
DB-MARK-SCHEMA-DIRTY, and returns a fresh deep copy."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CREATE SCHEMA is only supported in PostgreSQL dialect"))
  (unless (and (stringp name) (> (length (pg-trim-ws name)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "schema name must be a non-empty string"))
  (let ((lower (string-downcase (pg-trim-ws name)))
        (auth-copy nil))
    (when (position #\. lower)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "invalid schema name \"~A\"" lower)))
    (when (%pg-schema-reserved-prefix-p lower)
      (error 'sql-runtime-error :code "42939"
             :message (format nil "unacceptable schema name \"~A\"" lower)))
    (when authorization
      (unless (and (stringp authorization) (> (length (pg-trim-ws authorization)) 0))
        (error 'sql-runtime-error :code "42601"
               :message "schema authorization role must be a non-empty string"))
      (setq auth-copy (copy-seq (pg-trim-ws authorization))))
    (with-type-catalog-lock
      (when (%pg-schema-exists-locked db lower)
        (if if-not-exists
            (return-from register-schema nil)
            (error 'sql-runtime-error :code "42P06"
                   :message (format nil "schema \"~A\" already exists" lower))))
      (let ((snap (%type-catalog-snapshot-locked db))
            (ht (%db-main-schemas-locked db nil))
            (key-copy (copy-seq lower))
            (entry (list :name (copy-seq lower)
                         :authorization auth-copy))
            (ret (list :name (copy-seq lower)
                       :authorization (when auth-copy (copy-seq auth-copy))))
            (committed nil))
        (unwind-protect
             (progn
               (unless ht
                 (setq ht (%db-main-schemas-locked db t)))
               ;; Copy-on-write entry keeps transaction snapshots isolated.
               (setf (gethash key-copy ht) entry)
               (db-mark-schema-dirty db)
               (setq committed t))
          (unless committed
            (%type-catalog-restore-locked db snap)))
        ret))))

(defun schema-exists-p (db name)
  "Return T if NAME names an active built-in or registered schema in DB.
Returns NIL in non-PostgreSQL dialects or for NIL/empty/non-string NAME."
  (unless (postgres-dialect-p)
    (return-from schema-exists-p nil))
  (unless (and (stringp name) (> (length (pg-trim-ws name)) 0))
    (return-from schema-exists-p nil))
  (let ((lower (string-downcase (pg-trim-ws name))))
    (with-type-catalog-lock
      (%pg-schema-exists-locked db lower))))

(defun list-schemas (db)
  "Return a sorted list of freshly copied active schema name strings in DB
(built-ins plus registered schemas, excluding any dropped built-in).
Returns NIL in non-PostgreSQL dialects."
  (unless (postgres-dialect-p)
    (return-from list-schemas nil))
  (with-type-catalog-lock
    (let ((ht (gethash db *db-schemas*))
          (names (make-hash-table :test 'equal)))
      (dolist (b *pg-builtin-schemas*)
        (setf (gethash b names) t))
      (when ht
        (maphash (lambda (k v)
                   (if (getf v :dropped)
                       (remhash k names)
                       (setf (gethash k names) t)))
                 ht))
      (let ((out nil))
        (maphash (lambda (k v)
                   (declare (ignore v))
                   (push (copy-seq k) out))
                 names)
        (sort out #'string<)))))

(defun drop-schema (db names &key if-exists cascade)
  "Drop one or more PostgreSQL schemas NAMES atomically from DB's schema catalog.
All validation completes before any mutation:
- Non-list NAMES or non-string/empty/dot-containing name -> 42601.
- System schemas (pg_catalog, pg_temp, information_schema) -> 42501.
- Missing schema -> 3F000 unless IF-EXISTS is true.
- Existing objects belonging to a target schema (main tables, views, composite
  types, domains, partitions, functions, inherits, and permanent sequences when
  `*db-pg-sequences*' is bound; unqualified entries also belong to `public')
  -> 2BP01 unless CASCADE is true.

When CASCADE is true, removes matching catalog-owned entries (:type, :domain,
:partition, :function, :inherits, and :sequence from `*db-pg-sequences*' keyed
by `(schema-lc . base-lc)') and the schema entry atomically under
*DB-TYPE-CATALOG-LOCK* (marking `public' with an internal :dropped t tombstone).
Physical table and view drops (:table, :view) are NOT performed here and remain
the caller/engine's responsibility. Marks schema dirty if any schema was dropped
and returns the list of dependent (KIND . NAME) specs (freshly copied strings)."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "DROP SCHEMA is only supported in PostgreSQL dialect"))
  (unless (%pg-proper-list-p names)
    (error 'sql-runtime-error :code "42601"
           :message "schema names must be a proper list"))
  (when (null names)
    (return-from drop-schema nil))
  (let ((normalized nil))
    (dolist (raw names)
      (unless (and (stringp raw) (> (length (pg-trim-ws raw)) 0))
        (error 'sql-runtime-error :code "42601"
               :message "schema name must be a non-empty string"))
      (let ((lower (string-downcase (pg-trim-ws raw))))
        (when (position #\. lower)
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "invalid schema name \"~A\"" lower)))
        (push lower normalized)))
    (setq normalized (nreverse normalized))
    (with-type-catalog-lock
      ;; Phase 1: validate every target schema before mutating anything.
      (let ((targets nil)
            (seen (make-hash-table :test 'equal)))
        (dolist (lower normalized)
          (when (member lower *pg-system-schemas* :test #'string=)
            (error 'sql-runtime-error :code "42501"
                   :message (format nil "permission denied to drop schema \"~A\"" lower)))
          (cond
            ((not (%pg-schema-exists-locked db lower))
             (unless if-exists
               (error 'sql-runtime-error :code "3F000"
                      :message (format nil "schema \"~A\" does not exist" lower))))
            ((not (gethash lower seen))
             (setf (gethash lower seen) t)
             (push lower targets))))
        (setq targets (nreverse targets))
        (when (null targets)
          (return-from drop-schema nil))
        ;; Phase 2: collect all dependents and enforce RESTRICT atomically.
        (let ((all-deps nil))
          (dolist (lower targets)
            (let ((deps (%pg-collect-schema-dependents-locked db lower)))
              (when (and deps (not cascade))
                (error 'sql-runtime-error :code "2BP01"
                       :message (format nil "cannot drop schema ~A because other objects depend on it"
                                        lower)))
              (when deps
                (setq all-deps (nconc all-deps deps)))))
          ;; Phase 3: remove catalog-owned dependent entries and schema entries atomically.
          (let* ((snap (%type-catalog-snapshot-locked db))
                 (seq-map (when cascade (%pg-sequence-catalog-map-locked)))
                 (seq-ht (and seq-map
                              (let ((h (gethash db seq-map)))
                                (when (hash-table-p h) h))))
                 (seq-keys (when seq-ht
                             (let ((ks nil))
                               (maphash (lambda (k v)
                                          (declare (ignore v))
                                          (when (some (lambda (lower)
                                                        (%pg-sequence-key-in-schema-p k lower))
                                                      targets)
                                            (push k ks)))
                                        seq-ht)
                               ks)))
                 (seq-snap (when seq-keys (%copy-type-ht seq-ht)))
                 (seq-mutated nil)
                 (has-public (and (member "public" targets :test #'string=) t))
                 (public-key (when has-public (copy-seq "public")))
                 (public-tombstone (when has-public
                                     (list :name (copy-seq "public")
                                           :authorization nil
                                           :dropped t)))
                 (committed nil))
            (unwind-protect
                 (progn
                   (when cascade
                     (dolist (dep all-deps)
                       (let ((kind (car dep))
                             (key (cdr dep)))
                         (let ((cat-var (case kind
                                          (:type *db-composite-types*)
                                          (:domain *db-domains*)
                                          (:partition *db-partitions*)
                                          (:function *db-functions*)
                                          (:inherits *db-inherits*)
                                          (otherwise nil))))
                           (when cat-var
                             (let ((ht (gethash db cat-var)))
                               (when ht
                                 (remhash key ht)))))))
                     (when seq-keys
                       (setq seq-mutated t)
                       (dolist (sk seq-keys)
                         (remhash sk seq-ht))))
                   (let ((ht (%db-main-schemas-locked db nil)))
                     (dolist (lower targets)
                       (if (string= lower "public")
                           (let ((target-ht (or ht (setq ht (%db-main-schemas-locked db t)))))
                             (setf (gethash public-key target-ht) public-tombstone))
                           (when ht
                             (remhash lower ht)))))
                   (db-mark-schema-dirty db)
                   (setq committed t))
              (unless committed
                (%type-catalog-restore-locked db snap)
                (when (and seq-mutated seq-map)
                  (if seq-snap
                      (setf (gethash db seq-map) (%copy-type-ht seq-snap))
                      (remhash db seq-map))))))
          all-deps)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(register-schema
            schema-exists-p
            list-schemas
            drop-schema)
          '#:asql.exec))

(defun %pg-valid-array-elem-type-p (db elem)
  "True when ELEM names a known builtin type, composite type, domain, or existing relation (including TEMP)."
  (let* ((dot (position #\. elem))
         (schema (and dot (string-downcase (pg-trim-ws (subseq elem 0 dot)))))
         (unqual (if dot (pg-trim-ws (subseq elem (1+ dot))) elem))
         (unqual-lc (string-downcase unqual)))
    (cond
      ((null dot)
       (or (pg-allowed-type-p elem)
           (member (%pg-base-type-name elem) *pg-extra-array-elem-types* :test #'string=)
           (not (null (find-composite-type db elem)))
           (not (null (find-domain db elem)))
           (not (null (gethash unqual-lc (db-temp-tables db))))
           (not (null (find-table db unqual-lc)))))
      ((string= schema "pg_catalog")
       (or (pg-allowed-type-p unqual)
           (member (%pg-base-type-name unqual) *pg-extra-array-elem-types* :test #'string=)))
      ((or (string= schema "pg_temp") (string= schema "temp"))
       (or (not (null (find-composite-type db elem)))
           (not (null (find-domain db elem)))
           (not (null (gethash unqual-lc (db-temp-tables db))))))
      ((or (string= schema "public") (string= schema "main"))
       (or (not (null (find-composite-type db elem)))
           (not (null (find-domain db elem)))
           (not (null (find-table db unqual-lc)))))
      (t
       (or (not (null (find-composite-type db elem)))
           (not (null (find-domain db elem)))
           (not (null (find-table db (concatenate 'string schema "." unqual-lc)))))))))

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

