(in-package #:asql.exec)
;;; Embedded DB handle, catalog and statement execution (M1)
;;;
;;; In-memory catalog: tables (column defs + row vectors) and index metadata.
;;; Transactions are implemented with whole-table undo snapshots.

;;;; ---------------------------------------------------------------------------
;;;; Catalog structures
;;;; ---------------------------------------------------------------------------

(defstruct colinfo name type not-null primary-key unique default
  (checks nil)                               ; column-level CHECK constraint expressions
  (fks nil)                                  ; FOREIGN KEYs: list of FK-DEF
  (default-text nil)                         ; the declared DEFAULT's own source text
  (not-null-declared nil)                    ; was NOT NULL written in the DDL?
  (type-given nil)                           ; was a type name declared for the column?
  (pk-ordinal 0)                             ; 1-based position inside the PRIMARY KEY, 0 = not pk
  (autoincrement nil)
  (collation "BINARY")                       ; COLLATE of the column: BINARY or NOCASE
  (generated-expr nil)                       ; generated column expression (AST) or NIL
  (generated-text nil)                       ; generated expression source text
  (generated-stored-p nil))                  ; T = STORED, NIL = VIRTUAL
(defstruct asql-table name columns rows      ; columns: vector of colinfo, rows: list of vectors
  (col-hash nil)                             ; per-column value index cache, see TABLE-COL-INDEX
  (col-names-cache nil)                      ; (COLUMNS . NAME-VECTOR), see TABLE-COL-NAME-VEC
  (rows-tail nil)                            ; (ROWS-HEAD . (last rows)) for O(1) append in EXEC-INSERT
  (unique-cache nil)                         ; (ROWS-HEAD . ((COLS COLLS HT) ...)) for O(1) PK/UNIQUE check
  (uniques nil)
  (checks nil)                               ; table-level CHECK constraint expressions
  (strict nil)                               ; STRICT table option
  (without-rowid nil))                       ; WITHOUT ROWID table option
(defstruct asql-index name table columns unique entries ; entries: (key-values . rowid) mirror
  (predicate nil) (predicate-text nil)
  (seq 0)                                    ; creation order (PRAGMA index_list ordering)
  (key-exprs nil)                            ; expression keys (NIL = a plain column index)
  (key-texts nil))                           ; source text of each expression key (catalog)
(defstruct asql-view name query-text (temp nil))
(defstruct exec-result columns rows tag command-p)
(defstruct snapshot tables indexes (user-version 0) (attached-versions nil)
  (views nil) (autoinc nil)
  (temp-tables nil) (temp-indexes nil) (temp-views nil) (temp-autoinc nil))
;; One ATTACHed in-memory database: it owns its own tables, indexes and
;; per-database PRAGMA state, so DETACH simply drops the whole record.
(defstruct attached-schema name
  (tables nil)
  (indexes nil)
  (user-version 0)
  (journal-mode "memory"))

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
  (savepoints nil)
  pager                                         ; asql.storage pager, NIL = :memory:
  wal                                           ; asql.wal handle, NIL = :memory:
  txm                                           ; asql.wal tx manager
  (recovered 0)                                 ; transactions replayed on open
  ;; --- incremental persistence bookkeeping (see PERSIST-DB) -----------------
  (dirty-tables nil)                            ; hash: table name -> T since last persist
  (dirty-indexes nil)                           ; hash: index name -> T since last persist
  (schema-dirty nil)                            ; T => next persist rebuilds the whole image
  (layout nil)                                  ; hash: table name -> (heap-first . heap-last) on disk
  (btree-roots nil)                             ; hash: index name -> B+tree root page on disk
  (persist-valid nil)                           ; T => LAYOUT/BTREE-ROOTS mirror the durable image
  (settings nil)                                ; hash: session GUC name -> value (SET/SHOW/RESET)
  (foreign-keys nil)                            ; PRAGMA foreign_keys: enforce FOREIGN KEYs?
  (deferred-fk-pending nil)                     ; an FK check was deferred to COMMIT
  (defer-fk-all nil)                            ; PRAGMA defer_foreign_keys: defer every FK
  ;; --- SQLite administrative state ----------------------------------------
  (user-version 0)                              ; PRAGMA user_version (per database)
  (journal-mode "wal")                          ; PRAGMA journal_mode of a file database
  (attached nil)                                ; hash: schema name -> attached-schema
  (index-seq 0)                                 ; creation counter, see PRAGMA index_list
  ;; --- bounded parsed-statement cache --------------------------------------
  (stmt-cache nil)                              ; hash: SQL text -> parsed statement list
  ;; --- multi-connection transaction isolation (pgwire sessions) -------------
  (shared nil)                                  ; the committed DB this session view mirrors
  (txlog nil)                                   ; reversed list of (stmt . params) since BEGIN
  ;; --- views / AUTOINCREMENT / temporary schema (P1-DDL-CORE) --------------
  (views nil)                                   ; main catalog views: name -> asql-view
  (autoinc nil)                                 ; AUTOINCREMENT high-water: table name -> integer
  (temp-tables nil)                             ; per-connection TEMP tables: name -> asql-table
  (temp-indexes nil)                            ; per-connection TEMP indexes
  (temp-views nil)                              ; per-connection TEMP views
  (temp-autoinc nil))                           ; per-connection AUTOINCREMENT marks

;;;; ---------------------------------------------------------------------------
;;;; Dirty tracking
;;;; ---------------------------------------------------------------------------
;;;
;;; Every statement that changes rows marks its table dirty; every schema change
;;; marks the whole image dirty.  PERSIST-DB then rebuilds only the dirty heaps,
;;; the B+trees that depend on them, and rewrites the catalog, leaving every
;;; untouched heap/B+tree page alone.  The mark set is cleared once the commit
;;; that publishes it has succeeded.

(defun db-isolated-p (db)
  "T when DB is a session view holding its own private catalog copy."
  (let ((shared (asql-db-shared db)))
    (and shared (not (eq (asql-db-tables db) (asql-db-tables shared))))))

;;;; ---------------------------------------------------------------------------
;;;; Bounded parsed-statement cache
;;;; ---------------------------------------------------------------------------
;;;
;;; Parsing dominates short embedded queries.  Each DB keeps a small bounded
;;; map SQL text -> parsed statement list.  Cached ASTs are immutable during
;;; execution, so the same statement list may be executed repeatedly (also by
;;; a prepared portal).  The cache is dropped on overflow and on any schema
;;; mutation (DDL / PRAGMA) so cached parse state can never outlive a schema
;;; change.

(defparameter *parse-cache-max-sql-length* 2048
  "Longest SQL text kept in the per-database parsed-statement cache.")
(defparameter *parse-cache-max-entries* 128
  "Maximum number of parsed statements held in one parsed-statement cache.")

(defun stmt-schema-mutating-p (stmt)
  "T when STMT is DDL, PRAGMA, ATTACH or DETACH: the parsed-statement cache
must be dropped."
  (or (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)
      (stmt-pragma-p stmt)
      (asql.sql::stmt-attach-p stmt) (asql.sql::stmt-detach-p stmt)))

(defun db-clear-parse-cache (db)
  "Forget every cached parsed statement of DB (and its shared catalog)."
  (let ((cache (asql-db-stmt-cache db)))
    (when cache (clrhash cache)))
  (let* ((shared (asql-db-shared db))
         (scache (and shared (asql-db-stmt-cache shared))))
    (when (and scache (not (eq scache (asql-db-stmt-cache db))))
      (clrhash scache)))
  (values))

(defun db-mark-table-dirty (db name)
  "Note that table NAME's rows changed since the last persist."
  (when (stringp name)
    (let ((dot (position #\. name)))
      (when dot
        (let ((s (string-downcase (subseq name 0 dot)))
              (b (subseq name (1+ dot))))
          (setq name (if (or (string= s "main") (string= s "public"))
                         b
                         (concatenate 'string s "." b)))))))
  (let ((ht (asql-db-dirty-tables db)))
    (when ht (setf (gethash name ht) t)))
  ;; an autocommit write through a session view lands in the shared database,
  ;; so the shared incremental baseline has to learn about it as well
  (let* ((shared (asql-db-shared db))
         (sht (and shared (not (db-isolated-p db)) (asql-db-dirty-tables shared))))
    (when sht (setf (gethash name sht) t)))
  name)

(defun db-mark-index-dirty (db name)
  "Note that index NAME must be rebuilt at the next persist."
  (let ((ht (asql-db-dirty-indexes db)))
    (when ht (setf (gethash name ht) t)))
  (let* ((shared (asql-db-shared db))
         (sht (and shared (not (db-isolated-p db)) (asql-db-dirty-indexes shared))))
    (when sht (setf (gethash name sht) t)))
  name)

(defun db-mark-schema-dirty (db)
  "Note a schema change: the next persist rebuilds the whole image."
  (setf (asql-db-schema-dirty db) t)
  (let ((shared (asql-db-shared db)))
    (when (and shared (not (db-isolated-p db)))
      (setf (asql-db-schema-dirty shared) t)))
  db)

(defun db-clear-dirty (db)
  "Forget every pending change: the durable image now matches memory."
  (let ((dt (asql-db-dirty-tables db))
        (di (asql-db-dirty-indexes db)))
    (when dt (clrhash dt))
    (when di (clrhash di)))
  (setf (asql-db-schema-dirty db) nil)
  db)

(defun db-dirty-p (db)
  "T when something changed since the last persist."
  (or (asql-db-schema-dirty db)
      (let ((dt (asql-db-dirty-tables db))
            (di (asql-db-dirty-indexes db)))
        (or (and dt (> (hash-table-count dt) 0))
            (and di (> (hash-table-count di) 0))))))

;;;; ---------------------------------------------------------------------------
;;;; Per-session transaction isolation (pgwire)
;;;; ---------------------------------------------------------------------------
;;;
;;; A pgwire connection works on a session view of the server's shared
;;; database: normally the view shares the committed catalog directly (so
;;; autocommit statements are visible to every other connection at once), but
;;; BEGIN detaches it onto a private copy of the table rows (DETACH-DB-VIEW).
;;; Inside the transaction only that private copy is read and written, so
;;; uncommitted rows never leak to other connections and ROLLBACK simply drops
;;; the copy.  Every data-changing statement of the transaction is recorded,
;;; and COMMIT replays those statements against the *latest* committed catalog
;;; (TX-REPLAY-INTO-SHARED) before re-attaching the view -- so concurrent
;;; transactions touching disjoint rows never lose each other's updates.

(defun clone-table-for-view (tbl)
  "A fresh table struct sharing TBL's column defs and row vectors but owning
its row list, so appends and deletes stay private to the clone."
  (make-asql-table :name (asql-table-name tbl)
                   :columns (asql-table-columns tbl)
                   :rows (copy-list (asql-table-rows tbl))
                   :uniques (asql-table-uniques tbl)
                   :checks (asql-table-checks tbl)))

(defun copy-hash-shallow (ht)
  (let ((new (make-hash-table :test 'equal)))
    (when ht (maphash (lambda (k v) (setf (gethash k new) v)) ht))
    new))

(defun detach-db-view (db)
  "Give the session view DB a private copy of the committed catalog so the
transaction it is about to start stays invisible to every other session."
  (let ((shared (asql-db-shared db)))
    (when (and shared (not (db-isolated-p db)))
      (let ((tables (make-hash-table :test 'equal))
            (indexes (make-hash-table :test 'equal)))
        (maphash (lambda (k v) (setf (gethash k tables) (clone-table-for-view v)))
                 (asql-db-tables db))
        (maphash (lambda (k v)
                   (setf (gethash k indexes)
                         (make-asql-index :name (asql-index-name v)
                                          :table (asql-index-table v)
                                          :columns (asql-index-columns v)
                                          :unique (asql-index-unique v)
                                          :predicate (asql-index-predicate v)
                                          :predicate-text (asql-index-predicate-text v)
                                          :entries (asql-index-entries v)
                                          :seq (asql-index-seq v))))
                 (asql-db-indexes db))
        (setf (asql-db-tables db) tables
              (asql-db-indexes db) indexes
              (asql-db-views db) (copy-hash-shallow (db-main-views shared))
              (asql-db-autoinc db) (copy-hash-shallow (db-main-autoinc shared)))
        (db-clear-dirty db))))
  (setf (asql-db-txlog db) nil)
  (values))

(defun attach-db-view (db)
  "Drop DB's private working copy and re-point it at the shared committed
catalog.  After this the session sees exactly the committed state."
  (let ((shared (asql-db-shared db)))
    (when shared
      (setf (asql-db-tables db) (asql-db-tables shared)
            (asql-db-indexes db) (asql-db-indexes shared)
            (asql-db-views db) nil
            (asql-db-autoinc db) nil)))
  (setf (asql-db-txlog db) nil)
  (db-clear-dirty db)
  (values))

(defun restore-snapshot-in-place (db snap)
  "Restore DB's catalog from SNAP while keeping its tables/indexes hash objects,
so views pointing at the shared database keep seeing it."
  (let ((tables (asql-db-tables db))
        (indexes (asql-db-indexes db))
        (want nil)
        (dead nil))
    (dolist (p (snapshot-tables snap))
      (push (car p) want)
      (let ((tbl (gethash (car p) tables)))
        (if tbl
            (setf (asql-table-columns tbl) (asql-table-columns (cdr p))
                  (asql-table-rows tbl) (copy-list (asql-table-rows (cdr p)))
                  (asql-table-col-hash tbl) nil
                  (asql-table-uniques tbl) (asql-table-uniques (cdr p))
                  (asql-table-checks tbl) (asql-table-checks (cdr p)))
            (setf (gethash (car p) tables)
                  (make-asql-table :name (asql-table-name (cdr p))
                                   :columns (asql-table-columns (cdr p))
                                   :rows (copy-list (asql-table-rows (cdr p)))
                                   :uniques (asql-table-uniques (cdr p))
                                   :checks (asql-table-checks (cdr p)))))))
    (maphash (lambda (k v) (declare (ignore v))
               (unless (member k want :test #'equal) (push k dead)))
             tables)
    (dolist (k dead) (remhash k tables))
    (let ((want-i nil)
          (dead-i nil))
      (maphash (lambda (k v)
                 (setf (gethash k indexes) v)
                 (push k want-i))
               (snapshot-indexes snap))
      (maphash (lambda (k v) (declare (ignore v))
                 (unless (member k want-i :test #'equal) (push k dead-i)))
               indexes)
      (dolist (k dead-i) (remhash k indexes))))
  (when (snapshot-views snap)
    (let ((vh (db-main-views db)))
      (setf (asql-db-views db) (copy-hash-shallow (snapshot-views snap)))))
  (when (snapshot-autoinc snap)
    (setf (asql-db-autoinc db) (copy-hash-shallow (snapshot-autoinc snap))))
  (setf (asql-db-user-version db) (snapshot-user-version snap))
  (restore-attached-versions db (snapshot-attached-versions snap))
  (values))

(defun tx-replayable-p (stmt)
  "T when STMT changes the catalog or the data and must therefore be replayed
into the shared database when an isolated transaction commits."
  (or (stmt-insert-p stmt) (stmt-update-p stmt) (stmt-delete-p stmt)
      (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)))

(defun tx-log-record (db stmt params)
  "Record one data-changing statement of DB's open transaction for replay."
  (when (and (db-isolated-p db) (asql-db-tx-active db) (tx-replayable-p stmt))
    (push (cons stmt params) (asql-db-txlog db)))
  (values))

(defun tx-log-truncate (db n)
  "Forget every recorded statement after the first N of the open transaction."
  (let* ((log (asql-db-txlog db))
         (len (length log)))
    (when (and log (> len n))
      (setf (asql-db-txlog db) (nthcdr (- len n) log))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Open / close
;;;; ---------------------------------------------------------------------------

(defun memory-path-p (path)
  (or (null path) (eq path :memory) (and (stringp path) (string= path ":memory:"))))

(defun buffer-pages-config ()
  "ASQL_BUFFER_PAGES (default 256), clamped to a workable minimum."
  (let ((env (get-env "ASQL_BUFFER_PAGES")))
    (handler-case
        (if (and env (> (length (string-trim-ws env)) 0))
            (max 4 (parse-integer (string-trim-ws env)))
            256)
      (error () 256))))

(defun open-db (&optional path)
  "Open an embedded database handle.  PATH is \":memory:\" or a file path.
A file-backed database replays its write-ahead log before its catalog is read."
  (let ((p (or path :memory))
        (db (%make-asql-db :tables (make-hash-table :test 'equal)
                           :indexes (make-hash-table :test 'equal)
                           :dirty-tables (make-hash-table :test 'equal)
                           :dirty-indexes (make-hash-table :test 'equal)
                           :layout (make-hash-table :test 'equal)
                           :btree-roots (make-hash-table :test 'equal)
                           :views (make-hash-table :test 'equal)
                           :autoinc (make-hash-table :test 'equal)
                           :temp-tables (make-hash-table :test 'equal)
                           :temp-indexes (make-hash-table :test 'equal)
                           :temp-views (make-hash-table :test 'equal)
                           :temp-autoinc (make-hash-table :test 'equal)
                           :stmt-cache (make-hash-table :test 'equal))))
    (setf (asql-db-path db) (if (memory-path-p p) :memory p))
    (unless (memory-path-p p)
      (handler-case
          (let ((pager (open-pager p :buffer-pages (buffer-pages-config)))
                (wal nil))
            (setf (asql-db-pager db) pager)
            ;; crash recovery runs before any catalog page is read
            (setq wal (open-wal (wal-path-for p)))
            (setf (asql-db-wal db) wal)
            (setf (asql-db-recovered db) (wal-recover wal pager))
            ;; from here on every page write is logged before it is published
            (asql.storage::pager-enable-wal pager)
            (setf (asql-db-txm db) (asql.wal::make-tx-manager :wal wal :pager pager))
            (load-db db pager))
        (asql-error (e) (error e))
        (error (e)
          (error 'io-error :message (format nil "cannot open database ~A: ~A" p e)))))
    db))

(defun wal-path-for (db-path)
  (concatenate 'string db-path ".wal"))

(defun close-db (db)
  (when db
    ;; an unfinished transaction is rolled back, never published
    (when (and (asql-db-tx-active db) (asql-db-tx-snapshot db))
      (ignore-errors (restore-snapshot db (asql-db-tx-snapshot db)))
      (ignore-errors (rollback-tx (asql-db-txm db)))
      ;; back at the last published state: nothing left to write out
      (db-clear-dirty db)
      (setf (asql-db-tx-active db) nil
            (asql-db-tx-snapshot db) nil
            (asql-db-savepoints db) nil))
    (when (asql-db-pager db)
      (unwind-protect
           (persist-db db)
        (asql.storage::pager-wal-off (asql-db-pager db))
        (ignore-errors (close-pager (asql-db-pager db)))
        (ignore-errors (close-wal (asql-db-wal db)))
        (setf (asql-db-pager db) nil
              (asql-db-wal db) nil
              (asql-db-txm db) nil)))
    (setf (asql-db-tx-active db) nil
          (asql-db-savepoints db) nil))
  (values))

(defun attached-schema (db name)
  "The ATTACHed schema record named NAME (case-insensitively), or NIL."
  (let ((h (asql-db-attached db)))
    (and h (stringp name) (gethash (string-downcase name) h))))

(defun db-normal-schema-name (schema)
  "Normalized ATTACHed schema name for SCHEMA, or NIL for main/public/unqualified."
  (let ((s (and schema (string-downcase schema))))
    (if (or (null s) (string= s "") (string= s "main") (string= s "public"))
        nil
        s)))

(defun db-schema-qualifier (name)
  "Split a possibly schema-qualified NAME into (values SCHEMA BASE-NAME)."
  (let ((dot (and (stringp name) (position #\. name))))
    (if dot
        (values (subseq name 0 dot) (subseq name (1+ dot)))
        (values nil name))))

(defun db-catalog-key (db name)
  "The canonical catalog key of table NAME: unqualified for main, `schema.name'
for an ATTACHed schema.  DB is accepted for symmetry with FIND-TABLE."
  (declare (ignore db))
  (multiple-value-bind (schema base) (db-schema-qualifier name)
    (let ((ns (db-normal-schema-name schema)))
      (if ns (concatenate 'string ns "." base) base))))

(defun db-schema-visible-p (db schema)
  "True when SCHEMA may address user tables: unqualified, public, main, or an
ATTACHed schema of DB."
  (cond ((or (null schema) (string-equal schema "public")
             (string-equal schema "main")) t)
        ((attached-schema db schema) t)
        (t nil)))

(defun db-qual-name (schema name)
  "Lookup name of table NAME inside SCHEMA (NIL / public / main = unqualified)."
  (let ((ns (db-normal-schema-name schema)))
    (if ns (concatenate 'string ns "." name) name)))

(defun db-tables-for (db name)
  "The table hash an object named NAME lives in: its ATTACHed schema or main.
An unknown schema qualifier is refused loudly (SQLite's unknown database)."
  (multiple-value-bind (schema base) (db-schema-qualifier name)
    (declare (ignore base))
    (let ((ns (db-normal-schema-name schema)))
      (cond
        ((null ns) (asql-db-tables db))
        (t (let ((sc (attached-schema db ns)))
             (cond (sc (attached-schema-tables sc))
                   (t (error 'sql-runtime-error :code "HY000"
                             :message (format nil "unknown database ~A" schema))))))))))

(defun db-index-hashes (db)
  "Every index hash of DB: main first, then each ATTACHed schema."
  (let ((out (list (asql-db-indexes db)))
        (h (asql-db-attached db)))
    (when h
      (maphash (lambda (k v) (declare (ignore k)) (push (attached-schema-indexes v) out)) h))
    out))

(defun db-index-hash-for-table (db table-key)
  "The index hash owning indexes over TABLE-KEY: its ATTACHed schema or main."
  (multiple-value-bind (schema base) (db-schema-qualifier table-key)
    (declare (ignore base))
    (let ((ns (db-normal-schema-name schema)))
      (if ns
          (let ((sc (attached-schema db ns)))
            (if sc (attached-schema-indexes sc) (asql-db-indexes db)))
          (asql-db-indexes db)))))

(defun find-table (db name)
  "The table NAME names (schema-qualified through an ATTACHed schema or main)."
  (when (stringp name)
    (multiple-value-bind (schema base) (db-schema-qualifier name)
      (let ((ns (db-normal-schema-name schema)))
        (cond
          ((null ns) (gethash base (asql-db-tables db)))
          (t (let ((sc (attached-schema db ns)))
               (cond (sc (gethash (concatenate 'string ns "." base)
                                  (attached-schema-tables sc)))
                     (t (gethash name (asql-db-tables db)))))))))))

(defun require-table (db name)
  (or (find-table db name)
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: ~A" name))))

(defun db-temp-tables (db)
  (or (asql-db-temp-tables db)
      (setf (asql-db-temp-tables db) (make-hash-table :test 'equal))))
(defun db-temp-indexes (db)
  (or (asql-db-temp-indexes db)
      (setf (asql-db-temp-indexes db) (make-hash-table :test 'equal))))
(defun db-temp-views (db)
  (or (asql-db-temp-views db)
      (setf (asql-db-temp-views db) (make-hash-table :test 'equal))))
(defun db-temp-autoinc (db)
  (or (asql-db-temp-autoinc db)
      (setf (asql-db-temp-autoinc db) (make-hash-table :test 'equal))))

(defun db-main-views (db)
  (let ((shared (asql-db-shared db)))
    (if (and shared (not (db-isolated-p db)))
        (or (asql-db-views shared)
            (setf (asql-db-views shared) (make-hash-table :test 'equal)))
        (or (asql-db-views db)
            (setf (asql-db-views db) (make-hash-table :test 'equal))))))

(defun db-main-autoinc (db)
  (let ((shared (asql-db-shared db)))
    (if (and shared (not (db-isolated-p db)))
        (or (asql-db-autoinc shared)
            (setf (asql-db-autoinc shared) (make-hash-table :test 'equal)))
        (or (asql-db-autoinc db)
            (setf (asql-db-autoinc db) (make-hash-table :test 'equal))))))

(defun find-table-for-query (db name)
  "Resolve NAME for SQL: a TEMP table shadows a main/attached table."
  (let ((name (if (and (stringp name) (>= (length name) 5)
                       (string-equal (subseq name 0 5) "temp."))
                  (subseq name 5) name)))
    (or (gethash name (db-temp-tables db))
        (find-table db name))))

(defun require-table-for-query (db name)
  (or (find-table-for-query db name)
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: ~A" name))))

(defun table-temp-p (db tbl)
  (and tbl (eq tbl (gethash (asql-table-name tbl) (db-temp-tables db)))))

(defun db-lookup-view (db schema name)
  "Return the view (main or temp) named NAME under SCHEMA, or NIL."
  (let ((s (and schema (string-downcase schema))))
    (cond
      ((and s (string= s "temp")) (gethash name (db-temp-views db)))
      ((and s (string= s "main")) (gethash name (db-main-views db)))
      ((and s (string/= s "public") (db-normal-schema-name schema)) nil)
      (t (or (gethash name (db-temp-views db))
             (gethash name (db-main-views db)))))))

(defun resolve-relation (db schema name)
  "Return (values KIND OBJECT) where KIND is :view, :table or NIL."
  (let* ((s (and schema (string-downcase schema)))
         (temp-schema (and s (string= s "temp")))
         (base (if temp-schema name name)))
    (cond
      ((find-table-for-query db (if temp-schema (concatenate 'string "temp." name) name))
       (values :table (find-table-for-query db (if temp-schema (concatenate 'string "temp." name) name))))
      ((db-lookup-view db schema name) (values :view (db-lookup-view db schema name)))
      (t (values nil nil)))))

(defun require-writable-table (db name)
  "Resolve a DML target table; refuse a view target loudly."
  (let ((tbl (find-table-for-query db name)))
    (if tbl
        tbl
        (if (db-lookup-view db nil name)
            (error 'sql-runtime-error :code "42809"
                   :message (format nil "cannot modify view ~A" name))
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "no such table: ~A" name))))))

(defun view-parse-query (view)
  "Parse a view's stored SELECT text (always re-parsed, never cached)."
  (handler-case
      (let ((stmts (asql.sql::parse-sql-all (asql-view-query-text view))))
        (unless (and stmts (null (cdr stmts)))
          (error 'sql-runtime-error :code "42P17"
                 :message (format nil "view ~A is circularly defined or malformed"
                                  (asql-view-name view))))
        (first stmts))
    (sql-runtime-error (e) (error e))
    (error (e)
      (error 'io-error
             :message (format nil "cannot parse view ~A: ~A" (asql-view-name view) e)))))

;;;; ---------------------------------------------------------------------------
;;;; Constraint validation
;;;; ---------------------------------------------------------------------------

(defun table-check-list (tbl)
  "Every CHECK constraint of TBL as a list of (LABEL . EXPRESSION)."
  (let* ((cols (asql-table-columns tbl))
        (ncols (length cols))
        (out nil))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (dolist (e (colinfo-checks c))
          (push (cons (concatenate 'string (asql-table-name tbl) "."
                                   (colinfo-name c))
                      e)
                out))))
    (dolist (e (asql-table-checks tbl))
      (push (cons (asql-table-name tbl) e) out))
    (nreverse out)))

(defun table-fk-list (tbl)
  "Every FOREIGN KEY of TBL as (CHILD-COLIDX PARENT-TABLE PARENT-COLS)."
  (let* ((cols (asql-table-columns tbl))
        (ncols (length cols))
        (out nil))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (dolist (fk (colinfo-fks c))
          (push (list i (fk-def-parent fk) (fk-def-cols fk)
                      (fk-def-on-delete fk)
                      (fk-def-deferrable fk)
                      (fk-def-initially-deferred fk))
                out))))
    (nreverse out)))

(defun fk-parent-col-name (db spec)
  "Parent column of FOREIGN KEY SPEC; the parent's PRIMARY KEY when the
REFERENCES clause named no column, exactly like SQLite."
  (let ((pcols (third spec)))
    (if pcols
        (first pcols)
        (let ((ptbl (find-table db (second spec))))
          (when ptbl
            (let* ((pcs (asql-table-columns ptbl))
                   (n (length pcs))
                   (name nil))
              (dotimes (i n name)
                (when (and (null name) (colinfo-primary-key (aref pcs i)))
                  (setq name (colinfo-name (aref pcs i)))))))))))

(defun fk-foreign-key-mismatch (child parent)
  "Signal SQLite's clean 'foreign key mismatch' error (never 23503 with NIL)."
  (error 'sql-runtime-error :code "XX000"
         :message (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                          child parent)))

(defun fk-parent-key-ok-p (db ptbl pos)
  "T when PTBL's column at POS may be the target of a FOREIGN KEY: it must be
part of a PRIMARY KEY or UNIQUE constraint (column-level or a unique index)."
  (let ((c (aref (asql-table-columns ptbl) pos)))
    (or (colinfo-primary-key c)
        (colinfo-unique c)
        (let ((cname (colinfo-name c))
              (tname (asql-table-name ptbl))
              (found nil))
          (maphash (lambda (k ix)
                     (declare (ignore k))
                     (when (and (asql-index-unique ix)
                                (string= (asql-index-table ix) tname)
                                (equal (asql-index-columns ix) (list cname)))
                       (setq found t)))
                   (asql-db-indexes db))
          found))))

(defun fk-parent-target-error (db child-name spec)
  "NIL when SPEC's referenced parent key resolves to a PRIMARY KEY or UNIQUE
key of an existing parent table, else the foreign key mismatch message."
  (let* ((ptable (second spec))
         (ptbl (find-table db ptable)))
    (if ptbl
        (let* ((pcol (fk-parent-col-name db spec))
               (pos (and pcol
                         (position pcol (table-col-names ptbl) :test #'string=))))
          (if (and pos (fk-parent-key-ok-p db ptbl pos))
              nil
              (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                      child-name (asql-table-name ptbl))))
        (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                child-name ptable))))

(defun fk-resolve-parent (db child-name spec)
  "Resolve SPEC's referenced parent key for a foreign key of CHILD-NAME.
Returns (values PARENT-TABLE PARENT-COLUMN-NAME); signals a clean foreign key
mismatch error when the parent table or key cannot be resolved."
  (let ((err (fk-parent-target-error db child-name spec)))
    (when err
      (error 'sql-runtime-error :code "XX000" :message err))
    (let* ((ptbl (find-table db (second spec)))
           (pcol (fk-parent-col-name db spec))
           (pos (position pcol (table-col-names ptbl) :test #'string=)))
      (values (asql-table-name ptbl)
              (colinfo-name (aref (asql-table-columns ptbl) pos))))))

(defun validate-checks (tbl rows db params)
  "Evaluate every CHECK constraint of TBL against ROWS.  A CHECK fails only when
it evaluates to FALSE: NULL (unknown) passes, as SQL and SQLite require."
  (let ((checks (table-check-list tbl)))
    (when checks
      (let ((groups (list (cons (asql-table-name tbl) (table-col-name-vec tbl)))))
        (dolist (r rows)
          (let ((ec (make-ectx :frame (row->frame groups r) :db db :params params)))
            (dolist (ck checks)
              (let ((v (eval-expr (cdr ck) ec)))
                (when (and (not (sql-null-p v)) (not (sql-truthy-p v)))
                  (error 'sql-runtime-error :code "23514"
                         :message (format nil "CHECK constraint failed: ~A" (car ck)))))))))))
  t)

(defun fk-parent-buckets (db parent-table parent-col)
  "Value buckets of PARENT-TABLE's PARENT-COL, or NIL when it cannot be resolved."
  (let ((ptbl (find-table db parent-table)))
    (when ptbl
      (let ((pos (position parent-col (table-col-names ptbl) :test #'string=)))
        (when pos (table-col-buckets ptbl pos))))))

(defun fk-deferred-p (db spec)
  "True when FOREIGN KEY SPEC must be checked at COMMIT, not per statement."
  (and (or (asql-db-defer-fk-all db)
           (and (fifth spec) (sixth spec)))
       t))

(defun validate-foreign-keys (tbl rows db &optional force-deferred)
  "Enforce TBL's FOREIGN KEYs on ROWS when PRAGMA foreign_keys is ON.
A NULL child value always satisfies the constraint (SQL standard).  A
DEFERRABLE INITIALLY DEFERRED foreign key is skipped here (recording that a
COMMIT-time check is due) unless FORCE-DEFERRED is true, as it is for the
COMMIT-time sweep run by VALIDATE-ALL-FOREIGN-KEYS."
  (when (and db (asql-db-foreign-keys db))
    (let ((cols (asql-table-columns tbl)))
      (dolist (spec (table-fk-list tbl))
        (if (and (not force-deferred) (fk-deferred-p db spec))
            (setf (asql-db-deferred-fk-pending db) t)
            (multiple-value-bind (ptable pcol)
                (fk-resolve-parent db (asql-table-name tbl) spec)
              (let* ((cidx (first spec))
                     (buckets (fk-parent-buckets db ptable pcol)))
                (dolist (r rows)
                  (let ((v (aref r cidx)))
                    (unless (sql-null-p v)
                      (when (or (null buckets)
                                (not (nth-value 1 (gethash (sql-value-key v) buckets))))
                        (error 'sql-runtime-error :code "23503"
                               :message (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                                (asql-table-name tbl)
                                                (colinfo-name (aref cols cidx))
                                                ptable pcol))))))))))))
  t)

(defun validate-all-foreign-keys (db)
  "Re-check every FOREIGN KEY of every table of DB (the COMMIT-time deferred
check).  Deferred constraints are evaluated too (FORCE-DEFERRED is true).
Signals SQLSTATE 23503 (or a foreign key mismatch) on the first violation."
  (when (and db (asql-db-foreign-keys db))
    (maphash (lambda (k v)
               (declare (ignore k))
               (validate-foreign-keys v (asql-table-rows v) db t))
             (asql-db-tables db)))
  t)

(defun db-deferred-fk-active-p (db)
  "True when DB declares a DEFERRABLE INITIALLY DEFERRED foreign key (or
PRAGMA defer_foreign_keys is ON) and foreign key enforcement is enabled."
  (and db (asql-db-foreign-keys db)
       (or (asql-db-defer-fk-all db)
           (let ((found nil))
             (maphash (lambda (k v)
                        (declare (ignore k))
                        (unless found
                          (dolist (spec (table-fk-list v))
                            (when (and (fifth spec) (sixth spec)) (setq found t)))))
                      (asql-db-tables db))
             found))))

(defun fk-deferred-commit (db)
  "Discharge DB's deferred FOREIGN KEY obligations.  Called at COMMIT and at
the implicit commit of an autocommit statement."
  (when (asql-db-deferred-fk-pending db)
    (validate-all-foreign-keys db)
    (setf (asql-db-deferred-fk-pending db) nil))
  t)

(defparameter *strict-types* '("INT" "INTEGER" "REAL" "TEXT" "BLOB" "ANY")
  "The only column datatypes a STRICT table may declare.")

(defparameter *non-deterministic-funcs*
  '("random" "randomblob" "changes" "last_insert_rowid" "total_changes"
    "sqlite_version" "sqlite_source_id")
  "SQL functions that may not appear in a generated column or index key.")

(defun strict-value-kind (v)
  (cond ((sql-null-p v) "NULL") ((integerp v) "INTEGER") ((floatp v) "REAL")
        ((stringp v) "TEXT") ((sql-blob-p v) "BLOB") (t "value")))

(defun strict-numeric-text (s)
  "Numeric value of S when S is a complete well-formed SQL numeric literal,
else NIL (the TEXT -> number affinity conversion of a STRICT table)."
  (let* ((t1 (string-trim '(#\Space #\Tab #\Newline #\Return) s))
         (n (length t1)))
    (when (> n 0)
      (let ((i 0) (isfloat nil) (digits 0))
        (when (and (< i n) (let ((c (char t1 i))) (or (char= c #\+) (char= c #\-))))
          (incf i))
        (do () ((or (>= i n) (not (digit-char-p (char t1 i))))) (incf i) (incf digits))
        (when (and (< i n) (char= (char t1 i) #\.))
          (setq isfloat t)
          (incf i)
          (do () ((or (>= i n) (not (digit-char-p (char t1 i))))) (incf i) (incf digits)))
        (when (and (> digits 0) (< i n)
                   (let ((c (char t1 i))) (or (char= c #\e) (char= c #\E))))
          (setq isfloat t)
          (incf i)
          (when (and (< i n) (let ((c (char t1 i))) (or (char= c #\+) (char= c #\-))))
            (incf i))
          (let ((ed 0))
            (do () ((or (>= i n) (not (digit-char-p (char t1 i))))) (incf i) (incf ed))
            (when (= ed 0) (return-from strict-numeric-text nil))))
        (when (and (> digits 0) (= i n))
          (if isfloat
              (let ((*read-default-float-format* 'double-float))
                (handler-case (float (read-from-string t1) 1.0d0)
                  (error () nil)))
              (handler-case (parse-integer t1) (error () nil))))))))

(defun strict-coerce-value (decl v)
  "Coerce V into STRICT storage class DECL, or :asql-strict-fail."
  (cond
    ((sql-null-p v) v)
    ((string= decl "ANY") v)
    ((string= decl "BLOB") (if (sql-blob-p v) v :asql-strict-fail))
    ((member decl '("INT" "INTEGER") :test #'string=)
     (cond ((integerp v) v)
           ((floatp v) (if (and (= v v) (<= (abs v) 9007199254740992d0)
                                (= v (float (truncate v) 1.0d0)))
                           (truncate v)
                           :asql-strict-fail))
           ((stringp v) (let ((n (strict-numeric-text v)))
                          (if (integerp n) n :asql-strict-fail)))
           (t :asql-strict-fail)))
    ((string= decl "REAL")
     (cond ((floatp v) v)
           ((integerp v) (float v 1.0d0))
           ((stringp v) (let ((n (strict-numeric-text v)))
                          (cond ((null n) :asql-strict-fail)
                                ((floatp n) n)
                                (t (float n 1.0d0)))))
           (t :asql-strict-fail)))
    ((string= decl "TEXT")
     (cond ((stringp v) v)
           ((or (integerp v) (floatp v)) (sql-to-text v))
           (t :asql-strict-fail)))
    (t v)))

(defun strict-check-value (tname c v)
  "Enforce column C's STRICT storage class on V; returns the stored value."
  (let* ((tp (colinfo-type c))
         (u (and (stringp tp) (string-upcase (string-trim '(#\Space #\Tab) tp))))
         (decl (if (and u (member u *strict-types* :test #'string=))
                   u
                   (error 'sql-runtime-error :code "42000"
                          :message (format nil "unknown datatype for ~A.~A: ~A"
                                           tname (colinfo-name c) (or tp "")))))
         (r (strict-coerce-value decl v)))
    (if (eq r :asql-strict-fail)
        (error 'sql-runtime-error :code "23000"
               :message (format nil "cannot store ~A value in STRICT column ~A.~A"
                                (strict-value-kind v) tname (colinfo-name c)))
        r)))

(defun validate-key-expression (e tname cnames what label)
  "Refuse a generated column expression or index key E that SQLite forbids:
subqueries, aggregates, window functions, non-deterministic functions, other
tables and unknown columns."
  (walk-expr
   (lambda (x)
     (cond
       ((or (subquery-expr-p x) (exists-expr-p x)
            (and (in-expr-p x) (in-expr-query x)))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "~A ~A may not use a subquery" what label)))
       ((and (func-expr-p x)
             (or (aggregate-func-node-p x) (func-expr-over x)))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "~A ~A may not use an aggregate or window function" what label)))
       ((and (func-expr-p x)
             (member (string-downcase (func-expr-name x))
                     *non-deterministic-funcs* :test #'string=))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "~A ~A may not use the non-deterministic function ~A()"
                                what label (string-downcase (func-expr-name x)))))
       ((col-expr-p x)
        (when (and (col-expr-table x) (not (string= (col-expr-table x) tname)))
          (error 'sql-runtime-error :code "42000"
                 :message (format nil "~A ~A may not reference another table" what label)))
        (unless (member (col-expr-name x) cnames :test #'string=)
          (error 'sql-runtime-error :code "42703"
                 :message (format nil "no such column: ~A" (col-expr-name x)))))))
   e)
  t)

(defun validate-generated-columns (tname infos)
  "Refuse an ill-formed generated column definition at CREATE TABLE time."
  (let ((cnames (mapcar #'colinfo-name infos)))
    (dolist (c infos)
      (let ((e (colinfo-generated-expr c)))
        (when e
          (when (colinfo-primary-key c)
            (error 'sql-runtime-error :code "42000"
                   :message (format nil "generated column ~A.~A cannot be a PRIMARY KEY"
                                    tname (colinfo-name c))))
          (validate-key-expression e tname cnames "generated column"
                                   (concatenate 'string tname "." (colinfo-name c)))
          ;; a generated column may not reference itself, a STORED generated
          ;; column may not reference any generated column, and a reference to a
          ;; later generated column is a circular reference
          (let ((self (position (colinfo-name c) cnames :test #'string=)))
            (walk-expr
             (lambda (x)
               (when (col-expr-p x)
                 (let ((pos (position (col-expr-name x) cnames :test #'string=)))
                   (when pos
                     (let ((other (nth pos infos)))
                       (when (colinfo-generated-expr other)
                         (cond
                           ((= pos self)
                            (error 'sql-runtime-error :code "42000"
                                   :message (format nil "generated column ~A.~A may not reference itself"
                                                    tname (colinfo-name c))))
                           ((colinfo-generated-stored-p c)
                            (error 'sql-runtime-error :code "42000"
                                   :message (format nil "STORED generated column ~A.~A may not reference generated column ~A"
                                                    tname (colinfo-name c)
                                                    (colinfo-name other))))
                           ((>= pos self)
                            (error 'sql-runtime-error :code "42000"
                                   :message (format nil "generated column ~A.~A has a circular reference through ~A"
                                                    tname (colinfo-name c)
                                                    (colinfo-name other)))))))))))
             e))))))
  t)

(defun compute-generated-columns (tbl row db params)
  "Fill in every generated column of ROW, in declaration order."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (groups (list (cons (asql-table-name tbl) (table-col-name-vec tbl)))))
    (dotimes (i n)
      (let ((c (aref cols i)))
        (when (colinfo-generated-expr c)
          (let ((ec (make-ectx :frame (row->frame groups row)
                               :outers nil :db db :params params)))
            (setf (aref row i) (eval-expr (colinfo-generated-expr c) ec)))))))
  row)

(defun check-expression-indexes (tbl all-rows db params)
  "Enforce the UNIQUE constraint of every expression index of TBL.  A NULL in
any key part makes the row distinct, exactly like SQLite."
  (when (and db (asql-db-indexes db))
    (let ((tname (asql-table-name tbl))
          (cnamev (table-col-name-vec tbl)))
      (maphash
       (lambda (k ix)
         (declare (ignore k))
         (when (and (string= (asql-index-table ix) tname)
                    (asql-index-unique ix)
                    (asql-index-key-exprs ix))
           (let ((seen (make-hash-table :test 'equal)))
             (dolist (r all-rows)
               (let* ((ec (make-ectx :frame (row->frame (list (cons tname cnamev)) r)
                                     :db db :params params))
                      (nulls nil)
                      (keys (mapcar (lambda (e)
                                      (let ((v (eval-expr e ec)))
                                        (when (sql-null-p v) (setq nulls t))
                                        (sql-collate-key v (expr-collation-name e db))))
                                    (asql-index-key-exprs ix))))
                 (unless nulls
                   (when (nth-value 1 (gethash keys seen))
                     (error 'sql-runtime-error :code "23505"
                            :message (format nil "UNIQUE constraint failed: index ~A"
                                             (asql-index-name ix))))
                   (setf (gethash keys seen) t)))))))
       (asql-db-indexes db))))
  t)

(defun clear-table-row-caches (tbl)
  "Drop row-derived caches on TBL after any non-append row mutation."
  (setf (asql-table-col-hash tbl) nil
        (asql-table-rows-tail tbl) nil
        (asql-table-unique-cache tbl) nil))

(defun ensure-table-unique-cache (tbl)
  "Return ((COLS COLLS HT) ...) for TBL's PK/UNIQUE constraints, built lazily
once and kept in sync across O(1) EXEC-INSERT appends."
  (let* ((rows (asql-table-rows tbl))
         (cols (asql-table-columns tbl))
         (uc (asql-table-unique-cache tbl)))
    (if (and uc (eq (car uc) rows))
        (cdr uc)
        (let ((entries nil))
          (dolist (cs (unique-constraint-columns tbl))
            (let ((colls (mapcar (lambda (ci) (colinfo-collation (aref cols ci))) cs))
                  (ht (make-hash-table :test 'equal)))
              (dolist (r rows)
                (let ((nulls nil))
                  (dolist (ci cs)
                    (when (sql-null-p (aref r ci)) (setq nulls t)))
                  (unless nulls
                    (setf (gethash (unique-key-values r cs colls) ht) t))))
              (push (list cs colls ht) entries)))
          (setq entries (nreverse entries))
          (setf (asql-table-unique-cache tbl) (cons rows entries))
          entries))))

(defun insert-append-rows-fast (tbl new-rows db params)
  "Validate NEW-ROWS against TBL in O(|NEW-ROWS|) amortized time using the
cached uniqueness hash tables, then append in O(1) via ROWS-TAIL only after
every check succeeds.  Leaves TBL untouched on any error."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (tname (asql-table-name tbl)))
    ;; 1. STRICT / NOT NULL on new rows
    (dolist (r new-rows)
      (dotimes (i ncols)
        (let ((c (aref cols i)))
          (when (asql-table-strict tbl)
            (setf (aref r i) (strict-check-value tname c (aref r i))))
          (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
            (error 'sql-runtime-error :code "23502"
                   :message (format nil "NOT NULL constraint failed: ~A.~A"
                                    tname (colinfo-name c)))))))
    ;; 2. PK / UNIQUE check against cached hash tables (no mutation yet)
    (let ((entries (ensure-table-unique-cache tbl))
          (pending-keys nil))
      (dolist (ent entries)
        (let* ((cs (first ent))
               (colls (second ent))
               (ht (third ent))
               (batch-seen (when (cdr new-rows) (make-hash-table :test 'equal)))
               (ekeys nil))
          (dolist (r new-rows)
            (let ((nulls nil))
              (dolist (ci cs)
                (when (sql-null-p (aref r ci)) (setq nulls t)))
              (unless nulls
                (let ((k (unique-key-values r cs colls)))
                  (when (or (nth-value 1 (gethash k ht))
                            (and batch-seen (nth-value 1 (gethash k batch-seen))))
                    (error 'sql-runtime-error :code "23505"
                           :message (unique-violation-message tbl cs)))
                  (when batch-seen (setf (gethash k batch-seen) t))
                  (push k ekeys)))))
          (push (cons ht ekeys) pending-keys)))
      ;; 3. Unique/expression indexes (skip immediately if none exist on TBL)
      (let ((has-uniq-ix nil)
            (has-expr-ix nil))
        (dolist (ix (table-indexes db tbl))
          (when (asql-index-unique ix)
            (if (asql-index-key-exprs ix)
                (setq has-expr-ix t)
                (setq has-uniq-ix t))))
        (when (or has-uniq-ix has-expr-ix)
          (let ((all (append (asql-table-rows tbl) new-rows)))
            (when has-uniq-ix (validate-unique-indexes tbl all db params))
            (when has-expr-ix (check-expression-indexes tbl all db params)))))
      ;; 4. CHECK & FOREIGN KEY on new rows only
      (validate-checks tbl new-rows db params)
      (validate-foreign-keys tbl new-rows db)
      ;; 5. Commit in-memory mutations atomically in O(1)
      (dolist (pe pending-keys)
        (let ((ht (car pe)))
          (dolist (k (cdr pe)) (setf (gethash k ht) t))))
      (let ((old (asql-table-rows tbl)))
        (if old
            (let* ((rt (asql-table-rows-tail tbl))
                   (tail (if (and rt (eq (car rt) old)) (cdr rt) (last old))))
              (setf (cdr tail) new-rows
                    (asql-table-rows-tail tbl) (cons old (last new-rows))))
            (setf (asql-table-rows tbl) new-rows
                  (asql-table-rows-tail tbl) (cons new-rows (last new-rows))
                  (asql-table-unique-cache tbl) (cons new-rows entries)))
        (setf (asql-table-col-hash tbl) nil)))))

(defun validate-row-set (tbl all-rows check-rows db params)
  "Validate constraints for a statement whose post-statement rows are ALL-ROWS.
NOT NULL / CHECK / FOREIGN KEY are evaluated only on CHECK-ROWS (the rows the
statement actually wrote), so loading N rows stays linear instead of re-checking
every stored row per statement; PRIMARY KEY / UNIQUE uniqueness still has to
compare against EVERY row of ALL-ROWS."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols)))
    (dolist (r check-rows)
      (dotimes (i ncols)
        (let ((c (aref cols i)))
          (when (asql-table-strict tbl)
            (setf (aref r i) (strict-check-value (asql-table-name tbl) c (aref r i))))
          (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
            (error 'sql-runtime-error :code "23502"
                   :message (format nil "NOT NULL constraint failed: ~A.~A"
                                    (asql-table-name tbl) (colinfo-name c)))))))
    (dolist (cs (unique-constraint-columns tbl))
      (let ((seen (make-hash-table :test 'equal))
            (colls (mapcar (lambda (ci) (colinfo-collation (aref cols ci))) cs)))
        (dolist (r all-rows)
          (let ((nulls nil))
            (dolist (ci cs)
              (when (sql-null-p (aref r ci)) (setq nulls t)))
            (unless nulls
              (let ((k (unique-key-values r cs colls)))
                (when (nth-value 1 (gethash k seen))
                  (error 'sql-runtime-error :code "23505"
                         :message (unique-violation-message tbl cs)))
                (setf (gethash k seen) t))))))))
    (validate-unique-indexes tbl all-rows db params)
    (check-expression-indexes tbl all-rows db params)
  (validate-checks tbl check-rows db params)
  (validate-foreign-keys tbl check-rows db)
  t)

(defun validate-rows (tbl rows db params)
  "Validate NOT NULL / PRIMARY KEY / UNIQUE / CHECK / FOREIGN KEY constraints
for ROWS of TBL when ROWS is the complete post-statement row set."
  (validate-row-set tbl rows rows db params))

(defun table-col-names (tbl)
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (out nil))
    (do ((i (1- n) (1- i)))
        ((< i 0) out)
      (push (colinfo-name (aref cols i)) out))))

(defun table-col-name-vec (tbl)
  "Vector of TBL's column names, cached against the live column vector.
ALTER TABLE installs a fresh column vector, so the cache invalidates itself."
  (let* ((cols (asql-table-columns tbl))
         (cache (asql-table-col-names-cache tbl)))
    (if (and cache (eq (car cache) cols))
        (cdr cache)
        (let ((v (list-to-vec (table-col-names tbl))))
          (setf (asql-table-col-names-cache tbl) (cons cols v))
          v))))

;;; ---------------------------------------------------------------------------
;;; In-memory per-column value index (lookup / range acceleration)
;;; ---------------------------------------------------------------------------
;;;
;;; TABLE-COL-BUCKETS maps every distinct non-NULL value of one column to the
;;; rows holding it, in table order.  TABLE-COL-SORTED returns the same buckets
;;; as a vector sorted by SQL-VALUE-COMPARE, which supports binary-searched
;;; range scans.  Both caches are tagged with the table's current row list, so
;;; any statement that replaces the rows (INSERT, UPDATE, DELETE, ROLLBACK)
;;; invalidates them automatically: a cached bucket can never disagree with the
;;; table it describes.  NULL is never bucketed because `col <op> const` is
;;; unknown for NULL.

(defun table-col-index (tbl colidx)
  "Cache entry #(ROWS BUCKETS SORTED) for column COLIDX of TBL, built on demand."
  (let* ((cache (or (asql-table-col-hash tbl)
                    (setf (asql-table-col-hash tbl) (make-hash-table :test 'eql))))
         (rows (asql-table-rows tbl))
         (entry (gethash colidx cache)))
    (if (and entry (eq (aref entry 0) rows))
        entry
        (let ((ht (make-hash-table :test 'equal))
              (keys nil))
          (dolist (r rows)
            (let ((v (aref r colidx)))
              (unless (sql-null-p v)
                (push r (gethash (sql-value-key v) ht)))))
          ;; restore table order inside each bucket (never mutate during maphash)
          (maphash (lambda (k v) (declare (ignore v)) (push k keys)) ht)
          (dolist (k keys)
            (setf (gethash k ht) (nreverse (gethash k ht))))
          (let ((new (vector rows ht nil)))
            (setf (gethash colidx cache) new)
            new)))))

(defun table-col-buckets (tbl colidx)
  "Hash table mapping SQL-VALUE-KEY of column COLIDX to that column's rows."
  (aref (table-col-index tbl colidx) 1))

(defun %sorted-buckets-from (ht colidx)
  "Sorted vector of (VALUE . ROWS) bucket entries for the bucket table HT, or
the keyword :UNSORTED when the column's values cannot be ordered safely."
  (handler-case
      (let ((acc nil)
            (unordered nil))
        (maphash (lambda (k rows)
                   (declare (ignore k))
                   (let ((v (aref (car rows) colidx)))
                     ;; NaN compares 0 against every number, which would break
                     ;; binary search; such a column keeps the sequential scan.
                     (when (and (floatp v) (not (= v v)))
                       (setq unordered t))
                     (push (cons v rows) acc)))
                 ht)
        (if unordered
            :unsorted
            (list-to-vec
             (stable-sort acc
                          (lambda (a b)
                            (< (sql-value-compare (car a) (car b)) 0))))))
    (error () :unsorted)))

(defun table-col-sorted (tbl colidx)
  "Sorted vector of (VALUE . ROWS) for column COLIDX, or NIL when the column
cannot be binary-searched (the caller then falls back to a full scan)."
  (let* ((entry (table-col-index tbl colidx))
         (sv (aref entry 2)))
    (cond ((vectorp sv) sv)
          ((eq sv :unsorted) nil)
          (t (let ((built (%sorted-buckets-from (aref entry 1) colidx)))
               (if (vectorp built)
                   (progn (setf (aref entry 2) built) built)
                   (progn (setf (aref entry 2) :unsorted) nil)))))))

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
                              :rows (copy-list (asql-table-rows v))
                              :uniques (asql-table-uniques v)
                              :checks (asql-table-checks v)
                              :strict (asql-table-strict v)
                              :without-rowid (asql-table-without-rowid v)))
                     out))
             (asql-db-tables db))
    out))

(defun copy-temp-tables (db)
  (let ((out (make-hash-table :test 'equal))
        (src (asql-db-temp-tables db)))
    (when src
      (maphash (lambda (k v)
                 (setf (gethash k out)
                       (make-asql-table :name (asql-table-name v)
                                        :columns (asql-table-columns v)
                                        :rows (copy-list (asql-table-rows v))
                                        :uniques (asql-table-uniques v)
                                        :checks (asql-table-checks v))))
               src))
    out))

(defun copy-db-indexes (db)
  (let ((new (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k new) v)) (asql-db-indexes db))
    new))

(defun attached-versions-snapshot (db)
  "An alist of (SCHEMA-NAME . USER-VERSION) for every ATTACHed schema."
  (let ((out nil)
        (h (asql-db-attached db)))
    (when h
      (maphash (lambda (k v) (push (cons k (attached-schema-user-version v)) out)) h))
    out))

(defun restore-attached-versions (db alist)
  "Restore the ATTACHed schemas' PRAGMA user_version values from ALIST."
  (let ((h (asql-db-attached db)))
    (when h
      (dolist (p alist)
        (let ((sc (gethash (car p) h)))
          (when sc (setf (attached-schema-user-version sc) (cdr p)))))))
  (values))

(defun take-snapshot (db)
  (make-snapshot :tables (copy-db-tables db)
                 :indexes (copy-db-indexes db)
                 :user-version (asql-db-user-version db)
                 :attached-versions (attached-versions-snapshot db)
                 :views (copy-hash-shallow (db-main-views db))
                 :autoinc (copy-hash-shallow (db-main-autoinc db))
                 :temp-tables (copy-temp-tables db)
                 :temp-indexes (copy-hash-shallow (asql-db-temp-indexes db))
                 :temp-views (copy-hash-shallow (asql-db-temp-views db))
                 :temp-autoinc (copy-hash-shallow (asql-db-temp-autoinc db))))

(defun restore-snapshot (db snap)
  (let ((new (make-hash-table :test 'equal)))
    (dolist (p (snapshot-tables snap))
      (setf (gethash (car p) new)
            (make-asql-table :name (asql-table-name (cdr p))
                             :columns (asql-table-columns (cdr p))
                             :rows (copy-list (asql-table-rows (cdr p)))
                             :uniques (asql-table-uniques (cdr p))
                             :checks (asql-table-checks (cdr p))
                             :strict (asql-table-strict (cdr p))
                             :without-rowid (asql-table-without-rowid (cdr p)))))
    (setf (asql-db-tables db) new)
    (setf (asql-db-indexes db) (copy-db-indexes-of (snapshot-indexes snap)))
    (when (snapshot-views snap)
      (setf (asql-db-views db) (copy-hash-shallow (snapshot-views snap))))
    (when (snapshot-autoinc snap)
      (setf (asql-db-autoinc db) (copy-hash-shallow (snapshot-autoinc snap))))
    (setf (asql-db-temp-tables db) (copy-hash-shallow (snapshot-temp-tables snap))
          (asql-db-temp-indexes db) (copy-hash-shallow (snapshot-temp-indexes snap))
          (asql-db-temp-views db) (copy-hash-shallow (snapshot-temp-views snap))
          (asql-db-temp-autoinc db) (copy-hash-shallow (snapshot-temp-autoinc snap))))
  (setf (asql-db-user-version db) (snapshot-user-version snap))
  (restore-attached-versions db (snapshot-attached-versions snap))
  (values))

(defun copy-db-indexes-of (ht)
  (let ((new (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k new) v)) ht)
    new))

;;;; ---------------------------------------------------------------------------
;;;; DDL
;;;; ---------------------------------------------------------------------------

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
      ;; WITHOUT ROWID requires an explicit PRIMARY KEY
      (when (and without-rowid
                 (not (some (lambda (cd) (col-def-primary-key cd)) defs)))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "PRIMARY KEY missing on table ~A" name)))
      (dolist (cd defs)
        (let ((cn (col-def-name cd)))
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          ;; STRICT: every column must declare one of the six legal datatypes
          (when strict
            (let ((raw (if (asql.sql::col-def-type-given cd) (col-def-type cd) "")))
              (unless (member (string-upcase raw) *strict-types* :test #'string=)
                (error 'sql-runtime-error :code "42000"
                       :message (format nil "unknown datatype for ~A.~A: ~S"
                                        name cn raw)))))
          (push (make-colinfo :name cn
                              :type (col-def-type cd)
                              :not-null (col-def-not-null cd)
                              :primary-key (col-def-primary-key cd)
                              :pk-ordinal (or (asql.sql::col-def-pk-ordinal cd)
                                              (if (col-def-primary-key cd) 1 0))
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

(defun exec-create-table-as (db stmt params)
  "CREATE TABLE [IF NOT EXISTS] name AS SELECT ...
The new table takes its column names (and inferred types) from the query's
output columns and receives every row the query returns."
  (let ((name (stmt-create-table-as-name stmt)))
    (when (find-table db name)
      (if (stmt-create-table-as-if-not-exists stmt)
          (return-from exec-create-table-as
            (make-exec-result :command-p t :tag "CREATE TABLE"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name))))
    (multiple-value-bind (qcols qrows)
        (exec-select (stmt-create-table-as-query stmt) db params nil)
      (let ((n (length qcols))
            (infos nil)
            (seen (make-hash-table :test 'equal)))
        (when (zerop n)
          (error 'sql-unsupported-error
                 :message "CREATE TABLE ... AS SELECT needs at least one output column"))
        (dotimes (i n)
          (let ((cn (aref qcols i)))
            (when (nth-value 1 (gethash cn seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "duplicate column name: ~A" cn)))
            (setf (gethash cn seen) t)
            (push (make-colinfo :name cn
                                :type (ctas-column-type qrows i)
                                :not-null nil
                                :primary-key nil
                                :unique nil
                                :default nil)
                  infos)))
        (let ((key (db-catalog-key db name)))
          (setf (gethash key (db-tables-for db name))
                (make-asql-table :name key
                                 :columns (coerce (nreverse infos) 'vector)
                                 :rows (mapcar #'vec-copy qrows))))
        (db-mark-schema-dirty db)
        (make-exec-result :command-p t :tag "CREATE TABLE")))))

(defun exec-alter-rename-table (db stmt)
  "ALTER TABLE tbl RENAME TO new-name: rename the table in the catalog and
repoint every index built over it."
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
                                   :predicate (asql-index-predicate ix)
                                   :predicate-text (asql-index-predicate-text ix)
                                   :entries (asql-index-entries ix)
                                   :seq (asql-index-seq ix))))))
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
                                :end (window-spec-end w))))))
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
                       :glob-p (like-expr-glob-p e))))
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
    (t e)))

(defun rename-parent-col-in-fks (fks old new tname)
  "Copy FOREIGN KEY specs FKS, renaming parent column OLD to NEW in every spec
whose parent table is TNAME."
  (mapcar (lambda (fk)
            (if (string= (fk-def-parent fk) tname)
                (make-fk-def :parent (fk-def-parent fk)
                             :cols (mapcar (lambda (cn) (if (string= cn old) new cn))
                                           (fk-def-cols fk))
                             :on-delete (fk-def-on-delete fk)
                             :deferrable (fk-def-deferrable fk)
                             :initially-deferred (fk-def-initially-deferred fk))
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
          (return-from table-references-parent-col-p t))))))

(defun exec-alter-rename-column (db stmt)
  "ALTER TABLE tbl RENAME COLUMN old TO new: rename the column in the catalog,
in every CHECK constraint and FOREIGN KEY that names it, and in every index
whose column list names it."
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
                 :fks (rename-parent-col-in-fks (colinfo-fks c) old new tname)))))
      (setf (asql-table-columns tbl) newcols
            (asql-table-col-names-cache tbl) nil))
    ;; table-level CHECK expressions mentioning OLD follow the new name too
    (let ((tchecks (asql-table-checks tbl)))
      (when tchecks
        (setf (asql-table-checks tbl)
              (mapcar (lambda (e) (rename-col-in-expr e old new tname)) tchecks))))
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
               (newocols (make-array on)))
          (dotimes (i on)
            (let ((c (aref ocols i)))
              (setf (aref newocols i)
                    (if (some (lambda (fk)
                                (and (string= (fk-def-parent fk) tname)
                                     (member old (fk-def-cols fk) :test #'string=)))
                              (colinfo-fks c))
                        (make-colinfo
                         :name (colinfo-name c)
                         :type (colinfo-type c)
                         :not-null (colinfo-not-null c)
                         :primary-key (colinfo-primary-key c)
                         :unique (colinfo-unique c)
                         :default (colinfo-default c)
                         :collation (colinfo-collation c)
                         :generated-expr (colinfo-generated-expr c)
                         :generated-text (colinfo-generated-text c)
                         :generated-stored-p (colinfo-generated-stored-p c)
                         :checks (colinfo-checks c)
                         :fks (rename-parent-col-in-fks (colinfo-fks c)
                                                         old new tname))
                        c))))
          (setf (asql-table-columns otbl) newocols
                (asql-table-col-names-cache otbl) nil))))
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

(defun exec-drop-table (db stmt)
  (let* ((name (stmt-drop-table-name stmt))
         (key (db-catalog-key db name)))
    (cond ((find-table db name)
           (remhash key (db-tables-for db name))
           ;; drop dependent indexes
           (dolist (ih (db-index-hashes db))
             (let ((dead nil))
               (maphash (lambda (k v)
                          (when (string= (asql-index-table v) key) (push k dead)))
                        ih)
               (dolist (k dead) (remhash k ih))))
           (db-mark-schema-dirty db)
           (make-exec-result :command-p t :tag "DROP TABLE"))
          ((stmt-drop-table-if-exists stmt)
           (make-exec-result :command-p t :tag "DROP TABLE"))
          (t (error 'sql-runtime-error :code "42P01"
                    :message (format nil "no such table: ~A" name))))))

(defun validate-create-index-target (db stmt)
  "Shared CREATE INDEX validator (execution and EXPLAIN prepare).
Returns (values INDEX-HASH TABLE-KEY), or NIL when an IF NOT EXISTS index
already exists."
  (let* ((iname (stmt-create-index-name stmt))
         (tname (stmt-create-index-table stmt))
         (key (db-catalog-key db tname))
         (ih (db-index-hash-for-table db key)))
    (when (nth-value 1 (gethash iname ih))
      (if (stmt-create-index-if-not-exists stmt)
          (return-from validate-create-index-target (values nil nil))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "index ~A already exists" iname))))
    (let* ((tbl (require-table db tname))
           (cnames (table-col-names tbl))
           (seen (make-hash-table :test 'equal)))
      (if (stmt-create-index-key-exprs stmt)
          (dolist (ke (stmt-create-index-key-exprs stmt))
            (validate-key-expression ke tname cnames "index key"
                                     (stmt-create-index-name stmt)))
          (dolist (c (stmt-create-index-columns stmt))
            (when (nth-value 1 (gethash c seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "duplicate column name: ~A" c)))
            (setf (gethash c seen) t)
            (unless (member c cnames :test #'string=)
              (error 'sql-runtime-error :code "42703"
                     :message (format nil "no such column: ~A" c)))))
      (values ih key tbl))))

(defun exec-create-index (db stmt)
  (multiple-value-bind (ih key) (validate-create-index-target db stmt)
    (when ih
      (setf (gethash (stmt-create-index-name stmt) ih)
            (make-asql-index :name (stmt-create-index-name stmt)
                             :table key
                             :columns (stmt-create-index-columns stmt)
                             :unique (stmt-create-index-unique stmt)
                             :key-exprs (stmt-create-index-key-exprs stmt)
                             :key-texts (stmt-create-index-key-texts stmt)
                             :seq (incf (asql-db-index-seq db))))
      (db-mark-schema-dirty db))
    (make-exec-result :command-p t :tag "CREATE INDEX")))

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

(defun validate-drop-index-target (db stmt)
  "Shared DROP INDEX validator (execution and EXPLAIN prepare).
Returns (values INDEX-HASH KEY) when the index exists, or NIL for IF EXISTS."
  (let ((name (stmt-drop-index-name stmt)))
    (multiple-value-bind (ih key) (index-location db name)
      (cond ((nth-value 1 (gethash key ih)) (values ih key))
            ((stmt-drop-index-if-exists stmt) nil)
            (t (error 'sql-runtime-error :code "42704"
                      :message (format nil "no such index: ~A" name)))))))

(defun exec-drop-index (db stmt)
  (multiple-value-bind (ih key) (validate-drop-index-target db stmt)
    (when ih
      (remhash key ih)
      (unless (eq ih (asql-db-temp-indexes db))
        (db-mark-schema-dirty db)))
    (make-exec-result :command-p t :tag "DROP INDEX")))

;;;; ---------------------------------------------------------------------------
;;;; DML
;;;; ---------------------------------------------------------------------------

(defun eval-row-values (exprs ec)
  (let ((out nil))
    (dolist (e exprs (nreverse out))
      (push (eval-expr e ec) out))))

;;; ---------------------------------------------------------------------------
;;; Per-row constraint checks (INSERT OR IGNORE / REPLACE / ON CONFLICT)
;;; ---------------------------------------------------------------------------
;;;
;;; VALIDATE-ROW-SET checks a whole batch at once, which is all an ordinary
;;; INSERT / UPDATE needs.  Conflict resolution (OR IGNORE, REPLACE, ON CONFLICT)
;;; changes the row set *between* rows, so it needs a per-row check that
;;; *reports* a violation instead of signalling it.  Each check returns NIL when
;;; the row is acceptable, or (CODE . MESSAGE) with the same SQLSTATE and text
;;; VALIDATE-ROW-SET would have signalled.

(defun unique-constraint-columns (tbl)
  "Lists of column indexes for every PRIMARY KEY / UNIQUE constraint of TBL.
A composite PRIMARY KEY is one constraint holding its columns in key order."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (pk nil)
         (out nil))
    (dotimes (i n)
      (let ((c (aref cols i)))
        (when (colinfo-primary-key c)
          (push (cons (if (> (colinfo-pk-ordinal c) 0)
                          (colinfo-pk-ordinal c)
                          1)
                      i)
                pk))
        (when (colinfo-unique c)
          (push (list i) out))))
    (when pk
      (push (mapcar #'cdr (sort pk #'< :key #'car)) out))
    (nreverse out)))

(defun unique-key-cols (tbl)
  "Every column index participating in some PRIMARY KEY / UNIQUE constraint."
  (let ((out nil))
    (dolist (cs (unique-constraint-columns tbl) (nreverse out))
      (dolist (ci cs) (push ci out)))))

(defun pk-column-indices (tbl)
  "The column indexes of TBL's PRIMARY KEY in key order, or NIL."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (pk nil))
    (dotimes (i n)
      (let ((c (aref cols i)))
        (when (colinfo-primary-key c)
          (push (cons (if (> (colinfo-pk-ordinal c) 0)
                          (colinfo-pk-ordinal c)
                          1)
                      i)
                pk))))
    (mapcar #'cdr (sort pk #'< :key #'car))))

(defun unique-key-values (row cols colls)
  "Collation-aware hash key of ROW over the key columns COLS."
  (let ((acc nil))
    (do ((cs cols (cdr cs))
         (co colls (cdr co)))
        ((null cs) (nreverse acc))
      (push (sql-collate-key (aref row (car cs)) (car co)) acc))))

(defun row-conflict-on-cols (tbl row others cols)
  "The first row of OTHERS that ROW collides with on the key columns COLS, or
NIL.  A NULL in any key column never collides, exactly as in SQLite.  KEY
comparisons honour each key column's declared collation."
  (dolist (ci cols)
    (when (sql-null-p (aref row ci))
      (return-from row-conflict-on-cols nil)))
  (let* ((cv (asql-table-columns tbl))
         (colls (mapcar (lambda (ci) (colinfo-collation (aref cv ci))) cols))
         (rk (unique-key-values row cols colls)))
    (dolist (r others nil)
      (let ((hit t))
        (dolist (ci cols)
          (let ((rv (aref r ci)))
            (when (sql-null-p rv)
              (setq hit nil)
              (return))))
        (when (and hit (equal rk (unique-key-values r cols colls)))
          (return-from row-conflict-on-cols r))))))

(defun row-conflicts (tbl row others)
  "Every (CONSTRAINT-COLS . EXISTING-ROW) collision between ROW and OTHERS on a
PRIMARY KEY / UNIQUE constraint of TBL."
  (let ((out nil))
    (dolist (cs (unique-constraint-columns tbl) (nreverse out))
      (let ((r (row-conflict-on-cols tbl row others cs)))
        (when r (push (cons cs r) out))))))

(defun row-not-null-violation (tbl row)
  "NIL, or (CODE . MESSAGE) when ROW holds a NULL in a NOT NULL column of TBL."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols)))
    (dotimes (i n nil)
      (let ((c (aref cols i)))
        (when (and (colinfo-not-null c) (sql-null-p (aref row i)))
          (return (cons "23502"
                        (format nil "NOT NULL constraint failed: ~A.~A"
                                (asql-table-name tbl) (colinfo-name c)))))))))

(defun unique-violation-message (tbl cols)
  (let ((acc nil)
        (cv (asql-table-columns tbl)))
    (dolist (ci cols)
      (push (concatenate 'string (asql-table-name tbl) "."
                         (colinfo-name (aref cv ci)))
            acc))
    (format nil "UNIQUE constraint failed: ~{~A~^, ~}" (nreverse acc))))

(defun row-unique-violation (tbl row others &optional db params)
  "NIL, or (CODE . MESSAGE) when ROW collides with a row of OTHERS on a PRIMARY
KEY / UNIQUE constraint of TBL."
  (let ((c (car (row-conflicts tbl row others))))
    (if c
        (cons "23505" (unique-violation-message tbl (car c)))
        (and db (row-unique-index-violation tbl row others db params)))))

(defun row-check-violation (tbl row db params)
  "NIL, or (CODE . MESSAGE) when ROW violates a CHECK constraint of TBL."
  (let ((checks (table-check-list tbl)))
    (when checks
      (let ((groups (list (cons (asql-table-name tbl) (table-col-name-vec tbl)))))
        (let ((ec (make-ectx :frame (row->frame groups row) :db db :params params)))
          (dolist (ck checks)
            (let ((v (eval-expr (cdr ck) ec)))
              (when (and (not (sql-null-p v)) (not (sql-truthy-p v)))
                (return (cons "23514"
                              (format nil "CHECK constraint failed: ~A" (car ck))))))))))))

(defun row-fk-violation (tbl row db)
  "NIL, or (CODE . MESSAGE) when ROW violates a FOREIGN KEY of TBL."
  (when (and db (asql-db-foreign-keys db))
    (let ((cols (asql-table-columns tbl)))
      (dolist (spec (table-fk-list tbl))
        (let* ((cidx (first spec))
               (ptable (second spec))
               (err (fk-parent-target-error db (asql-table-name tbl) spec))
               (v (aref row cidx)))
          (when err
            ;; a foreign key mismatch is a schema error, never an ignorable
            ;; constraint violation and never a 23503 with a NIL key
            (error 'sql-runtime-error :code "XX000" :message err))
          (unless (sql-null-p v)
            (let* ((pcol (fk-parent-col-name db spec))
                   (buckets (fk-parent-buckets db ptable pcol)))
              (when (or (null buckets)
                        (not (nth-value 1 (gethash (sql-value-key v) buckets))))
                (return (cons "23503"
                              (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                      (asql-table-name tbl)
                                      (colinfo-name (aref cols cidx))
                                      ptable pcol))))))))))
  nil)

(defun row-violation (tbl row others db params)
  "The first constraint violation of ROW against TBL's other rows OTHERS, as
(CODE . MESSAGE), or NIL.  Checks run in SQLite's reporting order:
NOT NULL, UNIQUE, CHECK, FOREIGN KEY."
  (or (row-not-null-violation tbl row)
      (row-unique-violation tbl row others db params)
      (row-check-violation tbl row db params)
      (row-fk-violation tbl row db)))

(defun signal-violation (v)
  (when v
    (error 'sql-runtime-error :code (car v) :message (cdr v))))

;;;; ---------------------------------------------------------------------------
;;;; RETURNING projection
;;;; ---------------------------------------------------------------------------

(defun returning-plan (items alias cnames)
  "Expand the RETURNING ITEMS of a statement whose post-statement rows are
visible under table ALIAS with column names CNAMES (a vector).  Returns an
alist of (EXPRESSION . OUTPUT-NAME)."
  (let ((out nil))
    (dolist (it items (nreverse out))
      (let ((e (select-item-expr it))
            (nm (select-item-alias it)))
        (if (star-expr-p e)
            (let ((tbl (star-expr-table e)))
              (unless (or (null tbl) (string= tbl alias))
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "no such table: ~A" tbl)))
              (dotimes (i (length cnames))
                (let ((cn (aref cnames i)))
                  (push (cons (make-col-expr :table alias :name cn) cn) out))))
            (push (cons e (or nm (if (col-expr-p e) (col-expr-name e) "expr"))) out))))))

(defun returning-eval (plan alias cnames row db params)
  "Evaluate a RETURNING PLAN against one post-statement ROW; list of values."
  (let ((ec (make-ectx :frame (row->frame (list (cons alias cnames)) row)
                       :outers nil :db db :params params)))
    (mapcar (lambda (p) (eval-expr (car p) ec)) plan)))

(defun returning-result (plan alias cnames rows db params)
  "Project ROWS through PLAN: (values COLUMN-NAMES ROW-LISTS)."
  (values (mapcar #'cdr plan)
          (mapcar (lambda (r) (returning-eval plan alias cnames r db params))
                  rows)))

;;;; ---------------------------------------------------------------------------
;;;; INSERT
;;;; ---------------------------------------------------------------------------

(defun resolve-assignment-columns (tbl sets)
  "Resolve the column names of an assignment list SETS against TBL, refusing
unknown or duplicate target columns (shared by UPDATE, UPSERT and EXPLAIN)."
  (let ((cnames (table-col-names tbl))
        (seen (make-hash-table :test 'equal)))
    (mapcar (lambda (s)
              (let ((cn (car s)))
                (when (nth-value 1 (gethash cn seen))
                  (error 'sql-runtime-error :code "42701"
                         :message (format nil "duplicate column name: ~A" cn)))
                (setf (gethash cn seen) t)
                (let ((pos (position cn cnames :test #'string=)))
                  (unless pos
                    (error 'sql-runtime-error :code "42703"
                           :message (format nil "no such column: ~A" cn)))
                  (when (colinfo-generated-expr (aref (asql-table-columns tbl) pos))
                    (error 'sql-runtime-error :code "42000"
                           :message (format nil "cannot UPDATE generated column \"~A\"" cn)))
                  (cons pos (cdr s)))))
            sets)))

(defun resolve-insert-columns (tbl stmt-cols)
  "Column indices of INSERT target STMT-COLS (all columns when NIL), refusing
unknown or duplicate target columns (shared by execution and EXPLAIN)."
  (let ((cnames (table-col-names tbl)))
    (if stmt-cols
        (let ((seen (make-hash-table :test 'equal))
              (out nil))
          (dolist (cn stmt-cols)
            (when (nth-value 1 (gethash cn seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "duplicate column name: ~A" cn)))
            (setf (gethash cn seen) t)
            (let ((pos (position cn cnames :test #'string=)))
              (unless pos
                (error 'sql-runtime-error :code "42703"
                       :message (format nil "no such column: ~A" cn)))
              (when (colinfo-generated-expr (aref (asql-table-columns tbl) pos))
                (error 'sql-runtime-error :code "42000"
                       :message (format nil "cannot INSERT into generated column \"~A\"" cn)))
              (push pos out)))
          (nreverse out))
        (let ((l nil) (n (length cnames))
              (cols (asql-table-columns tbl)))
          (dotimes (i n (nreverse l))
            ;; generated columns are excluded from the implicit column list
            (unless (colinfo-generated-expr (aref cols i)) (push i l)))))))

(defun validate-insert-values-arity (stmt nidxs)
  "Refuse a VALUES row whose term count disagrees with the target column count."
  (dolist (rexprs (stmt-insert-rows stmt))
    (unless (= (length rexprs) nidxs)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "INSERT has ~D values for ~D columns"
                              (length rexprs) nidxs))))
  t)

(defun insert-candidate-rows (db stmt tbl idxs params)
  "Evaluate the VALUES / SELECT source of STMT into the list of proposed row
vectors for TBL (column DEFAULTs applied, listed columns overwritten)."
  (let ((rows nil))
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
             (compute-generated-columns tbl row db params)
             (push row rows)))))
      ((stmt-insert-query stmt)
       (multiple-value-bind (qcols qrows)
           (exec-select (stmt-insert-query stmt) db params nil)
         (unless (= (length qcols) (length idxs))
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "INSERT has ~D values for ~D columns"
                                   (length qcols) (length idxs))))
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
             (compute-generated-columns tbl row db params)
             (push row rows)))))
      (t (error 'sql-syntax-error :message "INSERT requires VALUES or SELECT")))
    (nreverse rows)))

(defun resolve-upsert-target (tbl target)
  "Conflict target columns of an ON CONFLICT clause: :ANY when the target was
omitted, else the sorted column indexes of the matching PRIMARY KEY / UNIQUE
constraint.  A target that names no unique constraint is refused like SQLite."
  (if (eq target :any)
      :any
      (progn
        (when (null target)
          (error 'sql-runtime-error :code "42601"
                 :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
        (let ((cnames (table-col-names tbl))
              (idxs nil))
          (dolist (cname target)
            (let ((idx (position cname cnames :test #'string=)))
              (unless idx
                (error 'sql-runtime-error :code "42703"
                       :message (format nil "no such column: ~A" cname)))
              (push idx idxs)))
          (setq idxs (sort (remove-duplicates idxs) #'<))
          (unless (some (lambda (cs) (equal (sort (copy-list cs) #'<) idxs))
                        (unique-constraint-columns tbl))
            (error 'sql-runtime-error :code "42601"
                   :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
          idxs))))

(defstruct ins-state
  db tbl name alias cnames params or-clause upsert-action target-cols sets uwhere
  ret-plan rows tail updated tally (ret-rows nil))

(defun record-returning-row (st row)
  "Remember the RETURNING projection of the post-statement ROW."
  (let ((plan (ins-state-ret-plan st)))
    (when plan
      (push (returning-eval plan (ins-state-alias st) (ins-state-cnames st) row
                            (ins-state-db st) (ins-state-params st))
            (ins-state-ret-rows st))))
  (values))

(defun insert-install-row (st row)
  "Append ROW to the state's current row list, count it and record RETURNING."
  (let ((tail (ins-state-tail st)))
    (if tail
        (let ((cell (list row)))
          (setf (cdr tail) cell
                (ins-state-tail st) cell))
        (setf (ins-state-rows st) (list row)
              (ins-state-tail st) (ins-state-rows st))))
  (incf (ins-state-tally st))
  (record-returning-row st row)
  nil)

(defun insert-replace-row (st cand)
  "INSERT OR REPLACE one row: delete every row conflicting on any PRIMARY KEY /
UNIQUE constraint, then insert the replacement (SQLite REPLACE semantics)."
  (let* ((tbl (ins-state-tbl st))
         (db (ins-state-db st))
         (params (ins-state-params st))
         (row (vec-copy cand))
         (cols (asql-table-columns tbl))
         (n (length cols)))
    ;; SQLite's REPLACE substitutes the column DEFAULT for a NULL in a NOT NULL
    ;; column; a column without a default keeps the NULL and then aborts.
    (dotimes (i n)
      (let ((c (aref cols i)))
        (when (and (colinfo-not-null c) (sql-null-p (aref row i)))
          (let ((d (colinfo-default c)))
            (when d
              (setf (aref row i)
                    (eval-expr d (make-ectx :frame (make-rowframe :groups nil)
                                            :db db :params params))))))))
    (signal-violation (row-not-null-violation tbl row))
    (signal-violation (row-check-violation tbl row db params))
    (signal-violation (row-fk-violation tbl row db))
    (let ((conflicts (row-conflicts tbl row (ins-state-rows st))))
      (when conflicts
        (let* ((dead (remove-duplicates (mapcar #'cdr conflicts) :test #'eq))
               (post (let ((acc nil))
                       (dolist (r (ins-state-rows st) (nreverse acc))
                         (unless (member r dead :test #'eq) (push r acc))))))
          ;; the conflicting rows are really deleted: a child row still pointing
          ;; at one of their keys refuses the REPLACE (SQLSTATE 23503)
          (fk-enforce-parent-change db (ins-state-name st) (ins-state-rows st) post)
          (setf (ins-state-rows st) post
                (ins-state-tail st) (last post)))))
    ;; after deleting every conflicting row no uniqueness conflict may remain
    (signal-violation (row-unique-violation tbl row (ins-state-rows st) db params))
    (insert-install-row st row)))

(defun upsert-do-update (st cand existing)
  "ON CONFLICT DO UPDATE: rewrite the conflicting row EXISTING from CAND."
  (let* ((tbl (ins-state-tbl st))
         (db (ins-state-db st))
         (params (ins-state-params st))
         (cnames (ins-state-cnames st))
         (alias (ins-state-alias st))
         (rows (ins-state-rows st))
         (ec (make-ectx :frame (row->frame (list (cons alias cnames)) existing)
                        :outers nil :db db :params params
                        :excluded (make-colgroup :alias "excluded" :names cnames
                                                 :values cand)))
         (uwhere (ins-state-uwhere st)))
    ;; the WHERE and every SET expression read the *existing* row (the SETs are
    ;; all evaluated against the pre-update row); the proposed row is visible as
    ;; excluded.<col>
    (if (and uwhere (not (sql-truthy-p (eval-expr uwhere ec))))
        nil
        (let* ((nr (vec-copy existing))
               (others (remove existing rows :test #'eq)))
          (dolist (s (ins-state-sets st))
            (setf (aref nr (car s)) (eval-expr (cdr s) ec)))
          (signal-violation (row-violation tbl nr others db params))
          (let ((post (substitute nr existing rows :test #'eq)))
            (fk-enforce-parent-change db (ins-state-name st) rows post)
            (setf (ins-state-rows st) post
                  (ins-state-tail st) (last post)))
          (setf (gethash existing (ins-state-updated st)) t
                (gethash nr (ins-state-updated st)) t)
          (incf (ins-state-tally st))
          (record-returning-row st nr)
          nil))))

(defun insert-upsert-row (st cand)
  "One row of an INSERT ... ON CONFLICT DO NOTHING / DO UPDATE statement."
  (let* ((tbl (ins-state-tbl st))
         (db (ins-state-db st))
         (params (ins-state-params st))
         (rows (ins-state-rows st))
         (or-clause (ins-state-or-clause st))
         (tcols (ins-state-target-cols st))
         (hit (if (eq tcols :any)
                  (dolist (cs (unique-constraint-columns tbl) nil)
                    (let ((r (row-conflict-on-cols tbl cand rows cs)))
                      (when r (return r))))
                  (row-conflict-on-cols tbl cand rows tcols))))
    (cond
      ((null hit)
       ;; no conflict on the ON CONFLICT target: an ordinary insert, where every
       ;; other constraint follows the statement's OR clause
       (let ((v (row-violation tbl cand rows db params)))
         (cond ((null v) (insert-install-row st cand) nil)
               ((eq or-clause :ignore) nil)
               ((eq or-clause :fail) :stop)
               (t (signal-violation v)))))
      ((eq (ins-state-upsert-action st) :nothing) nil)
      ((gethash hit (ins-state-updated st))
       (error 'sql-runtime-error :code "21000"
              :message "ON CONFLICT DO UPDATE command cannot affect row a second time"))
      (t (upsert-do-update st cand hit)))))

(defun insert-apply-row (st cand)
  "Resolve one proposed insert row CAND; :STOP when OR FAIL ends the statement."
  (let ((or-clause (ins-state-or-clause st)))
    (cond
      ((eq or-clause :replace)
       (insert-replace-row st cand)
       nil)
      ((ins-state-upsert-action st) (insert-upsert-row st cand))
      (t
       (let ((v (row-violation (ins-state-tbl st) cand (ins-state-rows st)
                               (ins-state-db st) (ins-state-params st))))
         (cond ((null v) (insert-install-row st cand) nil)
               ((eq or-clause :ignore) nil)
               ((eq or-clause :fail) :stop)
               (t (signal-violation v))))))))

(defun exec-insert-conflicts (db stmt tbl name idxs params)
  "Row-by-row INSERT for OR IGNORE / OR REPLACE / OR FAIL and ON CONFLICT: the
conflict resolution of one row changes the row set the next row sees.  The
statement is atomic: an error restores the pre-statement rows."
  (let* ((cnames (table-col-name-vec tbl))
         (action (stmt-insert-upsert-action stmt))
         (returning (stmt-insert-returning stmt))
         (snap (when (asql-db-foreign-keys db) (snapshot-all-table-rows db)))
         (orig (asql-table-rows tbl))
         (rows (copy-list orig))
         (st (make-ins-state :db db :tbl tbl :name name :alias name :cnames cnames
                             :params params
                             :or-clause (stmt-insert-or-clause stmt)
                             :upsert-action action
                             :target-cols (if action
                                              (resolve-upsert-target
                                               tbl (stmt-insert-upsert-target stmt))
                                              nil)
                             :sets (resolve-assignment-columns
                                    tbl (stmt-insert-upsert-sets stmt))
                             :uwhere (stmt-insert-upsert-where stmt)
                             :ret-plan (when returning
                                         (returning-plan returning name cnames))
                             :rows rows
                             :tail (last rows)
                             :updated (make-hash-table :test 'eq)
                             :tally 0)))
    (handler-case
        (let ((stop nil))
          (dolist (cand (insert-candidate-rows db stmt tbl idxs params))
            (unless stop
              (when (eq (insert-apply-row st cand) :stop)
                (setq stop t)))))
      (error (e)
        (if snap
            (restore-table-rows-snapshot snap)
            (progn (setf (asql-table-rows tbl) orig)
                   (clear-table-row-caches tbl)))
        (error e)))
    (when (> (ins-state-tally st) 0)
      (setf (asql-table-rows tbl) (ins-state-rows st))
      (clear-table-row-caches tbl)
      (db-mark-table-dirty db name))
    (let ((tag (format nil "INSERT 0 ~D" (ins-state-tally st))))
      (if (ins-state-ret-plan st)
          (make-exec-result :columns (mapcar #'cdr (ins-state-ret-plan st))
                            :rows (nreverse (ins-state-ret-rows st))
                            :command-p t :tag tag)
          (make-exec-result :command-p t :tag tag)))))

(defun exec-insert (db stmt params)
  (let* ((name (stmt-insert-table stmt))
         (tbl (require-table db name))
         (stmt-cols (stmt-insert-columns stmt))
         (or-clause (stmt-insert-or-clause stmt))
         (upsert-action (stmt-insert-upsert-action stmt))
         (returning (stmt-insert-returning stmt))
         (idxs (resolve-insert-columns tbl stmt-cols)))
    (validate-insert-values-arity stmt (length idxs))
    (if (or (not (member or-clause '(nil :abort))) upsert-action)
        (exec-insert-conflicts db stmt tbl name idxs params)
        ;; plain INSERT: one atomic batch, exactly as before
        (let ((new-rows (insert-candidate-rows db stmt tbl idxs params)))
          (when new-rows
            (let ((all (append (asql-table-rows tbl) new-rows)))
              (validate-row-set tbl all new-rows db params)
              (setf (asql-table-rows tbl) all)
              (clear-table-row-caches tbl)))
          (when new-rows (db-mark-table-dirty db name))
          (if returning
              (let* ((cnamev (table-col-name-vec tbl))
                     (plan (returning-plan returning name cnamev)))
                (multiple-value-bind (rcnames rrows)
                    (returning-result plan name cnamev new-rows db params)
                  (make-exec-result :columns rcnames :rows rrows :command-p t
                                    :tag (format nil "INSERT 0 ~D"
                                                 (length new-rows)))))
              (make-exec-result :command-p t
                                :tag (format nil "INSERT 0 ~D" (length new-rows))))))))

(defun exec-update (db stmt params)
  (let* ((tname (stmt-update-table stmt))
         (tbl (require-table db tname))
         (cnamev (table-col-name-vec tbl))
         (alias (or (stmt-update-alias stmt) tname))
         (groups (list (cons alias cnamev)))
         (resolved (resolve-assignment-columns tbl (stmt-update-sets stmt)))
         (where (stmt-update-where stmt))
         (from (stmt-update-from stmt))
         (returning (stmt-update-returning stmt))
         (rplan (when returning (returning-plan returning alias cnamev)))
         (new-rows nil)
         (changed nil)
         (count 0))
    (if from
        ;; UPDATE ... FROM: nested loop of every target row against the FROM
        ;; sources; the first matching source row updates the target row (SQLite
        ;; leaves the choice unspecified, this picks a deterministic first match)
        (let* ((src (build-from from db params nil))
               (fgroups (rsource-groups src))
               (frows (rsource-rows src))
               (allgroups (append groups fgroups)))
          (dolist (r (asql-table-rows tbl))
            (let ((match nil))
              (dolist (fr frows)
                (unless match
                  (let ((ec (make-ectx :frame (row->frame allgroups (concat-rows r fr))
                                       :outers nil :db db :params params)))
                    (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                      (setq match ec)))))
              (if match
                  (let ((nr (vec-copy r)))
                    (dolist (s resolved)
                      (setf (aref nr (car s)) (eval-expr (cdr s) match)))
                    (compute-generated-columns tbl nr db params)
                    (incf count)
                    (push nr changed)
                    (push nr new-rows))
                  (push r new-rows)))))
        (dolist (r (asql-table-rows tbl))
          (let* ((frame (row->frame groups r))
                 (ec (make-ectx :frame frame :outers nil :db db :params params)))
            (if (or (null where) (sql-truthy-p (eval-expr where ec)))
                (let ((nr (vec-copy r)))
                  (dolist (s resolved)
                    (setf (aref nr (car s)) (eval-expr (cdr s) ec)))
                  (compute-generated-columns tbl nr db params)
                  (incf count)
                  (push nr changed)
                  (push nr new-rows))
                (push r new-rows)))))
    (setq new-rows (nreverse new-rows)
          changed (nreverse changed))
    (when (> count 0)
      ;; NOT NULL / CHECK / FOREIGN KEY only apply to the rows this UPDATE
      ;; rewrote; uniqueness is checked against the whole post-update row set
      (validate-row-set tbl new-rows changed db params)
      ;; a child row still pointing at a key this UPDATE removes refuses it,
      ;; unless the foreign key cascades or nulls the child column
      (let ((snap (and (asql-db-foreign-keys db) (snapshot-all-table-rows db)))
            (old (asql-table-rows tbl)))
        (setf (asql-table-rows tbl) new-rows)
        (clear-table-row-caches tbl)
        (handler-case (fk-enforce-parent-change db tname old new-rows params)
          (error (e) (when snap (restore-table-rows-snapshot snap)) (error e)))))
    (setf (asql-table-rows tbl) new-rows)
    (clear-table-row-caches tbl)
    (when (> count 0) (db-mark-table-dirty db tname))
    (if rplan
        (make-exec-result :columns (mapcar #'cdr rplan)
                          :rows (mapcar (lambda (r)
                                          (returning-eval rplan alias cnamev r
                                                          db params))
                                        changed)
                          :command-p t :tag (format nil "UPDATE ~D" count))
        (make-exec-result :command-p t :tag (format nil "UPDATE ~D" count)))))

(defun exec-delete (db stmt params)
  (let* ((tname (stmt-delete-table stmt))
         (tbl (require-table db tname))
         (cnamev (table-col-name-vec tbl))
         (alias (or (stmt-delete-alias stmt) tname))
         (groups (list (cons alias cnamev)))
         (where (stmt-delete-where stmt))
         (returning (stmt-delete-returning stmt))
         (rplan (when returning (returning-plan returning alias cnamev)))
         (new-rows nil)
         (gone nil)
         (count 0))
    (dolist (r (asql-table-rows tbl))
      (let* ((frame (row->frame groups r))
             (ec (make-ectx :frame frame :outers nil :db db :params params)))
        (if (or (null where) (sql-truthy-p (eval-expr where ec)))
            (progn (incf count) (push r gone))
            (push r new-rows))))
    (setq new-rows (nreverse new-rows)
          gone (nreverse gone))
    ;; a child row still pointing at a deleted parent key refuses the DELETE,
    ;; unless the foreign key cascades or nulls the child column
    (when (> count 0)
      (let ((snap (and (asql-db-foreign-keys db) (snapshot-all-table-rows db)))
            (old (asql-table-rows tbl)))
        (setf (asql-table-rows tbl) new-rows)
        (clear-table-row-caches tbl)
        (handler-case (fk-enforce-parent-change db tname old new-rows params)
          (error (e) (when snap (restore-table-rows-snapshot snap)) (error e)))))
    (setf (asql-table-rows tbl) new-rows)
    (clear-table-row-caches tbl)
    (when (> count 0) (db-mark-table-dirty db tname))
    (if rplan
        (make-exec-result :columns (mapcar #'cdr rplan)
                          :rows (mapcar (lambda (r)
                                          (returning-eval rplan alias cnamev r
                                                          db params))
                                        gone)
                          :command-p t :tag (format nil "DELETE ~D" count))
        (make-exec-result :command-p t :tag (format nil "DELETE ~D" count)))))

(defun fk-value-keys (rows colidx)
  "Hash of the value keys held by ROWS' column COLIDX (NULLs skipped)."
  (let ((ht (make-hash-table :test 'equal)))
    (dolist (r rows)
      (let ((v (aref r colidx)))
        (unless (sql-null-p v) (setf (gethash (sql-value-key v) ht) t))))
    ht))

(defun fk-child-specs-referencing (db parent-table)
  "Every FOREIGN KEY in DB that points at PARENT-TABLE, as
(CHILD-TABLE CHILD-COLIDX FK-SPEC), where FK-SPEC is the TABLE-FK-LIST entry
(CHILD-COLIDX PARENT-TABLE PARENT-COLS ON-DELETE DEFERRABLE INITIALLY-DEFERRED).
The parent column is resolved with FK-PARENT-COL-NAME at use sites, so the
ordinary `REFERENCES parent` form (no column list) works everywhere."
  (let ((out nil))
    (maphash (lambda (k v)
               (declare (ignore k))
               (dolist (spec (table-fk-list v))
                 (when (string= (second spec) parent-table)
                   (push (list v (first spec) spec) out))))
             (asql-db-tables db))
    (nreverse out)))

(defvar *fk-cascade-depth* 0
  "Current recursion depth of ON DELETE CASCADE / SET NULL.")

(defun snapshot-all-table-rows (db)
  "Shallow copy of every table's row list, to roll a failed cascade back."
  (let ((out nil))
    (maphash (lambda (k v)
               (declare (ignore k))
               (push (cons v (copy-list (asql-table-rows v))) out))
             (asql-db-tables db))
    out))

(defun restore-table-rows-snapshot (snap)
  "Install the row lists captured by SNAPSHOT-ALL-TABLE-ROWS."
  (dolist (p snap)
    (setf (asql-table-rows (car p)) (cdr p))
    (clear-table-row-caches (car p)))
  (values))

(defun fk-removed-keys (old-rows new-rows colidx)
  "Hash of the value keys OLD-ROWS hold in COLIDX that NEW-ROWS no longer hold."
  (let ((gone (fk-value-keys old-rows colidx))
        (live (fk-value-keys new-rows colidx))
        (removed (make-hash-table :test 'equal)))
    (maphash (lambda (k v)
               (declare (ignore v))
               (unless (nth-value 1 (gethash k live))
                 (setf (gethash k removed) t)))
             gone)
    removed))

(defun fk-row-removed-key-p (row colidx removed)
  "T when ROW's COLIDX holds a non-NULL key present in REMOVED."
  (let ((v (aref row colidx)))
    (and (not (sql-null-p v))
         (nth-value 1 (gethash (sql-value-key v) removed)))))

(defun fk-enforce-parent-change (db ptable old-rows new-rows &optional params)
  "Apply the referential actions of PTABLE's child FOREIGN KEYs after a DELETE
or UPDATE removed the keys OLD-ROWS held and NEW-ROWS no longer hold.  ON
DELETE NO ACTION raises SQLSTATE 23503 (deferred for a DEFERRABLE INITIALLY
DEFERRED key); CASCADE deletes the referencing child rows (recursively, for
grandchildren); SET NULL nulls the child column and re-validates the child's
constraints.  Only runs when PRAGMA foreign_keys is ON and PTABLE's NEW-ROWS
are already installed in the catalog."
  (when (and db (asql-db-foreign-keys db) old-rows)
    (when (> *fk-cascade-depth* 64)
      (error 'sql-runtime-error :code "54001"
             :message "FOREIGN KEY cascade depth exceeded"))
    (let ((specs (fk-child-specs-referencing db ptable)))
      (when specs
        (let ((cnames (table-col-names (require-table db ptable))))
          (dolist (spec specs)
            (let* ((ctbl (first spec))
                   (cidx (second spec))
                   (fkspec (third spec))
                   (ctname (asql-table-name ctbl))
                   (action (fourth fkspec)))
              ;; resolve the parent column (the parent's PRIMARY KEY when the
              ;; REFERENCES clause omitted the column list); an unresolvable or
              ;; non-unique parent key is SQLite's "foreign key mismatch"
              (multiple-value-bind (parent-name pcol)
                  (fk-resolve-parent db ctname fkspec)
                (declare (ignore parent-name))
                (let ((pidx (position pcol cnames :test #'string=)))
                  (unless pidx
                    (fk-foreign-key-mismatch ctname ptable))
                  (let ((removed (fk-removed-keys old-rows new-rows pidx)))
                    (when (and (> (hash-table-count removed) 0)
                               (some (lambda (r)
                                       (fk-row-removed-key-p r cidx removed))
                                     (asql-table-rows ctbl)))
                      (cond
                        ((eq action :cascade)
                         (let ((before (asql-table-rows ctbl))
                               (keep nil))
                           (dolist (r before)
                             (unless (fk-row-removed-key-p r cidx removed)
                               (push r keep)))
                           (setq keep (nreverse keep))
                           (setf (asql-table-rows ctbl) keep)
                           (clear-table-row-caches ctbl)
                           (db-mark-table-dirty db ctname)
                           (let ((*fk-cascade-depth* (1+ *fk-cascade-depth*)))
                             (fk-enforce-parent-change db ctname before keep params))))
                        ((eq action :set-null)
                         (let ((before (asql-table-rows ctbl))
                               (newrows nil)
                               (changed nil))
                           (dolist (r before)
                             (if (fk-row-removed-key-p r cidx removed)
                                 (let ((nr (vec-copy r)))
                                   (setf (aref nr cidx) +sql-null+)
                                   (push nr changed)
                                   (push nr newrows))
                                 (push r newrows)))
                           (setq newrows (nreverse newrows)
                                 changed (nreverse changed))
                           (setf (asql-table-rows ctbl) newrows)
                           (clear-table-row-caches ctbl)
                           (db-mark-table-dirty db ctname)
                           ;; NOT NULL / CHECK / UNIQUE / FOREIGN KEY still hold
                           (validate-row-set ctbl newrows changed db params)
                           (let ((*fk-cascade-depth* (1+ *fk-cascade-depth*)))
                             (fk-enforce-parent-change db ctname before newrows params))))
                        ((fk-deferred-p db fkspec)
                         ;; a deferred NO ACTION violation is reported at COMMIT
                         (setf (asql-db-deferred-fk-pending db) t))
                        (t
                         (error 'sql-runtime-error :code "23503"
                                :message (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                                 ctname
                                                 (colinfo-name (aref (asql-table-columns ctbl) cidx))
                                                 ptable pcol))))))))))))))
  t)

(defun exec-alter-add-column (db stmt)
  "ALTER TABLE tbl ADD [COLUMN] col type [DEFAULT expr] [NOT NULL].
Existing rows are populated with the evaluated DEFAULT (or NULL), matching
SQLite."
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
    (let* ((dflt (col-def-default cd))
           (ec (make-ectx :frame (make-rowframe :groups nil) :db db :params nil))
           (dval (if dflt (eval-expr dflt ec) +sql-null+)))
      (when (and (col-def-not-null cd) (sql-null-p dval))
        (error 'sql-runtime-error :code "23502"
               :message (format nil "Cannot add a NOT NULL column with default value NULL: ~A"
                                cname)))
      ;; build the extended catalog entry and widened rows first, so a failed
      ;; CHECK / FOREIGN KEY validation leaves the table untouched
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
        ;; a CHECK / FOREIGN KEY declared on the added column must hold for the
        ;; widened rows too (SQLite evaluates constraints after the catalog change)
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
        (clear-table-row-caches tbl)))
    (db-mark-table-dirty db name)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defun expr-mentions-column-p (e colname)
  "T when expression E mentions column COLNAME."
  (let ((found nil))
    (walk-expr (lambda (x)
                 (when (and (col-expr-p x) (string= (col-expr-name x) colname))
                   (setq found t)))
               e)
    found))

(defun exec-alter-drop-column (db stmt)
  "ALTER TABLE tbl DROP COLUMN col: remove the column from the catalog and project
every stored row onto the remaining columns.  A column that another part of the
schema still depends on (PRIMARY KEY / UNIQUE / FOREIGN KEY / CHECK / index) or
the last remaining column is refused loudly rather than left dangling."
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
    ;; a CHECK attached to the dropped column disappears with it, but a CHECK on
    ;; any remaining column or a table-level CHECK that names it would dangle
    (dotimes (i n)
      (unless (= i pos)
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
      (let ((pcol (fk-parent-col-name db (third spec))))
        (when (and pcol (string= pcol cname))
          (error 'sql-unsupported-error
                 :message (format nil "cannot drop column ~S: FOREIGN KEY ~A.~A references it"
                                  cname
                                  (asql-table-name (first spec))
                                  (colinfo-name (aref (asql-table-columns (first spec))
                                                      (second spec))))))))
    (let ((inames nil))
      (maphash (lambda (k v)
                 (when (and (string= (asql-index-table v) tname)
                            (member cname (asql-index-columns v) :test #'string=))
                   (push k inames)))
               (asql-db-indexes db))
      (when inames
        (error 'sql-unsupported-error
               :message (format nil "cannot drop column ~S: index ~A refers to it"
                                cname (first inames)))))
    ;; ---- install the narrower column vector and project every row ----------
    (let ((newcols (make-array (1- n))))
      (do ((i 0 (1+ i)) (j 0))
          ((>= i n) newcols)
        (unless (= i pos)
          (setf (aref newcols j) (aref cols i))
          (incf j)))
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
    ;; the cached value indexes and column-name vector no longer describe TBL
    (setf (asql-table-col-hash tbl) nil
          (asql-table-col-names-cache tbl) nil)
    (db-mark-table-dirty db tname)
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

;;;; ---------------------------------------------------------------------------
;;;; Transactions
;;;; ---------------------------------------------------------------------------

(defun exec-begin (db)
  (when (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25001"
           :message "cannot start a transaction within a transaction"))
  ;; a pgwire session works on its own copy of the committed catalog from here
  ;; on, so nothing it writes is visible to another connection before COMMIT
  (detach-db-view db)
  (setf (asql-db-tx-active db) t
        (asql-db-tx-snapshot db) (take-snapshot db)
        (asql-db-savepoints db) nil)
  (begin-tx (asql-db-txm db))
  (make-exec-result :command-p t :tag "BEGIN"))

(defun tx-replay-into-shared (db shared)
  "Replay the statements DB recorded during its isolated transaction against
SHARED's latest committed catalog.  SHARED is restored (without replacing its
hash tables, so other sessions keep sharing it) when any statement fails, so a
refused COMMIT publishes nothing at all."
  (let ((log (nreverse (asql-db-txlog db))))
    (when log
      (let ((snap (take-snapshot shared)))
        (handler-case
            (dolist (entry log)
              (exec-statement-1 shared (car entry) (cdr entry)))
          (error (e)
            (ignore-errors (restore-snapshot-in-place shared snap))
            (error e))))))
  (values))

(defun exec-commit (db)
  (unless (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25P01"
           :message "cannot commit - no transaction is active"))
  (let ((shared (asql-db-shared db))
        (pending (asql-db-deferred-fk-pending db)))
    (handler-case
        (progn
          ;; 1. deferred FOREIGN KEY obligations are discharged at COMMIT time
          (fk-deferred-commit db)
          ;; 2. merge the session's changes into the latest committed catalog
          (when shared
            (tx-replay-into-shared db shared)
            ;; the session's own transaction manager staged no pages: close it
            (when (asql-db-txm db)
              (commit-tx (asql-db-txm db))))
          ;; 3. only once both succeeded: clear the transaction state and the
          ;; deferred-FK flags and rejoin the shared committed catalog
          (setf (asql-db-tx-active db) nil
                (asql-db-tx-snapshot db) nil
                (asql-db-savepoints db) nil
                (asql-db-deferred-fk-pending db) nil
                (asql-db-defer-fk-all db) nil)
          (when shared
            (attach-db-view db)))
      (error (e)
        ;; a failed COMMIT keeps the transaction open (and its deferred
        ;; obligations pending) so the client can ROLLBACK or retry COMMIT;
        ;; nothing was published
        (setf (asql-db-deferred-fk-pending db)
              (or pending (asql-db-deferred-fk-pending db)))
        (error e))))
  ;; The durable COMMIT happens in PERSIST-DB (see MAYBE-PERSIST), which logs
  ;; the new page images and fsyncs the log before acknowledging.
  (make-exec-result :command-p t :tag "COMMIT"))

(defun exec-rollback (db)
  (unless (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25P01"
           :message "cannot rollback - no transaction is active"))
  (restore-snapshot db (asql-db-tx-snapshot db))
  (rollback-tx (asql-db-txm db))
  ;; the snapshot is the last published state: nothing is dirty any more
  (db-clear-dirty db)
  (setf (asql-db-tx-active db) nil
        (asql-db-tx-snapshot db) nil
        (asql-db-savepoints db) nil
        ;; deferred FK state belongs to the transaction that just ended
        (asql-db-deferred-fk-pending db) nil
        (asql-db-defer-fk-all db) nil)
  ;; throw the private working copy away: the session sees committed rows again
  (attach-db-view db)
  (make-exec-result :command-p t :tag "ROLLBACK"))

(defun exec-savepoint (db name)
  (unless (asql-db-tx-active db)
    (detach-db-view db)
    (setf (asql-db-tx-active db) t
          (asql-db-tx-snapshot db) (take-snapshot db)))
  (savepoint-tx (asql-db-txm db) name)
  ;; the savepoint also remembers how many statements had been recorded, so a
  ;; ROLLBACK TO never replays a statement that was rolled back, and whether a
  ;; deferred FOREIGN KEY check was pending, matching SQLite's deferred state
  (push (list name (take-snapshot db) (length (asql-db-txlog db))
              (asql-db-deferred-fk-pending db))
        (asql-db-savepoints db))
  (make-exec-result :command-p t :tag "SAVEPOINT"))

(defun find-savepoint (db name)
  (dolist (sp (asql-db-savepoints db))
    (when (string= (car sp) name) (return sp))))

(defun exec-release (db name)
  (unless (find-savepoint db name)
    (error 'sql-runtime-error :code "3B001"
           :message (format nil "no such savepoint: ~A" name)))
  (release-savepoint-tx (asql-db-txm db) name)
  ;; drop NAME and every savepoint created after it
  (setf (asql-db-savepoints db)
        (cdr (member name (asql-db-savepoints db) :key #'car :test #'string=)))
  (make-exec-result :command-p t :tag "RELEASE"))

(defun exec-rollback-to (db name)
  (let ((sp (find-savepoint db name)))
    (unless sp
      (error 'sql-runtime-error :code "3B001"
             :message (format nil "no such savepoint: ~A" name)))
    (rollback-to-savepoint-tx (asql-db-txm db) name)
    (restore-snapshot db (second sp))
    (tx-log-truncate db (third sp))
    ;; deferred-constraint state returns to what it was at the savepoint;
    ;; PRAGMA defer_foreign_keys is left alone by ROLLBACK TO
    (setf (asql-db-deferred-fk-pending db) (fourth sp))
    ;; discard savepoints created after SP, keep SP itself
    (setf (asql-db-savepoints db)
          (member name (asql-db-savepoints db) :key #'car :test #'string=)))
  (make-exec-result :command-p t :tag "ROLLBACK"))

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
     (format nil "(~A ~A~A ~A)"
             (expr->text (like-expr-arg e))
             (if (like-expr-not-p e) "NOT " "")
             (if (like-expr-glob-p e) "GLOB" "LIKE")
             (expr->text (like-expr-pattern e))))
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

(defun index-positions (ix tbl)
  "Column indices of index IX inside table TBL."
  (let ((cnames (table-col-names tbl)))
    (mapcar (lambda (cn) (position cn cnames :test #'string=))
            (asql-index-columns ix))))

(defun index-key-for-row (row positions)
  (let* ((n (length positions))
         (key (make-array n)))
    (dotimes (i n key)
      (setf (aref key i) (aref row (nth i positions))))))

(defun index-entries-for (ix tbl rowids)
  "The (KEY . ROWID) pairs index IX must hold for TBL's current rows."
  (let* ((positions (index-positions ix tbl))
         (entries nil))
    (do ((rs (asql-table-rows tbl) (cdr rs))
         (ids rowids (cdr ids)))
        ((or (null rs) (null ids)))
      (push (cons (index-key-for-row (car rs) positions) (car ids)) entries))
    (nreverse entries)))

(defun db->catalog (db heap-pages btree-roots)
  "The catalog plist (see ASQL.STORAGE::CATALOG-ENCODE) describing DB."
  (let ((tables nil)
        (indexes nil)
        (names nil)
        (inames nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k names)) (asql-db-tables db))
    (dolist (name (sort names #'string<))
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
                        :unique (colinfo-unique c)
                        :default (let ((d (colinfo-default c)))
                                   (when d (expr->text d)))
                        :default-text (colinfo-default-text c)
                        :checks (mapcar #'expr->text (colinfo-checks c))
                        :collation (colinfo-collation c)
                        :generated (colinfo-generated-text c)
                        :generated-stored (colinfo-generated-stored-p c)
                        :fks (mapcar (lambda (fk)
                                       (list (fk-def-parent fk)
                                             (mapcar #'identity (fk-def-cols fk))
                                             (fk-def-on-delete fk)
                                             (fk-def-deferrable fk)
                                             (fk-def-initially-deferred fk)))
                                     (colinfo-fks c)))
                  colpl)))
        (push (list :name name
                    :columns (nreverse colpl)
                    :checks (mapcar #'expr->text (asql-table-checks tbl))
                    :strict (asql-table-strict tbl)
                    :without-rowid (asql-table-without-rowid tbl)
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
                    :seq (asql-index-seq ix)
                    :key-exprs (asql-index-key-texts ix)
                    :btree-root (or (gethash iname btree-roots) 0))
              indexes)))
    (list :tables (nreverse tables) :indexes (nreverse indexes))))

(defun sorted-hash-keys (ht)
  "Every key of HT in ascending string order."
  (let ((keys nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k keys)) ht)
    (sort keys #'string<)))

(defun persist-db-full (db pager)
  "Rebuild the whole database image from scratch: every heap, every B+tree and
the catalog chain, laid out from page 1.  Used for the first schema write (and
whenever no prior page mapping exists)."
  (let ((heap-pages (make-hash-table :test 'equal))
        (btree-roots (make-hash-table :test 'equal))
        (rowids (make-hash-table :test 'equal)))
    (asql.storage::pager-reset pager)
    ;; 1. heaps (they hand out the row ids the indexes refer to)
    (dolist (name (sorted-hash-keys (asql-db-tables db)))
      (let ((tbl (gethash name (asql-db-tables db))))
        (multiple-value-bind (heap ids)
            (asql.storage::heap-build pager (asql-table-rows tbl))
          (setf (gethash name heap-pages)
                (cons (asql.storage::heap-first-page heap)
                      (asql.storage::heap-last-page heap))
                (gethash name rowids) ids))))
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
    (db-clear-dirty db)
    t))

(defun persist-db-incremental (db pager)
  "Publish only what changed since the last persist: the dirty tables get a
fresh heap (their old chain is recycled onto the free list), the indexes built
over those tables get a fresh B+tree, the catalog chain is rewritten, and every
untouched heap/B+tree page is left exactly as it is."
  (let* ((layout (asql-db-layout db))
         (roots (asql-db-btree-roots db))
         (dirty-tables (asql-db-dirty-tables db))
         (dirty-indexes (asql-db-dirty-indexes db))
         (names (sorted-hash-keys (asql-db-tables db)))
         (inames (sorted-hash-keys (asql-db-indexes db)))
         (new-heaps (make-hash-table :test 'equal))
         (new-roots (make-hash-table :test 'equal))
         (rowids (make-hash-table :test 'equal))
         (rebuild (make-hash-table :test 'equal)))
    ;; a table needs a fresh heap when its rows changed, when it has no page
    ;; mapping yet, or when one of its indexes needs a rebuild anyway
    (dolist (name names)
      (let ((forced nil))
        (dolist (iname inames)
          (let ((ix (gethash iname (asql-db-indexes db))))
            (when (and (string= (asql-index-table ix) name)
                       (or (gethash iname dirty-indexes)
                           (null (gethash iname roots))))
              (setq forced t))))
        (when (or (gethash name dirty-tables)
                  (null (gethash name layout))
                  forced)
          (setf (gethash name rebuild) t))))
    ;; 1. heaps: rebuild the dirty ones, re-attach the rest
    (dolist (name names)
      (let* ((tbl (gethash name (asql-db-tables db)))
             (old (gethash name layout)))
        (if (gethash name rebuild)
            (progn
              (when old
                (asql.storage::heap-free-chain pager (car old)))
              (multiple-value-bind (heap ids)
                  (asql.storage::heap-build pager (asql-table-rows tbl))
                (setf (gethash name new-heaps)
                      (cons (asql.storage::heap-first-page heap)
                            (asql.storage::heap-last-page heap))
                      (gethash name rowids) ids)))
            (setf (gethash name new-heaps) old))))
    ;; 2. indexes: rebuild those over a rebuilt table, reuse every other root
    (dolist (iname inames)
      (let* ((ix (gethash iname (asql-db-indexes db)))
             (tname (asql-index-table ix))
             (tbl (find-table db tname)))
        (if (or (gethash tname rebuild)
                (gethash iname dirty-indexes))
            (let* ((entries (when (and tbl (null (asql-index-key-exprs ix)))
                              (index-entries-for ix tbl (gethash tname rowids))))
                   (old-root (gethash iname roots)))
              (when tbl (setf (asql-index-entries ix) entries))
              (when old-root
                (asql.storage::btree-free-tree pager old-root))
              (setf (gethash iname new-roots)
                    (asql.storage::btree-build pager entries)))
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
    (db-clear-dirty db)
    t))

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

(defun persist-db (db)
  "Publish DB's state to the database file.  Only the tables, indexes and pages
that actually changed since the last commit are rebuilt, WAL-logged and written
back; a schema change (or a database without a prior page mapping) still
rebuilds the whole image.  A statement that changed nothing writes nothing."
  (let ((pager (asql-db-pager db)))
    (when pager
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
          (error 'io-error :message (format nil "persistence failed: ~A" e)))))))

(defun verify-index (ix tbl heap)
  "Loudly refuse a reopen when persistent index IX disagrees with its heap."
  (when (asql-index-key-exprs ix) (return-from verify-index t))
  (let ((entries (asql-index-entries ix))
        (nrows (length (asql-table-rows tbl)))
        (positions (index-positions ix tbl)))
    (unless (= (length entries) nrows)
      (error 'io-error
             :message (format nil "index ~A holds ~D entries but table ~A has ~D rows"
                              (asql-index-name ix) (length entries)
                              (asql-index-table ix) nrows)))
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

(defun load-db (db pager)
  "Re-populate DB from the on-disk image: catalog, heaps, then B+tree indexes.
The catalog's heap pages and B+tree roots become the incremental persist
baseline, so a reopened database keeps them untouched until they change."
  (let ((catalog (asql.storage::catalog-read pager (asql.storage::pg-catalog-root pager))))
    (when catalog
      (let ((heaps (make-hash-table :test 'equal))
            (layout (asql-db-layout db))
            (roots (asql-db-btree-roots db)))
        (when layout (clrhash layout))
        (when roots (clrhash roots))
        (dolist (tspec (getf catalog :tables))
          (let* ((name (getf tspec :name))
                 (heap (asql.storage::heap-open pager
                                                (getf tspec :heap-first)
                                                (getf tspec :heap-last)))
                 (cols nil))
            (dolist (cspec (getf tspec :columns))
              (push (make-colinfo :name (getf cspec :name)
                                  :type (getf cspec :type)
                                  :not-null (getf cspec :not-null)
                                  :primary-key (getf cspec :primary-key)
                                  :pk-ordinal (or (getf cspec :pk-ordinal)
                                                  (if (getf cspec :primary-key) 1 0))
                                  :unique (getf cspec :unique)
                                  :default (load-default-expr (getf cspec :default))
                                  :default-text (getf cspec :default-text)
                                  :not-null-declared
                                  (let ((nd (getf cspec :not-null-declared :asql-missing)))
                                    (if (eq nd :asql-missing) nil (and nd t)))
                                  :type-given
                                  (let ((tg (getf cspec :type-given :asql-missing)))
                                    (if (eq tg :asql-missing)
                                        (let ((tp (getf cspec :type)))
                                          (and (stringp tp) (> (length tp) 0)))
                                        (and tg t)))
                                  :collation (or (getf cspec :collation) "BINARY")
                                  :generated-expr (load-expr-text (getf cspec :generated)
                                                                  "GENERATED")
                                  :generated-text (getf cspec :generated)
                                  :generated-stored-p (and (getf cspec :generated-stored) t)
                                  :checks (mapcar (lambda (s) (load-expr-text s "CHECK"))
                                                  (getf cspec :checks))
                                  :fks (mapcar (lambda (fk)
                                                 (make-fk-def
                                                  :parent (first fk)
                                                  :cols (mapcar #'identity (second fk))
                                                  :on-delete (or (third fk) :no-action)
                                                  :deferrable (and (fourth fk) t)
                                                  :initially-deferred (and (fifth fk) t)))
                                               (getf cspec :fks)))
                    cols))
            (setf (gethash name (asql-db-tables db))
                  (make-asql-table :name name
                                   :columns (coerce (nreverse cols) 'vector)
                                   :rows (heap-scan heap)
                                   :strict (and (getf tspec :strict) t)
                                   :without-rowid (and (getf tspec :without-rowid) t)
                                   :checks (mapcar (lambda (s) (load-expr-text s "CHECK"))
                                                   (getf tspec :checks)))
                  (gethash name heaps) heap)
            (when layout
              (setf (gethash name layout)
                    (cons (or (getf tspec :heap-first) 0)
                          (or (getf tspec :heap-last) 0))))))
        (dolist (ispec (getf catalog :indexes))
          (let* ((name (getf ispec :name))
                 (ix (make-asql-index :name name
                                      :table (getf ispec :table)
                                      :columns (getf ispec :columns)
                                      :unique (getf ispec :unique)
                                      :key-exprs (mapcar (lambda (s)
                                                           (load-expr-text s "INDEX KEY"))
                                                         (getf ispec :key-exprs))
                                      :key-texts (getf ispec :key-exprs)
                                      :seq (or (getf ispec :seq) 0)))
                 (entries nil))
            (when (> (asql-index-seq ix) (asql-db-index-seq db))
              (setf (asql-db-index-seq db) (asql-index-seq ix)))
            (unless (asql-index-key-exprs ix)
              (btree-range-scan pager (getf ispec :btree-root) nil nil
                                (lambda (k rowid) (push (cons k rowid) entries))))
            (setf (asql-index-entries ix) (nreverse entries))
            (let ((tbl (find-table db (asql-index-table ix)))
                  (heap (gethash (asql-index-table ix) heaps)))
              (when (and tbl heap)
                (verify-index ix tbl heap)))
            (setf (gethash name (asql-db-indexes db)) ix)
            (when roots
              (setf (gethash name roots) (or (getf ispec :btree-root) 0)))))
        ;; the on-disk page mapping is now known: persist incrementally
        (setf (asql-db-persist-valid db) t)
        (db-clear-dirty db))))
  db)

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

;;;; ---------------------------------------------------------------------------
;;;; Statement dispatch
;;;; ---------------------------------------------------------------------------

(defun exec-statement (db stmt params)
  (let* ((autocommit (not (asql-db-tx-active db)))
         (defer-check (and autocommit (db-deferred-fk-active-p db)
                           (or (stmt-insert-p stmt) (stmt-update-p stmt)
                               (stmt-delete-p stmt))))
         (snap (when defer-check (snapshot-all-table-rows db))))
    (handler-case
        (let ((res (exec-statement-1 db stmt params)))
          ;; inside an isolated session transaction, remember the change so COMMIT
          ;; can merge it into the latest committed catalog
          (tx-log-record db stmt params)
          (unless (or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
                      (stmt-values-p stmt)
                      (stmt-pragma-p stmt) (stmt-begin-p stmt)
                      (asql.sql::stmt-explain-p stmt)
                      (asql.sql::stmt-attach-p stmt) (asql.sql::stmt-detach-p stmt)
                      (asql.sql::stmt-set-p stmt) (asql.sql::stmt-show-p stmt)
                      (asql.sql::stmt-reset-p stmt))
            ;; an autocommit statement commits implicitly: deferred FKs are due
            (when (and autocommit (asql-db-deferred-fk-pending db))
              (fk-deferred-commit db))
            (maybe-persist db))
          res)
      (error (e)
        (when (and snap (asql-db-deferred-fk-pending db))
          ;; a failed implicit commit leaves no partial state behind
          (restore-table-rows-snapshot snap)
          (setf (asql-db-deferred-fk-pending db) nil))
        (error e)))))

;;;; ---------------------------------------------------------------------------
;;;; Session configuration (SET / SHOW / RESET)
;;;; ---------------------------------------------------------------------------
;;;
;;; PostgreSQL clients (psql, psycopg, drivers) issue SET / SHOW / RESET during
;;; startup.  Values are plain text, exactly like PostgreSQL's GUC settings; the
;;; defaults below cover everything a stock client asks about.

(defparameter *default-settings*
  '(("application_name" . "")
    ("bytea_output" . "hex")
    ("client_encoding" . "UTF8")
    ("datestyle" . "ISO, MDY")
    ("default_transaction_isolation" . "read committed")
    ("default_transaction_read_only" . "off")
    ("extra_float_digits" . "1")
    ("integer_datetimes" . "on")
    ("intervalstyle" . "postgres")
    ("is_superuser" . "on")
    ("lc_collate" . "C")
    ("lc_ctype" . "C")
    ("max_identifier_length" . "63")
    ("search_path" . "\"$user\", public")
    ("server_encoding" . "UTF8")
    ("server_version" . "15.0")
    ("server_version_num" . "150000")
    ("session_authorization" . "postgres")
    ("standard_conforming_strings" . "on")
    ("timezone" . "UTC")
    ("transaction_isolation" . "read committed")
    ("transaction_read_only" . "off"))
  "Default session settings: (name . text-value) pairs.")

(defun db-settings (db)
  "Session settings hash for DB, created on first use."
  (or (asql-db-settings db)
      (setf (asql-db-settings db) (make-hash-table :test 'equal))))

(defun setting-get (db name)
  "Value of setting NAME.  Returns (values value found-p)."
  (multiple-value-bind (v found) (gethash name (db-settings db))
    (if found
        (values v t)
        (let ((pair (assoc name *default-settings* :test #'string-equal)))
          (if pair (values (cdr pair) t) (values nil nil))))))

(defun setting-set (db name value)
  (setf (gethash name (db-settings db)) value)
  value)

(defun setting-reset (db name)
  (remhash name (db-settings db))
  (values))

(defun exec-set (db stmt)
  "SET name = value / SET name TO value / SET name TO DEFAULT."
  (let ((name (asql.sql::stmt-set-name stmt))
        (value (asql.sql::stmt-set-value stmt)))
    (if value
        (setting-set db name value)
        (setting-reset db name))
    (make-exec-result :command-p t :tag "SET")))

(defun exec-reset (db stmt)
  "RESET name / RESET ALL."
  (let ((name (asql.sql::stmt-reset-name stmt)))
    (if (string-equal name "all")
        (clrhash (db-settings db))
        (setting-reset db name))
    (make-exec-result :command-p t :tag "RESET")))

(defun exec-show (db stmt)
  "SHOW name: one-row, one-column result holding the setting's value."
  (let ((name (asql.sql::stmt-show-name stmt)))
    (multiple-value-bind (value found) (setting-get db name)
      (unless found
        (error 'sql-runtime-error :code "42704"
               :message (format nil "unrecognized configuration parameter \"~A\""
                                name)))
      (make-exec-result :columns (list name)
                        :rows (list (list value))
                        :command-p nil
                        :tag "SHOW"))))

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

(defun reindex-index-in (db ih key ix)
  "Rebuild index IX from its table's current rows (deterministically by rowid)
and install a fresh index struct in IH under KEY, so transaction snapshots
keep the old struct untouched."
  (let* ((tname (asql-index-table ix))
         (tbl (find-table db tname))
         (entries nil))
    (when tbl
      (let ((ids nil))
        (dotimes (i (length (asql-table-rows tbl)))
          (push (1+ i) ids))
        (setq ids (nreverse ids))
        (setq entries (index-entries-for ix tbl ids))
        ;; the cached value buckets are derived from the rows: force a rebuild
        (setf (asql-table-col-hash tbl) nil)))
    (let ((newix (make-asql-index :name (asql-index-name ix)
                                  :table tname
                                  :columns (asql-index-columns ix)
                                  :unique (asql-index-unique ix)
                                  :entries entries
                                  :seq (asql-index-seq ix))))
      (setf (gethash key ih) newix)
      (db-mark-index-dirty db key)
      newix)))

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
    (when ih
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

(defun index-key-tuple (row positions)
  (let ((out nil))
    (dolist (p positions (nreverse out))
      (let ((v (aref row p)))
        (when (sql-null-p v) (return-from index-key-tuple :null))
        (push (sql-value-key v) out)))))

(defun unique-index-violation-message (ix tbl)
  (let ((acc nil))
    (dolist (cn (asql-index-columns ix))
      (push (concatenate 'string (asql-table-name tbl) "." cn) acc))
    (format nil "UNIQUE constraint failed: ~{~A~^, ~}" (nreverse acc))))

(defun row-unique-index-violation (tbl row others db params)
  (dolist (ix (table-indexes db tbl))
    (when (asql-index-unique ix)
      (when (index-predicate-matches-p ix tbl row db params)
        (let ((positions (index-positions ix tbl)))
          (when (and positions (every #'integerp positions))
            (let ((k (index-key-tuple row positions)))
              (unless (eq k :null)
                (dolist (r others)
                  (when (and (not (eq r row))
                             (index-predicate-matches-p ix tbl r db params)
                             (equal k (index-key-tuple r positions)))
                    (return-from row-unique-index-violation
                      (cons "23505" (unique-index-violation-message ix tbl))))))))))))
  nil)

(defun validate-unique-indexes (tbl rows db params)
  (dolist (ix (table-indexes db tbl))
    (when (asql-index-unique ix)
      (let ((positions (index-positions ix tbl)))
        (when (and positions (every #'integerp positions))
          (let ((seen (make-hash-table :test 'equal)))
            (dolist (r rows)
              (when (index-predicate-matches-p ix tbl r db params)
                (let ((k (index-key-tuple r positions)))
                  (unless (eq k :null)
                    (when (nth-value 1 (gethash k seen))
                      (error 'sql-runtime-error :code "23505"
                             :message (unique-index-violation-message ix tbl)))
                    (setf (gethash k seen) t)))))))))
  t))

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
         (tt (and allow-temp (gethash name (db-temp-tables db))))
         (tv (and allow-temp (gethash name (db-temp-views db))))
         (mv (and allow-main (gethash name (db-main-views db))))
         (mt (and allow-main
                  (and db (find-table db (if (or (null s) (string= s "main") (string= s "public"))
                                             name
                                             (concatenate 'string s "." name)))))))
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
         (q (view-parse-query view)))
    (multiple-value-bind (cols rows) (exec-select q db params nil)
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
         (q (view-parse-query view)))
    (prepare-query q db nil nil)))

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
                (setq n (if (or (string= s "main") (string= s "public"))
                            b
                            (concatenate 'string s "." b))))))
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
          (make-asql-view :name name :query-text text :temp temp))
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
       (make-exec-result :command-p t :tag "DROP TABLE"))
      ((find-table db name)
       (remhash key (db-tables-for db name))
       (dolist (ih (db-index-hashes db))
         (let ((dead nil))
           (maphash (lambda (k v) (when (string= (asql-index-table v) key) (push k dead))) ih)
           (dolist (k dead) (remhash k ih))))
       (remhash key (db-main-autoinc db))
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
           (seen (make-hash-table :test 'equal)))
      (dolist (c (stmt-create-index-columns stmt))
        (when (nth-value 1 (gethash c seen))
          (error 'sql-runtime-error :code "42701"
                 :message (format nil "duplicate column name: ~A" c)))
        (setf (gethash c seen) t)
        (unless (member c cnames :test #'string=)
          (error 'sql-runtime-error :code "42703"
                 :message (format nil "no such column: ~A" c))))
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
                                 :seq (incf (asql-db-index-seq db)))))
        (when (asql-index-unique ix)
          (let ((positions (index-positions ix tbl)))
            (when (every #'integerp positions)
              (let ((seen (make-hash-table :test 'equal)))
                (dolist (r (asql-table-rows tbl))
                  (when (index-predicate-matches-p ix tbl r db nil)
                    (let ((k (index-key-tuple r positions)))
                      (unless (eq k :null)
                        (when (nth-value 1 (gethash k seen))
                          (error 'sql-runtime-error :code "23505"
                                 :message (unique-index-violation-message ix tbl)))
                        (setf (gethash k seen) t)))))))))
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

(defun exec-insert (db stmt params)
  (let* ((name (stmt-insert-table stmt))
         (tbl (require-table db name))
         (stmt-cols (stmt-insert-columns stmt))
         (or-clause (stmt-insert-or-clause stmt))
         (upsert-action (stmt-insert-upsert-action stmt))
         (returning (stmt-insert-returning stmt))
         (idxs (resolve-insert-columns tbl stmt-cols)))
    (validate-insert-values-arity stmt (length idxs))
    (if (or (not (member or-clause '(nil :abort))) upsert-action)
        (exec-insert-conflicts db stmt tbl name idxs params)
        (let ((new-rows (insert-candidate-rows db stmt tbl idxs params)))
          (when new-rows
            (let ((h (db-main-or-temp-autoinc db tbl))
                  (nm (asql-table-name tbl))
                  (auto-idx (table-autoincrement-colidx tbl))
                  (idx (or (table-autoincrement-colidx tbl)
                           (table-integer-pk-colidx tbl))))
              (when idx
                (let ((need-max (or auto-idx
                                    (some (lambda (r) (sql-null-p (aref r idx)))
                                          new-rows))))
                  (if need-max
                      (let ((next (max (if auto-idx (or (gethash nm h) 0) 0)
                                       (current-max-col-int tbl idx)))
                            (newmark nil))
                        (dolist (r new-rows)
                          (let ((v (aref r idx)))
                            (cond ((sql-null-p v) (incf next) (setf (aref r idx) next)
                                   (when auto-idx (setq newmark next)))
                                  ((integerp v) (when (> v next) (setq next v))
                                   (when auto-idx (setq newmark next))))))
                        (insert-append-rows-fast tbl new-rows db params)
                        (when (and auto-idx newmark (> newmark (or (gethash nm h) 0)))
                          (setf (gethash nm h) newmark)))
                      (insert-append-rows-fast tbl new-rows db params))))
              (unless idx
                (insert-append-rows-fast tbl new-rows db params))))
          (when (and new-rows (not (table-temp-p db tbl)))
            (db-mark-table-dirty db name))
          (if returning
              (let* ((cnamev (table-col-name-vec tbl))
                     (plan (returning-plan returning name cnamev)))
                (multiple-value-bind (rcnames rrows)
                    (returning-result plan name cnamev new-rows db params)
                  (make-exec-result :columns rcnames :rows rrows :command-p t
                                    :tag (format nil "INSERT 0 ~D" (length new-rows)))))
              (make-exec-result :command-p t
                                :tag (format nil "INSERT 0 ~D" (length new-rows))))))))

(defun reindex-index-in (db ih key ix)
  (let* ((tname (asql-index-table ix))
         (tbl (find-table db tname))
         (entries nil))
    (when tbl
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
                                  :seq (asql-index-seq ix))))
      (setf (gethash key ih) newix)
      (db-mark-index-dirty db key)
      newix)))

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
                        :autoincrement (colinfo-autoincrement c)
                        :unique (colinfo-unique c)
                        :default (let ((d (colinfo-default c))) (when d (expr->text d)))
                        :default-text (colinfo-default-text c)
                        :checks (mapcar #'expr->text (colinfo-checks c))
                        :fks (mapcar (lambda (fk) (list (car fk) (mapcar #'identity (cdr fk))))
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
    (let ((views nil) (vnames nil) (ainc nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k vnames)) (db-main-views db))
      (dolist (vn (sort vnames #'string<))
        (push (list :name vn :query-text (asql-view-query-text (gethash vn (db-main-views db))))
              views))
      (maphash (lambda (k v) (push (list :name k :value (format nil "~D" v)) ainc))
               (db-main-autoinc db))
      (list :tables (nreverse tables) :indexes (nreverse indexes)
            :views (nreverse views) :autoinc ainc))))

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
    (list :tables (nreverse tables) :indexes (nreverse indexes)
          :views (nreverse views) :autoinc (nreverse ainc))))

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
                                  :autoincrement (getf cspec :autoincrement)
                                  :unique (getf cspec :unique)
                                  :default (load-default-expr (getf cspec :default))
                                  :default-text (getf cspec :default-text)
                                  :not-null-declared (getf cspec :not-null-declared)
                                  :type-given (getf cspec :type-given)
                                  :checks (mapcar (lambda (s) (load-expr-text s "CHECK"))
                                                  (getf cspec :checks))
                                  :fks (mapcar (lambda (fk)
                                                 (cons (first fk) (mapcar #'identity (second fk))))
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
                (vt (getf vspec :query-text)))
            (handler-case
                (let ((qs (asql.sql:parse-sql-all vt)))
                  (unless (and qs (null (cdr qs)))
                    (error "view text does not hold exactly one query")))
              (error (e)
                (error 'io-error
                       :message (format nil "corrupt catalog: cannot parse view ~A: ~A" vn e))))
            (setf (gethash vn (db-main-views db))
                  (make-asql-view :name vn :query-text vt :temp nil))))
        (dolist (aspec (getf catalog :autoinc))
          (let ((an (getf aspec :name))
                (av (getf aspec :value)))
            (handler-case
                (setf (gethash an (db-main-autoinc db))
                      (if (stringp av) (parse-integer av) av))
              (error (e)
                (error 'io-error
                       :message (format nil "corrupt catalog: bad AUTOINCREMENT mark for ~A: ~A" an e))))))
        (setf (asql-db-persist-valid db) t)
        (db-clear-dirty db))))
  db)

(defun stmt-schema-mutating-p (stmt)
  (or (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-create-view-p stmt) (stmt-drop-view-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)
      (stmt-pragma-p stmt)
      (asql.sql::stmt-attach-p stmt) (asql.sql::stmt-detach-p stmt)))

(defun tx-replayable-p (stmt)
  (or (stmt-insert-p stmt) (stmt-update-p stmt) (stmt-delete-p stmt)
      (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-create-view-p stmt) (stmt-drop-view-p stmt)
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
    (t nil)))

(defun tx-log-record (db stmt params)
  (when (and (db-isolated-p db) (asql-db-tx-active db)
             (tx-replayable-p stmt)
             (not (stmt-touches-temp-p db stmt)))
    (push (cons stmt params) (asql-db-txlog db)))
  (values))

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
           ((stmt-create-view-p stmt) (exec-create-view db stmt))
           ((stmt-drop-view-p stmt) (exec-drop-view db stmt))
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
                (make-rsource :groups (list (cons alias (table-col-name-vec obj)))
                              :rows (copy-list (asql-table-rows obj))))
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
                                              (concatenate 'string schema "." name))))))))))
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
       (when natural (setq using (natural-join-columns l r)))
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
          (setq rows (if keys
                         (hash-join-rows lrows rrows keys residual groups outers db params
                                         jtype lwidth rwidth)
                         (nested-loop-join lrows rrows on groups outers db params
                                           jtype lwidth rwidth)))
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
                 (list (cons alias (table-col-name-vec obj))))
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
       (when natural (setq using (prepare-natural-using l r)))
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
