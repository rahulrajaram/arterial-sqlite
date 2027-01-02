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
  (pk-desc nil)                              ; T when PRIMARY KEY sort direction is DESC
  (autoincrement nil)
  (collation "BINARY")                       ; COLLATE of the column: BINARY or NOCASE
  (generated-expr nil)                       ; generated column expression (AST) or NIL
  (generated-text nil)                       ; generated expression source text
  (generated-stored-p nil))                  ; T = STORED, NIL = VIRTUAL
(defstruct asql-table name columns rows      ; columns: vector of colinfo, rows: list of vectors
  (rows-shared-p nil)                        ; T when ROWS spine is shared CoW with a snapshot/view
  (col-hash nil)                             ; per-column value index cache, see TABLE-COL-INDEX
  (col-names-cache nil)                      ; (COLUMNS . NAME-VECTOR), see TABLE-COL-NAME-VEC
  (rows-tail nil)                            ; (ROWS-HEAD . (last rows)) for O(1) append in EXEC-INSERT
  (unique-cache nil)                         ; (ROWS-HEAD . ((COLS COLLS HT) ...)) for O(1) PK/UNIQUE check
  (uniques nil)
  (checks nil)                               ; table-level CHECK constraint expressions
  (strict nil)                               ; STRICT table option
  (without-rowid nil)                        ; WITHOUT ROWID table option
  (foreign-keys nil)                         ; composite table-level FKs: ((child-col-names fk-def) ...)
  (max-rowid 0)                              ; high-water implicit rowid for non-PK tables
  (serial-seqs nil)                          ; PG SERIAL/BIGSERIAL/SMALLSERIAL counters: ((col-name . last-val) ...)
  (serial-seqs-retired nil)                  ; tx-scoped retired counters: (((col-name gen epoch) . last-val) ...)
  (serial-col-gens nil)                      ; tx-scoped column generations: ((col-name . gen) ...)
  (serial-col-aliases nil)                   ; tx-scoped rename lineage: ((cur-col (anc-col anc-gen anc-epoch) ...) ...)
  (serial-col-epochs nil)                    ; monotonic per-column-instance epochs: ((col-name . epoch) ...)
  (serial-gen-next 1))                       ; monotonic generation counter for DROP+ADD disambiguation
(defstruct asql-index name table columns unique entries ; entries: (key-values . rowid) mirror
  (predicate nil) (predicate-text nil)
  (seq 0)                                    ; creation order (PRAGMA index_list ordering)
  (key-exprs nil)                            ; expression keys (NIL = a plain column index)
  (key-texts nil)                            ; source text of each expression key (catalog)
  (key-colls nil)                            ; per-key collation name (NIL = col/expr default)
  (key-opclasses nil))                       ; per-key operator class name (NIL = default)
(defstruct asql-view name query-text (temp nil) (columns nil))
(defstruct exec-result columns rows tag command-p)
(defstruct snapshot tables indexes (user-version 0) (attached-versions nil)
  (views nil) (autoinc nil) (triggers nil) (temp-triggers nil)
  (temp-tables nil) (temp-indexes nil) (temp-views nil) (temp-autoinc nil)
  (fts-tables nil) (lightweight-p nil))
;; One ATTACHed database: owns its own tables, indexes and per-database
;; PRAGMA state, plus optional file-backed DB handle and path (Wave 4).
(defstruct attached-schema name
  (tables (make-hash-table :test 'equal))
  (indexes (make-hash-table :test 'equal))
  (user-version 0)
  (journal-mode "memory")
  (db nil)
  (path nil))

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
  (dirty-rows nil)                              ; fast-path dirty rows: NIL, list of (tname . cell), or :overflow
  (dirty-rows-count 0)                          ; number of entries in DIRTY-ROWS
  (dirty-structural-p nil)                      ; sticky T on delete/reorder/replace/cascade/schema/rollback-to
  (schema-dirty nil)                            ; T => next persist rebuilds the whole image
  (layout nil)                                  ; hash: table name -> (heap-first . heap-last) on disk
  (btree-roots nil)                             ; hash: index name -> B+tree root page on disk
  (persist-valid nil)                           ; T => LAYOUT/BTREE-ROOTS mirror the durable image
  (settings nil)                                ; hash: session GUC name -> value (SET/SHOW/RESET)
  (foreign-keys (postgres-dialect-p))           ; PRAGMA foreign_keys: enforce FOREIGN KEYs? (ON by default in PG)
  (deferred-fk-pending nil)                     ; an FK check was deferred to COMMIT
  (defer-fk-all nil)                            ; PRAGMA defer_foreign_keys: defer every FK
  (query-only nil)                              ; PRAGMA query_only: reject mutating statements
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
  ;; --- opt-in Serializable MVCC / SQL isolation (S23) ----------------------
  (ssi-tracker nil)                             ; shared ssi-tracker on root DB
  (ssi-tx nil)                                  ; active ssi-tx when isolation is serializable
  (tx-isolation nil)                            ; active transaction isolation level or NIL
  (tx-prev-query-only nil)                      ; saved query-only flag for BEGIN READ ONLY
  ;; --- views / AUTOINCREMENT / temporary schema (P1-DDL-CORE) --------------
  (views nil)                                   ; main catalog views: name -> asql-view
  (autoinc nil)                                 ; AUTOINCREMENT high-water: table name -> integer
  (temp-tables nil)                             ; per-connection TEMP tables: name -> asql-table
  (temp-indexes nil)                            ; per-connection TEMP indexes
  (temp-views nil)                              ; per-connection TEMP views
  (temp-autoinc nil)                            ; per-connection AUTOINCREMENT marks
  ;; --- triggers (P1-TRIGGERS) ------------------------------------------------
  (triggers nil)                                ; main catalog triggers: name -> asql-trigger
  (temp-triggers nil)                           ; per-connection TEMP triggers
  (trigger-seq 0)                               ; creation counter (SQLite firing order)
  (recursive-triggers nil)                      ; PRAGMA recursive_triggers
  ;; --- virtual tables (P1-FTS5-A) -------------------------------------------
  (fts-tables nil)                              ; virtual table key -> fts-table
  ;; --- multi-process locking (P1-LOCKING) -----------------------------------
  (busy-timeout 0)                              ; PRAGMA busy_timeout (ms)
  (lock-file nil)                               ; os-file handle for <db>.lock
  (lock-stamp-ptr nil)                          ; MAP_SHARED page of <db>.lock (Arterial)
  (lock-stamp-rw nil)                           ; T when LOCK-STAMP-PTR is PROT_READ|PROT_WRITE
  (lock-gen 0)                                  ; last observed cross-process commit gen
  (locking-mode :normal)                        ; PRAGMA locking_mode (:normal | :exclusive)
  (exclusive-held nil)                          ; T when exclusive .lock flock is retained
  ;; --- extra PRAGMAs (P1-PRAGMAS-CORE) --------------------------------------
  (cache-size -2000)                            ; PRAGMA cache_size (per-connection)
  (application-id 0)                            ; PRAGMA application_id
  ;; --- DML session counters (P1-SESSION-MISC) -------------------------------
  (last-changes 0)
  (total-changes 0)
  (last-insert-rowid 0))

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


(defun db-clear-parse-cache (db)
  "Forget every cached parsed statement of DB (and its shared catalog)."
  (let ((cache (asql-db-stmt-cache db)))
    (when cache (clrhash cache)))
  (let* ((shared (asql-db-shared db))
         (scache (and shared (asql-db-stmt-cache shared))))
    (when (and scache (not (eq scache (asql-db-stmt-cache db))))
      (clrhash scache)))
  (values))


(defun db-mark-index-dirty (db name)
  "Note that index NAME must be rebuilt at the next persist."
  (let ((ht (asql-db-dirty-indexes db)))
    (when ht (setf (gethash name ht) t)))
  (let* ((shared (asql-db-shared db))
         (sht (and shared (not (db-isolated-p db)) (asql-db-dirty-indexes shared))))
    (when sht (setf (gethash name sht) t)))
  name)

(defparameter *dirty-rows-max* 64
  "Maximum fast-path dirty-row entries tracked before falling back to full scan.")

(defvar *exec-update-pk-fast-hit* nil
  "Dynamic flag bound in EXEC-STATEMENT; T when %EXEC-UPDATE-PK-FAST handled the statement.")

(defun db-mark-dirty-structural (db &optional invalidate-rows)
  "Mark DB (and SHARED when attached) as having a structural row mutation
(delete, reorder, OR REPLACE, FK cascade, schema change, trigger, or
rollback-to).  Sticky until DB-CLEAR-DIRTY so %PERSIST-TRY-INCR-APPEND-FAST
always fails closed even when DIRTY-ROWS overflows."
  (setf (asql-db-dirty-structural-p db) t)
  (let ((shared (asql-db-shared db)))
    (when (and shared (not (db-isolated-p db)))
      (setf (asql-db-dirty-structural-p shared) t)))
  (when invalidate-rows
    (db-invalidate-dirty-rows db))
  db)

(defun db-invalidate-dirty-rows (db)
  "Force the next in-place persistence attempt to fall back to full row scan."
  (setf (asql-db-dirty-rows db) :overflow
        (asql-db-dirty-rows-count db) 0)
  (let ((shared (asql-db-shared db)))
    (when (and shared (not (db-isolated-p db)))
      (setf (asql-db-dirty-rows shared) :overflow
            (asql-db-dirty-rows-count shared) 0)))
  db)

(defun db-clear-dirty-rows (db)
  "Clear tracked fast-path dirty rows after commit, rollback, reload, or close."
  (setf (asql-db-dirty-rows db) nil
        (asql-db-dirty-rows-count db) 0)
  db)

(defun db-record-dirty-row (db tname cell)
  "Record a fast-path row mutation (TNAME . CELL) for file-backed databases.
Overflows cleanly to :OVERFLOW when > *DIRTY-ROWS-MAX* entries are tracked."
  (let* ((shared (asql-db-shared db))
         (shared-ok (and shared (not (db-isolated-p db)))))
    (when (or (asql-db-pager db) (and shared-ok (asql-db-pager shared)))
      (when (not (eq (asql-db-dirty-rows db) :overflow))
        (let ((cnt (asql-db-dirty-rows-count db)))
          (if (>= cnt *dirty-rows-max*)
              (db-invalidate-dirty-rows db)
              (progn
                (push (cons tname cell) (asql-db-dirty-rows db))
                (setf (asql-db-dirty-rows-count db) (1+ cnt))
                (when (and shared-ok (not (eq (asql-db-dirty-rows shared) :overflow)))
                  (let ((scnt (asql-db-dirty-rows-count shared)))
                    (if (>= scnt *dirty-rows-max*)
                        (setf (asql-db-dirty-rows shared) :overflow
                              (asql-db-dirty-rows-count shared) 0)
                        (progn
                          (push (cons tname cell) (asql-db-dirty-rows shared))
                          (setf (asql-db-dirty-rows-count shared) (1+ scnt))))))))))))
  cell)

(defun db-record-dirty-delete (db tname cell)
  "Record a fast-path single-row DELETE (TNAME :DELETE . CELL) for file-backed DBs.
Overflows cleanly to :OVERFLOW when > *DIRTY-ROWS-MAX* entries are tracked.
Always sets DIRTY-STRUCTURAL-P without clearing tracked deletes so
%PERSIST-TRY-DIRTY-ROWS-FAST can still handle small deletes while
%PERSIST-TRY-INCR-APPEND-FAST always fails closed."
  (db-mark-dirty-structural db)
  (let* ((shared (asql-db-shared db))
         (shared-ok (and shared (not (db-isolated-p db)))))
    (when (or (asql-db-pager db) (and shared-ok (asql-db-pager shared)))
      (when (not (eq (asql-db-dirty-rows db) :overflow))
        (let ((cnt (asql-db-dirty-rows-count db)))
          (if (>= cnt *dirty-rows-max*)
              (db-invalidate-dirty-rows db)
              (progn
                (push (cons tname (cons :delete cell)) (asql-db-dirty-rows db))
                (setf (asql-db-dirty-rows-count db) (1+ cnt))
                (when (and shared-ok (not (eq (asql-db-dirty-rows shared) :overflow)))
                  (let ((scnt (asql-db-dirty-rows-count shared)))
                    (if (>= scnt *dirty-rows-max*)
                        (setf (asql-db-dirty-rows shared) :overflow
                              (asql-db-dirty-rows-count shared) 0)
                        (progn
                          (push (cons tname (cons :delete cell)) (asql-db-dirty-rows shared))
                          (setf (asql-db-dirty-rows-count shared) (1+ scnt))))))))))))
  cell)

(defun db-mark-schema-dirty (db)
  "Note a schema change: the next persist rebuilds the whole image."
  (setf (asql-db-schema-dirty db) t)
  (db-mark-dirty-structural db t)
  (let ((shared (asql-db-shared db)))
    (when (and shared (not (db-isolated-p db)))
      (setf (asql-db-schema-dirty shared) t)))
  db)

(defun db-clear-dirty (db)
  "Forget every pending change: the durable image now matches memory."
  (let ((dt (asql-db-dirty-tables db))
        (di (asql-db-dirty-indexes db)))
    (when (and dt (> (hash-table-count dt) 0)) (clrhash dt))
    (when (and di (> (hash-table-count di) 0)) (clrhash di)))
  (db-clear-dirty-rows db)
  (setf (asql-db-dirty-structural-p db) nil
        (asql-db-schema-dirty db) nil)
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

(defun %copy-serial-seqs (seqs)
  "Shallow-copy a table's PG SERIAL sequence alist ((col-name . last-val) ...)."
  (mapcar (lambda (p) (cons (car p) (cdr p))) seqs))

(defun %serial-col-gen (tbl cname)
  "Current sequence generation integer for column CNAME on TBL (default 0)."
  (let ((cell (and tbl (assoc cname (asql-table-serial-col-gens tbl) :test #'string=))))
    (if cell (cdr cell) 0)))

(defvar *serial-col-epoch-counter* 0
  "Monotonic counter assigning a unique epoch to each column instance so
concurrent DROP+ADD / TRUNCATE RESTART IDENTITY cannot conflate unrelated
columns across sessions.  Safe without a lock in Arterial because pgwire and
uring-server run all connections and SO_REUSEPORT listeners on a single-threaded
event loop (no threads); a multi-threaded host must guard increments atomically
or with a mutex.")

(defun %serial-col-epoch (tbl cname)
  "Current column-instance epoch integer for CNAME on TBL (default 0)."
  (let ((cell (and tbl (assoc cname (asql-table-serial-col-epochs tbl) :test #'string=))))
    (if cell (cdr cell) 0)))

(defun %set-serial-col-epoch (tbl cname epoch)
  "Assign EPOCH as the column-instance epoch for CNAME on TBL."
  (let ((cell (assoc cname (asql-table-serial-col-epochs tbl) :test #'string=)))
    (if cell
        (setf (cdr cell) epoch)
        (push (cons cname epoch) (asql-table-serial-col-epochs tbl))))
  epoch)

(defun %bump-serial-col-epoch (tbl cname)
  "Assign a fresh globally-unique column-instance epoch to CNAME on TBL."
  (%set-serial-col-epoch tbl cname (incf *serial-col-epoch-counter*)))

(defun %copy-serial-col-aliases (aliases)
  "Copy a table's TX-scoped rename lineage alist
((cur-col (anc-col anc-gen anc-epoch) ...) ...)."
  (mapcar (lambda (entry)
            (cons (car entry)
                  (mapcar #'copy-list (cdr entry))))
          aliases))

(defun %retire-key-val (tbl key val)
  "Record (KEY . VAL) in TBL's SERIAL-SEQS-RETIRED, keeping the highest VAL.
KEY is (CNAME GEN EPOCH)."
  (let ((rcell (assoc key (asql-table-serial-seqs-retired tbl) :test #'equal)))
    (if rcell
        (when (> val (cdr rcell)) (setf (cdr rcell) val))
        (push (cons (copy-list key) val)
              (asql-table-serial-seqs-retired tbl)))))

(defun %serial-live-val-for-key (key live-seqs live-aliases)
  "Highest live counter value in LIVE-SEQS whose column's rename lineage in
LIVE-ALIASES contains KEY = (ANC-COL ANC-GEN ANC-EPOCH)."
  (when (and live-seqs live-aliases)
    (let ((best nil))
      (dolist (entry live-aliases best)
        (when (member key (cdr entry) :test #'equal)
          (let ((cell (assoc (car entry) live-seqs :test #'string=)))
            (when (and cell (or (null best) (> (cdr cell) best)))
              (setq best (cdr cell)))))))))

(defun %merge-serial-seqs (cols snap-seqs live-seqs
                           &optional live-retired snap-retired snap-tbl live-tbl
                                     (use-aliases-p t) live-aliases)
  "Merge SNAP-SEQS with LIVE-SEQS keeping the highest value per column name for
columns present in COLS (PostgreSQL sequences do not roll back).  Uses per-column
generation keys (CNAME GEN EPOCH) plus rename lineage LIVE-ALIASES (only when
USE-ALIASES-P is true) so repeated DROP+ADD / RENAME / TRUNCATE RESTART
IDENTITY across nested savepoints and concurrent sessions never rolls back or
conflates unrelated column counters."
  (declare (ignore snap-retired))
  (let ((out (%copy-serial-seqs snap-seqs))
        (aliases (when use-aliases-p
                   (or live-aliases
                       (and live-tbl (asql-table-serial-col-aliases live-tbl))))))
    (dolist (c (coerce cols 'list) out)
      (let* ((cname (colinfo-name c))
             (sgen (if snap-tbl (%serial-col-gen snap-tbl cname) 0))
             (lgen (if live-tbl (%serial-col-gen live-tbl cname) sgen))
             (sepoch (if snap-tbl (%serial-col-epoch snap-tbl cname) 0))
             (lepoch (if live-tbl (%serial-col-epoch live-tbl cname) sepoch))
             (skey (list cname sgen sepoch))
             (lval
               (if (and (= sgen lgen) (= sepoch lepoch))
                   (let ((pair (and live-seqs (assoc cname live-seqs :test #'string=))))
                     (and pair (cdr pair)))
                   (let* ((rpair (and live-retired (assoc skey live-retired :test #'equal)))
                          (aval (and aliases (%serial-live-val-for-key skey live-seqs aliases))))
                     (cond
                       ((and rpair aval) (max (cdr rpair) aval))
                       (rpair (cdr rpair))
                       (aval aval)
                       (t nil))))))
        (when lval
          (let ((cell (assoc cname out :test #'string=)))
            (if cell
                (when (> lval (cdr cell)) (setf (cdr cell) lval))
                (push (cons cname lval) out))))))))

(defun %retire-serial-seq (tbl cname)
  "Move CNAME's counter from TBL's active SERIAL-SEQS into SERIAL-SEQS-RETIRED
keyed by (CNAME GEN EPOCH) and every ancestor key in SERIAL-COL-ALIASES,
preserving the highest consumed value across nested RENAME / DROP+ADD /
TRUNCATE RESTART IDENTITY / SAVEPOINT / ROLLBACK TO operations."
  (let ((seqs (asql-table-serial-seqs tbl)))
    (when seqs
      (let ((cell (assoc cname seqs :test #'string=)))
        (when cell
          (let* ((val (cdr cell))
                 (key (list cname
                            (%serial-col-gen tbl cname)
                            (%serial-col-epoch tbl cname)))
                 (ancs (cdr (assoc cname (asql-table-serial-col-aliases tbl)
                                   :test #'string=))))
            (%retire-key-val tbl key val)
            (dolist (akey ancs)
              (%retire-key-val tbl akey val)))
          (setf (asql-table-serial-seqs tbl)
                (remove cname seqs :key #'car :test #'string=))))))
  (when (asql-table-serial-col-aliases tbl)
    (setf (asql-table-serial-col-aliases tbl)
          (remove cname (asql-table-serial-col-aliases tbl) :key #'car :test #'string=))))

(defun %bump-serial-col-gen (tbl cname)
  "Assign a fresh sequence generation integer to column CNAME on TBL."
  (let ((gen (asql-table-serial-gen-next tbl)))
    (setf (asql-table-serial-gen-next tbl) (1+ gen))
    (let ((cell (assoc cname (asql-table-serial-col-gens tbl) :test #'string=)))
      (if cell
          (setf (cdr cell) gen)
          (push (cons cname gen) (asql-table-serial-col-gens tbl))))
    gen))

(defun %copy-retired-serial-seqs (retired)
  "Shallow-copy retired serial alist (((cname gen epoch) . val) ...)."
  (mapcar (lambda (p) (cons (copy-list (car p)) (cdr p))) retired))

(defun %clear-retired-serial-seqs-in-map (ht)
  (when ht
    (maphash (lambda (k tbl)
               (declare (ignore k))
               (when (asql-table-serial-seqs-retired tbl)
                 (setf (asql-table-serial-seqs-retired tbl) nil))
               (when (asql-table-serial-col-gens tbl)
                 (setf (asql-table-serial-col-gens tbl) nil))
               (when (asql-table-serial-col-aliases tbl)
                 (setf (asql-table-serial-col-aliases tbl) nil))
               (unless (= (asql-table-serial-gen-next tbl) 1)
                 (setf (asql-table-serial-gen-next tbl) 1)))
             ht)))

(defun %clear-retired-serial-seqs (db)
  "Clear transaction-scoped retired SERIAL entries and generations after COMMIT/ROLLBACK."
  (when db
    (%clear-retired-serial-seqs-in-map (asql-db-tables db))
    (%clear-retired-serial-seqs-in-map (asql-db-temp-tables db)))
  (values))

(defun %copy-list-and-tail (list)
  "Copy LIST returning (values copy last-cell)."
  (when list
    (let* ((head (cons (car list) nil))
           (tail head))
      (do ((cur (cdr list) (cdr cur)))
          ((null cur) (values head tail))
        (let ((cell (cons (car cur) nil)))
          (setf (cdr tail) cell
                tail cell))))))

(defun %clone-col-hash (old-rows new-rows col-hash)
  "Clone COL-HASH re-keyed to NEW-ROWS.  Bucket hash tables are immutable
once built, so only the outer map and 3-element descriptor vectors are copied."
  (when (and col-hash (> (hash-table-count col-hash) 0))
    (let ((out (make-hash-table :test 'eql)))
      (maphash (lambda (colidx entry)
                 (when (and entry (eq (aref entry 0) old-rows))
                   (setf (gethash colidx out)
                         (vector new-rows (aref entry 1) (aref entry 2)))))
               col-hash)
      (when (> (hash-table-count out) 0) out))))

(defstruct uc-node
  "Copy-on-write hash-table chain node for ASQL-TABLE-UNIQUE-CACHE.
Once SHARED-P is true, HT and PARENT are strictly immutable: writers allocate
a fresh child node (or compact a small suffix into a new node), preserving
snapshot isolation across detached views and concurrent commits."
  (ht nil)
  (parent nil)
  (size 0 :type fixnum)
  (depth 0 :type fixnum)
  (shared-p nil))

(defun uc-node-has-key-p (node key)
  "True when KEY is present anywhere in UC-NODE's chain."
  (do ((n node (uc-node-parent n)))
      ((null n) nil)
    (let ((ht (uc-node-ht n)))
      (when (and ht (nth-value 1 (gethash key ht)))
        (return t)))))

(defun %uc-node-compact (node extra-size)
  "Return a fresh unshared UC-NODE merging a suffix of NODE's chain without
mutating any existing node.  Stops before absorbing a much larger ancestor so
serial small commits never copy the base table's hash table (even when the
large ancestor sits directly below NODE)."
  (let ((to-merge nil)
        (acc-size (max 0 extra-size))
        (cur node)
        (merged 0))
    (loop while (and cur
                     (or (< merged 1)
                         (<= (uc-node-size cur) (max 64 (* 4 acc-size)))))
          do (push cur to-merge)
             (incf acc-size (uc-node-size cur))
             (incf merged)
             (setq cur (uc-node-parent cur)))
    (when (< merged 2)
      ;; Immediate parent exceeds the merge size guard: allocate a fresh child
      ;; instead of copying the huge ancestor or repeatedly recopying NODE.
      ;; Resetting logical compaction depth to 1 tracks uncompacted delta steps
      ;; above the oversized ancestor (geometric run compaction, O(log N) depth).
      (return-from %uc-node-compact
        (make-uc-node :ht (make-hash-table :test 'equal
                                           :size (max 8 (* 2 extra-size)))
                      :parent node
                      :size 0
                      :depth 1
                      :shared-p nil)))
    (let ((new-ht (make-hash-table :test 'equal :size (max 8 (* 2 acc-size)))))
      (dolist (n to-merge)
        (let ((src (uc-node-ht n)))
          (when src
            (maphash (lambda (k v) (setf (gethash k new-ht) v)) src))))
      (make-uc-node :ht new-ht
                    :parent cur
                    :size (hash-table-count new-ht)
                    :depth (cond
                             ((null cur) 0)
                             ((> (uc-node-size cur) (max 64 (* 4 acc-size))) 1)
                             (t (1+ (uc-node-depth cur))))
                    :shared-p nil))))

(defun uc-node-ensure-mutable (node &optional (extra-size 1))
  "Return an unshared UC-NODE ready to accept EXTRA-SIZE new keys, allocating
a CoW child (and compacting when chain depth reaches 8) if NODE is shared."
  (if (uc-node-shared-p node)
      (if (>= (1+ (uc-node-depth node)) 8)
          (%uc-node-compact node extra-size)
          (make-uc-node :ht (make-hash-table :test 'equal
                                             :size (max 8 (* 2 extra-size)))
                        :parent node
                        :size 0
                        :depth (1+ (uc-node-depth node))
                        :shared-p nil))
      node))

(defun uc-node-add-key (node key)
  "Insert KEY into mutable (unshared) UC-NODE, maintaining exact SIZE."
  (let ((ht (uc-node-ht node)))
    (unless (nth-value 1 (gethash key ht))
      (setf (gethash key ht) t)
      (incf (uc-node-size node))))
  node)

(defun %mark-uc-nodes-shared (src-uc)
  "Mark every UC-NODE in SRC-UC as shared so writers allocate a CoW child."
  (when (and src-uc (consp (cdr src-uc)))
    (dolist (ent (cdr src-uc))
      (let ((node (third ent)))
        (when (uc-node-p node)
          (setf (uc-node-shared-p node) t))))))

(defun %clone-table-cow (src &key (preserve-caches-p nil) serial-seqs serial-gen-next)
  "Return a fresh ASQL-TABLE sharing SRC's row-list spine copy-on-write.
Marks both SRC and the returned copy ROWS-SHARED-P = T (and clears ROWS-TAIL on
both) whenever SRC has rows, so neither can mutate any spine cons cell until
%ENSURE-TABLE-ROWS-OWNED clones it."
  (let* ((old-rows (asql-table-rows src))
         (src-uc (asql-table-unique-cache src))
         (shared-p (not (null old-rows)))
         (cloned-uc (when (and preserve-caches-p old-rows src-uc
                               (eq (car src-uc) old-rows))
                      (%mark-uc-nodes-shared src-uc)
                      (cons old-rows
                            (mapcar (lambda (ent)
                                      (list (first ent) (second ent) (third ent)))
                                    (cdr src-uc))))))
    (when shared-p
      (setf (asql-table-rows-shared-p src) t
            (asql-table-rows-tail src) nil))
    (when (and src-uc (not preserve-caches-p))
      (%mark-uc-nodes-shared src-uc))
    (make-asql-table :name (asql-table-name src)
                     :columns (asql-table-columns src)
                     :rows old-rows
                     :rows-shared-p shared-p
                     :rows-tail nil
                     :unique-cache cloned-uc
                     :col-hash (when (and preserve-caches-p shared-p)
                                 (%clone-col-hash old-rows old-rows
                                                  (asql-table-col-hash src)))
                     :col-names-cache (asql-table-col-names-cache src)
                     :uniques (asql-table-uniques src)
                     :checks (asql-table-checks src)
                     :strict (asql-table-strict src)
                     :without-rowid (asql-table-without-rowid src)
                     :foreign-keys (asql-table-foreign-keys src)
                     :serial-seqs (or serial-seqs
                                      (%copy-serial-seqs (asql-table-serial-seqs src)))
                     :serial-seqs-retired (%copy-retired-serial-seqs
                                           (asql-table-serial-seqs-retired src))
                     :serial-col-gens (%copy-serial-seqs (asql-table-serial-col-gens src))
                     :serial-col-aliases (%copy-serial-col-aliases
                                          (asql-table-serial-col-aliases src))
                     :serial-col-epochs (%copy-serial-seqs
                                         (asql-table-serial-col-epochs src))
                     :serial-gen-next (or serial-gen-next
                                          (asql-table-serial-gen-next src)))))

(defun %ensure-table-rows-owned (tbl &optional db)
  "Materialize a private row-list spine for TBL if it is currently shared
copy-on-write with another session view or undo snapshot.  Re-keys COL-HASH,
ROWS-TAIL, and UNIQUE-CACHE in one pass and invalidates DB's dirty-row cons
cell pointers if DB already had tracked dirty rows."
  (when (and tbl (asql-table-rows-shared-p tbl))
    (let* ((old-rows (asql-table-rows tbl))
           (src-uc (asql-table-unique-cache tbl)))
      (multiple-value-bind (new-rows new-tail) (%copy-list-and-tail old-rows)
        (let ((cloned-uc (when (and old-rows src-uc (eq (car src-uc) old-rows))
                           (%mark-uc-nodes-shared src-uc)
                           (cons new-rows
                                 (mapcar (lambda (ent)
                                           (list (first ent) (second ent) (third ent)))
                                         (cdr src-uc))))))
          (setf (asql-table-rows tbl) new-rows
                (asql-table-rows-tail tbl) (when new-tail (cons new-rows new-tail))
                (asql-table-unique-cache tbl) cloned-uc
                (asql-table-col-hash tbl) (%clone-col-hash old-rows new-rows
                                                           (asql-table-col-hash tbl))
                (asql-table-rows-shared-p tbl) nil)))
      (when (and db (asql-db-dirty-rows db))
        (db-invalidate-dirty-rows db))))
  tbl)

(defun %ensure-all-tables-owned (db)
  "Ensure every main and TEMP table in DB owns a private row-list spine."
  (when db
    (let ((tables (asql-db-tables db)))
      (when tables
        (maphash (lambda (k tbl)
                   (declare (ignore k))
                   (%ensure-table-rows-owned tbl db))
                 tables)))
    (let ((tt (asql-db-temp-tables db)))
      (when (and tt (> (hash-table-count tt) 0))
        (maphash (lambda (k tbl)
                   (declare (ignore k))
                   (%ensure-table-rows-owned tbl db))
                 tt))))
  (values))

(defun %db-has-any-triggers-p (db)
  (let ((tr (asql-db-triggers db))
        (ttr (asql-db-temp-triggers db)))
    (or (and tr (> (hash-table-count tr) 0))
        (and ttr (> (hash-table-count ttr) 0)))))

(defun %db-has-any-attached-p (db)
  (let ((att (asql-db-attached db)))
    (and att (> (hash-table-count att) 0))))

(defun %ensure-dml-target-owned (db tname)
  "Ensure DML target table TNAME owns its row-list spine before mutation.
Falls back to %ENSURE-ALL-TABLES-OWNED when TNAME is not directly in DB's
main/TEMP table maps (e.g. an updatable view or schema-qualified reference)."
  (let ((tt (asql-db-temp-tables db))
        (found nil))
    (when (and tt (> (hash-table-count tt) 0))
      (let ((vt (gethash tname tt)))
        (when vt
          (%ensure-table-rows-owned vt db)
          (setq found t))))
    (unless found
      (let ((tbl (gethash tname (asql-db-tables db))))
        (if tbl
            (%ensure-table-rows-owned tbl db)
            (let ((ck (db-catalog-key db tname)))
              (let ((tbl2 (and (not (string= ck tname))
                               (gethash ck (asql-db-tables db)))))
                (if tbl2
                    (%ensure-table-rows-owned tbl2 db)
                    (%ensure-all-tables-owned db)))))))))

(defvar *current-insert-overriding* nil
  "Cons cell (TARGET-STMT . MODE) for the active PostgreSQL INSERT OVERRIDING
statement, or NIL.  Keyed by EQ identity of the unwrapped STMT-INSERT so nested
INSERTs from triggers, writable CTEs, or sub-statements never inherit an outer
OVERRIDING mode.")

(defun %insert-overriding-stmt-p (stmt)
  "True when STMT is a (:insert-overriding :system|:user <stmt-insert>) wrapper."
  (and (consp stmt)
       (eq (car stmt) :insert-overriding)
       (consp (cdr stmt))
       (consp (cddr stmt))
       (null (cdddr stmt))
       (member (second stmt) '(:system :user) :test #'eq)
       (stmt-insert-p (third stmt))))

(defun %unwrap-insert-overriding (stmt)
  "Return (values inner-stmt overriding-mode) for STMT.
Unwrapped statements always return overriding-mode NIL."
  (if (%insert-overriding-stmt-p stmt)
      (values (third stmt) (second stmt))
      (values stmt nil)))

(defun %pg-identity-table-key (db tbl)
  "Canonical key for TBL in *DB-PG-IDENTITIES*, using pg_temp. prefix for
TEMP tables to match S283."
  (let ((tname (asql-table-name tbl)))
    (if (table-temp-p db tbl)
        (if (and (fboundp 'db-schema-qualifier)
                 (nth-value 0 (db-schema-qualifier tname)))
            tname
            (concatenate 'string "pg_temp." tname))
        tname)))

(defun %pg-identity-table-has-p (db id-tkey)
  "True when DB has any registered PostgreSQL identity column for ID-TKEY."
  (when (and db id-tkey (postgres-dialect-p)
             (boundp '*db-pg-identities*))
    (let ((tkey (if (fboundp '%pg-identity-canon-table-key)
                    (funcall '%pg-identity-canon-table-key id-tkey)
                    id-tkey))
          (found nil))
      (flet ((probe ()
               (let ((ht (symbol-value '*db-pg-identities*)))
                 (when (and ht (> (hash-table-count ht) 0))
                   (let* ((cat-ht (gethash db ht))
                          (col-ht (and cat-ht (gethash tkey cat-ht))))
                     (setq found (and col-ht (> (hash-table-count col-ht) 0))))))))
        #+sbcl
        (if (boundp '*db-type-catalog-lock*)
            (sb-thread:with-mutex ((symbol-value '*db-type-catalog-lock*))
              (probe))
            (error 'sql-runtime-error :code "XX000"
                   :message "*db-type-catalog-lock* is unbound"))
        #-sbcl
        (probe))
      found)))

(defun %pg-identity-col-mask (db tbl id-tkey)
  "When DB has registered PostgreSQL identity columns on TBL (keyed by ID-TKEY),
return a vector of T/NIL indexed by column position.  Returns NIL when DB or
TBL has no registered identity columns."
  (when (and db tbl id-tkey (postgres-dialect-p)
             (fboundp 'pg-identity-lookup)
             (%pg-identity-table-has-p db id-tkey))
    (let* ((cols (asql-table-columns tbl))
           (ncols (length cols))
           (mask (make-array ncols :initial-element nil))
           (any nil))
      (dotimes (i ncols)
        (when (funcall 'pg-identity-lookup db id-tkey (colinfo-name (aref cols i)))
          (setf (aref mask i) t
                any t)))
      (when any mask))))

(defun %ensure-stmt-tables-owned (db stmt)
  "Ensure any table spine that STMT may mutate in place is privately owned
before dispatching to executors (including constraints.lisp / engine-ddl-core.lisp).
Triggers, ATTACHed DBs, DML CTEs, and non-simple DML conservatively own all tables."
  (when (and db stmt)
    (cond
      ((%insert-overriding-stmt-p stmt)
       (%ensure-stmt-tables-owned db (third stmt)))
      ((or (%db-has-any-triggers-p db) (%db-has-any-attached-p db))
       (%ensure-all-tables-owned db))
      ((stmt-insert-p stmt)
       (if (asql.sql::stmt-insert-ctes stmt)
           (%ensure-all-tables-owned db)
           (%ensure-dml-target-owned db (stmt-insert-table stmt))))
      ((stmt-update-p stmt)
       (if (stmt-update-ctes stmt)
           (%ensure-all-tables-owned db)
           (%ensure-dml-target-owned db (stmt-update-table stmt))))
      ((stmt-delete-p stmt)
       (if (stmt-delete-ctes stmt)
           (%ensure-all-tables-owned db)
           (%ensure-dml-target-owned db (stmt-delete-table stmt))))
      (t
       (%ensure-all-tables-owned db))))
  (values))

(defun clone-table-for-view (tbl)
  "A fresh table struct sharing TBL's column defs, row vectors, and row-list
spine copy-on-write until either side mutates it via %ENSURE-TABLE-ROWS-OWNED.
UNIQUE-CACHE is also shared copy-on-write via UC-NODE (marking nodes SHARED-P)."
  (%clone-table-cow tbl :preserve-caches-p t))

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
              (asql-db-triggers db) (copy-hash-shallow (db-main-triggers shared))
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
            (asql-db-triggers db) nil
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
      (let ((tbl (gethash (car p) tables))
            (src (cdr p)))
        (if tbl
            (let ((src-rows (asql-table-rows src)))
              (when src-rows
                (setf (asql-table-rows-shared-p src) t
                      (asql-table-rows-tail src) nil))
              (setf (asql-table-columns tbl) (asql-table-columns src)
                    (asql-table-rows tbl) src-rows
                    (asql-table-rows-shared-p tbl) (not (null src-rows))
                    (asql-table-col-hash tbl) nil
                    (asql-table-rows-tail tbl) nil
                    (asql-table-unique-cache tbl) nil
                    (asql-table-uniques tbl) (asql-table-uniques src)
                    (asql-table-checks tbl) (asql-table-checks src)
                    (asql-table-strict tbl) (asql-table-strict src)
                    (asql-table-without-rowid tbl) (asql-table-without-rowid src)
                    (asql-table-foreign-keys tbl) (asql-table-foreign-keys src)
                    (asql-table-serial-seqs tbl)
                    (%merge-serial-seqs (asql-table-columns src)
                                        (asql-table-serial-seqs src)
                                        (asql-table-serial-seqs tbl)
                                        (asql-table-serial-seqs-retired tbl)
                                        (asql-table-serial-seqs-retired src)
                                        src tbl)
                    (asql-table-serial-seqs-retired tbl)
                    (%copy-retired-serial-seqs (asql-table-serial-seqs-retired src))
                    (asql-table-serial-col-gens tbl)
                    (%copy-serial-seqs (asql-table-serial-col-gens src))
                    (asql-table-serial-col-aliases tbl)
                    (%copy-serial-col-aliases (asql-table-serial-col-aliases src))
                    (asql-table-serial-col-epochs tbl)
                    (%copy-serial-seqs (asql-table-serial-col-epochs src))
                    (asql-table-serial-gen-next tbl)
                    (asql-table-serial-gen-next src)))
            (setf (gethash (car p) tables)
                  (%clone-table-cow src)))))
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
      (dolist (k dead-i) (remhash k indexes))
      (when (fboundp '%invalidate-index-flags-cache)
        (funcall '%invalidate-index-flags-cache))))
  (when (snapshot-views snap)
    (let ((vh (db-main-views db)))
      (setf (asql-db-views db) (copy-hash-shallow (snapshot-views snap)))))
  (when (snapshot-autoinc snap)
    (setf (asql-db-autoinc db) (copy-hash-shallow (snapshot-autoinc snap))))
  (when (snapshot-fts-tables snap)
    (setf (asql-db-fts-tables db) (copy-hash-shallow (snapshot-fts-tables snap))))
  (when (snapshot-triggers snap)
    (setf (asql-db-triggers db) (copy-hash-shallow (snapshot-triggers snap))))
  (when (snapshot-temp-triggers snap)
    (setf (asql-db-temp-triggers db) (copy-hash-shallow (snapshot-temp-triggers snap))))
  (setf (asql-db-user-version db) (snapshot-user-version snap))
  (restore-attached-versions db (snapshot-attached-versions snap))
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
          (let ((lf (asql.storage::os-open (db-lock-path p)))
                (held nil))
            (setf (asql-db-lock-file db) lf)
            (unwind-protect
                 (progn
                   ;; open-db runs before a caller can set PRAGMA busy_timeout:
                   ;; use a short bounded wait (250 ms) so transient autocommit
                   ;; writers succeed while an active EXCLUSIVE tx still fails
                   ;; fast with 55P03 instead of hanging indefinitely.
                   (let ((prev-bt (asql-db-busy-timeout db)))
                     (unwind-protect
                          (progn
                            (when (zerop (or prev-bt 0))
                              (setf (asql-db-busy-timeout db) 250))
                            (db-acquire-lock db))
                       (setf (asql-db-busy-timeout db) prev-bt)))
                   (setq held t)
                   (let ((pager (open-pager p :buffer-pages (buffer-pages-config)))
                         (wal nil))
                     (setf (asql-db-pager db) pager)
                     ;; crash recovery runs before any catalog page is read
                     (setq wal (open-wal (wal-path-for p)))
                     (setf (asql-db-wal db) wal)
                     (let ((had-wal (> (asql.wal::wal-size wal) 0))
                           (nrec (wal-recover wal pager)))
                       (setf (asql-db-recovered db) nrec)
                       ;; from here on every page write is logged before it is published
                       (asql.storage::pager-enable-wal pager)
                       (setf (asql-db-txm db) (asql.wal::make-tx-manager :wal wal :pager pager))
                       (load-db db pager)
                       (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                         (declare (ignore pid))
                         ;; wal-recover calls wal-reset unconditionally, so bump lock-gen
                         ;; whenever the WAL was non-empty so other handles discard stale wal-pos.
                         (when (or (> nrec 0) had-wal)
                           (setq g (1+ g))
                           (db-write-lock-stamp lf g (asql.storage::os-getpid)))
                         (setf (asql-db-lock-gen db) g)))))
              (when held (db-release-lock db))))
        (asql-error (e)
          (when (asql-db-lock-file db)
            (ignore-errors (asql.storage::os-close (asql-db-lock-file db)))
            (setf (asql-db-lock-file db) nil))
          (error e))
        (error (e)
          (when (asql-db-lock-file db)
            (ignore-errors (asql.storage::os-close (asql-db-lock-file db)))
            (setf (asql-db-lock-file db) nil))
          (error 'io-error :message (format nil "cannot open database ~A: ~A" p e)))))
    db))

(defun db-lock-path (db-path)
  (concatenate 'string db-path ".lock"))

(defparameter *lock-stamp-buf* (make-octet-vec 16)
  "Reusable 16-byte scratch buffer for lock-stamp pread/pwrite.")

(defun db-read-lock-stamp (lf)
  "Read (values gen writer-pid) from the first 16 bytes of lock file LF."
  (if (null lf)
      (values 0 0)
      (let ((buf *lock-stamp-buf*))
        (let ((n (handler-case (asql.storage::os-pread lf buf 0 16)
                   (error () 0))))
          (if (< (or n 0) 16)
              (values 0 0)
              (values (u64le-ref buf 0) (u64le-ref buf 8)))))))

(defun db-read-lock-gen (lf)
  "Read only the generation counter from the first 16 bytes of lock file LF.
Returns 0 on missing/short/unreadable lock file, matching DB-READ-LOCK-STAMP."
  (if (null lf)
      0
      (progn
        #+arterial
        (when (eq (asql.storage::os-file-backend lf) :fd)
          (let ((fd (asql.storage::os-file-fd lf))
                (stage (asql.storage::os-file-stage lf))
                (psym asql.storage::*libc-sym-pread*))
            (when (and (>= fd 0)
                       stage
                       (>= (asql.storage::os-file-stage-len lf) 16)
                       psym)
              (let ((r (arterial:foreign-call psym :long
                                              :int fd :pointer stage
                                              :long 16 :long 0)))
                (return-from db-read-lock-gen
                  (if (< r 16)
                      0
                      (arterial:foreign-ref stage :uint64 0)))))))
        #-arterial
        (let ((buf *lock-stamp-buf*))
          (let ((n (handler-case (asql.storage::os-pread lf buf 0 16)
                     (error () 0))))
            (return-from db-read-lock-gen
              (if (< (or n 0) 16)
                  0
                  (u64le-ref buf 0)))))
        (multiple-value-bind (g pid) (db-read-lock-stamp lf)
          (declare (ignore pid))
          g))))

(defvar *cached-pid* nil
  "Lazily cached OS PID for lock-stamp writes.")

(defparameter *lock-stamp-write-buf* (make-octet-vec 16)
  "Dedicated 16-byte scratch buffer for lock-stamp pwrite.")

(defvar *lock-stamp-written-pid* nil
  "Last PID encoded into bytes 8..15 of *LOCK-STAMP-WRITE-BUF*.")

(defun %cached-os-pid ()
  (or *cached-pid*
      (setq *cached-pid* (asql.storage::os-getpid))))

(defun db-write-lock-stamp (lf gen pid)
  "Write (gen writer-pid) into the first 16 bytes of lock file LF.
Signals IO-ERROR if the write fails or is short, so other handles can never
miss a generation bump."
  (when lf
    (let ((buf *lock-stamp-write-buf*))
      (u64le-set buf 0 gen)
      (unless (eql pid *lock-stamp-written-pid*)
        (u64le-set buf 8 pid)
        (setq *lock-stamp-written-pid* pid))
      #+arterial
      (when (eq (asql.storage::os-file-backend lf) :fd)
        (let ((fd (asql.storage::os-file-fd lf))
              (stage (asql.storage::os-file-stage lf))
              (psym asql.storage::*libc-sym-pwrite*))
          (when (and (>= fd 0)
                     stage
                     (>= (asql.storage::os-file-stage-len lf) 16)
                     psym)
            (arterial:foreign-write-bytes stage buf 0 16)
            (let ((r (arterial:foreign-call psym :long
                                            :int fd :pointer stage
                                            :long 16 :long 0)))
              (unless (= r 16)
                (error 'io-error
                       :message (format nil "short lock-stamp write (~A of 16 bytes)" r)))
              (return-from db-write-lock-stamp gen)))))
      (let ((n (asql.storage::os-pwrite lf buf 0 16)))
        (unless (and (integerp n) (= n 16))
          (error 'io-error
                 :message (format nil "short lock-stamp write (~A of 16 bytes)" n))))))
  gen)

(defun db-acquire-lock (db)
  "Acquire exclusive flock on DB's lock file, waiting up to busy_timeout ms."
  (let ((lf (asql-db-lock-file db)))
    (when (null lf) (return-from db-acquire-lock nil))
    (let* ((timeout-ms (max 0 (or (asql-db-busy-timeout db) 0)))
           (deadline (+ (get-internal-real-time)
                        (floor (* timeout-ms internal-time-units-per-second) 1000)))
           (op (logior asql.storage::+lock-ex+ asql.storage::+lock-nb+))
           (delay 0.0005))
      (loop
        (when (asql.storage::os-flock lf op)
          (return t))
        (when (>= (get-internal-real-time) deadline)
          (error 'sql-runtime-error :code "55P03" :message "database is locked"))
        (sleep delay)
        (setq delay (min 0.005 (* delay 2.0)))))))

(defun db-release-lock (db)
  (let ((lf (asql-db-lock-file db)))
    (when lf
      (ignore-errors (asql.storage::os-flock lf asql.storage::+lock-un+))))
  (values))

(defun %drop-tx-lock-without-unlock (db)
  "Close DB's .wlock sidecar and remove its *TX-LOCK-STATES* entry WITHOUT
calling %tx-lock-unlock-main so a retained LOCK_EX on <db>.lock stays held."
  (when (and (boundp '*tx-lock-states*)
             (fboundp '%tx-lock-close-wlock))
    (let* ((tbl (symbol-value '*tx-lock-states*))
           (st (and tbl (gethash db tbl))))
      (when st
        (ignore-errors (funcall '%tx-lock-close-wlock st))
        (remhash db tbl))))
  (values))

(defun db-acquire-exclusive-hold (db)
  "Acquire and retain an exclusive flock on DB's lock file until released by
PRAGMA locking_mode=NORMAL (on subsequent statement/tx end) or CLOSE-DB.
Refreshes from disk once if another process bumped the lock stamp.
If DB previously held a NORMAL-mode entry in *TX-LOCK-STATES* (mid-tx switch
to EXCLUSIVE), releases its .wlock sidecar and removes the entry WITHOUT
unlocking <db>.lock so the retained LOCK_EX is never dropped."
  (let ((lf (asql-db-lock-file db)))
    (when (null lf) (return-from db-acquire-exclusive-hold nil))
    (when (asql-db-exclusive-held db)
      (return-from db-acquire-exclusive-hold t))
    (db-acquire-lock db)
    (let ((ok nil))
      (unwind-protect
           (progn
             (multiple-value-bind (g pid) (db-read-lock-stamp lf)
               (declare (ignore pid))
               (when (/= g (or (asql-db-lock-gen db) 0))
                 (db-reload-from-disk db)))
             ;; Drop any stale NORMAL-mode tx-lock record & .wlock without
             ;; calling %tx-lock-unlock-main so LOCK_EX stays held.
             (%drop-tx-lock-without-unlock db)
             (setf (asql-db-exclusive-held db) t
                   ok t))
        (unless ok
          (db-release-lock db))))
    t))

(defun db-release-exclusive-hold (db)
  "Release a retained exclusive flock held by DB, if any."
  (when (and db (asql-db-exclusive-held db))
    (setf (asql-db-exclusive-held db) nil)
    (db-release-lock db))
  (values))

(defun db-reload-from-disk (db)
  "Replay WAL and reload catalog/tables/indexes from disk under exclusive lock."
  (let ((p (asql-db-path db))
        (lf (asql-db-lock-file db)))
    (when (or (null p) (eq p :memory)) (return-from db-reload-from-disk nil))
    ;; Discard stale handles WITHOUT flushing meta page 0 or truncating!
    (when (asql-db-pager db)
      (when (fboundp '%clear-heap-snaps)
        (funcall '%clear-heap-snaps (asql-db-pager db)))
      (asql.storage::discard-and-close-pager (asql-db-pager db))
      (asql.wal::discard-and-close-wal (asql-db-wal db))
      (setf (asql-db-pager db) nil
            (asql-db-wal db) nil
            (asql-db-txm db) nil))
    (%evict-db-global-caches db)
    (clrhash (asql-db-tables db))
    (clrhash (asql-db-indexes db))
    (when (asql-db-views db) (clrhash (asql-db-views db)))
    (when (asql-db-autoinc db) (clrhash (asql-db-autoinc db)))
    (when (asql-db-triggers db) (clrhash (asql-db-triggers db)))
    (when (asql-db-fts-tables db) (clrhash (asql-db-fts-tables db)))
    (when (asql-db-layout db) (clrhash (asql-db-layout db)))
    (when (asql-db-btree-roots db) (clrhash (asql-db-btree-roots db)))
    (when (asql-db-stmt-cache db) (clrhash (asql-db-stmt-cache db)))
    (db-clear-dirty db)
    (setf (asql-db-persist-valid db) nil
          (asql-db-index-seq db) 0
          (asql-db-trigger-seq db) 0)
    (let* ((pager (open-pager p :buffer-pages (buffer-pages-config)))
           (wal (open-wal (wal-path-for p))))
      (setf (asql-db-pager db) pager
            (asql-db-wal db) wal)
      (let ((had-wal (> (asql.wal::wal-size wal) 0))
            (nrec (wal-recover wal pager)))
        (setf (asql-db-recovered db) nrec)
        (asql.storage::pager-enable-wal pager)
        (setf (asql-db-txm db) (asql.wal::make-tx-manager :wal wal :pager pager))
        (load-db db pager)
        (multiple-value-bind (g pid) (db-read-lock-stamp lf)
          (declare (ignore pid))
          (when (or (> nrec 0) had-wal)
            (setq g (1+ g))
            (db-write-lock-stamp lf g (asql.storage::os-getpid)))
          (setf (asql-db-lock-gen db) g))))
    t))

(defun wal-path-for (db-path)
  (concatenate 'string db-path ".wal"))

(defun close-attached-dbs (db)
  "Close any file-backed ASQL-DB handles owned by DB's ATTACHed schemas."
  (let ((h (and db (asql-db-attached db))))
    (when h
      (maphash (lambda (k sc)
                 (declare (ignore k))
                 (let ((adb (and sc (attached-schema-db sc))))
                   (when (and adb (not (eq adb db)))
                     (setf (attached-schema-db sc) nil)
                     (ignore-errors (close-db adb)))))
               h)))
  (values))

(defun %db-reset-tx-manager (db)
  "Clear DB's transaction manager state in memory without appending an ABORT
record to the WAL.  Safe when no page was ever written to the pager/WAL or when
another process may have advanced the WAL."
  (let ((tm (asql-db-txm db)))
    (when tm
      (setf (asql.wal::tx-manager-current tm) nil
            (asql.wal::tx-manager-active tm) nil
            (asql.wal::tx-manager-undo-entries tm) nil
            (asql.wal::tx-manager-undo-count tm) 0
            (asql.wal::tx-manager-savepoints tm) nil)))
  (values))

(defun %evict-db-global-caches (db)
  "Remove strong references to DB's tables, columns, and index hash table from
process-global caches so closed or reloaded databases can be garbage collected."
  (when db
    (let ((tbls (asql-db-tables db)))
      (when (and tbls (> (hash-table-count tbls) 0))
        (let ((uc (and (boundp '*update-pk-row-cache*)
                       (symbol-value '*update-pk-row-cache*)))
              (ic (and (boundp '*insert-cols-cache*)
                       (symbol-value '*insert-cols-cache*)))
              (mc (and (boundp '*table-col-meta-cache*)
                       (symbol-value '*table-col-meta-cache*)))
              (rc (and (boundp '*rowid-col-info-cache*)
                       (symbol-value '*rowid-col-info-cache*))))
          (maphash (lambda (name tbl)
                     (declare (ignore name))
                     (when tbl
                       (when uc (remhash tbl uc))
                       (let ((cols (asql-table-columns tbl)))
                         (when cols
                           (when ic (remhash cols ic))
                           (when mc (remhash cols mc))
                           (when rc (remhash cols rc))))))
                   tbls))
        (let ((pic (and (boundp '*prepared-insert-cache*)
                        (symbol-value '*prepared-insert-cache*))))
          (when (and pic (> (hash-table-count pic) 0))
            (let ((stale nil))
              (maphash (lambda (k plan)
                         (when (and (vectorp plan) (> (length plan) 0))
                           (let ((t0 (svref plan 0)))
                             (when (and (asql-table-p t0)
                                        (stringp (asql-table-name t0))
                                        (eq t0 (gethash (asql-table-name t0) tbls)))
                               (push k stale)))))
                       pic)
              (dolist (k stale) (remhash k pic)))))
        (let ((puc (and (boundp '*prepared-update-pk-cache*)
                        (symbol-value '*prepared-update-pk-cache*))))
          (when (and puc (> (hash-table-count puc) 0))
            (let ((stale nil))
              (maphash (lambda (k plan)
                         (when (and (vectorp plan) (> (length plan) 0))
                           (let ((t0 (svref plan 0)))
                             (when (and (asql-table-p t0)
                                        (stringp (asql-table-name t0))
                                        (eq t0 (gethash (asql-table-name t0) tbls)))
                               (push k stale)))))
                       puc)
              (dolist (k stale) (remhash k puc)))))
        (let ((plc (and (boundp '*prepared-point-lookup-cache*)
                        (symbol-value '*prepared-point-lookup-cache*))))
          (when (and plc (> (hash-table-count plc) 0))
            (let ((stale nil))
              (maphash (lambda (k plan)
                         (when (and (vectorp plan) (> (length plan) 0))
                           (let ((t0 (svref plan 0)))
                             (when (and (asql-table-p t0)
                                        (stringp (asql-table-name t0))
                                        (eq t0 (gethash (asql-table-name t0) tbls)))
                               (push k stale)))))
                       plc)
              (dolist (k stale) (remhash k plc)))))))
    (let ((ih (asql-db-indexes db))
          (ifc (and (boundp '*index-flags-cache*)
                    (symbol-value '*index-flags-cache*))))
      (when (and ih ifc)
        (remhash ih ifc))))
  (values))

(defun close-db (db)
  (when db
    (let ((lf nil)
          (held nil)
          (stale nil))
      (unwind-protect
           (progn
             ;; an unfinished transaction is rolled back, never published
             (when (and (asql-db-tx-active db) (asql-db-tx-snapshot db))
               (ignore-errors (restore-snapshot db (asql-db-tx-snapshot db)))
               (let ((tm (asql-db-txm db)))
                 (if (and tm (> (asql.wal::tx-manager-undo-count tm) 0))
                     (ignore-errors (rollback-tx tm))
                     (%db-reset-tx-manager db)))
               ;; back at the last published state: nothing left to write out
               (db-clear-dirty db)
               (setf (asql-db-tx-active db) nil
                     (asql-db-tx-snapshot db) nil
                     (asql-db-savepoints db) nil))
             ;; Release any cross-process tx locks BEFORE acquiring close-db's lock
             ;; and BEFORE closing lock-file.  If we already retain an exclusive hold,
             ;; drop any lingering *tx-lock-states*/.wlock WITHOUT unlocking <db>.lock
             ;; so the flush below stays protected by LOCK_EX.
             (if (asql-db-exclusive-held db)
                 (%drop-tx-lock-without-unlock db)
                 (when (fboundp 'tx-lock-end)
                   (ignore-errors (funcall 'tx-lock-end db))))
             (close-attached-dbs db)
             (when (asql-db-pager db)
               (setq lf (asql-db-lock-file db))
               (when lf
                 (if (asql-db-exclusive-held db)
                     (setq held t)
                     (setq held (handler-case (db-acquire-lock db)
                                  (error () nil))))
                 (if (not held)
                     ;; Never flush or append to the WAL without holding the lock.
                     (setq stale t)
                     (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                       (declare (ignore pid))
                       (when (/= g (asql-db-lock-gen db))
                         ;; Another handle already recovered/checkpointed our WAL:
                         ;; never flush stale staged pages or append at stale wal-pos!
                         (setq stale t)))))
               (unless stale
                 (let ((flushed (persist-db db)))
                   (when (and (asql-db-wal db)
                              (asql.storage::pager-has-pending-p (asql-db-pager db)))
                     (asql.wal::wal-checkpoint (asql-db-wal db) (asql-db-pager db))
                     (setq flushed t))
                   (when (and held flushed lf)
                     (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                       (declare (ignore pid))
                       (db-write-lock-stamp lf (1+ g) (%cached-os-pid))))))))
        (let ((p (asql-db-pager db))
              (w (asql-db-wal db)))
          (when p
            (when (fboundp '%clear-heap-snaps)
              (ignore-errors (funcall '%clear-heap-snaps p)))
            (if stale
                (progn
                  (ignore-errors (asql.storage::discard-and-close-pager p))
                  (when w (ignore-errors (asql.wal::discard-and-close-wal w))))
                (progn
                  (ignore-errors (asql.storage::pager-wal-off p))
                  (ignore-errors (close-pager p))
                  (when w (ignore-errors (close-wal w)))))
            (setf (asql-db-pager db) nil
                  (asql-db-wal db) nil
                  (asql-db-txm db) nil)))
        (when (or held (asql-db-exclusive-held db))
          (setf (asql-db-exclusive-held db) nil)
          (ignore-errors (db-release-lock db)))
        (when (asql-db-lock-file db)
          (when (fboundp 'tx-lock-release-cached-wlock)
            (ignore-errors (funcall 'tx-lock-release-cached-wlock db)))
          #+arterial (ignore-errors (%release-lock-stamp-mmap db))
          (ignore-errors (asql.storage::os-close (asql-db-lock-file db)))
          (setf (asql-db-lock-file db) nil))
        (when (fboundp 'pragma-clear-db-state)
          (ignore-errors (funcall 'pragma-clear-db-state db)))
        (when (fboundp 'clear-db-tier-b-settings)
          (ignore-errors (funcall 'clear-db-tier-b-settings db)))
        (ignore-errors (%evict-db-global-caches db))
        (when (asql-db-stmt-cache db)
          (ignore-errors (clrhash (asql-db-stmt-cache db))))
        (setf (asql-db-tx-active db) nil
              (asql-db-savepoints db) nil))))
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

(defun db-fts-tables (db)
  "The hash of virtual-table key -> fts-table metadata (see FTS5.LISP)."
  (let ((shared (asql-db-shared db)))
    (if (and shared (not (db-isolated-p db)))
        (or (asql-db-fts-tables shared)
            (setf (asql-db-fts-tables shared) (make-hash-table :test 'equal)))
        (or (asql-db-fts-tables db)
            (setf (asql-db-fts-tables db) (make-hash-table :test 'equal))))))

(defun find-table-for-query (db name)
  "Resolve NAME for SQL: a TEMP table shadows a main/attached table.
An explicit temp./pg_temp. prefix resolves only from the session's TEMP catalog."
  (when (stringp name)
    (let ((len (length name)))
      (cond
        ((and (>= len 5) (string-equal (subseq name 0 5) "temp."))
         (gethash (subseq name 5) (db-temp-tables db)))
        ((and (>= len 8) (string-equal (subseq name 0 8) "pg_temp."))
         (gethash (subseq name 8) (db-temp-tables db)))
        (t (or (gethash name (db-temp-tables db))
               (find-table db name)))))))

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
      ((and s (or (string= s "temp") (string= s "pg_temp")))
       (gethash name (db-temp-views db)))
      ((and s (string= s "main")) (gethash name (db-main-views db)))
      ((and s (string/= s "public") (db-normal-schema-name schema)) nil)
      (t (or (gethash name (db-temp-views db))
             (gethash name (db-main-views db)))))))

(defun resolve-relation (db schema name)
  "Return (values KIND OBJECT) where KIND is :view, :table or NIL."
  (let* ((s (and schema (string-downcase schema)))
         (temp-schema (and s (or (string= s "temp") (string= s "pg_temp")))))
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
  "Parse a view's stored SELECT text (always re-parsed, never cached),
applying declared view column aliases when ASQL-VIEW-COLUMNS is non-nil."
  (handler-case
      (let ((stmts (asql.sql::parse-sql-all (asql-view-query-text view))))
        (unless (and stmts (null (cdr stmts)))
          (error 'sql-runtime-error :code "42P17"
                 :message (format nil "view ~A is circularly defined or malformed"
                                  (asql-view-name view))))
        (let ((q (first stmts))
              (vcols (asql-view-columns view)))
          (if vcols
              (let ((cte-name (concatenate 'string "__asql_view_"
                                           (asql-view-name view) "__")))
                (make-stmt-with
                 :ctes (list (make-cte-def :name cte-name
                                           :columns vcols
                                           :query q
                                           :recursive nil))
                 :query (make-stmt-select
                         :distinct nil
                         :columns (list (make-select-item :expr (make-star-expr :table nil)
                                                          :alias nil))
                         :from (make-table-ref :schema nil :name cte-name :alias nil))))
              q)))
    (sql-runtime-error (e) (error e))
    (error (e)
      (error 'io-error
             :message (format nil "cannot parse view ~A: ~A" (asql-view-name view) e)))))

;;;; ---------------------------------------------------------------------------
;;;; Snapshots (transaction undo)
;;;; ---------------------------------------------------------------------------

(defun copy-db-tables (db)
  (let ((out nil))
    (maphash (lambda (k v)
               (push (cons k (%clone-table-cow v))
                     out))
             (asql-db-tables db))
    out))

(defun copy-temp-tables (db)
  (let ((out (make-hash-table :test 'equal))
        (src (asql-db-temp-tables db)))
    (when src
      (maphash (lambda (k v)
                 (setf (gethash k out) (%clone-table-cow v)))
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
                 :temp-autoinc (copy-hash-shallow (asql-db-temp-autoinc db))
                 :triggers (copy-hash-shallow (db-main-triggers db))
                 :fts-tables (copy-hash-shallow (db-fts-tables db))
                 :temp-triggers (copy-hash-shallow (asql-db-temp-triggers db))))

(defun take-session-snapshot (db)
  "Lightweight snapshot for a freshly detached pgwire session view: skips main
tables/indexes/views/triggers/autoinc because ATTACH-DB-VIEW discards the
private main copy on ROLLBACK."
  (make-snapshot :tables nil
                 :indexes nil
                 :user-version (asql-db-user-version db)
                 :attached-versions (attached-versions-snapshot db)
                 :views nil
                 :autoinc nil
                 :temp-tables (copy-temp-tables db)
                 :temp-indexes (copy-hash-shallow (asql-db-temp-indexes db))
                 :temp-views (copy-hash-shallow (asql-db-temp-views db))
                 :temp-autoinc (copy-hash-shallow (asql-db-temp-autoinc db))
                 :triggers nil
                 :fts-tables (copy-hash-shallow (db-fts-tables db))
                 :temp-triggers (copy-hash-shallow (asql-db-temp-triggers db))
                 :lightweight-p t))

(defun restore-snapshot (db snap)
  (unless (snapshot-lightweight-p snap)
    (let ((old-tables (asql-db-tables db))
          (new (make-hash-table :test 'equal)))
      (dolist (p (snapshot-tables snap))
        (let* ((k (car p))
               (src (cdr p))
               (live (and old-tables (gethash k old-tables)))
               (merged-seqs (if live
                                (%merge-serial-seqs (asql-table-columns src)
                                                    (asql-table-serial-seqs src)
                                                    (asql-table-serial-seqs live)
                                                    (asql-table-serial-seqs-retired live)
                                                    (asql-table-serial-seqs-retired src)
                                                    src live)
                                (%copy-serial-seqs (asql-table-serial-seqs src)))))
          (setf (gethash k new)
                (%clone-table-cow src
                                  :serial-seqs merged-seqs
                                  :serial-gen-next (if live
                                                       (max (asql-table-serial-gen-next src)
                                                            (asql-table-serial-gen-next live))
                                                       (asql-table-serial-gen-next src))))))
      (setf (asql-db-tables db) new)
      (setf (asql-db-indexes db) (copy-db-indexes-of (snapshot-indexes snap)))
      (when (snapshot-views snap)
        (setf (asql-db-views db) (copy-hash-shallow (snapshot-views snap))))
      (when (snapshot-autoinc snap)
        (setf (asql-db-autoinc db) (copy-hash-shallow (snapshot-autoinc snap))))))
  (let ((old-temps (asql-db-temp-tables db))
        (new-temps (make-hash-table :test 'equal))
        (snap-temps (snapshot-temp-tables snap)))
    (when snap-temps
      (maphash (lambda (k src)
                 (let* ((live (and old-temps (gethash k old-temps)))
                        (merged-seqs (if live
                                         (%merge-serial-seqs (asql-table-columns src)
                                                             (asql-table-serial-seqs src)
                                                             (asql-table-serial-seqs live)
                                                             (asql-table-serial-seqs-retired live)
                                                             (asql-table-serial-seqs-retired src)
                                                             src live)
                                         (%copy-serial-seqs (asql-table-serial-seqs src)))))
                   (setf (gethash k new-temps)
                         (%clone-table-cow src
                                           :serial-seqs merged-seqs
                                           :serial-gen-next (if live
                                                                (max (asql-table-serial-gen-next src)
                                                                     (asql-table-serial-gen-next live))
                                                                (asql-table-serial-gen-next src))))))
               snap-temps))
    (setf (asql-db-temp-tables db) new-temps))
  (setf (asql-db-temp-indexes db) (copy-hash-shallow (snapshot-temp-indexes snap))
        (asql-db-temp-views db) (copy-hash-shallow (snapshot-temp-views snap))
        (asql-db-temp-autoinc db) (copy-hash-shallow (snapshot-temp-autoinc snap)))
  (when (snapshot-fts-tables snap)
    (setf (asql-db-fts-tables db) (copy-hash-shallow (snapshot-fts-tables snap))))
  (when (snapshot-triggers snap)
    (setf (asql-db-triggers db) (copy-hash-shallow (snapshot-triggers snap))))
  (when (snapshot-temp-triggers snap)
    (setf (asql-db-temp-triggers db) (copy-hash-shallow (snapshot-temp-triggers snap))))
  (setf (asql-db-user-version db) (snapshot-user-version snap))
  (restore-attached-versions db (snapshot-attached-versions snap))
  (values))

(defun copy-db-indexes-of (ht)
  (let ((new (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k new) v)) ht)
    new))

;;;; ---------------------------------------------------------------------------
;;;; DML
;;;; ---------------------------------------------------------------------------

(defun eval-row-values (exprs ec)
  (let ((out nil))
    (dolist (e exprs (nreverse out))
      (push (if (lit-expr-p e)
                (let ((v (lit-expr-value e)))
                  (if (eq v :null) +sql-null+ v))
                (eval-expr e ec))
            out))))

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

(defun pk-column-specs (tbl)
  "The PRIMARY KEY columns of TBL in key order as (INDEX DESC-P COLLATION), or NIL."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (pk nil))
    (dotimes (i n)
      (let ((c (aref cols i)))
        (when (colinfo-primary-key c)
          (push (cons (if (> (colinfo-pk-ordinal c) 0)
                          (colinfo-pk-ordinal c)
                          1)
                      (list i (colinfo-pk-desc c) (colinfo-collation c)))
                pk))))
    (mapcar #'cdr (sort pk #'< :key #'car))))

(defun without-rowid-row< (a b pk-specs)
  "Compare rows A and B using WITHOUT ROWID PK-SPECS (INDEX DESC-P COLLATION)."
  (dolist (sp pk-specs nil)
    (let* ((idx (first sp))
           (desc (second sp))
           (coll (third sp))
           (cmp (sql-value-compare (aref a idx) (aref b idx) coll)))
      (unless (zerop cmp)
        (return-from without-rowid-row<
          (if desc (> cmp 0) (< cmp 0)))))))

(defun sort-without-rowid-row-list (tbl rows)
  "Return ROWS sorted by TBL's PRIMARY KEY order (respecting PK-DESC and collation)
when TBL is a WITHOUT ROWID table; otherwise return ROWS unchanged."
  (if (and tbl rows (cdr rows) (asql-table-without-rowid tbl))
      (let ((pk-specs (pk-column-specs tbl)))
        (if pk-specs
            (stable-sort (copy-list rows)
                         (lambda (a b) (without-rowid-row< a b pk-specs)))
            rows))
      rows))

(defun sort-without-rowid-rows (tbl)
  "Sort TBL's stored rows in place by PRIMARY KEY order when TBL is WITHOUT ROWID."
  (when (and tbl (asql-table-without-rowid tbl) (cdr (asql-table-rows tbl)))
    (setf (asql-table-rows tbl) (sort-without-rowid-row-list tbl (asql-table-rows tbl)))
    (clear-table-row-caches tbl))
  tbl)

(defun unique-key-values (row cols colls)
  "Collation-aware hash key of ROW over the key columns COLS.
Single-column keys return the scalar value key directly (no wrapper cons);
multi-column keys return a list."
  (if (null (cdr cols))
      (let ((v (aref row (car cols))))
        (if (integerp v) v (sql-collate-key v (car colls))))
      (let ((acc nil))
        (do ((cs cols (cdr cs))
             (co colls (cdr co)))
            ((null cs) (nreverse acc))
          (let ((v (aref row (car cs))))
            (push (if (integerp v) v (sql-collate-key v (car co))) acc))))))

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

(defun %fk-spec-child-cols (spec)
  "List of child column indices from FK-SPEC (single integer or composite list)."
  (let ((c (first spec)))
    (if (listp c) c (list c))))

(defun %fk-spec-parent-cols (db spec &optional child-name)
  "List of parent column names from FK-SPEC (single or composite).
When the REFERENCES clause omitted parent columns, resolves the parent table's
PRIMARY KEY column(s) in pk-ordinal order.  Searches TEMP tables only when
CHILD-NAME identifies a TEMP table."
  (let ((pcols (third spec)))
    (if pcols
        (if (listp pcols) pcols (list pcols))
        (let ((ptbl (%fk-find-parent-table db child-name (second spec))))
          (when ptbl
            (let ((pk-idxs (pk-column-indices ptbl))
                  (cols (asql-table-columns ptbl)))
              (mapcar (lambda (i) (colinfo-name (aref cols i))) pk-idxs)))))))

(defun %fk-col-collations (tbl idxs)
  "List of collation names for column indices IDXS of TBL."
  (let ((cols (asql-table-columns tbl)))
    (mapcar (lambda (i) (colinfo-collation (aref cols i))) idxs)))

(defun %fk-tuple-key (row idxs &optional colls)
  "NIL when any column in IDXS holds NULL; otherwise a hashable collation-aware
key (scalar key for a single column, list of scalar keys for a composite key)."
  (dolist (i idxs)
    (when (sql-null-p (aref row i))
      (return-from %fk-tuple-key nil)))
  (if (null (cdr idxs))
      (sql-collate-key (aref row (car idxs)) (car colls))
      (let ((acc nil))
        (do ((is idxs (cdr is))
             (cs colls (cdr cs)))
            ((null is) (nreverse acc))
          (push (sql-collate-key (aref row (car is)) (car cs)) acc)))))

(defun %fk-tuple-vals (row idxs)
  "List of raw values from ROW at IDXS."
  (mapcar (lambda (i) (aref row i)) idxs))

(defun %fk-composite-parent-ok-p (db ptbl pidxs)
  "T when PIDXS forms a PRIMARY KEY or UNIQUE constraint (or non-partial,
non-expression UNIQUE index) on PTBL."
  (let ((sorted (sort (copy-list pidxs) #'<)))
    (or (some (lambda (cs) (equal (sort (copy-list cs) #'<) sorted))
              (unique-constraint-columns ptbl))
        (when db
          (let ((cnames (table-col-names ptbl)))
            (some (lambda (ix)
                    (and (asql-index-unique ix)
                         (null (asql-index-predicate ix))
                         (null (asql-index-key-exprs ix))
                         (let ((ixidxs (mapcar (lambda (cn)
                                                 (position cn cnames :test #'string=))
                                               (asql-index-columns ix))))
                           (and (every #'identity ixidxs)
                                (equal (sort ixidxs #'<) sorted)))))
                  (table-indexes db ptbl)))))))

(defun %fk-resolve-parent-cols (db child-name spec)
  "Resolve SPEC's parent table and column indices for single or composite FKs.
Returns (values PTBL PARENT-COL-NAMES PARENT-COL-INDICES).  Searches TEMP
tables only when CHILD-NAME identifies a TEMP table."
  (let ((cidxs (%fk-spec-child-cols spec))
        (ptable (second spec)))
    (if (null (cdr cidxs))
        (multiple-value-bind (pname pcol) (fk-resolve-parent db child-name spec)
          (let* ((ptbl (%fk-find-parent-table db child-name pname))
                 (pidx (and ptbl (position pcol (table-col-names ptbl) :test #'string=))))
            (unless pidx (fk-foreign-key-mismatch
                          (if (asql-table-p child-name) (asql-table-name child-name) child-name)
                          ptable))
            (values ptbl (list pcol) (list pidx))))
        (let* ((ptbl (%fk-find-parent-table db child-name ptable))
               (pcols (and ptbl (%fk-spec-parent-cols db spec child-name))))
          (unless (and ptbl pcols (= (length pcols) (length cidxs)))
            (fk-foreign-key-mismatch
             (if (asql-table-p child-name) (asql-table-name child-name) child-name)
             ptable))
          (let* ((cnames (table-col-names ptbl))
                 (pidxs (mapcar (lambda (pc) (position pc cnames :test #'string=)) pcols)))
            (unless (and (every #'identity pidxs)
                         (%fk-composite-parent-ok-p db ptbl pidxs))
              (fk-foreign-key-mismatch
               (if (asql-table-p child-name) (asql-table-name child-name) child-name)
               ptable))
            (values ptbl pcols pidxs))))))

(defun %fk-spec-action (ctbl fkspec event)
  "Referential action keyword for FKSPEC on EVENT (:delete or :update)."
  (cond
    ((eq event :update)
     (or (nth 6 fkspec)
         (let* ((cidxs (%fk-spec-child-cols fkspec))
                (cols (asql-table-columns ctbl))
                (fks (and cidxs (colinfo-fks (aref cols (first cidxs)))))
                (ptable (second fkspec))
                (pcols (third fkspec))
                (on-del (fourth fkspec))
                (hit (find-if (lambda (fk)
                                (and (string= (fk-def-parent fk) ptable)
                                     (equal (fk-def-cols fk) pcols)
                                     (eq (fk-def-on-delete fk) on-del)))
                              fks)))
           (if hit (fk-def-on-update hit) :no-action))))
    (t (or (fourth fkspec) :no-action))))

(defun %fk-table-all-specs (tbl)
  "All FOREIGN KEY specs of TBL, combining TABLE-FK-LIST with composite FKs
stored on ASQL-TABLE-FOREIGN-KEYS as (list child-col-names fk-def), without
duplicates if TABLE-FK-LIST already includes composite FKs."
  (let* ((base (table-fk-list tbl))
         (comp (asql-table-foreign-keys tbl)))
    (if (null comp)
        base
        (let ((cnames (table-col-names tbl))
              (seen (make-hash-table :test 'equal))
              (out (copy-list base)))
          (dolist (sp base)
            (setf (gethash (list (%fk-spec-child-cols sp) (second sp) (third sp) (fourth sp)) seen) t))
          (dolist (entry comp out)
            (let* ((ccols (first entry))
                   (fk (second entry))
                   (cidxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) ccols)))
              (when (and cidxs (every #'identity cidxs))
                (let* ((cidx-val (if (null (cdr cidxs)) (car cidxs) cidxs))
                       (key (list cidxs (fk-def-parent fk) (fk-def-cols fk) (fk-def-on-delete fk))))
                  (unless (nth-value 1 (gethash key seen))
                    (setf (gethash key seen) t)
                    (push (list cidx-val
                                (fk-def-parent fk)
                                (fk-def-cols fk)
                                (fk-def-on-delete fk)
                                (fk-def-deferrable fk)
                                (fk-def-initially-deferred fk)
                                (fk-def-on-update fk)
                                (or (fk-def-match-type fk) :simple))
                          out))))))))))

(defun %fk-format-child-cols (tbl cidxs)
  (let ((cols (asql-table-columns tbl)))
    (format nil "~{~A~^, ~}"
            (mapcar (lambda (i) (colinfo-name (aref cols i))) cidxs))))

(defun row-fk-violation (tbl row db)
  "NIL, or (CODE . MESSAGE) when ROW violates a FOREIGN KEY of TBL."
  (when (and db (asql-db-foreign-keys db))
    (let ((tname (asql-table-name tbl)))
      (dolist (spec (%fk-table-all-specs tbl))
        (let ((cidxs (%fk-spec-child-cols spec))
              (ptable (second spec)))
          (if (null (cdr cidxs))
              (let* ((cidx (first cidxs))
                     (err (fk-parent-target-error db tbl spec))
                     (v (aref row cidx)))
                (when err
                  ;; a foreign key mismatch is a schema error, never an ignorable
                  ;; constraint violation and never a 23503 with a NIL key
                  (error 'sql-runtime-error :code "XX000" :message err))
                (unless (sql-null-p v)
                  (let* ((pcols (fk-parent-col-names db spec tbl))
                         (pcol (first pcols))
                         (buckets (fk-parent-buckets db ptable pcol tbl)))
                    (when (or (null buckets)
                              (not (nth-value 1 (gethash (sql-value-key v) buckets))))
                      (return-from row-fk-violation
                        (cons "23503"
                              (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                      tname
                                      (%fk-format-child-cols tbl cidxs)
                                      ptable pcol)))))))
              (multiple-value-bind (ptbl pcols pidxs)
                  (%fk-resolve-parent-cols db tbl spec)
                (let* ((pcolls (%fk-col-collations ptbl pidxs))
                       (ck (%fk-tuple-key row cidxs pcolls)))
                  (cond
                    ((and (eq (fk-spec-match-type spec) :full)
                          (null ck)
                          (%fk-row-has-mixed-null-p row cidxs))
                     (return-from row-fk-violation
                       (cons "23503"
                             (format nil "FOREIGN KEY constraint failed (MATCH FULL): ~A(~A) references ~A(~{~A~^, ~})"
                                     tname
                                     (%fk-format-child-cols tbl cidxs)
                                     (asql-table-name ptbl) pcols))))
                    (ck
                     (unless (some (lambda (pr) (equal ck (%fk-tuple-key pr pidxs pcolls)))
                                   (asql-table-rows ptbl))
                       (return-from row-fk-violation
                         (cons "23503"
                               (format nil "FOREIGN KEY constraint failed: ~A(~A) references ~A(~{~A~^, ~})"
                                       tname
                                       (%fk-format-child-cols tbl cidxs)
                                       (asql-table-name ptbl) pcols)))))))))))))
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

(defun %returning-plan-groups (items groups)
  "Expand RETURNING ITEMS against GROUPS ((alias . cnamev) ...).
Returns an alist of (EXPRESSION . OUTPUT-NAME)."
  (let ((out nil))
    (dolist (it items (nreverse out))
      (let ((e (select-item-expr it))
            (nm (select-item-alias it)))
        (if (star-expr-p e)
            (let ((tbl (star-expr-table e))
                  (matched nil))
              (dolist (g groups)
                (when (or (null tbl) (string= tbl (car g)))
                  (setq matched t)
                  (let ((cnv (cdr g)))
                    (dotimes (i (length cnv))
                      (let ((cn (aref cnv i)))
                        (push (cons (make-col-expr :table (car g) :name cn) cn) out))))))
              (unless matched
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "no such table: ~A" tbl))))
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

(defun %validate-returning-expr-subqueries (expr frames db)
  "Validate embedded subqueries inside RETURNING expression EXPR via PREPARE-QUERY
so nonexistent tables/columns signal 42P01/42703 even when 0 rows are affected."
  (when (and expr (fboundp 'prepare-query))
    (cond
      ((asql.sql::in-expr-p expr)
       (%validate-returning-expr-subqueries (asql.sql::in-expr-arg expr) frames db)
       (dolist (it (asql.sql::in-expr-items expr))
         (%validate-returning-expr-subqueries it frames db))
       (let ((q (asql.sql::in-expr-query expr)))
         (when q (prepare-query q db nil frames))))
      ((asql.sql::exists-expr-p expr)
       (prepare-query (asql.sql::exists-expr-query expr) db nil frames))
      ((asql.sql::subquery-expr-p expr)
       (prepare-query (asql.sql::subquery-expr-query expr) db nil frames))
      ((asql.sql::quantified-expr-p expr)
       (%validate-returning-expr-subqueries (asql.sql::quantified-expr-left expr) frames db)
       (prepare-query (asql.sql::quantified-expr-query expr) db nil frames))
      ((asql.sql::expr-node-p expr)
       (dolist (sub (asql.sql::expr-subexprs expr))
         (%validate-returning-expr-subqueries sub frames db))))))

(defun validate-returning-subqueries (items alias cnames db &optional extra-groups)
  "In PostgreSQL mode, validate all subqueries in RETURNING ITEMS against DB
even when the DML statement affects 0 rows."
  (when (and (postgres-dialect-p) items db)
    (let ((frames (list (cons (cons alias cnames) extra-groups))))
      (dolist (it items)
        (%validate-returning-expr-subqueries (select-item-expr it) frames db)))))

(defun %pg-serial-col-p (col)
  "T when COL is a PostgreSQL SERIAL/BIGSERIAL/SMALLSERIAL pseudo-type column."
  (and (postgres-dialect-p)
       (colinfo-type-given col)
       (let ((ty (colinfo-type col)))
         (and (stringp ty)
              (member (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) ty))
                      '("serial" "bigserial" "smallserial" "serial2" "serial4" "serial8")
                      :test #'string=)
              t))))

(defun %pg-serial-max-val (col)
  "Maximum sequence value for PG SERIAL/BIGSERIAL/SMALLSERIAL column COL."
  (let ((ty (colinfo-type col)))
    (if (stringp ty)
        (let ((norm (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) ty))))
          (cond
            ((or (string= norm "smallserial") (string= norm "serial2")) 32767)
            ((or (string= norm "bigserial") (string= norm "serial8")) 9223372036854775807)
            (t 2147483647)))
        2147483647)))

(defvar *tx-serial-db* nil
  "Active DB handle bound alongside *TX-SERIAL-ALLOCS* so isolated pgwire
sessions allocate SERIAL values atomically from SHARED.")

(defvar *tx-serial-allocs* nil
  "When bound to (CONS :CAPTURE rev-list) while executing inside a detached
pgwire session, %PG-NEXT-SERIAL-VAL records each allocated value here.")

(defvar *tx-serial-replay* nil
  "When bound to (CONS :REPLAY remaining-list) during TX-REPLAY-INTO-SHARED,
%PG-NEXT-SERIAL-VAL consumes the exact recorded session values verbatim.")

(defun %pg-next-serial-val (tbl colidx)
  "Advance and return the next sequence value for PG SERIAL column COLIDX of TBL,
raising SQLSTATE 2200H when the column's sequence reaches its maximum value.
Inside an isolated pgwire session (single event-loop thread), reserves values
directly from SHARED's counter when column generations match so concurrent
sessions never allocate duplicate IDs, and records them in *TX-SERIAL-ALLOCS*.
During replay consumes *TX-SERIAL-REPLAY* verbatim while advancing SHARED."
  (let* ((col (aref (asql-table-columns tbl) colidx))
         (cname (colinfo-name col))
         (max-val (%pg-serial-max-val col))
         (cell (assoc cname (asql-table-serial-seqs tbl) :test #'string=)))
    (when (and *tx-serial-replay* (consp (cdr *tx-serial-replay*)))
      (let ((forced (pop (cdr *tx-serial-replay*))))
        (when (> forced max-val)
          (error 'sql-runtime-error :code "2200H"
                 :message (format nil "nextval: reached maximum value of sequence \"~A_~A_seq\" (~D)"
                                  (asql-table-name tbl) cname max-val)))
        (if cell
            (when (> forced (cdr cell)) (setf (cdr cell) forced))
            (push (cons cname forced) (asql-table-serial-seqs tbl)))
        (return-from %pg-next-serial-val forced)))
    (let* ((shared (and *tx-serial-db* (db-isolated-p *tx-serial-db*)
                        (asql-db-shared *tx-serial-db*)))
           (stbl (and shared
                      (zerop (%serial-col-gen tbl cname))
                      (let ((st (gethash (asql-table-name tbl) (asql-db-tables shared))))
                        (and st (zerop (%serial-col-gen st cname)) st))))
           (scell (and stbl (assoc cname (asql-table-serial-seqs stbl) :test #'string=)))
           (base (max (if cell (cdr cell) 0) (if scell (cdr scell) 0)))
           (next (1+ base)))
      (when (> next max-val)
        (error 'sql-runtime-error :code "2200H"
               :message (format nil "nextval: reached maximum value of sequence \"~A_~A_seq\" (~D)"
                                (asql-table-name tbl) cname max-val)))
      (if cell
          (setf (cdr cell) next)
          (push (cons cname next) (asql-table-serial-seqs tbl)))
      (when stbl
        (if scell
            (when (> next (cdr scell)) (setf (cdr scell) next))
            (push (cons cname next) (asql-table-serial-seqs stbl)))
        (setf (asql-db-schema-dirty shared) t))
      (when (consp *tx-serial-allocs*)
        (push next (cdr *tx-serial-allocs*)))
      next)))

(defun %eval-col-default (tbl colidx db params)
  "Evaluate the DEFAULT value for column COLIDX of TBL: explicit DEFAULT expr,
or next PG SERIAL sequence value, or SQL NULL."
  (let* ((col (aref (asql-table-columns tbl) colidx))
         (d (colinfo-default col)))
    (cond
      (d (eval-expr d (make-ectx :frame (make-rowframe :groups nil)
                                 :db db :params params)))
      ((%pg-serial-col-p col) (%pg-next-serial-val tbl colidx))
      (t +sql-null+))))

(defun %make-insert-default-row (tbl db params &optional explicit-idxs explicit-exprs)
  "Build a proposed row vector for TBL with DEFAULT expressions evaluated.
A column's DEFAULT expression (or PG SERIAL sequence) is evaluated only when
EXPLICIT-IDXS does not supply a non-:DEFAULT expression for that column (or
EXPLICIT-EXPRS is :EXPLICIT)."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (row (make-array n :initial-element +sql-null+))
         (ec (make-ectx :frame (make-rowframe :groups nil) :db db :params params)))
    (dotimes (i n row)
      (let ((skip nil))
        (when explicit-idxs
          (if (eq explicit-exprs :explicit)
              (when (member i explicit-idxs) (setq skip t))
              (do ((is explicit-idxs (cdr is))
                   (es explicit-exprs (cdr es)))
                  ((or (null is) (null es)))
                (when (and (= (car is) i) (not (eq (car es) :default)))
                  (setq skip t)
                  (return)))))
        (unless skip
          (let* ((c (aref cols i))
                 (d (colinfo-default c)))
            (cond
              (d (setf (aref row i) (eval-expr d ec)))
              ((%pg-serial-col-p c)
               (setf (aref row i) (%pg-next-serial-val tbl i))))))))))

;;;; ---------------------------------------------------------------------------
;;;; INSERT
;;;; ---------------------------------------------------------------------------

(defun %multi-col-set-p (entry)
  "True when assignment ENTRY uses the S235 :MULTI-COL tag."
  (and (consp entry) (eq (car entry) :multi-col)))

(defun %valid-multi-col-entry-p (entry)
  "True when ENTRY is a proper 3-element (:multi-col (col...) subq) list."
  (and (consp entry)
       (eq (car entry) :multi-col)
       (consp (cdr entry))
       (consp (cddr entry))
       (null (cdddr entry))))

(defun %multi-col-subquery-stmt (subq)
  "Extract the query statement from a (:multi-col cols SUBQ) RHS.
Accepts a SUBQUERY-EXPR wrapping a query statement, or a direct query stmt;
returns NIL for any non-query payload."
  (let ((q (if (asql.sql::subquery-expr-p subq)
               (asql.sql::subquery-expr-query subq)
               subq)))
    (when (or (asql.sql::stmt-select-p q)
              (asql.sql::stmt-values-p q)
              (asql.sql::stmt-with-p q)
              (asql.sql::stmt-setop-p q))
      q)))

(defun %assignment-entry-expr (entry)
  "Return the expression AST for assignment ENTRY, or NIL for :DEFAULT or
malformed entries."
  (cond
    ((%multi-col-set-p entry)
     (when (%valid-multi-col-entry-p entry)
       (third entry)))
    ((not (consp entry)) nil)
    ((eq (cdr entry) :default) nil)
    (t (cdr entry))))

(defun %resolved-target-indices (resolved)
  "Flat list of target column indices across plain and :MULTI-COL entries."
  (let ((out nil))
    (dolist (s resolved (nreverse out))
      (if (%valid-multi-col-entry-p s)
          (dolist (ci (second s)) (push ci out))
          (push (car s) out)))))

(defun %resolved-set-column-names-by-vec (cnamev resolved)
  "Flat list of target column names using column-name vector CNAMEV."
  (mapcar (lambda (ci) (aref cnamev ci))
          (%resolved-target-indices resolved)))

(defun %resolved-set-column-names (tbl resolved)
  "Flat list of target column names for TBL across plain and :MULTI-COL entries."
  (let ((cols (asql-table-columns tbl)))
    (mapcar (lambda (ci) (colinfo-name (aref cols ci)))
            (%resolved-target-indices resolved))))

(defun %resolve-assignment-entries (cnames cols sets)
  "Resolve assignment list SETS against column name sequence CNAMES (and
optional column info vector COLS for generated-column rejection).
Supports plain (col . expr/:default) and S235 multi-column subquery entries
(:multi-col (col1 col2 ...) <subquery-expr>)."
  (let ((has-multi (some #'%multi-col-set-p sets))
        (pg-p (postgres-dialect-p)))
    (when (and has-multi (not pg-p))
      (error 'sql-unsupported-error
             :message "multi-column SET from subquery is not supported in SQLite mode"))
    (let ((seen (when pg-p (make-hash-table :test 'equal))))
      (flet ((resolve-one (cn)
               (unless (stringp cn)
                 (error 'sql-runtime-error :code "42601"
                        :message "invalid target column in assignment list"))
               (let ((pos (position cn cnames :test #'string=)))
                 (unless pos
                   (error 'sql-runtime-error :code "42703"
                          :message (format nil "no such column: ~A" cn)))
                 (when (and seen (nth-value 1 (gethash cn seen)))
                   (error 'sql-runtime-error :code "42701"
                          :message (format nil "multiple assignments to same column ~S" cn)))
                 (when seen
                   (setf (gethash cn seen) t))
                 (when (and cols (colinfo-generated-expr (aref cols pos)))
                   (error 'sql-runtime-error :code "42000"
                          :message (format nil "cannot UPDATE generated column \"~A\"" cn)))
                 pos)))
        (mapcar (lambda (s)
                  (if (%multi-col-set-p s)
                      (progn
                        (unless (and (%valid-multi-col-entry-p s)
                                     (consp (second s))
                                     (null (cdr (last (second s)))))
                          (error 'sql-runtime-error :code "42601"
                                 :message "malformed multi-column UPDATE assignment"))
                        (unless (%multi-col-subquery-stmt (third s))
                          (error 'sql-runtime-error :code "42601"
                                 :message "source for a multiple-column UPDATE item must be a sub-SELECT or ROW() expression"))
                        (list :multi-col
                              (mapcar #'resolve-one (second s))
                              (third s)))
                      (progn
                        (unless (consp s)
                          (error 'sql-runtime-error :code "42601"
                                 :message "malformed UPDATE assignment"))
                        (cons (resolve-one (car s)) (cdr s)))))
                sets)))))

(defun %validate-multi-col-subqueries (resolved alias cnamev db &optional extra-groups)
  "In PostgreSQL dialect, validate every multi-column SET subquery's table/column
references and output column count even when 0 rows match the UPDATE.
Includes active *TRIGGER-BINDINGS* (NEW/OLD) in an outer frame so references
like NEW.x / OLD.y inside trigger bodies validate cleanly while FROM aliases
still shadow them."
  (when (and (postgres-dialect-p) db (fboundp 'prepare-query))
    (let* ((tb (and (boundp '*trigger-bindings*) (symbol-value '*trigger-bindings*)))
           (trig-groups
             (when (consp tb)
               (let ((acc nil))
                 (do ((rem tb (cdr rem)))
                     ((not (consp rem)) (nreverse acc))
                   (let ((b (car rem)))
                     (when (and (consp b)
                                (stringp (car b))
                                (consp (cdr b))
                                (or (vectorp (cadr b)) (listp (cadr b))))
                       (push (cons (car b) (cadr b)) acc)))))))
           (inner (cons (cons alias cnamev) extra-groups))
           (frames (if trig-groups
                       (list inner trig-groups)
                       (list inner)))
           (env (when *cte-env*
                  (mapcar (lambda (e) (cons (car e) (coerce (cadr e) 'list)))
                          *cte-env*))))
      (dolist (s resolved)
        (when (%multi-col-set-p s)
          (let* ((expected (length (second s)))
                 (q (%multi-col-subquery-stmt (third s)))
                 (qcols (prepare-query q db env frames)))
            (unless (= (length qcols) expected)
              (error 'sql-runtime-error :code "42601"
                     :message "number of columns does not match number of values"))))))))

(defun %apply-update-assignments (tbl nr resolved ec db params)
  "Apply resolved SET assignments (plain (idx . expr/:default) and
(:multi-col idxs subq)) to target row vector NR, evaluating all RHS expressions
against EC.  Each multi-column subquery is evaluated ONCE per row."
  (dolist (s resolved)
    (if (%multi-col-set-p s)
        (let* ((idxs (second s))
               (q (%multi-col-subquery-stmt (third s)))
               (expected (length idxs)))
          (unless q
            (error 'sql-runtime-error :code "42601"
                   :message "source for a multiple-column UPDATE item must be a sub-SELECT or ROW() expression"))
          (multiple-value-bind (qcols qrows)
              (exec-select q db params ec)
            (unless (= (length qcols) expected)
              (error 'sql-runtime-error :code "42601"
                     :message "number of columns does not match number of values"))
            (cond
              ((null qrows)
               (dolist (ci idxs)
                 (setf (aref nr ci) +sql-null+)))
              ((cdr qrows)
               (error 'sql-runtime-error :code "21000"
                      :message "more than one row returned by a subquery used as an expression"))
              (t
               (let ((qrow (first qrows))
                     (j 0))
                 (unless (and (vectorp qrow) (= (length qrow) expected))
                   (error 'sql-runtime-error :code "42601"
                          :message "number of columns does not match number of values"))
                 (dolist (ci idxs)
                   (setf (aref nr ci) (aref qrow j))
                   (incf j)))))))
        (setf (aref nr (car s))
              (if (eq (cdr s) :default)
                  (if tbl
                      (%eval-col-default tbl (car s) db params)
                      +sql-null+)
                  (eval-expr (cdr s) ec))))))

(defun resolve-assignment-columns (tbl sets)
  "Resolve the column names of an assignment list SETS against TBL, refusing
unknown or generated target columns (and duplicate targets when multi-column
subquery SET entries are present).  Plain duplicate target columns remain
permitted in SQLite mode (the last assignment wins)."
  (%resolve-assignment-entries (table-col-names tbl) (asql-table-columns tbl) sets))

(defvar *insert-cols-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping a table's column vector (EQ identity) to the last
resolved (STMT-COLS . IDXS) pair for RESOLVE-INSERT-COLUMNS.  ALTER TABLE
installs a fresh column vector, so entries invalidate automatically.")

(defun %insert-col-subscript-p (entry)
  "True when INSERT column target ENTRY uses the S245 subscripted form
(:subscript COL KIND SPEC)."
  (and (consp entry) (eq (car entry) :subscript)))

(defun %insert-stmt-has-subscript-p (stmt)
  "True when STMT is an INSERT with any subscripted column target."
  (and (stmt-insert-p stmt)
       (some #'%insert-col-subscript-p (stmt-insert-columns stmt))))

(defun %insert-proper-list-p (lst)
  "Cycle-safe check that LST is a proper list (including NIL)."
  (do ((slow lst (cdr slow))
       (fast lst (cddr fast)))
      (nil)
    (cond
      ((null fast) (return t))
      ((not (consp fast)) (return nil))
      ((null (cdr fast)) (return t))
      ((not (consp (cdr fast))) (return nil))
      ((and (not (eq slow fast)) (eq slow (cdr fast))) (return nil))
      ((eq slow (cddr fast)) (return nil)))))

(defun %valid-insert-col-subscript-p (entry)
  "True when ENTRY is a proper 4-element (:subscript COL KIND SPEC) target matching
S245: COL is a string, KIND is :ARRAY or :JSONB, and SPEC is a non-empty proper list."
  (and (consp entry)
       (eq (car entry) :subscript)
       (consp (cdr entry))
       (stringp (cadr entry))
       (consp (cddr entry))
       (member (caddr entry) '(:array :jsonb) :test #'eq)
       (consp (cdddr entry))
       (null (cddddr entry))
       (consp (cadddr entry))
       (%insert-proper-list-p (cadddr entry))))

(defun %pg-insert-step-parts (step)
  "Decode one bracket step from (:subscript COL :array SPEC).
Accepts S212 %parse-pg-subscript-bracket triples (SLICE-P K-OR-LO HI) (and optional
4th element STR-K). Returns (values SLICE-P K-OR-LO HI STR-K). Signals 42601 on
malformed steps."
  (unless (and (consp step)
               (consp (cdr step))
               (consp (cddr step))
               (or (null (cdddr step))
                   (and (consp (cdddr step)) (null (cddddr step)))))
    (error 'sql-runtime-error :code "42601"
           :message "malformed subscript in INSERT column target"))
  (let ((slice-p (first step))
        (k (second step))
        (hi (third step))
        (str-k (fourth step)))
    (unless (or (eq slice-p t) (null slice-p))
      (error 'sql-runtime-error :code "42601"
             :message "malformed subscript slice flag in INSERT column target"))
    (when (null slice-p)
      (when (null k)
        (error 'sql-runtime-error :code "42601"
               :message "missing subscript expression in INSERT column target"))
      (when hi
        (error 'sql-runtime-error :code "42601"
               :message "unexpected upper bound on non-slice subscript in INSERT column target")))
    (when (and (not str-k)
               (or (and (not slice-p) (lit-expr-p k) (stringp (lit-expr-value k)))
                   (and slice-p
                        (or (and k (lit-expr-p k) (stringp (lit-expr-value k)))
                            (and hi (lit-expr-p hi) (stringp (lit-expr-value hi)))))))
      (setq str-k t))
    (values slice-p k hi str-k)))

(defun %pg-insert-col-array-type-p (ct)
  "True when column type string CT names a PG array type (including fixed-size int[3])."
  (and (stringp ct)
       (let ((s (pg-trim-ws ct)))
         (or (and (fboundp '%pg-array-type-name-p) (%pg-array-type-name-p s))
             (and (plusp (length s)) (char= (char s (1- (length s))) #\]))))))

(defun %pg-validate-insert-subscript-type (ct kind spec)
  "Validate column type CT against S245 subscript KIND (:array/:jsonb) and SPEC."
  (let ((col-jsonb-p (and (stringp ct) (string-equal (pg-trim-ws ct) "jsonb")))
        (col-array-p (%pg-insert-col-array-type-p ct)))
    (when (and (stringp ct)
               (> (length (pg-trim-ws ct)) 0)
               (not col-array-p)
               (not (and (fboundp '%pg-subscriptable-scalar-type-p)
                         (%pg-subscriptable-scalar-type-p ct))))
      (error 'sql-runtime-error :code "42804"
             :message (format nil "cannot subscript type ~A because it does not support subscripting"
                              (if (fboundp '%pg-pretty-type-name)
                                  (%pg-pretty-type-name ct)
                                  (string-downcase ct)))))
    (if (eq kind :jsonb)
        (progn
          (when col-array-p
            (error 'sql-runtime-error :code "42804"
                   :message (format nil "cannot subscript type ~A because key is not integer"
                                    (if (fboundp '%pg-pretty-type-name)
                                        (%pg-pretty-type-name ct)
                                        (string-downcase ct)))))
          (dolist (k spec)
            (when (null k)
              (error 'sql-runtime-error :code "42601"
                     :message "missing subscript key expression in INSERT column target"))
            (when (and (lit-expr-p k) (floatp (lit-expr-value k)))
              (error 'sql-runtime-error :code "42804"
                     :message "cannot subscript type jsonb because key is not integer or text"))))
        (let ((saw-slice nil)
              (saw-str-key nil))
          (dolist (step spec)
            (multiple-value-bind (slice-p k hi str-k) (%pg-insert-step-parts step)
              (declare (ignore hi))
              (when slice-p (setq saw-slice t))
              (when str-k (setq saw-str-key t))
              (when (and col-jsonb-p (not slice-p)
                         (lit-expr-p k) (floatp (lit-expr-value k)))
                (error 'sql-runtime-error :code "42804"
                       :message "cannot subscript type jsonb because key is not integer or text"))))
          (when (and col-array-p saw-str-key)
            (error 'sql-runtime-error :code "42804"
                   :message (format nil "cannot subscript type ~A because key is not integer"
                                    (if (fboundp '%pg-pretty-type-name)
                                        (%pg-pretty-type-name ct)
                                        (string-downcase ct)))))
          (when (and (or col-jsonb-p saw-str-key) saw-slice)
            (error 'sql-runtime-error :code "42804"
                   :message "jsonb subscripting does not support slices"))))))

(defun %pg-apply-insert-subscript-target (tbl col-idx kind spec base-val rhs-val ec)
  "Apply one PG INSERT subscripted target (:subscript COL KIND SPEC) onto
BASE-VAL with RHS-VAL, reusing S213's %PG-ARRAY-SUB-SET / %PG-ARRAY-SLICE-SET
(and %FN-PG-JSONB-SUB-SET for JSONB targets).
Raises 0A000 for DEFAULT RHS, 42804 for JSONB slices, float literal keys, or
text keys on array columns, and 22004 for NULL keys."
  (when (eq rhs-val :default)
    (error 'sql-unsupported-error
           :message "cannot set an array element to DEFAULT"))
  (let* ((col (aref (asql-table-columns tbl) col-idx))
         (ct (colinfo-type col))
         (col-jsonb-p (and (stringp ct) (string-equal (pg-trim-ws ct) "jsonb"))))
    (%pg-validate-insert-subscript-type ct kind spec)
    (if (eq kind :jsonb)
        (progn
          (unless (fboundp '%fn-pg-jsonb-sub-set)
            (error 'sql-unsupported-error
                   :message "JSONB subscript assignment helper is not available"))
          (let ((path-elems
                  (loop for k in spec
                        for v = (eval-expr k ec)
                        when (sql-null-p v)
                          do (error 'sql-runtime-error :code "22004"
                                    :message "jsonb subscript in assignment must not be null")
                        collect (%pg-format-array-elem v))))
            (%fn-pg-jsonb-sub-set
             (list base-val (%pg-format-array-values path-elems) rhs-val))))
        (let ((saw-slice nil)
              (saw-str-key nil)
              (brackets nil)
              (keys nil))
          (dolist (step spec)
            (multiple-value-bind (slice-p k hi str-k) (%pg-insert-step-parts step)
              (push (list slice-p k hi) brackets)
              (if slice-p
                  (setq saw-slice t)
                  (progn
                    (when str-k (setq saw-str-key t))
                    (push k keys)))))
          (setq brackets (nreverse brackets)
                keys (nreverse keys))
          (cond
            ((or col-jsonb-p saw-str-key)
             (unless (fboundp '%fn-pg-jsonb-sub-set)
               (error 'sql-unsupported-error
                      :message "JSONB subscript assignment helper is not available"))
             (let ((path-elems
                     (loop for k in keys
                           for v = (eval-expr k ec)
                           when (sql-null-p v)
                             do (error 'sql-runtime-error :code "22004"
                                       :message "jsonb subscript in assignment must not be null")
                           collect (%pg-format-array-elem v))))
               (%fn-pg-jsonb-sub-set
                (list base-val (%pg-format-array-values path-elems) rhs-val))))
            (saw-slice
             (let ((bounds nil))
               (dolist (b brackets)
                 (destructuring-bind (slice-p lo hi) b
                   (if slice-p
                       (let ((lv (if lo (eval-expr lo ec) :__asql_omitted__))
                             (hv (if hi (eval-expr hi ec) :__asql_omitted__)))
                         (push lv bounds)
                         (push hv bounds))
                       (let ((iv (eval-expr lo ec)))
                         (push 1 bounds)
                         (push iv bounds)))))
               (%pg-array-slice-set (list* base-val rhs-val (nreverse bounds)))))
            (t
             (let ((idx-vals (mapcar (lambda (b) (eval-expr (second b) ec)) brackets)))
               (%pg-array-sub-set (list* base-val rhs-val idx-vals)))))))))

(defun %evict-prepared-insert-cache (stmt)
  "Drop STMT from *PREPARED-INSERT-CACHE* if present (prevents subscripted INSERTs
from hitting or lingering in the plain single-row prepared INSERT cache)."
  (let ((pic (and (boundp '*prepared-insert-cache*)
                  (symbol-value '*prepared-insert-cache*))))
    (when pic
      (remhash stmt pic))))

(defun %exec-stmt-1-checked (db stmt params)
  "Execute STMT via EXEC-STATEMENT-1, ensuring subscripted INSERTs are never left
in *PREPARED-INSERT-CACHE* and scoping *CURRENT-INSERT-OVERRIDING* to the exact
unwrapped STMT-INSERT identity so nested INSERTs never inherit it."
  (multiple-value-bind (inner overriding) (%unwrap-insert-overriding stmt)
    (let ((*current-insert-overriding* (when overriding (cons inner overriding))))
      (if (%insert-stmt-has-subscript-p inner)
          (unwind-protect
               (progn
                 (%evict-prepared-insert-cache inner)
                 (exec-statement-1 db inner params))
            (%evict-prepared-insert-cache inner))
          (exec-statement-1 db inner params)))))

(defun resolve-insert-columns (tbl stmt-cols)
  "Column indices of INSERT target STMT-COLS (all columns when NIL), refusing
unknown or duplicate target columns (shared by execution and EXPLAIN).
In PostgreSQL dialect, also accepts (:subscript COL KIND SPEC) targets, allowing
multiple subscript targets for the same column while rejecting mixed plain +
subscripted duplicates with SQLSTATE 42701."
  (let* ((cols (asql-table-columns tbl))
         (has-sub (and stmt-cols (some #'%insert-col-subscript-p stmt-cols))))
    (when has-sub
      (unless (postgres-dialect-p)
        (error 'sql-unsupported-error
               :message "subscripted column target in INSERT is not supported in SQLite mode"))
      (return-from resolve-insert-columns
        (let ((ncols (length cols))
              (seen (make-hash-table :test 'equal))
              (out nil))
          (dolist (entry stmt-cols (nreverse out))
            (if (%insert-col-subscript-p entry)
                (progn
                  (unless (%valid-insert-col-subscript-p entry)
                    (error 'sql-runtime-error :code "42601"
                           :message "malformed subscripted column target in INSERT"))
                  (let ((cn (cadr entry))
                        (kind (caddr entry))
                        (spec (cadddr entry)))
                    (let ((prev (gethash cn seen)))
                      (when (eq prev :plain)
                        (error 'sql-runtime-error :code "42701"
                               :message (format nil "multiple assignments to same column ~S" cn)))
                      (unless prev
                        (setf (gethash cn seen) :subscript)))
                    (let ((pos nil))
                      (dotimes (i ncols)
                        (when (string= cn (colinfo-name (aref cols i)))
                          (setq pos i)
                          (return)))
                      (unless pos
                        (error 'sql-runtime-error :code "42703"
                               :message (format nil "no such column: ~A" cn)))
                      (when (colinfo-generated-expr (aref cols pos))
                        (error 'sql-runtime-error :code "42000"
                               :message (format nil "cannot INSERT into generated column \"~A\"" cn)))
                      (%pg-validate-insert-subscript-type (colinfo-type (aref cols pos)) kind spec)
                      (push pos out))))
                (progn
                  (unless (stringp entry)
                    (error 'sql-runtime-error :code "42601"
                           :message "invalid column target in INSERT"))
                  (let ((prev (gethash entry seen)))
                    (when prev
                      (error 'sql-runtime-error :code "42701"
                             :message (if (eq prev :subscript)
                                          (format nil "multiple assignments to same column ~S" entry)
                                          (format nil "duplicate column name: ~A" entry))))
                    (setf (gethash entry seen) :plain))
                  (let ((pos nil))
                    (dotimes (i ncols)
                      (when (string= entry (colinfo-name (aref cols i)))
                        (setq pos i)
                        (return)))
                    (unless pos
                      (error 'sql-runtime-error :code "42703"
                             :message (format nil "no such column: ~A" entry)))
                    (when (colinfo-generated-expr (aref cols pos))
                      (error 'sql-runtime-error :code "42000"
                             :message (format nil "cannot INSERT into generated column \"~A\"" entry)))
                    (push pos out))))))))
    (let ((cached (gethash cols *insert-cols-cache*)))
      (when (and cached
                 (or (eq stmt-cols (car cached))
                     (and stmt-cols (car cached) (equal stmt-cols (car cached)))))
        (return-from resolve-insert-columns (cdr cached))))
    (let* ((ncols (length cols))
           (resolved
             (if stmt-cols
                 (let ((out nil)
                       (use-ht (> (length stmt-cols) 16)))
                   (if use-ht
                       (let ((seen (make-hash-table :test 'equal)))
                         (dolist (cn stmt-cols)
                           (when (nth-value 1 (gethash cn seen))
                             (error 'sql-runtime-error :code "42701"
                                    :message (format nil "duplicate column name: ~A" cn)))
                           (setf (gethash cn seen) t)
                           (let ((pos nil))
                             (dotimes (i ncols)
                               (when (string= cn (colinfo-name (aref cols i)))
                                 (setq pos i)
                                 (return)))
                             (unless pos
                               (error 'sql-runtime-error :code "42703"
                                      :message (format nil "no such column: ~A" cn)))
                             (when (colinfo-generated-expr (aref cols pos))
                               (error 'sql-runtime-error :code "42000"
                                      :message (format nil "cannot INSERT into generated column \"~A\"" cn)))
                             (push pos out))))
                       ;; Zero-allocation path for typical INSERT column lists (<= 16 cols).
                       (do ((rem stmt-cols (cdr rem)))
                           ((null rem))
                         (let ((cn (car rem)))
                           ;; Check duplicate against earlier elements BEFORE unknown check.
                           (do ((prev stmt-cols (cdr prev)))
                               ((eq prev rem))
                             (when (string= cn (car prev))
                               (error 'sql-runtime-error :code "42701"
                                      :message (format nil "duplicate column name: ~A" cn))))
                           (let ((pos nil))
                             (dotimes (i ncols)
                               (when (string= cn (colinfo-name (aref cols i)))
                                 (setq pos i)
                                 (return)))
                             (unless pos
                               (error 'sql-runtime-error :code "42703"
                                      :message (format nil "no such column: ~A" cn)))
                             (when (colinfo-generated-expr (aref cols pos))
                               (error 'sql-runtime-error :code "42000"
                                      :message (format nil "cannot INSERT into generated column \"~A\"" cn)))
                             (push pos out)))))
                   (nreverse out))
                 (let ((l nil))
                   (dotimes (i ncols (nreverse l))
                     ;; generated columns are excluded from the implicit column list
                     (unless (colinfo-generated-expr (aref cols i)) (push i l)))))))
      (when (>= (hash-table-count *insert-cols-cache*) 4096)
        (clrhash *insert-cols-cache*))
      (setf (gethash cols *insert-cols-cache*) (cons stmt-cols resolved))
      resolved)))

(defun validate-insert-values-arity (stmt nidxs)
  "Refuse a VALUES row whose term count disagrees with the target column count.
In PostgreSQL dialect with no explicit target column list, a VALUES row may
supply fewer expressions than target columns (at least 1); trailing columns
receive their DEFAULT expression or NULL."
  (when (stmt-insert-default-values stmt)
    (if (null (stmt-insert-columns stmt))
        (return-from validate-insert-values-arity t)
        (error 'sql-runtime-error :code "42601"
               :message (format nil "INSERT has 0 values for ~D columns" nidxs))))
  (let* ((allow-short-p (and (postgres-dialect-p)
                             (null (stmt-insert-columns stmt))))
         (srows (stmt-insert-rows stmt))
         (first-len (when srows (length (car srows)))))
    (dolist (rexprs srows)
      (let ((nvals (length rexprs)))
        (when (and allow-short-p (/= nvals first-len))
          (error 'sql-runtime-error :code "42601"
                 :message "VALUES lists must all be the same length"))
        (unless (if allow-short-p
                    (and (> nvals 0) (<= nvals nidxs))
                    (= nvals nidxs))
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "INSERT has ~D values for ~D columns"
                                  nvals nidxs))))))
  t)

(defvar *table-col-meta-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping a table's column vector (EQ identity) to a 4-element
vector #(AFFS ANY-NOT-NULL-P HAS-COL-CHECKS-P HAS-DEF-GEN-P).  ALTER TABLE
installs a fresh column vector, so entries invalidate automatically.")

(defun %cached-table-col-meta (cols)
  (let ((cached (gethash cols *table-col-meta-cache*)))
    (when cached
      (return-from %cached-table-col-meta cached)))
  (let* ((ncols (length cols))
         (affs (make-array ncols))
         (any-nn nil)
         (has-chk nil)
         (has-dg nil))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (setf (aref affs i) (sql-type-affinity (colinfo-type c)))
        (when (colinfo-not-null c) (setq any-nn t))
        (when (colinfo-checks c) (setq has-chk t))
        (when (or (colinfo-default c) (colinfo-generated-expr c) (%pg-serial-col-p c)) (setq has-dg t))))
    (let ((meta (vector affs any-nn has-chk has-dg)))
      (when (>= (hash-table-count *table-col-meta-cache*) 4096)
        (clrhash *table-col-meta-cache*))
      (setf (gethash cols *table-col-meta-cache*) meta)
      meta)))

(defun %table-has-default-or-gen-p (tbl)
  "T when any column of TBL has a DEFAULT expression or generated-column expression."
  (svref (%cached-table-col-meta (asql-table-columns tbl)) 3))

(defun %pg-normalize-insert-array-val (col v)
  "Normalize a PostgreSQL array literal string V for array column COL.
Enforces CHAR(N)/CHARACTER(N)/BPCHAR(N)/VARCHAR(N)/CHARACTER VARYING(N) length
limits (SQLSTATE 22001) and CHAR(N) space-padding; delegates other supported
array element types to %PG-CAST-ARRAY."
  (when (and (stringp v) (fboundp '%pg-array-type-name-p))
    (let ((ct (colinfo-type col)))
      (when (and (stringp ct) (%pg-array-type-name-p ct))
        (let* ((elem-type (%pg-array-elem-type ct))
               (u (and elem-type (string-upcase (pg-trim-ws elem-type)))))
          (when u
            (when (and (fboundp '%pg-json-parse-type-mod)
                       (fboundp '%pg-json-pad-or-check-char)
                       (fboundp '%pg-extract-array-bounds-nd)
                       (fboundp '%pg-parse-array-tree))
              (multiple-value-bind (base mod) (%pg-json-parse-type-mod elem-type)
                (let ((bpchar-p (member base '("CHAR" "CHARACTER" "BPCHAR") :test #'string=))
                      (varchar-p (member base '("VARCHAR" "CHARACTER VARYING") :test #'string=)))
                  (when (and (or bpchar-p varchar-p)
                             (or mod (member base '("CHAR" "CHARACTER") :test #'string=)))
                    (let* ((effective-mod (or mod (if bpchar-p 1 nil)))
                           (pretty (if bpchar-p "character" "character varying"))
                           (trimmed (pg-trim-ws v)))
                      (multiple-value-bind (body has-bounds bounds)
                          (%pg-extract-array-bounds-nd trimmed)
                        (multiple-value-bind (tree dims)
                            (%pg-parse-array-tree body v)
                          (when has-bounds
                            (when (or (null dims)
                                      (/= (length bounds) (length dims)))
                              (error 'sql-runtime-error :code "22P02"
                                     :message (format nil "malformed array literal: \"~A\"" v)))
                            (loop for (lb . ub) in bounds
                                  for d in dims do
                              (when (/= (1+ (- ub lb)) d)
                                (error 'sql-runtime-error :code "22P02"
                                       :message (format nil "malformed array literal: \"~A\"" v)))))
                          (when (null dims)
                            (return-from %pg-normalize-insert-array-val "{}"))
                          (labels ((render-node (node depth-rem)
                                     (if (= depth-rem 0)
                                         (if (sql-null-p node)
                                             "NULL"
                                             (%pg-format-array-elem
                                              (%pg-json-pad-or-check-char
                                               (sql-to-text node) effective-mod bpchar-p pretty)))
                                         (%pg-format-array-values
                                          (mapcar (lambda (ch) (render-node ch (1- depth-rem)))
                                                  node)))))
                            (let ((formatted (render-node tree (length dims)))
                                  (emit-bounds (and has-bounds
                                                    (some (lambda (b) (/= (car b) 1)) bounds))))
                              (return-from %pg-normalize-insert-array-val
                                (if emit-bounds
                                    (with-output-to-string (out)
                                      (dolist (b bounds)
                                        (format out "[~D:~D]" (car b) (cdr b)))
                                      (write-char #\= out)
                                      (write-string formatted out))
                                    formatted)))))))))))
            (when (fboundp '%pg-cast-array)
              (multiple-value-bind (res handled) (%pg-cast-array v ct)
                (when handled
                  (return-from %pg-normalize-insert-array-val res)))))))))
  v)

(defun %pg-normalize-insert-array-row (tbl row idxs)
  "In PostgreSQL dialect, normalize array-literal values in ROW for columns IDXS
(or all columns of TBL when IDXS is :ALL)."
  (when (and (postgres-dialect-p) (fboundp '%pg-array-type-name-p))
    (let ((cols (asql-table-columns tbl)))
      (flet ((norm-col (i)
               (let* ((col (aref cols i))
                      (ct (colinfo-type col))
                      (ov (aref row i)))
                 (when (and (stringp ov) (stringp ct) (%pg-array-type-name-p ct))
                   (let ((nv (%pg-normalize-insert-array-val col ov)))
                     (unless (eq nv ov)
                       (setf (aref row i) nv)))))))
        (if (eq idxs :all)
            (dotimes (i (length cols))
              (norm-col i))
            (dolist (i idxs)
              (norm-col i))))))
  row)

(defun insert-candidate-rows (db stmt tbl idxs params)
  "Evaluate the VALUES / SELECT / DEFAULT VALUES source of STMT into the list of
proposed row vectors for TBL (column DEFAULTs applied, listed columns overwritten)."
  (when (stmt-insert-returning stmt)
    (validate-returning-subqueries (stmt-insert-returning stmt)
                                   (or (asql.sql::stmt-insert-alias stmt)
                                       (stmt-insert-table stmt))
                                   (table-col-name-vec tbl)
                                   db))
  (let* ((rows nil)
         (stmt-cols (stmt-insert-columns stmt))
         (has-sub (some #'%insert-col-subscript-p (stmt-insert-columns stmt)))
         (id-tkey (when (postgres-dialect-p) (%pg-identity-table-key db tbl)))
         (id-mask (when id-tkey (%pg-identity-col-mask db tbl id-tkey)))
         (overriding (let ((cur *current-insert-overriding*))
                       (when (and (consp cur) (eq (car cur) stmt))
                         (cdr cur))))
         (*current-insert-overriding* nil)
         (all-col-names (when id-mask
                          (map 'list #'colinfo-name (asql-table-columns tbl)))))
    (cond
      ((stmt-insert-default-values stmt)
       (let ((row (%make-insert-default-row tbl db params)))
         (when id-mask
           (dotimes (i (length id-mask))
             (when (aref id-mask i)
               (setf (aref row i) :default)))
           (setq row (funcall 'pg-identity-apply-defaults
                              db id-tkey all-col-names row overriding)))
         (%pg-normalize-insert-array-row tbl row :all)
         (compute-generated-columns tbl row db params)
         (return-from insert-candidate-rows (list row))))
      ((stmt-insert-rows stmt)
       (let ((srows (stmt-insert-rows stmt))
             (has-def-gen (%table-has-default-or-gen-p tbl))
             (allow-short-p (and (postgres-dialect-p)
                                 (null stmt-cols))))
         ;; Fast path: single-row literal/param VALUES into a table with no DEFAULT/generated/identity cols.
         (when (and (null (cdr srows)) (not has-def-gen) (not has-sub) (not id-mask))
           (let* ((rexprs (car srows))
                  (cols (asql-table-columns tbl))
                  (ncols (length cols)))
             (when (dolist (e rexprs t)
                     (unless (or (lit-expr-p e) (param-expr-p e)) (return nil)))
               (let ((row (make-array ncols :initial-element +sql-null+))
                     (nparams (if params (length params) 0))
                     (is idxs)
                     (es rexprs))
                 (do ()
                     ((null is))
                   (when (null es)
                     (if (and allow-short-p (not (null rexprs)))
                         (return)
                         (error 'sql-runtime-error :code "42601"
                                :message (format nil "INSERT has ~D values for ~D columns"
                                                 (length rexprs) (length idxs)))))
                   (let ((e (car es)))
                     (if (lit-expr-p e)
                         (let ((v (lit-expr-value e)))
                           (setf (aref row (car is)) (if (eq v :null) +sql-null+ v)))
                         (let ((idx (param-expr-index e)))
                           (cond ((null idx)
                                  (error 'sql-unsupported-error
                                         :message "positional ? parameters are not supported"))
                                 ((or (null params) (> idx nparams))
                                  (error 'sql-runtime-error :code "42P02"
                                         :message (format nil "no value supplied for parameter $~D" idx)))
                                 (t (setf (aref row (car is)) (aref params (1- idx))))))))
                   (setq is (cdr is) es (cdr es)))
                 (when es
                   (error 'sql-runtime-error :code "42601"
                          :message (format nil "INSERT has ~D values for ~D columns"
                                           (length rexprs) (length idxs))))
                 (%pg-normalize-insert-array-row tbl row idxs)
                 (return-from insert-candidate-rows (list row))))))
         (let ((ec (make-ectx :frame (make-rowframe :groups nil) :db db :params params))
               (first-len (length (car srows)))
               (tbl-cols (asql-table-columns tbl)))
           ;; When the table has identity columns, preflight arity and identity rules
           ;; against unevaluated VALUES expressions before evaluating any row or
           ;; advancing any sequence counter.
           (when id-mask
             (dolist (rexprs srows)
               (let ((nvals (length rexprs))
                     (nidxs (length idxs)))
                 (when (and allow-short-p (/= nvals first-len))
                   (error 'sql-runtime-error :code "42601"
                          :message "VALUES lists must all be the same length"))
                 (unless (if allow-short-p
                             (and (> nvals 0) (<= nvals nidxs))
                             (= nvals nidxs))
                   (error 'sql-runtime-error :code "42601"
                          :message (format nil "INSERT has ~D values for ~D columns"
                                           nvals nidxs))))
               (let ((row-cols nil)
                     (row-markers nil))
                 (do ((is idxs (cdr is))
                      (es rexprs (cdr es)))
                     ((or (null is) (null es)))
                   (push (colinfo-name (aref tbl-cols (car is))) row-cols)
                   (push (if (eq (car es) :default) :default :explicit) row-markers))
                 (funcall 'pg-identity-check-insert
                          db id-tkey (nreverse row-cols) overriding (nreverse row-markers)))))
           (dolist (rexprs srows)
             (let ((nvals (length rexprs))
                   (nidxs (length idxs)))
               (when (and allow-short-p (/= nvals first-len))
                 (error 'sql-runtime-error :code "42601"
                        :message "VALUES lists must all be the same length"))
               (unless (if allow-short-p
                           (and (> nvals 0) (<= nvals nidxs))
                           (= nvals nidxs))
                 (error 'sql-runtime-error :code "42601"
                        :message (format nil "INSERT has ~D values for ~D columns"
                                         nvals nidxs))))
             (let* ((has-default-kw (some (lambda (x) (eq x :default)) rexprs))
                    (vals (if has-default-kw
                              (mapcar (lambda (e)
                                        (if (eq e :default)
                                            :default
                                            (eval-expr e ec)))
                                      rexprs)
                              (eval-row-values rexprs ec)))
                    (row (if has-def-gen
                             (if has-sub
                                 ;; Preserve DEFAULT evaluation on subscripted target columns.
                                 (let ((p-idxs nil) (p-exprs nil))
                                   (do ((sc stmt-cols (cdr sc))
                                        (is idxs (cdr is))
                                        (es rexprs (cdr es)))
                                       ((or (null sc) (null is) (null es)))
                                     (unless (%insert-col-subscript-p (car sc))
                                       (push (car is) p-idxs)
                                       (push (car es) p-exprs)))
                                   (%make-insert-default-row tbl db params
                                                             (nreverse p-idxs)
                                                             (nreverse p-exprs)))
                                 (%make-insert-default-row tbl db params idxs rexprs))
                             (make-array (length tbl-cols)
                                         :initial-element +sql-null+))))
               (when id-mask
                 (dotimes (i (length id-mask))
                   (when (aref id-mask i)
                     (setf (aref row i) :default))))
               (if has-sub
                   (do ((sc stmt-cols (cdr sc))
                        (is idxs (cdr is))
                        (vs vals (cdr vs)))
                       ((or (null is) (null vs)))
                     (if (and sc (%insert-col-subscript-p (car sc)))
                         (let ((ci (car is)))
                           (setf (aref row ci)
                                 (%pg-apply-insert-subscript-target
                                  tbl ci (caddr (car sc)) (cadddr (car sc)) (aref row ci) (car vs) ec)))
                         (unless (eq (car vs) :default)
                           (setf (aref row (car is)) (car vs)))))
                   (do ((is idxs (cdr is))
                        (vs vals (cdr vs)))
                       ((or (null is) (null vs)))
                     (unless (eq (car vs) :default)
                       (setf (aref row (car is)) (car vs)))))
               (when id-mask
                 (setq row (funcall 'pg-identity-apply-defaults
                                    db id-tkey all-col-names row overriding)))
               (%pg-normalize-insert-array-row tbl row (if has-def-gen :all idxs))
               (when has-def-gen
                 (compute-generated-columns tbl row db params))
               (push row rows))))))
      ((stmt-insert-query stmt)
       (when id-mask
         (let* ((tbl-cols (asql-table-columns tbl))
                (sel-cols (mapcar (lambda (ci) (colinfo-name (aref tbl-cols ci))) idxs)))
           (funcall 'pg-identity-check-insert db id-tkey sel-cols overriding)))
       (multiple-value-bind (qcols qrows)
           (exec-select (stmt-insert-query stmt) db params nil)
         (unless (= (length qcols) (length idxs))
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "INSERT has ~D values for ~D columns"
                                   (length qcols) (length idxs))))
         (let ((has-def-gen (%table-has-default-or-gen-p tbl))
               (ec (when has-sub
                     (make-ectx :frame (make-rowframe :groups nil) :db db :params params)))
               (plain-idxs (when has-sub
                             (let ((acc nil))
                               (do ((sc stmt-cols (cdr sc))
                                    (is idxs (cdr is)))
                                   ((or (null sc) (null is)) (nreverse acc))
                                 (unless (%insert-col-subscript-p (car sc))
                                   (push (car is) acc)))))))
           (dolist (r qrows)
             (unless (= (length r) (length idxs))
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "INSERT has ~D values for ~D columns"
                                       (length r) (length idxs))))
             (let ((row (if has-sub
                            (%make-insert-default-row tbl db params plain-idxs :explicit)
                            (%make-insert-default-row tbl db params idxs :explicit))))
               (when id-mask
                 (dotimes (i (length id-mask))
                   (when (aref id-mask i)
                     (setf (aref row i) :default))))
               (if has-sub
                   (do ((sc stmt-cols (cdr sc))
                        (is idxs (cdr is))
                        (i 0 (1+ i)))
                       ((null is))
                     (if (and sc (%insert-col-subscript-p (car sc)))
                         (let ((ci (car is)))
                           (setf (aref row ci)
                                 (%pg-apply-insert-subscript-target
                                  tbl ci (caddr (car sc)) (cadddr (car sc)) (aref row ci) (aref r i) ec)))
                         (setf (aref row (car is)) (aref r i))))
                   (do ((is idxs (cdr is))
                        (i 0 (1+ i)))
                       ((null is))
                     (setf (aref row (car is)) (aref r i))))
               (when id-mask
                 (setq row (funcall 'pg-identity-apply-defaults
                                    db id-tkey all-col-names row overriding)))
               (%pg-normalize-insert-array-row tbl row (if has-def-gen :all idxs))
               (compute-generated-columns tbl row db params)
               (push row rows))))))
      (t (error 'sql-syntax-error :message "INSERT requires VALUES or SELECT")))
    (nreverse rows)))

(defun %pg-strip-catalog-prefix (name)
  "Strip a leading case-insensitive pg_catalog. prefix from NAME, preserving
the case of the remainder.  Other schema qualifiers are preserved verbatim."
  (when (stringp name)
    (let ((plen 11)) ; (length "pg_catalog.")
      (if (and (> (length name) plen)
               (string-equal name "pg_catalog." :end1 plen))
          (subseq name plen)
          name))))

(defun %pg-normalize-arbiter-collation (coll)
  "Normalize a collation name for PG ON CONFLICT arbiter matching.
Strips pg_catalog. prefix and maps DEFAULT to BINARY; preserves exact case."
  (when (and coll (stringp coll))
    (let ((s (%pg-strip-catalog-prefix coll)))
      (if (string-equal s "DEFAULT") "BINARY" s))))

(defun %pg-normalize-arbiter-opclass (opclass)
  "Normalize an operator class name for PG ON CONFLICT arbiter matching.
Strips pg_catalog. prefix while keeping other schema qualifiers and case."
  (when (and opclass (stringp opclass))
    (%pg-strip-catalog-prefix opclass)))

(defun %pg-arbiter-expr-equal-p (a b &optional a-quals b-quals)
  "Case-sensitive structural equality for PG ON CONFLICT arbiter expressions
and partial-index predicates.  A-QUALS and B-QUALS are lists of self-table
qualifier strings treated as equivalent to unqualified references for A and B
respectively.  Fails closed (returns NIL) on unknown or subquery AST nodes."
  (cond
    ((and (null a) (null b)) t)
    ((or (null a) (null b)) nil)
    ((stringp a) (and (stringp b) (string= a b)))
    ((characterp a) (and (characterp b) (char= a b)))
    ((numberp a) (and (numberp b) (eql a b)))
    ((symbolp a) (eq a b))
    ((consp a)
     (and (consp b)
          (%pg-arbiter-expr-equal-p (car a) (car b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (cdr a) (cdr b) a-quals b-quals)))
    ((vectorp a)
     (and (vectorp b)
          (not (stringp b))
          (= (length a) (length b))
          (dotimes (i (length a) t)
            (unless (%pg-arbiter-expr-equal-p (aref a i) (aref b i) a-quals b-quals)
              (return nil)))))
    ((not (eq (type-of a) (type-of b))) nil)
    ((lit-expr-p a)
     (and (eq (not (null (lit-expr-bool-p a)))
              (not (null (lit-expr-bool-p b))))
          (%pg-arbiter-expr-equal-p (lit-expr-value a) (lit-expr-value b) nil nil)))
    ((col-expr-p a)
     (let ((ta (let ((q (col-expr-table a)))
                 (if (and q a-quals (member q a-quals :test #'string=)) nil q)))
           (tb (let ((q (col-expr-table b)))
                 (if (and q b-quals (member q b-quals :test #'string=)) nil q))))
       (and (%pg-arbiter-expr-equal-p ta tb nil nil)
            (%pg-arbiter-expr-equal-p (col-expr-name a) (col-expr-name b) nil nil))))
    ((star-expr-p a)
     (let ((ta (let ((q (star-expr-table a)))
                 (if (and q a-quals (member q a-quals :test #'string=)) nil q)))
           (tb (let ((q (star-expr-table b)))
                 (if (and q b-quals (member q b-quals :test #'string=)) nil q))))
       (%pg-arbiter-expr-equal-p ta tb nil nil)))
    ((unary-expr-p a)
     (and (eq (unary-expr-op a) (unary-expr-op b))
          (%pg-arbiter-expr-equal-p (unary-expr-arg a) (unary-expr-arg b) a-quals b-quals)))
    ((binary-expr-p a)
     (and (eq (binary-expr-op a) (binary-expr-op b))
          (%pg-arbiter-expr-equal-p (binary-expr-left a) (binary-expr-left b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (binary-expr-right a) (binary-expr-right b) a-quals b-quals)))
    ((func-expr-p a)
     (and (%pg-arbiter-expr-equal-p (func-expr-name a) (func-expr-name b) nil nil)
          (eq (not (null (func-expr-distinct a)))
              (not (null (func-expr-distinct b))))
          (eq (not (null (func-expr-star a)))
              (not (null (func-expr-star b))))
          (null (func-expr-filter a)) (null (func-expr-filter b))
          (null (func-expr-over a)) (null (func-expr-over b))
          (null (func-expr-order-by a)) (null (func-expr-order-by b))
          (null (func-expr-within-group a)) (null (func-expr-within-group b))
          (%pg-arbiter-expr-equal-p (func-expr-args a) (func-expr-args b) a-quals b-quals)))
    ((case-expr-p a)
     (and (%pg-arbiter-expr-equal-p (case-expr-operand a) (case-expr-operand b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (case-expr-whens a) (case-expr-whens b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (case-expr-else a) (case-expr-else b) a-quals b-quals)))
    ((cast-expr-p a)
     (and (%pg-arbiter-expr-equal-p (cast-expr-arg a) (cast-expr-arg b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (cast-expr-type a) (cast-expr-type b) nil nil)))
    ((between-expr-p a)
     (and (eq (not (null (between-expr-not-p a)))
              (not (null (between-expr-not-p b))))
          (%pg-arbiter-expr-equal-p (between-expr-arg a) (between-expr-arg b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (between-expr-low a) (between-expr-low b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (between-expr-high a) (between-expr-high b) a-quals b-quals)))
    ((in-expr-p a)
     (and (eq (not (null (in-expr-not-p a)))
              (not (null (in-expr-not-p b))))
          (null (in-expr-query a))
          (null (in-expr-query b))
          (%pg-arbiter-expr-equal-p (in-expr-arg a) (in-expr-arg b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (in-expr-items a) (in-expr-items b) a-quals b-quals)))
    ((like-expr-p a)
     (and (eq (not (null (like-expr-not-p a)))
              (not (null (like-expr-not-p b))))
          (eq (not (null (like-expr-glob-p a)))
              (not (null (like-expr-glob-p b))))
          (eq (not (null (like-expr-ilike-p a)))
              (not (null (like-expr-ilike-p b))))
          (%pg-arbiter-expr-equal-p (like-expr-arg a) (like-expr-arg b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (like-expr-pattern a) (like-expr-pattern b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (like-expr-escape a) (like-expr-escape b) a-quals b-quals)))
    ((match-expr-p a)
     (and (%pg-arbiter-expr-equal-p (match-expr-left a) (match-expr-left b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (match-expr-right a) (match-expr-right b) a-quals b-quals)))
    ((is-null-expr-p a)
     (and (eq (not (null (is-null-expr-not-p a)))
              (not (null (is-null-expr-not-p b))))
          (%pg-arbiter-expr-equal-p (is-null-expr-arg a) (is-null-expr-arg b) a-quals b-quals)))
    ((is-distinct-expr-p a)
     (and (eq (not (null (is-distinct-expr-not-p a)))
              (not (null (is-distinct-expr-not-p b))))
          (%pg-arbiter-expr-equal-p (is-distinct-expr-left a) (is-distinct-expr-left b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (is-distinct-expr-right a) (is-distinct-expr-right b) a-quals b-quals)))
    ((row-expr-p a)
     (%pg-arbiter-expr-equal-p (row-expr-items a) (row-expr-items b) a-quals b-quals))
    ((collate-expr-p a)
     (and (%pg-arbiter-expr-equal-p (collate-expr-arg a) (collate-expr-arg b) a-quals b-quals)
          (%pg-arbiter-expr-equal-p (%pg-normalize-arbiter-collation (collate-expr-collation a))
                                    (%pg-normalize-arbiter-collation (collate-expr-collation b))
                                    nil nil)))
    ((param-expr-p a)
     (eql (param-expr-index a) (param-expr-index b)))
    (t nil)))

(defconstant +pg-max-safe-implication-int+ 9007199254740992
  "2^53: largest integer magnitude exactly representable in IEEE-754 double.")

(defun %pg-arbiter-proper-list-p (lst)
  "Return T when LST is a finite, proper (non-dotted, non-cyclic) list."
  (loop for slow = lst then (cdr slow)
        for fast = (and (consp lst) (cdr lst))
              then (and (consp fast) (consp (cdr fast)) (cddr fast))
        while slow
        do (unless (consp slow) (return nil))
           (when (and fast (eq slow fast)) (return nil))
        finally (return t)))

(defun %pg-proper-plist-p (lst)
  "Return T when LST is a finite, proper (non-dotted, non-cyclic) plist with
symbol keys and even length."
  (loop for cur = lst then (cddr cur)
        for fast = (and (consp lst) (consp (cdr lst)) (cddr lst))
              then (and (consp fast) (consp (cdr fast))
                        (let ((n1 (cddr fast)))
                          (and (consp n1) (consp (cdr n1)) (cddr n1))))
        while cur
        do (unless (and (consp cur) (consp (cdr cur)) (symbolp (car cur)))
             (return nil))
           (when (and fast (eq cur fast))
             (return nil))
        finally (return t)))

(defun %pg-default-btree-opclass (type-name)
  "Return the default PostgreSQL btree operator class for declared column
TYPE-NAME, or NIL when unknown (fail closed)."
  (when (and type-name (stringp type-name))
    (let* ((s (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) type-name)))
           (paren (position #\( s))
           (base (if paren
                     (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s 0 paren))
                     s)))
      (cond
        ((member base '("int2" "smallint" "smallserial") :test #'string=) "int2_ops")
        ((member base '("int4" "int" "integer" "serial") :test #'string=) "int4_ops")
        ((member base '("int8" "bigint" "bigserial") :test #'string=) "int8_ops")
        ((member base '("text" "varchar" "character varying")
                 :test #'string=) "text_ops")
        ((member base '("char" "character" "bpchar")
                 :test #'string=) "bpchar_ops")
        ((member base '("float4" "real") :test #'string=) "float4_ops")
        ((member base '("float8" "double precision") :test #'string=) "float8_ops")
        ((member base '("numeric" "decimal") :test #'string=) "numeric_ops")
        ((member base '("bool" "boolean") :test #'string=) "bool_ops")
        ((string= base "date") "date_ops")
        ((member base '("timestamp" "timestamp without time zone") :test #'string=)
         "timestamp_ops")
        ((member base '("timestamptz" "timestamp with time zone") :test #'string=)
         "timestamptz_ops")
        (t nil)))))

(defun %pg-numeric-literal-value (expr)
  "Return (VALUES INT T) if EXPR is a finite non-boolean exact integer literal
within +/- 2^53 (allowing unary :NEG/:PLUS wrappers), else (VALUES NIL NIL).
Rejects floats, ratios, huge integers, booleans, and non-numeric literals so
IEEE-754 double rounding cannot cause unsound implications."
  (cond
    ((and (lit-expr-p expr)
          (not (lit-expr-bool-p expr))
          (integerp (lit-expr-value expr)))
     (let ((n (lit-expr-value expr)))
       (if (<= (abs n) +pg-max-safe-implication-int+)
           (values n t)
           (values nil nil))))
    ((and (unary-expr-p expr) (eq (unary-expr-op expr) :neg))
     (multiple-value-bind (n ok) (%pg-numeric-literal-value (unary-expr-arg expr))
       (if (and ok (<= (abs (- n)) +pg-max-safe-implication-int+))
           (values (- n) t)
           (values nil nil))))
    ((and (unary-expr-p expr) (eq (unary-expr-op expr) :plus))
     (%pg-numeric-literal-value (unary-expr-arg expr)))
    (t (values nil nil))))

(defun %pg-extract-numeric-cmp (expr)
  "Normalize EXPR of form (expr op const) or (const op expr) into
(VALUES NORM-OP LHS-EXPR RATIONAL-CONST), or NIL if not a numeric comparison."
  (when (binary-expr-p expr)
    (let ((op (binary-expr-op expr)))
      (when (member op '(:eq :ne :lt :le :gt :ge))
        (let ((l (binary-expr-left expr))
              (r (binary-expr-right expr)))
          (multiple-value-bind (rv rok) (%pg-numeric-literal-value r)
            (if rok
                (values op l rv)
                (multiple-value-bind (lv lok) (%pg-numeric-literal-value l)
                  (when lok
                    (values (case op
                              (:eq :eq) (:ne :ne)
                              (:lt :gt) (:le :ge)
                              (:gt :lt) (:ge :le))
                            r lv))))))))))

(defun %pg-atomic-cmp-implies-p (target-where idx-pred target-quals idx-quals)
  "Conservative implication check for two atomic numeric comparisons over
structurally identical expressions."
  (multiple-value-bind (w-op w-lhs w-val) (%pg-extract-numeric-cmp target-where)
    (when w-op
      (multiple-value-bind (p-op p-lhs p-val) (%pg-extract-numeric-cmp idx-pred)
        (when (and p-op
                   (%pg-arbiter-expr-equal-p w-lhs p-lhs target-quals idx-quals))
          (case w-op
            (:eq (case p-op
                   (:eq (= w-val p-val))
                   (:ne (/= w-val p-val))
                   (:gt (> w-val p-val))
                   (:ge (>= w-val p-val))
                   (:lt (< w-val p-val))
                   (:le (<= w-val p-val))
                   (t nil)))
            (:gt (case p-op
                   ((:gt :ge :ne) (>= w-val p-val))
                   (t nil)))
            (:ge (case p-op
                   (:ge (>= w-val p-val))
                   ((:gt :ne) (> w-val p-val))
                   (t nil)))
            (:lt (case p-op
                   ((:lt :le :ne) (<= w-val p-val))
                   (t nil)))
            (:le (case p-op
                   (:le (<= w-val p-val))
                   ((:lt :ne) (< w-val p-val))
                   (t nil)))
            (:ne (case p-op
                   (:ne (= w-val p-val))
                   (t nil)))
            (t nil)))))))

(defun %pg-predicate-implies-p (target-where idx-pred target-quals idx-quals)
  "Return T when TARGET-WHERE provably implies IDX-PRED under SQL truth
(non-NULL, non-FALSE) semantics.  Always fails closed (NIL) when unsure."
  (cond
    ((null idx-pred) t)
    ((null target-where) nil)
    ((%pg-arbiter-expr-equal-p target-where idx-pred target-quals idx-quals) t)
    ((and (binary-expr-p idx-pred) (eq (binary-expr-op idx-pred) :and))
     (and (%pg-predicate-implies-p target-where (binary-expr-left idx-pred) target-quals idx-quals)
          (%pg-predicate-implies-p target-where (binary-expr-right idx-pred) target-quals idx-quals)))
    ((and (binary-expr-p target-where) (eq (binary-expr-op target-where) :and))
     (or (%pg-predicate-implies-p (binary-expr-left target-where) idx-pred target-quals idx-quals)
         (%pg-predicate-implies-p (binary-expr-right target-where) idx-pred target-quals idx-quals)))
    ((and (binary-expr-p target-where) (eq (binary-expr-op target-where) :or))
     (and (%pg-predicate-implies-p (binary-expr-left target-where) idx-pred target-quals idx-quals)
          (%pg-predicate-implies-p (binary-expr-right target-where) idx-pred target-quals idx-quals)))
    ((and (binary-expr-p idx-pred) (eq (binary-expr-op idx-pred) :or))
     (or (%pg-predicate-implies-p target-where (binary-expr-left idx-pred) target-quals idx-quals)
         (%pg-predicate-implies-p target-where (binary-expr-right idx-pred) target-quals idx-quals)))
    ((%pg-atomic-cmp-implies-p target-where idx-pred target-quals idx-quals) t)
    (t nil)))

(defun %pg-validate-arbiter-expr-cols (expr cnames valid-quals)
  "Reject invalid table qualifiers (42P01) and unknown columns (42703) in EXPR."
  (when expr
    (walk-expr (lambda (e)
                 (cond
                   ((col-expr-p e)
                    (let ((q (col-expr-table e))
                          (nm (col-expr-name e)))
                      (when (and q
                                 (not (and valid-quals
                                           (member q valid-quals :test #'string=))))
                        (error 'sql-runtime-error :code "42P01"
                               :message (format nil "invalid reference to FROM-clause entry for table \"~A\"" q)))
                      (unless (member nm cnames :test #'string=)
                        (error 'sql-runtime-error :code "42703"
                               :message (format nil "no such column: ~A" nm)))))
                   ((star-expr-p e)
                    (let ((q (star-expr-table e)))
                      (when (and q
                                 (not (and valid-quals
                                           (member q valid-quals :test #'string=))))
                        (error 'sql-runtime-error :code "42P01"
                               :message (format nil "invalid reference to FROM-clause entry for table \"~A\"" q)))))))
               expr)))

(defun %pg-valid-arbiter-elem-p (elem)
  "Return T when ELEM is a proper finite (:expr EXPR :collation C :opclass O) plist
with non-NIL :expr and NIL-or-string :collation and :opclass."
  (and (%pg-proper-plist-p elem)
       (not (null (getf elem :expr)))
       (let ((coll (getf elem :collation))
             (op (getf elem :opclass)))
         (and (or (null coll) (stringp coll))
              (or (null op) (stringp op))))))

(defun %pg-index-effective-keys (ix tbl)
  "Return list of (:expr EXPR :collation NORM-COLL :opclass NORM-OP) for each
key position of index IX on TBL, or NIL if the index metadata is invalid/inconsistent."
  (let* ((cols (asql-table-columns tbl))
         (cnames (table-col-names tbl))
         (base-name (base-table-name (asql-table-name tbl)))
         (kexprs (asql-index-key-exprs ix))
         (kcols (asql-index-columns ix))
         (kcolls (asql-index-key-colls ix))
         (kops (asql-index-key-opclasses ix))
         (nkeys (if kexprs (length kexprs) (length kcols))))
    (when (or (= nkeys 0)
              (and kcolls (/= (length kcolls) nkeys))
              (and kops (/= (length kops) nkeys)))
      (return-from %pg-index-effective-keys nil))
    (let ((out nil))
      (if kexprs
          (loop for e in kexprs
                for i from 0
                do (let* ((expr e)
                          (slot-coll (%pg-normalize-arbiter-collation (nth i kcolls)))
                          (expr-coll nil)
                          (op (%pg-normalize-arbiter-opclass (nth i kops))))
                     (when (collate-expr-p expr)
                       (setq expr-coll (%pg-normalize-arbiter-collation (collate-expr-collation expr))
                             expr (collate-expr-arg expr)))
                     ;; Fail closed on inconsistent collation metadata
                     (when (and slot-coll expr-coll (not (string= slot-coll expr-coll)))
                       (return-from %pg-index-effective-keys nil))
                     (let* ((col-pos (when (and (col-expr-p expr)
                                                (or (null (col-expr-table expr))
                                                    (string= (col-expr-table expr) base-name)))
                                       (position (col-expr-name expr) cnames :test #'string=)))
                            (coll (or slot-coll expr-coll
                                      (when col-pos
                                        (%pg-normalize-arbiter-collation
                                         (or (colinfo-collation (aref cols col-pos)) "BINARY")))
                                      "BINARY"))
                            (eff-op (or op
                                        (when col-pos
                                          (%pg-default-btree-opclass
                                           (colinfo-type (aref cols col-pos)))))))
                       (push (list :expr expr :collation coll :opclass eff-op) out))))
          (loop for cn in kcols
                for i from 0
                do (let ((pos (position cn cnames :test #'string=)))
                     (unless pos (return-from %pg-index-effective-keys nil))
                     (let ((coll (or (%pg-normalize-arbiter-collation (nth i kcolls))
                                     (%pg-normalize-arbiter-collation
                                      (or (colinfo-collation (aref cols pos)) "BINARY"))))
                           (op (or (%pg-normalize-arbiter-opclass (nth i kops))
                                   (%pg-default-btree-opclass
                                    (colinfo-type (aref cols pos))))))
                       (push (list :expr (make-col-expr :name cn) :collation coll :opclass op) out)))))
      (nreverse out))))

(defun %pg-constraint-effective-keys (tbl cs)
  "Return effective key descriptors for table UNIQUE/PRIMARY KEY column index list CS."
  (let ((cols (asql-table-columns tbl))
        (cnames (table-col-names tbl)))
    (mapcar (lambda (ci)
              (let ((cinfo (aref cols ci)))
                (list :expr (make-col-expr :name (nth ci cnames))
                      :collation (%pg-normalize-arbiter-collation
                                  (or (colinfo-collation cinfo) "BINARY"))
                      :opclass (%pg-default-btree-opclass (colinfo-type cinfo)))))
            cs)))

(defun %pg-arbiter-elem-matches-key-p (elem key idx-quals)
  "Return T if arbiter element ELEM matches single index key descriptor KEY.
Omitted :collation / :opclass in ELEM match any index collation / opclass;
explicit specifiers must match KEY jointly (never cross-matching across keys)."
  (let ((e-expr (getf elem :expr))
        (e-coll (%pg-normalize-arbiter-collation (getf elem :collation)))
        (e-op (%pg-normalize-arbiter-opclass (getf elem :opclass)))
        (k-expr (getf key :expr))
        (k-coll (getf key :collation))
        (k-op (getf key :opclass)))
    (and (%pg-arbiter-expr-equal-p e-expr k-expr nil idx-quals)
         (or (null e-coll)
             (and (not (null k-coll)) (string= e-coll k-coll)))
         (or (null e-op)
             (and (not (null k-op)) (string= e-op k-op))))))

(defun %pg-arbiter-matches-keys-p (elems keys idx-quals)
  "Order-independent, duplicate-tolerant bidirectional coverage check:
every arbiter element in ELEMS must match some key in KEYS, and every key
in KEYS must be matched by some element in ELEMS."
  (and elems keys
       (every (lambda (el)
                (some (lambda (k) (%pg-arbiter-elem-matches-key-p el k idx-quals)) keys))
              elems)
       (every (lambda (k)
                (some (lambda (el) (%pg-arbiter-elem-matches-key-p el k idx-quals)) elems))
              keys)))

(defun %pg-infer-arbiter-spec (tbl elems twhere db alias)
  "Match PG ON CONFLICT arbiter specification (ELEMS, TWHERE) against TBL's
unique constraints and cataloged unique indexes.  Returns
(:ARBITER :CONSTRAINTS CS-LIST :INDEXES IX-LIST) or signals 42P10."
  (let* ((cnames (table-col-names tbl))
         (base-name (base-table-name (asql-table-name tbl)))
         (eff-alias (or alias base-name))
         (target-quals (when eff-alias (list eff-alias)))
         (idx-quals (when base-name (list base-name)))
         (matched-constraints nil)
         (matched-indexes nil))
    (dolist (el elems)
      (unless (%pg-valid-arbiter-elem-p el)
        (error 'sql-runtime-error :code "42P10"
               :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
      (%pg-validate-arbiter-expr-cols (getf el :expr) cnames nil))
    (when twhere
      (%pg-validate-arbiter-expr-cols twhere cnames target-quals))
    ;; Constraints are always non-partial, so any TWHERE is trivially implied.
    (dolist (cs (unique-constraint-columns tbl))
      (when (%pg-arbiter-matches-keys-p elems (%pg-constraint-effective-keys tbl cs) idx-quals)
        (push (sort (copy-list cs) #'<) matched-constraints)))
    (when db
      (dolist (ix (table-indexes db tbl))
        (when (and (asql-index-unique ix)
                   (%pg-predicate-implies-p twhere (asql-index-predicate ix)
                                            target-quals idx-quals))
          (let ((keys (%pg-index-effective-keys ix tbl)))
            (when (and keys (%pg-arbiter-matches-keys-p elems keys idx-quals))
              (push ix matched-indexes))))))
    (unless (or matched-constraints matched-indexes)
      (error 'sql-runtime-error :code "42P10"
             :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
    (list :arbiter
          :constraints (nreverse matched-constraints)
          :indexes (nreverse matched-indexes))))

(defun %pg-constraint-col-idxs (tbl kind payload)
  "Resolve a :PRIMARY-KEY or :UNIQUE constraint PAYLOAD on TBL to a sorted list
of column indexes, or NIL if the payload cannot be mapped to columns."
  (let ((cols (asql-table-columns tbl))
        (cnames (table-col-names tbl)))
    (cond
      ((eq kind :primary-key)
       (cond
         ((and (consp payload) (every #'stringp payload))
          (let ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) payload)))
            (when (every #'integerp idxs)
              (sort idxs #'<))))
         (t
          (let ((pk nil))
            (dotimes (i (length cols))
              (when (colinfo-primary-key (aref cols i))
                (push i pk)))
            (when pk (sort pk #'<))))))
      ((eq kind :unique)
       (cond
         ((and (consp payload) (eq (car payload) :col-unique) (integerp (cdr payload)))
          (let ((idx (cdr payload)))
            (when (and (>= idx 0) (< idx (length cols)))
              (list idx))))
         ((and (consp payload) (every #'stringp payload))
          (let ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) payload)))
            (when (every #'integerp idxs)
              (sort idxs #'<))))
         (t nil)))
      (t nil))))

(defun %pg-resolve-constraint-target (tbl cname db)
  "Resolve PG ON CONFLICT ON CONSTRAINT CNAME against TBL's named and default
constraints (matching PG's pg_constraint catalog; standalone CREATE UNIQUE INDEX
names are NOT accepted and raise 42704).  Returns
(:ARBITER :CONSTRAINTS CS-LIST :INDEXES NIL :NND-CONSTRAINTS NND-LIST :EXPLICIT-NND T),
signals 42809 for constraints without an associated unique index (CHECK/FK;
EXCLUDE constraints are outside the supported catalog), or 42704 when no
matching constraint exists on TBL."
  (let ((entry (and db
                    (or (and (fboundp '%lookup-table-constraint)
                             (funcall '%lookup-table-constraint db tbl cname))
                        (and (fboundp '%find-default-constraint)
                             (funcall '%find-default-constraint db tbl cname))
                        (and (fboundp '%find-unnamed-table-level-default-constraint)
                             (funcall '%find-unnamed-table-level-default-constraint db tbl cname))))))
    (when entry
      (let ((kind (second entry))
            (payload (third entry)))
        (unless (member kind '(:primary-key :unique) :test #'eq)
          (error 'sql-runtime-error :code "42809"
                 :message "constraint in ON CONFLICT clause has no associated index"))
        (let ((idxs (%pg-constraint-col-idxs tbl kind payload)))
          (unless idxs
            (error 'sql-runtime-error :code "42809"
                   :message "constraint in ON CONFLICT clause has no associated index"))
          (let ((is-nnd (and (eq kind :unique)
                             (fboundp '%unique-nnd-p)
                             (funcall '%unique-nnd-p db tbl payload))))
            (return-from %pg-resolve-constraint-target
              (list :arbiter
                    :constraints (list idxs)
                    :indexes nil
                    :nnd-constraints (when is-nnd (list idxs))
                    :explicit-nnd t))))))
    (error 'sql-runtime-error :code "42704"
           :message (format nil "constraint \"~A\" for table \"~A\" does not exist"
                            cname (base-table-name (asql-table-name tbl))))))

(defun resolve-upsert-target (tbl target &optional db action alias)
  "Conflict target specification of an ON CONFLICT clause:
  - :ANY when the target was omitted (refused with 42601 in PG DO UPDATE);
  - in PostgreSQL dialect, (:ARBITER :CONSTRAINTS CS-LIST :INDEXES IX-LIST ...)
    holding the exact matched PK/UNIQUE constraints and cataloged unique indexes
    (42P10 when none matches; 42704 / 42809 for (:CONSTRAINT name), which also
    carries :EXPLICIT-NND T and :NND-CONSTRAINTS to preserve exact constraint
    NULLS NOT DISTINCT identity);
  - in SQLite dialect, the sorted column indexes of the matching PRIMARY KEY /
    UNIQUE constraint or non-expression non-partial UNIQUE index (42601 when none)."
  (if (eq target :any)
      (progn
        (when (and (eq action :update) (postgres-dialect-p))
          (error 'sql-runtime-error :code "42601"
                 :message "ON CONFLICT DO UPDATE requires inference specification or constraint name"))
        :any)
      (progn
        (when (null target)
          (error 'sql-runtime-error :code "42601"
                 :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
        (when (and (consp target) (eq (car target) :constraint))
          (unless (postgres-dialect-p)
            (error 'sql-runtime-error :code "42601"
                   :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
          (unless (and (consp (cdr target))
                       (null (cddr target))
                       (stringp (second target)))
            (error 'sql-runtime-error :code "42P10"
                   :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
          (return-from resolve-upsert-target
            (%pg-resolve-constraint-target tbl (second target) db)))
        (when (and (consp target) (eq (car target) :target-elems))
          (unless (postgres-dialect-p)
            (error 'sql-runtime-error :code "42601"
                   :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
          (unless (%pg-proper-plist-p target)
            (error 'sql-runtime-error :code "42P10"
                   :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
          (let ((elems (getf target :target-elems))
                (twhere (getf target :where)))
            (when (null elems)
              (error 'sql-runtime-error :code "42601"
                     :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
            (unless (%pg-arbiter-proper-list-p elems)
              (error 'sql-runtime-error :code "42P10"
                     :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
            (return-from resolve-upsert-target
              (%pg-infer-arbiter-spec tbl elems twhere db alias))))
        (let ((cnames (table-col-names tbl))
              (idxs nil))
          (dolist (cname target)
            (let ((idx (position cname cnames :test #'string=)))
              (unless idx
                (error 'sql-runtime-error :code "42703"
                       :message (format nil "no such column: ~A" cname)))
              (push idx idxs)))
          (when (postgres-dialect-p)
            (let ((elems (mapcar (lambda (cn)
                                   (list :expr (make-col-expr :name cn)
                                         :collation nil
                                         :opclass nil))
                                 target)))
              (return-from resolve-upsert-target
                (%pg-infer-arbiter-spec tbl elems nil db alias))))
          (setq idxs (sort (remove-duplicates idxs) #'<))
          (unless (or (some (lambda (cs) (equal (sort (copy-list cs) #'<) idxs))
                            (unique-constraint-columns tbl))
                      (and db
                           (some (lambda (ix)
                                   (and (asql-index-unique ix)
                                        (null (asql-index-predicate ix))
                                        (null (asql-index-key-exprs ix))
                                        (let ((ixidxs (mapcar (lambda (cn)
                                                                (position cn cnames :test #'string=))
                                                              (asql-index-columns ix))))
                                          (and (every #'identity ixidxs)
                                               (equal (sort (remove-duplicates ixidxs) #'<) idxs)))))
                                 (table-indexes db tbl))))
            (error 'sql-runtime-error :code "42601"
                   :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
          idxs))))

(defun row-unique-index-conflict (tbl row others db params &optional tcols)
  "First existing row of OTHERS colliding with ROW on a UNIQUE index of TBL.
TCOLS may be :ANY / NIL (all unique indexes), an (:ARBITER :CONSTRAINTS ...
:INDEXES ...) spec returned by RESOLVE-UPSERT-TARGET (checks only those exact
inferred unique indexes), or a sorted column index list (checks matching plain
non-partial unique indexes)."
  (when db
    (if (and (consp tcols) (eq (car tcols) :arbiter))
        (dolist (ix (getf (cdr tcols) :indexes) nil)
          (when (and (asql-index-unique ix)
                     (index-predicate-matches-p ix tbl row db params))
            (let ((k (index-eval-key-tuple ix tbl row db params)))
              (unless (eq k :null)
                (dolist (r others)
                  (when (and (not (eq r row))
                             (index-predicate-matches-p ix tbl r db params)
                             (equal k (index-eval-key-tuple ix tbl r db params)))
                    (return-from row-unique-index-conflict r)))))))
        (let ((cnames (when (listp tcols) (table-col-names tbl))))
          (dolist (ix (table-indexes db tbl) nil)
            (when (and (asql-index-unique ix)
                       (or (not (listp tcols))
                           (and (null (asql-index-predicate ix))
                                (null (asql-index-key-exprs ix))
                                (let ((ixidxs (mapcar (lambda (cn)
                                                        (position cn cnames :test #'string=))
                                                      (asql-index-columns ix))))
                                  (and (every #'identity ixidxs)
                                       (equal (sort (remove-duplicates ixidxs) #'<) tcols)))))
                       (index-predicate-matches-p ix tbl row db params))
              (let ((k (index-eval-key-tuple ix tbl row db params)))
                (unless (eq k :null)
                  (dolist (r others)
                    (when (and (not (eq r row))
                               (index-predicate-matches-p ix tbl r db params)
                               (equal k (index-eval-key-tuple ix tbl r db params)))
                      (return-from row-unique-index-conflict r)))))))))))

(defstruct ins-state
  db tbl name alias cnames params or-clause upsert-action target-cols sets uwhere
  (upsert-clauses nil)
  (affected-rows nil)
  ret-plan rows tail tally (ret-rows nil))

(defun record-returning-row (st row)
  "Remember the RETURNING projection of the post-statement ROW."
  (let ((plan (ins-state-ret-plan st)))
    (when plan
      (push (returning-eval plan (ins-state-alias st) (ins-state-cnames st) row
                            (ins-state-db st) (ins-state-params st))
            (ins-state-ret-rows st))))
  (values))

(defun insert-install-row (st row)
  "Append ROW to the state's current row list, count it and record RETURNING.
Fires the BEFORE/AFTER INSERT triggers of the target table; a BEFORE trigger
raising RAISE(IGNORE) skips the row."
  (let* ((tbl (ins-state-tbl st))
         (db (ins-state-db st))
         (tkey (asql-table-name tbl)))
    (when (eq (fire-trigger-phase db tkey :before :insert nil
                                  (ins-state-params st) nil row)
              :ignore)
      (return-from insert-install-row :ignored))
    (let ((tail (ins-state-tail st)))
      (if tail
          (let ((cell (list row)))
            (setf (cdr tail) cell
                  (ins-state-tail st) cell))
          (setf (ins-state-rows st) (list row)
                (ins-state-tail st) (ins-state-rows st))))
    (incf (ins-state-tally st))
    (when (ins-state-affected-rows st)
      (setf (gethash row (ins-state-affected-rows st)) t))
    (%record-inserted-rowid db tbl row 1 (length (ins-state-rows st)))
    (record-returning-row st row)
    (fire-trigger-phase db tkey :after :insert nil (ins-state-params st) nil row)
    nil))

(defun insert-replace-row (st cand)
  "INSERT OR REPLACE one row: delete every row conflicting on any PRIMARY KEY /
UNIQUE constraint, then insert the replacement (SQLite REPLACE semantics)."
  (db-mark-dirty-structural (ins-state-db st) t)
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
               (tkey (asql-table-name tbl))
               (recursive (asql-db-recursive-triggers db))
               (post (let ((acc nil))
                       (dolist (r (ins-state-rows st) (nreverse acc))
                         (unless (member r dead :test #'eq) (push r acc))))))
          ;; SQLite fires DELETE triggers for REPLACE's implicit deletes only
          ;; when recursive_triggers is enabled
          (when recursive
            (dolist (r dead)
              (fire-trigger-phase db tkey :before :delete nil params r nil)))
          ;; the conflicting rows are really deleted: a child row still pointing
          ;; at one of their keys refuses the REPLACE (SQLSTATE 23503)
          (fk-enforce-parent-change db (ins-state-name st) (ins-state-rows st) post)
          (setf (ins-state-rows st) post
                (ins-state-tail st) (last post))
          (when recursive
            (dolist (r dead)
              (fire-trigger-phase db tkey :after :delete nil params r nil))))))
    ;; after deleting every conflicting row no uniqueness conflict may remain
    (signal-violation (row-unique-violation tbl row (ins-state-rows st) db params))
    (insert-install-row st row)))

(defun %check-pg-excluded-ambiguity (alias sets where)
  "In PostgreSQL dialect, reject referencing excluded.<col> in ON CONFLICT DO
UPDATE SET/WHERE when the target table's base name/alias is \"excluded\"."
  (when (postgres-dialect-p)
    (let* ((dot (position #\. alias :from-end t))
           (base (if dot (subseq alias (1+ dot)) alias)))
      (when (string-equal base "excluded")
        (flet ((expr-refs-excluded-p (expr)
                 (when expr
                   (walk-expr (lambda (e)
                                (when (and (col-expr-p e)
                                           (col-expr-table e)
                                           (string-equal (col-expr-table e) "excluded"))
                                  (error 'sql-runtime-error :code "42P09"
                                         :message "table reference \"excluded\" is ambiguous")))
                              expr))))
          (expr-refs-excluded-p where)
          (dolist (s sets)
            (let ((e (%assignment-entry-expr s)))
              (when e
                (expr-refs-excluded-p e)))))))))

(defun upsert-do-update (st cand existing &optional (sets nil sets-p) (uwhere nil uwhere-p))
  "ON CONFLICT DO UPDATE: rewrite the conflicting row EXISTING from CAND."
  (let* ((tbl (ins-state-tbl st))
         (db (ins-state-db st))
         (params (ins-state-params st))
         (cnames (ins-state-cnames st))
         (alias (ins-state-alias st))
         (rows (ins-state-rows st))
         (eff-sets (if sets-p sets (ins-state-sets st)))
         (eff-where (if uwhere-p uwhere (ins-state-uwhere st)))
         (affected (ins-state-affected-rows st))
         (ec (make-ectx :frame (row->frame (list (cons alias cnames)) existing)
                        :outers nil :db db :params params
                        :excluded (make-colgroup :alias "excluded" :names cnames
                                                 :values cand))))
    ;; PostgreSQL rejects updating the same target row (or a row inserted by
    ;; the same command) twice in one INSERT ... ON CONFLICT DO UPDATE, checked
    ;; before the DO UPDATE WHERE predicate.
    (when (and affected (gethash existing affected))
      (error 'sql-runtime-error :code "21000"
             :message "ON CONFLICT DO UPDATE command cannot affect row a second time"))
    ;; the WHERE and every SET expression read the *existing* row (the SETs are
    ;; all evaluated against the pre-update row); the proposed row is visible as
    ;; excluded.<col>
    (if (and eff-where (not (sql-truthy-p (eval-expr eff-where ec))))
        nil
        (let* ((nr (vec-copy existing))
               (others (remove existing rows :test #'eq))
               (tkey (asql-table-name tbl))
               (setcols (%resolved-set-column-names tbl eff-sets)))
          (%apply-update-assignments tbl nr eff-sets ec db params)
          (compute-generated-columns tbl nr db params)
          (signal-violation (row-violation tbl nr others db params))
          (unless (eq (fire-trigger-phase db tkey :before :update setcols params
                                          existing nr)
                      :ignore)
            (let ((post (substitute nr existing rows :test #'eq)))
              (setf (asql-table-rows tbl) post)
              (clear-table-row-caches tbl)
              (fk-enforce-parent-change db (ins-state-name st) rows post params
                                        :update (list (cons existing nr)))
              (let ((after (asql-table-rows tbl)))
                (setf (ins-state-rows st) after
                      (ins-state-tail st) (last after))))
            (when affected
              (setf (gethash nr affected) t))
            (incf (ins-state-tally st))
            (record-returning-row st nr)
            (fire-trigger-phase db tkey :after :update setcols params
                                existing nr))
          nil))))

(defun %pg-unique-nnd-col-sets (db tbl)
  "Return sorted column-index lists for active UNIQUE NULLS NOT DISTINCT
constraints on TBL in PG dialect, or NIL."
  (when (and db tbl (postgres-dialect-p) (fboundp '%unique-nnd-entries))
    (let ((entries (funcall '%unique-nnd-entries db tbl)))
      (when entries
        (let ((cnames (table-col-names tbl))
              (out nil))
          (dolist (uc entries (nreverse out))
            (let ((idxs (mapcar (lambda (cn) (position cn cnames :test #'string=)) uc)))
              (when (every #'integerp idxs)
                (push (sort idxs #'<) out)))))))))

(defun %pg-row-conflict-on-cols-nnd (tbl row others cols)
  "First row of OTHERS colliding with ROW on NND unique key columns COLS.
Unlike ROW-CONFLICT-ON-COLS, NULL values compare equal to NULL values."
  (let* ((cv (asql-table-columns tbl))
         (colls (mapcar (lambda (ci) (colinfo-collation (aref cv ci))) cols)))
    (flet ((nnd-key (r)
             (mapcar (lambda (ci coll)
                       (let ((v (aref r ci)))
                         (if (sql-null-p v) :sql-null (sql-collate-key v coll))))
                     cols colls)))
      (let ((rk (nnd-key row)))
        (dolist (r others nil)
          (when (equal rk (nnd-key r))
            (return-from %pg-row-conflict-on-cols-nnd r)))))))

(defun %find-upsert-conflict (tbl cand rows db params tcols)
  "First existing row of ROWS colliding with CAND on conflict target TCOLS.
When TCOLS is an :ARBITER carrying :EXPLICIT-NND T (from ON CONFLICT ON
CONSTRAINT), honors that exact constraint's :NND-CONSTRAINTS instead of
table-wide column-set NND lookup."
  (let* ((explicit-nnd-p (and (consp tcols)
                              (eq (car tcols) :arbiter)
                              (getf (cdr tcols) :explicit-nnd)))
         (nnd-sets (if explicit-nnd-p
                       (getf (cdr tcols) :nnd-constraints)
                       (%pg-unique-nnd-col-sets db tbl))))
    (flet ((check-cs (cs)
             (if (and nnd-sets (member (sort (copy-list cs) #'<) nnd-sets :test #'equal))
                 (%pg-row-conflict-on-cols-nnd tbl cand rows cs)
                 (row-conflict-on-cols tbl cand rows cs))))
      (cond
        ((eq tcols :any)
         (or (dolist (cs (unique-constraint-columns tbl) nil)
               (let ((r (check-cs cs)))
                 (when r (return r))))
             (row-unique-index-conflict tbl cand rows db params :any)))
        ((and (consp tcols) (eq (car tcols) :arbiter))
         (or (dolist (cs (getf (cdr tcols) :constraints) nil)
               (let ((r (check-cs cs)))
                 (when r (return r))))
             (row-unique-index-conflict tbl cand rows db params tcols)))
        (t
         (or (check-cs tcols)
             (row-unique-index-conflict tbl cand rows db params tcols)))))))

(defun insert-upsert-row (st cand)
  "One row of an INSERT ... ON CONFLICT statement (single or chained clauses).
Matches SQLite 3.53.1: evaluates clauses in order and runs only the FIRST
matching clause (including when DO UPDATE's WHERE evaluates false or DO NOTHING)."
  (let* ((tbl (ins-state-tbl st))
         (db (ins-state-db st))
         (params (ins-state-params st))
         (rows (ins-state-rows st))
         (or-clause (ins-state-or-clause st))
         (clauses (or (ins-state-upsert-clauses st)
                      (list (list (ins-state-target-cols st)
                                  (ins-state-upsert-action st)
                                  (ins-state-sets st)
                                  (ins-state-uwhere st))))))
    (dolist (cl clauses)
      (let* ((tcols (first cl))
             (action (second cl))
             (sets (third cl))
             (uwhere (fourth cl))
             (hit (%find-upsert-conflict tbl cand rows db params tcols)))
        (when hit
          (return-from insert-upsert-row
            (if (eq action :nothing)
                nil
                (upsert-do-update st cand hit sets uwhere))))))
    ;; no conflict on any ON CONFLICT target: ordinary insert, honoring OR clause
    (let ((v (row-violation tbl cand rows db params)))
      (cond ((null v) (insert-install-row st cand) nil)
            ((eq or-clause :replace) (insert-replace-row st cand) nil)
            ((eq or-clause :ignore) nil)
            ((eq or-clause :fail) :stop)
            (t (signal-violation v))))))

(defun insert-apply-row (st cand)
  "Resolve one proposed insert row CAND; :STOP when OR FAIL ends the statement."
  (let ((or-clause (ins-state-or-clause st)))
    (cond
      ((ins-state-upsert-action st) (insert-upsert-row st cand))
      ((eq or-clause :replace)
       (insert-replace-row st cand)
       nil)
      (t
       (let ((v (row-violation (ins-state-tbl st) cand (ins-state-rows st)
                               (ins-state-db st) (ins-state-params st))))
         (cond ((null v) (insert-install-row st cand) nil)
               ((eq or-clause :ignore) nil)
               ((eq or-clause :fail) :stop)
               (t (signal-violation v))))))))

(defun exec-insert-conflicts (db stmt tbl name idxs params)
  "Row-by-row INSERT for OR IGNORE / OR REPLACE / OR FAIL and ON CONFLICT
(including chained ON CONFLICT clauses): the conflict resolution of one row
changes the row set the next row sees.  The statement is atomic: an error
restores the pre-statement rows."
  (let* ((tkey (asql-table-name tbl))
         (alias (or (asql.sql::stmt-insert-alias stmt) name))
         (cnames (table-col-name-vec tbl))
         (or-clause (stmt-insert-or-clause stmt))
         (action (stmt-insert-upsert-action stmt))
         (extra-conflicts (stmt-insert-extra-conflicts stmt))
         (returning (stmt-insert-returning stmt))
         (raw-clauses (when action
                        (cons (list (stmt-insert-upsert-target stmt)
                                    action
                                    (stmt-insert-upsert-sets stmt)
                                    (stmt-insert-upsert-where stmt))
                              extra-conflicts)))
         (resolved-clauses nil)
         (update-setcols-list nil))
    (dolist (cl raw-clauses)
      (let* ((c-target (resolve-upsert-target tbl (first cl) db (second cl) alias))
             (c-action (second cl))
             (c-sets (resolve-assignment-columns tbl (third cl)))
             (c-where (fourth cl)))
        (when (eq c-action :update)
          (%check-pg-excluded-ambiguity alias c-sets c-where)
          (when (some #'%multi-col-set-p c-sets)
            (%validate-multi-col-subqueries c-sets alias cnames db
                                            (list (cons "excluded" cnames))))
          (push (%resolved-set-column-names tbl c-sets) update-setcols-list))
        (push (list c-target c-action c-sets c-where) resolved-clauses)))
    (setq resolved-clauses (nreverse resolved-clauses)
          update-setcols-list (nreverse update-setcols-list))
    (let* ((first-cl (first resolved-clauses))
           (snap (when (or (asql-db-foreign-keys db)
                           (triggers-present-p db tkey :insert)
                           (triggers-present-p db tkey :update)
                           (triggers-present-p db tkey :delete))
                   (snapshot-trigger-state db)))
           (orig (asql-table-rows tbl))
           (rows (copy-list orig))
           (st (make-ins-state :db db :tbl tbl :name name :alias alias :cnames cnames
                               :params params
                               :or-clause or-clause
                               :upsert-action action
                               :target-cols (first first-cl)
                               :sets (third first-cl)
                               :uwhere (fourth first-cl)
                               :upsert-clauses resolved-clauses
                               :affected-rows (when (and (postgres-dialect-p)
                                                         (some (lambda (cl) (eq (second cl) :update))
                                                               resolved-clauses))
                                                (make-hash-table :test 'eq))
                               :ret-plan (when returning
                                           (returning-plan returning alias cnames))
                               :rows rows
                               :tail (last rows)
                               :tally 0)))
      (when (or (eq or-clause :replace)
                (triggers-present-p db tkey :insert)
                (triggers-present-p db tkey :update)
                (triggers-present-p db tkey :delete))
        (db-mark-dirty-structural db t))
      (validate-active-triggers db tbl :insert nil)
      (dolist (scols update-setcols-list)
        (validate-active-triggers db tbl :update scols))
      (when (and (eq or-clause :replace) (asql-db-recursive-triggers db))
        (validate-active-triggers db tbl :delete nil))
      (handler-case
          (let ((stop nil))
            (dolist (cand (insert-candidate-rows db stmt tbl idxs params))
              (unless stop
                (when (eq (insert-apply-row st cand) :stop)
                  (setq stop t)))))
        (error (e)
          (cond
            ((and snap (restore-trigger-error db snap e)) nil)
            (snap (restore-trigger-state snap))
            (t (setf (asql-table-rows tbl) orig)
               (clear-table-row-caches tbl)))
          (error e)))
      (when (> (ins-state-tally st) 0)
        (setf (asql-table-rows tbl)
              (sort-without-rowid-row-list tbl (ins-state-rows st)))
        (clear-table-row-caches tbl)
        (db-mark-table-dirty db name))
      (let ((tag (format nil "INSERT 0 ~D" (ins-state-tally st))))
        (if (ins-state-ret-plan st)
            (make-exec-result :columns (mapcar #'cdr (ins-state-ret-plan st))
                              :rows (nreverse (ins-state-ret-rows st))
                              :command-p t :tag tag)
            (make-exec-result :command-p t :tag tag))))))


(defun %instead-of-triggers-ready-p (db view-name event)
  (and (fboundp 'has-instead-of-triggers-p)
       (fboundp 'exec-instead-of-triggers)
       (funcall 'has-instead-of-triggers-p db view-name event)))

(defun %lookup-dml-target (db name)
  "Resolve DML target NAME as (values :table tbl) or (values :view view).
Signals 42P01 when neither exists."
  (let ((tbl (find-table-for-query db name)))
    (if tbl
        (values :table tbl)
        (multiple-value-bind (schema base) (db-schema-qualifier name)
          (let ((view (db-lookup-view db schema base)))
            (if view
                (values :view view)
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "no such table: ~A" name))))))))

(defun %resolve-assignment-columns-by-names (cnames sets)
  "Resolve assignment list SETS against column name sequence CNAMES (no generated check)."
  (%resolve-assignment-entries cnames nil sets))

(defun exec-insert-view-instead-of (db stmt params view)
  "Handle INSERT into VIEW via INSTEAD OF INSERT triggers.
Callable from EXEC-INSERT when target is a view."
  (let* ((vname (asql-view-name view))
         (tname (stmt-insert-table stmt))
         (alias (or (asql.sql::stmt-insert-alias stmt) tname)))
    (unless (%instead-of-triggers-ready-p db vname :insert)
      (error 'sql-runtime-error :code "42809"
             :message (format nil "cannot modify view ~A" tname)))
    (let* ((vcols (prepare-view-cols db view))
           (cnamev (list-to-vec vcols))
           (colinfos (map 'vector (lambda (cn) (make-colinfo :name cn)) vcols))
           (probe (make-asql-table :name vname :columns colinfos :rows nil))
           (idxs (resolve-insert-columns probe (stmt-insert-columns stmt)))
           (returning (stmt-insert-returning stmt))
           (rplan (when returning (returning-plan returning alias cnamev)))
           (ret-rows nil))
      (validate-insert-values-arity stmt (length idxs))
      (let ((cands (insert-candidate-rows db stmt probe idxs params))
            (snap (snapshot-trigger-state db)))
        (handler-case
            (dolist (r cands)
              (when (funcall 'exec-instead-of-triggers db vname :insert params nil r nil)
                (when rplan
                  (push (returning-eval rplan alias cnamev r db params) ret-rows))))
          (error (e)
            (unless (restore-trigger-error db snap e)
              (restore-trigger-state snap))
            (error e))))
      (if rplan
          (make-exec-result :columns (mapcar #'cdr rplan)
                            :rows (nreverse ret-rows)
                            :command-p t :tag "INSERT 0 0")
          (make-exec-result :command-p t :tag "INSERT 0 0")))))

(defun exec-update-view-instead-of (db stmt params view)
  "Handle UPDATE on VIEW via INSTEAD OF UPDATE triggers."
  (let ((vname (asql-view-name view))
        (tname (stmt-update-table stmt)))
    (unless (%instead-of-triggers-ready-p db vname :update)
      (error 'sql-runtime-error :code "42809"
             :message (format nil "cannot modify view ~A" tname)))
    (let* ((alias (or (stmt-update-alias stmt) tname))
           (src (expand-view-source db view alias params))
           (groups (rsource-groups src))
           (cnamev (cdr (first groups)))
           (vrows (rsource-rows src))
           (resolved (%resolve-assignment-columns-by-names cnamev (stmt-update-sets stmt)))
           (setcols (%resolved-set-column-names-by-vec cnamev resolved))
           (where (stmt-update-where stmt))
           (from (stmt-update-from stmt))
           (returning (stmt-update-returning stmt))
           (rplan (when returning (returning-plan returning alias cnamev)))
           (fsrc (when from (build-from from db params nil)))
           (fgroups (when fsrc (rsource-groups fsrc)))
           (frows (when fsrc (rsource-rows fsrc)))
           (allgroups (when fsrc (append groups fgroups)))
           (ret-rows nil)
           (snap (snapshot-trigger-state db)))
      (when (some #'%multi-col-set-p resolved)
        (%validate-multi-col-subqueries resolved alias cnamev db fgroups))
      (when returning
        (validate-returning-subqueries returning alias cnamev db fgroups))
      (handler-case
          (dolist (r vrows)
            (let ((match nil))
              (if from
                  (dolist (fr frows)
                    (unless match
                      (let ((ec (make-ectx :frame (row->frame allgroups (concat-rows r fr))
                                           :outers nil :db db :params params)))
                        (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                          (setq match ec)))))
                  (let ((ec (make-ectx :frame (row->frame groups r)
                                       :outers nil :db db :params params)))
                    (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                      (setq match ec))))
              (when match
                (let ((nr (vec-copy r)))
                  (%apply-update-assignments nil nr resolved match db params)
                  (when (funcall 'exec-instead-of-triggers
                                 db vname :update params r nr setcols)
                    (when rplan
                      (push (returning-eval rplan alias cnamev nr db params)
                            ret-rows)))))))
        (error (e)
          (unless (restore-trigger-error db snap e)
            (restore-trigger-state snap))
          (error e)))
      (if rplan
          (make-exec-result :columns (mapcar #'cdr rplan)
                            :rows (nreverse ret-rows)
                            :command-p t :tag "UPDATE 0")
          (make-exec-result :command-p t :tag "UPDATE 0")))))

(defun exec-delete-view-instead-of (db stmt params view)
  "Handle DELETE on VIEW via INSTEAD OF DELETE triggers."
  (when (asql.sql::stmt-delete-using stmt)
    (error 'sql-unsupported-error
           :message "DELETE ... USING on a view is not supported"))
  (let ((vname (asql-view-name view))
        (tname (stmt-delete-table stmt)))
    (unless (%instead-of-triggers-ready-p db vname :delete)
      (error 'sql-runtime-error :code "42809"
             :message (format nil "cannot modify view ~A" tname)))
    (let* ((alias (or (stmt-delete-alias stmt) tname))
           (src (expand-view-source db view alias params))
           (groups (rsource-groups src))
           (cnamev (cdr (first groups)))
           (vrows (rsource-rows src))
           (where (stmt-delete-where stmt))
           (returning (stmt-delete-returning stmt))
           (rplan (when returning (returning-plan returning alias cnamev)))
           (ret-rows nil)
           (snap (snapshot-trigger-state db)))
      (when returning
        (validate-returning-subqueries returning alias cnamev db))
      (handler-case
          (dolist (r vrows)
            (let* ((frame (row->frame groups r))
                   (ec (make-ectx :frame frame :outers nil :db db :params params)))
              (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                (when (funcall 'exec-instead-of-triggers
                               db vname :delete params r nil)
                  (when rplan
                    (push (returning-eval rplan alias cnamev r db params)
                          ret-rows))))))
        (error (e)
          (unless (restore-trigger-error db snap e)
            (restore-trigger-state snap))
          (error e)))
      (if rplan
          (make-exec-result :columns (mapcar #'cdr rplan)
                            :rows (nreverse ret-rows)
                            :command-p t :tag "DELETE 0")
          (make-exec-result :command-p t :tag "DELETE 0")))))

(defparameter *update-0-0-result*
  (make-exec-result :command-p t :tag "UPDATE 0")
  "Pre-allocated result for single-row PK UPDATE matching 0 rows.")

(defparameter *update-0-1-result*
  (make-exec-result :command-p t :tag "UPDATE 1")
  "Pre-allocated result for single-row PK UPDATE matching 1 row.")

(defvar *update-pk-row-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping TBL (EQ identity) to #(ROWS-HEAD PK-COL HT LAST-CELL),
where HT maps integer PK values to their cons cell inside (ASQL-TABLE-ROWS TBL).
Invalidates automatically whenever ROWS-HEAD changes (DELETE, slow UPDATE,
ROLLBACK, ALTER TABLE).  If an INSERT appends after LAST-CELL, (CDR LAST-CELL)
becomes non-NIL so a cache miss falls through to the general UPDATE path.")

(defvar *prepared-update-pk-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping STMT-UPDATE AST (EQ identity) to a compiled single-SET
PK-UPDATE plan vector:
  #(tbl cols ih index-flags-gen index-count pk-col pk-key-kind pk-key-val
    tname-dirty target-col target-not-null target-aff rhs-kind rhs-src rhs-val).")

(defun %compile-update-pk-plan (db stmt tname tbl alias cols pk-col key-expr resolved affs)
  "Compile a single-SET PK-UPDATE plan vector and cache it under STMT."
  (when (and (consp resolved) (null (cdr resolved)))
    (let* ((s (car resolved))
           (target-col (car s))
           (rhs-expr (cdr s))
           (pk-key-kind nil)
           (pk-key-val nil)
           (rhs-kind nil)
           (rhs-src nil)
           (rhs-val nil))
      (cond
        ((asql.sql::lit-expr-p key-expr)
         (setq pk-key-kind :lit
               pk-key-val (asql.sql::lit-expr-value key-expr)))
        ((asql.sql::param-expr-p key-expr)
         (let ((idx (asql.sql::param-expr-index key-expr)))
           (when (and idx (> idx 0))
             (setq pk-key-kind :param
                   pk-key-val (1- idx))))))
      (when pk-key-kind
        (cond
          ((asql.sql::lit-expr-p rhs-expr)
           (setq rhs-kind :lit
                 rhs-val (asql.sql::lit-expr-value rhs-expr)))
          ((asql.sql::param-expr-p rhs-expr)
           (let ((idx (asql.sql::param-expr-index rhs-expr)))
             (when (and idx (> idx 0))
               (setq rhs-kind :param
                     rhs-val (1- idx)))))
          ((asql.sql::binary-expr-p rhs-expr)
           (let ((op (asql.sql::binary-expr-op rhs-expr))
                 (l (asql.sql::binary-expr-left rhs-expr))
                 (r (asql.sql::binary-expr-right rhs-expr)))
             (when (and (or (eq op :add) (eq op :sub))
                        (asql.sql::col-expr-p l)
                        (or (null (asql.sql::col-expr-table l))
                            (string= (asql.sql::col-expr-table l) alias)))
               (let* ((cnames (table-col-name-vec tbl))
                      (src (position (asql.sql::col-expr-name l) cnames :test #'string=)))
                 (when src
                   (cond
                     ((and (asql.sql::lit-expr-p r)
                           (integerp (asql.sql::lit-expr-value r)))
                      (setq rhs-kind (if (eq op :add) :col-add-lit :col-sub-lit)
                            rhs-src src
                            rhs-val (asql.sql::lit-expr-value r)))
                     ((asql.sql::param-expr-p r)
                      (let ((idx (asql.sql::param-expr-index r)))
                        (when (and idx (> idx 0))
                          (setq rhs-kind (if (eq op :add) :col-add-param :col-sub-param)
                                rhs-src src
                                rhs-val (1- idx))))))))))))
        (when rhs-kind
          (let* ((ih (asql-db-indexes db))
                 (tname-dirty (if (%sql-name-has-dot-p tname)
                                  (db-catalog-key db tname)
                                  tname))
                 (plan (make-array 15)))
            (setf (aref plan 0) tbl
                  (aref plan 1) cols
                  (aref plan 2) ih
                  (aref plan 3) *index-flags-gen*
                  (aref plan 4) (if ih (hash-table-count ih) 0)
                  (aref plan 5) pk-col
                  (aref plan 6) pk-key-kind
                  (aref plan 7) pk-key-val
                  (aref plan 8) tname-dirty
                  (aref plan 9) target-col
                  (aref plan 10) (colinfo-not-null (aref cols target-col))
                  (aref plan 11) (aref affs target-col)
                  (aref plan 12) rhs-kind
                  (aref plan 13) rhs-src
                  (aref plan 14) rhs-val)
            (when (>= (hash-table-count *prepared-update-pk-cache*) 128)
              (clrhash *prepared-update-pk-cache*))
            (setf (gethash stmt *prepared-update-pk-cache*) plan)
            plan))))))

(defun %exec-update-pk-plan (db stmt plan params)
  "Execute a cached single-SET PK-UPDATE plan vector.
Returns *UPDATE-0-1-RESULT* or *UPDATE-0-0-result* on hit, or NIL to fall back
with zero mutation.  Preserves copy-on-write row vectors for SAVEPOINT safety."
  (let* ((tbl (svref plan 0))
         (tname-stmt (stmt-update-table stmt))
         (ih (asql-db-indexes db)))
    (when (and (eq tbl (gethash tname-stmt (asql-db-tables db)))
               (eq (asql-table-columns tbl) (svref plan 1))
               (eq ih (svref plan 2))
               (= *index-flags-gen* (svref plan 3))
               (= (if ih (hash-table-count ih) 0) (svref plan 4)))
      (let* ((pk-key-kind (svref plan 6))
             (pk-key-val (svref plan 7))
             (pk-val (cond
                       ((eq pk-key-kind :lit) pk-key-val)
                       ((and (vectorp params) (< pk-key-val (length params)))
                        (aref params pk-key-val))
                       (t nil))))
        (when (integerp pk-val)
          (let ((rows (progn
                        (%ensure-table-rows-owned tbl db)
                        (asql-table-rows tbl))))
            (unless rows
              (when (= *trigger-depth* 0)
                (setf (asql-db-last-changes db) 0))
              (setq *exec-update-pk-fast-hit* t)
              (return-from %exec-update-pk-plan *update-0-0-result*))
            (let ((ent (gethash tbl *update-pk-row-cache*))
                  (pk-col (svref plan 5)))
              (when (and ent
                         (eq (svref ent 0) rows)
                         (eql (svref ent 1) pk-col))
                (let ((cell (gethash pk-val (svref ent 2))))
                  (unless cell
                    (let ((last-cell (svref ent 3)))
                      (when (and last-cell (null (cdr last-cell)))
                        (when (= *trigger-depth* 0)
                          (setf (asql-db-last-changes db) 0))
                        (setq *exec-update-pk-fast-hit* t)
                        (return-from %exec-update-pk-plan *update-0-0-result*))
                      (return-from %exec-update-pk-plan nil)))
                  (let* ((old-row (car cell))
                         (rhs-kind (svref plan 12))
                         (rhs-src (svref plan 13))
                         (rhs-val (svref plan 14))
                         (val nil)
                         (ok nil))
                    (cond
                      ((eq rhs-kind :col-add-lit)
                       (let ((lv (aref old-row rhs-src)))
                         (when (integerp lv)
                           (let ((res (+ lv rhs-val)))
                             (when (and (>= res +sql-int64-min+)
                                        (<= res +sql-int64-max+))
                               (setq val res ok t))))))
                      ((eq rhs-kind :col-sub-lit)
                       (let ((lv (aref old-row rhs-src)))
                         (when (integerp lv)
                           (let ((res (- lv rhs-val)))
                             (when (and (>= res +sql-int64-min+)
                                        (<= res +sql-int64-max+))
                               (setq val res ok t))))))
                      ((eq rhs-kind :lit)
                       (setq val rhs-val ok t))
                      ((eq rhs-kind :param)
                       (when (and (vectorp params) (< rhs-val (length params)))
                         (setq val (aref params rhs-val) ok t)))
                      ((eq rhs-kind :col-add-param)
                       (let ((lv (aref old-row rhs-src)))
                         (when (and (integerp lv) (vectorp params) (< rhs-val (length params)))
                           (let ((rv (aref params rhs-val)))
                             (when (integerp rv)
                               (let ((res (+ lv rv)))
                                 (when (and (>= res +sql-int64-min+)
                                            (<= res +sql-int64-max+))
                                   (setq val res ok t))))))))
                      ((eq rhs-kind :col-sub-param)
                       (let ((lv (aref old-row rhs-src)))
                         (when (and (integerp lv) (vectorp params) (< rhs-val (length params)))
                           (let ((rv (aref params rhs-val)))
                             (when (integerp rv)
                               (let ((res (- lv rv)))
                                 (when (and (>= res +sql-int64-min+)
                                            (<= res +sql-int64-max+))
                                   (setq val res ok t)))))))))
                    (when (and ok
                               (not (and (svref plan 10) (sql-null-p val)))
                               (%val-matches-aff-fast-p val (svref plan 11)))
                      (let* ((new-row (vec-copy old-row))
                             (tname-dirty (svref plan 8)))
                        (setf (aref new-row (svref plan 9)) val)
                        (setf (car cell) new-row)
                        (when (asql-table-col-hash tbl)
                          (setf (asql-table-col-hash tbl) nil))
                        (if (asql-db-shared db)
                            (progn
                              (db-mark-table-dirty db tname-dirty)
                              (db-record-dirty-row db tname-dirty cell))
                            (when (asql-db-pager db)
                              (let ((ht (asql-db-dirty-tables db)))
                                (when (and ht (not (gethash tname-dirty ht)))
                                  (setf (gethash tname-dirty ht) t)))
                              (when (not (eq (asql-db-dirty-rows db) :overflow))
                                (let ((cnt (asql-db-dirty-rows-count db)))
                                  (if (>= cnt *dirty-rows-max*)
                                      (db-invalidate-dirty-rows db)
                                      (progn
                                        (push (cons tname-dirty cell) (asql-db-dirty-rows db))
                                        (setf (asql-db-dirty-rows-count db) (1+ cnt))))))))
                        (when (= *trigger-depth* 0)
                          (setf (asql-db-last-changes db) 1
                                (asql-db-total-changes db)
                                (+ (or (asql-db-total-changes db) 0) 1)))
                        (setq *exec-update-pk-fast-hit* t)
                        *update-0-1-result*))))))))))))

(defun %update-pk-extract-eq (where alias cols pk-col)
  "If WHERE is strictly `<pk-col> = <lit-or-$N>` (either operand order),
return the RHS/LHS value expression; otherwise NIL."
  (when (and (asql.sql::binary-expr-p where)
             (eq (asql.sql::binary-expr-op where) :eq))
    (let ((wl (asql.sql::binary-expr-left where))
          (wr (asql.sql::binary-expr-right where))
          (pk-name (colinfo-name (aref cols pk-col))))
      (cond
        ((and (asql.sql::col-expr-p wl)
              (or (null (asql.sql::col-expr-table wl))
                  (string= (asql.sql::col-expr-table wl) alias))
              (string= (asql.sql::col-expr-name wl) pk-name)
              (or (asql.sql::lit-expr-p wr)
                  (and (asql.sql::param-expr-p wr)
                       (asql.sql::param-expr-index wr))))
         wr)
        ((and (asql.sql::col-expr-p wr)
              (or (null (asql.sql::col-expr-table wr))
                  (string= (asql.sql::col-expr-table wr) alias))
              (string= (asql.sql::col-expr-name wr) pk-name)
              (or (asql.sql::lit-expr-p wl)
                  (and (asql.sql::param-expr-p wl)
                       (asql.sql::param-expr-index wl))))
         wl)
        (t nil)))))

(defun %update-pk-eval-simple-expr (expr alias cnames row params)
  "Evaluate a supported simple RHS expression against OLD ROW and PARAMS.
Returns (values val ok-p).  Supports literals, $N params, and `col +/- (lit|$N)`."
  (cond
    ((asql.sql::lit-expr-p expr)
     (values (asql.sql::lit-expr-value expr) t))
    ((asql.sql::param-expr-p expr)
     (let ((idx (asql.sql::param-expr-index expr)))
       (if (and idx (vectorp params) (<= idx (length params)))
           (values (aref params (1- idx)) t)
           (values nil nil))))
    ((asql.sql::binary-expr-p expr)
     (let ((op (asql.sql::binary-expr-op expr))
           (l (asql.sql::binary-expr-left expr))
           (r (asql.sql::binary-expr-right expr)))
       (when (and (or (eq op :add) (eq op :sub))
                  (asql.sql::col-expr-p l)
                  (or (null (asql.sql::col-expr-table l))
                      (string= (asql.sql::col-expr-table l) alias)))
         (let ((src (position (asql.sql::col-expr-name l) cnames :test #'string=)))
           (when src
             (let ((lv (aref row src)))
               (when (integerp lv)
                 (multiple-value-bind (rv rok)
                     (cond
                       ((asql.sql::lit-expr-p r)
                        (values (asql.sql::lit-expr-value r) t))
                       ((asql.sql::param-expr-p r)
                        (let ((idx (asql.sql::param-expr-index r)))
                          (if (and idx (vectorp params) (<= idx (length params)))
                              (values (aref params (1- idx)) t)
                              (values nil nil))))
                       (t (values nil nil)))
                   (when (and rok (integerp rv))
                     (let ((res (if (eq op :add) (+ lv rv) (- lv rv))))
                       (when (and (>= res +sql-int64-min+)
                                  (<= res +sql-int64-max+))
                         (return-from %update-pk-eval-simple-expr
                           (values res t))))))))))))
     (values nil nil))
    (t (values nil nil))))

(defun %exec-update-pk-fast (db stmt params tname tbl alias)
  "O(1) indexed single-row INTEGER PRIMARY KEY UPDATE fast path.
Returns *UPDATE-0-1-RESULT* or *UPDATE-0-0-RESULT* on success, or NIL to fall
through to general EXEC-UPDATE with zero mutation."
  (let ((from (stmt-update-from stmt))
        (returning (stmt-update-returning stmt))
        (ctes (stmt-update-ctes stmt))
        (where (stmt-update-where stmt))
        (sets (stmt-update-sets stmt)))
    (when (or from returning ctes (null where) (null sets)
              (some #'%multi-col-set-p sets))
      (return-from %exec-update-pk-fast nil)))
  (when (or (%sql-name-has-dot-p tname)
            (asql-db-foreign-keys db)
            (asql-db-deferred-fk-pending db)
            (asql-table-checks tbl)
            (asql-table-strict tbl)
            (asql-table-without-rowid tbl)
            (asql-table-foreign-keys tbl)
            (asql-table-uniques tbl))
    (return-from %exec-update-pk-fast nil))
  (let ((att (asql-db-attached db))
        (tt (asql-db-temp-tables db))
        (fts (asql-db-fts-tables db))
        (trg (asql-db-triggers db))
        (ttrg (asql-db-temp-triggers db)))
    (when (or (and att (> (hash-table-count att) 0))
              (and tt (> (hash-table-count tt) 0))
              (and fts (> (hash-table-count fts) 0))
              (and trg (> (hash-table-count trg) 0))
              (and ttrg (> (hash-table-count ttrg) 0)))
      (return-from %exec-update-pk-fast nil)))
  ;; Verify table has a single-column ascending INTEGER PRIMARY KEY and no
  ;; column-level CHECK, FK, GENERATED, or UNIQUE constraints.
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (pk-col nil))
    (dotimes (i ncols)
      (let ((ci (aref cols i)))
        (when (or (colinfo-checks ci)
                  (colinfo-fks ci)
                  (colinfo-generated-expr ci)
                  (colinfo-unique ci))
          (return-from %exec-update-pk-fast nil))
        (when (colinfo-primary-key ci)
          (when (or pk-col
                    (colinfo-pk-desc ci)
                    (not (string-equal (or (colinfo-type ci) "") "INTEGER")))
            (return-from %exec-update-pk-fast nil))
          (setq pk-col i))))
    (unless pk-col
      (return-from %exec-update-pk-fast nil))
    ;; Confirm WHERE is strictly `<pk-col> = <lit-or-$N>` yielding an integer.
    (let ((key-expr (%update-pk-extract-eq (stmt-update-where stmt) alias cols pk-col)))
      (unless key-expr
        (return-from %exec-update-pk-fast nil))
      (let ((pk-val nil)
            (pk-ok nil))
        (cond
          ((asql.sql::lit-expr-p key-expr)
           (setq pk-val (asql.sql::lit-expr-value key-expr) pk-ok t))
          ((asql.sql::param-expr-p key-expr)
           (let ((idx (asql.sql::param-expr-index key-expr)))
             (when (and idx (vectorp params) (<= idx (length params)))
               (setq pk-val (aref params (1- idx)) pk-ok t)))))
        (unless (and pk-ok (integerp pk-val))
          (return-from %exec-update-pk-fast nil))
        ;; Pre-validate SET target columns: must exist and never touch PK.
        (let ((cnames (table-col-name-vec tbl))
              (resolved nil))
          (dolist (s (stmt-update-sets stmt))
            (let ((pos (position (car s) cnames :test #'string=)))
              (when (or (null pos) (= pos pk-col))
                (return-from %exec-update-pk-fast nil))
              (push (cons pos (cdr s)) resolved)))
          (setq resolved (nreverse resolved))
          ;; When indexes exist on this table, allow the fast path only if none
          ;; are expression/partial indexes and none reference any SET column.
          (let ((ih (asql-db-indexes db)))
            (when (and ih (> (hash-table-count ih) 0))
              (maphash (lambda (iname ix)
                         (declare (ignore iname))
                         (when (string= (asql-index-table ix) tname)
                           (when (or (asql-index-key-exprs ix)
                                     (asql-index-predicate ix))
                             (return-from %exec-update-pk-fast nil))
                           (let ((positions (index-positions ix tbl)))
                             (when (or (null positions) (member nil positions))
                               (return-from %exec-update-pk-fast nil))
                             (dolist (s resolved)
                               (when (member (car s) positions)
                                 (return-from %exec-update-pk-fast nil))))))
                       ih)))
          ;; Look up the matching row cons cell in O(1).
          (let* ((rows (asql-table-rows tbl))
                 (ent (gethash tbl *update-pk-row-cache*))
                 (ht nil)
                 (last-cell nil))
            (unless rows
              (setq *exec-update-pk-fast-hit* t)
              (return-from %exec-update-pk-fast *update-0-0-result*))
            (if (and ent
                     (eq (svref ent 0) rows)
                     (eql (svref ent 1) pk-col))
                (setq ht (svref ent 2)
                      last-cell (svref ent 3))
                (progn
                  (setq ht (make-hash-table :test 'eql))
                  (do ((cell rows (cdr cell)))
                      ((null cell))
                    (setq last-cell cell)
                    (let ((k (aref (car cell) pk-col)))
                      (when (integerp k)
                        (setf (gethash k ht) cell))))
                  (when (>= (hash-table-count *update-pk-row-cache*) 128)
                    (clrhash *update-pk-row-cache*))
                  (let ((new-ent (make-array 4)))
                    (setf (aref new-ent 0) rows
                          (aref new-ent 1) pk-col
                          (aref new-ent 2) ht
                          (aref new-ent 3) last-cell)
                    (setf (gethash tbl *update-pk-row-cache*) new-ent))))
            (let ((cell (gethash pk-val ht)))
              (unless cell
                ;; If nothing was appended since HT was built, row is absent.
                (return-from %exec-update-pk-fast
                  (if (and last-cell (null (cdr last-cell)))
                      (progn
                        (setq *exec-update-pk-fast-hit* t)
                        *update-0-0-result*)
                      nil)))
              ;; Evaluate all RHS expressions against OLD row before mutating.
              ;; Copy-on-write row vector preserves SAVEPOINT / ROLLBACK TO
              ;; snapshots that share row vectors via COPY-LIST.
              (let* ((old-row (car cell))
                     (new-row (vec-copy old-row))
                     (affs (%cached-table-affs cols)))
                (dolist (s resolved)
                  (let ((idx (car s)))
                    (multiple-value-bind (val ok)
                        (%update-pk-eval-simple-expr (cdr s) alias cnames old-row params)
                      (when (or (not ok)
                                (and (colinfo-not-null (aref cols idx))
                                     (sql-null-p val))
                                (not (%val-matches-aff-fast-p val (aref affs idx))))
                        (return-from %exec-update-pk-fast nil))
                      (setf (aref new-row idx) val))))
                ;; Commit point: no errors possible from here on.
                (setf (car cell) new-row)
                (when (asql-table-col-hash tbl)
                  (setf (asql-table-col-hash tbl) nil))
                (let ((tname-dirty (if (%sql-name-has-dot-p tname)
                                       (db-catalog-key db tname)
                                       tname)))
                  (if (asql-db-shared db)
                      (db-mark-table-dirty db tname-dirty)
                      (when (asql-db-pager db)
                        (let ((ht (asql-db-dirty-tables db)))
                          (when (and ht (not (gethash tname-dirty ht)))
                            (setf (gethash tname-dirty ht) t)))))
                  (db-record-dirty-row db tname-dirty cell))
                (when (and (null (cdr resolved))
                           (not (asql-db-shared db)))
                  (%compile-update-pk-plan db stmt tname tbl alias cols pk-col key-expr resolved affs))
                (setq *exec-update-pk-fast-hit* t)
                *update-0-1-result*))))))))

(defun %try-exec-update-pk-fast-direct (db stmt params)
  "Invoke %EXEC-UPDATE-PK-FAST directly from EXEC-STATEMENT, bypassing
EXEC-STATEMENT-1, EXEC-UPDATE, and closure wrappers (%EXEC-DML-WITH-COUNTERS,
%CALL-WITH-CTES, EXEC-WITH-RTREE-CHECK) when safe.  Returns the exec-result
and sets *EXEC-UPDATE-PK-FAST-HIT* on hit, or NIL with zero mutation."
  (when (and (null (stmt-update-ctes stmt))
             (null (asql-db-foreign-keys db))
             (null (asql-db-deferred-fk-pending db))
             (let ((att (asql-db-attached db)))
               (or (null att) (= (hash-table-count att) 0))))
    (let* ((pv (cond ((null params) nil)
                     ((vectorp params) params)
                     (t (coerce params 'vector))))
           (plan (and (null (asql-db-shared db))
                      (let ((tt (asql-db-temp-tables db))
                            (fts (asql-db-fts-tables db))
                            (trg (asql-db-triggers db))
                            (ttrg (asql-db-temp-triggers db)))
                        (and (or (null tt) (= (hash-table-count tt) 0))
                             (or (null fts) (= (hash-table-count fts) 0))
                             (or (null trg) (= (hash-table-count trg) 0))
                             (or (null ttrg) (= (hash-table-count ttrg) 0))))
                      (gethash stmt *prepared-update-pk-cache*))))
      (when plan
        (let ((res (%exec-update-pk-plan db stmt plan pv)))
          (when res
            (return-from %try-exec-update-pk-fast-direct res))))
      (let* ((tname (stmt-update-table stmt))
             (tbl (and tname (gethash tname (asql-db-tables db)))))
        (when tbl
          (let ((res (%exec-update-pk-fast db stmt pv tname tbl
                                           (or (stmt-update-alias stmt) tname))))
            (when res
              (when (= *trigger-depth* 0)
                (if (eq res *update-0-1-result*)
                    (setf (asql-db-last-changes db) 1
                          (asql-db-total-changes db)
                          (+ (or (asql-db-total-changes db) 0) 1))
                    (setf (asql-db-last-changes db) 0)))
              res)))))))

(defun %exec-update-pk-in-fast (db stmt params tname tbl alias)
  "Fast path for `UPDATE t SET ... WHERE <int-pk> IN (lit-or-param, ...)` with
simple arithmetic/literal SET expressions and no FK/UNIQUE/index/generated
column impact.  Replaces matched cell CARs with copied vectors so the row list
spine (HS-ROWS-HEAD, UNIQUE-CACHE, ROWS-TAIL) and SAVEPOINT snapshots stay intact."
  (let ((from (stmt-update-from stmt))
        (returning (stmt-update-returning stmt))
        (ctes (stmt-update-ctes stmt))
        (where (stmt-update-where stmt))
        (sets (stmt-update-sets stmt)))
    (when (or from returning ctes (null where) (null sets)
              (some #'%multi-col-set-p sets)
              (asql-table-without-rowid tbl)
              (not (asql.sql::in-expr-p where))
              (asql.sql::in-expr-not-p where)
              (asql.sql::in-expr-query where)
              (null (asql.sql::in-expr-items where)))
      (return-from %exec-update-pk-in-fast nil))
    (let* ((cols (asql-table-columns tbl))
           (ncols (length cols))
           (pk-col nil)
           (arg (asql.sql::in-expr-arg where)))
      (unless (asql.sql::col-expr-p arg)
        (return-from %exec-update-pk-in-fast nil))
      (let ((qt (asql.sql::col-expr-table arg))
            (qn (asql.sql::col-expr-name arg)))
        (when (and qt (not (string= qt alias)))
          (return-from %exec-update-pk-in-fast nil))
        (dotimes (i ncols)
          (let ((ci (aref cols i)))
            (when (colinfo-generated-expr ci)
              (return-from %exec-update-pk-in-fast nil))
            (when (colinfo-primary-key ci)
              (when (or pk-col
                        (colinfo-pk-desc ci)
                        (not (string-equal (or (colinfo-type ci) "") "INTEGER")))
                (return-from %exec-update-pk-in-fast nil))
              (setq pk-col i))))
        (unless (and pk-col (string= qn (colinfo-name (aref cols pk-col))))
          (return-from %exec-update-pk-in-fast nil))
        ;; Extract integer keys from IN list.
        (let ((keys nil))
          (dolist (it (asql.sql::in-expr-items where))
            (let ((kv nil) (kok nil))
              (cond
                ((asql.sql::lit-expr-p it)
                 (setq kv (asql.sql::lit-expr-value it) kok t))
                ((asql.sql::param-expr-p it)
                 (let ((idx (asql.sql::param-expr-index it)))
                   (when (and idx (vectorp params) (<= idx (length params)))
                     (setq kv (aref params (1- idx)) kok t)))))
              (unless (and kok (integerp kv))
                (return-from %exec-update-pk-in-fast nil))
              (push kv keys)))
          (let* ((cnames (table-col-name-vec tbl))
                 (resolved (resolve-assignment-columns tbl sets))
                 (tidxs (mapcar #'car resolved))
                 (tnames (mapcar (lambda (s) (colinfo-name (aref cols (car s))))
                                 resolved)))
            ;; Bail out on triggers, PK/UNIQUE/unique-index/expression-index, or FK columns.
            (when (or (member pk-col tidxs :test #'=)
                      (trigger-fire-enabled-p db (asql-table-name tbl) :update tnames))
              (return-from %exec-update-pk-in-fast nil))
            (when (some (lambda (ucs)
                          (some (lambda (ci) (member ci tidxs :test #'=)) ucs))
                        (unique-constraint-columns tbl))
              (return-from %exec-update-pk-in-fast nil))
            (let ((ih (asql-db-indexes db))
                  (tbl-name (asql-table-name tbl)))
              (when ih
                (maphash (lambda (in ix)
                           (declare (ignore in))
                           (when (and (string= (asql-index-table ix) tbl-name)
                                      (or (asql-index-key-exprs ix)
                                          (and (asql-index-unique ix)
                                               (or (asql-index-predicate ix)
                                                   (some (lambda (cn)
                                                           (member cn tnames :test #'string=))
                                                         (asql-index-columns ix))))))
                             (return-from %exec-update-pk-in-fast nil)))
                         ih)))
            (when (asql-db-foreign-keys db)
              (when (or (some (lambda (ci) (colinfo-fks (aref cols ci))) tidxs)
                        (some (lambda (tfk)
                                (some (lambda (cn) (member cn tnames :test #'string=))
                                      (first tfk)))
                              (asql-table-foreign-keys tbl)))
                (return-from %exec-update-pk-in-fast nil))
              (let ((specs (fk-child-specs-referencing db tname tbl)))
                (when (and specs
                           (some (lambda (sp)
                                   (let ((pcols (third (third sp))))
                                     (or (null pcols)
                                         (some (lambda (pc) (member pc tnames :test #'string=))
                                               pcols))))
                                 specs))
                  (return-from %exec-update-pk-in-fast nil))))
            ;; Scan rows with direct integer PK comparison (no eval-expr / row->frame),
            ;; validate all new rows before committing any mutation.
            (let* ((strict-p (asql-table-strict tbl))
                   (pg-p (postgres-dialect-p))
                   (affs (unless (or strict-p pg-p) (%cached-table-affs cols)))
                   (patches nil)
                   (changed nil)
                   (count 0))
              (do ((cell (asql-table-rows tbl) (cdr cell)))
                  ((null cell))
                (let* ((r (car cell))
                       (rv (aref r pk-col)))
                  (when (and (integerp rv) (member rv keys :test #'eql))
                    (let ((nr (vec-copy r)))
                      (dolist (s resolved)
                        (let ((idx (car s)))
                          (multiple-value-bind (val ok)
                              (%update-pk-eval-simple-expr (cdr s) alias cnames r params)
                            (unless ok
                              (return-from %exec-update-pk-in-fast nil))
                            (cond
                              (strict-p
                               (setq val (strict-check-value (asql-table-name tbl)
                                                             (aref cols idx) val)))
                              (pg-p
                               (setq val (pg-check-column-value (asql-table-name tbl)
                                                                (aref cols idx) val)))
                              (t
                               (let ((aff (aref affs idx)))
                                 (unless (eq aff :blob)
                                   (setq val (sql-apply-affinity val aff))))))
                            (when (and (colinfo-not-null (aref cols idx)) (sql-null-p val))
                              (error 'sql-runtime-error :code "23502"
                                     :message (format nil "NOT NULL constraint failed: ~A.~A"
                                                      (asql-table-name tbl)
                                                      (colinfo-name (aref cols idx)))))
                            (setf (aref nr idx) val))))
                      (push (cons cell nr) patches)
                      (push nr changed)
                      (incf count)))))
              (when (and (> count 0) (%table-has-checks-p tbl))
                (validate-checks tbl changed db params))
              ;; Commit point: patch matched cell CARs in place (rows spine stays intact).
              (when (> count 0)
                (let ((tname-dirty (if (%sql-name-has-dot-p tname)
                                       (db-catalog-key db tname)
                                       tname)))
                  (dolist (p patches)
                    (setf (car (car p)) (cdr p))
                    (db-record-dirty-row db tname-dirty (car p)))
                  (when (asql-table-col-hash tbl)
                    (setf (asql-table-col-hash tbl) nil))
                  (db-mark-table-dirty db tname-dirty)))
              (setq *exec-update-pk-fast-hit* t)
              (make-exec-result :command-p t :tag (format nil "UPDATE ~D" count)))))))))

(defun %exec-update-triggered-multi-col (db stmt params tbl alias cnamev groups resolved setcols)
  "Triggered UPDATE path supporting S235 (:multi-col idxs subq) assignments.
Evaluates every matching row's assignments against the pre-UPDATE snapshot
before firing triggers so correlated self-subqueries observe statement snapshot
visibility and 21000/42601 errors abort with zero trigger or row side effects.
Any trigger or constraint error rolls back all tables via CALL-TRIGGERED-STATEMENT."
  (call-triggered-statement
   db
   (lambda ()
     (let* ((tname (stmt-update-table stmt))
            (where (stmt-update-where stmt))
            (from (stmt-update-from stmt))
            (returning (stmt-update-returning stmt))
            (tkey (asql-table-name tbl))
            (orig (copy-list (asql-table-rows tbl)))
            (src (when from (build-from from db params nil)))
            (fgroups (when src (rsource-groups src)))
            (frows (when src (rsource-rows src)))
            (allgroups (when src (append groups fgroups)))
            (pg-ret-from (and (postgres-dialect-p) returning from))
            (rplan (when returning
                     (if pg-ret-from
                         (%returning-plan-groups returning allgroups)
                         (returning-plan returning alias cnamev))))
            (planned nil)
            (count 0)
            (changed nil)
            (ret-rows nil))
       (%validate-multi-col-subqueries resolved alias cnamev db fgroups)
       (when (and pg-ret-from rplan)
         (validate-returning-subqueries returning alias cnamev db fgroups))
       (validate-active-triggers db tbl :update setcols)
       ;; Phase 1: evaluate all matched rows against the pre-statement snapshot.
       (dolist (r orig)
         (if from
             (let ((matched nil))
               (dolist (fr frows)
                 (unless matched
                   (let ((ec (make-ectx :frame (row->frame allgroups (concat-rows r fr))
                                        :outers nil :db db :params params)))
                     (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                       (let ((nr (vec-copy r)))
                         (%apply-update-assignments tbl nr resolved ec db params)
                         (compute-generated-columns tbl nr db params)
                         (push (list r nr fr) planned)
                         (setq matched t)))))))
             (let ((ec (make-ectx :frame (row->frame groups r)
                                  :outers nil :db db :params params)))
               (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                 (let ((nr (vec-copy r)))
                   (%apply-update-assignments tbl nr resolved ec db params)
                   (compute-generated-columns tbl nr db params)
                   (push (list r nr nil) planned))))))
       (setq planned (nreverse planned))
       ;; Phase 2: fire BEFORE/AFTER triggers, install, validate, and collect RETURNING.
       (let ((*validated-trigger-key* (list tkey :update (or setcols t)))
             (before-trs (collect-triggers db tkey :update :before setcols))
             (after-trs (collect-triggers db tkey :update :after setcols)))
         (dolist (item planned)
           (let ((r (first item))
                 (newrow (second item))
                 (match-fr (third item)))
             (when (member r (asql-table-rows tbl) :test #'eq)
               (when (fboundp 'fts5-reject-locale-blob)
                 (funcall 'fts5-reject-locale-blob db tbl (list newrow)))
               (unless (eq (%fire-trigger-list db before-trs tkey :update setcols params
                                               r newrow)
                           :ignore)
                 (let ((rows (asql-table-rows tbl)))
                   (when (member r rows :test #'eq)
                     (setf (asql-table-rows tbl) (substitute newrow r rows :test #'eq))
                     (clear-table-row-caches tbl)
                     (validate-row-set tbl (asql-table-rows tbl) (list newrow) db params)
                     (incf count)
                     (push newrow changed)
                     (when (and pg-ret-from rplan)
                       (let ((ret-ec (make-ectx
                                      :frame (row->frame allgroups (concat-rows newrow match-fr))
                                      :outers nil :db db :params params)))
                         (push (mapcar (lambda (p) (eval-expr (car p) ret-ec)) rplan)
                               ret-rows)))
                     (%fire-trigger-list db after-trs tkey :update setcols params
                                         r newrow))))))))
       (when (> count 0)
         (fk-enforce-parent-change db tname orig (asql-table-rows tbl) params :update)
         (when (fboundp 'sort-without-rowid-rows)
           (funcall 'sort-without-rowid-rows tbl))
         (db-mark-table-dirty db tname))
       (let ((changed (nreverse changed))
             (ret-rows (nreverse ret-rows)))
         (if rplan
             (make-exec-result :columns (mapcar #'cdr rplan)
                               :rows (if pg-ret-from
                                         ret-rows
                                         (mapcar (lambda (r)
                                                   (returning-eval rplan alias cnamev r
                                                                   db params))
                                                 changed))
                               :command-p t :tag (format nil "UPDATE ~D" count))
             (make-exec-result :command-p t :tag (format nil "UPDATE ~D" count))))))))

(defun exec-update (db stmt params)
  (when (and (not (postgres-dialect-p))
             (some #'%multi-col-set-p (stmt-update-sets stmt)))
    (error 'sql-unsupported-error
           :message "multi-column SET from subquery is not supported in SQLite mode"))
  (when (stmt-update-where stmt)
    (window-check-misuse (stmt-update-where stmt) "WHERE"))
  (dolist (s (stmt-update-sets stmt))
    (let ((e (%assignment-entry-expr s)))
      (when e
        (window-check-misuse e "UPDATE"))))
  (when (stmt-update-returning stmt)
    (dolist (it (stmt-update-returning stmt))
      (window-check-misuse (select-item-expr it) "RETURNING")))
  (let ((tname (stmt-update-table stmt)))
    (multiple-value-bind (kind target) (%lookup-dml-target db tname)
      (%check-delete-hidden-table-ref
       tname (stmt-update-alias stmt)
       (stmt-update-where stmt)
       (stmt-update-returning stmt)
       (stmt-update-from stmt)
       (loop for s in (stmt-update-sets stmt)
             for e = (%assignment-entry-expr s)
             when e collect e))
      (when (eq kind :view)
        (return-from exec-update (exec-update-view-instead-of db stmt params target)))
      (let* ((tbl target)
             (alias (or (stmt-update-alias stmt) tname)))
        (when (and (db-isolated-p db)
                   (asql-db-tx-active db)
                   (not (table-temp-p db tbl)))
          (multiple-value-bind (cte-hit cte-names)
              (%ctes-touch-temp-p db (stmt-update-ctes stmt))
            (when (or cte-hit
                      (and (stmt-update-from stmt)
                           (%from-touches-temp-p db (stmt-update-from stmt) cte-names))
                      (some (lambda (pair)
                              (let ((e (%assignment-entry-expr pair)))
                                (and e (%expr-touches-temp-p db e cte-names))))
                            (stmt-update-sets stmt))
                      (and (stmt-update-where stmt)
                           (%expr-touches-temp-p db (stmt-update-where stmt) cte-names)))
              (error 'sql-runtime-error :code "0A000"
                     :message "cannot execute UPDATE referencing a temporary table against a permanent table in an isolated transaction"))))
        (%ensure-table-rows-owned tbl db)
        (let ((fast-res (%exec-update-pk-fast db stmt params tname tbl alias)))
          (when fast-res
            (return-from exec-update fast-res)))
        (let ((in-fast-res (%exec-update-pk-in-fast db stmt params tname tbl alias)))
          (when in-fast-res
            (return-from exec-update in-fast-res)))
        (let* ((cnamev (table-col-name-vec tbl))
               (groups (list (cons alias cnamev)))
               (resolved (resolve-assignment-columns tbl (stmt-update-sets stmt)))
               (has-multi (some #'%multi-col-set-p resolved))
               (setcols (%resolved-set-column-names tbl resolved))
               (where (stmt-update-where stmt))
               (from (stmt-update-from stmt))
               (returning (stmt-update-returning stmt))
               (rplan nil)
               (from-allgroups nil)
               (ret-rows nil)
               (ret-pairs nil)
               (new-rows nil)
               (changed nil)
               (count 0))
          (when (and returning (null from))
            (setq rplan (returning-plan returning alias cnamev))
            (validate-returning-subqueries returning alias cnamev db))
          (when (and returning from (not (postgres-dialect-p)))
            (setq rplan (returning-plan returning alias cnamev)))
          (when (trigger-fire-enabled-p db (asql-table-name tbl) :update setcols)
            (when (and (not has-multi) (postgres-dialect-p) returning from)
              (let ((src (build-from from db params nil)))
                (validate-returning-subqueries returning alias cnamev db (rsource-groups src))))
            (return-from exec-update
              (progn
                (db-mark-dirty-structural db t)
                (if has-multi
                    (%exec-update-triggered-multi-col db stmt params tbl alias cnamev
                                                      groups resolved setcols)
                    (exec-update-triggered db stmt params)))))
          (if from
              ;; UPDATE ... FROM: nested loop of every target row against the FROM
              ;; sources; the first matching source row updates the target row (SQLite
              ;; leaves the choice unspecified, this picks a deterministic first match)
              (let* ((src (build-from from db params nil))
                     (fgroups (rsource-groups src))
                     (frows (rsource-rows src))
                     (allgroups (append groups fgroups)))
                (setq from-allgroups allgroups)
                (when has-multi
                  (%validate-multi-col-subqueries resolved alias cnamev db fgroups))
                (when returning
                  (validate-returning-subqueries returning alias cnamev db fgroups)
                  (when (postgres-dialect-p)
                    (setq rplan (%returning-plan-groups returning allgroups))))
                (dolist (r (asql-table-rows tbl))
                  (let ((match nil)
                        (match-fr nil))
                    (dolist (fr frows)
                      (unless match
                        (let ((ec (make-ectx :frame (row->frame allgroups (concat-rows r fr))
                                             :outers nil :db db :params params)))
                          (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                            (setq match ec
                                  match-fr fr)))))
                    (if match
                        (let ((nr (vec-copy r)))
                          (%apply-update-assignments tbl nr resolved match db params)
                          (compute-generated-columns tbl nr db params)
                          (incf count)
                          (push nr changed)
                          (push nr new-rows)
                          (when (and (postgres-dialect-p) rplan)
                            (push (cons nr match-fr) ret-pairs)))
                        (push r new-rows))))
                (when (and (postgres-dialect-p) rplan)
                  (setq ret-pairs (nreverse ret-pairs))))
              (progn
                (when has-multi
                  (%validate-multi-col-subqueries resolved alias cnamev db))
                (dolist (r (asql-table-rows tbl))
                  (let* ((frame (row->frame groups r))
                         (ec (make-ectx :frame frame :outers nil :db db :params params)))
                    (if (or (null where) (sql-truthy-p (eval-expr where ec)))
                        (let ((nr (vec-copy r)))
                          (%apply-update-assignments tbl nr resolved ec db params)
                          (compute-generated-columns tbl nr db params)
                          (incf count)
                          (push nr changed)
                          (push nr new-rows))
                        (push r new-rows))))))
        (setq new-rows (nreverse new-rows)
              changed (nreverse changed))
        (when (> count 0)
          (when (fboundp 'fts5-reject-locale-blob)
            (funcall 'fts5-reject-locale-blob db tbl changed))
          ;; NOT NULL / CHECK / FOREIGN KEY only apply to the rows this UPDATE
          ;; rewrote; skip full-table uniqueness, snapshot-all-table-rows, and
          ;; fk-enforce-parent-change when no updated column affects them.
          (let* ((cols (asql-table-columns tbl))
                 (tidxs (%resolved-target-indices resolved))
                 (tnames setcols)
                 (has-gen (dotimes (i (length cols) nil)
                            (when (colinfo-generated-expr (aref cols i))
                              (return t))))
                 (touches-unique
                   (or has-gen
                       (let ((ih (asql-db-indexes db))
                             (tbl-name (asql-table-name tbl)))
                         (or (some (lambda (ucs)
                                     (some (lambda (ci) (member ci tidxs :test #'=)) ucs))
                                   (unique-constraint-columns tbl))
                             (and ih
                                  (let ((hit nil))
                                    (maphash (lambda (in ix)
                                               (declare (ignore in))
                                               (when (and (not hit)
                                                          (string= (asql-index-table ix) tbl-name)
                                                          (or (asql-index-key-exprs ix)
                                                              (and (asql-index-unique ix)
                                                                   (or (asql-index-predicate ix)
                                                                       (some (lambda (cn)
                                                                               (member cn tnames :test #'string=))
                                                                             (asql-index-columns ix))))))
                                                 (setq hit t)))
                                             ih)
                                    hit))))))
                 (touches-parent-fk
                   (and (asql-db-foreign-keys db)
                        (or has-gen
                            (let ((specs (fk-child-specs-referencing db tname tbl)))
                              (when specs
                                (some (lambda (sp)
                                        (let ((pcols (third (third sp))))
                                          (or (null pcols)
                                              (some (lambda (pc) (member pc tnames :test #'string=))
                                                    pcols))))
                                      specs))))))
                 (touches-child-fk
                   (and (asql-db-foreign-keys db)
                        (or has-gen
                            (or (some (lambda (ci) (colinfo-fks (aref cols ci))) tidxs)
                                (some (lambda (tfk)
                                        (some (lambda (cn) (member cn tnames :test #'string=))
                                              (first tfk)))
                                      (asql-table-foreign-keys tbl))))))
                 (self-fk-cascade-p
                   (and touches-parent-fk
                        (some (lambda (spec)
                                (or (eq (%fk-find-parent-table db tbl (second spec)) tbl)
                                    (and (not (table-temp-p db tbl))
                                         (string= (second spec) tname))))
                              (table-fk-list tbl)))))
            (if touches-unique
                (validate-row-set tbl new-rows changed db params self-fk-cascade-p)
                (let ((ncols (length cols))
                      (strict-p (asql-table-strict tbl))
                      (pg-p (postgres-dialect-p))
                      (affs (unless (or (asql-table-strict tbl) (postgres-dialect-p))
                              (%cached-table-affs cols))))
                  (dolist (r changed)
                    (dotimes (i ncols)
                      (let ((c (aref cols i)))
                        (cond
                          (strict-p
                           (setf (aref r i) (strict-check-value (asql-table-name tbl) c (aref r i))))
                          (pg-p
                           (let* ((ov (aref r i))
                                  (nv (pg-check-column-value (asql-table-name tbl) c ov)))
                             (unless (eq nv ov) (setf (aref r i) nv))))
                          (t
                           (let ((aff (aref affs i)))
                             (unless (eq aff :blob)
                               (let* ((ov (aref r i))
                                      (nv (sql-apply-affinity ov aff)))
                                 (unless (eq nv ov) (setf (aref r i) nv)))))))
                        (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
                          (error 'sql-runtime-error :code "23502"
                                 :message (format nil "NOT NULL constraint failed: ~A.~A"
                                                  (asql-table-name tbl) (colinfo-name c)))))))
                  (when (%table-has-checks-p tbl)
                    (validate-checks tbl changed db params))
                  (when touches-child-fk
                    (validate-foreign-keys tbl changed db nil :replace new-rows self-fk-cascade-p))))
            (when (and from (postgres-dialect-p) rplan)
              (setq ret-rows
                    (mapcar (lambda (pr)
                              (let ((ret-ec (make-ectx
                                             :frame (row->frame from-allgroups (concat-rows (car pr) (cdr pr)))
                                             :outers nil :db db :params params)))
                                (mapcar (lambda (p) (eval-expr (car p) ret-ec)) rplan)))
                            ret-pairs)))
            (if touches-parent-fk
                (let ((snap (snapshot-all-table-rows db))
                      (old (asql-table-rows tbl))
                      (sorted (sort-without-rowid-row-list tbl new-rows)))
                  (setf (asql-table-rows tbl) sorted)
                  (clear-table-row-caches tbl)
                  (handler-case
                      (progn
                        (fk-enforce-parent-change db tname old new-rows params :update nil tbl)
                        (when self-fk-cascade-p
                          (let ((post (asql-table-rows tbl)))
                            (validate-foreign-keys tbl post db nil :replace post))))
                    (error (e) (when snap (restore-table-rows-snapshot snap)) (error e)))
                  (sort-without-rowid-rows tbl))
                (progn
                  (setf (asql-table-rows tbl) (sort-without-rowid-row-list tbl new-rows))
                  (clear-table-row-caches tbl)))))
        (when (zerop count)
          (setf (asql-table-rows tbl) (sort-without-rowid-row-list tbl new-rows)))
        (clear-table-row-caches tbl)
        (when (> count 0) (db-mark-table-dirty db tname))
        (if rplan
            (make-exec-result :columns (mapcar #'cdr rplan)
                              :rows (if (and from (postgres-dialect-p))
                                        ret-rows
                                        (mapcar (lambda (r)
                                                  (returning-eval rplan alias cnamev r
                                                                  db params))
                                                changed))
                              :command-p t :tag (format nil "UPDATE ~D" count))
            (make-exec-result :command-p t :tag (format nil "UPDATE ~D" count))))))))

(defparameter *delete-0-0-result*
  (make-exec-result :command-p t :tag "DELETE 0"))

(defparameter *delete-0-1-result*
  (make-exec-result :command-p t :tag "DELETE 1"))

(defvar *delete-pk-row-cache* (make-hash-table :test 'eq)
  "Cache mapping asql-table -> #(rows-head pk-col pk->cell prev-ht last-cell) for
O(1) single-row INTEGER PRIMARY KEY DELETE lookup and unlink.")

(defun %table-has-incoming-fk-p (db parent-table &optional parent-tbl)
  "T when any table in DB (including TEMP tables) declares a FOREIGN KEY
referencing PARENT-TABLE (or specifically PARENT-TBL when supplied).
Permanent child tables never bind to TEMP parent tables."
  (let* ((target (or parent-tbl
                     (find-table-for-query db parent-table)
                     (find-table db parent-table)))
         (target-temp-p (and target (table-temp-p db target))))
    (when (and (not target-temp-p) (asql-db-tables db))
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (dolist (spec (%fk-table-all-specs v))
                   (when (string= (second spec) parent-table)
                     (return-from %table-has-incoming-fk-p t))))
               (asql-db-tables db)))
    (let ((tt (asql-db-temp-tables db)))
      (when (and tt (> (hash-table-count tt) 0))
        (maphash (lambda (k v)
                   (declare (ignore k))
                   (dolist (spec (%fk-table-all-specs v))
                     (when (and (string= (second spec) parent-table)
                                (or (null target)
                                    (eq (%fk-find-parent-table db v (second spec)) target)))
                       (return-from %table-has-incoming-fk-p t))))
                 tt))))
  nil)

(defun %exec-delete-pk-fast (db stmt params tname tbl alias)
  "O(1) indexed single-row INTEGER PRIMARY KEY DELETE fast path.
Returns *DELETE-0-1-RESULT* or *DELETE-0-0-RESULT* on success, or NIL to fall
through to general EXEC-DELETE with zero mutation."
  (let ((returning (stmt-delete-returning stmt))
        (ctes (stmt-delete-ctes stmt))
        (using (asql.sql::stmt-delete-using stmt))
        (where (stmt-delete-where stmt)))
    (when (or returning ctes using (null where))
      (return-from %exec-delete-pk-fast nil)))
  (when (or (%sql-name-has-dot-p tname)
            (asql-db-deferred-fk-pending db)
            (asql-table-without-rowid tbl))
    (return-from %exec-delete-pk-fast nil))
  (let ((att (asql-db-attached db))
        (tt (asql-db-temp-tables db))
        (fts (asql-db-fts-tables db))
        (trg (asql-db-triggers db))
        (ttrg (asql-db-temp-triggers db)))
    (when (or (and att (> (hash-table-count att) 0))
              (and tt (> (hash-table-count tt) 0))
              (and fts (> (hash-table-count fts) 0))
              (and trg (> (hash-table-count trg) 0))
              (and ttrg (> (hash-table-count ttrg) 0)))
      (return-from %exec-delete-pk-fast nil)))
  (when (and (asql-db-foreign-keys db)
             (%table-has-incoming-fk-p db tname tbl))
    (return-from %exec-delete-pk-fast nil))
  ;; Verify table has a single-column ascending INTEGER PRIMARY KEY.
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (pk-col nil))
    (dotimes (i ncols)
      (let ((ci (aref cols i)))
        (when (colinfo-primary-key ci)
          (when (or pk-col
                    (colinfo-pk-desc ci)
                    (not (string-equal (or (colinfo-type ci) "") "INTEGER")))
            (return-from %exec-delete-pk-fast nil))
          (setq pk-col i))))
    (unless pk-col
      (return-from %exec-delete-pk-fast nil))
    ;; Confirm WHERE is strictly `<pk-col> = <lit-or-$N>` yielding an integer.
    (let ((key-expr (%update-pk-extract-eq (stmt-delete-where stmt) alias cols pk-col)))
      (unless key-expr
        (return-from %exec-delete-pk-fast nil))
      (let ((pk-val nil)
            (pk-ok nil))
        (cond
          ((asql.sql::lit-expr-p key-expr)
           (setq pk-val (asql.sql::lit-expr-value key-expr) pk-ok t))
          ((asql.sql::param-expr-p key-expr)
           (let ((idx (asql.sql::param-expr-index key-expr)))
             (when (and idx (vectorp params) (<= idx (length params)))
               (setq pk-val (aref params (1- idx)) pk-ok t)))))
        (unless (and pk-ok (integerp pk-val))
          (return-from %exec-delete-pk-fast nil))
        ;; Verify any indexes on this table are plain (no expressions/predicates).
        (let ((ih (asql-db-indexes db)))
          (when (and ih (> (hash-table-count ih) 0))
            (maphash (lambda (iname ix)
                       (declare (ignore iname))
                       (when (string= (asql-index-table ix) tname)
                         (when (or (asql-index-key-exprs ix)
                                   (asql-index-predicate ix))
                           (return-from %exec-delete-pk-fast nil))
                         (let ((positions (index-positions ix tbl)))
                           (when (or (null positions) (member nil positions))
                             (return-from %exec-delete-pk-fast nil)))))
                     ih)))
        ;; Look up the matching row cons cell (and its predecessor) in O(1).
        (%ensure-table-rows-owned tbl db)
        (let* ((rows (asql-table-rows tbl))
               (ent (gethash tbl *delete-pk-row-cache*))
               (ht nil)
               (prev-ht nil)
               (last-cell nil))
          (unless rows
            (setq *exec-update-pk-fast-hit* t)
            (return-from %exec-delete-pk-fast *delete-0-0-result*))
          (if (and ent
                   (eq (svref ent 0) rows)
                   (eql (svref ent 1) pk-col)
                   (let ((lc (svref ent 4)))
                     (and lc (null (cdr lc)))))
              (setq ht (svref ent 2)
                    prev-ht (svref ent 3)
                    last-cell (svref ent 4))
              (progn
                (setq ht (make-hash-table :test 'eql)
                      prev-ht (make-hash-table :test 'eq))
                (let ((prev nil))
                  (do ((cell rows (cdr cell)))
                      ((null cell))
                    (setf (gethash cell prev-ht) prev)
                    (setq last-cell cell)
                    (let ((k (aref (car cell) pk-col)))
                      (when (integerp k)
                        (setf (gethash k ht) cell)))
                    (setq prev cell)))
                (when (>= (hash-table-count *delete-pk-row-cache*) 128)
                  (clrhash *delete-pk-row-cache*))
                (let ((new-ent (make-array 5)))
                  (setf (aref new-ent 0) rows
                        (aref new-ent 1) pk-col
                        (aref new-ent 2) ht
                        (aref new-ent 3) prev-ht
                        (aref new-ent 4) last-cell
                        ent new-ent)
                  (setf (gethash tbl *delete-pk-row-cache*) new-ent))))
          (let ((cell (gethash pk-val ht)))
            (unless cell
              (setq *exec-update-pk-fast-hit* t)
              (return-from %exec-delete-pk-fast *delete-0-0-result*))
            ;; Commit point: unlink CELL from the live row list spine.
            (let ((prev-cell (gethash cell prev-ht))
                  (next-cell (cdr cell)))
              (if prev-cell
                  (setf (cdr prev-cell) next-cell)
                  (setf (asql-table-rows tbl) next-cell))
              (when next-cell
                (setf (gethash next-cell prev-ht) prev-cell))
              (remhash cell prev-ht)
              (remhash pk-val ht)
              (cond
                ((null (asql-table-rows tbl))
                 (setf (asql-table-max-rowid tbl) 0)
                 (remhash tbl *delete-pk-row-cache*))
                (t
                 (setf (svref ent 0) (asql-table-rows tbl))
                 (when (eq cell last-cell)
                   (setf (svref ent 4) prev-cell))))
              ;; Keep *update-pk-row-cache* consistent with the removed cell.
              (let ((uent (gethash tbl *update-pk-row-cache*)))
                (when (and uent (eq (svref uent 0) rows))
                  (if (null (asql-table-rows tbl))
                      (remhash tbl *update-pk-row-cache*)
                      (progn
                        (remhash pk-val (svref uent 2))
                        (setf (svref uent 0) (asql-table-rows tbl))
                        (when (eq cell (svref uent 3))
                          (setf (svref uent 3) prev-cell))))))
              (clear-table-row-caches tbl)
              (let ((tname-dirty (if (%sql-name-has-dot-p tname)
                                     (db-catalog-key db tname)
                                     tname)))
                (if (asql-db-shared db)
                    (db-mark-table-dirty db tname-dirty)
                    (when (asql-db-pager db)
                      (let ((dht (asql-db-dirty-tables db)))
                        (when (and dht (not (gethash tname-dirty dht)))
                          (setf (gethash tname-dirty dht) t)))))
                (if (null (asql-table-rows tbl))
                    (db-mark-dirty-structural db t)
                    (db-record-dirty-delete db tname-dirty cell)))
              (setq *exec-update-pk-fast-hit* t)
              *delete-0-1-result*)))))))

(defun %try-exec-delete-pk-fast-direct (db stmt params)
  "Invoke %EXEC-DELETE-PK-FAST directly from EXEC-STATEMENT when safe.
Returns the exec-result and sets *EXEC-UPDATE-PK-FAST-HIT* on hit, or NIL with
zero mutation."
  (when (and (null (stmt-delete-ctes stmt))
             (null (asql.sql::stmt-delete-using stmt))
             (null (stmt-delete-returning stmt))
             (null (asql-db-deferred-fk-pending db))
             (let ((att (asql-db-attached db)))
               (or (null att) (= (hash-table-count att) 0))))
    (let* ((pv (cond ((null params) nil)
                     ((vectorp params) params)
                     (t (coerce params 'vector))))
           (tname (stmt-delete-table stmt))
           (tbl (and tname (gethash tname (asql-db-tables db)))))
      (when tbl
        (let ((res (%exec-delete-pk-fast db stmt pv tname tbl
                                         (or (stmt-delete-alias stmt) tname))))
          (when res
            (when (= *trigger-depth* 0)
              (if (eq res *delete-0-1-result*)
                  (setf (asql-db-last-changes db) 1
                        (asql-db-total-changes db)
                        (+ (or (asql-db-total-changes db) 0) 1))
                  (setf (asql-db-last-changes db) 0)))
            res))))))

(defun %collect-from-clause-aliases (from)
  "Return a list of exposed relation/alias names in FROM-clause AST node FROM."
  (cond
    ((null from) nil)
    ((consp from) (mapcan #'%collect-from-clause-aliases from))
    ((asql.sql::table-ref-p from)
     (list (or (asql.sql::table-ref-alias from)
               (asql.sql::table-ref-name from))))
    ((asql.sql::subquery-ref-p from)
     (when (asql.sql::subquery-ref-alias from)
       (list (asql.sql::subquery-ref-alias from))))
    ((asql.sql::join-ref-p from)
     (nconc (%collect-from-clause-aliases (asql.sql::join-ref-left from))
            (%collect-from-clause-aliases (asql.sql::join-ref-right from))))
    (t nil)))

(defun %check-delete-hidden-table-ref (tname raw-alias where returning &optional using extra-exprs)
  "In PostgreSQL dialect, when DELETE/UPDATE declares an alias that hides the base
table name, reject references to the hidden table name in WHERE, RETURNING, or
EXTRA-EXPRS (outside subqueries) with SQLSTATE 42P01, unless USING/FROM exposes
that name.  Uses case-sensitive STRING= so quoted aliases like AS \"T\" stay
distinct from unquoted t."
  (when (and (postgres-dialect-p) raw-alias)
    (multiple-value-bind (schema base) (db-schema-qualifier tname)
      (declare (ignore schema))
      (let ((using-names (when using (%collect-from-clause-aliases using))))
        (unless (or (string= raw-alias base)
                    (member base using-names :test #'string=)
                    (member tname using-names :test #'string=))
          (flet ((check-table-ref (tbl-ref)
                   (when (and tbl-ref
                              (or (string= tbl-ref base)
                                  (string= tbl-ref tname)))
                     (error 'sql-runtime-error :code "42P01"
                            :message (format nil "invalid reference to FROM-clause entry for table \"~A\""
                                             base)))))
            (flet ((check-expr (expr)
                     (when expr
                       (walk-expr (lambda (e)
                                    (cond
                                      ((col-expr-p e)
                                       (check-table-ref (col-expr-table e)))
                                      ((star-expr-p e)
                                       (check-table-ref (star-expr-table e)))))
                                  expr))))
              (check-expr where)
              (dolist (e extra-exprs)
                (check-expr e))
              (dolist (it returning)
                (check-expr (select-item-expr it))))))))))

(defun exec-delete (db stmt params)
  (when (stmt-delete-where stmt)
    (window-check-misuse (stmt-delete-where stmt) "WHERE"))
  (when (stmt-delete-returning stmt)
    (dolist (it (stmt-delete-returning stmt))
      (window-check-misuse (select-item-expr it) "RETURNING")))
  (let ((tname (stmt-delete-table stmt))
        (using (asql.sql::stmt-delete-using stmt)))
    (multiple-value-bind (kind target) (%lookup-dml-target db tname)
      (%check-delete-hidden-table-ref tname (stmt-delete-alias stmt)
                                      (stmt-delete-where stmt)
                                      (stmt-delete-returning stmt)
                                      using)
      (when (eq kind :view)
        (return-from exec-delete (exec-delete-view-instead-of db stmt params target)))
      (let* ((tbl target)
             (alias (or (stmt-delete-alias stmt) tname)))
        (when (and (db-isolated-p db)
                   (asql-db-tx-active db)
                   (not (table-temp-p db tbl)))
          (multiple-value-bind (cte-hit cte-names)
              (%ctes-touch-temp-p db (stmt-delete-ctes stmt))
            (when (or cte-hit
                      (and using (%from-touches-temp-p db using cte-names))
                      (and (stmt-delete-where stmt)
                           (%expr-touches-temp-p db (stmt-delete-where stmt) cte-names)))
              (error 'sql-runtime-error :code "0A000"
                     :message "cannot execute DELETE referencing a temporary table against a permanent table in an isolated transaction"))))
        (%ensure-table-rows-owned tbl db)
        (let ((fast-res (%exec-delete-pk-fast db stmt params tname tbl alias)))
          (when fast-res
            (return-from exec-delete fast-res)))
        (let* ((cnamev (table-col-name-vec tbl))
               (groups (list (cons alias cnamev)))
               (where (stmt-delete-where stmt))
               (returning (stmt-delete-returning stmt))
               (rplan nil)
               (new-rows nil)
               (gone nil)
               (ret-rows nil)
               (count 0))
          (when (trigger-fire-enabled-p db (asql-table-name tbl) :delete)
            (when using
              (error 'sql-unsupported-error
                     :message "DELETE ... USING on a table with DELETE triggers is not supported"))
            (db-mark-dirty-structural db t)
            (return-from exec-delete (exec-delete-triggered db stmt params)))
          (if using
              ;; DELETE ... USING: nested loop matching UPDATE ... FROM; each
              ;; target row is deleted at most once (first matching USING row).
              (let* ((src (build-from using db params nil))
                     (fgroups (rsource-groups src))
                     (frows (rsource-rows src))
                     (allgroups (append groups fgroups)))
                (when returning
                  (validate-returning-subqueries returning alias cnamev db fgroups)
                  (setq rplan (%returning-plan-groups returning allgroups)))
                (dolist (r (asql-table-rows tbl))
                  (let ((match nil))
                    (dolist (fr frows)
                      (unless match
                        (let ((ec (make-ectx :frame (row->frame allgroups (concat-rows r fr))
                                             :outers nil :db db :params params)))
                          (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                            (setq match ec)))))
                    (if match
                        (progn
                          (incf count)
                          (push r gone)
                          (when rplan
                            (push (mapcar (lambda (p) (eval-expr (car p) match)) rplan)
                                  ret-rows)))
                        (push r new-rows))))
                (setq ret-rows (nreverse ret-rows)))
              (progn
                (when returning
                  (setq rplan (returning-plan returning alias cnamev))
                  (validate-returning-subqueries returning alias cnamev db))
                (dolist (r (asql-table-rows tbl))
                  (let* ((frame (row->frame groups r))
                         (ec (make-ectx :frame frame :outers nil :db db :params params)))
                    (if (or (null where) (sql-truthy-p (eval-expr where ec)))
                        (progn (incf count) (push r gone))
                        (push r new-rows))))))
          (setq new-rows (nreverse new-rows)
                gone (nreverse gone))
          ;; a child row still pointing at a deleted parent key refuses the DELETE,
          ;; unless the foreign key cascades, nulls, or defaults the child column
          (when (> count 0)
            (let ((snap (and (asql-db-foreign-keys db) (snapshot-all-table-rows db)))
                  (old (asql-table-rows tbl))
                  (sorted (sort-without-rowid-row-list tbl new-rows)))
              (setf (asql-table-rows tbl) sorted)
              (clear-table-row-caches tbl)
              (handler-case (fk-enforce-parent-change db tname old new-rows params :delete nil tbl)
                (error (e) (when snap (restore-table-rows-snapshot snap)) (error e)))
              (sort-without-rowid-rows tbl)))
          (when (zerop count)
            (setf (asql-table-rows tbl) (sort-without-rowid-row-list tbl new-rows)))
          (when (null (asql-table-rows tbl))
            (setf (asql-table-max-rowid tbl) 0))
          (clear-table-row-caches tbl)
          (when (> count 0)
            (db-mark-dirty-structural db t)
            (db-mark-table-dirty db tname))
          (if rplan
              (make-exec-result :columns (mapcar #'cdr rplan)
                                :rows (if using
                                          ret-rows
                                          (mapcar (lambda (r)
                                                    (returning-eval rplan alias cnamev r
                                                                    db params))
                                                  gone))
                                :command-p t :tag (format nil "DELETE ~D" count))
              (make-exec-result :command-p t :tag (format nil "DELETE ~D" count))))))))

(defun fk-value-keys (rows colidx)
  "Hash of the value keys held by ROWS' column COLIDX (NULLs skipped)."
  (let ((ht (make-hash-table :test 'equal)))
    (dolist (r rows)
      (let ((v (aref r colidx)))
        (unless (sql-null-p v) (setf (gethash (sql-value-key v) ht) t))))
    ht))

(defun fk-child-specs-referencing (db parent-table &optional parent-tbl)
  "Every FOREIGN KEY in DB (including TEMP tables) that points at PARENT-TABLE
(or specifically PARENT-TBL when supplied), as (CHILD-TABLE CHILD-COLIDX FK-SPEC),
where FK-SPEC is the TABLE-FK-LIST entry (CHILD-COLIDX-OR-LIST PARENT-TABLE
PARENT-COLS ON-DELETE DEFERRABLE INITIALLY-DEFERRED [ON-UPDATE [MATCH-TYPE]]).
When PARENT-TBL is omitted, permanent tables are preferred over shadowing TEMP
tables (falling back to a TEMP table only when no permanent table exists).
Permanent child tables never bind to TEMP parent tables; TEMP child tables
resolve TEMP parents before permanent parents."
  (let* ((target (or parent-tbl
                     (find-table db parent-table)
                     (gethash parent-table (db-temp-tables db))))
         (target-temp-p (and target (table-temp-p db target)))
         (out nil))
    (when (and (not target-temp-p) (asql-db-tables db))
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (dolist (spec (%fk-table-all-specs v))
                   (when (string= (second spec) parent-table)
                     (push (list v (first spec) spec) out))))
               (asql-db-tables db)))
    (let ((tt (asql-db-temp-tables db)))
      (when (and tt (> (hash-table-count tt) 0))
        (maphash (lambda (k v)
                   (declare (ignore k))
                   (dolist (spec (%fk-table-all-specs v))
                     (when (and (string= (second spec) parent-table)
                                (or (null target)
                                    (eq (%fk-find-parent-table db v (second spec)) target)))
                       (push (list v (first spec) spec) out))))
                 tt)))
    (nreverse out)))

(defvar *fk-cascade-depth* 0
  "Current recursion depth of ON DELETE CASCADE / SET NULL.")

(defvar *fk-cascade-state* nil
  "When non-NIL inside FK-ENFORCE-PARENT-CHANGE, a mutable cons
(DEFERRED-VALIDATIONS . DEFERRED-NO-ACTION) shared across all recursive frames
and drained once by the outermost frame.")

(defun snapshot-all-table-rows (db)
  "Shallow copy of every table's row list (including TEMP tables), to roll a failed cascade back."
  (let ((out nil))
    (when (asql-db-tables db)
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (push (cons v (copy-list (asql-table-rows v))) out))
               (asql-db-tables db)))
    (let ((tt (asql-db-temp-tables db)))
      (when (and tt (> (hash-table-count tt) 0))
        (maphash (lambda (k v)
                   (declare (ignore k))
                   (push (cons v (copy-list (asql-table-rows v))) out))
                 tt)))
    out))

(defun restore-table-rows-snapshot (snap)
  "Install the row lists captured by SNAPSHOT-ALL-TABLE-ROWS."
  (dolist (p snap)
    (setf (asql-table-rows (car p)) (cdr p)
          (asql-table-rows-shared-p (car p)) nil)
    (clear-table-row-caches (car p)))
  (values))

(defun fk-tuple-keys (rows colidxs &optional colls)
  "Hash of non-NULL key tuples held by ROWS over COLIDXS."
  (let ((ht (make-hash-table :test 'equal)))
    (dolist (r rows ht)
      (let ((k (%fk-tuple-key r colidxs colls)))
        (when k (setf (gethash k ht) t))))))

(defun fk-removed-tuple-keys (old-rows new-rows colidxs &optional colls)
  "Hash of key tuples OLD-ROWS hold over COLIDXS that NEW-ROWS no longer hold."
  (let ((gone (fk-tuple-keys old-rows colidxs colls))
        (live (fk-tuple-keys new-rows colidxs colls))
        (removed (make-hash-table :test 'equal)))
    (maphash (lambda (k v)
               (declare (ignore v))
               (unless (nth-value 1 (gethash k live))
                 (setf (gethash k removed) t)))
             gone)
    removed))

(defun fk-row-removed-tuple-p (row colidxs removed &optional colls)
  "T when ROW's COLIDXS hold a non-NULL key tuple present in REMOVED."
  (let ((k (%fk-tuple-key row colidxs colls)))
    (and k (nth-value 1 (gethash k removed)))))

(defun fk-update-key-map (old-rows new-rows pidxs key-changes &optional colls)
  "Hash mapping OLD-KEY -> NEW-VALS-LIST for parent rows whose key columns
changed value, or NIL when 1-to-1 pairing is unavailable.  In PostgreSQL
dialect mode, a non-NaN float sign-bit change (e.g. -0.0d0 -> +0.0d0, which
share SQL-VALUE-KEY) is also recorded so ON UPDATE CASCADE propagates the new
sign bit."
  (let ((pairs (cond
                 (key-changes key-changes)
                 ((= (length old-rows) (length new-rows))
                  (let ((acc nil))
                    (do ((os old-rows (cdr os))
                         (ns new-rows (cdr ns)))
                        ((null os) (nreverse acc))
                      (unless (eq (car os) (car ns))
                        (push (cons (car os) (car ns)) acc)))))
                 (t :none)))
        (pg-p (postgres-dialect-p)))
    (unless (eq pairs :none)
      (let ((ht (make-hash-table :test 'equal)))
        (dolist (p pairs ht)
          (let* ((orow (car p))
                 (nrow (cdr p))
                 (ok (%fk-tuple-key orow pidxs colls))
                 (nk (%fk-tuple-key nrow pidxs colls)))
            (when (and ok
                       (or (not (equal ok nk))
                           (and nk pg-p
                                (fboundp '%fk-float-sign-changed-p)
                                (%fk-float-sign-changed-p orow nrow pidxs))))
              (setf (gethash ok ht) (%fk-tuple-vals nrow pidxs)))))))))

(defun %fk-child-default-vals (ctbl cidxs db params)
  "Evaluate the DEFAULT expression (or +SQL-NULL+) for each column in CIDXS."
  (let ((cols (asql-table-columns ctbl))
        (ec (make-ectx :frame (make-rowframe :groups nil) :db db :params params)))
    (mapcar (lambda (ci)
              (let ((d (colinfo-default (aref cols ci))))
                (if d (eval-expr d ec) +sql-null+)))
            cidxs)))

(defun %fk-format-violation (ctbl cidxs ptable pcols)
  (if (null (cdr cidxs))
      (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
              (asql-table-name ctbl)
              (%fk-format-child-cols ctbl cidxs)
              ptable (first pcols))
      (format nil "FOREIGN KEY constraint failed: ~A(~A) references ~A(~{~A~^, ~})"
              (asql-table-name ctbl)
              (%fk-format-child-cols ctbl cidxs)
              ptable pcols)))

(defun fk-enforce-parent-change (db ptable old-rows new-rows &optional params (event :delete) key-changes parent-tbl)
  "Apply the referential actions of PTABLE's child FOREIGN KEYs after a DELETE
or UPDATE (EVENT is :delete or :update) changed PTABLE's rows from OLD-ROWS to
NEW-ROWS.  Supports single and composite foreign keys, ON DELETE/UPDATE CASCADE,
SET NULL, SET DEFAULT, RESTRICT, and NO ACTION (deferred for DEFERRABLE
INITIALLY DEFERRED keys).

Ordering guarantees across multi-FK child tables and recursive cascade trees:
- Phase 0: RESTRICT fires immediately against pre-action child rows.
- Phase 1: Snapshot each child table's original rows and plan ALL CASCADE,
  SET NULL, and SET DEFAULT matches against those unmodified rows (NO ACTION
  is pushed onto *FK-DEFERRED-NO-ACTION*).
- Phase 2a: Apply mutations to ALL sibling child tables before recursing.
- Phase 2b: Recurse on queued delete/update transitions.
- Phase 3 (outermost frame): Validate post-action constraints on modified tables.
- Phase 4 (outermost frame): Evaluate all queued NO ACTION checks against
  post-cascade child rows."
  (when (and db (asql-db-foreign-keys db) old-rows)
    (when (> *fk-cascade-depth* 64)
      (error 'sql-runtime-error :code "54001"
             :message "FOREIGN KEY cascade depth exceeded"))
    (let* ((outer-p (null *fk-cascade-state*))
           (*fk-cascade-state* (or *fk-cascade-state* (cons nil nil)))
           (specs (fk-child-specs-referencing db ptable parent-tbl)))
      (when specs
        (let ((ctbl-plans (make-hash-table :test 'eq))
              (plan-order nil)
              (resolved-specs nil)
              (pending-recursions nil))
          ;; Phase 0: resolve every spec, snapshot each child table's original
          ;; rows once, and enforce RESTRICT immediately.
          (dolist (spec specs)
            (let* ((ctbl (first spec))
                   (fkspec (third spec))
                   (cidxs (%fk-spec-child-cols fkspec))
                   (action (%fk-spec-action ctbl fkspec event)))
              (multiple-value-bind (ptbl pcols pidxs)
                  (%fk-resolve-parent-cols db ctbl fkspec)
                (let* ((pcolls (%fk-col-collations ptbl pidxs))
                       (removed (fk-removed-tuple-keys old-rows new-rows pidxs pcolls))
                       (umap (when (eq event :update)
                               (fk-update-key-map old-rows new-rows pidxs key-changes pcolls)))
                       (affected-ht (if (and (eq event :update) umap
                                             (member action '(:cascade :restrict :set-null :set-default)))
                                        umap
                                        removed))
                       (plan (gethash ctbl ctbl-plans)))
                  (unless plan
                    (setq plan (list (asql-table-rows ctbl)
                                     (make-hash-table :test 'eql)
                                     (make-hash-table :test 'eql)))
                    (setf (gethash ctbl ctbl-plans) plan)
                    (push ctbl plan-order))
                  (let ((orig-rows (first plan)))
                    (when (and (> (hash-table-count affected-ht) 0)
                               (some (lambda (r)
                                       (fk-row-removed-tuple-p r cidxs affected-ht pcolls))
                                     orig-rows))
                      (when (eq action :restrict)
                        (error 'sql-runtime-error :code "23503"
                               :message (%fk-format-violation ctbl cidxs ptable pcols)))
                      (push (list ctbl fkspec cidxs action pcols pcolls affected-ht umap plan)
                            resolved-specs)))))))
          (setq plan-order (nreverse plan-order)
                resolved-specs (nreverse resolved-specs))
          ;; Phase 1: plan all non-RESTRICT matches against each child table's
          ;; unmodified original rows.
          (dolist (rs resolved-specs)
            (let* ((ctbl (first rs))
                   (fkspec (second rs))
                   (cidxs (third rs))
                   (action (fourth rs))
                   (pcols (fifth rs))
                   (pcolls (sixth rs))
                   (affected-ht (seventh rs))
                   (umap (eighth rs))
                   (plan (ninth rs))
                   (orig-rows (first plan))
                   (deleted-ht (second plan))
                   (patch-ht (third plan)))
              (cond
                ((and (eq event :delete) (eq action :cascade))
                 (let ((idx 0))
                   (dolist (r orig-rows)
                     (when (fk-row-removed-tuple-p r cidxs affected-ht pcolls)
                       (setf (gethash idx deleted-ht) t))
                     (incf idx))))
                ((and (eq event :update) (eq action :cascade))
                 (when (null umap)
                   (error 'sql-runtime-error :code "23503"
                          :message (%fk-format-violation ctbl cidxs ptable pcols)))
                 (let ((idx 0))
                   (dolist (r orig-rows)
                     (let* ((rk (%fk-tuple-key r cidxs pcolls))
                            (nvals (and rk (gethash rk umap))))
                       (when nvals
                         (push (cons cidxs nvals) (gethash idx patch-ht))))
                     (incf idx))))
                ((eq action :set-null)
                 (let ((nvals (make-list (length cidxs) :initial-element +sql-null+))
                       (idx 0))
                   (dolist (r orig-rows)
                     (when (fk-row-removed-tuple-p r cidxs affected-ht pcolls)
                       (push (cons cidxs nvals) (gethash idx patch-ht)))
                     (incf idx))))
                ((eq action :set-default)
                 (let ((dvals (%fk-child-default-vals ctbl cidxs db params))
                       (idx 0))
                   (dolist (r orig-rows)
                     (when (fk-row-removed-tuple-p r cidxs affected-ht pcolls)
                       (push (cons cidxs dvals) (gethash idx patch-ht)))
                     (incf idx))))
                (t
                 ;; Defer NO ACTION until the entire cascade finishes.
                 (push (list ctbl fkspec cidxs ptable pcols pcolls affected-ht)
                       (cdr *fk-cascade-state*))))))
          ;; Phase 2a: apply mutations to ALL sibling child tables before recursing.
          (dolist (ctbl plan-order)
            (let* ((plan (gethash ctbl ctbl-plans))
                   (orig-rows (first plan))
                   (deleted-ht (second plan))
                   (patch-ht (third plan))
                   (has-del (> (hash-table-count deleted-ht) 0))
                   (has-patch (> (hash-table-count patch-ht) 0)))
              (when (or has-del has-patch)
                (let ((ctname (asql-table-name ctbl))
                      (after-del nil)
                      (newrows nil)
                      (cpairs nil)
                      (idx 0))
                  (dolist (r orig-rows)
                    (cond
                      ((gethash idx deleted-ht)
                       nil)
                      ((gethash idx patch-ht)
                       (let ((nr (vec-copy r)))
                         (dolist (patch (nreverse (gethash idx patch-ht)))
                           (do ((cs (car patch) (cdr cs))
                                (vs (cdr patch) (cdr vs)))
                               ((null cs))
                             (setf (aref nr (car cs)) (car vs))))
                         (compute-generated-columns ctbl nr db params)
                         (push r after-del)
                         (push nr newrows)
                         (push (cons r nr) cpairs)))
                      (t
                       (push r after-del)
                       (push r newrows)))
                    (incf idx))
                  (setq after-del (nreverse after-del)
                        newrows (nreverse newrows)
                        cpairs (nreverse cpairs))
                  (setf (asql-table-rows ctbl)
                        (sort-without-rowid-row-list ctbl newrows)
                        (asql-table-rows-shared-p ctbl) nil)
                  (clear-table-row-caches ctbl)
                  (when (or has-del cpairs)
                    (db-mark-dirty-structural db t))
                  (db-mark-table-dirty db ctname)
                  (when cpairs
                    (let* ((vent (or (assoc ctbl (car *fk-cascade-state*) :test #'eq)
                                     (let ((e (cons ctbl (make-hash-table :test 'eq))))
                                       (push e (car *fk-cascade-state*))
                                       e)))
                           (vht (cdr vent)))
                      (dolist (cp cpairs)
                        (setf (gethash (cdr cp) vht) t))))
                  (when has-del
                    (push (list :delete ctname orig-rows after-del nil ctbl)
                          pending-recursions))
                  (when cpairs
                    (push (list :update ctname after-del newrows cpairs ctbl)
                          pending-recursions))))))
          ;; Phase 2b: recurse on all queued delete/update transitions.
          (dolist (rec (nreverse pending-recursions))
            (let ((*fk-cascade-depth* (1+ *fk-cascade-depth*)))
              (fk-enforce-parent-change db (second rec) (third rec) (fourth rec)
                                        params (first rec) (fifth rec) (sixth rec))))))
      (when outer-p
        ;; Phase 3: validate only surviving rows actually modified during cascade.
        (dolist (vent (nreverse (car *fk-cascade-state*)))
          (let* ((ctbl (car vent))
                 (vht (cdr vent))
                 (rows (asql-table-rows ctbl))
                 (changed (when (and rows (> (hash-table-count vht) 0))
                            (remove-if-not (lambda (r) (gethash r vht)) rows))))
            (when changed
              (validate-row-set ctbl rows changed db params))))
        ;; Phase 4: check all deferred NO ACTION specs against final post-cascade rows.
        (dolist (na (nreverse (cdr *fk-cascade-state*)))
          (let* ((ctbl (first na))
                 (fkspec (second na))
                 (cidxs (third na))
                 (ptbl-name (fourth na))
                 (pcols (fifth na))
                 (pcolls (sixth na))
                 (affected-ht (seventh na)))
            (when (some (lambda (r)
                          (fk-row-removed-tuple-p r cidxs affected-ht pcolls))
                        (asql-table-rows ctbl))
              (if (or (asql-db-defer-fk-all db)
                      (and (fifth fkspec) (sixth fkspec)))
                  (setf (asql-db-deferred-fk-pending db) t)
                  (error 'sql-runtime-error :code "23503"
                         :message (%fk-format-violation ctbl cidxs ptbl-name pcols)))))))))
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
          (let ((probe (make-asql-table :name name :columns newcols :rows nil
                                        :strict (asql-table-strict tbl)
                                        :without-rowid (asql-table-without-rowid tbl)
                                        :foreign-keys (asql-table-foreign-keys tbl))))
            (dolist (r newrows) (compute-generated-columns probe r db nil))))
        ;; a CHECK / FOREIGN KEY declared on the added column must hold for the
        ;; widened rows too (SQLite evaluates constraints after the catalog change)
        (when (or (col-def-checks cd) (col-def-references cd))
          (let ((probe (make-asql-table :name name
                                        :columns newcols
                                        :rows newrows
                                        :checks (asql-table-checks tbl)
                                        :strict (asql-table-strict tbl)
                                        :without-rowid (asql-table-without-rowid tbl)
                                        :foreign-keys (asql-table-foreign-keys tbl))))
            (validate-checks probe newrows db nil)
            (validate-foreign-keys probe newrows db)))
        (setf (asql-table-columns tbl) newcols
              (asql-table-rows tbl) newrows
              (asql-table-rows-shared-p tbl) nil
              (asql-table-col-names-cache tbl) nil)
        (when (asql-table-serial-seqs tbl)
          (setf (asql-table-serial-seqs tbl)
                (remove (colinfo-name (aref newcols ncols))
                        (asql-table-serial-seqs tbl) :key #'car :test #'string=)))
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
    (dolist (entry (asql-table-foreign-keys tbl))
      (when (member cname (first entry) :test #'string=)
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
    (dolist (spec (fk-child-specs-referencing db tname tbl))
      (let* ((fkspec (third spec))
             (pcols (%fk-spec-parent-cols db fkspec (first spec))))
        (when (and pcols (member cname pcols :test #'string=))
          (error 'sql-unsupported-error
                 :message (format nil "cannot drop column ~S: FOREIGN KEY ~A(~A) references it"
                                  cname
                                  (asql-table-name (first spec))
                                  (%fk-format-child-cols (first spec)
                                                         (%fk-spec-child-cols fkspec)))))))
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
    (check-trigger-column-drop db tname cname)
    (let ((newcols (make-array (1- n))))
      (do ((i 0 (1+ i)) (j 0))
          ((>= i n) newcols)
        (unless (= i pos)
          (setf (aref newcols j) (aref cols i))
          (incf j)))
      (setf (asql-table-columns tbl) newcols)
      (when (asql-table-serial-seqs tbl)
        (unless (asql-db-tx-active db)
          (setf (asql-table-serial-seqs tbl)
                (remove cname (asql-table-serial-seqs tbl) :key #'car :test #'string=)))))
    (let ((newrows nil))
      (dolist (r (asql-table-rows tbl))
        (let ((nr (make-array (1- n))))
          (do ((i 0 (1+ i)) (j 0))
              ((>= i n))
            (unless (= i pos)
              (setf (aref nr j) (aref r i))
              (incf j)))
          (push nr newrows)))
      (setf (asql-table-rows tbl) (nreverse newrows)
            (asql-table-rows-shared-p tbl) nil)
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

(defvar *pending-tx-begin-mode* nil
  "Transaction begin mode plist/keyword bound by EXEC-STATEMENT for EXEC-BEGIN.")

(defun %begin-mode-lock-mode (mode)
  (if (consp mode)
      (or (getf mode :lock) :deferred)
      (or mode :deferred)))

(defun %begin-mode-isolation (mode)
  (when (consp mode)
    (getf mode :isolation)))

(defun %begin-mode-read-only (mode)
  (when (consp mode)
    (getf mode :read-only)))

(defun %begin-mode-deferrable (mode)
  (when (consp mode)
    (getf mode :deferrable)))

(defun normalize-isolation-level (value)
  "Normalize and validate a PostgreSQL transaction isolation level string."
  (let ((norm (string-downcase (string-trim-ws (if (stringp value) value (format nil "~A" value))))))
    (if (member norm '("serializable" "repeatable read" "read committed" "read uncommitted")
                :test #'string=)
        norm
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"transaction_isolation\": \"~A\"" value)))))

(defun db-ssi-tracker (db)
  "Return the shared SSI-TRACKER for DB (lazily created on the root database)."
  (let ((root (or (asql-db-shared db) db)))
    (or (asql-db-ssi-tracker root)
        (setf (asql-db-ssi-tracker root) (asql.wal:make-ssi-tracker)))))

(defun %ssi-collect-expr-reads (e reads ctes)
  (when e
    (cond
      ((asql.sql::subquery-expr-p e)
       (%ssi-collect-stmt-tables (asql.sql::subquery-expr-query e) reads nil ctes))
      ((asql.sql::exists-expr-p e)
       (%ssi-collect-stmt-tables (asql.sql::exists-expr-query e) reads nil ctes))
      ((asql.sql::in-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::in-expr-arg e) reads ctes)
       (dolist (it (asql.sql::in-expr-items e))
         (%ssi-collect-expr-reads it reads ctes))
       (when (asql.sql::in-expr-query e)
         (%ssi-collect-stmt-tables (asql.sql::in-expr-query e) reads nil ctes)))
      ((asql.sql::binary-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::binary-expr-left e) reads ctes)
       (%ssi-collect-expr-reads (asql.sql::binary-expr-right e) reads ctes))
      ((asql.sql::unary-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::unary-expr-arg e) reads ctes))
      ((asql.sql::func-expr-p e)
       (dolist (a (asql.sql::func-expr-args e))
         (%ssi-collect-expr-reads a reads ctes))
       (%ssi-collect-expr-reads (asql.sql::func-expr-filter e) reads ctes))
      ((asql.sql::case-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::case-expr-operand e) reads ctes)
       (dolist (w (asql.sql::case-expr-whens e))
         (%ssi-collect-expr-reads (car w) reads ctes)
         (%ssi-collect-expr-reads (cdr w) reads ctes))
       (%ssi-collect-expr-reads (asql.sql::case-expr-else e) reads ctes))
      ((asql.sql::cast-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::cast-expr-arg e) reads ctes))
      ((asql.sql::between-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::between-expr-arg e) reads ctes)
       (%ssi-collect-expr-reads (asql.sql::between-expr-low e) reads ctes)
       (%ssi-collect-expr-reads (asql.sql::between-expr-high e) reads ctes))
      ((asql.sql::is-null-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::is-null-expr-arg e) reads ctes))
      ((asql.sql::is-distinct-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::is-distinct-expr-left e) reads ctes)
       (%ssi-collect-expr-reads (asql.sql::is-distinct-expr-right e) reads ctes))
      ((asql.sql::like-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::like-expr-arg e) reads ctes)
       (%ssi-collect-expr-reads (asql.sql::like-expr-pattern e) reads ctes)
       (%ssi-collect-expr-reads (asql.sql::like-expr-escape e) reads ctes))
      ((asql.sql::collate-expr-p e)
       (%ssi-collect-expr-reads (asql.sql::collate-expr-arg e) reads ctes))
      ((asql.sql::row-expr-p e)
       (dolist (it (asql.sql::row-expr-items e))
         (%ssi-collect-expr-reads it reads ctes))))))

(defun %ssi-collect-from-reads (from reads ctes)
  (when from
    (cond
      ((consp from)
       (dolist (f from)
         (%ssi-collect-from-reads f reads ctes)))
      ((asql.sql::table-ref-p from)
       (let ((nm (string-downcase (asql.sql::table-ref-name from))))
         (unless (member nm ctes :test #'string=)
           (setf (gethash nm reads) t))))
      ((asql.sql::subquery-ref-p from)
       (%ssi-collect-stmt-tables (asql.sql::subquery-ref-query from) reads nil ctes))
      ((asql.sql::join-ref-p from)
       (%ssi-collect-from-reads (asql.sql::join-ref-left from) reads ctes)
       (%ssi-collect-from-reads (asql.sql::join-ref-right from) reads ctes)
       (%ssi-collect-expr-reads (asql.sql::join-ref-on from) reads ctes)))))

(defun %ssi-collect-stmt-tables (stmt reads writes ctes)
  (when stmt
    (cond
      ((stmt-select-p stmt)
       (%ssi-collect-from-reads (asql.sql::stmt-select-from stmt) reads ctes)
       (dolist (si (asql.sql::stmt-select-columns stmt))
         (%ssi-collect-expr-reads (asql.sql::select-item-expr si) reads ctes))
       (%ssi-collect-expr-reads (asql.sql::stmt-select-where stmt) reads ctes)
       (dolist (g (asql.sql::stmt-select-group-by stmt))
         (%ssi-collect-expr-reads g reads ctes))
       (%ssi-collect-expr-reads (asql.sql::stmt-select-having stmt) reads ctes)
       (dolist (o (asql.sql::stmt-select-order-by stmt))
         (%ssi-collect-expr-reads (asql.sql::order-item-expr o) reads ctes)))
      ((stmt-setop-p stmt)
       (%ssi-collect-stmt-tables (asql.sql::stmt-setop-left stmt) reads nil ctes)
       (%ssi-collect-stmt-tables (asql.sql::stmt-setop-right stmt) reads nil ctes))
      ((stmt-with-p stmt)
       (let ((inner-ctes ctes))
         (dolist (c (asql.sql::stmt-with-ctes stmt))
           (let ((cname (string-downcase (asql.sql::cte-def-name c))))
             (%ssi-collect-stmt-tables (asql.sql::cte-def-query c) reads nil
                                       (if (asql.sql::cte-def-recursive c)
                                           (cons cname inner-ctes)
                                           inner-ctes))
             (push cname inner-ctes)))
         (%ssi-collect-stmt-tables (asql.sql::stmt-with-query stmt) reads nil inner-ctes)))
      ((%insert-overriding-stmt-p stmt)
       (%ssi-collect-stmt-tables (third stmt) reads writes ctes))
      ((stmt-insert-p stmt)
       (let ((tn (string-downcase (stmt-insert-table stmt)))
             (inner-ctes ctes))
         (dolist (c (asql.sql::stmt-insert-ctes stmt))
           (let ((cname (string-downcase (asql.sql::cte-def-name c))))
             (%ssi-collect-stmt-tables (asql.sql::cte-def-query c) reads nil
                                       (if (asql.sql::cte-def-recursive c)
                                           (cons cname inner-ctes)
                                           inner-ctes))
             (push cname inner-ctes)))
         (when writes (setf (gethash tn writes) t))
         (when (or (asql.sql::stmt-insert-upsert-action stmt)
                   (asql.sql::stmt-insert-returning stmt))
           (setf (gethash tn reads) t))
         (when (asql.sql::stmt-insert-query stmt)
           (%ssi-collect-stmt-tables (asql.sql::stmt-insert-query stmt) reads nil inner-ctes))
         (dolist (row (asql.sql::stmt-insert-rows stmt))
           (dolist (e row)
             (%ssi-collect-expr-reads e reads inner-ctes)))))
      ((stmt-update-p stmt)
       (let ((tn (string-downcase (stmt-update-table stmt)))
             (inner-ctes ctes))
         (dolist (c (asql.sql::stmt-update-ctes stmt))
           (let ((cname (string-downcase (asql.sql::cte-def-name c))))
             (%ssi-collect-stmt-tables (asql.sql::cte-def-query c) reads nil
                                       (if (asql.sql::cte-def-recursive c)
                                           (cons cname inner-ctes)
                                           inner-ctes))
             (push cname inner-ctes)))
         (when writes (setf (gethash tn writes) t))
         (when (or (stmt-update-where stmt)
                   (asql.sql::stmt-update-from stmt)
                   (asql.sql::stmt-update-returning stmt))
           (setf (gethash tn reads) t))
         (%ssi-collect-from-reads (asql.sql::stmt-update-from stmt) reads inner-ctes)
         (dolist (pair (stmt-update-sets stmt))
           (let ((e (%assignment-entry-expr pair)))
             (when e
               (%ssi-collect-expr-reads e reads inner-ctes))))
         (%ssi-collect-expr-reads (stmt-update-where stmt) reads inner-ctes)))
      ((stmt-delete-p stmt)
       (let ((tn (string-downcase (stmt-delete-table stmt)))
             (inner-ctes ctes))
         (dolist (c (asql.sql::stmt-delete-ctes stmt))
           (let ((cname (string-downcase (asql.sql::cte-def-name c))))
             (%ssi-collect-stmt-tables (asql.sql::cte-def-query c) reads nil
                                       (if (asql.sql::cte-def-recursive c)
                                           (cons cname inner-ctes)
                                           inner-ctes))
             (push cname inner-ctes)))
         (when writes (setf (gethash tn writes) t))
         (when (or (stmt-delete-where stmt)
                   (asql.sql::stmt-delete-using stmt)
                   (asql.sql::stmt-delete-returning stmt))
           (setf (gethash tn reads) t))
         (%ssi-collect-from-reads (asql.sql::stmt-delete-using stmt) reads inner-ctes)
         (%ssi-collect-expr-reads (stmt-delete-where stmt) reads inner-ctes))))))

(defun ssi-record-stmt (db stmt)
  "Record table-level reads and writes for STMT on DB's active SSI transaction."
  (let ((stx (asql-db-ssi-tx db)))
    (when (and stx (asql-db-tx-active db))
      (let ((reads (make-hash-table :test 'equal))
            (writes (make-hash-table :test 'equal)))
        (%ssi-collect-stmt-tables stmt reads writes nil)
        (maphash (lambda (tn _)
                   (declare (ignore _))
                   (asql.wal:ssi-record-read stx (cons :table tn)))
                 reads)
        (maphash (lambda (tn _)
                   (declare (ignore _))
                   (asql.wal:ssi-record-write stx (cons :table tn)))
                 writes))))
  (values))

(defun %ro-setting-on-p (val)
  (and val
       (or (string-equal val "on")
           (string-equal val "true")
           (string-equal val "1")
           (string-equal val "yes"))))

(defun exec-begin (db)
  (when (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25001"
           :message "cannot start a transaction within a transaction"))
  (let* ((bmode *pending-tx-begin-mode*)
         (raw-iso (or (%begin-mode-isolation bmode)
                      (setting-get db "transaction_isolation")
                      (setting-get db "default_transaction_isolation")
                      "read committed"))
         (iso (normalize-isolation-level raw-iso))
         (ro (or (%begin-mode-read-only bmode)
                 (and (%ro-setting-on-p (setting-get db "default_transaction_read_only"))
                      :read-only)))
         (def (%begin-mode-deferrable bmode)))
    ;; a pgwire session works on its own copy of the committed catalog from here
    ;; on, so nothing it writes is visible to another connection before COMMIT
    (detach-db-view db)
    (setf (asql-db-tx-active db) t
          (asql-db-tx-snapshot db) (if (asql-db-shared db)
                                       (take-session-snapshot db)
                                       (take-snapshot db))
          (asql-db-savepoints db) nil
          (asql-db-tx-isolation db) iso
          (asql-db-ssi-tx db) (if (string= iso "serializable")
                                  (asql.wal:ssi-begin-tx (db-ssi-tracker db))
                                  nil)
          (asql-db-tx-prev-query-only db) (asql-db-query-only db))
    (setting-set db "transaction_isolation" iso)
    (when (eq ro :read-only)
      (setf (asql-db-query-only db) t)
      (setting-set db "transaction_read_only" "on"))
    (when (eq ro :read-write)
      (setf (asql-db-query-only db) nil)
      (setting-set db "transaction_read_only" "off"))
    (when def
      (setting-set db "transaction_deferrable"
                   (if (eq def :deferrable) "on" "off"))))
  (begin-tx (asql-db-txm db))
  (make-exec-result :command-p t :tag "BEGIN"))

(defun %prune-dead-serial-seqs (db)
  "Remove any PG SERIAL sequence entry whose column no longer exists in TBL
(handles committed DROP COLUMN without losing progress on ROLLBACK)."
  (when db
    (maphash (lambda (k tbl)
               (declare (ignore k))
               (let ((seqs (asql-table-serial-seqs tbl)))
                 (when seqs
                   (let* ((cols (asql-table-columns tbl))
                          (kept (remove-if-not
                                 (lambda (pair)
                                   (let ((cn (car pair)))
                                     (find-if (lambda (c) (string= (colinfo-name c) cn))
                                              cols)))
                                 seqs)))
                     (unless (= (length kept) (length seqs))
                       (setf (asql-table-serial-seqs tbl) kept))))))
             (asql-db-tables db)))
  (values))

(defun %merge-session-serial-seqs-to-shared (db shared &optional include-retired)
  "Propagate PG SERIAL sequence advancements from a detached session view DB
back into SHARED (PostgreSQL sequences do not roll back).  INCLUDE-RETIRED is
T on ROLLBACK (so dropped/replaced columns still advance SHARED's sequence) and
NIL on COMMIT (where TX-REPLAY-INTO-SHARED already replayed DDL verbatim)."
  (when (and shared (db-isolated-p db))
    (let ((stables (asql-db-tables shared))
          (advanced nil))
      (maphash (lambda (k tbl)
                 (let ((seqs (asql-table-serial-seqs tbl))
                       (retired (when include-retired
                                  (asql-table-serial-seqs-retired tbl)))
                       (aliases (when include-retired
                                  (asql-table-serial-col-aliases tbl))))
                   (when (or seqs retired aliases)
                     (let ((stbl (gethash k stables)))
                       (when stbl
                         (let* ((old (asql-table-serial-seqs stbl))
                                (merged (%merge-serial-seqs (asql-table-columns stbl)
                                                            old seqs retired nil stbl tbl
                                                            include-retired aliases)))
                           (unless (equal old merged)
                             (setf (asql-table-serial-seqs stbl) merged
                                   advanced t))))))))
               (asql-db-tables db))
      (when advanced
        (setf (asql-db-schema-dirty shared) t))))
  (values))

(defun tx-replay-into-shared (db shared &optional existing-snap defer-fk-p)
  "Replay the statements DB recorded during its isolated transaction against
SHARED's latest committed catalog.  SHARED is restored (without replacing its
hash tables, so other sessions keep sharing it) when any statement fails, so a
refused COMMIT publishes nothing at all.
When DEFER-FK-P is true (or DB has defer-fk-all, deferred-fk-pending, pending
deferred UNIQUE checks, or an active PostgreSQL SET CONSTRAINTS mode), replay
runs with SHARED's defer-fk-all and (when in PostgreSQL dialect) tx-active and
a transient :all-mode :deferred *DB-DEFERRED-CONSTRAINTS* state enabled (saved
and restored via UNWIND-PROTECT) so DEFERRABLE FK and UNIQUE/PK constraints do
not fire before later statements in the same transaction replay — even when
the transaction later ran SET CONSTRAINTS ... IMMEDIATE before COMMIT — while
non-deferrable constraints and ON DELETE/UPDATE RESTRICT still fire immediately.
Callers must serialize replay against SHARED (single-threaded in uring-server).
FK-DEFERRED-COMMIT (which also invokes UNIQUE-DEFERRED-COMMIT) runs on SHARED
inside the rollback-protected block right after replay so any violation against
concurrent SHARED state is rejected with 23503/23505 and rolls back SHARED cleanly."
  (let ((log (reverse (asql-db-txlog db))))
    (when log
      (let* ((snap (or existing-snap (take-snapshot shared)))
             (pg-p (postgres-dialect-p))
             (sc-mode (and pg-p
                           (fboundp '%deferred-constraint-mode)
                           (funcall '%deferred-constraint-mode db nil)))
             (unique-pending-p (and pg-p
                                    (fboundp '%unique-deferred-pending-p)
                                    (funcall '%unique-deferred-pending-p db)))
             (replay-defer-p
               (or defer-fk-p
                   (asql-db-defer-fk-all db)
                   (asql-db-deferred-fk-pending db)
                   unique-pending-p
                   (eq sc-mode :deferred)
                   (eq sc-mode :immediate)))
             (orig-defer-all (asql-db-defer-fk-all shared))
             (orig-pending (asql-db-deferred-fk-pending shared))
             (orig-tx-active (asql-db-tx-active shared))
             (orig-unique-pending (and (fboundp '%unique-deferred-pending-p)
                                       (funcall '%unique-deferred-pending-p shared)))
             (sc-sym (and pg-p (find-symbol "*DB-DEFERRED-CONSTRAINTS*" (find-package "ASQL.EXEC"))))
             (sc-ht (and sc-sym (boundp sc-sym) (symbol-value sc-sym)))
             (orig-sc (and sc-ht (gethash shared sc-ht)))
             (orig-sc-p (and sc-ht (nth-value 1 (gethash shared sc-ht))))
             (clear-sc-p (and replay-defer-p pg-p (not orig-tx-active)
                              (not sc-ht)
                              (fboundp '%deferred-constraints-tx-rollback))))
        (unwind-protect
             (progn
               (when replay-defer-p
                 (setf (asql-db-defer-fk-all shared) t
                       (asql-db-deferred-fk-pending shared) nil)
                 (when pg-p
                   (setf (asql-db-tx-active shared) t)
                   (when (fboundp 'unique-deferred-clear)
                     (funcall 'unique-deferred-clear shared))
                   ;; Always install :all-mode :deferred (NOT DB's final mode),
                   ;; because SET CONSTRAINTS is omitted from txlog and DB may
                   ;; have switched to IMMEDIATE after resolving a transient dup.
                   ;; DB already enforced live per-statement modes; replay checks
                   ;; all deferrable constraints at end via fk-deferred-commit.
                   (when (and sc-ht
                              (fboundp 'make-deferred-constraints-state))
                     (setf (gethash shared sc-ht)
                           (funcall 'make-deferred-constraints-state
                                    :all-mode :deferred
                                    :modes nil)))))
               (handler-case
                   (progn
                     (dolist (entry log)
                       (let* ((stmt (first entry))
                              (params (second entry))
                              (serials (third entry))
                              (*tx-serial-replay* (when serials (cons :replay (copy-list serials)))))
                         (unless (stmt-declares-temp-p stmt)
                           (unless (stmt-read-only-p stmt)
                             (%ensure-stmt-tables-owned shared stmt))
                           (%exec-stmt-1-checked shared stmt params))))
                     (when (or replay-defer-p
                               (asql-db-deferred-fk-pending shared)
                               (and (fboundp '%unique-deferred-pending-p)
                                    (funcall '%unique-deferred-pending-p shared)))
                       (fk-deferred-commit shared)))
                 (error (e)
                   (ignore-errors (restore-snapshot-in-place shared snap))
                   (error e))))
          (setf (asql-db-defer-fk-all shared) orig-defer-all
                (asql-db-deferred-fk-pending shared) orig-pending
                (asql-db-tx-active shared) orig-tx-active)
          (if orig-unique-pending
              (when (fboundp '%mark-unique-deferred-pending)
                (funcall '%mark-unique-deferred-pending shared))
              (when (fboundp 'unique-deferred-clear)
                (funcall 'unique-deferred-clear shared)))
          (cond
            (sc-ht
             (if orig-sc-p
                 (setf (gethash shared sc-ht) orig-sc)
                 (remhash shared sc-ht)))
            ((and clear-sc-p (not (asql-db-tx-active shared)))
             (funcall '%deferred-constraints-tx-rollback shared)))))))
  (values))

(defun %pg-auto-rollback-commit-error-p (err)
  "True when ERR is a PostgreSQL COMMIT error that auto-rolls back the
transaction (class-23 integrity constraint violations or 40001 serialization
failure), matching PG 17.12 TBLOCK_END semantics."
  (and (typep err 'sql-runtime-error)
       (let ((code (asql-error-code err)))
         (and (stringp code)
              (or (and (>= (length code) 2)
                       (string= code "23" :end1 2))
                  (string= code "40001"))))))

(defun %run-rollback-step (label fn)
  "Run a single rollback cleanup step FN, warning loudly on failure instead of
silently swallowing it so remaining steps still execute and the original
COMMIT error is preserved."
  (handler-case
      (funcall fn)
    (error (cleanup-err)
      (warn "failed-COMMIT rollback step ~A failed: ~A" label cleanup-err)
      nil)))

(defun %exec-pg-side-tx-rollback (db)
  "Invoke PostgreSQL DDL/session side-table rollback hooks individually when loaded."
  (dolist (hook '(%type-tx-rollback
                  %deferred-constraints-tx-rollback
                  %pg-seq-tx-rollback
                  %pg-role-tx-rollback
                  %pg-ddl-side-tx-rollback
                  pg-cursor-on-tx-rollback
                  pg-identity-on-tx-rollback))
    (when (fboundp hook)
      (%run-rollback-step hook (lambda () (funcall hook db)))))
  (let ((inv '%invalidate-index-flags-cache))
    (when (fboundp inv)
      (%run-rollback-step inv (lambda () (funcall inv))))))

(defun exec-commit (db)
  (unless (asql-db-tx-active db)
    (if (postgres-dialect-p)
        (progn
          (setf (asql-db-deferred-fk-pending db) nil
                (asql-db-defer-fk-all db) nil)
          (when (fboundp 'unique-deferred-clear)
            (funcall 'unique-deferred-clear db))
          (return-from exec-commit
            (make-exec-result :command-p t :tag "COMMIT")))
        (error 'sql-runtime-error :code "25P01"
               :message "cannot commit - no transaction is active")))
  (let ((shared (asql-db-shared db))
        (pending (asql-db-deferred-fk-pending db))
        (unique-pending (and (fboundp '%unique-deferred-pending-p)
                             (funcall '%unique-deferred-pending-p db))))
    (handler-case
        (progn
          ;; 1. deferred FOREIGN KEY and UNIQUE obligations are discharged at COMMIT time
          (fk-deferred-commit db)
          ;; 2. merge the session's changes into the latest committed catalog
          ;; (validate SSI *after* replay succeeds, rolling back shared snapshot
          ;; if SSI aborts, so a replay failure never leaves a phantom SSI commit)
          (let ((shared-snap (and shared (asql-db-ssi-tx db) (take-snapshot shared))))
            (when shared
              (tx-replay-into-shared db shared shared-snap (or pending unique-pending)))
            (when (asql-db-ssi-tx db)
              (handler-case
                  (asql.wal:ssi-validate-and-commit (db-ssi-tracker db) (asql-db-ssi-tx db))
                (error (e)
                  (when shared-snap
                    (ignore-errors (restore-snapshot-in-place shared shared-snap)))
                  (error e)))))
          (when (and shared (asql-db-txm db))
            ;; the session's own transaction manager staged no pages: close it
            (commit-tx (asql-db-txm db)))
          ;; 3. only once all succeeded: clear the transaction state and the
          ;; deferred-FK flags and rejoin the shared committed catalog
          (setf (asql-db-tx-active db) nil
                (asql-db-tx-snapshot db) nil
                (asql-db-savepoints db) nil
                (asql-db-deferred-fk-pending db) nil
                (asql-db-defer-fk-all db) nil
                (asql-db-ssi-tx db) nil
                (asql-db-tx-isolation db) nil
                (asql-db-query-only db) (asql-db-tx-prev-query-only db))
          (setting-set db "transaction_isolation"
                       (or (setting-get db "default_transaction_isolation")
                           "read committed"))
          (setting-set db "transaction_read_only"
                       (or (setting-get db "default_transaction_read_only")
                           "off"))
          (setting-set db "transaction_deferrable"
                       (or (setting-get db "default_transaction_deferrable")
                           "off"))
          (when shared
            (%prune-dead-serial-seqs shared)
            (%clear-retired-serial-seqs shared)
            (%merge-session-serial-seqs-to-shared db shared)
            (attach-db-view db)
            (%clear-retired-serial-seqs-in-map (asql-db-temp-tables db)))
          (unless shared
            (%prune-dead-serial-seqs db)
            (%clear-retired-serial-seqs db)))
      (error (e)
        (if (and (postgres-dialect-p)
                 (%pg-auto-rollback-commit-error-p e))
            (progn
              ;; PostgreSQL 17.12 auto-rolls back the transaction when COMMIT
              ;; fails with a class-23 integrity constraint error or 40001
              ;; serialization failure, returning ReadyForQuery 'I'.
              (%run-rollback-step 'exec-rollback (lambda () (exec-rollback db)))
              (%exec-pg-side-tx-rollback db)
              (error e))
            (progn
              ;; SQLite (and non-recoverable PG errors such as I/O): keep the
              ;; transaction open (and its deferred obligations pending) so the
              ;; client can ROLLBACK or retry COMMIT; nothing was published.
              (setf (asql-db-deferred-fk-pending db)
                    (or pending (asql-db-deferred-fk-pending db)))
              (when (and unique-pending
                         (fboundp '%mark-unique-deferred-pending))
                (funcall '%mark-unique-deferred-pending db))
              (error e))))))
  ;; The durable COMMIT happens in PERSIST-DB (see MAYBE-PERSIST), which logs
  ;; the new page images and fsyncs the log before acknowledging.
  (make-exec-result :command-p t :tag "COMMIT"))

(defun exec-rollback (db)
  (unless (asql-db-tx-active db)
    (if (postgres-dialect-p)
        (progn
          (setf (asql-db-deferred-fk-pending db) nil
                (asql-db-defer-fk-all db) nil)
          (when (fboundp 'unique-deferred-clear)
            (funcall 'unique-deferred-clear db))
          (return-from exec-rollback
            (make-exec-result :command-p t :tag "ROLLBACK")))
        (error 'sql-runtime-error :code "25P01"
               :message "cannot rollback - no transaction is active")))
  (restore-snapshot db (asql-db-tx-snapshot db))
  (let ((tm (asql-db-txm db)))
    (if (and tm (> (asql.wal::tx-manager-undo-count tm) 0))
        (rollback-tx tm)
        (%db-reset-tx-manager db)))
  ;; the snapshot is the last published state: nothing is dirty any more
  (db-clear-dirty db)
  (setf (asql-db-tx-active db) nil
        (asql-db-tx-snapshot db) nil
        (asql-db-savepoints db) nil
        ;; deferred FK & UNIQUE state belongs to the transaction that just ended
        (asql-db-deferred-fk-pending db) nil
        (asql-db-defer-fk-all db) nil
        (asql-db-ssi-tx db) nil
        (asql-db-tx-isolation db) nil
        (asql-db-query-only db) (asql-db-tx-prev-query-only db))
  (when (fboundp 'unique-deferred-clear)
    (funcall 'unique-deferred-clear db))
  (setting-set db "transaction_isolation"
               (or (setting-get db "default_transaction_isolation")
                   "read committed"))
  (setting-set db "transaction_read_only"
               (or (setting-get db "default_transaction_read_only")
                   "off"))
  (setting-set db "transaction_deferrable"
               (or (setting-get db "default_transaction_deferrable")
                   "off"))
  ;; Preserve consumed PG SERIAL sequence values on the shared catalog across rollback
  ;; via %MERGE-SESSION-SERIAL-SEQS-TO-SHARED (which checks generation, epoch, retired
  ;; keys, and rename lineage; do NOT bypass it with an unguarded merge).
  (when (asql-db-shared db)
    (%merge-session-serial-seqs-to-shared db (asql-db-shared db) t))
  (%clear-retired-serial-seqs db)
  (attach-db-view db)
  (make-exec-result :command-p t :tag "ROLLBACK"))

(defun exec-savepoint (db name)
  (unless (asql-db-tx-active db)
    (detach-db-view db)
    (setf (asql-db-tx-active db) t
          (asql-db-tx-snapshot db) (if (asql-db-shared db)
                                       (take-session-snapshot db)
                                       (take-snapshot db))))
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
    (db-mark-dirty-structural db t)
    (tx-log-truncate db (third sp))
    ;; deferred-constraint state returns to what it was at the savepoint;
    ;; PRAGMA defer_foreign_keys is left alone by ROLLBACK TO
    (setf (asql-db-deferred-fk-pending db) (fourth sp))
    ;; discard savepoints created after SP, keep SP itself
    (setf (asql-db-savepoints db)
          (member name (asql-db-savepoints db) :key #'car :test #'string=)))
  (make-exec-result :command-p t :tag "ROLLBACK"))

;;;; ---------------------------------------------------------------------------
;;;; Statement dispatch
;;;; ---------------------------------------------------------------------------

(defun stmt-read-only-p (stmt)
  (or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
      (stmt-values-p stmt) (stmt-pragma-p stmt)
      (asql.sql::stmt-explain-p stmt)
      (asql.sql::stmt-set-p stmt) (asql.sql::stmt-show-p stmt)
      (asql.sql::stmt-reset-p stmt)
      (and (consp stmt) (eq (car stmt) :set-transaction))
      (and (fboundp 'asql.sql::stmt-set-constraints-p)
           (funcall 'asql.sql::stmt-set-constraints-p stmt))))

(defun pragma-base-name (stmt)
  "Lower-cased base name of a possibly schema-qualified PRAGMA statement."
  (let* ((raw (and (stmt-pragma-p stmt) (asql.sql::stmt-pragma-name stmt)))
         (dot (and (stringp raw) (position #\. raw :from-end t))))
    (if (stringp raw)
        (string-downcase (if dot (subseq raw (1+ dot)) raw))
        "")))

(defparameter *mutating-pragmas*
  '("wal_checkpoint" "user_version" "application_id" "schema_version"
    "journal_mode" "auto_vacuum" "page_size")
  "PRAGMAs blocked under PRAGMA query_only=1 (wal_checkpoint always; others when setting a value).")

(defun pragma-mutating-p (stmt)
  "T when PRAGMA statement STMT mutates persistent or WAL state."
  (when (stmt-pragma-p stmt)
    (let ((nm (pragma-base-name stmt)))
      (or (string= nm "wal_checkpoint")
          (and (asql.sql::stmt-pragma-value stmt)
               (member nm *mutating-pragmas* :test #'string=))))))

(defun stmt-mutating-p (stmt)
  "T when STMT mutates data, schema, or persistent PRAGMA state (blocked under PRAGMA query_only=1)."
  (or (pragma-mutating-p stmt)
      (not (or (stmt-read-only-p stmt)
               (stmt-begin-p stmt)
               (stmt-commit-p stmt)
               (and (consp stmt) (eq (car stmt) :commit-chain))
               (stmt-rollback-p stmt)
               (and (consp stmt) (eq (car stmt) :rollback-chain))
               (stmt-rollback-to-p stmt)
               (stmt-savepoint-p stmt)
               (stmt-release-p stmt)
               (asql.sql::stmt-attach-p stmt)
               (asql.sql::stmt-detach-p stmt)))))

(defvar *tx-lock-api-bound* nil
  "Monotonic cache: T once all TX-LOCK-* functions are loaded.")
(defvar *fn-tx-lock-begin* nil)
(defvar *fn-tx-lock-on-read* nil)
(defvar *fn-tx-lock-on-write* nil)
(defvar *fn-tx-lock-end* nil)
(defvar *fn-tx-lock-level* nil)
(defvar *fn-tx-lock-acquire-fast-ex* nil)
(defvar *fn-tx-lock-release-fast-ex* nil)
(defvar *ref-tx-lock-states* nil)

(defun %tx-lock-api-ready-p ()
  (or *tx-lock-api-bound*
      (when (and (fboundp 'tx-lock-begin)
                 (fboundp 'tx-lock-on-read)
                 (fboundp 'tx-lock-on-write)
                 (fboundp 'tx-lock-end))
        (setq *fn-tx-lock-begin* (symbol-function 'tx-lock-begin)
              *fn-tx-lock-on-read* (symbol-function 'tx-lock-on-read)
              *fn-tx-lock-on-write* (symbol-function 'tx-lock-on-write)
              *fn-tx-lock-end* (symbol-function 'tx-lock-end)
              *fn-tx-lock-level* (when (fboundp 'tx-lock-level)
                                   (symbol-function 'tx-lock-level))
              *fn-tx-lock-acquire-fast-ex* (when (fboundp 'tx-lock-acquire-fast-ex)
                                             (symbol-function 'tx-lock-acquire-fast-ex))
              *fn-tx-lock-release-fast-ex* (when (fboundp 'tx-lock-release-fast-ex)
                                             (symbol-function 'tx-lock-release-fast-ex))
              *ref-tx-lock-states* (when (boundp '*tx-lock-states*)
                                     (symbol-value '*tx-lock-states*))
              *tx-lock-api-bound* t))))

(defun db-tx-locking-enabled-p (db)
  "T when DB uses the POSIX flock(2) transaction lock state machine."
  (and db
       (asql-db-pager db)
       (null (asql-db-shared db))
       (asql-db-lock-file db)
       (%tx-lock-api-ready-p)))

(defun %db-refresh-reserved-if-stale (db)
  "Reload DB from disk while holding :reserved (.wlock EX + .lock SH),
temporarily upgrading .lock to EX around DB-RELOAD-FROM-DISK."
  (let ((lf (asql-db-lock-file db))
        (upgraded nil)
        (restored nil))
    (unwind-protect
         (progn
           (db-acquire-lock db)
           (setq upgraded t)
           (multiple-value-bind (g pid) (db-read-lock-stamp lf)
             (declare (ignore pid))
             (when (/= g (asql-db-lock-gen db))
               (db-reload-from-disk db)))
           (unless (asql.storage::os-flock
                    lf (logior asql.storage::+lock-sh+ asql.storage::+lock-nb+))
             (error 'sql-runtime-error :code "55P03"
                    :message "database is locked"))
           (setq restored t))
      (when (and (not restored) lf)
        (when (not upgraded)
          (ignore-errors
            (asql.storage::os-flock
             lf (logior asql.storage::+lock-sh+ asql.storage::+lock-nb+))))
        (funcall 'tx-lock-end db))))
  (values))

(defun %db-reload-tx-snapshot-if-stale (db)
  "Reload DB from disk for a fresh DEFERRED transaction that has not yet
dirtied any table, upgrading .lock SH->EX and downgrading EX->SH directly
without releasing the lock in between."
  (let ((lf (asql-db-lock-file db))
        (restored nil))
    (unwind-protect
         (progn
           (db-acquire-lock db)
           (multiple-value-bind (g pid) (db-read-lock-stamp lf)
             (declare (ignore pid))
             (when (/= g (asql-db-lock-gen db))
               (db-reload-from-disk db)
               (when (asql-db-tx-active db)
                 (setf (asql-db-tx-snapshot db) (take-snapshot db)))))
           (unless (asql.storage::os-flock
                    lf (logior asql.storage::+lock-sh+ asql.storage::+lock-nb+))
             (error 'sql-runtime-error :code "55P03"
                    :message "database is locked"))
           (setq restored t))
      (when (and (not restored) lf)
        (funcall 'tx-lock-end db))))
  (values))

#+arterial
(defvar *libc-sym-mmap* nil)
#+arterial
(defvar *libc-sym-munmap* nil)
#+arterial
(defvar *libc-mmap-probed* nil)

#+arterial
(defun %ensure-lock-stamp-mmap (db fd &optional size-confirmed-p)
  "Map the first page of lock FD MAP_SHARED (preferring PROT_READ|PROT_WRITE,
falling back to PROT_READ) for zero-syscall lock-gen reads and writes on Arterial.
When SIZE-CONFIRMED-P is nil, verifies via pread that FD holds >= 16 bytes so a
subsequent RW mmap write can never raise SIGBUS."
  (let ((cur (asql-db-lock-stamp-ptr db)))
    (when cur
      (return-from %ensure-lock-stamp-mmap (if (eq cur :disabled) nil cur))))
  (unless size-confirmed-p
    (let* ((lf (asql-db-lock-file db))
           (stage (and lf (asql.storage::os-file-stage lf)))
           (psym asql.storage::*libc-sym-pread*))
      (when (or (null stage)
                (< (asql.storage::os-file-stage-len lf) 16)
                (null psym)
                (< (arterial:foreign-call psym :long
                                          :int fd :pointer stage
                                          :long 16 :long 0)
                   16))
        (return-from %ensure-lock-stamp-mmap nil))))
  (unless *libc-mmap-probed*
    (setq *libc-mmap-probed* t)
    (let ((h asql.storage::*libc-handle*))
      (when h
        (setq *libc-sym-mmap* (ignore-errors (arterial:foreign-symbol "mmap" h))
              *libc-sym-munmap* (ignore-errors (arterial:foreign-symbol "munmap" h))))))
  (if (and *libc-sym-mmap* *libc-sym-munmap*)
      (let* ((ptr-rw (ignore-errors
                       (arterial:foreign-call *libc-sym-mmap* :pointer
                                              :long 0 :long 4096
                                              :int 3 :int 1
                                              :int fd :long 0)))
             (addr-rw (and ptr-rw (vectorp ptr-rw) (>= (length ptr-rw) 2) (svref ptr-rw 1))))
        (if (and (integerp addr-rw) (/= addr-rw 0) (/= addr-rw 18446744073709551615))
            (progn
              (setf (asql-db-lock-stamp-ptr db) ptr-rw
                    (asql-db-lock-stamp-rw db) t)
              ptr-rw)
            (let* ((ptr-ro (ignore-errors
                             (arterial:foreign-call *libc-sym-mmap* :pointer
                                                    :long 0 :long 4096
                                                    :int 1 :int 1
                                                    :int fd :long 0)))
                   (addr-ro (and ptr-ro (vectorp ptr-ro) (>= (length ptr-ro) 2) (svref ptr-ro 1))))
              (if (and (integerp addr-ro) (/= addr-ro 0) (/= addr-ro 18446744073709551615))
                  (progn
                    (setf (asql-db-lock-stamp-ptr db) ptr-ro
                          (asql-db-lock-stamp-rw db) nil)
                    ptr-ro)
                  (progn
                    (setf (asql-db-lock-stamp-ptr db) :disabled
                          (asql-db-lock-stamp-rw db) nil)
                    nil)))))
      (progn
        (setf (asql-db-lock-stamp-ptr db) :disabled
              (asql-db-lock-stamp-rw db) nil)
        nil)))

#+arterial
(defun %release-lock-stamp-mmap (db)
  "Release DB's MAP_SHARED lock-stamp mapping, if any."
  (let ((ptr (asql-db-lock-stamp-ptr db)))
    (when (and ptr (not (eq ptr :disabled)))
      (when *libc-sym-munmap*
        (ignore-errors
          (arterial:foreign-call *libc-sym-munmap* :int :pointer ptr :long 4096))))
    (setf (asql-db-lock-stamp-ptr db) nil
          (asql-db-lock-stamp-rw db) nil))
  (values))

(defun %db-write-lock-stamp-fast (db lf gen pid)
  "Write (GEN PID) to LF, using DB's RW MAP_SHARED lock-stamp page on Arterial
when available, otherwise falling back to DB-WRITE-LOCK-STAMP."
  #+arterial
  (let ((mptr (asql-db-lock-stamp-ptr db)))
    (when (and mptr (not (eq mptr :disabled)) (asql-db-lock-stamp-rw db))
      (let ((buf *lock-stamp-write-buf*))
        (u64le-set buf 0 gen)
        (unless (eql pid *lock-stamp-written-pid*)
          (u64le-set buf 8 pid)
          (setq *lock-stamp-written-pid* pid))
        (arterial:foreign-write-bytes mptr buf 0 16)
        (return-from %db-write-lock-stamp-fast gen))))
  (db-write-lock-stamp lf gen pid)
  #+arterial
  (when (and lf
             (null (asql-db-lock-stamp-ptr db))
             (eq (asql.storage::os-file-backend lf) :fd))
    (let ((fd (asql.storage::os-file-fd lf)))
      (when (>= fd 0)
        (%ensure-lock-stamp-mmap db fd t))))
  gen)

(defun %db-read-lock-gen-fast (db lf)
  "Read lock generation from LF, using DB's MAP_SHARED mmap on Arterial when available."
  (if (null lf)
      0
      (progn
        #+arterial
        (let ((mptr (asql-db-lock-stamp-ptr db)))
          (when (and mptr (not (eq mptr :disabled)))
            (return-from %db-read-lock-gen-fast
              (arterial:foreign-ref mptr :uint64 0)))
          (when (and (null mptr) (eq (asql.storage::os-file-backend lf) :fd))
            (let ((fd (asql.storage::os-file-fd lf))
                  (stage (asql.storage::os-file-stage lf))
                  (psym asql.storage::*libc-sym-pread*))
              (when (and (>= fd 0)
                         stage
                         (>= (asql.storage::os-file-stage-len lf) 16)
                         psym)
                (let ((r (arterial:foreign-call psym :long
                                                :int fd :pointer stage
                                                :long 16 :long 0)))
                  (return-from %db-read-lock-gen-fast
                    (if (< r 16)
                        0
                        (progn
                          (%ensure-lock-stamp-mmap db fd t)
                          (arterial:foreign-ref stage :uint64 0)))))))))
        (db-read-lock-gen lf))))

(defun %db-bump-lock-gen (db)
  "Increment DB's on-disk lock-stamp generation and mirror it in memory."
  (let ((lf (asql-db-lock-file db)))
    (when lf
      (let ((ng (1+ (%db-read-lock-gen-fast db lf))))
        (%db-write-lock-stamp-fast db lf ng (%cached-os-pid))
        (setf (asql-db-lock-gen db) ng))))
  (values))

(defun %db-bump-lock-gen-held (db lf)
  "Increment DB's on-disk lock-stamp generation assuming LF is held exclusively
and (ASQL-DB-LOCK-GEN DB) was already verified fresh under the lock."
  (let ((ng (1+ (or (asql-db-lock-gen db) 0))))
    (%db-write-lock-stamp-fast db lf ng (%cached-os-pid))
    (setf (asql-db-lock-gen db) ng))
  (values))

(defvar *sh-flock-contention* (list :sh-flock-contention)
  "Sentinel returned by %EXEC-NORMAL-SH-READ on non-blocking flock contention.")

#+arterial
(defparameter *lock-sh-nb-op* (logior asql.storage::+lock-sh+ asql.storage::+lock-nb+))

(defun %exec-normal-sh-read (db lf stmt params &optional select-p)
  "Execute read-only STMT under a non-blocking shared flock on LF in NORMAL mode.
Returns the statement result, or *SH-FLOCK-CONTENTION* on lock contention so
the caller can fall back to TX-LOCK-ON-READ."
  #+arterial
  (let ((fd (if (eq (asql.storage::os-file-backend lf) :fd)
                (asql.storage::os-file-fd lf)
                -1))
        (fsym asql.storage::*libc-sym-flock*))
    (when (and (>= fd 0) fsym)
      (let ((sh-op *lock-sh-nb-op*)
            (un-op asql.storage::+lock-un+))
        (if (= 0 (arterial:foreign-call fsym :int :int fd :int sh-op))
            (let ((fast-sh-locked t)
                  (locked nil))
              (return-from %exec-normal-sh-read
                (unwind-protect
                     (progn
                       (let ((expected-gen (or (asql-db-lock-gen db) 0))
                             (mptr (asql-db-lock-stamp-ptr db)))
                         (let ((g (if (and mptr (not (eq mptr :disabled)))
                                      (arterial:foreign-ref mptr :uint64 0)
                                      (let ((stage (asql.storage::os-file-stage lf))
                                            (psym asql.storage::*libc-sym-pread*))
                                        (if (and stage
                                                 (>= (asql.storage::os-file-stage-len lf) 16)
                                                 psym)
                                            (let ((r (arterial:foreign-call
                                                      psym :long
                                                      :int fd :pointer stage
                                                      :long 16 :long 0)))
                                              (if (< r 16)
                                                  0
                                                  (progn
                                                    (unless mptr
                                                      (%ensure-lock-stamp-mmap db fd t))
                                                    (arterial:foreign-ref stage :uint64 0))))
                                            (db-read-lock-gen lf))))))
                           (unless (= g expected-gen)
                             (setq fast-sh-locked nil)
                             (arterial:foreign-call fsym :int :int fd :int un-op)
                             (db-acquire-lock db)
                             (setq locked t)
                             (when (/= (db-read-lock-gen lf) (or (asql-db-lock-gen db) 0))
                               (db-reload-from-disk db)))))
                       (if (or select-p (stmt-select-p stmt))
                           (%exec-select-fast db stmt params)
                           (exec-statement-1 db stmt params)))
                  (when fast-sh-locked
                    (arterial:foreign-call fsym :int :int fd :int un-op))
                  (when locked (db-release-lock db)))))
            (return-from %exec-normal-sh-read *sh-flock-contention*)))))
  (if (asql.storage::os-flock
       lf (logior asql.storage::+lock-sh+ asql.storage::+lock-nb+))
      (let ((fast-sh-locked t)
            (locked nil))
        (unwind-protect
             (progn
               (let ((expected-gen (or (asql-db-lock-gen db) 0)))
                 (unless (= (db-read-lock-gen lf) expected-gen)
                   (setq fast-sh-locked nil)
                   (asql.storage::os-flock lf asql.storage::+lock-un+)
                   (db-acquire-lock db)
                   (setq locked t)
                   (when (/= (db-read-lock-gen lf) (or (asql-db-lock-gen db) 0))
                     (db-reload-from-disk db))))
               (if (or select-p (stmt-select-p stmt))
                   (%exec-select-fast db stmt params)
                   (exec-statement-1 db stmt params)))
          (when fast-sh-locked
            (asql.storage::os-flock lf asql.storage::+lock-un+))
          (when locked (db-release-lock db))))
      *sh-flock-contention*))

(defun %exec-mem-insert-fast (db stmt params)
  "Direct fast path for cached single-row $1..$N INSERTs on pure :memory: DBs.
Bypasses EXEC-STATEMENT-1 (dynamic *CURRENT-EXEC-DB*, HANDLER-CASE, redundant
hash-table counts) and EXEC-INSERT dispatch.  Returns *INSERT-0-1-RESULT* on
success, or NIL to fall back to EXEC-STATEMENT-1 with zero mutation (including
on duplicate PK so EXEC-STATEMENT-1 resets LAST_CHANGES and signals 23505)."
  (when (and (vectorp params)
             (null (asql-db-foreign-keys db))
             (null (asql-db-deferred-fk-pending db))
             (null (stmt-insert-ctes stmt)))
    (let ((att (asql-db-attached db))
          (tt (asql-db-temp-tables db))
          (fts (asql-db-fts-tables db))
          (trg (asql-db-triggers db))
          (ttrg (asql-db-temp-triggers db)))
      (when (and (or (null att) (= (hash-table-count att) 0))
                 (or (null tt) (= (hash-table-count tt) 0))
                 (or (null fts) (= (hash-table-count fts) 0))
                 (or (null trg) (= (hash-table-count trg) 0))
                 (or (null ttrg) (= (hash-table-count ttrg) 0)))
        (let ((plan (gethash stmt *prepared-insert-cache*)))
          (when plan
            (let* ((name (stmt-insert-table stmt))
                   (tbl (svref plan 0))
                   (ih (asql-db-indexes db)))
              (when (and (not (%sql-name-has-dot-p name))
                         (not (%pg-identity-table-has-p db name))
                         (eq tbl (gethash name (asql-db-tables db)))
                         (eq (asql-table-columns tbl) (svref plan 1))
                         (eq ih (svref plan 2))
                         (= *index-flags-gen* (svref plan 3))
                         (= (if ih (hash-table-count ih) 0) (svref plan 4)))
                (let* ((ncols (svref plan 5))
                       (pk-col (svref plan 6))
                       (affs (svref plan 7)))
                  (when (>= (length params) ncols)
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
                            (%ensure-table-rows-owned tbl db)
                            (let ((uc (asql-table-unique-cache tbl))
                                  (old (asql-table-rows tbl)))
                              (when (and uc old (eq (car uc) old)
                                         (consp (cdr uc)) (null (cddr uc)))
                                (let* ((ent (cadr uc))
                                       (cs (first ent))
                                       (node (third ent)))
                                  (when (and (consp cs) (null (cdr cs))
                                             (= (car cs) pk-col)
                                             (uc-node-p node)
                                             (not (uc-node-has-key-p node pk-val)))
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
                                      (setf (asql-db-last-insert-rowid db) pk-val
                                            (asql-db-last-changes db) 1
                                            (asql-db-total-changes db)
                                            (+ (or (asql-db-total-changes db) 0) 1))
                                      (return-from %exec-mem-insert-fast
                                        *insert-0-1-result*))))))))))))))))))))

(defparameter *select-small-tags*
  (vector "SELECT 0" "SELECT 1" "SELECT 2" "SELECT 3"
          "SELECT 4" "SELECT 5" "SELECT 6" "SELECT 7"
          "SELECT 8" "SELECT 9" "SELECT 10" "SELECT 11"
          "SELECT 12" "SELECT 13" "SELECT 14" "SELECT 15"
          "SELECT 16")
  "Pre-allocated SELECT N result tags to avoid FORMAT allocation on small results.")

(defun %select-tag-fast (n)
  (if (and (>= n 0) (< n (length *select-small-tags*)))
      (svref *select-small-tags* n)
      (format nil "SELECT ~D" n)))

(defparameter *pg-top-level-float-agg-names*
  '("avg"
    "regr_avgx" "regr_avgy" "regr_sxx" "regr_syy" "regr_sxy"
    "regr_r2" "regr_slope" "regr_intercept"
    "covar_pop" "covar_samp" "corr"))

(defun %pg-collect-base-tables (from db cte-names)
  "Collect (ALIAS . TABLE) pairs for base tables reachable in FROM, skipping
CTEs, views, subqueries, and catalog virtual tables."
  (cond
    ((null from) nil)
    ((table-ref-p from)
     (let* ((name (table-ref-name from))
            (schema (asql.sql::table-ref-schema from))
            (alias (or (table-ref-alias from) name)))
       (when (and (not (and (null schema)
                            (member name cte-names :test #'string=)))
                  (fboundp 'relation-resolve))
         (multiple-value-bind (kind obj) (relation-resolve db schema name)
           (when (eq kind :table)
             (list (cons alias obj)))))))
    ((join-ref-p from)
     (nconc (%pg-collect-base-tables (join-ref-left from) db cte-names)
            (%pg-collect-base-tables (join-ref-right from) db cte-names)))
    (t nil)))

(defun %pg-sum-float-arg-p (e base-tables)
  "True when E is a SUM(...) call whose argument is provably a floating-point
type (not NUMERIC/DECIMAL or INTEGER), based on explicit float CAST or base
table column declaration."
  (let ((args (func-expr-args e)))
    (when (and (consp args) (null (cdr args)))
      (let ((arg (first args)))
        (cond
          ((cast-expr-p arg)
           (eq (sql-type-affinity (cast-expr-type arg)) :real))
          ((and (col-expr-p arg) base-tables)
           (let ((ctbl (col-expr-table arg))
                 (cname (col-expr-name arg))
                 (found-type nil)
                 (count 0))
             (dolist (entry base-tables)
               (when (or (null ctbl) (string= (car entry) ctbl))
                 (let ((tcols (asql-table-columns (cdr entry))))
                   (dotimes (i (length tcols))
                     (let ((ci (aref tcols i)))
                       (when (string= (colinfo-name ci) cname)
                         (incf count)
                         (when (= count 1)
                           (setq found-type (colinfo-type ci)))
                         (return)))))))
             (and (= count 1)
                  found-type
                  (eq (sql-type-affinity found-type) :real))))
          (t nil))))))

(defun %pg-top-level-float-agg-mask (stmt ncols &optional db)
  "Return a boolean vector marking columns whose SELECT item is a direct
un-windowed PG float-returning aggregate (or SUM of a declared float column or
float CAST), or NIL if none apply.
Unwraps WITH and set-operation (leftmost arm) wrappers, and maps unambiguous
prefix/suffix items around wildcard SELECT items."
  (when (postgres-dialect-p)
    (let ((cte-names nil))
      (loop while (or (stmt-with-p stmt) (stmt-setop-p stmt)) do
        (cond
          ((stmt-with-p stmt)
           (dolist (c (asql.sql::stmt-with-ctes stmt))
             (push (asql.sql::cte-def-name c) cte-names))
           (setq stmt (stmt-with-query stmt)))
          (t
           (setq stmt (stmt-setop-left stmt)))))
      (when (stmt-select-p stmt)
        (let* ((items (stmt-select-columns stmt))
               (nitems (length items))
               (base-tables (when db
                              (%pg-collect-base-tables (stmt-select-from stmt) db cte-names)))
               (mask nil))
          (flet ((float-agg-item-p (it)
                   (let ((e (select-item-expr it)))
                     (and (func-expr-p e)
                          (null (func-expr-over e))
                          (let ((nm (string-downcase (func-expr-name e))))
                            (or (member nm *pg-top-level-float-agg-names* :test #'string=)
                                (and (string= nm "sum")
                                     (%pg-sum-float-arg-p e base-tables))))))))
            (cond
              ((= nitems ncols)
               (let ((idx 0))
                 (dolist (it items mask)
                   (when (float-agg-item-p it)
                     (unless mask (setq mask (make-array ncols :initial-element nil)))
                     (setf (aref mask idx) t))
                   (incf idx))))
              (t
               (let ((first-star nil)
                     (last-star nil)
                     (idx 0))
                 (dolist (it items)
                   (when (star-expr-p (select-item-expr it))
                     (unless first-star (setq first-star idx))
                     (setq last-star idx))
                   (incf idx))
                 (when first-star
                   (let ((shift (- ncols nitems)))
                     (setq idx 0)
                     (dolist (it items mask)
                       (cond
                         ((and (< idx first-star) (< idx ncols))
                          (when (float-agg-item-p it)
                            (unless mask (setq mask (make-array ncols :initial-element nil)))
                            (setf (aref mask idx) t)))
                         ((and (> idx last-star) (>= (+ idx shift) first-star) (< (+ idx shift) ncols))
                          (when (float-agg-item-p it)
                            (unless mask (setq mask (make-array ncols :initial-element nil)))
                            (setf (aref mask (+ idx shift)) t))))
                       (incf idx)))))))))))))

(defun %exec-select-fast (db stmt params)
  "Direct SELECT fast path when no ATTACHed databases are active.
Avoids EXEC-STATEMENT-1 re-dispatch, per-row VEC-TO-LIST loop overhead for
1/2/3-column rows, and FORMAT allocation for small result tags."
  (let ((att (asql-db-attached db)))
    (when (and att (> (hash-table-count att) 0))
      (return-from %exec-select-fast (exec-statement-1 db stmt params))))
  (let ((*current-exec-db* db)
        (pv (cond ((null params) nil)
                  ((vectorp params) params)
                  (t (coerce params 'vector)))))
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
        (cond
          ((= ncols 0)
           (dolist (r rows)
             (declare (ignore r))
             (incf nrows)
             (push nil rlist))
           (make-exec-result :columns nil
                             :rows rlist
                             :command-p nil
                             :tag (%select-tag-fast nrows)))
          ((= ncols 2)
           (dolist (r rows)
             (incf nrows)
             (push (list (aref r 0) (aref r 1)) rlist))
           (make-exec-result :columns (list (aref cols 0) (aref cols 1))
                             :rows (nreverse rlist)
                             :command-p nil
                             :tag (%select-tag-fast nrows)))
          ((= ncols 1)
           (dolist (r rows)
             (incf nrows)
             (push (list (aref r 0)) rlist))
           (make-exec-result :columns (list (aref cols 0))
                             :rows (nreverse rlist)
                             :command-p nil
                             :tag (%select-tag-fast nrows)))
          ((= ncols 3)
           (dolist (r rows)
             (incf nrows)
             (push (list (aref r 0) (aref r 1) (aref r 2)) rlist))
           (make-exec-result :columns (list (aref cols 0) (aref cols 1) (aref cols 2))
                             :rows (nreverse rlist)
                             :command-p nil
                             :tag (%select-tag-fast nrows)))
          (t
           (dolist (r rows)
             (incf nrows)
             (push (vec-to-list r) rlist))
           (make-exec-result :columns (vec-to-list cols)
                             :rows (nreverse rlist)
                             :command-p nil
                             :tag (%select-tag-fast nrows))))))))

(defun %pg-partition-catalog-ready-p ()
  "True when declarative partition catalog symbols from ddl.lisp are loaded."
  (and (boundp '*db-partitions*)
       (boundp '*db-temp-partitions*)
       (fboundp 'find-partition-def)
       (fboundp 'find-partition-for-row)))

(defun %pg-partition-insert-p (db stmt)
  "Cheap O(1) guard: true only in PostgreSQL dialect when STMT is an INSERT
targeting a table registered in DB's declarative partition catalog.
Non-partitioned tables and SQLite dialect return NIL immediately."
  (and (postgres-dialect-p)
       (stmt-insert-p stmt)
       (%pg-partition-catalog-ready-p)
       (let ((mht (gethash db (symbol-value '*db-partitions*)))
             (tht (gethash db (symbol-value '*db-temp-partitions*))))
         (and (or (and mht (> (hash-table-count mht) 0))
                  (and tht (> (hash-table-count tht) 0)))
              (not (null (funcall 'find-partition-def db (stmt-insert-table stmt))))))))

(defun %pg-resolve-leaf-partition (db parent parent-tbl row)
  "Route ROW from partitioned table PARENT (layout PARENT-TBL) down through any
sub-partition levels to the matching leaf partition, remapping ROW to each
intermediate child table's column layout before routing the next level.
Returns (VALUES leaf-name leaf-tbl leaf-row). Signals 23514 if any level has
no matching partition, 42P01 if a child relation is missing, or 42P17 on a cycle."
  (let ((cur parent)
        (cur-tbl parent-tbl)
        (cur-row row)
        (seen nil))
    (loop
      (let ((pdef (funcall 'find-partition-def db cur)))
        (unless pdef
          (return (values cur cur-tbl cur-row)))
        (let* ((local-lc (asql-partition-def-parent pdef))
               (tht (gethash db (symbol-value '*db-temp-partitions*)))
               (temp-p (and tht (eq pdef (gethash local-lc tht))))
               (canon (if temp-p
                          (concatenate 'string "pg_temp." local-lc)
                          (concatenate 'string "public." local-lc))))
          (when (member canon seen :test #'string=)
            (error 'sql-runtime-error :code "42P17"
                   :message (format nil "circular partition inheritance involving \"~A\"" canon)))
          (push canon seen)
          (let* ((child (funcall 'find-partition-for-row db canon cur-row))
                 (qualified-child (if temp-p
                                      (concatenate 'string "pg_temp." child)
                                      (concatenate 'string "public." child)))
                 (child-tbl (or (find-table-for-query db qualified-child)
                                (find-table db qualified-child))))
            (unless child-tbl
              (error 'sql-runtime-error :code "42P01"
                     :message (format nil "relation \"~A\" does not exist" qualified-child)))
            (%pg-reject-partition-triggers db child-tbl)
            (let ((child-row (%pg-remap-row-for-partition cur-tbl child-tbl cur-row)))
              (if (funcall 'find-partition-def db qualified-child)
                  (setq cur qualified-child
                        cur-tbl child-tbl
                        cur-row child-row)
                  (return (values qualified-child child-tbl child-row))))))))))

(defun %pg-remap-row-for-partition (parent-tbl leaf-tbl row)
  "Map ROW from PARENT-TBL's column layout to LEAF-TBL's column layout.
Returns ROW directly when column names match positionally."
  (let* ((pcols (asql-table-columns parent-tbl))
         (lcols (asql-table-columns leaf-tbl))
         (pn (length pcols))
         (ln (length lcols))
         (same-order (and (= pn ln)
                          (loop for i below pn
                                always (string-equal (colinfo-name (aref pcols i))
                                                     (colinfo-name (aref lcols i)))))))
    (if same-order
        row
        (let ((out (make-array ln :initial-element +sql-null+)))
          (dotimes (j ln out)
            (let ((lname (colinfo-name (aref lcols j))))
              (dotimes (i pn)
                (when (string-equal (colinfo-name (aref pcols i)) lname)
                  (setf (aref out j) (aref row i))
                  (return)))))))))

(defun %pg-reject-partition-triggers (db tbl)
  "Refuse to silently bypass INSERT triggers on a partitioned parent or leaf."
  (when (and (fboundp 'trigger-fire-enabled-p)
             (funcall 'trigger-fire-enabled-p db (asql-table-name tbl) :insert))
    (error 'sql-runtime-error :code "0A000"
           :message (format nil "INSERT triggers on partitioned table \"~A\" are not supported"
                            (asql-table-name tbl)))))

(defun %pg-key-exact-equal-p (k1 k2 q1 q2)
  "Strict bidirectional equality of two effective index key descriptors."
  (let ((c1 (getf k1 :collation))
        (c2 (getf k2 :collation))
        (o1 (getf k1 :opclass))
        (o2 (getf k2 :opclass)))
    (and (%pg-arbiter-expr-equal-p (getf k1 :expr) (getf k2 :expr) q1 q2)
         (or (and (null c1) (null c2))
             (and (stringp c1) (stringp c2) (string= c1 c2)))
         (or (and (null o1) (null o2))
             (and (stringp o1) (stringp o2) (string= o1 o2))))))

(defun %pg-keys-exact-match-p (keys1 keys2 q1 q2)
  "Order-independent exact bidirectional match of two effective key lists."
  (and keys1 keys2
       (every (lambda (k1) (some (lambda (k2) (%pg-key-exact-equal-p k1 k2 q1 q2)) keys2)) keys1)
       (every (lambda (k2) (some (lambda (k1) (%pg-key-exact-equal-p k1 k2 q1 q2)) keys1)) keys2)))

(defun %pg-remap-parent-index-to-leaf (pix parent-tbl leaf-tbl db)
  "Re-resolve parent unique index PIX onto LEAF-TBL's own unique indexes or
constraints.  Never reuses the parent ASQL-INDEX object; signals 42P10 when no
matching unique index or constraint exists on LEAF-TBL."
  (let* ((parent-base (base-table-name (asql-table-name parent-tbl)))
         (leaf-base (base-table-name (asql-table-name leaf-tbl)))
         (pquals (when parent-base (list parent-base)))
         (lquals (when leaf-base (list leaf-base)))
         (pkeys (%pg-index-effective-keys pix parent-tbl))
         (ppred (asql-index-predicate pix))
         (matched-lix nil)
         (matched-cs nil))
    (unless (and db pkeys)
      (error 'sql-runtime-error :code "42P10"
             :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint on partition"))
    (dolist (lix (table-indexes db leaf-tbl))
      (when (and (asql-index-unique lix)
                 (%pg-predicate-implies-p ppred (asql-index-predicate lix) pquals lquals))
        (let ((lkeys (%pg-index-effective-keys lix leaf-tbl)))
          (when (and lkeys (%pg-keys-exact-match-p pkeys lkeys pquals lquals))
            (push lix matched-lix)))))
    (unless matched-lix
      (dolist (cs (unique-constraint-columns leaf-tbl))
        (let ((ckeys (%pg-constraint-effective-keys leaf-tbl cs)))
          (when (%pg-keys-exact-match-p pkeys ckeys pquals lquals)
            (push (sort (copy-list cs) #'<) matched-cs)))))
    (unless (or matched-lix matched-cs)
      (error 'sql-runtime-error :code "42P10"
             :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint on partition"))
    (values (nreverse matched-cs) (nreverse matched-lix))))

(defun %pg-remap-upsert-clauses (parent-tbl leaf-tbl clauses &optional db)
  "Remap parent-table column indices and re-resolve parent unique indexes in
resolved ON CONFLICT CLAUSES ((target-cols action sets where) ...) to LEAF-TBL.
Never copies parent ASQL-INDEX objects onto LEAF-TBL."
  (let* ((pcols (asql-table-columns parent-tbl))
         (lcols (asql-table-columns leaf-tbl))
         (pn (length pcols))
         (ln (length lcols))
         (same-order (and (= pn ln)
                          (loop for i below pn
                                always (string-equal (colinfo-name (aref pcols i))
                                                     (colinfo-name (aref lcols i))))))
         (has-parent-indexes
           (some (lambda (cl)
                   (let ((tcols (first cl)))
                     (and (consp tcols)
                          (eq (car tcols) :arbiter)
                          (getf (cdr tcols) :indexes))))
                 clauses)))
    (if (and same-order (not has-parent-indexes))
        clauses
        (flet ((map-idx (pidx)
                 (let ((pname (colinfo-name (aref pcols pidx))))
                   (dotimes (j ln
                             (error 'sql-runtime-error :code "42703"
                                    :message (format nil "no such column: ~A" pname)))
                     (when (string-equal (colinfo-name (aref lcols j)) pname)
                       (return j))))))
          (mapcar (lambda (cl)
                    (let* ((tcols (first cl))
                           (mapped-target
                             (cond
                               ((eq tcols :any) :any)
                               ((and (consp tcols) (eq (car tcols) :arbiter))
                                (let ((lcs (mapcar (lambda (cs)
                                                     (sort (mapcar #'map-idx cs) #'<))
                                                   (getf (cdr tcols) :constraints)))
                                      (lix nil))
                                  (dolist (pix (getf (cdr tcols) :indexes))
                                    (multiple-value-bind (new-cs new-ix)
                                        (%pg-remap-parent-index-to-leaf pix parent-tbl leaf-tbl db)
                                      (dolist (cs new-cs)
                                        (unless (member cs lcs :test #'equal)
                                          (push cs lcs)))
                                      (dolist (ix new-ix)
                                        (unless (member ix lix :test #'eq)
                                          (push ix lix)))))
                                  (if (getf (cdr tcols) :explicit-nnd)
                                      (let ((lnnd (mapcar (lambda (cs)
                                                            (sort (mapcar #'map-idx cs) #'<))
                                                          (getf (cdr tcols) :nnd-constraints))))
                                        (list :arbiter
                                              :constraints lcs
                                              :indexes (nreverse lix)
                                              :nnd-constraints lnnd
                                              :explicit-nnd t))
                                      (list :arbiter
                                            :constraints lcs
                                            :indexes (nreverse lix)))))
                               (t (sort (mapcar #'map-idx tcols) #'<))))
                           (mapped-sets
                             (if same-order
                                 (third cl)
                                 (mapcar (lambda (s)
                                           (cons (map-idx (car s)) (cdr s)))
                                         (third cl)))))
                      (list mapped-target (second cl) mapped-sets (fourth cl))))
                  clauses)))))

(defun %pg-exec-partition-insert (db stmt params)
  "Execute INSERT into a declaratively partitioned table in PostgreSQL dialect.
Evaluates all candidate rows against the parent table definition, resolves every
row to its matching leaf partition (remapping at each sub-partition level and
raising 23514 if none matches), rejects INSERT triggers explicitly (0A000), and
inserts + evaluates RETURNING atomically (rolling back independent row copies,
caches, index flags, and dirty tracking on any error)."
  (let* ((parent-name (stmt-insert-table stmt))
         (alias (or (asql.sql::stmt-insert-alias stmt) parent-name))
         (parent-tbl (or (find-table-for-query db parent-name)
                         (find-table db parent-name)
                         (require-table db parent-name)))
         (idxs (resolve-insert-columns parent-tbl (stmt-insert-columns stmt)))
         (nidxs (length idxs))
         (returning (stmt-insert-returning stmt))
         (upsert-action (stmt-insert-upsert-action stmt))
         (resolved-clauses nil))
    (%pg-reject-partition-triggers db parent-tbl)
    (when upsert-action
      (let ((raw-clauses (cons (list (stmt-insert-upsert-target stmt)
                                     upsert-action
                                     (stmt-insert-upsert-sets stmt)
                                     (stmt-insert-upsert-where stmt))
                               (stmt-insert-extra-conflicts stmt))))
        (dolist (cl raw-clauses)
          (let* ((c-target (resolve-upsert-target parent-tbl (first cl) db (second cl) alias))
                 (c-action (second cl))
                 (c-sets (resolve-assignment-columns parent-tbl (third cl)))
                 (c-where (fourth cl)))
            (when (eq c-action :update)
              (%check-pg-excluded-ambiguity alias c-sets c-where)
              (when (some #'%multi-col-set-p c-sets)
                (let ((pcnames (table-col-name-vec parent-tbl)))
                  (%validate-multi-col-subqueries c-sets alias pcnames db
                                                  (list (cons "excluded" pcnames))))))
            (push (list c-target c-action c-sets c-where) resolved-clauses)))
        (setq resolved-clauses (nreverse resolved-clauses))))
    (validate-insert-values-arity stmt nidxs)
    (let* ((cand-rows (insert-candidate-rows db stmt parent-tbl idxs params))
           (nrows (length cand-rows)))
      (when (= nrows 0)
        (setf (asql-db-last-changes db) 0)
        (return-from %pg-exec-partition-insert
          (if returning
              (let* ((cnamev (table-col-name-vec parent-tbl))
                     (plan (returning-plan returning alias cnamev)))
                (make-exec-result :columns (mapcar #'cdr plan) :rows nil
                                  :command-p t :tag "INSERT 0 0"))
              (make-exec-result :command-p t :tag "INSERT 0 0"))))
      ;; Resolve every candidate row to its leaf partition before mutating any table.
      (let ((assignments nil)
            (snaps nil)
            (result nil))
        (dolist (row cand-rows)
          (multiple-value-bind (leaf-name leaf-tbl leaf-row)
              (%pg-resolve-leaf-partition db parent-name parent-tbl row)
            (%pg-reject-partition-triggers db leaf-tbl)
            (push (list leaf-name leaf-tbl leaf-row) assignments)
            (unless (assoc leaf-tbl snaps :test #'eq)
              (push (list leaf-tbl
                          (copy-list (asql-table-rows leaf-tbl))
                          (asql-table-max-rowid leaf-tbl))
                    snaps))))
        (setq assignments (nreverse assignments))
        ;; Atomically apply inserts AND evaluate RETURNING before committing counters.
        (if upsert-action
            (let* ((leaf-states nil)
                   (shared-affected (when (some (lambda (cl) (eq (second cl) :update))
                                                resolved-clauses)
                                      (make-hash-table :test 'eq)))
                   (parent-ret-plan (when returning
                                      (returning-plan returning alias
                                                      (table-col-name-vec parent-tbl))))
                   (ret-cols (when parent-ret-plan
                               (mapcar #'cdr parent-ret-plan)))
                   (ret-rows nil)
                   (total-tally 0))
              (handler-case
                  (progn
                    (dolist (a assignments)
                      (let* ((leaf-name (first a))
                             (leaf-tbl (second a))
                             (leaf-row (third a))
                             (entry (assoc leaf-tbl leaf-states :test #'eq))
                             (lst (if entry
                                      (cdr entry)
                                      (let* ((lclauses (%pg-remap-upsert-clauses
                                                        parent-tbl leaf-tbl resolved-clauses db))
                                             (first-cl (first lclauses))
                                             (lcnames (table-col-name-vec leaf-tbl))
                                             (lrows (copy-list (asql-table-rows leaf-tbl)))
                                             (new-st (make-ins-state
                                                      :db db :tbl leaf-tbl
                                                      :name leaf-name :alias alias
                                                      :cnames lcnames :params params
                                                      :or-clause (stmt-insert-or-clause stmt)
                                                      :upsert-action upsert-action
                                                      :target-cols (first first-cl)
                                                      :sets (third first-cl)
                                                      :uwhere (fourth first-cl)
                                                      :upsert-clauses lclauses
                                                      :affected-rows shared-affected
                                                      :ret-plan parent-ret-plan
                                                      :rows lrows
                                                      :tail (last lrows)
                                                      :tally 0)))
                                        (%ensure-table-rows-owned leaf-tbl db)
                                        (push (cons leaf-tbl new-st) leaf-states)
                                        new-st)))
                             (prev-tally (ins-state-tally lst)))
                        (insert-upsert-row lst leaf-row)
                        (when (and returning (> (ins-state-tally lst) prev-tally))
                          (push (first (ins-state-ret-rows lst)) ret-rows))))
                    (dolist (entry leaf-states)
                      (let ((ltbl (car entry))
                            (lst (cdr entry)))
                        (incf total-tally (ins-state-tally lst))
                        (when (> (ins-state-tally lst) 0)
                          (setf (asql-table-rows ltbl)
                                (sort-without-rowid-row-list ltbl (ins-state-rows lst)))
                          (clear-table-row-caches ltbl)
                          (unless (table-temp-p db ltbl)
                            (db-mark-table-dirty db (asql-table-name ltbl))))))
                    (setq result
                          (if returning
                              (make-exec-result :columns ret-cols
                                                :rows (nreverse ret-rows)
                                                :command-p t
                                                :tag (format nil "INSERT 0 ~D" total-tally))
                              (if (= total-tally 1)
                                  *insert-0-1-result*
                                  (make-exec-result :command-p t
                                                    :tag (format nil "INSERT 0 ~D" total-tally))))))
                (error (e)
                  (dolist (s snaps)
                    (let ((ltbl (first s))
                          (old-rows (second s))
                          (old-max-rowid (third s)))
                      (setf (asql-table-rows ltbl) old-rows
                            (asql-table-max-rowid ltbl) old-max-rowid)
                      (clear-table-row-caches ltbl)))
                  (when (fboundp '%invalidate-index-flags-cache)
                    (funcall '%invalidate-index-flags-cache))
                  (db-invalidate-dirty-rows db)
                  (error e)))
              (setf (asql-db-last-changes db) total-tally
                    (asql-db-total-changes db) (+ (or (asql-db-total-changes db) 0) total-tally))
              result)
            (progn
              (handler-case
                  (progn
                    (dolist (a assignments)
                      (let ((leaf-tbl (second a))
                            (leaf-row (third a)))
                        (%ensure-table-rows-owned leaf-tbl db)
                        (insert-append-rows-fast leaf-tbl (list leaf-row) db params)))
                    (setq result
                          (if returning
                              (let* ((cnamev (table-col-name-vec parent-tbl))
                                     (plan (returning-plan returning alias cnamev)))
                                (multiple-value-bind (rcnames rrows)
                                    (returning-result plan alias cnamev cand-rows db params)
                                  (make-exec-result :columns rcnames :rows rrows :command-p t
                                                    :tag (%insert-tag nrows))))
                              (if (= nrows 1)
                                  *insert-0-1-result*
                                  (make-exec-result :command-p t :tag (%insert-tag nrows)))))
                    (dolist (s snaps)
                      (let ((ltbl (first s)))
                        (unless (table-temp-p db ltbl)
                          (db-mark-table-dirty db (asql-table-name ltbl))))))
                (error (e)
                  (dolist (s snaps)
                    (let ((ltbl (first s))
                          (old-rows (second s))
                          (old-max-rowid (third s)))
                      (setf (asql-table-rows ltbl) old-rows
                            (asql-table-max-rowid ltbl) old-max-rowid)
                      (clear-table-row-caches ltbl)))
                  (when (fboundp '%invalidate-index-flags-cache)
                    (funcall '%invalidate-index-flags-cache))
                  (db-invalidate-dirty-rows db)
                  (error e)))
              (setf (asql-db-last-changes db) nrows
                    (asql-db-total-changes db) (+ (or (asql-db-total-changes db) 0) nrows))
              result))))))

(defun exec-statement (db stmt params)
  (let* ((file-backed (and (asql-db-pager db)
                           (null (asql-db-shared db))
                           (asql-db-lock-file db)))
         (sh-flock-failed nil))
    ;; Hot path A / A2 / A3: check STMT-SELECT-P once.
    ;; Skips 9-way stmt-read-only-p, stmt-pragma-p, and query_only check;
    ;; avoids unwind-protect when EXCLUSIVE hold is permanent (:exclusive mode);
    ;; and skips exec-statement-1 dispatch + FORMAT tag allocation via %exec-select-fast.
    (when (stmt-select-p stmt)
      (when (null file-backed)
        (let ((res (%exec-select-fast db stmt params)))
          (when (asql-db-ssi-tx db)
            (ssi-record-stmt db stmt))
          (when (asql-db-shared db)
            (tx-log-record db stmt params))
          (return-from exec-statement res)))
      (when (not (asql-db-tx-active db))
        (cond
          ((asql-db-exclusive-held db)
           (if (eq (asql-db-locking-mode db) :exclusive)
               (return-from exec-statement (%exec-select-fast db stmt params))
               (return-from exec-statement
                 (unwind-protect
                      (%exec-select-fast db stmt params)
                   (when (eq (asql-db-locking-mode db) :normal)
                     (db-release-exclusive-hold db))))))
          ((and (eq (asql-db-locking-mode db) :normal)
                (%tx-lock-api-ready-p)
                (or (null *ref-tx-lock-states*)
                    (= (hash-table-count *ref-tx-lock-states*) 0)
                    (null (funcall *fn-tx-lock-level* db))))
           (let ((res (%exec-normal-sh-read db file-backed stmt params t)))
             (if (eq res *sh-flock-contention*)
                 (setq sh-flock-failed t)
                 (return-from exec-statement res)))))))
    ;; Hot path C: file-backed STMT-UPDATE-P skips stmt-read-only-p, pragma
    ;; checks, and tx-ctrl dispatch on both active :exclusive tx and autocommit
    ;; :normal cached PK UPDATEs.
    (when (and file-backed (stmt-update-p stmt))
      (when (asql-db-query-only db)
        (error 'sql-runtime-error :code "25006"
               :message "read-only transaction"))
      (let ((tx-active (asql-db-tx-active db)))
        (cond
          ((and tx-active
                (%tx-lock-api-ready-p)
                (eq (funcall *fn-tx-lock-level* db) :exclusive))
           (let* ((*exec-update-pk-fast-hit* nil)
                  (fast-res (%try-exec-update-pk-fast-direct db stmt params)))
             (when fast-res
               (when (asql-db-ssi-tx db)
                 (ssi-record-stmt db stmt))
               (return-from exec-statement fast-res))))
          ((and (not tx-active)
                (eq (asql-db-locking-mode db) :normal)
                (not (asql-db-exclusive-held db))
                (null (asql-db-foreign-keys db))
                (null (asql-db-deferred-fk-pending db))
                (not (asql-db-defer-fk-all db))
                (%tx-lock-api-ready-p)
                *fn-tx-lock-acquire-fast-ex*
                *fn-tx-lock-release-fast-ex*
                (or (null *ref-tx-lock-states*)
                    (= (hash-table-count *ref-tx-lock-states*) 0)))
           (let ((plan (gethash stmt *prepared-update-pk-cache*)))
             (when (and plan
                        (null (stmt-update-ctes stmt))
                        (let ((att (asql-db-attached db))
                              (tt (asql-db-temp-tables db))
                              (fts (asql-db-fts-tables db))
                              (trg (asql-db-triggers db))
                              (ttrg (asql-db-temp-triggers db)))
                          (and (or (null att) (= (hash-table-count att) 0))
                               (or (null tt) (= (hash-table-count tt) 0))
                               (or (null fts) (= (hash-table-count fts) 0))
                               (or (null trg) (= (hash-table-count trg) 0))
                               (or (null ttrg) (= (hash-table-count ttrg) 0)))))
               (let ((wf nil)
                     (acquired nil)
                     (fast-res nil)
                     (pv (cond ((null params) nil)
                               ((vectorp params) params)
                               (t (coerce params 'vector)))))
                 (unwind-protect
                      (progn
                        (multiple-value-bind (w stale)
                            (funcall *fn-tx-lock-acquire-fast-ex* db file-backed)
                          (setq wf w acquired t)
                          (when stale
                            (db-reload-from-disk db)))
                        (let ((*exec-update-pk-fast-hit* nil))
                          (setq fast-res (%exec-update-pk-plan db stmt plan pv))
                          (unless fast-res
                            (setq fast-res (%try-exec-update-pk-fast-direct db stmt pv)))
                          (when fast-res
                            (cond
                              ((eq fast-res *update-0-1-result*)
                               (maybe-persist db)
                               (%db-bump-lock-gen-held db file-backed))
                              ((not (asql-db-persist-valid db))
                               (maybe-persist db)
                               (%db-bump-lock-gen-held db file-backed))))))
                   (when acquired
                     (funcall *fn-tx-lock-release-fast-ex* file-backed wf)))
                 (when fast-res
                   (return-from exec-statement fast-res)))))))))
    ;; Hot path B: non-file-backed INSERT skips stmt-read-only-p/stmt-mutating-p.
    ;; Pure :memory: DBs (no pager, no shared) try %exec-mem-insert-fast first,
    ;; bypassing exec-statement-1 and exec-insert wrapper overhead for cached plans.
    (when (and (null file-backed) (stmt-insert-p stmt))
      (let ((pure-mem (and (null (asql-db-pager db))
                           (null (asql-db-shared db))))
            (tx-active (asql-db-tx-active db)))
        (when (or tx-active pure-mem)
          (when (asql-db-query-only db)
            (error 'sql-runtime-error :code "25006"
                   :message "read-only transaction"))
          (let ((no-active-tx (or tx-active
                                  (let ((tm (asql-db-txm db)))
                                    (not (and tm (asql.wal::tx-manager-active tm)))))))
            (when (and pure-mem no-active-tx
                       (not (%insert-stmt-has-subscript-p stmt))
                       (not (%pg-partition-insert-p db stmt)))
              (let ((fast-res (%exec-mem-insert-fast db stmt params)))
                (when fast-res
                  (return-from exec-statement fast-res))))
            (when (or tx-active
                      (and pure-mem
                           no-active-tx
                           (null (asql-db-foreign-keys db))
                           (null (asql-db-deferred-fk-pending db))))
              (let* ((*tx-serial-db* (when (db-isolated-p db) db))
                     (*tx-serial-allocs* (when *tx-serial-db* (cons :capture nil)))
                     (res (if (%pg-partition-insert-p db stmt)
                              (%pg-exec-partition-insert db stmt params)
                              (progn
                                (%ensure-stmt-tables-owned db stmt)
                                (%exec-stmt-1-checked db stmt params)))))
                (when (asql-db-ssi-tx db)
                  (ssi-record-stmt db stmt))
                (when (asql-db-shared db)
                  (tx-log-record db stmt params))
                (return-from exec-statement res)))))))
    (let* ((read-only (stmt-read-only-p stmt)))
      (when (and (or (not read-only) (stmt-pragma-p stmt))
                 (asql-db-query-only db)
                 (or (stmt-mutating-p stmt)
                     (and (stmt-pragma-p stmt)
                          (let* ((raw-pn (asql.sql::stmt-pragma-name stmt))
                                 (dot (and (stringp raw-pn) (position #\. raw-pn :from-end t)))
                                 (pn (if dot (subseq raw-pn (1+ dot)) raw-pn)))
                            (and (stringp pn) (string-equal pn "query_only")))
                          (let ((v (asql.sql::stmt-pragma-value stmt)))
                            (and v (not (%ro-setting-on-p
                                         (if (stringp v) v (format nil "~A" v)))))))))
        (error 'sql-runtime-error :code "25006"
               :message "read-only transaction"))
      (let* ((autocommit (not (asql-db-tx-active db))))
        ;; Fast path 1: non-file-backed read-only (:memory: / pgwire session view).
        (when (and read-only (null file-backed))
          (let ((res (exec-statement-1 db stmt params)))
            (when (asql-db-ssi-tx db)
              (ssi-record-stmt db stmt))
            (when (asql-db-shared db)
              (tx-log-record db stmt params))
            (return-from exec-statement res)))
        ;; Fast path 2: non-file-backed active transaction DML (:memory: / pgwire session view).
        (when (and (not autocommit)
                   (null file-backed)
                   (or (stmt-insert-p stmt) (stmt-update-p stmt) (stmt-delete-p stmt)))
          (let* ((*exec-update-pk-fast-hit* nil)
                 (*tx-serial-db* (when (and (db-isolated-p db) (stmt-insert-p stmt)) db))
                 (*tx-serial-allocs* (when *tx-serial-db* (cons :capture nil)))
                 (res (progn
                        (%ensure-stmt-tables-owned db stmt)
                        (or (and (stmt-update-p stmt)
                                 (%try-exec-update-pk-fast-direct db stmt params))
                            (%exec-stmt-1-checked db stmt params)))))
            (unless *exec-update-pk-fast-hit*
              (if (or (stmt-insert-p stmt) (stmt-update-p stmt))
                  (db-invalidate-dirty-rows db)
                  (db-mark-dirty-structural db t)))
            (when (asql-db-ssi-tx db)
              (ssi-record-stmt db stmt))
            (when (asql-db-shared db)
              (tx-log-record db stmt params))
            (return-from exec-statement res)))
        ;; Fast path 3: active transaction already holds :exclusive lock for DML.
        ;; Try direct PK UPDATE fast path first (no triggers possible, no unwind-protect).
        ;; Otherwise unwind-protect tx-lock-end in case a trigger RAISE(ROLLBACK)
        ;; terminates the transaction inside exec-statement-1.
        (when (and (not autocommit)
                   file-backed
                   (or (stmt-insert-p stmt) (stmt-update-p stmt) (stmt-delete-p stmt))
                   (%tx-lock-api-ready-p)
                   (eq (funcall *fn-tx-lock-level* db) :exclusive))
          (when (stmt-update-p stmt)
            (%ensure-stmt-tables-owned db stmt)
            (let* ((*exec-update-pk-fast-hit* nil)
                   (fast-res (%try-exec-update-pk-fast-direct db stmt params)))
              (when fast-res
                (when (asql-db-ssi-tx db)
                  (ssi-record-stmt db stmt))
                (return-from exec-statement fast-res))))
          (return-from exec-statement
            (unwind-protect
                 (let* ((*exec-update-pk-fast-hit* nil)
                        (*tx-serial-db* (when (and (db-isolated-p db) (stmt-insert-p stmt)) db))
                        (*tx-serial-allocs* (when *tx-serial-db* (cons :capture nil)))
                        (res (if (%pg-partition-insert-p db stmt)
                                 (%pg-exec-partition-insert db stmt params)
                                 (progn
                                   (%ensure-stmt-tables-owned db stmt)
                                   (%exec-stmt-1-checked db stmt params)))))
                   (unless *exec-update-pk-fast-hit*
                     (if (or (stmt-insert-p stmt) (stmt-update-p stmt))
                         (db-invalidate-dirty-rows db)
                         (db-mark-dirty-structural db t)))
                   (when (asql-db-ssi-tx db)
                     (ssi-record-stmt db stmt))
                   (tx-log-record db stmt params)
                   res)
              (unless (asql-db-tx-active db)
                (funcall *fn-tx-lock-end* db)))))
        ;; Fast path 4: file-backed autocommit non-PRAGMA read-only statement (NORMAL mode only).
        (when (and (not sh-flock-failed)
                   autocommit
                   read-only
                   file-backed
                   (eq (asql-db-locking-mode db) :normal)
                   (not (asql-db-exclusive-held db))
                   (not (stmt-pragma-p stmt))
                   (%tx-lock-api-ready-p)
                   (or (null *ref-tx-lock-states*)
                       (= (hash-table-count *ref-tx-lock-states*) 0)
                       (null (funcall *fn-tx-lock-level* db))))
          (let ((res (%exec-normal-sh-read db file-backed stmt params)))
            (if (eq res *sh-flock-contention*)
                (setq sh-flock-failed t)
                (return-from exec-statement res))))
      (let* ((is-pragma (stmt-pragma-p stmt))
             (pname (if is-pragma (pragma-base-name stmt) ""))
             (is-busy-pragma (and is-pragma (string= pname "busy_timeout")))
             (is-wal-ckpt-pragma (and is-pragma (string= pname "wal_checkpoint")))
             (is-locking-mode-pragma (and is-pragma (string= pname "locking_mode")))
             (is-commit (or (stmt-commit-p stmt)
                            (and (consp stmt) (eq (car stmt) :commit-chain))))
             (is-rollback (or (stmt-rollback-p stmt)
                              (and (consp stmt) (eq (car stmt) :rollback-chain))))
             (is-tx-ctrl (or (stmt-begin-p stmt) is-commit is-rollback
                             (stmt-rollback-to-p stmt) (stmt-savepoint-p stmt)
                             (stmt-release-p stmt)))
             (excl-active (and file-backed
                               (not is-busy-pragma)
                               (not is-locking-mode-pragma)
                               (not (and autocommit is-wal-ckpt-pragma))
                               (or (eq (asql-db-locking-mode db) :exclusive)
                                   (asql-db-exclusive-held db))))
             (use-tx-lock (and file-backed
                               (not excl-active)
                               (not is-locking-mode-pragma)
                               (%tx-lock-api-ready-p)
                               (not is-busy-pragma)
                               (not (and autocommit is-wal-ckpt-pragma))))
             (use-lock (and (not use-tx-lock)
                            (not excl-active)
                            (not is-locking-mode-pragma)
                            file-backed
                            (not is-busy-pragma)
                            (not (and autocommit is-wal-ckpt-pragma))
                            (or autocommit is-commit)))
             (locked nil)
             (fast-sh-locked nil)
             (tx-write-locked nil)
             (end-tx-lock nil)
             (release-on-no-tx nil)
             (defer-check (and autocommit (db-deferred-fk-active-p db)
                               (or (stmt-insert-p stmt) (stmt-update-p stmt)
                                   (stmt-delete-p stmt))))
             (snap (when defer-check (snapshot-all-table-rows db))))
        (unwind-protect
             (progn
               (cond
                 (excl-active
                  (unless (asql-db-exclusive-held db)
                    (db-acquire-exclusive-hold db)))
                 (use-tx-lock
                  (cond
                    ;; --- Autocommit statements ---
                    ((and autocommit (stmt-begin-p stmt))
                     (let ((mode (%begin-mode-lock-mode (asql.sql::stmt-begin-mode stmt))))
                       (setq release-on-no-tx t)
                       (multiple-value-bind (lvl stale) (funcall *fn-tx-lock-begin* db mode)
                         (when stale
                           (cond
                             ((eq lvl :exclusive)
                              (db-reload-from-disk db))
                             ((eq lvl :reserved)
                              (%db-refresh-reserved-if-stale db)))))))
                    ((and autocommit (stmt-savepoint-p stmt))
                     (setq release-on-no-tx t)
                     (funcall *fn-tx-lock-begin* db :deferred))
                    ((and autocommit read-only)
                     (let ((lf (asql-db-lock-file db)))
                       (if (and (not sh-flock-failed)
                                (null (funcall *fn-tx-lock-level* db))
                                (asql.storage::os-flock
                                 lf (logior asql.storage::+lock-sh+ asql.storage::+lock-nb+)))
                           (progn
                             (setq fast-sh-locked t)
                             (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                               (declare (ignore pid))
                               (unless (= g (or (asql-db-lock-gen db) 0))
                                 (setq fast-sh-locked nil)
                                 (asql.storage::os-flock lf asql.storage::+lock-un+)
                                 (db-acquire-lock db)
                                 (setq locked t)
                                 (multiple-value-bind (g2 pid2) (db-read-lock-stamp lf)
                                   (declare (ignore pid2))
                                   (when (/= g2 (or (asql-db-lock-gen db) 0))
                                     (db-reload-from-disk db))))))
                           (progn
                             (setq end-tx-lock t)
                             (multiple-value-bind (lvl stale) (funcall *fn-tx-lock-on-read* db)
                               (declare (ignore lvl))
                               (when stale
                                 (funcall *fn-tx-lock-end* db)
                                 (setq end-tx-lock nil)
                                 (db-acquire-lock db)
                                 (setq locked t)
                                 (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                                   (declare (ignore pid))
                                   (when (/= g (asql-db-lock-gen db))
                                     (db-reload-from-disk db)))))))))
                    ((and autocommit (not is-tx-ctrl))
                     (setq end-tx-lock t
                           tx-write-locked t)
                     (multiple-value-bind (lvl stale) (funcall *fn-tx-lock-begin* db :exclusive)
                       (declare (ignore lvl))
                       (when stale
                         (db-reload-from-disk db))))
                    ;; --- Active transaction statements ---
                    ((and (not autocommit) read-only)
                     (multiple-value-bind (lvl stale) (funcall *fn-tx-lock-on-read* db)
                       (when (and stale (eq lvl :shared) (not (db-dirty-p db)))
                         (%db-reload-tx-snapshot-if-stale db))))
                    ((and (not autocommit) is-commit)
                     (setq release-on-no-tx t)
                     (funcall 'tx-lock-on-write db)
                     (setq tx-write-locked t))
                    ((and (not autocommit) is-rollback)
                     (setq release-on-no-tx t))
                    ((and (not autocommit) (not is-tx-ctrl))
                     (setq release-on-no-tx t)
                     (unless (eq (funcall *fn-tx-lock-level* db) :exclusive)
                       (funcall *fn-tx-lock-on-write* db))
                     (setq tx-write-locked t))
                    ((not autocommit)
                     (setq release-on-no-tx t))))
                 (use-lock
                  (cond
                    (read-only
                     (multiple-value-bind (g pid) (db-read-lock-stamp (asql-db-lock-file db))
                       (declare (ignore pid))
                       (when (/= g (asql-db-lock-gen db))
                         (db-acquire-lock db)
                         (setq locked t)
                         (db-reload-from-disk db)
                         (db-release-lock db)
                         (setq locked nil))))
                    ((stmt-begin-p stmt)
                     (multiple-value-bind (g pid) (db-read-lock-stamp (asql-db-lock-file db))
                       (declare (ignore pid))
                       (when (/= g (asql-db-lock-gen db))
                         (db-acquire-lock db)
                         (setq locked t)
                         (db-reload-from-disk db)
                         (db-release-lock db)
                         (setq locked nil))))
                    (is-commit
                     (db-acquire-lock db)
                     (setq locked t)
                     (multiple-value-bind (g pid) (db-read-lock-stamp (asql-db-lock-file db))
                       (declare (ignore pid))
                       (when (/= g (asql-db-lock-gen db))
                         (error 'sql-runtime-error :code "40001"
                                :message "database changed by another process during transaction"))))
                    ((not is-tx-ctrl)
                     (db-acquire-lock db)
                     (setq locked t)
                     (multiple-value-bind (g pid) (db-read-lock-stamp (asql-db-lock-file db))
                       (declare (ignore pid))
                       (when (/= g (asql-db-lock-gen db))
                         (db-reload-from-disk db)))))))
               (handler-case
                   (let* ((*exec-update-pk-fast-hit* nil)
                          (*tx-serial-db* (when (and (db-isolated-p db) (stmt-insert-p stmt)) db))
                          (*tx-serial-allocs* (when *tx-serial-db* (cons :capture nil)))
                          (*pending-tx-begin-mode* (when (stmt-begin-p stmt)
                                                     (asql.sql::stmt-begin-mode stmt)))
                          ;; Capture temp targeting before execution so DROP/RENAME of
                          ;; session-local TEMP objects stays excluded from txlog even
                          ;; after the object has been removed or renamed.
                          (pre-temp (and (db-isolated-p db)
                                         (asql-db-tx-active db)
                                         (tx-replayable-p stmt)
                                         (stmt-touches-temp-p db stmt)))
                          (res (if (%pg-partition-insert-p db stmt)
                                   (%pg-exec-partition-insert db stmt params)
                                   (progn
                                     (when (and (not read-only) (not is-tx-ctrl))
                                       (%ensure-stmt-tables-owned db stmt))
                                     (or (and (stmt-update-p stmt)
                                              (%try-exec-update-pk-fast-direct db stmt params))
                                         (and (stmt-delete-p stmt)
                                              (%try-exec-delete-pk-fast-direct db stmt params))
                                         (%exec-stmt-1-checked db stmt params))))))
                     (when (and (asql-db-ssi-tx db) (not is-tx-ctrl))
                       (ssi-record-stmt db stmt))
                     ;; Any non-fast-path mutating statement invalidates dirty-row tracking
                     ;; so persistence falls back to the full row-scan in-place path.
                     (when (and (not *exec-update-pk-fast-hit*)
                                (not read-only)
                                (not is-tx-ctrl))
                       (if (or (stmt-insert-p stmt) (%insert-overriding-stmt-p stmt) (stmt-update-p stmt))
                           (db-invalidate-dirty-rows db)
                           (db-mark-dirty-structural db t)))
                     ;; inside an isolated session transaction, remember the change so COMMIT
                     ;; can merge it into the latest committed catalog
                     (unless pre-temp
                       (tx-log-record db stmt params))
                     (when (and (or autocommit is-commit)
                                (not (or read-only
                                         (stmt-begin-p stmt)
                                         is-rollback
                                         (stmt-rollback-to-p stmt)
                                         (stmt-release-p stmt)
                                         (stmt-savepoint-p stmt)
                                         (asql.sql::stmt-attach-p stmt)
                                         (asql.sql::stmt-detach-p stmt))))
                       ;; an autocommit statement commits implicitly: deferred FKs are due
                       (when (and autocommit (asql-db-deferred-fk-pending db))
                         (fk-deferred-commit db))
                       (let ((had-dirty (db-dirty-p db))
                             (need-persist-full (not (asql-db-persist-valid db))))
                         (maybe-persist db)
                         (when (and (or locked tx-write-locked excl-active)
                                    (not (asql-db-tx-active db))
                                    (or had-dirty need-persist-full (and locked (not is-commit))))
                           (%db-bump-lock-gen db))))
                     res)
                 (error (e)
                   (when (and snap (asql-db-deferred-fk-pending db))
                     ;; a failed implicit commit leaves no partial state behind
                     (restore-table-rows-snapshot snap)
                     (setf (asql-db-deferred-fk-pending db) nil))
                   (error e))))
          (when fast-sh-locked
            (asql.storage::os-flock (asql-db-lock-file db) asql.storage::+lock-un+))
          (when locked (db-release-lock db))
          (when (and use-tx-lock
                     (or end-tx-lock
                         (and release-on-no-tx (not (asql-db-tx-active db)))))
            (funcall 'tx-lock-end db))
          (when (and excl-active
                     (eq (asql-db-locking-mode db) :normal)
                     (not (asql-db-tx-active db)))
            (db-release-exclusive-hold db))))))))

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
    ("default_transaction_deferrable" . "off")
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
    ("transaction_read_only" . "off")
    ("transaction_deferrable" . "off"))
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

(defun exec-set-transaction (db stmt)
  "Apply combined (:set-transaction :isolation ... :read-only ... :deferrable ...)."
  (let* ((opts (cdr stmt))
         (iso (getf opts :isolation))
         (ro (getf opts :read-only))
         (def (getf opts :deferrable)))
    (when iso
      (exec-set db (asql.sql::make-stmt-set :name "transaction_isolation" :value iso)))
    (when ro
      (exec-set db (asql.sql::make-stmt-set
                    :name "transaction_read_only"
                    :value (if (eq ro :read-only) "on" "off"))))
    (when def
      (setting-set db "transaction_deferrable"
                   (if (eq def :deferrable) "on" "off"))))
  (make-exec-result :command-p t :tag "SET"))

(defun exec-set (db stmt)
  "SET name = value / SET name TO value / SET name TO DEFAULT."
  (let ((name (asql.sql::stmt-set-name stmt))
        (value (asql.sql::stmt-set-value stmt)))
    (cond
      ((string-equal name "default_transaction_isolation")
       (if value
           (let ((iso (normalize-isolation-level value)))
             (setting-set db "default_transaction_isolation" iso)
             (unless (asql-db-tx-active db)
               (setting-set db "transaction_isolation" iso)))
           (progn
             (setting-reset db "default_transaction_isolation")
             (unless (asql-db-tx-active db)
               (setting-reset db "transaction_isolation")))))
      ((string-equal name "transaction_isolation")
       (if value
           (let ((iso (normalize-isolation-level value)))
             (setting-set db "transaction_isolation" iso)
             (when (asql-db-tx-active db)
               (setf (asql-db-tx-isolation db) iso)
               (if (string= iso "serializable")
                   (when (null (asql-db-ssi-tx db))
                     (setf (asql-db-ssi-tx db)
                           (asql.wal:ssi-begin-tx (db-ssi-tracker db))))
                   (setf (asql-db-ssi-tx db) nil))))
           (progn
             (setting-set db "transaction_isolation"
                          (or (setting-get db "default_transaction_isolation")
                              "read committed"))
             (when (asql-db-tx-active db)
               (let ((iso (setting-get db "transaction_isolation")))
                 (setf (asql-db-tx-isolation db) iso)
                 (if (string= iso "serializable")
                     (when (null (asql-db-ssi-tx db))
                       (setf (asql-db-ssi-tx db)
                             (asql.wal:ssi-begin-tx (db-ssi-tracker db))))
                     (setf (asql-db-ssi-tx db) nil)))))))
      ((string-equal name "default_transaction_read_only")
       (if value
           (let ((ro (if (%ro-setting-on-p value) "on" "off")))
             (setting-set db "default_transaction_read_only" ro)
             (unless (asql-db-tx-active db)
               (setting-set db "transaction_read_only" ro)
               (setf (asql-db-query-only db) (string= ro "on"))))
           (progn
             (setting-reset db "default_transaction_read_only")
             (unless (asql-db-tx-active db)
               (setting-reset db "transaction_read_only")
               (setf (asql-db-query-only db) nil)))))
      ((string-equal name "transaction_read_only")
       (if value
           (let ((ro (if (%ro-setting-on-p value) "on" "off")))
             (setting-set db "transaction_read_only" ro)
             (setf (asql-db-query-only db) (string= ro "on")))
           (let ((ro (or (setting-get db "default_transaction_read_only") "off")))
             (setting-set db "transaction_read_only" ro)
             (setf (asql-db-query-only db) (string= ro "on")))))
      (value
       (setting-set db name value))
      (t
       (setting-reset db name)))
    (make-exec-result :command-p t :tag "SET")))

(defun exec-reset (db stmt)
  "RESET name / RESET ALL."
  (let ((name (asql.sql::stmt-reset-name stmt)))
    (cond
      ((string-equal name "all")
       (clrhash (db-settings db))
       (if (asql-db-tx-active db)
           (when (asql-db-query-only db)
             (setting-set db "transaction_read_only" "on"))
           (setf (asql-db-query-only db) nil)))
      ((string-equal name "default_transaction_isolation")
       (setting-reset db "default_transaction_isolation")
       (unless (asql-db-tx-active db)
         (setting-reset db "transaction_isolation")))
      ((string-equal name "transaction_isolation")
       (let ((iso (or (setting-get db "default_transaction_isolation")
                      "read committed")))
         (setting-set db "transaction_isolation" iso)
         (when (asql-db-tx-active db)
           (setf (asql-db-tx-isolation db) iso)
           (if (string= iso "serializable")
               (when (null (asql-db-ssi-tx db))
                 (setf (asql-db-ssi-tx db)
                       (asql.wal:ssi-begin-tx (db-ssi-tracker db))))
               (setf (asql-db-ssi-tx db) nil)))))
      ((string-equal name "default_transaction_read_only")
       (setting-reset db "default_transaction_read_only")
       (unless (asql-db-tx-active db)
         (setting-reset db "transaction_read_only")
         (setf (asql-db-query-only db) nil)))
      ((string-equal name "transaction_read_only")
       (let ((ro (or (setting-get db "default_transaction_read_only") "off")))
         (when (and (asql-db-tx-active db)
                    (asql-db-query-only db)
                    (not (string= ro "on")))
           (error 'sql-runtime-error :code "25006"
                  :message "read-only transaction"))
         (setting-set db "transaction_read_only" ro)
         (setf (asql-db-query-only db) (string= ro "on"))))
      (t
       (setting-reset db name)))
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

