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
  (fks nil))                                 ; FOREIGN KEYs: (parent-table . parent-column-names)
(defstruct asql-table name columns rows      ; columns: vector of colinfo, rows: list of vectors
  (col-hash nil)                             ; per-column value index cache, see TABLE-COL-INDEX
  (col-names-cache nil)                      ; (COLUMNS . NAME-VECTOR), see TABLE-COL-NAME-VEC
  (checks nil))                              ; table-level CHECK constraint expressions
(defstruct asql-index name table columns unique entries) ; entries: (key-values . rowid) mirror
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
  ;; --- bounded parsed-statement cache --------------------------------------
  (stmt-cache nil)                              ; hash: SQL text -> parsed statement list
  ;; --- multi-connection transaction isolation (pgwire sessions) -------------
  (shared nil)                                  ; the committed DB this session view mirrors
  (txlog nil))                                  ; reversed list of (stmt . params) since BEGIN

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
  "T when STMT is DDL or a PRAGMA: the parsed-statement cache must be dropped."
  (or (stmt-create-table-p stmt) (stmt-create-table-as-p stmt)
      (stmt-drop-table-p stmt)
      (stmt-create-index-p stmt) (stmt-drop-index-p stmt)
      (stmt-alter-add-p stmt) (stmt-alter-rename-table-p stmt)
      (stmt-alter-rename-column-p stmt) (stmt-alter-drop-column-p stmt)
      (stmt-pragma-p stmt)))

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
                   :checks (asql-table-checks tbl)))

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
                                          :entries (asql-index-entries v))))
                 (asql-db-indexes db))
        (setf (asql-db-tables db) tables
              (asql-db-indexes db) indexes)
        (db-clear-dirty db))))
  (setf (asql-db-txlog db) nil)
  (values))

(defun attach-db-view (db)
  "Drop DB's private working copy and re-point it at the shared committed
catalog.  After this the session sees exactly the committed state."
  (let ((shared (asql-db-shared db)))
    (when shared
      (setf (asql-db-tables db) (asql-db-tables shared)
            (asql-db-indexes db) (asql-db-indexes shared))))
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
                  (asql-table-checks tbl) (asql-table-checks (cdr p)))
            (setf (gethash (car p) tables)
                  (make-asql-table :name (asql-table-name (cdr p))
                                   :columns (asql-table-columns (cdr p))
                                   :rows (copy-list (asql-table-rows (cdr p)))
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

(defun find-table (db name)
  (gethash name (asql-db-tables db)))

(defun require-table (db name)
  (or (find-table db name)
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: ~A" name))))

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
          (push (list i (car fk) (cdr fk)) out))))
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

(defun validate-foreign-keys (tbl rows db)
  "Enforce TBL's FOREIGN KEYs on ROWS when PRAGMA foreign_keys is ON.
A NULL child value always satisfies the constraint (SQL standard)."
  (when (and db (asql-db-foreign-keys db))
    (let ((cols (asql-table-columns tbl)))
      (dolist (spec (table-fk-list tbl))
        (let* ((cidx (first spec))
               (ptable (second spec))
               (pcol (fk-parent-col-name db spec))
               (buckets (if pcol (fk-parent-buckets db ptable pcol) nil)))
          (dolist (r rows)
            (let ((v (aref r cidx)))
              (unless (sql-null-p v)
                (when (or (null buckets)
                          (not (nth-value 1 (gethash (sql-value-key v) buckets))))
                  (error 'sql-runtime-error :code "23503"
                         :message (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                          (asql-table-name tbl)
                                          (colinfo-name (aref cols cidx))
                                          ptable pcol))))))))))
  t)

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
          (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
            (error 'sql-runtime-error :code "23502"
                   :message (format nil "NOT NULL constraint failed: ~A.~A"
                                    (asql-table-name tbl) (colinfo-name c)))))))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (when (or (colinfo-primary-key c) (colinfo-unique c))
          (let ((seen (make-hash-table :test 'equal)))
            (dolist (r all-rows)
              (let ((v (aref r i)))
                (unless (sql-null-p v)
                  (let ((k (sql-value-key v)))
                    (when (nth-value 1 (gethash k seen))
                      (error 'sql-runtime-error :code "23505"
                             :message (format nil "UNIQUE constraint failed: ~A.~A"
                                              (asql-table-name tbl) (colinfo-name c))))
                    (setf (gethash k seen) t))))))))))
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
                              :checks (asql-table-checks v)))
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
                             :rows (copy-list (asql-table-rows (cdr p)))
                             :checks (asql-table-checks (cdr p)))))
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
                              :default (col-def-default cd)
                              :checks (col-def-checks cd)
                              :fks (col-def-references cd))
                infos)))
      (setf (gethash name (asql-db-tables db))
            (make-asql-table :name name
                             :columns (coerce (nreverse infos) 'vector)
                             :rows nil
                             :checks (stmt-create-table-checks stmt)))
      (db-mark-schema-dirty db)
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
        (setf (gethash name (asql-db-tables db))
              (make-asql-table :name name
                               :columns (coerce (nreverse infos) 'vector)
                               :rows (mapcar #'vec-copy qrows)))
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
                                   :entries (asql-index-entries ix))))))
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
    (t e)))

(defun rename-parent-col-in-fks (fks old new tname)
  "Copy FOREIGN KEY specs FKS, renaming parent column OLD to NEW in every spec
whose parent table is TNAME."
  (mapcar (lambda (fk)
            (if (string= (car fk) tname)
                (cons (car fk)
                      (mapcar (lambda (cn) (if (string= cn old) new cn))
                              (cdr fk)))
                fk))
          fks))

(defun table-references-parent-col-p (tbl ptable pcol)
  "T when one of TBL's FOREIGN KEYs explicitly references PTABLE(PCOL)."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols)))
    (dotimes (i n nil)
      (dolist (fk (colinfo-fks (aref cols i)))
        (when (and (string= (car fk) ptable)
                   (member pcol (cdr fk) :test #'string=))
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
                                (and (string= (car fk) tname)
                                     (member old (cdr fk) :test #'string=)))
                              (colinfo-fks c))
                        (make-colinfo
                         :name (colinfo-name c)
                         :type (colinfo-type c)
                         :not-null (colinfo-not-null c)
                         :primary-key (colinfo-primary-key c)
                         :unique (colinfo-unique c)
                         :default (colinfo-default c)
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
                                 :entries (asql-index-entries ix))))))
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))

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
           (db-mark-schema-dirty db)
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
      (db-mark-schema-dirty db)
      (make-exec-result :command-p t :tag "CREATE INDEX"))))

(defun exec-drop-index (db stmt)
  (let ((iname (stmt-drop-index-name stmt)))
    (cond ((nth-value 1 (gethash iname (asql-db-indexes db)))
           (remhash iname (asql-db-indexes db))
           (db-mark-schema-dirty db)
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
  "Column indexes of TBL carrying a PRIMARY KEY or UNIQUE constraint."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (out nil))
    (dotimes (i n (nreverse out))
      (let ((c (aref cols i)))
        (when (or (colinfo-primary-key c) (colinfo-unique c))
          (push i out))))))

(defun row-conflicts (tbl row others)
  "Every (COLIDX . EXISTING-ROW) collision between ROW and OTHERS on a PRIMARY
KEY / UNIQUE column of TBL.  NULLs never collide, exactly as in SQLite."
  (let ((out nil))
    (dolist (ci (unique-key-cols tbl) (nreverse out))
      (let ((v (aref row ci)))
        (unless (sql-null-p v)
          (let ((k (sql-value-key v)))
            (dolist (r others)
              (let ((rv (aref r ci)))
                (unless (sql-null-p rv)
                  (when (equal k (sql-value-key rv))
                    (push (cons ci r) out)))))))))))

(defun row-conflict-rows-on (tbl row others cols)
  "The first row of OTHERS that ROW collides with on the columns COLS, or NIL."
  (dolist (ci cols nil)
    (let ((v (aref row ci)))
      (unless (sql-null-p v)
        (let ((k (sql-value-key v)))
          (dolist (r others)
            (let ((rv (aref r ci)))
              (when (and (not (sql-null-p rv)) (equal k (sql-value-key rv)))
                (return-from row-conflict-rows-on r)))))))))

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

(defun row-unique-violation (tbl row others)
  "NIL, or (CODE . MESSAGE) when ROW collides with a row of OTHERS on a PRIMARY
KEY / UNIQUE column of TBL."
  (let ((c (car (row-conflicts tbl row others))))
    (when c
      (cons "23505"
            (format nil "UNIQUE constraint failed: ~A.~A"
                    (asql-table-name tbl)
                    (colinfo-name (aref (asql-table-columns tbl) (car c))))))))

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
               (pcol (fk-parent-col-name db spec))
               (buckets (if pcol (fk-parent-buckets db ptable pcol) nil))
               (v (aref row cidx)))
          (unless (sql-null-p v)
            (when (or (null buckets)
                      (not (nth-value 1 (gethash (sql-value-key v) buckets))))
              (return (cons "23503"
                            (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                    (asql-table-name tbl)
                                    (colinfo-name (aref cols cidx))
                                    ptable pcol))))))))))

(defun row-violation (tbl row others db params)
  "The first constraint violation of ROW against TBL's other rows OTHERS, as
(CODE . MESSAGE), or NIL.  Checks run in SQLite's reporting order:
NOT NULL, UNIQUE, CHECK, FOREIGN KEY."
  (or (row-not-null-violation tbl row)
      (row-unique-violation tbl row others)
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
  "Resolve the column names of an assignment list SETS against TBL."
  (mapcar (lambda (s)
            (let ((pos (position (car s) (table-col-names tbl) :test #'string=)))
              (unless pos
                (error 'sql-runtime-error :code "42703"
                       :message (format nil "no such column: ~A" (car s))))
              (cons pos (cdr s))))
          sets))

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
             (push row rows)))))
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
             (push row rows)))))
      (t (error 'sql-syntax-error :message "INSERT requires VALUES or SELECT")))
    (nreverse rows)))

(defun resolve-upsert-target (tbl target)
  "Conflict target columns of an ON CONFLICT clause: :ANY when the target was
omitted, else the one column index carrying a PRIMARY KEY / UNIQUE constraint.
A target that names no unique constraint is refused exactly like SQLite."
  (if (eq target :any)
      :any
      (progn
        (when (or (null target) (/= (length target) 1))
          (error 'sql-runtime-error :code "42601"
                 :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
        (let* ((cname (first target))
               (idx (position cname (table-col-names tbl) :test #'string=)))
          (unless idx
            (error 'sql-runtime-error :code "42703"
                   :message (format nil "no such column: ~A" cname)))
          (let ((c (aref (asql-table-columns tbl) idx)))
            (unless (or (colinfo-primary-key c) (colinfo-unique c))
              (error 'sql-runtime-error :code "42601"
                     :message "ON CONFLICT clause does not match any PRIMARY KEY or UNIQUE constraint"))
            (list idx))))))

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
    (signal-violation (row-unique-violation tbl row (ins-state-rows st)))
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
         (hit (row-conflict-rows-on tbl cand rows
                                    (if (eq tcols :any)
                                        (unique-key-cols tbl)
                                        tcols))))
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
        (setf (asql-table-rows tbl) orig)
        (error e)))
    (when (> (ins-state-tally st) 0)
      (setf (asql-table-rows tbl) (ins-state-rows st))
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
         (cols (asql-table-columns tbl))
         (ncols (length cols))
         (cnames (table-col-names tbl))
         (stmt-cols (stmt-insert-columns stmt))
         (or-clause (stmt-insert-or-clause stmt))
         (upsert-action (stmt-insert-upsert-action stmt))
         (returning (stmt-insert-returning stmt))
         (idxs (if stmt-cols
                   (mapcar (lambda (cn)
                             (let ((pos (position cn cnames :test #'string=)))
                               (unless pos
                                 (error 'sql-runtime-error :code "42703"
                                        :message (format nil "no such column: ~A" cn)))
                               pos))
                           stmt-cols)
                   (let ((l nil)) (dotimes (i ncols (nreverse l)) (push i l))))))
    (if (or (not (member or-clause '(nil :abort))) upsert-action)
        (exec-insert-conflicts db stmt tbl name idxs params)
        ;; plain INSERT: one atomic batch, exactly as before
        (let ((new-rows (insert-candidate-rows db stmt tbl idxs params)))
          (when new-rows
            (let ((all (append (asql-table-rows tbl) new-rows)))
              (validate-row-set tbl all new-rows db params)
              (setf (asql-table-rows tbl) all)))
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
      ;; a child row still pointing at a key this UPDATE removes refuses it
      (fk-enforce-parent-change db tname (asql-table-rows tbl) new-rows))
    (setf (asql-table-rows tbl) new-rows)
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
    ;; a child row still pointing at a deleted parent key refuses the DELETE
    (when (> count 0)
      (fk-enforce-parent-change db tname (asql-table-rows tbl) new-rows))
    (setf (asql-table-rows tbl) new-rows)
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
(CHILD-TABLE CHILD-COLIDX PARENT-COL-NAME)."
  (let ((out nil))
    (maphash (lambda (k v)
               (declare (ignore k))
               (dolist (spec (table-fk-list v))
                 (when (string= (second spec) parent-table)
                   (let ((pcol (fk-parent-col-name db spec)))
                     (when pcol (push (list v (first spec) pcol) out))))))
             (asql-db-tables db))
    (nreverse out)))

(defun fk-enforce-parent-change (db ptable old-rows new-rows)
  "Refuse a DELETE / UPDATE of PTABLE that removes a parent key some child row
still references (SQLSTATE 23503).  Only runs when PRAGMA foreign_keys is ON.
Only the keys actually removed (present before, gone after) are checked, and a
self-referencing child is matched against the post-statement rows so an UPDATE
that moves both keys at once is not refused spuriously."
  (when (and db (asql-db-foreign-keys db) old-rows)
    (let ((specs (fk-child-specs-referencing db ptable)))
      (when specs
        (let ((ptbl (require-table db ptable))
              (cnames (table-col-names (require-table db ptable))))
          (dolist (spec specs)
            (let ((pidx (position (third spec) cnames :test #'string=)))
              (when pidx
                (let ((gone (fk-value-keys old-rows pidx))
                      (live (fk-value-keys new-rows pidx))
                      (removed (make-hash-table :test 'equal))
                      (ctbl (first spec))
                      (cidx (second spec)))
                  (maphash (lambda (k v)
                             (declare (ignore v))
                             (unless (nth-value 1 (gethash k live))
                               (setf (gethash k removed) t)))
                           gone)
                  (when (> (hash-table-count removed) 0)
                    ;; for a self-referencing foreign key the child rows are the
                    ;; post-statement rows (EXEC-UPDATE / EXEC-DELETE have not
                    ;; installed them in the table yet)
                    (dolist (r (if (eq ctbl ptbl)
                                   new-rows
                                   (asql-table-rows ctbl)))
                      (let ((v (aref r cidx)))
                        (unless (sql-null-p v)
                          (let ((k (sql-value-key v)))
                            (when (nth-value 1 (gethash k removed))
                              (error 'sql-runtime-error :code "23503"
                                     :message (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                                      (asql-table-name ctbl)
                                                      (colinfo-name (aref (asql-table-columns ctbl) cidx))
                                                      ptable (third spec)))))))))))))))))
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
                            :checks (col-def-checks cd)
                            :fks (col-def-references cd)))
        (dolist (r (asql-table-rows tbl))
          (let ((nr (make-array (1+ ncols))))
            (dotimes (i ncols) (setf (aref nr i) (aref r i)))
            (setf (aref nr ncols) dval)
            (push nr newrows)))
        (setq newrows (nreverse newrows))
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
              (asql-table-col-hash tbl) nil
              (asql-table-col-names-cache tbl) nil)))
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
      (when (string= (third spec) cname)
        (error 'sql-unsupported-error
               :message (format nil "cannot drop column ~S: FOREIGN KEY ~A.~A references it"
                                cname
                                (asql-table-name (first spec))
                                (colinfo-name (aref (asql-table-columns (first spec))
                                                    (second spec)))))))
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
      (setf (asql-table-rows tbl) (nreverse newrows)))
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
  ;; The durable COMMIT happens in PERSIST-DB (see MAYBE-PERSIST), which logs
  ;; the new page images and fsyncs the log before acknowledging.
  (setf (asql-db-tx-active db) nil
        (asql-db-tx-snapshot db) nil
        (asql-db-savepoints db) nil)
  (let ((shared (asql-db-shared db)))
    (when shared
      ;; 1. the session's own transaction manager staged no pages: close it
      (when (asql-db-txm db)
        (commit-tx (asql-db-txm db)))
      ;; 2. merge the session's changes into the latest committed catalog
      (let ((failure nil))
        (handler-case (tx-replay-into-shared db shared)
          (error (e) (setq failure e)))
        ;; 3. either way the session rejoins the shared committed catalog
        (attach-db-view db)
        (when failure (error failure)))))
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
        (asql-db-savepoints db) nil)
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
  ;; ROLLBACK TO never replays a statement that was rolled back
  (push (list name (take-snapshot db) (length (asql-db-txlog db)))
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
                        :not-null (colinfo-not-null c)
                        :primary-key (colinfo-primary-key c)
                        :unique (colinfo-unique c)
                        :default (let ((d (colinfo-default c)))
                                   (when d (expr->text d)))
                        :checks (mapcar #'expr->text (colinfo-checks c))
                        :fks (mapcar (lambda (fk)
                                       (list (car fk)
                                             (mapcar #'identity (cdr fk))))
                                     (colinfo-fks c)))
                  colpl)))
        (push (list :name name
                    :columns (nreverse colpl)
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
             (entries (when tbl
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
            (let* ((entries (when tbl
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
                                  :unique (getf cspec :unique)
                                  :default (load-default-expr (getf cspec :default))
                                  :checks (mapcar (lambda (s) (load-expr-text s "CHECK"))
                                                  (getf cspec :checks))
                                  :fks (mapcar (lambda (fk)
                                                 (cons (first fk)
                                                       (mapcar #'identity (second fk))))
                                               (getf cspec :fks)))
                    cols))
            (setf (gethash name (asql-db-tables db))
                  (make-asql-table :name name
                                   :columns (coerce (nreverse cols) 'vector)
                                   :rows (heap-scan heap)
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
                                      :unique (getf ispec :unique)))
                 (entries nil))
            (btree-range-scan pager (getf ispec :btree-root) nil nil
                              (lambda (k rowid) (push (cons k rowid) entries)))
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
  (let ((res (exec-statement-1 db stmt params)))
    ;; inside an isolated session transaction, remember the change so COMMIT
    ;; can merge it into the latest committed catalog
    (tx-log-record db stmt params)
    (unless (or (stmt-select-p stmt) (stmt-setop-p stmt) (stmt-with-p stmt)
                (stmt-values-p stmt)
                (stmt-pragma-p stmt) (stmt-begin-p stmt)
                (asql.sql::stmt-set-p stmt) (asql.sql::stmt-show-p stmt)
                (asql.sql::stmt-reset-p stmt))
      (maybe-persist db))
    res))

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

(defun exec-pragma (db stmt)
  "PRAGMA name = value sets, PRAGMA name returns one row.  Only the pragmas this
engine can honour are accepted; anything else is refused loudly."
  (let* ((raw (stmt-pragma-name stmt))
         (dot (position #\. raw :from-end t))
         (name (if dot (subseq raw (1+ dot)) raw))
         (value (stmt-pragma-value stmt)))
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
      (t (error 'sql-unsupported-error
                :message (format nil "PRAGMA ~A is not supported" name))))))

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
