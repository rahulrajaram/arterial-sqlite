(in-package #:asql.exec)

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
    ((match-expr-p e)
     (format nil "(~A MATCH ~A)"
             (expr->text (match-expr-left e))
             (expr->text (match-expr-right e))))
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


(defun index-key-for-row (row positions)
  (let* ((n (length positions))
         (key (make-array n)))
    (dotimes (i n key)
      (setf (aref key i) (aref row (nth i positions))))))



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
    ;; Checkpoint any uncheckpointed lazy-WAL pages before resetting layout to page 1,
    ;; so pg-committed-staging never leaves stale baseline images across a shrink.
    (when (and (asql-db-wal db)
               (asql.storage::pager-has-pending-p pager))
      (asql.wal::wal-checkpoint (asql-db-wal db) pager))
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
    (dolist (iname inames)
      (let ((ix (gethash iname (asql-db-indexes db))))
        (when (or (gethash iname dirty-indexes)
                  (null (gethash iname roots)))
          (setf (gethash (asql-index-table ix) rebuild) t))))
    (dolist (name names)
      (when (or (gethash name dirty-tables)
                (null (gethash name layout)))
        (setf (gethash name rebuild) t)))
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

(defvar *tier-b-wal-autocheckpoint-bound* nil)
(defvar *tier-b-journal-size-limit-bound* nil)

(defun %db-wal-checkpoint-bytes (db)
  "Byte threshold from PRAGMA wal_autocheckpoint (pages * 4096; 0 disables),
or NIL when Tier-B PRAGMAs are not loaded."
  (when (or *tier-b-wal-autocheckpoint-bound*
            (when (fboundp 'tier-b-wal-autocheckpoint)
              (setq *tier-b-wal-autocheckpoint-bound* t)))
    (let ((pages (funcall 'tier-b-wal-autocheckpoint db)))
      (when (integerp pages)
        (if (<= pages 0) 0 (* pages 4096))))))

(defun %db-wal-retire-bytes (db)
  "Byte limit from PRAGMA journal_size_limit when non-negative, else NIL
so *WAL-RETIRE-BYTES* continues to govern log retirement."
  (when (or *tier-b-journal-size-limit-bound*
            (when (fboundp 'tier-b-journal-size-limit)
              (setq *tier-b-journal-size-limit-bound* t)))
    (let ((lim (funcall 'tier-b-journal-size-limit db)))
      (when (and (integerp lim) (>= lim 0))
        lim))))

(defun persist-db (db)
  "Publish DB's state to the database file.  Only the tables, indexes and pages
that actually changed since the last commit are rebuilt, WAL-logged and written
back; a schema change (or a database without a prior page mapping) still
rebuilds the whole image.  A statement that changed nothing writes nothing."
  (let ((pager (asql-db-pager db)))
    (when pager
      (let ((asql.wal::*wal-checkpoint-bytes-override* (%db-wal-checkpoint-bytes db))
            (asql.wal::*wal-retire-bytes-override* (%db-wal-retire-bytes db)))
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
            (error 'io-error :message (format nil "persistence failed: ~A" e))))))))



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

