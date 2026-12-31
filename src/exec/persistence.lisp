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

