(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; File-backed ATTACH / DETACH DATABASE (Wave 4: tierb-file-attach)
;;;; ---------------------------------------------------------------------------
;;;
;;; Manages real file-backed child ASQL-DB handles stored in
;;; (attached-schema-db sc) / (attached-schema-path sc), keeping `:memory:'
;;; and `''` (empty/temp) schemas on the zero-I/O in-memory path.
;;;
;;; Table/index key normalization:
;;;   Parent DB addresses attached objects by qualified key ("<ns>.<base>")
;;;   in (attached-schema-tables sc) and (asql-index-table ix).
;;;   On disk inside the child DB file, tables are stored unqualified ("<base>")
;;;   so the file can be opened standalone or re-attached under any alias.
;;;   ATTACH-SYNC-CHILD-TO-SCHEMA and ATTACH-SYNC-SCHEMA-TO-CHILD translate
;;;   between the two representations cleanly on load, refresh, and persist.
;;;
;;; Dirty tracking & durability:
;;;   Per-schema dirty state is tracked in *ATTACHED-SCHEMA-DIRTY* so mutating
;;;   main does not rewrite unchanged attached files.  Autocommit writes and
;;;   COMMIT persist only dirtied file-backed attached schemas under each
;;;   child's POSIX flock, checking lock-gen for staleness and bumping lock-gen
;;;   on flush.  DETACH persists and force-checkpoints before closing the child
;;;   DB handle and releasing its locks.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(exec-attach-impl
            exec-detach-impl
            attach-persist-attached-dbs
            attach-refresh-attached-dbs
            attach-mark-table-dirty
            attach-mark-schema-dirty
            attach-record-stmt-dirty
            attach-begin-snapshot
            attach-rollback-attached-dbs
            attach-sync-child-to-schema
            attach-sync-schema-to-child
            attach-clear-db-state)
          '#:asql.exec))

;; sc -> (schema-dirty-p . dirty-table-base-names-hash-or-nil)
(defvar *attached-schema-dirty* (make-hash-table :test #'eq))

;; db -> list of (name sc tables-copy indexes-copy dirty-entry-copy user-version)
(defvar *attached-schema-snapshots* (make-hash-table :test #'eq))

;;;; ---------------------------------------------------------------------------
;;;; Path & target validation helpers
;;;; ---------------------------------------------------------------------------

(defun %attach-uri-p (s)
  "True when S is a SQLite URI filename (case-insensitive `file:' prefix)."
  (and (stringp s)
       (>= (length s) 5)
       (string-equal s "file:" :end1 5)))

(defun %attach-contains-nul-p (s)
  "True when S contains an embedded NUL character."
  (and (stringp s) (position (code-char 0) s) t))

(defun %attach-cwd-dir ()
  "Current working directory as a namestring ending with #\\/."
  (let ((d (or (ignore-errors (namestring (truename ".")))
               (ignore-errors
                 #+arterial (arterial:getenv "PWD")
                 #+sbcl (sb-ext:posix-getenv "PWD"))
               "./")))
    (if (and (> (length d) 0)
             (char/= (char d (1- (length d))) #\/))
        (concatenate 'string d "/")
        d)))

(defun %attach-abs-path (path)
  "Convert relative PATH to an absolute path string without requiring it to exist."
  (if (and (> (length path) 0) (char= (char path 0) #\/))
      path
      (let ((merged (ignore-errors (namestring (merge-pathnames path (%attach-cwd-dir))))))
        (or merged (concatenate 'string (%attach-cwd-dir) path)))))

(defun %attach-canonical-path (abs-path)
  "Resolve symlinks on an existing file path when possible."
  (or (ignore-errors (namestring (truename abs-path)))
      abs-path))

;;;; ---------------------------------------------------------------------------
;;;; Key translation & struct copying helpers
;;;; ---------------------------------------------------------------------------

(defun %attach-strip-prefix (ns key)
  "Strip leading \"<ns>.\" prefix from KEY when present."
  (let* ((pfx (concatenate 'string ns "."))
         (plen (length pfx)))
    (if (and (stringp key)
             (>= (length key) plen)
             (string-equal key pfx :end1 plen))
        (subseq key plen)
        key)))

(defun %attach-add-prefix (ns key)
  "Ensure KEY carries leading \"<ns>.\" prefix."
  (let ((base (%attach-strip-prefix ns key)))
    (concatenate 'string ns "." base)))

(defun %attach-copy-table (tbl new-name)
  "Shallow-copy ASQL-TABLE struct shell with name NEW-NAME and copied rows list."
  (make-asql-table :name new-name
                   :columns (asql-table-columns tbl)
                   :rows (copy-list (asql-table-rows tbl))
                   :uniques (asql-table-uniques tbl)
                   :checks (asql-table-checks tbl)
                   :strict (asql-table-strict tbl)
                   :without-rowid (asql-table-without-rowid tbl)))

(defun %attach-copy-index (ix new-table)
  "Copy ASQL-INDEX struct shell pointing at table NEW-TABLE."
  (make-asql-index :name (asql-index-name ix)
                   :table new-table
                   :columns (asql-index-columns ix)
                   :unique (asql-index-unique ix)
                   :predicate (asql-index-predicate ix)
                   :predicate-text (asql-index-predicate-text ix)
                   :seq (asql-index-seq ix)
                   :key-exprs (asql-index-key-exprs ix)
                   :key-texts (asql-index-key-texts ix)
                   :entries (asql-index-entries ix)))

(defun attach-sync-child-to-schema (sc &optional child)
  "Populate SC's qualified tables/indexes from CHILD's unqualified catalog."
  (let* ((adb (or child (attached-schema-db sc)))
         (ns (attached-schema-name sc))
         (th (make-hash-table :test 'equal))
         (ih (make-hash-table :test 'equal)))
    (when adb
      (when (asql-db-tables adb)
        (maphash (lambda (k tbl)
                   (let ((qk (%attach-add-prefix ns k)))
                     (setf (gethash qk th) (%attach-copy-table tbl qk))))
                 (asql-db-tables adb)))
      (when (asql-db-indexes adb)
        (maphash (lambda (k ix)
                   (let ((qt (%attach-add-prefix ns (asql-index-table ix))))
                     (setf (gethash k ih) (%attach-copy-index ix qt))))
                 (asql-db-indexes adb))))
    (setf (attached-schema-tables sc) th
          (attached-schema-indexes sc) ih)
    sc))

(defun attach-sync-schema-to-child (sc &optional child)
  "Copy SC's live qualified tables/indexes into CHILD with unqualified names.
Returns T when schema layout changed (table/index added or removed, or schema
flag was set), else NIL so incremental persistence can run."
  (let* ((adb (or child (attached-schema-db sc)))
         (ns (attached-schema-name sc))
         (old-th (and adb (asql-db-tables adb)))
         (old-ih (and adb (asql-db-indexes adb)))
         (new-th (make-hash-table :test 'equal))
         (new-ih (make-hash-table :test 'equal))
         (dirty-entry (gethash sc *attached-schema-dirty*))
         (dirty-tbls (and dirty-entry (cdr dirty-entry)))
         (schema-chg (and dirty-entry (car dirty-entry))))
    (unless adb (return-from attach-sync-schema-to-child nil))
    (when (attached-schema-tables sc)
      (maphash (lambda (k tbl)
                 (let ((bk (%attach-strip-prefix ns k)))
                   (setf (gethash bk new-th) (%attach-copy-table tbl bk))
                   (when (or (null old-th) (not (nth-value 1 (gethash bk old-th))))
                     (setq schema-chg t))))
               (attached-schema-tables sc)))
    (when old-th
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (unless (nth-value 1 (gethash k new-th))
                   (setq schema-chg t)))
               old-th))
    (when (attached-schema-indexes sc)
      (maphash (lambda (k ix)
                 (let ((bt (%attach-strip-prefix ns (asql-index-table ix))))
                   (setf (gethash k new-ih) (%attach-copy-index ix bt))
                   (when (or (null old-ih) (not (nth-value 1 (gethash k old-ih))))
                     (setq schema-chg t))))
               (attached-schema-indexes sc)))
    (when old-ih
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (unless (nth-value 1 (gethash k new-ih))
                   (setq schema-chg t)))
               old-ih))
    (setf (asql-db-tables adb) new-th
          (asql-db-indexes adb) new-ih)
    ;; Propagate dirty flags to child DB so persist-db knows what to flush.
    (if (or schema-chg (not (asql-db-persist-valid adb)))
        (db-mark-schema-dirty adb)
        (when dirty-tbls
          (maphash (lambda (bk v)
                     (declare (ignore v))
                     (when (nth-value 1 (gethash bk new-th))
                       (db-mark-table-dirty adb bk)))
                   dirty-tbls)))
    schema-chg))

;;;; ---------------------------------------------------------------------------
;;;; Dirty tracking & snapshot helpers
;;;; ---------------------------------------------------------------------------

(defun %attach-ensure-dirty-entry (sc)
  (or (gethash sc *attached-schema-dirty*)
      (setf (gethash sc *attached-schema-dirty*)
            (cons nil (make-hash-table :test 'equal)))))

(defun %attach-schema-dirty-p (sc)
  (let ((e (gethash sc *attached-schema-dirty*)))
    (and e (or (car e)
               (and (cdr e) (> (hash-table-count (cdr e)) 0))))))

(defun %attach-clear-schema-dirty (sc)
  (remhash sc *attached-schema-dirty*)
  (values))

(defun attach-mark-table-dirty (db schema-name table-base)
  "Mark attached schema SCHEMA-NAME's table TABLE-BASE dirty for persist."
  (let ((sc (and db schema-name (attached-schema db schema-name))))
    (when (and sc (attached-schema-db sc))
      (let* ((e (%attach-ensure-dirty-entry sc))
             (base (%attach-strip-prefix (attached-schema-name sc) table-base)))
        (setf (gethash base (cdr e)) t))))
  (values))

(defun attach-mark-schema-dirty (db schema-name)
  "Mark attached schema SCHEMA-NAME schema-dirty (forces full rebuild)."
  (let ((sc (and db schema-name (attached-schema db schema-name))))
    (when (and sc (attached-schema-db sc))
      (let ((e (%attach-ensure-dirty-entry sc)))
        (setf (car e) t))))
  (values))

(defun %attach-mark-obj-dirty (db obj-name schema-p)
  "If OBJ-NAME qualifies an attached schema, mark that schema dirty."
  (when (and (stringp obj-name) (asql-db-attached db))
    (multiple-value-bind (schema base) (db-schema-qualifier obj-name)
      (let ((ns (db-normal-schema-name schema)))
        (when (and ns (attached-schema db ns))
          (if schema-p
              (attach-mark-schema-dirty db ns)
              (attach-mark-table-dirty db ns base)))))))

(defun attach-record-stmt-dirty (db stmt)
  "Inspect STMT after successful execution and mark any targeted attached
file-backed schema dirty."
  (when (and db (asql-db-attached db))
    (cond
      ((stmt-insert-p stmt)
       (%attach-mark-obj-dirty db (stmt-insert-table stmt) nil))
      ((stmt-update-p stmt)
       (%attach-mark-obj-dirty db (stmt-update-table stmt) nil))
      ((stmt-delete-p stmt)
       (%attach-mark-obj-dirty db (stmt-delete-table stmt) nil))
      ((stmt-create-table-p stmt)
       (unless (stmt-create-table-temp stmt)
         (%attach-mark-obj-dirty db (stmt-create-table-name stmt) t)))
      ((stmt-create-table-as-p stmt)
       (unless (asql.sql::stmt-create-table-as-temp stmt)
         (%attach-mark-obj-dirty db (stmt-create-table-as-name stmt) t)))
      ((stmt-drop-table-p stmt)
       (%attach-mark-obj-dirty db (stmt-drop-table-name stmt) t))
      ((stmt-create-index-p stmt)
       (%attach-mark-obj-dirty db (stmt-create-index-table stmt) t))
      ((stmt-drop-index-p stmt)
       (%attach-mark-obj-dirty db (stmt-drop-index-name stmt) t))
      ((stmt-alter-add-p stmt)
       (%attach-mark-obj-dirty db (stmt-alter-add-table stmt) t))
      ((stmt-alter-drop-column-p stmt)
       (%attach-mark-obj-dirty db (stmt-alter-drop-column-table stmt) t))
      ((stmt-alter-rename-table-p stmt)
       (%attach-mark-obj-dirty db (stmt-alter-rename-table-table stmt) t))
      ((stmt-alter-rename-column-p stmt)
       (%attach-mark-obj-dirty db (stmt-alter-rename-column-table stmt) t))
      ((asql.sql::stmt-reindex-p stmt)
       (let ((s (asql.sql::stmt-reindex-schema stmt))
             (n (asql.sql::stmt-reindex-name stmt)))
         (cond
           ((and s (attached-schema db s)) (attach-mark-schema-dirty db s))
           ((and (null s) n (attached-schema db n)) (attach-mark-schema-dirty db n)))))
      ((asql.sql::stmt-vacuum-p stmt)
       (let ((s (asql.sql::stmt-vacuum-schema stmt)))
         (when (and s (attached-schema db s))
           (attach-mark-schema-dirty db s))))))
  (values))

(defun %attach-copy-hash-tables (th)
  (let ((out (make-hash-table :test 'equal)))
    (when th
      (maphash (lambda (k v)
                 (setf (gethash k out) (%attach-copy-table v (asql-table-name v))))
               th))
    out))

(defun %attach-copy-hash-indexes (ih)
  (let ((out (make-hash-table :test 'equal)))
    (when ih
      (maphash (lambda (k v)
                 (setf (gethash k out) (%attach-copy-index v (asql-index-table v))))
               ih))
    out))

(defun %attach-copy-dirty-entry (e)
  (when e
    (let ((ht (make-hash-table :test 'equal)))
      (when (cdr e)
        (maphash (lambda (k v) (setf (gethash k ht) v)) (cdr e)))
      (cons (car e) ht))))

(defun attach-begin-snapshot (db)
  "Save attached schemas' live tables/indexes/dirty state at BEGIN."
  (let ((h (and db (asql-db-attached db))))
    (when (and h (> (hash-table-count h) 0))
      (let ((snaps nil))
        (maphash (lambda (name sc)
                   (push (list name sc
                               (%attach-copy-hash-tables (attached-schema-tables sc))
                               (%attach-copy-hash-indexes (attached-schema-indexes sc))
                               (%attach-copy-dirty-entry (gethash sc *attached-schema-dirty*))
                               (attached-schema-user-version sc))
                         snaps))
                 h)
        (setf (gethash db *attached-schema-snapshots*) snaps))))
  (values))

(defun attach-rollback-attached-dbs (db)
  "Restore attached schemas' tables/indexes/dirty state on ROLLBACK."
  (let ((snaps (and db (gethash db *attached-schema-snapshots*))))
    (when snaps
      (dolist (s snaps)
        (let ((sc (second s)))
          (when sc
            (setf (attached-schema-tables sc) (third s)
                  (attached-schema-indexes sc) (fourth s)
                  (attached-schema-user-version sc) (sixth s))
            (if (fifth s)
                (setf (gethash sc *attached-schema-dirty*) (fifth s))
                (remhash sc *attached-schema-dirty*)))))
      (remhash db *attached-schema-snapshots*)))
  (values))

(defun attach-clear-db-state (db)
  "Drop per-DB snapshot and dirty entries for DB's attached schemas."
  (let ((h (and db (asql-db-attached db))))
    (when h
      (maphash (lambda (k sc)
                 (declare (ignore k))
                 (remhash sc *attached-schema-dirty*))
               h)))
  (remhash db *attached-schema-snapshots*)
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Persistence & cross-process refresh (under child POSIX flock)
;;;; ---------------------------------------------------------------------------

(defun %attach-persist-one (db sc &key force-checkpoint)
  "Flush one dirty file-backed attached schema SC to disk under child's lock."
  (let ((child (attached-schema-db sc)))
    (when (and child (asql-db-pager child) (%attach-schema-dirty-p sc))
      (let ((lf (asql-db-lock-file child))
            (locked nil)
            (flushed nil))
        (setf (asql-db-busy-timeout child) (or (asql-db-busy-timeout db) 0))
        (unwind-protect
             (progn
               (when lf
                 (db-acquire-lock child)
                 (setq locked t)
                 (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                   (declare (ignore pid))
                   (when (/= g (asql-db-lock-gen child))
                     (error 'sql-runtime-error :code "40001"
                            :message (format nil "attached database ~A changed by another process"
                                             (attached-schema-name sc))))))
               (attach-sync-schema-to-child sc child)
               (setq flushed (persist-db child))
               (when (and force-checkpoint
                          (asql-db-wal child)
                          (asql.storage::pager-has-pending-p (asql-db-pager child)))
                 (asql.wal::wal-sync (asql-db-wal child))
                 (asql.wal::wal-checkpoint (asql-db-wal child) (asql-db-pager child))
                 (setq flushed t))
               (when (and locked flushed lf)
                 (%db-bump-lock-gen child))
               (%attach-clear-schema-dirty sc))
          (when locked (db-release-lock child))))))
  (values))

(defun attach-persist-attached-dbs (db &key force-checkpoint)
  "Persist every dirty file-backed attached schema owned by DB."
  (let ((h (and db (asql-db-attached db))))
    (when h
      (maphash (lambda (k sc)
                 (declare (ignore k))
                 (%attach-persist-one db sc :force-checkpoint force-checkpoint))
               h)))
  (remhash db *attached-schema-snapshots*)
  (values))

(defun attach-refresh-attached-dbs (db)
  "Reload any clean file-backed attached schema whose on-disk lock-gen changed."
  (let ((h (and db (asql-db-attached db))))
    (when h
      (maphash (lambda (k sc)
                 (declare (ignore k))
                 (let ((child (attached-schema-db sc)))
                   (when (and child
                              (asql-db-pager child)
                              (asql-db-lock-file child)
                              (not (%attach-schema-dirty-p sc)))
                     (multiple-value-bind (g pid)
                         (db-read-lock-stamp (asql-db-lock-file child))
                       (declare (ignore pid))
                       (when (/= g (asql-db-lock-gen child))
                         (let ((locked nil))
                           (setf (asql-db-busy-timeout child)
                                 (or (asql-db-busy-timeout db) 0))
                           (unwind-protect
                                (progn
                                  (db-acquire-lock child)
                                  (setq locked t)
                                  (multiple-value-bind (g2 pid2)
                                      (db-read-lock-stamp (asql-db-lock-file child))
                                    (declare (ignore pid2))
                                    (when (/= g2 (asql-db-lock-gen child))
                                      (db-reload-from-disk child)
                                      (attach-sync-child-to-schema sc child))))
                             (when locked (db-release-lock child)))))))))
               h)))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; EXEC-ATTACH-IMPL / EXEC-DETACH-IMPL
;;;; ---------------------------------------------------------------------------

(defun exec-attach-impl (db stmt params)
  "ATTACH [DATABASE] filename AS name: supports `:memory:', `''` (temp in-memory),
and real file-backed databases.  Refuses `file:' URIs with SQLSTATE 0A000,
active transactions with 25001, and duplicate/reserved aliases with HY000."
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
      ((not (stringp target))
       (error 'sql-unsupported-error
              :message (format nil "ATTACH filename must be a string (got ~S)" target)))
      ((%attach-contains-nul-p target)
       (error 'sql-runtime-error :code "22023"
              :message "ATTACH filename must not contain NUL byte"))
      ((%attach-uri-p target)
       (error 'sql-unsupported-error
              :message (format nil "ATTACH URI filenames are not supported: ~A" target)))
      ((or (string= target ":memory:") (string= target ""))
       (let ((h (or (asql-db-attached db)
                    (setf (asql-db-attached db) (make-hash-table :test 'equal)))))
         (setf (gethash name h)
               (make-attached-schema :name name
                                     :tables (make-hash-table :test 'equal)
                                     :indexes (make-hash-table :test 'equal)
                                     :journal-mode "memory"
                                     :db nil
                                     :path nil))
         (make-exec-result :command-p t :tag "ATTACH")))
      (t
       (let* ((abs-path (%attach-abs-path target))
              (child (open-db abs-path))
              (ok nil))
         (unwind-protect
              (let* ((real-path (%attach-canonical-path abs-path))
                     (sc (make-attached-schema :name name
                                               :tables (make-hash-table :test 'equal)
                                               :indexes (make-hash-table :test 'equal)
                                               :journal-mode (or (asql-db-journal-mode child) "wal")
                                               :db child
                                               :path real-path)))
                (attach-sync-child-to-schema sc child)
                (let ((h (or (asql-db-attached db)
                             (setf (asql-db-attached db) (make-hash-table :test 'equal)))))
                  (setf (gethash name h) sc))
                (setq ok t)
                (make-exec-result :command-p t :tag "ATTACH"))
           (unless ok
             (ignore-errors (close-db child)))))))))

(defun exec-detach-impl (db stmt)
  "DETACH [DATABASE] name: flush/persist/checkpoint any file-backed child DB
under lock, close it cleanly (releasing .lock/.wlock), clear slots, and remove
the schema entry from DB."
  (let* ((raw-name (asql.sql::stmt-detach-name stmt))
         (name (string-downcase raw-name)))
    (when (asql-db-tx-active db)
      (error 'sql-runtime-error :code "25001"
             :message "cannot DETACH database within transaction"))
    (when (member name '("main" "temp") :test #'string=)
      (error 'sql-runtime-error :code "HY000"
             :message (format nil "cannot detach database ~A" raw-name)))
    (let ((sc (attached-schema db name)))
      (unless sc
        (error 'sql-runtime-error :code "HY000"
               :message (format nil "no such database: ~A" raw-name)))
      (let ((child (attached-schema-db sc)))
        (when child
          ;; Persist & checkpoint while holding child's lock; if persist fails
          ;; (e.g. 55P03 / 40001), keep sc attached so no data is silently lost.
          (%attach-persist-one db sc :force-checkpoint t)
          (setf (attached-schema-db sc) nil)
          (unwind-protect
               (close-db child)
            (setf (attached-schema-db sc) nil))))
      (%attach-clear-schema-dirty sc)
      (remhash name (asql-db-attached db))
      (make-exec-result :command-p t :tag "DETACH"))))
