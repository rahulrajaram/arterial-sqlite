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
                        (if dflt (sql-to-text dflt) *sql-null*)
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

(defconstant +pragma-max-page-count+ 4294967294
  "Maximum page count reported by SQLite 3.53.1 PRAGMA max_page_count.")

(defvar *pragma-temp-store* (make-hash-table :test 'eq)
  "Per-connection PRAGMA temp_store setting (0=DEFAULT, 2=MEMORY).
Stored separately from ASQL-DB-SETTINGS so SHOW/RESET ALL cannot disturb it.")

(defvar *pragma-synchronous* (make-hash-table :test 'eq)
  "Per-connection PRAGMA synchronous setting (1=NORMAL, 2=FULL).
Mirrored onto ASQL.WAL::WAL-SYNC-MODE for file-backed WAL databases.")

(defun pragma-clear-db-state (db)
  "Drop per-connection extended PRAGMA state for DB."
  (remhash db *pragma-temp-store*)
  (remhash db *pragma-synchronous*)
  (when (fboundp 'clear-db-tier-b-settings)
    (funcall 'clear-db-tier-b-settings db))
  (when (fboundp 'attach-clear-db-state)
    (funcall 'attach-clear-db-state db))
  (values))

(export 'pragma-clear-db-state)

(defun pragma-reject-unsupported-bool (name value supported-val)
  "Validate boolean PRAGMA VALUE; accept SUPPORTED-VAL as command-only and
refuse the opposite value with SQLSTATE 0A000."
  (let ((on (pragma-boolean value name)))
    (unless (eq on supported-val)
      (error 'sql-unsupported-error
             :message (format nil "PRAGMA ~A=~A is not supported"
                              name (if on "ON" "OFF"))))
    (make-exec-result :command-p t :tag "PRAGMA")))

(defun exec-pragma-encoding (db schema value)
  "PRAGMA [schema.]encoding [= name]: only UTF-8 is supported."
  (pragma-resolve-schema db schema)
  (if value
      (let ((enc (string-downcase (string-trim-ws value))))
        (cond
          ((string= enc "utf-8")
           (make-exec-result :command-p t :tag "PRAGMA"))
          ((member enc '("utf-16" "utf-16le" "utf-16be") :test #'string=)
           (error 'sql-unsupported-error
                  :message (format nil "only encoding=UTF-8 is supported (got ~A)" value)))
          (t
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "unsupported encoding: ~A" value)))))
      (make-exec-result :columns '("encoding")
                        :rows '(("UTF-8"))
                        :command-p nil :tag "PRAGMA")))

(defun pragma-freelist-count (pager)
  "Walk PAGER's free-list chain and return the number of free pages.
Guards against cycles and unpins every frame cleanly."
  (if (null pager)
      0
      (let ((pid (asql.storage::pg-free-head pager))
            (n-pages (asql.storage::pager-page-count pager))
            (seen (make-hash-table :test 'eql))
            (count 0))
        (do ()
            ((or (<= pid 0) (>= pid n-pages) (gethash pid seen)) count)
          (setf (gethash pid seen) t)
          (incf count)
          (let ((f (asql.storage::pager-pin-frame pager pid)))
            (unwind-protect
                 (setq pid (asql.storage::u32le-ref (asql.storage::bframe-data f) 0))
              (asql.storage::pager-unpin-frame pager f)))))))

(defun exec-pragma-freelist-count (db schema)
  "PRAGMA [schema.]freelist_count: number of unused pages in the database."
  (let* ((sc (pragma-resolve-schema db schema))
         (cnt (if (null sc)
                  (pragma-freelist-count (asql-db-pager db))
                  0)))
    (make-exec-result :columns '("freelist_count")
                      :rows (list (list cnt))
                      :command-p nil :tag "PRAGMA")))

(defun pragma-parent-key-ok-in-schema-p (ih ptbl pos)
  "True when PTBL column POS is a valid FK parent key in index hash IH:
column PK/UNIQUE flag, or a non-partial single-column UNIQUE index in IH.
Never falls back to MAIN's index hash when checking TEMP or attached schemas."
  (let ((c (aref (asql-table-columns ptbl) pos)))
    (or (colinfo-primary-key c)
        (colinfo-unique c)
        (when ih
          (let ((cname (colinfo-name c))
                (tname (asql-table-name ptbl))
                (found nil))
            (maphash (lambda (k ix)
                       (declare (ignore k))
                       (when (and (asql-index-unique ix)
                                  (null (asql-index-predicate ix))
                                  (string= (asql-index-table ix) tname)
                                  (equal (asql-index-columns ix) (list cname)))
                         (setq found t)))
                     ih)
            found)))))

(defun pragma-fk-find-parent (db sc th pname)
  "Find parent table PNAME strictly inside schema SC (hash TH)."
  (cond
    ((eq sc :temp)
     (and th (gethash pname th)))
    (sc
     (or (and th (gethash pname th))
         (when (and th (not (position #\. pname)))
           (gethash (concatenate 'string (attached-schema-name sc) "." pname) th))))
    (t
     (find-table db pname))))

(defun pragma-fk-parent-col (ptbl fk)
  "Parent column name for FK-DEF FK on PTBL (defaults to parent's first PK)."
  (let ((pcols (asql.sql::fk-def-cols fk)))
    (if pcols
        (first pcols)
        (let* ((pcs (asql-table-columns ptbl))
               (n (length pcs))
               (name nil))
          (dotimes (i n name)
            (when (and (null name) (colinfo-primary-key (aref pcs i)))
              (setq name (colinfo-name (aref pcs i)))))))))

(defun pragma-table-ipk-index (tbl)
  "Column index of TBL's single INTEGER PRIMARY KEY rowid alias, or NIL."
  (let ((pk (pk-column-indices tbl)))
    (when (and pk (= (length pk) 1)
               (integer-primary-key-p (aref (asql-table-columns tbl) (first pk))))
      (first pk))))

(defun pragma-check-table-fks (db sc th ih tbl)
  "Return reversed list of (table rowid parent fkid) violations for TBL."
  (let* ((cols (asql-table-columns tbl))
         (rows (asql-table-rows tbl))
         (tname (base-table-name (asql-table-name tbl)))
         (without-rowid (asql-table-without-rowid tbl))
         (ipk-idx (and (not without-rowid) (pragma-table-ipk-index tbl)))
         (out nil)
         (fkid 0))
    (dotimes (cidx (length cols))
      (let ((c (aref cols cidx)))
        (dolist (fk (colinfo-fks c))
          (let* ((pname (asql.sql::fk-def-parent fk))
                 (ptbl (pragma-fk-find-parent db sc th pname)))
            (if (null ptbl)
                ;; Missing parent table: every non-NULL child row violates FK
                (let ((ridx 1))
                  (dolist (r rows)
                    (let ((v (aref r cidx)))
                      (unless (sql-null-p v)
                        (let ((rid (cond (without-rowid *sql-null*)
                                         (ipk-idx (aref r ipk-idx))
                                         (t ridx))))
                          (push (list tname rid pname fkid) out))))
                    (incf ridx)))
                (let* ((pcol (pragma-fk-parent-col ptbl fk))
                       (ppos (and pcol
                                  (position pcol (table-col-names ptbl) :test #'string=))))
                  (unless (and ppos (pragma-parent-key-ok-in-schema-p ih ptbl ppos))
                    (fk-foreign-key-mismatch tname (base-table-name (asql-table-name ptbl))))
                  (let ((buckets (table-col-buckets ptbl ppos))
                        (pbname (base-table-name (asql-table-name ptbl)))
                        (ridx 1))
                    (dolist (r rows)
                      (let ((v (aref r cidx)))
                        (unless (sql-null-p v)
                          (when (or (null buckets)
                                    (not (nth-value 1 (gethash (sql-value-key v) buckets))))
                            (let ((rid (cond (without-rowid *sql-null*)
                                             (ipk-idx (aref r ipk-idx))
                                             (t ridx))))
                              (push (list tname rid pbname fkid) out)))))
                      (incf ridx))))))
          (incf fkid))))
    out))

(defun exec-pragma-foreign-key-check (db schema value)
  "PRAGMA [schema.]foreign_key_check[(table)]: (table rowid parent fkid)."
  (let* ((sc (pragma-resolve-schema db schema))
         (eff-sc sc)
         (eff-th (cond ((eq sc :temp) (db-temp-tables db))
                       (sc (attached-schema-tables sc))
                       (t (asql-db-tables db))))
         (eff-ih (cond ((eq sc :temp) (db-temp-indexes db))
                       (sc (attached-schema-indexes sc))
                       (t (asql-db-indexes db))))
         (tables nil)
         (errs nil))
    (if value
        (let ((tbl (cond
                     ((eq sc :temp) (and eff-th (gethash value eff-th)))
                     (sc (let ((k (pragma-table-key db schema value)))
                           (and eff-th k (or (gethash value eff-th) (gethash k eff-th)))))
                     ;; Unqualified lookup lets TEMP shadow MAIN (matching SQLite 3.53.1);
                     ;; explicit main.foreign_key_check(tbl) checks MAIN only.
                     ((and (null schema) (gethash value (db-temp-tables db)))
                      (setq eff-sc :temp
                            eff-th (db-temp-tables db)
                            eff-ih (db-temp-indexes db))
                      (gethash value eff-th))
                     (t (let ((k (pragma-table-key db schema value)))
                          (and k (find-table db k)))))))
          (unless tbl
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "no such table: ~A" value)))
          (push tbl tables))
        (when eff-th
          (maphash (lambda (k v)
                     (declare (ignore k))
                     (push v tables))
                   eff-th)
          (setq tables (nreverse tables))))
    (dolist (tbl tables)
      (dolist (row (nreverse (pragma-check-table-fks db eff-sc eff-th eff-ih tbl)))
        (push row errs)))
    (make-exec-result :columns '("table" "rowid" "parent" "fkid")
                      :rows (nreverse errs)
                      :command-p nil :tag "PRAGMA")))

(defun exec-pragma-locking-mode (db schema value)
  "PRAGMA [schema.]locking_mode [= NORMAL | EXCLUSIVE]: get or set lock retention mode.
In EXCLUSIVE mode, a file-backed connection retains its exclusive flock across
statements and transactions until PRAGMA locking_mode=NORMAL is followed by a
subsequent statement/transaction completion, or CLOSE-DB."
  (pragma-resolve-schema db schema)
  (when value
    (let ((m (string-downcase (string-trim-ws value))))
      (cond
        ((string= m "normal")
         (setf (asql-db-locking-mode db) :normal))
        ((string= m "exclusive")
         (setf (asql-db-locking-mode db) :exclusive))
        (t
         (error 'sql-runtime-error :code "22023"
                :message (format nil "invalid value for PRAGMA locking_mode: ~S" value))))))
  (make-exec-result :columns '("locking_mode")
                    :rows (list (list (if (eq (asql-db-locking-mode db) :exclusive)
                                          "exclusive"
                                          "normal")))
                    :command-p nil :tag "PRAGMA"))

(defun exec-pragma-max-page-count (db schema value)
  "PRAGMA [schema.]max_page_count [= n]: always returns one row."
  (pragma-resolve-schema db schema)
  (when value
    (let ((n (pragma-parse-int value "max_page_count")))
      (cond
        ((< n 0)
         (error 'sql-runtime-error :code "22023"
                :message (format nil "invalid value for PRAGMA max_page_count: ~S" value)))
        ((or (= n 0) (>= n +pragma-max-page-count+)) nil)
        (t
         (error 'sql-unsupported-error
                :message "PRAGMA max_page_count limit enforcement is not supported by this pager")))))
  (make-exec-result :columns '("max_page_count")
                    :rows (list (list +pragma-max-page-count+))
                    :command-p nil :tag "PRAGMA"))

(defun exec-pragma-temp-store (db schema value)
  "PRAGMA [schema.]temp_store [= DEFAULT|FILE|MEMORY]: temp tables are in memory."
  (pragma-resolve-schema db schema)
  (if value
      (let ((m (string-downcase (string-trim-ws value))))
        (cond
          ((member m '("0" "default") :test #'string=)
           (setf (gethash db *pragma-temp-store*) 0)
           (make-exec-result :command-p t :tag "PRAGMA"))
          ((member m '("2" "memory") :test #'string=)
           (setf (gethash db *pragma-temp-store*) 2)
           (make-exec-result :command-p t :tag "PRAGMA"))
          ((member m '("1" "file") :test #'string=)
           (error 'sql-unsupported-error
                  :message "PRAGMA temp_store=FILE is not supported; temporary tables are stored in memory"))
          (t
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "invalid value for PRAGMA temp_store: ~S" value)))))
      (make-exec-result :columns '("temp_store")
                        :rows (list (list (or (gethash db *pragma-temp-store*) 0)))
                        :command-p nil :tag "PRAGMA")))

(defun exec-pragma-wal-checkpoint (db schema value)
  "PRAGMA [schema.]wal_checkpoint[(PASSIVE|FULL|RESTART|TRUNCATE)].
Returns (busy log checkpointed); (0 -1 -1) when database is not in WAL mode."
  (let* ((sc (pragma-resolve-schema db schema))
         (mode (if value (string-downcase (string-trim-ws value)) "passive"))
         (pager (and (null sc) (asql-db-pager db)))
         (wal (and (null sc) (asql-db-wal db))))
    (unless (member mode '("passive" "full" "restart" "truncate") :test #'string=)
      (error 'sql-runtime-error :code "22023"
             :message (format nil "unknown wal_checkpoint mode: ~A" value)))
    (if (or (null pager) (null wal))
        (make-exec-result :columns '("busy" "log" "checkpointed")
                          :rows '((0 -1 -1))
                          :command-p nil :tag "PRAGMA")
        (progn
          (when (asql-db-tx-active db)
            (error 'sql-runtime-error :code "55P03"
                   :message "cannot checkpoint WAL while a transaction is active"))
          (let ((lf (and (null (asql-db-shared db)) (asql-db-lock-file db)))
                (locked nil)
                (n-ckpt 0)
                (did-reset nil))
            (unwind-protect
                 (progn
                   (when lf
                     (db-acquire-lock db)
                     (setq locked t)
                     (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                       (declare (ignore pid))
                       (when (/= g (asql-db-lock-gen db))
                         (db-reload-from-disk db)
                         (setq pager (asql-db-pager db)
                               wal (asql-db-wal db)))))
                   (let* ((pending (asql.storage::pager-all-pending-pages pager))
                          (n-pages (asql.storage::pager-page-count pager)))
                     (setq n-ckpt 0)
                     (dolist (pg pending)
                       (when (and (>= (car pg) 0) (< (car pg) n-pages))
                         (incf n-ckpt)))
                     (when pending
                       (asql.wal::wal-sync wal)
                       (asql.wal::wal-checkpoint wal pager)))
                   (when (and (member mode '("truncate" "restart") :test #'string=)
                              (> (asql.wal::wal-pos wal) 0))
                     (asql.wal::wal-reset wal)
                     (setq did-reset t))
                   (when (and locked (or (> n-ckpt 0) did-reset))
                     (multiple-value-bind (g pid) (db-read-lock-stamp lf)
                       (declare (ignore pid))
                       (let ((ng (1+ g)))
                         (db-write-lock-stamp lf ng (asql.storage::os-getpid))
                         (setf (asql-db-lock-gen db) ng)))))
              (when locked (db-release-lock db)))
            (if (string= mode "truncate")
                (make-exec-result :columns '("busy" "log" "checkpointed")
                                  :rows '((0 0 0))
                                  :command-p nil :tag "PRAGMA")
                (make-exec-result :columns '("busy" "log" "checkpointed")
                                  :rows (list (list 0 n-ckpt n-ckpt))
                                  :command-p nil :tag "PRAGMA")))))))

(defun exec-pragma-secure-delete (db schema value)
  "PRAGMA [schema.]secure_delete [= 0|1|FAST|ON|OFF]: only OFF/0 is supported."
  (pragma-resolve-schema db schema)
  (when value
    (let ((sv (string-downcase (string-trim-ws value))))
      (cond
        ((member sv '("0" "off" "false" "no") :test #'string=) nil)
        ((member sv '("1" "on" "true" "yes" "2" "fast") :test #'string=)
         (error 'sql-unsupported-error
                :message (format nil "PRAGMA secure_delete=~A is not supported by this pager" value)))
        (t
         (error 'sql-runtime-error :code "22023"
                :message (format nil "invalid value for PRAGMA secure_delete: ~S" value))))))
  (make-exec-result :columns '("secure_delete")
                    :rows '((0))
                    :command-p nil :tag "PRAGMA"))

(defun exec-pragma-auto-vacuum (db schema value)
  "PRAGMA [schema.]auto_vacuum [= NONE|FULL|INCREMENTAL]: only NONE/0 is supported."
  (pragma-resolve-schema db schema)
  (if value
      (let ((av (string-downcase (string-trim-ws value))))
        (cond
          ((member av '("0" "none") :test #'string=)
           (make-exec-result :command-p t :tag "PRAGMA"))
          ((member av '("1" "full" "2" "incremental") :test #'string=)
           (error 'sql-unsupported-error
                  :message (format nil "PRAGMA auto_vacuum=~A is not supported by this pager" value)))
          (t
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "invalid value for PRAGMA auto_vacuum: ~S" value)))))
      (make-exec-result :columns '("auto_vacuum")
                        :rows '((0))
                        :command-p nil :tag "PRAGMA")))

(defun exec-pragma-mmap-size (db schema value)
  "PRAGMA [schema.]mmap_size [= n]: 0 rows on :memory:/temp/aux, 0 on file DB."
  (let ((sc (pragma-resolve-schema db schema)))
    (when value
      (let ((n (pragma-parse-int value "mmap_size")))
        (when (< n 0)
          (error 'sql-runtime-error :code "22023"
                 :message (format nil "invalid value for PRAGMA mmap_size: ~S" value)))))
    (if (or sc (null (asql-db-pager db)))
        (make-exec-result :columns '("mmap_size")
                          :rows nil
                          :command-p nil :tag "PRAGMA")
        (make-exec-result :columns '("mmap_size")
                          :rows '((0))
                          :command-p nil :tag "PRAGMA"))))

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
                        (push (list seq k (or (attached-schema-path v) "")) rows)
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
                           :rows '(("dbstat") ("fts3") ("fts3tokenize")
                                   ("fts4") ("fts4aux") ("fts5") ("fts5vocab")
                                   ("geopoly") ("rtree") ("rtree_i32"))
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
         (let* ((sc (pragma-resolve-schema db schema))
                (wal (and (null sc) (asql-db-wal db))))
           (if value
               (let* ((sv (string-downcase (string-trim-ws value)))
                      (mode (cond ((member sv '("2" "full") :test #'string=) 2)
                                  ((member sv '("1" "normal") :test #'string=) 1)
                                  (t (error 'sql-unsupported-error
                                            :message (format nil "synchronous=~A is not supported (only FULL/2 or NORMAL/1)" value))))))
                 (when (null sc)
                   (setf (gethash db *pragma-synchronous*) mode)
                   (when wal
                     (setf (asql.wal::wal-sync-mode wal) mode)))
                 (make-exec-result :command-p t :tag "PRAGMA"))
               (let ((cur (if (null sc)
                              (or (gethash db *pragma-synchronous*)
                                  (and wal (asql.wal::wal-sync-mode wal))
                                  2)
                              2)))
                 (make-exec-result :columns '("synchronous")
                                   :rows (list (list cur)) :command-p nil :tag "PRAGMA")))))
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
                                   (or (first (asql.sql::fk-def-cols fk)) *sql-null*)
                                   "NO ACTION" od "NONE")
                             rows)
                       (incf id)))))))
           (make-exec-result :columns '("id" "seq" "table" "from" "to" "on_update" "on_delete" "match")
                             :rows (nreverse rows) :command-p nil :tag "PRAGMA")))
        ((string= name "encoding") (exec-pragma-encoding db schema value))
        ((string= name "foreign_key_check") (exec-pragma-foreign-key-check db schema value))
        ((string= name "freelist_count") (exec-pragma-freelist-count db schema))
        ((string= name "legacy_alter_table")
         (pragma-resolve-schema db schema)
         (if value
             (pragma-reject-unsupported-bool name value nil)
             (make-exec-result :columns '("legacy_alter_table")
                               :rows '((0)) :command-p nil :tag "PRAGMA")))
        ((string= name "locking_mode") (exec-pragma-locking-mode db schema value))
        ((string= name "max_page_count") (exec-pragma-max-page-count db schema value))
        ((string= name "temp_store") (exec-pragma-temp-store db schema value))
        ((string= name "wal_checkpoint") (exec-pragma-wal-checkpoint db schema value))
        ((string= name "secure_delete") (exec-pragma-secure-delete db schema value))
        ((string= name "auto_vacuum") (exec-pragma-auto-vacuum db schema value))
        ((string= name "mmap_size") (exec-pragma-mmap-size db schema value))
        ((string= name "reverse_unordered_selects")
         (pragma-resolve-schema db schema)
         (if value
             (pragma-reject-unsupported-bool name value nil)
             (make-exec-result :columns '("reverse_unordered_selects")
                               :rows '((0)) :command-p nil :tag "PRAGMA")))
        ((string= name "ignore_check_constraints")
         (pragma-resolve-schema db schema)
         (if value
             (pragma-reject-unsupported-bool name value nil)
             (make-exec-result :columns '("ignore_check_constraints")
                               :rows '((0)) :command-p nil :tag "PRAGMA")))
        ((string= name "trusted_schema")
         (pragma-resolve-schema db schema)
         (if value
             (pragma-reject-unsupported-bool name value t)
             (make-exec-result :columns '("trusted_schema")
                               :rows '((1)) :command-p nil :tag "PRAGMA")))
        ((string= name "cell_size_check")
         (pragma-resolve-schema db schema)
         (if value
             (pragma-reject-unsupported-bool name value nil)
             (make-exec-result :columns '("cell_size_check")
                               :rows '((0)) :command-p nil :tag "PRAGMA")))
        (t
         (multiple-value-bind (res handled-p)
             (if (fboundp 'exec-pragma-tier-b)
                 (funcall 'exec-pragma-tier-b db schema name value)
                 (values nil nil))
           (if handled-p
               res
               (error 'sql-unsupported-error
                      :message (format nil "PRAGMA ~A is not supported" name)))))))))

;;;; ---------------------------------------------------------------------------
;;;; SQLite administrative statements: VACUUM / REINDEX / ATTACH / DETACH
;;;; ---------------------------------------------------------------------------

(defun %vacuum-abs-path (path)
  "Convert PATH to an absolute path string without requiring it to exist."
  (if (fboundp '%attach-abs-path)
      (funcall '%attach-abs-path path)
      (if (and (> (length path) 0) (char= (char path 0) #\/))
          path
          (let ((cwd (or (ignore-errors (namestring (truename ".")))
                         (ignore-errors (get-env "PWD"))
                         "./")))
            (when (and (> (length cwd) 0)
                       (char/= (char cwd (1- (length cwd))) #\/))
              (setq cwd (concatenate 'string cwd "/")))
            (or (ignore-errors (namestring (merge-pathnames path cwd)))
                (concatenate 'string cwd path))))))

(defun %vacuum-canonical-path (abs-path)
  "Canonicalize ABS-PATH when resolvable, else return ABS-PATH."
  (if (fboundp '%attach-canonical-path)
      (funcall '%attach-canonical-path abs-path)
      (or (ignore-errors (namestring (truename abs-path))) abs-path)))

(defun %vacuum-probe-target (path)
  "Inspect PATH without trapping on directories, blocking on FIFOs, or poisoning
pager FFI state. Returns (values STATUS SIZE) where STATUS is :missing,
:directory, :special, or :file."
  #+arterial
  (let* ((c-open (asql.storage::%libc-symbol "open"))
         (c-close (asql.storage::%libc-symbol "close"))
         (c-lseek (asql.storage::%libc-symbol "lseek"))
         ;; O_RDONLY=0, O_NONBLOCK=#o4000, O_DIRECTORY=#o200000, SEEK_END=2 on Linux
         (dfd (arterial:foreign-call c-open :int :string path
                                     :int (logior #o200000 #o4000) :int 0)))
    (when (>= dfd 0)
      (ignore-errors (arterial:foreign-call c-close :int :int dfd))
      (return-from %vacuum-probe-target (values :directory 0)))
    (let ((fd (arterial:foreign-call c-open :int :string path :int #o4000 :int 0)))
      (when (< fd 0)
        (return-from %vacuum-probe-target (values :missing 0)))
      (unwind-protect
           (let ((sz (arterial:foreign-call c-lseek :long :int fd :long 0 :int 2)))
             (if (< (or sz -1) 0)
                 (values :special 0)
                 (values :file sz)))
        (ignore-errors (arterial:foreign-call c-close :int :int fd)))))
  #-arterial
  (let ((p (ignore-errors (probe-file path))))
    (cond
      ((null p) (values :missing 0))
      ((let ((ns (namestring p)))
         (and (> (length ns) 0) (char= (char ns (1- (length ns))) #\/)))
       (values :directory 0))
      (t (let ((sz (handler-case
                       (with-open-file (s path :direction :input
                                               :element-type '(unsigned-byte 8))
                         (or (file-length s) 0))
                     (error () 0))))
           (values :file sz))))))

(defun %vacuum-ensure-openable (path raw-target)
  "Ensure PATH can be opened/created for read-write before open-pager runs."
  #+arterial
  (let* ((c-open (asql.storage::%libc-symbol "open"))
         (c-close (asql.storage::%libc-symbol "close"))
         (flags (logior asql.storage::+o-rdwr+
                        asql.storage::+o-creat+
                        asql.storage::+o-cloexec+))
         (fd (arterial:foreign-call c-open :int :string path
                                     :int flags :int asql.storage::+file-mode+)))
    (when (< fd 0)
      (error 'io-error :message (format nil "unable to open database: ~A" raw-target)))
    (ignore-errors (arterial:foreign-call c-close :int :int fd))
    t)
  #-arterial
  (handler-case
      (with-open-file (s path :direction :io
                              :element-type '(unsigned-byte 8)
                              :if-exists :overwrite
                              :if-does-not-exist :create)
        (declare (ignore s))
        t)
    (error ()
      (error 'io-error :message (format nil "unable to open database: ~A" raw-target)))))

(defun %vacuum-unlink (path)
  "Best-effort removal of a newly created partial snapshot file."
  #+arterial
  (ignore-errors
    (let ((c-unlink (asql.storage::%libc-symbol "unlink")))
      (arterial:foreign-call c-unlink :int :string path)))
  #-arterial
  (ignore-errors (delete-file path)))

(defun %vacuum-write-snapshot (db abs-path existed-before)
  "Write a compacted standalone ASQLDB01 snapshot of DB's main schema to ABS-PATH
without mutating DB or creating .lock/.wlock/.wal sidecars."
  (let ((pager nil)
        (completed nil))
    (unwind-protect
         (progn
           (setq pager (open-pager abs-path :buffer-pages (buffer-pages-config)))
           (asql.storage::pager-reset pager)
           (let ((heap-pages (make-hash-table :test 'equal))
                 (btree-roots (make-hash-table :test 'equal))
                 (rowids (make-hash-table :test 'equal)))
             ;; 1. Compact table heaps starting at page 1
             (dolist (name (sorted-hash-keys (asql-db-tables db)))
               (let ((tbl (gethash name (asql-db-tables db))))
                 (multiple-value-bind (heap ids)
                     (asql.storage::heap-build pager (asql-table-rows tbl))
                   (setf (gethash name heap-pages)
                         (cons (asql.storage::heap-first-page heap)
                               (asql.storage::heap-last-page heap))
                         (gethash name rowids) ids))))
             ;; 2. Persistent B+trees (do not mutate source db's asql-index-entries)
             (dolist (iname (sorted-hash-keys (asql-db-indexes db)))
               (let* ((ix (gethash iname (asql-db-indexes db)))
                      (tname (asql-index-table ix))
                      (tbl (find-table db tname))
                      (entries (when (and tbl (null (asql-index-key-exprs ix)))
                                 (index-entries-for ix tbl (gethash tname rowids) db))))
                 (setf (gethash iname btree-roots)
                       (asql.storage::btree-build pager entries))))
             ;; 3. Catalog chain (tables, indexes, views, autoinc, triggers, virtual tables)
             (asql.storage::catalog-write pager (db->catalog db heap-pages btree-roots))
             ;; 4. Flush, truncate to compacted page count, and fsync
             (pager-sync pager)
             (setq completed t)))
      (when pager
        (ignore-errors
          (if completed
              (close-pager pager)
              (asql.storage::discard-and-close-pager pager))))
      (when (and (not completed) (not existed-before))
        (%vacuum-unlink abs-path)))))

(defun exec-vacuum (db stmt)
  "VACUUM [main] [INTO expr]: compact main into itself, or write a clean
compacted ASQLDB01 snapshot to the target file path."
  (when (asql-db-tx-active db)
    (error 'sql-runtime-error :code "25001"
           :message "cannot VACUUM from within a transaction"))
  (let ((schema (asql.sql::stmt-vacuum-schema stmt))
        (into-expr (asql.sql::stmt-vacuum-into stmt)))
    (when (and schema (not (string-equal schema "main")))
      (error 'sql-unsupported-error
             :message (format nil "VACUUM of schema ~A is not supported" schema)))
    (if into-expr
        (let ((target (eval-expr into-expr
                                 (make-ectx :frame (make-rowframe :groups nil)
                                            :db db :params nil))))
          (unless (stringp target)
            (error 'sql-runtime-error :code "22023"
                   :message "non-text filename"))
          (when (zerop (length target))
            (error 'sql-runtime-error :code "22023"
                   :message "VACUUM INTO filename must not be empty"))
          (when (position (code-char 0) target)
            (error 'sql-runtime-error :code "22023"
                   :message "VACUUM INTO filename must not contain NUL byte"))
          (when (string= target ":memory:")
            (error 'sql-unsupported-error
                   :message "VACUUM INTO ':memory:' is not supported"))
          (let* ((abs-path (%vacuum-abs-path target))
                 (real-path (%vacuum-canonical-path abs-path))
                 (src-path (asql-db-path db)))
            (when (and (stringp src-path)
                       (not (memory-path-p src-path))
                       (string= (%vacuum-canonical-path (%vacuum-abs-path src-path))
                                real-path))
              (error 'sql-runtime-error :code "HY000"
                     :message "output file already exists"))
            (multiple-value-bind (status sz) (%vacuum-probe-target abs-path)
              (when (or (eq status :directory) (eq status :special))
                (error 'io-error
                       :message (format nil "unable to open database: ~A" target)))
              (when (and (eq status :file) (> sz 0))
                (error 'sql-runtime-error :code "HY000"
                       :message "output file already exists"))
              (let ((existed-before (eq status :file)))
                (%vacuum-ensure-openable abs-path target)
                (%vacuum-write-snapshot db abs-path existed-before)))))
        ;; a :memory: database has nothing to compact; a file database republishes
        ;; its whole image (heaps, B+trees and catalog) from memory at the next persist
        (when (asql-db-pager db)
          (db-mark-schema-dirty db))))
  (make-exec-result :command-p t :tag "VACUUM"))


(defun %supported-collation-p (name)
  "T when NAME names a built-in SQLite collation sequence (case-insensitive)."
  (and (stringp name)
       (member (string-upcase name) *supported-collations* :test #'string=)
       t))

(defun %expr-contains-explicit-collation-p (e coll)
  "T when expression E contains an explicit COLLATE COLL node."
  (cond
    ((null e) nil)
    ((collate-expr-p e)
     (or (string-equal (collate-expr-collation e) coll)
         (%expr-contains-explicit-collation-p (collate-expr-arg e) coll)))
    ((unary-expr-p e)
     (%expr-contains-explicit-collation-p (unary-expr-arg e) coll))
    ((binary-expr-p e)
     (or (%expr-contains-explicit-collation-p (binary-expr-left e) coll)
         (%expr-contains-explicit-collation-p (binary-expr-right e) coll)))
    ((func-expr-p e)
     (some (lambda (a) (%expr-contains-explicit-collation-p a coll))
           (func-expr-args e)))
    ((cast-expr-p e)
     (%expr-contains-explicit-collation-p (cast-expr-arg e) coll))
    ((is-null-expr-p e)
     (%expr-contains-explicit-collation-p (is-null-expr-arg e) coll))
    ((between-expr-p e)
     (or (%expr-contains-explicit-collation-p (between-expr-arg e) coll)
         (%expr-contains-explicit-collation-p (between-expr-low e) coll)
         (%expr-contains-explicit-collation-p (between-expr-high e) coll)))
    ((in-expr-p e)
     (or (%expr-contains-explicit-collation-p (in-expr-arg e) coll)
         (some (lambda (a) (%expr-contains-explicit-collation-p a coll))
               (in-expr-items e))))
    ((case-expr-p e)
     (or (%expr-contains-explicit-collation-p (case-expr-operand e) coll)
         (some (lambda (w)
                 (or (%expr-contains-explicit-collation-p (car w) coll)
                     (%expr-contains-explicit-collation-p (cdr w) coll)))
               (case-expr-whens e))
         (%expr-contains-explicit-collation-p (case-expr-else e) coll)))
    ((like-expr-p e)
     (or (%expr-contains-explicit-collation-p (like-expr-arg e) coll)
         (%expr-contains-explicit-collation-p (like-expr-pattern e) coll)
         (%expr-contains-explicit-collation-p (like-expr-escape e) coll)))
    ((match-expr-p e)
     (or (%expr-contains-explicit-collation-p (match-expr-left e) coll)
         (%expr-contains-explicit-collation-p (match-expr-right e) coll)))
    ((is-distinct-expr-p e)
     (or (%expr-contains-explicit-collation-p (is-distinct-expr-left e) coll)
         (%expr-contains-explicit-collation-p (is-distinct-expr-right e) coll)))
    (t nil)))

(defun %index-uses-collation-p (db tbl-ht ix coll)
  "T when index IX references a column or key expression governed by collation COLL.
TBL-HT is the owning schema's table hash so temp/attached indexes never borrow
same-named tables from main."
  (let* ((tbl (and tbl-ht (gethash (asql-index-table ix) tbl-ht)))
         (kexprs (asql-index-key-exprs ix)))
    (cond
      (kexprs
       (some (lambda (e)
               (if (collate-expr-p e)
                   (string-equal (collate-expr-collation e) coll)
                   (or (and tbl
                            (string-equal (index-key-expr-collation e tbl db) coll))
                       (%expr-contains-explicit-collation-p e coll))))
             kexprs))
      (tbl
       (let ((cols (asql-table-columns tbl))
             (cnames (table-col-names tbl)))
         (some (lambda (cn)
                 (let ((pos (position cn cnames :test #'string=)))
                   (and pos
                        (string-equal (or (colinfo-collation (aref cols pos)) "BINARY")
                                      coll))))
               (asql-index-columns ix))))
      (t nil))))

(defun %reindex-collation-in (db ih tbl-ht coll)
  "Rebuild every index in IH referencing collation COLL. Returns count rebuilt."
  (let ((keys nil))
    (when ih
      (maphash (lambda (k ix)
                 (when (%index-uses-collation-p db tbl-ht ix coll)
                   (push k keys)))
               ih)
      (dolist (k keys)
        (reindex-index-in db ih k (gethash k ih))))
    (length keys)))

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
`REINDEX aux' or `REINDEX aux.name' and resolved strictly inside it; a built-in
collation name (BINARY, NOCASE, RTRIM) rebuilds every index referencing it."
  (let* ((schema (asql.sql::stmt-reindex-schema stmt))
         (name (asql.sql::stmt-reindex-name stmt)))
    (cond
      ((and (null schema) (null name))
       (reindex-schema db (asql-db-indexes db) nil))
      ((and (null schema) name)
       (let* ((sc (attached-schema db name))
              (main-ih (asql-db-indexes db))
              (main-ix (and main-ih (gethash name main-ih)))
              (main-tbl-key (and (gethash name (asql-db-tables db)) name)))
         (cond
           (sc (reindex-schema db (attached-schema-indexes sc) nil))
           (main-ix (reindex-index-in db main-ih name main-ix))
           (main-tbl-key (reindex-schema db main-ih main-tbl-key))
           ((%supported-collation-p name)
            (let ((coll (string-upcase name)))
              (%reindex-collation-in db main-ih (asql-db-tables db) coll)
              (when (db-temp-indexes db)
                (%reindex-collation-in db (db-temp-indexes db) (db-temp-tables db) coll))
              (let ((att (asql-db-attached db)))
                (when att
                  (maphash (lambda (sc-name asc)
                             (when (> (%reindex-collation-in db
                                                             (attached-schema-indexes asc)
                                                             (attached-schema-tables asc)
                                                             coll)
                                      0)
                               (when (fboundp 'attach-mark-schema-dirty)
                                 (funcall 'attach-mark-schema-dirty db sc-name))))
                           att)))))
           (t (error 'sql-runtime-error :code "42704"
                     :message "unable to identify the object to be reindexed")))))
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
  "ATTACH [DATABASE] target AS name: delegates to EXEC-ATTACH-IMPL when loaded;
otherwise falls back to `:memory:'-only attach."
  (when (fboundp 'exec-attach-impl)
    (return-from exec-attach (funcall 'exec-attach-impl db stmt params)))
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
  "DETACH [DATABASE] name: delegates to EXEC-DETACH-IMPL when loaded;
otherwise drops an attached schema and everything in it."
  (when (fboundp 'exec-detach-impl)
    (return-from exec-detach (funcall 'exec-detach-impl db stmt)))
  (let* ((raw-name (asql.sql::stmt-detach-name stmt))
         (name (string-downcase raw-name)))
    (when (asql-db-tx-active db)
      (error 'sql-runtime-error :code "25001"
             :message "cannot DETACH database within transaction"))
    (when (member name '("main" "temp") :test #'string=)
      (error 'sql-runtime-error :code "HY000"
             :message (format nil "cannot detach database ~A" raw-name)))
    (unless (attached-schema db name)
      (error 'sql-runtime-error :code "HY000"
             :message (format nil "no such database: ~A" raw-name)))
    (remhash name (asql-db-attached db))
    (make-exec-result :command-p t :tag "DETACH")))

;;;; ---------------------------------------------------------------------------
;;;; ANALYZE / sqlite_stat1 (SQLite 3.53.1 compatible)
;;;; ---------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'exec-analyze '#:asql.exec))

(defun %analyze-sqlite-system-table-p (name)
  "True when NAME (or its base name) is an internal sqlite_* table."
  (let* ((base (base-table-name name))
         (len (length base)))
    (and (>= len 7)
         (string-equal (subseq base 0 7) "sqlite_"))))

(defun %analyze-stat1-key (sc-kind sc-name)
  "Canonical catalog key of sqlite_stat1 in schema SC-KIND/SC-NAME."
  (if (eq sc-kind :attached)
      (concatenate 'string sc-name ".sqlite_stat1")
      "sqlite_stat1"))

(defun %analyze-schema-hashes (db sc-kind sc-name)
  "Return (values TBL-HT IDX-HT) strictly for schema SC-KIND/SC-NAME."
  (cond
    ((eq sc-kind :main)
     (values (asql-db-tables db) (asql-db-indexes db)))
    ((eq sc-kind :temp)
     (values (db-temp-tables db) (db-temp-indexes db)))
    (t
     (let ((sc (attached-schema db sc-name)))
       (unless sc
         (error 'sql-runtime-error :code "HY000"
                :message (format nil "unknown database ~A" sc-name)))
       (values (attached-schema-tables sc) (attached-schema-indexes sc))))))

(defun %analyze-ensure-stat1 (db sc-kind sc-name tbl-ht)
  "Ensure sqlite_stat1(tbl,idx,stat) exists in TBL-HT.
Returns (values TABLE EXISTED-P)."
  (declare (ignore db))
  (let* ((key (%analyze-stat1-key sc-kind sc-name))
         (existing (or (gethash key tbl-ht)
                       (let ((found nil))
                         (maphash (lambda (k v)
                                    (when (string-equal (base-table-name k) "sqlite_stat1")
                                      (setq found v)))
                                  tbl-ht)
                         found))))
    (if existing
        (values existing t)
        (let* ((cols (vector (make-colinfo :name "tbl" :type "" :type-given nil)
                             (make-colinfo :name "idx" :type "" :type-given nil)
                             (make-colinfo :name "stat" :type "" :type-given nil)))
               (tbl (make-asql-table :name key :columns cols :rows nil)))
          (setf (gethash key tbl-ht) tbl)
          (values tbl nil)))))

(defun %analyze-schema-aux-hashes (db sc-kind sc-name)
  "Return (values VIEW-HT FTS-HT) strictly for schema SC-KIND/SC-NAME."
  (cond
    ((eq sc-kind :main)
     (values (db-main-views db) (db-fts-tables db)))
    ((eq sc-kind :temp)
     (values (db-temp-views db) nil))
    (t
     (let* ((sc (attached-schema db sc-name))
            (sdb (and sc (attached-schema-db sc))))
       (if sdb
           (values (db-main-views sdb) (db-fts-tables sdb))
           (values nil nil))))))

(defun %analyze-virtual-table-p (fts-ht name)
  "True when NAME identifies a virtual table in FTS-HT."
  (and fts-ht
       (or (gethash name fts-ht)
           (gethash (base-table-name name) fts-ht))
       t))

(defun %analyze-mark-stat1-dirty (db sc-kind sc-name existed-p)
  "Mark sqlite_stat1 dirty in the owning schema's persistence tracker."
  (cond
    ((eq sc-kind :main)
     (if existed-p
         (db-mark-table-dirty db "sqlite_stat1")
         (db-mark-schema-dirty db)))
    ((eq sc-kind :attached)
     (if (and existed-p (fboundp 'attach-mark-table-dirty))
         (funcall 'attach-mark-table-dirty db sc-name "sqlite_stat1")
         (when (fboundp 'attach-mark-schema-dirty)
           (funcall 'attach-mark-schema-dirty db sc-name))))))

(defun %analyze-set-stat1-rows (stat-tbl rows)
  "Replace STAT-TBL's rows cleanly, invalidating cached tails/indexes."
  (setf (asql-table-rows stat-tbl) rows
        (asql-table-rows-tail stat-tbl) nil
        (asql-table-col-hash stat-tbl) nil
        (asql-table-unique-cache stat-tbl) nil)
  stat-tbl)

(defun %analyze-format-stat (count seen-hts)
  "Format SQLite sqlite_stat1.stat string: \"<count> <avg_1> [<avg_2> ...]\".
Uses exact SQLite analyze.c integer ceiling division: (n + d - 1) / d.
When COUNT is 0 (empty partial index on a non-empty table), emits all 0s."
  (let ((parts (list (format nil "~D" count))))
    (dolist (ht seen-hts)
      (if (zerop count)
          (push "0" parts)
          (let* ((d (max 1 (hash-table-count ht)))
                 (avg (floor (+ count (1- d)) d)))
            (push (format nil "~D" avg) parts))))
    (format nil "~{~A~^ ~}" (nreverse parts))))

(defun %analyze-prefix-stats (rows n-cols key-fn)
  "Compute SQLite sqlite_stat1.stat for ROWS using KEY-FN returning a list of
N-COLS hash keys per row (with NULLs mapped to :ASQL-KEY-NULL so all NULLs
compare equal for distinct counts, matching SQLite 3.53.1)."
  (if (<= n-cols 0)
      (format nil "~D" (length rows))
      (let ((seen (let ((acc nil))
                    (dotimes (i n-cols (nreverse acc))
                      (push (make-hash-table :test 'equal) acc))))
            (count 0))
        (dolist (r rows)
          (incf count)
          (let ((keys (funcall key-fn r))
                (prefix nil))
            (do ((ks keys (cdr ks))
                 (hts seen (cdr hts)))
                ((or (null ks) (null hts)))
              (push (car ks) prefix)
              (setf (gethash prefix (car hts)) t))))
        (%analyze-format-stat count seen))))

(defun %analyze-col-pos (cnames name)
  "Case-insensitive column position lookup in CNAMES list."
  (position name cnames :test #'string-equal))

(defun %analyze-columns-stat (tbl col-indices)
  "Compute stat string for TBL across all rows over integer COL-INDICES."
  (let* ((cols (asql-table-columns tbl))
         (rows (asql-table-rows tbl))
         (n-cols (length col-indices))
         (colls (mapcar (lambda (ci)
                          (or (colinfo-collation (aref cols ci)) "BINARY"))
                        col-indices)))
    (%analyze-prefix-stats
     rows n-cols
     (lambda (r)
       (let ((out nil))
         (do ((is col-indices (cdr is))
              (cs colls (cdr cs)))
             ((null is) (nreverse out))
           (push (sql-collate-key (aref r (car is)) (car cs)) out)))))))

(defun %analyze-index-stat (db tbl ix)
  "Compute SQLite sqlite_stat1.stat string for index IX on table TBL.
Respects partial-index WHERE predicates, expression keys, and collations."
  (let* ((cols (asql-table-columns tbl))
         (cnames (table-col-names tbl))
         (pred (asql-index-predicate ix))
         (matched (if (null pred)
                      (asql-table-rows tbl)
                      (let ((out nil))
                        (dolist (r (asql-table-rows tbl) (nreverse out))
                          (when (index-predicate-matches-p ix tbl r db nil)
                            (push r out))))))
         (kexprs (asql-index-key-exprs ix)))
    (if kexprs
        (let* ((n-cols (length kexprs))
               (bname (base-table-name (asql-table-name tbl)))
               (cnamev (table-col-name-vec tbl))
               (groups (list (cons bname cnamev)))
               (colls (mapcar (lambda (e) (index-key-expr-collation e tbl db)) kexprs)))
          (%analyze-prefix-stats
           matched n-cols
           (lambda (r)
             (let ((ec (make-ectx :frame (row->frame groups r) :db db :params nil))
                   (out nil))
               (do ((es kexprs (cdr es))
                    (cs colls (cdr cs)))
                   ((null es) (nreverse out))
                 (push (sql-collate-key (eval-expr (car es) ec) (car cs)) out))))))
        (let* ((idx-cols (asql-index-columns ix))
               (positions (mapcar (lambda (cn) (%analyze-col-pos cnames cn)) idx-cols))
               (valid-p (every #'integerp positions)))
          (if (not valid-p)
              (format nil "~D" (length matched))
              (let ((colls (mapcar (lambda (ci)
                                     (or (colinfo-collation (aref cols ci)) "BINARY"))
                                   positions)))
                (%analyze-prefix-stats
                 matched (length positions)
                 (lambda (r)
                   (let ((out nil))
                     (do ((is positions (cdr is))
                          (cs colls (cdr cs)))
                         ((null is) (nreverse out))
                       (push (sql-collate-key (aref r (car is)) (car cs)) out)))))))))))

(defun %analyze-table-autoindexes (tbl)
  "Return list of (INDEX-NAME . COL-INDICES) for TBL's implicit PK/UNIQUE indexes.
Matches SQLite 3.53.1 naming: WITHOUT ROWID PK uses base table name; other
non-INTEGER PKs and UNIQUE constraints use sqlite_autoindex_<tbl>_<n>."
  (let* ((cols (asql-table-columns tbl))
         (cnames (table-col-names tbl))
         (bname (base-table-name (asql-table-name tbl)))
         (pk-idxs (pk-column-indices tbl))
         (ai 0)
         (out nil))
    (when pk-idxs
      (let ((is-ipk (and (= (length pk-idxs) 1)
                         (integer-primary-key-p (aref cols (first pk-idxs)))))
            (wor (asql-table-without-rowid tbl)))
        (unless is-ipk
          (incf ai))
        (when (or wor (not is-ipk))
          (push (cons (if wor
                          bname
                          (format nil "sqlite_autoindex_~A_~D" bname ai))
                      pk-idxs)
                out))))
    (dotimes (i (length cols))
      (when (colinfo-unique (aref cols i))
        (incf ai)
        (push (cons (format nil "sqlite_autoindex_~A_~D" bname ai) (list i))
              out)))
    (dolist (uc (asql-table-uniques tbl))
      (incf ai)
      (let ((positions (mapcar (lambda (cn) (%analyze-col-pos cnames cn)) uc)))
        (when (every #'integerp positions)
          (push (cons (format nil "sqlite_autoindex_~A_~D" bname ai) positions)
                out))))
    (nreverse out)))

(defun %analyze-table-explicit-indexes (idx-ht tbl)
  "Return explicit indexes in IDX-HT belonging to TBL, sorted by name."
  (let ((bname (base-table-name (asql-table-name tbl)))
        (tname (asql-table-name tbl))
        (out nil))
    (when idx-ht
      (maphash (lambda (k ix)
                 (declare (ignore k))
                 (let ((it (asql-index-table ix)))
                   (when (or (string-equal it tname)
                             (string-equal (base-table-name it) bname))
                     (push ix out))))
               idx-ht))
    (sort out #'string< :key #'asql-index-name)))

(defun %analyze-group-indexes-by-table (idx-ht)
  "Group indexes in IDX-HT by lowercased base table name (O(I) single pass)."
  (let ((by-tbl (make-hash-table :test 'equal)))
    (when idx-ht
      (maphash (lambda (k ix)
                 (declare (ignore k))
                 (let ((key (string-downcase (base-table-name (asql-index-table ix)))))
                   (push ix (gethash key by-tbl))))
               idx-ht))
    by-tbl))

(defun %analyze-table-stat-rows (db tbl idx-ht &optional (explicit nil explicit-p))
  "Compute all sqlite_stat1 row vectors for TBL (NIL when TBL is empty)."
  (let ((rows (asql-table-rows tbl)))
    (when (null rows)
      (return-from %analyze-table-stat-rows nil))
    (let* ((bname (base-table-name (asql-table-name tbl)))
           (explicit (if explicit-p
                         (sort (copy-list explicit) #'string< :key #'asql-index-name)
                         (%analyze-table-explicit-indexes idx-ht tbl)))
           (autos (%analyze-table-autoindexes tbl))
           (has-non-partial (not (null autos)))
           (out nil))
      (dolist (ix explicit)
        (when (null (asql-index-predicate ix))
          (setq has-non-partial t))
        (push (vector bname (asql-index-name ix) (%analyze-index-stat db tbl ix))
              out))
      (dolist (ai autos)
        (push (vector bname (car ai) (%analyze-columns-stat tbl (cdr ai)))
              out))
      (unless has-non-partial
        (push (vector bname *sql-null* (format nil "~D" (length rows))) out))
      (nreverse out))))

(defun %analyze-schema-all (db sc-kind sc-name)
  "Rebuild sqlite_stat1 for every non-system, non-virtual table in schema SC-KIND/SC-NAME."
  (multiple-value-bind (tbl-ht idx-ht) (%analyze-schema-hashes db sc-kind sc-name)
    (multiple-value-bind (view-ht fts-ht) (%analyze-schema-aux-hashes db sc-kind sc-name)
      (declare (ignore view-ht))
      (multiple-value-bind (stat-tbl existed-p)
          (%analyze-ensure-stat1 db sc-kind sc-name tbl-ht)
        (let ((new-rows nil)
              (idx-by-tbl (%analyze-group-indexes-by-table idx-ht)))
          (dolist (k (sorted-hash-keys tbl-ht))
            (unless (or (%analyze-sqlite-system-table-p k)
                        (%analyze-virtual-table-p fts-ht k))
              (let* ((tbl (gethash k tbl-ht))
                     (bkey (string-downcase (base-table-name (asql-table-name tbl))))
                     (tidxs (gethash bkey idx-by-tbl)))
                (dolist (sr (%analyze-table-stat-rows db tbl idx-ht tidxs))
                  (push sr new-rows)))))
          (%analyze-set-stat1-rows stat-tbl (nreverse new-rows))
          (%analyze-mark-stat1-dirty db sc-kind sc-name existed-p)))))
  t)

(defun %analyze-find-target-in-schema (tbl-ht idx-ht target &optional view-ht)
  "Find table, explicit index, implicit autoindex, or view named TARGET
(case-insensitive) strictly inside TBL-HT/IDX-HT/VIEW-HT.
Returns (values KIND OBJ EXTRA) where KIND is :table, :index, :autoindex, :view, or NIL."
  ;; 1. Table (including sqlite_stat1)
  (when tbl-ht
    (maphash (lambda (k tbl)
               (when (or (string-equal k target)
                         (string-equal (base-table-name k) target))
                 (return-from %analyze-find-target-in-schema
                   (values :table tbl nil))))
             tbl-ht))
  ;; 2. Explicit index
  (when idx-ht
    (maphash (lambda (k ix)
               (when (or (string-equal k target)
                         (string-equal (asql-index-name ix) target))
                 (return-from %analyze-find-target-in-schema
                   (values :index ix nil))))
             idx-ht))
  ;; 3. Implicit autoindex (sqlite_autoindex_* or WITHOUT ROWID PK)
  (when tbl-ht
    (maphash (lambda (k tbl)
               (unless (%analyze-sqlite-system-table-p k)
                 (dolist (ai (%analyze-table-autoindexes tbl))
                   (when (string-equal (car ai) target)
                     (return-from %analyze-find-target-in-schema
                       (values :autoindex tbl ai))))))
             tbl-ht))
  ;; 4. View (no-op target in SQLite 3.53.1)
  (when view-ht
    (maphash (lambda (k v)
               (when (or (string-equal k target)
                         (string-equal (base-table-name k) target))
                 (return-from %analyze-find-target-in-schema
                   (values :view v nil))))
             view-ht))
  (values nil nil nil))

(defun %analyze-apply-target (db sc-kind sc-name tbl-ht idx-ht kind obj extra &optional fts-ht)
  "Update sqlite_stat1 in schema SC-KIND/SC-NAME for a single target."
  (cond
    ((eq kind :view)
     (multiple-value-bind (stat-tbl existed-p)
         (%analyze-ensure-stat1 db sc-kind sc-name tbl-ht)
       (declare (ignore stat-tbl))
       (unless existed-p
         (%analyze-mark-stat1-dirty db sc-kind sc-name nil))))
    ((eq kind :table)
     (let ((tname (asql-table-name obj))
           (bname (base-table-name (asql-table-name obj))))
       (when (or (%analyze-sqlite-system-table-p bname)
                 (%analyze-virtual-table-p fts-ht tname))
         (return-from %analyze-apply-target t))
       (multiple-value-bind (stat-tbl existed-p)
           (%analyze-ensure-stat1 db sc-kind sc-name tbl-ht)
         (let ((kept nil))
           (dolist (r (asql-table-rows stat-tbl))
             (unless (and (stringp (aref r 0))
                          (string-equal (aref r 0) bname))
               (push r kept)))
           (dolist (sr (%analyze-table-stat-rows db obj idx-ht))
             (push sr kept))
           (%analyze-set-stat1-rows stat-tbl (nreverse kept))
           (%analyze-mark-stat1-dirty db sc-kind sc-name existed-p)))))
    ((eq kind :index)
     (let* ((itname (asql-index-table obj))
            (ibname (base-table-name itname))
            (iname (asql-index-name obj))
            (tbl (or (gethash itname tbl-ht)
                     (let ((found nil))
                       (maphash (lambda (k v)
                                  (when (string-equal (base-table-name k) ibname)
                                    (setq found v)))
                                tbl-ht)
                       found))))
       (unless tbl
         (error 'sql-runtime-error :code "42P01"
                :message (format nil "no such table: ~A" itname)))
       (multiple-value-bind (stat-tbl existed-p)
           (%analyze-ensure-stat1 db sc-kind sc-name tbl-ht)
         (let ((kept nil))
           (dolist (r (asql-table-rows stat-tbl))
             (unless (and (stringp (aref r 0))
                          (string-equal (aref r 0) ibname)
                          (stringp (aref r 1))
                          (string-equal (aref r 1) iname))
               (push r kept)))
           (when (asql-table-rows tbl)
             (push (vector ibname iname (%analyze-index-stat db tbl obj)) kept))
           (%analyze-set-stat1-rows stat-tbl (nreverse kept))
           (%analyze-mark-stat1-dirty db sc-kind sc-name existed-p)))))
    ((eq kind :autoindex)
     (let* ((bname (base-table-name (asql-table-name obj)))
            (iname (car extra))
            (col-idxs (cdr extra)))
       (multiple-value-bind (stat-tbl existed-p)
           (%analyze-ensure-stat1 db sc-kind sc-name tbl-ht)
         (let ((kept nil))
           (dolist (r (asql-table-rows stat-tbl))
             (unless (and (stringp (aref r 0))
                          (string-equal (aref r 0) bname)
                          (stringp (aref r 1))
                          (string-equal (aref r 1) iname))
               (push r kept)))
           (when (asql-table-rows obj)
             (push (vector bname iname (%analyze-columns-stat obj col-idxs)) kept))
           (%analyze-set-stat1-rows stat-tbl (nreverse kept))
           (%analyze-mark-stat1-dirty db sc-kind sc-name existed-p))))))
  t)

(defun %analyze-unqualified (db name)
  "Resolve unqualified ANALYZE NAME across temp, main, then attached schemas
(matching SQLite 3.53.1 precedence)."
  ;; 1. Schema name?
  (cond
    ((or (string-equal name "main") (string-equal name "public"))
     (%analyze-schema-all db :main nil))
    ((string-equal name "temp")
     (%analyze-schema-all db :temp nil))
    ((attached-schema db name)
     (%analyze-schema-all db :attached (string-downcase name)))
    (t
     ;; 2. Search temp -> main -> attached schemas in sorted order
     (let ((candidates (list (list :temp nil) (list :main nil)))
           (att (asql-db-attached db)))
       (when att
         (dolist (sc-name (sorted-hash-keys att))
           (setq candidates (nconc candidates (list (list :attached sc-name))))))
       (dolist (cand candidates)
         (let ((sc-kind (first cand))
               (sc-name (second cand)))
           (multiple-value-bind (tbl-ht idx-ht)
               (%analyze-schema-hashes db sc-kind sc-name)
             (multiple-value-bind (view-ht fts-ht)
                 (%analyze-schema-aux-hashes db sc-kind sc-name)
               (multiple-value-bind (kind obj extra)
                   (%analyze-find-target-in-schema tbl-ht idx-ht name view-ht)
                 (when kind
                   (%analyze-apply-target db sc-kind sc-name tbl-ht idx-ht kind obj extra fts-ht)
                   (return-from %analyze-unqualified t)))))))
       (error 'sql-runtime-error :code "42P01"
              :message (format nil "no such table: ~A" name))))))

(defun %analyze-qualified (db schema target)
  "Resolve schema-qualified ANALYZE SCHEMA.TARGET strictly within SCHEMA."
  (let* ((sc (pragma-resolve-schema db schema))
         (sc-kind (cond ((eq sc :temp) :temp)
                        (sc :attached)
                        (t :main)))
         (sc-name (when (eq sc-kind :attached) (attached-schema-name sc))))
    (multiple-value-bind (tbl-ht idx-ht)
        (%analyze-schema-hashes db sc-kind sc-name)
      (multiple-value-bind (view-ht fts-ht)
          (%analyze-schema-aux-hashes db sc-kind sc-name)
        (multiple-value-bind (kind obj extra)
            (%analyze-find-target-in-schema tbl-ht idx-ht target view-ht)
          (unless kind
            (error 'sql-runtime-error :code "42P01"
                   :message (format nil "no such table: ~A.~A" schema target)))
          (%analyze-apply-target db sc-kind sc-name tbl-ht idx-ht kind obj extra fts-ht))))))

(defun exec-analyze (db &optional schema target)
  "ANALYZE [schema | tbl | idx | schema.tbl | schema.idx].
Creates and populates sqlite_stat1(tbl, idx, stat) in the owning schema
matching SQLite 3.53.1 statistics format and integer ceiling division."
  (cond
    ((and (null schema) (null target))
     ;; Bare ANALYZE: main + all attached schemas (NOT temp, matching SQLite 3.53.1)
     (%analyze-schema-all db :main nil)
     (let ((att (asql-db-attached db)))
       (when att
         (dolist (sc-name (sorted-hash-keys att))
           (%analyze-schema-all db :attached sc-name)))))
    ((and schema target)
     (%analyze-qualified db schema target))
    (t
     (let ((raw (or schema target)))
       (multiple-value-bind (sc-part name-part) (db-schema-qualifier raw)
         (if sc-part
             (%analyze-qualified db sc-part name-part)
             (%analyze-unqualified db name-part))))))
  (make-exec-result :command-p t :tag "ANALYZE"))


