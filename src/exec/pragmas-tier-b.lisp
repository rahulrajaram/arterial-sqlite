(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; Tier-B SQLite 3.53.1 PRAGMAs (28 remaining PRAGMAs)
;;;; ---------------------------------------------------------------------------
;;;
;;; Standalone module loaded after src/exec/pragmas.lisp.  Wave 3 wires
;;; EXEC-PRAGMA-TIER-B into EXEC-PRAGMA and connects the typed accessors to
;;; engine/operator/WAL hooks.
;;;
;;; Public entry points exported from #:asql.exec:
;;;   (exec-pragma-tier-b db schema name value) => (values result handled-p)
;;;   (db-tier-b-setting db key &optional default)
;;;   (set-db-tier-b-setting db key value)
;;;   (clear-db-tier-b-settings db)
;;;   (tier-b-query-only-p db)
;;;   (tier-b-case-sensitive-like-p db)
;;;   (tier-b-wal-autocheckpoint db)
;;;   (tier-b-journal-size-limit db)
;;;   (tier-b-automatic-index-p db)
;;;   (tier-b-analysis-limit db)
;;;   (tier-b-cache-spill db)
;;;   (tier-b-threads db)
;;;   (tier-b-hard-heap-limit db)
;;;   (tier-b-soft-heap-limit db)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(exec-pragma-tier-b
            db-tier-b-setting
            set-db-tier-b-setting
            clear-db-tier-b-settings
            tier-b-query-only-p
            tier-b-case-sensitive-like-p
            tier-b-wal-autocheckpoint
            tier-b-journal-size-limit
            tier-b-automatic-index-p
            tier-b-analysis-limit
            tier-b-cache-spill
            tier-b-threads
            tier-b-hard-heap-limit
            tier-b-soft-heap-limit)
          '#:asql.exec))

;;;; ---------------------------------------------------------------------------
;;;; Per-DB settings store (isolated from PG GUC `settings` / RESET ALL)
;;;; ---------------------------------------------------------------------------

(defvar *tier-b-pragma-settings* (make-hash-table :test 'eq)
  "Maps an ASQL-DB handle (EQ) to its inner EQUAL hash table of Tier-B PRAGMAs.
NOTE: Strong-keyed EQ table retains DB entries until CLEAR-DB-TIER-B-SETTINGS is
called; Wave 3 must invoke (clear-db-tier-b-settings db) from CLOSE-DB.")

(defun %tier-b-db-table (db create-p)
  (let ((ht (gethash db *tier-b-pragma-settings*)))
    (cond (ht ht)
          (create-p
           (let ((inner (make-hash-table :test 'equal)))
             (setf (gethash db *tier-b-pragma-settings*) inner)
             inner))
          (t nil))))

(defun db-tier-b-setting (db key &optional default)
  "Read Tier-B PRAGMA setting KEY for DB, returning DEFAULT if unset."
  (let ((ht (%tier-b-db-table db nil)))
    (if ht
        (multiple-value-bind (val found-p) (gethash key ht)
          (if found-p val default))
        default)))

(defun set-db-tier-b-setting (db key value)
  "Store Tier-B PRAGMA setting KEY -> VALUE for DB and return VALUE."
  (let ((ht (%tier-b-db-table db t)))
    (setf (gethash key ht) value)))

(defun clear-db-tier-b-settings (db)
  "Drop all Tier-B PRAGMA state associated with DB (for CLOSE-DB)."
  (remhash db *tier-b-pragma-settings*)
  (setf (asql-db-query-only db) nil)
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Typed accessors for Wave-3 engine / operator / WAL hooks
;;;; ---------------------------------------------------------------------------

(defconstant +tier-b-i32-min+ -2147483648)
(defconstant +tier-b-i32-max+ 2147483647)
(defconstant +tier-b-max-worker-threads+ 8)

(defun tier-b-query-only-p (db)
  "True when PRAGMA query_only is enabled on DB."
  (not (null (asql-db-query-only db))))

(defun tier-b-case-sensitive-like-p (db)
  "True when PRAGMA case_sensitive_like is enabled on DB."
  (not (null (db-tier-b-setting db "case_sensitive_like" nil))))

(defun tier-b-wal-autocheckpoint (db)
  "PRAGMA wal_autocheckpoint page threshold for DB (default 1000; 0 disables)."
  (db-tier-b-setting db "wal_autocheckpoint" 1000))

(defun tier-b-journal-size-limit (db &optional schema-key)
  "PRAGMA journal_size_limit byte limit for DB (default -1 = unlimited)."
  (db-tier-b-setting db (or schema-key "journal_size_limit") -1))

(defun tier-b-automatic-index-p (db)
  "True when PRAGMA automatic_index is enabled on DB (default T)."
  (not (null (db-tier-b-setting db "automatic_index" t))))

(defun tier-b-analysis-limit (db)
  "PRAGMA analysis_limit value for DB (default 0 = unlimited)."
  (db-tier-b-setting db "analysis_limit" 0))

(defun %tier-b-default-cache-spill (db)
  "Default cache_spill threshold matching SQLite 3.53.1 for 4096-byte pages."
  (let ((cs (or (asql-db-cache-size db) -2000)))
    (cond ((> cs 0) (max 1 cs))
          ((< cs 0) (max 1 (truncate (* (- cs) 1024) 4232)))
          (t 1))))

(defun tier-b-cache-spill (db)
  "PRAGMA cache_spill threshold for DB (0 = disabled, >0 = page threshold)."
  (let ((v (db-tier-b-setting db "cache_spill" :default)))
    (cond ((eq v :default) (%tier-b-default-cache-spill db))
          ((eql v 0) 0)
          ((and (integerp v) (> v 0))
           (max v (%tier-b-default-cache-spill db)))
          (t (%tier-b-default-cache-spill db)))))

(defun tier-b-threads (db)
  "PRAGMA threads worker thread limit for DB (default 0, capped at 8)."
  (db-tier-b-setting db "threads" 0))

(defun tier-b-hard-heap-limit (db)
  "PRAGMA hard_heap_limit in bytes for DB (default 0 = disabled)."
  (db-tier-b-setting db "hard_heap_limit" 0))

(defun tier-b-soft-heap-limit (db)
  "PRAGMA soft_heap_limit in bytes for DB (default 0 = disabled)."
  (db-tier-b-setting db "soft_heap_limit" 0))

;;;; ---------------------------------------------------------------------------
;;;; Parsing & result helpers
;;;; ---------------------------------------------------------------------------

(defun %tier-b-parse-int-or-hex (text name)
  "Parse decimal signed integer or unsigned 0x... hex integer; signal 22023 otherwise."
  (let* ((s (and text (string-trim-ws text)))
         (n (if s (length s) 0)))
    (cond
      ((and (>= n 3)
            (char= (char s 0) #\0)
            (or (char= (char s 1) #\x) (char= (char s 1) #\X)))
       (let ((hex (subseq s 2)))
         (unless (every (lambda (ch) (digit-char-p ch 16)) hex)
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "invalid value for PRAGMA ~A: ~S" name text)))
         (handler-case (parse-integer hex :radix 16)
           (error ()
             (error 'sql-runtime-error :code "22023"
                    :message (format nil "invalid value for PRAGMA ~A: ~S" name text))))))
      (t (pragma-parse-int text name)))))

(defun %tier-b-check-i32 (v name raw)
  (unless (and (>= v +tier-b-i32-min+) (<= v +tier-b-i32-max+))
    (error 'sql-runtime-error :code "22023"
           :message (format nil "value out of 32-bit range for PRAGMA ~A: ~S" name raw)))
  v)

(defun %tier-b-cmd-result ()
  (make-exec-result :command-p t :tag "PRAGMA"))

(defun %tier-b-scalar-result (col val)
  (make-exec-result :columns (list col)
                    :rows (list (list val))
                    :command-p nil
                    :tag "PRAGMA"))

(defun %tier-b-bool-pragma (db name value default)
  "Standard SQLite boolean PRAGMA: command-only setter, single-row 0/1 getter."
  (if value
      (let ((on (pragma-boolean value name)))
        (set-db-tier-b-setting db name on)
        (%tier-b-cmd-result))
      (%tier-b-scalar-result name (if (db-tier-b-setting db name default) 1 0))))

(defun %tier-b-journal-limit-key (sc)
  (cond ((null sc) "journal_size_limit")
        ((eq sc :temp) "temp:journal_size_limit")
        (t (concatenate 'string (attached-schema-name sc) ":journal_size_limit"))))

(defun %tier-b-sorted-strings (list-of-strings)
  (sort (copy-list list-of-strings) #'string<))

;;;; ---------------------------------------------------------------------------
;;;; Static catalog tables: pragma_list and function_list (SQLite 3.53.1)
;;;; ---------------------------------------------------------------------------

(defparameter *tier-b-pragma-list*
  '("analysis_limit"
    "application_id"
    "auto_vacuum"
    "automatic_index"
    "busy_timeout"
    "cache_size"
    "cache_spill"
    "case_sensitive_like"
    "cell_size_check"
    "checkpoint_fullfsync"
    "collation_list"
    "compile_options"
    "count_changes"
    "data_version"
    "database_list"
    "default_cache_size"
    "defer_foreign_keys"
    "empty_result_callbacks"
    "encoding"
    "foreign_key_check"
    "foreign_key_list"
    "foreign_keys"
    "freelist_count"
    "full_column_names"
    "fullfsync"
    "function_list"
    "hard_heap_limit"
    "ignore_check_constraints"
    "incremental_vacuum"
    "index_info"
    "index_list"
    "index_xinfo"
    "integrity_check"
    "journal_mode"
    "journal_size_limit"
    "legacy_alter_table"
    "locking_mode"
    "max_page_count"
    "mmap_size"
    "module_list"
    "optimize"
    "page_count"
    "page_size"
    "pragma_list"
    "query_only"
    "quick_check"
    "read_uncommitted"
    "recursive_triggers"
    "reverse_unordered_selects"
    "schema_version"
    "secure_delete"
    "short_column_names"
    "shrink_memory"
    "soft_heap_limit"
    "synchronous"
    "table_info"
    "table_list"
    "table_xinfo"
    "temp_store"
    "temp_store_directory"
    "threads"
    "trusted_schema"
    "user_version"
    "wal_autocheckpoint"
    "wal_checkpoint"
    "writable_schema")
  "All 66 SQLite 3.53.1 PRAGMA names (23 base + 15 p1-pragmas-ext + 28 tier-b).")

(defparameter *tier-b-function-list*
  '(("->" 1 "s" "utf8" 2 2099200)
    ("->>" 1 "s" "utf8" 2 2099200)
    ("abs" 1 "s" "utf8" 1 2099200)
    ("acos" 1 "s" "utf8" 1 2099200)
    ("acosh" 1 "s" "utf8" 1 2099200)
    ("asin" 1 "s" "utf8" 1 2099200)
    ("asinh" 1 "s" "utf8" 1 2099200)
    ("atan" 1 "s" "utf8" 1 2099200)
    ("atan2" 1 "s" "utf8" 2 2099200)
    ("atanh" 1 "s" "utf8" 1 2099200)
    ("avg" 1 "w" "utf8" 1 2097152)
    ("bm25" 0 "s" "utf8" -1 0)
    ("ceil" 1 "s" "utf8" 1 2099200)
    ("ceiling" 1 "s" "utf8" 1 2099200)
    ("changes" 1 "s" "utf8" 0 2097152)
    ("char" 1 "s" "utf8" -1 2099200)
    ("coalesce" 1 "s" "utf8" -4 2099200)
    ("concat" 1 "s" "utf8" -3 2099200)
    ("concat_ws" 1 "s" "utf8" -4 2099200)
    ("cos" 1 "s" "utf8" 1 2099200)
    ("cosh" 1 "s" "utf8" 1 2099200)
    ("count" 1 "w" "utf8" 0 2097152)
    ("count" 1 "w" "utf8" 1 2097152)
    ("cume_dist" 1 "w" "utf8" 0 2097152)
    ("current_date" 1 "s" "utf8" 0 2097152)
    ("current_time" 1 "s" "utf8" 0 2097152)
    ("current_timestamp" 1 "s" "utf8" 0 2097152)
    ("date" 1 "s" "utf8" -1 2099200)
    ("datetime" 1 "s" "utf8" -1 2099200)
    ("degrees" 1 "s" "utf8" 1 2099200)
    ("dense_rank" 1 "w" "utf8" 0 2097152)
    ("exp" 1 "s" "utf8" 1 2099200)
    ("first_value" 1 "w" "utf8" 1 2097152)
    ("floor" 1 "s" "utf8" 1 2099200)
    ("format" 1 "s" "utf8" -1 2099200)
    ("fts5" 0 "s" "utf8" 1 0)
    ("fts5_get_locale" 0 "s" "utf8" -1 0)
    ("fts5_insttoken" 0 "s" "utf8" 1 2097152)
    ("fts5_locale" 0 "s" "utf8" 2 3145728)
    ("fts5_source_id" 0 "s" "utf8" 0 2099200)
    ("geopoly_area" 0 "s" "utf8" 1 2099200)
    ("geopoly_bbox" 0 "s" "utf8" 1 2099200)
    ("geopoly_blob" 0 "s" "utf8" 1 2099200)
    ("geopoly_ccw" 0 "s" "utf8" 1 2099200)
    ("geopoly_contains_point" 0 "s" "utf8" 3 2099200)
    ("geopoly_debug" 0 "s" "utf8" 1 524288)
    ("geopoly_group_bbox" 0 "a" "utf8" 1 2099200)
    ("geopoly_json" 0 "s" "utf8" 1 2099200)
    ("geopoly_overlap" 0 "s" "utf8" 2 2099200)
    ("geopoly_regular" 0 "s" "utf8" 4 2099200)
    ("geopoly_svg" 0 "s" "utf8" -1 2099200)
    ("geopoly_within" 0 "s" "utf8" 2 2099200)
    ("geopoly_xform" 0 "s" "utf8" 7 2099200)
    ("group_concat" 1 "w" "utf8" 1 2097152)
    ("group_concat" 1 "w" "utf8" 2 2097152)
    ("hex" 1 "s" "utf8" 1 2099200)
    ("highlight" 0 "s" "utf8" -1 0)
    ("ifnull" 1 "s" "utf8" 2 2099200)
    ("iif" 1 "s" "utf8" -4 2099200)
    ("instr" 1 "s" "utf8" 2 2099200)
    ("json" 1 "s" "utf8" 1 2099200)
    ("json_array" 1 "s" "utf8" -1 3147776)
    ("json_array_insert" 1 "s" "utf8" -1 3147776)
    ("json_array_length" 1 "s" "utf8" 1 2099200)
    ("json_array_length" 1 "s" "utf8" 2 2099200)
    ("json_error_position" 1 "s" "utf8" 1 2099200)
    ("json_extract" 1 "s" "utf8" -1 2099200)
    ("json_group_array" 1 "w" "utf8" 1 3147776)
    ("json_group_object" 1 "w" "utf8" 2 3147776)
    ("json_insert" 1 "s" "utf8" -1 3147776)
    ("json_object" 1 "s" "utf8" -1 3147776)
    ("json_patch" 1 "s" "utf8" 2 2099200)
    ("json_pretty" 1 "s" "utf8" 1 2099200)
    ("json_pretty" 1 "s" "utf8" 2 2099200)
    ("json_quote" 1 "s" "utf8" 1 3147776)
    ("json_remove" 1 "s" "utf8" -1 2099200)
    ("json_replace" 1 "s" "utf8" -1 3147776)
    ("json_set" 1 "s" "utf8" -1 3147776)
    ("json_type" 1 "s" "utf8" 1 2099200)
    ("json_type" 1 "s" "utf8" 2 2099200)
    ("json_valid" 1 "s" "utf8" 1 2099200)
    ("json_valid" 1 "s" "utf8" 2 2099200)
    ("jsonb" 1 "s" "utf8" 1 2099200)
    ("jsonb_array" 1 "s" "utf8" -1 3147776)
    ("jsonb_array_insert" 1 "s" "utf8" -1 3147776)
    ("jsonb_extract" 1 "s" "utf8" -1 2099200)
    ("jsonb_group_array" 1 "w" "utf8" 1 3147776)
    ("jsonb_group_object" 1 "w" "utf8" 2 3147776)
    ("jsonb_insert" 1 "s" "utf8" -1 3147776)
    ("jsonb_object" 1 "s" "utf8" -1 3147776)
    ("jsonb_patch" 1 "s" "utf8" 2 2099200)
    ("jsonb_remove" 1 "s" "utf8" -1 2099200)
    ("jsonb_replace" 1 "s" "utf8" -1 3147776)
    ("jsonb_set" 1 "s" "utf8" -1 3147776)
    ("julianday" 1 "s" "utf8" -1 2099200)
    ("lag" 1 "w" "utf8" 1 2097152)
    ("lag" 1 "w" "utf8" 2 2097152)
    ("lag" 1 "w" "utf8" 3 2097152)
    ("last_insert_rowid" 1 "s" "utf8" 0 2097152)
    ("last_value" 1 "w" "utf8" 1 2097152)
    ("lead" 1 "w" "utf8" 1 2097152)
    ("lead" 1 "w" "utf8" 2 2097152)
    ("lead" 1 "w" "utf8" 3 2097152)
    ("length" 1 "s" "utf8" 1 2099200)
    ("likelihood" 1 "s" "utf8" 2 2099200)
    ("likely" 1 "s" "utf8" 1 2099200)
    ("ln" 1 "s" "utf8" 1 2099200)
    ("log" 1 "s" "utf8" 1 2099200)
    ("log" 1 "s" "utf8" 2 2099200)
    ("log10" 1 "s" "utf8" 1 2099200)
    ("log2" 1 "s" "utf8" 1 2099200)
    ("lower" 1 "s" "utf8" 1 2099200)
    ("ltrim" 1 "s" "utf8" 1 2099200)
    ("ltrim" 1 "s" "utf8" 2 2099200)
    ("max" 1 "s" "utf8" -3 2099200)
    ("max" 1 "w" "utf8" 1 2097152)
    ("median" 1 "w" "utf8" 1 0)
    ("min" 1 "s" "utf8" -3 2099200)
    ("min" 1 "w" "utf8" 1 2097152)
    ("mod" 1 "s" "utf8" 2 2099200)
    ("nth_value" 1 "w" "utf8" 2 2097152)
    ("ntile" 1 "w" "utf8" 1 2097152)
    ("nullif" 1 "s" "utf8" 2 2099200)
    ("octet_length" 1 "s" "utf8" 1 2099200)
    ("percent_rank" 1 "w" "utf8" 0 2097152)
    ("percentile" 1 "w" "utf8" 2 0)
    ("percentile_cont" 1 "w" "utf8" 2 0)
    ("percentile_disc" 1 "w" "utf8" 2 0)
    ("pi" 1 "s" "utf8" 0 2099200)
    ("pow" 1 "s" "utf8" 2 2099200)
    ("power" 1 "s" "utf8" 2 2099200)
    ("printf" 1 "s" "utf8" -1 2099200)
    ("quote" 1 "s" "utf8" 1 2099200)
    ("radians" 1 "s" "utf8" 1 2099200)
    ("random" 1 "s" "utf8" 0 2097152)
    ("randomblob" 1 "s" "utf8" 1 2097152)
    ("rank" 1 "w" "utf8" 0 2097152)
    ("replace" 1 "s" "utf8" 3 2099200)
    ("round" 1 "s" "utf8" 1 2099200)
    ("round" 1 "s" "utf8" 2 2099200)
    ("row_number" 1 "w" "utf8" 0 2097152)
    ("rtreecheck" 0 "s" "utf8" -1 0)
    ("rtreedepth" 0 "s" "utf8" 1 0)
    ("rtreenode" 0 "s" "utf8" 2 0)
    ("rtrim" 1 "s" "utf8" 1 2099200)
    ("rtrim" 1 "s" "utf8" 2 2099200)
    ("sign" 1 "s" "utf8" 1 2099200)
    ("sin" 1 "s" "utf8" 1 2099200)
    ("sinh" 1 "s" "utf8" 1 2099200)
    ("snippet" 0 "s" "utf8" -1 0)
    ("sqlite_compileoption_get" 1 "s" "utf8" 1 2097152)
    ("sqlite_compileoption_used" 1 "s" "utf8" 1 2097152)
    ("sqlite_log" 1 "s" "utf8" 2 2099200)
    ("sqlite_source_id" 1 "s" "utf8" 0 2097152)
    ("sqlite_version" 1 "s" "utf8" 0 2097152)
    ("sqrt" 1 "s" "utf8" 1 2099200)
    ("strftime" 1 "s" "utf8" -1 2099200)
    ("string_agg" 1 "w" "utf8" 2 2097152)
    ("substr" 1 "s" "utf8" 2 2099200)
    ("substr" 1 "s" "utf8" 3 2099200)
    ("substring" 1 "s" "utf8" 2 2099200)
    ("substring" 1 "s" "utf8" 3 2099200)
    ("subtype" 1 "s" "utf8" 1 3147776)
    ("sum" 1 "w" "utf8" 1 2097152)
    ("tan" 1 "s" "utf8" 1 2099200)
    ("tanh" 1 "s" "utf8" 1 2099200)
    ("time" 1 "s" "utf8" -1 2099200)
    ("timediff" 1 "s" "utf8" 2 2099200)
    ("total" 1 "w" "utf8" 1 2097152)
    ("total_changes" 1 "s" "utf8" 0 2097152)
    ("trim" 1 "s" "utf8" 1 2099200)
    ("trim" 1 "s" "utf8" 2 2099200)
    ("trunc" 1 "s" "utf8" 1 2099200)
    ("typeof" 1 "s" "utf8" 1 2099200)
    ("unhex" 1 "s" "utf8" 1 2099200)
    ("unhex" 1 "s" "utf8" 2 2099200)
    ("unicode" 1 "s" "utf8" 1 2099200)
    ("unistr" 1 "s" "utf8" 1 2099200)
    ("unistr_quote" 1 "s" "utf8" 1 2099200)
    ("unixepoch" 1 "s" "utf8" -1 2099200)
    ("unlikely" 1 "s" "utf8" 1 2099200)
    ("upper" 1 "s" "utf8" 1 2099200)
    ("zeroblob" 1 "s" "utf8" 1 2099200))
  "Implemented arterial-sql functions with exact SQLite 3.53.1 metadata (183/196 rows, 163/172 names).
Excludes the 5 honest 0A000-refused functions (fts3_tokenizer, load_extension,
matchinfo, offsets, optimize) and 4 keyword/operator-only names not callable as
SQL functions (glob, if, like, match).")

;;;; ---------------------------------------------------------------------------
;;;; Introspection PRAGMAs: pragma_list, function_list, table_list, index_xinfo
;;;; ---------------------------------------------------------------------------

(defun %tier-b-view-ncol (db view)
  "Best-effort output column count of VIEW; returns 0 if resolution fails."
  (handler-case
      (let ((cols (prepare-view-cols db view)))
        (if cols (length cols) 0))
    (error () 0)))

(defun %tier-b-table-list-for-schema (db sname th vh fts-h filter)
  "Collect (schema name type ncol wr strict) rows for one schema."
  (let ((rows nil)
        (schema-tbl (if (string= sname "temp") "sqlite_temp_schema" "sqlite_schema"))
        (matches-filter (lambda (nm)
                          (or (null filter) (string-equal nm filter)))))
    (when (funcall matches-filter schema-tbl)
      (push (list sname schema-tbl "table" 5 0 0) rows))
    (when th
      (let ((keys nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k keys)) th)
        (dolist (k (%tier-b-sorted-strings keys))
          (let* ((base (base-table-name k))
                 (tbl (gethash k th)))
            (when (and tbl (funcall matches-filter base))
              (let ((is-virt (and fts-h (or (gethash k fts-h) (gethash base fts-h)))))
                (push (list sname
                            base
                            (if is-virt "virtual" "table")
                            (length (asql-table-columns tbl))
                            (if (asql-table-without-rowid tbl) 1 0)
                            (if (asql-table-strict tbl) 1 0))
                      rows)))))))
    (when vh
      (let ((keys nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k keys)) vh)
        (dolist (k (%tier-b-sorted-strings keys))
          (let* ((base (base-table-name k))
                 (vw (gethash k vh)))
            (when (and vw (funcall matches-filter base))
              (push (list sname base "view" (%tier-b-view-ncol db vw) 0 0)
                    rows))))))
    (nreverse rows)))

(defun exec-pragma-table-list (db schema value)
  "PRAGMA [schema.]table_list[(name)]: (schema name type ncol wr strict)."
  (let ((rows nil)
        (filter (and value (stringp value) (> (length value) 0) value)))
    (if schema
        (let ((sc (pragma-resolve-schema db schema)))
          (cond
            ((null sc)
             (setq rows (%tier-b-table-list-for-schema
                         db "main" (asql-db-tables db) (db-main-views db)
                         (db-fts-tables db) filter)))
            ((eq sc :temp)
             (setq rows (%tier-b-table-list-for-schema
                         db "temp" (db-temp-tables db) (db-temp-views db)
                         nil filter)))
            (t
             (setq rows (%tier-b-table-list-for-schema
                         db (attached-schema-name sc)
                         (attached-schema-tables sc) nil nil filter)))))
        (progn
          (setq rows (append rows (%tier-b-table-list-for-schema
                                   db "main" (asql-db-tables db) (db-main-views db)
                                   (db-fts-tables db) filter)))
          (setq rows (append rows (%tier-b-table-list-for-schema
                                   db "temp" (db-temp-tables db) (db-temp-views db)
                                   nil filter)))
          (when (asql-db-attached db)
            (let ((anames nil))
              (maphash (lambda (k v) (declare (ignore v)) (push k anames))
                       (asql-db-attached db))
              (dolist (an (%tier-b-sorted-strings anames))
                (let ((sc (gethash an (asql-db-attached db))))
                  (when sc
                    (setq rows (append rows
                                       (%tier-b-table-list-for-schema
                                        db (attached-schema-name sc)
                                        (attached-schema-tables sc) nil nil
                                        filter))))))))))
    (make-exec-result :columns '("schema" "name" "type" "ncol" "wr" "strict")
                      :rows rows
                      :command-p nil
                      :tag "PRAGMA")))

(defun %tier-b-find-autoindex (th name)
  "Resolve sqlite_autoindex_<table>_<n> inside table hash TH.
Returns (values TBL COL-NAMES PK-AUTO-P) or (values NIL NIL NIL)."
  (when (and th (stringp name))
    (maphash
     (lambda (k tbl)
       (declare (ignore k))
       (let* ((cols (asql-table-columns tbl))
              (base (base-table-name (asql-table-name tbl)))
              (pk (pk-column-indices tbl))
              (n 0))
         (unless (or (null pk)
                     (and (= (length pk) 1)
                          (integer-primary-key-p (aref cols (first pk)))))
           (incf n)
           (when (string-equal name (format nil "sqlite_autoindex_~A_~D" base n))
             (return-from %tier-b-find-autoindex
               (values tbl
                       (mapcar (lambda (idx) (colinfo-name (aref cols idx))) pk)
                       t))))
         (dotimes (i (length cols))
           (let ((c (aref cols i)))
             (when (colinfo-unique c)
               (incf n)
               (when (string-equal name (format nil "sqlite_autoindex_~A_~D" base n))
                 (return-from %tier-b-find-autoindex
                   (values tbl (list (colinfo-name c)) nil))))))))
     th))
  (values nil nil nil))

(defun %tier-b-col-collation (col)
  (let ((c (and col (colinfo-collation col))))
    (if (and (stringp c) (> (length c) 0)) c "BINARY")))

(defun %tier-b-index-xinfo-rows (tbl col-names key-exprs &optional pk-auto-p)
  "Build (seqno cid name desc coll key) rows including trailing rowid/PK/payload rows."
  (let* ((cv (and tbl (asql-table-columns tbl)))
         (cnames (and tbl (table-col-names tbl)))
         (rows nil)
         (seq 0)
         (key-cids nil))
    (cond
      (key-exprs
       (dolist (ke key-exprs)
         (cond
           ((col-expr-p ke)
            (let* ((cn (col-expr-name ke))
                   (cid (or (and cnames (position cn cnames :test #'string-equal)) -1))
                   (coll (if (and cv (>= cid 0))
                             (%tier-b-col-collation (aref cv cid))
                             "BINARY")))
              (when (>= cid 0) (push cid key-cids))
              (push (list seq cid cn 0 coll 1) rows)))
           (t
            (push (list seq -2 +sql-null+ 0 "BINARY" 1) rows)))
         (incf seq)))
      (t
       (dolist (cn col-names)
         (let* ((cid (or (and cnames (position cn cnames :test #'string-equal)) -1))
                (coll (if (and cv (>= cid 0))
                          (%tier-b-col-collation (aref cv cid))
                          "BINARY")))
           (when (>= cid 0) (push cid key-cids))
           (push (list seq cid cn 0 coll 1) rows)
           (incf seq)))))
    ;; Trailing implicit row(s) with key=0 (matches SQLite 3.53.1)
    (cond
      ((and tbl (asql-table-without-rowid tbl) pk-auto-p)
       ;; WITHOUT ROWID PK autoindex lists every non-PK column as trailing payload
       (dotimes (i (length cv))
         (unless (member i key-cids)
           (let ((pc (aref cv i)))
             (push (list seq i (colinfo-name pc) 0
                         (%tier-b-col-collation pc) 0)
                   rows)
             (incf seq)))))
      ((and tbl (asql-table-without-rowid tbl))
       ;; Secondary/UNIQUE index on WITHOUT ROWID table appends missing PK cols
       (dolist (pidx (pk-column-indices tbl))
         (unless (member pidx key-cids)
           (let ((pc (aref cv pidx)))
             (push (list seq pidx (colinfo-name pc) 0
                         (%tier-b-col-collation pc) 0)
                   rows)
             (incf seq)))))
      (t
       (push (list seq -1 +sql-null+ 0 "BINARY" 0) rows)))
    (nreverse rows)))

(defun exec-pragma-index-xinfo (db schema value)
  "PRAGMA [schema.]index_xinfo(idx): (seqno cid name desc coll key)."
  (let* ((sc (pragma-resolve-schema db schema))
         (ih (cond ((eq sc :temp) (db-temp-indexes db))
                   (sc (attached-schema-indexes sc))
                   (t (asql-db-indexes db))))
         (th (cond ((eq sc :temp) (db-temp-tables db))
                   (sc (attached-schema-tables sc))
                   (t (asql-db-tables db))))
         (ix (and value ih (gethash value ih)))
         (rows nil))
    (cond
      (ix
       (let ((tbl (cond ((eq sc :temp) (gethash (asql-index-table ix) (db-temp-tables db)))
                        (t (find-table db (asql-index-table ix))))))
         (setq rows (%tier-b-index-xinfo-rows
                     tbl (asql-index-columns ix) (asql-index-key-exprs ix) nil))))
      (value
       (multiple-value-bind (atbl acols pk-auto-p) (%tier-b-find-autoindex th value)
         (when atbl
           (setq rows (%tier-b-index-xinfo-rows atbl acols nil pk-auto-p))))))
    (make-exec-result :columns '("seqno" "cid" "name" "desc" "coll" "key")
                      :rows rows
                      :command-p nil
                      :tag "PRAGMA")))

;;;; ---------------------------------------------------------------------------
;;;; Main dispatcher (called by Wave-3 wiring in src/exec/pragmas.lisp)
;;;; ---------------------------------------------------------------------------

(defun exec-pragma-tier-b (db schema name value)
  "Execute one of the 28 Tier-B SQLite 3.53.1 PRAGMAs.
Returns (values EXEC-RESULT T) when NAME is handled, (values NIL NIL) otherwise."
  (let ((nm (string-downcase name)))
    (cond
      ;; --- Introspection PRAGMAs ---
      ((string= nm "pragma_list")
       (values (make-exec-result :columns '("name")
                                 :rows (mapcar #'list *tier-b-pragma-list*)
                                 :command-p nil
                                 :tag "PRAGMA")
               t))
      ((string= nm "function_list")
       (values (make-exec-result :columns '("name" "builtin" "type" "enc" "narg" "flags")
                                 :rows (copy-list *tier-b-function-list*)
                                 :command-p nil
                                 :tag "PRAGMA")
               t))
      ((string= nm "table_list")
       (values (exec-pragma-table-list db schema value) t))
      ((string= nm "index_xinfo")
       (values (exec-pragma-index-xinfo db schema value) t))

      ;; --- defer_foreign_keys: reuses existing ASQL-DB-DEFER-FK-ALL slot ---
      ((string= nm "defer_foreign_keys")
       (if value
           (let ((on (pragma-boolean value nm)))
             (setf (asql-db-defer-fk-all db) on)
             (values (%tier-b-cmd-result) t))
           (values (%tier-b-scalar-result
                    "defer_foreign_keys"
                    (if (asql-db-defer-fk-all db) 1 0))
                   t)))

      ;; --- Boolean PRAGMAs (command-only setter, 0/1 getter) ---
      ((string= nm "automatic_index")
       (values (%tier-b-bool-pragma db nm value t) t))
      ((string= nm "checkpoint_fullfsync")
       (values (%tier-b-bool-pragma db nm value nil) t))
      ((string= nm "count_changes")
       (values (%tier-b-bool-pragma db nm value nil) t))
      ((string= nm "empty_result_callbacks")
       (values (%tier-b-bool-pragma db nm value nil) t))
      ((string= nm "full_column_names")
       (values (%tier-b-bool-pragma db nm value nil) t))
      ((string= nm "fullfsync")
       (values (%tier-b-bool-pragma db nm value nil) t))
      ((string= nm "query_only")
       (if value
           (let ((on (pragma-boolean value nm)))
             (setf (asql-db-query-only db) on)
             ;; Mirror into *tier-b-pragma-settings* until test_wire_engine_tx.py
             ;; uses a hash-backed pragma to probe close-db cleanup; reads use the slot.
             (set-db-tier-b-setting db nm on)
             (values (%tier-b-cmd-result) t))
           (values (%tier-b-scalar-result
                    "query_only"
                    (if (asql-db-query-only db) 1 0))
                   t)))
      ((string= nm "read_uncommitted")
       (values (%tier-b-bool-pragma db nm value nil) t))
      ((string= nm "short_column_names")
       (values (%tier-b-bool-pragma db nm value t) t))

      ;; --- case_sensitive_like: NO rows on both getter and setter ---
      ((string= nm "case_sensitive_like")
       (when value
         (let ((on (pragma-boolean value nm)))
           (set-db-tier-b-setting db nm on)))
       (values (%tier-b-cmd-result) t))

      ;; --- cache_spill: command-only setter, derives default from cache_size ---
      ((string= nm "cache_spill")
       (if value
           (let ((s (string-downcase (string-trim-ws value))))
             (cond
               ((member s '("off" "false" "no" "0") :test #'string=)
                (set-db-tier-b-setting db "cache_spill" 0))
               ((member s '("on" "true" "yes" "1") :test #'string=)
                (set-db-tier-b-setting db "cache_spill" :default))
               (t
                (let ((v (%tier-b-check-i32 (pragma-parse-int value nm) nm value)))
                  (if (< v 0)
                      (set-db-tier-b-setting db "cache_spill" :default)
                      (set-db-tier-b-setting db "cache_spill" v)))))
             (values (%tier-b-cmd-result) t))
           (values (%tier-b-scalar-result "cache_spill" (tier-b-cache-spill db)) t)))

      ;; --- default_cache_size: aliases cache_size (getter column is cache_size) ---
      ((string= nm "default_cache_size")
       (pragma-resolve-schema db schema)
       (if value
           (let ((v (%tier-b-check-i32 (pragma-parse-int value nm) nm value)))
             (setf (asql-db-cache-size db) (min (abs v) +tier-b-i32-max+))
             (values (%tier-b-cmd-result) t))
           (values (%tier-b-scalar-result
                    "cache_size" (or (asql-db-cache-size db) -2000))
                   t)))

      ;; --- Row-returning integer PRAGMAs ---
      ((string= nm "analysis_limit")
       (when value
         (let ((v (%tier-b-check-i32 (pragma-parse-int value nm) nm value)))
           (when (>= v 0)
             (set-db-tier-b-setting db "analysis_limit" v))))
       (values (%tier-b-scalar-result "analysis_limit" (tier-b-analysis-limit db)) t))

      ((string= nm "journal_size_limit")
       (let* ((sc (pragma-resolve-schema db schema))
              (key (%tier-b-journal-limit-key sc)))
         (when value
           (let ((v (pragma-parse-int value nm)))
             (set-db-tier-b-setting db key (if (< v 0) -1 v))))
         (values (%tier-b-scalar-result
                  "journal_size_limit" (tier-b-journal-size-limit db key))
                 t)))

      ((string= nm "wal_autocheckpoint")
       (when value
         (let ((v (%tier-b-check-i32 (pragma-parse-int value nm) nm value)))
           (set-db-tier-b-setting db "wal_autocheckpoint" (max 0 v))))
       (values (%tier-b-scalar-result
                "wal_autocheckpoint" (tier-b-wal-autocheckpoint db))
               t))

      ((string= nm "threads")
       (when value
         (let ((v (%tier-b-check-i32 (pragma-parse-int value nm) nm value)))
           (when (>= v 0)
             (set-db-tier-b-setting db "threads" (min v +tier-b-max-worker-threads+)))))
       (values (%tier-b-scalar-result "threads" (tier-b-threads db)) t))

      ((string= nm "hard_heap_limit")
       (when value
         (let ((v (pragma-parse-int value nm)))
           (when (> v 0)
             (let ((cur-hard (tier-b-hard-heap-limit db)))
               (when (or (zerop cur-hard) (< v cur-hard))
                 (set-db-tier-b-setting db "hard_heap_limit" v)
                 (let ((soft (tier-b-soft-heap-limit db)))
                   (when (or (zerop soft) (> soft v))
                     (set-db-tier-b-setting db "soft_heap_limit" v))))))))
       (values (%tier-b-scalar-result "hard_heap_limit" (tier-b-hard-heap-limit db)) t))

      ((string= nm "soft_heap_limit")
       (when value
         (let ((v (pragma-parse-int value nm)))
           (when (> v 0)
             (let ((hard (tier-b-hard-heap-limit db)))
               (set-db-tier-b-setting db "soft_heap_limit"
                                      (if (and (> hard 0) (> v hard)) hard v))))))
       (values (%tier-b-scalar-result "soft_heap_limit" (tier-b-soft-heap-limit db)) t))

      ;; --- Command / maintenance PRAGMAs ---
      ((string= nm "incremental_vacuum")
       (pragma-resolve-schema db schema)
       (when value
         (%tier-b-check-i32 (pragma-parse-int value nm) nm value))
       (values (%tier-b-cmd-result) t))

      ((string= nm "optimize")
       (pragma-resolve-schema db schema)
       (when value
         (%tier-b-parse-int-or-hex value nm))
       (values (make-exec-result :columns '("optimize")
                                 :rows nil
                                 :command-p nil
                                 :tag "PRAGMA")
               t))

      ((string= nm "shrink_memory")
       (values (%tier-b-cmd-result) t))

      ;; --- Refused mutation modes (loud 0A000) ---
      ((string= nm "temp_store_directory")
       (if value
           (if (string= value "")
               (values (%tier-b-cmd-result) t)
               (error 'sql-unsupported-error
                      :message "PRAGMA temp_store_directory is deprecated and non-empty directories are not supported"))
           (values (make-exec-result :columns '("temp_store_directory")
                                     :rows nil
                                     :command-p nil
                                     :tag "PRAGMA")
                   t)))

      ((string= nm "writable_schema")
       (if value
           (let ((s (string-downcase (string-trim-ws value))))
             (cond
               ((member s '("off" "false" "no" "0" "reset") :test #'string=)
                (values (%tier-b-cmd-result) t))
               ((member s '("on" "true" "yes" "1") :test #'string=)
                (error 'sql-unsupported-error
                       :message "PRAGMA writable_schema=ON is not supported"))
               (t
                (error 'sql-runtime-error :code "22023"
                       :message (format nil "invalid value for PRAGMA writable_schema: ~S"
                                        value)))))
           (values (%tier-b-scalar-result "writable_schema" 0) t)))

      (t (values nil nil)))))
