(in-package #:asql.exec)

;;;; ===========================================================================
;;;; FTS3 / FTS4 / fts5vocab / fts4aux / fts3tokenize virtual tables
;;;; (Tier-B slice: tierb-fts34-vocab)
;;;; ===========================================================================
;;;
;;; Reuses the catalog virtual-table registry (DB-FTS-TABLES), table storage
;;; (ASQL-DB-TABLES), tokenizer (FTS5-WORD-CHAR-P / FTS5-TOKENIZE-VALUE), and
;;; index sync helpers (FTS5-REGISTER-TABLE / FTS5-ENSURE-SYNCED /
;;; FTS5-CHECK-OPTION) from fts5.lisp.
;;;
;;; Supported modules:
;;;   fts3, fts4            -- delegates storage/sync/MATCH to FTS5; refuses
;;;                            legacy custom options (compress, uncompress,
;;;                            matchinfo, custom callbacks, etc.) with 0A000.
;;;   fts5vocab(tab, mode)  -- read-only vocab virtual table for row|col|instance
;;;                            with exact SQLite 3.53.1 column schemas.
;;;   fts4aux(tab)          -- read-only FTS4 vocabulary virtual table with
;;;                            exact SQLite 3.53.1 schema (term, col, documents,
;;;                            occurrences).
;;;   fts3tokenize(tok)     -- read-only tokenizer virtual table with schema
;;;                            (input, token, start, end, position); supports
;;;                            simple, unicode61, and ascii; refuses unknown
;;;                            tokenizers with 0A000.
;;;
;;; Exported API for Wave 3 wiring (package #:asql.exec):
;;;   (fts34-module-p mod)
;;;   (exec-create-fts34-table db name module cols ine &optional opts)
;;;   (fts34-vocab-rows db name)
;;;   (fts3tokenize-rows tok input)

;;;; ---------------------------------------------------------------------------
;;;; Per-DB tokenizer side table for fts3/fts4 (survives fts5-sync)
;;;; ---------------------------------------------------------------------------

(defvar *fts34-tokenizers* (make-hash-table :test 'eq)
  "Weak-free side table mapping DB -> (hash catalog-key -> tokenizer-name)
for fts3/fts4 virtual tables, kept outside fts-table-index so FTS5-SYNC never
overwrites the declared tokenizer.")

(defun fts34-key (db name)
  "Canonical lower-case catalog key for virtual table NAME in DB."
  (db-catalog-key db (string-downcase name)))

(defun fts34-set-table-tokenizer (db key tok)
  "Record tokenizer TOK for fts3/fts4 table KEY in DB."
  (let ((tbl (gethash db *fts34-tokenizers*)))
    (unless tbl
      (setq tbl (make-hash-table :test 'equal))
      (setf (gethash db *fts34-tokenizers*) tbl))
    (setf (gethash key tbl) tok)))

(defun fts34-get-table-tokenizer (db key)
  "Return the recorded tokenizer for fts3/fts4 table KEY in DB, defaulting to \"simple\"."
  (let ((tbl (gethash db *fts34-tokenizers*)))
    (or (and tbl (gethash key tbl)) "simple")))

;;;; ---------------------------------------------------------------------------
;;;; Module predicates and argument normalization
;;;; ---------------------------------------------------------------------------

(defun fts34-module-p (mod)
  "True when MOD names one of fts3, fts4, fts5vocab, fts4aux, or fts3tokenize."
  (and (stringp mod)
       (let ((m (string-downcase mod)))
         (or (string= m "fts3")
             (string= m "fts4")
             (string= m "fts5vocab")
             (string= m "fts4aux")
             (string= m "fts3tokenize")))))

(defun fts34-text-module-p (mod)
  "True when MOD names an FTS3 or FTS4 full-text virtual table."
  (and (stringp mod)
       (let ((m (string-downcase mod)))
         (or (string= m "fts3")
             (string= m "fts4")))))

(defun fts34-readonly-module-p (mod)
  "True when MOD names a read-only vocab or tokenizer virtual table."
  (and (stringp mod)
       (let ((m (string-downcase mod)))
         (or (string= m "fts5vocab")
             (string= m "fts4aux")
             (string= m "fts3tokenize")))))

(defun fts34-source-compatible-p (caller-mod src-mod)
  "True when SRC-MOD is a valid source table module for CALLER-MOD, matching
SQLite 3.53.1: fts5vocab accepts only fts5; fts4aux accepts only fts3 or fts4."
  (and (stringp caller-mod)
       (stringp src-mod)
       (let ((c (string-downcase caller-mod))
             (s (string-downcase src-mod)))
         (cond
           ((string= c "fts5vocab") (string= s "fts5"))
           ((string= c "fts4aux") (or (string= s "fts3") (string= s "fts4")))
           (t nil)))))

(defun fts34-strip-quotes (s)
  "Trim ASCII whitespace and strip one matching outer pair of single or double quotes."
  (let* ((trimmed (fts5-trimmed s))
         (len (length trimmed)))
    (if (and (>= len 2)
             (let ((first-ch (char trimmed 0))
                   (last-ch (char trimmed (1- len))))
               (or (and (char= first-ch #\') (char= last-ch #\'))
                   (and (char= first-ch #\") (char= last-ch #\")))))
        (subseq trimmed 1 (1- len))
        trimmed)))

(defun fts34-normalize-tokenizer (tok)
  "Normalize and validate a tokenizer name for fts3/fts4/fts3tokenize.
Accepts simple, unicode61, and ascii; refuses all others with SQLSTATE 0A000."
  (let ((tname (string-downcase (fts34-strip-quotes (or tok "")))))
    (cond
      ((string= tname "simple") "simple")
      ((string= tname "unicode61") "unicode61")
      ((string= tname "ascii") "ascii")
      (t (error 'sql-unsupported-error
                :message (format nil "unknown tokenizer: ~A"
                                 (fts34-strip-quotes (or tok ""))))))))

(defun fts34-vocab-columns (mode)
  "Exact SQLite 3.53.1 column list for fts5vocab(tab, MODE)."
  (cond
    ((string= mode "row") '("term" "doc" "cnt"))
    ((string= mode "col") '("term" "col" "doc" "cnt"))
    ((string= mode "instance") '("term" "doc" "col" "offset"))
    (t (error 'sql-runtime-error :code "22023"
              :message (format nil "fts5vocab: unknown table type: '~A'" mode)))))

(defun fts34-check-option (module key value)
  "Validate one CREATE VIRTUAL TABLE option for fts3 or fts4.
Accepts only tokenize=simple or tokenize=unicode61; refuses legacy custom
options (compress, uncompress, matchinfo, columnsize, ascii, custom SQL
callbacks, and all other options) loudly with SQLSTATE 0A000 naming MODULE."
  (let ((mod (string-downcase (or module "fts3")))
        (k (string-downcase (fts5-trimmed key)))
        (v (string-downcase (fts34-strip-quotes (or value "")))))
    (cond
      ((string= k "tokenize")
       (cond
         ((or (string= v "simple") (string= v "unicode61")) v)
         (t (error 'sql-unsupported-error
                   :message (format nil "~A tokenizer ~A is not supported"
                                    mod (fts34-strip-quotes (or value "")))))))
      (t
       (error 'sql-unsupported-error
              :message (format nil "~A option ~A is not supported" mod k))))))

;;;; ---------------------------------------------------------------------------
;;;; Table installation helpers
;;;; ---------------------------------------------------------------------------

(defun fts34-check-table-target (db name ine)
  "Reject schema-qualified names and duplicate names (honoring IF NOT EXISTS).
Returns T when creation should proceed, or NIL when IF NOT EXISTS is a no-op."
  (when (position #\. name)
    (error 'sql-unsupported-error
           :message "schema-qualified virtual table names are not supported"))
  (let* ((lname (string-downcase name))
         (existing (or (find-table db lname)
                       (gethash lname (db-temp-tables db))
                       (gethash lname (db-main-views db))
                       (gethash lname (db-temp-views db)))))
    (when existing
      (if ine
          (return-from fts34-check-table-target nil)
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name)))))
  t)

(defun fts34-make-colinfos (col-names)
  "Build the vector of untyped COLINFO records matching SQLite 3.53.1 virtual
table PRAGMA table_info output."
  (let ((seen (make-hash-table :test 'equal))
        (infos nil))
    (dolist (c col-names)
      (let ((cn (string-downcase c)))
        (when (nth-value 1 (gethash cn seen))
          (error 'sql-runtime-error :code "42701"
                 :message (format nil "duplicate column name: ~A" cn)))
        (setf (gethash cn seen) t)
        (push (make-colinfo :name cn :type "" :not-null nil :primary-key nil
                            :unique nil :default nil :type-given nil
                            :not-null-declared nil)
              infos)))
    (coerce (nreverse infos) 'vector)))

(defun fts34-install-asql-table (db key col-names)
  "Create the catalog ASQL-TABLE entry for virtual table KEY with COL-NAMES."
  (let ((infos (fts34-make-colinfos col-names)))
    (setf (gethash key (asql-db-tables db))
          (make-asql-table :name key :columns infos :rows nil))))

(defun fts34-lookup-source-fts (db raw-name caller-mod)
  "Resolve RAW-NAME to a compatible source FTS-TABLE record for CALLER-MOD."
  (let* ((clean (string-downcase (fts34-strip-quotes (or raw-name ""))))
         (key (fts34-key db clean))
         (ht (db-fts-tables db))
         (ft (and ht (gethash key ht))))
    (unless (and ft (fts34-source-compatible-p caller-mod (fts-table-module ft)))
      (error 'sql-runtime-error :code "42P01"
             :message (if (string-equal caller-mod "fts5vocab")
                          (format nil "no such fts5 table: ~A" clean)
                          (format nil "no such fts3/fts4 table: ~A" clean))))
    (values key ft)))

;;;; ---------------------------------------------------------------------------
;;;; CREATE VIRTUAL TABLE dispatcher for fts3/fts4/fts5vocab/fts4aux/fts3tokenize
;;;; ---------------------------------------------------------------------------

(defun fts34-create-text-table (db name module cols opts)
  "Create an fts3 or fts4 virtual table delegating storage and sync to FTS5,
and record the declared tokenizer (default \"simple\") in *FTS34-TOKENIZERS*."
  (let ((tok "simple"))
    (dolist (o opts)
      (let ((res (fts34-check-option module (car o) (cdr o))))
        (when (string-equal (fts5-trimmed (car o)) "tokenize")
          (setq tok res))))
    (when (null cols)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "~A virtual table ~A needs at least one column"
                              module name)))
    (let* ((names (mapcar #'string-downcase cols))
           (key (fts34-key db name)))
      (fts34-install-asql-table db key names)
      (fts5-register-table db key module names)
      (fts34-set-table-tokenizer db key tok)
      (db-mark-schema-dirty db)
      (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))))

(defun fts34-create-fts5vocab-table (db name cols opts)
  "Create an fts5vocab(tab, row|col|instance) virtual table."
  (when opts
    (error 'sql-unsupported-error
           :message (format nil "fts5vocab option ~A is not supported"
                            (car (first opts)))))
  (let ((nargs (length cols)))
    (cond
      ((= nargs 3)
       (error 'sql-unsupported-error
              :message "schema-qualified fts5vocab tables are not supported"))
      ((/= nargs 2)
       (error 'sql-runtime-error :code "42601"
              :message "wrong number of vtable arguments"))))
  (let* ((mode (string-downcase (fts34-strip-quotes (second cols))))
         (schema (fts34-vocab-columns mode)))
    (multiple-value-bind (src-key src-ft)
        (fts34-lookup-source-fts db (first cols) "fts5vocab")
      (declare (ignore src-ft))
      (let* ((key (fts34-key db name))
             (ft (make-fts-table :name key
                                 :module "fts5vocab"
                                 :columns (coerce schema 'vector)
                                 :index (list :kind :fts5vocab
                                              :source-table src-key
                                              :mode mode))))
        (fts34-install-asql-table db key schema)
        (setf (gethash key (db-fts-tables db)) ft)
        (db-mark-schema-dirty db)
        (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE")))))

(defun fts34-create-fts4aux-table (db name cols opts)
  "Create an fts4aux(tab) virtual table with schema (term, col, documents, occurrences)."
  (when opts
    (error 'sql-unsupported-error
           :message (format nil "fts4aux option ~A is not supported"
                            (car (first opts)))))
  (unless (= (length cols) 1)
    (error 'sql-runtime-error :code "42601"
           :message "invalid arguments to fts4aux constructor"))
  (multiple-value-bind (src-key src-ft)
      (fts34-lookup-source-fts db (first cols) "fts4aux")
    (declare (ignore src-ft))
    (let* ((schema '("term" "col" "documents" "occurrences"))
           (key (fts34-key db name))
           (ft (make-fts-table :name key
                               :module "fts4aux"
                               :columns (coerce schema 'vector)
                               :index (list :kind :fts4aux
                                            :source-table src-key))))
      (fts34-install-asql-table db key schema)
      (setf (gethash key (db-fts-tables db)) ft)
      (db-mark-schema-dirty db)
      (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))))

(defun fts34-create-fts3tokenize-table (db name cols opts)
  "Create an fts3tokenize([tok]) virtual table with schema (input, token, start, end, position)."
  (when opts
    (error 'sql-unsupported-error
           :message (format nil "fts3tokenize option ~A is not supported"
                            (car (first opts)))))
  (let ((nargs (length cols)))
    (when (> nargs 1)
      (error 'sql-unsupported-error
             :message "fts3tokenize tokenizer arguments are not supported"))
    (let* ((tok (if (zerop nargs)
                    "simple"
                    (fts34-normalize-tokenizer (first cols))))
           (schema '("input" "token" "start" "end" "position"))
           (key (fts34-key db name))
           (ft (make-fts-table :name key
                               :module "fts3tokenize"
                               :columns (coerce schema 'vector)
                               :index (list :kind :fts3tokenize
                                            :tokenizer tok))))
      (fts34-install-asql-table db key schema)
      (setf (gethash key (db-fts-tables db)) ft)
      (db-mark-schema-dirty db)
      (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))))

(defun exec-create-fts34-table (db name module cols ine &optional opts)
  "Execute CREATE VIRTUAL TABLE [IF NOT EXISTS] NAME USING MODULE(COLS...)
for fts3, fts4, fts5vocab, fts4aux, or fts3tokenize."
  (let ((mod (string-downcase (or module ""))))
    (unless (fts34-module-p mod)
      (error 'sql-unsupported-error
             :message (format nil "no such module: ~A" mod)))
    (unless (fts34-check-table-target db name ine)
      (return-from exec-create-fts34-table
        (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE")))
    (cond
      ((fts34-text-module-p mod)
       (fts34-create-text-table db name mod cols opts))
      ((string= mod "fts5vocab")
       (fts34-create-fts5vocab-table db name cols opts))
      ((string= mod "fts4aux")
       (fts34-create-fts4aux-table db name cols opts))
      ((string= mod "fts3tokenize")
       (fts34-create-fts3tokenize-table db name cols opts)))))

;;;; ---------------------------------------------------------------------------
;;;; Live vocabulary row extraction (fts5vocab and fts4aux)
;;;; ---------------------------------------------------------------------------

(defun fts34-tokenize-value (db src-ft value)
  "Tokenize one column VALUE for SRC-FT: fts5 uses FTS5-TOKENIZE-VALUE;
fts3/fts4 use the table's recorded tokenizer via FTS3TOKENIZE-ROWS."
  (cond
    ((or (null value) (sql-null-p value)) nil)
    ((and (vectorp value) (not (stringp value))) nil)
    ((fts34-text-module-p (fts-table-module src-ft))
     (let ((tok (fts34-get-table-tokenizer db (fts-table-name src-ft))))
       (mapcar (lambda (r) (aref r 1))
               (fts3tokenize-rows tok value))))
    (t (fts5-tokenize-value value))))

(defun fts34-collect-vocab (db src-ft)
  "Scan the live rows of SRC-FT (using FTS34-TOKENIZE-VALUE) and return
(values SORTED-TERMS TERM-TOTAL-DOCS TERM-TOTAL-CNTS TERM-COL-STATS TERM-INSTANCES COLNAMES).
  - TERM-TOTAL-DOCS: hash term -> distinct rowid count across all columns
  - TERM-TOTAL-CNTS: hash term -> total token occurrences across all columns
  - TERM-COL-STATS:  hash term -> vector[ncols] of (cons col-docs col-cnts)
  - TERM-INSTANCES:  hash term -> list of (rid col-idx offset) in sorted order"
  (let* ((src-tbl (find-table db (fts-table-name src-ft))))
    (unless src-tbl
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: ~A" (fts-table-name src-ft))))
    (fts5-ensure-synced db src-ft)
    (let* ((rows (asql-table-rows src-tbl))
           (colnames (fts-table-columns src-ft))
           (ncols (length colnames))
           (total-docs (make-hash-table :test 'equal))
           (total-cnts (make-hash-table :test 'equal))
           (col-stats (make-hash-table :test 'equal))
           (instances (make-hash-table :test 'equal))
           (rid 0))
      (dolist (row rows)
        (incf rid)
        (let ((row-seen (make-hash-table :test 'equal)))
          (dotimes (ci ncols)
            (let ((toks (fts34-tokenize-value
                         db src-ft
                         (if (< ci (length row)) (aref row ci) +sql-null+)))
                  (col-seen (make-hash-table :test 'equal))
                  (offset 0))
              (dolist (tk toks)
                ;; Total occurrence count
                (setf (gethash tk total-cnts)
                      (1+ (gethash tk total-cnts 0)))
                ;; Distinct document count across whole row
                (unless (gethash tk row-seen)
                  (setf (gethash tk row-seen) t)
                  (setf (gethash tk total-docs)
                        (1+ (gethash tk total-docs 0))))
                ;; Per-column stats vector
                (let ((vec (gethash tk col-stats)))
                  (unless vec
                    (setq vec (make-array ncols :initial-element nil))
                    (dotimes (k ncols)
                      (setf (aref vec k) (cons 0 0)))
                    (setf (gethash tk col-stats) vec))
                  (let ((cell (aref vec ci)))
                    (incf (cdr cell))
                    (unless (gethash tk col-seen)
                      (setf (gethash tk col-seen) t)
                      (incf (car cell)))))
                ;; Instance record (reversed later for (rid, ci, offset) order)
                (push (list rid ci offset) (gethash tk instances))
                (incf offset))))))
      (let ((terms nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k terms)) total-cnts)
        (setq terms (sort terms #'string<))
        (values terms total-docs total-cnts col-stats instances colnames)))))

(defun fts34-vocab-rows (db name)
  "Compute live rows (as a list of row vectors) for an fts5vocab or fts4aux
virtual table NAME in DB."
  (let* ((key (fts34-key db name))
         (ht (db-fts-tables db))
         (ft (and ht (gethash key ht)))
         (meta (and ft (fts-table-index ft)))
         (kind (and (consp meta) (getf meta :kind)))
         (vmod (if (eq kind :fts4aux) "fts4aux" "fts5vocab")))
    (unless (and ft (or (eq kind :fts5vocab) (eq kind :fts4aux)))
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such vocab virtual table: ~A" name)))
    (let* ((src-key (getf meta :source-table))
           (src-ft (and ht (gethash src-key ht))))
      (unless (and src-ft (fts34-source-compatible-p vmod (fts-table-module src-ft)))
        (error 'sql-runtime-error :code "42P01"
               :message (format nil "no such fts table: ~A" src-key)))
      (multiple-value-bind (terms total-docs total-cnts col-stats instances colnames)
          (fts34-collect-vocab db src-ft)
        (let ((ncols (length colnames))
              (out nil))
          (cond
            ((eq kind :fts4aux)
             (dolist (term terms)
               (push (vector term "*"
                             (gethash term total-docs 0)
                             (gethash term total-cnts 0))
                     out)
               (let ((vec (gethash term col-stats)))
                 (dotimes (ci ncols)
                   (let ((cell (aref vec ci)))
                     (when (> (cdr cell) 0)
                       (push (vector term ci (car cell) (cdr cell)) out)))))))
            ((string= (getf meta :mode) "row")
             (dolist (term terms)
               (push (vector term
                             (gethash term total-docs 0)
                             (gethash term total-cnts 0))
                     out)))
            ((string= (getf meta :mode) "col")
             (dolist (term terms)
               (let ((vec (gethash term col-stats)))
                 (dotimes (ci ncols)
                   (let ((cell (aref vec ci)))
                     (when (> (cdr cell) 0)
                       (push (vector term (aref colnames ci) (car cell) (cdr cell))
                             out)))))))
            ((string= (getf meta :mode) "instance")
             (dolist (term terms)
               (dolist (inst (nreverse (gethash term instances)))
                 (push (vector term (first inst)
                               (aref colnames (second inst))
                               (third inst))
                       out))))
            (t
             (error 'sql-runtime-error :code "22023"
                    :message (format nil "fts5vocab: unknown table type: '~A'"
                                     (getf meta :mode)))))
          (nreverse out))))))

;;;; ---------------------------------------------------------------------------
;;;; fts3tokenize(tok) row extraction
;;;; ---------------------------------------------------------------------------

(defun fts34-char-utf8-len (ch)
  "UTF-8 encoded byte length of one character CH."
  (let ((code (char-code ch)))
    (cond ((< code #x80) 1)
          ((< code #x800) 2)
          ((< code #x10000) 3)
          (t 4))))

(defun fts34-ascii-downcase-char (ch)
  "Lowercase ASCII A-Z only, leaving all other characters unchanged."
  (let ((code (char-code ch)))
    (if (and (>= code 65) (<= code 90))
        (code-char (+ code 32))
        ch)))

(defun fts34-ascii-word-char-p (ch)
  "True when CH is an ASCII letter or decimal digit."
  (let ((code (char-code ch)))
    (and (< code 128) (alphanumericp ch))))

(defun fts34-combining-mark-p (code)
  "True for Unicode combining diacritical marks (U+0300..U+036F)."
  (and (>= code #x0300) (<= code #x036F)))

(defun fts34-unicode61-word-char-p (ch)
  "Unicode61-style word character predicate matching SQLite 3.53.1 for ASCII,
combining diacritics, Latin/Greek letters, and common punctuation/symbol separators."
  (let ((code (char-code ch)))
    (cond
      ((< code 128) (alphanumericp ch))
      ;; Latin-1 controls, symbols, NBSP, middle dot, multiplication/division signs
      ((and (>= code #x80) (<= code #xBF)) nil)
      ((or (= code #xD7) (= code #xF7)) nil)
      ;; General punctuation, currency symbols, arrows, math operators
      ((and (>= code #x2000) (<= code #x206F)) nil)
      ((and (>= code #x20A0) (<= code #x20CF)) nil)
      ((and (>= code #x2190) (<= code #x21FF)) nil)
      ((and (>= code #x2200) (<= code #x22FF)) nil)
      (t t))))

(defun fts34-fold-diacritic-char (ch)
  "Fold ASCII, Latin-1, Central European/Polish, and Greek characters to match
SQLite 3.53.1 unicode61 default remove_diacritics=1."
  (let ((code (char-code ch)))
    (cond
      ;; ASCII A-Z
      ((and (>= code 65) (<= code 90)) (code-char (+ code 32)))
      ;; Latin-1 Supplement diacritics & special letters
      ((or (and (>= code #xC0) (<= code #xC5))
           (and (>= code #xE0) (<= code #xE5))) #\a)
      ((or (= code #xC6) (= code #xE6)) (code-char #xE6))     ; Æ/æ -> æ
      ((or (= code #xC7) (= code #xE7)) #\c)
      ((or (and (>= code #xC8) (<= code #xCB))
           (and (>= code #xE8) (<= code #xEB))) #\e)
      ((or (and (>= code #xCC) (<= code #xCF))
           (and (>= code #xEC) (<= code #xEF))) #\i)
      ((or (= code #xD0) (= code #xF0)) (code-char #xF0))     ; Ð/ð -> ð
      ((or (= code #xD1) (= code #xF1)) #\n)
      ((or (and (>= code #xD2) (<= code #xD6))
           (and (>= code #xF2) (<= code #xF6))) #\o)
      ((or (= code #xD8) (= code #xF8)) (code-char #xF8))     ; Ø/ø -> ø
      ((or (and (>= code #xD9) (<= code #xDC))
           (and (>= code #xF9) (<= code #xFC))) #\u)
      ((or (= code #xDD) (= code #xFD) (= code #xFF)) #\y)
      ((or (= code #xDE) (= code #xFE)) (code-char #xFE))     ; Þ/þ -> þ
      ;; Polish / Central European (Latin Extended-A)
      ((or (= code #x0104) (= code #x0105)) #\a)              ; Ą/ą -> a
      ((or (= code #x0106) (= code #x0107)                    ; Ć/ć -> c
           (= code #x010C) (= code #x010D)) #\c)              ; Č/č -> c
      ((or (= code #x0118) (= code #x0119)) #\e)              ; Ę/ę -> e
      ((or (= code #x0141) (= code #x0142)) (code-char #x0142)) ; Ł/ł -> ł
      ((or (= code #x0143) (= code #x0144)) #\n)              ; Ń/ń -> n
      ((or (= code #x015A) (= code #x015B)                    ; Ś/ś -> s
           (= code #x0160) (= code #x0161)) #\s)              ; Š/š -> s
      ((or (= code #x0179) (= code #x017A)                    ; Ź/ź -> z
           (= code #x017B) (= code #x017C)                    ; Ż/ż -> z
           (= code #x017D) (= code #x017E)) #\z)              ; Ž/ž -> z
      ;; Greek uppercase -> lowercase (U+0391..U+03A1, U+03A3..U+03A9) & final sigma ς -> σ
      ((or (and (>= code #x0391) (<= code #x03A1))
           (and (>= code #x03A3) (<= code #x03A9)))
       (code-char (+ code 32)))
      ((= code #x03C2) (code-char #x03C3))
      (t ch))))

(defun fts34-normalize-token (tok raw)
  "Normalize one raw token substring RAW under tokenizer TOK.
For unicode61, drops combining marks (U+0300..U+036F) and folds diacritics/case."
  (let ((n (length raw)))
    (cond
      ((string= tok "unicode61")
       (with-output-to-string (out)
         (dotimes (i n)
           (let ((ch (char raw i)))
             (unless (fts34-combining-mark-p (char-code ch))
               (write-char (fts34-fold-diacritic-char ch) out))))))
      (t
       (let ((out (make-string n)))
         (dotimes (i n out)
           (setf (char out i) (fts34-ascii-downcase-char (char raw i)))))))))

(defun fts3tokenize-rows (tok input)
  "Tokenize INPUT under tokenizer TOK (simple, unicode61, or ascii).
Returns a list of 5-element vectors: #(input token start-byte end-byte position).
Refuses unknown tokenizers loudly with SQLSTATE 0A000."
  (let ((tname (fts34-normalize-tokenizer tok)))
    (when (or (null input) (sql-null-p input))
      (return-from fts3tokenize-rows nil))
    (let* ((text (if (stringp input) input (sql-to-text input)))
           (n (length text))
           (i 0)
           (byte-pos 0)
           (position 0)
           (out nil))
      (flet ((word-p (ch)
               (cond
                 ((string= tname "ascii") (fts34-ascii-word-char-p ch))
                 ((string= tname "unicode61") (fts34-unicode61-word-char-p ch))
                 (t (fts5-word-char-p ch)))))
        (do ()
            ((>= i n) (nreverse out))
          (let ((ch (char text i)))
            (if (word-p ch)
                (let ((start-char i)
                      (start-byte byte-pos))
                  (incf byte-pos (fts34-char-utf8-len ch))
                  (incf i)
                  (do ()
                      ((or (>= i n) (not (word-p (char text i)))))
                    (incf byte-pos (fts34-char-utf8-len (char text i)))
                    (incf i))
                  (let ((token (fts34-normalize-token
                                tname (subseq text start-char i))))
                    (push (vector text token start-byte byte-pos position) out)
                    (incf position)))
                (progn
                  (incf byte-pos (fts34-char-utf8-len ch))
                  (incf i)))))))))
