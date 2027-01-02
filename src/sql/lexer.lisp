(in-package #:asql.sql)
;;; SQL lexer (M1)
;;;
;;; Tokens are simple structs:
;;;   kind :ident  -> unquoted word, VAL is the lower-cased word
;;;        :qident -> "quoted" / `quoted` / [quoted] identifier, VAL lower-cased
;;;        :int    -> integer value
;;;        :float  -> double-float value
;;;        :str    -> string contents ('it''s' -> it's)
;;;        :blob   -> octet vector (X'deadbeef')
;;;        :param  -> 1-based parameter index ($1) or NIL (?)
;;;        :punct  -> operator / punctuation string
;;;        :eof    -> end of input

(defstruct (token (:constructor make-token (kind val pos)))
  kind
  val
  pos)

(defparameter *sql-keywords*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (w '("select" "from" "where" "group" "by" "having" "order" "asc" "desc"
                 "nulls" "first" "last" "limit" "offset" "as" "on" "join" "inner"
                 "left" "outer" "cross" "right" "full" "natural" "using" "union"
                 "intersect" "except" "distinct" "all" "insert" "into" "values"
                 "update" "set" "delete" "create" "table" "index" "unique" "if" "not"
                 "exists" "primary" "key" "default" "null" "is" "between" "in" "like" "glob"
                 "escape" "case" "when" "then" "else" "end" "cast" "and" "or" "true"
                 "false" "begin" "transaction" "commit" "rollback" "savepoint"
                 "release" "to" "drop" "view" "integer" "text" "real" "blob" "int"
                 "float" "double" "numeric" "varchar" "char" "boolean" "constraint"
                 "check" "references" "collate" "autoincrement"))
      (setf (gethash w h) t))
    h))

(defun keyword-p (word)
  (and (stringp word) (gethash (string-downcase word) *sql-keywords*) t))

(defun kw-p (tok word)
  "True when TOK is the unquoted keyword WORD.
WORD must be lowercase; :ident tokens emitted by the lexer are already lowercased."
  (and (token-p tok)
       (eq (token-kind tok) :ident)
       (let ((v (token-val tok)))
         (or (eq v word) (string= v word)))))

(defun punct-p (tok str)
  "True when TOK is the punctuation token STR."
  (and (token-p tok)
       (eq (token-kind tok) :punct)
       (let ((v (token-val tok)))
         (or (eq v str) (string= v str)))))

(defun eof-p (tok)
  (and (token-p tok) (eq (token-kind tok) :eof)))

(defun ident-token-p (tok)
  "True when TOK can start/continue a name and is not a reserved keyword."
  (and (token-p tok)
       (or (eq (token-kind tok) :qident)
           (and (eq (token-kind tok) :ident)
                (not (gethash (token-val tok) *sql-keywords*))))))

(defun name-token-p (tok)
  "True when TOK is any identifier-shaped token (keywords allowed as names)."
  (and (token-p tok)
       (or (eq (token-kind tok) :ident) (eq (token-kind tok) :qident))))

;;;; ---------------------------------------------------------------------------
;;;; Character classes
;;;; ---------------------------------------------------------------------------

(defun sql-whitespace-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab) (char= ch #\Newline)
      (char= ch #\Return) (char= ch (code-char 12))))

(defun dchar-p (ch)
  "DIGIT-CHAR-P that tolerates NIL (end of input)."
  (and ch (digit-char-p ch)))

(defun ident-start-p (ch)
  (and ch
       (or (alpha-char-p ch) (char= ch #\_) (>= (char-code ch) 128))))

(defun ident-char-p (ch)
  (and ch
       (or (alpha-char-p ch) (digit-char-p ch) (char= ch #\_) (char= ch #\$)
           (>= (char-code ch) 128))))

(defun vec-to-string (v)
  (let ((s (make-string (length v))))
    (replace s v)
    s))

;;;; ---------------------------------------------------------------------------
;;;; Lookup tables (char classes, powers of 10, canonical keywords, punct)
;;;; ---------------------------------------------------------------------------

;; 0=other, 1=ws, 2=lower/_, 3=upper, 4=digit, 5=$, 6=unambiguous single-char punct
(defparameter *char-class-table*
  (let ((tbl (make-array 128 :initial-element 0)))
    (dolist (code '(32 9 10 12 13))
      (setf (svref tbl code) 1))
    (do ((code 97 (1+ code))) ((> code 122))
      (setf (svref tbl code) 2))
    (setf (svref tbl 95) 2)
    (do ((code 65 (1+ code))) ((> code 90))
      (setf (svref tbl code) 3))
    (do ((code 48 (1+ code))) ((> code 57))
      (setf (svref tbl code) 4))
    (setf (svref tbl 36) 5)
    (dolist (ch '(#\( #\) #\, #\; #\+ #\* #\%))
      (setf (svref tbl (char-code ch)) 6))
    tbl))

(defparameter *single-char-lower*
  (let ((tbl (make-array 128 :initial-element nil)))
    (do ((code 97 (1+ code))) ((> code 122))
      (let ((s (string (code-char code))))
        (setf (svref tbl code) s)
        (setf (svref tbl (- code 32)) s)))
    (setf (svref tbl 95) "_")
    tbl))

(defparameter *pow10-table*
  (let ((tbl (make-array 16 :initial-element 1.0d0))
        (acc 1.0d0))
    (dotimes (i 16 tbl)
      (setf (svref tbl i) acc)
      (setq acc (* acc 10.0d0)))))

(defparameter *punct-table*
  (let ((tbl (make-array 128 :initial-element nil)))
    (dolist (p '((#\( . "(") (#\) . ")") (#\, . ",") (#\; . ";") (#\. . ".")
                 (#\* . "*") (#\+ . "+") (#\- . "-") (#\/ . "/") (#\% . "%")
                 (#\= . "=") (#\< . "<") (#\> . ">") (#\& . "&") (#\| . "|")
                 (#\~ . "~")))
      (setf (svref tbl (char-code (car p))) (cdr p)))
    tbl))

(defparameter *infix-cmp-info*    (cons :cmp 40))
(defparameter *infix-add-info*    (cons :add 60))
(defparameter *infix-mul-info*    (cons :mul 70))
(defparameter *infix-concat-info* (cons :concat 80))
(defparameter *infix-arrow-info*  (cons :json-arrow 80))
(defparameter *infix-arrow2-info* (cons :json-arrow2 80))
(defparameter *infix-shift-info*  (cons :shift 55))
(defparameter *infix-cast-info*   (cons :cast-op 98))
(defparameter *infix-pg-regex-info*        (cons :pg-regex 40))
(defparameter *infix-pg-regex-ci-info*     (cons :pg-regex-ci 40))
(defparameter *infix-pg-not-regex-info*    (cons :pg-not-regex 40))
(defparameter *infix-pg-not-regex-ci-info* (cons :pg-not-regex-ci 40))
(defparameter *infix-operator-info*        (cons :operator 40))
(defparameter *infix-jsonb-contains-info*    (cons :jsonb-contains 80))
(defparameter *infix-jsonb-contained-info*   (cons :jsonb-contained 80))
(defparameter *infix-jsonb-exists-info*      (cons :jsonb-exists 80))
(defparameter *infix-jsonb-exists-any-info*  (cons :jsonb-exists-any 80))
(defparameter *infix-jsonb-exists-all-info*  (cons :jsonb-exists-all 80))
(defparameter *infix-json-path-info*         (cons :json-path 80))
(defparameter *infix-json-path-text-info*    (cons :json-path-text 80))
(defparameter *infix-jsonb-delete-path-info* (cons :jsonb-delete-path 80))
(defparameter *infix-jsonb-path-match-info*  (cons :jsonb-path-match 55))
(defparameter *infix-jsonb-path-exists-info* (cons :jsonb-path-exists 55))
(defparameter *infix-array-overlap-info*     (cons :array-overlap 55))
(defparameter *infix-pow-info*               (cons :pow 85))

(defparameter *punct-infix-table*
  (let ((tbl (make-array 128 :initial-element nil)))
    (dolist (ch '(#\= #\< #\>))
      (setf (svref tbl (char-code ch)) *infix-cmp-info*))
    (dolist (ch '(#\+ #\-))
      (setf (svref tbl (char-code ch)) *infix-add-info*))
    (dolist (ch '(#\* #\/ #\%))
      (setf (svref tbl (char-code ch)) *infix-mul-info*))
    tbl))

(defparameter *p-lparen*  (svref *punct-table* (char-code #\()))
(defparameter *p-rparen*  (svref *punct-table* (char-code #\))))
(defparameter *p-comma*   (svref *punct-table* (char-code #\,)))
(defparameter *p-semi*    (svref *punct-table* (char-code #\;)))
(defparameter *p-dot*     (svref *punct-table* (char-code #\.)))
(defparameter *p-star*    (svref *punct-table* (char-code #\*)))
(defparameter *p-plus*    (svref *punct-table* (char-code #\+)))
(defparameter *p-minus*   (svref *punct-table* (char-code #\-)))
(defparameter *p-slash*   (svref *punct-table* (char-code #\/)))
(defparameter *p-pct*     (svref *punct-table* (char-code #\%)))
(defparameter *p-eq*      (svref *punct-table* (char-code #\=)))
(defparameter *p-lt*      (svref *punct-table* (char-code #\<)))
(defparameter *p-gt*      (svref *punct-table* (char-code #\>)))
(defparameter *p-concat*  "||")
(defparameter *p-le*      "<=")
(defparameter *p-ge*      ">=")
(defparameter *p-ne*      "<>")
(defparameter *p-bang-eq* "!=")
(defparameter *p-lshift*  "<<")
(defparameter *p-rshift*  ">>")
(defparameter *p-arrow*   "->")
(defparameter *p-arrow2*  "->>")
(defparameter *p-double-colon* "::")
(defparameter *p-tilde*           (svref *punct-table* (char-code #\~)))
(defparameter *p-tilde-star*      "~*")
(defparameter *p-bang-tilde*      "!~")
(defparameter *p-bang-tilde-star* "!~*")
(defparameter *p-at-gt*           "@>")
(defparameter *p-lt-at*           "<@")
(defparameter *p-qmark*           "?")
(defparameter *p-qmark-pipe*      "?|")
(defparameter *p-qmark-amp*       "?&")
(defparameter *p-hash-gt*         "#>")
(defparameter *p-hash-gt2*        "#>>")
(defparameter *p-hash-minus*      "#-")
(defparameter *p-colon*           ":")
(defparameter *p-at-at*           "@@")
(defparameter *p-at-qmark*        "@?")
(defparameter *p-amp-amp*         "&&")
(defparameter *p-caret*           "^")
(defparameter *p-at*              "@")

;; Canonical keyword entry shared between lexer and parser for O(1) eq dispatch
;; and zero-alloc keyword scanning.
(defstruct (kw-entry
            (:constructor make-kw-entry
                (str sym reserved-p prefix-tag infix-info not-infix-info stmt-tag no-alias-p)))
  str
  sym
  reserved-p
  prefix-tag
  infix-info
  not-infix-info
  stmt-tag
  no-alias-p)

(defparameter *kw-max-len* 18)

(defparameter *infix-or-info*      (cons :or 10))
(defparameter *infix-and-info*     (cons :and 20))
(defparameter *infix-is-info*      (cons :is 40))
(defparameter *infix-in-info*      (cons :in 40))
(defparameter *infix-like-info*    (cons :like 40))
(defparameter *infix-ilike-info*   (cons :ilike 40))
(defparameter *infix-glob-info*    (cons :glob 40))
(defparameter *infix-match-info*   (cons :match 40))
(defparameter *infix-between-info* (cons :between 40))
(defparameter *infix-collate-info* (cons :collate 95))
(defparameter *infix-notnull-info* (cons :notnull 40))
(defparameter *infix-isnull-info*  (cons :isnull 40))

(defparameter *not-infix-in-info*      (cons :not-in 40))
(defparameter *not-infix-like-info*    (cons :not-like 40))
(defparameter *not-infix-ilike-info*   (cons :not-ilike 40))
(defparameter *not-infix-glob-info*    (cons :not-glob 40))
(defparameter *not-infix-between-info* (cons :not-between 40))
(defparameter *not-infix-null-info*    (cons :not-null 40))

(defparameter *kw-extra-words*
  '("returning" "conflict" "partition" "rows" "range" "groups" "row" "current"
    "preceding" "following" "unbounded" "exclude" "no" "others" "ties" "window"
    "over" "filter" "temp" "temporary" "strict" "without" "rowid" "before" "after"
    "instead" "of" "for" "each" "statement" "trigger" "abort" "fail" "ignore"
    "replace" "nothing" "do" "cascade" "restrict" "action" "generated" "always"
    "stored" "virtual" "deferrable" "initially" "deferred" "immediate" "exclusive"
    "foreign" "indexed" "recursive" "materialized" "explain" "query" "plan"
    "vacuum" "reindex" "analyze" "attach" "detach" "database" "show" "reset"
    "session" "local" "add" "column" "rename" "alter" "pragma" "with" "match"
    "notnull" "isnull" "raise" "current_date" "current_time" "current_timestamp"
    "truncate" "grant" "revoke" "merge" "call" "prepare" "execute" "deallocate"
    "copy" "listen" "notify" "bigint" "smallint" "tinyint" "int2" "int4" "int8"
    "bool" "decimal" "character" "clob" "string" "bytea" "unindexed" "using"
    "binary" "nocase" "rtrim" "ilike" "operator"))

(defparameter *kw-canon-map*
  (let ((map (make-hash-table :test 'equal))
        (prefix-overrides '(("not" . :not) ("exists" . :exists) ("case" . :case)
                            ("cast" . :cast) ("raise" . :raise) ("char" . :char)
                            ("null" . :null) ("true" . :true) ("false" . :false)
                            ("natural" . :natural)))
        (infix-map `(("or" . ,*infix-or-info*)
                     ("and" . ,*infix-and-info*)
                     ("is" . ,*infix-is-info*)
                     ("in" . ,*infix-in-info*)
                     ("like" . ,*infix-like-info*)
                     ("ilike" . ,*infix-ilike-info*)
                     ("glob" . ,*infix-glob-info*)
                     ("match" . ,*infix-match-info*)
                     ("between" . ,*infix-between-info*)
                     ("collate" . ,*infix-collate-info*)
                     ("notnull" . ,*infix-notnull-info*)
                     ("isnull" . ,*infix-isnull-info*)
                     ("operator" . ,*infix-operator-info*)
                     ("not" . :not)))
        (not-infix-map `(("in" . ,*not-infix-in-info*)
                         ("like" . ,*not-infix-like-info*)
                         ("ilike" . ,*not-infix-ilike-info*)
                         ("glob" . ,*not-infix-glob-info*)
                         ("between" . ,*not-infix-between-info*)
                         ("null" . ,*not-infix-null-info*)))
        (stmt-map '(("select" . :select) ("with" . :with) ("values" . :values)
                    ("pragma" . :pragma) ("insert" . :insert) ("replace" . :insert)
                    ("update" . :update) ("delete" . :delete) ("create" . :create)
                    ("alter" . :alter) ("drop" . :drop) ("set" . :set)
                    ("show" . :show) ("reset" . :reset) ("explain" . :explain)
                    ("vacuum" . :vacuum) ("reindex" . :reindex) ("analyze" . :analyze)
                    ("attach" . :attach) ("detach" . :detach) ("begin" . :tx)
                    ("commit" . :tx) ("rollback" . :tx) ("savepoint" . :tx)
                    ("release" . :tx)
                    ("truncate" . :unsupported) ("grant" . :unsupported)
                    ("revoke" . :unsupported) ("merge" . :unsupported)
                    ("call" . :unsupported) ("prepare" . :unsupported)
                    ("execute" . :unsupported) ("deallocate" . :unsupported)
                    ("copy" . :unsupported) ("do" . :unsupported)
                    ("listen" . :unsupported) ("notify" . :unsupported)))
        (no-alias '("returning" "conflict"))
        (all-words nil))
    (maphash (lambda (k v)
               (declare (ignore v))
               (push k all-words))
             *sql-keywords*)
    (dolist (w *kw-extra-words*)
      (unless (member w all-words :test #'string=)
        (push w all-words)))
    (dolist (w all-words)
      (let* ((res (and (gethash w *sql-keywords*) t))
             (ptag (let ((p (assoc w prefix-overrides :test #'string=)))
                     (if p (cdr p) (if res :reserved nil))))
             (iinfo (let ((p (assoc w infix-map :test #'string=)))
                      (if p (cdr p) nil)))
             (niinfo (let ((p (assoc w not-infix-map :test #'string=)))
                       (if p (cdr p) nil)))
             (stag (let ((p (assoc w stmt-map :test #'string=)))
                     (if p (cdr p) nil)))
             (noa (and (member w no-alias :test #'string=) t))
             (sym (intern (string-upcase w) :keyword)))
        (setf (gethash w map)
              (make-kw-entry w sym res ptag iinfo niinfo stag noa))))
    map))

;; 2-level table: first-char-code (0..127) -> length-vec (0..*kw-max-len*)
;; Each slot is NIL, a single KW-ENTRY, or a list of KW-ENTRYs.
(defparameter *kw-slice-table*
  (let ((top (make-array 128 :initial-element nil)))
    (maphash (lambda (w entry)
               (declare (ignore w))
               (let* ((s (kw-entry-str entry))
                      (len (length s))
                      (c0 (char-code (char s 0))))
                 (when (and (< c0 128) (<= len *kw-max-len*))
                   (let ((ltbl (svref top c0)))
                     (unless ltbl
                       (setq ltbl (make-array (1+ *kw-max-len*) :initial-element nil))
                       (setf (svref top c0) ltbl))
                     (let ((cur (svref ltbl len)))
                       (cond ((null cur) (setf (svref ltbl len) entry))
                             ((kw-entry-p cur) (setf (svref ltbl len) (list entry cur)))
                             (t (setf (svref ltbl len) (cons entry cur)))))))))
             *kw-canon-map*)
    top))

(defun %kw-slice-match-p (sql start len str)
  (do ((j 1 (1+ j)))
      ((>= j len) t)
    (let ((sc (char-code (char sql (+ start j))))
          (kc (char-code (char str j))))
      (unless (or (= sc kc)
                  (and (>= kc 97) (<= kc 122) (= (logior sc 32) kc)))
        (return nil)))))

(defun %lookup-kw-slice (sql start end c0)
  "Look up SQL[START..END) case-insensitively in *KW-SLICE-TABLE*.
C0 is (CHAR-CODE (CHAR SQL START)). Returns KW-ENTRY or NIL."
  (let ((len (- end start)))
    (when (and (>= len 2) (<= len *kw-max-len*) (< c0 128))
      (let ((lc0 (if (and (>= c0 65) (<= c0 90)) (+ c0 32) c0)))
        (let ((ltbl (svref *kw-slice-table* lc0)))
          (when ltbl
            (let ((slot (svref ltbl len)))
              (when slot
                (if (kw-entry-p slot)
                    (when (%kw-slice-match-p sql start len (kw-entry-str slot))
                      slot)
                    (dolist (e slot nil)
                      (when (%kw-slice-match-p sql start len (kw-entry-str e))
                        (return e))))))))))))

(defun %kw-entry-for (word)
  (gethash word *kw-canon-map*))

(defun %kw-sym-for (word)
  (let ((e (gethash word *kw-canon-map*)))
    (if e (kw-entry-sym e) nil)))

(defun %downcase-slice (sql start end has-upper)
  (let ((len (- end start)))
    (if (= len 1)
        (let ((c0 (char-code (char sql start))))
          (if (and (< c0 128) (svref *single-char-lower* c0))
              (svref *single-char-lower* c0)
              (if has-upper
                  (string (char-downcase (char sql start)))
                  (subseq sql start end))))
        (if (not has-upper)
            (let ((out (make-string len)))
              (dotimes (k len out)
                (setf (char out k) (char sql (+ start k)))))
            (let ((out (make-string len)))
              (dotimes (k len out)
                (let* ((ch (char sql (+ start k)))
                       (code (char-code ch)))
                  (setf (char out k)
                        (cond ((and (>= code 65) (<= code 90)) (code-char (+ code 32)))
                              ((>= code 128) (char-downcase ch))
                              (t ch))))))))))

(defvar *pg-standard-conforming-strings* t
  "When NIL in the PostgreSQL dialect, ordinary single-quoted string literals
interpret backslash escapes like E'...' (standard_conforming_strings = off).
Defaults to T, matching PostgreSQL 17.12.")

(defun %scan-sql-string (sql start n)
  "Scan a single-quoted SQL string starting at the opening quote at START.
Returns (values STRING NEXT-INDEX)."
  (let ((i (1+ start))
        (cstart (1+ start)))
    (loop
      (when (>= i n)
        (error 'sql-syntax-error
               :message (format nil "unterminated string literal (at offset ~D)" i)))
      (when (char= (char sql i) #\')
        (if (and (< (1+ i) n) (char= (char sql (1+ i)) #\'))
            ;; Escaped quote: switch to buffer path preserving prefix.
            (let ((buf (make-array (+ (- i cstart) 16)
                                   :element-type 'character :fill-pointer 0 :adjustable t)))
              (do ((k cstart (1+ k))) ((>= k i))
                (vector-push-extend (char sql k) buf))
              (vector-push-extend #\' buf)
              (incf i 2)
              (loop
                (when (>= i n)
                  (error 'sql-syntax-error
                         :message (format nil "unterminated string literal (at offset ~D)" i)))
                (let ((ch (char sql i)))
                  (if (char= ch #\')
                      (if (and (< (1+ i) n) (char= (char sql (1+ i)) #\'))
                          (progn (vector-push-extend #\' buf) (incf i 2))
                          (return-from %scan-sql-string (values (vec-to-string buf) (1+ i))))
                      (progn (vector-push-extend ch buf) (incf i))))))
            (let* ((slen (- i cstart))
                   (out (make-string slen)))
              (dotimes (k slen)
                (setf (char out k) (char sql (+ cstart k))))
              (return-from %scan-sql-string (values out (1+ i))))))
      (incf i))))

(defun %scan-pg-escape-string (sql start n)
  "Scan a PostgreSQL E'...' escape string starting at the opening quote at START.
Returns (values STRING NEXT-INDEX)."
  (let ((i (1+ start))
        (buf (make-array 16 :element-type 'character :fill-pointer 0 :adjustable t)))
    (loop
      (when (>= i n)
        (error 'sql-syntax-error
               :message (format nil "unterminated string literal (at offset ~D)" i)))
      (let ((ch (char sql i)))
        (cond
          ((char= ch #\\)
           (incf i)
           (when (>= i n)
             (error 'sql-syntax-error
                    :message (format nil "unterminated string literal (at offset ~D)" i)))
           (let ((ec (char sql i)))
             (cond
               ((char= ec #\x)
                ;; Hex escape: \xH or \xHH (1-2 hex digits; lowercase \x only per PostgreSQL)
                (incf i)
                (let ((val 0) (ndig 0))
                  (loop while (and (< i n) (< ndig 2)) do
                    (let ((d (digit-char-p (char sql i) 16)))
                      (if d
                          (progn
                            (setq val (+ (* val 16) d))
                            (incf ndig)
                            (incf i))
                          (return))))
                  (when (= ndig 0)
                    (error 'sql-syntax-error
                           :message (format nil "invalid hexadecimal escape sequence (at offset ~D)" i)))
                  (vector-push-extend (code-char val) buf)))
               ((or (char= ec #\u) (char= ec #\U))
                ;; Unicode escape: \uXXXX (4 hex digits) or \UXXXXXXXX (8 hex digits)
                (labels ((read-hex-cp (ndig)
                           (let ((val 0) (got 0))
                             (loop while (and (< i n) (< got ndig)) do
                               (let* ((ch (char sql i))
                                      (code (char-code ch))
                                      (d (cond
                                           ((and (>= code (char-code #\0)) (<= code (char-code #\9)))
                                            (- code (char-code #\0)))
                                           ((and (>= code (char-code #\a)) (<= code (char-code #\f)))
                                            (+ 10 (- code (char-code #\a))))
                                           ((and (>= code (char-code #\A)) (<= code (char-code #\F)))
                                            (+ 10 (- code (char-code #\A))))
                                           (t nil))))
                                 (if d
                                     (progn
                                       (setq val (+ (* val 16) d))
                                       (incf got)
                                       (incf i))
                                     (return))))
                             (when (< got ndig)
                               (error 'sql-syntax-error :code "22025"
                                      :message "invalid Unicode escape"))
                             val)))
                  (incf i)
                  (let ((cp (read-hex-cp (if (char= ec #\u) 4 8))))
                    (cond
                      ((= cp 0)
                       (error 'sql-syntax-error :code "22021"
                              :message "invalid Unicode escape value"))
                      ((> cp #x10FFFF)
                       (error 'sql-syntax-error :code "42601"
                              :message "invalid Unicode escape value"))
                      ((and (>= cp #xD800) (<= cp #xDBFF))
                       ;; High surrogate must be followed immediately by a low surrogate.
                       (if (and (< (+ i 1) n)
                                (char= (char sql i) #\\)
                                (let ((ec2 (char sql (1+ i))))
                                  (or (char= ec2 #\u) (char= ec2 #\U))))
                           (let ((ec2 (char sql (1+ i))))
                             (incf i 2)
                             (let ((lo (read-hex-cp (if (char= ec2 #\u) 4 8))))
                               (unless (and (>= lo #xDC00) (<= lo #xDFFF))
                                 (error 'sql-syntax-error :code "42601"
                                        :message "invalid Unicode surrogate pair"))
                               (vector-push-extend
                                (code-char (+ #x10000
                                              (ash (- cp #xD800) 10)
                                              (- lo #xDC00)))
                                buf)))
                           (error 'sql-syntax-error :code "42601"
                                  :message "invalid Unicode surrogate pair")))
                      ((and (>= cp #xDC00) (<= cp #xDFFF))
                       (error 'sql-syntax-error :code "42601"
                              :message "invalid Unicode surrogate pair"))
                      (t
                       (vector-push-extend (code-char cp) buf))))))
               ((and (char>= ec #\0) (char<= ec #\7))
                ;; Octal escape: \OOO (1-3 octal digits)
                (let ((val 0) (ndig 0))
                  (loop while (and (< i n) (< ndig 3)) do
                    (let ((d (digit-char-p (char sql i) 8)))
                      (if d
                          (progn
                            (setq val (+ (* val 8) d))
                            (incf ndig)
                            (incf i))
                          (return))))
                  (vector-push-extend (code-char (logand val #xff)) buf)))
               (t
                (vector-push-extend
                 (case ec
                   (#\n #\Newline)
                   (#\t #\Tab)
                   (#\r #\Return)
                   (#\\ #\\)
                   (#\' #\')
                   (#\b (code-char 8))
                   (#\f (code-char 12))
                   (t ec))
                 buf)
                (incf i)))))
          ((char= ch #\')
           (if (and (< (1+ i) n) (char= (char sql (1+ i)) #\'))
               (progn (vector-push-extend #\' buf) (incf i 2))
               (return-from %scan-pg-escape-string (values (vec-to-string buf) (1+ i)))))
          (t
           (vector-push-extend ch buf)
           (incf i)))))))

(defun %dollar-tag-start-p (ch)
  "True when CH can start a PostgreSQL dollar-quote tag ([A-Za-z_\\x80-\\xff])."
  (let ((code (char-code ch)))
    (or (and (>= code 65) (<= code 90))
        (and (>= code 97) (<= code 122))
        (= code 95)
        (>= code 128))))

(defun %dollar-tag-cont-p (ch)
  "True when CH can continue a PostgreSQL dollar-quote tag ([A-Za-z0-9_\\x80-\\xff])."
  (let ((code (char-code ch)))
    (or (and (>= code 65) (<= code 90))
        (and (>= code 97) (<= code 122))
        (and (>= code 48) (<= code 57))
        (= code 95)
        (>= code 128))))

(defun %match-dollar-tag-end (sql start n)
  "If SQL[START..] begins a PostgreSQL dollar-quote delimiter ($$ or $tag$),
return the index of the closing '$' of the opening delimiter; otherwise NIL."
  (let ((i (1+ start)))
    (when (< i n)
      (let ((c1 (char sql i)))
        (cond
          ((char= c1 #\$) i)
          ((%dollar-tag-start-p c1)
           (incf i)
           (loop while (and (< i n) (%dollar-tag-cont-p (char sql i)))
                 do (incf i))
           (when (and (< i n) (char= (char sql i) #\$))
             i))
          (t nil))))))

(defun %scan-dollar-string (sql start delim-end n)
  "Scan a PostgreSQL $$...$$ or $tag$...$tag$ dollar-quoted string starting at
START whose opening delimiter ends at DELIM-END. Returns (values STRING NEXT-INDEX)."
  (let* ((tag-start (1+ start))
         (tag-len (- delim-end tag-start))
         (cstart (1+ delim-end))
         (i cstart)
         (close-extra (1+ tag-len)))
    (if (= tag-len 0)
        (loop while (< (1+ i) n) do
          (when (and (char= (char sql i) #\$)
                     (char= (char sql (1+ i)) #\$))
            (return-from %scan-dollar-string (values (subseq sql cstart i) (+ i 2))))
          (incf i))
        (loop while (< (+ i close-extra) n) do
          (when (and (char= (char sql i) #\$)
                     (char= (char sql (+ i close-extra)) #\$)
                     (string= sql sql :start1 (1+ i) :end1 (+ i close-extra)
                                      :start2 tag-start :end2 delim-end))
            (return-from %scan-dollar-string
              (values (subseq sql cstart i) (+ i close-extra 1))))
          (incf i)))
    (error 'sql-syntax-error
           :message (format nil "unterminated dollar-quoted string literal (at offset ~D)" start))))

(defun %scan-delimited-ident (sql start n close doubling)
  "Scan a quoted identifier starting at START. Returns (values LOWER-STRING NEXT-INDEX)."
  (let ((i (1+ start))
        (cstart (1+ start))
        (has-upper nil))
    (loop
      (when (>= i n)
        (error 'sql-syntax-error
               :message (format nil "unterminated quoted identifier (at offset ~D)" i)))
      (let* ((ch (char sql i))
             (code (char-code ch)))
        (cond
          ((char= ch close)
           (if (and doubling (< (1+ i) n) (char= (char sql (1+ i)) close))
               (let ((buf (make-array (+ (- i cstart) 16)
                                      :element-type 'character :fill-pointer 0 :adjustable t)))
                 (do ((k cstart (1+ k))) ((>= k i))
                   (vector-push-extend (char sql k) buf))
                 (vector-push-extend close buf)
                 (incf i 2)
                 (loop
                   (when (>= i n)
                     (error 'sql-syntax-error
                            :message (format nil "unterminated quoted identifier (at offset ~D)" i)))
                   (let ((c2 (char sql i)))
                     (if (char= c2 close)
                         (if (and (< (1+ i) n) (char= (char sql (1+ i)) close))
                             (progn (vector-push-extend close buf) (incf i 2))
                             (return-from %scan-delimited-ident
                               (values (string-downcase (vec-to-string buf)) (1+ i))))
                         (progn (vector-push-extend c2 buf) (incf i))))))
               (return-from %scan-delimited-ident
                 (values (%downcase-slice sql cstart i has-upper) (1+ i)))))
          (t
           (when (or (and (>= code 65) (<= code 90)) (>= code 128))
             (setq has-upper t))
           (incf i)))))))

(defun %grow-vec (buf len)
  (let* ((ncap (* (length buf) 2))
         (nbuf (make-array ncap)))
    (replace nbuf buf :end1 len :end2 len)
    nbuf))

(defun %parse-float-fallback (sql start i)
  (let ((text (subseq sql start i)))
    (let ((*read-default-float-format* 'double-float))
      (handler-case (float (read-from-string text) 1.0d0)
        (error ()
          (error 'sql-syntax-error
                 :message (format nil "malformed numeric literal ~A (at offset ~D)" text start)))))))

;;;; ---------------------------------------------------------------------------
;;;; Reusable parallel-array token stream (zero token-struct alloc for parser)
;;;; ---------------------------------------------------------------------------

(defstruct tokstream
  (kinds (make-array 64))
  (vals  (make-array 64))
  (poss  (make-array 64))
  (kws   (make-array 64))
  (len   0)
  (pos   0)
  (sql   ""))

(defvar *tokstream-pool*
  (let ((p (make-array 4)))
    (dotimes (i 4 p)
      (setf (svref p i) (make-tokstream)))))

(defvar *tokstream-depth* 0)

(defun %grow-tokstream (ts len)
  (setf (tokstream-kinds ts) (%grow-vec (tokstream-kinds ts) len)
        (tokstream-vals ts)  (%grow-vec (tokstream-vals ts) len)
        (tokstream-poss ts)  (%grow-vec (tokstream-poss ts) len)
        (tokstream-kws ts)   (%grow-vec (tokstream-kws ts) len)))

(defun tokenize-into-stream (sql ts)
  "Lex SQL into reusable parallel arrays of TOKSTREAM TS.
Returns TS with LEN/POS/SQL initialized."
  (check-type sql string)
  (let* ((i 0)
         (n (length sql))
         (ctbl *char-class-table*)
         (ptbl *punct-table*)
         (pitbl *punct-infix-table*)
         (p10 *pow10-table*)
         (schar1 *single-char-lower*)
         (kinds (tokstream-kinds ts))
         (vals  (tokstream-vals ts))
         (poss  (tokstream-poss ts))
         (kws   (tokstream-kws ts))
         (cap (length kinds))
         (len 0))
    (macrolet ((emit (k v p kw)
                 `(progn
                    (when (= len cap)
                      (%grow-tokstream ts len)
                      (setq kinds (tokstream-kinds ts)
                            vals  (tokstream-vals ts)
                            poss  (tokstream-poss ts)
                            kws   (tokstream-kws ts)
                            cap   (length kinds)))
                    (setf (svref kinds len) ,k
                          (svref vals len) ,v
                          (svref poss len) ,p
                          (svref kws len) ,kw)
                    (incf len))))
      (loop while (< i n) do
        (let* ((c (char sql i))
               (code (char-code c))
               (cls (if (< code 128) (svref ctbl code) 3)))
          (cond
            ;; Whitespace (cls=1)
            ((= cls 1)
             (incf i))
            ;; Unambiguous single-char punctuation (cls=6)
            ((= cls 6)
             (incf i)
             (emit :punct (svref ptbl code) i (svref pitbl code)))
            ;; Identifiers / keywords (cls=2 lower/_, cls=3 upper/non-ascii)
            ((or (= cls 2) (= cls 3))
             (let ((start i)
                   (has-upper (= cls 3)))
               (incf i)
               (loop while (< i n) do
                 (let* ((k (char-code (char sql i)))
                        (kcls (if (< k 128) (svref ctbl k) 3)))
                   (if (and (>= kcls 2) (<= kcls 5))
                       (progn
                         (when (= kcls 3) (setq has-upper t))
                         (incf i))
                       (return))))
               (cond
                 ((and (= (- i start) 1)
                       (or (= code 120) (= code 88))
                       (< i n)
                       (char= (char sql i) #\'))
                  ;; blob literal X'deadbeef'
                  (multiple-value-bind (s next) (%scan-sql-string sql i n)
                    (setq i next)
                    (emit :blob (hex-to-bytes s) i nil)))
                 ((and (postgres-dialect-p)
                       (= (- i start) 1)
                       (or (= code 101) (= code 69))
                       (< i n)
                       (char= (char sql i) #\'))
                  ;; PG escape string literal E'...'
                  (multiple-value-bind (s next) (%scan-pg-escape-string sql i n)
                    (setq i next)
                    (emit :str s i nil)))
                 (t
                  (let ((wlen (- i start)))
                    (if (= wlen 1)
                        (let ((s1 (and (< code 128) (svref schar1 code))))
                          (emit :ident
                                (or s1 (%downcase-slice sql start i has-upper))
                                i nil))
                        (let ((ke (%lookup-kw-slice sql start i code)))
                          (if ke
                              (emit :ident (kw-entry-str ke) i ke)
                              (emit :ident (%downcase-slice sql start i has-upper) i nil)))))))))
            ;; Numbers (cls=4 digit, or '.' followed by digit)
            ((or (= cls 4)
                 (and (= code 46) (< (1+ i) n)
                      (let ((c1 (char-code (char sql (1+ i)))))
                        (and (>= c1 48) (<= c1 57)))))
             (let ((start i))
               (if (and (= code 48) (< (1+ i) n)
                        (let ((c1 (char-code (char sql (1+ i))))) (or (= c1 120) (= c1 88))))
                   (progn
                     (incf i 2)
                     (let ((hs i))
                       (loop while (and (< i n) (digit-char-p (char sql i) 16)) do (incf i))
                       (when (= hs i)
                         (error 'sql-syntax-error
                                :message (format nil "malformed hexadecimal literal (at offset ~D)" i)))
                       (emit :int (parse-integer (subseq sql hs i) :radix 16) i nil)))
                   (let ((is-float nil)
                         (has-exp nil)
                         (acc 0)
                         (ndig 0)
                         (frac-len 0))
                     (loop while (< i n) do
                       (let ((k (char-code (char sql i))))
                         (if (and (>= k 48) (<= k 57))
                             (progn
                               (when (< ndig 15)
                                 (setq acc (+ (* acc 10) (- k 48))))
                               (incf ndig)
                               (incf i))
                             (return))))
                     (when (and (< i n) (char= (char sql i) #\.))
                       (setq is-float t)
                       (incf i)
                       (loop while (< i n) do
                         (let ((k (char-code (char sql i))))
                           (if (and (>= k 48) (<= k 57))
                               (progn
                                 (when (< ndig 15)
                                   (setq acc (+ (* acc 10) (- k 48)))
                                   (incf frac-len))
                                 (incf ndig)
                                 (incf i))
                               (return)))))
                     (when (and (< i n) (let ((ch (char sql i))) (or (char= ch #\e) (char= ch #\E))))
                       (let ((save i))
                         (incf i)
                         (when (and (< i n) (let ((ch (char sql i))) (or (char= ch #\+) (char= ch #\-))))
                           (incf i))
                         (if (and (< i n) (let ((k (char-code (char sql i)))) (and (>= k 48) (<= k 57))))
                             (progn
                               (setq is-float t has-exp t)
                               (loop while (and (< i n)
                                                (let ((k (char-code (char sql i))))
                                                  (and (>= k 48) (<= k 57))))
                                     do (incf i)))
                             (setq i save))))
                     (cond
                       ((and is-float (not has-exp) (<= ndig 15))
                        (emit :float
                              (if (= frac-len 0)
                                  (float acc 1.0d0)
                                  (/ (float acc 1.0d0) (svref p10 frac-len)))
                              i nil))
                       (is-float
                        (emit :float (%parse-float-fallback sql start i) i nil))
                       ((<= ndig 15)
                        (emit :int acc i nil))
                       (t
                        (emit :int (parse-integer (subseq sql start i)) i nil)))))))
            ;; Single-quoted string (fast inline scan for unescaped strings;
            ;; PG standard_conforming_strings = off interprets backslash escapes)
            ((= code 39)
             (if (and (postgres-dialect-p) (not *pg-standard-conforming-strings*))
                 (multiple-value-bind (s next) (%scan-pg-escape-string sql i n)
                   (setq i next)
                   (emit :str s i nil))
                 (let ((cstart (1+ i))
                       (j (1+ i)))
                   (loop
                     (when (>= j n)
                       (error 'sql-syntax-error
                              :message (format nil "unterminated string literal (at offset ~D)" j)))
                     (when (char= (char sql j) #\')
                       (if (and (< (1+ j) n) (char= (char sql (1+ j)) #\'))
                           (multiple-value-bind (s next) (%scan-sql-string sql i n)
                             (setq i next)
                             (emit :str s i nil)
                             (return))
                           (let* ((slen (- j cstart))
                                  (out (make-string slen)))
                             (dotimes (k slen)
                               (setf (char out k) (char sql (+ cstart k))))
                             (setq i (1+ j))
                             (emit :str out i nil)
                             (return))))
                     (incf j)))))
            ;; Quoted identifiers
            ((= code 34)
             (multiple-value-bind (s next) (%scan-delimited-ident sql i n #\" t)
               (setq i next)
               (emit :qident s i nil)))
            ((= code 96)
             (multiple-value-bind (s next) (%scan-delimited-ident sql i n #\` t)
               (setq i next)
               (emit :qident s i nil)))
            ((= code 91)
             (if (postgres-dialect-p)
                 (progn (incf i) (emit :punct "[" i nil))
                 (multiple-value-bind (s next) (%scan-delimited-ident sql i n #\] nil)
                   (setq i next)
                   (emit :qident s i nil))))
            ((and (= code 93) (postgres-dialect-p))
             (incf i)
             (emit :punct "]" i nil))
            ;; PG dollar-quoted string $$...$$ or $tag$...$tag$
            ((and (= cls 5)
                  (postgres-dialect-p)
                  (let ((delim-end (%match-dollar-tag-end sql i n)))
                    (when delim-end
                      (multiple-value-bind (s next)
                          (%scan-dollar-string sql i delim-end n)
                        (setq i next)
                        (emit :str s i nil))
                      t))))
            ;; Parameters (? in SQLite; ?, ?|, ?& JSONB operators in PG)
            ((= code 63)
             (if (postgres-dialect-p)
                 (let ((c1 (and (< (1+ i) n) (char sql (1+ i)))))
                   (cond
                     ((and c1 (char= c1 #\|))
                      (incf i 2)
                      (emit :punct *p-qmark-pipe* i *infix-jsonb-exists-any-info*))
                     ((and c1 (char= c1 #\&))
                      (incf i 2)
                      (emit :punct *p-qmark-amp* i *infix-jsonb-exists-all-info*))
                     (t
                      (incf i)
                      (emit :punct *p-qmark* i *infix-jsonb-exists-info*))))
                 (progn
                   (incf i)
                   (emit :param nil i nil))))
            ((and (= cls 5) (< (1+ i) n)
                  (let ((c1 (char-code (char sql (1+ i))))) (and (>= c1 48) (<= c1 57))))
             (let ((acc 0)
                   (ndig 0))
               (incf i)
               (let ((ds i))
                 (loop while (< i n) do
                   (let ((k (char-code (char sql i))))
                     (if (and (>= k 48) (<= k 57))
                         (progn
                           (when (< ndig 15) (setq acc (+ (* acc 10) (- k 48))))
                           (incf ndig)
                           (incf i))
                         (return))))
                 (emit :param (if (<= ndig 15) acc (parse-integer (subseq sql ds i))) i nil))))
            ;; -- line comment
            ((and (= code 45) (< (1+ i) n) (char= (char sql (1+ i)) #\-))
             (incf i 2)
             (loop while (and (< i n) (not (char= (char sql i) #\Newline))) do (incf i)))
            ;; /* block comment */
            ((and (= code 47) (< (1+ i) n) (char= (char sql (1+ i)) #\*))
             (let ((start i))
               (incf i 2)
               (loop
                 (when (>= i n)
                   (error 'sql-syntax-error
                          :message (format nil "unterminated block comment (at offset ~D)" start)))
                 (if (and (char= (char sql i) #\*) (< (1+ i) n) (char= (char sql (1+ i)) #\/))
                     (progn (incf i 2) (return))
                     (incf i)))))
            ;; Two-character operators and single-character punctuation (zero alloc!)
            (t
             (let ((two nil)
                   (two-inf nil))
               (when (< (1+ i) n)
                 (let ((c1 (char sql (1+ i))))
                   (cond
                     ((and (= code 124) (char= c1 #\|)) (setq two *p-concat* two-inf *infix-concat-info*))
                     ((and (= code 60)  (char= c1 #\=)) (setq two *p-le* two-inf *infix-cmp-info*))
                     ((and (= code 62)  (char= c1 #\=)) (setq two *p-ge* two-inf *infix-cmp-info*))
                     ((and (= code 60)  (char= c1 #\>)) (setq two *p-ne* two-inf *infix-cmp-info*))
                     ((and (= code 33)  (char= c1 #\=)) (setq two *p-bang-eq* two-inf *infix-cmp-info*))
                     ((and (= code 61)  (char= c1 #\=)) (setq two *p-eq* two-inf *infix-cmp-info*))
                     ((and (= code 60)  (char= c1 #\<)) (setq two *p-lshift* two-inf *infix-shift-info*))
                     ((and (= code 62)  (char= c1 #\>)) (setq two *p-rshift* two-inf *infix-shift-info*))
                     ((and (= code 58)  (char= c1 #\:) (postgres-dialect-p))
                      (setq two *p-double-colon* two-inf *infix-cast-info*))
                     ((and (= code 60)  (char= c1 #\@) (postgres-dialect-p))
                      (setq two *p-lt-at* two-inf *infix-jsonb-contained-info*))
                     ((and (= code 64)  (char= c1 #\>) (postgres-dialect-p))
                      (setq two *p-at-gt* two-inf *infix-jsonb-contains-info*))
                     ((and (= code 64)  (char= c1 #\@) (postgres-dialect-p))
                      (setq two *p-at-at* two-inf *infix-jsonb-path-match-info*))
                     ((and (= code 64)  (char= c1 #\?) (postgres-dialect-p))
                      (setq two *p-at-qmark* two-inf *infix-jsonb-path-exists-info*))
                     ((and (= code 38)  (char= c1 #\&) (postgres-dialect-p))
                      (setq two *p-amp-amp* two-inf *infix-array-overlap-info*))
                     ((and (= code 35)  (char= c1 #\-) (postgres-dialect-p))
                      (setq two *p-hash-minus* two-inf *infix-jsonb-delete-path-info*))
                     ((and (= code 35)  (char= c1 #\>) (postgres-dialect-p))
                      (if (and (< (+ i 2) n) (char= (char sql (+ i 2)) #\>))
                          (progn
                            (incf i 3)
                            (emit :punct *p-hash-gt2* i *infix-json-path-text-info*)
                            (setq two :emitted3))
                          (setq two *p-hash-gt* two-inf *infix-json-path-info*)))
                     ((and (= code 126) (char= c1 #\*) (postgres-dialect-p))
                      (setq two *p-tilde-star* two-inf *infix-pg-regex-ci-info*))
                     ((and (= code 33)  (char= c1 #\~) (postgres-dialect-p))
                      (if (and (< (+ i 2) n) (char= (char sql (+ i 2)) #\*))
                          (progn
                            (incf i 3)
                            (emit :punct *p-bang-tilde-star* i *infix-pg-not-regex-ci-info*)
                            (setq two :emitted3))
                          (setq two *p-bang-tilde* two-inf *infix-pg-not-regex-info*)))
                     ((and (= code 45)  (char= c1 #\>))
                      (if (and (< (+ i 2) n) (char= (char sql (+ i 2)) #\>))
                          (progn
                            (incf i 3)
                            (emit :punct *p-arrow2* i *infix-arrow2-info*)
                            (setq two :emitted3))
                          (setq two *p-arrow* two-inf *infix-arrow-info*))))))
               (cond
                 ((eq two :emitted3) nil)
                 (two
                  (incf i 2)
                  (emit :punct two i two-inf))
                 ((and (= code 58) (postgres-dialect-p))
                  (incf i)
                  (emit :punct *p-colon* i nil))
                 ((and (= code 94) (postgres-dialect-p))
                  (incf i)
                  (emit :punct *p-caret* i *infix-pow-info*))
                 ((and (= code 64) (postgres-dialect-p))
                  (incf i)
                  (emit :punct *p-at* i nil))
                 ((and (= code 126) (postgres-dialect-p))
                  (incf i)
                  (emit :punct *p-tilde* i *infix-pg-regex-info*))
                 ((and (< code 128) (svref ptbl code))
                  (incf i)
                  (emit :punct (svref ptbl code) i (svref pitbl code)))
                 (t
                  (error 'sql-syntax-error
                         :message (format nil "unexpected character ~S (at offset ~D)" c i)))))))))
      (emit :eof nil n nil)
      (setf (tokstream-len ts) len
            (tokstream-pos ts) 0
            (tokstream-sql ts) sql)
      ts)))

(defun tokenize-vec (sql)
  "Lex SQL into a fresh simple-vector of TOKEN structs terminated by a :eof token."
  (let* ((d *tokstream-depth*)
         (ts (if (< d 4) (svref *tokstream-pool* d) (make-tokstream))))
    (let ((*tokstream-depth* (1+ d)))
      (tokenize-into-stream sql ts)
      (let* ((len (tokstream-len ts))
             (kinds (tokstream-kinds ts))
             (vals (tokstream-vals ts))
             (poss (tokstream-poss ts))
             (out (make-array len)))
        (dotimes (k len out)
          (setf (svref out k)
                (make-token (svref kinds k) (svref vals k) (svref poss k))))))))

(defun tokenize (sql)
  "Lex SQL into a list of TOKEN structs terminated by a :eof token."
  (let* ((d *tokstream-depth*)
         (ts (if (< d 4) (svref *tokstream-pool* d) (make-tokstream))))
    (let ((*tokstream-depth* (1+ d)))
      (tokenize-into-stream sql ts)
      (let ((kinds (tokstream-kinds ts))
            (vals (tokstream-vals ts))
            (poss (tokstream-poss ts))
            (out nil))
        (do ((k (1- (tokstream-len ts)) (1- k)))
            ((< k 0) out)
          (push (make-token (svref kinds k) (svref vals k) (svref poss k)) out))))))
