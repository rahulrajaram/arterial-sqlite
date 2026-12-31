(in-package #:asql.sql)
;;; SQL recursive-descent + precedence-climbing parser (M1)
;;;
;;; Written in a plain, portable style (DO/DOLIST only) to stay safe on
;;; Arterial as well as SBCL.

(defvar *tokens* nil "Current token vector.")
(defvar *tpos* 0 "Index of the current token.")
(defvar *sql-text* "" "Text of the SQL string currently being parsed.")
(defvar *index-key-context* nil
  "T while parsing the key list of CREATE INDEX (see PARSE-PREFIX).")
(defvar *trigger-parse-depth* nil
  "T while parsing the body statements of CREATE TRIGGER: RAISE() is only
legal inside a trigger program.")

(defmacro with-tokens ((sql) &body body)
  `(let* ((*tokens* (tokenize-vec ,sql))
          (*tpos* 0)
          (*sql-text* (if (stringp ,sql) ,sql "")))
     ,@body))

(defun token-span-text (start-idx)
  "Source text of the tokens from START-IDX through the last consumed token.
Used to derive SQLite-style output column names for unnamed expressions such
as `RETURNING a + 1' (the column is named after the expression's own text)."
  (let* ((end-idx (1- *tpos*))
         (st (if (> start-idx 0) (token-pos (aref *tokens* (1- start-idx))) 0))
         (en (if (>= end-idx 0) (token-pos (aref *tokens* end-idx)) 0))
         (text *sql-text*))
    (if (and (stringp text) (<= 0 st en) (<= en (length text)))
        (string-trim '(#\Space #\Tab #\Newline #\Return)
                     (subseq text st en))
        "")))

(defun token-span-full-text (start-idx)
  "Source text of the tokens from START-IDX through the last consumed token,
including the characters of the final token itself.  Used to echo a declared
DEFAULT verbatim (e.g. `0', `'x'', `CURRENT_TIMESTAMP') and a column's declared
type name.  The lexer records each token's END offset, so the span starts at
the end of the token preceding START-IDX and ends at the end of the last token
consumed (*TPOS* - 1)."
  (let* ((st (if (> start-idx 0) (token-pos (aref *tokens* (1- start-idx))) 0))
         (end-idx (1- *tpos*))
         (en (if (>= end-idx 0) (token-pos (aref *tokens* end-idx)) 0))
         (text *sql-text*))
    (if (and (stringp text) (<= 0 st en) (<= en (length text)))
        (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq text st en))
        "")))

(defun peek (&optional (k 0))
  "The token K positions ahead (clamped to the trailing :eof token)."
  (let ((idx (+ *tpos* k))
        (n (length *tokens*)))
    (if (< idx n) (aref *tokens* idx) (aref *tokens* (1- n)))))

(defun next-tok ()
  (let ((tok (peek)))
    (when (< *tpos* (1- (length *tokens*))) (incf *tpos*))
    tok))

(defun syntax-err (fmt &rest args)
  (let ((near (if (eof-p (peek)) "end of input" (token-val (peek)))))
    (error 'sql-syntax-error
           :message (format nil "~? (near ~S)" fmt args near))))

(defun unsupported (fmt &rest args)
  (error 'sql-unsupported-error :message (apply #'format nil fmt args)))

(defun accept-kw (word)
  (if (kw-p (peek) word) (progn (next-tok) t) nil))

(defun expect-kw (word)
  (unless (accept-kw word) (syntax-err "expected ~A" (string-upcase word))))

(defun accept-punct (str)
  (if (punct-p (peek) str) (progn (next-tok) t) nil))

(defun expect-punct (str)
  (unless (accept-punct str) (syntax-err "expected \"~A\"" str)))

(defun parse-name (&optional (what "identifier"))
  "Any identifier-shaped token (keywords are accepted as names)."
  (let ((tok (peek)))
    (if (name-token-p tok)
        (progn (next-tok) (token-val tok))
        (syntax-err "expected ~A" what))))

(defun parse-comma-list (fn)
  "Parse FN (',' FN)* into a list."
  (let ((out nil)
        (go-on t))
    (do ()
        ((not go-on) (nreverse out))
      (push (funcall fn) out)
      (setq go-on (accept-punct ",")))))

(defun parse-name-list ()
  (parse-comma-list #'parse-name))

(defun parse-table-name (&optional (what "table name"))
  "Parse an optionally schema-qualified table name.  An attached schema keeps
its qualifier in the returned name (`aux.t'), while a plain name is returned
unchanged."
  (let ((name (parse-name what)))
    (if (accept-punct ".")
        (concatenate 'string name "." (parse-name what))
        name)))

(defun parse-expr-list ()
  (parse-comma-list #'parse-expr))

(defparameter *no-alias-words*
  '("returning" "conflict")
  "Contextual clause words that are not reserved keywords but can never start
an implicit alias (so `UPDATE t SET ... FROM u RETURNING x' keeps RETURNING
out of the alias position).")

(defun window-clause-start-p ()
  "True when the upcoming tokens start a SELECT `WINDOW name AS (...)' clause."
  (and (kw-p (peek) "window")
       (name-token-p (peek 1))
       (kw-p (peek 2) "as")
       (punct-p (peek 3) "(")))

(defun parse-opt-alias ()
  (cond
    ((accept-kw "as") (parse-name "alias"))
    ((and (ident-token-p (peek))
          (not (member (token-val (peek)) *no-alias-words* :test #'string=))
          (not (window-clause-start-p)))
     (token-val (next-tok)))
    (t nil)))

;;;; ---------------------------------------------------------------------------
;;;; Type names
;;;; ---------------------------------------------------------------------------

(defparameter *type-aliases*
  '(("int" . "INTEGER") ("integer" . "INTEGER") ("bigint" . "INTEGER")
    ("smallint" . "INTEGER") ("tinyint" . "INTEGER") ("int2" . "INTEGER")
    ("int4" . "INTEGER") ("int8" . "INTEGER") ("boolean" . "INTEGER")
    ("bool" . "INTEGER")
    ("real" . "REAL") ("float" . "REAL") ("double" . "REAL")
    ("numeric" . "REAL") ("decimal" . "REAL")
    ("text" . "TEXT") ("varchar" . "TEXT") ("char" . "TEXT")
    ("character" . "TEXT") ("clob" . "TEXT") ("string" . "TEXT")
    ("blob" . "BLOB") ("bytea" . "BLOB")))

(defun normalize-type-name (name)
  (let ((pair (assoc (string-downcase name) *type-aliases* :test #'string=)))
    (if pair (cdr pair) (string-upcase name))))

(defun parse-type-name ()
  (unless (name-token-p (peek)) (syntax-err "expected a type name"))
  (let ((name (token-val (next-tok))))
    ;; optional length/precision: VARCHAR(20), DECIMAL(10, 2)
    (when (accept-punct "(")
      (do ((more t))
          ((not more))
        (unless (eq (token-kind (peek)) :int)
          (syntax-err "expected a type length"))
        (next-tok)
        (setq more (accept-punct ",")))
      (expect-punct ")"))
    (normalize-type-name name)))

(defun parse-type-name-raw ()
  "Like PARSE-TYPE-NAME, but return the declared type's own source text (so
PRAGMA table_info echoes what the DDL wrote, e.g. `INTEGER' or `VARCHAR(20)')
instead of the normalized type name that CAST uses."
  (let* ((start *tpos*)
         (norm (parse-type-name))
         (raw (token-span-full-text start)))
    (if (and (stringp raw) (> (length raw) 0)) raw norm)))

;;;; ---------------------------------------------------------------------------
;;;; Expressions (precedence climbing)
;;;; ---------------------------------------------------------------------------

(defparameter *compare-ops*
  '(("=" . :eq) ("==" . :eq) ("!=" . :ne) ("<>" . :ne)
    ("<" . :lt) ("<=" . :le) (">" . :gt) (">=" . :ge)))

(defun lookup-compare-op (text)
  "Direct char-code lookup for SQL comparison operator TEXT -> keyword or NIL."
  (let ((len (length text)))
    (cond
      ((= len 1)
       (let ((c (char-code (char text 0))))
         (cond ((= c 61) :eq)
               ((= c 60) :lt)
               ((= c 62) :gt)
               (t nil))))
      ((= len 2)
       (let ((c0 (char-code (char text 0)))
             (c1 (char-code (char text 1))))
         (cond ((and (= c1 61) (= c0 61)) :eq)
               ((and (= c1 61) (= c0 33)) :ne)
               ((and (= c1 61) (= c0 60)) :le)
               ((and (= c1 61) (= c0 62)) :ge)
               ((and (= c0 60) (= c1 62)) :ne)
               (t nil))))
      (t nil))))

(defparameter *or-prec* 10)
(defparameter *and-prec* 20)
(defparameter *not-prec* 30)
(defparameter *cmp-prec* 40)
(defparameter *add-prec* 60)
(defparameter *mul-prec* 70)
(defparameter *concat-prec* 80)
(defparameter *unary-prec* 90)
(defparameter *collate-prec* 95)

(defun %build-char-bucket-table (pairs)
  "Build a 128-element first-char dispatch table (matching *PUNCT-TABLE* style)
mapping (CHAR-CODE (CHAR KEY 0)) -> list of (KEY . VAL) pairs."
  (let ((tbl (make-array 128 :initial-element nil)))
    (dolist (p pairs)
      (let ((c (char-code (char (car p) 0))))
        (when (< c 128)
          (push p (svref tbl c)))))
    tbl))

(defun %char-bucket-get (tbl word)
  (when (> (length word) 0)
    (let ((c (char-code (char word 0))))
      (when (< c 128)
        (let ((entries (svref tbl c)))
          (when entries
            (dolist (p entries nil)
              (when (string= word (car p))
                (return (cdr p))))))))))

(defparameter *infix-kw-char-table*
  (%build-char-bucket-table
   (list (cons "or"      (cons :or *or-prec*))
         (cons "and"     (cons :and *and-prec*))
         (cons "is"      (cons :is *cmp-prec*))
         (cons "in"      (cons :in *cmp-prec*))
         (cons "like"    (cons :like *cmp-prec*))
         (cons "glob"    (cons :glob *cmp-prec*))
         (cons "match"   (cons :match *cmp-prec*))
         (cons "between" (cons :between *cmp-prec*))
         (cons "collate" (cons :collate *collate-prec*))
         (cons "notnull" (cons :notnull *cmp-prec*))
         (cons "isnull"  (cons :isnull *cmp-prec*))
         (cons "not"     :not))))

(defparameter *infix-not-kw-char-table*
  (%build-char-bucket-table
   (list (cons "in"      (cons :not-in *cmp-prec*))
         (cons "like"    (cons :not-like *cmp-prec*))
         (cons "glob"    (cons :not-glob *cmp-prec*))
         (cons "between" (cons :not-between *cmp-prec*))
         (cons "null"    (cons :not-null *cmp-prec*)))))

(defparameter *infix-punct-1-table*
  (let ((tbl (make-array 128 :initial-element nil))
        (cmp (cons :cmp *cmp-prec*))
        (add (cons :add *add-prec*))
        (mul (cons :mul *mul-prec*)))
    (dolist (ch '(#\= #\< #\>))
      (setf (svref tbl (char-code ch)) cmp))
    (dolist (ch '(#\+ #\-))
      (setf (svref tbl (char-code ch)) add))
    (dolist (ch '(#\* #\/ #\%))
      (setf (svref tbl (char-code ch)) mul))
    tbl))

(defparameter *infix-cmp-info* (cons :cmp *cmp-prec*))
(defparameter *infix-concat-info* (cons :concat *concat-prec*))
(defparameter *infix-arrow-info* (cons :json-arrow *concat-prec*))
(defparameter *infix-arrow2-info* (cons :json-arrow2 *concat-prec*))
(defparameter *infix-shift-info* (cons :shift 55))

(defun peek-infix ()
  "If the current token starts an infix operator, return (CLASS . PREC)."
  (let* ((tok (peek))
         (kind (token-kind tok)))
    (cond
      ((eq kind :ident)
       (let ((entry (%char-bucket-get *infix-kw-char-table* (token-val tok))))
         (if (eq entry :not)
             (let ((tok2 (peek 1)))
               (when (eq (token-kind tok2) :ident)
                 (%char-bucket-get *infix-not-kw-char-table* (token-val tok2))))
             entry)))
      ((eq kind :punct)
       (let* ((v (token-val tok))
              (len (length v)))
         (cond
           ((= len 1)
            (let ((c (char-code (char v 0))))
              (and (< c 128) (svref *infix-punct-1-table* c))))
           ((= len 2)
            (let ((c0 (char-code (char v 0)))
                  (c1 (char-code (char v 1))))
              (cond ((and (= c1 61) (or (= c0 61) (= c0 33) (= c0 60) (= c0 62)))
                     *infix-cmp-info*)
                    ((and (= c0 60) (= c1 62)) *infix-cmp-info*)
                    ((and (= c0 124) (= c1 124)) *infix-concat-info*)
                    ((and (= c0 45) (= c1 62)) *infix-arrow-info*)
                    ((or (and (= c0 60) (= c1 60))
                         (and (= c0 62) (= c1 62)))
                     *infix-shift-info*)
                    (t nil))))
           ((and (= len 3) (string= v "->>")) *infix-arrow2-info*)
           (t nil))))
      (t nil))))

(defun parse-expr (&optional (min-prec 0))
  (let ((left (parse-prefix)))
    (do ((info (peek-infix) (peek-infix)))
        ((or (null info) (< (cdr info) min-prec)) left)
      (setq left (parse-infix left info)))))

(defun parse-infix (left info)
  (let ((class (car info))
        (prec (1+ (cdr info))))
    (cond
      ((eq class :or) (next-tok)
       (make-binary-expr :op :or :left left :right (parse-expr prec)))
      ((eq class :and) (next-tok)
       (make-binary-expr :op :and :left left :right (parse-expr prec)))
      ((eq class :concat) (next-tok)
       (make-binary-expr :op :concat :left left :right (parse-expr prec)))
      ((eq class :json-arrow) (next-tok)
       (make-binary-expr :op :json-arrow :left left :right (parse-expr prec)))
      ((eq class :json-arrow2) (next-tok)
       (make-binary-expr :op :json-arrow2 :left left :right (parse-expr prec)))
      ((eq class :add)
       (let ((text (token-val (next-tok))))
         (make-binary-expr :op (if (string= text "+") :add :sub)
                           :left left :right (parse-expr prec))))
      ((eq class :mul)
       (let ((text (token-val (next-tok))))
         (make-binary-expr :op (cond ((string= text "*") :mul)
                                     ((string= text "/") :div)
                                     (t :mod))
                           :left left :right (parse-expr prec))))
      ((eq class :cmp)
       (let ((text (token-val (next-tok))))
         (make-binary-expr :op (lookup-compare-op text)
                           :left left :right (parse-expr prec))))
      ((eq class :is)
       (next-tok)
       (let ((neg (accept-kw "not")))
         (cond
           ((accept-kw "null") (make-is-null-expr :arg left :not-p neg))
           ((accept-kw "distinct")
            (expect-kw "from")
            (make-is-distinct-expr :left left :right (parse-expr prec) :not-p neg))
           ((and (or (kw-p (peek) "true") (kw-p (peek) "false"))
                 (not (let ((*tpos* (1+ *tpos*)))
                        (let ((ninfo (peek-infix)))
                          (and ninfo (>= (cdr ninfo) prec))))))
            (let* ((want-true (accept-kw "true"))
                   (cond-expr (if want-true
                                  left
                                  (progn (expect-kw "false")
                                         (make-unary-expr :op :not :arg left))))
                   (then-v (make-lit-expr :value (if neg 0 1)))
                   (else-v (make-lit-expr :value (if neg 1 0))))
              (make-case-expr :operand nil
                              :whens (list (cons cond-expr then-v))
                              :else else-v)))
           (t
            (make-is-distinct-expr :left left :right (parse-expr prec)
                                   :not-p (not neg))))))
      ((eq class :shift)
       (let ((text (token-val (next-tok))))
         (make-binary-expr :op (if (string= text "<<") :lshift :rshift)
                           :left left :right (parse-expr prec))))
      ((eq class :notnull) (next-tok) (make-is-null-expr :arg left :not-p t))
      ((eq class :isnull) (next-tok) (make-is-null-expr :arg left :not-p nil))
      ((eq class :not-null) (next-tok) (expect-kw "null") (make-is-null-expr :arg left :not-p t))
      ((eq class :in) (next-tok) (parse-in-tail left nil))
      ((eq class :not-in) (next-tok) (expect-kw "in") (parse-in-tail left t))
      ((eq class :like) (next-tok) (parse-like-tail left nil nil))
      ((eq class :not-like) (next-tok) (expect-kw "like") (parse-like-tail left t nil))
      ((eq class :glob) (next-tok) (parse-like-tail left nil t))
      ((eq class :not-glob) (next-tok) (expect-kw "glob") (parse-like-tail left t t))
      ((eq class :match)
       (next-tok)
       (make-match-expr :left left :right (parse-expr prec)))
      ((eq class :between) (next-tok) (parse-between-tail left nil (1+ (cdr info))))
      ((eq class :not-between)
       (next-tok) (expect-kw "between") (parse-between-tail left t (1+ (cdr info))))
      ((eq class :collate)
       (next-tok)
       (make-collate-expr :arg left :collation (parse-collation-name)))
      (t (syntax-err "unexpected infix operator")))))

(defun parse-collation-name ()
  "Parse the collation name after COLLATE; unknown names are refused loudly."
  (let ((name (string-upcase (parse-name "collation name"))))
    (unless (member name '("BINARY" "NOCASE" "RTRIM") :test #'string=)
      (error 'sql-runtime-error :code "42704"
             :message (format nil "no such collation sequence: ~A" name)))
    name))

(defun parse-between-tail (left notp min-prec)
  (let ((low (parse-expr min-prec)))
    (expect-kw "and")
    (make-between-expr :arg left :low low
                       :high (parse-expr min-prec) :not-p notp)))

(defun parse-like-tail (left notp &optional glob-p)
  (let ((pattern (parse-expr (1+ *cmp-prec*)))
        (escape nil))
    (when (and (not glob-p) (accept-kw "escape"))
      (setq escape (parse-expr (1+ *cmp-prec*))))
    (make-like-expr :arg left :pattern pattern :escape escape
                    :not-p notp :glob-p glob-p)))

(defun parse-in-tail (left notp)
  (cond
    ((accept-punct "(")
     (if (or (kw-p (peek) "select") (kw-p (peek) "with") (kw-p (peek) "values"))
         (let ((q (parse-select)))
           (expect-punct ")")
           (make-in-expr :arg left :items nil :query q :not-p notp))
         (let ((items (if (punct-p (peek) ")") nil (parse-expr-list))))
           (expect-punct ")")
           (make-in-expr :arg left :items items :query nil :not-p notp))))
    ((name-token-p (peek))
     ;; SQLite shorthand: expr [NOT] IN [schema.]table_name
     (let* ((first (token-val (next-tok)))
            (schema nil)
            (name first))
       (when (accept-punct ".")
         (setq schema first
               name (parse-name "table name")))
       (make-in-expr
        :arg left :items nil
        :query (make-stmt-select
                :columns (list (make-select-item :expr (make-star-expr :table nil)))
                :from (make-table-ref :name name :schema schema))
        :not-p notp)))
    (t (expect-punct "("))))

(defparameter *prefix-kw-char-table*
  (let ((pairs nil)
        (overrides '(("not" . :not) ("exists" . :exists) ("case" . :case)
                     ("cast" . :cast) ("raise" . :raise) ("char" . :char)
                     ("null" . :null) ("true" . :true) ("false" . :false)
                     ("natural" . :natural))))
    ;; Pre-seed every reserved keyword so non-keyword identifiers take 1 bucket
    ;; check instead of a separate *SQL-KEYWORDS* hash lookup.
    ;; Note "raise" is intentionally absent from *sql-keywords*, so a bare
    ;; RAISE not followed by "(" continues to parse as an identifier.
    (maphash (lambda (k v)
               (declare (ignore v))
               (unless (assoc k overrides :test #'string=)
                 (push (cons k :reserved) pairs)))
             *sql-keywords*)
    (dolist (p overrides)
      (push p pairs))
    (%build-char-bucket-table pairs)))

(defun index-key-follower-p (n)
  (or (punct-p n ",") (punct-p n ")")
      (kw-p n "asc") (kw-p n "desc") (kw-p n "collate")))

(defun parse-prefix ()
  (let* ((tok (peek))
         (kind (token-kind tok)))
    (cond
      ((eq kind :ident)
       (let* ((w (token-val tok))
              (tag (%char-bucket-get *prefix-kw-char-table* w)))
         (cond
           ((null tag) (parse-ident-expr))
           ((eq tag :not)
            (next-tok) (make-unary-expr :op :not :arg (parse-expr *not-prec*)))
           ((eq tag :exists)
            (next-tok)
            (expect-punct "(")
            (let ((q (parse-select)))
              (expect-punct ")")
              (make-exists-expr :query q :not-p nil)))
           ((eq tag :case) (parse-case))
           ((eq tag :cast) (parse-cast))
           ((eq tag :raise)
            (if (punct-p (peek 1) "(")
                (progn (next-tok) (parse-raise-call))
                (parse-ident-expr)))
           ;; CHAR(...) is a function call even though "char" is a reserved word
           ;; for type names; only treat it as a call when immediately followed by
           ;; "(" so CREATE TABLE t(c CHAR(10)) and CAST(x AS CHAR) keep using
           ;; parse-type-name and a bare CHAR column reference stays a syntax error.
           ((eq tag :char)
            (cond
              ((punct-p (peek 1) "(")
               (next-tok) (parse-func-call "char"))
              ((and *index-key-context* (index-key-follower-p (peek 1)))
               (parse-ident-expr))
              (t (syntax-err "expected an expression"))))
           ((eq tag :null) (next-tok) (make-lit-expr :value :null))
           ((eq tag :true) (next-tok) (make-lit-expr :value 1))
           ((eq tag :false) (next-tok) (make-lit-expr :value 0))
           ;; NATURAL is a join keyword but stays usable as a column / function name
           ;; inside expressions (it can never start an expression otherwise).
           ((eq tag :natural) (parse-ident-expr))
           ;; Inside a CREATE INDEX key list a reserved word may still name a column
           ;; (`CREATE INDEX i ON t(key)`): allow it when the following token can only
           ;; continue the key list.
           ((and *index-key-context* (index-key-follower-p (peek 1)))
            (parse-ident-expr))
           (t (syntax-err "expected an expression")))))
      ((eq kind :qident) (parse-ident-expr))
      ((eq kind :punct)
       (let ((v (token-val tok)))
         (cond
           ((string= v "-")
            (next-tok)
            (if (and (eq (token-kind (peek)) :int)
                     (= (token-val (peek)) 9223372036854775808))
                (progn (next-tok) (make-lit-expr :value -9223372036854775808))
                (make-unary-expr :op :neg :arg (parse-expr *unary-prec*))))
           ((string= v "+")
            (next-tok) (make-unary-expr :op :plus :arg (parse-expr *unary-prec*)))
           ((string= v "(")
            (next-tok)
            (if (or (kw-p (peek) "select") (kw-p (peek) "with") (kw-p (peek) "values"))
                (let ((q (parse-select)))
                  (expect-punct ")")
                  (make-subquery-expr :query q))
                (let ((e (parse-expr)))
                  (if (accept-punct ",")
                      (let ((items (list e)))
                        (do ()
                            (nil)
                          (push (parse-expr) items)
                          (unless (accept-punct ",") (return)))
                        (expect-punct ")")
                        (make-row-expr :items (nreverse items)))
                      (progn
                        (expect-punct ")")
                        e)))))
           (t (syntax-err "expected an expression")))))
      ((eq kind :int)
       (next-tok)
       (let ((v (token-val tok)))
         (make-lit-expr :value (if (> v 9223372036854775807)
                                   (handler-case (float v 1.0d0)
                                     (arithmetic-error ()
                                       (unsupported "integer literal overflows double-float")))
                                   v))))
      ((or (eq kind :float) (eq kind :str) (eq kind :blob))
       (next-tok) (make-lit-expr :value (token-val tok)))
      ((eq kind :param)
       (next-tok) (make-param-expr :index (token-val tok)))
      (t (syntax-err "expected an expression")))))

(defun parse-raise-call ()
  "Parse `RAISE(IGNORE)' or `RAISE(ROLLBACK|ABORT|FAIL, expr)' after the RAISE
keyword and its opening parenthesis.  RAISE is only valid inside a trigger
program, exactly like SQLite."
  (unless *trigger-parse-depth*
    (error 'sql-syntax-error
           :message "RAISE() may only be used within a trigger-program"))
  (expect-punct "(")
  (let ((kind nil)
        (msg nil))
    (cond ((accept-kw "ignore") (setq kind :ignore))
          ((accept-kw "rollback") (setq kind :rollback))
          ((accept-kw "abort") (setq kind :abort))
          ((accept-kw "fail") (setq kind :fail))
          (t (syntax-err "expected IGNORE, ROLLBACK, ABORT or FAIL in RAISE")))
    (when (accept-punct ",")
      (setq msg (parse-expr)))
    (expect-punct ")")
    (cond ((eq kind :ignore)
           (when msg (syntax-err "RAISE(IGNORE) takes no error message")))
          ((null msg)
           (syntax-err "RAISE(~A) requires an error message"
                       (string-upcase (symbol-name kind)))))
    (make-raise-expr :kind kind :message-expr msg)))

(defun parse-ident-expr ()
  (let* ((tok (next-tok))
         (name (token-val tok)))
    (cond
      ((punct-p (peek) "(") (parse-func-call name))
      ((punct-p (peek) ".")
       (next-tok)
       (let ((tok2 (peek)))
         (cond
           ((punct-p tok2 "*") (next-tok) (make-star-expr :table name))
           ((name-token-p tok2)
            (let ((second (token-val (next-tok))))
              (if (punct-p (peek) ".")
                  ;; schema.table.column or schema.table.*
                  (progn
                    (next-tok)
                    (if (punct-p (peek) "*")
                        (progn (next-tok) (make-star-expr :table second))
                        (make-col-expr :table second :name (parse-name "column name"))))
                  (make-col-expr :table name :name second))))
           (t (syntax-err "expected a column name after \".\"")))))
      ((and (eq (token-kind tok) :ident)
            (not (punct-p (peek) "("))
            (not (punct-p (peek) "."))
            (member (string-downcase name)
                    '("current_date" "current_time" "current_timestamp")
                    :test #'string=))
       (make-func-expr :name (string-downcase name) :args nil))
      (t (make-col-expr :table nil :name name)))))

(defun filter-applicable-p (name args star)
  "True when NAME(...) is an aggregate call that can carry a FILTER clause.
The scalar two-argument form of MIN/MAX and every non-aggregate function
(ABS, ...) are excluded, matching SQLite."
  (let ((nm (string-downcase name))
        (n (length args)))
    (cond ((string= nm "count") (or star (= n 1)))
          ((member nm '("sum" "avg" "total" "geopoly_group_bbox"
                        "json_group_array" "jsonb_group_array" "median")
                   :test #'string=)
           (= n 1))
          ((member nm '("min" "max") :test #'string=) (= n 1))
          ((string= nm "group_concat") (or (= n 1) (= n 2)))
          ((member nm '("string_agg" "json_group_object" "jsonb_group_object"
                        "percentile" "percentile_cont" "percentile_disc")
                   :test #'string=)
           (= n 2))
          (t nil))))

(defun parse-filter-clause (name args star)
  "Parse the optional `FILTER (WHERE expr)' that may follow a call's closing
parenthesis, returning the predicate expression or NIL.  FILTER is not a
reserved word: it is only the clause introducer when the next token is `filter'
AND the one after it is \"(\", so `SELECT count(*) filter FROM t' keeps
parsing FILTER as an alias."
  (unless (and (kw-p (peek) "filter") (punct-p (peek 1) "("))
    (return-from parse-filter-clause nil))
  (unless (filter-applicable-p name args star)
    (error 'sql-unsupported-error
           :message (format nil "FILTER clause is not valid on ~A()"
                            (string-downcase name))))
  (next-tok)                              ; filter
  (expect-punct "(")
  (expect-kw "where")
  (let ((e (parse-expr)))
    (expect-punct ")")
    e))

(defun parse-frame-bound ()
  "Parse one bound of an explicit window frame:
UNBOUNDED PRECEDING | N PRECEDING | CURRENT ROW | N FOLLOWING | UNBOUNDED FOLLOWING."
  (cond
    ((accept-kw "unbounded")
     (cond ((accept-kw "preceding")
            (make-window-bound :kind :unbounded-preceding))
           ((accept-kw "following")
            (make-window-bound :kind :unbounded-following))
           (t (syntax-err "expected PRECEDING or FOLLOWING after UNBOUNDED"))))
    ((kw-p (peek) "current")
     (next-tok)
     (expect-kw "row")
     (make-window-bound :kind :current-row))
    (t
     ;; N PRECEDING / N FOLLOWING: the offset expression is validated at run
     ;; time to be a non-negative integer, exactly like SQLite.
     (let ((e (parse-expr)))
       (cond ((accept-kw "preceding")
              (make-window-bound :kind :preceding :expr e))
             ((accept-kw "following")
              (make-window-bound :kind :following :expr e))
             (t (syntax-err "expected PRECEDING or FOLLOWING in window frame")))))))

(defun parse-frame-exclude ()
  "Parse the optional `EXCLUDE NO OTHERS | CURRENT ROW | GROUP | TIES' tail of
a window frame clause.  Returns :no-others, :current-row, :group, :ties, or NIL."
  (unless (accept-kw "exclude")
    (return-from parse-frame-exclude nil))
  (cond
    ((accept-kw "no")
     (expect-kw "others")
     :no-others)
    ((accept-kw "current")
     (expect-kw "row")
     :current-row)
    ((accept-kw "group") :group)
    ((accept-kw "ties") :ties)
    (t (syntax-err "expected NO OTHERS, CURRENT ROW, GROUP or TIES after EXCLUDE"))))

(defun parse-frame-clause ()
  "Parse the optional `ROWS|RANGE|GROUPS [BETWEEN] <bound> [AND <bound>]
[EXCLUDE ...]' frame specification of a window.  Returns (values FRAME-KIND
START-BOUND END-BOUND FRAME-EXCLUDE), all NIL when no frame clause is present.
The single-bound shorthand `ROWS <bound>' means `BETWEEN <bound> AND CURRENT ROW'."
  (let ((kind nil))
    (cond ((kw-p (peek) "rows") (next-tok) (setq kind :rows))
          ((kw-p (peek) "range") (next-tok) (setq kind :range))
          ((kw-p (peek) "groups") (next-tok) (setq kind :groups)))
    (unless kind
      (when (kw-p (peek) "exclude")
        (syntax-err "EXCLUDE clause requires a frame specification"))
      (return-from parse-frame-clause (values nil nil nil nil)))
    (let (start end)
      (if (accept-kw "between")
          (progn
            (setq start (parse-frame-bound))
            (expect-kw "and")
            (setq end (parse-frame-bound)))
          (progn
            (setq start (parse-frame-bound))
            (setq end (make-window-bound :kind :current-row))))
      (values kind start end (parse-frame-exclude)))))

(defun parse-window-spec-body ()
  "Parse `[base-name] [PARTITION BY ...] [ORDER BY ...] [frame]' inside parens."
  (let ((base-name nil)
        (partition nil)
        (order-by nil))
    (let ((tok (peek)))
      (when (and (ident-token-p tok)
                 (not (and (eq (token-kind tok) :ident)
                           (member (token-val tok)
                                   '("partition" "order" "rows" "range" "groups")
                                   :test #'string=))))
        (setq base-name (token-val (next-tok)))))
    (when (accept-kw "partition")
      (expect-kw "by")
      (setq partition (parse-expr-list)))
    (when (accept-kw "order")
      (expect-kw "by")
      (setq order-by (parse-order-list)))
    (multiple-value-bind (kind start end excl) (parse-frame-clause)
      (make-window-spec :partition partition :order-by order-by
                        :frame-kind kind :start start :end end
                        :frame-exclude excl
                        :base-name base-name
                        :paren-p t))))

(defun over-clause-start-p ()
  "True when the upcoming tokens introduce `OVER (...)' or `OVER <win-name>'."
  (and (kw-p (peek) "over")
       (or (punct-p (peek 1) "(")
           (ident-token-p (peek 1)))))

(defun parse-over-clause ()
  "Parse the optional `OVER (...)' or `OVER <win-name>' of a window function
call, returning a WINDOW-SPEC or NIL.  OVER is not a reserved word: it only
introduces a window when followed by \"(\" or a window name, mirroring the
FILTER idiom, so `SELECT count(*) over FROM t' keeps parsing OVER as an alias."
  (unless (over-clause-start-p)
    (return-from parse-over-clause nil))
  (next-tok)                              ; over
  (if (accept-punct "(")
      (let ((spec (parse-window-spec-body)))
        (expect-punct ")")
        spec)
      (make-window-spec :base-name (token-val (next-tok)) :paren-p nil)))

(defun parse-window-clause ()
  "Parse `WINDOW name AS (spec) [, name AS (spec) ...]'.  Returns a list of
(name . window-spec) pairs in declaration order."
  (expect-kw "window")
  (parse-comma-list
   (lambda ()
     (let ((name (parse-name "window name")))
       (expect-kw "as")
       (expect-punct "(")
       (let ((spec (parse-window-spec-body)))
         (expect-punct ")")
         (cons name spec))))))

(defun merge-window-spec (child base base-name)
  "Resolve CHILD against BASE (named BASE-NAME), validating SQLite's window
inheritance and override rules and returning a fresh resolved WINDOW-SPEC."
  (when (window-spec-paren-p child)
    (when (window-spec-frame-kind base)
      (error 'sql-runtime-error :code "42803"
             :message (format nil "cannot override frame specification of window: ~A"
                              base-name)))
    (when (window-spec-partition child)
      (error 'sql-runtime-error :code "42803"
             :message (format nil "cannot override PARTITION clause of window: ~A"
                              base-name)))
    (when (and (window-spec-order-by base) (window-spec-order-by child))
      (error 'sql-runtime-error :code "42803"
             :message (format nil "cannot override ORDER BY clause of window: ~A"
                              base-name))))
  (let ((child-frame-p (not (null (window-spec-frame-kind child)))))
    (make-window-spec
     :partition (or (window-spec-partition child) (window-spec-partition base))
     :order-by (or (window-spec-order-by child) (window-spec-order-by base))
     :frame-kind (if child-frame-p
                     (window-spec-frame-kind child)
                     (window-spec-frame-kind base))
     :start (if child-frame-p
                (window-spec-start child)
                (window-spec-start base))
     :end (if child-frame-p
              (window-spec-end child)
              (window-spec-end base))
     :frame-exclude (if child-frame-p
                        (window-spec-frame-exclude child)
                        (window-spec-frame-exclude base))
     :base-name nil
     :paren-p nil)))

(defun reject-nested-window-exprs (spec)
  "Refuse any window call embedded inside SPEC's PARTITION BY, ORDER BY, or
frame-bound offset expressions before SPEC is stored or inlined."
  (flet ((check-expr (e)
           (when e
             (walk-expr (lambda (y)
                          (when (and (func-expr-p y) (func-expr-over y))
                            (error 'sql-runtime-error :code "42803"
                                   :message "misuse of window function: nested window call")))
                        e))))
    (dolist (e (window-spec-partition spec)) (check-expr e))
    (dolist (oi (window-spec-order-by spec)) (check-expr (order-item-expr oi)))
    (let ((sb (window-spec-start spec))
          (eb (window-spec-end spec)))
      (when sb (check-expr (window-bound-expr sb)))
      (when eb (check-expr (window-bound-expr eb))))))

(defun resolve-named-windows (columns windows)
  "Resolve every named window definition in WINDOWS (validating duplicates,
nested window calls, circular/forward/unknown references, and override
conflicts) and inline every named window reference in COLUMNS' expressions."
  (let ((all-names (mapcar #'car windows))
        (resolved nil))
    (dolist (entry windows)
      (let ((name (car entry))
            (spec (cdr entry)))
        (when (assoc name resolved :test #'string-equal)
          (error 'sql-syntax-error
                 :message (format nil "window ~A is already defined" name)))
        (reject-nested-window-exprs spec)
        (let ((base-name (window-spec-base-name spec)))
          (if base-name
              (let ((pair (assoc base-name resolved :test #'string-equal)))
                (cond
                  (pair
                   (push (cons name (merge-window-spec spec (cdr pair) base-name))
                         resolved))
                  ((string-equal base-name name)
                   (error 'sql-syntax-error
                          :message (format nil "circular reference to window ~A"
                                           base-name)))
                  ((member base-name all-names :test #'string-equal)
                   (error 'sql-syntax-error
                          :message (format nil "forward reference to window ~A is not allowed"
                                           base-name)))
                  (t
                   (error 'sql-runtime-error :code "42704"
                          :message (format nil "no such window: ~A" base-name)))))
              (push (cons name (make-window-spec
                                :partition (window-spec-partition spec)
                                :order-by (window-spec-order-by spec)
                                :frame-kind (window-spec-frame-kind spec)
                                :start (window-spec-start spec)
                                :end (window-spec-end spec)
                                :frame-exclude (window-spec-frame-exclude spec)
                                :base-name nil
                                :paren-p nil))
                    resolved)))))
    (dolist (it columns)
      (let ((e (select-item-expr it)))
        (when e
          (walk-expr
           (lambda (x)
             (when (and (func-expr-p x) (func-expr-over x))
               (let* ((spec (func-expr-over x))
                      (base-name (window-spec-base-name spec)))
                 (when base-name
                   (let ((pair (assoc base-name resolved :test #'string-equal)))
                     (unless pair
                       (error 'sql-runtime-error :code "42704"
                              :message (format nil "no such window: ~A" base-name)))
                     (setf (func-expr-over x)
                           (merge-window-spec spec (cdr pair) base-name)))))))
           e))))))

(defun parse-func-call (name)
  (expect-punct "(")
  (let ((distinct nil) (star nil) (args nil))
    (cond
      ((punct-p (peek) "*") (next-tok) (setq star t))
      ((punct-p (peek) ")") nil)
      (t
       (cond
         ((accept-kw "distinct") (setq distinct t))
         ((accept-kw "all") nil))
       (setq args (parse-expr-list))))
    (expect-punct ")")
    (let* ((filter (parse-filter-clause name args star))
           (over (parse-over-clause)))
      (make-func-expr :name name :args args :distinct distinct :star star
                      :filter filter :over over))))

(defun parse-case ()
  (expect-kw "case")
  (let ((operand nil) (whens nil) (else nil))
    (unless (kw-p (peek) "when") (setq operand (parse-expr)))
    (do ()
        ((not (accept-kw "when")))
      (let ((test (parse-expr)))
        (expect-kw "then")
        (push (cons test (parse-expr)) whens)))
    (when (accept-kw "else") (setq else (parse-expr)))
    (expect-kw "end")
    (when (null whens) (syntax-err "CASE requires at least one WHEN branch"))
    (make-case-expr :operand operand :whens (nreverse whens) :else else)))

(defun parse-cast ()
  (expect-kw "cast")
  (expect-punct "(")
  (let ((e (parse-expr)))
    (expect-kw "as")
    (let* ((raw-name (and (name-token-p (peek))
                          (string-downcase (token-val (peek)))))
           (ty (parse-type-name)))
      (expect-punct ")")
      (if (and raw-name
               (or (string= raw-name "numeric")
                   (string= raw-name "decimal")))
          (make-binary-expr :op :add :left e :right (make-lit-expr :value 0))
          (make-cast-expr :arg e :type ty)))))

;;;; ---------------------------------------------------------------------------
;;;; SELECT
;;;; ---------------------------------------------------------------------------

(defun parse-select-item ()
  (let* ((start *tpos*)
         (expr (if (punct-p (peek) "*")
                   (progn (next-tok) (make-star-expr :table nil))
                   (parse-expr)))
         (alias (parse-opt-alias)))
    ;; SQLite names an unnamed filtered aggregate (and an unnamed window call)
    ;; after the full text of the expression, FILTER/OVER clause included.
    (when (and (null alias) (func-expr-p expr)
               (or (func-expr-filter expr) (func-expr-over expr)))
      (setq alias (token-span-text start)))
    (make-select-item :expr expr :alias alias)))

(defun parse-select-list ()
  (parse-comma-list #'parse-select-item))

(defun parse-order-item ()
  (let ((e (parse-expr))
        (dir :asc)
        (nulls nil))
    (cond ((accept-kw "asc") (setq dir :asc))
          ((accept-kw "desc") (setq dir :desc)))
    (when (accept-kw "nulls")
      (cond ((accept-kw "first") (setq nulls :first))
            ((accept-kw "last") (setq nulls :last))
            (t (syntax-err "expected FIRST or LAST after NULLS"))))
    (make-order-item :expr e :dir dir :nulls nulls)))

(defun parse-order-list ()
  (parse-comma-list #'parse-order-item))

(defun setop-word-p (tok)
  "True when TOK is the UNION / INTERSECT / EXCEPT introducer keyword."
  (and (eq (token-kind tok) :ident)
       (member (token-val tok) '("union" "intersect" "except") :test #'string=)
       t))

(defun parse-select-core ()
  "Parse a single SELECT or VALUES without set operations or ORDER BY / LIMIT."
  (when (kw-p (peek) "values")
    (return-from parse-select-core (parse-values-statement)))
  (expect-kw "select")
  (let ((distinct nil)
        (columns nil) (from nil) (where nil) (group-by nil) (having nil)
        (windows nil))
    (cond ((accept-kw "distinct") (setq distinct t))
          ((accept-kw "all") nil))
    (setq columns (parse-select-list))
    (when (accept-kw "from") (setq from (parse-from-clause)))
    (when (accept-kw "where") (setq where (parse-expr)))
    (when (accept-kw "group")
      (expect-kw "by")
      (setq group-by (parse-expr-list)))
    (when (accept-kw "having") (setq having (parse-expr)))
    (when (window-clause-start-p)
      (setq windows (parse-window-clause)))
    (resolve-named-windows columns windows)
    (make-stmt-select :distinct distinct :columns columns :from from :where where
                      :group-by group-by :having having :windows windows)))

(defun parse-select ()
  "Parse a full SELECT query: a select core, any trailing set operations
(UNION [ALL] / INTERSECT / EXCEPT), then the ORDER BY / LIMIT clauses that
apply to the whole query (matching SQLite, where a compound select may only
carry ORDER BY / LIMIT at its outermost level).  A leading WITH clause wraps
the whole query."
  (when (kw-p (peek) "with")
    (return-from parse-select (parse-with)))
  (let ((left (parse-select-core))
        (order-by nil) (limit nil) (offset nil))
    (do ()
        ((not (setop-word-p (peek))))
      (let* ((word (token-val (next-tok)))
             (op (cond ((string= word "intersect") :intersect)
                       ((string= word "except") :except)
                       ((accept-kw "all") :union-all)
                       (t :union))))
        (setq left (make-stmt-setop :op op :left left
                                    :right (parse-select-core)))))
    (when (and (or (kw-p (peek) "order")
                   (kw-p (peek) "limit")
                   (kw-p (peek) "offset"))
               (stmt-values-p (if (stmt-setop-p left)
                                  (stmt-setop-right left)
                                  left)))
      (syntax-err "~A is not allowed on a VALUES query"
                  (cond ((kw-p (peek) "order") "ORDER BY")
                        ((kw-p (peek) "limit") "LIMIT")
                        (t "OFFSET"))))
    (when (accept-kw "order")
      (expect-kw "by")
      (setq order-by (parse-order-list)))
    (do ()
        ((not (or (kw-p (peek) "limit") (kw-p (peek) "offset"))))
      (cond
        ((accept-kw "limit")
         (let ((e (parse-expr)))
           (if (accept-punct ",")
               (progn (setq offset e) (setq limit (parse-expr)))
               (setq limit e))))
        ((accept-kw "offset") (setq offset (parse-expr)))
        (t nil)))
    (cond
      ((stmt-setop-p left)
       (setf (stmt-setop-order-by left) order-by
             (stmt-setop-limit left) limit
             (stmt-setop-offset left) offset)
       left)
      ((stmt-values-p left)
       left)
      (t
       (setf (stmt-select-order-by left) order-by
             (stmt-select-limit left) limit
             (stmt-select-offset left) offset)
       left))))

;;;; ---------------------------------------------------------------------------
;;;; FROM / JOIN
;;;; ---------------------------------------------------------------------------

(defun parse-from-clause ()
  (let ((left (parse-join-chain)))
    (do ()
        ((not (accept-punct ",")) left)
      (setq left (make-join-ref :type :cross :left left
                                :right (parse-join-chain) :on nil)))))

(defun parse-join-chain ()
  (let ((left (parse-table-factor)))
    (do ((jinfo (parse-join-type) (parse-join-type)))
        ((null jinfo) left)
      (let* ((jtype (car jinfo))
             (natural (cdr jinfo))
             (right (parse-table-factor))
             (on nil)
             (using nil))
        (cond
          ((accept-kw "on") (setq on (parse-expr)))
          ((accept-kw "using")
           (expect-punct "(")
           (setq using (parse-name-list))
           (expect-punct ")")))
        ;; A NATURAL join derives its own column list from the two inputs, so
        ;; an explicit ON / USING would silently contradict it: refuse loudly.
        (when (and natural (or on using))
          (syntax-err "a NATURAL join may not have an ON or USING clause"))
        (setq left (make-join-ref :type jtype :left left :right right
                                  :on on :using using :natural natural))))))

(defun parse-join-type ()
  "Consume a join introducer.  Returns (KIND . NATURAL-P), or NIL when the next
token does not start a join.  KIND is :inner, :left, :right, :full or :cross."
  (let ((natural (accept-kw "natural")))
    (cond
      ((accept-kw "cross")
       (when natural
         (syntax-err "NATURAL cannot be combined with CROSS JOIN"))
       (expect-kw "join")
       (cons :cross nil))
      ((accept-kw "inner") (expect-kw "join") (cons :inner natural))
      ((accept-kw "left") (accept-kw "outer") (expect-kw "join") (cons :left natural))
      ((accept-kw "right") (accept-kw "outer") (expect-kw "join") (cons :right natural))
      ((accept-kw "full") (accept-kw "outer") (expect-kw "join") (cons :full natural))
      ((accept-kw "join") (cons :inner natural))
      (natural (syntax-err "expected JOIN after NATURAL"))
      (t nil))))

(defun parse-table-factor ()
  (cond
    ((accept-punct "(")
     (let ((inner (cond ((or (kw-p (peek) "select")
                             (kw-p (peek) "with")
                             (kw-p (peek) "values"))
                         (parse-select))
                        (t (parse-from-clause)))))
       (expect-punct ")")
       (let ((alias (parse-opt-alias)))
         (if (or (stmt-select-p inner) (stmt-values-p inner)
                 (stmt-setop-p inner) (stmt-with-p inner))
             (make-subquery-ref :query inner :alias alias)
             (progn
               (when alias
                 (unsupported "alias on a parenthesized join is not supported"))
               inner)))))
    ((name-token-p (peek))
     ;; table reference, optionally schema-qualified: pg_catalog.pg_type
     (let* ((first (token-val (next-tok)))
            (schema nil)
            (name first))
       (when (accept-punct ".")
         (setq schema first
               name (parse-name "table name")))
       (let ((alias (parse-opt-alias)))
         ;; SQLite optional table-scan hint: NOT INDEXED
         (when (and (kw-p (peek) "not") (kw-p (peek 1) "indexed"))
           (next-tok)
           (next-tok))
         (make-table-ref :name name :alias alias :schema schema))))
    (t (syntax-err "expected a table reference in FROM"))))

;;;; ---------------------------------------------------------------------------
;;;; INSERT / UPDATE / DELETE
;;;; ---------------------------------------------------------------------------

(defun parse-assignment-list ()
  "Parse `col = expr [, col = expr ...]' into a list of (COLUMN . EXPRESSION)."
  (do ((more t) (out nil))
      ((not more) (nreverse out))
    (let ((col (parse-name "column name")))
      (when (accept-punct ".") (setq col (parse-name "column name")))
      (expect-punct "=")
      (push (cons col (parse-expr)) out))
    (setq more (accept-punct ","))))

(defun parse-returning-item ()
  "One RETURNING output item: an expression (or `*') with an optional alias.
Unnamed items get the SQLite-style derived column name: a bare column
reference keeps the column's own name, any other expression is named after its
source text."
  (let* ((start *tpos*)
         (star (punct-p (peek) "*"))
         (expr (if star
                   (progn (next-tok) (make-star-expr :table nil))
                   (parse-expr)))
         (alias (parse-opt-alias))
         (name (or alias
                   (cond (star nil)
                         ((col-expr-p expr) (col-expr-name expr))
                         (t (token-span-text start))))))
    (make-select-item :expr expr :alias name)))

(defun parse-returning-list ()
  (parse-comma-list #'parse-returning-item))

(defun parse-one-upsert-clause ()
  "Parse a single `ON CONFLICT [(cols)] DO NOTHING | DO UPDATE SET ... [WHERE expr]'
after the leading ON keyword has already been consumed.
Returns (list TARGET ACTION SETS WHERE)."
  (let ((target nil) (action nil) (sets nil) (where nil))
    (expect-kw "conflict")
    (if (accept-punct "(")
        (progn
          (setq target (parse-name-list))
          (expect-punct ")"))
        (setq target :any))
    ;; SQLite's optional conflict target `WHERE expr' (a partial index filter)
    ;; has no meaning here: refuse loudly instead of ignoring it.
    (when (kw-p (peek) "where")
      (unsupported "ON CONFLICT ... WHERE (partial index target) is not supported"))
    (expect-kw "do")
    (cond
      ((accept-kw "nothing") (setq action :nothing))
      ((accept-kw "update")
       (setq action :update)
       (expect-kw "set")
       (setq sets (parse-assignment-list))
       ;; the WHERE binds to the DO UPDATE action (never to a following
       ;; RETURNING or next ON CONFLICT: neither is an expression operator)
       (when (accept-kw "where") (setq where (parse-expr))))
      (t (syntax-err "expected NOTHING or UPDATE after DO")))
    (list target action sets where)))

(defun parse-upsert-clause ()
  "Parse zero or more chained `ON CONFLICT [(cols)] DO NOTHING | DO UPDATE SET ...
[WHERE expr]' clauses.  Returns (values TARGET ACTION SETS WHERE EXTRA) where
TARGET..WHERE describe the first clause and EXTRA is a list of
(target action sets where) for any subsequent chained clauses."
  (unless (accept-kw "on")
    (return-from parse-upsert-clause (values nil nil nil nil nil)))
  (let* ((first (parse-one-upsert-clause))
         (prev-target (first first))
         (extra nil))
    (do ()
        ((not (kw-p (peek) "on")))
      (when (eq prev-target :any)
        (syntax-err "ON CONFLICT without a target must be the last clause"))
      (next-tok)
      (let ((cl (parse-one-upsert-clause)))
        (setq prev-target (first cl))
        (push cl extra)))
    (values (first first) (second first) (third first) (fourth first)
            (nreverse extra))))

(defun parse-insert-body (or-clause)
  "Parse `INTO tbl [(cols)] VALUES ... | SELECT ... | DEFAULT VALUES
[ON CONFLICT ...] [RETURNING ...]' after the INSERT [OR ...] / REPLACE introducer."
  (expect-kw "into")
  (let ((table (parse-table-name "table name"))
        (columns nil) (rows nil) (query nil) (default-values nil)
        (target nil) (action nil) (sets nil) (uwhere nil) (extra nil)
        (returning nil))
    (when (and (punct-p (peek) "(")
               (not (kw-p (peek 1) "select"))
               (not (kw-p (peek 1) "with")))
      (next-tok)
      (setq columns (parse-name-list))
      (expect-punct ")"))
    (cond
      ((accept-kw "values")
       (do ((more t))
           ((not more))
         (expect-punct "(")
         (let ((row (if (punct-p (peek) ")") nil (parse-expr-list))))
           (expect-punct ")")
           (push row rows))
         (setq more (accept-punct ",")))
       (setq rows (nreverse rows)))
      ((or (kw-p (peek) "select") (kw-p (peek) "with"))
       (setq query (parse-select)))
      ((accept-kw "default")
       (expect-kw "values")
       (setq rows (list nil)
             default-values t))
      (t (syntax-err "expected VALUES or SELECT in INSERT")))
    (multiple-value-setq (target action sets uwhere extra) (parse-upsert-clause))
    (when (accept-kw "returning")
      (setq returning (parse-returning-list)))
    (make-stmt-insert :table table :columns columns :rows rows :query query
                      :or-clause or-clause :upsert-target target
                      :upsert-action action :upsert-sets sets
                      :upsert-where uwhere :extra-conflicts extra
                      :default-values default-values :returning returning)))

(defun parse-insert ()
  (let ((or-clause nil))
    (cond
      ;; bare REPLACE INTO ... is spelled INSERT OR REPLACE INTO ...
      ((accept-kw "replace") (setq or-clause :replace))
      (t
       (expect-kw "insert")
       (when (accept-kw "or")
         (cond ((accept-kw "ignore") (setq or-clause :ignore))
               ((accept-kw "replace") (setq or-clause :replace))
               ((accept-kw "abort") (setq or-clause :abort))
               ((accept-kw "fail") (setq or-clause :fail))
               ((accept-kw "rollback") (setq or-clause :rollback))
               (t (syntax-err "expected IGNORE, REPLACE, ABORT, FAIL or ROLLBACK after OR"))))))
    (parse-insert-body or-clause)))

(defun parse-update ()
  (expect-kw "update")
  (let ((table (parse-table-name "table name"))
        (alias nil) (sets nil) (from nil) (where nil) (returning nil))
    (setq alias (parse-opt-alias))
    (expect-kw "set")
    (setq sets (parse-assignment-list))
    (when (accept-kw "from") (setq from (parse-from-clause)))
    (when (accept-kw "where") (setq where (parse-expr)))
    (when (accept-kw "returning") (setq returning (parse-returning-list)))
    (make-stmt-update :table table :alias alias :sets sets :where where
                      :from from :returning returning)))

(defun parse-delete ()
  (expect-kw "delete")
  (expect-kw "from")
  (let ((table (parse-table-name "table name"))
        (alias nil) (where nil) (returning nil))
    (setq alias (parse-opt-alias))
    (when (accept-kw "where") (setq where (parse-expr)))
    (when (accept-kw "returning") (setq returning (parse-returning-list)))
    (make-stmt-delete :table table :alias alias :where where
                      :returning returning)))

(defun parse-values-rows ()
  "Parse the parenthesised row list of a VALUES clause: `(e, ...), (e, ...)'."
  (do ((more t) (rows nil))
      ((not more) (nreverse rows))
    (expect-punct "(")
    (let ((row (if (punct-p (peek) ")") nil (parse-expr-list))))
      (expect-punct ")")
      (push row rows))
    (setq more (accept-punct ","))))

(defun parse-values-statement ()
  "Parse a standalone `VALUES (...), (...)' query statement.  Every row must
have the same number of terms (checked where the rows are evaluated)."
  (expect-kw "values")
  (make-stmt-values :rows (parse-values-rows)))

;;;; ---------------------------------------------------------------------------
;;;; DDL
;;;; ---------------------------------------------------------------------------

(defun parse-if-not-exists ()
  (if (accept-kw "if")
      (progn (expect-kw "not") (expect-kw "exists") t)
      nil))

(defun parse-if-exists ()
  (if (accept-kw "if")
      (progn (expect-kw "exists") t)
      nil))

(defparameter *col-constraint-words*
  '("primary" "not" "null" "unique" "default" "check" "references" "collate"
    "constraint" "autoincrement" "generated" "as" "always" "stored" "virtual"
    "deferrable" "initially" "on" "match" "references"))

(defun col-constraint-start-p (tok)
  (and (eq (token-kind tok) :ident)
       (member (token-val tok) *col-constraint-words* :test #'string=)
       t))

(defun parse-check-expr ()
  "Parse the parenthesized expression of a CHECK constraint."
  (expect-punct "(")
  (let ((e (parse-expr)))
    (expect-punct ")")
    e))

(defun parse-references-clause ()
  "Parse `REFERENCES parent [(col, ...)] [MATCH name] [ON DELETE action]
[ON UPDATE action] [[NOT] DEFERRABLE [INITIALLY DEFERRED|IMMEDIATE]]'.
Returns an FK-DEF describing the reference."
  (let ((parent (parse-table-name "referenced table name"))
        (pcols nil)
        (on-delete :no-action)
        (on-update :no-action)
        (deferrable nil)
        (initially-deferred nil))
    (when (accept-punct "(")
      (setq pcols (parse-name-list))
      (expect-punct ")"))
    (do ((more t))
        ((not more))
      (cond
        ((accept-kw "on")
         (cond
           ((accept-kw "delete")
            (setq on-delete (parse-fk-action "DELETE")))
           ((accept-kw "update")
            (setq on-update (parse-fk-action "UPDATE")))
           (t (syntax-err "expected DELETE or UPDATE after ON"))))
        ((accept-kw "match")
         ;; SQLite parses MATCH <name> and ignores the name
         (parse-name "MATCH name"))
        ((accept-kw "not")
         (expect-kw "deferrable")
         (setq deferrable nil initially-deferred nil))
        ((accept-kw "deferrable")
         (setq deferrable t)
         (when (accept-kw "initially")
           (cond ((accept-kw "deferred") (setq initially-deferred t))
                 ((accept-kw "immediate") (setq initially-deferred nil))
                 (t (syntax-err "expected DEFERRED or IMMEDIATE after INITIALLY")))))
        (t (setq more nil))))
    (make-fk-def :parent parent :cols pcols :on-delete on-delete
                 :on-update on-update
                 :deferrable deferrable
                 :initially-deferred (and deferrable initially-deferred))))

(defun parse-fk-action (what)
  "Parse the referential action of an ON DELETE / ON UPDATE clause."
  (cond
    ((accept-kw "cascade") :cascade)
    ((accept-kw "restrict") :restrict)
    ((accept-kw "set")
     (cond ((accept-kw "null") :set-null)
           ((accept-kw "default") :set-default)
           (t (syntax-err "expected NULL or DEFAULT after SET"))))
    ((accept-kw "no") (expect-kw "action") :no-action)
    (t (syntax-err "expected a referential action after ON ~A" what))))

(defun parse-generated-column-tail ()
  "Parse the `( <expr> )' of a generated column; returns (values EXPR TEXT)."
  (expect-punct "(")
  (let* ((start *tpos*)
         (e (parse-expr))
         (txt (token-span-full-text start)))
    (expect-punct ")")
    (values e txt)))

(defun parse-col-def ()
  (let ((name (parse-name "column name"))
        (type "BLOB")
        (type-given nil)
        (notnull nil) (pk nil) (pk-desc nil) (uniq nil) (default nil)
        (default-text nil) (autoincrement nil)
        (checks nil) (refs nil)
        (collation "BINARY")
        (gen-expr nil) (gen-text nil) (gen-stored nil))
    (when (and (name-token-p (peek)) (not (col-constraint-start-p (peek))))
      (setq type (parse-type-name-raw)
            type-given t))
    (do ((more t))
        ((not more))
      (cond
        ((accept-kw "primary")
         (expect-kw "key")
         (setq pk t)
         (cond ((accept-kw "asc") (setq pk-desc nil))
               ((accept-kw "desc") (setq pk-desc t))))
        ((accept-kw "not") (expect-kw "null") (setq notnull t))
        ((accept-kw "null") nil)
        ((accept-kw "unique") (setq uniq t))
        ((accept-kw "default")
         ;; keep the DEFAULT's own source text: PRAGMA table_info echoes it
         (let ((start *tpos*))
           (setq default (parse-expr)
                 default-text (token-span-full-text start))))
        ((accept-kw "constraint") (parse-name "constraint name"))
        ((accept-kw "autoincrement") (setq autoincrement t))
        ((accept-kw "check") (push (parse-check-expr) checks))
        ((accept-kw "references")
         (let* ((ref (parse-references-clause))
                (pcols (fk-def-cols ref)))
           (when (and pcols (/= (length pcols) 1))
             (error 'sql-runtime-error :code "42000"
                    :message (format nil "foreign key on ~A should reference only one column of table ~A"
                                     name (fk-def-parent ref))))
           (push ref refs)))
        ((accept-kw "collate") (setq collation (parse-collation-name)))
        ((accept-kw "generated")
         (accept-kw "always")
         (expect-kw "as")
         (multiple-value-setq (gen-expr gen-text) (parse-generated-column-tail)))
        ((accept-kw "as")
         (multiple-value-setq (gen-expr gen-text) (parse-generated-column-tail)))
        ((accept-kw "stored") (setq gen-stored t))
        ((accept-kw "virtual") (setq gen-stored nil))
        (t (setq more nil))))
    (when autoincrement
      (unless (and pk (string-equal type "INTEGER"))
        (error 'sql-runtime-error :code "42601"
               :message "AUTOINCREMENT is only allowed on an INTEGER PRIMARY KEY")))
    (when (and gen-expr (null gen-text))
      (setq gen-text ""))
    (make-col-def :name name :type type :not-null (or notnull pk)
                  :primary-key pk :unique uniq :default default
                  :default-text default-text
                  :not-null-declared notnull
                  :type-given type-given
                  :collation collation
                  :generated-expr gen-expr
                  :generated-text gen-text
                  :generated-stored-p gen-stored
                  :pk-ordinal (if pk 1 nil)
                  :pk-desc pk-desc
                  :autoincrement autoincrement
                  :checks (nreverse checks)
                  :references (nreverse refs))))

(defun parse-single-key-column (cols kind)
  (when (/= (length cols) 1)
    (unsupported "composite ~A constraints are not supported" kind))
  (first cols))

(defun parse-indexed-column-name ()
  "Parse `col [COLLATE name] [ASC|DESC]' inside a table-level PK / UNIQUE list.
Returns (values NAME DESC-P)."
  (let ((name (parse-name "column name"))
        (desc nil))
    (when (accept-kw "collate")
      (parse-collation-name))
    (cond ((accept-kw "asc") (setq desc nil))
          ((accept-kw "desc") (setq desc t)))
    (values name desc)))

(defun parse-table-constraint (mark-pk mark-uniques)
  "Parse a table level PRIMARY KEY / UNIQUE constraint; return updated marks.
MARK-PK is the list of (COLUMN-NAME . DESC-P) pairs (in key order),
MARK-UNIQUES the accumulated list of UNIQUE column-name lists."
  (cond
    ((accept-kw "primary")
     (expect-kw "key")
     (expect-punct "(")
     (let ((cols nil) (go-on t))
       (do ()
           ((not go-on) (setq cols (nreverse cols)))
         (multiple-value-bind (nm desc) (parse-indexed-column-name)
           (push (cons nm desc) cols))
         (setq go-on (accept-punct ",")))
       (expect-punct ")")
       (values cols mark-uniques)))
    ((accept-kw "unique")
     (expect-punct "(")
     (let ((cols nil) (go-on t))
       (do ()
           ((not go-on) (setq cols (nreverse cols)))
         (multiple-value-bind (nm desc) (parse-indexed-column-name)
           (declare (ignore desc))
           (push nm cols))
         (setq go-on (accept-punct ",")))
       (expect-punct ")")
       (values mark-pk (cons cols mark-uniques))))
    (t (unsupported "table CONSTRAINT form is not supported"))))

(defun parse-table-foreign-key ()
  "Parse `FOREIGN KEY (col, ...) REFERENCES parent [(pcol, ...)] [actions]'
after the FOREIGN keyword; return (list child-column-names FK-DEF)."
  (expect-kw "key")
  (expect-punct "(")
  (let ((fcols (parse-name-list)))
    (expect-punct ")")
    (expect-kw "references")
    (let* ((ref (parse-references-clause))
           (pcols (fk-def-cols ref)))
      (when (and pcols (/= (length fcols) (length pcols)))
        (error 'sql-runtime-error :code "42000"
               :message "number of columns in foreign key does not match the number of columns in the referenced table"))
      (list fcols ref))))

(defun parse-create-table (temp)
  (let ((ine (parse-if-not-exists))
        (name nil)
        (cols nil)
        (mark-pk nil)
        (mark-uniques nil)
        (uniques nil)
        (table-checks nil)
        (table-fks nil)
        (strict nil)
        (without-rowid nil))
    (setq name (parse-table-name "table name"))
    (when (and temp (position #\. name))
      (unsupported "schema-qualified temporary table names are not supported"))
    (when (accept-kw "as")
      ;; CREATE TABLE [IF NOT EXISTS] name AS SELECT ...
      (return-from parse-create-table
        (make-stmt-create-table-as :name name :if-not-exists ine :temp temp
                                   :query (parse-select))))
    (expect-punct "(")
    (do ((more t))
        ((not more))
      (let ((tok (peek)))
        ;; every table-level constraint may carry a CONSTRAINT name prefix
        (when (kw-p tok "constraint")
          (next-tok)
          (parse-name "constraint name")
          (setq tok (peek)))
        (cond
          ((kw-p tok "primary")
           (multiple-value-setq (mark-pk mark-uniques)
             (parse-table-constraint mark-pk mark-uniques)))
          ((kw-p tok "unique")
           (multiple-value-setq (mark-pk mark-uniques)
             (parse-table-constraint mark-pk mark-uniques)))
          ((kw-p tok "check")
           (next-tok)
           (push (parse-check-expr) table-checks))
          ((kw-p tok "foreign")
           (next-tok)
           (push (parse-table-foreign-key) table-fks))
          (t (push (parse-col-def) cols))))
      (setq more (accept-punct ",")))
    (expect-punct ")")
    ;; table options after the column list: STRICT / WITHOUT ROWID, comma
    ;; separated in either order
    (let ((go-on t))
      (do ()
          ((not go-on))
        (cond
          ((and (kw-p (peek) "without") (kw-p (peek 1) "rowid"))
           (next-tok) (next-tok)
           (setq without-rowid t)
           (unless (accept-punct ",") (setq go-on nil)))
          ((kw-p (peek) "strict")
           (next-tok)
           (setq strict t)
           (unless (accept-punct ",") (setq go-on nil)))
          (t (setq go-on nil)))))
    (setq cols (nreverse cols))
    (when mark-pk
      (let ((seen (make-hash-table :test 'equal))
            (ord 0))
        (dolist (entry mark-pk)
          (let ((nm (car entry))
                (desc (cdr entry)))
            (incf ord)
            (when (nth-value 1 (gethash nm seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "duplicate column name: ~A" nm)))
            (setf (gethash nm seen) t)
            (let ((col (find nm cols :key #'col-def-name :test #'string=)))
              (cond ((null col)
                     (unsupported "PRIMARY KEY names unknown column ~A" nm))
                    ((col-def-primary-key col)
                     (unsupported "table ~A has more than one primary key" name))
                    (t (setf (col-def-primary-key col) t
                             (col-def-not-null col) t
                             (col-def-pk-ordinal col) ord
                             (col-def-pk-desc col) desc))))))))
    (dolist (ulist (nreverse mark-uniques))
      (dolist (nm ulist)
        (unless (find nm cols :key #'col-def-name :test #'string=)
          (unsupported "UNIQUE constraint names unknown column ~A" nm)))
      (if (= (length ulist) 1)
          (setf (col-def-unique (find (first ulist) cols
                                      :key #'col-def-name :test #'string=))
                t)
          (push (copy-list ulist) uniques)))
    ;; AUTOINCREMENT requires exactly one INTEGER PRIMARY KEY column
    (let ((auto-cols nil)
          (pk-cols nil))
      (dolist (c cols)
        (when (col-def-autoincrement c) (push c auto-cols))
        (when (col-def-primary-key c) (push c pk-cols)))
      (when auto-cols
        (unless (and (= (length auto-cols) 1)
                     (= (length pk-cols) 1)
                     (eq (first auto-cols) (first pk-cols)))
          (error 'sql-runtime-error :code "42601"
                 :message "AUTOINCREMENT is only allowed on an INTEGER PRIMARY KEY"))))
    ;; Single-column table-level FOREIGN KEYs are attached to their child
    ;; column definition and enforced like column-level ones; composite
    ;; FOREIGN KEYs are stored on stmt-create-table-foreign-keys as
    ;; (child-column-names fk-def) because fk-def has no child-cols slot.
    (let ((composite-fks nil))
      (dolist (fk (nreverse table-fks))
        (let ((fcols (first fk))
              (ref (second fk)))
          (dolist (nm fcols)
            (unless (find nm cols :key #'col-def-name :test #'string=)
              (error 'sql-runtime-error :code "42703"
                     :message (format nil "unknown column \"~A\" in foreign key definition" nm))))
          (if (= (length fcols) 1)
              (let ((col (find (first fcols) cols :key #'col-def-name :test #'string=)))
                (setf (col-def-references col)
                      (append (col-def-references col) (list ref))))
              (push (list fcols ref) composite-fks))))
      (make-stmt-create-table :name name :columns cols :if-not-exists ine
                              :temp temp
                              :uniques (nreverse uniques)
                              :checks (nreverse table-checks)
                              :strict strict
                              :without-rowid without-rowid
                              :foreign-keys (nreverse composite-fks)))))

(defvar *index-key-context* nil
  "T while parsing the key list of CREATE INDEX (see PARSE-PREFIX).")

(defun parse-index-key ()
  "Parse one CREATE INDEX key: an expression optionally followed by ASC/DESC.
Returns (values EXPRESSION SOURCE-TEXT)."
  (let* ((start *tpos*)
         (e (let ((*index-key-context* t)) (parse-expr)))
         (txt (token-span-full-text start)))
    (cond ((accept-kw "asc") nil)
          ((accept-kw "desc") nil))
    (values e txt)))

(defun parse-index-key-list ()
  "Parse the comma separated key list of CREATE INDEX into (EXPRS . TEXTS)."
  (let ((exprs nil)
        (texts nil)
        (go-on t))
    (do ()
        ((not go-on))
      (multiple-value-bind (e txt) (parse-index-key)
        (push e exprs)
        (push txt texts))
      (setq go-on (accept-punct ",")))
    (cons (nreverse exprs) (nreverse texts))))

(defun parse-create-view (temp)
  "Parse `VIEW [IF NOT EXISTS] name [(cols)] AS <select>' after CREATE [TEMP] VIEW."
  (let ((ine (parse-if-not-exists))
        (name (parse-name "view name"))
        (columns nil))
    (when (accept-punct ".")
      (unsupported "schema-qualified view names are not supported"))
    (when (accept-punct "(")
      (setq columns (parse-name-list))
      (expect-punct ")"))
    (expect-kw "as")
    (let* ((start *tpos*)
           (query (parse-select))
           (text (token-span-full-text start)))
      (declare (ignore query))
      (when (or (null text) (= (length text) 0))
        (syntax-err "CREATE VIEW requires a SELECT statement"))
      (make-stmt-create-view :name name :query-text text
                             :temp temp :if-not-exists ine
                             :columns columns))))

(defun parse-create-trigger (temp start-idx)
  "Parse `TRIGGER [IF NOT EXISTS] name [BEFORE|AFTER|INSTEAD OF]
(INSERT|DELETE|UPDATE [OF cols]) ON tbl [FOR EACH ROW] [WHEN expr]
BEGIN stmt; ... END' after CREATE [TEMP] TRIGGER.  START-IDX is the token
index of CREATE, so the whole statement's source text can be captured for
the catalog."
  (expect-kw "trigger")
  (let ((ine (parse-if-not-exists))
        (name nil)
        (table nil)
        (timing nil)
        (event nil)
        (ofcols nil)
        (when-expr nil)
        (body nil)
        (body-text nil))
    (setq name (parse-name "trigger name"))
    (when (accept-punct ".")
      (unsupported "schema-qualified trigger names are not supported"))
    (cond ((accept-kw "before") (setq timing :before))
          ((accept-kw "after") (setq timing :after))
          ((and (kw-p (peek) "instead") (kw-p (peek 1) "of"))
           (next-tok) (next-tok)
           (setq timing :instead-of))
          (t (setq timing :before)))
    (cond ((accept-kw "insert") (setq event :insert))
          ((accept-kw "delete") (setq event :delete))
          ((accept-kw "update")
           (setq event :update)
           (when (accept-kw "of")
             (setq ofcols (parse-name-list))))
          (t (syntax-err "expected INSERT, UPDATE or DELETE in CREATE TRIGGER")))
    (expect-kw "on")
    (setq table (parse-name "table name"))
    (when (accept-punct ".")
      (unsupported "schema-qualified trigger target tables are not supported"))
    (when (accept-kw "for")
      (cond ((and (accept-kw "each") (accept-kw "row")) nil)
            ((and (kw-p (peek) "each") (kw-p (peek 1) "statement"))
             (next-tok) (next-tok)
             (unsupported "FOR EACH STATEMENT triggers are not supported"))
            (t (syntax-err "expected EACH ROW after FOR"))))
    (when (accept-kw "when")
      (setq when-expr (parse-expr)))
    (expect-kw "begin")
    (let ((*trigger-parse-depth* t))
      (do ()
          ((kw-p (peek) "end"))
        (when (eof-p (peek))
          (syntax-err "expected END to close the trigger body"))
        (let ((st (parse-statement)))
          (unless (or (stmt-select-p st) (stmt-setop-p st) (stmt-with-p st)
                      (stmt-values-p st) (stmt-insert-p st) (stmt-update-p st)
                      (stmt-delete-p st))
            (syntax-err "statement is not allowed inside a trigger body"))
          (push st body))
        (unless (accept-punct ";")
          (syntax-err "expected \";\" after trigger body statement"))))
    (expect-kw "end")
    (setq body (nreverse body))
    (when (null body)
      (syntax-err "trigger body must contain at least one statement"))
    (setq body-text (token-span-full-text start-idx))
    (make-stmt-create-trigger :name name :table table :timing timing
                              :event event :of-columns ofcols :when when-expr
                              :body-stmts body :body-text body-text
                              :temp temp :if-not-exists ine)))

(defun parse-virtual-table-arg ()
  "Parse one argument of a virtual table module call: either a column name
(optionally followed by UNINDEXED), a single-quoted literal argument (e.g.
fts3tokenize('unicode61') or fts5vocab('docs', 'row')), or a `key = value'
module option.  Returns (:column . NAME) or (:option . (KEY . VALUE))."
  (let ((tok (peek)))
    (cond
      ((eq (token-kind tok) :str)
       (next-tok)
       (accept-kw "unindexed")
       (cons :column (token-val tok)))
      ((name-token-p tok)
       (let ((nm (parse-name "virtual table argument")))
         (cond
           ((accept-punct "=")
            (let ((v (peek)))
              (cond ((eq (token-kind v) :str) (next-tok)
                     (cons :option (cons nm (token-val v))))
                    ((name-token-p v) (next-tok)
                     (cons :option (cons nm (token-val v))))
                    ((eq (token-kind v) :int) (next-tok)
                     (cons :option (cons nm (format nil "~D" (token-val v)))))
                    (t (syntax-err "expected a virtual table option value")))))
           ((accept-kw "unindexed") (cons :column nm))
           (t (cons :column nm)))))
      (t (syntax-err "expected a virtual table argument")))))

(defun parse-create-virtual-table (temp)
  "Parse `VIRTUAL TABLE [IF NOT EXISTS] name USING module[(args)]' after
CREATE [TEMP] VIRTUAL."
  (expect-kw "virtual")
  (expect-kw "table")
  (let ((ine (parse-if-not-exists))
        (name (parse-name "virtual table name"))
        (module nil)
        (cols nil)
        (opts nil))
    (when (accept-punct ".")
      (unsupported "schema-qualified virtual table names are not supported"))
    (expect-kw "using")
    (setq module (string-downcase (parse-name "module name")))
    (when (accept-punct "(")
      (unless (punct-p (peek) ")")
        (do ((more t))
            ((not more))
          (let ((arg (parse-virtual-table-arg)))
            (if (eq (car arg)
                    :option)
                (push (cdr arg) opts)
                (push (cdr arg) cols)))
          (setq more (accept-punct ","))))
      (expect-punct ")"))
    (make-stmt-create-virtual-table :name name :module module
                                    :columns (nreverse cols)
                                    :options (nreverse opts)
                                    :if-not-exists ine :temp temp)))

(defun parse-create ()
  (let ((start (progn (expect-kw "create") (1- *tpos*)))
        (unique nil)
        (temp nil))
    (when (accept-kw "unique") (setq unique t))
    (when (or (accept-kw "temp") (accept-kw "temporary")) (setq temp t))
    (cond
      ((accept-kw "table")
       (when unique (syntax-err "UNIQUE is not valid before TABLE"))
       (parse-create-table temp))
      ((accept-kw "index")
       (when temp (unsupported "temporary indexes are not supported"))
       (let ((ine (parse-if-not-exists))
             (name nil) (table nil) (cols nil)
             (pred nil) (ptext nil)
             (key-exprs nil) (key-texts nil))
         (setq name (parse-name "index name"))
         (expect-kw "on")
         (setq table (parse-table-name "table name"))
         (expect-punct "(")
         (let ((kl (parse-index-key-list)))
           (setq key-exprs (car kl) key-texts (cdr kl)))
         (expect-punct ")")
         (when (accept-kw "where")
           (let ((start *tpos*))
             (setq pred (parse-expr)
                   ptext (token-span-full-text start))))
         ;; a key list made only of plain column names keeps the simple-column
         ;; index representation; anything else becomes an expression index
         (if (every (lambda (e) (and (col-expr-p e) (null (col-expr-table e))))
                    key-exprs)
             (setq cols (mapcar #'col-expr-name key-exprs)
                   key-exprs nil
                   key-texts nil)
             (setq cols nil))
         (make-stmt-create-index :name name :table table :columns cols
                                 :unique unique :if-not-exists ine
                                 :predicate pred :predicate-text ptext
                                 :key-exprs key-exprs
                                 :key-texts key-texts)))
      ((accept-kw "view")
       (when unique (unsupported "UNIQUE is not valid for VIEW"))
       (parse-create-view temp))
      ((kw-p (peek) "trigger")
       (when unique (syntax-err "UNIQUE is not valid before TRIGGER"))
       (parse-create-trigger temp start))
      ((kw-p (peek) "virtual")
       (when unique (syntax-err "UNIQUE is not valid before VIRTUAL"))
       (parse-create-virtual-table temp))
      (t (syntax-err "expected TABLE, INDEX or VIEW after CREATE")))))

(defun parse-alter ()
  (expect-kw "alter")
  (expect-kw "table")
  (let ((table (parse-table-name "table name")))
    (cond
      ((accept-kw "add")
       (accept-kw "column")
       (make-stmt-alter-add :table table :col (parse-col-def)))
      ((accept-kw "rename")
       (cond
         ((accept-kw "to")
          (make-stmt-alter-rename-table :table table
                                        :new-name (parse-name "new table name")))
         ((accept-kw "column")
          (let ((old (parse-name "column name")))
            (expect-kw "to")
            (make-stmt-alter-rename-column :table table :old-name old
                                           :new-name (parse-name "new column name"))))
         (t (syntax-err "expected TO or COLUMN after ALTER TABLE ... RENAME"))))
      ((accept-kw "drop")
       (cond
         ((kw-p (peek) "constraint")
          (unsupported "ALTER TABLE ... DROP CONSTRAINT is not supported"))
         (t
          (accept-kw "column")
          (make-stmt-alter-drop-column :table table
                                       :col (parse-name "column name")))))
      (t (syntax-err "expected ADD COLUMN or RENAME after ALTER TABLE")))))

(defun parse-drop ()
  (expect-kw "drop")
  (cond
    ((accept-kw "table")
     (let ((ie (parse-if-exists)))
       (make-stmt-drop-table :name (parse-table-name "table name") :if-exists ie)))
    ((accept-kw "index")
     (let ((ie (parse-if-exists)))
       (make-stmt-drop-index :name (parse-table-name "index name") :if-exists ie)))
    ((accept-kw "view")
     (let ((ie (parse-if-exists))
           (name (parse-name "view name")))
       (when (accept-punct ".")
         (unsupported "schema-qualified view names are not supported"))
       (make-stmt-drop-view :name name :if-exists ie)))
    ((accept-kw "trigger")
     (let ((ie (parse-if-exists))
           (name (parse-name "trigger name")))
       (when (accept-punct ".")
         (unsupported "schema-qualified trigger names are not supported"))
       (make-stmt-drop-trigger :name name :if-exists ie)))
    (t (syntax-err "expected TABLE, INDEX or VIEW after DROP"))))

;;;; ---------------------------------------------------------------------------
;;;; Transactions
;;;; ---------------------------------------------------------------------------

(defun parse-tx ()
  (cond
    ((accept-kw "begin")
     (let ((mode nil))
       (cond
         ((accept-kw "deferred") (setq mode :deferred))
         ((accept-kw "immediate") (setq mode :immediate))
         ((accept-kw "exclusive") (setq mode :exclusive)))
       (let ((saw-tx (accept-kw "transaction")))
         (when (and (null mode) saw-tx)
           (cond
             ((accept-kw "deferred") (setq mode :deferred))
             ((accept-kw "immediate") (setq mode :immediate))
             ((accept-kw "exclusive") (setq mode :exclusive)))))
       (make-stmt-begin :mode (or mode :deferred))))
    ((accept-kw "commit")
     (accept-kw "transaction")
     (make-stmt-commit))
    ((accept-kw "rollback")
     (accept-kw "transaction")
     (if (accept-kw "to")
         (progn (accept-kw "savepoint")
                (make-stmt-rollback-to :name (parse-name "savepoint name")))
         (make-stmt-rollback)))
    ((accept-kw "savepoint")
     (make-stmt-savepoint :name (parse-name "savepoint name")))
    ((accept-kw "release")
     (accept-kw "savepoint")
     (make-stmt-release :name (parse-name "savepoint name")))
    (t (syntax-err "expected a transaction statement"))))

;;;; ---------------------------------------------------------------------------
;;;; Session settings: SET / SHOW / RESET
;;;; ---------------------------------------------------------------------------
;;;
;;; These carry no SQL semantics beyond session configuration, so the value of a
;;; SET is kept as plain text (as PostgreSQL's GUC values are).  A SET value is
;;; read token by token up to the end of the statement so that lists such as
;;; `SET search_path TO public, pg_catalog' survive intact.

(defun parse-setting-name ()
  "Parse a configuration parameter name (optionally dotted), lower-cased."
  (let ((name (parse-name "configuration parameter name")))
    (do ()
        ((not (accept-punct ".")))
      (setq name (concatenate 'string name "."
                              (parse-name "configuration parameter name"))))
    name))

(defun parse-setting-value ()
  "Read the value of a SET clause up to the end of the statement.
Returns the value as text, or :DEFAULT for the DEFAULT keyword."
  (let ((parts nil))
    (do ()
        ((or (eof-p (peek)) (punct-p (peek) ";"))
         (when (null parts) (syntax-err "expected a value after SET"))
         (let ((parts (nreverse parts)))
           (if (and (null (cdr parts))
                    (eq (caar parts) :ident)
                    (string-equal (cdar parts) "default"))
               :default
               (render-setting-parts parts))))
      (let ((tok (next-tok)))
        (push (cond
                ((eq (token-kind tok) :str) (cons :word (token-val tok)))
                ((eq (token-kind tok) :int) (cons :word (format nil "~D" (token-val tok))))
                ((eq (token-kind tok) :float)
                 (cons :word (format nil "~A" (token-val tok))))
                ((eq (token-kind tok) :blob)
                 (cons :word (concatenate 'string "X'"
                                          (bytes-to-hex (token-val tok)) "'")))
                ((eq (token-kind tok) :qident) (cons :word (token-val tok)))
                ((eq (token-kind tok) :ident) (cons :ident (token-val tok)))
                ((and (eq (token-kind tok) :punct)
                      (string= (token-val tok) ","))
                 (cons :comma ","))
                (t (syntax-err "unexpected token ~S in SET value"
                               (token-val tok))))
              parts)))))

(defun render-setting-parts (parts)
  "Flatten PARSED value tokens into one configuration value string."
  (let ((out ""))
    (dolist (p parts out)
      (let ((text (cdr p)))
        (cond ((string= out "") (setq out text))
              ((string= text ",") (setq out (concatenate 'string out ",")))
              (t (setq out (concatenate 'string out " " text))))))))

(defun parse-set ()
  (expect-kw "set")
  ;; optional scope word: SET SESSION x = 1 / SET LOCAL x = 1
  (cond ((accept-kw "session") nil)
        ((accept-kw "local") nil))
  (let ((name (parse-setting-name)))
    (cond ((accept-punct "=") nil)
          ((accept-kw "to") nil)
          (t (syntax-err "expected \"=\" or TO after SET ~A" name)))
    (let ((value (parse-setting-value)))
      (make-stmt-set :name name
                     :value (if (eq value :default) nil value)))))

(defun parse-show ()
  (expect-kw "show")
  (make-stmt-show :name (parse-setting-name)))

(defun parse-reset ()
  (expect-kw "reset")
  (make-stmt-reset :name (parse-setting-name)))

;;;; ---------------------------------------------------------------------------
;;;; PRAGMA (SQLite compatibility)
;;;; ---------------------------------------------------------------------------
;;;
;;; PRAGMA is written in the two SQLite spellings:
;;;   PRAGMA name = value        -- set
;;;   PRAGMA name(value)         -- set
;;;   PRAGMA name                -- query (returns one row)
;;; The pragma name is lower-cased like every other identifier; a leading
;;; "main." schema qualifier is accepted and ignored.

(defun parse-pragma-name ()
  "A pragma name, keeping any `schema.' prefix (e.g. \"aux.table_info\")."
  (let ((name (parse-name "pragma name")))
    (do ()
        ((not (accept-punct ".")))
      (setq name (concatenate 'string name "."
                              (parse-name "pragma name"))))
    name))

(defun parse-pragma-value ()
  "One PRAGMA value (a bare word, a signed number or a string) as text."
  (let ((tok (peek)))
    (cond
      ((eof-p tok) (syntax-err "expected a value after PRAGMA"))
      ((punct-p tok "-")
       (next-tok)
       (let ((n (next-tok)))
         (unless (eq (token-kind n) :int)
           (syntax-err "expected a number after \"-\" in a PRAGMA value"))
         (format nil "-~D" (token-val n))))
      (t
       (let* ((tk (next-tok))
              (kind (token-kind tk)))
         (cond
           ((eq kind :int) (format nil "~D" (token-val tk)))
           ((eq kind :float) (format nil "~A" (token-val tk)))
           ((or (eq kind :ident) (eq kind :qident) (eq kind :str))
            (token-val tk))
           (t (syntax-err "unexpected PRAGMA value ~S" (token-val tk)))))))))

(defun parse-pragma-arg ()
  "The parenthesised PRAGMA argument: a possibly dotted object name
(`PRAGMA table_info(aux.t)') or any other single PRAGMA value."
  (if (and (name-token-p (peek))
           (punct-p (peek 1) ".")
           (name-token-p (peek 2)))
      (parse-table-name "pragma argument")
      (parse-pragma-value)))

(defun parse-pragma ()
  (expect-kw "pragma")
  (let ((name (parse-pragma-name)))
    (cond
      ((accept-punct "=")
       (make-stmt-pragma :name name :value (parse-pragma-value)))
      ((accept-punct "(")
       (let ((v (if (punct-p (peek) ")") nil (parse-pragma-arg))))
         (expect-punct ")")
         (make-stmt-pragma :name name :value v)))
      (t (make-stmt-pragma :name name :value nil)))))

;;;; ---------------------------------------------------------------------------
;;;; WITH (common table expressions)
;;;; ---------------------------------------------------------------------------
;;;
;;; WITH [RECURSIVE] name [(cols)] AS (query), name2 AS (query) <select>.  The
;;; RECURSIVE flag is recorded on every CTE of the clause; it only permits a CTE
;;; to reference itself (the executor decides whether the query really recurses).

(defun parse-cte-def (recursive)
  (let ((name (parse-name "CTE name"))
        (cols nil))
    (when (accept-punct "(")
      (setq cols (parse-name-list))
      (expect-punct ")"))
    (expect-kw "as")
    (cond ((accept-kw "not") (expect-kw "materialized"))
          ((accept-kw "materialized") nil))
    (expect-punct "(")
    (let ((q (parse-select)))
      (expect-punct ")")
      (make-cte-def :name name :columns cols :query q :recursive recursive))))

(defun parse-with (&optional allow-dml)
  (expect-kw "with")
  (let ((recursive nil)
        (ctes nil))
    ;; `recursive' is the WITH modifier only when it is not itself the CTE name
    ;; (a CTE called RECURSIVE is followed by its column list or by AS).
    (when (and (kw-p (peek) "recursive")
               (not (kw-p (peek 1) "as"))
               (not (punct-p (peek 1) "(")))
      (next-tok)
      (setq recursive t))
    (do ((more t))
        ((not more))
      (push (parse-cte-def recursive) ctes)
      (setq more (accept-punct ",")))
    (let ((cte-list (nreverse ctes)))
      (cond
        ((and allow-dml (or (kw-p (peek) "insert") (kw-p (peek) "replace")))
         (let ((st (parse-insert)))
           (setf (stmt-insert-ctes st) cte-list)
           st))
        ((and allow-dml (kw-p (peek) "update"))
         (let ((st (parse-update)))
           (setf (stmt-update-ctes st) cte-list)
           st))
        ((and allow-dml (kw-p (peek) "delete"))
         (let ((st (parse-delete)))
           (setf (stmt-delete-ctes st) cte-list)
           st))
        (t
         (make-stmt-with :ctes cte-list :query (parse-select)))))))

(defun select-start-token-p (tok)
  "True when TOK starts a query: SELECT or a WITH clause."
  (or (kw-p tok "select") (kw-p tok "with")))

;;;; ---------------------------------------------------------------------------
;;;; SQLite administrative statements: EXPLAIN / VACUUM / REINDEX / ATTACH
;;;; ---------------------------------------------------------------------------
;;;
;;; None of these words is a reserved keyword: each is matched only in the
;;; statement-start position (or right after EXPLAIN), so a table, column or
;;; alias may still be called `vacuum', `explain', and so on.

(defun parse-explain ()
  "EXPLAIN [QUERY PLAN] <statement>.  The inner statement is parsed by the real
statement parser, so an invalid or unsupported inner statement is refused
exactly as it would be on its own."
  (expect-kw "explain")
  (let ((qp nil))
    (when (accept-kw "query")
      (expect-kw "plan")
      (setq qp t))
    (cond
      ((or (eof-p (peek)) (punct-p (peek) ";"))
       (syntax-err "expected a statement after EXPLAIN"))
      ((kw-p (peek) "explain")
       (syntax-err "nested EXPLAIN is not allowed")))
    (let ((inner (parse-statement)))
      (unless (or (eof-p (peek)) (punct-p (peek) ";"))
        (syntax-err "EXPLAIN takes exactly one statement"))
      (make-stmt-explain :inner inner :query-plan qp))))

(defun parse-vacuum ()
  "VACUUM [schema] [INTO expr]."
  (expect-kw "vacuum")
  (let ((schema nil)
        (into nil))
    (cond
      ((kw-p (peek) "into")
       (next-tok)
       (setq into (parse-expr)))
      ((name-token-p (peek))
       (setq schema (parse-name "schema name"))
       (when (accept-kw "into")
         (setq into (parse-expr)))))
    (make-stmt-vacuum :schema schema :into into)))

(defun parse-reindex ()
  "REINDEX [[schema.]name]."
  (expect-kw "reindex")
  (cond
    ((or (eof-p (peek)) (punct-p (peek) ";"))
     (make-stmt-reindex))
    ((name-token-p (peek))
     (let ((name (parse-name "object name")))
       (if (accept-punct ".")
           (make-stmt-reindex :schema name :name (parse-name "object name"))
           (make-stmt-reindex :name name))))
    (t (syntax-err "expected an object name after REINDEX"))))

(defun parse-attach ()
  "ATTACH [DATABASE] expr AS name."
  (expect-kw "attach")
  (accept-kw "database")
  (let ((target (parse-expr)))
    (expect-kw "as")
    (make-stmt-attach :target target :name (parse-name "database name"))))

(defun parse-detach ()
  "DETACH [DATABASE] name."
  (expect-kw "detach")
  (accept-kw "database")
  (make-stmt-detach :name (parse-name "database name")))

;;;; ---------------------------------------------------------------------------
;;;; Statements / entry points
;;;; ---------------------------------------------------------------------------

(defun parse-analyze ()
  "ANALYZE [[schema.]name]."
  (expect-kw "analyze")
  (cond
    ((or (eof-p (peek)) (punct-p (peek) ";"))
     (make-stmt-analyze))
    ((name-token-p (peek))
     (let ((name (parse-name "object name")))
       (if (accept-punct ".")
           (make-stmt-analyze :schema name :name (parse-name "object name"))
           (make-stmt-analyze :name name))))
    (t (syntax-err "expected an object name after ANALYZE"))))

(defparameter *unsupported-statement-words*
  '("truncate" "grant" "revoke" "merge" "call" "prepare"
    "execute" "deallocate" "copy" "do" "listen" "notify"))

(defparameter *statement-char-table*
  (let ((pairs '(("select" . :select)
                 ("with" . :with)
                 ("values" . :values)
                 ("pragma" . :pragma)
                 ("insert" . :insert)
                 ("replace" . :insert)
                 ("update" . :update)
                 ("delete" . :delete)
                 ("create" . :create)
                 ("alter" . :alter)
                 ("drop" . :drop)
                 ("set" . :set)
                 ("show" . :show)
                 ("reset" . :reset)
                 ("explain" . :explain)
                 ("vacuum" . :vacuum)
                 ("reindex" . :reindex)
                 ("analyze" . :analyze)
                 ("attach" . :attach)
                 ("detach" . :detach)
                 ("begin" . :tx)
                 ("commit" . :tx)
                 ("rollback" . :tx)
                 ("savepoint" . :tx)
                 ("release" . :tx))))
    (dolist (w *unsupported-statement-words*)
      (push (cons w :unsupported) pairs))
    (%build-char-bucket-table pairs)))

(defun parse-statement ()
  (let ((tok (peek)))
    (if (not (eq (token-kind tok) :ident))
        (syntax-err "expected a SQL statement")
        (let ((tag (%char-bucket-get *statement-char-table* (token-val tok))))
          (cond
            ((eq tag :select) (parse-select))
            ((eq tag :with) (parse-with t))
            ((eq tag :insert) (parse-insert))
            ((eq tag :update) (parse-update))
            ((eq tag :delete) (parse-delete))
            ((eq tag :values) (parse-select))
            ((eq tag :pragma) (parse-pragma))
            ((eq tag :create) (parse-create))
            ((eq tag :alter) (parse-alter))
            ((eq tag :drop) (parse-drop))
            ((eq tag :set) (parse-set))
            ((eq tag :show) (parse-show))
            ((eq tag :reset) (parse-reset))
            ((eq tag :explain) (parse-explain))
            ((eq tag :vacuum) (parse-vacuum))
            ((eq tag :reindex) (parse-reindex))
            ((eq tag :analyze) (parse-analyze))
            ((eq tag :attach) (parse-attach))
            ((eq tag :detach) (parse-detach))
            ((eq tag :tx) (parse-tx))
            ((eq tag :unsupported)
             (unsupported "statement ~A is not supported" (string-upcase (token-val tok))))
            (t (syntax-err "expected a SQL statement")))))))

(defun skip-semicolons ()
  (do () ((not (accept-punct ";")))))

(defun parse-sql-all (sql)
  "Parse SQL text into a list of statement AST nodes (may be empty)."
  (with-tokens (sql)
    (let ((stmts nil)
          (done nil))
      (do ()
          (done (nreverse stmts))
        (skip-semicolons)
        (if (eof-p (peek))
            (setq done t)
            (progn
              (push (parse-statement) stmts)
              (skip-semicolons)
              (unless (eof-p (peek))
                (syntax-err "expected \";\" or end of input"))))))))

(defun parse-sql (sql)
  "Parse SQL text containing exactly one statement."
  (let ((stmts (parse-sql-all sql)))
    (cond
      ((null stmts) (error 'sql-syntax-error :message "empty SQL statement"))
      ((null (cdr stmts)) (first stmts))
      (t (error 'sql-syntax-error
                :message "expected a single SQL statement, got multiple")))))

(defun parse-expr-string (sql)
  "Parse SQL text as a single expression."
  (with-tokens (sql)
    (let ((e (parse-expr)))
      (unless (eof-p (peek))
        (syntax-err "unexpected trailing input in expression"))
      e)))
