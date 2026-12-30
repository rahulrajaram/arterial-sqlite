(in-package #:asql.sql)
;;; SQL recursive-descent + precedence-climbing parser (M1)
;;;
;;; Written in a plain, portable style (DO/DOLIST only) to stay safe on
;;; Arterial as well as SBCL.

(defvar *tokens* nil "Current token vector.")
(defvar *tpos* 0 "Index of the current token.")

(defmacro with-tokens ((sql) &body body)
  `(let* ((*tokens* (coerce (tokenize ,sql) 'simple-vector))
          (*tpos* 0))
     ,@body))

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

(defun parse-expr-list ()
  (parse-comma-list #'parse-expr))

(defun parse-opt-alias ()
  (cond
    ((accept-kw "as") (parse-name "alias"))
    ((ident-token-p (peek)) (token-val (next-tok)))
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

;;;; ---------------------------------------------------------------------------
;;;; Expressions (precedence climbing)
;;;; ---------------------------------------------------------------------------

(defparameter *compare-ops*
  '(("=" . :eq) ("==" . :eq) ("!=" . :ne) ("<>" . :ne)
    ("<" . :lt) ("<=" . :le) (">" . :gt) (">=" . :ge)))

(defparameter *or-prec* 10)
(defparameter *and-prec* 20)
(defparameter *not-prec* 30)
(defparameter *cmp-prec* 40)
(defparameter *add-prec* 60)
(defparameter *mul-prec* 70)
(defparameter *concat-prec* 80)
(defparameter *unary-prec* 90)

(defun peek-infix ()
  "If the current token starts an infix operator, return (CLASS . PREC)."
  (let ((tok (peek)))
    (cond
      ((eq (token-kind tok) :ident)
       (let ((w (token-val tok)))
         (cond
           ((string= w "or") (cons :or *or-prec*))
           ((string= w "and") (cons :and *and-prec*))
           ((string= w "is") (cons :is *cmp-prec*))
           ((string= w "in") (cons :in *cmp-prec*))
           ((string= w "like") (cons :like *cmp-prec*))
           ((string= w "between") (cons :between *cmp-prec*))
           ((string= w "not")
            (let ((tok2 (peek 1)))
              (cond ((kw-p tok2 "in") (cons :not-in *cmp-prec*))
                    ((kw-p tok2 "like") (cons :not-like *cmp-prec*))
                    ((kw-p tok2 "between") (cons :not-between *cmp-prec*))
                    (t nil))))
           (t nil))))
      ((eq (token-kind tok) :punct)
       (let ((v (token-val tok)))
         (cond
           ((assoc v *compare-ops* :test #'string=) (cons :cmp *cmp-prec*))
           ((string= v "||") (cons :concat *concat-prec*))
           ((or (string= v "+") (string= v "-")) (cons :add *add-prec*))
           ((or (string= v "*") (string= v "/") (string= v "%")) (cons :mul *mul-prec*))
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
         (make-binary-expr :op (cdr (assoc text *compare-ops* :test #'string=))
                           :left left :right (parse-expr prec))))
      ((eq class :is)
       (next-tok)
       (let ((neg (accept-kw "not")))
         (cond
           ((accept-kw "null") (make-is-null-expr :arg left :not-p neg))
           ((accept-kw "distinct")
            (expect-kw "from")
            (make-is-distinct-expr :left left :right (parse-expr prec) :not-p neg))
           ((accept-kw "true")
            (make-binary-expr :op (if neg :ne :eq)
                              :left left :right (make-lit-expr :value 1)))
           ((accept-kw "false")
            (make-binary-expr :op (if neg :ne :eq)
                              :left left :right (make-lit-expr :value 0)))
           (t (syntax-err "expected NULL or DISTINCT FROM after IS")))))
      ((eq class :in) (next-tok) (parse-in-tail left nil))
      ((eq class :not-in) (next-tok) (expect-kw "in") (parse-in-tail left t))
      ((eq class :like) (next-tok) (parse-like-tail left nil))
      ((eq class :not-like) (next-tok) (expect-kw "like") (parse-like-tail left t))
      ((eq class :between) (next-tok) (parse-between-tail left nil (1+ (cdr info))))
      ((eq class :not-between)
       (next-tok) (expect-kw "between") (parse-between-tail left t (1+ (cdr info))))
      (t (syntax-err "unexpected infix operator")))))

(defun parse-between-tail (left notp min-prec)
  (let ((low (parse-expr min-prec)))
    (expect-kw "and")
    (make-between-expr :arg left :low low
                       :high (parse-expr min-prec) :not-p notp)))

(defun parse-like-tail (left notp)
  (let ((pattern (parse-expr (1+ *cmp-prec*)))
        (escape nil))
    (when (accept-kw "escape") (setq escape (parse-expr (1+ *cmp-prec*))))
    (make-like-expr :arg left :pattern pattern :escape escape :not-p notp)))

(defun parse-in-tail (left notp)
  (expect-punct "(")
  (if (kw-p (peek) "select")
      (let ((q (parse-select)))
        (expect-punct ")")
        (make-in-expr :arg left :items nil :query q :not-p notp))
      (let ((items (if (punct-p (peek) ")") nil (parse-expr-list))))
        (expect-punct ")")
        (make-in-expr :arg left :items items :query nil :not-p notp))))

(defun parse-prefix ()
  (let ((tok (peek)))
    (cond
      ((kw-p tok "not")
       (next-tok) (make-unary-expr :op :not :arg (parse-expr *not-prec*)))
      ((kw-p tok "exists")
       (next-tok)
       (expect-punct "(")
       (let ((q (parse-select)))
         (expect-punct ")")
         (make-exists-expr :query q :not-p nil)))
      ((kw-p tok "case") (parse-case))
      ((kw-p tok "cast") (parse-cast))
      ((kw-p tok "null") (next-tok) (make-lit-expr :value :null))
      ((kw-p tok "true") (next-tok) (make-lit-expr :value 1))
      ((kw-p tok "false") (next-tok) (make-lit-expr :value 0))
      ((punct-p tok "-")
       (next-tok) (make-unary-expr :op :neg :arg (parse-expr *unary-prec*)))
      ((punct-p tok "+")
       (next-tok) (make-unary-expr :op :plus :arg (parse-expr *unary-prec*)))
      ((punct-p tok "(")
       (next-tok)
       (if (kw-p (peek) "select")
           (let ((q (parse-select)))
             (expect-punct ")")
             (make-subquery-expr :query q))
           (let ((e (parse-expr)))
             (expect-punct ")")
             e)))
      ((eq (token-kind tok) :int) (next-tok) (make-lit-expr :value (token-val tok)))
      ((eq (token-kind tok) :float) (next-tok) (make-lit-expr :value (token-val tok)))
      ((eq (token-kind tok) :str) (next-tok) (make-lit-expr :value (token-val tok)))
      ((eq (token-kind tok) :blob) (next-tok) (make-lit-expr :value (token-val tok)))
      ((eq (token-kind tok) :param) (next-tok) (make-param-expr :index (token-val tok)))
      ((ident-token-p tok) (parse-ident-expr))
      (t (syntax-err "expected an expression")))))

(defun parse-ident-expr ()
  (let ((name (token-val (next-tok))))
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
      (t (make-col-expr :table nil :name name)))))

(defun parse-func-call (name)
  (expect-punct "(")
  (let ((distinct nil) (star nil) (args nil))
    (cond
      ((punct-p (peek) "*") (next-tok) (setq star t))
      ((punct-p (peek) ")") nil)
      (t
       (when (accept-kw "distinct") (setq distinct t))
       (setq args (parse-expr-list))))
    (expect-punct ")")
    (make-func-expr :name name :args args :distinct distinct :star star)))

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
    (let ((ty (parse-type-name)))
      (expect-punct ")")
      (make-cast-expr :arg e :type ty))))

;;;; ---------------------------------------------------------------------------
;;;; SELECT
;;;; ---------------------------------------------------------------------------

(defun parse-select-item ()
  (let ((expr (if (punct-p (peek) "*")
                  (progn (next-tok) (make-star-expr :table nil))
                  (parse-expr))))
    (make-select-item :expr expr :alias (parse-opt-alias))))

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
  "Parse a single SELECT without set operations or ORDER BY / LIMIT."
  (expect-kw "select")
  (let ((distinct nil)
        (columns nil) (from nil) (where nil) (group-by nil) (having nil))
    (cond ((accept-kw "distinct") (setq distinct t))
          ((accept-kw "all") nil))
    (setq columns (parse-select-list))
    (when (accept-kw "from") (setq from (parse-from-clause)))
    (when (accept-kw "where") (setq where (parse-expr)))
    (when (accept-kw "group")
      (expect-kw "by")
      (setq group-by (parse-expr-list)))
    (when (accept-kw "having") (setq having (parse-expr)))
    (make-stmt-select :distinct distinct :columns columns :from from :where where
                      :group-by group-by :having having)))

(defun parse-select ()
  "Parse a full SELECT query: a select core, any trailing set operations
(UNION [ALL] / INTERSECT / EXCEPT), then the ORDER BY / LIMIT clauses that
apply to the whole query (matching SQLite, where a compound select may only
carry ORDER BY / LIMIT at its outermost level)."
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
    (if (stmt-setop-p left)
        (progn (setf (stmt-setop-order-by left) order-by
                     (stmt-setop-limit left) limit
                     (stmt-setop-offset left) offset)
               left)
        (progn (setf (stmt-select-order-by left) order-by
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
    (do ((jtype (parse-join-type) (parse-join-type)))
        ((null jtype) left)
      (let* ((right (parse-table-factor))
             (on nil)
             (using nil))
        (cond
          ((accept-kw "on") (setq on (parse-expr)))
          ((accept-kw "using")
           (expect-punct "(")
           (setq using (parse-name-list))
           (expect-punct ")")))
        (setq left (make-join-ref :type jtype :left left :right right
                                  :on on :using using))))))

(defun parse-join-type ()
  "Consume a join introducer; return :inner, :left, :right, :full, :cross or NIL."
  (cond
    ((accept-kw "cross") (expect-kw "join") :cross)
    ((accept-kw "natural") (unsupported "NATURAL JOIN is not supported"))
    ((accept-kw "inner") (expect-kw "join") :inner)
    ((accept-kw "left") (accept-kw "outer") (expect-kw "join") :left)
    ((accept-kw "right") (accept-kw "outer") (expect-kw "join") :right)
    ((accept-kw "full") (accept-kw "outer") (expect-kw "join") :full)
    ((accept-kw "join") :inner)
    (t nil)))

(defun parse-table-factor ()
  (cond
    ((accept-punct "(")
     (let ((inner (if (kw-p (peek) "select")
                      (parse-select)
                      (parse-from-clause))))
       (expect-punct ")")
       (let ((alias (parse-opt-alias)))
         (if (stmt-select-p inner)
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
       (make-table-ref :name name :alias (parse-opt-alias) :schema schema)))
    (t (syntax-err "expected a table reference in FROM"))))

;;;; ---------------------------------------------------------------------------
;;;; INSERT / UPDATE / DELETE
;;;; ---------------------------------------------------------------------------

(defun parse-insert ()
  (expect-kw "insert")
  (expect-kw "into")
  (let ((table (parse-name "table name"))
        (columns nil) (rows nil) (query nil))
    (when (and (punct-p (peek) "(") (not (kw-p (peek 1) "select")))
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
      ((kw-p (peek) "select") (setq query (parse-select)))
      (t (syntax-err "expected VALUES or SELECT in INSERT")))
    (make-stmt-insert :table table :columns columns :rows rows :query query)))

(defun parse-update ()
  (expect-kw "update")
  (let ((table (parse-name "table name"))
        (alias nil) (sets nil) (where nil))
    (setq alias (parse-opt-alias))
    (expect-kw "set")
    (do ((more t))
        ((not more))
      (let ((col (parse-name "column name")))
        (when (accept-punct ".") (setq col (parse-name "column name")))
        (expect-punct "=")
        (push (cons col (parse-expr)) sets))
      (setq more (accept-punct ",")))
    (when (accept-kw "where") (setq where (parse-expr)))
    (make-stmt-update :table table :alias alias :sets (nreverse sets) :where where)))

(defun parse-delete ()
  (expect-kw "delete")
  (expect-kw "from")
  (let ((table (parse-name "table name"))
        (alias nil) (where nil))
    (setq alias (parse-opt-alias))
    (when (accept-kw "where") (setq where (parse-expr)))
    (make-stmt-delete :table table :alias alias :where where)))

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
    "constraint" "autoincrement" "generated"))

(defun col-constraint-start-p (tok)
  (and (eq (token-kind tok) :ident)
       (member (token-val tok) *col-constraint-words* :test #'string=)
       t))

(defun parse-col-def ()
  (let ((name (parse-name "column name"))
        (type "BLOB")
        (notnull nil) (pk nil) (uniq nil) (default nil))
    (when (and (name-token-p (peek)) (not (col-constraint-start-p (peek))))
      (setq type (parse-type-name)))
    (do ((more t))
        ((not more))
      (cond
        ((accept-kw "primary") (expect-kw "key") (setq pk t))
        ((accept-kw "not") (expect-kw "null") (setq notnull t))
        ((accept-kw "null") nil)
        ((accept-kw "unique") (setq uniq t))
        ((accept-kw "default") (setq default (parse-expr)))
        ((accept-kw "constraint") (parse-name "constraint name"))
        ((accept-kw "autoincrement") (unsupported "AUTOINCREMENT is not supported"))
        ((accept-kw "check") (unsupported "CHECK constraints are not supported"))
        ((accept-kw "references")
         (unsupported "FOREIGN KEY references are not supported"))
        ((accept-kw "collate") (unsupported "COLLATE is not supported"))
        ((accept-kw "generated") (unsupported "GENERATED columns are not supported"))
        (t (setq more nil))))
    (make-col-def :name name :type type :not-null (or notnull pk)
                  :primary-key pk :unique uniq :default default)))

(defun parse-single-key-column (cols kind)
  (when (/= (length cols) 1)
    (unsupported "composite ~A constraints are not supported" kind))
  (first cols))

(defun parse-table-constraint (mark-pk mark-unique)
  "Parse a table level PRIMARY KEY / UNIQUE constraint; return updated marks."
  (cond
    ((accept-kw "primary")
     (expect-kw "key")
     (expect-punct "(")
     (let ((col (parse-single-key-column (parse-name-list) "PRIMARY KEY")))
       (expect-punct ")")
       (values col mark-unique)))
    ((accept-kw "unique")
     (expect-punct "(")
     (let ((col (parse-single-key-column (parse-name-list) "UNIQUE")))
       (expect-punct ")")
       (values mark-pk col)))
    (t (unsupported "table CONSTRAINT form is not supported"))))

(defun parse-create-table ()
  (let ((ine (parse-if-not-exists))
        (name nil)
        (cols nil)
        (mark-pk nil)
        (mark-unique nil))
    (setq name (parse-name "table name"))
    (when (accept-kw "as")
      ;; CREATE TABLE [IF NOT EXISTS] name AS SELECT ...
      (return-from parse-create-table
        (make-stmt-create-table-as :name name :if-not-exists ine
                                   :query (parse-select))))
    (expect-punct "(")
    (do ((more t))
        ((not more))
      (let ((tok (peek)))
        (cond
          ((kw-p tok "primary")
           (multiple-value-setq (mark-pk mark-unique)
             (parse-table-constraint mark-pk mark-unique)))
          ((kw-p tok "unique")
           (multiple-value-setq (mark-pk mark-unique)
             (parse-table-constraint mark-pk mark-unique)))
          ((kw-p tok "constraint")
           (next-tok)
           (parse-name "constraint name")
           (multiple-value-setq (mark-pk mark-unique)
             (parse-table-constraint mark-pk mark-unique)))
          ((kw-p tok "check") (unsupported "CHECK constraints are not supported"))
          ((kw-p tok "foreign")
           (unsupported "FOREIGN KEY constraints are not supported"))
          (t (push (parse-col-def) cols))))
      (setq more (accept-punct ",")))
    (expect-punct ")")
    (when (let ((tok (peek)))
            (and (eq (token-kind tok) :ident)
                 (member (token-val tok) '("without" "strict") :test #'string=)))
      (unsupported "table options (WITHOUT ROWID / STRICT) are not supported"))
    (setq cols (nreverse cols))
    (when mark-pk
      (let ((col (find mark-pk cols :key #'col-def-name :test #'string=)))
        (if col
            (setf (col-def-primary-key col) t
                  (col-def-not-null col) t)
            (unsupported "PRIMARY KEY names unknown column ~A" mark-pk))))
    (when mark-unique
      (let ((col (find mark-unique cols :key #'col-def-name :test #'string=)))
        (if col
            (setf (col-def-unique col) t)
            (unsupported "UNIQUE constraint names unknown column ~A" mark-unique))))
    (make-stmt-create-table :name name :columns cols :if-not-exists ine)))

(defun parse-indexed-column ()
  (let ((name (parse-name "column name")))
    (cond ((accept-kw "asc") name)
          ((accept-kw "desc") name)
          (t name))))

(defun parse-create ()
  (expect-kw "create")
  (let ((unique nil))
    (when (accept-kw "unique") (setq unique t))
    (cond
      ((accept-kw "table")
       (when unique (syntax-err "UNIQUE is not valid before TABLE"))
       (parse-create-table))
      ((accept-kw "index")
       (let ((ine (parse-if-not-exists))
             (name nil) (table nil) (cols nil))
         (setq name (parse-name "index name"))
         (expect-kw "on")
         (setq table (parse-name "table name"))
         (expect-punct "(")
         (setq cols (parse-comma-list #'parse-indexed-column))
         (expect-punct ")")
         (when (kw-p (peek) "where")
           (unsupported "partial indexes (CREATE INDEX ... WHERE) are not supported"))
         (make-stmt-create-index :name name :table table :columns cols
                                 :unique unique :if-not-exists ine)))
      ((kw-p (peek) "view") (unsupported "CREATE VIEW is not supported"))
      ((kw-p (peek) "trigger") (unsupported "CREATE TRIGGER is not supported"))
      ((kw-p (peek) "virtual") (unsupported "CREATE VIRTUAL TABLE is not supported"))
      (t (syntax-err "expected TABLE or INDEX after CREATE")))))

(defun parse-alter ()
  (expect-kw "alter")
  (expect-kw "table")
  (let ((table (parse-name "table name")))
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
      ((kw-p (peek) "drop")
       (unsupported "ALTER TABLE ... DROP COLUMN is not supported"))
      (t (syntax-err "expected ADD COLUMN or RENAME after ALTER TABLE")))))

(defun parse-drop ()
  (expect-kw "drop")
  (cond
    ((accept-kw "table")
     (let ((ie (parse-if-exists)))
       (make-stmt-drop-table :name (parse-name "table name") :if-exists ie)))
    ((accept-kw "index")
     (let ((ie (parse-if-exists)))
       (make-stmt-drop-index :name (parse-name "index name") :if-exists ie)))
    ((kw-p (peek) "view") (unsupported "DROP VIEW is not supported"))
    ((kw-p (peek) "trigger") (unsupported "DROP TRIGGER is not supported"))
    (t (syntax-err "expected TABLE or INDEX after DROP"))))

;;;; ---------------------------------------------------------------------------
;;;; Transactions
;;;; ---------------------------------------------------------------------------

(defun parse-tx ()
  (cond
    ((accept-kw "begin")
     (accept-kw "transaction")
     (accept-kw "deferred") (accept-kw "immediate") (accept-kw "exclusive")
     (make-stmt-begin))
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
;;;; Statements / entry points
;;;; ---------------------------------------------------------------------------

(defparameter *unsupported-statement-words*
  '("pragma" "with" "vacuum" "attach" "detach" "explain" "reindex"
    "analyze" "replace" "truncate" "grant" "revoke" "merge" "call" "prepare"
    "execute" "deallocate" "copy" "do" "listen" "notify"))

(defun parse-statement ()
  (let ((tok (peek)))
    (cond
      ((kw-p tok "select") (parse-select))
      ((kw-p tok "insert") (parse-insert))
      ((kw-p tok "update") (parse-update))
      ((kw-p tok "delete") (parse-delete))
      ((kw-p tok "create") (parse-create))
      ((kw-p tok "alter") (parse-alter))
      ((kw-p tok "drop") (parse-drop))
      ((kw-p tok "set") (parse-set))
      ((kw-p tok "show") (parse-show))
      ((kw-p tok "reset") (parse-reset))
      ((and (eq (token-kind tok) :ident)
            (member (token-val tok)
                    '("begin" "commit" "rollback" "savepoint" "release")
                    :test #'string=))
       (parse-tx))
      ((and (eq (token-kind tok) :ident)
            (member (token-val tok) *unsupported-statement-words* :test #'string=))
       (unsupported "statement ~A is not supported" (string-upcase (token-val tok))))
      (t (syntax-err "expected a SQL statement")))))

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
