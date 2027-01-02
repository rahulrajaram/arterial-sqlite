(in-package #:asql.sql)
;;; SQL recursive-descent + precedence-climbing parser (M1)
;;;
;;; Written in a plain, portable style (DO/DOLIST only) to stay safe on
;;; Arterial as well as SBCL.

(defvar *tokens* nil "Current token vector (legacy compatibility).")
(defvar *tpos* 0 "Index of the current token.")
(defvar *tlen* 0 "Length of the current token stream (including trailing :eof).")
(defvar *tkinds* nil "Current token kinds simple-vector.")
(defvar *tvals* nil "Current token values simple-vector.")
(defvar *tkws* nil "Current token kw-entry simple-vector.")
(defvar *tposs* nil "Current token end-offsets simple-vector.")
(defvar *sql-text* "" "Text of the SQL string currently being parsed.")
(defvar *index-key-context* nil
  "T while parsing the key list of CREATE INDEX (see PARSE-PREFIX).")
(defvar *trigger-parse-depth* nil
  "T while parsing the body statements of CREATE TRIGGER: RAISE() is only
legal inside a trigger program.")
(defvar *saw-named-window-ref* nil
  "T when the current SELECT core parsed a named window reference.")
(defvar *pg-enable-next-ast* t
  "When non-NIL, emit Wave 28 AST nodes (tvf-ref, LATERAL, ALTER ADD CONSTRAINT,
multi-table DROP TABLE, array slices, @@/@?, data-modifying WITH) instead of 0A000.")

(defvar *disallow-postfix-not-null* nil
  "When true, NOT NULL is not treated as an infix/postfix expression operator
(used when parsing domain DEFAULT clauses so `DEFAULT 42 NOT NULL' splits cleanly).")

(defvar *pg-allow-composite-field-access* nil
  "When true, `(ident).field' parses as a qualified col-expr (used in domain
CHECK constraints such as `CHECK((value).x <= (value).y)').")

(defvar *pg-in-select-item-p* nil
  "When true, allow PG-only lowering of `(json(b)_each[_text](x)).key' to
`json(b)_object_keys(x)' inside SELECT lists.")

(defvar *pg-select-item-default-alias-node* nil
  "Cons `(expr . alias)' recorded when a SELECT-item rewrite supplies a default
output column name.")

(defvar *pg-order-using-custom-ops* nil
  "Set to T during `parse-statement' when any ORDER BY ... USING clause uses a
non-standard operator (anything other than `<', `>', `pg_catalog.<', or
`pg_catalog.>'), causing `parse-statement' to wrap the statement in
`(:order-by-using <stmt>)' so executors cannot silently treat it as `:asc'.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*pg-enable-next-ast*
            parse-pg-tvf-ref
            parse-pg-lateral-ref
            parse-pg-alter-add-constraint
            parse-pg-drop-table-multi
            parse-pg-array-slice-expr
            parse-pg-jsonpath-op)
          '#:asql.sql))

(defparameter *kw-select*    (kw-entry-str (%kw-entry-for "select")))
(defparameter *kw-from*      (kw-entry-str (%kw-entry-for "from")))
(defparameter *kw-where*     (kw-entry-str (%kw-entry-for "where")))
(defparameter *kw-group*     (kw-entry-str (%kw-entry-for "group")))
(defparameter *kw-by*        (kw-entry-str (%kw-entry-for "by")))
(defparameter *kw-having*    (kw-entry-str (%kw-entry-for "having")))
(defparameter *kw-order*     (kw-entry-str (%kw-entry-for "order")))
(defparameter *kw-asc*       (kw-entry-str (%kw-entry-for "asc")))
(defparameter *kw-desc*      (kw-entry-str (%kw-entry-for "desc")))
(defparameter *kw-nulls*     (kw-entry-str (%kw-entry-for "nulls")))
(defparameter *kw-first*     (kw-entry-str (%kw-entry-for "first")))
(defparameter *kw-last*      (kw-entry-str (%kw-entry-for "last")))
(defparameter *kw-limit*     (kw-entry-str (%kw-entry-for "limit")))
(defparameter *kw-offset*    (kw-entry-str (%kw-entry-for "offset")))
(defparameter *kw-as*        (kw-entry-str (%kw-entry-for "as")))
(defparameter *kw-on*        (kw-entry-str (%kw-entry-for "on")))
(defparameter *kw-distinct*  (kw-entry-str (%kw-entry-for "distinct")))
(defparameter *kw-all*       (kw-entry-str (%kw-entry-for "all")))
(defparameter *kw-union*     (kw-entry-str (%kw-entry-for "union")))
(defparameter *kw-intersect* (kw-entry-str (%kw-entry-for "intersect")))
(defparameter *kw-except*    (kw-entry-str (%kw-entry-for "except")))
(defparameter *kw-values*    (kw-entry-str (%kw-entry-for "values")))
(defparameter *kw-with*      (kw-entry-str (%kw-entry-for "with")))
(defparameter *kw-window*    (kw-entry-str (%kw-entry-for "window")))
(defparameter *kw-over*      (kw-entry-str (%kw-entry-for "over")))
(defparameter *kw-filter*    (kw-entry-str (%kw-entry-for "filter")))
(defparameter *kw-into*      (kw-entry-str (%kw-entry-for "into")))
(defparameter *kw-insert*    (kw-entry-str (%kw-entry-for "insert")))
(defparameter *kw-replace*   (kw-entry-str (%kw-entry-for "replace")))
(defparameter *kw-update*    (kw-entry-str (%kw-entry-for "update")))
(defparameter *kw-delete*    (kw-entry-str (%kw-entry-for "delete")))
(defparameter *kw-set*       (kw-entry-str (%kw-entry-for "set")))
(defparameter *kw-default*   (kw-entry-str (%kw-entry-for "default")))
(defparameter *kw-returning* (kw-entry-str (%kw-entry-for "returning")))
(defparameter *kw-not*       (kw-entry-str (%kw-entry-for "not")))
(defparameter *kw-indexed*   (kw-entry-str (%kw-entry-for "indexed")))
(defparameter *kw-natural*   (kw-entry-str (%kw-entry-for "natural")))
(defparameter *kw-cross*     (kw-entry-str (%kw-entry-for "cross")))
(defparameter *kw-inner*     (kw-entry-str (%kw-entry-for "inner")))
(defparameter *kw-left*      (kw-entry-str (%kw-entry-for "left")))
(defparameter *kw-right*     (kw-entry-str (%kw-entry-for "right")))
(defparameter *kw-full*      (kw-entry-str (%kw-entry-for "full")))
(defparameter *kw-outer*     (kw-entry-str (%kw-entry-for "outer")))
(defparameter *kw-join*      (kw-entry-str (%kw-entry-for "join")))
(defparameter *kw-using*     (kw-entry-str (%kw-entry-for "using")))
(defparameter *kw-true*      (kw-entry-str (%kw-entry-for "true")))
(defparameter *kw-false*     (kw-entry-str (%kw-entry-for "false")))
(defparameter *kw-or*        (kw-entry-str (%kw-entry-for "or")))
(defparameter *kw-ignore*    (kw-entry-str (%kw-entry-for "ignore")))
(defparameter *kw-abort*     (kw-entry-str (%kw-entry-for "abort")))
(defparameter *kw-fail*      (kw-entry-str (%kw-entry-for "fail")))
(defparameter *kw-rollback*  (kw-entry-str (%kw-entry-for "rollback")))
(defparameter *kw-null*      (kw-entry-str (%kw-entry-for "null")))
(defparameter *kw-current-date* (kw-entry-str (%kw-entry-for "current_date")))
(defparameter *kw-current-time* (kw-entry-str (%kw-entry-for "current_time")))
(defparameter *kw-current-timestamp* (kw-entry-str (%kw-entry-for "current_timestamp")))

(defparameter *fast-stmt-kinds* #(:fast-stmt :eof))
(defparameter *fast-stmt-kws*   #(nil nil))
(defparameter *fast-stmt-poss*  #(0 0))
(defvar *fast-stmt-vals-pool*
  (let ((p (make-array 4)))
    (dotimes (i 4 p)
      (setf (svref p i) (vector nil nil)))))

(defmacro %fast-skip-ws (sql i n)
  `(loop while (< ,i ,n) do
     (let ((_wc (char-code (char ,sql ,i))))
       (if (or (= _wc 32) (= _wc 9) (= _wc 10) (= _wc 12) (= _wc 13))
           (incf ,i)
           (return)))))

(defmacro %fast-ci-match-p (sql pos word)
  "Zero-loop, exact ASCII case-insensitive match for literal lowercase WORD.
Uses (logior code 32) = lc: since lc in [97,122] has bit 5 set, the only two
codes mapping to lc are lc (lower) and lc-32 (upper)."
  `(and ,@(loop for k from 0 below (length word)
                collect `(= (logior (char-code (char ,sql (+ ,pos ,k))) 32)
                            ,(char-code (char word k))))))

(defmacro %fast-delim-p (code)
  `(or (= ,code 32) (= ,code 44) (= ,code 41)
       (= ,code 9) (= ,code 10) (= ,code 12) (= ,code 13)))

(defun try-parse-fast-insert (sql)
  "Single-pass fast parser for simple single-row:
  INSERT INTO tbl [(c1, c2, ...)] VALUES (lit1, lit2, ...) [;]
Returns a STMT-INSERT AST equivalent to the full lexer+parser, or NIL to fall
back seamlessly to the full path."
  (when (and (stringp sql) (not (postgres-dialect-p)))
    (let ((n (length sql))
          (i 0)
          (schar1 *single-char-lower*))
      (%fast-skip-ws sql i n)
      ;; Minimum valid: "INSERT INTO a VALUES(1)" (23 chars); guard >= 20.
      (when (and (<= (+ i 20) n)
                 (= (logior (char-code (char sql i)) 32) 105)
                 (%fast-ci-match-p sql i "insert")
                 (let ((_wc (char-code (char sql (+ i 6)))))
                   (or (= _wc 32) (= _wc 9) (= _wc 10) (= _wc 12) (= _wc 13))))
        (setq i (+ i 7))
        (%fast-skip-ws sql i n)
        (when (and (<= (+ i 5) n)
                   (%fast-ci-match-p sql i "into")
                   (let ((_wc (char-code (char sql (+ i 4)))))
                     (or (= _wc 32) (= _wc 9) (= _wc 10) (= _wc 12) (= _wc 13))))
          (setq i (+ i 5))
          (%fast-skip-ws sql i n)
          ;; Parse unquoted ASCII table name (no schema qualifier).
          (when (< i n)
            (let* ((tstart i)
                   (tc0 (char-code (char sql i))))
              (when (or (and (>= tc0 97) (<= tc0 122))
                        (and (>= tc0 65) (<= tc0 90))
                        (= tc0 95))
                (let ((has-upper (and (>= tc0 65) (<= tc0 90))))
                  (incf i)
                  (loop while (< i n) do
                    (let ((k (char-code (char sql i))))
                      (cond
                        ((and (>= k 97) (<= k 122)) (incf i))
                        ((and (>= k 65) (<= k 90)) (setq has-upper t) (incf i))
                        ((or (and (>= k 48) (<= k 57)) (= k 95) (= k 36)) (incf i))
                        (t (return)))))
                  (let* ((tlen (- i tstart))
                         (table (if (= tlen 1)
                                    (svref schar1 tc0)
                                    (%downcase-slice sql tstart i has-upper))))
                    (%fast-skip-ws sql i n)
                    ;; Reject EOF or schema.table (dot after table name).
                    (when (or (>= i n) (= (char-code (char sql i)) 46))
                      (return-from try-parse-fast-insert nil))
                    (let ((columns nil))
                      ;; Optional column list: (c1, c2, ...)
                      (when (= (char-code (char sql i)) 40)
                        (incf i)
                        (%fast-skip-ws sql i n)
                        (let ((cols nil)
                              (first-col t))
                          (loop
                            (when (>= i n) (return-from try-parse-fast-insert nil))
                            (let* ((cs i)
                                   (cc0 (char-code (char sql i))))
                              (unless (or (and (>= cc0 97) (<= cc0 122))
                                          (and (>= cc0 65) (<= cc0 90))
                                          (= cc0 95))
                                (return-from try-parse-fast-insert nil))
                              (let ((cu (and (>= cc0 65) (<= cc0 90))))
                                (incf i)
                                (loop while (< i n) do
                                  (let ((k (char-code (char sql i))))
                                    (cond
                                      ((and (>= k 97) (<= k 122)) (incf i))
                                      ((and (>= k 65) (<= k 90)) (setq cu t) (incf i))
                                      ((or (and (>= k 48) (<= k 57)) (= k 95) (= k 36)) (incf i))
                                      (t (return)))))
                                (let* ((clen (- i cs))
                                       (col (if (= clen 1)
                                                (svref schar1 cc0)
                                                (%downcase-slice sql cs i cu))))
                                  (when first-col
                                    (when (or (and (= clen 6) (string= col "select"))
                                              (and (= clen 4) (string= col "with")))
                                      (return-from try-parse-fast-insert nil))
                                    (setq first-col nil))
                                  (push col cols))))
                            (%fast-skip-ws sql i n)
                            (when (>= i n) (return-from try-parse-fast-insert nil))
                            (let ((dc (char-code (char sql i))))
                              (cond
                                ((= dc 44) ; ','
                                 (incf i)
                                 (%fast-skip-ws sql i n))
                                ((= dc 41) ; ')'
                                 (incf i)
                                 (return))
                                (t (return-from try-parse-fast-insert nil)))))
                          (setq columns (nreverse cols)))
                        (%fast-skip-ws sql i n))
                      ;; Match VALUES followed by ws or '('.
                      (unless (and (<= (+ i 7) n)
                                   (%fast-ci-match-p sql i "values"))
                        (return-from try-parse-fast-insert nil))
                      (setq i (+ i 6))
                      (let ((vc (char-code (char sql i))))
                        (unless (or (= vc 32) (= vc 40) (= vc 9) (= vc 10) (= vc 12) (= vc 13))
                          (return-from try-parse-fast-insert nil)))
                      (%fast-skip-ws sql i n)
                      (unless (and (< i n) (= (char-code (char sql i)) 40))
                        (return-from try-parse-fast-insert nil))
                      (incf i)
                      (%fast-skip-ws sql i n)
                      (when (or (>= i n) (= (char-code (char sql i)) 41))
                        (return-from try-parse-fast-insert nil))
                      ;; Parse non-empty comma-separated literal values.
                      (let ((row nil))
                        (loop
                          (when (>= i n) (return-from try-parse-fast-insert nil))
                          (let ((c (char-code (char sql i))))
                            (cond
                              ;; Unsigned integer (<= 15 digits).
                              ((and (>= c 48) (<= c 57))
                               (let ((acc (- c 48))
                                     (ndig 1))
                                 (incf i)
                                 (loop while (< i n) do
                                   (let ((k (char-code (char sql i))))
                                     (if (and (>= k 48) (<= k 57))
                                         (progn
                                           (when (>= ndig 15) (return-from try-parse-fast-insert nil))
                                           (setq acc (+ (* acc 10) (- k 48)))
                                           (incf ndig)
                                           (incf i))
                                         (return))))
                                 (when (>= i n) (return-from try-parse-fast-insert nil))
                                 (unless (%fast-delim-p (char-code (char sql i)))
                                   (return-from try-parse-fast-insert nil))
                                 (push (make-lit-expr :value acc) row)))
                              ;; Simple unescaped single-quoted string.
                              ((= c 39)
                               (let ((cstart (1+ i))
                                     (j (1+ i)))
                                 (loop
                                   (when (>= j n) (return-from try-parse-fast-insert nil))
                                   (when (= (char-code (char sql j)) 39)
                                     (when (and (< (1+ j) n) (= (char-code (char sql (1+ j))) 39))
                                       (return-from try-parse-fast-insert nil))
                                     (let* ((slen (- j cstart))
                                            (out (make-string slen)))
                                       (dotimes (k slen)
                                         (setf (char out k) (char sql (+ cstart k))))
                                       (setq i (1+ j))
                                       (push (make-lit-expr :value out) row)
                                       (return)))
                                   (incf j))))
                              ;; Negative integer (-digits, <= 15 digits).
                              ((and (= c 45) (< (1+ i) n)
                                    (let ((c1 (char-code (char sql (1+ i)))))
                                      (and (>= c1 48) (<= c1 57))))
                               (let ((acc (- (char-code (char sql (1+ i))) 48))
                                     (ndig 1))
                                 (incf i 2)
                                 (loop while (< i n) do
                                   (let ((k (char-code (char sql i))))
                                     (if (and (>= k 48) (<= k 57))
                                         (progn
                                           (when (>= ndig 15) (return-from try-parse-fast-insert nil))
                                           (setq acc (+ (* acc 10) (- k 48)))
                                           (incf ndig)
                                           (incf i))
                                         (return))))
                                 (when (>= i n) (return-from try-parse-fast-insert nil))
                                 (unless (%fast-delim-p (char-code (char sql i)))
                                   (return-from try-parse-fast-insert nil))
                                 (push (make-unary-expr :op :neg :arg (make-lit-expr :value acc)) row)))
                              ;; NULL
                              ((and (<= (+ i 5) n)
                                    (= (logior c 32) 110)
                                    (%fast-ci-match-p sql i "null")
                                    (%fast-delim-p (char-code (char sql (+ i 4)))))
                               (incf i 4)
                               (push (make-lit-expr :value :null) row))
                              ;; TRUE
                              ((and (<= (+ i 5) n)
                                    (= (logior c 32) 116)
                                    (%fast-ci-match-p sql i "true")
                                    (%fast-delim-p (char-code (char sql (+ i 4)))))
                               (incf i 4)
                               (push (make-lit-expr :value 1) row))
                              ;; FALSE
                              ((and (<= (+ i 6) n)
                                    (= (logior c 32) 102)
                                    (%fast-ci-match-p sql i "false")
                                    (%fast-delim-p (char-code (char sql (+ i 5)))))
                               (incf i 5)
                               (push (make-lit-expr :value 0) row))
                              (t (return-from try-parse-fast-insert nil))))
                          (%fast-skip-ws sql i n)
                          (when (>= i n) (return-from try-parse-fast-insert nil))
                          (let ((dc (char-code (char sql i))))
                            (cond
                              ((= dc 44) ; ','
                               (incf i)
                               (%fast-skip-ws sql i n))
                              ((= dc 41) ; ')'
                               (incf i)
                               (return))
                              (t (return-from try-parse-fast-insert nil)))))
                        ;; Skip trailing whitespace and optional semicolons; must reach EOF.
                        (loop while (< i n) do
                          (let ((tc (char-code (char sql i))))
                            (if (or (= tc 32) (= tc 59) (= tc 9) (= tc 10) (= tc 12) (= tc 13))
                                (incf i)
                                (return-from try-parse-fast-insert nil))))
                        (make-stmt-insert :table table :columns columns
                                          :rows (list (nreverse row)))))))))))))))

(defmacro with-tokens-raw ((sql) &body body)
  (let ((d (gensym "D"))
        (ts (gensym "TS")))
    `(let* ((,d *tokstream-depth*)
            (,ts (if (< ,d 4) (svref *tokstream-pool* ,d) (make-tokstream))))
       (let ((*tokstream-depth* (1+ ,d)))
         (tokenize-into-stream ,sql ,ts)
         (let ((*tpos* 0)
               (*tlen* (tokstream-len ,ts))
               (*tkinds* (tokstream-kinds ,ts))
               (*tvals* (tokstream-vals ,ts))
               (*tkws* (tokstream-kws ,ts))
               (*tposs* (tokstream-poss ,ts))
               (*sql-text* (if (stringp ,sql) ,sql "")))
           ,@body)))))

(defmacro with-tokens ((sql) &body body)
  (let ((d (gensym "D"))
        (ts (gensym "TS"))
        (fs (gensym "FS"))
        (fv (gensym "FV"))
        (s (gensym "S")))
    `(let* ((,s ,sql)
            (,d *tokstream-depth*)
            (,fs (try-parse-fast-insert ,s)))
       (if ,fs
           (let ((,fv (if (< ,d 4) (svref *fast-stmt-vals-pool* ,d) (vector nil nil))))
             (setf (svref ,fv 0) ,fs)
             (let ((*tokstream-depth* (1+ ,d))
                   (*tpos* 0)
                   (*tlen* 2)
                   (*tkinds* *fast-stmt-kinds*)
                   (*tvals* ,fv)
                   (*tkws* *fast-stmt-kws*)
                   (*tposs* *fast-stmt-poss*)
                   (*sql-text* ,s))
               ,@body))
           (let ((,ts (if (< ,d 4) (svref *tokstream-pool* ,d) (make-tokstream))))
             (let ((*tokstream-depth* (1+ ,d)))
               (tokenize-into-stream ,s ,ts)
               (let ((*tpos* 0)
                     (*tlen* (tokstream-len ,ts))
                     (*tkinds* (tokstream-kinds ,ts))
                     (*tvals* (tokstream-vals ,ts))
                     (*tkws* (tokstream-kws ,ts))
                     (*tposs* (tokstream-poss ,ts))
                     (*sql-text* (if (stringp ,s) ,s "")))
                 ,@body)))))))

(defun token-span-text (start-idx)
  "Source text of the tokens from START-IDX through the last consumed token.
Used to derive SQLite-style output column names for unnamed expressions such
as `RETURNING a + 1' (the column is named after the expression's own text)."
  (let* ((end-idx (1- *tpos*))
         (poss *tposs*)
         (st (if (> start-idx 0) (svref poss (1- start-idx)) 0))
         (en (if (>= end-idx 0) (svref poss end-idx) 0))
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
  (let* ((poss *tposs*)
         (st (if (> start-idx 0) (svref poss (1- start-idx)) 0))
         (end-idx (1- *tpos*))
         (en (if (>= end-idx 0) (svref poss end-idx) 0))
         (text *sql-text*))
    (if (and (stringp text) (<= 0 st en) (<= en (length text)))
        (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq text st en))
        "")))

(defun peek-idx (&optional (k 0))
  (let ((idx (+ *tpos* k))
        (n *tlen*))
    (if (< idx n) idx (1- n))))

(defun peek (&optional (k 0))
  "The token K positions ahead (clamped to the trailing :eof token)."
  (let ((idx (peek-idx k)))
    (make-token (svref *tkinds* idx) (svref *tvals* idx) (svref *tposs* idx))))

(defun next-tok ()
  (let* ((pos *tpos*)
         (n *tlen*)
         (idx (if (< pos n) pos (1- n)))
         (tok (make-token (svref *tkinds* idx) (svref *tvals* idx) (svref *tposs* idx))))
    (when (< pos (1- n)) (incf *tpos*))
    tok))

(defun advance-tok ()
  (when (< *tpos* (1- *tlen*))
    (incf *tpos*)))

(defun eof-now-p ()
  (eq (svref *tkinds* *tpos*) :eof))

(defun kw-at-p (k word)
  (let ((idx (peek-idx k)))
    (and (eq (svref *tkinds* idx) :ident)
         (let ((v (svref *tvals* idx)))
           (or (eq v word) (string= v word))))))

(defun punct-at-p (k str)
  (let ((idx (peek-idx k)))
    (and (eq (svref *tkinds* idx) :punct)
         (let ((v (svref *tvals* idx)))
           (or (eq v str) (string= v str))))))

(defun name-at-p (k)
  (let ((kind (svref *tkinds* (peek-idx k))))
    (or (eq kind :ident) (eq kind :qident))))

(defun ident-at-p (k)
  (let* ((idx (peek-idx k))
         (kind (svref *tkinds* idx)))
    (or (eq kind :qident)
        (and (eq kind :ident)
             (let ((ke (svref *tkws* idx)))
               (or (null ke) (not (kw-entry-reserved-p ke))))))))

(defun syntax-err (fmt &rest args)
  (let* ((pos *tpos*)
         (near (if (eq (svref *tkinds* pos) :eof)
                   "end of input"
                   (svref *tvals* pos))))
    (error 'sql-syntax-error
           :message (format nil "~? (near ~S)" fmt args near))))

(defun unsupported (fmt &rest args)
  (error 'sql-unsupported-error :message (apply #'format nil fmt args)))

(defun accept-kw (word)
  (let ((pos *tpos*))
    (if (and (eq (svref *tkinds* pos) :ident)
             (let ((v (svref *tvals* pos)))
               (or (eq v word) (string= v word))))
        (progn (when (< pos (1- *tlen*)) (incf *tpos*)) t)
        nil)))

(defun accept-ckw (word)
  "Accept canonical keyword WORD using pointer equality only."
  (let ((pos *tpos*))
    (if (and (eq (svref *tkinds* pos) :ident)
             (eq (svref *tvals* pos) word))
        (progn (when (< pos (1- *tlen*)) (incf *tpos*)) t)
        nil)))

(defun expect-ckw (word)
  (unless (accept-ckw word) (syntax-err "expected ~A" (string-upcase word))))

(defun accept-cpunct (str)
  "Accept canonical punctuation STR using pointer equality only."
  (let ((pos *tpos*))
    (if (and (eq (svref *tkinds* pos) :punct)
             (eq (svref *tvals* pos) str))
        (progn (when (< pos (1- *tlen*)) (incf *tpos*)) t)
        nil)))

(defun expect-cpunct (str)
  (unless (accept-cpunct str) (syntax-err "expected \"~A\"" str)))

(defun ckw-at-p (k word)
  (let ((idx (peek-idx k)))
    (and (eq (svref *tkinds* idx) :ident)
         (eq (svref *tvals* idx) word))))

(defun cpunct-at-p (k str)
  (let ((idx (peek-idx k)))
    (and (eq (svref *tkinds* idx) :punct)
         (eq (svref *tvals* idx) str))))

(defun expect-kw (word)
  (unless (accept-kw word) (syntax-err "expected ~A" (string-upcase word))))

(defun accept-punct (str)
  (let ((pos *tpos*))
    (if (and (eq (svref *tkinds* pos) :punct)
             (let ((v (svref *tvals* pos)))
               (or (eq v str) (string= v str))))
        (progn (when (< pos (1- *tlen*)) (incf *tpos*)) t)
        nil)))

(defun expect-punct (str)
  (unless (accept-punct str) (syntax-err "expected \"~A\"" str)))

(defun %pg-uescape-adjacent-p (pos expected-quote)
  "True when tokens at POS, POS+1, POS+2 form adjacent `U&<quote>...<quote>'."
  (and (postgres-dialect-p)
       (< (+ pos 2) *tlen*)
       (eq (svref *tkinds* pos) :ident)
       (string= (svref *tvals* pos) "u")
       (eq (svref *tkinds* (1+ pos)) :punct)
       (string= (svref *tvals* (1+ pos)) "&")
       (let ((e0 (svref *tposs* pos))
             (e1 (svref *tposs* (1+ pos)))
             (n (length *sql-text*)))
         (and (= e1 (1+ e0))
              (< e1 n)
              (char= (char *sql-text* e1) expected-quote)))))

(defun %pg-hex-digit-val (ch)
  (let ((c (char-code ch)))
    (cond
      ((and (>= c 48) (<= c 57)) (- c 48))
      ((and (>= c 97) (<= c 102)) (+ 10 (- c 97)))
      ((and (>= c 65) (<= c 70)) (+ 10 (- c 65)))
      (t nil))))

(defun %pg-parse-hex-cp (str start count)
  (when (> (+ start count) (length str))
    (syntax-err "invalid Unicode escape"))
  (let ((cp 0))
    (dotimes (k count cp)
      (let ((d (%pg-hex-digit-val (char str (+ start k)))))
        (unless d (syntax-err "invalid Unicode escape"))
        (setq cp (+ (* cp 16) d))))))

(defun %pg-decode-unicode-escapes (raw esc-char)
  "Decode PostgreSQL U&'...' or U&\"...\" Unicode escapes using ESC-CHAR."
  (let ((len (length raw))
        (i 0)
        (out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)))
    (loop while (< i len) do
      (let ((ch (char raw i)))
        (cond
          ((char= ch esc-char)
           (incf i)
           (when (>= i len)
             (syntax-err "invalid Unicode escape"))
           (let ((nxt (char raw i)))
             (cond
               ((char= nxt esc-char)
                (vector-push-extend esc-char out)
                (incf i))
               ((char= nxt #\+)
                (let ((cp (%pg-parse-hex-cp raw (1+ i) 6)))
                  (when (or (= cp 0)
                            (> cp #x10FFFF)
                            (and (>= cp #xD800) (<= cp #xDFFF)))
                    (syntax-err "invalid Unicode escape value"))
                  (vector-push-extend (code-char cp) out)
                  (incf i 7)))
               (t
                (let ((cp (%pg-parse-hex-cp raw i 4)))
                  (cond
                    ((= cp 0)
                     (syntax-err "invalid Unicode escape value"))
                    ((and (>= cp #xD800) (<= cp #xDBFF))
                     (let ((j (+ i 4)))
                       (unless (and (< j len) (char= (char raw j) esc-char))
                         (syntax-err "invalid Unicode surrogate pair"))
                       (let ((cp2 (%pg-parse-hex-cp raw (1+ j) 4)))
                         (unless (and (>= cp2 #xDC00) (<= cp2 #xDFFF))
                           (syntax-err "invalid Unicode surrogate pair"))
                         (vector-push-extend
                          (code-char (+ #x10000
                                        (ash (- cp #xD800) 10)
                                        (- cp2 #xDC00)))
                          out)
                         (incf i 9))))
                    ((and (>= cp #xDC00) (<= cp #xDFFF))
                     (syntax-err "invalid Unicode surrogate pair"))
                    (t
                     (vector-push-extend (code-char cp) out)
                     (incf i 4))))))))
          (t
           (vector-push-extend ch out)
           (incf i)))))
    (coerce out 'string)))

(defun %pg-parse-uescape-clause ()
  "Parse optional `UESCAPE ''c''' and return the escape character (default #\\)."
  (if (accept-kw "uescape")
      (let ((pos *tpos*))
        (unless (eq (svref *tkinds* pos) :str)
          (syntax-err "UESCAPE must be followed by a string literal"))
        (let ((s (svref *tvals* pos)))
          (advance-tok)
          (unless (= (length s) 1)
            (syntax-err "invalid Unicode escape character"))
          (let ((ch (char s 0)))
            (when (or (%pg-hex-digit-val ch)
                      (char= ch #\+)
                      (char= ch #\')
                      (char= ch #\")
                      (char= ch #\Space)
                      (char= ch #\Tab)
                      (char= ch #\Newline)
                      (char= ch #\Return)
                      (char= ch #\Page))
              (syntax-err "invalid Unicode escape character"))
            ch)))
      #\\))

(defun %pg-parse-uescape-token (expected-kind expected-quote)
  "Consume `U&<lit-or-qident> [UESCAPE ''c'']' and return the decoded string."
  (advance-tok) ; u
  (advance-tok) ; &
  (unless (eq (svref *tkinds* *tpos*) expected-kind)
    (syntax-err "expected string or identifier after U&"))
  (let ((raw (svref *tvals* *tpos*)))
    (advance-tok)
    (%pg-decode-unicode-escapes raw (%pg-parse-uescape-clause))))

(defun parse-name (&optional (what "identifier"))
  "Any identifier-shaped token (keywords are accepted as names)."
  (when (%pg-uescape-adjacent-p *tpos* #\")
    (return-from parse-name (%pg-parse-uescape-token :qident #\")))
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos)))
    (if (or (eq kind :ident) (eq kind :qident))
        (let ((val (svref *tvals* pos)))
          (when (< pos (1- *tlen*)) (incf *tpos*))
          val)
        (syntax-err "expected ~A" what))))

(defun parse-comma-list (fn)
  "Parse FN (',' FN)* into a list."
  (let ((out nil)
        (go-on t))
    (do ()
        ((not go-on) (nreverse out))
      (push (funcall fn) out)
      (setq go-on (accept-cpunct *p-comma*)))))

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
  (and (eq (svref *tkinds* *tpos*) :ident)
       (eq (svref *tvals* *tpos*) *kw-window*)
       (name-at-p 1)
       (kw-at-p 2 *kw-as*)
       (punct-at-p 3 *p-lparen*)))

(defun parse-opt-alias ()
  (when (%pg-uescape-adjacent-p *tpos* #\")
    (return-from parse-opt-alias (%pg-parse-uescape-token :qident #\")))
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos)))
    (cond
      ((eq kind :ident)
       (let ((val (svref *tvals* pos)))
         (cond
           ((eq val *kw-as*)
            (when (< pos (1- *tlen*)) (incf *tpos*))
            (parse-name "alias"))
           (t
            (let ((ke (svref *tkws* pos)))
              (when (and (or (null ke)
                             (and (not (kw-entry-reserved-p ke))
                                  (not (kw-entry-no-alias-p ke))))
                         (not (and (eq val *kw-window*)
                                   (window-clause-start-p)))
                         (not (and (postgres-dialect-p)
                                   (eq val *kw-with*)
                                   (or (kw-at-p 1 "check")
                                       (and (or (kw-at-p 1 "cascaded") (kw-at-p 1 "local"))
                                            (kw-at-p 2 "check")))))
                         (not (and (postgres-dialect-p)
                                   (string= val "tablesample")
                                   (name-at-p 1)
                                   (punct-at-p 2 *p-lparen*)))
                         (not (and (postgres-dialect-p)
                                   (string= val "for")
                                   (or (kw-at-p 1 "update")
                                       (kw-at-p 1 "share")
                                       (and (kw-at-p 1 "no") (kw-at-p 2 "key"))
                                       (and (kw-at-p 1 "key") (kw-at-p 2 "share"))))))
                (when (< pos (1- *tlen*)) (incf *tpos*))
                val))))))
      ((eq kind :qident)
       (let ((val (svref *tvals* pos)))
         (when (< pos (1- *tlen*)) (incf *tpos*))
         val))
      (t nil))))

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
    ("blob" . "BLOB") ("bytea" . "BLOB")
    ("double precision" . "REAL") ("character varying" . "TEXT")
    ("serial" . "INTEGER") ("bigserial" . "INTEGER") ("smallserial" . "INTEGER")
    ("timestamptz" . "TIMESTAMPTZ") ("timestamp with time zone" . "TIMESTAMPTZ")
    ("timestamp without time zone" . "TIMESTAMP")))

(defparameter *pg-type-aliases*
  '(("bool" . "BOOLEAN")
    ("boolean" . "BOOLEAN")
    ("numeric" . "NUMERIC")
    ("decimal" . "DECIMAL")
    ("double precision" . "DOUBLE PRECISION")
    ("float4" . "FLOAT4")
    ("float8" . "FLOAT8")
    ("int2" . "INT2")
    ("smallint" . "SMALLINT")
    ("int4" . "INT4")
    ("int8" . "INT8")
    ("bigint" . "BIGINT")
    ("varchar" . "VARCHAR")
    ("character varying" . "CHARACTER VARYING")
    ("char" . "CHAR")
    ("character" . "CHARACTER")
    ("bpchar" . "BPCHAR")
    ("bytea" . "BYTEA")
    ("timestamptz" . "TIMESTAMPTZ")
    ("timestamp with time zone" . "TIMESTAMPTZ")
    ("timestamp without time zone" . "TIMESTAMP")
    ("timestamp" . "TIMESTAMP")
    ("date" . "DATE")
    ("timetz" . "TIMETZ")
    ("time with time zone" . "TIMETZ")
    ("time without time zone" . "TIME")
    ("time" . "TIME")
    ("interval" . "INTERVAL")
    ("json" . "JSON")
    ("jsonb" . "JSONB")))

(defun normalize-type-name (name)
  (let* ((lower (string-downcase name))
         (pair (if (postgres-dialect-p)
                   (or (assoc lower *pg-type-aliases* :test #'string=)
                       (assoc lower *type-aliases* :test #'string=))
                   (assoc lower *type-aliases* :test #'string=))))
    (if pair (cdr pair) (string-upcase name))))

(defun %parse-pg-tz-suffix (name)
  "Consume optional WITH/WITHOUT TIME ZONE after TIMESTAMP or TIME in PG mode."
  (if (and (postgres-dialect-p)
           (or (string= name "timestamp") (string= name "time")))
      (cond
        ((accept-kw "with")
         (expect-kw "time")
         (expect-kw "zone")
         (concatenate 'string name " with time zone"))
        ((accept-kw "without")
         (expect-kw "time")
         (expect-kw "zone")
         (concatenate 'string name " without time zone"))
        (t name))
      name))

(defun %pg-preserve-typmod-type-p (norm-base)
  "True for PostgreSQL types whose `(p[,s])' typmod is preserved on normalized
type names for CAST execution and pgwire scale inference."
  (and (postgres-dialect-p)
       (member norm-base
               '("NUMERIC" "DECIMAL" "TIMETZ"
                 "CHAR" "CHARACTER" "BPCHAR" "VARCHAR" "CHARACTER VARYING"
                 "BIT" "VARBIT" "BIT VARYING")
               :test #'string=)))

(defun parse-type-name ()
  (unless (name-token-p (peek)) (syntax-err "expected a type name"))
  (let ((name (string-downcase (token-val (next-tok))))
        (schema nil)
        (typmod nil))
    (when (and (postgres-dialect-p) (accept-punct "."))
      (unless (name-token-p (peek)) (syntax-err "expected a type name after '.'"))
      (setq schema name
            name (string-downcase (token-val (next-tok)))))
    (let ((unqual-pg-p (or (null schema) (string= schema "pg_catalog"))))
      (when (and (postgres-dialect-p) unqual-pg-p)
        (cond
          ((and (string= name "double") (accept-kw "precision"))
           (setq name "double precision"))
          ((and (string= name "character") (accept-kw "varying"))
           (setq name "character varying"))
          ((and (string= name "bit") (accept-kw "varying"))
           (setq name "bit varying"))))
      ;; optional length/precision: VARCHAR(20), DECIMAL(10, 2), NUMERIC(5, -2), BIT(-1)
      (when (accept-punct "(")
        (let ((parts nil)
              (allow-signed (and (postgres-dialect-p)
                                 unqual-pg-p
                                 (or (string= name "numeric")
                                     (string= name "decimal")
                                     (string= name "bit")
                                     (string= name "varbit")
                                     (string= name "bit varying")))))
          (do ((more t))
              ((not more))
            (let ((sign-str ""))
              (when allow-signed
                (cond ((accept-punct "-") (setq sign-str "-"))
                      ((accept-punct "+") (setq sign-str "+"))))
              (unless (eq (token-kind (peek)) :int)
                (syntax-err "expected a type length"))
              (push (format nil "~A~D" sign-str (token-val (next-tok))) parts))
            (setq more (accept-punct ",")))
          (expect-punct ")")
          (setq typmod (format nil "(~{~A~^,~})" (nreverse parts)))))
      (when unqual-pg-p
        (setq name (%parse-pg-tz-suffix name)))
      (let* ((preserve-pg-cat-bit-p
               (and (postgres-dialect-p)
                    schema
                    (string= schema "pg_catalog")
                    (string= name "bit")))
             (norm (if (and unqual-pg-p (not preserve-pg-cat-bit-p))
                       (normalize-type-name name)
                       (concatenate 'string schema "." (string-upcase name)))))
        (when (and typmod
                   (or (%pg-preserve-typmod-type-p norm)
                       (and preserve-pg-cat-bit-p
                            (%pg-preserve-typmod-type-p (string-upcase name)))))
          (setq norm (concatenate 'string norm typmod)))
        (loop while (and (postgres-dialect-p)
                         (or (punct-at-p 0 "[") (kw-at-p 0 "array"))) do
          (when (accept-kw "array")
            (when (accept-punct "[")
              (when (eq (token-kind (peek)) :int)
                (next-tok))
              (expect-punct "]"))
            (setq norm (concatenate 'string norm "[]")))
          (when (accept-punct "[")
            (when (eq (token-kind (peek)) :int)
              (next-tok))
            (expect-punct "]")
            (setq norm (concatenate 'string norm "[]"))))
        norm))))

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
(defparameter *pg-concat-prec* 50)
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
(defparameter *pg-infix-concat-info* (cons :concat *pg-concat-prec*))
(defparameter *infix-arrow-info* (cons :json-arrow *concat-prec*))
(defparameter *infix-arrow2-info* (cons :json-arrow2 *concat-prec*))
(defparameter *infix-shift-info* (cons :shift 55))

(defun %abs-kw-at-p (idx word)
  (and (< idx *tlen*)
       (eq (svref *tkinds* idx) :ident)
       (string= (svref *tvals* idx) word)))

(defun peek-infix-at (idx)
  "If token at IDX starts an infix operator, return (CLASS . PREC)."
  (let ((kw (svref *tkws* idx)))
    (if (null kw)
        (when (and (postgres-dialect-p)
                   (%abs-kw-at-p idx "similar")
                   (%abs-kw-at-p (1+ idx) "to"))
          '(:pg-similar . 40))
        (if (eq (svref *tkinds* idx) :punct)
            (if (and (postgres-dialect-p) (eq (car kw) :concat))
                *pg-infix-concat-info*
                kw)
            (let ((entry (kw-entry-infix-info kw)))
              (let ((res (if (eq entry :not)
                             (let ((idx2 (if (< (1+ idx) *tlen*) (1+ idx) (1- *tlen*))))
                               (or (when (eq (svref *tkinds* idx2) :ident)
                                     (let ((ke2 (svref *tkws* idx2)))
                                       (when ke2 (kw-entry-not-infix-info ke2))))
                                   (when (and (postgres-dialect-p)
                                              (%abs-kw-at-p idx2 "similar")
                                              (%abs-kw-at-p (1+ idx2) "to"))
                                     '(:pg-not-similar . 40))))
                             entry)))
                (when (and res
                           (let ((cls (car res)))
                             (cond
                               ((postgres-dialect-p)
                                (cond
                                  ((and *disallow-postfix-not-null* (eq cls :not-null)) nil)
                                  ((eq cls :operator)
                                   (let ((idx2 (if (< (1+ idx) *tlen*) (1+ idx) (1- *tlen*))))
                                     (and (eq (svref *tkinds* idx2) :punct)
                                          (eq (svref *tvals* idx2) *p-lparen*))))
                                  (t t)))
                               (t
                                (and (not (eq cls :ilike))
                                     (not (eq cls :not-ilike))
                                     (not (eq cls :operator)))))))
                  res)))))))

(defun peek-infix ()
  "If the current token starts an infix operator, return (CLASS . PREC)."
  (peek-infix-at *tpos*))

(defun parse-expr (&optional (min-prec 0))
  (let ((left (parse-prefix)))
    (do ((info (peek-infix) (peek-infix)))
        ((or (null info) (< (cdr info) min-prec)) left)
      (setq left (parse-infix left info)))))

(defun pg-quantified-tail-p ()
  "True when current tokens begin `ANY|SOME|ALL (' in PostgreSQL dialect mode."
  (and (postgres-dialect-p)
       (or (kw-at-p 0 "any") (kw-at-p 0 "some") (ckw-at-p 0 *kw-all*))
       (punct-at-p 1 *p-lparen*)))

(defun parse-pg-quantified-array-tail (left op boolean-op-p)
  "Parse `ANY|SOME|ALL (<expr>)' after an infix operator in PostgreSQL mode.
Boolean operators yield `__asql_pg_any_all'; non-boolean operators yield
`__asql_pg_any_all_nonbool' so runtime raises SQLSTATE 42809 matching PG."
  (let ((quant (if (ckw-at-p 0 *kw-all*) "all" "any")))
    (advance-tok) ; any / some / all
    (advance-tok) ; (
    (let* ((subq-p (or (kw-at-p 0 *kw-select*)
                       (kw-at-p 0 *kw-with*)
                       (kw-at-p 0 *kw-values*)))
           (rhs (if subq-p
                    (make-subquery-expr :query (parse-select))
                    (parse-expr)))
           (extra (if subq-p (list (make-lit-expr :value 1)) nil)))
      (expect-punct *p-rparen*)
      (let ((call (make-func-expr :name (if boolean-op-p
                                            "__asql_pg_any_all"
                                            "__asql_pg_any_all_nonbool")
                                  :args (list* (make-lit-expr :value (string-downcase (symbol-name op)))
                                               (make-lit-expr :value quant)
                                               left
                                               rhs
                                               extra))))
        ;; Wrap in `call = 1' so pgwire infers PG bool OID (16) and emits `t'/`f'
        ;; while keeping the unaliased output column name `?column?'.
        (make-binary-expr :op :eq :left call :right (make-lit-expr :value 1))))))

(defun parse-infix (left info)
  (let ((class (car info))
        (prec (1+ (cdr info))))
    (cond
      ((eq class :cmp)
       (let* ((text (svref *tvals* *tpos*))
              (op (lookup-compare-op text)))
         (advance-tok)
         (cond
           ((and (postgres-dialect-p)
                 (or (kw-at-p 0 "any") (kw-at-p 0 "some") (ckw-at-p 0 *kw-all*))
                 (punct-at-p 1 *p-lparen*)
                 (or (kw-at-p 2 *kw-select*)
                     (kw-at-p 2 *kw-with*)
                     (kw-at-p 2 *kw-values*)))
            (let ((quant (if (ckw-at-p 0 *kw-all*) :all :any)))
              (advance-tok) ; all / any / some
              (advance-tok) ; (
              (let ((q (parse-select)))
                (expect-punct *p-rparen*)
                (cond
                  ((and (eq op :eq) (eq quant :any))
                   (make-in-expr :arg left :items nil :query q :not-p nil))
                  ((and (eq op :ne) (eq quant :all))
                   (make-in-expr :arg left :items nil :query q :not-p t))
                  (t
                   (make-quantified-expr :op op :quantifier quant
                                         :left left :query q))))))
           ((pg-quantified-tail-p)
            (parse-pg-quantified-array-tail left op t))
           (t
            (make-binary-expr :op op :left left :right (parse-expr prec))))))
      ((eq class :or) (advance-tok)
       (make-binary-expr :op :or :left left :right (parse-expr prec)))
      ((eq class :and) (advance-tok)
       (make-binary-expr :op :and :left left :right (parse-expr prec)))
      ((eq class :add)
       (let* ((text (svref *tvals* *tpos*))
              (op (if (eq text *p-plus*) :add :sub)))
         (advance-tok)
         (if (pg-quantified-tail-p)
             (parse-pg-quantified-array-tail left op nil)
             (make-binary-expr :op op :left left :right (parse-expr prec)))))
      ((eq class :mul)
       (let* ((text (svref *tvals* *tpos*))
              (op (cond ((eq text *p-star*) :mul)
                        ((eq text *p-slash*) :div)
                        (t :mod))))
         (advance-tok)
         (if (pg-quantified-tail-p)
             (parse-pg-quantified-array-tail left op nil)
             (make-binary-expr :op op :left left :right (parse-expr prec)))))
      ((eq class :concat) (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left :concat nil)
           (make-binary-expr :op :concat :left left :right (parse-expr prec))))
      ((and (postgres-dialect-p) (eq class :pow))
       (advance-tok)
       (make-func-expr :name "power" :args (list left (parse-expr prec))))
      ((eq class :json-arrow) (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left :json-arrow nil)
           (make-binary-expr :op :json-arrow :left left :right (parse-expr prec))))
      ((eq class :json-arrow2) (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left :json-arrow2 nil)
           (make-binary-expr :op :json-arrow2 :left left :right (parse-expr prec))))
      ((and (postgres-dialect-p)
            (member class '(:json-path :json-path-text :jsonb-delete-path)))
       (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left class nil)
           (make-binary-expr :op class :left left :right (parse-expr prec))))
      ((and (postgres-dialect-p)
            (member class '(:jsonb-contains :jsonb-contained
                            :jsonb-exists :jsonb-exists-any :jsonb-exists-all)))
       (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left class t)
           ;; Wrap in `expr = 1' so pgwire infers PG bool OID (16) and emits `t'/`f'
           ;; while keeping the unaliased output column name `?column?'.
           (make-binary-expr :op :eq
                             :left (make-binary-expr :op class :left left :right (parse-expr prec))
                             :right (make-lit-expr :value 1))))
      ((eq class :is)
       (advance-tok)
       (let ((neg (accept-kw *kw-not*)))
         (cond
           ((accept-kw *kw-null*) (make-is-null-expr :arg left :not-p neg))
           ((and (postgres-dialect-p)
                 (kw-at-p 0 "unknown")
                 (not (let ((ninfo (peek-infix-at (peek-idx 1))))
                        (and ninfo (>= (cdr ninfo) prec)))))
            (advance-tok)
            (make-is-null-expr :arg left :not-p neg))
           ((accept-kw "distinct")
            (expect-kw "from")
            (make-is-distinct-expr :left left :right (parse-expr prec) :not-p neg))
           ((and (or (kw-at-p 0 *kw-true*) (kw-at-p 0 *kw-false*))
                 (not (let ((ninfo (peek-infix-at (peek-idx 1))))
                        (and ninfo (>= (cdr ninfo) prec)))))
            (let* ((want-true (accept-kw *kw-true*))
                   (cond-expr (if want-true
                                  left
                                  (progn (expect-kw *kw-false*)
                                         (make-unary-expr :op :not :arg left))))
                   (then-v (make-lit-expr :value (if neg 0 1)
                                          :bool-p (postgres-dialect-p)))
                   (else-v (make-lit-expr :value (if neg 1 0)
                                          :bool-p (postgres-dialect-p))))
              (make-case-expr :operand nil
                              :whens (list (cons cond-expr then-v))
                              :else else-v)))
           (t
            (make-is-distinct-expr :left left :right (parse-expr prec)
                                   :not-p (not neg))))))
      ((eq class :shift)
       (let* ((text (svref *tvals* *tpos*))
              (op (if (eq text *p-lshift*) :lshift :rshift)))
         (advance-tok)
         (if (pg-quantified-tail-p)
             (parse-pg-quantified-array-tail left op nil)
             (make-binary-expr :op op :left left :right (parse-expr prec)))))
      ((eq class :notnull) (advance-tok) (make-is-null-expr :arg left :not-p t))
      ((eq class :isnull) (advance-tok) (make-is-null-expr :arg left :not-p nil))
      ((eq class :not-null) (advance-tok) (expect-kw *kw-null*) (make-is-null-expr :arg left :not-p t))
      ((eq class :in) (advance-tok) (parse-in-tail left nil))
      ((eq class :not-in) (advance-tok) (expect-kw "in") (parse-in-tail left t))
      ((eq class :like) (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left :like t)
           (parse-like-tail left nil nil)))
      ((eq class :not-like) (advance-tok) (expect-kw "like")
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left :not-like t)
           (parse-like-tail left t nil)))
      ((eq class :ilike) (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left :ilike t)
           (parse-like-tail left nil nil t)))
      ((eq class :not-ilike) (advance-tok) (expect-kw "ilike")
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left :not-ilike t)
           (parse-like-tail left t nil t)))
      ((eq class :glob) (advance-tok) (parse-like-tail left nil t))
      ((eq class :not-glob) (advance-tok) (expect-kw "glob") (parse-like-tail left t t))
      ((eq class :cast-op) (advance-tok) (pg-make-cast-expr left (parse-type-name)))
      ((and (postgres-dialect-p)
            (or (eq class :pg-regex)
                (eq class :pg-regex-ci)
                (eq class :pg-not-regex)
                (eq class :pg-not-regex-ci)))
       (advance-tok)
       (if (pg-quantified-tail-p)
           (parse-pg-quantified-array-tail left class t)
           (make-binary-expr :op class :left left :right (parse-expr prec))))
      ((and (postgres-dialect-p) (eq class :operator))
       (advance-tok)
       (parse-pg-operator-tail left prec))
      ((and (postgres-dialect-p)
            (or (eq class :pg-similar) (eq class :pg-not-similar)))
       (advance-tok)
       (when (eq class :pg-not-similar)
         (expect-kw "similar"))
       (expect-kw "to")
       (let* ((pat (parse-expr (1+ *cmp-prec*)))
              (has-esc (accept-kw "escape"))
              (esc (when has-esc (parse-expr (1+ *cmp-prec*)))))
         (cond
           ((and has-esc (lit-expr-p esc) (eq (lit-expr-value esc) :null))
            (make-lit-expr :value :null))
           ((and has-esc (lit-expr-p esc) (stringp (lit-expr-value esc))
                 (> (length (lit-expr-value esc)) 1))
            (error 'sql-runtime-error :code "22025"
                   :message "invalid escape string"))
           ((and (lit-expr-p pat) (eq (lit-expr-value pat) :null))
            (make-lit-expr :value :null))
           ((and (lit-expr-p pat) (stringp (lit-expr-value pat))
                 (or (not has-esc)
                     (and (lit-expr-p esc) (stringp (lit-expr-value esc)))))
            (let* ((esc-char (if has-esc
                                 (let ((es (lit-expr-value esc)))
                                   (if (> (length es) 0) (char es 0) nil))
                                 #\\))
                   (regex (%pg-similar-to-regex (lit-expr-value pat) esc-char
                                                :substring-p nil))
                   (call (make-func-expr :name "regexp_like"
                                         :args (list left (make-lit-expr :value regex)))))
              (if (eq class :pg-not-similar)
                  (pg-make-cast-expr (make-unary-expr :op :not :arg call) "boolean")
                  (pg-make-cast-expr call "boolean"))))
           (t
            (unsupported "SIMILAR TO with non-literal pattern or escape is not supported")))))
      ((and (postgres-dialect-p)
            (member class '(:jsonb-path-match :jsonb-path-exists :array-overlap)))
       (cond
         ((and *pg-enable-next-ast*
               (or (eq class :jsonb-path-match) (eq class :jsonb-path-exists)))
          (parse-pg-jsonpath-op left class prec))
         ((and *pg-enable-next-ast* (eq class :array-overlap))
          (advance-tok)
          ;; Wrap in `expr = 1' so pgwire infers PG bool OID (16) and emits `t'/`f'
          ;; while keeping the unaliased output column name `?column?'.
          (make-binary-expr
           :op :eq
           :left (make-func-expr :name "__asql_pg_array_overlap"
                                 :args (list left (parse-expr prec)))
           :right (make-lit-expr :value 1)))
         (t
          (let ((op-text (svref *tvals* *tpos*)))
            (advance-tok)
            (parse-expr prec)
            (unsupported "operator ~A is not supported" op-text)))))
      ((eq class :match)
       (advance-tok)
       (make-match-expr :left left :right (parse-expr prec)))
      ((eq class :between) (advance-tok) (parse-between-tail left nil (1+ (cdr info))))
      ((eq class :not-between)
       (advance-tok) (expect-kw "between") (parse-between-tail left t (1+ (cdr info))))
      ((eq class :collate)
       (advance-tok)
       (make-collate-expr :arg left :collation (parse-collation-name)))
      (t (syntax-err "unexpected infix operator")))))

(defun %pg-similar-regex-escape-char (ch out)
  "Write CH to stream OUT, backslash-escaping POSIX regex metacharacters."
  (when (find ch ".^$*+?()[]{}\\|")
    (write-char #\\ out))
  (write-char ch out))

(defun %pg-similar-to-regex (pattern escape-char &key substring-p)
  "Translate a SQL SIMILAR TO pattern into an anchored POSIX ERE/ARE regex.
ESCAPE-CHAR is a character or NIL (when ESCAPE '' disables escaping).
When SUBSTRING-P is true, honors up to two <esc>\" separators and returns
(VALUES regex-string subexpr-index) where subexpr-index is 0 or 1.
Otherwise returns regex-string anchored as ^(...)$."
  (let* ((len (length pattern))
         (i 0)
         (in-class nil)
         (class-start nil)
         (class-negated nil)
         (parts (list (make-string-output-stream)))
         (p0-lazy (when substring-p (make-string-output-stream)))
         (sep-count 0))
    (labels ((cur () (car parts))
             (prefix-lazy-p () (and substring-p (= sep-count 0)))
             (emit-ch (c)
               (write-char c (cur))
               (when (prefix-lazy-p) (write-char c p0-lazy)))
             (emit-str (s)
               (write-string s (cur))
               (when (prefix-lazy-p) (write-string s p0-lazy)))
             (emit-slice (start end)
               (write-string pattern (cur) :start start :end end)
               (when (prefix-lazy-p)
                 (write-string pattern p0-lazy :start start :end end)))
             (emit-lazy-q (next-i)
               (when (and (prefix-lazy-p)
                          (not (and (< next-i len) (char= (char pattern next-i) #\?))))
                 (write-char #\? p0-lazy)))
             (braced-quant-end (start)
               (let ((j (1+ start))
                     (saw-digit nil)
                     (saw-comma nil))
                 (loop while (< j len) do
                   (let ((c (char pattern j)))
                     (cond
                       ((digit-char-p c) (setq saw-digit t) (incf j))
                       ((and (char= c #\,) (not saw-comma) saw-digit)
                        (setq saw-comma t) (incf j))
                       ((and (char= c #\}) saw-digit)
                        (return-from braced-quant-end (1+ j)))
                       (t (return-from braced-quant-end nil)))))
                 nil)))
      (loop while (< i len) do
        (let ((ch (char pattern i)))
          (cond
            (in-class
             (cond
               ((and escape-char (char= ch escape-char) (< (1+ i) len))
                (let ((nxt (char pattern (1+ i))))
                  (when (find nxt "]\\-^")
                    (emit-ch #\\))
                  (emit-ch nxt)
                  (incf i 2)))
               ((and (char= ch #\[) (< (1+ i) len) (char= (char pattern (1+ i)) #\:))
                ;; Copy POSIX character class [:name:] verbatim
                (let ((close (search ":]" pattern :start2 (+ i 2))))
                  (if close
                      (progn
                        (emit-slice i (+ close 2))
                        (setq i (+ close 2)))
                      (progn
                        (emit-ch ch)
                        (incf i)))))
               ((and (char= ch #\^) (eql i class-start))
                (setq class-negated t)
                (emit-ch ch)
                (incf i))
               ((and (char= ch #\])
                     (not (eql i class-start))
                     (not (and class-negated (eql i (1+ class-start)))))
                (emit-ch ch)
                (setq in-class nil)
                (incf i))
               ((char= ch #\\)
                ;; When backslash is not the escape char, it is literal inside [...]
                (emit-str "\\\\")
                (incf i))
               (t
                (emit-ch ch)
                (incf i))))
            ((and escape-char (char= ch escape-char))
             (when (>= (1+ i) len)
               (error 'sql-runtime-error :code "22025"
                      :message "invalid escape string"))
             (let ((nxt (char pattern (1+ i))))
               (cond
                 ((and substring-p (char= nxt #\"))
                  (incf sep-count)
                  (when (> sep-count 2)
                    (error 'sql-runtime-error :code "2200C"
                           :message "SQL regular expression may not contain more than two escape-double-quote separators"))
                  (push (make-string-output-stream) parts)
                  (incf i 2))
                 (t
                  (%pg-similar-regex-escape-char nxt (cur))
                  (when (prefix-lazy-p)
                    (%pg-similar-regex-escape-char nxt p0-lazy))
                  (incf i 2)))))
            ((char= ch #\%)
             (emit-str ".*")
             (emit-lazy-q (1+ i))
             (incf i))
            ((char= ch #\_)
             (emit-ch #\.)
             (incf i))
            ((char= ch #\[)
             (setq in-class t
                   class-start (1+ i)
                   class-negated nil)
             (emit-ch #\[)
             (incf i))
            ((find ch "*+?")
             (emit-ch ch)
             (emit-lazy-q (1+ i))
             (incf i))
            ((find ch "()|")
             (emit-ch ch)
             (incf i))
            ((char= ch #\{)
             (let ((qend (braced-quant-end i)))
               (if qend
                   (progn
                     (emit-slice i qend)
                     (emit-lazy-q qend)
                     (setq i qend))
                   (progn
                     (emit-str "\\{")
                     (incf i)))))
            ((find ch ".^$\\")
             (emit-ch #\\)
             (emit-ch ch)
             (incf i))
            (t
             (emit-ch ch)
             (incf i)))))
      (let ((strs (mapcar #'get-output-stream-string (nreverse parts))))
        (if substring-p
            (cond
              ((= sep-count 0)
               (values (concatenate 'string "^(?:" (first strs) ")$") 0))
              ((= sep-count 1)
               (values (concatenate 'string "^(?:" (get-output-stream-string p0-lazy) ")(" (second strs) ")$") 1))
              (t
               (values (concatenate 'string "^(?:" (get-output-stream-string p0-lazy) ")(" (second strs) ")(?:" (third strs) ")$") 1)))
            (concatenate 'string "^(" (first strs) ")$"))))))

(defun parse-pg-jsonpath-op (left class prec)
  "Parse PostgreSQL jsonpath infix operator (`@@' or `@?') into a binary-expr."
  (advance-tok)
  (make-binary-expr
   :op (if (eq class :jsonb-path-match) :jsonpath-match :jsonpath-exists)
   :left left
   :right (parse-expr prec)))

(defun parse-pg-operator-tail (left prec)
  "Parse `([schema.]op) rhs' for PostgreSQL OPERATOR(...) syntax."
  (expect-punct *p-lparen*)
  (when (and (name-at-p 0) (punct-at-p 1 *p-dot*))
    (advance-tok)
    (advance-tok))
  (let ((pos *tpos*))
    (unless (eq (svref *tkinds* pos) :punct)
      (syntax-err "expected operator symbol in OPERATOR(...)"))
    (let* ((op-text (svref *tvals* pos))
           (op (cond
                 ((string= op-text "~")   :pg-regex)
                 ((string= op-text "~*")  :pg-regex-ci)
                 ((string= op-text "!~")  :pg-not-regex)
                 ((string= op-text "!~*") :pg-not-regex-ci)
                 ((string= op-text "@>")  :jsonb-contains)
                 ((string= op-text "<@")  :jsonb-contained)
                 ((string= op-text "?")   :jsonb-exists)
                 ((string= op-text "?|")  :jsonb-exists-any)
                 ((string= op-text "?&")  :jsonb-exists-all)
                 ((string= op-text "#>")  :json-path)
                 ((string= op-text "#>>") :json-path-text)
                 ((string= op-text "#-")  :jsonb-delete-path)
                 (t (lookup-compare-op op-text)))))
      (unless op
        (syntax-err "unsupported operator ~S in OPERATOR(...)" op-text))
      (advance-tok)
      (expect-punct *p-rparen*)
      (let ((node (make-binary-expr :op op :left left :right (parse-expr prec))))
        (if (member op '(:jsonb-contains :jsonb-contained
                         :jsonb-exists :jsonb-exists-any :jsonb-exists-all))
            (make-binary-expr :op :eq :left node :right (make-lit-expr :value 1))
            node)))))

(defun parse-collation-name ()
  "Parse the collation name after COLLATE; unknown names are refused loudly."
  (let ((first (parse-name "collation name")))
    (if (and (postgres-dialect-p) (accept-punct *p-dot*))
        (let ((name (string-upcase (parse-name "collation name"))))
          (unless (member name '("DEFAULT" "BINARY" "NOCASE" "RTRIM" "C" "POSIX") :test #'string=)
            (error 'sql-runtime-error :code "42704"
                   :message (format nil "no such collation sequence: ~A" name)))
          (if (string= name "DEFAULT") "BINARY" name))
        (let ((name (string-upcase first)))
          (cond
            ((and (postgres-dialect-p) (string= name "DEFAULT"))
             "BINARY")
            ((member name (if (postgres-dialect-p)
                              '("BINARY" "NOCASE" "RTRIM" "C" "POSIX")
                              '("BINARY" "NOCASE" "RTRIM"))
                     :test #'string=)
             name)
            (t
             (error 'sql-runtime-error :code "42704"
                    :message (format nil "no such collation sequence: ~A" name))))))))

(defun parse-between-tail (left notp min-prec)
  (let ((low (parse-expr min-prec)))
    (expect-kw "and")
    (make-between-expr :arg left :low low
                       :high (parse-expr min-prec) :not-p notp)))

(defun parse-like-tail (left notp &optional glob-p ilike-p)
  (let ((pattern (parse-expr (1+ *cmp-prec*)))
        (escape nil))
    (when (and (not glob-p) (accept-kw "escape"))
      (setq escape (parse-expr (1+ *cmp-prec*))))
    (make-like-expr :arg left :pattern pattern :escape escape
                    :not-p notp :glob-p glob-p :ilike-p ilike-p)))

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

(defparameter *pg-typed-literal-heads*
  '("date" "time" "timetz" "timestamp" "timestamptz" "interval"
    "json" "jsonb"
    "text" "varchar" "char" "character" "name" "bpchar"
    "bool" "boolean"
    "int" "int2" "int4" "int8" "integer" "smallint" "bigint"
    "numeric" "decimal" "real" "float" "float4" "float8" "double"
    "bytea" "oid" "uuid" "inet" "cidr" "xml" "point" "regclass" "regproc" "regtype")
  "Type names accepted as `TYPE ''literal''' in PostgreSQL dialect mode.")

(defun %pg-typed-literal-str-pos (start-pos)
  "Look ahead from START-POS for a PostgreSQL `type_name [(mods)] [with/without time zone] ''str'''
typed literal without mutating *TPOS*.  Returns the token index of the trailing
:STR literal if matched, or NIL."
  (let* ((kinds *tkinds*)
         (vals *tvals*)
         (tlen *tlen*)
         (head (svref vals start-pos)))
    (when (and (eq (svref kinds start-pos) :ident)
               (member head *pg-typed-literal-heads* :test #'string=))
      (let ((p (1+ start-pos)))
        (when (< p tlen)
          ;; Fast path: TYPE 'str'
          (when (eq (svref kinds p) :str)
            (return-from %pg-typed-literal-str-pos p))
          ;; Multi-word heads: double precision, character varying, time[stamp] with/without time zone
          (when (eq (svref kinds p) :ident)
            (cond
              ((and (string= head "double") (string= (svref vals p) "precision"))
               (incf p))
              ((and (string= head "character") (string= (svref vals p) "varying"))
               (incf p))
              ((and (or (string= head "timestamp") (string= head "time"))
                    (or (string= (svref vals p) "with") (string= (svref vals p) "without"))
                    (< (+ p 2) tlen)
                    (eq (svref kinds (1+ p)) :ident) (string= (svref vals (1+ p)) "time")
                    (eq (svref kinds (+ p 2)) :ident) (string= (svref vals (+ p 2)) "zone"))
               (incf p 3))))
          ;; Optional (int [, int]*) modifier
          (when (and (< p tlen)
                     (eq (svref kinds p) :punct)
                     (eq (svref vals p) *p-lparen*))
            (incf p)
            (loop
              (when (and (or (string= head "numeric") (string= head "decimal"))
                         (< p tlen)
                         (eq (svref kinds p) :punct)
                         (or (string= (svref vals p) "-")
                             (string= (svref vals p) "+")))
                (incf p))
              (unless (and (< p tlen) (eq (svref kinds p) :int))
                (return-from %pg-typed-literal-str-pos nil))
              (incf p)
              (cond
                ((and (< p tlen) (eq (svref kinds p) :punct) (eq (svref vals p) *p-comma*))
                 (incf p))
                ((and (< p tlen) (eq (svref kinds p) :punct) (eq (svref vals p) *p-rparen*))
                 (incf p)
                 (return))
                (t (return-from %pg-typed-literal-str-pos nil))))
            ;; Post-modifier WITH/WITHOUT TIME ZONE on timestamp(p) / time(p)
            (when (and (or (string= head "timestamp") (string= head "time"))
                       (< (+ p 2) tlen)
                       (eq (svref kinds p) :ident)
                       (or (string= (svref vals p) "with") (string= (svref vals p) "without"))
                       (eq (svref kinds (1+ p)) :ident) (string= (svref vals (1+ p)) "time")
                       (eq (svref kinds (+ p 2)) :ident) (string= (svref vals (+ p 2)) "zone"))
              (incf p 3)))
          (when (and (< p tlen) (eq (svref kinds p) :str))
            p))))))

(defun pg-try-parse-typed-literal (start-pos)
  "If START-POS begins a PostgreSQL typed literal `TYPE ''str''', parse and return
a CAST-EXPR (advancing *TPOS* past the literal); otherwise return NIL leaving *TPOS*
unchanged."
  (when (and (postgres-dialect-p)
             (%pg-typed-literal-str-pos start-pos))
    (let ((saved *tpos*))
      (setq *tpos* start-pos)
      (let ((ty (parse-type-name)))
        (if (eq (svref *tkinds* *tpos*) :str)
            (let ((lit (svref *tvals* *tpos*)))
              (advance-tok)
              (pg-make-cast-expr (make-lit-expr :value lit) ty))
            (progn
              (setq *tpos* saved)
              nil))))))

(defun %pg-str-continuation-p (prev-end-pos)
  "True when *SQL-TEXT* between PREV-END-POS and the next single-quoted string
contains only whitespace / -- comments and at least one newline (no /* comments)."
  (let ((i prev-end-pos)
        (n (length *sql-text*))
        (saw-nl nil))
    (loop while (< i n) do
      (let ((ch (char *sql-text* i)))
        (cond
          ((or (char= ch #\Newline) (char= ch #\Return))
           (setq saw-nl t)
           (incf i))
          ((or (char= ch #\Space) (char= ch #\Tab) (char= ch #\Page))
           (incf i))
          ((and (char= ch #\-) (< (1+ i) n) (char= (char *sql-text* (1+ i)) #\-))
           (incf i 2)
           (loop while (and (< i n) (not (char= (char *sql-text* i) #\Newline)))
                 do (incf i)))
          ((char= ch #\')
           (return-from %pg-str-continuation-p saw-nl))
          (t
           (return-from %pg-str-continuation-p nil)))))
    nil))

(defun %pg-paren-query-follows-p (&optional allow-rparen-p)
  "True after consuming an outer `(' when the next token is `(' starting a
parenthesized query inside a compound query or with trailing ORDER/LIMIT/FOR,
or (when ALLOW-RPAREN-P) directly closed by a matching `)'."
  (when (and (postgres-dialect-p) (punct-at-p 0 *p-lparen*))
    (let ((k 1))
      (loop while (punct-at-p k *p-lparen*) do (incf k))
      (when (or (kw-at-p k *kw-select*)
                (kw-at-p k *kw-with*)
                (kw-at-p k *kw-values*))
        (let ((depth 0)
              (end-idx nil))
          (loop for i from *tpos* below (1- *tlen*) do
            (when (eq (svref *tkinds* i) :punct)
              (let ((pv (svref *tvals* i)))
                (cond ((eq pv *p-lparen*) (incf depth))
                      ((eq pv *p-rparen*)
                       (decf depth)
                       (when (zerop depth)
                         (setq end-idx i)
                         (return)))))))
          (when end-idx
            (let ((next-i (1+ end-idx)))
              (and (< next-i (1- *tlen*))
                   (or (and allow-rparen-p
                            (eq (svref *tkinds* next-i) :punct)
                            (eq (svref *tvals* next-i) *p-rparen*))
                       (and (eq (svref *tkinds* next-i) :ident)
                            (let ((nv (svref *tvals* next-i)))
                              (or (eq nv *kw-union*) (eq nv *kw-intersect*)
                                  (eq nv *kw-except*) (eq nv *kw-order*)
                                  (eq nv *kw-limit*) (eq nv *kw-offset*)
                                  (string= nv "for")))))))))))))

(defun parse-prefix ()
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos)))
    (cond
      ((eq kind :ident)
       (cond
         ((%pg-uescape-adjacent-p pos #\')
          (make-lit-expr :value (%pg-parse-uescape-token :str #\')))
         ((%pg-uescape-adjacent-p pos #\")
          (%parse-pg-postfix-subscripts
           (make-col-expr :table nil :name (%pg-parse-uescape-token :qident #\"))))
         (t
          (let ((ke (svref *tkws* pos)))
            (if (null ke)
                (parse-ident-expr)
                (let ((tag (kw-entry-prefix-tag ke)))
               (cond
                 ((null tag) (parse-ident-expr))
                 ((eq tag :null) (advance-tok) (make-lit-expr :value :null))
                 ((eq tag :true) (advance-tok) (make-lit-expr :value 1 :bool-p t))
                 ((eq tag :false) (advance-tok) (make-lit-expr :value 0 :bool-p t))
                 ((eq tag :not)
                  (advance-tok) (make-unary-expr :op :not :arg (parse-expr *not-prec*)))
                 ((eq tag :exists)
                  (advance-tok)
                  (expect-punct *p-lparen*)
                  (let ((q (parse-select)))
                    (expect-punct *p-rparen*)
                    (make-exists-expr :query q :not-p nil)))
                 ((eq tag :case) (parse-case))
                 ((eq tag :cast) (parse-cast))
                 ((eq tag :raise)
                  (if (punct-at-p 1 *p-lparen*)
                      (progn (advance-tok) (parse-raise-call))
                      (parse-ident-expr)))
                 ;; CHAR(...) is a function call even though "char" is a reserved word
                 ;; for type names; only treat it as a call when immediately followed by
                 ;; "(" so CREATE TABLE t(c CHAR(10)) and CAST(x AS CHAR) keep using
                 ;; parse-type-name and a bare CHAR column reference stays a syntax error.
                 ((eq tag :char)
                  (or (pg-try-parse-typed-literal pos)
                      (cond
                        ((punct-at-p 1 *p-lparen*)
                         (advance-tok) (parse-func-call "char"))
                        ((and *index-key-context* (index-key-follower-p (peek 1)))
                         (parse-ident-expr))
                        (t (syntax-err "expected an expression")))))
                 ;; NATURAL is a join keyword but stays usable as a column / function name
                 ;; inside expressions (it can never start an expression otherwise).
                 ((eq tag :natural) (parse-ident-expr))
                 ;; LEFT(...) and RIGHT(...) are function calls when immediately followed by "(";
                 ;; LEFT JOIN / RIGHT JOIN / LEFT OUTER JOIN / RIGHT OUTER JOIN are handled in
                 ;; parse-join-type and remain unaffected.
                 ((and (eq tag :reserved)
                       (let ((name (kw-entry-str ke)))
                         (and (or (eq name *kw-left*) (eq name *kw-right*))
                              (punct-at-p 1 *p-lparen*))))
                  (let ((name (kw-entry-str ke)))
                    (advance-tok)
                    (parse-func-call name)))
                 ;; PostgreSQL typed literal with reserved type keyword (e.g. text 'a', int '1');
                 ;; KEY is unreserved in PostgreSQL so allow it as a bare identifier expression.
                 ((and (eq tag :reserved) (postgres-dialect-p))
                  (or (pg-try-parse-typed-literal pos)
                      (cond
                        ((string= (kw-entry-str ke) "key")
                         (parse-ident-expr))
                        ((and *index-key-context* (index-key-follower-p (peek 1)))
                         (parse-ident-expr))
                        (t (syntax-err "expected an expression")))))
                 ;; Inside a CREATE INDEX key list a reserved word may still name a column
                 ;; (`CREATE INDEX i ON t(key)`): allow it when the following token can only
                 ;; continue the key list.
                 ((and *index-key-context* (index-key-follower-p (peek 1)))
                  (parse-ident-expr))
                 (t (syntax-err "expected an expression")))))))))
      ((eq kind :int)
       (let ((v (svref *tvals* pos)))
         (advance-tok)
         (make-lit-expr :value (if (> v 9223372036854775807)
                                   (handler-case (float v 1.0d0)
                                     (arithmetic-error ()
                                       (unsupported "integer literal overflows double-float")))
                                   v))))
      ((eq kind :str)
       (let ((v (svref *tvals* pos))
             (end-pos (svref *tposs* pos)))
         (advance-tok)
         (when (postgres-dialect-p)
           (loop while (and (< *tpos* (1- *tlen*))
                            (eq (svref *tkinds* *tpos*) :str)
                            (%pg-str-continuation-p end-pos))
                 do (setq v (concatenate 'string v (svref *tvals* *tpos*))
                          end-pos (svref *tposs* *tpos*))
                    (advance-tok)))
         (make-lit-expr :value v)))
      ((or (eq kind :float) (eq kind :blob))
       (let ((v (svref *tvals* pos)))
         (advance-tok)
         (make-lit-expr :value v)))
      ((eq kind :qident) (parse-ident-expr))
      ((eq kind :punct)
       (let ((v (svref *tvals* pos)))
         (cond
           ((eq v *p-minus*)
            (advance-tok)
            (let ((npos *tpos*))
              (if (and (eq (svref *tkinds* npos) :int)
                       (= (svref *tvals* npos) 9223372036854775808))
                  (progn (advance-tok) (make-lit-expr :value -9223372036854775808))
                  (make-unary-expr :op :neg :arg (parse-expr *unary-prec*)))))
           ((eq v *p-plus*)
            (advance-tok) (make-unary-expr :op :plus :arg (parse-expr *unary-prec*)))
           ((and (postgres-dialect-p) (equal v "|") (punct-at-p 1 "/"))
            (advance-tok)
            (advance-tok)
            (make-func-expr :name "sqrt" :args (list (parse-expr *unary-prec*))))
           ((and (postgres-dialect-p) (eq v *p-concat*) (punct-at-p 1 "/"))
            (advance-tok)
            (advance-tok)
            (make-func-expr :name "cbrt" :args (list (parse-expr *unary-prec*))))
           ((and (postgres-dialect-p) (eq v *p-at*))
            (advance-tok)
            ;; In PostgreSQL, prefix @ has operator precedence between comparisons (40) and +/- (60).
            (make-func-expr :name "abs" :args (list (parse-expr 55))))
           ((eq v *p-lparen*)
            (advance-tok)
            (let ((res
                    (if (or (kw-at-p 0 *kw-select*)
                            (kw-at-p 0 *kw-with*)
                            (kw-at-p 0 *kw-values*)
                            (%pg-paren-query-follows-p))
                        (let ((q (parse-select)))
                          (expect-punct *p-rparen*)
                          (%parse-pg-postfix-subscripts (make-subquery-expr :query q)))
                        (let ((e (parse-expr)))
                          (if (accept-punct *p-comma*)
                              (let ((items (list e)))
                                (do ()
                                    (nil)
                                  (push (parse-expr) items)
                                  (unless (accept-punct *p-comma*) (return)))
                                (expect-punct *p-rparen*)
                                (%parse-pg-postfix-subscripts (make-row-expr :items (nreverse items))))
                              (progn
                                (expect-punct *p-rparen*)
                                (%parse-pg-postfix-subscripts e)))))))
              (when (and (postgres-dialect-p) (accept-punct *p-dot*))
                (cond
                  ((and *pg-allow-composite-field-access*
                        (col-expr-p res)
                        (null (col-expr-table res))
                        (not (punct-p (peek) "*")))
                   (setq res (make-col-expr :table (col-expr-name res)
                                            :name (parse-name "field name"))))
                  ((and *pg-enable-next-ast*
                        (star-expr-p res)
                        (stringp (star-expr-table res)))
                   (if (punct-p (peek) "*")
                       (if *pg-in-select-item-p*
                           (advance-tok)
                           (progn
                             (advance-tok)
                             (unsupported "composite field access on parenthesized expressions is not supported")))
                       (setq res (make-col-expr :table (star-expr-table res)
                                                :name (parse-name "field name")))))
                  ((and *pg-in-select-item-p*
                        (not (punct-p (peek) "*"))
                        (%pg-json-each-key-equiv res))
                   (let ((field (parse-name "field name")))
                     (if (string= field "key")
                         (let* ((equiv (%pg-json-each-key-equiv res))
                                (new-expr (make-func-expr :name equiv
                                                          :args (func-expr-args res))))
                           (setq res new-expr
                                 *pg-select-item-default-alias-node* (cons new-expr "key")))
                         (unsupported "composite field access on parenthesized expressions is not supported"))))
                  (t
                   (unless (accept-punct *p-star*)
                     (parse-name "field name"))
                   (unsupported "composite field access on parenthesized expressions is not supported"))))
              res))
           (t (syntax-err "expected an expression")))))
      ((eq kind :param)
       (let ((v (svref *tvals* pos)))
         (advance-tok)
         (make-param-expr :index v)))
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

(defun %pg-jsonb-typed-expr-p (e)
  "True when SQL AST expression E statically produces a JSONB value."
  (cond
    ((cast-expr-p e)
     (string-equal (string-trim '(#\Space #\Tab #\Newline #\Return) (cast-expr-type e))
                   "jsonb"))
    ((func-expr-p e)
     (not (null (member (string-downcase (func-expr-name e))
                        '("jsonb" "to_jsonb" "jsonb_build_array" "jsonb_build_object"
                          "jsonb_object" "jsonb_set" "jsonb_set_lax" "__asql_pg_jsonb_sub_set" "jsonb_insert"
                          "jsonb_delete" "jsonb_delete_path" "jsonb_strip_nulls"
                          "jsonb_concat" "jsonb_extract_path"
                          "jsonb_agg" "jsonb_object_agg")
                        :test #'string=))))
    ((binary-expr-p e)
     (let ((op (binary-expr-op e)))
       (or (eq op :jsonb-delete-path)
           (and (member op '(:json-arrow :json-path))
                (%pg-jsonb-typed-expr-p (binary-expr-left e))))))
    (t nil)))

(defun %parse-pg-subscript-bracket ()
  "Parse one `[expr]', `[:expr]', `[expr:]', or `[:]' subscript after consuming `['.
Returns (values SLICE-P KEY-OR-LO HI STR-KEY-P)."
  (cond
    ((accept-punct ":")
     (let ((hi (unless (punct-at-p 0 "]") (parse-expr))))
       (expect-punct "]")
       (values t nil hi (and hi (lit-expr-p hi) (stringp (lit-expr-value hi))))))
    (t
     (let* ((k (parse-expr))
            (str-k (and (lit-expr-p k) (stringp (lit-expr-value k)))))
       (if (accept-punct ":")
           (let ((hi (unless (punct-at-p 0 "]") (parse-expr))))
             (expect-punct "]")
             (values t k hi (or str-k (and hi (lit-expr-p hi) (stringp (lit-expr-value hi))))))
           (progn
             (expect-punct "]")
             (values nil k nil str-k)))))))

(defun parse-pg-array-slice-expr (base brackets)
  "Build a `__asql_pg_array_slice' func-expr from BASE and parsed BRACKETS,
where each element of BRACKETS is (SLICE-P LO-OR-IDX HI).  Omitted bounds are
represented by `:__asql_omitted__' lit-exprs so they stay distinct from NULL."
  (let ((dim-exprs nil))
    (dolist (b brackets)
      (let ((slice-p (first b))
            (lo (second b))
            (hi (third b)))
        (push (if slice-p
                  (make-func-expr
                   :name "__asql_pg_slice_range"
                   :args (list (or lo (make-lit-expr :value :__asql_omitted__))
                               (or hi (make-lit-expr :value :__asql_omitted__))))
                  (make-func-expr :name "__asql_pg_slice_index" :args (list lo)))
              dim-exprs)))
    (make-func-expr :name "__asql_pg_array_slice"
                    :args (cons base (nreverse dim-exprs)))))

(defun %parse-pg-postfix-subscripts (base)
  "Parse zero or more PostgreSQL `[key]' or `[lo:hi]' subscript suffixes after BASE.
Rewrites JSONB subscripts (and string-keyed subscripts) to `jsonb_extract_path',
raises SQLSTATE 42804 on unsupported JSONB slices or float keys, raises 0A000 on
array slices (or emits `__asql_pg_array_slice' when `*pg-enable-next-ast*' is T),
and preserves `array_element' for plain integer subscripts."
  (unless (and (postgres-dialect-p) (punct-at-p 0 "["))
    (return-from %parse-pg-postfix-subscripts base))
  (let ((keys nil)
        (brackets nil)
        (jsonb-p (%pg-jsonb-typed-expr-p base))
        (saw-str-key nil)
        (saw-slice nil)
        (slice-str-key nil))
    (loop while (punct-at-p 0 "[") do
      (advance-tok)
      (multiple-value-bind (slice-p k hi str-k) (%parse-pg-subscript-bracket)
        (push (list slice-p k hi) brackets)
        (if slice-p
            (progn
              (setq saw-slice t)
              (when str-k (setq slice-str-key t)))
            (progn
              (when str-k (setq saw-str-key t))
              (push k keys)))))
    (when (and (postgres-dialect-p) (accept-punct *p-dot*))
      (unless (accept-punct *p-star*)
        (parse-name "field name"))
      (unsupported "composite field access on subscripted expressions is not supported"))
    (when saw-slice
      (if (or jsonb-p slice-str-key)
          (error 'sql-runtime-error :code "42804"
                 :message "jsonb subscripting does not support slices")
          (if *pg-enable-next-ast*
              (return-from %parse-pg-postfix-subscripts
                (parse-pg-array-slice-expr base (nreverse brackets)))
              (unsupported "array slices are not supported"))))
    (setq keys (nreverse keys))
    (if (or jsonb-p saw-str-key)
        (progn
          (dolist (k keys)
            (when (and (lit-expr-p k) (floatp (lit-expr-value k)))
              (error 'sql-runtime-error :code "42804"
                     :message "cannot subscript type jsonb because key is not integer or text")))
          (make-func-expr :name "jsonb_extract_path" :args (cons base keys)))
        (let ((cur base))
          (dolist (k keys cur)
            (setq cur (make-func-expr :name "array_element" :args (list cur k))))))))

(defun %parse-pg-array-elem ()
  "Parse one element inside PostgreSQL ARRAY[...], allowing nested `[...]' sub-arrays."
  (if (punct-at-p 0 "[")
      (progn
        (advance-tok)
        (let ((elems nil))
          (unless (punct-at-p 0 "]")
            (loop
              (push (%parse-pg-array-elem) elems)
              (unless (accept-punct *p-comma*) (return))))
          (expect-punct "]")
          (make-func-expr :name "__asql_pg_array_lit" :args (nreverse elems))))
      (parse-expr)))

(defun parse-ident-expr ()
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos))
         (name (svref *tvals* pos))
         (ke (svref *tkws* pos)))
    (when (and (postgres-dialect-p) (not (eq kind :qident)))
      (let ((typed-lit (pg-try-parse-typed-literal pos)))
        (when typed-lit
          (return-from parse-ident-expr typed-lit))))
    (when (< pos (1- *tlen*)) (incf *tpos*))
    (let* ((npos *tpos*)
           (nkind (svref *tkinds* npos)))
      (if (eq nkind :punct)
          (let ((nv (svref *tvals* npos)))
            (cond
              ((and (postgres-dialect-p)
                    (not (eq kind :qident))
                    (string-equal name "array")
                    (equal nv "["))
               (advance-tok)
               (let ((elems nil))
                 (unless (punct-p (peek) "]")
                   (loop
                     (push (%parse-pg-array-elem) elems)
                     (unless (accept-punct *p-comma*) (return))))
                 (expect-punct "]")
                 (%parse-pg-postfix-subscripts
                  (make-func-expr :name "__asql_pg_array_lit" :args (nreverse elems)))))
              ((and (postgres-dialect-p) (equal nv "["))
               (%parse-pg-postfix-subscripts (make-col-expr :table nil :name name)))
              ((eq nv *p-lparen*)
               (if (and (postgres-dialect-p)
                        (not (eq kind :qident))
                        (string-equal name "array")
                        (or (kw-at-p 1 *kw-select*)
                            (kw-at-p 1 *kw-with*)
                            (kw-at-p 1 *kw-values*)))
                   (progn
                     (advance-tok)
                     (let ((q (parse-select)))
                       (expect-punct *p-rparen*)
                       (%parse-pg-postfix-subscripts
                        (make-func-expr :name "array"
                                        :args (list (make-subquery-expr :query q))))))
                   (%parse-pg-postfix-subscripts (parse-func-call name))))
              ((eq nv *p-dot*)
               (advance-tok)
               (let* ((p2 *tpos*)
                      (k2 (svref *tkinds* p2)))
                 (cond
                   ((and (eq k2 :punct) (eq (svref *tvals* p2) *p-star*))
                    (advance-tok)
                    (make-star-expr :table name))
                   ((or (eq k2 :ident) (eq k2 :qident))
                    (let ((second (svref *tvals* p2)))
                      (advance-tok)
                      (cond
                        ((punct-at-p 0 *p-dot*)
                         ;; schema.table.column or schema.table.*
                         (advance-tok)
                         (if (punct-at-p 0 *p-star*)
                             (progn (advance-tok) (make-star-expr :table second))
                             (%parse-pg-postfix-subscripts
                              (make-col-expr :table second :name (parse-name "column name")))))
                        ((and (postgres-dialect-p)
                              (punct-at-p 0 *p-lparen*)
                              (string= name "pg_catalog"))
                         ;; pg_catalog.func(...) -> strip pg_catalog. prefix
                         (%parse-pg-postfix-subscripts (parse-func-call second)))
                        (t
                         (%parse-pg-postfix-subscripts
                          (make-col-expr :table name :name second))))))
                   (t (syntax-err "expected a column name after \".\"")))))
              ((and (eq kind :ident) ke
                    (or (eq name *kw-current-date*)
                        (eq name *kw-current-time*)
                        (eq name *kw-current-timestamp*)))
               (make-func-expr :name name :args nil))
              (t (make-col-expr :table nil :name name))))
          (cond
            ((and (eq kind :ident) ke
                  (or (eq name *kw-current-date*)
                      (eq name *kw-current-time*)
                      (eq name *kw-current-timestamp*)))
             (make-func-expr :name name :args nil))
            (t (make-col-expr :table nil :name name)))))))

(defun filter-applicable-p (name args star)
  "True when NAME(...) is an aggregate call that can carry a FILTER clause.
The scalar two-argument form of MIN/MAX and every non-aggregate function
(ABS, ...) are excluded, matching SQLite."
  (let ((n (length args)))
    (cond ((string= name "count") (or star (= n 1)))
          ((member name '("sum" "avg" "total" "geopoly_group_bbox"
                          "json_group_array" "jsonb_group_array" "median")
                   :test #'string=)
           (= n 1))
          ((member name '("min" "max") :test #'string=) (= n 1))
          ((string= name "group_concat") (or (= n 1) (= n 2)))
          ((member name '("string_agg" "json_group_object" "jsonb_group_object"
                          "percentile" "percentile_cont" "percentile_disc")
                   :test #'string=)
           (= n 2))
          ((and (postgres-dialect-p)
                (member name '("array_agg" "json_agg" "jsonb_agg"
                               "bool_and" "every" "bool_or"
                               "bit_and" "bit_or" "bit_xor"
                               "var_pop" "var_samp" "variance"
                               "stddev_pop" "stddev_samp" "stddev"
                               "any_value")
                        :test #'string=))
           (= n 1))
          ((and (postgres-dialect-p)
                (member name '("json_object_agg" "jsonb_object_agg"
                               "covar_pop" "covar_samp" "corr")
                        :test #'string=))
           (= n 2))
          (t nil))))

(defun parse-filter-clause (name args star &optional within-group)
  "Parse the optional `FILTER (WHERE expr)' that may follow a call's closing
parenthesis, returning the predicate expression or NIL.  FILTER is not a
reserved word: it is only the clause introducer when the next token is `filter'
AND the one after it is \"(\", so `SELECT count(*) filter FROM t' keeps
parsing FILTER as an alias."
  (unless (and (eq (svref *tkinds* *tpos*) :ident)
               (eq (svref *tvals* *tpos*) *kw-filter*)
               (punct-at-p 1 *p-lparen*))
    (return-from parse-filter-clause nil))
  (unless (or within-group (filter-applicable-p name args star))
    (error 'sql-unsupported-error
           :message (format nil "FILTER clause is not valid on ~A()" name)))
  (advance-tok)                              ; filter
  (expect-punct *p-lparen*)
  (expect-kw *kw-where*)
  (let ((e (parse-expr)))
    (expect-punct *p-rparen*)
    e))

(defun parse-frame-bound ()
  "Parse one bound of an explicit window frame:
UNBOUNDED PRECEDING | N PRECEDING | CURRENT ROW | N FOLLOWING | UNBOUNDED FOLLOWING."
  (cond
    ((and (kw-p (peek) "unbounded")
          (or (not (postgres-dialect-p))
              (kw-at-p 1 "preceding")
              (kw-at-p 1 "following")))
     (next-tok)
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
        (setq base-name (token-val (next-tok))
              *saw-named-window-ref* t)))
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
  (and (eq (svref *tkinds* *tpos*) :ident)
       (eq (svref *tvals* *tpos*) *kw-over*)
       (or (punct-at-p 1 *p-lparen*)
           (ident-at-p 1))))

(defun parse-over-clause ()
  "Parse the optional `OVER (...)' or `OVER <win-name>' of a window function
call, returning a WINDOW-SPEC or NIL.  OVER is not a reserved word: it only
introduces a window when followed by \"(\" or a window name, mirroring the
FILTER idiom, so `SELECT count(*) over FROM t' keeps parsing OVER as an alias."
  (unless (over-clause-start-p)
    (return-from parse-over-clause nil))
  (advance-tok)                              ; over
  (if (accept-punct *p-lparen*)
      (let ((spec (parse-window-spec-body)))
        (expect-punct *p-rparen*)
        spec)
      (let ((bname (svref *tvals* *tpos*)))
        (advance-tok)
        (setq *saw-named-window-ref* t)
        (make-window-spec :base-name bname :paren-p nil))))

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

(defun %resolve-window-refs-in-expr (e resolved)
  "Inline named window references in expression E against RESOLVED."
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
     e)))

(defun resolve-window-refs-in-order-by (order-by resolved)
  "Inline named window references in ORDER-BY items against RESOLVED."
  (dolist (oi order-by)
    (%resolve-window-refs-in-expr (order-item-expr oi) resolved)))

(defun resolve-named-windows (columns windows)
  "Resolve every named window definition in WINDOWS (validating duplicates,
nested window calls, circular/forward/unknown references, and override
conflicts), inline every named window reference in COLUMNS' expressions, and
return the resolved (name . window-spec) alist."
  (let ((all-names (mapcar #'car windows))
        (resolved nil))
    (dolist (entry windows)
      (let ((name (car entry))
            (spec (cdr entry)))
        (when (assoc name resolved :test #'string-equal)
          (if (postgres-dialect-p)
              (error 'sql-runtime-error :code "42P20"
                     :message (format nil "window ~S is already defined" name))
              (error 'sql-syntax-error
                     :message (format nil "window ~A is already defined" name))))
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
      (%resolve-window-refs-in-expr (select-item-expr it) resolved))
    resolved))

(defun %pg-parse-array-text-elems (s)
  "Parse PostgreSQL `{...}' array text into (VALUES flat-elems ok), where each
element is :NULL or a string. Nested dimensions are flattened in row-major order."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) s))
         (n (length trimmed)))
    (when (or (< n 2) (char/= (char trimmed 0) #\{))
      (return-from %pg-parse-array-text-elems (values nil nil)))
    (let ((elems nil)
          (i 0))
      (labels ((skip-ws ()
                 (loop while (and (< i n)
                                  (member (char trimmed i) '(#\Space #\Tab #\Newline #\Return)))
                       do (incf i)))
               (parse-group ()
                 (unless (and (< i n) (char= (char trimmed i) #\{))
                   (return-from %pg-parse-array-text-elems (values nil nil)))
                 (incf i)
                 (skip-ws)
                 (when (and (< i n) (char= (char trimmed i) #\}))
                   (incf i)
                   (return-from parse-group t))
                 (loop
                   (skip-ws)
                   (when (>= i n)
                     (return-from %pg-parse-array-text-elems (values nil nil)))
                   (let ((ch (char trimmed i)))
                     (cond
                       ((char= ch #\{)
                        (parse-group))
                       ((char= ch #\")
                        (incf i)
                        (let ((chars nil) (closed nil))
                          (loop while (< i n) do
                            (let ((c (char trimmed i)))
                              (cond
                                ((and (char= c #\\) (< (1+ i) n))
                                 (push (char trimmed (1+ i)) chars)
                                 (incf i 2))
                                ((char= c #\\)
                                 (return-from %pg-parse-array-text-elems (values nil nil)))
                                ((char= c #\")
                                 (incf i)
                                 (setq closed t)
                                 (return))
                                (t (push c chars) (incf i)))))
                          (unless closed
                            (return-from %pg-parse-array-text-elems (values nil nil)))
                          (push (coerce (nreverse chars) 'string) elems)))
                       (t
                        (let ((chars nil) (saw-esc nil))
                          (loop while (and (< i n)
                                           (let ((c (char trimmed i)))
                                             (and (char/= c #\,) (char/= c #\}))))
                                do
                                  (let ((c (char trimmed i)))
                                    (cond
                                      ((and (char= c #\\) (< (1+ i) n))
                                       (setq saw-esc t)
                                       (push (char trimmed (1+ i)) chars)
                                       (incf i 2))
                                      ((char= c #\\)
                                       (return-from %pg-parse-array-text-elems (values nil nil)))
                                      ((or (char= c #\") (char= c #\{))
                                       (return-from %pg-parse-array-text-elems (values nil nil)))
                                      (t (push c chars) (incf i)))))
                          (let ((raw (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                  (coerce (nreverse chars) 'string))))
                            (when (= (length raw) 0)
                              (return-from %pg-parse-array-text-elems (values nil nil)))
                            (push (if (and (not saw-esc) (string-equal raw "NULL"))
                                      :null
                                      raw)
                                  elems))))))
                   (skip-ws)
                   (cond
                     ((>= i n) (return-from %pg-parse-array-text-elems (values nil nil)))
                     ((char= (char trimmed i) #\,) (incf i))
                     ((char= (char trimmed i) #\}) (incf i) (return-from parse-group t))
                     (t (return-from %pg-parse-array-text-elems (values nil nil)))))))
        (parse-group)
        (skip-ws)
        (if (= i n)
            (values (nreverse elems) t)
            (values nil nil))))))

(defun %pg-strip-array-type-suffix (ty)
  "Strip trailing [] dimensions from PG type name TY, or NIL."
  (when (stringp ty)
    (let ((s (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) ty))))
      (loop while (and (>= (length s) 2)
                       (string= (subseq s (- (length s) 2)) "[]"))
            do (setq s (string-trim '(#\Space #\Tab) (subseq s 0 (- (length s) 2)))))
      s)))

(defun %pg-expand-variadic-const-arg (expr)
  "Expand constant PG VARIADIC array expression EXPR into (VALUES kind elems):
:NULL (for NULL array), :ELEMS with list of AST arg exprs, or :NON-CONST."
  (let* ((ty (when (cast-expr-p expr) (cast-expr-type expr)))
         (inner (if (cast-expr-p expr) (cast-expr-arg expr) expr))
         (elem-ty (%pg-strip-array-type-suffix ty)))
    (cond
      ((and (lit-expr-p inner) (eq (lit-expr-value inner) :null))
       (values :null nil))
      ((and (lit-expr-p inner) (stringp (lit-expr-value inner)))
       (multiple-value-bind (items ok) (%pg-parse-array-text-elems (lit-expr-value inner))
         (unless ok (return-from %pg-expand-variadic-const-arg (values :non-const nil)))
         (let ((out nil))
           (dolist (it items (values :elems (nreverse out)))
             (cond
               ((eq it :null)
                (push (make-lit-expr :value :null) out))
               ((member elem-ty '("int" "integer" "int2" "int4" "int8" "smallint" "bigint")
                        :test #'string=)
                (let ((iv (handler-case (parse-integer it) (error () nil))))
                  (unless iv (return-from %pg-expand-variadic-const-arg (values :non-const nil)))
                  (push (make-lit-expr :value iv) out)))
               ((member elem-ty '("bool" "boolean") :test #'string=)
                (let ((lc (string-downcase it)))
                  (cond ((member lc '("t" "true" "1" "y" "yes" "on") :test #'string=)
                         (push (make-lit-expr :value 1 :bool-p t) out))
                        ((member lc '("f" "false" "0" "n" "no" "off") :test #'string=)
                         (push (make-lit-expr :value 0 :bool-p t) out))
                        (t (return-from %pg-expand-variadic-const-arg (values :non-const nil))))))
               ((and elem-ty (not (member elem-ty '("text" "varchar" "character varying" "char" "character" "bpchar")
                                          :test #'string=)))
                (push (pg-make-cast-expr (make-lit-expr :value it) elem-ty) out))
               (t
                (push (make-lit-expr :value it) out)))))))
      ((and (func-expr-p inner)
            (string= (string-downcase (func-expr-name inner)) "__asql_pg_array_lit"))
       (let ((out nil))
         (dolist (a (func-expr-args inner) (values :elems (nreverse out)))
           (cond
             ((and (lit-expr-p a) (eq (lit-expr-value a) :null))
              (push (make-lit-expr :value :null) out))
             ((and elem-ty (not (and (lit-expr-p a) (stringp (lit-expr-value a))
                                     (member elem-ty '("text" "varchar" "character varying")
                                             :test #'string=))))
              (push (pg-make-cast-expr a elem-ty) out))
             (t (push a out))))))
      (t (values :non-const nil)))))

(defun %pg-named-arg-signature (fn-name)
  "Return (PARAMS . DEFAULTS) for PG functions supporting `name => val' calls."
  (cond
    ((string= fn-name "jsonb_set_lax")
     (cons '("target" "path" "new_value" "create_if_missing" "null_value_treatment")
           (list nil nil nil (make-lit-expr :value 1 :bool-p t)
                 (make-lit-expr :value "use_json_null"))))
    ((string= fn-name "jsonb_set")
     (cons '("target" "path" "new_value" "create_if_missing")
           (list nil nil nil (make-lit-expr :value 1 :bool-p t))))
    ((string= fn-name "jsonb_insert")
     (cons '("target" "path" "new_value" "insert_after")
           (list nil nil nil (make-lit-expr :value 0 :bool-p t))))
    (t nil)))

(defun %pg-resolve-named-call-args (fn-name pos-args named-pairs)
  "Bind POS-ARGS and NAMED-PAIRS (`name => expr') to positional arg list."
  (let ((sig (%pg-named-arg-signature (string-downcase fn-name))))
    (unless sig
      (error 'sql-unsupported-error :code "0A000"
             :message (format nil "named arguments are not supported for ~A()" fn-name)))
    (let* ((params (car sig))
           (defaults (cdr sig))
           (n (length params))
           (slots (make-array n :initial-element :unset))
           (npos (length pos-args)))
      (when (> npos n)
        (error 'sql-runtime-error :code "42883"
               :message (format nil "function ~A does not exist for given argument count" fn-name)))
      (let ((i 0))
        (dolist (a pos-args)
          (setf (aref slots i) a)
          (incf i)))
      (dolist (pair named-pairs)
        (let* ((pname (string-downcase (car pair)))
               (pval (cdr pair))
               (idx (position pname params :test #'string=)))
          (unless idx
            (error 'sql-runtime-error :code "42883"
                   :message (format nil "function ~A has no parameter named ~S" fn-name pname)))
          (unless (eq (aref slots idx) :unset)
            (syntax-err "argument ~S specified more than once in ~A()" pname fn-name))
          (setf (aref slots idx) pval)))
      (let ((last-set -1))
        (dotimes (i n)
          (if (eq (aref slots i) :unset)
              (let ((def (nth i defaults)))
                (unless def
                  (error 'sql-runtime-error :code "42883"
                         :message (format nil "required argument ~S missing in ~A()"
                                          (nth i params) fn-name)))
                (setf (aref slots i) def))
              (setq last-set i)))
        (let ((out nil))
          (dotimes (i (1+ last-set) (nreverse out))
            (push (aref slots i) out)))))))

(defun %pg-known-non-agg-func-p (name)
  "True for known PostgreSQL scalar/special functions where in-call ORDER BY
is invalid at parse time (preserving 42601 for e.g. UPPER/COALESCE while
allowing user-defined or unknown functions like aggfns() to resolve at runtime)."
  (member name '("upper" "lower" "abs" "coalesce" "nullif" "greatest" "least"
                 "length" "char_length" "character_length" "octet_length"
                 "bit_length" "substr" "substring" "btrim" "ltrim" "rtrim" "trim"
                 "replace" "position" "strpos" "left" "right" "repeat" "reverse"
                 "initcap" "concat" "concat_ws" "translate" "md5"
                 "round" "ceil" "ceiling" "floor" "trunc" "sqrt" "cbrt"
                 "power" "pow" "mod" "sign" "ln" "log" "exp"
                 "sin" "cos" "tan" "asin" "acos" "atan" "atan2" "pi" "random"
                 "to_char" "to_number" "to_date" "to_timestamp"
                 "date_part" "date_trunc" "extract" "age"
                 "now" "current_date" "current_time" "current_timestamp"
                 "pg_typeof" "typeof")
          :test #'string=))

(defun parse-func-call (name)
  (expect-punct "(")
  (when (postgres-dialect-p)
    (let ((saved-pos *tpos*))
      (cond
        ;; PostgreSQL EXTRACT(field FROM expr) -> CAST(strftime(fmt, expr) AS integer)
        ((and (string= name "extract")
              (not (punct-p (peek) "*"))
              (not (punct-p (peek) ")"))
              (name-at-p 0)
              (kw-at-p 1 "from"))
         (let ((field (string-downcase (parse-name "extract field"))))
           (expect-kw "from")
           (let ((arg (parse-expr)))
             (expect-punct ")")
             (let ((fmt (cond ((string= field "year") "%Y")
                              ((string= field "month") "%m")
                              ((string= field "day") "%d")
                              ((string= field "hour") "%H")
                              ((string= field "minute") "%M")
                              ((string= field "second") "%S")
                              ((string= field "dow") "%w")
                              ((string= field "doy") "%j")
                              ((string= field "epoch") "%s")
                              (t (unsupported "EXTRACT(~A FROM ...) is not supported"
                                              (string-upcase field))))))
               (return-from parse-func-call
                 (pg-make-cast-expr
                  (make-func-expr :name "strftime"
                                  :args (list (make-lit-expr :value fmt) arg))
                  "integer"))))))
        ;; PostgreSQL POSITION(sub IN str) -> instr(str, sub)
        ((and (string= name "position")
              (not (punct-p (peek) "*"))
              (not (punct-p (peek) ")")))
         (let ((sub (parse-expr (1+ *cmp-prec*))))
           (if (accept-kw "in")
               (let ((str (parse-expr)))
                 (expect-punct *p-rparen*)
                 (return-from parse-func-call
                   (make-func-expr :name "instr" :args (list str sub))))
               (setq *tpos* saved-pos))))
        ;; PostgreSQL SUBSTRING(s FROM a [FOR b]) / SUBSTRING(s SIMILAR p ESCAPE e)
        ((and (string= name "substring")
              (not (punct-p (peek) "*"))
              (not (punct-p (peek) ")")))
         (let ((s (parse-expr)))
           (cond
             ((accept-kw "from")
              (let* ((start (parse-expr))
                     (len (when (accept-kw "for") (parse-expr))))
                (expect-punct *p-rparen*)
                (return-from parse-func-call
                  (make-func-expr :name "substring"
                                  :args (if len (list s start len) (list s start))))))
             ((accept-kw "similar")
              (let* ((pat (parse-expr))
                     (has-esc (accept-kw "escape"))
                     (esc (when has-esc (parse-expr))))
                (expect-punct *p-rparen*)
                (cond
                  ((and has-esc (lit-expr-p esc) (eq (lit-expr-value esc) :null))
                   (return-from parse-func-call (make-lit-expr :value :null)))
                  ((and has-esc (lit-expr-p esc) (stringp (lit-expr-value esc))
                        (> (length (lit-expr-value esc)) 1))
                   (error 'sql-runtime-error :code "22025"
                          :message "invalid escape string"))
                  ((or (and (lit-expr-p s) (eq (lit-expr-value s) :null))
                       (and (lit-expr-p pat) (eq (lit-expr-value pat) :null)))
                   (return-from parse-func-call (make-lit-expr :value :null)))
                  ((and (lit-expr-p pat) (stringp (lit-expr-value pat))
                        (or (not has-esc)
                            (and (lit-expr-p esc) (stringp (lit-expr-value esc)))))
                   (let ((esc-char (if has-esc
                                       (let ((es (lit-expr-value esc)))
                                         (if (> (length es) 0) (char es 0) nil))
                                       #\\)))
                     (multiple-value-bind (regex subexpr)
                         (%pg-similar-to-regex (lit-expr-value pat) esc-char
                                               :substring-p t)
                       (return-from parse-func-call
                         (make-func-expr
                          :name "regexp_substr"
                          :args (list s
                                      (make-lit-expr :value regex)
                                      (make-lit-expr :value 1)
                                      (make-lit-expr :value 1)
                                      (make-lit-expr :value "")
                                      (make-lit-expr :value subexpr)))))))
                  (t
                   (unsupported "SUBSTRING(... SIMILAR ...) with non-literal pattern or escape is not supported")))))
             (t (setq *tpos* saved-pos)))))
        ;; PostgreSQL OVERLAY(s PLACING rep FROM start [FOR len])
        ((and (string= name "overlay")
              (not (punct-p (peek) "*"))
              (not (punct-p (peek) ")")))
         (let ((s (parse-expr)))
           (if (accept-kw "placing")
               (let* ((rep (parse-expr))
                      (start (progn (expect-kw "from") (parse-expr)))
                      (len (when (accept-kw "for") (parse-expr))))
                 (expect-punct *p-rparen*)
                 (return-from parse-func-call
                   (make-func-expr :name "__asql_pg_overlay"
                                   :args (if len
                                             (list s rep start len)
                                             (list s rep start)))))
               (setq *tpos* saved-pos))))
        ;; PostgreSQL TRIM([LEADING | TRAILING | BOTH] [chars] FROM str)
        ;;   -> ltrim(str[, chars]) / rtrim(str[, chars]) / trim(str[, chars])
        ((string= name "trim")
         (let ((target "trim")
               (has-dir nil))
           (cond
             ((accept-kw "leading")  (setq target "ltrim" has-dir t))
             ((accept-kw "trailing") (setq target "rtrim" has-dir t))
             ((accept-kw "both")     (setq target "trim"  has-dir t)))
           (cond
             ((accept-kw "from")
              (let ((str (parse-expr)))
                (expect-punct *p-rparen*)
                (return-from parse-func-call
                  (make-func-expr :name target :args (list str)))))
             (has-dir
              (let ((chars (parse-expr)))
                (expect-kw "from")
                (let ((str (parse-expr)))
                  (expect-punct *p-rparen*)
                  (return-from parse-func-call
                    (make-func-expr :name target :args (list str chars))))))
             ((and (not (punct-p (peek) ")"))
                   (not (punct-p (peek) "*")))
              (let ((first-expr (parse-expr)))
                (if (accept-kw "from")
                    (let ((str (parse-expr)))
                      (expect-punct *p-rparen*)
                      (return-from parse-func-call
                        (make-func-expr :name "trim" :args (list str first-expr))))
                    (setq *tpos* saved-pos))))
             (t
              (setq *tpos* saved-pos))))))))
  (let ((distinct nil) (star nil) (args nil) (order-by nil) (variadic-null-p nil))
    (cond
      ((punct-p (peek) "*") (next-tok) (setq star t))
      ((punct-p (peek) ")") nil)
      (t
       (cond
         ((accept-kw "distinct") (setq distinct t))
         ((accept-kw "all") nil))
       (let ((pos-args nil)
             (named-args nil)
             (saw-named nil)
             (saw-variadic nil))
         (loop
           (cond
             ((and (postgres-dialect-p) (accept-kw "variadic"))
              (when saw-variadic
                (syntax-err "VARIADIC argument must be the last argument"))
              (when saw-named
                (syntax-err "VARIADIC argument cannot follow named argument"))
              (setq saw-variadic t)
              (let ((vexpr (parse-expr))
                    (lc (string-downcase name)))
                (unless (member lc '("json_build_array" "json_build_object"
                                     "jsonb_build_array" "jsonb_build_object")
                                :test #'string=)
                  (unsupported "VARIADIC is not supported for ~A()" name))
                (multiple-value-bind (vkind velems) (%pg-expand-variadic-const-arg vexpr)
                  (cond
                    ((eq vkind :null)
                     (setq variadic-null-p t))
                    ((eq vkind :elems)
                     (dolist (ve velems)
                       (push ve pos-args)))
                    (t
                     (unsupported "VARIADIC with non-constant expression is not supported"))))))
             ((and (postgres-dialect-p)
                   (name-at-p 0)
                   (or (and (punct-at-p 1 "=") (punct-at-p 2 ">"))
                       (and (punct-at-p 1 ":") (punct-at-p 2 "="))))
              (when saw-variadic
                (syntax-err "VARIADIC argument must be the last argument"))
              (setq saw-named t)
              (let ((pname (parse-name "parameter name")))
                (advance-tok) ; = or :
                (advance-tok) ; > or =
                (push (cons pname (parse-expr)) named-args)))
             (t
              (when saw-named
                (syntax-err "positional argument cannot follow named argument"))
              (when saw-variadic
                (syntax-err "VARIADIC argument must be the last argument"))
              (push (parse-expr) pos-args)))
           (unless (accept-punct *p-comma*)
             (return)))
         (setq pos-args (nreverse pos-args))
         (setq args (if named-args
                        (%pg-resolve-named-call-args name pos-args (nreverse named-args))
                        pos-args)))
       (when (and (postgres-dialect-p) (accept-kw *kw-order*))
         (expect-kw *kw-by*)
         (unless (or (filter-applicable-p name args star)
                     (and *pg-enable-next-ast*
                          (not (%pg-known-non-agg-func-p name))))
           (syntax-err "ORDER BY inside function call is not valid on ~A()" name))
         (setq order-by (parse-order-list)))))
    (expect-punct ")")
    (let ((within-group nil))
      (when (and (postgres-dialect-p)
                 (kw-at-p 0 "within")
                 (kw-at-p 1 "group"))
        (advance-tok)
        (advance-tok)
        (expect-punct "(")
        (expect-kw "order")
        (expect-kw "by")
        (when (or distinct order-by)
          (syntax-err "WITHIN GROUP cannot be combined with DISTINCT or in-aggregate ORDER BY"))
        (setq within-group (parse-order-list))
        (expect-punct ")"))
      (when variadic-null-p
        (let ((lc (string-downcase name)))
          (return-from parse-func-call
            (pg-make-cast-expr (make-lit-expr :value :null)
                               (if (or (string= lc "jsonb_build_array")
                                       (string= lc "jsonb_build_object"))
                                   "jsonb"
                                   "json")))))
      (let* ((filter (parse-filter-clause name args star within-group))
             (over (parse-over-clause)))
        (make-func-expr :name name :args args :distinct distinct :star star
                        :filter filter :over over :order-by order-by
                        :within-group within-group)))))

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

(defun pg-text-type-name-p (ty)
  "True when TY denotes a PostgreSQL character/text type (with or without length modifier)."
  (let* ((u (string-upcase (string-trim-ws ty)))
         (paren (position #\( u))
         (base (if paren (string-trim-ws (subseq u 0 paren)) u)))
    (and (member base '("TEXT" "VARCHAR" "CHARACTER VARYING" "CHAR" "CHARACTER")
                 :test #'string=)
         t)))

(defun pg-make-cast-expr (e ty)
  "Build a cast-expr, preserving PG 'true'/'false' text for boolean literals."
  (if (and (postgres-dialect-p)
           (lit-expr-p e)
           (lit-expr-bool-p e)
           (pg-text-type-name-p ty))
      (make-cast-expr
       :arg (make-lit-expr :value (if (zerop (lit-expr-value e)) "false" "true"))
       :type ty)
      (make-cast-expr :arg e :type ty)))

(defun parse-cast ()
  (expect-kw "cast")
  (expect-punct *p-lparen*)
  (let ((e (parse-expr)))
    (expect-kw "as")
    (let* ((raw-name (and (name-at-p 0)
                          (svref *tvals* *tpos*)))
           (ty (parse-type-name)))
      (expect-punct *p-rparen*)
      (if (and (not (postgres-dialect-p))
               raw-name
               (or (string= raw-name "numeric")
                   (string= raw-name "decimal")))
          (make-binary-expr :op :add :left e :right (make-lit-expr :value 0))
          (pg-make-cast-expr e ty)))))

;;;; ---------------------------------------------------------------------------
;;;; SELECT
;;;; ---------------------------------------------------------------------------

(defun %pg-json-each-key-equiv (expr)
  "Return the equivalent `json(b)_object_keys' function name when EXPR is a
bare 1-argument `json(b)_each[_text](arg)' call, else NIL."
  (when (and (func-expr-p expr)
             (not (func-expr-distinct expr))
             (not (func-expr-star expr))
             (null (func-expr-filter expr))
             (null (func-expr-over expr))
             (= (length (func-expr-args expr)) 1))
    (let* ((raw (string-downcase (func-expr-name expr)))
           (nm (cond
                 ((and (> (length raw) 11) (string= raw "pg_catalog." :end1 11))
                  (subseq raw 11))
                 ((and (> (length raw) 7) (string= raw "public." :end1 7))
                  (subseq raw 7))
                 (t raw))))
      (cond
        ((or (string= nm "jsonb_each") (string= nm "jsonb_each_text"))
         "jsonb_object_keys")
        ((or (string= nm "json_each") (string= nm "json_each_text"))
         "json_object_keys")
        (t nil)))))

(defun parse-select-item ()
  (let* ((start *tpos*)
         (*pg-in-select-item-p* (postgres-dialect-p))
         (*pg-select-item-default-alias-node* nil)
         (expr (if (and (eq (svref *tkinds* start) :punct)
                        (eq (svref *tvals* start) *p-star*))
                   (progn (advance-tok) (make-star-expr :table nil))
                   (parse-expr)))
         (alias (parse-opt-alias)))
    ;; SQLite names an unnamed filtered aggregate (and an unnamed window call)
    ;; after the full text of the expression, FILTER/OVER clause included.
    ;; PostgreSQL uses the lowercase function name instead.
    (when (and (not (postgres-dialect-p))
               (null alias) (func-expr-p expr)
               (or (func-expr-filter expr) (func-expr-over expr)))
      (setq alias (token-span-text start)))
    (when (and (postgres-dialect-p)
               (null alias)
               (func-expr-p expr)
               (string-equal (func-expr-name expr) "__asql_pg_array_lit"))
      (setq alias "array"))
    (when (and (postgres-dialect-p)
               (null alias)
               *pg-select-item-default-alias-node*
               (eq expr (car *pg-select-item-default-alias-node*)))
      (setq alias (cdr *pg-select-item-default-alias-node*)))
    (make-select-item :expr expr :alias alias)))

(defun parse-select-list ()
  (parse-comma-list #'parse-select-item))

(defun %parse-pg-order-using-op ()
  "Parse the operator following PostgreSQL `ORDER BY ... USING'.
Returns a normalized operator string (e.g. \"<\", \">\", \"pg_catalog.<\",
\"~<~\", \"*<\").  Signals `sql-syntax-error' (42601) when malformed."
  (if (accept-kw "operator")
      (let ((schema nil))
        (expect-punct *p-lparen*)
        (when (and (name-at-p 0) (punct-at-p 1 *p-dot*))
          (setq schema (string-downcase (parse-name "schema name")))
          (advance-tok))
        (unless (and (eq (svref *tkinds* *tpos*) :punct)
                     (not (punct-at-p 0 *p-rparen*)))
          (syntax-err "expected operator symbol in USING OPERATOR(...)"))
        (let ((op-str
                (with-output-to-string (out)
                  (loop while (and (eq (svref *tkinds* *tpos*) :punct)
                                   (not (punct-at-p 0 *p-rparen*)))
                        do (princ (svref *tvals* *tpos*) out)
                           (advance-tok)))))
          (expect-punct *p-rparen*)
          (if schema
              (concatenate 'string schema "." op-str)
              op-str)))
      (let ((op-str
              (with-output-to-string (out)
                (loop while (and (eq (svref *tkinds* *tpos*) :punct)
                                 (let ((pv (svref *tvals* *tpos*)))
                                   (not (or (string= pv ",") (string= pv ")")
                                            (string= pv "(") (string= pv ";")
                                            (string= pv "[") (string= pv "]")))))
                      do (princ (svref *tvals* *tpos*) out)
                         (advance-tok)))))
        (when (= (length op-str) 0)
          (syntax-err "expected operator after USING"))
        op-str)))

(defun parse-order-item ()
  (let ((e (parse-expr))
        (dir :asc)
        (nulls nil))
    (cond ((accept-kw *kw-asc*) (setq dir :asc))
          ((accept-kw *kw-desc*) (setq dir :desc))
          ((and (postgres-dialect-p) (accept-kw "using"))
           (if *pg-enable-next-ast*
               (let ((op-str (%parse-pg-order-using-op)))
                 (cond
                   ((or (string= op-str "<") (string= op-str "pg_catalog.<"))
                    (setq dir :asc))
                   ((or (string= op-str ">") (string= op-str "pg_catalog.>"))
                    (setq dir :desc))
                   (t
                    (setq dir (list :using-op op-str)
                          *pg-order-using-custom-ops* t))))
               (progn
                 (%parse-pg-order-using-op)
                 (when (accept-kw *kw-nulls*)
                   (cond ((accept-kw *kw-first*) nil)
                         ((accept-kw *kw-last*) nil)
                         (t (syntax-err "expected FIRST or LAST after NULLS"))))
                 (unsupported "ORDER BY ... USING operator is not supported")))))
    (when (accept-kw *kw-nulls*)
      (cond ((accept-kw *kw-first*) (setq nulls :first))
            ((accept-kw *kw-last*) (setq nulls :last))
            (t (syntax-err "expected FIRST or LAST after NULLS"))))
    (make-order-item :expr e :dir dir :nulls nulls)))

(defun %pg-empty-select-list-end-p ()
  "True when the current token immediately ends an empty PG SELECT target list."
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos))
         (val (svref *tvals* pos)))
    (or (eq kind :eof)
        (and (eq kind :punct)
             (or (eq val *p-rparen*) (eq val *p-semi*)))
        (and (eq kind :ident)
             (or (eq val *kw-from*) (eq val *kw-where*)
                 (eq val *kw-group*) (eq val *kw-having*)
                 (eq val *kw-window*) (eq val *kw-union*)
                 (eq val *kw-intersect*) (eq val *kw-except*)
                 (eq val *kw-order*) (eq val *kw-limit*)
                 (eq val *kw-offset*) (string= val "for"))))))

(defun parse-order-list ()
  (parse-comma-list #'parse-order-item))

(defun setop-word-now-p ()
  "True when the current token is UNION / INTERSECT / EXCEPT."
  (and (eq (svref *tkinds* *tpos*) :ident)
       (let ((v (svref *tvals* *tpos*)))
         (or (eq v *kw-union*) (eq v *kw-intersect*) (eq v *kw-except*)))))

(defun setop-word-p (tok)
  "True when TOK is the UNION / INTERSECT / EXCEPT introducer keyword."
  (and (eq (token-kind tok) :ident)
       (member (token-val tok) '("union" "intersect" "except") :test #'string=)
       t))

(defun %pg-check-unsupported-group-by-item ()
  "In PostgreSQL mode, reject GROUPING SETS (...) with 0A000 instead of 42601."
  (when (and (postgres-dialect-p)
             (kw-at-p 0 "grouping")
             (kw-at-p 1 "sets")
             (punct-at-p 2 *p-lparen*))
    (unsupported "GROUPING SETS is not supported")))

(defun parse-select-core ()
  "Parse a single SELECT, VALUES, or PG parenthesized query without set operations or ORDER BY / LIMIT."
  (when (and (postgres-dialect-p) (punct-at-p 0 *p-lparen*))
    (advance-tok)
    (let ((inner (parse-select)))
      (expect-punct *p-rparen*)
      (return-from parse-select-core inner)))
  (when (and (eq (svref *tkinds* *tpos*) :ident)
             (eq (svref *tvals* *tpos*) *kw-values*))
    (return-from parse-select-core (parse-values-statement)))
  (when (and (postgres-dialect-p)
             (kw-at-p 0 "table"))
    (return-from parse-select-core (parse-pg-table-query)))
  (expect-ckw *kw-select*)
  (let ((*saw-named-window-ref* nil)
        (distinct nil)
        (distinct-on nil)
        (columns nil) (from nil) (where nil) (group-by nil) (having nil)
        (windows nil))
    (when (eq (svref *tkinds* *tpos*) :ident)
      (let ((v (svref *tvals* *tpos*)))
        (cond ((eq v *kw-distinct*)
               (advance-tok)
               (setq distinct t)
               (when (and (postgres-dialect-p) (accept-ckw *kw-on*))
                 (expect-punct *p-lparen*)
                 (setq distinct-on (parse-expr-list))
                 (expect-punct *p-rparen*)))
              ((eq v *kw-all*) (advance-tok)))))
    (setq columns (if (and (postgres-dialect-p) (%pg-empty-select-list-end-p))
                      nil
                      (parse-select-list)))
    (when (accept-ckw *kw-from*) (setq from (parse-from-clause)))
    (when (accept-ckw *kw-where*) (setq where (parse-expr)))
    (when (accept-ckw *kw-group*)
      (expect-ckw *kw-by*)
      (if (postgres-dialect-p)
          (progn
            (%pg-check-unsupported-group-by-item)
            (setq group-by (let ((items (list (parse-expr))))
                             (loop while (accept-punct *p-comma*)
                                   do (%pg-check-unsupported-group-by-item)
                                      (push (parse-expr) items))
                             (nreverse items))))
          (setq group-by (parse-expr-list))))
    (when (accept-ckw *kw-having*) (setq having (parse-expr)))
    (when (and (eq (svref *tkinds* *tpos*) :ident)
               (eq (svref *tvals* *tpos*) *kw-window*)
               (window-clause-start-p))
      (setq windows (parse-window-clause)))
    (when (or windows *saw-named-window-ref*)
      (setq windows (resolve-named-windows columns windows)))
    (make-stmt-select :distinct distinct :distinct-on distinct-on
                      :columns columns :from from :where where
                      :group-by group-by :having having :windows windows)))

(defun %pg-for-lock-p (x)
  "True when X is a `(:for-lock stmt clauses)' wrapper emitted for PG row-locking."
  (and (consp x) (eq (first x) :for-lock)))

(defun %parse-pg-locking-clause-start-p ()
  "True when the current tokens begin a PostgreSQL FOR UPDATE/SHARE locking clause."
  (and (postgres-dialect-p)
       (kw-at-p 0 "for")
       (or (kw-at-p 1 "update")
           (kw-at-p 1 "share")
           (and (kw-at-p 1 "no") (kw-at-p 2 "key"))
           (and (kw-at-p 1 "key") (kw-at-p 2 "share")))))

(defun %parse-pg-locking-clauses ()
  "Parse one or more PostgreSQL row-locking clauses:
  FOR { UPDATE | NO KEY UPDATE | SHARE | KEY SHARE }
      [ OF table_name [, ...] ] [ NOWAIT | SKIP LOCKED ]
Returns a list of `(strength of-tables wait-policy)' entries."
  (let ((clauses nil))
    (loop while (%parse-pg-locking-clause-start-p) do
      (expect-kw "for")
      (let ((strength
              (cond
                ((accept-kw "update") :update)
                ((accept-kw "share") :share)
                ((accept-kw "no")
                 (expect-kw "key")
                 (expect-kw "update")
                 :no-key-update)
                ((accept-kw "key")
                 (expect-kw "share")
                 :key-share)
                (t (syntax-err "expected UPDATE, NO KEY UPDATE, SHARE, or KEY SHARE after FOR"))))
            (of-tables nil)
            (wait-policy nil))
        (when (accept-kw "of")
          (setq of-tables
                (parse-comma-list (lambda () (parse-table-name "table name")))))
        (cond
          ((accept-kw "nowait") (setq wait-policy :nowait))
          ((accept-kw "skip")
           (expect-kw "locked")
           (setq wait-policy :skip-locked)))
        (push (list strength of-tables wait-policy) clauses)))
    (nreverse clauses)))

(defun parse-select ()
  "Parse a full SELECT query: a select core, any trailing set operations
(UNION [ALL] / INTERSECT / EXCEPT), then the ORDER BY / LIMIT clauses that
apply to the whole query (matching SQLite, where a compound select may only
carry ORDER BY / LIMIT at its outermost level).  A leading WITH clause wraps
the whole query."
  (when (and (eq (svref *tkinds* *tpos*) :ident)
             (eq (svref *tvals* *tpos*) *kw-with*))
    (return-from parse-select (parse-with)))
  (let ((left (parse-select-core))
        (order-by nil) (limit nil) (offset nil)
        (locking nil)
        (saw-ob-win-ref nil))
    (do ()
        ((not (setop-word-now-p)))
      (let* ((word (svref *tvals* *tpos*))
             (op (progn
                   (advance-tok)
                   (cond ((eq word *kw-intersect*)
                          (when (postgres-dialect-p) (accept-kw *kw-distinct*))
                          (if (and (postgres-dialect-p) (accept-kw *kw-all*))
                              :intersect-all
                              :intersect))
                         ((eq word *kw-except*)
                          (when (postgres-dialect-p) (accept-kw *kw-distinct*))
                          (if (and (postgres-dialect-p) (accept-kw *kw-all*))
                              :except-all
                              :except))
                         ((accept-kw *kw-all*) :union-all)
                         (t
                          (when (postgres-dialect-p) (accept-kw *kw-distinct*))
                          :union)))))
        (setq left (make-stmt-setop :op op :left left
                                    :right (parse-select-core)))))
    (when (eq (svref *tkinds* *tpos*) :ident)
      (when (and (let ((v (svref *tvals* *tpos*)))
                   (or (eq v *kw-order*) (eq v *kw-limit*) (eq v *kw-offset*)))
                 (if (postgres-dialect-p)
                     (stmt-values-p left)
                     (stmt-values-p (if (stmt-setop-p left)
                                        (stmt-setop-right left)
                                        left))))
        (let ((v (svref *tvals* *tpos*)))
          (syntax-err "~A is not allowed on a VALUES query"
                      (cond ((eq v *kw-order*) "ORDER BY")
                            ((eq v *kw-limit*) "LIMIT")
                            (t "OFFSET")))))
      (when (accept-kw *kw-order*)
        (expect-kw *kw-by*)
        (let ((*saw-named-window-ref* nil))
          (setq order-by (parse-order-list)
                saw-ob-win-ref *saw-named-window-ref*)))
      (do ()
          ((not (and (eq (svref *tkinds* *tpos*) :ident)
                     (let ((v (svref *tvals* *tpos*)))
                       (or (eq v *kw-limit*) (eq v *kw-offset*))))))
        (cond
          ((accept-kw *kw-limit*)
           (let ((e (parse-expr)))
             (if (accept-punct *p-comma*)
                 (progn (setq offset e) (setq limit (parse-expr)))
                 (setq limit e))))
          ((accept-kw *kw-offset*) (setq offset (parse-expr)))
          (t nil))))
    (when (%parse-pg-locking-clause-start-p)
      (if *pg-enable-next-ast*
          (setq locking (%parse-pg-locking-clauses))
          (unsupported "FOR UPDATE/SHARE locking clauses are not supported")))
    (when (and (or order-by limit offset)
               (or (stmt-with-p left)
                   (%pg-for-lock-p left)
                   (and (stmt-select-p left)
                        (or (stmt-select-order-by left)
                            (stmt-select-limit left)
                            (stmt-select-offset left)))
                   (and (stmt-setop-p left)
                        (or (stmt-setop-order-by left)
                            (stmt-setop-limit left)
                            (stmt-setop-offset left)))))
      (setq left (make-stmt-select
                  :columns (list (make-select-item :expr (make-star-expr)))
                  :from (make-subquery-ref :query left :alias nil))))
    (let ((result
            (cond
              ((stmt-setop-p left)
               (setf (stmt-setop-order-by left) order-by
                     (stmt-setop-limit left) limit
                     (stmt-setop-offset left) offset)
               left)
              ((stmt-values-p left)
               left)
              ((%pg-for-lock-p left)
               left)
              (t
               (setf (stmt-select-order-by left) order-by
                     (stmt-select-limit left) limit
                     (stmt-select-offset left) offset)
               (when (and (postgres-dialect-p)
                          order-by
                          (or (stmt-select-windows left) saw-ob-win-ref))
                 (resolve-window-refs-in-order-by order-by (stmt-select-windows left)))
               left))))
      (if locking
          (list :for-lock result locking)
          result))))

;;;; ---------------------------------------------------------------------------
;;;; FROM / JOIN
;;;; ---------------------------------------------------------------------------

(defun parse-from-clause ()
  (let ((left (parse-join-chain)))
    (do ()
        ((not (accept-punct *p-comma*)) left)
      (setq left (make-join-ref :type :cross :left left
                                :right (parse-join-chain) :on nil)))))

(defun parse-join-chain ()
  (let ((left (parse-table-factor)))
    (do ((jinfo (parse-join-type) (parse-join-type)))
        ((null jinfo) left)
      (let* ((jtype (car jinfo))
             (natural (cdr jinfo))
             (pg-next-p (and (postgres-dialect-p) *pg-enable-next-ast*))
             ;; In PostgreSQL (and SQL-92), a qualified join's RHS is itself a
             ;; joined_table, so `a LEFT JOIN b LEFT JOIN c ON c1 ON c2' nests
             ;; right-associatively without parentheses.  CROSS and NATURAL
             ;; joins take no ON/USING clause, so they must not consume an
             ;; enclosing qualified join's ON/USING.
             (qualified-pg-p (and pg-next-p
                                  (not natural)
                                  (not (eq jtype :cross))))
             (right (if qualified-pg-p
                        (parse-join-chain)
                        (parse-table-factor)))
             (on nil)
             (using nil)
             (using-alias nil))
        (when (or qualified-pg-p (not pg-next-p))
          (cond
            ((accept-kw *kw-on*) (setq on (parse-expr)))
            ((accept-kw *kw-using*)
             (expect-punct *p-lparen*)
             (setq using (parse-name-list))
             (expect-punct *p-rparen*)
             (when (and (postgres-dialect-p) (accept-kw *kw-as*))
               (setq using-alias (parse-name "join alias"))))
            (qualified-pg-p
             (syntax-err "expected ON or USING clause after JOIN"))))
        ;; A NATURAL join derives its own column list from the two inputs, so
        ;; an explicit ON / USING would silently contradict it: refuse loudly.
        (when (and natural (or on using))
          (syntax-err "a NATURAL join may not have an ON or USING clause"))
        (setq left (make-join-ref :type jtype :left left :right right
                                  :on on :using using :natural natural
                                  :using-alias using-alias))))))

(defun parse-join-type ()
  "Consume a join introducer.  Returns (KIND . NATURAL-P), or NIL when the next
token does not start a join.  KIND is :inner, :left, :right, :full or :cross."
  (let ((pos *tpos*))
    (when (eq (svref *tkinds* pos) :ident)
      (let* ((natural nil)
             (v (svref *tvals* pos)))
        (when (eq v *kw-natural*)
          (setq natural t)
          (advance-tok)
          (setq pos *tpos*)
          (if (eq (svref *tkinds* pos) :ident)
              (setq v (svref *tvals* pos))
              (syntax-err "expected JOIN after NATURAL")))
        (cond
          ((eq v *kw-join*) (advance-tok) (cons :inner natural))
          ((eq v *kw-left*) (advance-tok) (accept-kw *kw-outer*) (expect-kw *kw-join*) (cons :left natural))
          ((eq v *kw-inner*) (advance-tok) (expect-kw *kw-join*) (cons :inner natural))
          ((eq v *kw-cross*)
           (advance-tok)
           (when natural
             (syntax-err "NATURAL cannot be combined with CROSS JOIN"))
           (expect-kw *kw-join*)
           (cons :cross nil))
          ((eq v *kw-right*) (advance-tok) (accept-kw *kw-outer*) (expect-kw *kw-join*) (cons :right natural))
          ((eq v *kw-full*) (advance-tok) (accept-kw *kw-outer*) (expect-kw *kw-join*) (cons :full natural))
          (natural (syntax-err "expected JOIN after NATURAL"))
          (t nil))))))

(defun parse-opt-col-alias-list ()
  "Parse an optional PostgreSQL derived-table column alias list `(c1, c2, ...)'."
  (when (and (postgres-dialect-p) (accept-punct *p-lparen*))
    (prog1 (parse-name-list)
      (expect-punct *p-rparen*))))

(defun %pg-parse-strict-int-string (s)
  "Parse optional leading/trailing ASCII whitespace, optional +/- sign, and digits.
Returns (values INTEGER T) or (values NIL NIL)."
  (let* ((len (length s))
         (i 0)
         (end len)
         (neg nil))
    (loop while (and (< i end) (member (char s i) '(#\Space #\Tab #\Newline #\Return)))
          do (incf i))
    (loop while (and (> end i) (member (char s (1- end)) '(#\Space #\Tab #\Newline #\Return)))
          do (decf end))
    (when (>= i end) (return-from %pg-parse-strict-int-string (values nil nil)))
    (let ((c (char s i)))
      (cond ((char= c #\-) (setq neg t) (incf i))
            ((char= c #\+) (incf i))))
    (when (>= i end) (return-from %pg-parse-strict-int-string (values nil nil)))
    (let ((acc 0))
      (loop while (< i end) do
        (let ((d (digit-char-p (char s i))))
          (unless d (return-from %pg-parse-strict-int-string (values nil nil)))
          (setq acc (+ (* acc 10) d))
          (incf i)))
      (values (if neg (- acc) acc) t))))

(defun %pg-int-type-bounds (type-name)
  "Return (values MIN MAX) for PG integer type TYPE-NAME, or NIL."
  (let ((ty (and (stringp type-name) (string-downcase type-name))))
    (cond
      ((member ty '("int2" "smallint") :test #'string=)
       (values -32768 32767))
      ((member ty '("int" "integer" "int4") :test #'string=)
       (values -2147483648 2147483647))
      ((member ty '("int8" "bigint") :test #'string=)
       (values -9223372036854775808 9223372036854775807))
      (t nil))))

(defun %pg-try-fold-gs-int (expr)
  "Conservatively fold a constant integer/NULL expression for generate_series.
Returns (values VAL OK-P) where VAL is :null or a signed 64-bit integer.
Never signals; returns (values NIL NIL) for anything dynamic or out-of-range."
  (let ((i64-min -9223372036854775808)
        (i64-max 9223372036854775807))
    (cond
      ((lit-expr-p expr)
       (let ((v (lit-expr-value expr)))
         (cond ((eq v :null) (values :null t))
               ((and (integerp v) (<= i64-min v i64-max)) (values v t))
               (t (values nil nil)))))
      ((unary-expr-p expr)
       (multiple-value-bind (v ok) (%pg-try-fold-gs-int (unary-expr-arg expr))
         (if (and ok (integerp v))
             (case (unary-expr-op expr)
               (:neg (let ((nv (- v)))
                       (if (<= i64-min nv i64-max) (values nv t) (values nil nil))))
               (:plus (values v t))
               (otherwise (values nil nil)))
             (values nil nil))))
      ((cast-expr-p expr)
       (multiple-value-bind (lo hi) (%pg-int-type-bounds (cast-expr-type expr))
         (if (null lo)
             (values nil nil)
             (let ((arg (cast-expr-arg expr)))
               (cond
                 ((and (lit-expr-p arg) (eq (lit-expr-value arg) :null))
                  (values :null t))
                 ((and (lit-expr-p arg) (stringp (lit-expr-value arg)))
                  (multiple-value-bind (n ok) (%pg-parse-strict-int-string (lit-expr-value arg))
                    (if (and ok (<= lo n hi))
                        (values n t)
                        (values nil nil))))
                 (t
                  (multiple-value-bind (n ok) (%pg-try-fold-gs-int arg)
                    (cond ((and ok (eq n :null)) (values :null t))
                          ((and ok (integerp n) (<= lo n hi)) (values n t))
                          (t (values nil nil))))))))))
      ((binary-expr-p expr)
       (let ((op (binary-expr-op expr)))
         (if (member op '(:add :sub :mul))
             (multiple-value-bind (l lok) (%pg-try-fold-gs-int (binary-expr-left expr))
               (multiple-value-bind (r rok) (%pg-try-fold-gs-int (binary-expr-right expr))
                 (if (and lok rok (integerp l) (integerp r))
                     (let ((res (case op
                                  (:add (+ l r))
                                  (:sub (- l r))
                                  (:mul (* l r)))))
                       (if (<= i64-min res i64-max) (values res t) (values nil nil)))
                     (values nil nil))))
             (values nil nil))))
      (t (values nil nil)))))

(defun %pg-encode-gs-token (v)
  (cond ((eq v :null) "null")
        ((< v 0) (format nil "n~D" (- v)))
        (t (format nil "~D" v))))

(defun %pg-build-generate-series-ref (args alias col-aliases)
  "Build a subquery-ref implementing PostgreSQL generate_series(start, stop [, step])."
  (when (and col-aliases (> (length col-aliases) 1))
    (error 'sql-runtime-error :code "42P10"
           :message (format nil "table ~S has 1 columns available but ~D columns specified"
                            alias (length col-aliases))))
  (let ((nargs (length args)))
    (unless (or (= nargs 2) (= nargs 3))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function generate_series() with ~D arguments does not exist"
                              nargs)))
    (let* ((start-e (first args))
           (stop-e (second args))
           (step-e (if (= nargs 3) (third args) (make-lit-expr :value 1)))
           (table-alias (or alias "generate_series"))
           (col-alias (cond (col-aliases (first col-aliases))
                            (alias alias)
                            (t "generate_series"))))
      (multiple-value-bind (sv sok) (%pg-try-fold-gs-int start-e)
        (multiple-value-bind (ev eok) (%pg-try-fold-gs-int stop-e)
          (multiple-value-bind (stv stok) (%pg-try-fold-gs-int step-e)
            (if (and sok eok stok)
                (let ((encoded (format nil "__asql_gs__~A_~A_~A"
                                       (%pg-encode-gs-token sv)
                                       (%pg-encode-gs-token ev)
                                       (%pg-encode-gs-token stv))))
                  (make-subquery-ref
                   :alias table-alias
                   :lateral t
                   :query (make-stmt-select
                           :columns (list (make-select-item
                                           :expr (make-col-expr :name "generate_series")
                                           :alias col-alias))
                           :from (make-table-ref :name encoded :schema "pg_catalog" :alias nil))))
                ;; Dynamic fallback: evaluate original AST expressions in a recursive CTE
                ;; so casts, overflow checks, and parameters behave identically to PG.
                (let* ((p-cte (make-cte-def
                               :name "__asql_gs_p"
                               :columns '("s" "e" "st")
                               :recursive nil
                               :query (make-stmt-select
                                       :columns (list
                                                 (make-select-item :expr start-e :alias "s")
                                                 (make-select-item :expr stop-e :alias "e")
                                                 (make-select-item
                                                  :expr (make-func-expr
                                                         :name "__asql_gs_step"
                                                         :args (list start-e stop-e step-e))
                                                  :alias "st")))))
                       (s-col (make-col-expr :name "s"))
                       (e-col (make-col-expr :name "e"))
                       (v-col (make-col-expr :name "v"))
                       (st-col (make-col-expr :name "st"))
                       (anchor (make-stmt-select
                                :columns (list (make-select-item :expr s-col :alias "v")
                                               (make-select-item :expr e-col :alias "e")
                                               (make-select-item :expr st-col :alias "st"))
                                :from (make-table-ref :name "__asql_gs_p")
                                :where (make-binary-expr
                                        :op :eq
                                        :left (make-func-expr
                                               :name "__asql_gs_in_range"
                                               :args (list s-col e-col st-col))
                                        :right (make-lit-expr :value 1))))
                       (step-arm (make-stmt-select
                                  :columns (list (make-select-item
                                                  :expr (make-binary-expr :op :add :left v-col :right st-col)
                                                  :alias "v")
                                                 (make-select-item :expr e-col :alias "e")
                                                 (make-select-item :expr st-col :alias "st"))
                                  :from (make-table-ref :name "__asql_gs_r")
                                  :where (make-binary-expr
                                          :op :eq
                                          :left (make-func-expr
                                                 :name "__asql_gs_can_step"
                                                 :args (list v-col e-col st-col))
                                          :right (make-lit-expr :value 1))))
                       (r-cte (make-cte-def
                               :name "__asql_gs_r"
                               :columns '("v" "e" "st")
                               :recursive t
                               :query (make-stmt-setop :op :union-all :left anchor :right step-arm)))
                       (outer (make-stmt-select
                               :columns (list (make-select-item :expr v-col :alias col-alias))
                               :from (make-table-ref :name "__asql_gs_r"))))
                  (make-subquery-ref
                   :alias table-alias
                   :lateral t
                   :query (make-stmt-with :ctes (list p-cte r-cte) :query outer))))))))))

(defun %pg-select-item-known-name (item)
  "Return the output column name of SELECT-ITEM if statically known, else NIL."
  (let ((a (select-item-alias item))
        (e (select-item-expr item)))
    (cond (a a)
          ((col-expr-p e) (col-expr-name e))
          ((func-expr-p e) (string-downcase (func-expr-name e)))
          (t nil))))

(defparameter *pg-col-alias-sentinel-query*
  (make-stmt-values :rows nil)
  "Unforgeable internal sentinel AST node marking parser-synthesized column-alias WITH wrappers.")

(defun %pg-col-alias-sentinel-ref (inner alias col-aliases)
  "Wrap INNER in a sentinel WITH subquery so BUILD-FROM / PREPARE-FROM apply
COL-ALIASES after executing INNER with its original column scope intact."
  (make-subquery-ref
   :alias alias
   :query (make-stmt-with
           :ctes (list (make-cte-def :name "__asql_pg_col_aliases__"
                                     :columns col-aliases
                                     :recursive nil
                                     :query *pg-col-alias-sentinel-query*))
           :query inner)))

(defun %pg-wrap-subquery-col-aliases (inner alias col-aliases)
  "Wrap derived-table subquery INNER with PostgreSQL column alias list COL-ALIASES."
  (unless col-aliases
    (return-from %pg-wrap-subquery-col-aliases
      (make-subquery-ref :query inner :alias alias)))
  (cond
    ((stmt-values-p inner)
     (let* ((rows (stmt-values-rows inner))
            (ncols (if rows (length (first rows)) 0)))
       (dolist (r (rest rows))
         (unless (= (length r) ncols)
           (error 'sql-runtime-error :code "42601"
                  :message "VALUES lists must all be the same length")))
       (when (> (length col-aliases) ncols)
         (error 'sql-runtime-error :code "42P10"
                :message (format nil "table ~S has ~D columns available but ~D columns specified"
                                 alias ncols (length col-aliases))))
       (let ((items nil)
             (ncal (length col-aliases)))
         (dotimes (i ncols)
           (let* ((base-name (format nil "column~D" (1+ i)))
                  (out-name (if (< i ncal) (nth i col-aliases) base-name)))
             (push (make-select-item :expr (make-col-expr :name base-name)
                                     :alias out-name)
                   items)))
         (make-subquery-ref
          :alias alias
          :query (make-stmt-select
                  :columns (nreverse items)
                  :from (make-subquery-ref :query inner :alias nil))))))
    ((stmt-select-p inner)
     (let* ((cols (stmt-select-columns inner))
            (has-star (some (lambda (it) (star-expr-p (select-item-expr it))) cols)))
       (if has-star
           (%pg-col-alias-sentinel-ref inner alias col-aliases)
           (let ((ncols (length cols))
                 (ncal (length col-aliases)))
             (when (> ncal ncols)
               (error 'sql-runtime-error :code "42P10"
                      :message (format nil "table ~S has ~D columns available but ~D columns specified"
                                       alias ncols ncal)))
             (let* ((orig-names (mapcar #'%pg-select-item-known-name cols))
                    (unique-known (and (every #'stringp orig-names)
                                       (= (length (remove-duplicates
                                                   (mapcar #'string-downcase orig-names)
                                                   :test #'string=))
                                          ncols))))
               (cond
                 ((and (null (stmt-select-order-by inner))
                       (null (stmt-select-group-by inner))
                       (null (stmt-select-having inner)))
                  (let ((new-cols nil))
                    (dotimes (i ncols)
                      (let ((it (nth i cols)))
                        (push (make-select-item
                               :expr (select-item-expr it)
                               :alias (if (< i ncal)
                                          (nth i col-aliases)
                                          (select-item-alias it)))
                              new-cols)))
                    (let ((cloned (copy-stmt-select inner)))
                      (setf (stmt-select-columns cloned) (nreverse new-cols))
                      (make-subquery-ref :query cloned :alias alias))))
                 (unique-known
                  (let ((items nil))
                    (dotimes (i ncols)
                      (let ((orig (nth i orig-names)))
                        (push (make-select-item
                               :expr (make-col-expr :name orig)
                               :alias (if (< i ncal) (nth i col-aliases) orig))
                              items)))
                    (make-subquery-ref
                     :alias alias
                     :query (make-stmt-select
                             :columns (nreverse items)
                             :from (make-subquery-ref :query inner :alias nil)))))
                 (t
                  (%pg-col-alias-sentinel-ref inner alias col-aliases))))))))
    ((or (stmt-setop-p inner) (stmt-with-p inner))
     (let* ((leftmost (loop for s = inner
                            then (cond ((stmt-setop-p s) (stmt-setop-left s))
                                       ((stmt-with-p s) (stmt-with-query s))
                                       (t nil))
                            while (or (stmt-setop-p s) (stmt-with-p s))
                            finally (return s))))
       (cond
         ((stmt-values-p leftmost)
          (let* ((rows (stmt-values-rows leftmost))
                 (ncols (if rows (length (first rows)) 0))
                 (ncal (length col-aliases)))
            (when (> ncal ncols)
              (error 'sql-runtime-error :code "42P10"
                     :message (format nil "table ~S has ~D columns available but ~D columns specified"
                                      alias ncols ncal)))
            (let ((items nil))
              (dotimes (i ncols)
                (let* ((base-name (format nil "column~D" (1+ i)))
                       (out-name (if (< i ncal) (nth i col-aliases) base-name)))
                  (push (make-select-item :expr (make-col-expr :name base-name)
                                          :alias out-name)
                        items)))
              (make-subquery-ref
               :alias alias
               :query (make-stmt-select
                       :columns (nreverse items)
                       :from (make-subquery-ref :query inner :alias nil))))))
         ((and (stmt-select-p leftmost)
               (not (some (lambda (it) (star-expr-p (select-item-expr it)))
                          (stmt-select-columns leftmost))))
          (let* ((cols (stmt-select-columns leftmost))
                 (ncols (length cols))
                 (ncal (length col-aliases))
                 (orig-names (mapcar #'%pg-select-item-known-name cols)))
            (when (> ncal ncols)
              (error 'sql-runtime-error :code "42P10"
                     :message (format nil "table ~S has ~D columns available but ~D columns specified"
                                      alias ncols ncal)))
            (if (and (every #'stringp orig-names)
                     (= (length (remove-duplicates
                                 (mapcar #'string-downcase orig-names)
                                 :test #'string=))
                        ncols))
                (let ((items nil))
                  (dotimes (i ncols)
                    (let ((orig (nth i orig-names)))
                      (push (make-select-item
                             :expr (make-col-expr :name orig)
                             :alias (if (< i ncal) (nth i col-aliases) orig))
                            items)))
                  (make-subquery-ref
                   :alias alias
                   :query (make-stmt-select
                           :columns (nreverse items)
                           :from (make-subquery-ref :query inner :alias nil))))
                (%pg-col-alias-sentinel-ref inner alias col-aliases))))
         (t (%pg-col-alias-sentinel-ref inner alias col-aliases)))))
    (t (make-subquery-ref :query inner :alias alias))))

(defun %pg-preserve-tvf-col-type (type-start norm)
  "In PostgreSQL mode, preserve CHAR(N) / CHARACTER(N) / BPCHAR(N) (and their
array `[]' forms) for TVF column definition lists instead of collapsing to TEXT."
  (if (not (postgres-dialect-p))
      norm
      (let ((idx type-start))
        ;; Skip optional `pg_catalog.' schema qualifier.
        (when (and (< (+ idx 2) *tlen*)
                   (stringp (svref *tvals* idx))
                   (string-equal (svref *tvals* idx) "pg_catalog")
                   (eq (svref *tkinds* (1+ idx)) :punct)
                   (equal (svref *tvals* (1+ idx)) "."))
          (incf idx 2))
        (let ((base-tok (and (< idx *tlen*)
                             (stringp (svref *tvals* idx))
                             (string-downcase (svref *tvals* idx)))))
          (if (and base-tok
                   (or (string= base-tok "char")
                       (string= base-tok "bpchar")
                       (and (string= base-tok "character")
                            (not (and (< (1+ idx) *tlen*)
                                      (stringp (svref *tvals* (1+ idx)))
                                      (string-equal (svref *tvals* (1+ idx)) "varying"))))))
              (let ((base-upper (string-upcase base-tok))
                    (typmod "")
                    (end (length norm)))
                (when (and (< (+ idx 3) *tlen*)
                           (eq (svref *tkinds* (1+ idx)) :punct)
                           (equal (svref *tvals* (1+ idx)) "(")
                           (eq (svref *tkinds* (+ idx 2)) :int)
                           (eq (svref *tkinds* (+ idx 3)) :punct)
                           (equal (svref *tvals* (+ idx 3)) ")"))
                  (setq typmod (format nil "(~D)" (svref *tvals* (+ idx 2)))))
                (loop while (and (>= end 2)
                                 (char= (char norm (- end 2)) #\[)
                                 (char= (char norm (1- end)) #\]))
                      do (decf end 2))
                (concatenate 'string base-upper typmod (subseq norm end)))
              norm)))))

(defun %parse-pg-tvf-alias-and-cols ()
  "Parse `[WITH ORDINALITY] [AS] [alias [(col1 [type1], ...)]]' for a FROM TVF.
Returns (values ALIAS COL-ALIASES COL-TYPES ORDINALITY-P)."
  (let ((ordinality nil)
        (alias nil)
        (col-aliases nil)
        (col-types nil))
    (when (and (kw-at-p 0 "with") (kw-at-p 1 "ordinality"))
      (advance-tok)
      (advance-tok)
      (setq ordinality t))
    (cond
      ((and (kw-at-p 0 *kw-as*) (punct-at-p 1 *p-lparen*))
       (advance-tok))
      (t
       (setq alias (parse-opt-alias))))
    (when (and (or alias (null alias))
               (punct-at-p 0 *p-lparen*)
               ;; Bare `(...)' without AS or alias is not a column definition list.
               (or alias (and (> *tpos* 0) (eq (svref *tvals* (1- *tpos*)) *kw-as*))))
      (advance-tok)
      (let ((names nil)
            (types nil)
            (has-any-type nil))
        (loop
          (push (parse-name "column name") names)
          (if (and (not (punct-at-p 0 *p-comma*))
                   (not (punct-at-p 0 *p-rparen*)))
              (progn
                (setq has-any-type t)
                (let* ((type-start *tpos*)
                       (norm (parse-type-name)))
                  (push (%pg-preserve-tvf-col-type type-start norm) types))
                (when (accept-kw "collate")
                  (parse-collation-name)))
              (push nil types))
          (unless (accept-punct *p-comma*) (return)))
        (expect-punct *p-rparen*)
        (setq col-aliases (nreverse names))
        (when has-any-type
          (setq col-types (nreverse types)))))
    (values alias col-aliases col-types ordinality)))

(defun parse-pg-tvf-ref (name &optional schema lateral)
  "Parse a PostgreSQL table-valued function call `[schema.]name(...) ...' into
a `tvf-ref' AST node, starting at the `(' of the argument list."
  (let ((call (parse-func-call name)))
    (when (and (func-expr-p call) (func-expr-over call))
      (syntax-err "window function call is not allowed in FROM"))
    (multiple-value-bind (alias col-aliases col-types ordinality)
        (%parse-pg-tvf-alias-and-cols)
      (make-tvf-ref :name (if (func-expr-p call) (func-expr-name call) name)
                    :args (if (func-expr-p call) (func-expr-args call) nil)
                    :schema schema
                    :alias alias
                    :col-aliases col-aliases
                    :col-types col-types
                    :ordinality ordinality
                    :lateral lateral))))

(defun parse-pg-lateral-ref ()
  "Parse a PostgreSQL `LATERAL (<query>) ...' or `LATERAL [schema.]func(...) ...'
table factor starting at the LATERAL keyword."
  (expect-kw "lateral")
  (cond
    ((punct-at-p 0 *p-lparen*)
     (advance-tok)
     (let ((inner (parse-select)))
       (expect-punct *p-rparen*)
       (let* ((alias (parse-opt-alias))
              (col-aliases (when alias (parse-opt-col-alias-list)))
              (ref (%pg-wrap-subquery-col-aliases inner alias col-aliases)))
         (setf (subquery-ref-lateral ref) t)
         ref)))
    ((or (eq (svref *tkinds* *tpos*) :ident)
         (eq (svref *tkinds* *tpos*) :qident))
     (let ((first (svref *tvals* *tpos*))
           (schema nil)
           (name nil))
       (setq name first)
       (advance-tok)
       (when (accept-punct *p-dot*)
         (setq schema first
               name (parse-name "function name")))
       (unless (punct-at-p 0 *p-lparen*)
         (syntax-err "expected \"(\" after LATERAL function name"))
       (parse-pg-tvf-ref name schema t)))
    (t
     (syntax-err "expected subquery or function call after LATERAL"))))

(defun parse-table-factor ()
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos)))
    (cond
      ((and (eq kind :punct) (eq (svref *tvals* pos) *p-lparen*))
       (advance-tok)
       (let ((inner (cond ((or (kw-at-p 0 *kw-select*)
                               (kw-at-p 0 *kw-with*)
                               (kw-at-p 0 *kw-values*)
                               (%pg-paren-query-follows-p t))
                           (parse-select))
                          ((postgres-dialect-p)
                           (let ((jf (parse-join-chain)))
                             (unless (join-ref-p jf)
                               (syntax-err "expected a joined table in parenthesized FROM clause"))
                             jf))
                          (t (parse-from-clause)))))
         (expect-punct *p-rparen*)
         (let* ((alias (parse-opt-alias))
                (col-aliases (when (and alias (or (stmt-select-p inner)
                                                  (stmt-values-p inner)
                                                  (stmt-setop-p inner)
                                                  (stmt-with-p inner)
                                                  (%pg-for-lock-p inner)
                                                  (and (postgres-dialect-p)
                                                       *pg-enable-next-ast*
                                                       (join-ref-p inner)
                                                       (punct-at-p 0 *p-lparen*))))
                               (parse-opt-col-alias-list))))
           (if (or (stmt-select-p inner) (stmt-values-p inner)
                   (stmt-setop-p inner) (stmt-with-p inner)
                   (%pg-for-lock-p inner))
               (%pg-wrap-subquery-col-aliases inner alias col-aliases)
               (progn
                 (when alias
                   (cond
                     ((and (postgres-dialect-p) *pg-enable-next-ast* (join-ref-p inner))
                      (when (join-ref-using-alias inner)
                        (unsupported "alias on a parenthesized join is not supported"))
                      (if col-aliases
                          (setq inner (%pg-col-alias-sentinel-ref
                                       (make-stmt-select
                                        :columns (list (make-select-item :expr (make-star-expr)))
                                        :from inner)
                                       alias col-aliases))
                          (setf (join-ref-using-alias inner) alias)))
                     (t
                      (unsupported "alias on a parenthesized join is not supported"))))
                 inner)))))
      ((and (postgres-dialect-p)
            (eq kind :ident)
            (string-equal (svref *tvals* pos) "lateral")
            (or (punct-at-p 1 *p-lparen*)
                (and (name-at-p 1) (punct-at-p 2 *p-lparen*))
                (and (name-at-p 1) (punct-at-p 2 *p-dot*)
                     (name-at-p 3) (punct-at-p 4 *p-lparen*))))
       (if *pg-enable-next-ast*
           (parse-pg-lateral-ref)
           (progn
             (advance-tok)
             (unsupported "LATERAL in FROM is not supported"))))
      ((or (eq kind :ident) (eq kind :qident))
       ;; table reference, optionally preceded by PG ONLY and/or schema-qualified
       (let ((only-p nil))
         (when (and (postgres-dialect-p)
                    (eq kind :ident)
                    (string= (svref *tvals* pos) "only")
                    (name-at-p 1)
                    (let* ((nxt-pos (peek-idx 1))
                           (nxt-kind (svref *tkinds* nxt-pos))
                           (nxt-val (svref *tvals* nxt-pos))
                           (ke (svref *tkws* nxt-pos)))
                      (or (eq nxt-kind :qident)
                          (and (or (null ke)
                                   (and (not (kw-entry-reserved-p ke))
                                        (not (kw-entry-no-alias-p ke))))
                               (not (string= nxt-val "as"))
                               (not (and (eq nxt-val *kw-window*)
                                         (let ((*tpos* nxt-pos)) (window-clause-start-p))))
                               (not (and (eq nxt-val *kw-with*)
                                         (or (kw-at-p 2 "check")
                                             (and (or (kw-at-p 2 "cascaded") (kw-at-p 2 "local"))
                                                  (kw-at-p 3 "check")))))
                               (not (and (string= nxt-val "for")
                                         (or (kw-at-p 2 "update")
                                             (kw-at-p 2 "share")
                                             (and (kw-at-p 2 "no") (kw-at-p 3 "key"))
                                             (and (kw-at-p 2 "key") (kw-at-p 3 "share")))))))))
           (setq only-p t)
           (advance-tok)
           (setq pos *tpos*
                 kind (svref *tkinds* pos)))
         (let ((first (svref *tvals* pos))
               (schema nil)
               (name nil))
           (setq name first)
           (advance-tok)
           (when (accept-punct *p-dot*)
             (setq schema first
                   name (parse-name "table name")))
           (when (and only-p (punct-at-p 0 *p-lparen*))
             (syntax-err "ONLY cannot be used with a table function"))
           (when (and (postgres-dialect-p)
                      (or (null schema) (string-equal schema "pg_catalog"))
                      (string-equal name "generate_series")
                      (punct-at-p 0 *p-lparen*))
             (let ((lparen-pos *tpos*)
                   (args nil))
               (advance-tok)
               (unless (accept-punct *p-rparen*)
                 (loop
                   (when (eof-p (peek))
                     (syntax-err "unterminated generate_series argument list"))
                   (push (parse-expr) args)
                   (cond
                     ((accept-punct *p-comma*)
                      (when (eof-p (peek))
                        (syntax-err "unterminated generate_series argument list")))
                     ((accept-punct *p-rparen*)
                      (return))
                     ((eof-p (peek))
                      (syntax-err "unterminated generate_series argument list"))
                     (t
                      (syntax-err "expected \",\" or \")\" in generate_series argument list")))))
               (if (and (kw-at-p 0 "with") (kw-at-p 1 "ordinality"))
                   ;; Route WITH ORDINALITY through parse-pg-tvf-ref below.
                   (setq *tpos* lparen-pos)
                   (let* ((alias (parse-opt-alias))
                          (col-aliases (when alias (parse-opt-col-alias-list))))
                     (return-from parse-table-factor
                       (%pg-build-generate-series-ref (nreverse args) alias col-aliases))))))
           (when (and (postgres-dialect-p) (punct-at-p 0 *p-lparen*))
             (if *pg-enable-next-ast*
                 (return-from parse-table-factor
                   (parse-pg-tvf-ref name schema nil))
                 (progn
                   (let ((call (parse-func-call name)))
                     (when (and (func-expr-p call) (func-expr-over call))
                       (syntax-err "window function call is not allowed in FROM")))
                   (unsupported "table-valued function ~A() in FROM is not supported" name))))
           ;; PG inheritance star: relation_expr -> qualified_name '*'
           ;; Explicitly includes descendants (:only-p nil), identical to bare
           ;; qualified_name in PostgreSQL 10+.
           (when (and (postgres-dialect-p) *pg-enable-next-ast* (not only-p))
             (accept-punct *p-star*))
           (let* ((alias (parse-opt-alias))
                  (col-aliases (when (and (postgres-dialect-p)
                                          alias
                                          (punct-at-p 0 *p-lparen*))
                                 (parse-opt-col-alias-list))))
             ;; PostgreSQL TABLESAMPLE sampling_method (arg [, ...]) [REPEATABLE (seed)]
             (when (and (postgres-dialect-p) (accept-kw "tablesample"))
               (parse-name "sampling method")
               (expect-punct *p-lparen*)
               (parse-expr-list)
               (expect-punct *p-rparen*)
               (when (accept-kw "repeatable")
                 (expect-punct *p-lparen*)
                 (parse-expr)
                 (expect-punct *p-rparen*))
               (unsupported "TABLESAMPLE is not supported"))
             ;; SQLite optional table-scan hint: NOT INDEXED
             (when (and (not col-aliases)
                        (eq (svref *tkinds* *tpos*) :ident)
                        (eq (svref *tvals* *tpos*) *kw-not*)
                        (kw-at-p 1 *kw-indexed*))
               (advance-tok)
               (advance-tok))
             (if col-aliases
                 (%pg-col-alias-sentinel-ref
                  (make-stmt-select
                   :columns (list (make-select-item :expr (make-star-expr)))
                   :from (make-table-ref :name name :alias nil :schema schema :only-p only-p))
                  alias col-aliases)
                 (make-table-ref :name name :alias alias :schema schema :only-p only-p))))))
      (t (syntax-err "expected a table reference in FROM")))))

;;;; ---------------------------------------------------------------------------
;;;; INSERT / UPDATE / DELETE
;;;; ---------------------------------------------------------------------------

(defun %parse-pg-set-rhs-expr ()
  "Parse one RHS expression in a SET assignment, yielding :DEFAULT in PG mode
for bare DEFAULT followed by ',', ')', or ';'."
  (if (and (postgres-dialect-p) (accept-ckw *kw-default*))
      (let ((nxt (peek)))
        (when (and (not (eq (token-kind nxt) :eof))
                   (not (eq (token-kind nxt) :ident))
                   (not (or (punct-p nxt ",")
                            (punct-p nxt ")")
                            (punct-p nxt ";"))))
          (syntax-err "DEFAULT is not allowed in this context"))
        :default)
      (parse-expr)))

(defun %pg-jsonb-subscript-default-container (key-expr)
  "Return the default empty JSONB container cast-expr for missing level KEY-EXPR:
`'[]'::jsonb' for integer literals, `'{}'::jsonb' otherwise."
  (make-cast-expr
   :arg (make-lit-expr :value (if (and (lit-expr-p key-expr)
                                       (integerp (lit-expr-value key-expr)))
                                  "[]"
                                  "{}"))
   :type "JSONB"))

(defun %build-pg-jsonb-subscript-expr (base-expr keys rhs)
  "Rewrite `col[k1]...[kn] = rhs' into nested `__asql_pg_jsonb_sub_set' calls so
missing intermediate containers are created, NULL columns initialize cleanly,
NULL RHS values become JSON null, and scalar intermediates raise 22023."
  (let* ((root-target (make-func-expr
                       :name "coalesce"
                       :args (list base-expr
                                   (%pg-jsonb-subscript-default-container (first keys)))))
         (targets (list root-target))
         (prefix nil))
    (loop for rem on keys
          while (rest rem) do
            (push (first rem) prefix)
            (let* ((extracted (make-func-expr
                               :name "jsonb_extract_path"
                               :args (cons root-target (reverse prefix))))
                   (default-c (%pg-jsonb-subscript-default-container (second rem))))
              (push (make-func-expr :name "coalesce" :args (list extracted default-c))
                    targets)))
    (let ((val rhs))
      (mapc (lambda (target k)
              (setq val
                    (make-func-expr
                     :name "__asql_pg_jsonb_sub_set"
                     :args (list target
                                 (make-func-expr :name "__asql_pg_array_lit" :args (list k))
                                 val))))
            targets (reverse keys))
      val)))

(defun %build-pg-array-subscript-expr (base-expr brackets rhs)
  "Rewrite array subscript/slice assignment `col[...]= rhs' into a helper call.
For index-only subscripts `col[i1]...[in] = rhs':
  `__asql_pg_array_sub_set(target, rhs, i1, ..., in)'.
For assignments containing any slice `col[lo1:hi1]... = rhs':
  `__asql_pg_array_slice_set(target, rhs, lo1, hi1, ...)'
with NIL (SQL NULL) for omitted slice bounds and `(k k)' for any non-slice
dimension mixed with a slice."
  (if (some #'first brackets)
      (let ((bounds nil))
        (dolist (b brackets)
          (destructuring-bind (slice-p lo hi) b
            (if slice-p
                (progn
                  (push (or lo (make-lit-expr :value :null)) bounds)
                  (push (or hi (make-lit-expr :value :null)) bounds))
                (progn
                  (push lo bounds)
                  (push lo bounds)))))
        (make-func-expr :name "__asql_pg_array_slice_set"
                        :args (list* base-expr rhs (nreverse bounds))))
      (make-func-expr :name "__asql_pg_array_sub_set"
                      :args (list* base-expr rhs (mapcar #'second brackets)))))

(defun %parse-pg-subscript-target ()
  "Parse one or more `[s1]...[sn]' subscript/slice brackets starting at `['.
Returns (values KIND SPEC) where:
  - KIND is `:jsonb' and SPEC is the list of key exprs for string-keyed JSONB
    subscripts (routed to `__asql_pg_jsonb_sub_set'), or
  - KIND is `:array' and SPEC is the list of `(SLICE-P LO-OR-IDX HI)' triples
    for array/integer/expr/slice subscripts (routed to
    `__asql_pg_array_sub_set' or `__asql_pg_array_slice_set').
Raises SQLSTATE 42804 for JSONB slices or float literal keys."
  (let ((keys nil)
        (brackets nil)
        (saw-str-key nil)
        (saw-slice nil)
        (slice-str-key nil))
    (loop while (punct-at-p 0 "[") do
      (advance-tok)
      (multiple-value-bind (slice-p k hi str-k) (%parse-pg-subscript-bracket)
        (push (list slice-p k hi) brackets)
        (if slice-p
            (progn
              (setq saw-slice t)
              (when str-k (setq slice-str-key t)))
            (progn
              (when str-k (setq saw-str-key t))
              (push k keys)))))
    (when (and saw-slice (or slice-str-key saw-str-key))
      (error 'sql-runtime-error :code "42804"
             :message "jsonb subscripting does not support slices"))
    (if saw-str-key
        (progn
          (setq keys (nreverse keys))
          (dolist (k keys)
            (when (and (lit-expr-p k) (floatp (lit-expr-value k)))
              (error 'sql-runtime-error :code "42804"
                     :message "cannot subscript type jsonb because key is not integer or text")))
          (values :jsonb keys))
        (values :array (nreverse brackets)))))

(defun %parse-pg-subscript-assignment (col tbl-qual)
  "Parse `[s1]...[sn] = rhs' after consuming COL[.].
Returns (values KIND SPEC RHS BASE-COL-EXPR) where:
  - KIND is `:jsonb' and SPEC is the list of key exprs for string-keyed JSONB
    subscript assignments (routed to `__asql_pg_jsonb_sub_set'), or
  - KIND is `:array' and SPEC is the list of `(SLICE-P LO-OR-IDX HI)' triples
    for array/integer/expr/slice assignments (routed to
    `__asql_pg_array_sub_set' or `__asql_pg_array_slice_set').
Raises SQLSTATE 42804 for JSONB slices or float literal keys, and 0A000 for
DEFAULT RHS."
  (multiple-value-bind (kind spec) (%parse-pg-subscript-target)
    (when (punct-at-p 0 *p-dot*)
      (when (eq kind :jsonb)
        (syntax-err "expected \"=\""))
      (loop while (or (punct-at-p 0 *p-dot*) (punct-at-p 0 "[")) do
        (if (accept-punct *p-dot*)
            (parse-name "field name")
            (%parse-pg-subscript-target)))
      (expect-punct "=")
      (%parse-pg-set-rhs-expr)
      (unsupported "composite field target in UPDATE is not supported"))
    (expect-punct "=")
    (let ((rhs (%parse-pg-set-rhs-expr)))
      (when (eq rhs :default)
        (unsupported "cannot set an array element to DEFAULT"))
      (values kind spec rhs (make-col-expr :table tbl-qual :name col)))))

(defun parse-assignment-list (&optional target-table)
  "Parse `col = expr [, col = expr ...]' (and PG `(col1, col2) = [ROW](e1, e2)')
into a list of (COLUMN . EXPRESSION).  In PostgreSQL dialect mode, bare
`col = DEFAULT' is parsed as :DEFAULT, duplicate target columns are rejected,
and JSONB subscripted assignments `col['k']... = expr' are rewritten."
  (let ((seen nil))
    (flet ((record-plain-col (col)
             (when (postgres-dialect-p)
               (when (assoc col seen :test #'string=)
                 (error 'sql-runtime-error :code "42601"
                        :message (format nil "multiple assignments to same column ~S" col)))
               (push (cons col :plain) seen))))
      (do ((more t) (out nil))
          ((not more) (nreverse out))
        (cond
          ((and (postgres-dialect-p) (accept-punct "("))
           (when (punct-at-p 0 *p-rparen*)
             (error 'sql-runtime-error :code "42601"
                    :message "empty column list in SET clause"))
           (let ((cols (parse-name-list)))
             (expect-punct ")")
             (expect-punct "=")
             (let ((has-row (accept-kw "row")))
               (expect-punct "(")
               (if (and (not has-row)
                        (or (kw-at-p 0 *kw-select*)
                            (kw-at-p 0 *kw-with*)
                            (kw-at-p 0 *kw-values*)
                            (%pg-paren-query-follows-p)))
                   (let ((local-seen nil))
                     (dolist (c cols)
                       (when (member c local-seen :test #'string=)
                         (error 'sql-runtime-error :code "42701"
                                :message (format nil "column ~S specified more than once" c)))
                       (when (assoc c seen :test #'string=)
                         (error 'sql-runtime-error :code "42701"
                                :message (format nil "multiple assignments to same column ~S" c)))
                       (push c local-seen))
                     (let ((q (parse-select)))
                       (expect-punct ")")
                       (dolist (c cols)
                         (push (cons c :plain) seen))
                       (push (list :multi-col cols (make-subquery-expr :query q)) out)))
                   (let ((exprs nil))
                     (do ((em t))
                         ((not em))
                       (push (%parse-pg-set-rhs-expr) exprs)
                       (setq em (accept-punct ",")))
                     (expect-punct ")")
                     (setq exprs (nreverse exprs))
                     (when (and has-row (some #'star-expr-p exprs))
                       (unsupported "ROW(.*) in multi-column UPDATE is not supported"))
                     (when (and (not has-row) (= (length exprs) 1))
                       (unsupported "source for a multiple-column UPDATE item must be a sub-SELECT or ROW() expression"))
                     (unless (= (length cols) (length exprs))
                       (error 'sql-runtime-error :code "42601"
                              :message "number of columns does not match number of values"))
                     (mapc (lambda (c e)
                             (record-plain-col c)
                             (push (cons c e) out))
                           cols exprs))))))
          (t
           (let ((col (parse-name "column name"))
                 (tbl-qual nil))
             (when (accept-punct ".")
               (setq tbl-qual col
                     col (parse-name "column name")))
             (when (and (postgres-dialect-p) tbl-qual)
               (error 'sql-runtime-error :code "42703"
                      :message (if target-table
                                   (format nil "column ~S of relation ~S does not exist"
                                           tbl-qual target-table)
                                   (format nil "column ~S does not exist"
                                           tbl-qual))))
             (if (and (postgres-dialect-p) (punct-at-p 0 "["))
                 (multiple-value-bind (kind spec rhs base-col-expr)
                     (%parse-pg-subscript-assignment col tbl-qual)
                   (flet ((build-sub (target)
                            (ecase kind
                              (:jsonb (%build-pg-jsonb-subscript-expr target spec rhs))
                              (:array (%build-pg-array-subscript-expr target spec rhs)))))
                     (let ((prev (assoc col seen :test #'string=)))
                       (when (and prev (eq (cdr prev) :plain))
                         (error 'sql-runtime-error :code "42601"
                                :message (format nil "multiple assignments to same column ~S" col)))
                       (if prev
                           (let ((existing (assoc col out :test #'string=)))
                             (setf (cdr existing) (build-sub (cdr existing))))
                           (progn
                             (push (cons col :subscript) seen)
                             (push (cons col (build-sub base-col-expr)) out))))))
                 (progn
                   (record-plain-col col)
                   (expect-punct "=")
                   (push (cons col (%parse-pg-set-rhs-expr)) out))))))
        (setq more (accept-punct ","))))))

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
                         ((and (postgres-dialect-p) (func-expr-p expr))
                          (let ((fn (string-downcase (func-expr-name expr))))
                            (cond
                              ((string= fn "__asql_pg_array_lit") "array")
                              ((and (>= (length fn) 10)
                                    (string= (subseq fn 0 10) "__asql_pg_"))
                               "?column?")
                              (t fn))))
                         (t (token-span-text start))))))
    (make-select-item :expr expr :alias name)))

(defun parse-returning-list ()
  (parse-comma-list #'parse-returning-item))

(defun parse-one-upsert-clause (&optional target-table)
  "Parse a single `ON CONFLICT [(elems)] [WHERE pred] DO NOTHING | DO UPDATE SET ... [WHERE expr]'
after the leading ON keyword has already been consumed.
Returns (list TARGET ACTION SETS WHERE).

TARGET is:
  - :any when no conflict target list was given;
  - (:constraint NAME) in PostgreSQL dialect when `ON CONSTRAINT NAME' is given
    (under `*pg-enable-next-ast*`);
  - a list of column-name strings for plain column-only targets without WHERE;
  - (list :target-elems ELEMS :where TARGET-WHERE) in PostgreSQL dialect when
    any target element uses an expression, COLLATE, or operator class, or when
    a partial-index WHERE predicate is supplied.  Each item in ELEMS is
    (list :expr EXPR :collation COLLATION :opclass OPCLASS)."
  (let ((target nil) (action nil) (sets nil) (where nil))
    (expect-kw "conflict")
    (cond
      ((and (postgres-dialect-p) (accept-kw "on"))
       (expect-kw "constraint")
       (let ((cname (parse-name "constraint name")))
         (unless *pg-enable-next-ast*
           (unsupported "ON CONFLICT ON CONSTRAINT is not supported"))
         (setq target (list :constraint cname))))
      ((accept-punct "(")
        (if (postgres-dialect-p)
            (let ((cols nil)
                  (elems nil)
                  (complex-p nil)
                  (target-where nil))
              (when (punct-at-p 0 *p-rparen*)
                (syntax-err "empty ON CONFLICT target column list"))
              (loop
                (cond
                  ((and (name-at-p 0)
                        (or (punct-at-p 1 *p-comma*) (punct-at-p 1 *p-rparen*)))
                   (let ((col (parse-name "column name")))
                     (push col cols)
                     (push (list :expr (make-col-expr :name col)
                                 :collation nil
                                 :opclass nil)
                           elems)))
                  (t
                   (setq complex-p t)
                   (let* ((expr (let ((*index-key-context* t)) (parse-expr)))
                          (collation nil)
                          (opclass nil))
                     (when (collate-expr-p expr)
                       (when (collate-expr-p (collate-expr-arg expr))
                         (syntax-err "multiple COLLATE clauses in ON CONFLICT target"))
                       (setq collation (collate-expr-collation expr)
                             expr (collate-expr-arg expr)))
                     (when (and (null collation) (accept-kw "collate"))
                       (setq collation (parse-collation-name)))
                     (when (and (name-at-p 0)
                                (not (kw-at-p 0 "collate"))
                                (not (punct-at-p 0 *p-comma*))
                                (not (punct-at-p 0 *p-rparen*)))
                       (setq opclass (parse-table-name "operator class")))
                     (push (list :expr expr
                                 :collation collation
                                 :opclass opclass)
                           elems))))
                (unless (accept-punct *p-comma*) (return)))
              (expect-punct ")")
              (when (accept-kw "where")
                (setq target-where (parse-expr)))
              (setq target
                    (if (or complex-p target-where)
                        (list :target-elems (nreverse elems)
                              :where target-where)
                        (nreverse cols))))
            (progn
              (setq target (parse-name-list))
              (expect-punct ")"))))
      (t (setq target :any)))
    ;; In PostgreSQL mode, target-list WHERE is parsed above; reject bare
    ;; `ON CONFLICT WHERE ...' (no target) and `ON CONSTRAINT ... WHERE' with
    ;; 42601, and keep SQLite's 0A000.
    (when (kw-p (peek) "where")
      (if (postgres-dialect-p)
          (if (and (consp target) (eq (car target) :constraint))
              (syntax-err "ON CONFLICT ON CONSTRAINT cannot have a WHERE clause")
              (syntax-err "ON CONFLICT without a target cannot have a WHERE clause"))
          (unsupported "ON CONFLICT ... WHERE (partial index target) is not supported")))
    (expect-kw "do")
    (cond
      ((accept-kw "nothing") (setq action :nothing))
      ((accept-kw "update")
       (setq action :update)
       (expect-kw "set")
       (setq sets (parse-assignment-list target-table))
       ;; the WHERE binds to the DO UPDATE action (never to a following
       ;; RETURNING or next ON CONFLICT: neither is an expression operator)
       (when (accept-kw "where") (setq where (parse-expr))))
      (t (syntax-err "expected NOTHING or UPDATE after DO")))
    (list target action sets where)))

(defun parse-upsert-clause (&optional target-table)
  "Parse zero or more chained `ON CONFLICT [(cols)] DO NOTHING | DO UPDATE SET ...
[WHERE expr]' clauses.  Returns (values TARGET ACTION SETS WHERE EXTRA) where
TARGET..WHERE describe the first clause and EXTRA is a list of
(target action sets where) for any subsequent chained clauses."
  (unless (accept-kw "on")
    (return-from parse-upsert-clause (values nil nil nil nil nil)))
  (let* ((first (parse-one-upsert-clause target-table))
         (prev-target (first first))
         (extra nil))
    (do ()
        ((not (kw-p (peek) "on")))
      (when (eq prev-target :any)
        (syntax-err "ON CONFLICT without a target must be the last clause"))
      (next-tok)
      (let ((cl (parse-one-upsert-clause target-table)))
        (setq prev-target (first cl))
        (push cl extra)))
    (values (first first) (second first) (third first) (fourth first)
            (nreverse extra))))

(defun parse-insert-body (or-clause)
  "Parse `INTO tbl [(cols)] VALUES ... | SELECT ... | DEFAULT VALUES
[ON CONFLICT ...] [RETURNING ...]' after the INSERT [OR ...] / REPLACE introducer."
  (expect-ckw *kw-into*)
  (let* ((kinds *tkinds*)
         (vals *tvals*)
         (tlen *tlen*)
         (pos *tpos*)
         (max-pos (1- tlen))
         (table nil)
         (alias nil)
         (columns nil) (rows nil) (query nil) (default-values nil)
         (overriding nil)
         (target nil) (action nil) (sets nil) (uwhere nil) (extra nil)
         (returning nil))
    ;; Fast table name: avoids parse-name + accept-punct string= overhead.
    (let ((tk (svref kinds pos)))
      (if (or (eq tk :ident) (eq tk :qident))
          (let ((nm (svref vals pos)))
            (when (< pos max-pos) (incf pos))
            (if (and (eq (svref kinds pos) :punct)
                     (eq (svref vals pos) *p-dot*))
                (progn
                  (when (< pos max-pos) (incf pos))
                  (setq *tpos* pos)
                  (setq table (concatenate 'string nm "." (parse-name "table name")))
                  (setq pos *tpos*))
                (setq table nm)))
          (progn
            (setq *tpos* pos)
            (syntax-err "expected table name"))))
    (when (and (postgres-dialect-p)
               (eq (svref kinds pos) :ident)
               (eq (svref vals pos) *kw-as*))
      (setq *tpos* pos)
      (advance-tok)
      (setq alias (parse-name "table alias"))
      (setq pos *tpos*))
    ;; Fast optional column list: (c1, c2, ...) without closure/funcall.
    (when (and (eq (svref kinds pos) :punct)
               (eq (svref vals pos) *p-lparen*)
               (not (and (< (1+ pos) tlen)
                         (eq (svref kinds (1+ pos)) :ident)
                         (let ((nv (svref vals (1+ pos))))
                           (or (eq nv *kw-select*) (eq nv *kw-with*))))))
      (when (< pos max-pos) (incf pos))
      (let ((cols nil))
        (loop
          (let ((ck (svref kinds pos)))
            (unless (or (eq ck :ident) (eq ck :qident))
              (setq *tpos* pos)
              (syntax-err "expected identifier"))
            (let ((col (svref vals pos)))
              (when (< pos max-pos) (incf pos))
              (cond
                ((and (postgres-dialect-p)
                      (eq (svref kinds pos) :punct)
                      (string= (svref vals pos) "["))
                 (setq *tpos* pos)
                 (multiple-value-bind (kind spec) (%parse-pg-subscript-target)
                   (when (punct-at-p 0 *p-dot*)
                     (unsupported "composite field target in INSERT is not supported"))
                   (push (list :subscript col kind spec) cols))
                 (setq pos *tpos*))
                ((and (postgres-dialect-p)
                      (eq (svref kinds pos) :punct)
                      (eq (svref vals pos) *p-dot*))
                 (setq *tpos* pos)
                 (unsupported "composite field target in INSERT is not supported"))
                (t
                 (push col cols)))))
          (if (and (eq (svref kinds pos) :punct)
                   (eq (svref vals pos) *p-comma*))
              (when (< pos max-pos) (incf pos))
              (return)))
        (unless (and (eq (svref kinds pos) :punct)
                     (eq (svref vals pos) *p-rparen*))
          (setq *tpos* pos)
          (syntax-err "expected \")\""))
        (when (< pos max-pos) (incf pos))
        (setq columns (nreverse cols))))
    (setq *tpos* pos)
    (when (and (postgres-dialect-p) (accept-kw "overriding"))
      (if *pg-enable-next-ast*
          (progn
            (cond
              ((accept-kw "system") (expect-kw "value") (setq overriding :system))
              ((accept-kw "user") (expect-kw "value") (setq overriding :user))
              (t (syntax-err "expected SYSTEM VALUE or USER VALUE after OVERRIDING in INSERT")))
            (setq pos *tpos*))
          (unsupported "INSERT ... OVERRIDING VALUE is not supported")))
    (cond
      ((and (eq (svref kinds pos) :ident)
            (eq (svref vals pos) *kw-values*))
       (when (< pos max-pos) (incf pos))
       (loop
         (unless (and (eq (svref kinds pos) :punct)
                      (eq (svref vals pos) *p-lparen*))
           (setq *tpos* pos)
           (syntax-err "expected \"(\""))
         (when (< pos max-pos) (incf pos))
         (let ((row nil))
           (if (and (eq (svref kinds pos) :punct)
                    (eq (svref vals pos) *p-rparen*))
               (when (< pos max-pos) (incf pos))
               (progn
                 (loop
                   (let* ((ek (svref kinds pos))
                          (ev (svref vals pos)))
                     (cond
                       ;; Fast literal value followed directly by ',' or ')'.
                       ((and (or (and (eq ek :int) (<= ev 9223372036854775807))
                                 (eq ek :float) (eq ek :str) (eq ek :blob))
                             (eq (svref kinds (1+ pos)) :punct)
                             (let ((nv (svref vals (1+ pos))))
                               (or (eq nv *p-comma*) (eq nv *p-rparen*))))
                        (push (make-lit-expr :value ev) row)
                        (incf pos))
                       ;; PG-mode bare DEFAULT keyword followed directly by ',' or ')'.
                       ((and (postgres-dialect-p)
                             (eq ek :ident)
                             (eq ev *kw-default*)
                             (eq (svref kinds (1+ pos)) :punct)
                             (let ((nv (svref vals (1+ pos))))
                               (or (eq nv *p-comma*) (eq nv *p-rparen*))))
                        (push :default row)
                        (incf pos))
                       (t
                        (setq *tpos* pos)
                        (push (parse-expr) row)
                        (setq pos *tpos*))))
                   (if (and (eq (svref kinds pos) :punct)
                            (eq (svref vals pos) *p-comma*))
                       (when (< pos max-pos) (incf pos))
                       (return)))
                 (unless (and (eq (svref kinds pos) :punct)
                              (eq (svref vals pos) *p-rparen*))
                   (setq *tpos* pos)
                   (syntax-err "expected \")\""))
                 (when (< pos max-pos) (incf pos))
                 (setq row (nreverse row))))
           (push row rows))
         (if (and (eq (svref kinds pos) :punct)
                  (eq (svref vals pos) *p-comma*))
             (when (< pos max-pos) (incf pos))
             (return)))
       (setq rows (nreverse rows)
             *tpos* pos))
      ((or (ckw-at-p 0 *kw-select*) (ckw-at-p 0 *kw-with*))
       (setq query (parse-select))
       (setq pos *tpos*))
      ((accept-ckw *kw-default*)
       (expect-ckw *kw-values*)
       (setq rows (list nil)
             default-values t
             pos *tpos*))
      (t (syntax-err "expected VALUES or SELECT in INSERT")))
    (when (and (eq (svref kinds pos) :ident)
               (eq (svref vals pos) *kw-on*))
      (setq *tpos* pos)
      (multiple-value-setq (target action sets uwhere extra) (parse-upsert-clause table))
      (setq pos *tpos*))
    (when (and (eq (svref kinds pos) :ident)
               (eq (svref vals pos) *kw-returning*))
      (when (< pos max-pos) (incf pos))
      (setq *tpos* pos)
      (setq returning (parse-returning-list))
      (setq pos *tpos*))
    (setq *tpos* pos)
    (let ((st (make-stmt-insert :table table :columns columns :rows rows :query query
                                :or-clause or-clause :upsert-target target
                                :upsert-action action :upsert-sets sets
                                :upsert-where uwhere :extra-conflicts extra
                                :default-values default-values :returning returning
                                :alias alias)))
      (if overriding
          (list :insert-overriding overriding st)
          st))))

(defun parse-insert ()
  (let ((or-clause nil))
    (cond
      ;; bare REPLACE INTO ... is spelled INSERT OR REPLACE INTO ...
      ((accept-ckw *kw-replace*) (setq or-clause :replace))
      (t
       (expect-ckw *kw-insert*)
       (when (accept-ckw *kw-or*)
         (cond ((accept-ckw *kw-ignore*) (setq or-clause :ignore))
               ((accept-ckw *kw-replace*) (setq or-clause :replace))
               ((accept-ckw *kw-abort*) (setq or-clause :abort))
               ((accept-ckw *kw-fail*) (setq or-clause :fail))
               ((accept-ckw *kw-rollback*) (setq or-clause :rollback))
               (t (syntax-err "expected IGNORE, REPLACE, ABORT, FAIL or ROLLBACK after OR"))))))
    (parse-insert-body or-clause)))

(defun parse-update ()
  (expect-kw "update")
  (let ((table (parse-table-name "table name"))
        (alias nil) (sets nil) (from nil) (where nil) (returning nil))
    (setq alias (parse-opt-alias))
    (expect-kw "set")
    (setq sets (parse-assignment-list table))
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
    (let ((using nil))
      (when (and (postgres-dialect-p) (accept-kw *kw-using*))
        (setq using (parse-from-clause)))
      (when (accept-kw "where") (setq where (parse-expr)))
      (when (accept-kw "returning") (setq returning (parse-returning-list)))
      (make-stmt-delete :table table :alias alias :where where
                        :using using :returning returning))))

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

(defun parse-fk-match-type ()
  "Parse `FULL | PARTIAL | SIMPLE' after MATCH.
Returns :full, :partial, or :simple in PG mode (and NIL in SQLite mode,
where any identifier is accepted and ignored)."
  (let ((nm (string-downcase (parse-name "MATCH name"))))
    (if (postgres-dialect-p)
        (cond ((string= nm "full") :full)
              ((string= nm "partial") :partial)
              ((string= nm "simple") :simple)
              (t (syntax-err "expected FULL, PARTIAL or SIMPLE after MATCH")))
        nil)))

(defun parse-opt-deferrable-clause ()
  "Parse optional `[[NOT] DEFERRABLE [INITIALLY DEFERRED|IMMEDIATE]]'.
Returns (values deferrable initially-deferred saw-clause-p)."
  (let ((deferrable nil)
        (initially-deferred nil)
        (saw nil))
    (cond
      ((and (let ((p *tpos*))
              (and (eq (svref *tkinds* p) :ident)
                   (string= (svref *tvals* p) "not")
                   (< (1+ p) *tlen*)
                   (eq (svref *tkinds* (1+ p)) :ident)
                   (string= (svref *tvals* (1+ p)) "deferrable")))
            (accept-kw "not"))
       (expect-kw "deferrable")
       (setq deferrable nil initially-deferred nil saw t)
       (when (accept-kw "initially")
         (cond ((accept-kw "immediate") (setq initially-deferred nil))
               ((accept-kw "deferred")
                (syntax-err "constraint declared INITIALLY DEFERRED must be DEFERRABLE"))
               (t (syntax-err "expected DEFERRED or IMMEDIATE after INITIALLY")))))
      ((accept-kw "deferrable")
       (setq deferrable t saw t)
       (when (accept-kw "initially")
         (cond ((accept-kw "deferred") (setq initially-deferred t))
               ((accept-kw "immediate") (setq initially-deferred nil))
               (t (syntax-err "expected DEFERRED or IMMEDIATE after INITIALLY")))))
      ((accept-kw "initially")
       (setq saw t)
       (cond ((accept-kw "deferred")
              (syntax-err "constraint declared INITIALLY DEFERRED must be DEFERRABLE"))
             ((accept-kw "immediate") (setq initially-deferred nil))
             (t (syntax-err "expected DEFERRED or IMMEDIATE after INITIALLY")))))
    (values deferrable initially-deferred saw)))

(defun parse-references-clause ()
  "Parse `REFERENCES parent [(col, ...)] [MATCH name] [ON DELETE action]
[ON UPDATE action] [[NOT] DEFERRABLE [INITIALLY DEFERRED|IMMEDIATE]]'.
Returns an FK-DEF describing the reference."
  (let ((parent (parse-table-name "referenced table name"))
        (pcols nil)
        (match-type :simple)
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
         (setq match-type (or (parse-fk-match-type) :simple)))
        ((or (kw-p (peek) "not") (kw-p (peek) "deferrable") (kw-p (peek) "initially"))
         (multiple-value-bind (def init-def saw) (parse-opt-deferrable-clause)
           (if saw
               (setq deferrable def initially-deferred init-def)
               (setq more nil))))
        (t (setq more nil))))
    (make-fk-def :parent parent :cols pcols :on-delete on-delete
                 :on-update on-update
                 :deferrable deferrable
                 :initially-deferred (and deferrable initially-deferred)
                 :match-type match-type)))

(defun parse-fk-action (what)
  "Parse the referential action of an ON DELETE / ON UPDATE clause."
  (cond
    ((accept-kw "cascade") :cascade)
    ((accept-kw "restrict") :restrict)
    ((accept-kw "set")
     (let ((act (cond ((accept-kw "null") :set-null)
                      ((accept-kw "default") :set-default)
                      (t (syntax-err "expected NULL or DEFAULT after SET")))))
       (when (and (postgres-dialect-p) (accept-punct "("))
         (parse-name-list)
         (expect-punct ")")
         (unsupported "column-list ON DELETE/UPDATE SET NULL/DEFAULT is not supported"))
       act))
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
        (notnull nil) (pk nil) (pk-desc nil) (uniq nil) (uniq-nnd nil)
        (default nil)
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
               ((accept-kw "desc") (setq pk-desc t)))
         (when (postgres-dialect-p)
           (multiple-value-bind (def init-def saw) (parse-opt-deferrable-clause)
             (declare (ignore def))
             (when (and saw init-def)
               (unsupported "INITIALLY DEFERRED PRIMARY KEY constraints are not supported")))))
        ((accept-kw "not") (expect-kw "null") (setq notnull t))
        ((accept-kw "null") nil)
        ((accept-kw "unique")
         (let ((this-nnd nil))
           (when (and (postgres-dialect-p) (accept-kw "nulls"))
             (let ((not-p (accept-kw "not")))
               (expect-kw "distinct")
               (when not-p
                 (if *pg-enable-next-ast*
                     (setq this-nnd t uniq-nnd t)
                     (unsupported "UNIQUE NULLS NOT DISTINCT is not supported")))))
           (unless this-nnd
             (setq uniq t)))
         (when (postgres-dialect-p)
           (multiple-value-bind (def init-def saw) (parse-opt-deferrable-clause)
             (declare (ignore def))
             (when (and saw init-def)
               (unsupported "INITIALLY DEFERRED UNIQUE constraints are not supported")))))
        ((accept-kw "default")
         ;; keep the DEFAULT's own source text: PRAGMA table_info echoes it
         (let ((start *tpos*))
           (setq default (parse-expr)
                 default-text (token-span-full-text start))))
        ((accept-kw "constraint") (parse-name "constraint name"))
        ((accept-kw "autoincrement") (setq autoincrement t))
        ((accept-kw "check")
         (let ((ce (parse-check-expr))
               (no-inherit nil))
           (when (and (postgres-dialect-p) (accept-kw "no"))
             (expect-kw "inherit")
             (if *pg-enable-next-ast*
                 (setq no-inherit t)
                 (unsupported "CHECK ... NO INHERIT is not supported")))
           (push (if no-inherit (list :no-inherit ce) ce) checks)))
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
         (let ((gen-start (1- *tpos*)))
           (cond
             ((and (postgres-dialect-p) (accept-kw "by"))
              (expect-kw "default")
              (expect-kw "as")
              (expect-kw "identity")
              (if *pg-enable-next-ast*
                  (let ((seq-opts (when (accept-punct "(")
                                    (prog1 (%parse-pg-seq-option-pairs ")")
                                      (expect-punct ")")))))
                    (setq gen-expr (list :identity :by-default seq-opts)
                          gen-text (token-span-full-text gen-start)
                          gen-stored nil
                          notnull t))
                  (unsupported "GENERATED AS IDENTITY columns are not supported")))
             (t
              (accept-kw "always")
              (expect-kw "as")
              (if (and (postgres-dialect-p) (accept-kw "identity"))
                  (if *pg-enable-next-ast*
                      (let ((seq-opts (when (accept-punct "(")
                                        (prog1 (%parse-pg-seq-option-pairs ")")
                                          (expect-punct ")")))))
                        (setq gen-expr (list :identity :always seq-opts)
                              gen-text (token-span-full-text gen-start)
                              gen-stored nil
                              notnull t))
                      (unsupported "GENERATED AS IDENTITY columns are not supported"))
                  (multiple-value-setq (gen-expr gen-text) (parse-generated-column-tail)))))))
        ((accept-kw "as")
         (multiple-value-setq (gen-expr gen-text) (parse-generated-column-tail)))
        ((accept-kw "stored") (setq gen-stored t))
        ((accept-kw "virtual") (setq gen-stored nil))
        (t (setq more nil))))
    (when autoincrement
      (unless (and pk (string-equal type "INTEGER"))
        (error 'sql-runtime-error :code "42601"
               :message "AUTOINCREMENT is only allowed on an INTEGER PRIMARY KEY")))
    (when (and (postgres-dialect-p) type-given (stringp type)
               (member (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) type))
                       '("serial" "bigserial" "smallserial" "serial2" "serial4" "serial8")
                       :test #'string=))
      (setq notnull t))
    (when (and gen-expr (null gen-text))
      (setq gen-text ""))
    (values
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
                   :references (nreverse refs))
     uniq-nnd)))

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
       (when (postgres-dialect-p)
         (multiple-value-bind (def init-def saw) (parse-opt-deferrable-clause)
           (declare (ignore def))
           (when (and saw init-def)
             (unsupported "INITIALLY DEFERRED PRIMARY KEY constraints are not supported"))))
       (values cols mark-uniques)))
    ((accept-kw "unique")
     (let ((uniq-nnd nil))
       (when (and (postgres-dialect-p) (accept-kw "nulls"))
         (let ((not-p (accept-kw "not")))
           (expect-kw "distinct")
           (when not-p
             (if *pg-enable-next-ast*
                 (setq uniq-nnd t)
                 (unsupported "UNIQUE NULLS NOT DISTINCT is not supported")))))
       (expect-punct "(")
       (let ((cols nil) (go-on t))
         (do ()
             ((not go-on) (setq cols (nreverse cols)))
           (multiple-value-bind (nm desc) (parse-indexed-column-name)
             (declare (ignore desc))
             (push nm cols))
           (setq go-on (accept-punct ",")))
         (expect-punct ")")
         (when (postgres-dialect-p)
           (multiple-value-bind (def init-def saw) (parse-opt-deferrable-clause)
             (declare (ignore def))
             (when (and saw init-def)
               (unsupported "INITIALLY DEFERRED UNIQUE constraints are not supported"))))
         (values mark-pk (cons (if uniq-nnd
                                   (list :unique-nnd cols)
                                   cols)
                               mark-uniques)))))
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
        (error 'sql-runtime-error
               :code (if (postgres-dialect-p) "42830" "42000")
               :message (if (postgres-dialect-p)
                            "number of referencing and referenced columns for foreign key disagree"
                            "number of columns in foreign key does not match the number of columns in the referenced table")))
      (list fcols ref))))

(defun parse-partition-bound-value ()
  "Parse one literal value inside a PostgreSQL partition bound specification.
Returns :SQL-NULL for NULL, :MINVALUE for MINVALUE, :MAXVALUE for MAXVALUE,
1/0 for TRUE/FALSE, or the literal string/integer/float value."
  (cond
    ((accept-kw "null") :sql-null)
    ((accept-kw "minvalue") :minvalue)
    ((accept-kw "maxvalue") :maxvalue)
    ((accept-kw "true") 1)
    ((accept-kw "false") 0)
    ((eq (token-kind (peek)) :str)
     (token-val (next-tok)))
    ((or (punct-p (peek) "-") (punct-p (peek) "+"))
     (let ((neg (accept-punct "-")))
       (unless neg (accept-punct "+"))
       (let ((tok (peek)))
         (cond
           ((eq (token-kind tok) :int)
            (let ((v (token-val (next-tok))))
              (if neg (- v) v)))
           ((eq (token-kind tok) :float)
            (let ((v (token-val (next-tok))))
              (if neg (- v) v)))
           (t (syntax-err "expected numeric literal after sign in partition bound"))))))
    ((eq (token-kind (peek)) :int)
     (token-val (next-tok)))
    ((eq (token-kind (peek)) :float)
     (token-val (next-tok)))
    (t (syntax-err "expected partition bound value"))))

(defun parse-partition-bound-value-list ()
  "Parse a non-empty comma-separated list of partition bound values inside parens."
  (expect-punct "(")
  (when (punct-p (peek) ")")
    (syntax-err "partition bound value list cannot be empty"))
  (let ((vals nil))
    (loop
      (push (parse-partition-bound-value) vals)
      (unless (accept-punct ",") (return)))
    (expect-punct ")")
    (nreverse vals)))

(defun parse-partition-bound-spec ()
  "Parse PostgreSQL partition bound spec: DEFAULT or
FOR VALUES {IN (...) | FROM (...) TO (...) | WITH (MODULUS m, REMAINDER r)}."
  (cond
    ((accept-kw "default")
     (list :kind :default))
    ((accept-kw "for")
     (expect-kw "values")
     (cond
       ((accept-kw "in")
        (list :kind :in :values (parse-partition-bound-value-list)))
       ((accept-kw "from")
        (let ((from-vals (parse-partition-bound-value-list)))
          (expect-kw "to")
          (let ((to-vals (parse-partition-bound-value-list)))
            (list :kind :from-to :from from-vals :to to-vals))))
       ((accept-kw "with")
        (expect-punct "(")
        (let ((modulus nil) (remainder nil))
          (loop
            (let ((opt (string-downcase (parse-name "hash partition bound option"))))
              (cond
                ((string= opt "modulus")
                 (when modulus (syntax-err "duplicate MODULUS in partition bound"))
                 (unless (eq (token-kind (peek)) :int)
                   (syntax-err "expected integer after MODULUS"))
                 (setq modulus (token-val (next-tok))))
                ((string= opt "remainder")
                 (when remainder (syntax-err "duplicate REMAINDER in partition bound"))
                 (unless (eq (token-kind (peek)) :int)
                   (syntax-err "expected integer after REMAINDER"))
                 (setq remainder (token-val (next-tok))))
                (t (syntax-err "unrecognized hash partition bound option ~S" opt))))
            (unless (accept-punct ",") (return)))
          (expect-punct ")")
          (unless (and modulus remainder)
            (syntax-err "FOR VALUES WITH requires both MODULUS and REMAINDER"))
          (list :kind :modulus-remainder :modulus modulus :remainder remainder)))
       (t (syntax-err "expected IN, FROM, or WITH after FOR VALUES"))))
    (t (syntax-err "expected FOR VALUES or DEFAULT for partition bound"))))

(defun parse-partition-by-clause ()
  "Parse PostgreSQL `BY {RANGE|LIST|HASH} (elem [, ...])' after PARTITION.
Plain column keys return `(:strategy S :keys (col ...))'.  Expression keys,
COLLATE, and custom operator classes are parsed cleanly and rejected with
explicit 0A000 (`sql-unsupported-error') instead of a 42601 syntax error."
  (expect-kw "by")
  (let* ((raw-strat (string-downcase (parse-name "partitioning strategy")))
         (strategy (cond ((string= raw-strat "range") :range)
                         ((string= raw-strat "list") :list)
                         ((string= raw-strat "hash") :hash)
                         (t (syntax-err "unrecognized partitioning strategy ~S" raw-strat)))))
    (expect-punct "(")
    (when (punct-p (peek) ")")
      (syntax-err "expected partition key"))
    (let ((keys nil)
          (unsupported-reason nil))
      (loop
        (cond
          ((punct-p (peek) "(")
           (parse-expr)
           (unless unsupported-reason
             (setq unsupported-reason "expression partition keys are not supported")))
          (t
           (let ((elem-pos *tpos*)
                 (nm (parse-name "partition key column")))
             (cond
               ((or (punct-p (peek) "(") (punct-p (peek) "."))
                (setq *tpos* elem-pos)
                (parse-expr)
                (unless unsupported-reason
                  (setq unsupported-reason "expression partition keys are not supported")))
               (t
                (push nm keys))))))
        (when (accept-kw "collate")
          (parse-table-name "collation name")
          (unless unsupported-reason
            (setq unsupported-reason "COLLATE in PARTITION BY is not supported")))
        (when (and (not (punct-p (peek) ","))
                   (not (punct-p (peek) ")"))
                   (member (token-kind (peek)) '(:ident :qident) :test #'eq))
          (parse-table-name "operator class name")
          (unless unsupported-reason
            (setq unsupported-reason "custom operator classes in PARTITION BY are not supported")))
        (unless (accept-punct ",") (return)))
      (expect-punct ")")
      (when unsupported-reason
        (unsupported "~A" unsupported-reason))
      (list :strategy strategy :keys (nreverse keys)))))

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
        (without-rowid nil)
        (partition-by nil)
        (inherits nil))
    (setq name (parse-table-name "table name"))
    (when (and temp (position #\. name))
      (unsupported "schema-qualified temporary table names are not supported"))
    (when (and (postgres-dialect-p) (accept-kw "partition"))
      (expect-kw "of")
      (let ((parent (parse-table-name "parent table name")))
        (when (accept-punct "(")
          (let ((depth 1))
            (loop while (> depth 0) do
              (when (eof-now-p)
                (syntax-err "expected \")\""))
              (cond ((accept-punct "(") (incf depth))
                    ((accept-punct ")") (decf depth))
                    (t (advance-tok))))))
        (let ((bound (parse-partition-bound-spec))
              (sub-partition-by (when (accept-kw "partition")
                                  (parse-partition-by-clause))))
          (return-from parse-create-table
            (make-stmt-create-table :name name :columns nil :if-not-exists ine
                                    :temp temp
                                    :partition-of parent
                                    :partition-bound bound
                                    :partition-by sub-partition-by)))))
    (when (accept-kw "as")
      ;; CREATE TABLE [IF NOT EXISTS] name AS SELECT ...
      (return-from parse-create-table
        (make-stmt-create-table-as :name name :if-not-exists ine :temp temp
                                   :query (parse-select))))
    (expect-punct "(")
    (unless (and (postgres-dialect-p) (punct-p (peek) ")"))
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
             (let ((ce (parse-check-expr))
                   (no-inherit nil))
               (when (and (postgres-dialect-p) (accept-kw "no"))
                 (expect-kw "inherit")
                 (if *pg-enable-next-ast*
                     (setq no-inherit t)
                     (unsupported "CHECK ... NO INHERIT is not supported")))
               (push (if no-inherit (list :no-inherit ce) ce) table-checks)))
            ((kw-p tok "foreign")
             (next-tok)
             (push (parse-table-foreign-key) table-fks))
            ((and (postgres-dialect-p)
                  (kw-p tok "exclude")
                  (or (kw-at-p 1 "using") (punct-at-p 1 "(")))
             (unsupported "EXCLUDE constraints are not supported"))
            (t (multiple-value-bind (cd uniq-nnd) (parse-col-def)
                 (push cd cols)
                 (when uniq-nnd
                   (push (list :unique-nnd (list (col-def-name cd))) mark-uniques))))))
        (setq more (accept-punct ","))))
    (expect-punct ")")
    ;; PostgreSQL table options after column list: WITH (...), INHERITS (...), PARTITION BY ...
    (when (postgres-dialect-p)
      (loop
        (cond
          ((accept-kw "with")
           (expect-punct "(")
           (unless (punct-p (peek) ")")
             (loop
               (parse-name "storage parameter name")
               (when (accept-punct "=")
                 (parse-expr))
               (unless (accept-punct ",") (return))))
           (expect-punct ")"))
          ((accept-kw "inherits")
           (when inherits
             (syntax-err "multiple INHERITS clauses are not allowed"))
           (expect-punct "(")
           (when (punct-p (peek) ")")
             (syntax-err "expected parent table name"))
           (let ((parents nil))
             (push (parse-table-name "parent table name") parents)
             (loop while (accept-punct ",") do
               (push (parse-table-name "parent table name") parents))
             (expect-punct ")")
             (setq inherits (nreverse parents))))
          ((accept-kw "partition")
           (when partition-by
             (syntax-err "multiple PARTITION BY clauses are not allowed"))
           (setq partition-by (parse-partition-by-clause)))
          (t (return)))))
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
            (ord 0)
            (missing-pk nil))
        (dolist (entry mark-pk)
          (let ((nm (car entry)))
            (when (nth-value 1 (gethash nm seen))
              (error 'sql-runtime-error :code "42701"
                     :message (format nil "duplicate column name: ~A" nm)))
            (setf (gethash nm seen) t)
            (unless (find nm cols :key #'col-def-name :test #'string=)
              (setq missing-pk t))))
        (if (and missing-pk inherits)
            (progn
              (when (some #'col-def-primary-key cols)
                (unsupported "table ~A has more than one primary key" name))
              (push (list :inherited-pk (mapcar #'car mark-pk)) uniques))
            (dolist (entry mark-pk)
              (let* ((nm (car entry))
                     (desc (cdr entry))
                     (col (find nm cols :key #'col-def-name :test #'string=)))
                (incf ord)
                (cond ((null col)
                       (unsupported "PRIMARY KEY names unknown column ~A" nm))
                      ((col-def-primary-key col)
                       (unsupported "table ~A has more than one primary key" name))
                      (t (setf (col-def-primary-key col) t
                               (col-def-not-null col) t
                               (col-def-pk-ordinal col) ord
                               (col-def-pk-desc col) desc))))))))
    (dolist (ulist (nreverse mark-uniques))
      (let* ((nnd-p (and (consp ulist) (eq (first ulist) :unique-nnd)))
             (ucols (if nnd-p (second ulist) ulist))
             (all-local t))
        (dolist (nm ucols)
          (unless (find nm cols :key #'col-def-name :test #'string=)
            (if inherits
                (setq all-local nil)
                (unsupported "UNIQUE constraint names unknown column ~A" nm))))
        (if (and all-local (not nnd-p) (= (length ucols) 1))
            (progn
              (setf (col-def-unique (find (first ucols) cols
                                          :key #'col-def-name :test #'string=))
                    t)
              (when nnd-p
                (push (list :unique-nnd (copy-list ucols)) uniques)))
            (push (if nnd-p
                      (list :unique-nnd (copy-list ucols))
                      (copy-list ucols))
                  uniques))))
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
              (ref (second fk))
              (defer-to-engine nil))
          (dolist (nm fcols)
            (unless (find nm cols :key #'col-def-name :test #'string=)
              (if (and (postgres-dialect-p)
                       (or inherits
                           (member (string-downcase nm)
                                   '("tableoid" "ctid" "xmin" "cmin" "xmax" "cmax")
                                   :test #'string=)))
                  (setq defer-to-engine t)
                  (error 'sql-runtime-error :code "42703"
                         :message (format nil "unknown column \"~A\" in foreign key definition" nm)))))
          (if (and (not defer-to-engine) (= (length fcols) 1))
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
                              :foreign-keys (nreverse composite-fks)
                              :partition-by partition-by
                              :inherits inherits))))

(defvar *index-key-context* nil
  "T while parsing the key list of CREATE INDEX (see PARSE-PREFIX).")

(defun parse-index-key ()
  "Parse one CREATE INDEX key: an expression optionally followed by
COLLATE c, operator class, ASC/DESC (and NULLS FIRST/LAST rejected in PG).
Returns (values EXPRESSION SOURCE-TEXT COLLATION OPCLASS)."
  (let* ((start *tpos*)
         (e (let ((*index-key-context* t)) (parse-expr)))
         (txt (token-span-full-text start))
         (coll nil)
         (opclass nil))
    (when (postgres-dialect-p)
      (when (collate-expr-p e)
        (when (collate-expr-p (collate-expr-arg e))
          (syntax-err "multiple COLLATE clauses in CREATE INDEX key"))
        (setq coll (collate-expr-collation e)
              e (collate-expr-arg e)))
      (when (and (null coll) (accept-kw "collate"))
        (setq coll (parse-collation-name)))
      (when (and (name-at-p 0)
                 (not (kw-at-p 0 "collate"))
                 (not (kw-at-p 0 "asc"))
                 (not (kw-at-p 0 "desc"))
                 (not (kw-at-p 0 "nulls"))
                 (not (punct-at-p 0 *p-comma*))
                 (not (punct-at-p 0 *p-rparen*)))
        (setq opclass (parse-table-name "operator class"))))
    (cond ((accept-kw "asc") nil)
          ((accept-kw "desc") nil))
    (when (and (postgres-dialect-p) (accept-kw "nulls"))
      (unless (or (accept-kw "first") (accept-kw "last"))
        (syntax-err "expected FIRST or LAST after NULLS"))
      (unsupported "NULLS FIRST/LAST in CREATE INDEX is not supported"))
    (values e txt coll opclass)))

(defun parse-index-key-list ()
  "Parse the comma separated key list of CREATE INDEX.
Returns (values (EXPRS . TEXTS) KEY-COLLS KEY-OPCLASSES) where KEY-COLLS and
KEY-OPCLASSES are NIL when all entries are omitted, else positional lists."
  (let ((exprs nil)
        (texts nil)
        (colls nil)
        (opclasses nil)
        (go-on t))
    (do ()
        ((not go-on))
      (multiple-value-bind (e txt coll opclass) (parse-index-key)
        (push e exprs)
        (push txt texts)
        (push coll colls)
        (push opclass opclasses))
      (setq go-on (accept-punct ",")))
    (let ((rcolls (nreverse colls))
          (rops (nreverse opclasses)))
      (values (cons (nreverse exprs) (nreverse texts))
              (when (some #'identity rcolls) rcolls)
              (when (some #'identity rops) rops)))))

(defun parse-create-view (temp &optional or-replace)
  "Parse `VIEW [IF NOT EXISTS] name [(cols)] AS <select>' after CREATE [OR REPLACE] [TEMP] VIEW."
  (let ((ine (parse-if-not-exists))
        (name (parse-name "view name"))
        (columns nil))
    (when (and or-replace ine)
      (syntax-err "cannot specify both OR REPLACE and IF NOT EXISTS"))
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
      (when (and (postgres-dialect-p) (accept-kw "with"))
        (or (accept-kw "cascaded") (accept-kw "local"))
        (expect-kw "check")
        (expect-kw "option")
        (unsupported "CREATE VIEW ... WITH CHECK OPTION is not supported"))
      (when (or (null text) (= (length text) 0))
        (syntax-err "CREATE VIEW requires a SELECT statement"))
      (make-stmt-create-view :name name :query-text text
                             :temp temp :if-not-exists ine
                             :columns columns
                             :or-replace or-replace))))

(defun %parse-pg-trigger-arg ()
  "Parse one argument to EXECUTE {FUNCTION|PROCEDURE} funcname(...), returning
its textual representation (matching PostgreSQL TG_ARGV[])."
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos)))
    (cond
      ((eq kind :str)
       (prog1 (svref *tvals* pos) (advance-tok)))
      ((eq kind :int)
       (prog1 (format nil "~D" (svref *tvals* pos)) (advance-tok)))
      ((eq kind :float)
       (advance-tok)
       (token-span-full-text pos))
      ((and (eq kind :punct)
            (string= (svref *tvals* pos) "-")
            (< (1+ pos) *tlen*)
            (member (svref *tkinds* (1+ pos)) '(:int :float) :test #'eq))
       (advance-tok)
       (let ((nkind (svref *tkinds* *tpos*))
             (nval (svref *tvals* *tpos*)))
         (advance-tok)
         (if (eq nkind :int)
             (format nil "-~D" nval)
             (token-span-full-text pos))))
      ((or (eq kind :ident) (eq kind :qident))
       (parse-name "trigger function argument"))
      (t
       (syntax-err "expected trigger function argument")))))

(defun parse-create-trigger (temp start-idx &optional or-replace)
  "Parse `TRIGGER [IF NOT EXISTS] name [BEFORE|AFTER|INSTEAD OF]
(INSERT|DELETE|UPDATE [OF cols]) ON tbl [FOR EACH ROW] [WHEN expr]
BEGIN stmt; ... END' after CREATE [TEMP] TRIGGER, plus PostgreSQL extensions
when `(and (postgres-dialect-p) *pg-enable-next-ast*)' is true:
  - multi-event `INSERT OR UPDATE [OF cols] OR DELETE [OR TRUNCATE]'
  - schema-qualified target table (`ON schema.table')
  - `REFERENCING {OLD|NEW} TABLE [AS] alias ...'
  - `FOR [EACH] {ROW|STATEMENT}'
  - `EXECUTE {FUNCTION|PROCEDURE} [schema.]funcname([arg, ...])'
  - `CREATE OR REPLACE TRIGGER'
PG triggers store a descriptor plist in `stmt-create-trigger-body-stmts':
  (:pg-trigger :for-each :statement|:row :events (...) :referencing (...)
               :exec-func <name> :exec-args (...) :exec-kind :function|:procedure
               :or-replace <t|nil>).
START-IDX is the token index of CREATE, so the whole statement's source text
can be captured for the catalog."
  (expect-kw "trigger")
  (let ((pg-ext-p (and (postgres-dialect-p) *pg-enable-next-ast*))
        (ine (parse-if-not-exists))
        (name nil)
        (table nil)
        (timing nil)
        (explicit-timing-p nil)
        (events nil)
        (ofcols nil)
        (referencing nil)
        (for-each nil)
        (when-expr nil)
        (body nil)
        (body-text nil))
    (setq name (parse-name "trigger name"))
    (when (accept-punct ".")
      (unsupported "schema-qualified trigger names are not supported"))
    (cond ((accept-kw "before")
           (setq timing :before explicit-timing-p t))
          ((accept-kw "after")
           (setq timing :after explicit-timing-p t))
          ((and (kw-p (peek) "instead") (kw-p (peek 1) "of"))
           (next-tok) (next-tok)
           (setq timing :instead-of explicit-timing-p t))
          (t (setq timing :before)))
    (flet ((parse-one-event ()
             (cond ((accept-kw "insert") :insert)
                   ((accept-kw "delete") :delete)
                   ((accept-kw "update")
                    (when (accept-kw "of")
                      (let ((cols (parse-name-list)))
                        (unless ofcols
                          (setq ofcols cols))))
                    :update)
                   ((and pg-ext-p (accept-kw "truncate")) :truncate)
                   (t (syntax-err
                       (if pg-ext-p
                           "expected INSERT, UPDATE, DELETE or TRUNCATE in CREATE TRIGGER"
                           "expected INSERT, UPDATE or DELETE in CREATE TRIGGER"))))))
      (push (parse-one-event) events)
      (cond
        (pg-ext-p
         (loop while (accept-kw "or") do
           (let ((ev (parse-one-event)))
             (when (member ev events :test #'eq)
               (syntax-err "duplicate trigger event ~A"
                           (string-upcase (symbol-name ev))))
             (push ev events))))
        ((and (postgres-dialect-p) (accept-kw "or"))
         (unsupported "multi-event triggers are not supported")))
      (setq events (nreverse events)))
    (expect-kw "on")
    (cond
      (pg-ext-p
       (setq table (parse-table-name "table name")))
      (t
       (setq table (parse-name "table name"))
       (when (accept-punct ".")
         (unsupported "schema-qualified trigger target tables are not supported"))))
    (cond
      ((and pg-ext-p (accept-kw "referencing"))
       (let ((parsed-any nil))
         (loop
           (let ((kind (cond ((accept-kw "old") :old)
                             ((accept-kw "new") :new)
                             (t (if parsed-any
                                    (return)
                                    (syntax-err "expected OLD or NEW after REFERENCING"))))))
             (expect-kw "table")
             (accept-kw "as")
             (let ((alias (parse-name "transition table name")))
               (when (assoc kind referencing :test #'eq)
                 (syntax-err "transition table ~A cannot be specified more than once"
                             (string-upcase (symbol-name kind))))
               (when (find alias referencing :key #'second :test #'string=)
                 (syntax-err "OLD TABLE and NEW TABLE cannot have the same alias"))
               (push (list kind alias) referencing)
               (setq parsed-any t))))
         (setq referencing (nreverse referencing))))
      ((and (postgres-dialect-p) (kw-at-p 0 "referencing"))
       (unsupported "REFERENCING transition tables in triggers are not supported")))
    (when (accept-kw "for")
      (cond
        (pg-ext-p
         (accept-kw "each")
         (cond ((accept-kw "row") (setq for-each :row))
               ((accept-kw "statement") (setq for-each :statement))
               (t (syntax-err "expected ROW or STATEMENT after FOR [EACH]"))))
        (t
         (cond ((and (kw-at-p 0 "each") (kw-at-p 1 "row"))
                (advance-tok) (advance-tok))
               ((and (kw-at-p 0 "each") (kw-at-p 1 "statement"))
                (advance-tok) (advance-tok)
                (unsupported "FOR EACH STATEMENT triggers are not supported"))
               (t (syntax-err "expected EACH ROW after FOR"))))))
    (when (accept-kw "when")
      (setq when-expr (parse-expr)))
    (cond
      ((and pg-ext-p (accept-kw "execute"))
       (unless explicit-timing-p
         (syntax-err "expected BEFORE, AFTER or INSTEAD OF in CREATE TRIGGER"))
       (let ((exec-kind (cond ((accept-kw "function") :function)
                              ((accept-kw "procedure") :procedure)
                              (t (syntax-err "expected FUNCTION or PROCEDURE after EXECUTE"))))
             (exec-func (parse-table-name "trigger function name"))
             (exec-args nil))
         (expect-punct "(")
         (unless (punct-p (peek) ")")
           (do ((more t))
               ((not more))
             (push (%parse-pg-trigger-arg) exec-args)
             (setq more (accept-punct ","))))
         (expect-punct ")")
         (setq exec-args (nreverse exec-args))
         (setq body-text (token-span-full-text start-idx))
         (return-from parse-create-trigger
           (make-stmt-create-trigger
            :name name :table table :timing timing
            :event (first events) :of-columns ofcols :when when-expr
            :body-stmts (list :pg-trigger
                              :for-each (or for-each :statement)
                              :events events
                              :referencing referencing
                              :exec-func exec-func
                              :exec-args exec-args
                              :exec-kind exec-kind
                              :or-replace (and or-replace t))
            :body-text body-text
            :temp temp :if-not-exists ine))))
      ((and (postgres-dialect-p) (kw-at-p 0 "execute"))
       (unsupported "CREATE TRIGGER ... EXECUTE PROCEDURE/FUNCTION is not supported")))
    (when pg-ext-p
      (when or-replace
        (syntax-err "CREATE OR REPLACE TRIGGER requires EXECUTE FUNCTION/PROCEDURE"))
      (when (cdr events)
        (syntax-err "multi-event trigger requires EXECUTE FUNCTION/PROCEDURE"))
      (when (eq (first events) :truncate)
        (syntax-err "TRUNCATE trigger requires EXECUTE FUNCTION/PROCEDURE"))
      (when referencing
        (syntax-err "REFERENCING transition tables require EXECUTE FUNCTION/PROCEDURE"))
      (when (eq for-each :statement)
        (syntax-err "FOR EACH STATEMENT trigger requires EXECUTE FUNCTION/PROCEDURE")))
    (expect-kw "begin")
    (let ((*trigger-parse-depth* t))
      (do ()
          ((kw-p (peek) "end"))
        (when (eof-p (peek))
          (syntax-err "expected END to close the trigger body"))
        (let ((st (parse-statement)))
          (unless (or (stmt-select-p st) (stmt-setop-p st) (stmt-with-p st)
                      (%pg-for-lock-p st)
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
                              :event (first events) :of-columns ofcols :when when-expr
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

(defun parse-create-type (temp)
  "Parse PostgreSQL `TYPE [IF NOT EXISTS] [schema.]name AS (col type [, ...])'
after CREATE [TEMP|TEMPORARY].  Non-composite forms (AS ENUM, AS RANGE,
base types, shell types) signal unsupported (0A000)."
  (let ((ine (parse-if-not-exists))
        (name (parse-table-name "type name")))
    (cond
      ((accept-kw "as")
       (cond
         ((accept-kw "enum")
          (if *pg-enable-next-ast*
              (progn
                (expect-punct "(")
                (let ((labels nil))
                  (unless (punct-p (peek) ")")
                    (do ((more t))
                        ((not more))
                      (unless (eq (token-kind (peek)) :str)
                        (syntax-err "expected enum label string literal"))
                      (push (token-val (next-tok)) labels)
                      (setq more (accept-punct ","))))
                  (expect-punct ")")
                  (make-stmt-create-enum :name name :labels (nreverse labels))))
              (unsupported "CREATE TYPE ... AS ENUM is not supported")))
         ((accept-kw "range")
          (unsupported "CREATE TYPE ... AS RANGE is not supported"))
         ((accept-punct "(")
          (let ((fields nil))
            (unless (punct-p (peek) ")")
              (do ((more t))
                  ((not more))
                (let ((col-name (parse-name "attribute name"))
                      (col-type (parse-type-name-raw)))
                  (when (accept-kw "collate")
                    (parse-collation-name))
                  (push (cons col-name col-type) fields))
                (setq more (accept-punct ","))))
            (expect-punct ")")
            (make-stmt-create-type :name name
                                   :fields (nreverse fields)
                                   :temp temp
                                   :if-not-exists ine
                                   :kind :composite)))
         (t
          (unsupported "CREATE TYPE variant is not supported"))))
      ((punct-p (peek) "(")
       (unsupported "CREATE TYPE (base type) is not supported"))
      (t
       (unsupported "CREATE TYPE (shell/base type) is not supported")))))

(defun parse-create-domain (temp)
  "Parse PostgreSQL `DOMAIN [schema.]name [AS] base_type [DEFAULT expr]
[NOT NULL | NULL | [CONSTRAINT cname] CHECK (expr)]*' after CREATE [TEMP|TEMPORARY]."
  (let ((name (parse-table-name "domain name"))
        (base-type nil)
        (not-null nil)
        (default nil)
        (default-text nil)
        (checks nil))
    (accept-kw "as")
    (setq base-type (parse-type-name-raw))
    (do ((more t))
        ((not more))
      (cond
        ((accept-kw "default")
         (let ((start *tpos*))
           (setq default (let ((*disallow-postfix-not-null* t))
                           (parse-expr))
                 default-text (token-span-full-text start))))
        ((accept-kw "not")
         (expect-kw "null")
         (setq not-null t))
        ((accept-kw "null")
         nil)
        ((accept-kw "constraint")
         (parse-name "constraint name")
         (cond
           ((accept-kw "check")
            (push (let ((*pg-allow-composite-field-access* t))
                    (parse-check-expr))
                  checks))
           ((accept-kw "not")
            (expect-kw "null")
            (setq not-null t))
           ((accept-kw "null")
            nil)
           (t (syntax-err "expected CHECK, NOT NULL, or NULL after CONSTRAINT"))))
        ((accept-kw "check")
         (push (let ((*pg-allow-composite-field-access* t))
                 (parse-check-expr))
               checks))
        (t (setq more nil))))
    (make-stmt-create-domain :name name
                             :base-type base-type
                             :temp temp
                             :not-null not-null
                             :default default
                             :default-text default-text
                             :checks (nreverse checks))))

(defun %pg-func-type-starter-p (name)
  "True if lowercased NAME can begin a multi-word PostgreSQL SQL type name."
  (member name '("double" "character" "char" "bit" "national"
                 "time" "timestamp" "interval" "varying"
                 "without" "with")
          :test #'string=))

(defun parse-pg-func-arg ()
  "Parse one argument in CREATE FUNCTION f(args):
[IN|OUT|INOUT|VARIADIC] [name] type [DEFAULT expr | = expr].
Returns plist (:mode mode :name name :type type-str :default default-expr)."
  (let ((mode nil)
        (arg-name nil)
        (arg-type nil)
        (default-expr nil))
    (cond
      ((accept-kw "inout") (setq mode :inout))
      ((accept-kw "variadic") (setq mode :variadic))
      ((and (kw-at-p 0 "in")
            (name-at-p 1)
            (not (kw-at-p 1 "default")))
       (advance-tok)
       (setq mode :in))
      ((and (kw-at-p 0 "out")
            (name-at-p 1)
            (not (kw-at-p 1 "default")))
       (advance-tok)
       (setq mode :out)))
    (unless (name-token-p (peek))
      (syntax-err "expected function parameter name or type"))
    (let* ((tok0 (peek))
           (tok1 (peek 1))
           (tok0-lc (string-downcase (token-val tok0))))
      (if (and (name-token-p tok1)
               (not (kw-p tok1 "default"))
               (not (punct-p tok1 "."))
               (not (punct-p tok1 ","))
               (not (punct-p tok1 ")"))
               (not (%pg-func-type-starter-p tok0-lc)))
          (progn
            (setq arg-name (token-val (next-tok)))
            (setq arg-type (parse-type-name-raw)))
          (setq arg-type (parse-type-name-raw))))
    (when (or (accept-kw "default") (accept-punct "="))
      (setq default-expr (parse-expr)))
    (list :mode mode :name arg-name :type arg-type :default default-expr)))

(defun parse-create-function (temp or-replace)
  "Parse PostgreSQL `FUNCTION [schema.]name([args]) RETURNS type ...'
after CREATE [OR REPLACE] [TEMP|TEMPORARY]."
  (let ((name (parse-table-name "function name"))
        (args nil)
        (return-type nil)
        (language nil)
        (body nil)
        (volatility nil)
        (strict-p nil))
    (expect-punct "(")
    (unless (punct-p (peek) ")")
      (loop
        (push (parse-pg-func-arg) args)
        (unless (accept-punct ",") (return))))
    (expect-punct ")")
    (setq args (nreverse args))
    (when (accept-kw "returns")
      (cond
        ((accept-kw "setof")
         (setq return-type
               (concatenate 'string "setof " (parse-type-name-raw))))
        ((accept-kw "table")
         (expect-punct "(")
         (let ((start *tpos*)
               (depth 1))
           (loop while (> depth 0) do
             (when (eof-now-p)
               (syntax-err "unterminated RETURNS TABLE (...)"))
             (cond ((accept-punct "(") (incf depth))
                   ((accept-punct ")") (decf depth))
                   (t (advance-tok))))
           (let ((raw (token-span-full-text start)))
             (setq return-type
                   (format nil "table(~A)"
                           (if (and (stringp raw) (> (length raw) 0)
                                    (char= (char raw (1- (length raw))) #\)))
                               (string-trim '(#\Space #\Tab #\Newline #\Return)
                                            (subseq raw 0 (1- (length raw))))
                               raw))))))
        (t
         (setq return-type (parse-type-name-raw)))))
    (loop
      (cond
        ((accept-kw "language")
         (let ((tok (peek)))
           (cond
             ((eq (token-kind tok) :str)
              (setq language (string-downcase (token-val (next-tok)))))
             ((name-token-p tok)
              (setq language (string-downcase (token-val (next-tok)))))
             (t (syntax-err "expected language name after LANGUAGE")))))
        ((accept-kw "as")
         (unless (eq (token-kind (peek)) :str)
           (syntax-err "expected function body string after AS"))
         (let ((part1 (token-val (next-tok))))
           (if (accept-punct ",")
               (progn
                 (unless (eq (token-kind (peek)) :str)
                   (syntax-err "expected link symbol string after \",\" in AS clause"))
                 (setq body (format nil "~A,~A" part1 (token-val (next-tok)))))
               (setq body part1))))
        ((accept-kw "return")
         (let ((start *tpos*))
           (parse-expr)
           (setq body (format nil "RETURN ~A"
                              (string-trim '(#\Space #\Tab #\Newline #\Return)
                                           (token-span-full-text start))))))
        ((accept-kw "immutable")
         (setq volatility :immutable))
        ((accept-kw "stable")
         (setq volatility :stable))
        ((accept-kw "volatile")
         (setq volatility :volatile))
        ((accept-kw "strict")
         (setq strict-p t))
        ((accept-kw "window")
         ;; accepted PG attribute
         nil)
        ((accept-kw "leakproof")
         nil)
        ((and (kw-at-p 0 "not") (kw-at-p 1 "leakproof"))
         (advance-tok) (advance-tok))
        ((accept-kw "parallel")
         (let ((tok (peek)))
           (unless (name-token-p tok)
             (syntax-err "expected SAFE, RESTRICTED, or UNSAFE after PARALLEL"))
           (let ((mode (string-downcase (token-val (next-tok)))))
             (unless (member mode '("safe" "restricted" "unsafe") :test #'string=)
               (syntax-err "expected SAFE, RESTRICTED, or UNSAFE after PARALLEL (got ~S)" mode)))))
        ((accept-kw "cost")
         (let ((tok (peek)))
           (unless (or (eq (token-kind tok) :int)
                       (eq (token-kind tok) :float))
             (syntax-err "expected numeric value after COST"))
           (next-tok)))
        ((accept-kw "rows")
         (let ((tok (peek)))
           (unless (or (eq (token-kind tok) :int)
                       (eq (token-kind tok) :float))
             (syntax-err "expected numeric value after ROWS"))
           (next-tok)))
        ((and (kw-at-p 0 "returns") (kw-at-p 1 "null"))
         (advance-tok) (advance-tok)
         (expect-kw "on")
         (expect-kw "null")
         (expect-kw "input")
         (setq strict-p t))
        ((and (kw-at-p 0 "called") (kw-at-p 1 "on"))
         (advance-tok) (advance-tok)
         (expect-kw "null")
         (expect-kw "input")
         (setq strict-p nil))
        ((accept-kw "set")
         (parse-name "configuration parameter name")
         (loop while (accept-punct ".") do
           (parse-name "configuration parameter name"))
         (cond
           ((accept-kw "from")
            (expect-kw "current"))
           ((or (accept-punct "=") (accept-kw "to"))
            (unless (accept-kw "default")
              (loop
                (let ((tok (peek)))
                  (cond
                    ((member (token-kind tok) '(:str :int :float :ident :qident) :test #'eq)
                     (next-tok))
                    ((and (or (punct-p tok "-") (punct-p tok "+"))
                          (member (token-kind (peek 1)) '(:int :float) :test #'eq))
                     (next-tok)
                     (next-tok))
                    (t
                     (syntax-err "expected configuration parameter value after SET"))))
                (unless (accept-punct ",") (return)))))
           (t
            (syntax-err "expected \"=\", TO, or FROM CURRENT after SET parameter")))
         (unsupported "SET clause in CREATE FUNCTION is not supported"))
        (t (return))))
    (unless return-type
      (syntax-err "CREATE FUNCTION requires RETURNS clause"))
    (unless language
      (syntax-err "CREATE FUNCTION requires LANGUAGE clause"))
    (unless body
      (syntax-err "CREATE FUNCTION requires AS body clause"))
    (make-stmt-create-function :name name
                               :args args
                               :return-type return-type
                               :language language
                               :body body
                               :volatility volatility
                               :strict-p strict-p
                               :or-replace-p or-replace
                               :temp-p temp)))

(defun parse-drop-function ()
  "Parse PostgreSQL `FUNCTION [IF EXISTS] [schema.]name[(arg-types)] [CASCADE|RESTRICT]'
after DROP."
  (let ((ie (parse-if-exists))
        (name (parse-table-name "function name"))
        (arg-types nil)
        (arg-types-p nil)
        (cascade nil))
    (when (accept-punct "(")
      (setq arg-types-p t)
      (unless (punct-p (peek) ")")
        (loop
          (let ((arg (parse-pg-func-arg)))
            (push (getf arg :type) arg-types))
          (unless (accept-punct ",") (return))))
      (expect-punct ")"))
    (when (accept-punct ",")
      (loop
        (parse-table-name "function name")
        (when (accept-punct "(")
          (unless (punct-p (peek) ")")
            (loop
              (parse-pg-func-arg)
              (unless (accept-punct ",") (return))))
          (expect-punct ")"))
        (unless (accept-punct ",") (return)))
      (or (accept-kw "cascade") (accept-kw "restrict"))
      (unless (or (eof-now-p) (punct-p (peek) ";"))
        (syntax-err "expected \";\" or end of input"))
      (unsupported "DROP FUNCTION with multiple functions is not supported"))
    (cond
      ((accept-kw "cascade") (setq cascade t))
      ((accept-kw "restrict") (setq cascade nil)))
    (make-stmt-drop-function :name name
                             :arg-types (nreverse arg-types)
                             :arg-types-p arg-types-p
                             :if-exists ie
                             :cascade cascade)))

(defun %parse-pg-seq-int (what)
  "Parse an optional-sign integer literal for PostgreSQL CREATE SEQUENCE options."
  (let ((neg nil))
    (cond ((accept-punct "-") (setq neg t))
          ((accept-punct "+") nil))
    (let ((tok (peek)))
      (unless (eq (token-kind tok) :int)
        (syntax-err "expected integer value after ~A" what))
      (let ((v (token-val tok)))
        (next-tok)
        (if neg (- v) v)))))

(defun %make-stmt-create-sequence-compat (name temp if-not-exists options)
  "Construct S249's `stmt-create-sequence' when loaded, else fail closed with 0A000."
  (let ((ctor (find-symbol "MAKE-STMT-CREATE-SEQUENCE" "ASQL.SQL")))
    (if (and ctor (fboundp ctor))
        (funcall ctor :name name :temp temp
                      :if-not-exists if-not-exists
                      :options options)
        (unsupported "CREATE SEQUENCE AST struct is not loaded"))))

(defun %parse-pg-seq-option-pairs (&optional stop-punct)
  "Parse PostgreSQL sequence option clauses (shared by CREATE SEQUENCE and
GENERATED ... AS IDENTITY). Returns an alist in source order."
  (let ((seen nil)
        (opt-pairs nil))
    (flet ((add-opt (key val)
             (when (member key seen :test #'eq)
               (syntax-err "conflicting or redundant options"))
             (push key seen)
             (push (cons key val) opt-pairs)))
      (loop while (not (or (eof-now-p)
                           (punct-p (peek) ";")
                           (and stop-punct (punct-p (peek) stop-punct)))) do
        (cond
          ((accept-kw "as")
           (unless (name-token-p (peek))
             (syntax-err "expected type name after AS"))
           (add-opt :as (parse-type-name-raw)))
          ((accept-kw "increment")
           (accept-kw "by")
           (add-opt :increment (%parse-pg-seq-int "INCREMENT")))
          ((accept-kw "minvalue")
           (add-opt :minvalue (%parse-pg-seq-int "MINVALUE")))
          ((accept-kw "maxvalue")
           (add-opt :maxvalue (%parse-pg-seq-int "MAXVALUE")))
          ((accept-kw "start")
           (accept-kw "with")
           (add-opt :start (%parse-pg-seq-int "START")))
          ((accept-kw "cache")
           (add-opt :cache (%parse-pg-seq-int "CACHE")))
          ((accept-kw "cycle")
           (add-opt :cycle t))
          ((accept-kw "no")
           (cond
             ((accept-kw "minvalue") (add-opt :minvalue :none))
             ((accept-kw "maxvalue") (add-opt :maxvalue :none))
             ((accept-kw "cycle") (add-opt :cycle nil))
             (t (syntax-err "expected MINVALUE, MAXVALUE, or CYCLE after NO"))))
          ((accept-kw "owned")
           (expect-kw "by")
           (if (accept-kw "none")
               (add-opt :owned-by :none)
               (let ((p1 (parse-name "table or column name")))
                 (expect-punct ".")
                 (let ((p2 (parse-name "column or table name")))
                   (if (accept-punct ".")
                       (add-opt :owned-by
                                (concatenate 'string p1 "." p2 "."
                                             (parse-name "column name")))
                       (add-opt :owned-by
                                (concatenate 'string p1 "." p2)))))))
          (t
           (syntax-err "unrecognized CREATE SEQUENCE option: ~A"
                       (token-val (peek)))))))
    (nreverse opt-pairs)))

(defun parse-create-sequence (temp)
  "Parse PostgreSQL `SEQUENCE [IF NOT EXISTS] [schema.]name [options...]'
after CREATE [TEMP|TEMPORARY].
Options plist keys (in source order; omitted keys are absent):
  :as <type-str>, :increment <int>, :minvalue <int|:none>,
  :maxvalue <int|:none>, :start <int>, :cache <int>,
  :cycle <t|nil>, :owned-by <\"tbl.col\"|\"schema.tbl.col\"|:none>."
  (let* ((ine (parse-if-not-exists))
         (name (parse-table-name "sequence name"))
         (opt-pairs (%parse-pg-seq-option-pairs))
         (options (loop for (k . v) in opt-pairs
                        nconc (list k v))))
    (%make-stmt-create-sequence-compat name temp ine options)))

(defun parse-create-schema ()
  "Parse PostgreSQL `CREATE SCHEMA [IF NOT EXISTS]
{schema_name [AUTHORIZATION role_spec] | AUTHORIZATION role_spec}
[schema_element ...]' after CREATE SCHEMA."
  (let ((ine (parse-if-not-exists))
        (name nil)
        (authorization nil)
        (elements nil))
    (cond
      ((accept-kw "authorization")
       (setq authorization (parse-name "role name")))
      (t
       (setq name (parse-name "schema name"))
       (when (accept-kw "authorization")
         (setq authorization (parse-name "role name")))))
    (loop while (not (or (eof-now-p) (punct-p (peek) ";"))) do
      (cond
        ((and (kw-at-p 0 "create") (kw-at-p 1 "schema"))
         (syntax-err "CREATE SCHEMA cannot be nested"))
        ((kw-at-p 0 "create")
         (push (parse-create) elements))
        ((kw-at-p 0 "grant")
         (unsupported "GRANT inside CREATE SCHEMA is not supported"))
        (t
         (syntax-err "unexpected token in CREATE SCHEMA"))))
    (make-stmt-create-schema :name name
                             :if-not-exists ine
                             :authorization authorization
                             :elements (nreverse elements))))

(defun %parse-pg-role-name (&optional (what "role name"))
  "Parse a PostgreSQL role name (identifier, quoted identifier, or string literal)."
  (let* ((pos *tpos*)
         (kind (svref *tkinds* pos)))
    (if (or (eq kind :ident) (eq kind :qident) (eq kind :str))
        (let ((val (svref *tvals* pos)))
          (when (< pos (1- *tlen*)) (incf *tpos*))
          val)
        (syntax-err "expected ~A" what))))

(defun parse-create-role (&optional is-user)
  "Parse PostgreSQL `CREATE {ROLE | USER} name [WITH] [option ...]' into a
`stmt-create-role' AST. Options is an alist preserving source order:
  (:superuser . t|nil), (:createdb . t|nil), (:createrole . t|nil),
  (:inherit . t|nil), (:login . t|nil), (:replication . t|nil),
  (:bypassrls . t|nil), (:connection-limit . <int>),
  (:password . <string|nil>), (:valid-until . <string>),
  (:in-role . <names>), (:role . <names>),
  (:admin . <names>), (:user . <names>).
CREATE USER defaults (:login . t) unless LOGIN/NOLOGIN is explicitly specified."
  (let ((name (parse-name "role name"))
        (opts nil))
    (accept-kw "with")
    (loop while (not (or (eof-now-p) (punct-p (peek) ";"))) do
      (cond
        ((accept-kw "superuser") (push (cons :superuser t) opts))
        ((accept-kw "nosuperuser") (push (cons :superuser nil) opts))
        ((accept-kw "createdb") (push (cons :createdb t) opts))
        ((accept-kw "nocreatedb") (push (cons :createdb nil) opts))
        ((accept-kw "createrole") (push (cons :createrole t) opts))
        ((accept-kw "nocreaterole") (push (cons :createrole nil) opts))
        ((accept-kw "inherit") (push (cons :inherit t) opts))
        ((accept-kw "noinherit") (push (cons :inherit nil) opts))
        ((accept-kw "login") (push (cons :login t) opts))
        ((accept-kw "nologin") (push (cons :login nil) opts))
        ((accept-kw "replication") (push (cons :replication t) opts))
        ((accept-kw "noreplication") (push (cons :replication nil) opts))
        ((accept-kw "bypassrls") (push (cons :bypassrls t) opts))
        ((accept-kw "nobypassrls") (push (cons :bypassrls nil) opts))
        ((accept-kw "connection")
         (expect-kw "limit")
         (push (cons :connection-limit (%parse-pg-seq-int "CONNECTION LIMIT")) opts))
        ((accept-kw "password")
         (cond
           ((accept-kw "null")
            (push (cons :password nil) opts))
           ((eq (svref *tkinds* *tpos*) :str)
            (let ((val (svref *tvals* *tpos*)))
              (advance-tok)
              (push (cons :password val) opts)))
           (t
            (syntax-err "expected string literal or NULL after PASSWORD"))))
        ((accept-kw "valid")
         (expect-kw "until")
         (unless (eq (svref *tkinds* *tpos*) :str)
           (syntax-err "expected string literal after VALID UNTIL"))
         (let ((val (svref *tvals* *tpos*)))
           (advance-tok)
           (push (cons :valid-until val) opts)))
        ((accept-kw "in")
         (expect-kw "role")
         (push (cons :in-role (parse-comma-list (lambda () (parse-name "role name")))) opts))
        ((accept-kw "role")
         (push (cons :role (parse-comma-list (lambda () (parse-name "role name")))) opts))
        ((accept-kw "admin")
         (push (cons :admin (parse-comma-list (lambda () (parse-name "role name")))) opts))
        ((accept-kw "user")
         (push (cons :user (parse-comma-list (lambda () (parse-name "role name")))) opts))
        (t
         (syntax-err "unrecognized CREATE ROLE option: ~A" (token-val (peek))))))
    (let ((ordered (nreverse opts)))
      (when (and is-user (not (assoc :login ordered)))
        (setq ordered (cons (cons :login t) ordered)))
      (make-stmt-create-role :name name :options ordered))))

(defun %parse-pg-balanced-parens-text (what)
  "Starting at `(', consume balanced parentheses and return raw source text."
  (let ((start *tpos*))
    (expect-punct "(")
    (let ((depth 1))
      (loop while (> depth 0) do
        (when (eof-now-p)
          (syntax-err "unterminated parameter list in ~A" what))
        (cond ((accept-punct "(") (incf depth))
              ((accept-punct ")") (decf depth))
              (t (advance-tok)))))
    (token-span-full-text start)))

(defun %parse-pg-func-signature (what &optional (require-parens t))
  "Parse `[schema.]name' with optional (or required) balanced `(...)' parameter
list and return the raw source text."
  (let ((start *tpos*))
    (parse-table-name what)
    (cond
      ((punct-at-p 0 "(")
       (%parse-pg-balanced-parens-text what))
      (require-parens
       (syntax-err "expected \"(\" after function name in ~A" what)))
    (token-span-full-text start)))

(defun %parse-pg-grant-privilege ()
  "Parse one GRANT/REVOKE privilege item, optionally with `(col, ...)'.
Returns a keyword (e.g. `:select', `:all') or `(kw col1 col2 ...)'."
  (let ((priv
          (cond
            ((accept-kw "all")
             (accept-kw "privileges")
             :all)
            ((accept-kw "select") :select)
            ((accept-kw "insert") :insert)
            ((accept-kw "update") :update)
            ((accept-kw "delete") :delete)
            ((accept-kw "truncate") :truncate)
            ((accept-kw "references") :references)
            ((accept-kw "trigger") :trigger)
            ((accept-kw "execute") :execute)
            ((accept-kw "usage") :usage)
            ((accept-kw "create") :create)
            ((accept-kw "connect") :connect)
            ((or (accept-kw "temporary") (accept-kw "temp")) :temporary)
            ((accept-kw "set") :set)
            ((accept-kw "maintain") :maintain)
            ((accept-kw "alter")
             (expect-kw "system")
             :alter-system)
            (t
             (syntax-err "expected privilege name in GRANT/REVOKE")))))
    (if (accept-punct "(")
        (let ((cols (parse-comma-list (lambda () (parse-name "column name")))))
          (expect-punct ")")
          (cons priv cols))
        priv)))

(defun %parse-pg-grant-privileges ()
  "Parse a GRANT/REVOKE privilege list."
  (parse-comma-list #'%parse-pg-grant-privilege))

(defun %parse-pg-grant-object-clause ()
  "Parse `ON [obj-kind] objects' for GRANT/REVOKE.
Returns `(values obj-kind objects)'."
  (expect-kw "on")
  (let ((obj-kind :table)
        (sig-func-p nil)
        (simple-name-p nil))
    (cond
      ((accept-kw "all")
       (cond
         ((accept-kw "tables") (setq obj-kind :all-tables-in-schema))
         ((accept-kw "sequences") (setq obj-kind :all-sequences-in-schema))
         ((accept-kw "functions") (setq obj-kind :all-functions-in-schema))
         ((accept-kw "procedures") (setq obj-kind :all-procedures-in-schema))
         ((accept-kw "routines") (setq obj-kind :all-routines-in-schema))
         (t (syntax-err "expected TABLES, SEQUENCES, FUNCTIONS, PROCEDURES, or ROUTINES after ON ALL")))
       (expect-kw "in")
       (expect-kw "schema")
       (setq simple-name-p t))
      ((accept-kw "table") (setq obj-kind :table))
      ((accept-kw "sequence") (setq obj-kind :sequence))
      ((accept-kw "function") (setq obj-kind :function sig-func-p t))
      ((accept-kw "procedure") (setq obj-kind :procedure sig-func-p t))
      ((accept-kw "routine") (setq obj-kind :routine sig-func-p t))
      ((accept-kw "schema") (setq obj-kind :schema simple-name-p t))
      ((accept-kw "database") (setq obj-kind :database simple-name-p t))
      ((accept-kw "type") (setq obj-kind :type))
      ((accept-kw "domain") (setq obj-kind :domain)))
    (let ((objects
            (parse-comma-list
             (lambda ()
               (cond
                 (sig-func-p (%parse-pg-func-signature "GRANT/REVOKE object" nil))
                 (simple-name-p (parse-name "object name"))
                 (t (parse-table-name "object name")))))))
      (values obj-kind objects))))

(defun %parse-pg-grantee-list ()
  "Parse a comma-separated list of role names (including PUBLIC, CURRENT_USER,
CURRENT_ROLE, SESSION_USER)."
  (parse-comma-list
   (lambda ()
     (when (and (kw-at-p 0 "group") (name-at-p 1))
       (advance-tok))
     (parse-name "role name"))))

(defun parse-pg-grant ()
  "Parse PostgreSQL `GRANT privileges ON [obj-kind] objects TO grantees [WITH GRANT OPTION]'."
  (expect-kw "grant")
  (let ((privileges (%parse-pg-grant-privileges)))
    (multiple-value-bind (obj-kind objects) (%parse-pg-grant-object-clause)
      (expect-kw "to")
      (let ((grantees (%parse-pg-grantee-list))
            (with-grant-option nil))
        (when (accept-kw "with")
          (expect-kw "grant")
          (expect-kw "option")
          (setq with-grant-option t))
        (make-stmt-grant :privileges privileges
                         :obj-kind obj-kind
                         :objects objects
                         :grantees grantees
                         :with-grant-option with-grant-option)))))

(defun parse-pg-revoke ()
  "Parse PostgreSQL `REVOKE [GRANT OPTION FOR] privileges ON [obj-kind] objects FROM grantees [CASCADE|RESTRICT]'."
  (expect-kw "revoke")
  (let ((grant-option-for nil))
    (when (and (kw-at-p 0 "grant") (kw-at-p 1 "option"))
      (advance-tok)
      (advance-tok)
      (expect-kw "for")
      (setq grant-option-for t))
    (let ((privileges (%parse-pg-grant-privileges)))
      (multiple-value-bind (obj-kind objects) (%parse-pg-grant-object-clause)
        (expect-kw "from")
        (let ((grantees (%parse-pg-grantee-list))
              (cascade-p nil))
          (cond
            ((accept-kw "cascade") (setq cascade-p t))
            ((accept-kw "restrict") (setq cascade-p nil)))
          (make-stmt-revoke :privileges privileges
                            :obj-kind obj-kind
                            :objects objects
                            :grantees grantees
                            :grant-option-for grant-option-for
                            :cascade-p cascade-p))))))

(defun %parse-pg-agg-arg ()
  "Parse one argument in `CREATE AGGREGATE name (args)' without consuming a
trailing `ORDER BY' clause as a type name."
  (let ((mode nil)
        (arg-name nil)
        (arg-type nil))
    (cond
      ((accept-kw "inout") (setq mode :inout))
      ((accept-kw "variadic") (setq mode :variadic))
      ((and (kw-at-p 0 "in")
            (name-at-p 1)
            (not (kw-at-p 1 "default"))
            (not (and (kw-at-p 1 "order") (kw-at-p 2 "by"))))
       (advance-tok)
       (setq mode :in))
      ((and (kw-at-p 0 "out")
            (name-at-p 1)
            (not (kw-at-p 1 "default"))
            (not (and (kw-at-p 1 "order") (kw-at-p 2 "by"))))
       (advance-tok)
       (setq mode :out)))
    (unless (name-token-p (peek))
      (syntax-err "expected aggregate argument name or type"))
    (let* ((tok0 (peek))
           (tok1 (peek 1))
           (tok0-lc (string-downcase (token-val tok0))))
      (if (and (name-token-p tok1)
               (not (kw-p tok1 "default"))
               (not (and (kw-p tok1 "order") (kw-at-p 2 "by")))
               (not (punct-p tok1 "."))
               (not (punct-p tok1 ","))
               (not (punct-p tok1 ")"))
               (not (%pg-func-type-starter-p tok0-lc)))
          (progn
            (setq arg-name (token-val (next-tok)))
            (setq arg-type (parse-type-name-raw)))
          (setq arg-type (parse-type-name-raw))))
    (list :mode mode :name arg-name :type arg-type :default nil)))

(defun %parse-pg-agg-option-value (opt-key opt-name)
  "Parse the RHS value of an option in `CREATE AGGREGATE ... (opt = val, ...)'."
  (let ((tok (peek)))
    (cond
      ((eq (token-kind tok) :str)
       (token-val (next-tok)))
      ((or (eq (token-kind tok) :int) (eq (token-kind tok) :float))
       (token-val (next-tok)))
      ((or (punct-p tok "-") (punct-p tok "+"))
       (let ((neg (punct-p tok "-")))
         (advance-tok)
         (let ((ntok (peek)))
           (if (or (eq (token-kind ntok) :int) (eq (token-kind ntok) :float))
               (let ((v (token-val (next-tok))))
                 (if neg (- v) v))
               (syntax-err "expected number after sign in CREATE AGGREGATE option ~A" opt-name)))))
      ((name-token-p tok)
       (if (member opt-key '(:stype :mstype :basetype) :test #'eq)
           (parse-type-name-raw)
           (%parse-pg-func-signature (format nil "CREATE AGGREGATE option ~A" opt-name) nil)))
      ((and (eq (token-kind tok) :punct)
            (not (member (token-val tok) '("," ")" "(" ";") :test #'string=)))
       (token-val (next-tok)))
      (t
       (syntax-err "expected value for CREATE AGGREGATE option ~A" opt-name)))))

(defun parse-pg-create-aggregate (or-replace)
  "Parse PostgreSQL `CREATE [OR REPLACE] AGGREGATE name (args) (opt = val, ...)'
into a `stmt-create-aggregate' AST.
ARGS shapes:
  - NIL for `()'
  - `(:star)' for `(*)'
  - list of `(:mode :name :type :default)' plists for regular aggregates
  - `(:direct <direct-args> :order-by <order-by-args>)' for ordered-set aggregates.
OPTIONS is an alist preserving source order with keyword keys (e.g. `:stype',
`:sfunc', `:finalfunc', `:initcond', `:finalfunc-extra')."
  (let ((name (parse-table-name "aggregate name"))
        (args nil)
        (options nil))
    (expect-punct "(")
    (cond
      ((punct-at-p 0 ")")
       (setq args nil))
      ((accept-punct "*")
       (setq args '(:star)))
      ((and (kw-at-p 0 "order") (kw-at-p 1 "by"))
       (advance-tok)
       (advance-tok)
       (setq args (list :direct nil
                        :order-by (parse-comma-list #'%parse-pg-agg-arg))))
      (t
       (let ((direct (parse-comma-list #'%parse-pg-agg-arg)))
         (if (and (kw-at-p 0 "order") (kw-at-p 1 "by"))
             (progn
               (advance-tok)
               (advance-tok)
               (setq args (list :direct direct
                                :order-by (parse-comma-list #'%parse-pg-agg-arg))))
             (setq args direct)))))
    (expect-punct ")")
    (expect-punct "(")
    (when (punct-at-p 0 ")")
      (syntax-err "expected at least one option in CREATE AGGREGATE"))
    (setq options
          (parse-comma-list
           (lambda ()
             (let* ((raw-name (string-downcase (parse-name "aggregate option name")))
                    (key (intern (string-upcase (substitute #\- #\_ raw-name)) :keyword)))
               (if (accept-punct "=")
                   (cons key (%parse-pg-agg-option-value key raw-name))
                   (cons key t))))))
    (expect-punct ")")
    (make-stmt-create-aggregate :name name
                                :args args
                                :options options
                                :or-replace or-replace)))

(defun %parse-pg-rule-action ()
  "Parse a single action command inside a PostgreSQL CREATE RULE statement."
  (cond
    ((kw-at-p 0 "select") (parse-select))
    ((kw-at-p 0 "values") (parse-select))
    ((punct-at-p 0 "(") (parse-select))
    ((kw-at-p 0 "with") (parse-with t))
    ((kw-at-p 0 "insert") (parse-insert))
    ((kw-at-p 0 "update") (parse-update))
    ((kw-at-p 0 "delete") (parse-delete))
    ((accept-kw "notify")
     (let ((channel (parse-name "channel name"))
           (payload nil))
       (when (accept-punct ",")
         (unless (eq (token-kind (peek)) :str)
           (syntax-err "expected string payload after \",\" in NOTIFY"))
         (setq payload (token-val (next-tok))))
       (list :notify channel payload)))
    (t
     (syntax-err "expected SELECT, INSERT, UPDATE, DELETE, WITH, or NOTIFY in CREATE RULE action"))))

(defun parse-pg-create-rule (or-replace)
  "Parse PostgreSQL `CREATE [OR REPLACE] RULE name AS ON event TO table
[WHERE expr] DO [ALSO | INSTEAD] { NOTHING | cmd | (cmd; ...) }'."
  (let ((name (parse-name "rule name")))
    (expect-kw "as")
    (expect-kw "on")
    (let ((event
            (cond
              ((accept-kw "select") :select)
              ((accept-kw "insert") :insert)
              ((accept-kw "update") :update)
              ((accept-kw "delete") :delete)
              (t (syntax-err "expected SELECT, INSERT, UPDATE, or DELETE after AS ON in CREATE RULE")))))
      (expect-kw "to")
      (let ((table (parse-table-name "table name"))
            (where-expr nil)
            (instead-p nil)
            (actions nil))
        (when (accept-kw "where")
          (setq where-expr (parse-expr)))
        (expect-kw "do")
        (cond
          ((accept-kw "instead") (setq instead-p t))
          ((accept-kw "also") (setq instead-p nil)))
        (cond
          ((accept-kw "nothing")
           (setq actions nil))
          ((accept-punct "(")
           (unless (accept-punct ")")
             (loop
               (push (%parse-pg-rule-action) actions)
               (if (accept-punct ";")
                   (when (accept-punct ")") (return))
                   (progn (expect-punct ")") (return))))
             (setq actions (nreverse actions))))
          (t
           (setq actions (list (%parse-pg-rule-action)))))
        (make-stmt-create-rule :name name
                               :table table
                               :event event
                               :where-expr where-expr
                               :instead-p instead-p
                               :actions actions
                               :or-replace or-replace)))))

(defun parse-pg-drop-rule ()
  "Parse PostgreSQL `DROP RULE [IF EXISTS] name ON [schema.]table [CASCADE | RESTRICT]'."
  (let* ((if-exists (parse-if-exists))
         (name (parse-name "rule name")))
    (expect-kw "on")
    (let ((table (parse-table-name "table name"))
          (cascade-p nil))
      (cond
        ((accept-kw "cascade") (setq cascade-p t))
        ((accept-kw "restrict") (setq cascade-p nil)))
      (make-stmt-drop-rule :name name
                           :table table
                           :if-exists if-exists
                           :cascade-p cascade-p))))

(defun parse-pg-create-cast ()
  "Parse PostgreSQL `CREATE CAST (src AS dst) {WITH FUNCTION fn(args) |
WITHOUT FUNCTION | WITH INOUT} [AS ASSIGNMENT | AS IMPLICIT]'."
  (expect-punct "(")
  (let ((src-type (parse-type-name-raw)))
    (expect-kw "as")
    (let ((dst-type (parse-type-name-raw)))
      (expect-punct ")")
      (let ((func nil)
            (inout-p nil)
            (context :explicit))
        (cond
          ((accept-kw "without")
           (expect-kw "function"))
          ((accept-kw "with")
           (cond
             ((accept-kw "inout")
              (setq inout-p t))
             ((accept-kw "function")
              (setq func (%parse-pg-func-signature "CREATE CAST" t)))
             (t (syntax-err "expected FUNCTION or INOUT after WITH in CREATE CAST"))))
          (t
           (syntax-err "expected WITH FUNCTION, WITHOUT FUNCTION, or WITH INOUT in CREATE CAST")))
        (when (accept-kw "as")
          (cond
            ((accept-kw "assignment") (setq context :assignment))
            ((accept-kw "implicit") (setq context :implicit))
            (t (syntax-err "expected ASSIGNMENT or IMPLICIT after AS in CREATE CAST"))))
        (make-stmt-create-cast :src-type src-type
                               :dst-type dst-type
                               :func func
                               :context context
                               :inout-p inout-p)))))

(defun parse-pg-drop-cast ()
  "Parse PostgreSQL `DROP CAST [IF EXISTS] (src AS dst) [CASCADE | RESTRICT]'
into `(:drop-cast src-type dst-type if-exists cascade-p)'."
  (let ((if-exists (parse-if-exists)))
    (expect-punct "(")
    (let ((src-type (parse-type-name-raw)))
      (expect-kw "as")
      (let ((dst-type (parse-type-name-raw)))
        (expect-punct ")")
        (let ((cascade-p nil))
          (cond
            ((accept-kw "cascade") (setq cascade-p t))
            ((accept-kw "restrict") (setq cascade-p nil)))
          (list :drop-cast src-type dst-type if-exists cascade-p))))))

(defun parse-pg-create-policy ()
  "Parse PostgreSQL `CREATE POLICY name ON table [AS {PERMISSIVE|RESTRICTIVE}]
[FOR {ALL|SELECT|INSERT|UPDATE|DELETE}] [TO role [, ...]]
[USING (expr)] [WITH CHECK (expr)]'
into `(:create-policy name table permissive-p cmd roles using-expr with-check-expr)'."
  (let ((name (parse-name "policy name")))
    (expect-kw "on")
    (let ((table (parse-table-name "table name"))
          (permissive-p t)
          (cmd :all)
          (roles nil)
          (using-expr nil)
          (with-check-expr nil))
      (when (accept-kw "as")
        (cond
          ((accept-kw "permissive") (setq permissive-p t))
          ((accept-kw "restrictive") (setq permissive-p nil))
          (t (syntax-err "expected PERMISSIVE or RESTRICTIVE after AS in CREATE POLICY"))))
      (when (accept-kw "for")
        (cond
          ((accept-kw "all") (setq cmd :all))
          ((accept-kw "select") (setq cmd :select))
          ((accept-kw "insert") (setq cmd :insert))
          ((accept-kw "update") (setq cmd :update))
          ((accept-kw "delete") (setq cmd :delete))
          (t (syntax-err "expected ALL, SELECT, INSERT, UPDATE, or DELETE after FOR in CREATE POLICY"))))
      (when (accept-kw "to")
        (setq roles (%parse-pg-grantee-list)))
      (when (accept-kw "using")
        (expect-punct "(")
        (setq using-expr (parse-expr))
        (expect-punct ")"))
      (when (accept-kw "with")
        (expect-kw "check")
        (expect-punct "(")
        (setq with-check-expr (parse-expr))
        (expect-punct ")"))
      (list :create-policy name table permissive-p cmd roles using-expr with-check-expr))))

(defun parse-pg-drop-policy ()
  "Parse PostgreSQL `DROP POLICY [IF EXISTS] name ON table [CASCADE | RESTRICT]'
into `(:drop-policy name table if-exists)'."
  (let ((if-exists (parse-if-exists))
        (name (parse-name "policy name")))
    (expect-kw "on")
    (let ((table (parse-table-name "table name")))
      (cond
        ((accept-kw "cascade") nil)
        ((accept-kw "restrict") nil))
      (list :drop-policy name table if-exists))))

(defun %parse-pg-operator-char-p (ch)
  "True when CH is a valid PostgreSQL operator name character."
  (and (find ch "+-*/<>=~!@#%^&|`?" :test #'char=) t))

(defun %parse-pg-operator-symbol ()
  "Parse one or more adjacent PostgreSQL operator punctuation tokens into their
verbatim source string.  Uses end-offset checks against `*sql-text*' because the
lexer stores token END positions and normalizes `==' to `='."
  (let ((tok (peek)))
    (unless (and (eq (token-kind tok) :punct)
                 (> (length (token-val tok)) 0)
                 (every #'%parse-pg-operator-char-p (token-val tok)))
      (syntax-err "expected operator symbol in CREATE OPERATOR"))
    (let* ((start-idx *tpos*)
           (first-tok (next-tok))
           (end (token-pos first-tok))
           (text *sql-text*))
      (loop while (let ((nxt (peek)))
                    (and (eq (token-kind nxt) :punct)
                         (> (length (token-val nxt)) 0)
                         (every #'%parse-pg-operator-char-p (token-val nxt))
                         (stringp text)
                         (<= end (token-pos nxt) (length text))
                         (< end (token-pos nxt))
                         (every #'%parse-pg-operator-char-p
                                (subseq text end (token-pos nxt)))))
            do (setq end (token-pos (next-tok))))
      (token-span-full-text start-idx))))

(defun %parse-pg-operator-name ()
  "Parse `[schema.]op' for PostgreSQL CREATE OPERATOR / OPERATOR(...) references."
  (let ((schema nil))
    (when (and (name-at-p 0) (punct-at-p 1 *p-dot*))
      (setq schema (parse-name "operator schema name"))
      (expect-punct "."))
    (let ((sym (%parse-pg-operator-symbol)))
      (if schema
          (concatenate 'string schema "." sym)
          sym))))

(defun %parse-pg-operator-option-value (opt-key opt-name)
  "Parse the RHS value of an option in `CREATE OPERATOR op (opt = val, ...)'."
  (cond
    ((member opt-key '(:leftarg :rightarg) :test #'eq)
     (if (and (name-token-p (peek)) (string-equal (token-val (peek)) "none"))
         (progn (advance-tok) "none")
         (parse-type-name-raw)))
    ((member opt-key '(:commutator :negator) :test #'eq)
     (cond
       ((accept-kw "operator")
        (expect-punct "(")
        (let ((op (%parse-pg-operator-name)))
          (expect-punct ")")
          op))
       ((and (name-token-p (peek)) (string-equal (token-val (peek)) "none"))
        (advance-tok)
        "none")
       (t
        (%parse-pg-operator-symbol))))
    ((member opt-key '(:procedure :function :restrict :join) :test #'eq)
     (%parse-pg-func-signature (format nil "CREATE OPERATOR option ~A" opt-name) nil))
    (t
     (let ((tok (peek)))
       (cond
         ((eq (token-kind tok) :str) (token-val (next-tok)))
         ((or (eq (token-kind tok) :int) (eq (token-kind tok) :float))
          (token-val (next-tok)))
         ((and (eq (token-kind tok) :punct)
               (> (length (token-val tok)) 0)
               (every #'%parse-pg-operator-char-p (token-val tok)))
          (%parse-pg-operator-symbol))
         ((name-token-p tok)
          (parse-table-name (format nil "CREATE OPERATOR option ~A value" opt-name)))
         (t
          (syntax-err "expected value for CREATE OPERATOR option ~A" opt-name)))))))

(defun parse-pg-create-operator ()
  "Parse PostgreSQL `OPERATOR [schema.]op (option = value [, ...])' after CREATE."
  (let ((name (%parse-pg-operator-name)))
    (expect-punct "(")
    (when (punct-at-p 0 ")")
      (syntax-err "expected at least one option in CREATE OPERATOR"))
    (let ((options
            (parse-comma-list
             (lambda ()
               (let* ((raw-name (string-downcase (parse-name "operator option name")))
                      (key (intern (string-upcase (substitute #\- #\_ raw-name)) :keyword)))
                 (if (accept-punct "=")
                     (cons key (%parse-pg-operator-option-value key raw-name))
                     (if (member key '(:hashes :merges) :test #'eq)
                         (cons key t)
                         (syntax-err "expected \"=\" after CREATE OPERATOR option ~A" raw-name))))))))
      (expect-punct ")")
      (make-stmt-create-operator :name name :options options))))

(defun %parse-pg-index-set-option ()
  "Parse one `param [= value]' entry inside `ALTER INDEX ... SET (...)'."
  (let* ((raw-name (string-downcase (parse-name "index storage parameter")))
         (key (intern (string-upcase (substitute #\- #\_ raw-name)) :keyword)))
    (if (accept-punct "=")
        (let ((tok (peek)))
          (cond
            ((eq (token-kind tok) :str)
             (cons key (token-val (next-tok))))
            ((or (eq (token-kind tok) :int) (eq (token-kind tok) :float))
             (cons key (token-val (next-tok))))
            ((or (punct-p tok "-") (punct-p tok "+"))
             (let ((neg (punct-p tok "-")))
               (advance-tok)
               (let ((ntok (peek)))
                 (if (or (eq (token-kind ntok) :int) (eq (token-kind ntok) :float))
                     (let ((v (token-val (next-tok))))
                       (cons key (if neg (- v) v)))
                     (syntax-err "expected number after sign in ALTER INDEX SET option ~A" raw-name)))))
            ((name-token-p tok)
             (cons key (token-val (next-tok))))
            (t
             (syntax-err "expected value for ALTER INDEX SET option ~A" raw-name))))
        (cons key t))))

(defun parse-pg-alter-index ()
  "Parse PostgreSQL `INDEX [IF EXISTS] [schema.]name action [args]' after ALTER."
  (let ((if-exists (parse-if-exists))
        (name (parse-table-name "index name")))
    (cond
      ((accept-kw "attach")
       (expect-kw "partition")
       (make-stmt-alter-index :name name
                              :action :attach-partition
                              :args (parse-table-name "partition index name")
                              :if-exists if-exists))
      ((accept-kw "rename")
       (expect-kw "to")
       (make-stmt-alter-index :name name
                              :action :rename-to
                              :args (parse-name "new index name")
                              :if-exists if-exists))
      ((accept-kw "set")
       (cond
         ((accept-punct "(")
          (when (punct-at-p 0 ")")
            (syntax-err "expected at least one parameter in ALTER INDEX ... SET"))
          (let ((opts (parse-comma-list #'%parse-pg-index-set-option)))
            (expect-punct ")")
            (make-stmt-alter-index :name name
                                   :action :set
                                   :args opts
                                   :if-exists if-exists)))
         ((kw-at-p 0 "tablespace")
          (unsupported "ALTER INDEX ... SET TABLESPACE is not supported"))
         (t
          (syntax-err "expected \"(\" after SET in ALTER INDEX"))))
      ((accept-kw "reset")
       (expect-punct "(")
       (when (punct-at-p 0 ")")
         (syntax-err "expected at least one parameter in ALTER INDEX ... RESET"))
       (let ((params (parse-name-list)))
         (expect-punct ")")
         (make-stmt-alter-index :name name
                                :action :reset
                                :args params
                                :if-exists if-exists)))
      ((and (eq (svref *tkinds* *tpos*) :ident)
            (member (svref *tvals* *tpos*) '("alter" "depends" "no" "owner") :test #'string=))
       (unsupported "ALTER INDEX ... ~A is not supported"
                    (string-upcase (svref *tvals* *tpos*))))
      (t
       (syntax-err "expected ATTACH PARTITION, RENAME TO, SET, or RESET after ALTER INDEX name")))))

(defun %parse-pg-merge-insert-values ()
  "Parse `(expr | DEFAULT [, ...])' for a MERGE ... INSERT VALUES clause."
  (expect-punct "(")
  (let ((vals nil))
    (unless (punct-p (peek) ")")
      (do ((more t))
          ((not more))
        (if (and (kw-at-p 0 *kw-default*)
                 (or (punct-at-p 1 *p-comma*) (punct-at-p 1 *p-rparen*)))
            (progn (advance-tok) (push :default vals))
            (push (parse-expr) vals))
        (setq more (accept-punct ","))))
    (expect-punct ")")
    (nreverse vals)))

(defun %parse-pg-merge-when-clause (target-name)
  "Parse one `WHEN [NOT] MATCHED [BY TARGET|SOURCE] [AND cond] THEN ...' clause."
  (let ((kind nil)
        (cond-expr nil))
    (cond
      ((accept-kw "not")
       (expect-kw "matched")
       (if (accept-kw "by")
           (cond
             ((accept-kw "target") (setq kind :not-matched))
             ((accept-kw "source") (setq kind :not-matched-by-source))
             (t (syntax-err "expected TARGET or SOURCE after BY in MERGE WHEN clause")))
           (setq kind :not-matched)))
      ((accept-kw "matched")
       (setq kind :matched))
      (t
       (syntax-err "expected MATCHED or NOT MATCHED after WHEN in MERGE")))
    (when (accept-kw "and")
      (setq cond-expr (parse-expr)))
    (expect-kw "then")
    (cond
      ((accept-kw "do")
       (expect-kw "nothing")
       (list :kind kind :cond cond-expr :action :do-nothing))
      ((accept-kw "update")
       (when (eq kind :not-matched)
         (syntax-err "UPDATE is not valid in WHEN NOT MATCHED clause"))
       (expect-kw "set")
       (let ((sets (parse-assignment-list target-name)))
         (list :kind kind :cond cond-expr :action :update :sets sets)))
      ((accept-kw "delete")
       (when (eq kind :not-matched)
         (syntax-err "DELETE is not valid in WHEN NOT MATCHED clause"))
       (list :kind kind :cond cond-expr :action :delete))
      ((accept-kw "insert")
       (unless (eq kind :not-matched)
         (syntax-err "INSERT is only valid in WHEN NOT MATCHED clause"))
       (let ((cols nil)
             (overriding nil))
         (when (punct-at-p 0 *p-lparen*)
           (advance-tok)
           (setq cols (parse-name-list))
           (expect-punct ")"))
         (when (accept-kw "overriding")
           (cond
             ((accept-kw "system") (expect-kw "value") (setq overriding :system))
             ((accept-kw "user") (expect-kw "value") (setq overriding :user))
             (t (syntax-err "expected SYSTEM VALUE or USER VALUE after OVERRIDING in MERGE"))))
         (cond
           ((accept-kw "default")
            (expect-kw "values")
            (list :kind kind :cond cond-expr :action :insert
                  :columns cols :default-values t :overriding overriding))
           ((accept-kw "values")
            (list :kind kind :cond cond-expr :action :insert
                  :columns cols :values (%parse-pg-merge-insert-values)
                  :overriding overriding))
           (t
            (syntax-err "expected VALUES or DEFAULT VALUES after INSERT in MERGE")))))
      (t
       (syntax-err "expected UPDATE, DELETE, INSERT, or DO NOTHING after THEN in MERGE")))))

(defun parse-pg-merge ()
  "Parse PostgreSQL `MERGE INTO [ONLY] target [*] [[AS] alias] USING source ON cond
WHEN ... [RETURNING ...]' into a `stmt-merge' AST."
  (expect-kw "merge")
  (expect-kw "into")
  (let* ((only-p (accept-kw "only"))
         (target-name (parse-table-name "table name"))
         (target (if only-p (list :only target-name) target-name))
         (alias nil))
    (accept-punct "*")
    (unless (kw-at-p 0 *kw-using*)
      (setq alias (parse-opt-alias)))
    (expect-kw "using")
    (let ((source (parse-table-factor)))
      (expect-kw "on")
      (let ((on-expr (parse-expr))
            (clauses nil))
        (loop while (accept-kw "when")
              do (push (%parse-pg-merge-when-clause target-name) clauses))
        (unless clauses
          (syntax-err "expected at least one WHEN clause in MERGE"))
        (setq clauses (nreverse clauses))
        (when (accept-kw "returning")
          (setq clauses
                (nconc clauses
                       (list (list :kind :returning :items (parse-returning-list))))))
        (make-stmt-merge :target target
                         :alias alias
                         :source source
                         :on-expr on-expr
                         :clauses clauses)))))

(defun %parse-pg-comment-obj-kind ()
  "Parse PostgreSQL object kind keyword(s) after COMMENT ON into a keyword symbol."
  (cond
    ((accept-kw "access") (expect-kw "method") :access-method)
    ((accept-kw "event") (expect-kw "trigger") :event-trigger)
    ((accept-kw "foreign")
     (cond
       ((accept-kw "table") :foreign-table)
       ((accept-kw "data") (expect-kw "wrapper") :foreign-data-wrapper)
       (t (syntax-err "expected TABLE or DATA WRAPPER after FOREIGN in COMMENT ON"))))
    ((accept-kw "large") (expect-kw "object") :large-object)
    ((accept-kw "materialized") (expect-kw "view") :materialized-view)
    ((accept-kw "operator")
     (cond
       ((accept-kw "class") :operator-class)
       ((accept-kw "family") :operator-family)
       (t :operator)))
    ((accept-kw "procedural") (expect-kw "language") :language)
    ((accept-kw "text")
     (expect-kw "search")
     (cond
       ((accept-kw "configuration") :text-search-configuration)
       ((accept-kw "dictionary") :text-search-dictionary)
       ((accept-kw "parser") :text-search-parser)
       ((accept-kw "template") :text-search-template)
       (t (syntax-err "expected CONFIGURATION, DICTIONARY, PARSER, or TEMPLATE after TEXT SEARCH in COMMENT ON"))))
    ((and (name-token-p (peek))
          (member (string-downcase (token-val (peek)))
                  '("aggregate" "cast" "collation" "column" "constraint"
                    "conversion" "database" "domain" "extension" "function"
                    "index" "language" "policy" "procedure" "publication"
                    "role" "routine" "rule" "schema" "sequence" "server"
                    "statistics" "subscription" "table" "tablespace"
                    "transform" "trigger" "type" "view")
                  :test #'string=))
     (intern (string-upcase (token-val (next-tok))) :keyword))
    (t (syntax-err "expected object type after COMMENT ON"))))

(defun parse-pg-comment-on ()
  "Parse PostgreSQL `COMMENT ON obj-kind target IS {'text' | NULL}'
into `(:comment-on obj-kind target comment-text)'."
  (expect-kw "comment")
  (expect-kw "on")
  (let* ((obj-kind (%parse-pg-comment-obj-kind))
         (start *tpos*)
         (depth 0))
    (loop while (not (eof-now-p)) do
      (when (and (= depth 0) (kw-at-p 0 "is"))
        (return))
      (cond
        ((accept-punct "(") (incf depth))
        ((accept-punct ")")
         (when (> depth 0) (decf depth)))
        (t (advance-tok))))
    (when (= *tpos* start)
      (syntax-err "expected target name in COMMENT ON"))
    (let ((target (token-span-full-text start)))
      (expect-kw "is")
      (let ((text (cond
                    ((accept-kw "null") nil)
                    ((eq (token-kind (peek)) :str)
                     (token-val (next-tok)))
                    (t (syntax-err "expected string literal or NULL after IS in COMMENT ON")))))
        (list :comment-on obj-kind target text)))))

(defun parse-create ()
  (let ((start (progn (expect-kw "create") (1- *tpos*)))
        (or-replace nil)
        (unique nil)
        (temp nil))
    (when (and (postgres-dialect-p)
               (kw-at-p 0 *kw-or*)
               (kw-at-p 1 "replace"))
      (advance-tok)
      (advance-tok)
      (setq or-replace t))
    (when (and (not or-replace) (accept-kw "unique")) (setq unique t))
    (when (or (accept-kw "temp") (accept-kw "temporary")) (setq temp t))
    (let ((recursive (and (postgres-dialect-p)
                          (kw-at-p 0 "recursive")
                          (kw-at-p 1 "view")
                          (progn (advance-tok) t))))
      (cond
        ((accept-kw "table")
         (when or-replace (syntax-err "OR REPLACE is not valid for TABLE"))
         (when recursive (syntax-err "RECURSIVE is not valid for TABLE"))
         (when unique (syntax-err "UNIQUE is not valid before TABLE"))
         (parse-create-table temp))
        ((accept-kw "index")
         (when or-replace (syntax-err "OR REPLACE is not valid for INDEX"))
         (when recursive (syntax-err "RECURSIVE is not valid for INDEX"))
         (when temp (unsupported "temporary indexes are not supported"))
         (let ((ine (parse-if-not-exists))
               (name nil) (table nil) (cols nil) (on-only nil)
               (pred nil) (ptext nil)
               (key-exprs nil) (key-texts nil)
               (key-colls nil) (key-opclasses nil))
           (unless (and (postgres-dialect-p) (kw-at-p 0 *kw-on*))
             (setq name (parse-name "index name")))
           (expect-kw "on")
           (when (and (postgres-dialect-p) (accept-kw "only"))
             (if *pg-enable-next-ast*
                 (setq on-only t)
                 (unsupported "CREATE INDEX ON ONLY is not supported")))
           (setq table (parse-table-name "table name"))
           (unless name
             (setq name (format nil "__asql_idx_~A_~D" table *tpos*)))
           (when (and (postgres-dialect-p) (accept-kw *kw-using*))
             (let ((method (parse-name "index method")))
               (unless (string-equal method "btree")
                 (unsupported "index access method ~A is not supported" method))))
           (expect-punct "(")
           (multiple-value-bind (kl kcolls kops) (parse-index-key-list)
             (setq key-exprs (car kl)
                   key-texts (cdr kl)
                   key-colls kcolls
                   key-opclasses kops))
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
           (let ((stmt (make-stmt-create-index :name name :table table :columns cols
                                               :unique unique :if-not-exists ine
                                               :predicate pred :predicate-text ptext
                                               :key-exprs key-exprs
                                               :key-colls key-colls
                                               :key-texts key-texts)))
             (when key-opclasses
               (let ((acc (find-symbol "STMT-CREATE-INDEX-KEY-OPCLASSES" "ASQL.SQL")))
                 (if (and acc (fboundp (list 'setf acc)))
                     (funcall (fdefinition (list 'setf acc)) key-opclasses stmt)
                     (unsupported "operator class in CREATE INDEX requires stmt-create-index-key-opclasses slot"))))
             (if on-only
                 (list :create-index-on-only stmt)
                 stmt))))
        ((accept-kw "view")
         (when unique (unsupported "UNIQUE is not valid for VIEW"))
         (when recursive (unsupported "CREATE RECURSIVE VIEW is not supported"))
         (parse-create-view temp or-replace))
        ((kw-p (peek) "trigger")
         (when unique (syntax-err "UNIQUE is not valid before TRIGGER"))
         (when (and or-replace (not (and (postgres-dialect-p) *pg-enable-next-ast*)))
           (unsupported "CREATE OR REPLACE TRIGGER is not supported"))
         (when (and or-replace (postgres-dialect-p) recursive)
           (syntax-err "RECURSIVE is not valid for TRIGGER"))
         (parse-create-trigger temp start or-replace))
        ((kw-p (peek) "virtual")
         (when or-replace (syntax-err "OR REPLACE is not valid for VIRTUAL TABLE"))
         (when unique (syntax-err "UNIQUE is not valid before VIRTUAL"))
         (parse-create-virtual-table temp))
        ((and (postgres-dialect-p)
              (kw-at-p 0 "constraint")
              (kw-at-p 1 "trigger"))
         (unsupported "CREATE CONSTRAINT TRIGGER is not supported"))
        ((and (postgres-dialect-p) (accept-kw "type"))
         (when or-replace (unsupported "CREATE OR REPLACE TYPE is not supported"))
         (when recursive (syntax-err "RECURSIVE is not valid for TYPE"))
         (when unique (syntax-err "UNIQUE is not valid before TYPE"))
         (parse-create-type temp))
        ((and (postgres-dialect-p) (accept-kw "domain"))
         (when or-replace (unsupported "CREATE OR REPLACE DOMAIN is not supported"))
         (when recursive (syntax-err "RECURSIVE is not valid for DOMAIN"))
         (when unique (syntax-err "UNIQUE is not valid before DOMAIN"))
         (parse-create-domain temp))
        ((and (postgres-dialect-p) (accept-kw "function"))
         (when recursive (syntax-err "RECURSIVE is not valid for FUNCTION"))
         (when unique (syntax-err "UNIQUE is not valid before FUNCTION"))
         (parse-create-function temp or-replace))
        ((and (postgres-dialect-p) (accept-kw "schema"))
         (when or-replace (syntax-err "OR REPLACE is not valid for SCHEMA"))
         (when recursive (syntax-err "RECURSIVE is not valid for SCHEMA"))
         (when unique (syntax-err "UNIQUE is not valid before SCHEMA"))
         (when temp (syntax-err "TEMPORARY is not valid for SCHEMA"))
         (parse-create-schema))
        ((and (postgres-dialect-p) (accept-kw "sequence"))
         (when or-replace (syntax-err "OR REPLACE is not valid for SEQUENCE"))
         (when recursive (syntax-err "RECURSIVE is not valid for SEQUENCE"))
         (when unique (syntax-err "UNIQUE is not valid before SEQUENCE"))
         (parse-create-sequence temp))
        ((and (postgres-dialect-p)
              (or (kw-at-p 0 "role")
                  (kw-at-p 0 "user")))
         (let* ((is-user (kw-at-p 0 "user"))
                (kw (string-upcase (svref *tvals* *tpos*))))
           (if *pg-enable-next-ast*
               (progn
                 (when or-replace (syntax-err "OR REPLACE is not valid for ~A" kw))
                 (when recursive (syntax-err "RECURSIVE is not valid for ~A" kw))
                 (when unique (syntax-err "UNIQUE is not valid before ~A" kw))
                 (when temp (syntax-err "TEMPORARY is not valid for ~A" kw))
                 (advance-tok)
                 (parse-create-role is-user))
               (unsupported "CREATE ~:[~;OR REPLACE ~]~A is not supported"
                            or-replace kw))))
        ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "aggregate"))
         (when recursive (syntax-err "RECURSIVE is not valid for AGGREGATE"))
         (when unique (syntax-err "UNIQUE is not valid before AGGREGATE"))
         (when temp (syntax-err "TEMPORARY is not valid for AGGREGATE"))
         (advance-tok)
         (parse-pg-create-aggregate or-replace))
        ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "rule"))
         (when recursive (syntax-err "RECURSIVE is not valid for RULE"))
         (when unique (syntax-err "UNIQUE is not valid before RULE"))
         (when temp (syntax-err "TEMPORARY is not valid for RULE"))
         (advance-tok)
         (parse-pg-create-rule or-replace))
        ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "cast"))
         (when or-replace (syntax-err "OR REPLACE is not valid for CAST"))
         (when recursive (syntax-err "RECURSIVE is not valid for CAST"))
         (when unique (syntax-err "UNIQUE is not valid before CAST"))
         (when temp (syntax-err "TEMPORARY is not valid for CAST"))
         (advance-tok)
         (parse-pg-create-cast))
        ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "policy"))
         (when or-replace (syntax-err "OR REPLACE is not valid for POLICY"))
         (when recursive (syntax-err "RECURSIVE is not valid for POLICY"))
         (when unique (syntax-err "UNIQUE is not valid before POLICY"))
         (when temp (syntax-err "TEMPORARY is not valid for POLICY"))
         (advance-tok)
         (parse-pg-create-policy))
        ((and (postgres-dialect-p) *pg-enable-next-ast*
              (kw-at-p 0 "operator")
              (not (kw-at-p 1 "class"))
              (not (kw-at-p 1 "family")))
         (when or-replace (syntax-err "OR REPLACE is not valid for OPERATOR"))
         (when recursive (syntax-err "RECURSIVE is not valid for OPERATOR"))
         (when unique (syntax-err "UNIQUE is not valid before OPERATOR"))
         (when temp (syntax-err "TEMPORARY is not valid for OPERATOR"))
         (advance-tok)
         (parse-pg-create-operator))
        ((and (postgres-dialect-p)
              (eq (svref *tkinds* *tpos*) :ident)
              (member (svref *tvals* *tpos*)
                      '("rule" "role" "user"
                        "cast" "policy" "operator" "procedure" "aggregate"
                        "extension" "collation" "conversion" "publication"
                        "subscription" "server" "tablespace" "statistics"
                        "transform" "language" "event" "foreign" "text" "access")
                      :test #'string=))
         (unsupported "CREATE ~:[~;OR REPLACE ~]~A is not supported"
                      or-replace
                      (string-upcase (svref *tvals* *tpos*))))
        (t (syntax-err "expected TABLE, INDEX or VIEW after CREATE"))))))

(defun parse-pg-alter-add-constraint (table)
  "Parse `ADD [CONSTRAINT cname] (PRIMARY KEY | UNIQUE | CHECK | FOREIGN KEY | EXCLUDE) ...'
after `ALTER TABLE [ONLY] <table> ADD' into a `stmt-alter-add-constraint' AST."
  (let ((cname (when (accept-kw "constraint") (parse-name "constraint name"))))
    (cond
      ((accept-kw "exclude")
       (unsupported "EXCLUDE constraints are not supported"))
      ((accept-kw "primary")
       (expect-kw "key")
       (when (accept-kw "using")
         (unsupported "ALTER TABLE ... ADD PRIMARY KEY USING INDEX is not supported"))
       (expect-punct "(")
       (let ((cols nil) (go-on t))
         (do ()
             ((not go-on) (setq cols (nreverse cols)))
           (multiple-value-bind (nm desc) (parse-indexed-column-name)
             (declare (ignore desc))
             (push nm cols))
           (setq go-on (accept-punct ",")))
         (expect-punct ")")
         (multiple-value-bind (def init-def saw) (parse-opt-deferrable-clause)
           (declare (ignore saw))
           (let ((not-valid (when (and (kw-at-p 0 "not") (kw-at-p 1 "valid"))
                              (advance-tok) (advance-tok) t)))
             (make-stmt-alter-add-constraint
              :table table :cname cname :kind :primary-key :columns cols
              :deferrable def :initially-deferred (and def init-def)
              :not-valid not-valid)))))
      ((accept-kw "unique")
       (let ((nnd nil))
         (when (accept-kw "nulls")
           (let ((not-p (accept-kw "not")))
             (expect-kw "distinct")
             (setq nnd not-p)))
         (when (accept-kw "using")
           (unsupported "ALTER TABLE ... ADD UNIQUE USING INDEX is not supported"))
         (expect-punct "(")
         (let ((cols nil) (go-on t))
           (do ()
               ((not go-on) (setq cols (nreverse cols)))
             (multiple-value-bind (nm desc) (parse-indexed-column-name)
               (declare (ignore desc))
               (push nm cols))
             (setq go-on (accept-punct ",")))
           (expect-punct ")")
           (multiple-value-bind (def init-def saw) (parse-opt-deferrable-clause)
             (declare (ignore saw))
             (let ((not-valid (when (and (kw-at-p 0 "not") (kw-at-p 1 "valid"))
                                (advance-tok) (advance-tok) t)))
               (make-stmt-alter-add-constraint
                :table table :cname cname :kind :unique :columns cols
                :nulls-not-distinct nnd
                :deferrable def :initially-deferred (and def init-def)
                :not-valid not-valid))))))
      ((accept-kw "check")
       (let ((chk (parse-check-expr)))
         (when (accept-kw "no")
           (expect-kw "inherit"))
         (let ((not-valid (when (and (kw-at-p 0 "not") (kw-at-p 1 "valid"))
                            (advance-tok) (advance-tok) t)))
           (make-stmt-alter-add-constraint
            :table table :cname cname :kind :check :check-expr chk
            :not-valid not-valid))))
      ((accept-kw "foreign")
       (expect-kw "key")
       (expect-punct "(")
       (let ((fcols (parse-name-list)))
         (expect-punct ")")
         (expect-kw "references")
         (let* ((fk (parse-references-clause))
                (not-valid (when (and (kw-at-p 0 "not") (kw-at-p 1 "valid"))
                             (advance-tok) (advance-tok) t)))
           (make-stmt-alter-add-constraint
            :table table :cname cname :kind :foreign-key :columns fcols
            :fk-def fk
            :deferrable (fk-def-deferrable fk)
            :initially-deferred (fk-def-initially-deferred fk)
            :not-valid not-valid))))
      (t
       (unsupported "ALTER TABLE ... ADD table constraint is not supported")))))

(defun parse-pg-alter-action (table)
  "Parse one ALTER TABLE action (ADD [COLUMN], ADD table constraint, or DROP [COLUMN])
for TABLE, returning the corresponding stmt-alter-* AST node."
  (cond
    ((accept-kw "add")
     (cond
       ((and (postgres-dialect-p)
             (or (and (kw-at-p 0 "constraint") (name-at-p 1)
                      (or (kw-at-p 2 "foreign") (kw-at-p 2 "primary")
                          (kw-at-p 2 "unique") (kw-at-p 2 "check")
                          (kw-at-p 2 "exclude")))
                 (and (kw-at-p 0 "foreign") (kw-at-p 1 "key"))
                 (and (kw-at-p 0 "primary") (kw-at-p 1 "key"))
                 (and (kw-at-p 0 "unique")
                      (or (punct-at-p 1 "(") (kw-at-p 1 "nulls") (kw-at-p 1 "using")))
                 (and (kw-at-p 0 "check") (punct-at-p 1 "("))
                 (and (kw-at-p 0 "exclude")
                      (or (kw-at-p 1 "using") (punct-at-p 1 "(")))))
        (if *pg-enable-next-ast*
            (parse-pg-alter-add-constraint table)
            (unsupported "ALTER TABLE ... ADD table constraint is not supported")))
       (t
        (accept-kw "column")
        (make-stmt-alter-add :table table :col (parse-col-def)))))
    ((accept-kw "drop")
     (cond
       ((and (postgres-dialect-p) *pg-enable-next-ast* (accept-kw "constraint"))
        (let* ((if-exists (when (and (kw-at-p 0 "if") (kw-at-p 1 "exists"))
                            (advance-tok) (advance-tok) t))
               (cname (parse-name "constraint name"))
               (cascade (cond ((accept-kw "cascade") t)
                              ((accept-kw "restrict") nil)
                              (t nil))))
          (list :alter-drop-constraint table cname if-exists cascade)))
       ((kw-p (peek) "constraint")
        (unsupported "ALTER TABLE ... DROP CONSTRAINT is not supported"))
       (t
        (accept-kw "column")
        (make-stmt-alter-drop-column :table table
                                     :col (parse-name "column name")))))
    ((and (postgres-dialect-p) (accept-kw "alter"))
     (if *pg-enable-next-ast*
         (cond
           ((accept-kw "constraint")
            (let ((cname (parse-name "constraint name")))
              (multiple-value-bind (deferrable-p init-deferred-p saw)
                  (parse-opt-deferrable-clause)
                (cond
                  (saw
                   (list :alter-constraint table cname deferrable-p
                         (and deferrable-p init-deferred-p)))
                  ((or (eof-now-p) (punct-at-p 0 *p-comma*) (punct-at-p 0 ";"))
                   (syntax-err "expected [NOT] DEFERRABLE after ALTER CONSTRAINT"))
                  (t
                   (unsupported "ALTER TABLE ... ALTER CONSTRAINT option is not supported"))))))
           (t
            (accept-kw "column")
            (let ((col (parse-name "column name")))
              (cond
                ((and (kw-at-p 0 "set") (kw-at-p 1 "not") (kw-at-p 2 "null"))
                 (advance-tok) (advance-tok) (advance-tok)
                 (list :alter-col-set-not-null table col))
                ((and (kw-at-p 0 "drop") (kw-at-p 1 "not") (kw-at-p 2 "null"))
                 (advance-tok) (advance-tok) (advance-tok)
                 (list :alter-col-drop-not-null table col))
                ((and (kw-at-p 0 "set") (kw-at-p 1 "default"))
                 (advance-tok) (advance-tok)
                 (let* ((start *tpos*)
                        (expr (parse-expr))
                        (expr-text (token-span-full-text start)))
                   (list :set-default table col expr expr-text)))
                ((and (kw-at-p 0 "drop") (kw-at-p 1 "default"))
                 (advance-tok) (advance-tok)
                 (list :drop-default table col))
                ((or (kw-at-p 0 "type")
                     (and (kw-at-p 0 "set") (kw-at-p 1 "data") (kw-at-p 2 "type")))
                 (if (accept-kw "set")
                     (progn (expect-kw "data") (expect-kw "type"))
                     (expect-kw "type"))
                 (let* ((new-type (parse-type-name-raw))
                        (using-expr (when (accept-kw "using")
                                      (parse-expr))))
                   (list :alter-type table col new-type using-expr)))
                ((and (kw-at-p 0 "set") (kw-at-p 1 "storage"))
                 (advance-tok) (advance-tok)
                 (let* ((mode-tok (peek))
                        (mode (if (eq (token-kind mode-tok) :ident)
                                  (string-downcase (token-val mode-tok))
                                  nil)))
                   (cond
                     ((member mode '("plain" "external" "extended" "main") :test #'string=)
                      (advance-tok)
                      (list :alter-col-set-storage table col (intern (string-upcase mode) :keyword)))
                     (mode
                      (error 'sql-runtime-error :code "22023"
                             :message (format nil "invalid storage type \"~A\"" mode)))
                     (t
                      (syntax-err "expected PLAIN, EXTERNAL, EXTENDED, or MAIN after SET STORAGE")))))
                (t
                 (unsupported "ALTER TABLE ... ALTER COLUMN action is not supported"))))))
         (unsupported "ALTER TABLE ... ALTER COLUMN/CONSTRAINT is not supported")))
    ((and (postgres-dialect-p)
          (or (kw-at-p 0 "enable")
              (kw-at-p 0 "disable")
              (and (kw-at-p 0 "set")
                   (or (punct-at-p 1 "(") (kw-at-p 1 "schema")
                       (kw-at-p 1 "tablespace") (kw-at-p 1 "logged")
                       (kw-at-p 1 "unlogged") (kw-at-p 1 "without")
                       (kw-at-p 1 "with") (kw-at-p 1 "access")))
              (kw-at-p 0 "validate")
              (kw-at-p 0 "owner")
              (kw-at-p 0 "replica")
              (kw-at-p 0 "cluster")
              (kw-at-p 0 "inherit")
              (and (kw-at-p 0 "no") (kw-at-p 1 "inherit"))
              (and (kw-at-p 0 "reset") (punct-at-p 1 "("))))
     (unsupported "ALTER TABLE ... ~A is not supported"
                  (string-upcase (svref *tvals* *tpos*))))
    (t (syntax-err "expected ADD or DROP action in multi-action ALTER TABLE"))))

(defun parse-alter ()
  (expect-kw "alter")
  (when (and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "index"))
    (advance-tok)
    (return-from parse-alter (parse-pg-alter-index)))
  (when (and (postgres-dialect-p)
             (eq (svref *tkinds* *tpos*) :ident)
             (member (svref *tvals* *tpos*)
                     '("index" "sequence" "domain" "view" "materialized" "type"
                       "function" "procedure" "aggregate" "policy" "trigger" "rule"
                       "schema" "role" "user" "operator" "extension" "collation"
                       "conversion" "publication" "subscription" "server"
                       "tablespace" "statistics" "language" "event" "foreign"
                       "text" "default" "system" "database")
                     :test #'string=))
    (unsupported "ALTER ~A is not supported"
                 (string-upcase (svref *tvals* *tpos*))))
  (expect-kw "table")
  (when (and (postgres-dialect-p) (kw-at-p 0 "if") (kw-at-p 1 "exists"))
    (unsupported "ALTER TABLE IF EXISTS is not supported"))
  (when (and (postgres-dialect-p) (kw-at-p 0 "only") (name-at-p 1))
    (advance-tok))
  (let ((table (parse-table-name "table name")))
    (cond
      ((or (kw-at-p 0 "add") (kw-at-p 0 "drop")
           (and (postgres-dialect-p) (kw-at-p 0 "alter")))
       (let ((first-action (parse-pg-alter-action table)))
         (if (and (postgres-dialect-p) (punct-at-p 0 *p-comma*))
             (if *pg-enable-next-ast*
                 (let ((actions (list first-action)))
                   (loop while (accept-punct ",")
                         do (push (parse-pg-alter-action table) actions))
                   (cons :alter-multi (nreverse actions)))
                 (unsupported "multi-action ALTER TABLE is not supported"))
             first-action)))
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
      ((and (postgres-dialect-p) (accept-kw "alter"))
       (unsupported "ALTER TABLE ... ALTER COLUMN/CONSTRAINT is not supported"))
      ((and (postgres-dialect-p) (accept-kw "attach"))
       (expect-kw "partition")
       (let* ((child (parse-table-name "partition table name"))
              (bound (parse-partition-bound-spec)))
         (make-stmt-attach-partition :parent table :child child :bound bound)))
      ((and (postgres-dialect-p) (accept-kw "detach"))
       (expect-kw "partition")
       (let ((child (parse-table-name "partition table name"))
             (concurrently nil)
             (finalize nil))
         (cond ((accept-kw "concurrently") (setq concurrently t))
               ((accept-kw "finalize") (setq finalize t)))
         (make-stmt-detach-partition :parent table :child child
                                     :concurrently concurrently
                                     :finalize finalize)))
      ((and (postgres-dialect-p)
            (or (kw-at-p 0 "enable")
                (kw-at-p 0 "disable")
                (and (kw-at-p 0 "set")
                     (or (punct-at-p 1 "(") (kw-at-p 1 "schema")
                         (kw-at-p 1 "tablespace") (kw-at-p 1 "logged")
                         (kw-at-p 1 "unlogged") (kw-at-p 1 "without")
                         (kw-at-p 1 "with") (kw-at-p 1 "access")))
                (kw-at-p 0 "validate")
                (kw-at-p 0 "owner")
                (kw-at-p 0 "replica")
                (kw-at-p 0 "cluster")
                (kw-at-p 0 "inherit")
                (and (kw-at-p 0 "no") (kw-at-p 1 "inherit"))
                (and (kw-at-p 0 "reset") (punct-at-p 1 "("))))
       (unsupported "ALTER TABLE ... ~A is not supported"
                    (string-upcase (svref *tvals* *tpos*))))
      (t (syntax-err "expected ADD COLUMN or RENAME after ALTER TABLE")))))

(defun parse-pg-drop-table-multi (first-name if-exists)
  "Parse remaining `, tbl2, ... [RESTRICT | CASCADE]' of a multi-table DROP TABLE."
  (let ((extra nil)
        (cascade nil))
    (loop
      (push (parse-table-name "table name") extra)
      (unless (accept-punct ",") (return)))
    (cond
      ((accept-kw "cascade") (setq cascade t))
      ((accept-kw "restrict") (setq cascade nil)))
    (make-stmt-drop-table :name first-name
                          :if-exists if-exists
                          :extra-names (nreverse extra)
                          :cascade cascade)))

(defun parse-drop ()
  (expect-kw "drop")
  (cond
    ((accept-kw "table")
     (let ((ie (parse-if-exists))
           (name (parse-table-name "table name")))
       (when (and (postgres-dialect-p) (accept-punct ","))
         (if *pg-enable-next-ast*
             (return-from parse-drop (parse-pg-drop-table-multi name ie))
             (progn
               (loop
                 (parse-table-name "table name")
                 (unless (accept-punct ",") (return)))
               (or (accept-kw "restrict") (accept-kw "cascade"))
               (unsupported "DROP TABLE with multiple tables is not supported"))))
       (let ((cascade (when (postgres-dialect-p)
                        (cond ((accept-kw "cascade") t)
                              ((accept-kw "restrict") nil)
                              (t nil)))))
         (make-stmt-drop-table :name name :if-exists ie :cascade cascade))))
    ((accept-kw "index")
     (let ((ie (parse-if-exists))
           (name (parse-table-name "index name")))
       (when (and (postgres-dialect-p) (accept-punct ","))
         (loop
           (parse-table-name "index name")
           (unless (accept-punct ",") (return)))
         (or (accept-kw "restrict") (accept-kw "cascade"))
         (unsupported "DROP INDEX with multiple indexes is not supported"))
       (when (postgres-dialect-p)
         (or (accept-kw "restrict") (accept-kw "cascade")))
       (make-stmt-drop-index :name name :if-exists ie)))
    ((accept-kw "view")
     (let ((ie (parse-if-exists))
           (name (parse-name "view name")))
       (when (accept-punct ".")
         (unsupported "schema-qualified view names are not supported"))
       (when (and (postgres-dialect-p) (accept-punct ","))
         (loop
           (parse-name "view name")
           (when (accept-punct ".")
             (unsupported "schema-qualified view names are not supported"))
           (unless (accept-punct ",") (return)))
         (or (accept-kw "restrict") (accept-kw "cascade"))
         (unsupported "DROP VIEW with multiple views is not supported"))
       (when (postgres-dialect-p)
         (or (accept-kw "restrict") (accept-kw "cascade")))
       (make-stmt-drop-view :name name :if-exists ie)))
    ((accept-kw "trigger")
     (let ((ie (parse-if-exists))
           (name (parse-name "trigger name")))
       (when (accept-punct ".")
         (unsupported "schema-qualified trigger names are not supported"))
       (when (and (postgres-dialect-p) (accept-kw *kw-on*))
         (parse-table-name "table name")
         (or (accept-kw "restrict") (accept-kw "cascade")))
       (make-stmt-drop-trigger :name name :if-exists ie)))
    ((and (postgres-dialect-p) (accept-kw "type"))
     (let ((ie (parse-if-exists))
           (names nil)
           (cascade nil))
       (loop
         (push (parse-table-name "type name") names)
         (unless (accept-punct ",") (return)))
       (cond
         ((accept-kw "cascade") (setq cascade t))
         ((accept-kw "restrict") (setq cascade nil)))
       (make-stmt-drop-type :names (nreverse names)
                            :if-exists ie
                            :cascade cascade)))
    ((and (postgres-dialect-p) (accept-kw "domain"))
     (let ((ie (parse-if-exists))
           (names nil)
           (cascade nil))
       (loop
         (push (parse-table-name "domain name") names)
         (unless (accept-punct ",") (return)))
       (cond
         ((accept-kw "cascade") (setq cascade t))
         ((accept-kw "restrict") (setq cascade nil)))
       (make-stmt-drop-domain :names (nreverse names)
                              :if-exists ie
                              :cascade cascade)))
    ((and (postgres-dialect-p) (accept-kw "schema"))
     (let ((ie (parse-if-exists))
           (names nil)
           (cascade nil))
       (loop
         (push (parse-name "schema name") names)
         (unless (accept-punct ",") (return)))
       (cond
         ((accept-kw "cascade") (setq cascade t))
         ((accept-kw "restrict") (setq cascade nil)))
       (make-stmt-drop-schema :names (nreverse names)
                              :if-exists ie
                              :cascade cascade)))
    ((and (postgres-dialect-p) (accept-kw "function"))
     (parse-drop-function))
    ((and (postgres-dialect-p)
          (or (kw-at-p 0 "role")
              (kw-at-p 0 "user")))
     (let ((kw (string-upcase (svref *tvals* *tpos*))))
       (if *pg-enable-next-ast*
           (progn
             (advance-tok)
             (let ((ie (parse-if-exists))
                   (names (parse-comma-list (lambda () (parse-name "role name")))))
               (make-stmt-drop-role :names names :if-exists ie)))
           (unsupported "DROP ~A is not supported" kw))))
    ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "rule"))
     (advance-tok)
     (parse-pg-drop-rule))
    ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "cast"))
     (advance-tok)
     (parse-pg-drop-cast))
    ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "policy"))
     (advance-tok)
     (parse-pg-drop-policy))
    ((and (postgres-dialect-p)
          (eq (svref *tkinds* *tpos*) :ident)
          (member (svref *tvals* *tpos*)
                  '("rule" "sequence" "role" "user"
                    "cast" "policy" "operator" "procedure" "aggregate"
                    "extension" "collation" "conversion" "publication"
                    "subscription" "server" "tablespace" "statistics"
                    "transform" "language" "event" "foreign" "text" "access"
                    "owned")
                  :test #'string=))
     (unsupported "DROP ~A is not supported"
                  (string-upcase (svref *tvals* *tpos*))))
    (t (syntax-err "expected TABLE, INDEX or VIEW after DROP"))))

;;;; ---------------------------------------------------------------------------
;;;; Transactions
;;;; ---------------------------------------------------------------------------

(defun parse-tx-isolation-level ()
  "Parse a SQL transaction isolation level name into a lower-case string."
  (cond
    ((accept-kw "serializable") "serializable")
    ((accept-kw "repeatable")
     (expect-kw "read")
     "repeatable read")
    ((accept-kw "read")
     (cond
       ((accept-kw "committed") "read committed")
       ((accept-kw "uncommitted") "read uncommitted")
       (t (syntax-err "expected COMMITTED or UNCOMMITTED after READ"))))
    (t (syntax-err "expected SERIALIZABLE, REPEATABLE READ, READ COMMITTED, or READ UNCOMMITTED"))))

(defun parse-tx-modes ()
  "Parse optional PostgreSQL transaction modes (ISOLATION LEVEL ..., READ ONLY/WRITE, [NOT] DEFERRABLE).
Returns (values isolation read-only saw-any deferrable)."
  (let ((isolation nil)
        (read-only nil)
        (deferrable nil)
        (saw-any nil))
    (loop
      (cond
        ((accept-kw "isolation")
         (expect-kw "level")
         (setq isolation (parse-tx-isolation-level)
               saw-any t))
        ((accept-kw "read")
         (cond
           ((accept-kw "only") (setq read-only :read-only saw-any t))
           ((accept-kw "write") (setq read-only :read-write saw-any t))
           (t (syntax-err "expected ONLY or WRITE after READ"))))
        ((and (postgres-dialect-p) (kw-at-p 0 "not") (kw-at-p 1 "deferrable"))
         (advance-tok)
         (advance-tok)
         (setq deferrable :not-deferrable
               saw-any t))
        ((and (postgres-dialect-p) (accept-kw "deferrable"))
         (setq deferrable :deferrable
               saw-any t))
        (t (return)))
      (accept-punct ","))
    (values isolation read-only saw-any deferrable)))

(defun %parse-pg-tx-chain (verb)
  "Consume optional `[AND [NO] CHAIN]' after COMMIT/END/ROLLBACK/ABORT.
Returns T when `AND CHAIN' was present, NIL otherwise (including `AND NO CHAIN')."
  (when (and (postgres-dialect-p) (accept-kw "and"))
    (let ((no-p (accept-kw "no")))
      (expect-kw "chain")
      (unless no-p
        (if *pg-enable-next-ast*
            (return-from %parse-pg-tx-chain t)
            (unsupported "~A AND CHAIN is not supported" verb))))))

(defun parse-tx ()
  (cond
    ((or (accept-kw "begin")
         (and (postgres-dialect-p) (accept-kw "start")
              (progn (expect-kw "transaction") t)))
     (let ((mode nil))
       (cond
         ((accept-kw "deferred") (setq mode :deferred))
         ((accept-kw "immediate") (setq mode :immediate))
         ((accept-kw "exclusive") (setq mode :exclusive)))
       (let ((saw-tx (or (accept-kw "transaction")
                         (accept-kw "work"))))
         (when (and (null mode) saw-tx)
           (cond
             ((accept-kw "deferred") (setq mode :deferred))
             ((accept-kw "immediate") (setq mode :immediate))
             ((accept-kw "exclusive") (setq mode :exclusive)))))
       (multiple-value-bind (isolation read-only saw-modes deferrable) (parse-tx-modes)
         (if saw-modes
             (make-stmt-begin :mode (if (and (postgres-dialect-p) *pg-enable-next-ast* deferrable)
                                        (list :lock (or mode :deferred)
                                              :isolation isolation
                                              :read-only read-only
                                              :deferrable deferrable)
                                        (list :lock (or mode :deferred)
                                              :isolation isolation
                                              :read-only read-only)))
             (make-stmt-begin :mode (or mode :deferred))))))
    ((accept-kw "commit")
     (or (accept-kw "work") (accept-kw "transaction"))
     (if (%parse-pg-tx-chain "COMMIT")
         (list :commit-chain)
         (make-stmt-commit)))
    ((and (postgres-dialect-p) (accept-kw "end"))
     (or (accept-kw "work") (accept-kw "transaction"))
     (if (%parse-pg-tx-chain "END")
         (list :commit-chain)
         (make-stmt-commit)))
    ((accept-kw "rollback")
     (or (accept-kw "work") (accept-kw "transaction"))
     (if (accept-kw "to")
         (progn (accept-kw "savepoint")
                (make-stmt-rollback-to :name (parse-name "savepoint name")))
         (if (%parse-pg-tx-chain "ROLLBACK")
             (list :rollback-chain)
             (make-stmt-rollback))))
    ((and (postgres-dialect-p) (accept-kw "abort"))
     (or (accept-kw "work") (accept-kw "transaction"))
     (if (%parse-pg-tx-chain "ABORT")
         (list :rollback-chain)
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
                ((and (postgres-dialect-p)
                      (eq (token-kind tok) :punct)
                      (or (string= (token-val tok) "-")
                          (string= (token-val tok) "+"))
                      (or (eq (token-kind (peek)) :int)
                          (eq (token-kind (peek)) :float)))
                 (let ((num (next-tok)))
                   (cons :word (concatenate 'string
                                            (token-val tok)
                                            (if (eq (token-kind num) :int)
                                                (format nil "~D" (token-val num))
                                                (format nil "~A" (token-val num)))))))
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
  (when (and (postgres-dialect-p) (accept-kw "constraints"))
    (let ((all-p nil)
          (names nil)
          (deferred-p nil))
      (if (accept-kw "all")
          (setq all-p t)
          (loop
            (when (and (or (kw-at-p 0 "deferred")
                           (kw-at-p 0 "immediate"))
                       (not (punct-at-p 1 ".")))
              (syntax-err "expected constraint name after SET CONSTRAINTS"))
            (push (parse-table-name "constraint name") names)
            (unless (accept-punct ",") (return))))
      (cond ((accept-kw "deferred") (setq deferred-p t))
            ((accept-kw "immediate") (setq deferred-p nil))
            (t (syntax-err "expected DEFERRED or IMMEDIATE after SET CONSTRAINTS")))
      (return-from parse-set
        (make-stmt-set-constraints :names (nreverse names)
                                   :all-p all-p
                                   :deferred-p deferred-p))))
  ;; optional scope word: SET SESSION x = 1 / SET LOCAL x = 1
  (let ((saw-session (cond ((accept-kw "session") t)
                           ((accept-kw "local") nil)
                           (t nil))))
    (when (and (postgres-dialect-p) saw-session (accept-kw "characteristics"))
      (expect-kw "as")
      (expect-kw "transaction")
      (multiple-value-bind (isolation read-only saw-modes deferrable) (parse-tx-modes)
        (unless saw-modes
          (syntax-err "expected transaction mode after SET SESSION CHARACTERISTICS AS TRANSACTION"))
        (cond
          ((and isolation (null read-only) (null deferrable))
           (return-from parse-set
             (make-stmt-set :name "default_transaction_isolation" :value isolation)))
          ((and read-only (null isolation) (null deferrable))
           (return-from parse-set
             (make-stmt-set :name "default_transaction_read_only"
                            :value (if (eq read-only :read-only) "on" "off"))))
          ((and (postgres-dialect-p) *pg-enable-next-ast*)
           (return-from parse-set
             (list :set-session-characteristics
                   :isolation isolation
                   :read-only read-only
                   :deferrable deferrable)))
          (t
           (unsupported "SET SESSION CHARACTERISTICS AS TRANSACTION with combined/deferrable modes is not supported")))))
    (when (and (postgres-dialect-p)
               (or (and (kw-at-p 0 "role")
                        (not (punct-at-p 1 "="))
                        (not (kw-at-p 1 "to")))
                   (kw-at-p 0 "authorization")
                   (and (kw-at-p 0 "session")
                        (kw-at-p 1 "authorization"))))
      (if *pg-enable-next-ast*
          (cond
            ((accept-kw "role")
             (let ((rname (if (accept-kw "none")
                              nil
                              (%parse-pg-role-name "role name"))))
               (return-from parse-set
                 (make-stmt-set-role :name rname :kind :role :reset-p nil))))
            ((and saw-session (accept-kw "authorization"))
             (let ((rname (if (accept-kw "default")
                              nil
                              (%parse-pg-role-name "role name"))))
               (return-from parse-set
                 (make-stmt-set-role :name rname :kind :session-authorization :reset-p nil))))
            ((and (kw-at-p 0 "session") (kw-at-p 1 "authorization"))
             (advance-tok)
             (advance-tok)
             (let ((rname (if (accept-kw "default")
                              nil
                              (%parse-pg-role-name "role name"))))
               (return-from parse-set
                 (make-stmt-set-role :name rname :kind :session-authorization :reset-p nil))))
            (t
             (syntax-err "expected SESSION before AUTHORIZATION")))
          (unsupported "SET ROLE/SESSION AUTHORIZATION is not supported"))))
  (when (accept-kw "transaction")
    (when (and (postgres-dialect-p) (accept-kw "snapshot"))
      (parse-expr)
      (unsupported "SET TRANSACTION SNAPSHOT is not supported"))
    (multiple-value-bind (isolation read-only saw-modes deferrable) (parse-tx-modes)
      (unless saw-modes
        (syntax-err "expected transaction mode after SET TRANSACTION"))
      (cond
        ((and isolation (null read-only) (null deferrable))
         (return-from parse-set
           (make-stmt-set :name "transaction_isolation" :value isolation)))
        ((and read-only (null isolation) (null deferrable))
         (return-from parse-set
           (make-stmt-set :name "transaction_read_only"
                          :value (if (eq read-only :read-only) "on" "off"))))
        ((and (postgres-dialect-p) *pg-enable-next-ast*)
         (return-from parse-set
           (list :set-transaction
                 :isolation isolation
                 :read-only read-only
                 :deferrable deferrable)))
        (t
         (unsupported "combining ISOLATION LEVEL / READ ONLY / DEFERRABLE in SET TRANSACTION is not supported")))))
  (when (and (postgres-dialect-p)
             (kw-p (peek) "time")
             (kw-p (peek 1) "zone"))
    (next-tok)
    (next-tok)
    (let ((value (parse-setting-value)))
      (return-from parse-set
        (make-stmt-set :name "timezone"
                       :value (if (or (eq value :default)
                                      (and (stringp value) (string-equal value "local")))
                                  nil
                                  value)))))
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
  (when (and (postgres-dialect-p)
             *pg-enable-next-ast*
             (kw-at-p 0 "role"))
    (advance-tok)
    (return-from parse-reset
      (make-stmt-set-role :name nil :kind :role :reset-p t)))
  (when (and (postgres-dialect-p)
             (kw-at-p 0 "session")
             (kw-at-p 1 "authorization"))
    (if *pg-enable-next-ast*
        (progn
          (advance-tok)
          (advance-tok)
          (return-from parse-reset
            (make-stmt-set-role :name nil :kind :session-authorization :reset-p t)))
        (unsupported "RESET SESSION AUTHORIZATION is not supported")))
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
    (let ((q (cond
               ((and (postgres-dialect-p) (kw-at-p 0 *kw-insert*))
                (parse-insert))
               ((and (postgres-dialect-p) (kw-at-p 0 *kw-update*))
                (parse-update))
               ((and (postgres-dialect-p) (kw-at-p 0 *kw-delete*))
                (parse-delete))
               ((and (postgres-dialect-p) (kw-at-p 0 "merge"))
                (if *pg-enable-next-ast*
                    (parse-pg-merge)
                    (unsupported "MERGE statement is not supported")))
               ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 *kw-with*))
                (parse-with t))
               (t (parse-select)))))
      (expect-punct ")")
      (let ((search-clause nil)
            (cycle-clause nil))
        (when (and (postgres-dialect-p)
                   (or (kw-at-p 0 "search") (kw-at-p 0 "cycle")))
          (unless *pg-enable-next-ast*
            (unsupported "CTE SEARCH/CYCLE clause is not supported"))
          (when (accept-kw "search")
            (let ((mode (cond ((accept-kw "breadth") :breadth)
                              ((accept-kw "depth") :depth)
                              (t (syntax-err "expected BREADTH or DEPTH after SEARCH")))))
              (expect-kw "first")
              (expect-kw "by")
              (let ((scols (parse-name-list)))
                (expect-kw "set")
                (let ((seq-col (parse-name "sequence column name")))
                  (setq search-clause
                        (list :mode mode :cols scols :seq-col seq-col))))))
          (when (accept-kw "cycle")
            (let ((ccols (parse-name-list)))
              (expect-kw "set")
              (let ((mark-col (parse-name "cycle mark column name"))
                    (true-val (make-lit-expr :value "t"))
                    (false-val (make-lit-expr :value "f")))
                (when (accept-kw "to")
                  (setq true-val (parse-expr))
                  (expect-kw "default")
                  (setq false-val (parse-expr)))
                (expect-kw "using")
                (let ((path-col (parse-name "cycle path column name")))
                  (setq cycle-clause
                        (list :cols ccols
                              :mark-col mark-col
                              :true-val true-val
                              :false-val false-val
                              :path-col path-col)))))))
        (make-cte-def :name name :columns cols :query q :recursive recursive
                      :search-clause search-clause
                      :cycle-clause cycle-clause)))))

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
         (let* ((st (parse-insert))
                (ins (if (and (consp st) (eq (car st) :insert-overriding))
                         (third st)
                         st)))
           (setf (stmt-insert-ctes ins) cte-list)
           st))
        ((and allow-dml (kw-p (peek) "update"))
         (let ((st (parse-update)))
           (setf (stmt-update-ctes st) cte-list)
           st))
        ((and allow-dml (kw-p (peek) "delete"))
         (let ((st (parse-delete)))
           (setf (stmt-delete-ctes st) cte-list)
           st))
        ((and allow-dml (postgres-dialect-p) *pg-enable-next-ast* (kw-p (peek) "merge"))
         (make-stmt-with :ctes cte-list :query (parse-pg-merge)))
        ((and (postgres-dialect-p)
              (or (kw-p (peek) "insert")
                  (kw-p (peek) "update")
                  (kw-p (peek) "delete")
                  (kw-p (peek) "merge")))
         (unsupported (if (kw-p (peek) "merge")
                          "MERGE statement is not supported"
                          "data-modifying statements in WITH are not supported")))
        ((and (postgres-dialect-p)
              (not allow-dml)
              (some (lambda (c)
                      (let ((cq (cte-def-query c)))
                        (or (stmt-insert-p cq)
                            (and (consp cq) (eq (car cq) :insert-overriding))
                            (stmt-update-p cq)
                            (stmt-delete-p cq)
                            (stmt-merge-p cq))))
                    cte-list))
         (unsupported "WITH clause containing a data-modifying statement must be at the top level"))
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
  "EXPLAIN [QUERY PLAN | (options...)] <statement>.  The inner statement is
parsed by the real statement parser, so an invalid or unsupported inner
statement is refused exactly as it would be on its own."
  (expect-kw "explain")
  (when (and (postgres-dialect-p) (accept-punct *p-lparen*))
    (let ((opts nil))
      (unless (punct-at-p 0 *p-rparen*)
        (loop
          (let ((opt-name (parse-name "EXPLAIN option"))
                (opt-val nil))
            (when (and (not (punct-at-p 0 *p-comma*))
                       (not (punct-at-p 0 *p-rparen*))
                       (not (eof-now-p)))
              (setq opt-val (token-val (next-tok))))
            (push (cons opt-name opt-val) opts))
          (unless (accept-punct *p-comma*) (return))))
      (expect-punct *p-rparen*)
      (cond
        ((or (eof-p (peek)) (punct-p (peek) ";"))
         (syntax-err "expected a statement after EXPLAIN"))
        ((kw-p (peek) "explain")
         (syntax-err "nested EXPLAIN is not allowed")))
      (let ((inner (parse-statement)))
        (unless (or (eof-p (peek)) (punct-p (peek) ";"))
          (syntax-err "EXPLAIN takes exactly one statement"))
        (return-from parse-explain
          (make-stmt-explain :inner inner :query-plan nil :options (nreverse opts))))))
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
  (when (and (postgres-dialect-p) (accept-punct *p-lparen*))
    (unless (punct-at-p 0 *p-rparen*)
      (loop
        (parse-name "VACUUM option")
        (when (and (not (punct-at-p 0 *p-comma*))
                   (not (punct-at-p 0 *p-rparen*))
                   (not (eof-now-p)))
          (next-tok))
        (unless (accept-punct *p-comma*) (return))))
    (expect-punct *p-rparen*)
    (when (name-token-p (peek))
      (accept-kw "only")
      (parse-table-name "table name")
      (when (accept-punct *p-lparen*)
        (parse-name-list)
        (expect-punct *p-rparen*)))
    (unsupported "PostgreSQL VACUUM options are not supported"))
  (when (and (postgres-dialect-p)
             (or (kw-at-p 0 "full")
                 (kw-at-p 0 "freeze")
                 (kw-at-p 0 "verbose")
                 (kw-at-p 0 "analyze")))
    (accept-kw "full")
    (accept-kw "freeze")
    (accept-kw "verbose")
    (accept-kw "analyze")
    (when (and (not (eof-now-p))
               (not (punct-p (peek) ";"))
               (name-token-p (peek)))
      (loop
        (accept-kw "only")
        (when (and (eq (svref *tkinds* *tpos*) :ident)
                   (member (svref *tvals* *tpos*)
                           '("full" "freeze" "verbose" "analyze")
                           :test #'string=))
          (syntax-err "unexpected VACUUM option ~A" (string-upcase (svref *tvals* *tpos*))))
        (parse-table-name "table name")
        (when (accept-punct *p-lparen*)
          (parse-name-list)
          (expect-punct *p-rparen*))
        (unless (accept-punct *p-comma*) (return))))
    (unless (or (eof-now-p) (punct-p (peek) ";"))
      (syntax-err "expected \";\" or end of input"))
    (unsupported "PostgreSQL VACUUM options are not supported"))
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
  (when (and (postgres-dialect-p)
             (eq (svref *tkinds* *tpos*) :ident)
             (member (svref *tvals* *tpos*)
                     '("index" "table" "schema" "database" "system")
                     :test #'string=))
    (unsupported "REINDEX ~A is not supported"
                 (string-upcase (svref *tvals* *tpos*))))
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
  '("grant" "revoke" "merge" "call" "prepare"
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

(defun parse-truncate ()
  "Parse `TRUNCATE [TABLE] [ONLY] tbl [, ...] [RESTART IDENTITY | CONTINUE IDENTITY] [CASCADE | RESTRICT]'."
  (expect-kw "truncate")
  (accept-kw "table")
  (let ((tables nil)
        (restart-id nil)
        (cascade nil))
    (loop
      (accept-kw "only")
      (push (parse-table-name) tables)
      (unless (accept-punct *p-comma*) (return)))
    (when (accept-kw "restart")
      (expect-kw "identity")
      (setq restart-id t))
    (when (accept-kw "continue")
      (expect-kw "identity")
      (setq restart-id nil))
    (cond
      ((accept-kw "cascade") (setq cascade t))
      ((accept-kw "restrict") (setq cascade nil)))
    (make-stmt-truncate :tables (nreverse tables)
                        :restart-identity restart-id
                        :cascade cascade)))

(defun parse-pg-table-query ()
  "Parse PostgreSQL `TABLE [ONLY] [schema.]name [*]' as `SELECT * FROM [schema.]name'."
  (expect-kw "table")
  (let ((only-p (and (accept-kw "only") t))
        (first (parse-name "table name"))
        (schema nil)
        (name nil))
    (setq name first)
    (when (accept-punct *p-dot*)
      (setq schema first
            name (parse-name "table name")))
    (accept-punct *p-star*)
    (make-stmt-select
     :columns (list (make-select-item :expr (make-star-expr)))
     :from (make-table-ref :name name :alias nil :schema schema :only-p only-p))))

(defun %pg-zero-col-query-p (stmt)
  "True when top-level query STMT produces zero output columns."
  (cond
    ((stmt-select-p stmt) (null (stmt-select-columns stmt)))
    ((stmt-setop-p stmt) (%pg-zero-col-query-p (stmt-setop-left stmt)))
    ((stmt-with-p stmt) (%pg-zero-col-query-p (stmt-with-query stmt)))
    (t nil)))

(defun parse-pg-declare-cursor ()
  "Parse `DECLARE name [BINARY|ASENSITIVE|INSENSITIVE|[NO] SCROLL]... CURSOR
[WITH HOLD | WITHOUT HOLD] FOR query'.
Under `*pg-enable-next-ast*' emits a `stmt-declare-cursor' AST; otherwise
raises 0A000."
  (expect-kw "declare")
  (let ((name (parse-name "cursor name"))
        (binary-p nil)
        (sensitivity nil)
        (scroll nil)
        (hold nil))
    (loop
      (cond
        ((accept-kw "binary")
         (when binary-p
           (syntax-err "duplicate BINARY option in DECLARE CURSOR"))
         (setq binary-p t))
        ((accept-kw "asensitive")
         (when sensitivity
           (syntax-err "conflicting sensitivity option in DECLARE CURSOR"))
         (setq sensitivity :asensitive))
        ((accept-kw "insensitive")
         (when sensitivity
           (syntax-err "conflicting sensitivity option in DECLARE CURSOR"))
         (setq sensitivity :insensitive))
        ((accept-kw "no")
         (expect-kw "scroll")
         (when scroll
           (syntax-err "conflicting SCROLL option in DECLARE CURSOR"))
         (setq scroll :no-scroll))
        ((accept-kw "scroll")
         (when scroll
           (syntax-err "conflicting SCROLL option in DECLARE CURSOR"))
         (setq scroll :scroll))
        (t (return))))
    (expect-kw "cursor")
    (cond
      ((accept-kw "with")
       (expect-kw "hold")
       (setq hold :with-hold))
      ((accept-kw "without")
       (expect-kw "hold")
       (setq hold :without-hold)))
    (expect-kw "for")
    (let ((query (parse-select)))
      (unless *pg-enable-next-ast*
        (unsupported "DECLARE CURSOR is not supported"))
      (let ((opts nil))
        (when (eq hold :with-hold) (setq opts (list* :hold t opts)))
        (when (eq hold :without-hold) (setq opts (list* :without-hold t opts)))
        (when (eq scroll :scroll) (setq opts (list* :scroll t opts)))
        (when (eq scroll :no-scroll) (setq opts (list* :no-scroll t opts)))
        (when sensitivity (setq opts (list* :sensitivity sensitivity opts)))
        (when binary-p (setq opts (list* :binary t opts)))
        (make-stmt-declare-cursor :name name :options opts :query query)))))

(defun %parse-pg-cursor-count (what)
  "Parse a signed integer count `[+ | -] int' for PG FETCH/MOVE."
  (let ((tok (peek)))
    (cond
      ((eq (token-kind tok) :int)
       (token-val (next-tok)))
      ((or (punct-p tok "-") (punct-p tok "+"))
       (let ((neg (punct-p tok "-")))
         (advance-tok)
         (let ((ntok (peek)))
           (unless (eq (token-kind ntok) :int)
             (syntax-err "expected integer count after sign in ~A" what))
           (let ((v (token-val (next-tok))))
             (if neg (- v) v)))))
      (t
       (syntax-err "expected integer count in ~A" what)))))

(defun %parse-pg-cursor-move-or-fetch (op)
  "Parse PG `FETCH|MOVE [direction] [FROM | IN] <cursor_name>' into
`(:fetch dir count cursor-name)' or `(:move dir count cursor-name)'."
  (let ((what (if (eq op :fetch) "FETCH" "MOVE"))
        (dir :next)
        (count 1))
    (cond
      ((or (kw-at-p 0 "from") (kw-at-p 0 "in"))
       (advance-tok))
      ((accept-kw "next")
       (setq dir :next count 1)
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "prior")
       (setq dir :prior count 1)
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "first")
       (setq dir :first count 1)
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "last")
       (setq dir :last count 1)
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "absolute")
       (setq dir :absolute
             count (%parse-pg-cursor-count what))
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "relative")
       (setq dir :relative
             count (%parse-pg-cursor-count what))
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "all")
       (setq dir :forward count :all)
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "forward")
       (setq dir :forward)
       (cond
         ((accept-kw "all") (setq count :all))
         ((or (eq (svref *tkinds* *tpos*) :int)
              (punct-at-p 0 "-")
              (punct-at-p 0 "+"))
          (setq count (%parse-pg-cursor-count what)))
         (t (setq count 1)))
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((accept-kw "backward")
       (setq dir :backward)
       (cond
         ((accept-kw "all") (setq count :all))
         ((or (eq (svref *tkinds* *tpos*) :int)
              (punct-at-p 0 "-")
              (punct-at-p 0 "+"))
          (setq count (%parse-pg-cursor-count what)))
         (t (setq count 1)))
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok)))
      ((or (eq (svref *tkinds* *tpos*) :int)
           (punct-at-p 0 "-")
           (punct-at-p 0 "+"))
       (setq dir :forward
             count (%parse-pg-cursor-count what))
       (when (or (kw-at-p 0 "from") (kw-at-p 0 "in"))
         (advance-tok))))
    (let ((cursor-name (parse-name "cursor name")))
      (list op dir count cursor-name))))

(defun parse-statement ()
  (let* ((*pg-order-using-custom-ops* nil)
         (pos *tpos*)
         (kind (svref *tkinds* pos))
         (stmt
           (cond
             ((eq kind :fast-stmt)
              (let ((s (svref *tvals* pos)))
                (when (< pos (1- *tlen*)) (incf *tpos*))
                s))
             ((and (postgres-dialect-p) (eq kind :punct) (eq (svref *tvals* pos) *p-lparen*))
              (let ((k 1))
                (loop while (punct-at-p k *p-lparen*) do (incf k))
                (if (or (kw-at-p k *kw-select*) (kw-at-p k *kw-with*) (kw-at-p k *kw-values*))
                    (parse-select)
                    (syntax-err "expected a SQL statement"))))
             ((not (eq kind :ident))
              (syntax-err "expected a SQL statement"))
             ((and (postgres-dialect-p) (kw-at-p 0 "table"))
              (parse-pg-table-query))
             ((and (postgres-dialect-p) (kw-at-p 0 "truncate"))
              (parse-truncate))
             ((and (postgres-dialect-p) (kw-at-p 0 "abort"))
              (parse-tx))
             ((and (postgres-dialect-p) (kw-at-p 0 "end"))
              (parse-tx))
             ((and (postgres-dialect-p) (kw-at-p 0 "start") (kw-at-p 1 "transaction"))
              (parse-tx))
             ((and (postgres-dialect-p) (kw-at-p 0 "declare"))
              (parse-pg-declare-cursor))
             ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "fetch"))
              (advance-tok)
              (%parse-pg-cursor-move-or-fetch :fetch))
             ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "move"))
              (advance-tok)
              (%parse-pg-cursor-move-or-fetch :move))
             ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "close"))
              (advance-tok)
              (if (accept-kw "all")
                  (list :close :all)
                  (list :close (parse-name "cursor name"))))
             ((and (postgres-dialect-p) (kw-at-p 0 "comment") (kw-at-p 1 "on"))
              (if *pg-enable-next-ast*
                  (parse-pg-comment-on)
                  (unsupported "COMMENT ON is not supported")))
             ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "grant"))
              (parse-pg-grant))
             ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "revoke"))
              (parse-pg-revoke))
             ((and (postgres-dialect-p) *pg-enable-next-ast* (kw-at-p 0 "merge"))
              (parse-pg-merge))
             (t
              (let ((ke (svref *tkws* pos)))
                (if (null ke)
                    (syntax-err "expected a SQL statement")
                    (let ((tag (kw-entry-stmt-tag ke)))
                      (cond
                        ((eq tag :select) (parse-select))
                        ((eq tag :insert) (parse-insert))
                        ((eq tag :update) (parse-update))
                        ((eq tag :delete) (parse-delete))
                        ((eq tag :with) (parse-with t))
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
                         (unsupported "statement ~A is not supported" (string-upcase (svref *tvals* pos))))
                        (t (syntax-err "expected a SQL statement"))))))))))
    (if *pg-order-using-custom-ops*
        (list :order-by-using stmt)
        stmt)))

(defun skip-semicolons ()
  (do () ((not (accept-cpunct *p-semi*)))))

(defun parse-sql-all (sql)
  "Parse SQL text into a list of statement AST nodes (may be empty)."
  (with-tokens (sql)
    (let ((stmts nil)
          (done nil))
      (do ()
          (done (nreverse stmts))
        (skip-semicolons)
        (if (eof-now-p)
            (setq done t)
            (progn
              (push (parse-statement) stmts)
              (skip-semicolons)
              (unless (eof-now-p)
                (syntax-err "expected \";\" or end of input"))))))))

(defun parse-sql (sql)
  "Parse SQL text containing exactly one statement."
  (with-tokens (sql)
    (skip-semicolons)
    (when (eof-now-p)
      (error 'sql-syntax-error :message "empty SQL statement"))
    (let ((stmt (parse-statement)))
      (skip-semicolons)
      (unless (eof-now-p)
        (syntax-err "expected \";\" or end of input"))
      stmt)))

(defun parse-expr-string (sql)
  "Parse SQL text as a single expression."
  (with-tokens-raw (sql)
    (let ((e (parse-expr)))
      (unless (eof-now-p)
        (syntax-err "unexpected trailing input in expression"))
      e)))
