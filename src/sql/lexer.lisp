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
  "True when TOK is the unquoted keyword WORD (case-insensitive)."
  (and (token-p tok)
       (eq (token-kind tok) :ident)
       (string-equal (token-val tok) word)))

(defun punct-p (tok str)
  "True when TOK is the punctuation token STR."
  (and (token-p tok)
       (eq (token-kind tok) :punct)
       (string= (token-val tok) str)))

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
;;;; Tokenizer
;;;; ---------------------------------------------------------------------------

(defun tokenize (sql)
  "Lex SQL into a list of TOKEN structs terminated by a :eof token."
  (check-type sql string)
  (let ((i 0)
        (n (length sql))
        (out nil))
    (labels
        ((cur () (if (< i n) (char sql i) nil))
         (at (k) (let ((j (+ i k))) (if (< j n) (char sql j) nil)))
         (emit (kind val) (push (make-token kind val i) out))
         (bad (fmt &rest args)
           (error 'sql-syntax-error
                  :message (format nil "~? (at offset ~D)" fmt args i)))
         (scan-string ()
           ;; assumes (cur) is the opening quote
           (incf i)
           (let ((buf (make-array 16 :element-type 'character :fill-pointer 0 :adjustable t)))
             (loop
               (let ((c (cur)))
                 (cond
                   ((null c) (bad "unterminated string literal"))
                   ((char= c #\')
                    (if (eql (at 1) #\')
                        (progn (vector-push-extend #\' buf) (incf i 2))
                        (progn (incf i) (return (vec-to-string buf)))))
                   (t (vector-push-extend c buf) (incf i)))))))
         (scan-delimited (close doubling)
           ;; assumes (cur) is the opening delimiter
           (incf i)
           (let ((buf (make-array 16 :element-type 'character :fill-pointer 0 :adjustable t)))
             (loop
               (let ((c (cur)))
                 (cond
                   ((null c) (bad "unterminated quoted identifier"))
                   ((char= c close)
                    (if (and doubling (eql (at 1) close))
                        (progn (vector-push-extend close buf) (incf i 2))
                        (progn (incf i) (return (vec-to-string buf)))))
                   (t (vector-push-extend c buf) (incf i)))))))
         (scan-word ()
           (let ((start i))
             (loop while (ident-char-p (cur)) do (incf i))
             (let ((w (string-downcase (subseq sql start i))))
               (if (and (string= w "x") (eql (cur) #\'))
                   ;; blob literal X'deadbeef'
                   (emit :blob (hex-to-bytes (scan-string)))
                   (emit :ident w)))))
         (scan-number ()
           (let ((start i))
             (if (and (char= (cur) #\0)
                      (let ((c1 (at 1))) (or (eql c1 #\x) (eql c1 #\X))))
                 (progn
                   (incf i 2)
                   (let ((hs i))
                     (loop while (and (cur) (digit-char-p (cur) 16)) do (incf i))
                     (when (= hs i) (bad "malformed hexadecimal literal"))
                     (emit :int (parse-integer (subseq sql hs i) :radix 16))))
                 (let ((is-float nil))
                   (loop while (dchar-p (cur)) do (incf i))
                   (when (eql (cur) #\.)
                     (setq is-float t)
                     (incf i)
                     (loop while (dchar-p (cur)) do (incf i)))
                   (when (let ((c (cur))) (or (eql c #\e) (eql c #\E)))
                     (let ((save i))
                       (incf i)
                       (let ((c (cur))) (when (or (eql c #\+) (eql c #\-)) (incf i)))
                       (if (dchar-p (cur))
                           (progn (setq is-float t)
                                  (loop while (dchar-p (cur)) do (incf i)))
                           (setq i save))))
                   (let ((text (subseq sql start i)))
                     (if is-float
                         (emit :float (let ((*read-default-float-format* 'double-float))
                                        (handler-case (float (read-from-string text) 1.0d0)
                                          (error () (bad "malformed numeric literal ~A" text)))))
                         (emit :int (parse-integer text))))))))
         (scan-punct ()
           (let* ((c (cur))
                  (c1 (at 1))
                  (two (and c1 (concatenate 'string (string c) (string c1)))))
             (cond
               ((and two (member two '("||" "<=" ">=" "<>" "!=" "==" "<<" ">>") :test #'string=))
                (incf i 2)
                (emit :punct (if (string= two "==") "=" two)))
               ((member c '(#\( #\) #\, #\; #\. #\* #\+ #\- #\/ #\% #\= #\< #\>
                            #\& #\| #\~))
                (incf i)
                (emit :punct (string c)))
               (t (bad "unexpected character ~S" c))))))
      (loop
        (let ((c (cur)))
          (cond
            ((null c) (return))
            ((sql-whitespace-p c) (incf i))
            ;; -- line comment
            ((and (char= c #\-) (eql (at 1) #\-))
             (loop while (let ((k (cur))) (and k (not (char= k #\Newline)))) do (incf i)))
            ;; /* block comment */
            ((and (char= c #\/) (eql (at 1) #\*))
             (incf i 2)
             (loop
               (let ((k (cur)))
                 (cond ((null k) (bad "unterminated block comment"))
                       ((and (char= k #\*) (eql (at 1) #\/)) (incf i 2) (return))
                       (t (incf i))))))
            ((char= c #\') (emit :str (scan-string)))
            ((char= c #\") (emit :qident (string-downcase (scan-delimited #\" t))))
            ((char= c #\`) (emit :qident (string-downcase (scan-delimited #\` t))))
            ((char= c #\[) (emit :qident (string-downcase (scan-delimited #\] nil))))
            ((char= c #\?) (incf i) (emit :param nil))
            ((and (char= c #\$) (dchar-p (at 1)))
             (incf i)
             (let ((start i))
               (loop while (dchar-p (cur)) do (incf i))
               (emit :param (parse-integer (subseq sql start i)))))
            ((or (dchar-p c)
                 (and (char= c #\.) (dchar-p (at 1))))
             (scan-number))
            ((ident-start-p c) (scan-word))
            (t (scan-punct))))))
    (nreverse (cons (make-token :eof nil n) out))))
