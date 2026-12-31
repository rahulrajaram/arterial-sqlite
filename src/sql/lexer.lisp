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
       (string= (token-val tok) word)))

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

(defparameter *punct-table*
  (let ((tbl (make-array 128 :initial-element nil)))
    (dolist (p '((#\( . "(") (#\) . ")") (#\, . ",") (#\; . ";") (#\. . ".")
                 (#\* . "*") (#\+ . "+") (#\- . "-") (#\/ . "/") (#\% . "%")
                 (#\= . "=") (#\< . "<") (#\> . ">") (#\& . "&") (#\| . "|")
                 (#\~ . "~")))
      (setf (aref tbl (char-code (car p))) (cdr p)))
    tbl))

(defun %ascii-digit-p (code)
  (and (>= code 48) (<= code 57)))

(defun %ascii-upper-p (code)
  (and (>= code 65) (<= code 90)))

(defun %ascii-lower-p (code)
  (and (>= code 97) (<= code 122)))

(defun %ascii-ident-start-p (code)
  (or (%ascii-lower-p code) (%ascii-upper-p code) (= code 95) (>= code 128)))

(defun %ascii-ident-char-p (code)
  (or (%ascii-lower-p code) (%ascii-upper-p code) (%ascii-digit-p code)
      (= code 95) (= code 36) (>= code 128)))

(defun %downcase-slice (sql start end has-upper)
  (if (not has-upper)
      (subseq sql start end)
      (let* ((len (- end start))
             (out (make-string len)))
        (dotimes (k len out)
          (let* ((ch (char sql (+ start k)))
                 (code (char-code ch)))
            (setf (char out k)
                  (cond ((and (>= code 65) (<= code 90)) (code-char (+ code 32)))
                        ((>= code 128) (char-downcase ch))
                        (t ch))))))))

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
            (return-from %scan-sql-string (values (subseq sql cstart i) (1+ i)))))
      (incf i))))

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
           (when (or (%ascii-upper-p code) (>= code 128))
             (setq has-upper t))
           (incf i)))))))

(defun %grow-token-vec (buf len)
  (let* ((ncap (* (length buf) 2))
         (nbuf (make-array ncap)))
    (replace nbuf buf :end1 len :end2 len)
    nbuf))

(defun tokenize-vec (sql)
  "Lex SQL into a fresh simple-vector of TOKEN structs terminated by a :eof token."
  (check-type sql string)
  (let* ((i 0)
         (n (length sql))
         (ptbl *punct-table*)
         (cap (max 16 (1+ (ash n -1))))
         (buf (make-array cap))
         (len 0))
    (macrolet ((emit (tok)
                 `(progn
                    (when (= len cap)
                      (setq buf (%grow-token-vec buf len)
                            cap (length buf)))
                    (setf (svref buf len) ,tok)
                    (incf len))))
      (loop while (< i n) do
        (let* ((c (char sql i))
               (code (char-code c)))
          (cond
            ;; Fast whitespace check (space=32, tab=9, nl=10, ff=12, cr=13)
            ((or (= code 32) (= code 9) (= code 10) (= code 13) (= code 12))
             (incf i))
            ;; Identifiers / keywords (most frequent token class)
            ((%ascii-ident-start-p code)
             (let ((start i)
                   (has-upper (or (%ascii-upper-p code) (>= code 128))))
               (incf i)
               (loop while (< i n) do
                 (let ((k (char-code (char sql i))))
                   (if (%ascii-ident-char-p k)
                       (progn
                         (when (or (%ascii-upper-p k) (>= k 128))
                           (setq has-upper t))
                         (incf i))
                       (return))))
               (if (and (= (- i start) 1)
                        (or (= code 120) (= code 88))
                        (< i n)
                        (char= (char sql i) #\'))
                   ;; blob literal X'deadbeef'
                   (multiple-value-bind (s next) (%scan-sql-string sql i n)
                     (setq i next)
                     (emit (make-token :blob (hex-to-bytes s) i)))
                   (emit (make-token :ident (%downcase-slice sql start i has-upper) i)))))
            ;; Numbers (fast fixnum accumulator for <=15-digit integers)
            ((or (%ascii-digit-p code)
                 (and (= code 46) (< (1+ i) n) (%ascii-digit-p (char-code (char sql (1+ i))))))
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
                       (emit (make-token :int (parse-integer (subseq sql hs i) :radix 16) i))))
                   (let ((is-float nil)
                         (acc 0)
                         (ndig 0))
                     (loop while (< i n) do
                       (let ((k (char-code (char sql i))))
                         (if (%ascii-digit-p k)
                             (progn
                               (when (< ndig 15)
                                 (setq acc (+ (* acc 10) (- k 48))))
                               (incf ndig)
                               (incf i))
                             (return))))
                     (when (and (< i n) (char= (char sql i) #\.))
                       (setq is-float t)
                       (incf i)
                       (loop while (and (< i n) (%ascii-digit-p (char-code (char sql i)))) do (incf i)))
                     (when (and (< i n) (let ((ch (char sql i))) (or (char= ch #\e) (char= ch #\E))))
                       (let ((save i))
                         (incf i)
                         (when (and (< i n) (let ((ch (char sql i))) (or (char= ch #\+) (char= ch #\-))))
                           (incf i))
                         (if (and (< i n) (%ascii-digit-p (char-code (char sql i))))
                             (progn
                               (setq is-float t)
                               (loop while (and (< i n) (%ascii-digit-p (char-code (char sql i)))) do (incf i)))
                             (setq i save))))
                     (cond
                       (is-float
                        (let ((text (subseq sql start i)))
                          (emit (make-token
                                 :float
                                 (let ((*read-default-float-format* 'double-float))
                                   (handler-case (float (read-from-string text) 1.0d0)
                                     (error ()
                                       (error 'sql-syntax-error
                                              :message (format nil "malformed numeric literal ~A (at offset ~D)" text start)))))
                                 i))))
                       ((<= ndig 15)
                        (emit (make-token :int acc i)))
                       (t
                        (emit (make-token :int (parse-integer (subseq sql start i)) i))))))))
            ;; Single-quoted string
            ((= code 39)
             (multiple-value-bind (s next) (%scan-sql-string sql i n)
               (setq i next)
               (emit (make-token :str s i))))
            ;; Quoted identifiers
            ((= code 34)
             (multiple-value-bind (s next) (%scan-delimited-ident sql i n #\" t)
               (setq i next)
               (emit (make-token :qident s i))))
            ((= code 96)
             (multiple-value-bind (s next) (%scan-delimited-ident sql i n #\` t)
               (setq i next)
               (emit (make-token :qident s i))))
            ((= code 91)
             (multiple-value-bind (s next) (%scan-delimited-ident sql i n #\] nil)
               (setq i next)
               (emit (make-token :qident s i))))
            ;; Parameters
            ((= code 63)
             (incf i)
             (emit (make-token :param nil i)))
            ((and (= code 36) (< (1+ i) n) (%ascii-digit-p (char-code (char sql (1+ i)))))
             (let ((acc 0)
                   (ndig 0))
               (incf i)
               (let ((ds i))
                 (loop while (< i n) do
                   (let ((k (char-code (char sql i))))
                     (if (%ascii-digit-p k)
                         (progn
                           (when (< ndig 15) (setq acc (+ (* acc 10) (- k 48))))
                           (incf ndig)
                           (incf i))
                         (return))))
                 (emit (make-token :param (if (<= ndig 15) acc (parse-integer (subseq sql ds i))) i)))))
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
             (let ((c1 (if (< (1+ i) n) (char sql (1+ i)) nil))
                   (two nil))
               (when c1
                 (cond
                   ((and (= code 124) (char= c1 #\|)) (setq two "||"))
                   ((and (= code 60)  (char= c1 #\=)) (setq two "<="))
                   ((and (= code 62)  (char= c1 #\=)) (setq two ">="))
                   ((and (= code 60)  (char= c1 #\>)) (setq two "<>"))
                   ((and (= code 33)  (char= c1 #\=)) (setq two "!="))
                   ((and (= code 61)  (char= c1 #\=)) (setq two "="))
                   ((and (= code 60)  (char= c1 #\<)) (setq two "<<"))
                   ((and (= code 62)  (char= c1 #\>)) (setq two ">>"))
                   ((and (= code 45)  (char= c1 #\>))
                    (if (and (< (+ i 2) n) (char= (char sql (+ i 2)) #\>))
                        (progn
                          (incf i 3)
                          (emit (make-token :punct "->>" i))
                          (setq two :emitted3))
                        (setq two "->")))))
               (cond
                 ((eq two :emitted3) nil)
                 (two
                  (incf i 2)
                  (emit (make-token :punct two i)))
                 ((and (< code 128) (aref ptbl code))
                  (incf i)
                  (emit (make-token :punct (aref ptbl code) i)))
                 (t
                  (error 'sql-syntax-error
                         :message (format nil "unexpected character ~S (at offset ~D)" c i)))))))))
      (emit (make-token :eof nil n))
      (if (= len cap)
          buf
          (subseq buf 0 len)))))

(defun tokenize (sql)
  "Lex SQL into a list of TOKEN structs terminated by a :eof token."
  (let* ((vec (tokenize-vec sql))
         (out nil))
    (do ((k (1- (length vec)) (1- k)))
        ((< k 0) out)
      (push (aref vec k) out))))
