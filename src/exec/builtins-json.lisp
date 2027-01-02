(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; JSON_EXTRACT() -- strict RFC 8259 parser + SQLite JSON path evaluator
;;;; ---------------------------------------------------------------------------
;;;
;;; SQLite behaviours deliberately reproduced here:
;;;  * The WHOLE document is parsed once and strictly.  Any RFC 8259 violation
;;;    anywhere raises "malformed JSON" -- an error, never NULL -- even when the
;;;    requested path would never reach the offending text.
;;;  * Numbers are strict: '01', '+1', '.5', '1.', 'Infinity'/'NaN' are errors.
;;;    Strings forbid raw control characters below 0x20 and combine \uD83D\uDE00
;;;    surrogate pairs into one character.
;;;  * A JSON integer that fits in 64 bits stays an exact SQL INTEGER (never a
;;;    float round-trip); one that does not fit degrades to REAL, as SQLite does.
;;;    JSON floats/exponents become REAL.  true -> INTEGER 1, false -> INTEGER 0,
;;;    JSON null -> NULL, and a well-formed path that misses -> NULL.
;;;  * An object/array result is the ORIGINAL SOURCE SUBSTRING of that element,
;;;    so the input's internal whitespace and key order are preserved exactly;
;;;    SQLite never reformats nested values.
;;;  * Duplicate object keys: the FIRST match in document order wins (SQLite
;;;    jsonLookup semantics) -- see JP-STEP.
;;;  * A syntactically invalid path (not starting with '$', unterminated quoted
;;;    key, missing ']') raises a JSON path error, distinct from a miss.
;;;  * JSON_EXTRACT(X, P1, P2, ...) with two or more paths returns ONE TEXT
;;;    value -- a JSON array of the per-path results in argument order, each
;;;    element rendered as JSON with a missing path rendered as null.  A single
;;;    path keeps the typed scalar result above.

(defstruct jnode
  (kind :null)     ; :object :array :string :int :real :true :false :null
  val              ; :string -> CL string, :int -> integer, :real -> double
  items            ; :object -> list of (KEY . NODE); :array -> list of NODE
  (start -1)       ; offsets of the value in the source text, or -1 when the
  (end -1))        ; node was synthesised (e.g. the '[#]' array length)

(defstruct jparse
  src pos len)

(defvar *json-pg-strict-unicode* nil
  "When non-NIL, reject \\u0000 (22P05) and lone surrogates (22P02) per PG JSON extraction.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(%pg-json-array->json-text
            %pg-to-json-typed
            %pg-json-populate-record-row
            %pg-json-populate-recordset-rows
            %pg-json-to-record-row
            %pg-json-to-recordset-rows
            %pg-json-each-rows
            %pg-json-array-elements-rows
            %pg-json-object-keys-rows)
          '#:asql.exec))

(defun jp-fail ()
  (if (postgres-dialect-p)
      (error 'sql-runtime-error :code "22P02"
             :message "invalid input syntax for type json")
      (error 'sql-runtime-error :message "malformed JSON")))

(defun jp-path-fail (path)
  (error 'sql-runtime-error
         :message (format nil "JSON path error near '~A'" path)))

(defun jp-skip-ws (p)
  (let ((s (jparse-src p))
        (n (jparse-len p))
        (i (jparse-pos p)))
    (do ()
        ((or (>= i n)
             (not (let ((c (char s i)))
                    (or (char= c #\Space) (char= c #\Tab)
                        (char= c #\Newline) (char= c #\Return)))))
         (setf (jparse-pos p) i))
      (incf i))))

(defun jp-expect (p text)
  "Consume the literal TEXT at the parse position, or fail."
  (let* ((s (jparse-src p))
         (i (jparse-pos p))
         (len (length text)))
    (when (or (> (+ i len) (jparse-len p))
              (not (string= s text :start1 i :end1 (+ i len))))
      (jp-fail))
    (setf (jparse-pos p) (+ i len))))

(defun jp-hex4 (s i n)
  "Read 4 hex digits of S at I -> (values CODE NEXT); fails when malformed."
  (when (> (+ i 4) n) (jp-fail))
  (let ((v 0))
    (dotimes (k 4)
      (let ((d (digit-char-p (char s (+ i k)) 16)))
        (when (null d) (jp-fail))
        (setq v (+ (* v 16) d))))
    (values v (+ i 4))))

(defun jp-hex4-opt (s i n)
  "4 hex digits at I as an integer, or NIL (no error signalled)."
  (when (<= (+ i 4) n)
    (let ((v 0))
      (dotimes (k 4 v)
        (let ((d (digit-char-p (char s (+ i k)) 16)))
          (when (null d) (return-from jp-hex4-opt nil))
          (setq v (+ (* v 16) d)))))))

(defun jp-peek-u (s i n)
  "When S at I starts a \\uXXXX escape, return (values CODE (+ I 6)); else NIL."
  (when (and (<= (+ i 6) n)
             (char= (char s i) #\\)
             (char= (char s (1+ i)) #\u))
    (let ((code (jp-hex4-opt s (+ i 2) n)))
      (when code (values code (+ i 6))))))

(defun jp-parse-string-raw (p)
  "Parse a JSON string at the parse position (which must hold a double quote).
Advances past the closing quote and returns the decoded TEXT."
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (i (jparse-pos p))
         (acc nil))
    (unless (and (< i n) (char= (char s i) #\")) (jp-fail))
    (incf i)
    (do ((done nil))
        (done)
      (when (>= i n) (jp-fail))
      (let ((c (char s i)))
        (cond
          ((char= c #\") (setq done t) (incf i))
          ((char= c #\\)
           (incf i)
           (when (>= i n) (jp-fail))
           (let ((e (char s i)))
             (incf i)
             (cond
               ((char= e #\") (push #\" acc))
               ((char= e #\\) (push #\\ acc))
               ((char= e #\/) (push #\/ acc))
               ((char= e #\b) (push (code-char 8) acc))
               ((char= e #\f) (push (code-char 12) acc))
               ((char= e #\n) (push #\Newline acc))
               ((char= e #\r) (push #\Return acc))
               ((char= e #\t) (push #\Tab acc))
               ((char= e #\u)
                (multiple-value-bind (code i2) (jp-hex4 s i n)
                  (setq i i2)
                  (cond
                    ((= code 0)
                     (when *json-pg-strict-unicode*
                       (error 'sql-runtime-error :code "22P05"
                              :message "unsupported Unicode escape sequence"))
                     (push (char-from-codepoint code) acc))
                    ((<= #xd800 code #xdbff)
                     (multiple-value-bind (low i3) (jp-peek-u s i n)
                       (if (and low (<= #xdc00 low #xdfff))
                           (progn
                             (setq i i3)
                             (push (char-from-codepoint
                                    (+ #x10000
                                       (ash (- code #xd800) 10)
                                       (- low #xdc00)))
                                   acc))
                           ;; lone high surrogate: PG rejects in strict unicode mode; SQLite substitutes U+FFFD
                           (if *json-pg-strict-unicode*
                               (jp-fail)
                               (push (char-from-codepoint #xfffd) acc)))))
                    ((<= #xdc00 code #xdfff)
                     (if *json-pg-strict-unicode*
                         (jp-fail)
                         (push (char-from-codepoint #xfffd) acc)))
                    (t (push (char-from-codepoint code) acc)))))
               (t (jp-fail)))))
          ((< (char-code c) #x20) (jp-fail))
          (t (push c acc) (incf i)))))
    (setf (jparse-pos p) i)
    (dt-chars-to-text (nreverse acc))))

(defun %jp-classify-float-range (text)
  "Classify validated JSON number TEXT when native float parsing fails.
Returns :ZERO (all-zero mantissa), :UNDERFLOW (negative effective exponent),
or :OVERFLOW (positive effective exponent)."
  (let* ((n (length text))
         (i 0)
         (has-nz nil)
         (seen-dot nil)
         (int-nz-pos 0)
         (frac-pos 0)
         (mant-exp 0))
    (when (and (< i n) (char= (char text i) #\-)) (incf i))
    (do ()
        ((or (>= i n)
             (let ((c (char text i))) (or (char= c #\e) (char= c #\E)))))
      (let ((c (char text i)))
        (cond
          ((char= c #\.) (setq seen-dot t))
          ((not seen-dot)
           (if has-nz
               (incf int-nz-pos)
               (when (char/= c #\0)
                 (setq has-nz t int-nz-pos 0))))
          (t
           (unless has-nz
             (incf frac-pos)
             (when (char/= c #\0)
               (setq has-nz t mant-exp (- frac-pos)))))))
      (incf i))
    (unless has-nz (return-from %jp-classify-float-range :zero))
    (when (> int-nz-pos 0) (setq mant-exp int-nz-pos))
    (let ((exp-val 0)
          (exp-neg nil))
      (when (< i n)
        (incf i)
        (when (< i n)
          (cond ((char= (char text i) #\-) (setq exp-neg t) (incf i))
                ((char= (char text i) #\+) (incf i))))
        (do () ((>= i n))
          (let ((d (digit-char-p (char text i))))
            (when d
              ;; Clamp magnitude to avoid bignum bloat on absurd exponents
              (setq exp-val (min 1000000 (+ (* exp-val 10) d)))))
          (incf i)))
      (let ((eff (+ mant-exp (if exp-neg (- exp-val) exp-val))))
        (if (< eff 0) :underflow :overflow)))))

(defun jp-text-to-double (text)
  "Convert a validated JSON number TEXT to a finite double.
Underflow (e.g. 1e-999, 1e-325) and zero mantissa (0e999) return 0.0d0;
true overflow (e.g. 1e999, 1e309) signals SQL-UNSUPPORTED-ERROR (0A000)."
  (let ((*read-default-float-format* 'double-float))
    (handler-case
        (let ((v (float (read-from-string text) 1.0d0)))
          (if (finite-double-p v)
              v
              (error 'sql-unsupported-error :code "0A000"
                     :message "non-finite JSON float is not supported on this runtime")))
      (asql-error (c) (error c))
      (error ()
        (if (member (%jp-classify-float-range text) '(:zero :underflow))
            0.0d0
            (error 'sql-unsupported-error :code "0A000"
                   :message "non-finite JSON float is not supported on this runtime"))))))

(defun jp-parse-number (p)
  "Parse a strict JSON number (no leading '+', no '01', no bare '.5'/'1.')."
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (i (jparse-pos p))
         (k i)
         (isfloat nil))
    (when (and (< k n) (char= (char s k) #\-)) (incf k))
    (when (>= k n) (jp-fail))
    (cond
      ((char= (char s k) #\0) (incf k))
      ((and (>= (char-code (char s k)) 49) (<= (char-code (char s k)) 57))
       (incf k)
       (do () ((or (>= k n) (null (digit-char-p (char s k))))) (incf k)))
      (t (jp-fail)))
    (when (and (< k n) (char= (char s k) #\.))
      (setq isfloat t)
      (incf k)
      (let ((ds k))
        (do () ((or (>= k n) (null (digit-char-p (char s k))))) (incf k))
        (when (= k ds) (jp-fail))))
    (when (and (< k n) (let ((c (char s k))) (or (char= c #\e) (char= c #\E))))
      (setq isfloat t)
      (incf k)
      (when (and (< k n) (let ((c (char s k))) (or (char= c #\+) (char= c #\-))))
        (incf k))
      (let ((ds k))
        (do () ((or (>= k n) (null (digit-char-p (char s k))))) (incf k))
        (when (= k ds) (jp-fail))))
    (setf (jparse-pos p) k)
    (let ((text (subseq s i k)))
      (if isfloat
          (if (postgres-dialect-p)
              (handler-case
                  (make-jnode :kind :real :val (jp-text-to-double text) :start i :end k)
                (sql-unsupported-error ()
                  ;; PG json validates syntax and preserves oversized exponents as text
                  (make-jnode :kind :raw-num :val text :start i :end k)))
              (make-jnode :kind :real :val (jp-text-to-double text) :start i :end k))
          (let ((v (handler-case (parse-integer text)
                     (error () (jp-fail)))))
            ;; integers that do not fit an SQLite 64-bit INTEGER become REAL
            (if (or (> v 9223372036854775807) (< v -9223372036854775808))
                (make-jnode :kind :real :val (float v 1.0d0) :start i :end k)
                (make-jnode :kind :int :val v :start i :end k)))))))

(defun jp-parse-value (p depth)
  "Parse one JSON value.  DEPTH is capped so pathological nesting is a clean
malformed-JSON error instead of exhausting the stack."
  (when (> depth 500) (jp-fail))
  (jp-skip-ws p)
  (let* ((i (jparse-pos p))
         (n (jparse-len p)))
    (when (>= i n) (jp-fail))
    (let ((c (char (jparse-src p) i)))
      (cond
        ((char= c #\{) (jp-parse-object p depth))
        ((char= c #\[) (jp-parse-array p depth))
        ((char= c #\")
         (let ((txt (jp-parse-string-raw p)))
           (make-jnode :kind :string :val txt :start i :end (jparse-pos p))))
        ((char= c #\t) (jp-expect p "true")
         (make-jnode :kind :true :start i :end (+ i 4)))
        ((char= c #\f) (jp-expect p "false")
         (make-jnode :kind :false :start i :end (+ i 5)))
        ((char= c #\n) (jp-expect p "null")
         (make-jnode :kind :null :start i :end (+ i 4)))
        (t (jp-parse-number p))))))

(defun jp-parse-object (p depth)
  "Parse a JSON object; keys must be double-quoted strings, no trailing comma."
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (start (jparse-pos p))
         (items nil))
    (setf (jparse-pos p) (1+ start))
    (jp-skip-ws p)
    (if (and (< (jparse-pos p) n) (char= (char s (jparse-pos p)) #\}))
        (incf (jparse-pos p))
        (do ((done nil))
            (done)
          (jp-skip-ws p)
          (let ((key (jp-parse-string-raw p)))
            (jp-skip-ws p)
            (unless (and (< (jparse-pos p) n)
                         (char= (char s (jparse-pos p)) #\:))
              (jp-fail))
            (incf (jparse-pos p))
            (let ((val (jp-parse-value p (1+ depth))))
              (push (cons key val) items))
            (jp-skip-ws p)
            (cond
              ((>= (jparse-pos p) n) (jp-fail))
              ((char= (char s (jparse-pos p)) #\,) (incf (jparse-pos p)))
              ((char= (char s (jparse-pos p)) #\})
               (incf (jparse-pos p))
               (setq done t))
              (t (jp-fail))))))
    (make-jnode :kind :object :items (nreverse items)
                :start start :end (jparse-pos p))))

(defun jp-parse-array (p depth)
  "Parse a JSON array; no trailing comma."
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (start (jparse-pos p))
         (items nil))
    (setf (jparse-pos p) (1+ start))
    (jp-skip-ws p)
    (if (and (< (jparse-pos p) n) (char= (char s (jparse-pos p)) #\]))
        (incf (jparse-pos p))
        (do ((done nil))
            (done)
          (let ((val (jp-parse-value p (1+ depth))))
            (push val items))
          (jp-skip-ws p)
          (cond
            ((>= (jparse-pos p) n) (jp-fail))
            ((char= (char s (jparse-pos p)) #\,) (incf (jparse-pos p)))
            ((char= (char s (jparse-pos p)) #\])
             (incf (jparse-pos p))
             (setq done t))
            (t (jp-fail)))))
    (make-jnode :kind :array :items (nreverse items)
                :start start :end (jparse-pos p))))

(defun json-parse-document (text)
  "Parse TEXT as a complete RFC 8259 JSON document.  Trailing non-whitespace
text, an empty document and any violation signal a malformed-JSON error."
  (let ((p (make-jparse :src text :pos 0 :len (length text))))
    (let ((node (jp-parse-value p 0)))
      (jp-skip-ws p)
      (unless (= (jparse-pos p) (jparse-len p)) (jp-fail))
      node)))

;;; --- path parsing and evaluation -------------------------------------------

(defun jp-parse-path (text)
  "Parse a SQLite JSON path into steps: (:key . STRING), (:index . N),
(:last . N) for '[#-N]' and (:count) for '[#]'.  A malformed path raises."
  (let* ((n (length text))
         (i 0)
         (steps nil))
    (unless (and (> n 0) (char= (char text 0) #\$))
      (jp-path-fail text))
    (incf i)
    (do ()
        ((>= i n) (nreverse steps))
      (let ((c (char text i)))
        (cond
          ((char= c #\.)
           (incf i)
           (if (and (< i n) (char= (char text i) #\"))
               ;; quoted key with \ and \" escapes
               (let ((acc nil)
                     (done nil))
                 (incf i)
                 (do () (done)
                   (when (>= i n) (jp-path-fail text))
                   (let ((cc (char text i)))
                     (cond
                       ((char= cc #\\)
                        (incf i)
                        (when (>= i n) (jp-path-fail text))
                        (push (char text i) acc)
                        (incf i))
                       ((char= cc #\") (incf i) (setq done t))
                       (t (push cc acc) (incf i)))))
                 (push (cons :key (dt-chars-to-text (nreverse acc))) steps))
               ;; bare key: everything up to the next '.' or '['
               (let ((st i))
                 (do () ((or (>= i n)
                             (char= (char text i) #\.)
                             (char= (char text i) #\[)))
                   (incf i))
                 (when (= i st) (jp-path-fail text))
                 (push (cons :key (subseq text st i)) steps))))
          ((char= c #\[)
           (incf i)
           (when (>= i n) (jp-path-fail text))
           (if (char= (char text i) #\#)
               (progn
                 (incf i)
                 (cond
                   ((and (< i n) (char= (char text i) #\-))
                    (incf i)
                    (let ((st i))
                      (do () ((or (>= i n) (null (digit-char-p (char text i)))))
                        (incf i))
                      (when (= i st) (jp-path-fail text))
                      (let ((k (parse-integer text :start st :end i)))
                        (unless (and (< i n) (char= (char text i) #\]))
                          (jp-path-fail text))
                        (incf i)
                        (push (cons :last k) steps))))
                   (t
                    (unless (and (< i n) (char= (char text i) #\]))
                      (jp-path-fail text))
                    (incf i)
                    (push (cons :count nil) steps))))
               (let* ((st i)
                      (ds (cond ((< i n) (if (or (char= (char text i) #\-)
                                                 (char= (char text i) #\+))
                                             (1+ i)
                                             i))
                                (t i))))
                 (let ((k2 ds))
                   (do () ((or (>= k2 n) (null (digit-char-p (char text k2)))))
                     (incf k2))
                   (when (= k2 ds) (jp-path-fail text))
                   (let ((idx (parse-integer text :start st :end k2)))
                     (unless (and (< k2 n) (char= (char text k2) #\]))
                       (jp-path-fail text))
                     (setq i (1+ k2))
                     (push (cons :index idx) steps))))))
          (t (jp-path-fail text)))))))

(defun jp-step (node step)
  "Follow one path STEP from NODE, returning the target node or NIL when the
path misses (wrong container type, missing key, out-of-range index)."
  (cond
    ((eq (car step) :key)
     ;; duplicate keys: the FIRST match in document order wins
     (when (eq (jnode-kind node) :object)
       (dolist (kv (jnode-items node) nil)
         (when (string= (car kv) (cdr step))
           (return-from jp-step (cdr kv))))))
    ((eq (car step) :index)
     (when (eq (jnode-kind node) :array)
       (let ((k (cdr step)))
         (when (>= k 0) (nth k (jnode-items node))))))
    ((eq (car step) :last)
     (when (eq (jnode-kind node) :array)
       (let* ((items (jnode-items node))
              (k (- (length items) (cdr step))))
         (when (>= k 0) (nth k items)))))
    ((eq (car step) :count)
     (when (eq (jnode-kind node) :array)
       (make-jnode :kind :int :val (length (jnode-items node)))))
    (t nil)))

(defun jp-eval-path (root steps)
  "Evaluate STEPS against ROOT, returning the target node or NIL when missing."
  (let ((cur root))
    (dolist (st steps cur)
      (setq cur (jp-step cur st))
      (when (null cur) (return-from jp-eval-path nil)))))

(defun %json-decode-jsonb-opt (v)
  "When V is a BLOB and JSONB-BLOB->JNODE is loaded, try decoding V as JSONB.
Returns (values JNODE T) on valid JSONB, or (values NIL NIL) otherwise.
Propagates SQL-UNSUPPORTED-ERROR (e.g. non-finite float overflow)."
  (when (and (sql-blob-p v) (fboundp 'jsonb-blob->jnode))
    (handler-case (values (funcall 'jsonb-blob->jnode v) t)
      (sql-runtime-error () (values nil nil)))))

(defun %json-decode-doc-arg (v)
  "Decode a SQL document argument into (values JNODE SRC-OR-NIL).
Valid JSONB blobs decode directly with SRC = NIL; otherwise parses strict
RFC 8259 JSON text and returns (values NODE TEXT)."
  (multiple-value-bind (node ok) (%json-decode-jsonb-opt v)
    (if ok
        (values node nil)
        (let ((src (if (sql-blob-p v)
                       (handler-case (utf8-to-string v)
                         (error () (jp-fail)))
                       (sql-to-text v))))
          (values (json-parse-document src) src)))))

(defun jp-node->sql (node src)
  "Typed single-path SQL value for NODE, per SQLite json_extract typing."
  (case (jnode-kind node)
    (:string (jnode-val node))
    (:int (jnode-val node))
    (:real (jnode-val node))
    (:true 1)
    (:false 0)
    (:null +sql-null+)
    (:object (if (and src (>= (jnode-start node) 0))
                 (subseq src (jnode-start node) (jnode-end node))
                 (%json-render node)))
    (:array (if (and src (>= (jnode-start node) 0))
                (subseq src (jnode-start node) (jnode-end node))
                (%json-render node)))
    (t +sql-null+)))

(defun jp-node->json-text (node src)
  "JSON text for the multi-path array result: the ORIGINAL source substring
(SQLite does not reformat), or canonical JSON when decoded from JSONB / '[#]'."
  (if (and src (>= (jnode-start node) 0))
      (subseq src (jnode-start node) (jnode-end node))
      (%json-render node)))

(defun fn-json-extract (args)
  "JSON_EXTRACT(json [, path ...]) -> typed value (one path) or a JSON array
TEXT (two or more paths).  Malformed JSON and malformed paths are errors; NULL
arguments propagate to NULL before any parsing."
  (require-min-args "json_extract" args 2)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (multiple-value-bind (root src) (%json-decode-doc-arg (first args))
            (let ((paths (rest args)))
              ;; Path arguments are coerced to TEXT with the repo's SQLite
              ;; coercion helper; a non-TEXT path therefore fails the '$'-prefix
              ;; check and raises a JSON path error, exactly as SQLite does.
              (if (= (length paths) 1)
                  (let ((node (jp-eval-path root (jp-parse-path (sql-to-text (first paths))))))
                    (if node (jp-node->sql node src) +sql-null+))
                  (let ((parts nil))
                    (dolist (p paths)
                      (let ((node (jp-eval-path root (jp-parse-path (sql-to-text p)))))
                        (push (if node (jp-node->json-text node src) "null") parts)))
                    (let ((out "["))
                      (do ((l (nreverse parts) (cdr l))
                           (firstp t))
                          ((null l) (concatenate 'string out "]"))
                        (unless firstp (setq out (concatenate 'string out ",")))
                        (setq out (concatenate 'string out (car l))
                              firstp nil)))))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "json_extract(): ~A" e))))))


;;;; ---------------------------------------------------------------------------
;;;; Full SQLite 3.53.1 JSON suite (P1-JSON-RTRIM)
;;;; ---------------------------------------------------------------------------

(defun %json-write-string (s out)
  (write-char #\" out)
  (dotimes (i (length s))
    (let* ((ch (char s i))
           (code (char-code ch)))
      (cond
        ((char= ch #\") (write-string "\\\"" out))
        ((char= ch #\\) (write-string "\\\\" out))
        ((= code 8) (write-string "\\b" out))
        ((= code 12) (write-string "\\f" out))
        ((char= ch #\Newline) (write-string "\\n" out))
        ((char= ch #\Return) (write-string "\\r" out))
        ((char= ch #\Tab) (write-string "\\t" out))
        ((< code #x20) (format out "\\u~4,'0x" code))
        (t (write-char ch out)))))
  (write-char #\" out))

(defun %json-write-node (node out &optional indent depth)
  (let ((d (or depth 0)))
    (case (jnode-kind node)
      (:null (write-string "null" out))
      (:true (write-string "true" out))
      (:false (write-string "false" out))
      (:int (format out "~D" (jnode-val node)))
      (:real (write-string (format-sql-float (jnode-val node)) out))
      (:raw-num (write-string (jnode-val node) out))
      (:string (%json-write-string (jnode-val node) out))
      (:array
       (let ((items (jnode-items node)))
         (if (null items)
             (write-string "[]" out)
             (progn
               (write-char #\[ out)
               (when indent (write-char #\Newline out))
               (let ((firstp t))
                 (dolist (it items)
                   (unless firstp
                     (write-char #\, out)
                     (when indent (write-char #\Newline out)))
                   (setq firstp nil)
                   (when indent
                     (dotimes (k (1+ d)) (write-string indent out)))
                   (%json-write-node it out indent (1+ d))))
               (when indent
                 (write-char #\Newline out)
                 (dotimes (k d) (write-string indent out)))
               (write-char #\] out)))))
      (:object
       (let ((items (jnode-items node)))
         (if (null items)
             (write-string "{}" out)
             (progn
               (write-char #\{ out)
               (when indent (write-char #\Newline out))
               (let ((firstp t))
                 (dolist (kv items)
                   (unless firstp
                     (write-char #\, out)
                     (when indent (write-char #\Newline out)))
                   (setq firstp nil)
                   (when indent
                     (dotimes (k (1+ d)) (write-string indent out)))
                   (%json-write-string (car kv) out)
                   (write-string (if indent ": " ":") out)
                   (%json-write-node (cdr kv) out indent (1+ d))))
               (when indent
                 (write-char #\Newline out)
                 (dotimes (k d) (write-string indent out)))
               (write-char #\} out))))))))

(defun %json-render (node &optional indent)
  (with-output-to-string (out)
    (%json-write-node node out indent 0)))

(defun %sql->jnode (v)
  (cond
    ((sql-null-p v) (make-jnode :kind :null))
    ((integerp v) (make-jnode :kind :int :val v))
    ((floatp v)
     (if (finite-double-p v)
         (make-jnode :kind :real :val v)
         (make-jnode :kind :null)))
    ((sql-blob-p v)
     (multiple-value-bind (node ok) (%json-decode-jsonb-opt v)
       (if ok
           node
           (error 'sql-runtime-error :message "JSON cannot hold BLOB values"))))
    (t (make-jnode :kind :string :val (sql-to-text v)))))

(defun %jnode-type-name (node)
  (case (jnode-kind node)
    (:object "object")
    (:array "array")
    (:string "text")
    (:int "integer")
    (:real "real")
    (:raw-num "real")
    (:true "true")
    (:false "false")
    (:null "null")
    (t "null")))

(defun fn-json (args)
  (require-exact-args "json" args 1)
  (if (sql-null-p (first args))
      +sql-null+
      (%json-render (%json-decode-doc-arg (first args)))))

(defun %json-valid-rfc8259-p (arg)
  "True when ARG is valid RFC 8259 JSON text (and not a valid JSONB blob,
matching SQLite 3.53.1 json_valid(x, 1)).  Propagates SQL-UNSUPPORTED-ERROR."
  (when (nth-value 1 (%json-decode-jsonb-opt arg))
    (return-from %json-valid-rfc8259-p nil))
  (handler-case
      (let ((src (if (sql-blob-p arg)
                     (utf8-to-string arg)
                     (sql-to-text arg))))
        (json-parse-document src)
        t)
    (sql-unsupported-error (c) (error c))
    (error () nil)))

(defun %json-valid-jsonb-superficial-p (arg)
  "Superficial SQLite 3.53.1 JSONB check (flag 0x04): verifies ARG is a
non-empty BLOB with valid top-level element type (0..12), exact encoded
payload length, and zero-length payload for null/true/false (0..2).
Does NOT recurse into container children (flag 0x08 does)."
  (when (not (sql-blob-p arg))
    (return-from %json-valid-jsonb-superficial-p nil))
  (let ((len (length arg)))
    (when (= len 0)
      (return-from %json-valid-jsonb-superficial-p nil))
    (let* ((hdr (aref arg 0))
           (etype (logand hdr #x0f))
           (sz-code (ash hdr -4)))
      (when (> etype 12)
        (return-from %json-valid-jsonb-superficial-p nil))
      (let ((hdr-len 1)
            (payload-len 0))
        (cond
          ((<= sz-code 11)
           (setq hdr-len 1 payload-len sz-code))
          ((= sz-code 12)
           (when (< len 2) (return-from %json-valid-jsonb-superficial-p nil))
           (setq hdr-len 2 payload-len (aref arg 1)))
          ((= sz-code 13)
           (when (< len 3) (return-from %json-valid-jsonb-superficial-p nil))
           (setq hdr-len 3 payload-len (u16be-ref arg 1)))
          ((= sz-code 14)
           (when (< len 5) (return-from %json-valid-jsonb-superficial-p nil))
           (setq hdr-len 5 payload-len (u32be-ref arg 1)))
          (t
           (when (< len 9) (return-from %json-valid-jsonb-superficial-p nil))
           (setq hdr-len 9
                 payload-len (logior (ash (u32be-ref arg 1) 32)
                                     (u32be-ref arg 5)))))
        (and (= (+ hdr-len payload-len) len)
             (or (> etype 2) (= payload-len 0)))))))

(defun fn-json-valid (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (wrong-arg-count "json_valid"))
    (if (or (sql-null-p (first args))
            (and (= n 2) (sql-null-p (second args))))
        +sql-null+
        (let* ((arg (first args))
               (flags (if (= n 2) (sql-to-integer (second args)) 1)))
          (when (or (< flags 1) (> flags 15))
            (error 'sql-runtime-error :code "22023"
                   :message "FLAGS parameter to json_valid() must be between 1 and 15"))
          (when (and (logtest flags 12) (not (fboundp 'jsonb-blob->jnode)))
            (error 'sql-unsupported-error :code "0A000"
                   :message "json_valid() JSONB flags require JSONB support"))
          (let ((ok (or (and (logtest flags 4)
                             (%json-valid-jsonb-superficial-p arg))
                        (and (logtest flags 8)
                             (nth-value 1 (%json-decode-jsonb-opt arg)))
                        (and (logtest flags 1)
                             (%json-valid-rfc8259-p arg)))))
            (cond (ok 1)
                  ((logtest flags 2)
                   (error 'sql-unsupported-error :code "0A000"
                          :message "json_valid() JSON5 flag (0x02) is not supported"))
                  (t 0)))))))

(defun fn-json-error-position (args)
  (require-exact-args "json_error_position" args 1)
  (let ((arg (first args)))
    (cond
      ((sql-null-p arg) +sql-null+)
      ((nth-value 1 (%json-decode-jsonb-opt arg)) 0)
      (t
       (let* ((s (if (sql-blob-p arg)
                     (handler-case (utf8-to-string arg)
                       (error () (return-from fn-json-error-position 1)))
                     (sql-to-text arg)))
              (p (make-jparse :src s :pos 0 :len (length s))))
         (jp-skip-ws p)
         (when (>= (jparse-pos p) (jparse-len p))
           (return-from fn-json-error-position 1))
         (handler-case
             (progn
               (jp-parse-value p 0)
               (jp-skip-ws p)
               (if (< (jparse-pos p) (jparse-len p))
                   (1+ (jparse-pos p))
                   0))
           (sql-unsupported-error (c) (error c))
           (error () (1+ (min (jparse-pos p) (length s))))))))))

(defun fn-json-quote (args)
  (require-exact-args "json_quote" args 1)
  (%json-render (%sql->jnode (first args))))

(defun fn-json-array (args)
  (let ((items nil))
    (dolist (a args) (push (%sql->jnode a) items))
    (%json-render (make-jnode :kind :array :items (nreverse items)))))

(defun %json-pg-array-fail (orig)
  (error 'sql-runtime-error :code "22P02"
         :message (format nil "malformed array literal: \"~A\"" orig)))

(defun %json-pg-parse-int-token (s start end orig)
  (when (>= start end) (%json-pg-array-fail orig))
  (let ((i start))
    (when (or (char= (char s i) #\-) (char= (char s i) #\+))
      (incf i))
    (when (>= i end) (%json-pg-array-fail orig))
    (loop for k from i below end do
      (unless (digit-char-p (char s k))
        (%json-pg-array-fail orig)))
    (handler-case (parse-integer s :start start :end end)
      (error () (%json-pg-array-fail orig)))))

(defun %json-pg-parse-array-dims (s orig)
  "Consume optional `[lb:ub]' / `[ub]' dimension prefixes followed by `='.
Returns (values expected-dims start-pos)."
  (let ((n (length s))
        (i 0)
        (dims nil))
    (loop while (and (< i n) (char= (char s i) #\[)) do
      (let ((close (position #\] s :start (1+ i))))
        (unless close (%json-pg-array-fail orig))
        (let* ((colon (position #\: s :start (1+ i) :end close))
               (lb (if colon (%json-pg-parse-int-token s (1+ i) colon orig) 1))
               (ub (if colon
                       (%json-pg-parse-int-token s (1+ colon) close orig)
                       (%json-pg-parse-int-token s (1+ i) close orig))))
          (when (< ub lb)
            (error 'sql-runtime-error :code "2202E"
                   :message "upper bound cannot be less than lower bound"))
          (push (1+ (- ub lb)) dims)
          (setq i (1+ close)))))
    (when dims
      (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
      (unless (and (< i n) (char= (char s i) #\=))
        (%json-pg-array-fail orig))
      (incf i)
      (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i)))
    (values (nreverse dims) i)))

(defun %json-pg-parse-array-scalar (s pos n orig)
  "Parse one scalar element inside a PG array literal starting at POS.
Returns (values val next-pos)."
  (when (>= pos n) (%json-pg-array-fail orig))
  (if (char= (char s pos) #\")
      (let ((i (1+ pos))
            (acc nil)
            (closed nil))
        (loop while (< i n) do
          (let ((ch (char s i)))
            (cond
              ((and (char= ch #\\) (< (1+ i) n))
               (push (char s (1+ i)) acc)
               (incf i 2))
              ((char= ch #\\) (%json-pg-array-fail orig))
              ((char= ch #\")
               (incf i)
               (setq closed t)
               (return))
              (t
               (push ch acc)
               (incf i)))))
        (unless closed (%json-pg-array-fail orig))
        (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
        (unless (and (< i n) (or (char= (char s i) #\,) (char= (char s i) #\})))
          (%json-pg-array-fail orig))
        (values (dt-chars-to-text (nreverse acc)) i))
      (let ((i pos)
            (acc nil)
            (saw-escape nil))
        (loop while (and (< i n)
                         (let ((ch (char s i)))
                           (and (char/= ch #\,) (char/= ch #\}))))
              do
                (let ((ch (char s i)))
                  (cond
                    ((and (char= ch #\\) (< (1+ i) n))
                     (setq saw-escape t)
                     (push (char s (1+ i)) acc)
                     (incf i 2))
                    ((char= ch #\\) (%json-pg-array-fail orig))
                    ((or (char= ch #\") (char= ch #\{))
                     (%json-pg-array-fail orig))
                    (t
                     (push ch acc)
                     (incf i)))))
        (let ((raw (pg-trim-ws (dt-chars-to-text (nreverse acc)))))
          (when (= (length raw) 0) (%json-pg-array-fail orig))
          (values (if (and (not saw-escape) (string-equal raw "NULL"))
                      +sql-null+
                      raw)
                  i)))))

(defun %json-pg-parse-array-brace (s pos n orig depth)
  "Parse `{...}' at POS. Returns (values tree next-pos) where tree is
(:empty), (:scalars list), or (:nested list-of-trees)."
  (when (> depth 64) (%json-pg-array-fail orig))
  (unless (and (< pos n) (char= (char s pos) #\{))
    (%json-pg-array-fail orig))
  (let ((i (1+ pos)))
    (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
    (when (and (< i n) (char= (char s i) #\}))
      (return-from %json-pg-parse-array-brace (values (list :empty) (1+ i))))
    (when (>= i n) (%json-pg-array-fail orig))
    (if (char= (char s i) #\{)
        (let ((children nil))
          (loop
            (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
            (multiple-value-bind (child next)
                (%json-pg-parse-array-brace s i n orig (1+ depth))
              (push child children)
              (setq i next))
            (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
            (cond
              ((>= i n) (%json-pg-array-fail orig))
              ((char= (char s i) #\,) (incf i))
              ((char= (char s i) #\})
               (return-from %json-pg-parse-array-brace
                 (values (list :nested (nreverse children)) (1+ i))))
              (t (%json-pg-array-fail orig)))))
        (let ((elems nil))
          (loop
            (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
            (multiple-value-bind (val next)
                (%json-pg-parse-array-scalar s i n orig)
              (push val elems)
              (setq i next))
            (cond
              ((>= i n) (%json-pg-array-fail orig))
              ((char= (char s i) #\,) (incf i))
              ((char= (char s i) #\})
               (return-from %json-pg-parse-array-brace
                 (values (list :scalars (nreverse elems)) (1+ i))))
              (t (%json-pg-array-fail orig))))))))

(defun %json-pg-array-shape (tree orig)
  "Validate uniform rectangular shape of parsed array TREE.
Returns (values ndim dims flat-items). Empty trees collapse to (values 0 nil nil)."
  (case (first tree)
    (:empty (values 0 nil nil))
    (:scalars
     (let ((items (second tree)))
       (values 1 (list (length items)) items)))
    (:nested
     (let* ((children (second tree))
            (first-shape (multiple-value-list (%json-pg-array-shape (first children) orig)))
            (c-ndim (first first-shape))
            (c-dims (second first-shape)))
       (if (= c-ndim 0)
           (progn
             (dolist (ch (rest children))
               (multiple-value-bind (nd ds fl) (%json-pg-array-shape ch orig)
                 (declare (ignore ds fl))
                 (when (/= nd 0) (%json-pg-array-fail orig))))
             (values 0 nil nil))
           (let ((flat nil))
             (dolist (ch children)
               (multiple-value-bind (nd ds fl) (%json-pg-array-shape ch orig)
                 (unless (and (= nd c-ndim) (equal ds c-dims))
                   (%json-pg-array-fail orig))
                 (dolist (x fl) (push x flat))))
             (values (1+ c-ndim) (cons (length children) c-dims) (nreverse flat))))))
    (t (%json-pg-array-fail orig))))

(defun %json-parse-pg-text-array (val)
  "Parse PostgreSQL text[] literal VAL. Returns (values ndim dims flat-items)."
  (unless (stringp val)
    (error 'sql-runtime-error :code "42883"
           :message "function json_object expects text[] arguments"))
  (let* ((orig val)
         (trimmed (pg-trim-ws orig))
         (n (length trimmed)))
    (multiple-value-bind (expected-dims start) (%json-pg-parse-array-dims trimmed orig)
      (multiple-value-bind (tree next)
          (%json-pg-parse-array-brace trimmed start n orig 0)
        (unless (= next n) (%json-pg-array-fail orig))
        (multiple-value-bind (ndim dims flat) (%json-pg-array-shape tree orig)
          (when (and expected-dims (not (equal expected-dims dims)))
            (%json-pg-array-fail orig))
          (values ndim dims flat))))))

(defun %json-pg-render-object-pairs (pairs)
  "Render (key . val) PAIRS using PostgreSQL json_object formatting:
{\"k\" : \"v\", \"k2\" : null}. Rejects NULL keys with SQLSTATE 22004."
  (with-output-to-string (out)
    (write-char #\{ out)
    (let ((firstp t))
      (dolist (kv pairs)
        (let ((k (car kv))
              (v (cdr kv)))
          (when (sql-null-p k)
            (error 'sql-runtime-error :code "22004"
                   :message "null value not allowed for object key"))
          (unless firstp (write-string ", " out))
          (setq firstp nil)
          (%json-write-string k out)
          (write-string " : " out)
          (if (sql-null-p v)
              (write-string "null" out)
              (%json-write-string v out)))))
    (write-char #\} out)))

(defun %fn-json-object-pg (args)
  (let ((n (length args)))
    (cond
      ((= n 0) "{}")
      ((= n 1)
       (when (sql-null-p (first args))
         (return-from %fn-json-object-pg +sql-null+))
       (multiple-value-bind (ndim dims flat) (%json-parse-pg-text-array (first args))
         (cond
           ((= ndim 0) "{}")
           ((= ndim 1)
            (when (oddp (length flat))
              (error 'sql-runtime-error :code "2202E"
                     :message "array must have even number of elements"))
            (let ((pairs nil)
                  (cur flat))
              (loop while cur do
                (push (cons (first cur) (second cur)) pairs)
                (setq cur (cddr cur)))
              (%json-pg-render-object-pairs (nreverse pairs))))
           ((= ndim 2)
            (unless (= (second dims) 2)
              (error 'sql-runtime-error :code "2202E"
                     :message "array must have two columns"))
            (let ((pairs nil)
                  (cur flat))
              (loop while cur do
                (push (cons (first cur) (second cur)) pairs)
                (setq cur (cddr cur)))
              (%json-pg-render-object-pairs (nreverse pairs))))
           (t
            (error 'sql-runtime-error :code "2202E"
                   :message "wrong number of array subscripts")))))
      ((= n 2)
       (when (or (sql-null-p (first args)) (sql-null-p (second args)))
         (return-from %fn-json-object-pg +sql-null+))
       (multiple-value-bind (ndim1 dims1 flat1) (%json-parse-pg-text-array (first args))
         (declare (ignore dims1))
         (multiple-value-bind (ndim2 dims2 flat2) (%json-parse-pg-text-array (second args))
           (declare (ignore dims2))
           (cond
             ((and (= ndim1 0) (= ndim2 0)) "{}")
             ((or (> ndim1 1) (> ndim2 1) (/= ndim1 ndim2))
              (error 'sql-runtime-error :code "2202E"
                     :message "wrong number of array subscripts"))
             ((/= (length flat1) (length flat2))
              (error 'sql-runtime-error :code "2202E"
                     :message "mismatched array dimensions"))
             (t
              (%json-pg-render-object-pairs
               (mapcar #'cons flat1 flat2)))))))
      (t
       (error 'sql-runtime-error :code "42883"
              :message "function json_object does not exist for given argument count")))))

(defun fn-json-object (args)
  (when (postgres-dialect-p)
    (return-from fn-json-object (%fn-json-object-pg args)))
  (when (oddp (length args))
    (error 'sql-runtime-error :code "42725"
           :message "json_object() requires an even number of arguments"))
  (let ((items nil) (cur args))
    (loop while cur do
      (let ((k (first cur))
            (v (second cur)))
        (when (sql-null-p k)
          (error 'sql-runtime-error :code "22004"
                 :message "json_object() labels must be TEXT"))
        (push (cons (sql-to-text k) (%sql->jnode v)) items)
        (setq cur (cddr cur))))
    (%json-render (make-jnode :kind :object :items (nreverse items)))))

(defun fn-json-type (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2)) (wrong-arg-count "json_type"))
    (if (builtin-null-arg-p args)
        +sql-null+
        (let ((root (%json-decode-doc-arg (first args))))
          (if (= n 1)
              (%jnode-type-name root)
              (let ((node (jp-eval-path root (jp-parse-path (sql-to-text (second args))))))
                (if node (%jnode-type-name node) +sql-null+)))))))

(defun fn-json-array-length (args)
  (let ((n (length args)))
    (if (postgres-dialect-p)
        (unless (= n 1)
          (error 'sql-runtime-error :code "42883"
                 :message "function json_array_length does not exist for given argument count"))
        (unless (or (= n 1) (= n 2)) (wrong-arg-count "json_array_length")))
    (if (builtin-null-arg-p args)
        +sql-null+
        (progn
          (when (and (postgres-dialect-p) (not (stringp (first args))))
            (error 'sql-runtime-error :code "42883"
                   :message "function json_array_length does not exist for given argument type"))
          (let* ((root (%json-decode-doc-arg (first args)))
                 (node (if (= n 1) root
                           (jp-eval-path root (jp-parse-path (sql-to-text (second args)))))))
            (cond ((null node) +sql-null+)
                  ((eq (jnode-kind node) :array) (length (jnode-items node)))
                  ((postgres-dialect-p)
                   (error 'sql-runtime-error :code "22023"
                          :message (if (eq (jnode-kind node) :object)
                                       "cannot get array length of a non-array"
                                       "cannot get array length of a scalar")))
                  (t 0)))))))

(defun %json-pretty-indent (v)
  (if (or (null v) (sql-null-p v))
      "    "
      (sql-to-text v)))

(defun fn-json-pretty (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2)) (wrong-arg-count "json_pretty"))
    (if (sql-null-p (first args))
        +sql-null+
        (%json-render (%json-decode-doc-arg (first args))
                      (if (= n 2) (%json-pretty-indent (second args)) "    ")))))

(defun %json-snoc (items x)
  "Return a new list with X appended to ITEMS without mutating ITEMS."
  (let ((acc nil))
    (dolist (it items) (push it acc))
    (push x acc)
    (nreverse acc)))

(defun %json-delete-nth (items idx)
  "Return a new list with element IDX removed without mutating ITEMS."
  (let ((acc nil)
        (i 0))
    (dolist (it items (nreverse acc))
      (unless (= i idx)
        (push it acc))
      (incf i))))

(defun %json-insert-nth (items idx val)
  "Return a new list with VAL inserted at IDX without mutating ITEMS."
  (let ((acc nil)
        (i 0)
        (inserted nil))
    (dolist (it items)
      (when (= i idx)
        (push val acc)
        (setq inserted t))
      (push it acc)
      (incf i))
    (unless inserted
      (push val acc))
    (nreverse acc)))

(defun %json-mutate (node steps mode val)
  "Apply MODE (:set, :insert, :replace, :remove) at STEPS on NODE."
  (when (null steps)
    (return-from %json-mutate
      (cond ((eq mode :remove) nil)
            ((or (eq mode :replace) (eq mode :set)) val)
            (t node))))
  (let ((st (first steps))
        (rest-steps (rest steps)))
    (cond
      ((and (eq (car st) :key) (eq (jnode-kind node) :object))
       (let* ((key (cdr st))
              (items (jnode-items node))
              (hit (assoc key items :test #'string=)))
         (cond
           ((null rest-steps)
            (cond
              ((eq mode :remove)
               (make-jnode :kind :object
                           :items (remove key items :key #'car :test #'string=)))
              (hit
               (when (or (eq mode :set) (eq mode :replace))
                 (setf (cdr hit) val))
               node)
              (t
               (if (or (eq mode :set) (eq mode :insert))
                   (make-jnode :kind :object
                               :items (%json-snoc items (cons key val)))
                   node))))
           (hit
            (setf (cdr hit) (%json-mutate (cdr hit) rest-steps mode val))
            node)
           ((and (or (eq mode :set) (eq mode :insert))
                 (eq (car (first rest-steps)) :key))
            (let ((child (%json-mutate (make-jnode :kind :object :items nil)
                                       rest-steps mode val)))
              (make-jnode :kind :object
                          :items (%json-snoc items (cons key child)))))
           (t node))))
      ((and (eq (car st) :count) (eq (jnode-kind node) :array) (null rest-steps))
       (if (or (eq mode :set) (eq mode :insert))
           (make-jnode :kind :array
                       :items (%json-snoc (jnode-items node) val))
           node))
      ((and (or (eq (car st) :index) (eq (car st) :last))
            (eq (jnode-kind node) :array))
       (let* ((items (jnode-items node))
              (len (length items))
              (idx (if (eq (car st) :index) (cdr st) (- len (cdr st)))))
         (cond
           ((and (>= idx 0) (< idx len))
            (if (null rest-steps)
                (cond
                  ((eq mode :remove)
                   (make-jnode :kind :array
                               :items (%json-delete-nth items idx)))
                  ((or (eq mode :set) (eq mode :replace))
                   (setf (nth idx items) val)
                   node)
                  (t node))
                (progn
                  (setf (nth idx items) (%json-mutate (nth idx items) rest-steps mode val))
                  node)))
           (t node))))
      (t node))))

(defun %fn-json-edit (name args mode)
  (require-min-args name args 1)
  (when (sql-null-p (first args)) (return-from %fn-json-edit +sql-null+))
  (let* ((root (%json-decode-doc-arg (first args)))
         (pairs (rest args)))
    (when (oddp (length pairs))
      (error 'sql-runtime-error :code "42725"
             :message (format nil "~A() requires path/value pairs" name)))
    (loop while pairs do
      (let ((p (first pairs))
            (v (second pairs)))
        (unless (sql-null-p p)
          (setq root (%json-mutate root (jp-parse-path (sql-to-text p)) mode (%sql->jnode v))))
        (setq pairs (cddr pairs))))
    (%json-render root)))

(defun fn-json-set (args) (%fn-json-edit "json_set" args :set))
(defun fn-json-insert (args) (%fn-json-edit "json_insert" args :insert))
(defun fn-json-replace (args) (%fn-json-edit "json_replace" args :replace))

(defun fn-json-remove (args)
  (require-min-args "json_remove" args 1)
  (when (sql-null-p (first args)) (return-from fn-json-remove +sql-null+))
  (let ((root (%json-decode-doc-arg (first args))))
    (dolist (p (rest args))
      (when (sql-null-p p)
        (return-from fn-json-remove +sql-null+))
      (setq root (%json-mutate root (jp-parse-path (sql-to-text p)) :remove nil))
      (when (null root)
        (return-from fn-json-remove +sql-null+)))
    (%json-render root)))

(defun %json-merge-patch (target patch)
  (if (not (eq (jnode-kind patch) :object))
      patch
      (let* ((base (if (eq (jnode-kind target) :object)
                       (copy-list (jnode-items target))
                       nil))
             (tail (last base)))
        (dolist (kv (jnode-items patch))
          (let ((k (car kv))
                (pv (cdr kv)))
            (if (eq (jnode-kind pv) :null)
                (progn
                  (setq base (remove k base :key #'car :test #'string=))
                  (setq tail (last base)))
                (let ((hit (assoc k base :test #'string=)))
                  (if hit
                      (setf (cdr hit) (%json-merge-patch (cdr hit) pv))
                      (let ((cell (list (cons k (%json-merge-patch (make-jnode :kind :object) pv)))))
                        (if tail
                            (setf (cdr tail) cell
                                  tail cell)
                            (setf base cell
                                  tail cell))))))))
        (make-jnode :kind :object :items base))))

(defun fn-json-patch (args)
  (require-exact-args "json_patch" args 2)
  (if (builtin-null-arg-p args)
      +sql-null+
      (%json-render (%json-merge-patch (%json-decode-doc-arg (first args))
                                       (%json-decode-doc-arg (second args))))))

(defun %fn-json-arrow-pg (doc path unwrap-p)
  "PostgreSQL -> (UNWRAP-P = NIL: JSON text) and ->> (UNWRAP-P = T: text value).
Unlike SQLite, never interprets '$...' as JSONPath, uses last-key-wins on
duplicate object keys, restricts int subscripts to arrays and text keys to
objects, preserves raw numeric/boolean text for ->>, and rejects \\u0000 / lone
surrogates."
  (when (or (sql-null-p doc) (sql-null-p path))
    (return-from %fn-json-arrow-pg +sql-null+))
  (unless (or (stringp doc) (sql-blob-p doc))
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist for non-json left operand"))
  (unless (or (integerp path) (stringp path))
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist: json -> non-text/integer"))
  (let ((*json-pg-strict-unicode* t))
    (multiple-value-bind (root src) (%json-decode-doc-arg doc)
      (let ((node
              (cond
                ((integerp path)
                 (when (eq (jnode-kind root) :array)
                   (let* ((items (jnode-items root))
                          (idx (if (< path 0) (+ (length items) path) path)))
                     (when (and (>= idx 0) (< idx (length items)))
                       (nth idx items)))))
                (t
                 (when (eq (jnode-kind root) :object)
                   (let ((hit nil))
                     (dolist (kv (jnode-items root) hit)
                       (when (string= (car kv) path)
                         (setq hit (cdr kv))))))))))
        (cond
          ((null node) +sql-null+)
          ((not unwrap-p) (jp-node->json-text node src))
          (t
           (case (jnode-kind node)
             (:null +sql-null+)
             (:string (jnode-val node))
             (:true "true")
             (:false "false")
             (t (jp-node->json-text node src)))))))))

(defun fn-json-arrow (doc path unwrap-p)
  "SQLite -> (UNWRAP-P = NIL: JSON text) and ->> (UNWRAP-P = T: typed SQL value)."
  (when (postgres-dialect-p)
    (return-from fn-json-arrow (%fn-json-arrow-pg doc path unwrap-p)))
  (when (or (sql-null-p doc) (sql-null-p path))
    (return-from fn-json-arrow +sql-null+))
  (multiple-value-bind (root src) (%json-decode-doc-arg doc)
    (let* ((pstr (sql-to-text path))
           (steps (cond ((integerp path)
                         (list (if (< path 0)
                                   (cons :last (- path))
                                   (cons :index path))))
                        ((and (> (length pstr) 0) (char= (char pstr 0) #\$))
                         (let ((parsed (jp-parse-path pstr)))
                           (when (some (lambda (st)
                                         (and (eq (car st) :index) (< (cdr st) 0)))
                                       parsed)
                             (error 'sql-runtime-error
                                    :message (format nil "bad JSON path: '~A'" pstr)))
                           parsed))
                        (t (list (cons :key pstr)))))
           (node (jp-eval-path root steps)))
      (cond ((null node) +sql-null+)
            (unwrap-p (jp-node->sql node src))
            (t (jp-node->json-text node src))))))

(defun %json-array-insert-at (node steps val path-str)
  "Insert VAL at STEPS in NODE per SQLite json_array_insert semantics.
Returns (values NEW-NODE CHANGED-P)."
  (when (null steps)
    (return-from %json-array-insert-at (values node nil)))
  (let ((st (first steps))
        (rest-steps (rest steps)))
    (cond
      ((and (eq (car st) :key) (eq (jnode-kind node) :object))
       (when (null rest-steps)
         (error 'sql-runtime-error
                :message (format nil "not an array element: '~A'" path-str)))
       (let* ((items (jnode-items node))
              (hit (assoc (cdr st) items :test #'string=)))
         (if hit
             (multiple-value-bind (child changed)
                 (%json-array-insert-at (cdr hit) rest-steps val path-str)
               (if changed
                   (progn (setf (cdr hit) child) (values node t))
                   (values node nil)))
             (let* ((next-st (first rest-steps))
                    (seed (if (eq (car next-st) :key)
                              (make-jnode :kind :object :items nil)
                              (make-jnode :kind :array :items nil))))
               (multiple-value-bind (child changed)
                   (%json-array-insert-at seed rest-steps val path-str)
                 (if changed
                     (values (make-jnode :kind :object
                                         :items (%json-snoc items (cons (cdr st) child)))
                             t)
                     (values node nil)))))))
      ((and (member (car st) '(:index :last :count))
            (eq (jnode-kind node) :array))
       (let* ((items (jnode-items node))
              (len (length items))
              (idx (cond ((eq (car st) :count) len)
                         ((eq (car st) :index) (cdr st))
                         (t (- len (cdr st))))))
         (cond
           ((null rest-steps)
            (if (and (>= idx 0) (<= idx len))
                (values (make-jnode :kind :array
                                    :items (%json-insert-nth items idx val))
                        t)
                (values node nil)))
           ((and (>= idx 0) (< idx len))
            (multiple-value-bind (child changed)
                (%json-array-insert-at (nth idx items) rest-steps val path-str)
              (if changed
                  (progn (setf (nth idx items) child) (values node t))
                  (values node nil))))
           ((= idx len)
            (let* ((next-st (first rest-steps))
                   (seed (if (eq (car next-st) :key)
                             (make-jnode :kind :object :items nil)
                             (make-jnode :kind :array :items nil))))
              (multiple-value-bind (child changed)
                  (%json-array-insert-at seed rest-steps val path-str)
                (if changed
                    (values (make-jnode :kind :array
                                        :items (%json-snoc items child))
                            t)
                    (values node nil)))))
           (t (values node nil)))))
      (t (values node nil)))))

(defun fn-json-array-insert (args)
  (require-min-args "json_array_insert" args 1)
  (when (sql-null-p (first args)) (return-from fn-json-array-insert +sql-null+))
  (let* ((root (%json-decode-doc-arg (first args)))
         (pairs (rest args)))
    (when (oddp (length pairs))
      (error 'sql-runtime-error :code "42725"
             :message "json_array_insert() requires path/value pairs"))
    (loop while pairs do
      (let ((p (first pairs)) (v (second pairs)))
        (unless (sql-null-p p)
          (let* ((pstr (sql-to-text p))
                 (steps (jp-parse-path pstr)))
            (when (some (lambda (st)
                          (and (eq (car st) :index) (< (cdr st) 0)))
                        steps)
              (error 'sql-runtime-error
                     :message (format nil "bad JSON path: '~A'" pstr)))
            (multiple-value-bind (new-root changed)
                (%json-array-insert-at root steps (%sql->jnode v) pstr)
              (when changed (setq root new-root)))))
        (setq pairs (cddr pairs))))
    (%json-render root)))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL 17.12 JSON parity helpers & scalar functions
;;;; ---------------------------------------------------------------------------

(defun %pg-json-parse (arg &optional (fn-name "json"))
  "Parse ARG as strict PG JSON with Unicode checks. Returns (values NODE SRC)."
  (unless (stringp arg)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function ~A expects json argument" fn-name)))
  (let ((*json-pg-strict-unicode* t))
    (values (json-parse-document arg) arg)))

(defun %pg-json-try-parse-int32 (s)
  "Parse S as signed 32-bit integer, returning integer or NIL."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (i 0))
    (when (= n 0) (return-from %pg-json-try-parse-int32 nil))
    (when (or (char= (char trimmed i) #\-) (char= (char trimmed i) #\+))
      (incf i))
    (when (>= i n) (return-from %pg-json-try-parse-int32 nil))
    (loop for k from i below n do
      (unless (digit-char-p (char trimmed k))
        (return-from %pg-json-try-parse-int32 nil)))
    (let ((v (handler-case (parse-integer trimmed) (error () nil))))
      (when (and v (>= v -2147483648) (<= v 2147483647))
        v))))

(defun %pg-json-sql->jnode (v)
  "Convert an untyped SQL runtime value V to a JNODE for PG json_build_* / to_json.
Because PG arrays and plain TEXT are both CL strings at runtime, AST-typed SQL
arrays and JSON/JSONB values must go through %PG-TO-JSON-TYPED / %PG-JSON-ARRAY->JSON-TEXT
rather than heuristically parsing \"{...}\" strings (which would corrupt to_json(text))."
  (cond
    ((sql-null-p v) (make-jnode :kind :null))
    ((integerp v) (make-jnode :kind :int :val v))
    ((floatp v)
     (if (finite-double-p v)
         (make-jnode :kind :real :val v)
         (make-jnode :kind :string
                     :val (cond ((/= v v) "NaN")
                                ((> v 0.0d0) "Infinity")
                                (t "-Infinity")))))
    ((sql-blob-p v)
     (make-jnode :kind :string
                 :val (concatenate 'string "\\x" (bytes-to-hex v))))
    ((stringp v) (make-jnode :kind :string :val v))
    (t (make-jnode :kind :string :val (sql-to-text v)))))

(defun %pg-json-build-write-node (node out)
  "Render JNODE using PG json_build_object / json_build_array spacing."
  (case (jnode-kind node)
    (:null (write-string "null" out))
    (:true (write-string "true" out))
    (:false (write-string "false" out))
    (:int (format out "~D" (jnode-val node)))
    (:real (write-string (format-sql-float (jnode-val node)) out))
    (:raw-num (write-string (jnode-val node) out))
    (:string (%json-write-string (jnode-val node) out))
    (:array
     (let ((items (jnode-items node)))
       (if (null items)
           (write-string "[]" out)
           (progn
             (write-char #\[ out)
             (let ((firstp t))
               (dolist (it items)
                 (unless firstp (write-string ", " out))
                 (setq firstp nil)
                 (%pg-json-build-write-node it out)))
             (write-char #\] out)))))
    (:object
     (let ((items (jnode-items node)))
       (if (null items)
           (write-string "{}" out)
           (progn
             (write-char #\{ out)
             (let ((firstp t))
               (dolist (kv items)
                 (unless firstp (write-string ", " out))
                 (setq firstp nil)
                 (%json-write-string (car kv) out)
                 (write-string " : " out)
                 (%pg-json-build-write-node (cdr kv) out)))
             (write-char #\} out)))))))

(defun %pg-json-build-render (node)
  "Render NODE for PostgreSQL row_to_json(..., true) pretty-print output:
compact colons and nested values, with \",\\n \" between top-level members."
  (if (and (eq (jnode-kind node) :object) (jnode-items node))
      (with-output-to-string (out)
        (write-char #\{ out)
        (let ((firstp t))
          (dolist (kv (jnode-items node))
            (unless firstp
              (write-char #\, out)
              (write-char #\Newline out)
              (write-char #\Space out))
            (setq firstp nil)
            (%json-write-string (car kv) out)
            (write-char #\: out)
            (%json-write-node (cdr kv) out nil 0)))
        (write-char #\} out))
      (%json-render node)))

(defun %pg-json-build-render-spaced (node)
  "Render NODE using PG json_build_object / json_build_array spacing."
  (with-output-to-string (out)
    (%pg-json-build-write-node node out)))

(defun %fn-json-build-object-pg (args)
  (when (oddp (length args))
    (error 'sql-runtime-error :code "22023"
           :message "argument list must have even number of elements"))
  (let ((pairs nil)
        (cur args))
    (loop while cur do
      (let ((k (first cur))
            (v (second cur)))
        (when (sql-null-p k)
          (error 'sql-runtime-error :code "22004"
                 :message "null value not allowed for object key"))
        (push (cons (sql-to-text k) (%pg-json-sql->jnode v)) pairs)
        (setq cur (cddr cur))))
    (%pg-json-build-render-spaced
     (make-jnode :kind :object :items (nreverse pairs)))))

(defun %fn-json-build-array-pg (args)
  (%pg-json-build-render-spaced
   (make-jnode :kind :array
               :items (mapcar #'%pg-json-sql->jnode args))))

(defun %pg-json-strip-nulls-node (node)
  (case (jnode-kind node)
    (:object
     (let ((kept nil))
       (dolist (kv (jnode-items node))
         (unless (eq (jnode-kind (cdr kv)) :null)
           (push (cons (car kv) (%pg-json-strip-nulls-node (cdr kv))) kept)))
       (make-jnode :kind :object :items (nreverse kept)
                   :start (jnode-start node) :end (jnode-end node))))
    (:array
     (make-jnode :kind :array
                 :items (mapcar #'%pg-json-strip-nulls-node (jnode-items node))
                 :start (jnode-start node) :end (jnode-end node)))
    (t node)))

(defun %pg-json-strip-write-node (node src out)
  "Compact PG JSON writer preserving raw source numbers when available."
  (case (jnode-kind node)
    (:null (write-string "null" out))
    (:true (write-string "true" out))
    (:false (write-string "false" out))
    ((:int :real :raw-num)
     (if (and src (>= (jnode-start node) 0))
         (write-string src out :start (jnode-start node) :end (jnode-end node))
         (if (eq (jnode-kind node) :int)
             (format out "~D" (jnode-val node))
             (if (eq (jnode-kind node) :real)
                 (write-string (format-sql-float (jnode-val node)) out)
                 (write-string (jnode-val node) out)))))
    (:string (%json-write-string (jnode-val node) out))
    (:array
     (let ((items (jnode-items node)))
       (write-char #\[ out)
       (let ((firstp t))
         (dolist (it items)
           (unless firstp (write-char #\, out))
           (setq firstp nil)
           (%pg-json-strip-write-node it src out)))
       (write-char #\] out)))
    (:object
     (let ((items (jnode-items node)))
       (write-char #\{ out)
       (let ((firstp t))
         (dolist (kv items)
           (unless firstp (write-char #\, out))
           (setq firstp nil)
           (%json-write-string (car kv) out)
           (write-char #\: out)
           (%pg-json-strip-write-node (cdr kv) src out)))
       (write-char #\} out)))))

(defun %fn-json-strip-nulls-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function json_strip_nulls does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-json-strip-nulls-pg +sql-null+))
  (multiple-value-bind (root src) (%pg-json-parse (first args) "json_strip_nulls")
    (let ((stripped (%pg-json-strip-nulls-node root)))
      (with-output-to-string (out)
        (%pg-json-strip-write-node stripped src out)))))

(defun %fn-json-typeof-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function json_typeof does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-json-typeof-pg +sql-null+))
  (multiple-value-bind (root src) (%pg-json-parse (first args) "json_typeof")
    (declare (ignore src))
    (case (jnode-kind root)
      (:object "object")
      (:array "array")
      (:string "string")
      ((:int :real :raw-num) "number")
      ((:true :false) "boolean")
      (:null "null")
      (t "null"))))

(defun %fn-json-extract-path-pg (args text-p)
  ;; Verified on PG 17.12: json_extract_path('{"a":1}'::json) and
  ;; json_extract_path_text('{"a":1}'::json) raise 42883 (at least 1 path arg required).
  (when (< (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function ~A does not exist for given argument count"
                            (if text-p "json_extract_path_text" "json_extract_path"))))
  (when (builtin-null-arg-p args)
    (return-from %fn-json-extract-path-pg +sql-null+))
  (multiple-value-bind (cur src)
      (%pg-json-parse (first args)
                      (if text-p "json_extract_path_text" "json_extract_path"))
    (dolist (p (rest args))
      (let ((key (sql-to-text p)))
        (case (jnode-kind cur)
          (:object
           ;; PG json preserves duplicate keys and takes the last matching key.
           (let ((hit nil)
                 (found nil))
             (dolist (kv (jnode-items cur))
               (when (string= (car kv) key)
                 (setq hit (cdr kv) found t)))
             (unless found (return-from %fn-json-extract-path-pg +sql-null+))
             (setq cur hit)))
          (:array
           (let ((idx (%pg-json-try-parse-int32 key)))
             (unless idx (return-from %fn-json-extract-path-pg +sql-null+))
             (let* ((items (jnode-items cur))
                    (len (length items))
                    (eff (if (< idx 0) (+ len idx) idx)))
               (unless (and (>= eff 0) (< eff len))
                 (return-from %fn-json-extract-path-pg +sql-null+))
               (setq cur (nth eff items)))))
          (t (return-from %fn-json-extract-path-pg +sql-null+)))))
    (if text-p
        (case (jnode-kind cur)
          (:null +sql-null+)
          (:string (jnode-val cur))
          (:true "true")
          (:false "false")
          (t (jp-node->json-text cur src)))
        (jp-node->json-text cur src))))

(defun %fn-to-json-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function to_json does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-to-json-pg +sql-null+))
  (%json-render (%pg-json-sql->jnode (first args))))

(defun %pg-json-strict-number-p (s)
  "True when S is a valid RFC 8259 JSON number token."
  (let ((n (length s))
        (i 0))
    (when (= n 0) (return-from %pg-json-strict-number-p nil))
    (when (char= (char s i) #\-) (incf i))
    (when (>= i n) (return-from %pg-json-strict-number-p nil))
    (cond
      ((char= (char s i) #\0) (incf i))
      ((and (char>= (char s i) #\1) (char<= (char s i) #\9))
       (incf i)
       (loop while (and (< i n) (digit-char-p (char s i))) do (incf i)))
      (t (return-from %pg-json-strict-number-p nil)))
    (when (and (< i n) (char= (char s i) #\.))
      (incf i)
      (let ((ds i))
        (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
        (when (= i ds) (return-from %pg-json-strict-number-p nil))))
    (when (and (< i n) (let ((c (char s i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (when (and (< i n) (let ((c (char s i))) (or (char= c #\+) (char= c #\-))))
        (incf i))
      (let ((ds i))
        (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
        (when (= i ds) (return-from %pg-json-strict-number-p nil))))
    (= i n)))

(defun %pg-json-array-parse-brace (s pos n orig depth)
  "Parse PG array `{...}' keeping track of quoted vs unquoted scalars."
  (when (> depth 64) (%json-pg-array-fail orig))
  (unless (and (< pos n) (char= (char s pos) #\{))
    (%json-pg-array-fail orig))
  (let ((i (1+ pos)))
    (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
    (when (and (< i n) (char= (char s i) #\}))
      (return-from %pg-json-array-parse-brace (values (list :empty) (1+ i))))
    (when (>= i n) (%json-pg-array-fail orig))
    (if (char= (char s i) #\{)
        (let ((children nil))
          (loop
            (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
            (multiple-value-bind (child next)
                (%pg-json-array-parse-brace s i n orig (1+ depth))
              (push child children)
              (setq i next))
            (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
            (cond
              ((>= i n) (%json-pg-array-fail orig))
              ((char= (char s i) #\,) (incf i))
              ((char= (char s i) #\})
               (return-from %pg-json-array-parse-brace
                 (values (list :nested (nreverse children)) (1+ i))))
              (t (%json-pg-array-fail orig)))))
        (let ((elems nil))
          (loop
            (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
            (let ((quoted-p (and (< i n) (char= (char s i) #\"))))
              (multiple-value-bind (val next)
                  (%json-pg-parse-array-scalar s i n orig)
                (push (cons val quoted-p) elems)
                (setq i next)))
            (cond
              ((>= i n) (%json-pg-array-fail orig))
              ((char= (char s i) #\,) (incf i))
              ((char= (char s i) #\})
               (return-from %pg-json-array-parse-brace
                 (values (list :scalars (nreverse elems)) (1+ i))))
              (t (%json-pg-array-fail orig))))))))

(defun %pg-json-array-tree->jnode (tree orig &optional elem-type resolve-type)
  "Validate rectangular PG array TREE and convert to (values jnode dims).
When ELEM-TYPE is non-NIL, convert scalars according to PG element type; otherwise
preserve unquoted RFC 8259 numbers as :raw-num and quoted/other values as :string.
When RESOLVE-TYPE resolves ELEM-TYPE to a registered composite type, serialize
non-NULL elements as JSON objects."
  (let* ((u (and elem-type (string-upcase (pg-trim-ws elem-type))))
         (composite-fields
           (when (and u
                      resolve-type
                      (not (member u '("BOOL" "BOOLEAN"
                                       "INT" "INT2" "INT4" "INT8" "INTEGER"
                                       "SMALLINT" "BIGINT" "SERIAL" "SMALLSERIAL" "BIGSERIAL"
                                       "FLOAT4" "REAL" "FLOAT8" "DOUBLE PRECISION" "FLOAT"
                                       "NUMERIC" "DECIMAL" "JSON" "JSONB"
                                       "DATE" "TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE"
                                       "TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE")
                                   :test #'string=)))
             (let ((resolved (funcall resolve-type elem-type)))
               (when (and (consp resolved) (eq (car resolved) :composite))
                 (second resolved))))))
    (labels ((shape-only (tr)
               (case (first tr)
                 (:empty (values 0 nil))
                 (:scalars (values 1 (list (length (second tr)))))
                 (:nested
                  (let* ((chs (second tr))
                         (f (multiple-value-list (shape-only (first chs))))
                         (cd (first f))
                         (cs (second f)))
                    (if (= cd 0)
                        (progn
                          (dolist (c (rest chs))
                            (when (/= (shape-only c) 0) (%json-pg-array-fail orig)))
                          (values 0 nil))
                        (progn
                          (dolist (c chs)
                            (multiple-value-bind (nd ds) (shape-only c)
                              (unless (and (= nd cd) (equal ds cs))
                                (%json-pg-array-fail orig))))
                          (values (1+ cd) (cons (length chs) cs))))))))
             (convert-scalar (val qp)
               (cond
                 ((sql-null-p val) (make-jnode :kind :null))
                 ((null u)
                  (if (and (not qp) (%pg-json-strict-number-p val))
                      (make-jnode :kind :raw-num :val val)
                      (make-jnode :kind :string :val val)))
                 ((member u '("BOOL" "BOOLEAN") :test #'string=)
                  (make-jnode :kind (if (zerop (pg-parse-boolean val)) :false :true)))
                 ((member u '("INT" "INT2" "INT4" "INT8" "INTEGER" "SMALLINT" "BIGINT"
                              "SERIAL" "SMALLSERIAL" "BIGSERIAL")
                          :test #'string=)
                  (make-jnode :kind :int :val (pg-parse-integer val u)))
                 ((member u '("FLOAT4" "REAL" "FLOAT8" "DOUBLE PRECISION" "FLOAT"
                              "NUMERIC" "DECIMAL")
                          :test #'string=)
                  (let ((fv (pg-parse-float val u)))
                    (if (stringp fv)
                        (make-jnode :kind :string :val fv)
                        (make-jnode :kind :raw-num
                                    :val (if (= fv 0.0d0) "0.0" (format-sql-float fv))))))
                 ((string= u "JSON")
                  (%pg-json-parse val "array_to_json"))
                 ((and (string= u "JSONB") (fboundp '%pg-jsonb-parse))
                  (funcall '%pg-jsonb-parse val "array_to_json"))
                 ((member u '("DATE" "TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE"
                              "TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE")
                          :test #'string=)
                  (let ((inf (%pg-json-canonical-temporal-infinity val)))
                    (make-jnode :kind :string :val (or inf val))))
                 (composite-fields
                  (%pg-json-parse (%pg-json-composite-literal->json-text val composite-fields)
                                  "array_to_json"))
                 (t (make-jnode :kind :string :val val))))
             (build (tr)
               (case (first tr)
                 (:empty (make-jnode :kind :array :items nil))
                 (:scalars
                  (make-jnode
                   :kind :array
                   :items (mapcar (lambda (pair)
                                    (convert-scalar (car pair) (cdr pair)))
                                  (second tr))))
                 (:nested
                  (make-jnode :kind :array
                              :items (mapcar #'build (second tr)))))))
      (multiple-value-bind (ndim dims) (shape-only tree)
        (declare (ignore ndim))
        (values (build tree) dims)))))

(defun %pg-json-render-array-jnode (node pretty-p)
  "Render array JNODE for PG array_to_json (compact, optional newline+space after top commas)."
  (if (and pretty-p (eq (jnode-kind node) :array) (jnode-items node))
      (with-output-to-string (out)
        (write-char #\[ out)
        (let ((firstp t))
          (dolist (it (jnode-items node))
            (unless firstp
              (write-char #\, out)
              (write-char #\Newline out)
              (write-char #\Space out))
            (setq firstp nil)
            (if (and (eq (jnode-kind it) :pg-num) (fboundp '%pg-jsonb-format-num))
                (write-string (funcall '%pg-jsonb-format-num (jnode-val it)) out)
                (%json-write-node it out nil 0))))
        (write-char #\] out))
      (if (and (fboundp '%pg-jsonb-render)
               (eq (jnode-kind node) :array)
               (some (lambda (it) (eq (jnode-kind it) :pg-num)) (jnode-items node)))
          (with-output-to-string (out)
            (labels ((emit (nd)
                       (if (eq (jnode-kind nd) :pg-num)
                           (write-string (funcall '%pg-jsonb-format-num (jnode-val nd)) out)
                           (if (eq (jnode-kind nd) :array)
                               (progn
                                 (write-char #\[ out)
                                 (let ((firstp t))
                                   (dolist (c (jnode-items nd))
                                     (if firstp (setq firstp nil) (write-char #\, out))
                                     (emit c)))
                                 (write-char #\] out))
                               (%json-write-node nd out nil 0)))))
              (emit node)))
          (%json-render node))))

(defun %pg-json-array->json-text (arr-str elem-type &optional pretty-p resolve-type)
  "Convert PG array literal ARR-STR with optional ELEM-TYPE into JSON text,
verifying any `[lb:ub]=' dimension prefix against the parsed shape.
Uses RESOLVE-TYPE (or the effective PG composite catalog resolver) to serialize
registered composite array elements as JSON objects."
  (when (sql-null-p arr-str)
    (return-from %pg-json-array->json-text +sql-null+))
  (unless (stringp arr-str)
    (error 'sql-runtime-error :code "42883"
           :message "function array_to_json expects array argument"))
  (let* ((trimmed (pg-trim-ws arr-str))
         (len (length trimmed))
         (resolver (%pg-json-effective-resolve-type resolve-type)))
    (multiple-value-bind (expected-dims start) (%json-pg-parse-array-dims trimmed arr-str)
      (multiple-value-bind (tree next)
          (%pg-json-array-parse-brace trimmed start len arr-str 0)
        (unless (= next len) (%json-pg-array-fail arr-str))
        (multiple-value-bind (node actual-dims)
            (%pg-json-array-tree->jnode tree arr-str elem-type resolver)
          (when (and expected-dims (not (equal expected-dims actual-dims)))
            (%json-pg-array-fail arr-str))
          (%pg-json-render-array-jnode node pretty-p))))))

(defun %fn-array-to-json-pg (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (error 'sql-runtime-error :code "42883"
             :message "function array_to_json does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %fn-array-to-json-pg +sql-null+))
    (let* ((arr-arg (first args))
           (pretty-p (when (= n 2)
                       (let ((b (second args)))
                         (cond ((integerp b) (not (zerop b)))
                               ((floatp b) (not (= b 0.0d0)))
                               ((stringp b) (not (zerop (pg-parse-boolean b))))
                               (t (error 'sql-runtime-error :code "42883"
                                         :message "array_to_json() expects boolean second argument")))))))
      (%pg-json-array->json-text arr-arg nil pretty-p))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL 17.12 Typed to_json & Record-Population / SRF Helpers
;;;; ---------------------------------------------------------------------------

(defun %pg-json-strip-array-suffix (type-str)
  "Split TYPE-STR into (values elem-type array-p).
Handles both `type[]...' and PG internal `_elem' array names."
  (let ((s (pg-trim-ws (if (symbolp type-str) (symbol-name type-str) (sql-to-text type-str)))))
    (cond
      ((and (>= (length s) 2)
            (char= (char s (- (length s) 2)) #\[)
            (char= (char s (1- (length s))) #\]))
       (let ((pos (length s)))
         (loop while (and (>= pos 2)
                          (char= (char s (- pos 2)) #\[)
                          (char= (char s (1- pos)) #\]))
               do (decf pos 2))
         (values (pg-trim-ws (subseq s 0 pos)) t)))
      ((and (> (length s) 1) (char= (char s 0) #\_))
       (let ((inner (string-upcase (subseq s 1))))
         (values (cond ((string= inner "BPCHAR") "bpchar")
                       ((string= inner "INT4") "integer")
                       ((string= inner "INT2") "smallint")
                       ((string= inner "INT8") "bigint")
                       ((string= inner "FLOAT4") "real")
                       ((string= inner "FLOAT8") "double precision")
                       ((string= inner "BOOL") "boolean")
                       (t (subseq s 1)))
                 t)))
      (t (values s nil)))))

(defun %pg-json-parse-type-mod (type-str)
  "Parse TYPE-STR like `char(10)' into (values upper-base-name mod-int-or-nil)."
  (let* ((s (pg-trim-ws type-str))
         (lp (position #\( s))
         (rp (and lp (position #\) s :start (1+ lp)))))
    (if (and lp rp)
        (let* ((base (string-upcase (pg-trim-ws (subseq s 0 lp))))
               (inner (pg-trim-ws (subseq s (1+ lp) rp)))
               (comma (position #\, inner))
               (num-str (if comma (subseq inner 0 comma) inner))
               (mod (handler-case (parse-integer num-str) (error () nil))))
          (values base mod))
        (values (string-upcase s) nil))))

(defun %pg-json-canonical-temporal-infinity (text)
  "If TEXT is a PG temporal infinity token (case-insensitive, trimmed),
return canonical \"infinity\" or \"-infinity\"; otherwise NIL."
  (let ((low (string-downcase (pg-trim-ws text))))
    (cond
      ((or (string= low "infinity") (string= low "+infinity")) "infinity")
      ((string= low "-infinity") "-infinity")
      (t nil))))

(defun %pg-to-json-typed (val type-name)
  "Convert SQL value VAL with declared PG TYPE-NAME to JSON text."
  (when (sql-null-p val)
    (return-from %pg-to-json-typed +sql-null+))
  (let ((ty (if type-name (pg-trim-ws (sql-to-text type-name)) "")))
    (multiple-value-bind (elem-ty array-p) (%pg-json-strip-array-suffix ty)
      (when array-p
        (return-from %pg-to-json-typed
          (%pg-json-array->json-text (sql-to-text val) elem-ty nil
                                     (%pg-json-effective-resolve-type nil))))
      (let ((u (string-upcase ty)))
        (cond
          ((string= u "JSON")
           (let ((s (sql-to-text val)))
             (%pg-json-parse s "to_json")
             s))
          ((and (string= u "JSONB") (fboundp '%pg-jsonb-parse) (fboundp '%pg-jsonb-render))
           (funcall '%pg-jsonb-render (funcall '%pg-jsonb-parse (sql-to-text val) "to_json")))
          ((member u '("BOOL" "BOOLEAN") :test #'string=)
           (let ((b (cond ((integerp val) (not (zerop val)))
                          ((floatp val) (not (= val 0.0d0)))
                          ((stringp val) (not (zerop (pg-parse-boolean val))))
                          (t (sql-truthy-p val)))))
             (if b "true" "false")))
          ((member u '("INT" "INT2" "INT4" "INT8" "INTEGER" "SMALLINT" "BIGINT"
                       "SERIAL" "SMALLSERIAL" "BIGSERIAL")
                   :test #'string=)
           (format nil "~D" (if (integerp val) val (pg-parse-integer (sql-to-text val) u))))
          ((member u '("DATE" "TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE"
                       "TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE")
                   :test #'string=)
           (let* ((s (sql-to-text val))
                  (inf (%pg-json-canonical-temporal-infinity s))
                  (ts-p (not (string= u "DATE")))
                  (norm (cond
                          (inf inf)
                          (ts-p
                           (let ((sp (position #\Space s)))
                             (if (and sp (> sp 0) (< (1+ sp) (length s))
                                      (digit-char-p (char s (1- sp)))
                                      (digit-char-p (char s (1+ sp))))
                                 (let ((cp (copy-seq s))) (setf (char cp sp) #\T) cp)
                                 s)))
                          (t s))))
             (with-output-to-string (out)
               (%json-write-string norm out))))
          (t
           (let ((resolved (and (postgres-dialect-p)
                                (boundp '*current-exec-db*)
                                *current-exec-db*
                                (fboundp 'resolve-composite-type-fields)
                                (funcall 'resolve-composite-type-fields *current-exec-db* ty))))
             (if (and (consp resolved) (eq (car resolved) :composite))
                 (%pg-json-composite-literal->json-text (sql-to-text val) (second resolved))
                 (%json-render (%pg-json-sql->jnode val))))))))))

(defun %pg-json-col-spec-parts (spec)
  "Extract (values col-name col-type) from a cons, list, or COLINFO."
  (cond
    ((consp spec)
     (let ((nm (car spec))
           (ty (if (consp (cdr spec)) (cadr spec) (cdr spec))))
       (values (sql-to-text nm) ty)))
    ((and (fboundp 'colinfo-name) (fboundp 'colinfo-type))
     (values (funcall 'colinfo-name spec)
             (funcall 'colinfo-type spec)))
    (t (error 'sql-runtime-error :code "42804"
              :message "invalid column specification for record population"))))

(defun %pg-json-normalize-base-row (base-row ncols)
  "Return a mutable vector of length NCOLS initialized from BASE-ROW or +SQL-NULL+."
  (let ((out (make-array ncols :initial-element +sql-null+)))
    (cond
      ((or (null base-row) (sql-null-p base-row)) out)
      ((vectorp base-row)
       (unless (= (length base-row) ncols)
         (error 'sql-runtime-error :code "42804"
                :message "function return row and query-specified return row do not match"))
       (dotimes (i ncols out)
         (setf (aref out i) (aref base-row i))))
      ((listp base-row)
       (unless (= (length base-row) ncols)
         (error 'sql-runtime-error :code "42804"
                :message "function return row and query-specified return row do not match"))
       (let ((i 0))
         (dolist (v base-row out)
           (setf (aref out i) v)
           (incf i))))
      (t
       (error 'sql-runtime-error :code "42804"
              :message "function return row and query-specified return row do not match")))))

(defun %pg-json-object->table (obj-node)
  "Build a hash table mapping object keys to JNODE values (last-key-wins)."
  (let ((ht (make-hash-table :test 'equal)))
    (dolist (kv (jnode-items obj-node) ht)
      (setf (gethash (car kv) ht) (cdr kv)))))

(defun %pg-json-jnode->render-text (node src jsonb-p)
  "Render JNODE as JSON/JSONB text."
  (if jsonb-p
      (funcall '%pg-jsonb-render node)
      (jp-node->json-text node src)))

(defun %pg-json-jnode->scalar-input-text (node src jsonb-p)
  "Extract the PG type-input text for JNODE (unquoted for JSON strings, boolean names,
or JSON/JSONB text for numbers, arrays, and objects)."
  (case (jnode-kind node)
    (:null +sql-null+)
    (:string (jnode-val node))
    (:true "true")
    (:false "false")
    (t (%pg-json-jnode->render-text node src jsonb-p))))

(defun %pg-json-normalize-mdy-date (s need-time-p)
  "If S starts with `MM.DD.YYYY' (PG ISO,MDY dot-date), convert to `YYYY-MM-DD...'."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed)))
    (when (and (>= n 10)
               (digit-char-p (char trimmed 0)) (digit-char-p (char trimmed 1))
               (char= (char trimmed 2) #\.)
               (digit-char-p (char trimmed 3)) (digit-char-p (char trimmed 4))
               (char= (char trimmed 5) #\.)
               (digit-char-p (char trimmed 6)) (digit-char-p (char trimmed 7))
               (digit-char-p (char trimmed 8)) (digit-char-p (char trimmed 9))
               (or (= n 10) (sql-ws-p (char trimmed 10))))
      (let ((mm (parse-integer trimmed :start 0 :end 2))
            (dd (parse-integer trimmed :start 3 :end 5))
            (yy (subseq trimmed 6 10)))
        (when (and (<= 1 mm 12) (<= 1 dd 31))
          (if (= n 10)
              (if need-time-p
                  (format nil "~A-~2,'0D-~2,'0D 00:00:00" yy mm dd)
                  (format nil "~A-~2,'0D-~2,'0D" yy mm dd))
              (format nil "~A-~2,'0D-~2,'0D~A" yy mm dd (subseq trimmed 10))))))))

(defun %pg-json-pad-or-check-char (text max-len bpchar-p pretty-type)
  "Enforce PG VARCHAR(N) / CHAR(N) length limit (SQLSTATE 22001) and right-pad CHAR(N)."
  (let ((len (length text)))
    (when (and max-len (> len max-len))
      (loop for i from max-len below len do
        (unless (char= (char text i) #\Space)
          (error 'sql-runtime-error :code "22001"
                 :message (format nil "value too long for type ~A(~D)" pretty-type max-len))))
      (setq text (subseq text 0 max-len)
            len max-len))
    (if (and bpchar-p max-len (< len max-len))
        (concatenate 'string text (make-string (- max-len len) :initial-element #\Space))
        text)))

(defun %pg-json-coerce-scalar-text (text target-type)
  "Coerce non-NULL input TEXT to scalar TARGET-TYPE using PG populate_record semantics."
  (multiple-value-bind (base mod) (%pg-json-parse-type-mod target-type)
    (cond
      ((member base '("TEXT" "") :test #'string=) text)
      ((string= base "NAME")
       (let ((bytes (string-to-utf8 text)))
         (if (> (length bytes) 63)
             (let ((end 63))
               (loop while (and (> end 0) (= (logand (aref bytes end) #xC0) #x80))
                     do (decf end))
               (utf8-to-string (subseq bytes 0 end)))
             text)))
      ((member base '("CHAR" "CHARACTER" "BPCHAR") :test #'string=)
       (let ((effective-mod (or mod (if (string= base "BPCHAR") nil 1))))
         (%pg-json-pad-or-check-char text effective-mod t "character")))
      ((member base '("VARCHAR" "CHARACTER VARYING") :test #'string=)
       (%pg-json-pad-or-check-char text mod nil "character varying"))
      ((member base '("INT" "INT4" "INTEGER" "SERIAL") :test #'string=)
       (pg-int-cast-result (pg-parse-integer text "integer") "INT4"))
      ((member base '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=)
       (pg-int-cast-result (pg-parse-integer text "smallint") "INT2"))
      ((member base '("INT8" "BIGINT" "BIGSERIAL") :test #'string=)
       (pg-int-cast-result (pg-parse-integer text "bigint") "INT8"))
      ((member base '("REAL" "FLOAT4") :test #'string=)
       (pg-coerce-float4 (pg-parse-float text "real") text))
      ((member base '("FLOAT" "FLOAT8" "DOUBLE PRECISION" "NUMERIC" "DECIMAL") :test #'string=)
       (pg-parse-float text (string-downcase base)))
      ((member base '("BOOL" "BOOLEAN") :test #'string=)
       (pg-parse-boolean text))
      ((member base '("BYTEA" "BLOB") :test #'string=)
       (pg-parse-bytea text))
      ((member base '("TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE"
                      "TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE"
                      "DATE" "TIME" "TIMETZ")
               :test #'string=)
       (let* ((date-ts-p (not (member base '("TIME" "TIMETZ") :test #'string=)))
              (inf (and date-ts-p (%pg-json-canonical-temporal-infinity text))))
         (if inf
             inf
             (let* ((ts-p (member base '("TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE"
                                         "TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE")
                                  :test #'string=))
                    (norm (or (and (or ts-p (string= base "DATE"))
                                   (%pg-json-normalize-mdy-date text ts-p))
                              text)))
               (sql-cast-pg norm base)))))
      (t (sql-cast-pg text base)))))

(defun %pg-json-format-array-elem (v &optional bool-p)
  "Format a single scalar SQL value V for a PG `{...}' array literal."
  (cond
    ((sql-null-p v) "NULL")
    (bool-p (if (sql-truthy-p v) "t" "f"))
    (t
     (let ((s (sql-to-text v)))
       (if (or (= (length s) 0)
               (string-equal s "NULL")
               (let ((need nil))
                 (dotimes (i (length s) need)
                   (let ((ch (char s i)))
                     (when (or (char= ch #\,) (char= ch #\{) (char= ch #\})
                               (char= ch #\") (char= ch #\\) (sql-ws-p ch))
                       (setq need t)
                       (return t))))))
           (with-output-to-string (out)
             (write-char #\" out)
             (dotimes (i (length s))
               (let ((ch (char s i)))
                 (when (or (char= ch #\\) (char= ch #\"))
                   (write-char #\\ out))
                 (write-char ch out)))
             (write-char #\" out))
           s)))))

(defun %pg-json-format-nested-array (elems)
  "Wrap list of already-formatted PG array elements/sub-arrays in `{...}'."
  (with-output-to-string (out)
    (write-char #\{ out)
    (let ((firstp t))
      (dolist (e elems)
        (unless firstp (write-char #\, out))
        (setq firstp nil)
        (write-string e out)))
    (write-char #\} out)))

(defun %pg-json-populate-array-jnode (arr-node src elem-type jsonb-p &optional resolve-type)
  "Convert JSON/JSONB array JNODE into a PG array literal string for ELEM-TYPE[]."
  (labels ((walk (nd)
             (let ((items (jnode-items nd)))
               (when (null items)
                 (return-from walk (values "{}" nil)))
               (if (eq (jnode-kind (first items)) :array)
                   (let ((first-dims nil)
                         (first-set nil)
                         (parts nil))
                     (dolist (ch items)
                       (unless (eq (jnode-kind ch) :array)
                         (error 'sql-runtime-error :code "22P02"
                                :message "expected JSON array"))
                       (multiple-value-bind (sub-str sub-dims) (walk ch)
                         (if (not first-set)
                             (setq first-dims sub-dims first-set t)
                             (unless (equal sub-dims first-dims)
                               (error 'sql-runtime-error :code "22P02"
                                      :message "malformed JSON array")))
                         (push sub-str parts)))
                     (if (null first-dims)
                         (values "{}" nil)
                         (values (%pg-json-format-nested-array (nreverse parts))
                                 (cons (length items) first-dims))))
                   (let* ((u (string-upcase (pg-trim-ws elem-type)))
                          (bool-p (member u '("BOOL" "BOOLEAN") :test #'string=))
                          (parts nil))
                     (dolist (el items)
                       (if (eq (jnode-kind el) :null)
                           (push "NULL" parts)
                           (let ((val (%pg-json-populate-jnode->field
                                       el src elem-type jsonb-p resolve-type)))
                             (push (%pg-json-format-array-elem val bool-p) parts))))
                     (values (%pg-json-format-nested-array (nreverse parts))
                             (list (length items))))))))
    (nth-value 0 (walk arr-node))))

(defun %pg-json-default-resolve-type (target-type)
  "Resolve TARGET-TYPE via the PG composite type and domain catalogs
when *CURRENT-EXEC-DB* is bound."
  (when (and (postgres-dialect-p)
             (boundp '*current-exec-db*)
             *current-exec-db*)
    (or (and (fboundp 'resolve-composite-type-fields)
             (funcall 'resolve-composite-type-fields *current-exec-db* target-type))
        (and (fboundp 'resolve-domain-type)
             (funcall 'resolve-domain-type *current-exec-db* target-type)))))

(defun %pg-json-effective-resolve-type (resolve-type)
  "Return RESOLVE-TYPE if supplied, else the default composite/domain catalog
resolver when running in PostgreSQL mode with an active *CURRENT-EXEC-DB*."
  (or resolve-type
      (when (and (postgres-dialect-p)
                 (boundp '*current-exec-db*)
                 *current-exec-db*
                 (or (fboundp 'resolve-composite-type-fields)
                     (fboundp 'resolve-domain-type)))
        #'%pg-json-default-resolve-type)))

(defun %pg-json-parse-composite-literal (s)
  "Parse a PG composite literal `(v1,v2,...)' into a list of strings or NIL (SQL NULL)."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed)))
    (unless (and (>= n 2)
                 (char= (char trimmed 0) #\()
                 (char= (char trimmed (1- n)) #\)))
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "malformed record literal: \"~A\"" s)))
    (when (= n 2)
      (return-from %pg-json-parse-composite-literal nil))
    (let ((i 1)
          (end (1- n))
          (fields nil))
      (loop
        (if (and (< i end) (char= (char trimmed i) #\"))
            (let ((buf (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
              (incf i)
              (loop
                (when (>= i end)
                  (error 'sql-runtime-error :code "22P02"
                         :message (format nil "malformed record literal: \"~A\"" s)))
                (let ((ch (char trimmed i)))
                  (cond
                    ((char= ch #\")
                     (if (and (< (1+ i) end) (char= (char trimmed (1+ i)) #\"))
                         (progn (vector-push-extend #\" buf) (incf i 2))
                         (progn (incf i) (return))))
                    ((char= ch #\\)
                     (incf i)
                     (when (>= i end)
                       (error 'sql-runtime-error :code "22P02"
                              :message (format nil "malformed record literal: \"~A\"" s)))
                     (vector-push-extend (char trimmed i) buf)
                     (incf i))
                    (t (vector-push-extend ch buf) (incf i)))))
              (push (copy-seq buf) fields))
            (let ((start i))
              (loop while (and (< i end) (char/= (char trimmed i) #\,)) do (incf i))
              (if (= start i)
                  (push nil fields)
                  (push (subseq trimmed start i) fields))))
        (cond
          ((= i end) (return (nreverse fields)))
          ((char= (char trimmed i) #\,) (incf i))
          (t (error 'sql-runtime-error :code "22P02"
                    :message (format nil "malformed record literal: \"~A\"" s))))))))

(defun %pg-json-composite-literal->json-text (lit col-specs)
  "Convert a PG composite literal LIT with COL-SPECS to JSON object text."
  (let ((vals (%pg-json-parse-composite-literal lit)))
    (with-output-to-string (out)
      (write-char #\{ out)
      (let ((firstp t))
        (dolist (spec col-specs)
          (unless firstp (write-char #\, out))
          (setq firstp nil)
          (multiple-value-bind (cname ctype) (%pg-json-col-spec-parts spec)
            (%json-write-string cname out)
            (write-char #\: out)
            (let ((v (pop vals)))
              (if (null v)
                  (write-string "null" out)
                  (write-string (%pg-to-json-typed v ctype) out))))))
      (write-char #\} out))))

(defun %pg-json-populate-array-string (arr-str elem-type &optional resolve-type)
  "Validate and format a PG array literal string ARR-STR for ELEM-TYPE[]."
  (let* ((trimmed (pg-trim-ws arr-str))
         (len (length trimmed)))
    (multiple-value-bind (expected-dims start) (%json-pg-parse-array-dims trimmed arr-str)
      (multiple-value-bind (tree next)
          (%pg-json-array-parse-brace trimmed start len arr-str 0)
        (unless (= next len) (%json-pg-array-fail arr-str))
        (let* ((u (string-upcase (pg-trim-ws elem-type)))
               (bool-p (member u '("BOOL" "BOOLEAN") :test #'string=))
               (default-resolver (%pg-json-effective-resolve-type resolve-type))
               (field-resolver (or resolve-type
                                   (when (and default-resolver (funcall default-resolver elem-type))
                                     default-resolver))))
          (labels ((shape-only (tr)
                     (case (first tr)
                       (:empty (values 0 nil))
                       (:scalars (values 1 (list (length (second tr)))))
                       (:nested
                        (let* ((chs (second tr))
                               (f (multiple-value-list (shape-only (first chs))))
                               (cd (first f))
                               (cs (second f)))
                          (if (= cd 0)
                              (progn
                                (dolist (c (rest chs))
                                  (when (/= (shape-only c) 0) (%json-pg-array-fail arr-str)))
                                (values 0 nil))
                              (progn
                                (dolist (c chs)
                                  (multiple-value-bind (nd ds) (shape-only c)
                                    (unless (and (= nd cd) (equal ds cs))
                                      (%json-pg-array-fail arr-str))))
                                (values (1+ cd) (cons (length chs) cs))))))))
                   (render-tree (tr)
                     (case (first tr)
                       (:empty "{}")
                       (:scalars
                        (%pg-json-format-nested-array
                         (mapcar (lambda (pair)
                                   (let ((v (car pair)))
                                     (if (sql-null-p v)
                                         "NULL"
                                         (let ((cv (if field-resolver
                                                       (%pg-json-populate-jnode->field
                                                        (make-jnode :kind :string :val v)
                                                        nil elem-type nil field-resolver)
                                                       (%pg-json-coerce-scalar-text v elem-type))))
                                           (%pg-json-format-array-elem cv bool-p)))))
                                 (second tr))))
                       (:nested
                        (%pg-json-format-nested-array
                         (mapcar #'render-tree (second tr)))))))
            (multiple-value-bind (ndim dims) (shape-only tree)
              (declare (ignore ndim))
              (when (and expected-dims (not (equal expected-dims dims)))
                (%json-pg-array-fail arr-str))
              (if (null dims) "{}" (render-tree tree)))))))))

(defun %pg-json-format-composite-row (row-vec)
  "Format a populated row vector as a PG composite literal `(v1,v2,...)'."
  (with-output-to-string (out)
    (write-char #\( out)
    (let ((n (length row-vec)))
      (dotimes (i n)
        (unless (= i 0) (write-char #\, out))
        (let ((v (aref row-vec i)))
          (unless (sql-null-p v)
            (let ((s (sql-to-text v)))
              (if (or (= (length s) 0)
                      (find-if (lambda (ch)
                                 (or (char= ch #\,) (char= ch #\() (char= ch #\))
                                     (char= ch #\") (char= ch #\\) (sql-ws-p ch)))
                               s))
                  (progn
                    (write-char #\" out)
                    (dotimes (k (length s))
                      (let ((ch (char s k)))
                        (when (or (char= ch #\") (char= ch #\\))
                          (write-char ch out))
                        (write-char ch out)))
                    (write-char #\" out))
                  (write-string s out)))))))
    (write-char #\) out)))

(defun %pg-json-populate-composite-string (lit sub-specs jsonb-p resolver)
  "Parse PG composite string literal LIT against SUB-SPECS, coerce each field,
and return the canonical composite literal string."
  (let* ((raw-fields (%pg-json-parse-composite-literal lit))
         (ncols (length sub-specs))
         (row-vec (make-array ncols :initial-element +sql-null+))
         (i 0)
         (rest-raw raw-fields))
    (unless (= (length raw-fields) ncols)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "malformed record literal: \"~A\"" lit)))
    (dolist (spec sub-specs)
      (multiple-value-bind (cname ctype) (%pg-json-col-spec-parts spec)
        (declare (ignore cname))
        (let ((raw-val (car rest-raw)))
          (setf rest-raw (cdr rest-raw))
          (setf (aref row-vec i)
                (if (null raw-val)
                    (%pg-json-populate-jnode->field
                     (make-jnode :kind :null) nil ctype jsonb-p resolver)
                    (let ((u (string-upcase (pg-trim-ws ctype))))
                      (cond
                        ((string= u "JSON")
                         (%pg-json-parse raw-val "populate_record")
                         raw-val)
                        ((and (string= u "JSONB")
                              (fboundp '%pg-jsonb-parse)
                              (fboundp '%pg-jsonb-render))
                         (funcall '%pg-jsonb-render
                                  (funcall '%pg-jsonb-parse raw-val "populate_record")))
                        (t
                         (%pg-json-populate-jnode->field
                          (make-jnode :kind :string :val raw-val)
                          nil ctype jsonb-p resolver))))))))
      (incf i))
    (%pg-json-format-composite-row row-vec)))

(defun %pg-json-eval-domain-ast-checks (target-type val)
  "Evaluate declarative AST CHECK constraints stored on PG domain TARGET-TYPE
(and its base domains, base-to-derived) against VAL when no compiled CHECK-FN
is already attached to the domain."
  (when (and (postgres-dialect-p)
             (boundp '*current-exec-db*)
             *current-exec-db*
             (fboundp 'find-domain))
    (let* ((db *current-exec-db*)
           (dom (funcall 'find-domain db target-type)))
      (when dom
        (let ((dmht (db-main-domains db nil))
              (dtht (db-temp-domains db nil))
              (visited (make-hash-table :test 'equal))
              (chain nil)
              (cur dom))
          (loop while cur do
            (let ((key (cons (asql-domain-name cur) (asql-domain-temp cur))))
              (when (gethash key visited) (return))
              (setf (gethash key visited) t))
            (push cur chain)
            (let ((bd (asql-domain-base-dep cur)))
              (setq cur
                    (when (and bd (eq (first bd) :domain))
                      (let ((ht (if (third bd) dtht dmht)))
                        (and ht (gethash (second bd) ht)))))))
          (dolist (d chain)
            (when (and (asql-domain-checks d)
                       (null (asql-domain-check-fn d)))
              (let* ((dname (asql-domain-name d))
                     (ec (make-ectx
                          :frame (make-rowframe
                                  :groups (list (make-colgroup
                                                 :alias nil
                                                 :names #("value")
                                                 :values (vector val))))
                          :db db)))
                (dolist (ck (asql-domain-checks d))
                  (let ((v (eval-expr ck ec)))
                    (when (and (not (sql-null-p v)) (not (sql-truthy-p v)))
                      (error 'sql-runtime-error :code "23514"
                             :message (format nil
                                              "value for domain ~A violates check constraint \"~A_check\""
                                              dname dname)))))))))))))

(defun %pg-json-validate-missing-field-domain (ctype val resolve-type)
  "Validate a field's existing/base value VAL against any PG domain constraints
on CTYPE when the corresponding key is absent from the JSON object."
  (let ((resolver (%pg-json-effective-resolve-type resolve-type)))
    (when resolver
      (let ((resolved (funcall resolver ctype)))
        (when (and (consp resolved) (eq (car resolved) :domain))
          (let ((check-fn (third resolved)))
            (when check-fn (funcall check-fn val)))
          (%pg-json-eval-domain-ast-checks ctype val))))))

(defun %pg-json-populate-jnode->field (node src target-type jsonb-p &optional resolve-type)
  "Coerce JSON/JSONB JNODE into a SQL value for TARGET-TYPE per PG populate_record rules."
  (let ((resolver (%pg-json-effective-resolve-type resolve-type)))
    (when resolver
      (let ((resolved (funcall resolver target-type)))
        (when resolved
          (cond
            ((and (consp resolved) (eq (car resolved) :domain))
             (let* ((base-ty (second resolved))
                    (check-fn (third resolved))
                    (val (%pg-json-populate-jnode->field node src base-ty jsonb-p resolver)))
               (when check-fn (funcall check-fn val))
               (%pg-json-eval-domain-ast-checks target-type val)
               (return-from %pg-json-populate-jnode->field val)))
            ((and (consp resolved) (eq (car resolved) :composite))
             (when (eq (jnode-kind node) :null)
               (return-from %pg-json-populate-jnode->field +sql-null+))
             (let ((sub-specs (second resolved)))
               (cond
                 ((eq (jnode-kind node) :object)
                  (return-from %pg-json-populate-jnode->field
                    (%pg-json-format-composite-row
                     (%pg-json-populate-object-row nil node src sub-specs jsonb-p resolver))))
                 ((eq (jnode-kind node) :string)
                  (return-from %pg-json-populate-jnode->field
                    (%pg-json-populate-composite-string (jnode-val node) sub-specs jsonb-p resolver)))
                 (t
                  (error 'sql-runtime-error :code "22023"
                         :message "cannot call populate_composite on a scalar"))))))))))
  (when (eq (jnode-kind node) :null)
    (return-from %pg-json-populate-jnode->field +sql-null+))
  (multiple-value-bind (elem-type array-p) (%pg-json-strip-array-suffix target-type)
    (when array-p
      (return-from %pg-json-populate-jnode->field
        (cond
          ((eq (jnode-kind node) :array)
           (%pg-json-populate-array-jnode node src elem-type jsonb-p resolve-type))
          ((eq (jnode-kind node) :string)
           (%pg-json-populate-array-string (jnode-val node) elem-type resolve-type))
          (t
           (error 'sql-runtime-error :code "22P02"
                  :message "expected JSON array")))))
    (let ((u (string-upcase (pg-trim-ws target-type))))
      (cond
        ((string= u "JSON")
         (%pg-json-jnode->render-text node src jsonb-p))
        ((string= u "JSONB")
         (if jsonb-p
             (funcall '%pg-jsonb-render node)
             (funcall '%pg-jsonb-render
                      (funcall '%pg-jsonb-canonicalize node src))))
        (t
         (%pg-json-coerce-scalar-text
          (%pg-json-jnode->scalar-input-text node src jsonb-p)
          target-type))))))

(defun %pg-json-populate-object-row (base-row obj-node src col-specs jsonb-p &optional resolve-type)
  "Populate one row vector from object JNODE OBJ-NODE and COL-SPECS."
  (let* ((ncols (length col-specs))
         (row (%pg-json-normalize-base-row base-row ncols))
         (ht (%pg-json-object->table obj-node))
         (i 0))
    (dolist (spec col-specs row)
      (multiple-value-bind (cname ctype) (%pg-json-col-spec-parts spec)
        (multiple-value-bind (jval found) (gethash cname ht)
          (if found
              (setf (aref row i)
                    (%pg-json-populate-jnode->field jval src ctype jsonb-p resolve-type))
              (%pg-json-validate-missing-field-domain ctype (aref row i) resolve-type))))
      (incf i))))

(defun %pg-json-populate-record-row-from-node (base-row root src col-specs jsonb-p &optional resolve-type)
  "Shared record-population core from parsed ROOT (or NIL when doc was SQL NULL)."
  (let ((ncols (length col-specs)))
    (when (null root)
      (return-from %pg-json-populate-record-row-from-node
        (%pg-json-normalize-base-row base-row ncols)))
    (case (jnode-kind root)
      (:object
       (%pg-json-populate-object-row base-row root src col-specs jsonb-p resolve-type))
      (:array
       (error 'sql-runtime-error :code "22023"
              :message "cannot call populate_composite on an array"))
      (t
       (error 'sql-runtime-error :code "22023"
              :message "cannot call populate_composite on a scalar")))))

(defun %pg-json-populate-recordset-rows-from-node (base-row root src col-specs jsonb-p fn-name &optional resolve-type)
  "Shared recordset-population core from parsed ROOT (or NIL when doc was SQL NULL)."
  (when (null root)
    (return-from %pg-json-populate-recordset-rows-from-node nil))
  (case (jnode-kind root)
    (:array
     (let ((rows nil))
       (dolist (elem (jnode-items root) (nreverse rows))
         (unless (eq (jnode-kind elem) :object)
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "argument of ~A must be an array of objects" fn-name)))
         (push (%pg-json-populate-object-row base-row elem src col-specs jsonb-p resolve-type)
               rows))))
    (:object
     (error 'sql-runtime-error :code "22023"
            :message (format nil "cannot call ~A on an object" fn-name)))
    (t
     (error 'sql-runtime-error :code "22023"
            :message (format nil "cannot call ~A on a scalar" fn-name)))))

(defun %pg-json-populate-record-row (base-row doc col-specs &key resolve-type)
  "Populate a single record row vector for PG json_populate_record(base, doc)."
  (if (sql-null-p doc)
      (%pg-json-populate-record-row-from-node base-row nil nil col-specs nil resolve-type)
      (multiple-value-bind (root src) (%pg-json-parse doc "json_populate_record")
        (%pg-json-populate-record-row-from-node base-row root src col-specs nil resolve-type))))

(defun %pg-json-populate-recordset-rows (base-row doc col-specs &key resolve-type)
  "Populate a list of record row vectors for PG json_populate_recordset(base, doc)."
  (if (sql-null-p doc)
      nil
      (multiple-value-bind (root src) (%pg-json-parse doc "json_populate_recordset")
        (%pg-json-populate-recordset-rows-from-node
         base-row root src col-specs nil "json_populate_recordset" resolve-type))))

(defun %pg-json-to-record-row (doc col-specs &key resolve-type)
  "Populate a single record row vector for PG json_to_record(doc)."
  (%pg-json-populate-record-row nil doc col-specs :resolve-type resolve-type))

(defun %pg-json-to-recordset-rows (doc col-specs &key resolve-type)
  "Populate a list of record row vectors for PG json_to_recordset(doc)."
  (if (sql-null-p doc)
      nil
      (multiple-value-bind (root src) (%pg-json-parse doc "json_to_recordset")
        (%pg-json-populate-recordset-rows-from-node
         nil root src col-specs nil "json_to_recordset" resolve-type))))

(defun %pg-json-each-rows-from-node (root src text-p jsonb-p)
  "Shared SRF core for json(b)_each / json(b)_each_text."
  (when (null root)
    (return-from %pg-json-each-rows-from-node nil))
  (case (jnode-kind root)
    (:object
     (let ((rows nil))
       (dolist (kv (jnode-items root) (nreverse rows))
         (let* ((v (cdr kv))
                (val (if text-p
                         (%pg-json-jnode->scalar-input-text v src jsonb-p)
                         (%pg-json-jnode->render-text v src jsonb-p))))
           (push (vector (car kv) val) rows)))))
    (:array
     (error 'sql-runtime-error :code "22023"
            :message "cannot deconstruct an array as an object"))
    (t
     (error 'sql-runtime-error :code "22023"
            :message "cannot deconstruct a scalar"))))

(defun %pg-json-array-elements-rows-from-node (root src text-p jsonb-p fn-name)
  "Shared SRF core for json(b)_array_elements / json(b)_array_elements_text."
  (when (null root)
    (return-from %pg-json-array-elements-rows-from-node nil))
  (case (jnode-kind root)
    (:array
     (let ((rows nil))
       (dolist (el (jnode-items root) (nreverse rows))
         (let ((val (if text-p
                        (%pg-json-jnode->scalar-input-text el src jsonb-p)
                        (%pg-json-jnode->render-text el src jsonb-p))))
           (push (vector val) rows)))))
    (:object
     (error 'sql-runtime-error :code "22023"
            :message (format nil "cannot call ~A on a non-array" fn-name)))
    (t
     (error 'sql-runtime-error :code "22023"
            :message (format nil "cannot call ~A on a scalar" fn-name)))))

(defun %pg-json-object-keys-rows-from-node (root fn-name)
  "Shared SRF core for json(b)_object_keys."
  (when (null root)
    (return-from %pg-json-object-keys-rows-from-node nil))
  (case (jnode-kind root)
    (:object
     (let ((rows nil))
       (dolist (kv (jnode-items root) (nreverse rows))
         (push (vector (car kv)) rows))))
    (:array
     (error 'sql-runtime-error :code "22023"
            :message (format nil "cannot call ~A on an array" fn-name)))
    (t
     (error 'sql-runtime-error :code "22023"
            :message (format nil "cannot call ~A on a scalar" fn-name)))))

(defun %pg-json-each-rows (doc &optional text-p)
  "Return list of #(key value) row vectors for PG json_each / json_each_text."
  (if (sql-null-p doc)
      nil
      (multiple-value-bind (root src)
          (%pg-json-parse doc (if text-p "json_each_text" "json_each"))
        (%pg-json-each-rows-from-node root src text-p nil))))

(defun %pg-json-array-elements-rows (doc &optional text-p)
  "Return list of #(value) row vectors for PG json_array_elements / json_array_elements_text."
  (if (sql-null-p doc)
      nil
      (multiple-value-bind (root src)
          (%pg-json-parse doc (if text-p "json_array_elements_text" "json_array_elements"))
        (%pg-json-array-elements-rows-from-node
         root src text-p nil (if text-p "json_array_elements_text" "json_array_elements")))))

(defun %pg-json-object-keys-rows (doc)
  "Return list of #(key) row vectors for PG json_object_keys."
  (if (sql-null-p doc)
      nil
      (multiple-value-bind (root src) (%pg-json-parse doc "json_object_keys")
        (declare (ignore src))
        (%pg-json-object-keys-rows-from-node root "json_object_keys"))))
