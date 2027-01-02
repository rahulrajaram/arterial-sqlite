(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; SQLite 3.45+/3.53.1 JSONB binary codec and scalar functions
;;;; ---------------------------------------------------------------------------
;;;
;;; Binary format (https://sqlite.org/jsonb.html):
;;;   Header byte: (size-code << 4) | element-type
;;;   Element types (lower nibble):
;;;     0 NULL    (size 0)      7 TEXT    (plain UTF-8, no escapes needed)
;;;     1 TRUE    (size 0)      8 TEXTJ   (RFC 8259 JSON-escaped UTF-8)
;;;     2 FALSE   (size 0)      9 TEXT5   (JSON5-escaped UTF-8; decode only)
;;;     3 INT     (ASCII dec)  10 TEXTRAW (raw unescaped UTF-8)
;;;     4 INT5    (JSON5 hex)  11 ARRAY   (concatenated child elements)
;;;     5 FLOAT   (ASCII dec)  12 OBJECT  (concatenated key/value pairs)
;;;     6 FLOAT5  (JSON5 num)  13..15     (reserved)
;;;   Payload size encoding (upper nibble):
;;;     0..11: size directly in upper nibble (0 extra length bytes)
;;;     12:    1-byte unsigned big-endian size follows header
;;;     13:    2-byte unsigned big-endian size follows header
;;;     14:    4-byte unsigned big-endian size follows header
;;;     15:    8-byte unsigned big-endian size follows header
;;;
;;; Exports (in package #:asql.exec):
;;;   (jsonb-scalar-func name args) -> (values result handled-p)
;;;   (jsonb-blob->jnode blob)      -> jnode
;;;   (jnode->jsonb-blob node)      -> (simple-array (unsigned-byte 8) (*))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(jsonb-scalar-func
            jsonb-blob->jnode
            jnode->jsonb-blob
            %pg-to-jsonb-typed
            %pg-jsonb-populate-record-row
            %pg-jsonb-populate-recordset-rows
            %pg-jsonb-populate-record-valid
            %pg-jsonb-to-record-row
            %pg-jsonb-to-recordset-rows
            %pg-jsonb-each-rows
            %pg-jsonb-array-elements-rows
            %pg-jsonb-object-keys-rows)
          '#:asql.exec))

(defconstant +jsonb-null+    0)
(defconstant +jsonb-true+    1)
(defconstant +jsonb-false+   2)
(defconstant +jsonb-int+     3)
(defconstant +jsonb-int5+    4)
(defconstant +jsonb-float+   5)
(defconstant +jsonb-float5+  6)
(defconstant +jsonb-text+    7)
(defconstant +jsonb-textj+   8)
(defconstant +jsonb-text5+   9)
(defconstant +jsonb-textraw+ 10)
(defconstant +jsonb-array+   11)
(defconstant +jsonb-object+  12)

(defconstant +jsonb-max-depth+ 500)

;;; --- Low-level byte buffer and big-endian helpers --------------------------

(defstruct jbuf
  (chunks nil)
  (len 0))

(defun %jbuf-push-bytes (jb bytes)
  (let ((n (length bytes)))
    (when (> n 0)
      (push bytes (jbuf-chunks jb))
      (incf (jbuf-len jb) n)))
  jb)

(defun %jbuf-to-bytes (jb)
  (let* ((total (jbuf-len jb))
         (out (make-octet-vec total))
         (pos 0))
    (dolist (chunk (nreverse (jbuf-chunks jb)) out)
      (let ((n (length chunk)))
        (dotimes (i n)
          (setf (aref out (+ pos i)) (aref chunk i)))
        (incf pos n)))))

(defun %jsonb-u64be-ref (buf off)
  (logior (ash (u32be-ref buf off) 32)
          (u32be-ref buf (+ off 4))))

(defun %jsonb-u64be-set (buf off val)
  (u32be-set buf off (logand (ash val -32) #xffffffff))
  (u32be-set buf (+ off 4) (logand val #xffffffff))
  val)

(defun %jsonb-header-bytes (type size)
  (cond
    ((<= size 11)
     (let ((h (make-octet-vec 1)))
       (setf (aref h 0) (logior (ash size 4) type))
       h))
    ((<= size #xff)
     (let ((h (make-octet-vec 2)))
       (setf (aref h 0) (logior #xc0 type)
             (aref h 1) size)
       h))
    ((<= size #xffff)
     (let ((h (make-octet-vec 3)))
       (setf (aref h 0) (logior #xd0 type))
       (u16be-set h 1 size)
       h))
    ((<= size #xffffffff)
     (let ((h (make-octet-vec 5)))
       (setf (aref h 0) (logior #xe0 type))
       (u32be-set h 1 size)
       h))
    (t
     (let ((h (make-octet-vec 9)))
       (setf (aref h 0) (logior #xf0 type))
       (%jsonb-u64be-set h 1 size)
       h))))

(defun %jbuf-emit-element (jb type payload)
  (%jbuf-push-bytes jb (%jsonb-header-bytes type (length payload)))
  (%jbuf-push-bytes jb payload))

(defun %jbuf-emit-header-only (jb type size)
  (%jbuf-push-bytes jb (%jsonb-header-bytes type size)))

;;; --- String escaping & float formatting for JSONB encoding -----------------

(defun %jsonb-string-needs-escape-p (s)
  (let ((n (length s)))
    (dotimes (i n nil)
      (let ((c (char s i)))
        (when (or (char= c #\")
                  (char= c #\\)
                  (< (char-code c) #x20))
          (return-from %jsonb-string-needs-escape-p t))))))

(defun %jsonb-escape-string (s)
  (with-output-to-string (out)
    (let ((n (length s)))
      (dotimes (i n)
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
            (t (write-char ch out))))))))

(defun %jbuf-emit-string (jb s)
  (if (%jsonb-string-needs-escape-p s)
      (%jbuf-emit-element jb +jsonb-textj+ (string-to-utf8 (%jsonb-escape-string s)))
      (%jbuf-emit-element jb +jsonb-text+ (string-to-utf8 s))))

(defun %jsonb-format-float (x)
  "Format a double-float matching SQLite 3.53.1 JSONB float payloads."
  (let ((d (float x 1.0d0)))
    (cond
      ((not (finite-double-p d))
       (let ((sign (logand (ash (double-to-u64-bits d) -63) 1)))
         (if (= sign 1) "-9.0e+999" "9.0e+999")))
      ((= d 0.0d0) "0.0")
      (t
       (let* ((absd (abs d))
              (raw (if (or (>= absd 1.0d15) (< absd 1.0d-4))
                       (let* ((s (format nil "~E" d))
                              ;; normalize exponent marker and pad 2-digit exp
                              (epos (or (position #\e s) (position #\E s)
                                        (position #\d s) (position #\D s))))
                         (if epos
                             (let* ((mant (subseq s 0 epos))
                                    (exp-str (subseq s (1+ epos)))
                                    (exp-val (parse-integer exp-str)))
                               (when (and (> (length mant) 0)
                                          (char= (char mant (1- (length mant))) #\.))
                                 (setq mant (concatenate 'string mant "0")))
                               (format nil "~Ae~A~2,'0D"
                                       mant
                                       (if (< exp-val 0) "-" "+")
                                       (abs exp-val)))
                             s))
                       (format-sql-float d))))
         ;; Replace any stray d/D marker and ensure decimal point exists
         (setq raw (substitute #\e #\d (substitute #\e #\D raw)))
         raw)))))

;;; --- Encoding: jnode -> JSONB blob -----------------------------------------

(defun %jbuf-emit-jnode (jb node &optional (depth 0))
  (when (> depth +jsonb-max-depth+)
    (error 'sql-runtime-error :message "JSON nesting depth exceeded"))
  (case (jnode-kind node)
    (:null (%jbuf-emit-header-only jb +jsonb-null+ 0))
    (:true (%jbuf-emit-header-only jb +jsonb-true+ 0))
    (:false (%jbuf-emit-header-only jb +jsonb-false+ 0))
    (:int
     (%jbuf-emit-element jb +jsonb-int+
                         (string-to-utf8 (format nil "~D" (jnode-val node)))))
    (:real
     (%jbuf-emit-element jb +jsonb-float+
                         (string-to-utf8 (%jsonb-format-float (jnode-val node)))))
    (:string
     (%jbuf-emit-string jb (jnode-val node)))
    (:array
     (let ((child-buf (make-jbuf)))
       (dolist (it (jnode-items node))
         (%jbuf-emit-jnode child-buf it (1+ depth)))
       (%jbuf-emit-header-only jb +jsonb-array+ (jbuf-len child-buf))
       (%jbuf-push-bytes jb (%jbuf-to-bytes child-buf))))
    (:object
     (let ((child-buf (make-jbuf)))
       (dolist (kv (jnode-items node))
         (%jbuf-emit-string child-buf (car kv))
         (%jbuf-emit-jnode child-buf (cdr kv) (1+ depth)))
       (%jbuf-emit-header-only jb +jsonb-object+ (jbuf-len child-buf))
       (%jbuf-push-bytes jb (%jbuf-to-bytes child-buf))))
    (t (error 'sql-runtime-error :message "invalid jnode kind for JSONB encoding"))))

(defun jnode->jsonb-blob (node)
  "Encode a JNODE tree as a SQLite JSONB binary BLOB."
  (let ((jb (make-jbuf)))
    (%jbuf-emit-jnode jb node 0)
    (%jbuf-to-bytes jb)))

;;; --- Encoding directly from validated JSON text (byte-exact SQLite match) --

(defun %jsonb-scan-string-slice (p)
  "Advance P past a validated JSON string and return (values start end has-escape-p)."
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (start (1+ (jparse-pos p)))
         (i start)
         (has-esc nil))
    (loop while (< i n) do
      (let ((c (char s i)))
        (cond
          ((char= c #\\)
           (setq has-esc t)
           (incf i 2))
          ((char= c #\")
           (setf (jparse-pos p) (1+ i))
           (return-from %jsonb-scan-string-slice (values start i has-esc)))
          (t (incf i)))))
    (jp-fail)))

(defun %jsonb-scan-number (p)
  "Advance P past a validated JSON number and return (values type raw-text)."
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (start (jparse-pos p))
         (i start)
         (is-float nil))
    (when (and (< i n) (char= (char s i) #\-)) (incf i))
    (loop while (and (< i n)
                     (let ((c (char s i)))
                       (or (digit-char-p c)
                           (and (char= c #\.) (setq is-float t))
                           (and (or (char= c #\e) (char= c #\E))
                                (setq is-float t))
                           (char= c #\+)
                           (char= c #\-))))
          do (incf i))
    (setf (jparse-pos p) i)
    (values (if is-float +jsonb-float+ +jsonb-int+)
            (subseq s start i))))

(defun %jbuf-emit-validated-json (jb p)
  (jp-skip-ws p)
  (let* ((s (jparse-src p))
         (i (jparse-pos p))
         (c (char s i)))
    (cond
      ((char= c #\{)
       (setf (jparse-pos p) (1+ i))
       (jp-skip-ws p)
       (let ((child-buf (make-jbuf)))
         (if (char= (char s (jparse-pos p)) #\})
             (incf (jparse-pos p))
             (loop do
               (jp-skip-ws p)
               (multiple-value-bind (ks ke has-esc) (%jsonb-scan-string-slice p)
                 (%jbuf-emit-element child-buf
                                     (if has-esc +jsonb-textj+ +jsonb-text+)
                                     (string-to-utf8 (subseq s ks ke))))
               (jp-skip-ws p)
               (incf (jparse-pos p)) ; ':'
               (%jbuf-emit-validated-json child-buf p)
               (jp-skip-ws p)
               (let ((sep (char s (jparse-pos p))))
                 (incf (jparse-pos p))
                 (when (char= sep #\}) (return)))))
         (%jbuf-emit-header-only jb +jsonb-object+ (jbuf-len child-buf))
         (%jbuf-push-bytes jb (%jbuf-to-bytes child-buf))))
      ((char= c #\[)
       (setf (jparse-pos p) (1+ i))
       (jp-skip-ws p)
       (let ((child-buf (make-jbuf)))
         (if (char= (char s (jparse-pos p)) #\])
             (incf (jparse-pos p))
             (loop do
               (%jbuf-emit-validated-json child-buf p)
               (jp-skip-ws p)
               (let ((sep (char s (jparse-pos p))))
                 (incf (jparse-pos p))
                 (when (char= sep #\]) (return)))))
         (%jbuf-emit-header-only jb +jsonb-array+ (jbuf-len child-buf))
         (%jbuf-push-bytes jb (%jbuf-to-bytes child-buf))))
      ((char= c #\")
       (multiple-value-bind (ks ke has-esc) (%jsonb-scan-string-slice p)
         (%jbuf-emit-element jb
                             (if has-esc +jsonb-textj+ +jsonb-text+)
                             (string-to-utf8 (subseq s ks ke)))))
      ((char= c #\t)
       (setf (jparse-pos p) (+ i 4))
       (%jbuf-emit-header-only jb +jsonb-true+ 0))
      ((char= c #\f)
       (setf (jparse-pos p) (+ i 5))
       (%jbuf-emit-header-only jb +jsonb-false+ 0))
      ((char= c #\n)
       (setf (jparse-pos p) (+ i 4))
       (%jbuf-emit-header-only jb +jsonb-null+ 0))
      (t
       (multiple-value-bind (num-type num-text) (%jsonb-scan-number p)
         (%jbuf-emit-element jb num-type (string-to-utf8 num-text)))))))

(defun %jsonb-encode-json-text (text)
  "Strictly validate RFC 8259 TEXT, then emit byte-exact SQLite JSONB BLOB."
  (json-parse-document text)
  (let ((jb (make-jbuf))
        (p (make-jparse :src text :pos 0 :len (length text))))
    (%jbuf-emit-validated-json jb p)
    (%jbuf-to-bytes jb)))

;;; --- Decoding: JSONB blob -> jnode -----------------------------------------

(defun %jsonb-read-header (blob pos limit)
  "Return (values type payload-start payload-end) or signal JP-FAIL."
  (when (>= pos limit) (jp-fail))
  (let* ((hdr (aref blob pos))
         (type (logand hdr #x0f))
         (sz-code (ash hdr -4))
         (pstart 0)
         (plen 0))
    (cond
      ((<= sz-code 11)
       (setq pstart (1+ pos) plen sz-code))
      ((= sz-code 12)
       (when (> (+ pos 2) limit) (jp-fail))
       (setq pstart (+ pos 2) plen (aref blob (1+ pos))))
      ((= sz-code 13)
       (when (> (+ pos 3) limit) (jp-fail))
       (setq pstart (+ pos 3) plen (u16be-ref blob (1+ pos))))
      ((= sz-code 14)
       (when (> (+ pos 5) limit) (jp-fail))
       (setq pstart (+ pos 5) plen (u32be-ref blob (1+ pos))))
      (t
       (when (> (+ pos 9) limit) (jp-fail))
       (setq pstart (+ pos 9) plen (%jsonb-u64be-ref blob (1+ pos)))))
    (when (> plen (- limit pstart)) (jp-fail))
    (values type pstart (+ pstart plen))))

(defun %jsonb-decode-utf8 (blob start end)
  (handler-case (utf8-to-string blob start end)
    (error () (jp-fail))))

(defun %jsonb-decode-int (text)
  (let* ((n (length text))
         (i 0))
    (when (= n 0) (jp-fail))
    (when (char= (char text i) #\-) (incf i))
    (when (>= i n) (jp-fail))
    (cond
      ((char= (char text i) #\0)
       (incf i)
       (when (< i n) (jp-fail)))
      ((and (>= (char-code (char text i)) 49) (<= (char-code (char text i)) 57))
       (loop while (< i n) do
         (unless (digit-char-p (char text i)) (jp-fail))
         (incf i)))
      (t (jp-fail)))
    (let ((v (handler-case (parse-integer text) (error () (jp-fail)))))
      (if (or (> v 9223372036854775807) (< v -9223372036854775808))
          (make-jnode :kind :real :val (float v 1.0d0))
          (make-jnode :kind :int :val v)))))

(defun %jsonb-decode-int5 (text)
  "Decode JSON5 hex integer payload (e.g. '0xA', '0Xff', '-0xA'); reject '+0xA', '0x', '-0x'."
  (let* ((n (length text))
         (i 0)
         (neg nil))
    (when (and (< i n) (char= (char text i) #\-))
      (setq neg t)
      (incf i))
    (when (or (> (+ i 3) n)
              (not (char= (char text i) #\0))
              (not (let ((c (char text (1+ i)))) (or (char= c #\x) (char= c #\X)))))
      (jp-fail))
    (incf i 2)
    (let ((v 0))
      (do ((k i (1+ k)))
          ((>= k n)
           (when neg (setq v (- v)))
           (if (or (> v 9223372036854775807) (< v -9223372036854775808))
               (make-jnode :kind :real :val (float v 1.0d0))
               (make-jnode :kind :int :val v)))
        (let ((d (digit-char-p (char text k) 16)))
          (when (null d) (jp-fail))
          (setq v (+ (* v 16) d)))))))

(defun %jsonb-validate-json-number (text)
  "Validate strict RFC 8259 number syntax without triggering float overflow."
  (let* ((n (length text))
         (i 0))
    (when (and (< i n) (char= (char text i) #\-)) (incf i))
    (when (>= i n) (jp-fail))
    (cond
      ((char= (char text i) #\0) (incf i))
      ((and (>= (char-code (char text i)) 49) (<= (char-code (char text i)) 57))
       (incf i)
       (loop while (and (< i n) (digit-char-p (char text i))) do (incf i)))
      (t (jp-fail)))
    (when (and (< i n) (char= (char text i) #\.))
      (incf i)
      (let ((ds i))
        (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
        (when (= i ds) (jp-fail))))
    (when (and (< i n) (let ((c (char text i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (when (and (< i n) (let ((c (char text i))) (or (char= c #\+) (char= c #\-))))
        (incf i))
      (let ((ds i))
        (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
        (when (= i ds) (jp-fail))))
    (unless (= i n) (jp-fail))))

(defun %jsonb-decode-float (text)
  (%jsonb-validate-json-number text)
  (let ((*read-default-float-format* 'double-float))
    (handler-case
        (let ((v (float (read-from-string text) 1.0d0)))
          (if (finite-double-p v)
              (make-jnode :kind :real :val v)
              (error 'sql-unsupported-error :code "0A000"
                     :message "non-finite JSON float is not supported on this runtime")))
      (asql-error (c) (error c))
      (error ()
        (if (member (%jp-classify-float-range text) '(:zero :underflow))
            (make-jnode :kind :real :val 0.0d0)
            (error 'sql-unsupported-error :code "0A000"
                   :message "non-finite JSON float is not supported on this runtime"))))))

(defun %jsonb-decode-float5 (text)
  "Decode JSON5 float payloads matching SQLite 3.53.1 jsonb_extract().
Rejects 'Infinity', '+Infinity', '-Infinity', 'NaN', '.', '+.', '-.', '+-5', '+.5', '+1.'.
Accepts '.5', '-.5', '1.', '1.e5', '-1.e5', '+1.0', etc."
  (let* ((n (length text))
         (i 0)
         (has-plus nil))
    (when (= n 0) (jp-fail))
    (cond
      ((char= (char text i) #\+) (setq has-plus t) (incf i))
      ((char= (char text i) #\-) (incf i)))
    (when (>= i n) (jp-fail))
    (let ((c (char text i)))
      (cond
        ((char= c #\.)
         ;; Reject '+.5', '+.', '-.', '.'
         (when has-plus (jp-fail))
         (incf i)
         (let ((ds i))
           (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
           (when (= i ds) (jp-fail))))
        ((digit-char-p c)
         (incf i)
         (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
         (when (and (< i n) (char= (char text i) #\.))
           (incf i)
           (let ((ds i))
             (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
             ;; Reject '+1.' (trailing dot with no fraction digits after leading '+')
             (when (and has-plus (= i ds)) (jp-fail)))))
        (t (jp-fail))))
    (when (and (< i n) (let ((c (char text i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (when (and (< i n) (let ((c (char text i))) (or (char= c #\+) (char= c #\-))))
        (incf i))
      (let ((ds i))
        (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
        (when (= i ds) (jp-fail))))
    (unless (= i n) (jp-fail))
    ;; Normalize validated JSON5 float into strict RFC 8259 form
    (let* ((s (if has-plus (subseq text 1) text))
           (slen (length s))
           (norm (with-output-to-string (out)
                   (let ((k 0))
                     (when (and (< k slen) (char= (char s k) #\-))
                       (write-char #\- out)
                       (incf k))
                     (when (and (< k slen) (char= (char s k) #\.))
                       (write-char #\0 out))
                     (loop while (< k slen) do
                       (let ((ch (char s k)))
                         (write-char ch out)
                         (incf k)
                         (when (and (char= ch #\.)
                                    (or (>= k slen)
                                        (let ((nx (char s k)))
                                          (or (char= nx #\e) (char= nx #\E)))))
                           (write-char #\0 out))))))))
      ;; Strip leading redundant zeros in integer part (e.g. '00.5' -> fail? keep strict)
      (%jsonb-decode-float norm))))

(defun %jsonb-hex2 (s i n)
  (when (> (+ i 2) n) (jp-fail))
  (let ((d1 (digit-char-p (char s i) 16))
        (d2 (digit-char-p (char s (1+ i)) 16)))
    (when (or (null d1) (null d2)) (jp-fail))
    (values (+ (* d1 16) d2) (+ i 2))))

(defun %jsonb-unescape-text5 (raw)
  "Decode JSON5 string escape sequences (\\xHH, \\', \\v, \\0, line continuations, \\uXXXX)."
  (let ((n (length raw))
        (i 0)
        (acc nil))
    (loop while (< i n) do
      (let ((c (char raw i)))
        (cond
          ((char= c #\\)
           (incf i)
           (when (>= i n) (jp-fail))
           (let ((e (char raw i)))
             (incf i)
             (cond
               ((char= e #\") (push #\" acc))
               ((char= e #\') (push #\' acc))
               ((char= e #\\) (push #\\ acc))
               ((char= e #\/) (push #\/ acc))
               ((char= e #\b) (push (code-char 8) acc))
               ((char= e #\f) (push (code-char 12) acc))
               ((char= e #\n) (push #\Newline acc))
               ((char= e #\r) (push #\Return acc))
               ((char= e #\t) (push #\Tab acc))
               ((char= e #\v) (push (code-char 11) acc))
               ((char= e #\0) (push (code-char 0) acc))
               ((char= e #\Newline) nil)
               ((char= e #\Return)
                (when (and (< i n) (char= (char raw i) #\Newline)) (incf i)))
               ((char= e #\x)
                (multiple-value-bind (code i2) (%jsonb-hex2 raw i n)
                  (setq i i2)
                  (push (char-from-codepoint code) acc)))
               ((char= e #\u)
                (multiple-value-bind (code i2) (jp-hex4 raw i n)
                  (setq i i2)
                  (cond
                    ((<= #xd800 code #xdbff)
                     (multiple-value-bind (low i3) (jp-peek-u raw i n)
                       (if (and low (<= #xdc00 low #xdfff))
                           (progn
                             (setq i i3)
                             (push (char-from-codepoint
                                    (+ #x10000
                                       (ash (- code #xd800) 10)
                                       (- low #xdc00)))
                                   acc))
                           (push (char-from-codepoint #xfffd) acc))))
                    ((<= #xdc00 code #xdfff)
                     (push (char-from-codepoint #xfffd) acc))
                    (t (push (char-from-codepoint code) acc)))))
               (t (jp-fail)))))
          (t (push c acc) (incf i)))))
    (dt-chars-to-text (nreverse acc))))

(defun %jsonb-unescape-textj (raw)
  (let* ((wrapped (concatenate 'string "\"" raw "\""))
         (p (make-jparse :src wrapped :pos 0 :len (length wrapped)))
         (str (jp-parse-string-raw p)))
    (unless (= (jparse-pos p) (jparse-len p)) (jp-fail))
    str))

(defun %jsonb-decode-string-element (blob pos limit)
  "Decode a JSONB string element (types 7, 8, 9, 10) for an object key."
  (multiple-value-bind (type pstart pend) (%jsonb-read-header blob pos limit)
    (cond
      ((or (= type +jsonb-text+) (= type +jsonb-textraw+))
       (values (%jsonb-decode-utf8 blob pstart pend) pend))
      ((= type +jsonb-textj+)
       (values (%jsonb-unescape-textj (%jsonb-decode-utf8 blob pstart pend)) pend))
      ((= type +jsonb-text5+)
       (values (%jsonb-unescape-text5 (%jsonb-decode-utf8 blob pstart pend)) pend))
      (t (jp-fail)))))

(defun %jsonb-decode-at (blob pos limit depth)
  (when (> depth +jsonb-max-depth+) (jp-fail))
  (multiple-value-bind (type pstart pend) (%jsonb-read-header blob pos limit)
    (let ((plen (- pend pstart)))
      (cond
        ((= type +jsonb-null+)
         (unless (= plen 0) (jp-fail))
         (values (make-jnode :kind :null) pend))
        ((= type +jsonb-true+)
         (unless (= plen 0) (jp-fail))
         (values (make-jnode :kind :true) pend))
        ((= type +jsonb-false+)
         (unless (= plen 0) (jp-fail))
         (values (make-jnode :kind :false) pend))
        ((= type +jsonb-int+)
         (values (%jsonb-decode-int (%jsonb-decode-utf8 blob pstart pend)) pend))
        ((= type +jsonb-int5+)
         (values (%jsonb-decode-int5 (%jsonb-decode-utf8 blob pstart pend)) pend))
        ((= type +jsonb-float+)
         (values (%jsonb-decode-float (%jsonb-decode-utf8 blob pstart pend)) pend))
        ((= type +jsonb-float5+)
         (values (%jsonb-decode-float5 (%jsonb-decode-utf8 blob pstart pend)) pend))
        ((or (= type +jsonb-text+) (= type +jsonb-textraw+))
         (values (make-jnode :kind :string :val (%jsonb-decode-utf8 blob pstart pend)) pend))
        ((= type +jsonb-textj+)
         (values (make-jnode :kind :string
                             :val (%jsonb-unescape-textj (%jsonb-decode-utf8 blob pstart pend)))
                 pend))
        ((= type +jsonb-text5+)
         (values (make-jnode :kind :string
                             :val (%jsonb-unescape-text5 (%jsonb-decode-utf8 blob pstart pend)))
                 pend))
        ((= type +jsonb-array+)
         (let ((cur pstart)
               (items nil))
           (loop while (< cur pend) do
             (multiple-value-bind (child next)
                 (%jsonb-decode-at blob cur pend (1+ depth))
               (push child items)
               (setq cur next)))
           (unless (= cur pend) (jp-fail))
           (values (make-jnode :kind :array :items (nreverse items)) pend)))
        ((= type +jsonb-object+)
         (let ((cur pstart)
               (items nil))
           (loop while (< cur pend) do
             (multiple-value-bind (key after-key)
                 (%jsonb-decode-string-element blob cur pend)
               (when (>= after-key pend) (jp-fail))
               (multiple-value-bind (val after-val)
                   (%jsonb-decode-at blob after-key pend (1+ depth))
                 (push (cons key val) items)
                 (setq cur after-val))))
           (unless (= cur pend) (jp-fail))
           (values (make-jnode :kind :object :items (nreverse items)) pend)))
        (t (jp-fail))))))

(defun jsonb-blob->jnode (blob)
  "Strictly decode a SQLite JSONB binary BLOB into a JNODE tree.
Signals SQL-RUNTIME-ERROR ('malformed JSON') on any invalid or truncated blob."
  (unless (and (sql-blob-p blob) (> (length blob) 0))
    (jp-fail))
  (multiple-value-bind (node next)
      (%jsonb-decode-at blob 0 (length blob) 0)
    (unless (= next (length blob)) (jp-fail))
    node))

(defun %jsonb-try-decode (blob)
  "Return (values jnode t) if BLOB is a valid JSONB value, else (values nil nil).
Propagates SQL-UNSUPPORTED-ERROR instead of silently falling through to UTF-8."
  (handler-case (values (jsonb-blob->jnode blob) t)
    (sql-runtime-error () (values nil nil))))

;;; --- Input coercion helpers ------------------------------------------------

(defun %jsonb-parse-doc-arg (v)
  "Parse a document argument (JSONB blob, UTF-8 JSON blob, or SQL value as JSON text)."
  (if (sql-blob-p v)
      (multiple-value-bind (node ok) (%jsonb-try-decode v)
        (if ok
            node
            (let ((text (handler-case (utf8-to-string v)
                          (error () (jp-fail)))))
              (json-parse-document text))))
      (json-parse-document (sql-to-text v))))

(defun %jsonb-sql->jnode (v)
  "Convert a SQL value argument into a JNODE; valid JSONB blobs embed directly,
non-JSONB blobs raise 'JSON cannot hold BLOB values'."
  (if (sql-blob-p v)
      (multiple-value-bind (node ok) (%jsonb-try-decode v)
        (if ok
            node
            (error 'sql-runtime-error :message "JSON cannot hold BLOB values")))
      (%sql->jnode v)))

(defun %jsonb-parse-path (path-val)
  "Parse a JSON path, rejecting signed literal array indices like '$[+0]' or '$[-1]'."
  (let* ((text (sql-to-text path-val))
         (n (length text))
         (i 0))
    (loop while (< i n) do
      (let ((c (char text i)))
        (cond
          ((and (char= c #\.) (< (1+ i) n) (char= (char text (1+ i)) #\"))
           (incf i 2)
           (loop while (< i n) do
             (let ((cc (char text i)))
               (cond ((char= cc #\\) (incf i 2))
                     ((char= cc #\") (incf i) (return))
                     (t (incf i))))))
          ((char= c #\[)
           (incf i)
           (when (and (< i n) (let ((cc (char text i))) (or (char= cc #\+) (char= cc #\-))))
             (jp-path-fail text)))
          (t (incf i)))))
    (values (jp-parse-path text) text)))

(defun %jsonb-eval-path (root steps)
  "Evaluate STEPS for jsonb_extract(): '$[#]' yields NIL (NULL) as in SQLite 3.53.1."
  (let ((cur root))
    (dolist (st steps cur)
      (cond
        ((eq (car st) :key)
         (setq cur
               (when (eq (jnode-kind cur) :object)
                 (dolist (kv (jnode-items cur) nil)
                   (when (string= (car kv) (cdr st))
                     (return (cdr kv)))))))
        ((eq (car st) :index)
         (setq cur
               (when (eq (jnode-kind cur) :array)
                 (let ((k (cdr st)))
                   (when (>= k 0) (nth k (jnode-items cur)))))))
        ((eq (car st) :last)
         (setq cur
               (when (eq (jnode-kind cur) :array)
                 (let* ((items (jnode-items cur))
                        (k (cdr st))
                        (idx (- (length items) k)))
                   (when (and (> k 0) (>= idx 0)) (nth idx items))))))
        ((eq (car st) :count)
         (return-from %jsonb-eval-path nil))
        (t (return-from %jsonb-eval-path nil)))
      (when (null cur) (return-from %jsonb-eval-path nil)))))

;;; --- Mutation helpers (matching SQLite 3.53.1 semantics) -------------------

(defun %jsonb-remove-first-key (items key)
  (let ((acc nil)
        (removed nil))
    (dolist (kv items (nreverse acc))
      (if (and (not removed) (string= (car kv) key))
          (setq removed t)
          (push kv acc)))))

(defun %jsonb-replace-first-key (items key new-val)
  (let ((acc nil)
        (replaced nil))
    (dolist (kv items (values (nreverse acc) replaced))
      (if (and (not replaced) (string= (car kv) key))
          (progn
            (push (cons key new-val) acc)
            (setq replaced t))
          (push kv acc)))))

(defun %jsonb-replace-nth (items idx new-val)
  (let ((acc nil)
        (i 0))
    (dolist (it items (nreverse acc))
      (push (if (= i idx) new-val it) acc)
      (incf i))))

(defun %jsonb-insert-nth (items idx new-val)
  (let ((acc nil)
        (i 0)
        (inserted nil))
    (dolist (it items)
      (when (= i idx)
        (push new-val acc)
        (setq inserted t))
      (push it acc)
      (incf i))
    (unless inserted
      (push new-val acc))
    (nreverse acc)))

(defun %jsonb-delete-nth (items idx)
  (let ((acc nil)
        (i 0))
    (dolist (it items (nreverse acc))
      (unless (= i idx)
        (push it acc))
      (incf i))))

(defun %jsonb-snoc (items x)
  "Return a new list with X appended to ITEMS without mutating ITEMS."
  (let ((acc nil))
    (dolist (it items) (push it acc))
    (push x acc)
    (nreverse acc)))

(defun %jsonb-make-intermediate (next-step)
  (if (eq (car next-step) :key)
      (make-jnode :kind :object :items nil)
      (make-jnode :kind :array :items nil)))

(defun %jsonb-mutate (node steps mode val path-str)
  "Apply MODE (:set :insert :replace :array-insert :remove) at STEPS on NODE.
Returns (values new-node changed-p). For :remove at root '$', NEW-NODE is NIL."
  (when (null steps)
    (return-from %jsonb-mutate
      (cond ((eq mode :remove) (values nil t))
            ((or (eq mode :replace) (eq mode :set)) (values val t))
            (t (values node nil)))))
  (let ((st (first steps))
        (rest-steps (rest steps))
        (create-p (or (eq mode :set) (eq mode :insert) (eq mode :array-insert))))
    (cond
      ((and (eq (car st) :key) (eq (jnode-kind node) :object))
       (let* ((key (cdr st))
              (items (jnode-items node))
              (hit (assoc key items :test #'string=)))
         (cond
           ((null rest-steps)
            (cond
              ((eq mode :array-insert)
               (error 'sql-runtime-error
                      :message (format nil "not an array element: '~A'" path-str)))
              ((eq mode :remove)
               (if hit
                   (values (make-jnode :kind :object
                                       :items (%jsonb-remove-first-key items key))
                           t)
                   (values node nil)))
              (hit
               (if (or (eq mode :set) (eq mode :replace))
                   (values (make-jnode :kind :object
                                       :items (%jsonb-replace-first-key items key val))
                           t)
                   (values node nil)))
              (t
               (if (or (eq mode :set) (eq mode :insert))
                   (values (make-jnode :kind :object
                                       :items (%jsonb-snoc items (cons key val)))
                           t)
                   (values node nil)))))
           (hit
            (multiple-value-bind (new-child changed)
                (%jsonb-mutate (cdr hit) rest-steps mode val path-str)
              (if changed
                  (values (make-jnode :kind :object
                                      :items (%jsonb-replace-first-key items key new-child))
                          t)
                  (values node nil))))
           (create-p
            (multiple-value-bind (new-child changed)
                (%jsonb-mutate (%jsonb-make-intermediate (first rest-steps))
                               rest-steps mode val path-str)
              (if changed
                  (values (make-jnode :kind :object
                                      :items (%jsonb-snoc items (cons key new-child)))
                          t)
                  (values node nil))))
           (t (values node nil)))))
      ((and (eq (car st) :count) (eq (jnode-kind node) :array) (null rest-steps))
       (if create-p
           (values (make-jnode :kind :array
                               :items (%jsonb-snoc (jnode-items node) val))
                   t)
           (values node nil)))
      ((and (or (eq (car st) :index) (eq (car st) :last))
            (eq (jnode-kind node) :array))
       (let* ((items (jnode-items node))
              (len (length items))
              (idx (if (eq (car st) :index) (cdr st) (- len (cdr st)))))
         (cond
           ((null rest-steps)
            (cond
              ((eq mode :array-insert)
               (if (and (>= idx 0) (<= idx len))
                   (values (make-jnode :kind :array
                                       :items (%jsonb-insert-nth items idx val))
                           t)
                   (values node nil)))
              ((and (>= idx 0) (< idx len))
               (cond
                 ((eq mode :remove)
                  (values (make-jnode :kind :array
                                      :items (%jsonb-delete-nth items idx))
                          t))
                 ((or (eq mode :set) (eq mode :replace))
                  (values (make-jnode :kind :array
                                      :items (%jsonb-replace-nth items idx val))
                          t))
                 (t (values node nil))))
              ((and (= idx len) (or (eq mode :set) (eq mode :insert)))
               (values (make-jnode :kind :array
                                   :items (%jsonb-snoc items val))
                       t))
              (t (values node nil))))
           ((and (>= idx 0) (< idx len))
            (multiple-value-bind (new-child changed)
                (%jsonb-mutate (nth idx items) rest-steps mode val path-str)
              (if changed
                  (values (make-jnode :kind :array
                                      :items (%jsonb-replace-nth items idx new-child))
                          t)
                  (values node nil))))
           ((and (= idx len) create-p)
            (multiple-value-bind (new-child changed)
                (%jsonb-mutate (%jsonb-make-intermediate (first rest-steps))
                               rest-steps mode val path-str)
              (if changed
                  (values (make-jnode :kind :array
                                      :items (%jsonb-snoc items new-child))
                          t)
                  (values node nil))))
           (t (values node nil)))))
      (t (values node nil)))))

;;; --- The 10 SQLite JSONB scalar functions ----------------------------------

(defun fn-jsonb (args)
  (require-exact-args "jsonb" args 1)
  (let ((arg (first args)))
    (cond
      ((sql-null-p arg) +sql-null+)
      ((sql-blob-p arg)
       (multiple-value-bind (node ok) (%jsonb-try-decode arg)
         (declare (ignore node))
         (if ok
             arg
             (let ((text (handler-case (utf8-to-string arg)
                           (error () (jp-fail)))))
               (%jsonb-encode-json-text text)))))
      (t (%jsonb-encode-json-text (sql-to-text arg))))))

(defun fn-jsonb-array (args)
  (let ((items nil))
    (dolist (a args) (push (%jsonb-sql->jnode a) items))
    (jnode->jsonb-blob (make-jnode :kind :array :items (nreverse items)))))

(defun fn-jsonb-object (args)
  (when (postgres-dialect-p)
    (return-from fn-jsonb-object (%fn-jsonb-object-pg args)))
  (when (oddp (length args))
    (error 'sql-runtime-error :code "42725"
           :message "json_object() requires an even number of arguments"))
  (let ((items nil)
        (cur args))
    (loop while cur do
      (let ((k (first cur))
            (v (second cur)))
        (when (not (stringp k))
          (error 'sql-runtime-error :code "22004"
                 :message "json_object() labels must be TEXT"))
        (push (cons k (%jsonb-sql->jnode v)) items)
        (setq cur (cddr cur))))
    (jnode->jsonb-blob (make-jnode :kind :object :items (nreverse items)))))

(defun %jsonb-extract-single-sql (node)
  (if (null node)
      +sql-null+
      (case (jnode-kind node)
        (:string (jnode-val node))
        (:int (jnode-val node))
        (:real (jnode-val node))
        (:true 1)
        (:false 0)
        (:null +sql-null+)
        ((:object :array) (jnode->jsonb-blob node))
        (t +sql-null+))))

(defun fn-jsonb-extract (args)
  (when (< (length args) 2)
    (return-from fn-jsonb-extract +sql-null+))
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let ((root (%jsonb-parse-doc-arg (first args)))
                (paths (rest args)))
            (if (= (length paths) 1)
                (%jsonb-extract-single-sql
                 (%jsonb-eval-path root (%jsonb-parse-path (first paths))))
                (let ((items nil))
                  (dolist (p paths)
                    (let ((node (%jsonb-eval-path root (%jsonb-parse-path p))))
                      (push (or node (make-jnode :kind :null)) items)))
                  (jnode->jsonb-blob (make-jnode :kind :array :items (nreverse items))))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "jsonb_extract(): ~A" e))))))

(defun %fn-jsonb-edit (name args mode)
  (require-min-args name args 1)
  (when (sql-null-p (first args)) (return-from %fn-jsonb-edit +sql-null+))
  (let* ((root (%jsonb-parse-doc-arg (first args)))
         (pairs (rest args)))
    (when (oddp (length pairs))
      (error 'sql-runtime-error :code "42725"
             :message (format nil "~A() needs an odd number of arguments" name)))
    (loop while pairs do
      (let ((p (first pairs))
            (v (second pairs)))
        (unless (sql-null-p p)
          (multiple-value-bind (steps path-str) (%jsonb-parse-path p)
            (multiple-value-bind (new-root changed)
                (%jsonb-mutate root steps mode (%jsonb-sql->jnode v) path-str)
              (when changed (setq root new-root)))))
        (setq pairs (cddr pairs))))
    (jnode->jsonb-blob root)))

(defun fn-jsonb-set (args)
  (if (postgres-dialect-p)
      (%fn-jsonb-set-pg args)
      (%fn-jsonb-edit "jsonb_set" args :set)))

(defun fn-jsonb-insert (args)
  (if (postgres-dialect-p)
      (%fn-jsonb-insert-pg args)
      (%fn-jsonb-edit "jsonb_insert" args :insert)))

(defun fn-jsonb-replace (args) (%fn-jsonb-edit "jsonb_replace" args :replace))
(defun fn-jsonb-array-insert (args) (%fn-jsonb-edit "jsonb_array_insert" args :array-insert))

(defun fn-jsonb-remove (args)
  (require-min-args "jsonb_remove" args 1)
  (when (sql-null-p (first args)) (return-from fn-jsonb-remove +sql-null+))
  (let ((root (%jsonb-parse-doc-arg (first args))))
    (dolist (p (rest args))
      (when (sql-null-p p)
        (return-from fn-jsonb-remove +sql-null+))
      (multiple-value-bind (steps path-str) (%jsonb-parse-path p)
        (multiple-value-bind (new-root changed)
            (%jsonb-mutate root steps :remove nil path-str)
          (when changed
            (setq root new-root)
            (when (null root)
              (return-from fn-jsonb-remove +sql-null+))))))
    (jnode->jsonb-blob root)))

(defun %jsonb-merge-patch (target patch)
  "Non-mutating RFC 7396 merge patch using SQLite first-match duplicate-key semantics."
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
                  (setq base (%jsonb-remove-first-key base k))
                  (setq tail (last base)))
                (let ((hit (assoc k base :test #'string=)))
                  (if hit
                      (progn
                        (setq base (%jsonb-replace-first-key base k
                                                             (%jsonb-merge-patch (cdr hit) pv)))
                        (setq tail (last base)))
                      (let ((cell (list (cons k (%jsonb-merge-patch
                                                 (make-jnode :kind :object :items nil)
                                                 pv)))))
                        (if tail
                            (setf (cdr tail) cell
                                  tail cell)
                            (setf base cell
                                  tail cell))))))))
        (make-jnode :kind :object :items base))))

(defun fn-jsonb-patch (args)
  (require-exact-args "jsonb_patch" args 2)
  (if (builtin-null-arg-p args)
      +sql-null+
      (jnode->jsonb-blob (%jsonb-merge-patch (%jsonb-parse-doc-arg (first args))
                                             (%jsonb-parse-doc-arg (second args))))))

;;; --- PostgreSQL 17.12 JSONB parity helpers & scalar functions ---------------

(defun %pg-check-numeric-bounds (int-len nz rlen frac-len signed-exp)
  "Enforce PostgreSQL 17.12 NUMERIC bounds: max dscale 16383 and max dweight 131071."
  (let ((scale (max 0 (- frac-len signed-exp))))
    (when (> scale 16383)
      (error 'sql-runtime-error :code "22003"
             :message "value out of range: numeric overflow")))
  (when (< nz rlen)
    (let ((dweight (+ (- int-len nz 1) signed-exp)))
      (when (> dweight 131071)
        (error 'sql-runtime-error :code "22003"
               :message "value out of range: numeric overflow")))))

(defun %pg-jsonb-parse-num (text)
  "Parse validated JSON number TEXT into exact base-10 PG numeric representation:
(neg-p digits scale extra-zeros). Signals 22003 when exponent/scale exceeds PG limits."
  (let* ((n (length text))
         (i 0)
         (neg-p nil)
         (int-start 0)
         (int-end 0)
         (frac-start 0)
         (frac-end 0)
         (exp-val 0)
         (exp-neg nil))
    (when (and (< i n) (char= (char text i) #\-))
      (setq neg-p t)
      (incf i))
    (setq int-start i)
    (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
    (setq int-end i)
    (when (and (< i n) (char= (char text i) #\.))
      (incf i)
      (setq frac-start i)
      (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
      (setq frac-end i))
    (when (and (< i n) (let ((c (char text i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (when (< i n)
        (cond ((char= (char text i) #\-) (setq exp-neg t) (incf i))
              ((char= (char text i) #\+) (incf i))))
      (loop while (< i n) do
        (let ((d (digit-char-p (char text i))))
          (when d
            (setq exp-val (+ (* exp-val 10) d))
            (when (>= exp-val 1073741824)
              (error 'sql-runtime-error :code "22003"
                     :message "value out of range: numeric overflow"))))
        (incf i)))
    (let* ((signed-exp (if exp-neg (- exp-val) exp-val))
           (int-len (- int-end int-start))
           (f (- frac-end frac-start))
           (raw-digits (concatenate 'string
                                    (subseq text int-start int-end)
                                    (subseq text frac-start frac-end)))
           (rlen (length raw-digits))
           (nz 0))
      (loop while (and (< nz rlen) (char= (char raw-digits nz) #\0)) do (incf nz))
      (%pg-check-numeric-bounds int-len nz rlen f signed-exp)
      (if (= nz rlen)
          (list nil "0" (max 0 (- f signed-exp)) 0)
          (let* ((sig (subseq raw-digits nz))
                 (shift (- f signed-exp)))
            (if (<= shift 0)
                (list neg-p sig 0 (- shift))
                (list neg-p sig shift 0)))))))

(defun %pg-jsonb-format-num (num)
  "Render exact PG numeric tuple (neg-p digits scale extra-zeros) to string."
  (let ((neg-p (first num))
        (digits (second num))
        (scale (third num))
        (extra (fourth num)))
    (with-output-to-string (out)
      (when neg-p (write-char #\- out))
      (cond
        ((= scale 0)
         (write-string digits out)
         (dotimes (k extra) (write-char #\0 out)))
        ((string= digits "0")
         (write-string "0." out)
         (dotimes (k scale) (write-char #\0 out)))
        (t
         (let ((dlen (length digits)))
           (if (<= dlen scale)
               (progn
                 (write-string "0." out)
                 (dotimes (k (- scale dlen)) (write-char #\0 out))
                 (write-string digits out))
               (let ((split (- dlen scale)))
                 (write-string digits out :end split)
                 (write-char #\. out)
                 (write-string digits out :start split)))))))))

(defun %pg-jsonb-num-norm (num)
  "Normalize PG numeric tuple to (neg-p sig-digits pow10) for exact equality."
  (let ((neg-p (first num))
        (digits (second num))
        (scale (third num))
        (extra (fourth num)))
    (if (string= digits "0")
        (list nil "0" 0)
        (let ((end (length digits)))
          (loop while (and (> end 0) (char= (char digits (1- end)) #\0)) do (decf end))
          (let ((stripped (- (length digits) end)))
            (list neg-p
                  (subseq digits 0 end)
                  (if (= scale 0)
                      (+ extra stripped)
                      (- stripped scale))))))))

(defun %pg-jsonb-num-equal-p (n1 n2)
  (let ((a (%pg-jsonb-num-norm n1))
        (b (%pg-jsonb-num-norm n2)))
    (and (eq (first a) (first b))
         (= (third a) (third b))
         (string= (second a) (second b)))))

(defun %pg-jsonb-key< (a b)
  "PG jsonb object key ordering: UTF-8 byte length ascending, then bytewise memcmp."
  (let* ((ba (string-to-utf8 a))
         (bb (string-to-utf8 b))
         (la (length ba))
         (lb (length bb)))
    (cond
      ((< la lb) t)
      ((> la lb) nil)
      (t
       (dotimes (i la nil)
         (let ((va (aref ba i))
               (vb (aref bb i)))
           (cond ((< va vb) (return t))
                 ((> va vb) (return nil)))))))))

(defun %pg-jsonb-dedup-sort-object (items)
  "Deduplicate object pairs (last-key-wins) and sort by PG jsonb key order."
  (let ((seen (make-hash-table :test 'equal))
        (unique nil))
    (dolist (kv items)
      (setf (gethash (car kv) seen) (cdr kv)))
    (maphash (lambda (k v) (push (cons k v) unique)) seen)
    (sort unique #'%pg-jsonb-key< :key #'car)))

(defun %pg-jsonb-canonicalize (node src)
  "Convert parsed JNODE (and optional source string SRC) to canonical PG JSONB JNODE."
  (case (jnode-kind node)
    ((:null :true :false :string :pg-num) node)
    ((:int :real :raw-num)
     (let ((num-text
             (cond
               ((and src (>= (jnode-start node) 0))
                (subseq src (jnode-start node) (jnode-end node)))
               ((eq (jnode-kind node) :int)
                (format nil "~D" (jnode-val node)))
               ((eq (jnode-kind node) :real)
                (let ((v (jnode-val node)))
                  (if (= v 0.0d0) "0.0" (format-sql-float v))))
               (t (jnode-val node)))))
       (make-jnode :kind :pg-num :val (%pg-jsonb-parse-num num-text))))
    (:array
     (make-jnode :kind :array
                 :items (mapcar (lambda (it) (%pg-jsonb-canonicalize it src))
                                (jnode-items node))))
    (:object
     (let ((pairs nil))
       (dolist (kv (jnode-items node))
         (push (cons (car kv) (%pg-jsonb-canonicalize (cdr kv) src)) pairs))
       (make-jnode :kind :object
                   :items (%pg-jsonb-dedup-sort-object (nreverse pairs)))))
    (t node)))

(defun %pg-jsonb-parse (arg &optional (fn-name "jsonb"))
  "Parse a SQL argument as PG JSONB with strict Unicode checks and canonicalization."
  (unless (stringp arg)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function ~A expects jsonb argument" fn-name)))
  (let ((*json-pg-strict-unicode* t))
    (let ((node (json-parse-document arg)))
      (%pg-jsonb-canonicalize node arg))))

(defun %pg-jsonb-write-node (node out)
  (case (jnode-kind node)
    (:null (write-string "null" out))
    (:true (write-string "true" out))
    (:false (write-string "false" out))
    (:pg-num (write-string (%pg-jsonb-format-num (jnode-val node)) out))
    (:int (format out "~D" (jnode-val node)))
    (:real (let ((v (jnode-val node)))
             (write-string (if (= v 0.0d0) "0.0" (format-sql-float v)) out)))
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
                 (%pg-jsonb-write-node it out)))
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
                 (write-string ": " out)
                 (%pg-jsonb-write-node (cdr kv) out)))
             (write-char #\} out)))))))

(defun %pg-jsonb-render (node)
  (with-output-to-string (out)
    (%pg-jsonb-write-node node out)))

(defun %pg-jsonb-write-pretty (node out depth)
  (case (jnode-kind node)
    (:array
     (let ((items (jnode-items node)))
       (write-char #\[ out)
       (write-char #\Newline out)
       (let ((firstp t))
         (dolist (it items)
           (unless firstp
             (write-char #\, out)
             (write-char #\Newline out))
           (setq firstp nil)
           (dotimes (k (* 4 (1+ depth))) (write-char #\Space out))
           (%pg-jsonb-write-pretty it out (1+ depth))))
       (when items (write-char #\Newline out))
       (dotimes (k (* 4 depth)) (write-char #\Space out))
       (write-char #\] out)))
    (:object
     (let ((items (jnode-items node)))
       (write-char #\{ out)
       (write-char #\Newline out)
       (let ((firstp t))
         (dolist (kv items)
           (unless firstp
             (write-char #\, out)
             (write-char #\Newline out))
           (setq firstp nil)
           (dotimes (k (* 4 (1+ depth))) (write-char #\Space out))
           (%json-write-string (car kv) out)
           (write-string ": " out)
           (%pg-jsonb-write-pretty (cdr kv) out (1+ depth))))
       (when items (write-char #\Newline out))
       (dotimes (k (* 4 depth)) (write-char #\Space out))
       (write-char #\} out)))
    (t (%pg-jsonb-write-node node out))))

(defun %pg-jsonb-pretty (node)
  (with-output-to-string (out)
    (%pg-jsonb-write-pretty node out 0)))

(defun %pg-jsonb-1d-path (path-val fn-name)
  "Parse a PG text[] path argument into a list of strings/+SQL-NULL+.
Rejects >1D arrays with SQLSTATE 2202E."
  (unless (stringp path-val)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function ~A expects text[] path" fn-name)))
  (multiple-value-bind (ndim dims flat) (%json-parse-pg-text-array path-val)
    (declare (ignore dims))
    (cond
      ((= ndim 0) nil)
      ((= ndim 1) flat)
      (t (error 'sql-runtime-error :code "2202E"
                :message "wrong number of array subscripts")))))

(defun %pg-jsonb-parse-path-int (elem pos)
  "Parse PG array path subscript ELEM at 1-based POS as signed 32-bit int."
  (let* ((trimmed (pg-trim-ws elem))
         (n (length trimmed))
         (i 0))
    (when (= n 0)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "path element at position ~D is not an integer: \"~A\"" pos elem)))
    (when (or (char= (char trimmed i) #\-) (char= (char trimmed i) #\+))
      (incf i))
    (when (>= i n)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "path element at position ~D is not an integer: \"~A\"" pos elem)))
    (loop for k from i below n do
      (unless (digit-char-p (char trimmed k))
        (error 'sql-runtime-error :code "22P02"
               :message (format nil "path element at position ~D is not an integer: \"~A\"" pos elem))))
    (let ((v (handler-case (parse-integer trimmed)
               (error () nil))))
      (unless (and v (>= v -2147483648) (<= v 2147483647))
        (error 'sql-runtime-error :code "22P02"
               :message (format nil "path element at position ~D is not an integer: \"~A\"" pos elem)))
      v)))

(defun %pg-jsonb-parse-bool (v fn-name)
  (cond
    ((integerp v) (not (zerop v)))
    ((floatp v) (not (= v 0.0d0)))
    ((stringp v) (not (zerop (pg-parse-boolean v))))
    (t (error 'sql-runtime-error :code "42883"
              :message (format nil "~A() expects boolean argument" fn-name)))))

(defun %pg-jsonb-sql->jnode (v)
  "Convert an untyped SQL value for to_jsonb/jsonb_build_object/jsonb_build_array in PG mode.
Note: canonical JSONB runtime values and plain TEXT strings are both CL strings at
runtime, so untyped strings must be encoded as JSON strings (to_jsonb('{\"a\":1}'::text)
-> '\"{\\\"a\\\":1}\"'); AST-typed json/jsonb/array values use %PG-TO-JSONB-TYPED."
  (cond
    ((sql-null-p v) (make-jnode :kind :null))
    ((integerp v) (make-jnode :kind :pg-num
                              :val (%pg-jsonb-parse-num (format nil "~D" v))))
    ((floatp v)
     (if (finite-double-p v)
         (make-jnode :kind :pg-num
                     :val (%pg-jsonb-parse-num (if (= v 0.0d0) "0.0" (format-sql-float v))))
         (make-jnode :kind :string
                     :val (cond ((/= v v) "NaN")
                                ((> v 0.0d0) "Infinity")
                                (t "-Infinity")))))
    ((sql-blob-p v)
     (make-jnode :kind :string
                 :val (concatenate 'string "\\x" (bytes-to-hex v))))
    ((stringp v) (make-jnode :kind :string :val v))
    (t (make-jnode :kind :string :val (sql-to-text v)))))

(defun %fn-jsonb-object-pg (args)
  (let ((n (length args)))
    (cond
      ((= n 1)
       (when (sql-null-p (first args))
         (return-from %fn-jsonb-object-pg +sql-null+))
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
                (let ((k (first cur))
                      (v (second cur)))
                  (when (sql-null-p k)
                    (error 'sql-runtime-error :code "22004"
                           :message "null value not allowed for object key"))
                  (push (cons k (if (sql-null-p v)
                                    (make-jnode :kind :null)
                                    (make-jnode :kind :string :val v)))
                        pairs))
                (setq cur (cddr cur)))
              (%pg-jsonb-render
               (make-jnode :kind :object
                           :items (%pg-jsonb-dedup-sort-object (nreverse pairs))))))
           ((= ndim 2)
            (unless (= (second dims) 2)
              (error 'sql-runtime-error :code "2202E"
                     :message "array must have two columns"))
            (let ((pairs nil)
                  (cur flat))
              (loop while cur do
                (let ((k (first cur))
                      (v (second cur)))
                  (when (sql-null-p k)
                    (error 'sql-runtime-error :code "22004"
                           :message "null value not allowed for object key"))
                  (push (cons k (if (sql-null-p v)
                                    (make-jnode :kind :null)
                                    (make-jnode :kind :string :val v)))
                        pairs))
                (setq cur (cddr cur)))
              (%pg-jsonb-render
               (make-jnode :kind :object
                           :items (%pg-jsonb-dedup-sort-object (nreverse pairs))))))
           (t
            (error 'sql-runtime-error :code "2202E"
                   :message "wrong number of array subscripts")))))
      ((= n 2)
       (when (or (sql-null-p (first args)) (sql-null-p (second args)))
         (return-from %fn-jsonb-object-pg +sql-null+))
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
              (let ((pairs nil))
                (mapc (lambda (k v)
                        (when (sql-null-p k)
                          (error 'sql-runtime-error :code "22004"
                                 :message "null value not allowed for object key"))
                        (push (cons k (if (sql-null-p v)
                                          (make-jnode :kind :null)
                                          (make-jnode :kind :string :val v)))
                              pairs))
                      flat1 flat2)
                (%pg-jsonb-render
                 (make-jnode :kind :object
                             :items (%pg-jsonb-dedup-sort-object (nreverse pairs))))))))))
      (t
       (error 'sql-runtime-error :code "42883"
              :message "function jsonb_object does not exist for given argument count")))))

(defun %pg-jsonb-set-walk (node path pos new-val create-p)
  (when (null path)
    (return-from %pg-jsonb-set-walk node))
  (let ((elem (first path))
        (rest (rest path)))
    (when (sql-null-p elem)
      (error 'sql-runtime-error :code "22004"
             :message (format nil "path element at position ~D is null" pos)))
    (case (jnode-kind node)
      (:object
       (let* ((items (jnode-items node))
              (hit (assoc elem items :test #'string=)))
         (cond
           ((null rest)
            (cond
              (hit
               (make-jnode :kind :object
                           :items (%jsonb-replace-first-key items elem new-val)))
              (create-p
               (make-jnode :kind :object
                           :items (%pg-jsonb-dedup-sort-object
                                   (cons (cons elem new-val) items))))
              (t node)))
           (hit
            (let ((new-child (%pg-jsonb-set-walk (cdr hit) rest (1+ pos) new-val create-p)))
              (if (eq new-child (cdr hit))
                  node
                  (make-jnode :kind :object
                              :items (%jsonb-replace-first-key items elem new-child)))))
           (t node))))
      (:array
       (let* ((idx (%pg-jsonb-parse-path-int elem pos))
              (items (jnode-items node))
              (len (length items)))
         (if (null rest)
             (if (< idx 0)
                 (let ((eff (+ len idx)))
                   (cond
                     ((>= eff 0)
                      (make-jnode :kind :array
                                  :items (%jsonb-replace-nth items eff new-val)))
                     (create-p
                      (make-jnode :kind :array :items (cons new-val items)))
                     (t node)))
                 (cond
                   ((< idx len)
                    (make-jnode :kind :array
                                :items (%jsonb-replace-nth items idx new-val)))
                   (create-p
                    (make-jnode :kind :array
                                :items (%jsonb-snoc items new-val)))
                   (t node)))
             (let ((eff (if (< idx 0) (+ len idx) idx)))
               (if (and (>= eff 0) (< eff len))
                   (let* ((old-child (nth eff items))
                          (new-child (%pg-jsonb-set-walk old-child rest (1+ pos) new-val create-p)))
                     (if (eq new-child old-child)
                         node
                         (make-jnode :kind :array
                                     :items (%jsonb-replace-nth items eff new-child))))
                   node)))))
      (t node))))

(defun %fn-jsonb-set-pg (args)
  (let ((n (length args)))
    (unless (or (= n 3) (= n 4))
      (error 'sql-runtime-error :code "42883"
             :message "function jsonb_set does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %fn-jsonb-set-pg +sql-null+))
    (let* ((target (%pg-jsonb-parse (first args) "jsonb_set"))
           (new-val (%pg-jsonb-parse (third args) "jsonb_set"))
           (create-p (if (= n 4) (%pg-jsonb-parse-bool (fourth args) "jsonb_set") t)))
      (unless (member (jnode-kind target) '(:object :array))
        (error 'sql-runtime-error :code "22023"
               :message "cannot set path in scalar"))
      (let ((path (%pg-jsonb-1d-path (second args) "jsonb_set")))
        (if (null path)
            (%pg-jsonb-render target)
            (%pg-jsonb-render (%pg-jsonb-set-walk target path 1 new-val create-p)))))))

(defun %pg-jsonb-insert-walk (node path pos new-val insert-after-p)
  (when (null path)
    (return-from %pg-jsonb-insert-walk node))
  (let ((elem (first path))
        (rest (rest path)))
    (when (sql-null-p elem)
      (error 'sql-runtime-error :code "22004"
             :message (format nil "path element at position ~D is null" pos)))
    (case (jnode-kind node)
      (:object
       (let* ((items (jnode-items node))
              (hit (assoc elem items :test #'string=)))
         (cond
           ((null rest)
            (when hit
              (error 'sql-runtime-error :code "22023"
                     :message "cannot replace existing key"))
            (make-jnode :kind :object
                        :items (%pg-jsonb-dedup-sort-object
                                (cons (cons elem new-val) items))))
           (hit
            (let ((new-child (%pg-jsonb-insert-walk (cdr hit) rest (1+ pos) new-val insert-after-p)))
              (if (eq new-child (cdr hit))
                  node
                  (make-jnode :kind :object
                              :items (%jsonb-replace-first-key items elem new-child)))))
           (t node))))
      (:array
       (let* ((idx (%pg-jsonb-parse-path-int elem pos))
              (items (jnode-items node))
              (len (length items)))
         (if (null rest)
             (let ((ins-pos
                     (if (< idx 0)
                         (let ((eff (+ len idx)))
                           (if (< eff 0)
                               0
                               (if insert-after-p (1+ eff) eff)))
                         (if (>= idx len)
                             len
                             (if insert-after-p (1+ idx) idx)))))
               (make-jnode :kind :array
                           :items (%jsonb-insert-nth items ins-pos new-val)))
             (let ((eff (if (< idx 0) (+ len idx) idx)))
               (if (and (>= eff 0) (< eff len))
                   (let* ((old-child (nth eff items))
                          (new-child (%pg-jsonb-insert-walk old-child rest (1+ pos) new-val insert-after-p)))
                     (if (eq new-child old-child)
                         node
                         (make-jnode :kind :array
                                     :items (%jsonb-replace-nth items eff new-child))))
                   node)))))
      (t node))))

(defun %fn-jsonb-insert-pg (args)
  (let ((n (length args)))
    (unless (or (= n 3) (= n 4))
      (error 'sql-runtime-error :code "42883"
             :message "function jsonb_insert does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %fn-jsonb-insert-pg +sql-null+))
    (let* ((target (%pg-jsonb-parse (first args) "jsonb_insert"))
           (new-val (%pg-jsonb-parse (third args) "jsonb_insert"))
           (insert-after-p (if (= n 4) (%pg-jsonb-parse-bool (fourth args) "jsonb_insert") nil)))
      (unless (member (jnode-kind target) '(:object :array))
        (error 'sql-runtime-error :code "22023"
               :message "cannot replace existing key"))
      (let ((path (%pg-jsonb-1d-path (second args) "jsonb_insert")))
        (if (null path)
            (%pg-jsonb-render target)
            (%pg-jsonb-render (%pg-jsonb-insert-walk target path 1 new-val insert-after-p)))))))

(defun %pg-jsonb-delete-path-walk (node path pos)
  (when (null path)
    (return-from %pg-jsonb-delete-path-walk node))
  (when (and (eq (jnode-kind node) :array) (null (jnode-items node)))
    (return-from %pg-jsonb-delete-path-walk node))
  (let ((elem (first path))
        (rest (rest path)))
    (when (sql-null-p elem)
      (error 'sql-runtime-error :code "22004"
             :message (format nil "path element at position ~D is null" pos)))
    (case (jnode-kind node)
      (:object
       (let* ((items (jnode-items node))
              (hit (assoc elem items :test #'string=)))
         (cond
           ((null hit) node)
           ((null rest)
            (make-jnode :kind :object
                        :items (%jsonb-remove-first-key items elem)))
           (t
            (let ((new-child (%pg-jsonb-delete-path-walk (cdr hit) rest (1+ pos))))
              (if (eq new-child (cdr hit))
                  node
                  (make-jnode :kind :object
                              :items (%jsonb-replace-first-key items elem new-child))))))))
      (:array
       (let* ((idx (%pg-jsonb-parse-path-int elem pos))
              (items (jnode-items node))
              (len (length items))
              (eff (if (< idx 0) (+ len idx) idx)))
         (cond
           ((or (< eff 0) (>= eff len)) node)
           ((null rest)
            (make-jnode :kind :array
                        :items (%jsonb-delete-nth items eff)))
           (t
            (let* ((old-child (nth eff items))
                   (new-child (%pg-jsonb-delete-path-walk old-child rest (1+ pos))))
              (if (eq new-child old-child)
                  node
                  (make-jnode :kind :array
                              :items (%jsonb-replace-nth items eff new-child))))))))
      (t node))))

(defun %fn-jsonb-delete-path-pg (args)
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_delete_path does not exist for given argument count"))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-delete-path-pg +sql-null+))
  (let ((target (%pg-jsonb-parse (first args) "jsonb_delete_path")))
    (unless (member (jnode-kind target) '(:object :array))
      (error 'sql-runtime-error :code "22023"
             :message "cannot delete path in scalar"))
    (let ((path (%pg-jsonb-1d-path (second args) "jsonb_delete_path")))
      (if (null path)
          (%pg-jsonb-render target)
          (%pg-jsonb-render (%pg-jsonb-delete-path-walk target path 1))))))

(defun %fn-jsonb-set-lax-pg (args)
  (let ((n (length args)))
    (unless (<= 3 n 5)
      (error 'sql-runtime-error :code "42883"
             :message "function jsonb_set_lax does not exist for given argument count"))
    (when (and (= n 5) (sql-null-p (fifth args)))
      (error 'sql-runtime-error :code "22023"
             :message "null_value_treatment must be \"delete_key\", \"return_target\", \"use_json_null\", or \"raise_exception\""))
    (when (or (sql-null-p (first args))
              (sql-null-p (second args))
              (and (>= n 4) (sql-null-p (fourth args))))
      (return-from %fn-jsonb-set-lax-pg +sql-null+))
    (let ((create-p (if (>= n 4) (fourth args) 1))
          (new-val (third args)))
      (if (not (sql-null-p new-val))
          (%fn-jsonb-set-pg (list (first args) (second args) new-val create-p))
          (let ((treatment (if (= n 5) (fifth args) "use_json_null")))
            (unless (and (stringp treatment)
                         (member treatment '("delete_key" "return_target" "use_json_null" "raise_exception")
                                 :test #'string=))
              (error 'sql-runtime-error :code "22023"
                     :message "null_value_treatment must be \"delete_key\", \"return_target\", \"use_json_null\", or \"raise_exception\""))
            (cond
              ((string= treatment "raise_exception")
               (error 'sql-runtime-error :code "22004"
                      :message "JSON value must not be null"))
              ((string= treatment "return_target")
               (%pg-jsonb-render (%pg-jsonb-parse (first args) "jsonb_set_lax")))
              ((string= treatment "use_json_null")
               (%fn-jsonb-set-pg (list (first args) (second args) "null" create-p)))
              ((string= treatment "delete_key")
               (%fn-jsonb-delete-path-pg (list (first args) (second args))))))))))

(defun %pg-jsonb-sub-make-intermediate (elem)
  "Create an empty array if ELEM parses as a signed 32-bit integer, else an empty object."
  (if (and (stringp elem) (%pg-jsonb-try-parse-int32 elem))
      (make-jnode :kind :array :items nil)
      (make-jnode :kind :object :items nil)))

(defun %pg-jsonb-pad-array-set (items idx val)
  "Return a new array list with element at non-negative IDX set to VAL,
padding any gaps between (LENGTH ITEMS) and IDX with JSON null nodes."
  (let ((len (length items)))
    (if (< idx len)
        (%jsonb-replace-nth items idx val)
        (let ((acc (nreverse (copy-list items))))
          (dotimes (k (- idx len))
            (push (make-jnode :kind :null) acc))
          (push val acc)
          (nreverse acc)))))

(defun %pg-jsonb-sub-set-walk (node path pos new-val)
  "Walk PATH on NODE for PostgreSQL 17.12 JSONB subscript assignment.
Fills array gaps with JSON null, resolves negative in-bounds indices from the
end, raises 2202E on negative out-of-range indices, creates missing
intermediate objects/arrays, and raises 22023 when traversing a scalar."
  (when (null path)
    (return-from %pg-jsonb-sub-set-walk node))
  (let ((elem (first path))
        (rest (rest path)))
    (when (sql-null-p elem)
      (error 'sql-runtime-error :code "22004"
             :message (format nil "path element at position ~D is null" pos)))
    (case (jnode-kind node)
      (:object
       (let* ((items (jnode-items node))
              (hit (assoc elem items :test #'string=)))
         (cond
           ((null rest)
            (if hit
                (make-jnode :kind :object
                            :items (%jsonb-replace-first-key items elem new-val))
                (make-jnode :kind :object
                            :items (%pg-jsonb-dedup-sort-object
                                    (cons (cons elem new-val) items)))))
           (hit
            (let ((new-child (%pg-jsonb-sub-set-walk (cdr hit) rest (1+ pos) new-val)))
              (if (eq new-child (cdr hit))
                  node
                  (make-jnode :kind :object
                              :items (%jsonb-replace-first-key items elem new-child)))))
           (t
            (let* ((init (%pg-jsonb-sub-make-intermediate (first rest)))
                   (new-child (%pg-jsonb-sub-set-walk init rest (1+ pos) new-val)))
              (make-jnode :kind :object
                          :items (%pg-jsonb-dedup-sort-object
                                  (cons (cons elem new-child) items))))))))
      (:array
       (let* ((idx (%pg-jsonb-parse-path-int elem pos))
              (items (jnode-items node))
              (len (length items))
              (eff (if (< idx 0) (+ len idx) idx)))
         (when (< eff 0)
           (error 'sql-runtime-error :code "2202E"
                  :message (format nil "path element at position ~D is out of range: ~D"
                                   pos idx)))
         (cond
           ((null rest)
            (make-jnode :kind :array
                        :items (%pg-jsonb-pad-array-set items eff new-val)))
           ((< eff len)
            (let* ((old-child (nth eff items))
                   (new-child (%pg-jsonb-sub-set-walk old-child rest (1+ pos) new-val)))
              (if (eq new-child old-child)
                  node
                  (make-jnode :kind :array
                              :items (%jsonb-replace-nth items eff new-child)))))
           (t
            (let* ((init (%pg-jsonb-sub-make-intermediate (first rest)))
                   (new-child (%pg-jsonb-sub-set-walk init rest (1+ pos) new-val)))
              (make-jnode :kind :array
                          :items (%pg-jsonb-pad-array-set items eff new-child)))))))
      (t
       (error 'sql-runtime-error :code "22023"
              :message "cannot set path in scalar")))))

(defun %fn-pg-jsonb-sub-set (args)
  "Implement PG 17.12 JSONB subscript assignment:
__asql_pg_jsonb_sub_set(doc, path-array, new-val)."
  (unless (= (length args) 3)
    (error 'sql-runtime-error :code "42883"
           :message "function __asql_pg_jsonb_sub_set does not exist for given argument count"))
  (when (sql-null-p (second args))
    (return-from %fn-pg-jsonb-sub-set +sql-null+))
  (let* ((path (%pg-jsonb-1d-path (second args) "__asql_pg_jsonb_sub_set"))
         (new-val (if (sql-null-p (third args))
                      (make-jnode :kind :null)
                      (%pg-jsonb-parse (third args) "__asql_pg_jsonb_sub_set"))))
    (cond
      ((null path)
       (if (sql-null-p (first args))
           +sql-null+
           (%pg-jsonb-render (%pg-jsonb-parse (first args) "__asql_pg_jsonb_sub_set"))))
      ((sql-null-p (first args))
       (when (sql-null-p (first path))
         (error 'sql-runtime-error :code "22004"
                :message "path element at position 1 is null"))
       (%pg-jsonb-render
        (%pg-jsonb-sub-set-walk (%pg-jsonb-sub-make-intermediate (first path))
                                path 1 new-val)))
      (t
       (let ((target (%pg-jsonb-parse (first args) "__asql_pg_jsonb_sub_set")))
         (unless (member (jnode-kind target) '(:object :array))
           (error 'sql-runtime-error :code "22023"
                  :message "cannot set path in scalar"))
         (%pg-jsonb-render (%pg-jsonb-sub-set-walk target path 1 new-val)))))))

(defun %fn-jsonb-typeof-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_typeof does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-jsonb-typeof-pg +sql-null+))
  (let ((root (%pg-jsonb-parse (first args) "jsonb_typeof")))
    (case (jnode-kind root)
      (:object "object")
      (:array "array")
      (:string "string")
      ((:pg-num :int :real :raw-num) "number")
      ((:true :false) "boolean")
      (:null "null")
      (t "null"))))

(defun %pg-jsonb-strip-nulls-node (node)
  (case (jnode-kind node)
    (:object
     (let ((kept nil))
       (dolist (kv (jnode-items node))
         (unless (eq (jnode-kind (cdr kv)) :null)
           (push (cons (car kv) (%pg-jsonb-strip-nulls-node (cdr kv))) kept)))
       (make-jnode :kind :object :items (nreverse kept))))
    (:array
     (make-jnode :kind :array
                 :items (mapcar #'%pg-jsonb-strip-nulls-node (jnode-items node))))
    (t node)))

(defun %fn-jsonb-strip-nulls-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_strip_nulls does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-jsonb-strip-nulls-pg +sql-null+))
  (%pg-jsonb-render (%pg-jsonb-strip-nulls-node (%pg-jsonb-parse (first args) "jsonb_strip_nulls"))))

(defun %pg-jsonb-scalar-equal-p (a b)
  (let ((ka (jnode-kind a))
        (kb (jnode-kind b)))
    (and (eq ka kb)
         (case ka
           ((:null :true :false) t)
           (:string (string= (jnode-val a) (jnode-val b)))
           (:pg-num (%pg-jsonb-num-equal-p (jnode-val a) (jnode-val b)))
           (t nil)))))

(defun %pg-jsonb-contains-p (a b)
  (let ((ka (jnode-kind a))
        (kb (jnode-kind b)))
    (cond
      ((eq kb :object)
       (and (eq ka :object)
            (let ((aitems (jnode-items a)))
              (every (lambda (bkv)
                       (let ((hit (assoc (car bkv) aitems :test #'string=)))
                         (and hit (%pg-jsonb-contains-p (cdr hit) (cdr bkv)))))
                     (jnode-items b)))))
      ((eq kb :array)
       (and (eq ka :array)
            (let ((aitems (jnode-items a)))
              (every (lambda (be)
                       (some (lambda (ae) (%pg-jsonb-contains-p ae be)) aitems))
                     (jnode-items b)))))
      (t
       (if (eq ka :array)
           (some (lambda (ae) (%pg-jsonb-scalar-equal-p ae b)) (jnode-items a))
           (%pg-jsonb-scalar-equal-p a b))))))

(defun %fn-jsonb-contains-pg (args)
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_contains does not exist for given argument count"))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-contains-pg +sql-null+))
  (let ((a (%pg-jsonb-parse (first args) "jsonb_contains"))
        (b (%pg-jsonb-parse (second args) "jsonb_contains")))
    (if (%pg-jsonb-contains-p a b) "t" "f")))

(defun %fn-jsonb-contained-pg (args)
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_contained does not exist for given argument count"))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-contained-pg +sql-null+))
  (let ((a (%pg-jsonb-parse (first args) "jsonb_contained"))
        (b (%pg-jsonb-parse (second args) "jsonb_contained")))
    (if (%pg-jsonb-contains-p b a) "t" "f")))

(defun %pg-jsonb-try-parse-int32 (s)
  "Parse S as signed 32-bit integer, returning integer or NIL."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (i 0))
    (when (= n 0) (return-from %pg-jsonb-try-parse-int32 nil))
    (when (or (char= (char trimmed i) #\-) (char= (char trimmed i) #\+))
      (incf i))
    (when (>= i n) (return-from %pg-jsonb-try-parse-int32 nil))
    (loop for k from i below n do
      (unless (digit-char-p (char trimmed k))
        (return-from %pg-jsonb-try-parse-int32 nil)))
    (let ((v (handler-case (parse-integer trimmed) (error () nil))))
      (when (and v (>= v -2147483648) (<= v 2147483647))
        v))))

(defun %fn-jsonb-extract-path-pg (args text-p)
  (when (< (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function ~A does not exist for given argument count"
                            (if text-p "jsonb_extract_path_text" "jsonb_extract_path"))))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-extract-path-pg +sql-null+))
  (let ((cur (%pg-jsonb-parse (first args)
                              (if text-p "jsonb_extract_path_text" "jsonb_extract_path"))))
    (dolist (p (rest args))
      (let ((key (sql-to-text p)))
        (case (jnode-kind cur)
          (:object
           (let ((hit (assoc key (jnode-items cur) :test #'string=)))
             (unless hit (return-from %fn-jsonb-extract-path-pg +sql-null+))
             (setq cur (cdr hit))))
          (:array
           (let ((idx (%pg-jsonb-try-parse-int32 key)))
             (unless idx (return-from %fn-jsonb-extract-path-pg +sql-null+))
             (let* ((items (jnode-items cur))
                    (len (length items))
                    (eff (if (< idx 0) (+ len idx) idx)))
               (unless (and (>= eff 0) (< eff len))
                 (return-from %fn-jsonb-extract-path-pg +sql-null+))
               (setq cur (nth eff items)))))
          (t (return-from %fn-jsonb-extract-path-pg +sql-null+)))))
    (if text-p
        (case (jnode-kind cur)
          (:null +sql-null+)
          (:string (jnode-val cur))
          (t (%pg-jsonb-render cur)))
        (%pg-jsonb-render cur))))

(defun %fn-jsonb-build-object-pg (args)
  (when (oddp (length args))
    (error 'sql-runtime-error :code "22023"
           :message "argument list must have even number of elements"))
  (let ((pairs nil)
        (cur args)
        (arg-idx 1))
    (loop while cur do
      (let ((k (first cur))
            (v (second cur)))
        (when (sql-null-p k)
          (error 'sql-runtime-error :code "22023"
                 :message (format nil "argument ~D: key must not be null" arg-idx)))
        (push (cons (sql-to-text k) (%pg-jsonb-sql->jnode v)) pairs)
        (incf arg-idx 2)
        (setq cur (cddr cur))))
    (%pg-jsonb-render
     (make-jnode :kind :object
                 :items (%pg-jsonb-dedup-sort-object (nreverse pairs))))))

(defun %fn-jsonb-build-array-pg (args)
  (%pg-jsonb-render
   (make-jnode :kind :array
               :items (mapcar #'%pg-jsonb-sql->jnode args))))

(defun %pg-jsonb-key-exists-p (doc key)
  (case (jnode-kind doc)
    (:object (not (null (assoc key (jnode-items doc) :test #'string=))))
    (:array (some (lambda (it)
                    (and (eq (jnode-kind it) :string)
                         (string= (jnode-val it) key)))
                  (jnode-items doc)))
    (:string (string= (jnode-val doc) key))
    (t nil)))

(defun %fn-jsonb-exists-pg (args)
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_exists does not exist for given argument count"))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-exists-pg +sql-null+))
  (let ((doc (%pg-jsonb-parse (first args) "jsonb_exists"))
        (key (sql-to-text (second args))))
    (if (%pg-jsonb-key-exists-p doc key) "t" "f")))

(defun %fn-jsonb-exists-any-pg (args)
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_exists_any does not exist for given argument count"))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-exists-any-pg +sql-null+))
  (let ((doc (%pg-jsonb-parse (first args) "jsonb_exists_any"))
        (keys (%pg-jsonb-1d-path (second args) "jsonb_exists_any")))
    (if (some (lambda (k) (and (not (sql-null-p k)) (%pg-jsonb-key-exists-p doc k))) keys)
        "t" "f")))

(defun %fn-jsonb-exists-all-pg (args)
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_exists_all does not exist for given argument count"))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-exists-all-pg +sql-null+))
  (let ((doc (%pg-jsonb-parse (first args) "jsonb_exists_all"))
        (keys (%pg-jsonb-1d-path (second args) "jsonb_exists_all")))
    (if (every (lambda (k) (or (sql-null-p k) (%pg-jsonb-key-exists-p doc k))) keys)
        "t" "f")))

(defun %fn-jsonb-array-length-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_array_length does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-jsonb-array-length-pg +sql-null+))
  (let ((root (%pg-jsonb-parse (first args) "jsonb_array_length")))
    (case (jnode-kind root)
      (:array (length (jnode-items root)))
      (:object (error 'sql-runtime-error :code "22023"
                      :message "cannot get array length of a non-array"))
      (t (error 'sql-runtime-error :code "22023"
                :message "cannot get array length of a scalar")))))

(defun %fn-jsonb-pretty-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_pretty does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-jsonb-pretty-pg +sql-null+))
  (%pg-jsonb-pretty (%pg-jsonb-parse (first args) "jsonb_pretty")))

(defun %fn-jsonb-delete-pg (args)
  (when (< (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_delete does not exist for given argument count"))
  (when (or (sql-null-p (first args))
            (and (= (length args) 2) (sql-null-p (second args))))
    (return-from %fn-jsonb-delete-pg +sql-null+))
  (let ((target (%pg-jsonb-parse (first args) "jsonb_delete")))
    (unless (member (jnode-kind target) '(:object :array))
      (error 'sql-runtime-error :code "22023"
             :message "cannot delete from scalar"))
    (if (and (= (length args) 2) (integerp (second args)))
        (let ((idx (second args)))
          (unless (eq (jnode-kind target) :array)
            (error 'sql-runtime-error :code "22023"
                   :message "cannot delete from object using integer index"))
          (let* ((items (jnode-items target))
                 (len (length items))
                 (eff (if (< idx 0) (+ len idx) idx)))
            (%pg-jsonb-render
             (if (and (>= eff 0) (< eff len))
                 (make-jnode :kind :array :items (%jsonb-delete-nth items eff))
                 target))))
        (dolist (k (rest args) (%pg-jsonb-render target))
          (unless (sql-null-p k)
            (let ((ks (sql-to-text k)))
              (setq target
                    (case (jnode-kind target)
                      (:object
                       (make-jnode :kind :object
                                   :items (%jsonb-remove-first-key (jnode-items target) ks)))
                      (:array
                       (make-jnode :kind :array
                                   :items (remove-if (lambda (it)
                                                       (and (eq (jnode-kind it) :string)
                                                            (string= (jnode-val it) ks)))
                                                     (jnode-items target))))
                      (t target)))))))))

(defun %fn-jsonb-concat-pg (args)
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_concat does not exist for given argument count"))
  (when (builtin-null-arg-p args)
    (return-from %fn-jsonb-concat-pg +sql-null+))
  (let ((a (%pg-jsonb-parse (first args) "jsonb_concat"))
        (b (%pg-jsonb-parse (second args) "jsonb_concat")))
    (%pg-jsonb-render
     (cond
       ((and (eq (jnode-kind a) :object) (eq (jnode-kind b) :object))
        (make-jnode :kind :object
                    :items (%pg-jsonb-dedup-sort-object
                            (append (jnode-items a) (jnode-items b)))))
       (t
        (let ((la (if (eq (jnode-kind a) :array) (jnode-items a) (list a)))
              (lb (if (eq (jnode-kind b) :array) (jnode-items b) (list b))))
          (make-jnode :kind :array :items (append la lb))))))))

(defun %fn-to-jsonb-pg (args)
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function to_jsonb does not exist for given argument count"))
  (when (sql-null-p (first args))
    (return-from %fn-to-jsonb-pg +sql-null+))
  (%pg-jsonb-render (%pg-jsonb-sql->jnode (first args))))

;;; --- PostgreSQL 17.12 Typed to_jsonb & Record-Population / SRF Helpers -----

(defun %pg-to-jsonb-typed (val type-name)
  "Convert SQL value VAL with declared PG TYPE-NAME to canonical JSONB text."
  (when (sql-null-p val)
    (return-from %pg-to-jsonb-typed +sql-null+))
  (let ((ty (if type-name (pg-trim-ws (sql-to-text type-name)) "")))
    (multiple-value-bind (elem-ty array-p) (%pg-json-strip-array-suffix ty)
      (when array-p
        (let* ((json-txt (%pg-json-array->json-text (sql-to-text val) elem-ty nil))
               (node (%pg-jsonb-parse json-txt "to_jsonb")))
          (return-from %pg-to-jsonb-typed (%pg-jsonb-render node))))
      (let ((u (string-upcase ty)))
        (cond
          ((member u '("JSON" "JSONB") :test #'string=)
           (%pg-jsonb-render (%pg-jsonb-parse (sql-to-text val) "to_jsonb")))
          ((member u '("BOOL" "BOOLEAN") :test #'string=)
           (let ((b (cond ((integerp val) (not (zerop val)))
                          ((floatp val) (not (= val 0.0d0)))
                          ((stringp val) (not (zerop (pg-parse-boolean val))))
                          (t (sql-truthy-p val)))))
             (if b "true" "false")))
          ((member u '("TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE") :test #'string=)
           (let* ((s (sql-to-text val))
                  (sp (position #\Space s))
                  (iso (if (and sp (> sp 0) (< (1+ sp) (length s))
                                (digit-char-p (char s (1- sp)))
                                (digit-char-p (char s (1+ sp))))
                           (let ((cp (copy-seq s))) (setf (char cp sp) #\T) cp)
                           s)))
             (with-output-to-string (out)
               (%json-write-string iso out))))
          (t (%pg-jsonb-render (%pg-jsonb-sql->jnode val))))))))

(defun %pg-jsonb-populate-record-row (base-row doc col-specs &key resolve-type)
  "Populate a single record row vector for PG jsonb_populate_record(base, doc)."
  (if (sql-null-p doc)
      (%pg-json-populate-record-row-from-node base-row nil nil col-specs t resolve-type)
      (let ((root (%pg-jsonb-parse doc "jsonb_populate_record")))
        (%pg-json-populate-record-row-from-node base-row root nil col-specs t resolve-type))))

(defun %pg-jsonb-soft-error-p (code)
  "Return T if SQLSTATE CODE is a PG soft-error class for jsonb_populate_record_valid
(data exceptions 22xxx or integrity constraint violations 23xxx)."
  (and (stringp code)
       (>= (length code) 2)
       (let ((cls (subseq code 0 2)))
         (or (string= cls "22") (string= cls "23")))))

(defun %pg-jsonb-populate-record-valid (base-row doc col-specs &key resolve-type)
  "Validate DOC against BASE-ROW and COL-SPECS per PostgreSQL 17.12
jsonb_populate_record_valid(anyelement, jsonb) -> boolean.
Returns SQL NULL when DOC is SQL NULL, \"t\" if jsonb_populate_record would
succeed, and \"f\" on non-object JSONB or soft data/constraint errors."
  (when (sql-null-p doc)
    (return-from %pg-jsonb-populate-record-valid +sql-null+))
  (let ((root (%pg-jsonb-parse doc "jsonb_populate_record_valid")))
    (unless (eq (jnode-kind root) :object)
      (return-from %pg-jsonb-populate-record-valid "f"))
    (handler-case
        (progn
          (%pg-json-populate-record-row-from-node
           base-row root nil col-specs t resolve-type)
          "t")
      (sql-runtime-error (c)
        (if (%pg-jsonb-soft-error-p (asql-error-code c))
            "f"
            (error c))))))

(defun %fn-jsonb-populate-record-valid-pg (args)
  "Scalar fallback for PostgreSQL 17.12 jsonb_populate_record_valid(anyelement, jsonb).
Validates arity, NULL-doc handling, JSONB syntax, and object shape when the caller
does not supply resolved composite COL-SPECS. Full field/domain/array validation
is performed by %PG-JSONB-POPULATE-RECORD-VALID when called with COL-SPECS."
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_populate_record_valid does not exist for given argument count"))
  (when (sql-null-p (second args))
    (return-from %fn-jsonb-populate-record-valid-pg +sql-null+))
  (let ((root (%pg-jsonb-parse (second args) "jsonb_populate_record_valid")))
    (if (eq (jnode-kind root) :object) "t" "f")))

(defun %pg-jsonb-populate-recordset-rows (base-row doc col-specs &key resolve-type)
  "Populate a list of record row vectors for PG jsonb_populate_recordset(base, doc)."
  (if (sql-null-p doc)
      nil
      (let ((root (%pg-jsonb-parse doc "jsonb_populate_recordset")))
        (%pg-json-populate-recordset-rows-from-node
         base-row root nil col-specs t "jsonb_populate_recordset" resolve-type))))

(defun %pg-jsonb-to-record-row (doc col-specs &key resolve-type)
  "Populate a single record row vector for PG jsonb_to_record(doc)."
  (%pg-jsonb-populate-record-row nil doc col-specs :resolve-type resolve-type))

(defun %pg-jsonb-to-recordset-rows (doc col-specs &key resolve-type)
  "Populate a list of record row vectors for PG jsonb_to_recordset(doc)."
  (if (sql-null-p doc)
      nil
      (let ((root (%pg-jsonb-parse doc "jsonb_to_recordset")))
        (%pg-json-populate-recordset-rows-from-node
         nil root nil col-specs t "jsonb_to_recordset" resolve-type))))

(defun %pg-jsonb-each-rows (doc &optional text-p)
  "Return list of #(key value) row vectors for PG jsonb_each / jsonb_each_text."
  (if (sql-null-p doc)
      nil
      (let ((root (%pg-jsonb-parse doc (if text-p "jsonb_each_text" "jsonb_each"))))
        (%pg-json-each-rows-from-node root nil text-p t))))

(defun %pg-jsonb-array-elements-rows (doc &optional text-p)
  "Return list of #(value) row vectors for PG jsonb_array_elements / jsonb_array_elements_text."
  (if (sql-null-p doc)
      nil
      (let ((root (%pg-jsonb-parse doc (if text-p "jsonb_array_elements_text" "jsonb_array_elements"))))
        (%pg-json-array-elements-rows-from-node
         root nil text-p t (if text-p "jsonb_array_elements_text" "jsonb_array_elements")))))

(defun %pg-jsonb-object-keys-rows (doc)
  "Return list of #(key) row vectors for PG jsonb_object_keys."
  (if (sql-null-p doc)
      nil
      (let ((root (%pg-jsonb-parse doc "jsonb_object_keys")))
        (%pg-json-object-keys-rows-from-node root "jsonb_object_keys"))))

(defun %fn-pg-column-size-pg (args)
  "Approximate PostgreSQL pg_column_size(any) -> integer byte size.
Preserves structural equality for canonical JSONB values (e.g., jsonb || and
jsonb - comparisons in PG regress jsonb.sql)."
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message "function pg_column_size does not exist for given argument count"))
  (let ((v (first args)))
    (cond
      ((sql-null-p v) +sql-null+)
      ((integerp v) (if (<= -2147483648 v 2147483647) 4 8))
      ((floatp v) 8)
      ((typep v '(vector (unsigned-byte 8))) (length v))
      ((stringp v) (+ 4 (length (string-to-utf8 v))))
      (t (+ 4 (length (string-to-utf8 (sql-to-text v))))))))

;;; --- Public dispatcher for Wave 3 wiring -----------------------------------

(defun jsonb-scalar-func (name args)
  "Dispatch SQLite JSONB (and in PG mode, PostgreSQL JSONB) scalar functions.
Returns (values result handled-p)."
  (let ((nm (string-downcase name)))
    (cond
      ((string= nm "jsonb")              (values (fn-jsonb args) t))
      ((string= nm "jsonb_array")        (values (fn-jsonb-array args) t))
      ((string= nm "jsonb_array_insert") (values (fn-jsonb-array-insert args) t))
      ((string= nm "jsonb_extract")      (values (fn-jsonb-extract args) t))
      ((string= nm "jsonb_insert")       (values (fn-jsonb-insert args) t))
      ((string= nm "jsonb_object")       (values (fn-jsonb-object args) t))
      ((string= nm "jsonb_patch")        (values (fn-jsonb-patch args) t))
      ((string= nm "jsonb_remove")       (values (fn-jsonb-remove args) t))
      ((string= nm "jsonb_replace")      (values (fn-jsonb-replace args) t))
      ((string= nm "jsonb_set")          (values (fn-jsonb-set args) t))
      ((not (postgres-dialect-p))        (values nil nil))
      ((string= nm "to_jsonb")                (values (%fn-to-jsonb-pg args) t))
      ((string= nm "jsonb_typeof")            (values (%fn-jsonb-typeof-pg args) t))
      ((string= nm "jsonb_strip_nulls")       (values (%fn-jsonb-strip-nulls-pg args) t))
      ((string= nm "jsonb_contains")          (values (%fn-jsonb-contains-pg args) t))
      ((string= nm "jsonb_contained")         (values (%fn-jsonb-contained-pg args) t))
      ((string= nm "jsonb_extract_path")      (values (%fn-jsonb-extract-path-pg args nil) t))
      ((string= nm "jsonb_extract_path_text") (values (%fn-jsonb-extract-path-pg args t) t))
      ((string= nm "jsonb_build_object")      (values (%fn-jsonb-build-object-pg args) t))
      ((string= nm "jsonb_build_array")       (values (%fn-jsonb-build-array-pg args) t))
      ((string= nm "jsonb_set_lax")           (values (%fn-jsonb-set-lax-pg args) t))
      ((string= nm "__asql_pg_jsonb_sub_set") (values (%fn-pg-jsonb-sub-set args) t))
      ((string= nm "jsonb_exists")            (values (%fn-jsonb-exists-pg args) t))
      ((string= nm "jsonb_exists_any")        (values (%fn-jsonb-exists-any-pg args) t))
      ((string= nm "jsonb_exists_all")        (values (%fn-jsonb-exists-all-pg args) t))
      ((string= nm "jsonb_array_length")      (values (%fn-jsonb-array-length-pg args) t))
      ((string= nm "jsonb_pretty")            (values (%fn-jsonb-pretty-pg args) t))
      ((string= nm "jsonb_delete")            (values (%fn-jsonb-delete-pg args) t))
      ((string= nm "jsonb_delete_path")       (values (%fn-jsonb-delete-path-pg args) t))
      ((string= nm "jsonb_concat")            (values (%fn-jsonb-concat-pg args) t))
      ((string= nm "jsonb_populate_record_valid")
       (values (%fn-jsonb-populate-record-valid-pg args) t))
      ((string= nm "pg_column_size")
       (values (%fn-pg-column-size-pg args) t))
      (t (values nil nil)))))
