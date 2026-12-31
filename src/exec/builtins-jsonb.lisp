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
  (export '(jsonb-scalar-func jsonb-blob->jnode jnode->jsonb-blob) '#:asql.exec))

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

(defun fn-jsonb-set (args) (%fn-jsonb-edit "jsonb_set" args :set))
(defun fn-jsonb-insert (args) (%fn-jsonb-edit "jsonb_insert" args :insert))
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

;;; --- Public dispatcher for Wave 3 wiring -----------------------------------

(defun jsonb-scalar-func (name args)
  "Dispatch SQLite JSONB scalar functions. Returns (values result handled-p)."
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
      (t (values nil nil)))))
