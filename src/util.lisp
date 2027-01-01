(in-package #:asql.util)

;;; Conditions

(define-condition asql-error (error)
  ((code :initarg :code :initform "XX000" :reader asql-error-code)
   (message :initarg :message :initform "database error" :reader asql-error-message))
  (:report (lambda (c s)
             (format s "[~A] ~A" (asql-error-code c) (asql-error-message c)))))

(define-condition sql-syntax-error (asql-error)
  ((code :initform "42601")))

(define-condition sql-runtime-error (asql-error)
  ((code :initform "XX000")))

(define-condition sql-unsupported-error (asql-error)
  ((code :initform "0A000")))

(define-condition tx-abort-error (asql-error)
  ((code :initform "40000")))

(define-condition wal-corrupt-error (asql-error)
  ((code :initform "58P01")))

(define-condition io-error (asql-error)
  ((code :initform "58030")))

;;; Octet vectors

(defun make-octet-vec (len &optional (initial-element 0))
  (make-array len :element-type '(unsigned-byte 8) :initial-element initial-element))

;;; IEEE-754 double bit conversions (Arterial + SBCL)

(defun double-to-u64-bits (x)
  (let ((d (float x 1.0d0)))
    #+arterial (arterial:double-float-bits d)
    #+sbcl (let ((hi (sb-kernel:double-float-high-bits d))
                 (lo (sb-kernel:double-float-low-bits d)))
             (logior (ash (logand hi #xffffffff) 32)
                     (logand lo #xffffffff)))
    #-(or arterial sbcl) (error 'sql-unsupported-error :message "double-to-u64-bits unsupported on this CL")))

(defun u64-bits-to-double (bits)
  #+arterial (arterial:bits-double-float (logand bits #xffffffffffffffff))
  #+sbcl (let* ((u (logand bits #xffffffffffffffff))
                (hi-u (ash u -32))
                (hi (if (>= hi-u #x80000000) (- hi-u #x100000000) hi-u))
                (lo (logand u #xffffffff)))
           (sb-kernel:make-double-float hi lo))
  #-(or arterial sbcl) (error 'sql-unsupported-error :message "u64-bits-to-double unsupported on this CL"))

;;; Endian helpers

(defun u16be-ref (buf off)
  (+ (* (aref buf off) 256)
     (aref buf (+ off 1))))

(defun u16be-set (buf off val)
  (setf (aref buf off) (logand (ash val -8) #xff)
        (aref buf (+ off 1)) (logand val #xff))
  val)

(defun u32be-ref (buf off)
  (+ (aref buf (+ off 3))
     (* 256 (+ (aref buf (+ off 2))
               (* 256 (+ (aref buf (+ off 1))
                         (* 256 (aref buf off))))))))

(defun u32be-set (buf off val)
  (setf (aref buf off) (logand (ash val -24) #xff)
        (aref buf (+ off 1)) (logand (ash val -16) #xff)
        (aref buf (+ off 2)) (logand (ash val -8) #xff)
        (aref buf (+ off 3)) (logand val #xff))
  val)

(defun u16le-ref (buf off)
  (+ (aref buf off)
     (* (aref buf (+ off 1)) 256)))

(defun u16le-set (buf off val)
  (setf (aref buf off) (logand val #xff)
        (aref buf (+ off 1)) (logand (ash val -8) #xff))
  val)

(defun u32le-ref (buf off)
  (+ (aref buf off)
     (* 256 (+ (aref buf (+ off 1))
               (* 256 (+ (aref buf (+ off 2))
                         (* 256 (aref buf (+ off 3)))))))))

(defun u32le-set (buf off val)
  (setf (aref buf off) (logand val #xff)
        (aref buf (+ off 1)) (logand (ash val -8) #xff)
        (aref buf (+ off 2)) (logand (ash val -16) #xff)
        (aref buf (+ off 3)) (logand (ash val -24) #xff))
  val)

(defun u64le-ref (buf off)
  (let ((lo (u32le-ref buf off))
        (hi (u32le-ref buf (+ off 4))))
    (if (zerop hi)
        lo
        (+ lo (* hi 4294967296)))))

(defun u64le-set (buf off val)
  (u32le-set buf off (logand val #xffffffff))
  (u32le-set buf (+ off 4) (logand (ash val -32) #xffffffff))
  val)

(defun i64le-ref (buf off)
  (let ((lo (u32le-ref buf off))
        (hi (u32le-ref buf (+ off 4))))
    (cond ((zerop hi) lo)
          ((< hi #x80000000) (+ lo (* hi 4294967296)))
          (t (+ lo (* (- hi 4294967296) 4294967296))))))

(defun i64le-set (buf off val)
  ;; u64le-set masks low/high 32-bit words directly, preserving exact two's-complement
  ;; encoding without a 64-bit unsigned mask/bignum allocation.
  (u64le-set buf off val)
  val)

;;; CRC32 (ISO 3309 / IEEE 802.3 polynomial #xEDB88320)

(defparameter *crc32-table*
  (let ((tbl (make-array 256 :initial-element 0)))
    (dotimes (i 256 tbl)
      (let ((c i))
        (dotimes (j 8)
          (declare (ignorable j))
          (if (oddp c)
              (setq c (logxor #xedb88320 (ash c -1)))
              (setq c (ash c -1))))
        (setf (aref tbl i) (logand c #xffffffff))))))

(defun %build-crc32-slice-table (prev)
  (let ((tab (make-array 256)))
    (dotimes (i 256 tab)
      (let ((c (svref prev i)))
        (setf (svref tab i)
              (logxor (ash c -8)
                      (svref *crc32-table* (logand c #xff))))))))

(defparameter *crc32-t1* (%build-crc32-slice-table *crc32-table*))
(defparameter *crc32-t2* (%build-crc32-slice-table *crc32-t1*))
(defparameter *crc32-t3* (%build-crc32-slice-table *crc32-t2*))
(defparameter *crc32-t4* (%build-crc32-slice-table *crc32-t3*))
(defparameter *crc32-t5* (%build-crc32-slice-table *crc32-t4*))
(defparameter *crc32-t6* (%build-crc32-slice-table *crc32-t5*))
(defparameter *crc32-t7* (%build-crc32-slice-table *crc32-t6*))

(defun crc32-update (crc buf &optional (start 0) end)
  "Fold the octets BUF[START..END) into the running CRC32 value CRC using
slicing-by-8 tables with a byte-at-a-time tail."
  (let ((stop (or end (length buf)))
        (c (logand crc #xffffffff))
        (t0 *crc32-table*)
        (t1 *crc32-t1*)
        (t2 *crc32-t2*)
        (t3 *crc32-t3*)
        (t4 *crc32-t4*)
        (t5 *crc32-t5*)
        (t6 *crc32-t6*)
        (t7 *crc32-t7*)
        (s start))
    (loop while (<= (+ s 8) stop) do
      (let* ((x0 (logxor (svref t7 (logand (logxor c (aref buf s)) #xff))
                         (svref t6 (logand (logxor (ash c -8) (aref buf (+ s 1))) #xff))))
             (x1 (logxor (svref t5 (logand (logxor (ash c -16) (aref buf (+ s 2))) #xff))
                         (svref t4 (logand (logxor (ash c -24) (aref buf (+ s 3))) #xff))))
             (x2 (logxor (svref t3 (aref buf (+ s 4)))
                         (svref t2 (aref buf (+ s 5)))))
             (x3 (logxor (svref t1 (aref buf (+ s 6)))
                         (svref t0 (aref buf (+ s 7))))))
        (setq c (logxor (logxor x0 x1) (logxor x2 x3))))
      (incf s 8))
    (loop while (< s stop) do
      (let ((b (aref buf s)))
        (setq c (logxor (svref t0 (logand (logxor c b) #xff)) (ash c -8))))
      (incf s))
    c))

(defun crc32 (buf &optional (start 0) end)
  (logand (logxor (crc32-update #xffffffff buf start end) #xffffffff)
          #xffffffff))

;;; UTF-8 helpers

(defun utf8-byte-length (str)
  "Number of octets STR occupies when encoded as UTF-8."
  (let ((len (length str))
        (total 0))
    (dotimes (i len total)
      (let ((code (char-code (char str i))))
        (cond ((< code #x80) (incf total 1))
              ((< code #x800) (incf total 2))
              ((< code #x10000) (incf total 3))
              (t (incf total 4)))))))

(defun %string-to-utf8-wide (str)
  "Exact-size UTF-8 encoding of STR when it holds at least one non-ASCII char."
  (let* ((len (length str))
         (out (make-octet-vec (utf8-byte-length str)))
         (pos 0))
    (dotimes (i len out)
      (let ((code (char-code (char str i))))
        (cond
          ((< code #x80)
           (setf (aref out pos) code)
           (incf pos))
          ((< code #x800)
           (setf (aref out pos) (logior #xc0 (ash code -6))
                 (aref out (1+ pos)) (logior #x80 (logand code #x3f)))
           (incf pos 2))
          ((< code #x10000)
           (setf (aref out pos) (logior #xe0 (ash code -12))
                 (aref out (+ pos 1)) (logior #x80 (logand (ash code -6) #x3f))
                 (aref out (+ pos 2)) (logior #x80 (logand code #x3f)))
           (incf pos 3))
          (t
           (setf (aref out pos) (logior #xf0 (ash code -18))
                 (aref out (+ pos 1)) (logior #x80 (logand (ash code -12) #x3f))
                 (aref out (+ pos 2)) (logior #x80 (logand (ash code -6) #x3f))
                 (aref out (+ pos 3)) (logior #x80 (logand code #x3f)))
           (incf pos 4)))))))

(defun string-to-utf8 (str)
  "UTF-8 encode STR into a fresh (unsigned-byte 8) vector of exact length.
One allocation; a single-pass ASCII fast path avoids the length pre-scan."
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (let* ((len (length str))
         (out (make-array len :element-type '(unsigned-byte 8))))
    (do ((i 0 (1+ i)))
        ((>= i len) out)
      (let ((code (char-code (char str i))))
        (cond ((< code #x80)
               (setf (aref out i) code))
              (t (return-from string-to-utf8
                   (%string-to-utf8-wide str))))))))

(defun %utf8-decode-wide (buf start stop)
  "Exact-size two-pass UTF-8 decoder for BUF[START..STOP).
The decoded character count is measured first, so the result string is
allocated once at its final size.  Validation matches UTF8-TO-STRING: a
lead byte whose continuation octets fall outside BUF signals SQLSTATE 22021."
  ;; pass 1: number of decoded characters, validating every sequence length
  (let ((i start)
        (n 0))
    (loop while (< i stop)
          do (let ((b0 (aref buf i)))
               (cond
                 ((< b0 #x80) (incf n) (incf i 1))
                 ((and (= (logand b0 #xe0) #xc0) (< (1+ i) stop))
                  (incf n) (incf i 2))
                 ((and (= (logand b0 #xf0) #xe0) (< (+ i 2) stop))
                  (incf n) (incf i 3))
                 ((and (= (logand b0 #xf8) #xf0) (< (+ i 3) stop))
                  (incf n) (incf i 4))
                 (t (error 'sql-runtime-error :code "22021"
                           :message "invalid UTF-8 byte sequence")))))
    ;; pass 2: fill the exact-size string (sequence lengths already validated)
    (let ((s (make-string n))
          (pos 0))
      (setq i start)
      (loop while (< i stop)
            do (let ((b0 (aref buf i)))
                 (cond
                   ((< b0 #x80)
                    (setf (char s pos) (code-char b0))
                    (incf pos) (incf i 1))
                   ((= (logand b0 #xe0) #xc0)
                    (setf (char s pos)
                          (code-char (+ (* (logand b0 #x1f) 64)
                                        (logand (aref buf (1+ i)) #x3f))))
                    (incf pos) (incf i 2))
                   ((= (logand b0 #xf0) #xe0)
                    (let ((b1 (aref buf (+ i 1)))
                          (b2 (aref buf (+ i 2))))
                      (setf (char s pos)
                            (code-char (+ (logand b2 #x3f)
                                          (* 64 (+ (logand b1 #x3f)
                                                   (* 64 (logand b0 #x0f))))))))
                    (incf pos) (incf i 3))
                   (t
                    (let ((b1 (aref buf (+ i 1)))
                          (b2 (aref buf (+ i 2)))
                          (b3 (aref buf (+ i 3))))
                      (setf (char s pos)
                            (code-char (+ (logand b3 #x3f)
                                          (* 64 (+ (logand b2 #x3f)
                                                   (* 64 (+ (logand b1 #x3f)
                                                            (* 64 (logand b0 #x07))))))))))
                    (incf pos) (incf i 4)))))
      s)))

(defun utf8-to-string (buf &optional (start 0) end)
  "Decode the UTF-8 octets BUF[START..END) into a string.
The ASCII fast path allocates the result string once at its maximum possible
size and writes characters directly; the first octet >= #x80 hands the whole
range to %UTF8-DECODE-WIDE, which sizes the string exactly in two passes."
  (let* ((stop (or end (length buf)))
         (n (- stop start))
         (s (make-string n)))
    (do ((i start (1+ i))
         (pos 0 (1+ pos)))
        ((>= i stop) s)
      (let ((b0 (aref buf i)))
        (if (< b0 #x80)
            (setf (char s pos) (code-char b0))
            (return-from utf8-to-string (%utf8-decode-wide buf start stop)))))))

;;; Hex helpers

(defparameter *hex-digits* "0123456789abcdef")

(defun bytes-to-hex (buf &optional (start 0) end)
  (let* ((stop (or end (length buf)))
         (n (- stop start))
         (s (make-string (* n 2))))
    (dotimes (i n s)
      (let ((b (aref buf (+ start i))))
        (setf (char s (* i 2)) (char *hex-digits* (ash b -4))
              (char s (1+ (* i 2))) (char *hex-digits* (logand b #x0f)))))))

(defun hex-digit-val (ch)
  (let ((c (char-code ch)))
    (cond ((and (>= c 48) (<= c 57)) (- c 48))
          ((and (>= c 65) (<= c 70)) (- c 55))
          ((and (>= c 97) (<= c 102)) (- c 87))
          (t (error 'sql-syntax-error :message (format nil "invalid hex digit ~S" ch))))))

(defun hex-to-bytes (str)
  (let ((len (length str)))
    (when (oddp len)
      (error 'sql-syntax-error :message "odd-length hex blob literal"))
    (let ((out (make-octet-vec (/ len 2))))
      (dotimes (i (/ len 2) out)
        (setf (aref out i)
              (+ (* (hex-digit-val (char str (* i 2))) 16)
                 (hex-digit-val (char str (1+ (* i 2))))))))))

;;; OS / process helpers

(defun get-env (name)
  #+arterial (arterial:getenv name)
  #+sbcl (sb-ext:posix-getenv name)
  #-(or arterial sbcl) nil)

(defparameter *sql-dialect* :sqlite
  "Active SQL dialect (:sqlite or :postgres). Controlled via ASQL_DIALECT.")

(defun postgres-dialect-p ()
  "Return T when PostgreSQL SQL dialect semantics are active."
  (eq *sql-dialect* :postgres))

(defun parse-dialect-name (name)
  "Parse an ASQL_DIALECT string into :sqlite or :postgres (NIL if unrecognized)."
  (when name
    (let ((low (string-downcase (string-trim-ws name))))
      (cond
        ((or (string= low "") (string= low "sqlite") (string= low "sqlite3")) :sqlite)
        ((or (string= low "pg") (string= low "postgres") (string= low "postgresql")) :postgres)
        (t nil)))))

(defun exit-process (&optional (code 0))
  (ignore-errors (finish-output *standard-output*))
  (ignore-errors (finish-output *error-output*))
  #+arterial
  (let* ((libc (arterial:foreign-open))
         (exit-fn (arterial:foreign-symbol "_exit" libc)))
    (arterial:foreign-call exit-fn :void :int code))
  #+sbcl (sb-ext:exit :code code)
  #-(or arterial sbcl) (error "exit-process unsupported"))

;;; String helpers

(defun whitespace-char-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)
      (char= ch #\Newline) (char= ch #\Return)))

(defun string-trim-ws (s)
  (string-trim '(#\Space #\Tab #\Newline #\Return) s))

(defun string-ci-equal (a b)
  (and (= (length a) (length b))
       (string-equal a b)))

(defun string-starts-with-p (s prefix)
  (and (>= (length s) (length prefix))
       (string= s prefix :end1 (length prefix))))

(defun split-string-char (s sep)
  (let ((out nil) (start 0) (len (length s)))
    (dotimes (i len)
      (when (char= (char s i) sep)
        (push (subseq s start i) out)
        (setq start (1+ i))))
    (push (subseq s start len) out)
    (nreverse out)))

;;; Heat the hot UTF-8 helpers at load time: Arterial compiles functions
;;; lazily on their first call, and latency-sensitive paths (wire encoding,
;;; benchmarks) must not pay that compilation cost on their first request.

(eval-when (:load-toplevel :execute)
  (string-to-utf8 "warmup")
  (utf8-byte-length "warmup")
  (utf8-to-string (string-to-utf8 "warmup")))


