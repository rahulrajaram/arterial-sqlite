(in-package #:asql.exec)
;;; SQL runtime values, comparisons, 3VL, arithmetic, LIKE, CAST, formatting (M1)
;;;
;;; Runtime value representation:
;;;   NULL    -> :sql-null
;;;   INTEGER -> CL integer
;;;   REAL    -> double-float
;;;   TEXT    -> string
;;;   BLOB    -> (simple-array (unsigned-byte 8) (*))

;;;; ---------------------------------------------------------------------------
;;;; Basic predicates
;;;; ---------------------------------------------------------------------------

(defvar *sql-null* :sql-null)
(defconstant +sql-null+ :sql-null)
(defconstant +sql-int64-min+ -9223372036854775808)
(defconstant +sql-int64-max+ 9223372036854775807)

(defun sql-int64-or-real (n)
  "Return integer N when it fits in signed 64-bit range, else double-float."
  (if (and (>= n +sql-int64-min+) (<= n +sql-int64-max+))
      n
      (float n 1.0d0)))

(defun sql-int64-result (n)
  "Return integer N when it fits in signed 64-bit range.
In PG mode raise SQLSTATE 22003 (bigint out of range); in SQLite mode promote to double-float."
  (if (and (>= n +sql-int64-min+) (<= n +sql-int64-max+))
      n
      (if (postgres-dialect-p)
          (error 'sql-runtime-error :code "22003"
                 :message "bigint out of range")
          (float n 1.0d0))))

(defun sql-clamp-int64 (n)
  "Clamp integer N to the signed 64-bit range."
  (cond ((> n +sql-int64-max+) +sql-int64-max+)
        ((< n +sql-int64-min+) +sql-int64-min+)
        (t n)))

(defun sql-null-p (v) (eq v :sql-null))
(defun sql-integer-p (v) (integerp v))
(defun sql-real-p (v) (floatp v))
(defun sql-number-p (v) (or (integerp v) (floatp v)))
(defun sql-text-p (v) (stringp v))

(defun sql-blob-p (v)
  (and (arrayp v)
       (not (stringp v))
       (equal (array-element-type v) '(unsigned-byte 8))))

(defun sql-value-rank (v)
  "Sort rank: NULL < numeric < TEXT < BLOB."
  (cond ((sql-null-p v) 0)
        ((sql-number-p v) 1)
        ((stringp v) 2)
        ((sql-blob-p v) 3)
        (t (error 'sql-runtime-error
                  :message (format nil "not a SQL value: ~S" v)))))

;;;; ---------------------------------------------------------------------------
;;;; Sequence helpers (avoid COERCE/MAPCAR on vectors: Arterial-safe)
;;;; ---------------------------------------------------------------------------

(defun vec-to-list (v)
  (let ((out nil)
        (n (length v)))
    (do ((i (1- n) (1- i)))
        ((< i 0) out)
      (push (aref v i) out))))

(defun list-to-vec (l)
  (let* ((n (length l))
         (v (make-array n)))
    (do ((i 0 (1+ i))
         (r l (cdr r)))
        ((>= i n) v)
      (setf (aref v i) (car r)))))

(defun vec-copy (v)
  (list-to-vec (vec-to-list v)))

(defun vec-map-to-list (fn v)
  (let ((out nil)
        (n (length v)))
    (do ((i (1- n) (1- i)))
        ((< i 0) out)
      (push (funcall fn (aref v i)) out))))

(defun str-to-charlist (s)
  (let ((n (length s))
        (out nil))
    (do ((i (1- n) (1- i)))
        ((< i 0) out)
      (push (char s i) out))))

(defun sql-replace-all (s from to)
  "Replace every non-overlapping occurrence of FROM in S with TO."
  (let ((flen (length from))
        (tlen (length to))
        (n (length s))
        (acc nil))
    (do ((i 0))
        ((>= i n))
      (if (and (> flen 0)
               (<= (+ i flen) n)
               (string= from s :start1 0 :end1 flen :start2 i :end2 (+ i flen)))
          (progn (dotimes (j tlen) (push (char to j) acc))
                 (incf i flen))
          (progn (push (char s i) acc)
                 (incf i))))
    (let* ((chars (nreverse acc))
           (res (make-string (length chars))))
      (do ((l chars (cdr l))
           (k 0 (1+ k)))
          ((null l) res)
        (setf (char res k) (car l))))))

;;;; ---------------------------------------------------------------------------
;;;; Float / numeric formatting
;;;; ---------------------------------------------------------------------------

(defparameter *pg-pow10-table*
  (let ((arr (make-array 31)))
    (setf (aref arr 0) 1)
    (loop for i from 1 to 30 do (setf (aref arr i) (* (aref arr (1- i)) 10)))
    arr)
  "Exact powers of 10 from 10^0 through 10^30 for fast decimal formatting.")

(defun %pg-fast-pow10 (k)
  (if (<= k 30) (svref *pg-pow10-table* k) (expt 10 k)))

(defun %pg-strip-trailing-zeros (s)
  (let ((end (length s)))
    (loop while (and (> end 1) (char= (char s (1- end)) #\0))
          do (decf end))
    (if (= end (length s)) s (subseq s 0 end))))

(defun %pg-float-finite-p (x)
  "Return T when float X is finite (neither NaN nor +/-Infinity), safe under trapping runtimes."
  (and (floatp x)
       (= x x)
       (handler-case (= (- x x) (if (typep x 'single-float) 0.0f0 0.0d0))
         (error () nil))))

(defun %pg-float-shortest-digits (x float4-p)
  "Compute PostgreSQL-17 Ryu-parity shortest decimal for finite non-zero float X.
Uses strict-open-interval Burger-Dybvig with tie-to-even rounding.
Returns (VALUES neg-p digits exp10) where X ~ (-1)^neg * 0.digits * 10^(exp10 + 1)."
  (multiple-value-bind (sig exp sgn) (integer-decode-float x)
    (let* ((min-exp (if float4-p -149 -1074))
           (norm-sig (if float4-p #.(ash 1 23) #.(ash 1 52)))
           (unequal-margins (and (= sig norm-sig) (> exp min-exp)))
           (r (if (>= exp 0)
                  (ash sig (if unequal-margins (+ exp 2) (1+ exp)))
                  (ash sig (if unequal-margins 2 1))))
           (s (if (>= exp 0)
                  (if unequal-margins 4 2)
                  (ash 1 (- (if unequal-margins 2 1) exp))))
           (m+ (if (>= exp 0)
                   (ash 1 (if unequal-margins (1+ exp) exp))
                   (if unequal-margins 2 1)))
           (m- (if (>= exp 0) (ash 1 exp) 1))
           (k 0))
      (let ((est (floor (* (- (+ (integer-length r) 1) (integer-length s)) 30103) 100000)))
        (cond
          ((> est 0)
           (setq s (* s (%pg-fast-pow10 est))
                 k est))
          ((< est 0)
           (let ((p10 (%pg-fast-pow10 (- est))))
             (setq r (* r p10)
                   m+ (* m+ p10)
                   m- (* m- p10)
                   k est)))))
      (loop while (<= (+ r m+) s) do
        (setq r (* r 10)
              m+ (* m+ 10)
              m- (* m- 10)
              k (1- k)))
      (loop while (> (+ r m+) (* s 10)) do
        (setq s (* s 10)
              k (1+ k)))
      (let ((mant 0))
        (loop
          (multiple-value-bind (d rem) (truncate r s)
            (setq r rem)
            (let ((tc1 (< r m-))
                  (tc2 (> (+ r m+) s)))
              (cond
                ((and (not tc1) (not tc2))
                 (setq mant (+ (* mant 10) d))
                 (setq r (* r 10)
                       m+ (* m+ 10)
                       m- (* m- 10)))
                ((and tc1 (not tc2))
                 (setq mant (+ (* mant 10) d))
                 (return))
                ((and tc2 (not tc1))
                 (setq mant (+ (* mant 10) (1+ d)))
                 (return))
                (t
                 (let ((r2 (* r 2)))
                   (setq mant (+ (* mant 10)
                                 (if (or (< r2 s) (and (= r2 s) (evenp d)))
                                     d
                                     (1+ d)))))
                 (return))))))
        (values (< sgn 0) (%pg-strip-trailing-zeros (format nil "~D" mant)) k)))))

(defun %pg-float-g-digits (x ndig)
  "Round finite non-zero float X to NDIG significant decimal digits (round-half-to-even).
Returns (VALUES neg-p digits exp10) matching C snprintf(\"%.*g\", ndig, x)."
  (multiple-value-bind (sig exp sgn) (integer-decode-float x)
    (let ((num (if (>= exp 0) (ash sig exp) sig))
          (den (if (>= exp 0) 1 (ash 1 (- exp))))
          (k 0))
      (let ((est (floor (* (- (integer-length num) (integer-length den)) 30103) 100000)))
        (cond
          ((> est 0)
           (setq den (* den (%pg-fast-pow10 est))
                 k est))
          ((< est 0)
           (setq num (* num (%pg-fast-pow10 (- est)))
                 k est))))
      (loop while (< num den) do
        (setq num (* num 10)
              k (1- k)))
      (loop while (>= num (* den 10)) do
        (setq den (* den 10)
              k (1+ k)))
      (let ((p10-nm1 (%pg-fast-pow10 (1- ndig)))
            (p10-n (%pg-fast-pow10 ndig)))
        (multiple-value-bind (q r) (truncate (* num p10-nm1) den)
          (let ((r2 (* r 2)))
            (when (or (> r2 den) (and (= r2 den) (oddp q)))
              (incf q)))
          (when (= q p10-n)
            (setq q p10-nm1)
            (incf k))
          (values (< sgn 0) (%pg-strip-trailing-zeros (format nil "~D" q)) k))))))

(defun %pg-format-float-digits (neg-p digits k sci-hi)
  "Render (NEG-P, DIGITS, K) in PostgreSQL text format (scientific when K < -4 or K >= SCI-HI)."
  (with-output-to-string (out)
    (when neg-p (write-char #\- out))
    (let ((len (length digits)))
      (if (or (< k -4) (>= k sci-hi))
          (progn
            (write-char (char digits 0) out)
            (when (> len 1)
              (write-char #\. out)
              (write-string digits out :start 1))
            (write-char #\e out)
            (write-char (if (< k 0) #\- #\+) out)
            (let ((ak (abs k)))
              (when (< ak 10) (write-char #\0 out))
              (format out "~D" ak)))
          (cond
            ((< k 0)
             (write-string "0." out)
             (dotimes (i (- (- k) 1)) (write-char #\0 out))
             (write-string digits out))
            ((>= (1+ k) len)
             (write-string digits out)
             (dotimes (i (- (1+ k) len)) (write-char #\0 out)))
            (t
             (write-string digits out :start 0 :end (1+ k))
             (write-char #\. out)
             (write-string digits out :start (1+ k))))))))

(defun pg-format-float (v &optional float4-p (extra-float-digits 1))
  "Format float V (or special float string) matching PostgreSQL 17 float8/float4 output."
  (cond
    ((stringp v) v)
    ((not (floatp v)) (format nil "~A" v))
    ((not (%pg-float-finite-p v))
     (cond ((/= v v) "NaN")
           ((< v 0) "-Infinity")
           (t "Infinity")))
    (t
     (let* ((f4 (when (and float4-p (not (typep v 'single-float)))
                  (handler-case (float v 1.0f0) (error () nil))))
            (f4p (if float4-p
                     (or (typep v 'single-float)
                         (and f4 (%pg-float-finite-p f4)))
                     (typep v 'single-float)))
            (val (cond ((and float4-p (typep v 'single-float)) v)
                       ((and float4-p f4p) f4)
                       (t v)))
            (efd (if (integerp extra-float-digits)
                     (max -15 (min 3 extra-float-digits))
                     1)))
       (multiple-value-bind (sig exp sgn) (integer-decode-float val)
         (declare (ignore exp))
         (if (zerop sig)
             (if (< sgn 0) "-0" "0")
             (if (> efd 0)
                 (multiple-value-bind (neg digits k) (%pg-float-shortest-digits val f4p)
                   (%pg-format-float-digits neg digits k (if f4p 6 15)))
                 (let ((ndig (max 1 (+ (if f4p 6 15) efd))))
                   (multiple-value-bind (neg digits k) (%pg-float-g-digits val ndig)
                     (%pg-format-float-digits neg digits k ndig))))))))))

(defun format-sql-float (x)
  "Render a double-float as plain decimal text (never with a 'd' marker)."
  (cond ((null x) "0.0")
        ((= x x)
         (let ((s (format nil "~F" x)))
           (if (and (> (length s) 0) (char= (char s (1- (length s))) #\.))
               (concatenate 'string s "0")
               s)))
        (t "9.0e999")))

(defun sql-to-text (v)
  "Convert a non-NULL SQL value to TEXT."
  (cond ((stringp v) v)
        ((integerp v) (format nil "~D" v))
        ((floatp v)
         (if (postgres-dialect-p)
             (pg-format-float v nil 1)
             (format-sql-float v)))
        ((sql-blob-p v) (utf8-to-string v))
        ((sql-null-p v) "")
        (t (format nil "~A" v))))

(defun format-sql-value (v &optional (null-text "NULL"))
  "TEXT rendering of V for display (NULL -> NULL-TEXT, BLOB -> 0x hex)."
  (cond ((sql-null-p v) null-text)
        ((stringp v) v)
        ((integerp v) (format nil "~D" v))
        ((floatp v)
         (if (postgres-dialect-p)
             (pg-format-float v nil 1)
             (format-sql-float v)))
        ((sql-blob-p v) (concatenate 'string "0x" (bytes-to-hex v)))
        (t (format nil "~A" v))))

;;;; ---------------------------------------------------------------------------
;;;; Text -> number (SQLite-compatible leading numeric prefix)
;;;; ---------------------------------------------------------------------------

(defun sql-ws-p (ch)
  (let ((code (char-code ch)))
    (or (= code 32) (= code 9) (= code 10) (= code 13) (= code 11) (= code 12))))

(defun sql-blob-ascii-prefix (buf)
  "Leading bytes < 128 of byte vector BUF (preserves NUL for numeric checks)."
  (let ((n (length buf))
        (len 0))
    (do () ((or (>= len n) (>= (aref buf len) 128)))
      (incf len))
    (let ((s (make-string len)))
      (dotimes (i len s)
        (setf (char s i) (code-char (aref buf i)))))))

(defun parse-integer-prefix (s)
  "Parse the leading signed decimal integer prefix of S (SQLite CAST AS INTEGER).
Stops at '.', 'e'/'E', or any non-digit; clamps to signed 64-bit range."
  (let* ((n (length s))
         (i 0)
         (digits 0))
    (do () ((or (>= i n) (not (sql-ws-p (char s i))))) (incf i))
    (let ((start i))
      (when (and (< i n) (or (char= (char s i) #\-) (char= (char s i) #\+)))
        (incf i))
      (do () ((or (>= i n) (not (digit-char-p (char s i)))))
        (incf i)
        (incf digits))
      (if (= digits 0)
          0
          (let ((val (handler-case (parse-integer (subseq s start i))
                       (error () 0))))
            (when (or (< val -9223372036854775808) (> val 9223372036854775807))
        (error 'sql-runtime-error :code "22003"
               :message (format nil "value \"~A\" is out of range for type bigint" s)))
      val)))))

(defun parse-numeric-prefix (s)
  "Parse the leading numeric prefix of S (SQLite semantics).
Returns an integer when no '.'/'e' is present, else a double-float.
Non-numeric text yields 0."
  (let* ((n (length s))
         (i 0)
         (digits 0)
         (isfloat nil))
    (do () ((or (>= i n) (not (sql-ws-p (char s i)))) ) (incf i))
    (let ((start i))
      (when (and (< i n) (or (char= (char s i) #\-) (char= (char s i) #\+)))
        (incf i))
      (do () ((or (>= i n) (not (digit-char-p (char s i))))) (incf i) (incf digits))
      (when (and (< i n) (char= (char s i) #\.))
        (let ((j (1+ i)))
          (cond ((and (< j n) (digit-char-p (char s j)))
                 (setq isfloat t)
                 (incf i)
                 (do () ((or (>= i n) (not (digit-char-p (char s i)))))
                   (incf i)
                   (incf digits)))
                ((> digits 0)
                 (setq isfloat t)
                 (incf i)))))
      (when (and (> digits 0) (< i n) (let ((c (char s i))) (or (char= c #\e) (char= c #\E))))
        (let* ((save i)
               (j (1+ i)))
          (when (and (< j n) (or (char= (char s j) #\+) (char= (char s j) #\-)))
            (incf j))
          (if (and (< j n) (digit-char-p (char s j)))
              (progn
                (setq isfloat t)
                (do () ((or (>= j n) (not (digit-char-p (char s j))))) (incf j))
                (setq i j))
              (setq i save))))
      (when (and (> digits 0) (not isfloat))
        (let ((j i))
          (do () ((or (>= j n) (not (sql-ws-p (char s j))))) (incf j))
          (when (and (< j n) (= (char-code (char s j)) 0))
            (setq isfloat t))))
      (if (= digits 0)
          0
          (numeric-text-to-number (subseq s start i) isfloat)))))

(defun numeric-text-to-number (text isfloat)
  (if isfloat
      (let ((*read-default-float-format* 'double-float))
        (handler-case (float (read-from-string text) 1.0d0)
          (error () 0.0d0)))
      (handler-case (sql-int64-or-real (parse-integer text))
        (error () 0))))

(defun sql-to-number (v)
  "Coerce V to an INTEGER or REAL (NULL handled by callers)."
  (cond ((integerp v) v)
        ((floatp v) v)
        ((stringp v) (parse-numeric-prefix v))
        ((sql-blob-p v) (parse-numeric-prefix (sql-blob-ascii-prefix v)))
        (t 0)))

(defun sql-to-integer (v)
  (cond ((integerp v) (sql-clamp-int64 v))
        ((floatp v)
         (cond ((/= v v) 0)
               ((>= v 9223372036854775808.0d0) +sql-int64-max+)
               ((<= v -9223372036854775808.0d0) +sql-int64-min+)
               (t (truncate v))))
        ((stringp v) (parse-integer-prefix v))
        ((sql-blob-p v) (parse-integer-prefix (sql-blob-ascii-prefix v)))
        (t 0)))

(defun sql-to-float (v)
  (cond ((floatp v) v)
        ((integerp v) (float v 1.0d0))
        ((stringp v) (float (parse-numeric-prefix v) 1.0d0))
        ((sql-blob-p v) (float (parse-numeric-prefix (sql-blob-ascii-prefix v)) 1.0d0))
        (t 0.0d0)))

;;;; ---------------------------------------------------------------------------
;;;; Truth, 3VL
;;;; ---------------------------------------------------------------------------

(defun sql-truthy-p (v)
  "SQL truth value of V: NIL for false/NULL."
  (cond ((sql-null-p v) nil)
        ((integerp v) (/= v 0))
        ((floatp v) (/= v 0.0d0))
        ((stringp v) (let ((n (parse-numeric-prefix v)))
                       (if (floatp n) (/= n 0.0d0) (/= n 0))))
        ((sql-blob-p v) (let ((n (parse-numeric-prefix (sql-blob-ascii-prefix v))))
                          (if (floatp n) (/= n 0.0d0) (/= n 0))))
        (t nil)))

(defun sql-and (a b)
  "Strict three-valued AND; returns 1, 0 or NULL."
  (let ((fa (and (not (sql-null-p a)) (not (sql-truthy-p a))))
        (fb (and (not (sql-null-p b)) (not (sql-truthy-p b)))))
    (cond ((or fa fb) 0)
          ((or (sql-null-p a) (sql-null-p b)) +sql-null+)
          (t 1))))

(defun sql-or (a b)
  "Strict three-valued OR; returns 1, 0 or NULL."
  (let ((ta (and (not (sql-null-p a)) (sql-truthy-p a)))
        (tb (and (not (sql-null-p b)) (sql-truthy-p b))))
    (cond ((or ta tb) 1)
          ((or (sql-null-p a) (sql-null-p b)) +sql-null+)
          (t 0))))

(defun sql-not (a)
  (cond ((sql-null-p a) +sql-null+)
        ((sql-truthy-p a) 0)
        (t 1)))

;;;; ---------------------------------------------------------------------------
;;;; Total ordering & SQL comparisons
;;;; ---------------------------------------------------------------------------

(defun sql-blob-compare (a b)
  (let* ((la (length a))
         (lb (length b))
         (n (min la lb)))
    (dotimes (i n (cond ((< la lb) -1) ((> la lb) 1) (t 0)))
      (cond ((< (aref a i) (aref b i)) (return-from sql-blob-compare -1))
            ((> (aref a i) (aref b i)) (return-from sql-blob-compare 1))))))

;;;; ---------------------------------------------------------------------------
;;;; Collations (BINARY and ASCII-case-insensitive NOCASE)
;;;; ---------------------------------------------------------------------------
;;;
;;; NOCASE folds only the ASCII letters A-Z to a-z; every other character is
;;; compared unchanged.  No locale or Unicode-aware case mapping is ever used.

(defparameter *supported-collations* '("BINARY" "NOCASE" "RTRIM")
  "Collation names this engine understands (SQLite's full built-in set).")

(defun %strip-ident-quotes (s)
  "Remove one pair of surrounding double quotes from S when present."
  (let ((n (length s)))
    (if (and (>= n 2)
             (char= (char s 0) #\")
             (char= (char s (1- n)) #\"))
        (subseq s 1 (1- n))
        s)))

(defun %pg-normalize-collation-name (raw)
  "Normalize a PostgreSQL collation name (optional pg_catalog. prefix and
double quotes).  Maps C, POSIX, and DEFAULT to \"BINARY\"; returns NIL if
unknown."
  (let* ((dot (position #\. raw))
         (unqual (if dot
                     (let ((schema (%strip-ident-quotes (subseq raw 0 dot))))
                       (if (string-equal schema "pg_catalog")
                           (subseq raw (1+ dot))
                           raw))
                     raw))
         (name (string-upcase (%strip-ident-quotes unqual))))
    (cond ((member name '("C" "POSIX" "DEFAULT") :test #'string=) "BINARY")
          ((member name *supported-collations* :test #'string=) name)
          (t nil))))

(defun sql-collation-name (name)
  "Canonical upper-case collation name; NIL becomes BINARY.  In PostgreSQL
dialect mode, C, POSIX, DEFAULT (and pg_catalog-qualified forms) map to
BINARY.  An unknown name is refused loudly instead of silently behaving
like BINARY."
  (let* ((raw (cond ((null name) "BINARY")
                    ((stringp name) name)
                    (t (format nil "~A" name))))
         (resolved (if (postgres-dialect-p)
                       (%pg-normalize-collation-name raw)
                       (let ((s (string-upcase raw)))
                         (and (member s *supported-collations* :test #'string=)
                              s)))))
    (if resolved
        resolved
        (error 'sql-runtime-error :code "42704"
               :message (format nil "no such collation sequence: ~A" name)))))

(defun sql-nocase-fold (s)
  "ASCII-lower-case copy of S (A-Z only; all other characters unchanged)."
  (let* ((n (length s))
         (out (make-string n)))
    (dotimes (i n out)
      (let ((c (char s i)))
        (setf (char out i)
              (let ((code (char-code c)))
                (if (and (>= code 65) (<= code 90))
                    (code-char (+ code 32))
                    c)))))))

(defun sql-rtrim-spaces (s)
  "Copy of S with trailing ASCII space characters (0x20) removed (SQLite RTRIM)."
  (let ((end (length s)))
    (loop while (and (> end 0) (char= (char s (1- end)) #\Space))
          do (decf end))
    (if (= end (length s)) s (subseq s 0 end))))

(defun sql-text-compare (a b coll)
  "Compare two strings under collation COLL (-1, 0, 1)."
  (cond
    ((and coll (string-equal coll "NOCASE"))
     (let ((fa (sql-nocase-fold a))
           (fb (sql-nocase-fold b)))
       (cond ((string< fa fb) -1) ((string> fa fb) 1) (t 0))))
    ((and coll (string-equal coll "RTRIM"))
     (let ((fa (sql-rtrim-spaces a))
           (fb (sql-rtrim-spaces b)))
       (cond ((string< fa fb) -1) ((string> fa fb) 1) (t 0))))
    (t
     (cond ((string< a b) -1) ((string> a b) 1) (t 0)))))

(defun sql-value-compare (a b &optional coll)
  "Total order comparison of two SQL values (-1, 0, 1).
NULL sorts lowest, then numerics, then TEXT, then BLOB.  COLL selects the
collation used when both values are TEXT (NIL = BINARY)."
  (let ((ra (sql-value-rank a))
        (rb (sql-value-rank b)))
    (cond ((< ra rb) -1)
          ((> ra rb) 1)
          ((= ra 0) 0)
          ((= ra 1) (cond ((< a b) -1) ((> a b) 1) (t 0)))
          ((= ra 2) (sql-text-compare a b coll))
          (t (sql-blob-compare a b)))))

(defun sql-compare-op (op a b &optional coll)
  "SQL comparison operator with NULL propagation. Returns 1, 0 or NULL."
  (if (or (sql-null-p a) (sql-null-p b))
      +sql-null+
      (let ((c (sql-value-compare a b coll)))
        (if (case op
              (:eq (= c 0))
              (:ne (/= c 0))
              (:lt (< c 0))
              (:le (<= c 0))
              (:gt (> c 0))
              (:ge (>= c 0))
              (t (error 'sql-runtime-error
                        :message (format nil "unknown comparison operator ~S" op))))
            1 0))))

(defun sql-collate-key (v coll)
  "Hash key for V under collation COLL: NOCASE folds ASCII case in TEXT, RTRIM
strips trailing ASCII spaces, every other value keeps SQL-VALUE-KEY identity."
  (let ((k (sql-value-key v)))
    (cond
      ((and coll (string-equal coll "NOCASE") (stringp k)) (sql-nocase-fold k))
      ((and coll (string-equal coll "RTRIM") (stringp k)) (sql-rtrim-spaces k))
      (t k))))

(defun sql-null-equal-p (a b)
  "Equality treating NULL as equal to NULL (GROUP BY / IS NOT DISTINCT FROM)."
  (cond ((and (sql-null-p a) (sql-null-p b)) t)
        ((or (sql-null-p a) (sql-null-p b)) nil)
        (t (= 0 (sql-value-compare a b)))))

(defun sql-value-key (v)
  "Hash key such that numerically-equal numbers share a key, and NULLs group."
  (cond ((sql-null-p v) :asql-key-null)
        ((integerp v) v)
        ((floatp v) (if (and (<= (abs v) 9007199254740992d0)
                             (= v (float (truncate v) 1.0d0)))
                        (truncate v)
                        v))
        ((stringp v) v)
        ((sql-blob-p v) (cons :asql-key-blob (vec-to-list v)))
        (t v)))


;;;; ---------------------------------------------------------------------------
;;;; Arithmetic & concatenation
;;;; ---------------------------------------------------------------------------

(defun pg-float-decimal-parts (x)
  "Return (VALUES mantissa scale) for finite double-float X using its ~F decimal
representation so that X == mantissa / 10^scale, or NIL when non-finite/unparseable."
  (when (and (floatp x) (= x x) (= (- x x) 0.0d0))
    (let* ((s (format nil "~F" x))
           (n (length s))
           (i 0)
           (neg nil)
           (saw-dot nil)
           (digits 0)
           (scale 0)
           (val 0))
      (when (and (< i n) (or (char= (char s i) #\-) (char= (char s i) #\+)))
        (setq neg (char= (char s i) #\-))
        (incf i))
      (do () ((>= i n))
        (let ((ch (char s i)))
          (cond
            ((digit-char-p ch)
             (setq val (+ (* val 10) (digit-char-p ch)))
             (incf digits)
             (when saw-dot (incf scale)))
            ((and (char= ch #\.) (not saw-dot))
             (setq saw-dot t))
            (t (return-from pg-float-decimal-parts nil))))
        (incf i))
      (when (> digits 0)
        (values (if neg (- val) val) scale)))))

(defun pg-number-decimal-parts (x)
  "Return (VALUES mantissa scale) for exact integer or finite double-float X."
  (if (integerp x)
      (values x 0)
      (pg-float-decimal-parts x)))

(defun pg-decimal-add-parts (m1 s1 m2 s2)
  "Return (VALUES mantissa scale) for the exact sum of m1*10^-s1 + m2*10^-s2."
  (if (= s1 s2)
      (values (+ m1 m2) s1)
      (let ((max-scale (max s1 s2)))
        (values (+ (* m1 (expt 10 (- max-scale s1)))
                   (* m2 (expt 10 (- max-scale s2))))
                max-scale))))

(defun pg-decimal-parts-to-float (mantissa scale)
  "Convert exact scaled decimal MANTISSA * 10^-SCALE to double-float in a single rounding step."
  (cond ((zerop mantissa) 0.0d0)
        ((<= scale 0) (float (* mantissa (expt 10 (- scale))) 1.0d0))
        (t (float (/ mantissa (expt 10 scale)) 1.0d0))))

(defun pg-decimal-format-parts (mantissa scale &optional (min-scale 0))
  "Format exact scaled decimal MANTISSA * 10^-SCALE as a plain decimal string,
preserving at least MIN-SCALE fractional digits (helper for future NUMERIC(p,s) formatting)."
  (let* ((neg (< mantissa 0))
         (abs-m (abs mantissa))
         (target-scale (max scale min-scale))
         (scaled (if (> target-scale scale)
                     (* abs-m (expt 10 (- target-scale scale)))
                     abs-m))
         (sign (if (and neg (not (zerop scaled))) "-" "")))
    (if (<= target-scale 0)
        (format nil "~A~D" sign (* scaled (expt 10 (- target-scale))))
        (let* ((divisor (expt 10 target-scale))
               (int-part (truncate scaled divisor))
               (frac-raw (format nil "~D" (rem scaled divisor)))
               (pad (max 0 (- target-scale (length frac-raw))))
               (frac-str (if (> pad 0)
                             (concatenate 'string
                                          (make-string pad :initial-element #\0)
                                          frac-raw)
                             frac-raw)))
          (format nil "~A~D.~A" sign int-part frac-str)))))

(defun pg-decimal-format-rounded (mantissa scale target-scale)
  "Format MANTISSA * 10^-SCALE rounded half-away-from-zero to TARGET-SCALE fractional digits."
  (if (<= scale target-scale)
      (pg-decimal-format-parts mantissa scale target-scale)
      (let* ((neg (< mantissa 0))
             (abs-m (abs mantissa))
             (divisor (expt 10 (- scale target-scale)))
             (q (truncate abs-m divisor))
             (r (rem abs-m divisor))
             (half (truncate divisor 2)))
        (when (>= r half)
          (incf q))
        (pg-decimal-format-parts (if neg (- q) q) target-scale target-scale))))

(defun pg-exact-float-mod (x y)
  "Compute exact decimal remainder of numbers X and Y (PG numeric mod).
Preserves full precision for integers > 2^53 mixed with double-floats.
Falls back to CL REM if either operand is non-finite or unparseable."
  (multiple-value-bind (mx sx) (pg-number-decimal-parts x)
    (multiple-value-bind (my sy) (pg-number-decimal-parts y)
      (if (and mx my (not (zerop my)))
          (let* ((max-scale (max sx sy))
                 (ix (* mx (expt 10 (- max-scale sx))))
                 (iy (* my (expt 10 (- max-scale sy))))
                 (r (rem ix iy)))
            (if (zerop r)
                0.0d0
                (float (/ r (expt 10 max-scale)) 1.0d0)))
          (rem (sql-to-float x) (sql-to-float y))))))

(defun pg-special-float-kind (v)
  "Return :nan, :pos-inf, or :neg-inf for canonical PG non-finite float strings, else NIL."
  (when (stringp v)
    (cond ((string= v "NaN") :nan)
          ((string= v "Infinity") :pos-inf)
          ((string= v "-Infinity") :neg-inf)
          (t nil))))

(defun pg-special-float-string (kind)
  "Canonical PostgreSQL text form for special float KIND."
  (case kind
    (:nan "NaN")
    (:pos-inf "Infinity")
    (:neg-inf "-Infinity")))

(defun pg-special-float-add-kind (k1 k2)
  "Combine two special-float kinds (each NIL, :nan, :pos-inf, or :neg-inf) under addition."
  (cond ((or (eq k1 :nan) (eq k2 :nan)) :nan)
        ((null k1) k2)
        ((null k2) k1)
        ((eq k1 k2) k1)
        (t :nan)))

(defun pg-special-float-arith (op a b)
  "Evaluate OP on A and B when at least one is a PG special float string."
  (let ((ka (pg-special-float-kind a))
        (kb (pg-special-float-kind b)))
    (cond
      ((or (eq ka :nan) (eq kb :nan)) "NaN")
      ((eq op :add)
       (pg-special-float-string (pg-special-float-add-kind ka kb)))
      ((eq op :sub)
       (let ((neg-kb (case kb (:pos-inf :neg-inf) (:neg-inf :pos-inf) (t nil))))
         (pg-special-float-string (pg-special-float-add-kind ka neg-kb))))
      ((eq op :mul)
       (let ((va (or ka (let ((n (sql-to-number a)))
                          (cond ((zerop n) :zero) ((< n 0) :neg) (t :pos)))))
             (vb (or kb (let ((n (sql-to-number b)))
                          (cond ((zerop n) :zero) ((< n 0) :neg) (t :pos))))))
         (cond ((or (eq va :zero) (eq vb :zero)) "NaN")
               ((or (and (or (eq va :pos-inf) (eq va :pos))
                         (or (eq vb :pos-inf) (eq vb :pos)))
                    (and (or (eq va :neg-inf) (eq va :neg))
                         (or (eq vb :neg-inf) (eq vb :neg))))
                "Infinity")
               (t "-Infinity"))))
      ((eq op :div)
       (cond ((and ka kb) "NaN")
             (kb
              (let* ((na (sql-to-number a))
                     (a-neg (if (floatp na)
                                (= (logand (ash (double-to-u64-bits (float na 1.0d0)) -63) 1) 1)
                                (< na 0)))
                     (b-neg (eq kb :neg-inf)))
                (if (eq a-neg b-neg) 0.0d0 -0.0d0)))
             (t
              (let ((nb (sql-to-number b)))
                (if (zerop nb)
                    (error 'sql-runtime-error :code "22012" :message "division by zero")
                    (if (eq (eq ka :pos-inf) (> nb 0))
                        "Infinity"
                        "-Infinity"))))))
      ((eq op :mod)
       (cond ((and ka kb) "NaN")
             (kb (float (sql-to-number a) 1.0d0))
             (t
              (let ((nb (sql-to-number b)))
                (when (zerop nb)
                  (error 'sql-runtime-error :code "22012" :message "division by zero"))
                "NaN"))))
      (t "NaN"))))

(defun sql-float-arith (op x y)
  "Perform floating-point OP (:add :sub :mul :div) on double-floats X and Y.
In PG mode, map floating-point overflow, underflow, and non-finite results to SQLSTATE 22003."
  (if (postgres-dialect-p)
      (handler-case
          (let ((res (case op
                       (:add (+ x y))
                       (:sub (- x y))
                       (:mul (* x y))
                       (:div (/ x y)))))
            (when (not (finite-double-p res))
              (error 'sql-runtime-error :code "22003"
                     :message "value out of range: overflow"))
            (when (and (= res 0.0d0)
                       (or (eq op :mul) (eq op :div))
                       (/= x 0.0d0)
                       (/= y 0.0d0)
                       (finite-double-p x)
                       (finite-double-p y))
              (error 'sql-runtime-error :code "22003"
                     :message "value out of range: underflow"))
            res)
        (floating-point-overflow ()
          (error 'sql-runtime-error :code "22003"
                 :message "value out of range: overflow"))
        (floating-point-underflow ()
          (error 'sql-runtime-error :code "22003"
                 :message "value out of range: underflow"))
        (floating-point-invalid-operation ()
          (error 'sql-runtime-error :code "22003"
                 :message "value out of range: overflow")))
      (case op
        (:add (+ x y))
        (:sub (- x y))
        (:mul (* x y))
        (:div (/ x y)))))

(defun sql-arith (op a b)
  (if (or (sql-null-p a) (sql-null-p b))
      +sql-null+
      (if (and (postgres-dialect-p)
               (or (pg-special-float-kind a) (pg-special-float-kind b)))
          (pg-special-float-arith op a b)
          (let ((x (sql-to-number a))
                (y (sql-to-number b)))
            (cond
              ((eq op :add)
               (if (and (integerp x) (integerp y))
                   (sql-int64-result (+ x y))
                   (sql-float-arith :add (sql-to-float x) (sql-to-float y))))
              ((eq op :sub)
               (if (and (integerp x) (integerp y))
                   (sql-int64-result (- x y))
                   (sql-float-arith :sub (sql-to-float x) (sql-to-float y))))
              ((eq op :mul)
               (if (and (integerp x) (integerp y))
                   (sql-int64-result (* x y))
                   (sql-float-arith :mul (sql-to-float x) (sql-to-float y))))
              ((eq op :div)
               (if (and (integerp x) (integerp y))
                   (if (zerop y)
                       (if (postgres-dialect-p)
                           (error 'sql-runtime-error :code "22012" :message "division by zero")
                           +sql-null+)
                       (sql-int64-result (truncate x y)))
                   (let ((fy (sql-to-float y)))
                     (if (= fy 0.0d0)
                         (if (postgres-dialect-p)
                             (error 'sql-runtime-error :code "22012" :message "division by zero")
                             +sql-null+)
                         (sql-float-arith :div (sql-to-float x) fy)))))
              ((eq op :mod)
               (if (and (integerp x) (integerp y))
                   (if (zerop y)
                       (if (postgres-dialect-p)
                           (error 'sql-runtime-error :code "22012" :message "division by zero")
                           +sql-null+)
                       (sql-int64-result (rem x y)))
                   (if (postgres-dialect-p)
                       (if (if (floatp y) (= y 0.0d0) (zerop y))
                           (error 'sql-runtime-error :code "22012" :message "division by zero")
                           (pg-exact-float-mod x y))
                       (let ((ix (sql-to-integer x))
                             (iy (sql-to-integer y)))
                         (if (zerop iy)
                             +sql-null+
                             (float (rem ix iy) 1.0d0))))))
              (t (error 'sql-runtime-error
                        :message (format nil "unknown arithmetic operator ~S" op))))))))

(defun sql-negate (a)
  (if (sql-null-p a)
      +sql-null+
      (let ((sf (and (postgres-dialect-p) (pg-special-float-kind a))))
        (if sf
            (case sf
              (:nan "NaN")
              (:pos-inf "-Infinity")
              (:neg-inf "Infinity"))
            (let ((n (sql-to-number a)))
              (if (integerp n) (sql-int64-result (- n)) (- (sql-to-float n))))))))

(defun sql-concat (a b)
  (if (or (sql-null-p a) (sql-null-p b))
      +sql-null+
      (concatenate 'string (sql-to-text a) (sql-to-text b))))

;;;; ---------------------------------------------------------------------------
;;;; LIKE
;;;; ---------------------------------------------------------------------------

(defun sql-char-ci-equal (a b)
  (let ((ca (char-code a))
        (cb (char-code b)))
    (when (and (>= ca 65) (<= ca 90)) (setq ca (+ ca 32)))
    (when (and (>= cb 65) (<= cb 90)) (setq cb (+ cb 32)))
    (= ca cb)))

(defun sql-like-match-p (text pattern esc &optional force-ci)
  "LIKE matcher: case-sensitive in PG mode (unless FORCE-CI for ILIKE), ASCII case-insensitive in SQLite mode.
ESC is NIL or a character."
  (let ((slen (length text))
        (plen (length pattern))
        (pg (postgres-dialect-p))
        (cs (and (not force-ci) (postgres-dialect-p))))
    (labels ((ch-eq (a b)
               (if cs (char= a b) (sql-char-ci-equal a b)))
             (rec (si pj)
               (cond
                 ((>= pj plen) (>= si slen))
                 (t (let ((pc (char pattern pj)))
                      (cond
                        ((and esc (char= pc esc))
                         (if (>= (1+ pj) plen)
                             (if pg
                                 (error 'sql-runtime-error :code "22025"
                                        :message "LIKE pattern must not end with escape character")
                                 (and (< si slen)
                                      (ch-eq (char text si) pc)
                                      (rec (1+ si) (1+ pj))))
                             (and (< si slen)
                                  (ch-eq (char text si) (char pattern (1+ pj)))
                                  (rec (1+ si) (+ pj 2)))))
                        ((char= pc #\%) (or (rec si (1+ pj))
                                            (and (< si slen) (rec (1+ si) pj))))
                        ((char= pc #\_) (and (< si slen) (rec (1+ si) (1+ pj))))
                        (t (and (< si slen)
                                (ch-eq (char text si) pc)
                                (rec (1+ si) (1+ pj))))))))))
      (rec 0 0))))

(defun sql-like-ci (text pattern esc)
  "NULL-propagating always-case-insensitive LIKE (for PostgreSQL ILIKE). Returns 1/0/NULL."
  (if (or (sql-null-p text) (sql-null-p pattern))
      +sql-null+
      (let* ((ttext (sql-to-text text))
             (tpat (sql-to-text pattern))
             (esc-ch (cond ((or (null esc) (sql-null-p esc)) nil)
                           (t (let ((es (sql-to-text esc)))
                                (when (/= (length es) 1)
                                  (error 'sql-runtime-error
                                         :message "ESCAPE expression must be a single character"))
                                (char es 0))))))
        (if (sql-like-match-p ttext tpat esc-ch t) 1 0))))

(defun sql-like (text pattern esc)
  "NULL-propagating LIKE. Returns 1/0/NULL."
  (if (or (sql-null-p text) (sql-null-p pattern))
      +sql-null+
      (let* ((ttext (sql-to-text text))
             (tpat (sql-to-text pattern))
             (esc-ch (cond ((or (null esc) (sql-null-p esc)) nil)
                           (t (let ((es (sql-to-text esc)))
                                (when (/= (length es) 1)
                                  (error 'sql-runtime-error
                                         :message "ESCAPE expression must be a single character"))
                                (char es 0))))))
        (if (sql-like-match-p ttext tpat esc-ch) 1 0))))

(defun sql-glob-match-p (text pattern)
  "Case-sensitive SQLite GLOB matcher supporting *, ?, and [...] classes."
  (let ((slen (length text))
        (plen (length pattern)))
    (labels ((match-class (tc pj)
               (let ((j (1+ pj)))
                 (when (>= j plen) (return-from match-class nil))
                 (let ((negated nil)
                       (matched nil)
                       (first-p t))
                   (when (char= (char pattern j) #\^)
                     (setq negated t)
                     (incf j))
                   (loop while (< j plen) do
                     (let ((c1 (char pattern j)))
                       (when (and (not first-p) (char= c1 #\]))
                         (return-from match-class
                           (cons (if negated (not matched) matched) (1+ j))))
                       (setq first-p nil)
                       (if (and (< (+ j 2) plen)
                                (char= (char pattern (1+ j)) #\-)
                                (not (char= (char pattern (+ j 2)) #\])))
                           (let ((c2 (char pattern (+ j 2))))
                             (when (and (char>= tc c1) (char<= tc c2))
                               (setq matched t))
                             (incf j 3))
                           (progn
                             (when (char= tc c1) (setq matched t))
                             (incf j)))))
                   nil)))
             (rec (si pj)
               (cond
                 ((>= pj plen) (>= si slen))
                 (t (let ((pc (char pattern pj)))
                      (cond
                        ((char= pc #\*)
                         (or (rec si (1+ pj))
                             (and (< si slen) (rec (1+ si) pj))))
                        ((char= pc #\?)
                         (and (< si slen) (rec (1+ si) (1+ pj))))
                        ((char= pc #\[)
                         (and (< si slen)
                              (let ((res (match-class (char text si) pj)))
                                (and res (car res) (rec (1+ si) (cdr res))))))
                        (t (and (< si slen)
                                (char= (char text si) pc)
                                (rec (1+ si) (1+ pj))))))))))
      (rec 0 0))))

(defun sql-glob (text pattern)
  "NULL-propagating case-sensitive GLOB. Returns 1/0/NULL."
  (if (or (sql-null-p text) (sql-null-p pattern))
      +sql-null+
      (if (sql-glob-match-p (sql-to-text text) (sql-to-text pattern)) 1 0)))

;;;; ---------------------------------------------------------------------------
;;;; CAST
;;;; ---------------------------------------------------------------------------

(defun pg-trim-ws (s)
  "Return copy of S with leading and trailing SQL whitespace removed."
  (let ((start 0)
        (end (length s)))
    (do () ((or (>= start end) (not (sql-ws-p (char s start)))))
      (incf start))
    (do () ((or (<= end start) (not (sql-ws-p (char s (1- end))))))
      (decf end))
    (if (and (= start 0) (= end (length s)))
        s
        (subseq s start end))))

(defun pg-parse-integer (s &optional (type-name "bigint"))
  "Strict PostgreSQL integer parser (PG 16+ non-decimal prefixes and underscores).
Raises sql-runtime-error 22P02 on invalid syntax and 22003 with TYPE-NAME when
outside signed 64-bit range."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (i 0)
         (neg nil)
         (base 10)
         (non-decimal nil)
         (digits 0)
         (prev-underscore nil)
         (acc nil))
    (when (= n 0)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type integer: \"~A\"" s)))
    (let ((c (char trimmed i)))
      (cond ((char= c #\-) (setq neg t) (incf i))
            ((char= c #\+) (incf i))))
    (when (and (< (1+ i) n) (char= (char trimmed i) #\0))
      (let ((p (char trimmed (1+ i))))
        (cond ((or (char= p #\x) (char= p #\X))
               (setq base 16 non-decimal t i (+ i 2)))
              ((or (char= p #\o) (char= p #\O))
               (setq base 8 non-decimal t i (+ i 2)))
              ((or (char= p #\b) (char= p #\B))
               (setq base 2 non-decimal t i (+ i 2))))))
    (when (and non-decimal (< i n) (char= (char trimmed i) #\_))
      ;; PG allows a single underscore immediately after 0x/0o/0b prefix.
      (incf i))
    (do () ((>= i n))
      (let ((ch (char trimmed i)))
        (cond
          ((char= ch #\_)
           (when (or (= digits 0) prev-underscore)
             (error 'sql-runtime-error :code "22P02"
                    :message (format nil "invalid input syntax for type integer: \"~A\"" s)))
           (setq prev-underscore t)
           (incf i))
          ((digit-char-p ch base)
           (push ch acc)
           (incf digits)
           (setq prev-underscore nil)
           (incf i))
          (t
           (error 'sql-runtime-error :code "22P02"
                  :message (format nil "invalid input syntax for type integer: \"~A\"" s))))))
    (when (or (= digits 0) prev-underscore)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type integer: \"~A\"" s)))
    (let* ((chars (nreverse acc))
           (clean (make-string digits))
           (val (progn
                  (do ((l chars (cdr l))
                       (k 0 (1+ k)))
                      ((null l))
                    (setf (char clean k) (car l)))
                  (handler-case
                      (let ((mag (parse-integer clean :radix base)))
                        (if neg (- mag) mag))
                    (error ()
                      (error 'sql-runtime-error :code "22P02"
                             :message (format nil "invalid input syntax for type integer: \"~A\"" s)))))))
      (when (or (< val -9223372036854775808) (> val 9223372036854775807))
        (error 'sql-runtime-error :code "22003"
               :message (format nil "value \"~A\" is out of range for type ~A" s type-name)))
      val)))

(defun pg-float-text-nonzero-p (s)
  "Return T when validated numeric string S has a nonzero mantissa digit."
  (let ((n (length s))
        (i 0))
    (do () ((>= i n) nil)
      (let ((c (char s i)))
        (cond ((or (char= c #\e) (char= c #\E)) (return nil))
              ((and (char>= c #\1) (char<= c #\9)) (return t)))
        (incf i)))))

(defun pg-coerce-float4 (v &optional raw-label)
  "Round finite float/number V to IEEE-754 binary32 precision (stored as double-float).
Raises SQLSTATE 22003 on float4 overflow or non-zero underflow to zero."
  (when (pg-special-float-kind v)
    (return-from pg-coerce-float4 v))
  (let ((d (if (floatp v) v (float v 1.0d0)))
        (label (or raw-label v)))
    (when (= d 0.0d0)
      (return-from pg-coerce-float4 d))
    (handler-case
        (let* ((f (float d 1.0f0))
               (back (float f 1.0d0)))
          (when (or (/= back back) (/= (- back back) 0.0d0) (= back 0.0d0))
            (error 'sql-runtime-error :code "22003"
                   :message (format nil "\"~A\" is out of range for type real" label)))
          back)
      (error ()
        (error 'sql-runtime-error :code "22003"
               :message (format nil "\"~A\" is out of range for type real" label))))))

(defun pg-int-type-name (ty)
  "Canonical PostgreSQL error type name for integer type string TY."
  (cond ((member ty '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=) "smallint")
        ((member ty '("INT4" "INT" "INTEGER" "SERIAL") :test #'string=) "integer")
        (t "bigint")))

(defun pg-int-cast-result (n ty)
  "Validate integer N against the PostgreSQL range for integer type TY.
Raises SQLSTATE 22003 with the matching PG type name on overflow."
  (cond ((member ty '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=)
         (if (and (>= n -32768) (<= n 32767))
             n
             (error 'sql-runtime-error :code "22003"
                    :message "smallint out of range")))
        ((member ty '("INT4" "INT" "INTEGER" "SERIAL") :test #'string=)
         (if (and (>= n -2147483648) (<= n 2147483647))
             n
             (error 'sql-runtime-error :code "22003"
                    :message "integer out of range")))
        (t (sql-int64-result n))))

(defun pg-parse-float (s &optional (type-name "double precision"))
  "Strict PostgreSQL float/numeric parser. Accepts NaN, [+-]Inf, [+-]Infinity.
Raises sql-runtime-error 22P02 on invalid syntax and 22003 on overflow/underflow."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (i 0)
         (digits 0))
    (when (= n 0)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type ~A: \"~A\"" type-name s)))
    (let ((low (string-downcase trimmed)))
      (cond ((or (string= low "nan") (string= low "+nan") (string= low "-nan"))
             (return-from pg-parse-float "NaN"))
            ((or (string= low "infinity") (string= low "+infinity")
                 (string= low "inf") (string= low "+inf"))
             (return-from pg-parse-float "Infinity"))
            ((or (string= low "-infinity") (string= low "-inf"))
             (return-from pg-parse-float "-Infinity"))))
    (when (or (char= (char trimmed i) #\-) (char= (char trimmed i) #\+))
      (incf i))
    (do () ((or (>= i n) (not (digit-char-p (char trimmed i)))))
      (incf i)
      (incf digits))
    (when (and (< i n) (char= (char trimmed i) #\.))
      (incf i)
      (do () ((or (>= i n) (not (digit-char-p (char trimmed i)))))
        (incf i)
        (incf digits)))
    (when (= digits 0)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type ~A: \"~A\"" type-name s)))
    (when (and (< i n) (let ((c (char trimmed i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (when (and (< i n) (or (char= (char trimmed i) #\+) (char= (char trimmed i) #\-)))
        (incf i))
      (let ((edigits 0))
        (do () ((or (>= i n) (not (digit-char-p (char trimmed i)))))
          (incf i)
          (incf edigits))
        (when (= edigits 0)
          (error 'sql-runtime-error :code "22P02"
                 :message (format nil "invalid input syntax for type ~A: \"~A\"" type-name s)))))
    (when (/= i n)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type ~A: \"~A\"" type-name s)))
    (let ((*read-default-float-format* 'double-float))
      (handler-case
          (let ((val (float (read-from-string trimmed) 1.0d0)))
            (when (or (not (finite-double-p val))
                      (and (= val 0.0d0) (pg-float-text-nonzero-p trimmed)))
              (error 'sql-runtime-error :code "22003"
                     :message (format nil "\"~A\" is out of range for type ~A" s type-name)))
            (if (and (= val 0.0d0)
                     (> (length trimmed) 0)
                     (char= (char trimmed 0) #\-))
                -0.0d0
                val))
        (error ()
          (error 'sql-runtime-error :code "22003"
                 :message (format nil "\"~A\" is out of range for type ~A" s type-name)))))))

(defun pg-parse-boolean (s)
  "Strict PostgreSQL boolean parser. Returns 1 or 0, or raises sql-runtime-error 22P02."
  (let ((low (string-downcase (pg-trim-ws s))))
    (cond ((or (string= low "true") (string= low "t") (string= low "1")
               (string= low "yes") (string= low "on"))
           1)
          ((or (string= low "false") (string= low "f") (string= low "0")
               (string= low "no") (string= low "off"))
           0)
          (t (error 'sql-runtime-error :code "22P02"
                    :message (format nil "invalid input syntax for type boolean: \"~A\"" s))))))

(defun pg-parse-bytea (s)
  "Parse PostgreSQL bytea input in hex ('\\x...') or escape format into an octet vector."
  (let ((n (length s)))
    (if (and (>= n 2) (char= (char s 0) #\\) (char= (char s 1) #\x))
        ;; Hex format: ignore ASCII whitespace, require even number of hex digits.
        (let ((i 2)
              (nibbles nil))
          (loop while (< i n) do
            (let ((ch (char s i)))
              (cond
                ((sql-ws-p ch) (incf i))
                (t
                 (let ((d (digit-char-p ch 16)))
                   (unless d
                     (error 'sql-runtime-error :code "22023"
                            :message (format nil "invalid hexadecimal digit: \"~A\"" ch)))
                   (push d nibbles)
                   (incf i))))))
          (let ((digits (nreverse nibbles)))
            (when (oddp (length digits))
              (error 'sql-runtime-error :code "22023"
                     :message "invalid hexadecimal data: odd number of digits"))
            (let* ((out (make-octet-vec (/ (length digits) 2)))
                   (k 0))
              (loop while digits do
                (let ((hi (pop digits))
                      (lo (pop digits)))
                  (setf (aref out k) (logior (ash hi 4) lo))
                  (incf k)))
              out)))
        ;; Escape format: '\\\\' -> '\\', '\\OOO' (000..377) -> byte, raw UTF-8 otherwise.
        (let ((bytes (string-to-utf8 s))
              (out (make-array 0 :element-type '(unsigned-byte 8)
                               :fill-pointer 0 :adjustable t))
              (i 0))
          (let ((blen (length bytes)))
            (loop while (< i blen) do
              (let ((b (aref bytes i)))
                (cond
                  ((/= b 92) ;; not backslash
                   (vector-push-extend b out)
                   (incf i))
                  ((>= (1+ i) blen)
                   (error 'sql-runtime-error :code "22P02"
                          :message "invalid input syntax for type bytea"))
                  ((= (aref bytes (1+ i)) 92)
                   (vector-push-extend 92 out)
                   (incf i 2))
                  ((and (< (+ i 3) blen)
                        (<= 48 (aref bytes (1+ i)) 51)     ;; '0'..'3'
                        (<= 48 (aref bytes (+ i 2)) 55)    ;; '0'..'7'
                        (<= 48 (aref bytes (+ i 3)) 55))   ;; '0'..'7'
                   (let ((val (+ (* (- (aref bytes (1+ i)) 48) 64)
                                 (* (- (aref bytes (+ i 2)) 48) 8)
                                 (- (aref bytes (+ i 3)) 48))))
                     (vector-push-extend val out)
                     (incf i 4)))
                  (t
                   (error 'sql-runtime-error :code "22P02"
                          :message "invalid input syntax for type bytea"))))))
          (let ((res (make-octet-vec (length out))))
            (replace res out)
            res)))))

(defun pg-truncate-name (s)
  "Truncate string S to at most 63 UTF-8 bytes (NAMEDATALEN - 1) without
splitting a multi-byte UTF-8 sequence, matching PostgreSQL name semantics."
  (let ((bytes 0)
        (len (length s)))
    (dotimes (i len s)
      (let* ((code (char-code (char s i)))
             (w (cond ((< code #x80) 1)
                      ((< code #x800) 2)
                      ((< code #x10000) 3)
                      (t 4))))
        (when (> (+ bytes w) 63)
          (return-from pg-truncate-name (subseq s 0 i)))
        (incf bytes w)))))

(defun pg-parse-char-cast-type (ty)
  "Parse PG CHAR/CHARACTER/BPCHAR/VARCHAR/CHARACTER VARYING [(n)] cast type.
Returns (VALUES kind has-mod max-len) where KIND is :bpchar or :varchar,
HAS-MOD is T when a parenthesized integer length was supplied, and MAX-LEN is
that integer (possibly <= 0) or NIL; returns NIL otherwise."
  (when (stringp ty)
    (let* ((u (string-upcase (pg-trim-ws ty)))
           (paren (position #\( u))
           (base (if paren (pg-trim-ws (subseq u 0 paren)) u))
           (kind (cond
                   ((member base '("CHAR" "CHARACTER" "BPCHAR") :test #'string=) :bpchar)
                   ((member base '("VARCHAR" "CHARACTER VARYING") :test #'string=) :varchar)
                   (t nil))))
      (when kind
        (if (null paren)
            (values kind nil nil)
            (let ((close (position #\) u :start (1+ paren))))
              (when (and close (= close (1- (length u))))
                (let* ((inner (pg-trim-ws (subseq u (1+ paren) close)))
                       (n (length inner)))
                  (when (> n 0)
                    (let ((start (if (or (char= (char inner 0) #\-)
                                         (char= (char inner 0) #\+))
                                     1
                                     0))
                          (ok t))
                      (when (< start n)
                        (do ((i start (1+ i)))
                            ((>= i n))
                          (unless (digit-char-p (char inner i))
                            (setq ok nil)
                            (return)))
                        (when ok
                          (values kind t (parse-integer inner))))))))))))))

(defun pg-format-char-cast (s kind has-mod max-len)
  "Apply explicit PostgreSQL CHAR(N)/BPCHAR(N)/VARCHAR(N) cast semantics to string S.
Unbounded types (HAS-MOD NIL) return S unchanged. MAX-LEN <= 0 raises SQLSTATE 22023.
Longer strings are silently truncated to MAX-LEN characters (explicit CAST semantics,
not implicit/column 22001). Shorter :bpchar values are right-padded with ASCII spaces."
  (cond
    ((not has-mod) s)
    ((<= max-len 0)
     (error 'sql-runtime-error :code "22023"
            :message (format nil "length for type ~A must be at least 1"
                             (if (eq kind :bpchar) "char" "varchar"))))
    ((> (length s) max-len) (subseq s 0 max-len))
    ((and (eq kind :bpchar) (< (length s) max-len))
     (concatenate 'string s (make-string (- max-len (length s)) :initial-element #\Space)))
    (t s)))

(defun pg-coerce-oid-int (val &optional raw-label)
  "Validate integer VAL for PostgreSQL OID cast (signed 32-bit negative wraps
mod 2^32, accepting [-2147483648, 4294967295]). Raises SQLSTATE 22003 otherwise."
  (if (and (>= val -2147483648) (<= val 4294967295))
      (logand val #xFFFFFFFF)
      (error 'sql-runtime-error :code "22003"
             :message (if raw-label
                          (format nil "value \"~A\" is out of range for type oid" raw-label)
                          "OID out of range"))))

(defun pg-parse-oid (s)
  "Strict PostgreSQL OID input parser matching uint32in_subr (C strtoul base 0):
accepts optional [+-], hex (0x/0X), binary (0b/0B), octal (leading 0), or decimal;
rejects underscores, 0o prefix, floats, empty/whitespace, and trailing junk with 22P02.
Accepts [-2147483648, 4294967295] (negatives wrap mod 2^32) and raises 22003 outside."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (i 0)
         (neg nil)
         (base 10)
         (digits 0)
         (start-digits 0))
    (when (= n 0)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type oid: \"~A\"" s)))
    (let ((c (char trimmed i)))
      (cond ((char= c #\-) (setq neg t) (incf i))
            ((char= c #\+) (incf i))))
    (when (>= i n)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type oid: \"~A\"" s)))
    (when (char= (char trimmed i) #\0)
      (cond ((and (< (1+ i) n)
                  (let ((p (char trimmed (1+ i))))
                    (or (char= p #\x) (char= p #\X))))
             (setq base 16 i (+ i 2)))
            ((and (< (1+ i) n)
                  (let ((p (char trimmed (1+ i))))
                    (or (char= p #\b) (char= p #\B))))
             (setq base 2 i (+ i 2)))
            ((< (1+ i) n)
             ;; Leading '0' followed by more characters selects octal (strtoul base 0).
             (setq base 8 i (1+ i)))))
    (setq start-digits i)
    (do () ((>= i n))
      (let ((ch (char trimmed i)))
        (if (digit-char-p ch base)
            (progn (incf digits) (incf i))
            (error 'sql-runtime-error :code "22P02"
                   :message (format nil "invalid input syntax for type oid: \"~A\"" s)))))
    (when (= digits 0)
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "invalid input syntax for type oid: \"~A\"" s)))
    (let* ((mag (parse-integer trimmed :start start-digits :end n :radix base))
           (val (if neg (- mag) mag)))
      (pg-coerce-oid-int val s))))

(defun sql-cast-pg (v type)
  "PostgreSQL strict CAST semantics (assumes V is non-NULL)."
  (let ((ty (string-upcase (pg-trim-ws type))))
    (cond ((string= ty "OID")
           (cond ((integerp v) (pg-coerce-oid-int v))
                 ((stringp v) (pg-parse-oid v))
                 ((sql-blob-p v)
                  (error 'sql-runtime-error :code "42846"
                         :message "cannot cast type bytea to oid"))
                 ((or (floatp v) (pg-special-float-kind v))
                  (error 'sql-runtime-error :code "42846"
                         :message "cannot cast type double precision to oid"))
                 (t (error 'sql-runtime-error :code "22P02"
                           :message (format nil "invalid input syntax for type oid: \"~A\"" v)))))
          ((member ty '("INTEGER" "INT" "INT2" "INT4" "INT8"
                        "BIGINT" "SMALLINT" "SERIAL" "BIGSERIAL" "SMALLSERIAL")
                   :test #'string=)
           (cond ((integerp v) (pg-int-cast-result v ty))
                 ((floatp v)
                  (when (or (/= v v)
                            (/= (- v v) 0.0d0)
                            (>= v 9223372036854775808.0d0)
                            (< v -9223372036854775808.0d0))
                    (error 'sql-runtime-error :code "22003"
                           :message (format nil "~A out of range" (pg-int-type-name ty))))
                  ;; PostgreSQL uses IEEE round-to-nearest-even (CL ROUND).
                  (pg-int-cast-result (round v) ty))
                 ((pg-special-float-kind v)
                  (error 'sql-runtime-error :code "22003"
                         :message (format nil "~A out of range" (pg-int-type-name ty))))
                 ((stringp v) (pg-int-cast-result (pg-parse-integer v (pg-int-type-name ty)) ty))
                 ((sql-blob-p v) (pg-int-cast-result (pg-parse-integer (utf8-to-string v) (pg-int-type-name ty)) ty))
                 (t (error 'sql-runtime-error :code "22P02"
                           :message (format nil "invalid input syntax for type ~A: \"~A\"" ty v)))))
          ((member ty '("REAL" "FLOAT4") :test #'string=)
           (cond ((floatp v) (pg-coerce-float4 v))
                 ((integerp v) (pg-coerce-float4 (float v 1.0d0) v))
                 ((stringp v) (pg-coerce-float4 (pg-parse-float v "real") v))
                 ((sql-blob-p v)
                  (let ((s (utf8-to-string v)))
                    (pg-coerce-float4 (pg-parse-float s "real") s)))
                 (t (error 'sql-runtime-error :code "22P02"
                           :message (format nil "invalid input syntax for type real: \"~A\"" v)))))
          ((member ty '("FLOAT" "FLOAT8" "DOUBLE PRECISION" "NUMERIC" "DECIMAL")
                   :test #'string=)
           (cond ((floatp v) v)
                 ((integerp v) (float v 1.0d0))
                 ((stringp v) (pg-parse-float v))
                 ((sql-blob-p v) (pg-parse-float (utf8-to-string v)))
                 (t (error 'sql-runtime-error :code "22P02"
                           :message (format nil "invalid input syntax for type ~A: \"~A\"" ty v)))))
          ((member ty '("BOOL" "BOOLEAN") :test #'string=)
           (cond ((integerp v) (if (zerop v) 0 1))
                 ((floatp v) (if (= v 0.0d0) 0 1))
                 ((stringp v) (pg-parse-boolean v))
                 (t (error 'sql-runtime-error :code "22P02"
                           :message (format nil "invalid input syntax for type boolean: \"~A\"" v)))))
          ((member ty '("TIMESTAMPTZ" "TIMESTAMP" "DATE" "TIME")
                   :test #'string=)
           (let* ((s (pg-trim-ws (sql-to-text v)))
                  (low (string-downcase s)))
             (cond ((and (not (string= ty "TIME"))
                         (member low '("infinity" "+infinity" "-infinity")
                                 :test #'string=))
                    (if (char= (char low 0) #\-) "-infinity" "infinity"))
                   (t
                    (let* ((n (length s))
                           (has-sep nil)
                           (ok (> n 0)))
                      (dotimes (i n)
                        (let ((c (char s i)))
                          (cond ((digit-char-p c) nil)
                                ((or (char= c #\-) (char= c #\:)) (setq has-sep t))
                                ((or (char= c #\Space) (char= c #\T) (char= c #\t)
                                     (char= c #\Z) (char= c #\z) (char= c #\.)
                                     (char= c #\+))
                                 nil)
                                (t (setq ok nil)))))
                      (when (and ok has-sep)
                        (setq ok (and (digit-char-p (char s 0))
                                      (let ((last (char s (1- n))))
                                        (or (digit-char-p last) (char= last #\Z) (char= last #\z))))))
                      (unless (and ok has-sep)
                        (error 'sql-runtime-error :code "22007"
                               :message (format nil "invalid input syntax for type ~A: \"~A\"" ty s)))
                      s)))))
          ((string= ty "NAME")
           (pg-truncate-name (sql-to-text v)))
          ((string= ty "TEXT")
           (sql-to-text v))
          ((member ty '("BLOB" "BYTEA") :test #'string=)
           (cond ((sql-blob-p v) v)
                 ((stringp v) (pg-parse-bytea v))
                 (t (pg-parse-bytea (sql-to-text v)))))
          (t
           (multiple-value-bind (kind has-mod max-len) (pg-parse-char-cast-type ty)
             (if kind
                 (pg-format-char-cast (sql-to-text v) kind has-mod max-len)
                 (error 'sql-unsupported-error
                        :message (format nil "CAST to ~A is not supported" type))))))))

(defun sql-cast (v type)
  (if (sql-null-p v)
      +sql-null+
      (if (postgres-dialect-p)
          (sql-cast-pg v type)
          (cond ((string= type "INTEGER") (sql-to-integer v))
                ((string= type "REAL") (sql-to-float v))
                ((string= type "TEXT") (sql-to-text v))
                ((string= type "BLOB")
                 (if (sql-blob-p v) v (string-to-utf8 (sql-to-text v))))
                (t (error 'sql-unsupported-error
                          :message (format nil "CAST to ~A is not supported" type)))))))
