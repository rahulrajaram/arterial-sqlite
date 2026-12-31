(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; PRINTF / FORMAT
;;;; ---------------------------------------------------------------------------

(defun printf-unsigned-digits (n base upper-p)
  "Render the 64-bit pattern of N in BASE (10 or 16), unsigned."
  (let ((u (logand n #xffffffffffffffff))
        (tbl (if upper-p "0123456789ABCDEF" "0123456789abcdef")))
    (if (= u 0)
        "0"
        (let ((acc nil))
          (do ()
              ((= u 0))
            (push (char tbl (rem u base)) acc)
            (setq u (floor u base)))
          (let* ((chars acc)
                 (len (length chars))
                 (out (make-string len)))
            (do ((l chars (cdr l))
                 (k 0 (1+ k)))
                ((null l) out)
              (setf (char out k) (car l))))))))

(defun printf-zero-extend (digits prec)
  "Left-pad DIGITS with zeros to PREC digits when PREC is specified."
  (if (and prec (> prec (length digits)))
      (concatenate 'string
                   (make-string (- prec (length digits)) :initial-element #\0)
                   digits)
      digits))

(defun printf-pad-cell (prefix body width zero-p left-p)
  "Assemble PREFIX+BODY padded to WIDTH.  Zero padding follows PREFIX; LEFT-P
right-pads with spaces; otherwise (with ZERO-P) pads with zeros or spaces."
  (let* ((core (concatenate 'string prefix body))
         (clen (length core)))
    (if (or (null width) (<= width clen))
        core
        (let ((pad (- width clen))
              (out (make-string width)))
          (cond
            (left-p
             (dotimes (k clen) (setf (char out k) (char core k)))
             (dotimes (k pad) (setf (char out (+ clen k)) #\Space)))
            (zero-p
             (let ((pl (length prefix))
                   (bl (length body)))
               (dotimes (k pl) (setf (char out k) (char prefix k)))
               (dotimes (k pad) (setf (char out (+ pl k)) #\0))
               (dotimes (k bl) (setf (char out (+ pl pad k)) (char body k)))))
            (t
             (dotimes (k pad) (setf (char out k) #\Space))
             (dotimes (k clen) (setf (char out (+ pad k)) (char core k)))))
          out))))

(defun printf-to-integer (arg)
  "Integer argument for %d/%i/%u/%x/%X/%c: missing/NULL -> 0, SQLite coercion."
  (cond ((or (eq arg :printf-missing) (null arg) (sql-null-p arg)) 0)
        (t (sql-to-integer arg))))

(defun printf-to-float (arg)
  "Double argument for %f: missing/NULL -> 0.0, numeric prefix for text."
  (cond ((or (eq arg :printf-missing) (null arg) (sql-null-p arg)) 0.0d0)
        ((floatp arg) arg)
        ((integerp arg) (float arg 1.0d0))
        ((stringp arg) (float (parse-numeric-prefix arg) 1.0d0))
        (t 0.0d0)))

(defun printf-fixed-parts (x prec)
  "Return (values SIGN DIGITS) rendering float X with PREC fractional digits,
never in exponent form."
  (cond
    ((/= x x) (values "" "NaN"))
    ((not (finite-double-p x))
     (if (< x 0.0d0) (values "-" "Inf") (values "" "Inf")))
    (t
     (let* ((neg (< x 0.0d0))
            (mag (abs x))
            (ctrl (concatenate 'string "~," (format nil "~D" prec) "F"))
            (body (handler-case (format nil ctrl mag)
                    (error () (format-sql-float mag)))))
       (when (and (= prec 0) (> (length body) 0)
                  (char= (char body (1- (length body))) #\.))
         (setq body (subseq body 0 (1- (length body)))))
       (values (if neg "-" "") body)))))

(defun printf-format-string (fmt args)
  "SQLite-style printf formatting of FMT with SQL value ARGS."
  (let ((n (length fmt))
        (i 0)
        (out nil)
        (rest args))
    (labels ((next-arg () (if rest (pop rest) :printf-missing)))
      (do ()
          ((>= i n))
        (let ((ch (char fmt i)))
          (if (char/= ch #\%)
              (progn (push (string ch) out) (incf i))
              (let ((start i))
                (incf i)
                (cond
                  ((>= i n) (push "%" out))
                  ((char= (char fmt i) #\%)
                   (push "%" out) (incf i))
                  (t
                   (let ((left nil) (zero nil) (plus nil) (space nil) (alt nil))
                     (do ()
                         ((>= i n))
                       (let ((f (char fmt i)))
                         (cond ((char= f #\-) (setq left t) (incf i))
                               ((char= f #\0) (setq zero t) (incf i))
                               ((char= f #\+) (setq plus t) (incf i))
                               ((char= f #\Space) (setq space t) (incf i))
                               ((char= f #\#) (setq alt t) (incf i))
                               (t (return)))))
                     (let ((width nil))
                       (do () ((or (>= i n) (not (digit-char-p (char fmt i)))))
                         (setq width (if width
                                         (+ (* width 10) (digit-char-p (char fmt i)))
                                         (digit-char-p (char fmt i))))
                         (incf i))
                       (let ((prec nil))
                         (when (and (< i n) (char= (char fmt i) #\.))
                           (incf i)
                           (setq prec 0)
                           (do () ((or (>= i n) (not (digit-char-p (char fmt i)))))
                             (setq prec (+ (* prec 10) (digit-char-p (char fmt i))))
                             (incf i)))
                         (cond
                           ((>= i n) (push (subseq fmt start) out))
                           (t
                            (let ((conv (char fmt i)))
                              (incf i)
                              (when left (setq zero nil))
                              (cond
                                ((char= conv #\d)
                                 (let* ((v (next-arg))
                                        (num (printf-to-integer v))
                                        (neg (< num 0))
                                        (digits (printf-zero-extend
                                                 (format nil "~D" (if neg (- num) num))
                                                 prec))
                                        (sign (cond (neg "-")
                                                    (plus "+")
                                                    (space " ")
                                                    (t ""))))
                                   (push (printf-pad-cell sign digits width
                                                          (and zero (null prec)) left)
                                         out)))
                                ((char= conv #\i)
                                 (let* ((v (next-arg))
                                        (num (printf-to-integer v))
                                        (neg (< num 0))
                                        (digits (printf-zero-extend
                                                 (format nil "~D" (if neg (- num) num))
                                                 prec))
                                        (sign (cond (neg "-")
                                                    (plus "+")
                                                    (space " ")
                                                    (t ""))))
                                   (push (printf-pad-cell sign digits width
                                                          (and zero (null prec)) left)
                                         out)))
                                ((char= conv #\u)
                                 (let* ((num (printf-to-integer (next-arg)))
                                        (digits (printf-zero-extend
                                                 (printf-unsigned-digits num 10 nil)
                                                 prec)))
                                   (push (printf-pad-cell "" digits width
                                                          (and zero (null prec)) left)
                                         out)))
                                ((or (char= conv #\x) (char= conv #\X))
                                 (let* ((num (printf-to-integer (next-arg)))
                                        (upper (char= conv #\X))
                                        (digits (printf-zero-extend
                                                 (printf-unsigned-digits num 16 upper)
                                                 prec))
                                        (prefix (if (and alt (/= num 0))
                                                    (if upper "0X" "0x")
                                                    "")))
                                   (push (printf-pad-cell prefix digits width
                                                          (and zero (null prec)) left)
                                         out)))
                                ((char= conv #\f)
                                 (let* ((x (printf-to-float (next-arg)))
                                        (p (or prec 6)))
                                   (multiple-value-bind (sign body)
                                       (printf-fixed-parts x p)
                                     (when (and (string= sign "") (or plus space))
                                       (setq sign (if plus "+" " ")))
                                     (push (printf-pad-cell sign body width zero left)
                                           out))))
                                ((char= conv #\s)
                                 (let* ((v (next-arg))
                                        (s (cond ((eq v :printf-missing) "")
                                                 ((sql-null-p v) "")
                                                 (t (sql-to-text v)))))
                                   (when (and prec (< prec (length s)))
                                     (setq s (subseq s 0 prec)))
                                   (push (printf-pad-cell "" s width nil left) out)))
                                ((char= conv #\c)
                                 (let* ((v (next-arg))
                                        (s0 (cond ((or (eq v :printf-missing) (null v) (sql-null-p v)) "")
                                                  (t (sql-to-text v))))
                                        (ch (if (> (length s0) 0) (char s0 0) (code-char 0)))
                                        (cnt (max 0 (or prec 1)))
                                        (s (make-string cnt :initial-element ch)))
                                   (push (printf-pad-cell "" s width nil left) out)))
                                ((char= conv #\%)
                                 (push "%" out))
                                (t
                                 (push (subseq fmt start i) out)))))))))))))))
      (let ((parts (nreverse out)))
        (if (null parts)
            ""
            (apply #'concatenate 'string parts))))))

(defun fn-printf (name args)
  "PRINTF/FORMAT entry: ARGS holds FMT plus the conversion arguments."
  (require-min-args name args 1)
  (let ((fmt (first args)))
    (if (sql-null-p fmt)
        +sql-null+
        (printf-format-string (sql-to-text fmt) (rest args)))))

