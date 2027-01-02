(in-package #:asql.exec)

;;;; ===========================================================================
;;;; Extra SQLite 3.53.1 scalar builtins (P1-BUILTINS-EXTRA)
;;;; ===========================================================================
;;;
;;; Covers pure math (trig/hyperbolic/exp/log/pow/pi/degrees/radians/trunc),
;;; string helpers (substring, concat, concat_ws, octet_length, quote, unhex),
;;; query-planner hints (likely, unlikely, likelihood), PRNG (random,
;;; randomblob), and sqlite_version / sqlite_source_id.

(defun %extra-math-1 (name args fn)
  (require-exact-args name args 1)
  (let ((num (math-coerced-number (first args))))
    (if (null num)
        +sql-null+
        (handler-case
            (let ((r (funcall fn (float num 1.0d0))))
              (if (and (realp r) (finite-double-p (float r 1.0d0)))
                  (float r 1.0d0)
                  +sql-null+))
          (error () +sql-null+)))))

(defun %extra-math-2 (name args fn)
  (require-exact-args name args 2)
  (let ((a (math-coerced-number (first args)))
        (b (math-coerced-number (second args))))
    (if (or (null a) (null b))
        +sql-null+
        (handler-case
            (let ((r (funcall fn (float a 1.0d0) (float b 1.0d0))))
              (if (and (realp r) (finite-double-p (float r 1.0d0)))
                  (float r 1.0d0)
                  +sql-null+))
          (error () +sql-null+)))))

(defun %extra-hex-digit (ch)
  (let ((c (char-code ch)))
    (cond ((and (>= c 48) (<= c 57)) (- c 48))
          ((and (>= c 65) (<= c 70)) (+ 10 (- c 65)))
          ((and (>= c 97) (<= c 102)) (+ 10 (- c 97)))
          (t nil))))

(defun %extra-unhex (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (wrong-arg-count "unhex"))
    (let ((s (first args))
          (ign (if (= n 2) (second args) nil)))
      (when (or (sql-null-p s) (and (= n 2) (sql-null-p ign)))
        (return-from %extra-unhex +sql-null+))
      (let* ((text (sql-to-text s))
             (ignore-str (if ign (sql-to-text ign) ""))
             (bytes nil)
             (hi nil)
             (len (length text)))
        (dotimes (i len)
          (let* ((ch (char text i))
                 (d (%extra-hex-digit ch)))
            (cond
              (d
               (if (null hi)
                   (setq hi d)
                   (progn
                     (push (logior (ash hi 4) d) bytes)
                     (setq hi nil))))
              ((find ch ignore-str :test #'char=)
               (when hi (return-from %extra-unhex +sql-null+)))
              (t (return-from %extra-unhex +sql-null+)))))
        (when hi (return-from %extra-unhex +sql-null+))
        (let* ((lst (nreverse bytes))
               (out (make-octet-vec (length lst)))
               (k 0))
          (dolist (b lst out)
            (setf (aref out k) b)
            (incf k)))))))

(defun %extra-quote (v)
  (cond
    ((sql-null-p v) "NULL")
    ((integerp v) (format nil "~D" v))
    ((floatp v)
     (if (finite-double-p v)
         (format-sql-float v)
         "NULL"))
    ((sql-blob-p v)
     (concatenate 'string "X'" (string-upcase (bytes-to-hex v)) "'"))
    (t
     (let ((s (sql-to-text v)))
       (with-output-to-string (out)
         (write-char #\' out)
         (dotimes (i (length s))
           (let ((ch (char s i)))
             (if (char= ch #\')
                 (write-string "''" out)
                 (write-char ch out))))
         (write-char #\' out))))))

(defun %extra-concat (args)
  (when (null args)
    (wrong-arg-count "concat"))
  (with-output-to-string (out)
    (dolist (a args)
      (unless (sql-null-p a)
        (write-string (sql-to-text a) out)))))

(defun %extra-concat-ws (args)
  (when (< (length args) 2)
    (wrong-arg-count "concat_ws"))
  (let ((sep (first args)))
    (when (sql-null-p sep)
      (return-from %extra-concat-ws +sql-null+))
    (let ((sep-s (sql-to-text sep))
          (first-p t))
      (with-output-to-string (out)
        (dolist (a (rest args))
          (unless (sql-null-p a)
            (if first-p
                (setq first-p nil)
                (write-string sep-s out))
            (write-string (sql-to-text a) out)))))))

(defun %extra-now-iso8601 ()
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time) 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
            year month day hour min sec)))

(defun %extra-pg-btrim-bytes (s chars)
  (let* ((s-bytes (if (sql-blob-p s) s (pg-parse-bytea (sql-to-text s))))
         (c-bytes (if (sql-blob-p chars) chars (pg-parse-bytea (sql-to-text chars))))
         (mask (make-array 256 :element-type 'bit :initial-element 0))
         (slen (length s-bytes))
         (start 0)
         (end slen))
    (dotimes (i (length c-bytes))
      (setf (sbit mask (aref c-bytes i)) 1))
    (loop while (and (< start end) (= (sbit mask (aref s-bytes start)) 1))
          do (incf start))
    (loop while (and (> end start) (= (sbit mask (aref s-bytes (1- end))) 1))
          do (decf end))
    (let ((out (make-octet-vec (- end start))))
      (when (> end start)
        (replace out s-bytes :start2 start :end2 end))
      out)))

(defun %extra-btrim (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (wrong-arg-count "btrim"))
    (let ((s (first args))
          (chars (if (= n 2) (second args) nil)))
      (cond
        ((or (sql-null-p s) (and (= n 2) (sql-null-p chars)))
         +sql-null+)
        ((and (postgres-dialect-p)
              (or (sql-blob-p s) (and (= n 2) (sql-blob-p chars))))
         (when (= n 1)
           (error 'sql-runtime-error :code "42883"
                  :message "function btrim(bytea) does not exist"))
         (%extra-pg-btrim-bytes s chars))
        (t
         (string-trim (if (= n 2) (sql-to-text chars) " ")
                      (sql-to-text s)))))))

(defun %extra-pad (name args left-p)
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (wrong-arg-count name))
    (let ((s (first args))
          (len-arg (second args))
          (fill-arg (if (= n 3) (third args) nil)))
      (when (or (sql-null-p s) (sql-null-p len-arg)
                (and (= n 3) (sql-null-p fill-arg)))
        (return-from %extra-pad +sql-null+))
      (let* ((text (sql-to-text s))
             (target (sql-to-integer len-arg))
             (tlen (length text))
             (fill (if (= n 3) (sql-to-text fill-arg) " "))
             (flen (length fill)))
        (cond
          ((<= target 0) "")
          ((>= tlen target) (subseq text 0 target))
          ((= flen 0) text)
          (t
           (let ((need (- target tlen)))
             (with-output-to-string (out)
               (unless left-p (write-string text out))
               (let ((rem need))
                 (loop while (> rem 0)
                       do (let ((chunk (min rem flen)))
                            (write-string fill out :start 0 :end chunk)
                            (decf rem chunk))))
               (when left-p (write-string text out))))))))))

(defun %extra-left (args)
  (require-exact-args "left" args 2)
  (let ((s (first args))
        (n (second args)))
    (if (or (sql-null-p s) (sql-null-p n))
        +sql-null+
        (let* ((text (sql-to-text s))
               (k (sql-to-integer n))
               (len (length text)))
          (if (>= k 0)
              (subseq text 0 (min k len))
              (let ((end (+ len k)))
                (if (<= end 0) "" (subseq text 0 end))))))))

(defun %extra-right (args)
  (require-exact-args "right" args 2)
  (let ((s (first args))
        (n (second args)))
    (if (or (sql-null-p s) (sql-null-p n))
        +sql-null+
        (let* ((text (sql-to-text s))
               (k (sql-to-integer n))
               (len (length text)))
          (cond
            ((> k 0) (subseq text (max 0 (- len k))))
            ((= k 0) "")
            (t (let ((start (- k)))
                 (if (>= start len) "" (subseq text start)))))))))

(defun %extra-split-part (args)
  (require-exact-args "split_part" args 3)
  (let ((s (first args))
        (d (second args))
        (n (third args)))
    (when (or (sql-null-p s) (sql-null-p d) (sql-null-p n))
      (return-from %extra-split-part +sql-null+))
    (let* ((text (sql-to-text s))
           (delim (sql-to-text d))
           (field (sql-to-integer n))
           (dlen (length delim)))
      (when (= field 0)
        (error 'sql-runtime-error :code "22023"
               :message "field position must not be zero"))
      (when (= dlen 0)
        (return-from %extra-split-part
          (if (or (= field 1) (= field -1)) text "")))
      (let ((parts nil)
            (start 0)
            (tlen (length text)))
        (loop
          (let ((pos (search delim text :start2 start)))
            (if pos
                (progn
                  (push (subseq text start pos) parts)
                  (setq start (+ pos dlen)))
                (progn
                  (push (subseq text start tlen) parts)
                  (return)))))
        (let* ((ordered (nreverse parts))
               (count (length ordered))
               (idx (if (> field 0) (1- field) (+ count field))))
          (if (and (>= idx 0) (< idx count))
              (nth idx ordered)
              ""))))))

(defun %extra-repeat (args)
  (require-exact-args "repeat" args 2)
  (let ((s (first args))
        (n (second args)))
    (when (or (sql-null-p s) (sql-null-p n))
      (return-from %extra-repeat +sql-null+))
    (let* ((text (sql-to-text s))
           (count (sql-to-integer n)))
      (cond
        ((or (<= count 0) (= (length text) 0)) "")
        ((> (* count (length text)) 16777216)
         (error 'sql-runtime-error :code "54000"
                :message "string or blob too big"))
        (t (with-output-to-string (out)
             (dotimes (i count)
               (declare (ignore i))
               (write-string text out))))))))

(defun %extra-reverse (args)
  (require-exact-args "reverse" args 1)
  (let ((s (first args)))
    (if (sql-null-p s)
        +sql-null+
        (reverse (sql-to-text s)))))

(defun %extra-random-i64 ()
  (let ((u (random (ash 1 64))))
    (if (>= u (ash 1 63)) (- u (ash 1 64)) u)))

(defparameter *extra-hex-lower* "0123456789abcdef")

(defun %extra-parse-hex-escape (text start count)
  (when (> (+ start count) (length text))
    (error 'sql-runtime-error :code "22023"
           :message "invalid Unicode escape"))
  (let ((cp 0))
    (dotimes (k count cp)
      (let ((d (%extra-hex-digit (char text (+ start k)))))
        (unless d
          (error 'sql-runtime-error :code "22023"
                 :message "invalid Unicode escape"))
        (setq cp (logior (ash cp 4) d))))))

(defun %extra-unistr (args)
  (require-exact-args "unistr" args 1)
  (let ((v (first args)))
    (when (sql-null-p v)
      (return-from %extra-unistr +sql-null+))
    (let* ((text (sql-to-text v))
           (len (length text))
           (i 0))
      (with-output-to-string (out)
        (loop while (< i len)
              do (let ((ch (char text i)))
                   (cond
                     ((= (char-code ch) 0)
                      (write-string text out :start i)
                      (return))
                     ((char/= ch #\\)
                      (write-char ch out)
                      (incf i))
                     ((>= (1+ i) len)
                      (error 'sql-runtime-error :code "22023"
                             :message "invalid Unicode escape"))
                     (t
                      (let ((esc (char text (1+ i))))
                        (cond
                          ((char= esc #\\)
                           (write-char #\\ out)
                           (incf i 2))
                          ((char= esc #\u)
                           (let ((cp (%extra-parse-hex-escape text (+ i 2) 4)))
                             (when (and (>= cp #xd800) (<= cp #xdfff))
                               (error 'sql-runtime-error :code "22021"
                                      :message "invalid Unicode escape: surrogate code point"))
                             (write-char (code-char cp) out)
                             (incf i 6)))
                          ((char= esc #\U)
                           (let ((cp (%extra-parse-hex-escape text (+ i 2) 8)))
                             (when (or (> cp #x10ffff)
                                       (and (>= cp #xd800) (<= cp #xdfff)))
                               (error 'sql-runtime-error :code "22021"
                                      :message "invalid Unicode escape: code point out of Unicode scalar range"))
                             (write-char (code-char cp) out)
                             (incf i 10)))
                          (t
                           (error 'sql-runtime-error :code "22023"
                                  :message "invalid Unicode escape"))))))))))))

(defun %extra-unistr-quote (args)
  (require-exact-args "unistr_quote" args 1)
  (let ((v (first args)))
    (if (or (sql-null-p v) (integerp v) (floatp v) (sql-blob-p v))
        (%extra-quote v)
        (let* ((s (sql-to-text v))
               (len (length s))
               (end len)
               (need-unistr nil))
          (dotimes (i len)
            (let ((code (char-code (char s i))))
              (cond ((= code 0)
                     (setq end i)
                     (return))
                    ((< code #x20)
                     (setq need-unistr t)))))
          (with-output-to-string (out)
            (if need-unistr
                (progn
                  (write-string "unistr('" out)
                  (dotimes (i end)
                    (let* ((ch (char s i))
                           (code (char-code ch)))
                      (cond ((char= ch #\') (write-string "''" out))
                            ((char= ch #\\) (write-string "\\\\" out))
                            ((< code #x20)
                             (write-string "\\u00" out)
                             (write-char (char *extra-hex-lower* (ash code -4)) out)
                             (write-char (char *extra-hex-lower* (logand code #xf)) out))
                            (t (write-char ch out)))))
                  (write-string "')" out))
                (progn
                  (write-char #\' out)
                  (dotimes (i end)
                    (let ((ch (char s i)))
                      (if (char= ch #\')
                          (write-string "''" out)
                          (write-char ch out))))
                  (write-char #\' out))))))))

(defun %extra-sqlite-log (args)
  (require-exact-args "sqlite_log" args 2)
  (let* ((errcode-arg (first args))
         (msg-arg (second args))
         (code (if (sql-null-p errcode-arg)
                   0
                   (let ((n (ignore-errors (sql-to-number errcode-arg))))
                     (if (and (numberp n) (or (integerp n) (finite-double-p n)))
                         (truncate n)
                         0)))))
    (unless (sql-null-p msg-arg)
      (ignore-errors
        (let ((msg (if (sql-blob-p msg-arg)
                       (or (ignore-errors (utf8-to-string msg-arg))
                           (concatenate 'string "X'" (string-upcase (bytes-to-hex msg-arg)) "'"))
                       (sql-to-text msg-arg))))
          (format *error-output* "sqlite_log(~D): ~A~%" code msg)
          (finish-output *error-output*))))
    +sql-null+))

(defun %extra-load-extension (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (wrong-arg-count "load_extension"))
    (error 'sql-unsupported-error :code "0A000"
           :message "load_extension() is not supported: dynamic C ABI extension loading is unsupported in standalone arterial-sql")))

(defun %extra-neg-sign-bit-p (d)
  (= (logand (ash (double-to-u64-bits (float d 1.0d0)) -63) 1) 1))

(defun %extra-neg-zero ()
  (u64-bits-to-double #x8000000000000000))

(defun %extra-trunc (args)
  (let ((nargs (length args)))
    (unless (or (= nargs 1) (= nargs 2))
      (wrong-arg-count "trunc"))
    (when (= nargs 1)
      (let* ((v (first args))
             (sk (and (postgres-dialect-p) (pg-special-float-kind v))))
        (when sk
          (return-from %extra-trunc (pg-special-float-string sk)))))
    (let ((num (math-coerced-number (first args))))
      (when (null num)
        (return-from %extra-trunc +sql-null+))
      (if (= nargs 1)
          (cond ((integerp num) num)
                ((postgres-dialect-p)
                 (let* ((d (float num 1.0d0))
                        (r (float (ftruncate d) 1.0d0)))
                   (%extra-pg-maybe-int
                    (if (and (= r 0.0d0) (%extra-neg-sign-bit-p d))
                        (%extra-neg-zero)
                        r))))
                (t (float (truncate (float num 1.0d0)) 1.0d0)))
          (let ((s (math-coerced-number (second args))))
            (when (null s)
              (return-from %extra-trunc +sql-null+))
            (let ((n (truncate (float s 1.0d0))))
              (multiple-value-bind (m scale) (pg-number-decimal-parts num)
                (if m
                    (cond
                      ((>= n scale)
                       (if (<= n 0)
                           (if (or (postgres-dialect-p) (integerp num))
                               m
                               (float m 1.0d0))
                           num))
                      (t
                       (let* ((drop (- scale n))
                              (q (truncate m (expt 10 drop))))
                         (if (<= n 0)
                             (let ((iv (* q (expt 10 (- n)))))
                               (if (or (postgres-dialect-p) (integerp num))
                                   (sql-int64-or-real iv)
                                   (float iv 1.0d0)))
                             (float (/ q (expt 10 n)) 1.0d0)))))
                    (let* ((factor (expt 10.0d0 n))
                           (r (/ (float (truncate (* (float num 1.0d0) factor)) 1.0d0)
                                 factor)))
                      (if (<= n 0) (pg-maybe-int r) r))))))))))

(defun %extra-div (args)
  (require-exact-args "div" args 2)
  (let ((y (math-coerced-number (first args)))
        (x (math-coerced-number (second args))))
    (cond
      ((or (null y) (null x)) +sql-null+)
      ((= x 0)
       (if (postgres-dialect-p)
           (error 'sql-runtime-error :code "22012" :message "division by zero")
           +sql-null+))
      ((and (integerp y) (integerp x))
       (sql-int64-or-real (truncate y x)))
      (t
       (multiple-value-bind (my sy) (pg-number-decimal-parts y)
         (multiple-value-bind (mx sx) (pg-number-decimal-parts x)
           (if (and my mx (not (zerop mx)))
               (let* ((max-scale (max sy sx))
                      (iy (* my (expt 10 (- max-scale sy))))
                      (ix (* mx (expt 10 (- max-scale sx)))))
                 (sql-int64-or-real (truncate iy ix)))
               (sql-int64-or-real
                (truncate (float y 1.0d0) (float x 1.0d0))))))))))

;;; --- PostgreSQL 17.12 scalar helpers (gated on postgres-dialect-p) ---------

(defun %extra-pg-exp (args)
  (require-exact-args "exp" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-exp +sql-null+))
    (let ((sk (pg-special-float-kind v)))
      (when sk
        (return-from %extra-pg-exp
          (case sk
            (:nan "NaN")
            (:pos-inf "Infinity")
            (:neg-inf 0.0d0)))))
    (let ((num (math-coerced-number v)))
      (when (null num)
        (error 'sql-runtime-error :code "22P02"
               :message (format nil "invalid input syntax for type double precision: ~S" v)))
      (handler-case
          (let ((d (float num 1.0d0)))
            (when (not (finite-double-p d))
              (error 'sql-runtime-error :code "22003"
                     :message (if (and (realp num) (< num 0))
                                  "value out of range: underflow"
                                  "value out of range: overflow")))
            (let ((r (float (exp d) 1.0d0)))
              (cond
                ((not (finite-double-p r))
                 (error 'sql-runtime-error :code "22003"
                        :message "value out of range: overflow"))
                ((and (/= d 0.0d0) (= r 0.0d0))
                 (error 'sql-runtime-error :code "22003"
                        :message "value out of range: underflow"))
                (t r))))
        (floating-point-overflow ()
          (error 'sql-runtime-error :code "22003"
                 :message (if (and (realp num) (< num 0))
                              "value out of range: underflow"
                              "value out of range: overflow")))
        (floating-point-underflow ()
          (error 'sql-runtime-error :code "22003"
                 :message "value out of range: underflow"))
        (sql-runtime-error (e)
          (error e))
        (arithmetic-error ()
          (error 'sql-runtime-error :code "22003"
                 :message (if (and (realp num) (< num 0))
                              "value out of range: underflow"
                              "value out of range: overflow")))
        (error ()
          (error 'sql-runtime-error :code "22003"
                 :message (if (and (realp num) (< num 0))
                              "value out of range: underflow"
                              "value out of range: overflow")))))))

(defun %extra-pg-ln (args)
  (require-exact-args "ln" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-ln +sql-null+))
    (let ((sk (pg-special-float-kind v)))
      (when sk
        (return-from %extra-pg-ln
          (case sk
            (:nan "NaN")
            (:pos-inf "Infinity")
            (:neg-inf (error 'sql-runtime-error :code "2201E"
                             :message "cannot take logarithm of a negative number"))))))
    (let ((num (math-coerced-number v)))
      (when (null num)
        (error 'sql-runtime-error :code "22P02"
               :message (format nil "invalid input syntax for type double precision: ~S" v)))
      (when (realp num)
        (cond
          ((= num 0)
           (error 'sql-runtime-error :code "2201E"
                  :message "cannot take logarithm of zero"))
          ((< num 0)
           (error 'sql-runtime-error :code "2201E"
                  :message "cannot take logarithm of a negative number"))))
      (handler-case
          (let ((d (float num 1.0d0)))
            (cond
              ((= d 0.0d0)
               (error 'sql-runtime-error :code "2201E"
                      :message "cannot take logarithm of zero"))
              ((< d 0.0d0)
               (error 'sql-runtime-error :code "2201E"
                      :message "cannot take logarithm of a negative number"))
              ((not (finite-double-p d))
               (error 'sql-runtime-error :code "22003"
                      :message "value out of range: overflow"))
              (t (let ((r (float (log d) 1.0d0)))
                   (if (finite-double-p r)
                       r
                       (error 'sql-runtime-error :code "22003"
                              :message "value out of range: overflow"))))))
        (sql-runtime-error (e)
          (error e))
        (arithmetic-error ()
          (error 'sql-runtime-error :code "22003"
                 :message "value out of range: overflow"))))))

(defun %extra-pg-cbrt-pos (mag)
  "Compute cube root of positive finite double MAG using decode-float/scale-float
and Newton refinement to avoid precision loss and exponent overflow/underflow."
  (multiple-value-bind (f e) (decode-float mag)
    (multiple-value-bind (q rem) (floor e 3)
      (let* ((m (scale-float f rem))
             (x (expt m (/ 1.0d0 3.0d0))))
        (dotimes (i 2)
          (declare (ignore i))
          (setq x (/ (+ (* 2.0d0 x) (/ m (* x x))) 3.0d0)))
        (scale-float x q)))))

(defun %extra-pg-cbrt (args)
  (require-exact-args "cbrt" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-cbrt +sql-null+))
    (let ((sk (pg-special-float-kind v)))
      (when sk (return-from %extra-pg-cbrt (pg-special-float-string sk))))
    (let ((num (math-coerced-number v)))
      (when (null num)
        (error 'sql-runtime-error :code "22P02"
               :message (format nil "invalid input syntax for type double precision: ~S" v)))
      (let ((d (float num 1.0d0)))
        (cond
          ((= d 0.0d0) d)
          (t
           (let* ((mag (abs d))
                  (raw (%extra-pg-cbrt-pos mag))
                  (r (if (and (integerp num) (<= (abs num) 9007199254740992))
                         (let* ((approx (round raw))
                                (cube (* approx approx approx)))
                           (if (= cube (abs num))
                               (float approx 1.0d0)
                               raw))
                         raw)))
             (if (> d 0.0d0) r (- r)))))))))

(defun %extra-pg-coerce-float8 (v)
  "Coerce non-NULL SQL value V to a finite DOUBLE-FLOAT or canonical special float string."
  (let ((sk (pg-special-float-kind v)))
    (when sk (return-from %extra-pg-coerce-float8 (pg-special-float-string sk))))
  (cond
    ((integerp v)
     (handler-case
         (let ((d (float v 1.0d0)))
           (if (finite-double-p d)
               d
               (error 'sql-runtime-error :code "22003"
                      :message (format nil "\"~D\" is out of range for type double precision" v))))
       (sql-runtime-error (e) (error e))
       (error ()
         (error 'sql-runtime-error :code "22003"
                :message (format nil "\"~D\" is out of range for type double precision" v)))))
    ((floatp v)
     (if (finite-double-p v)
         (float v 1.0d0)
         (cond ((/= v v) "NaN")
               ((< v 0.0d0) "-Infinity")
               (t "Infinity"))))
    ((stringp v)
     (pg-parse-float v "double precision"))
    (t
     (error 'sql-runtime-error :code "22P02"
            :message (format nil "invalid input syntax for type double precision: ~S" v)))))

(defun %extra-pg-float-int-p (d)
  (= d (ftruncate d)))

(defun %extra-pg-float-odd-int-p (d)
  (and (= d (ftruncate d))
       (< (abs d) 9007199254740992.0d0)
       (oddp (truncate d))))

(defun %extra-pg-maybe-int (r)
  "Like PG-MAYBE-INT, but preserves -0.0d0 so PG negative-zero formatting is kept."
  (if (and (floatp r) (= r 0.0d0) (%extra-neg-sign-bit-p r))
      r
      (pg-maybe-int r)))

(defun %extra-pg-power (args)
  (require-exact-args "power" args 2)
  (let ((a (first args))
        (b (second args)))
    (when (or (sql-null-p a) (sql-null-p b))
      (return-from %extra-pg-power +sql-null+))
    (let* ((x (%extra-pg-coerce-float8 a))
           (y (%extra-pg-coerce-float8 b))
           (kx (pg-special-float-kind x))
           (ky (pg-special-float-kind y)))
  (let ((res
          (cond
            ;; Anything ^ (+-0.0) = 1.0 (even NaN, Inf, -Inf)
            ((and (null ky) (= y 0.0d0)) 1.0d0)
            ;; 1.0 ^ anything = 1.0 (even NaN, Inf, -Inf)
            ((and (null kx) (= x 1.0d0)) 1.0d0)
            ;; Remaining NaN cases
            ((or (eq kx :nan) (eq ky :nan)) "NaN")
            ;; Base is +-0.0
            ((and (null kx) (= x 0.0d0))
             (cond
               ((or (eq ky :neg-inf) (and (null ky) (< y 0.0d0)))
                (error 'sql-runtime-error :code "2201F"
                       :message "zero raised to a negative power is undefined"))
               ((eq ky :pos-inf) 0.0d0)
               ((and (%extra-neg-sign-bit-p x) (%extra-pg-float-odd-int-p y))
                (%extra-neg-zero))
               (t 0.0d0)))
            ;; Exponent is +-Infinity
            ((or (eq ky :pos-inf) (eq ky :neg-inf))
             (cond
               ((or (eq kx :pos-inf) (eq kx :neg-inf))
                (if (eq ky :pos-inf) "Infinity" 0.0d0))
               (t
                (let ((ax (abs x)))
                  (cond
                    ((= ax 1.0d0) 1.0d0)
                    ((< ax 1.0d0) (if (eq ky :pos-inf) 0.0d0 "Infinity"))
                    (t (if (eq ky :pos-inf) "Infinity" 0.0d0)))))))
            ;; Base is +-Infinity (y is finite non-zero)
            ((eq kx :pos-inf)
             (if (> y 0.0d0) "Infinity" 0.0d0))
            ((eq kx :neg-inf)
             (unless (%extra-pg-float-int-p y)
               (error 'sql-runtime-error :code "2201F"
                      :message "a negative number raised to a non-integer power yields a complex result"))
             (let ((odd (%extra-pg-float-odd-int-p y)))
               (if (> y 0.0d0)
                   (if odd "-Infinity" "Infinity")
                   (if odd (%extra-neg-zero) 0.0d0))))
            ;; Both finite non-zero (x /= 1.0)
            (t
             (when (and (< x 0.0d0) (not (%extra-pg-float-int-p y)))
               (error 'sql-runtime-error :code "2201F"
                      :message "a negative number raised to a non-integer power yields a complex result"))
             (if (= x -1.0d0)
                 (if (%extra-pg-float-odd-int-p y) -1.0d0 1.0d0)
                 (let* ((ax (abs x))
                        (odd-neg (and (< x 0.0d0) (%extra-pg-float-odd-int-p y)))
                        (mag
                          (handler-case
                              (let ((r (float (expt ax y) 1.0d0)))
                                (cond
                                  ((not (finite-double-p r))
                                   (error 'sql-runtime-error :code "22003"
                                          :message "value out of range: overflow"))
                                  ((= r 0.0d0)
                                   (error 'sql-runtime-error :code "22003"
                                          :message "value out of range: underflow"))
                                  (t r)))
                            (sql-runtime-error (e) (error e))
                            (floating-point-overflow ()
                              (error 'sql-runtime-error :code "22003"
                                     :message "value out of range: overflow"))
                            (floating-point-underflow ()
                              (error 'sql-runtime-error :code "22003"
                                     :message "value out of range: underflow"))
                            (arithmetic-error ()
                              (error 'sql-runtime-error :code "22003"
                                     :message (if (or (and (> ax 1.0d0) (> y 0.0d0))
                                                      (and (< ax 1.0d0) (< y 0.0d0)))
                                                  "value out of range: overflow"
                                                  "value out of range: underflow"))))))
                   (if odd-neg (- mag) mag)))))))
    (%extra-pg-maybe-int res)))))

(defun %extra-pg-hyperbolic (name args)
  (require-exact-args name args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-hyperbolic +sql-null+))
    (let* ((x (%extra-pg-coerce-float8 v))
           (sk (pg-special-float-kind x)))
      (when (eq sk :nan) (return-from %extra-pg-hyperbolic "NaN"))
      (cond
        ((string= name "sinh")
         (case sk
           (:pos-inf "Infinity")
           (:neg-inf "-Infinity")
           (otherwise
            (handler-case
                (let ((r (float (sinh x) 1.0d0)))
                  (if (finite-double-p r)
                      r
                      (if (< x 0.0d0) "-Infinity" "Infinity")))
              (error () (if (< x 0.0d0) "-Infinity" "Infinity"))))))
        ((string= name "cosh")
         (if sk
             "Infinity"
             (handler-case
                 (let ((r (float (cosh x) 1.0d0)))
                   (if (finite-double-p r) r "Infinity"))
               (error () "Infinity"))))
        ((string= name "tanh")
         (case sk
           (:pos-inf 1.0d0)
           (:neg-inf -1.0d0)
           (otherwise (float (tanh x) 1.0d0))))
        ((string= name "asinh")
         (case sk
           (:pos-inf "Infinity")
           (:neg-inf "-Infinity")
           (otherwise (float (asinh x) 1.0d0))))
        ((string= name "acosh")
         (case sk
           (:pos-inf "Infinity")
           (:neg-inf (error 'sql-runtime-error :code "22003"
                            :message "input is out of range"))
           (otherwise
            (when (< x 1.0d0)
              (error 'sql-runtime-error :code "22003"
                     :message "input is out of range"))
            (float (acosh x) 1.0d0))))
        ((string= name "atanh")
         (if sk
             (error 'sql-runtime-error :code "22003"
                    :message "input is out of range")
             (cond
               ((or (< x -1.0d0) (> x 1.0d0))
                (error 'sql-runtime-error :code "22003"
                       :message "input is out of range"))
               ((= x 1.0d0) "Infinity")
               ((= x -1.0d0) "-Infinity")
               (t (float (atanh x) 1.0d0)))))))))

(defun %extra-pg-sind-q1 (x)
  (let ((deg-to-rad (/ (float pi 1.0d0) 180.0d0)))
    (if (<= x 45.0d0)
        (if (= x 30.0d0) 0.5d0 (float (sin (* x deg-to-rad)) 1.0d0))
        (float (cos (* (- 90.0d0 x) deg-to-rad)) 1.0d0))))

(defun %extra-pg-cosd-q1 (x)
  (let ((deg-to-rad (/ (float pi 1.0d0) 180.0d0)))
    (if (<= x 45.0d0)
        (float (cos (* x deg-to-rad)) 1.0d0)
        (if (= x 60.0d0) 0.5d0 (float (sin (* (- 90.0d0 x) deg-to-rad)) 1.0d0)))))

(defun %extra-pg-sind-finite (x)
  (if (= x 0.0d0)
      x
      (let* ((r (rem x 360.0d0))
             (neg (%extra-neg-sign-bit-p r))
             (ax (abs r))
             (val (cond ((<= ax 90.0d0) (%extra-pg-sind-q1 ax))
                        ((<= ax 180.0d0) (%extra-pg-sind-q1 (- 180.0d0 ax)))
                        ((<= ax 270.0d0) (- (%extra-pg-sind-q1 (- ax 180.0d0))))
                        (t (- (%extra-pg-sind-q1 (- 360.0d0 ax)))))))
        (if neg
            (if (= val 0.0d0) (%extra-neg-zero) (- val))
            val))))

(defun %extra-pg-cosd-finite (x)
  (let* ((ax (abs (rem x 360.0d0)))
         (val (cond ((<= ax 90.0d0) (%extra-pg-cosd-q1 ax))
                    ((<= ax 180.0d0) (- (%extra-pg-cosd-q1 (- 180.0d0 ax))))
                    ((<= ax 270.0d0) (- (%extra-pg-cosd-q1 (- ax 180.0d0))))
                    (t (%extra-pg-cosd-q1 (- 360.0d0 ax))))))
    (if (= val 0.0d0) 0.0d0 val)))

(defun %extra-pg-deg-trig (name args)
  (require-exact-args name args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-deg-trig +sql-null+))
    (let* ((x (%extra-pg-coerce-float8 v))
           (sk (pg-special-float-kind x)))
      (cond
        ((eq sk :nan) "NaN")
        ((or (string= name "sind") (string= name "cosd")
             (string= name "tand") (string= name "cotd"))
         (when sk
           (error 'sql-runtime-error :code "22003"
                  :message "input is out of range"))
         (cond
           ((string= name "sind") (%extra-pg-sind-finite x))
           ((string= name "cosd") (%extra-pg-cosd-finite x))
           ((string= name "tand")
            (if (= x 0.0d0)
                x
                (let ((s (%extra-pg-sind-finite x))
                      (c (%extra-pg-cosd-finite x)))
                  (cond ((= c 0.0d0) (if (> s 0.0d0) "Infinity" "-Infinity"))
                        ((= s 0.0d0) 0.0d0)
                        ((= (abs (rem x 90.0d0)) 45.0d0)
                         (if (eq (< s 0.0d0) (< c 0.0d0)) 1.0d0 -1.0d0))
                        (t (float (/ s c) 1.0d0))))))
           (t ; cotd
            (let ((s (%extra-pg-sind-finite x))
                  (c (%extra-pg-cosd-finite x)))
              (cond ((= s 0.0d0)
                     (if (eq (< c 0.0d0) (%extra-neg-sign-bit-p s))
                         "Infinity"
                         "-Infinity"))
                    ((= c 0.0d0) 0.0d0)
                    ((= (abs (rem x 90.0d0)) 45.0d0)
                     (if (eq (< s 0.0d0) (< c 0.0d0)) 1.0d0 -1.0d0))
                    (t
                     (handler-case
                         (let ((r (float (/ c s) 1.0d0)))
                           (if (finite-double-p r)
                               r
                               (if (eq (< c 0.0d0) (< s 0.0d0)) "Infinity" "-Infinity")))
                       (error ()
                         (if (eq (< c 0.0d0) (< s 0.0d0)) "Infinity" "-Infinity")))))))))
        ((string= name "asind")
         (when (or sk (< x -1.0d0) (> x 1.0d0))
           (error 'sql-runtime-error :code "22003"
                  :message "input is out of range"))
         (cond ((= x 0.0d0) x)
               ((= x 1.0d0) 90.0d0)
               ((= x -1.0d0) -90.0d0)
               ((= x 0.5d0) 30.0d0)
               ((= x -0.5d0) -30.0d0)
               (t (float (* (asin x) (/ 180.0d0 (float pi 1.0d0))) 1.0d0))))
        ((string= name "acosd")
         (when (or sk (< x -1.0d0) (> x 1.0d0))
           (error 'sql-runtime-error :code "22003"
                  :message "input is out of range"))
         (cond ((= x 1.0d0) 0.0d0)
               ((= x 0.5d0) 60.0d0)
               ((= x 0.0d0) 90.0d0)
               ((= x -0.5d0) 120.0d0)
               ((= x -1.0d0) 180.0d0)
               (t (float (* (acos x) (/ 180.0d0 (float pi 1.0d0))) 1.0d0))))
        ((string= name "atand")
         (case sk
           (:pos-inf 90.0d0)
           (:neg-inf -90.0d0)
           (otherwise
            (cond ((= x 0.0d0) x)
                  ((= x 1.0d0) 45.0d0)
                  ((= x -1.0d0) -45.0d0)
                  (t (float (* (atan x) (/ 180.0d0 (float pi 1.0d0))) 1.0d0))))))))))

(defun %extra-pg-atan2d (args)
  (require-exact-args "atan2d" args 2)
  (let ((a (first args))
        (b (second args)))
    (when (or (sql-null-p a) (sql-null-p b))
      (return-from %extra-pg-atan2d +sql-null+))
    (let* ((y (%extra-pg-coerce-float8 a))
           (x (%extra-pg-coerce-float8 b))
           (ky (pg-special-float-kind y))
           (kx (pg-special-float-kind x)))
      (cond
        ((or (eq ky :nan) (eq kx :nan)) "NaN")
        ((and ky kx)
         (cond ((and (eq ky :pos-inf) (eq kx :pos-inf)) 45.0d0)
               ((and (eq ky :pos-inf) (eq kx :neg-inf)) 135.0d0)
               ((and (eq ky :neg-inf) (eq kx :pos-inf)) -45.0d0)
               (t -135.0d0)))
        (ky (if (eq ky :pos-inf) 90.0d0 -90.0d0))
        (kx
         (let ((yneg (%extra-neg-sign-bit-p y)))
           (if (eq kx :pos-inf)
               (if yneg (%extra-neg-zero) 0.0d0)
               (if yneg -180.0d0 180.0d0))))
        ((= y 0.0d0)
         (let ((yneg (%extra-neg-sign-bit-p y))
               (xneg (%extra-neg-sign-bit-p x)))
           (if xneg
               (if yneg -180.0d0 180.0d0)
               (if yneg (%extra-neg-zero) 0.0d0))))
        ((= x 0.0d0) (if (> y 0.0d0) 90.0d0 -90.0d0))
        ((= (abs y) (abs x))
         (if (> y 0.0d0)
             (if (> x 0.0d0) 45.0d0 135.0d0)
             (if (> x 0.0d0) -45.0d0 -135.0d0)))
        (t (float (* (atan y x) (/ 180.0d0 (float pi 1.0d0))) 1.0d0))))))

(defun %extra-horner (x rev-coeffs)
  "Evaluate polynomial with coefficients in descending degree order at X."
  (let ((acc 0.0d0))
    (dolist (c rev-coeffs acc)
      (setq acc (+ c (* x acc))))))

(defun %extra-pg-erfc-core (x)
  "fdlibm erf(x)/erfc(x) helper returning (values erf-x erfc-x) for finite double X >= 0."
  (let* ((ax (abs x))
         (two-over-sqrtpi 1.12837916709551255856d0)
         (erx 8.45062911510467529297d-1))
    (cond
      ((< ax 0.84375d0)
       (if (< ax 3.725290298461914d-9)
           (if (< ax 1.3877787807814457d-17)
               (let ((e (+ (* 0.128379167095512586d0 x) x)))
                 (values e (- 1.0d0 e)))
               (let ((e (* x two-over-sqrtpi)))
                 (values e (- 1.0d0 e))))
           (let* ((z (* x x))
                  (r (%extra-horner z '(-2.37630166566501626084d-5
                                        -5.77027029648944159157d-3
                                        -2.84817495755985104766d-2
                                        -3.25042107247001499370d-1
                                        1.28379167095512558561d-1)))
                  (s (%extra-horner z '(-3.96022827877536812320d-6
                                        1.32494738004321644526d-4
                                        5.08130628187576562776d-3
                                        6.50222499887672944485d-2
                                        3.97917223959155352819d-1
                                        1.0d0)))
                  (y (/ r s))
                  (e (+ x (* x y))))
             (values e (- 1.0d0 e)))))
      ((< ax 1.25d0)
       (let* ((s (- ax 1.0d0))
              (p (%extra-horner s '(-2.16637559486879084300d-3
                                    3.54783043256182359371d-2
                                    -1.10894694282396677476d-1
                                    3.18346619901161753674d-1
                                    -3.72207876035701323847d-1
                                    4.14856118683748331666d-1
                                    -2.36211856075265944077d-3)))
              (q (%extra-horner s '(1.19844998467991074170d-2
                                    1.36370839120290507362d-2
                                    1.26171219808761642112d-1
                                    7.18286544141962662868d-2
                                    5.40397917702171048937d-1
                                    1.06420880400844228286d-1
                                    1.0d0)))
              (r (+ erx (/ p q))))
         (values r (- 1.0d0 r))))
      ((< ax 28.0d0)
       (let* ((s (/ 1.0d0 (* ax ax)))
              (r (if (< ax 2.857142857142857d0)
                     (%extra-horner s '(-9.81432934416914548592d0
                                          -8.12874355063065934246d1
                                          -1.84605092906711035994d2
                                          -1.62396669462573470355d2
                                          -6.23753324503260060396d1
                                          -1.05586262253232909814d1
                                          -6.93858572707181764372d-1
                                          -9.86494403484714822705d-3))
                     (%extra-horner s '(-4.83519191608651397019d2
                                          -1.02509513161107724954d3
                                          -6.37566443368389627722d2
                                          -1.60636384855821916062d2
                                          -1.77579549177547519889d1
                                          -7.99283237680523006574d-1
                                          -9.86494292470009928597d-3))))
              (q (if (< ax 2.857142857142857d0)
                     (%extra-horner s '(-6.04244152148580987438d-2
                                          6.57024977031928170135d0
                                          1.08635005541779435134d2
                                          4.29008140027567833386d2
                                          6.45387271733267880336d2
                                          4.34565877475229228821d2
                                          1.37657754143519042600d2
                                          1.96512716674392571292d1
                                          1.0d0))
                     (%extra-horner s '(-2.24409524465858183362d1
                                          4.74528541206955367215d2
                                          2.55305040643316442583d3
                                          3.19985821950859553908d3
                                          1.53672958608443695994d3
                                          3.25792512996573918826d2
                                          3.03380607434824582924d1
                                          1.0d0))))
              (z (u64-bits-to-double (logand (double-to-u64-bits ax) #xffffffff00000000)))
              (c (* (exp (- (* (- z) z) 0.5625d0))
                    (exp (+ (* (- z ax) (+ z ax)) (/ r q)))))
              (ec (/ c ax)))
         (values (- 1.0d0 ec) ec)))
      (t (values 1.0d0 0.0d0)))))

(defun %extra-pg-erf (args is-erfc)
  (require-exact-args (if is-erfc "erfc" "erf") args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-erf +sql-null+))
    (let* ((x (%extra-pg-coerce-float8 v))
           (sk (pg-special-float-kind x)))
      (cond
        ((eq sk :nan) "NaN")
        ((eq sk :pos-inf) (if is-erfc 0.0d0 1.0d0))
        ((eq sk :neg-inf) (if is-erfc 2.0d0 -1.0d0))
        ((= x 0.0d0) (if is-erfc 1.0d0 x))
        (t
         (multiple-value-bind (e ec) (%extra-pg-erfc-core (abs x))
           (if is-erfc
               (if (< x 0.0d0) (- 2.0d0 ec) ec)
               (if (< x 0.0d0) (- e) e))))))))

(defun %extra-pg-float8send (args)
  (require-exact-args "float8send" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-float8send +sql-null+))
    (let* ((x (%extra-pg-coerce-float8 v))
           (sk (pg-special-float-kind x))
           (bits (case sk
                   (:nan #x7ff8000000000000)
                   (:pos-inf #x7ff0000000000000)
                   (:neg-inf #xfff0000000000000)
                   (t (double-to-u64-bits x))))
           (out (make-octet-vec 8)))
      (dotimes (i 8 out)
        (setf (aref out i) (logand (ash bits (* -8 (- 7 i))) #xff))))))

(defun %extra-pg-factorial (args)
  (require-exact-args "factorial" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-factorial +sql-null+))
    (unless (integerp v)
      (error 'sql-runtime-error :code "42883"
             :message "function factorial expects an integer argument"))
    (when (< v 0)
      (error 'sql-runtime-error :code "22003"
             :message "factorial of a negative number is undefined"))
    (when (> v 32177)
      (error 'sql-runtime-error :code "22003"
             :message "value out of range: overflow"))
    (let ((acc 1))
      (loop for i from 2 to v do (setq acc (* acc i)))
      acc)))

(defun %extra-pg-gcd-lcm (name args is-lcm)
  (require-exact-args name args 2)
  (let ((a (first args))
        (b (second args)))
    (when (or (sql-null-p a) (sql-null-p b))
      (return-from %extra-pg-gcd-lcm +sql-null+))
    (unless (and (integerp a) (integerp b))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function ~A expects integer arguments" name)))
    (let ((res (abs (if is-lcm (lcm a b) (gcd a b)))))
      (when (> res 9223372036854775807)
        (error 'sql-runtime-error :code "22003"
               :message "bigint out of range"))
      res)))

(defun %extra-pg-quote-literal (v)
  (let* ((s (sql-to-text v))
         (has-bs (find #\\ s :test #'char=)))
    (with-output-to-string (out)
      (when has-bs (write-char #\E out))
      (write-char #\' out)
      (dotimes (i (length s))
        (let ((ch (char s i)))
          (cond
            ((char= ch #\') (write-string "''" out))
            ((and has-bs (char= ch #\\)) (write-string "\\\\" out))
            (t (write-char ch out)))))
      (write-char #\' out))))

(defun %extra-pg-to-base (name args radix)
  (require-exact-args name args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-to-base +sql-null+))
    (unless (integerp v)
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function ~A expects an integer argument" name)))
    (let ((u (cond
               ((>= v 0) v)
               ((>= v -2147483648) (logand v #xFFFFFFFF))
               (t (logand v #xFFFFFFFFFFFFFFFF)))))
      (string-downcase (format nil "~VR" radix u)))))

(defparameter *extra-pg-b64-alphabet*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defparameter *extra-pg-b64-decode-table*
  (let ((tbl (make-array 128 :initial-element -1)))
    (dotimes (i 64 tbl)
      (setf (aref tbl (char-code (char *extra-pg-b64-alphabet* i))) i))))

(defun %extra-pg-ascii-ws-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)
      (char= ch #\Newline) (char= ch #\Return)))

(defun %extra-pg-coerce-bytea (fn-name v)
  (cond
    ((sql-blob-p v) v)
    ((stringp v) (pg-parse-bytea v))
    (t (error 'sql-runtime-error :code "42883"
              :message (format nil "function ~A expects a bytea argument" fn-name)))))

(defun %extra-pg-b64-encode (bytes)
  (let ((n (length bytes))
        (alpha *extra-pg-b64-alphabet*)
        (line-pos 0))
    (with-output-to-string (out)
      (flet ((emit (ch)
               (write-char ch out)
               (incf line-pos)
               (when (= line-pos 76)
                 (write-char #\Newline out)
                 (setq line-pos 0))))
        (loop for i from 0 below n by 3
              do (let* ((b0 (aref bytes i))
                        (has1 (< (+ i 1) n))
                        (has2 (< (+ i 2) n))
                        (b1 (if has1 (aref bytes (+ i 1)) 0))
                        (b2 (if has2 (aref bytes (+ i 2)) 0))
                        (triple (logior (ash b0 16) (ash b1 8) b2)))
                   (emit (char alpha (logand (ash triple -18) #x3f)))
                   (emit (char alpha (logand (ash triple -12) #x3f)))
                   (emit (if has1 (char alpha (logand (ash triple -6) #x3f)) #\=))
                   (emit (if has2 (char alpha (logand triple #x3f)) #\=))))))))

(defun %extra-pg-escape-encode (bytes)
  (let ((n (length bytes)))
    (with-output-to-string (out)
      (dotimes (i n)
        (let ((b (aref bytes i)))
          (cond
            ((= b 0) (write-string "\\000" out))
            ((= b 92) (write-string "\\\\" out))
            ((>= b 128)
             (write-char #\\ out)
             (write-char (code-char (+ 48 (ash b -6))) out)
             (write-char (code-char (+ 48 (logand (ash b -3) 7))) out)
             (write-char (code-char (+ 48 (logand b 7))) out))
            (t (write-char (code-char b) out))))))))

(defun %extra-pg-hex-decode (str)
  (let* ((len (length str))
         (out (make-array (floor len 2) :element-type '(unsigned-byte 8) :fill-pointer 0))
         (hi nil))
    (dotimes (i len)
      (let ((ch (char str i)))
        (unless (%extra-pg-ascii-ws-p ch)
          (let ((d (%extra-hex-digit ch)))
            (unless d
              (error 'sql-runtime-error :code "22023"
                     :message (format nil "invalid hexadecimal digit: \"~C\"" ch)))
            (if (null hi)
                (setq hi d)
                (progn
                  (vector-push (logior (ash hi 4) d) out)
                  (setq hi nil)))))))
    (when hi
      (error 'sql-runtime-error :code "22023"
             :message "invalid hexadecimal data: odd number of digits"))
    (let ((res (make-octet-vec (length out))))
      (replace res out)
      res)))

(defun %extra-pg-b64-decode (str)
  (let* ((len (length str))
         (out (make-array (* (ceiling len 4) 3) :element-type '(unsigned-byte 8) :fill-pointer 0))
         (tbl *extra-pg-b64-decode-table*)
         (buf 0)
         (pos 0)
         (end 0))
    (dotimes (i len)
      (let ((ch (char str i)))
        (unless (%extra-pg-ascii-ws-p ch)
          (cond
            ((char= ch #\=)
             (when (< pos 2)
               (error 'sql-runtime-error :code "22023"
                      :message "unexpected \"=\" while decoding base64 sequence"))
             (if (= pos 2)
                 (setq end 1 pos 3)
                 (progn
                   (if (= end 0)
                       (progn
                         (vector-push (logand (ash buf -10) #xff) out)
                         (vector-push (logand (ash buf -2) #xff) out))
                       (vector-push (logand (ash buf -4) #xff) out))
                   (setq buf 0 pos 0 end 0))))
            (t
             (let* ((code (char-code ch))
                    (val (if (< code 128) (aref tbl code) -1)))
               (when (< val 0)
                 (error 'sql-runtime-error :code "22023"
                        :message (format nil "invalid symbol \"~C\" found while decoding base64 sequence" ch)))
               (when (> end 0)
                 (error 'sql-runtime-error :code "22023"
                        :message "invalid base64 end sequence"))
               (setq buf (logior (ash buf 6) val))
               (incf pos)
               (when (= pos 4)
                 (vector-push (logand (ash buf -16) #xff) out)
                 (vector-push (logand (ash buf -8) #xff) out)
                 (vector-push (logand buf #xff) out)
                 (setq buf 0 pos 0 end 0))))))))
    (when (/= pos 0)
      (error 'sql-runtime-error :code "22023"
             :message "invalid base64 end sequence"))
    (let ((res (make-octet-vec (length out))))
      (replace res out)
      res)))

(defun %extra-pg-escape-decode (str)
  (let* ((bytes (string-to-utf8 str))
         (blen (length bytes))
         (out (make-array blen :element-type '(unsigned-byte 8) :fill-pointer 0))
         (i 0))
    (loop while (< i blen)
          do (let ((b (aref bytes i)))
               (cond
                 ((/= b 92)
                  (vector-push b out)
                  (incf i))
                 ((>= (1+ i) blen)
                  (error 'sql-runtime-error :code "22P02"
                         :message "invalid input syntax for type bytea"))
                 ((= (aref bytes (1+ i)) 92)
                  (vector-push 92 out)
                  (incf i 2))
                 ((and (< (+ i 3) blen)
                       (<= 48 (aref bytes (1+ i)) 51)
                       (<= 48 (aref bytes (+ i 2)) 55)
                       (<= 48 (aref bytes (+ i 3)) 55))
                  (vector-push (+ (* (- (aref bytes (1+ i)) 48) 64)
                                  (* (- (aref bytes (+ i 2)) 48) 8)
                                  (- (aref bytes (+ i 3)) 48))
                               out)
                  (incf i 4))
                 (t
                  (error 'sql-runtime-error :code "22P02"
                         :message "invalid input syntax for type bytea")))))
    (let ((res (make-octet-vec (length out))))
      (replace res out)
      res)))

(defun %extra-pg-encode (args)
  (require-exact-args "encode" args 2)
  (let ((data (first args))
        (fmt-arg (second args)))
    (when (or (sql-null-p data) (sql-null-p fmt-arg))
      (return-from %extra-pg-encode +sql-null+))
    (let* ((fmt-raw (sql-to-text fmt-arg))
           (fmt (string-downcase fmt-raw)))
      (unless (or (string= fmt "hex") (string= fmt "base64") (string= fmt "escape"))
        (error 'sql-runtime-error :code "22023"
               :message (format nil "unrecognized encoding: \"~A\"" fmt-raw)))
      (let ((bytes (%extra-pg-coerce-bytea "encode" data)))
        (cond
          ((string= fmt "hex") (bytes-to-hex bytes))
          ((string= fmt "base64") (%extra-pg-b64-encode bytes))
          (t (%extra-pg-escape-encode bytes)))))))

(defun %extra-pg-decode (args)
  (require-exact-args "decode" args 2)
  (let ((str-arg (first args))
        (fmt-arg (second args)))
    (when (or (sql-null-p str-arg) (sql-null-p fmt-arg))
      (return-from %extra-pg-decode +sql-null+))
    (let* ((fmt-raw (sql-to-text fmt-arg))
           (fmt (string-downcase fmt-raw)))
      (unless (or (string= fmt "hex") (string= fmt "base64") (string= fmt "escape"))
        (error 'sql-runtime-error :code "22023"
               :message (format nil "unrecognized encoding: \"~A\"" fmt-raw)))
      (let ((s (sql-to-text str-arg)))
        (cond
          ((string= fmt "hex") (%extra-pg-hex-decode s))
          ((string= fmt "base64") (%extra-pg-b64-decode s))
          (t (%extra-pg-escape-decode s)))))))

(defun %extra-pg-substring (args)
  (let ((nargs (length args)))
    (unless (or (= nargs 2) (= nargs 3))
      (wrong-arg-count "substring"))
    (let ((v (first args))
          (start-arg (second args))
          (len-arg (if (= nargs 3) (third args) nil)))
      (when (or (sql-null-p v) (sql-null-p start-arg)
                (and (= nargs 3) (sql-null-p len-arg)))
        (return-from %extra-pg-substring +sql-null+))
      (let* ((st (sql-to-integer start-arg))
             (has-len (= nargs 3))
             (len (if has-len (sql-to-integer len-arg) 0)))
        (when (and has-len (< len 0))
          (error 'sql-runtime-error :code "22011"
                 :message "negative substring length not allowed"))
        (let* ((is-blob (sql-blob-p v))
               (seq-len (if is-blob (length v) (length (sql-to-text v))))
               (raw-start (1- st))
               (start0 (max 0 raw-start))
               (end0 (if has-len
                         (min seq-len (max start0 (+ raw-start len)))
                         seq-len)))
          (cond
            ((>= start0 end0)
             (if is-blob (make-octet-vec 0) ""))
            (is-blob
             (let ((out (make-octet-vec (- end0 start0))))
               (replace out v :start2 start0 :end2 end0)
               out))
            (t
             (subseq (sql-to-text v) start0 end0))))))))

(defun %extra-pg-chr (args)
  (require-exact-args "chr" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-chr +sql-null+))
    (let ((cp (sql-to-integer v)))
      (cond
        ((< cp 0)
         (error 'sql-runtime-error :code "22023"
                :message "character number must be positive"))
        ((= cp 0)
         (error 'sql-runtime-error :code "54000"
                :message "null character not permitted"))
        ((> cp #x10ffff)
         (error 'sql-runtime-error :code "54000"
                :message (format nil "requested character too large for encoding: ~D" cp)))
        ((and (>= cp #xd800) (<= cp #xdfff))
         (error 'sql-runtime-error :code "54000"
                :message (format nil "invalid Unicode code point: ~D" cp)))
        (t (string (code-char cp)))))))

(defun %extra-pg-ascii (args)
  (require-exact-args "ascii" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-ascii +sql-null+))
    (let ((s (sql-to-text v)))
      (if (= (length s) 0) 0 (char-code (char s 0))))))

(defun %extra-pg-strpos (args)
  (require-exact-args "strpos" args 2)
  (let ((s-arg (first args))
        (sub-arg (second args)))
    (when (or (sql-null-p s-arg) (sql-null-p sub-arg))
      (return-from %extra-pg-strpos +sql-null+))
    (let ((s (sql-to-text s-arg))
          (sub (sql-to-text sub-arg)))
      (if (= (length sub) 0)
          1
          (let ((pos (search sub s)))
            (if pos (1+ pos) 0))))))

(defun %extra-pg-translate (args)
  (require-exact-args "translate" args 3)
  (let ((s-arg (first args))
        (from-arg (second args))
        (to-arg (third args)))
    (when (or (sql-null-p s-arg) (sql-null-p from-arg) (sql-null-p to-arg))
      (return-from %extra-pg-translate +sql-null+))
    (let ((s (sql-to-text s-arg))
          (from (sql-to-text from-arg))
          (to (sql-to-text to-arg)))
      (if (= (length from) 0)
          s
          (let ((map (make-hash-table :test 'eql))
                (tlen (length to)))
            (dotimes (i (length from))
              (let ((ch (char from i)))
                (multiple-value-bind (existing present) (gethash ch map)
                  (declare (ignore existing))
                  (unless present
                    (setf (gethash ch map) (if (< i tlen) (char to i) nil))))))
            (with-output-to-string (out)
              (dotimes (i (length s))
                (let ((ch (char s i)))
                  (multiple-value-bind (repl present) (gethash ch map)
                    (cond
                      ((not present) (write-char ch out))
                      (repl (write-char repl out))))))))))))

(defun %extra-pg-initcap (args)
  (require-exact-args "initcap" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-initcap +sql-null+))
    (let ((s (sql-to-text v))
          (was-alnum nil))
      (with-output-to-string (out)
        (dotimes (i (length s))
          (let ((ch (char s i)))
            (if (alphanumericp ch)
                (progn
                  (write-char (if was-alnum (char-downcase ch) (char-upcase ch)) out)
                  (setq was-alnum t))
                (progn
                  (write-char ch out)
                  (setq was-alnum nil)))))))))

(defun %extra-pg-get-bit (args)
  (require-exact-args "get_bit" args 2)
  (let ((v (first args))
        (n-arg (second args)))
    (when (or (sql-null-p v) (sql-null-p n-arg))
      (return-from %extra-pg-get-bit +sql-null+))
    (let* ((bytes (%extra-pg-coerce-bytea "get_bit" v))
           (n (sql-to-integer n-arg))
           (max-bit (1- (* 8 (length bytes)))))
      (when (or (< n 0) (> n max-bit))
        (error 'sql-runtime-error :code "2202E"
               :message (format nil "index ~D out of valid range, 0..~D" n max-bit)))
      (multiple-value-bind (bidx bit-pos) (floor n 8)
        (logand (ash (aref bytes bidx) (- bit-pos)) 1)))))

(defun %extra-pg-set-bit (args)
  (require-exact-args "set_bit" args 3)
  (let ((v (first args))
        (n-arg (second args))
        (b-arg (third args)))
    (when (or (sql-null-p v) (sql-null-p n-arg) (sql-null-p b-arg))
      (return-from %extra-pg-set-bit +sql-null+))
    (let* ((bytes (%extra-pg-coerce-bytea "set_bit" v))
           (n (sql-to-integer n-arg))
           (bit (sql-to-integer b-arg))
           (max-bit (1- (* 8 (length bytes)))))
      (when (or (< n 0) (> n max-bit))
        (error 'sql-runtime-error :code "2202E"
               :message (format nil "index ~D out of valid range, 0..~D" n max-bit)))
      (when (and (/= bit 0) (/= bit 1))
        (error 'sql-runtime-error :code "22023"
               :message "new bit must be 0 or 1"))
      (let ((out (make-octet-vec (length bytes))))
        (replace out bytes)
        (multiple-value-bind (bidx bit-pos) (floor n 8)
          (let ((mask (ash 1 bit-pos)))
            (setf (aref out bidx)
                  (if (= bit 1)
                      (logior (aref out bidx) mask)
                      (logand (aref out bidx) (lognot mask))))))
        out))))

(defun %extra-pg-get-byte (args)
  (require-exact-args "get_byte" args 2)
  (let ((v (first args))
        (n-arg (second args)))
    (when (or (sql-null-p v) (sql-null-p n-arg))
      (return-from %extra-pg-get-byte +sql-null+))
    (let* ((bytes (%extra-pg-coerce-bytea "get_byte" v))
           (n (sql-to-integer n-arg))
           (max-byte (1- (length bytes))))
      (when (or (< n 0) (> n max-byte))
        (error 'sql-runtime-error :code "2202E"
               :message (format nil "index ~D out of valid range, 0..~D" n max-byte)))
      (aref bytes n))))

(defun %extra-pg-set-byte (args)
  (require-exact-args "set_byte" args 3)
  (let ((v (first args))
        (n-arg (second args))
        (val-arg (third args)))
    (when (or (sql-null-p v) (sql-null-p n-arg) (sql-null-p val-arg))
      (return-from %extra-pg-set-byte +sql-null+))
    (let* ((bytes (%extra-pg-coerce-bytea "set_byte" v))
           (n (sql-to-integer n-arg))
           (val (sql-to-integer val-arg))
           (max-byte (1- (length bytes))))
      (when (or (< n 0) (> n max-byte))
        (error 'sql-runtime-error :code "2202E"
               :message (format nil "index ~D out of valid range, 0..~D" n max-byte)))
      (let ((out (make-octet-vec (length bytes))))
        (replace out bytes)
        (setf (aref out n) (logand val #xff))
        out))))

(defun %extra-pg-bit-count (args)
  (require-exact-args "bit_count" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-bit-count +sql-null+))
    (let ((bytes (%extra-pg-coerce-bytea "bit_count" v))
          (total 0))
      (dotimes (i (length bytes) total)
        (incf total (logcount (aref bytes i)))))))

(defun %extra-pg-unistr-hex (text start count)
  (when (> (+ start count) (length text))
    (error 'sql-runtime-error :code "42601"
           :message "invalid Unicode escape"))
  (let ((cp 0))
    (dotimes (k count cp)
      (let ((d (%extra-hex-digit (char text (+ start k)))))
        (unless d
          (error 'sql-runtime-error :code "42601"
                 :message "invalid Unicode escape"))
        (setq cp (logior (ash cp 4) d))))))

(defun %extra-pg-unistr-step (text i len)
  (when (>= (1+ i) len)
    (error 'sql-runtime-error :code "42601"
           :message "invalid Unicode escape"))
  (let ((esc (char text (1+ i))))
    (cond
      ((char= esc #\\) (values :char #\\ (+ i 2)))
      ((char= esc #\u) (values :cp (%extra-pg-unistr-hex text (+ i 2) 4) (+ i 6)))
      ((char= esc #\U) (values :cp (%extra-pg-unistr-hex text (+ i 2) 8) (+ i 10)))
      ((char= esc #\+) (values :cp (%extra-pg-unistr-hex text (+ i 2) 6) (+ i 8)))
      ((%extra-hex-digit esc) (values :cp (%extra-pg-unistr-hex text (+ i 1) 4) (+ i 5)))
      (t (error 'sql-runtime-error :code "42601"
                :message "invalid Unicode escape")))))

(defun %extra-pg-unistr (args)
  (require-exact-args "unistr" args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-unistr +sql-null+))
    (let* ((text (sql-to-text v))
           (len (length text))
           (i 0))
      (with-output-to-string (out)
        (loop while (< i len)
              do (let ((ch (char text i)))
                   (cond
                     ((char/= ch #\\)
                      (write-char ch out)
                      (incf i))
                     (t
                      (multiple-value-bind (kind val next-i)
                          (%extra-pg-unistr-step text i len)
                        (cond
                          ((eq kind :char)
                           (write-char val out)
                           (setq i next-i))
                          ((> val #x10ffff)
                           (error 'sql-runtime-error :code "22023"
                                  :message (format nil "invalid Unicode code point: ~X" val)))
                          ((= val 0)
                           (error 'sql-runtime-error :code "54000"
                                  :message "null character not permitted"))
                          ((and (>= val #xd800) (<= val #xdbff))
                           (unless (and (< next-i len) (char= (char text next-i) #\\))
                             (error 'sql-runtime-error :code "42601"
                                    :message "invalid Unicode surrogate pair"))
                           (multiple-value-bind (kind2 val2 next-i2)
                               (%extra-pg-unistr-step text next-i len)
                             (unless (and (eq kind2 :cp) (>= val2 #xdc00) (<= val2 #xdfff))
                               (error 'sql-runtime-error :code "42601"
                                      :message "invalid Unicode surrogate pair"))
                             (write-char (code-char (+ #x10000
                                                       (ash (- val #xd800) 10)
                                                       (- val2 #xdc00)))
                                         out)
                             (setq i next-i2)))
                          ((and (>= val #xdc00) (<= val #xdfff))
                           (error 'sql-runtime-error :code "42601"
                                  :message "invalid Unicode surrogate pair"))
                          (t
                           (write-char (code-char val) out)
                           (setq i next-i))))))))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL SHA-224 / SHA-256 / SHA-384 / SHA-512 (FIPS 180-4)
;;;; ---------------------------------------------------------------------------

(defparameter *sha256-k*
  #(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
    #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
    #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
    #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
    #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
    #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
    #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
    #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2))

(defparameter *sha256-iv*
  #(#x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))

(defparameter *sha224-iv*
  #(#xc1059ed8 #x367cd507 #x3070dd17 #xf70e5939 #xffc00b31 #x68581511 #x64f98fa7 #xbefa4fa4))

(defparameter *sha512-k*
  #(#x428a2f98d728ae22 #x7137449123ef65cd #xb5c0fbcfec4d3b2f #xe9b5dba58189dbbc
    #x3956c25bf348b538 #x59f111f1b605d019 #x923f82a4af194f9b #xab1c5ed5da6d8118
    #xd807aa98a3030242 #x12835b0145706fbe #x243185be4ee4b28c #x550c7dc3d5ffb4e2
    #x72be5d74f27b896f #x80deb1fe3b1696b1 #x9bdc06a725c71235 #xc19bf174cf692694
    #xe49b69c19ef14ad2 #xefbe4786384f25e3 #x0fc19dc68b8cd5b5 #x240ca1cc77ac9c65
    #x2de92c6f592b0275 #x4a7484aa6ea6e483 #x5cb0a9dcbd41fbd4 #x76f988da831153b5
    #x983e5152ee66dfab #xa831c66d2db43210 #xb00327c898fb213f #xbf597fc7beef0ee4
    #xc6e00bf33da88fc2 #xd5a79147930aa725 #x06ca6351e003826f #x142929670a0e6e70
    #x27b70a8546d22ffc #x2e1b21385c26c926 #x4d2c6dfc5ac42aed #x53380d139d95b3df
    #x650a73548baf63de #x766a0abb3c77b2a8 #x81c2c92e47edaee6 #x92722c851482353b
    #xa2bfe8a14cf10364 #xa81a664bbc423001 #xc24b8b70d0f89791 #xc76c51a30654be30
    #xd192e819d6ef5218 #xd69906245565a910 #xf40e35855771202a #x106aa07032bbd1b8
    #x19a4c116b8d2d0c8 #x1e376c085141ab53 #x2748774cdf8eeb99 #x34b0bcb5e19b48a8
    #x391c0cb3c5c95a63 #x4ed8aa4ae3418acb #x5b9cca4f7763e373 #x682e6ff3d6b2b8a3
    #x748f82ee5defb2fc #x78a5636f43172f60 #x84c87814a1f0ab72 #x8cc702081a6439ec
    #x90befffa23631e28 #xa4506cebde82bde9 #xbef9a3f7b2c67915 #xc67178f2e372532b
    #xca273eceea26619c #xd186b8c721c0c207 #xeada7dd6cde0eb1e #xf57d4f7fee6ed178
    #x06f067aa72176fba #x0a637dc5a2c898a6 #x113f9804bef90dae #x1b710b35131c471b
    #x28db77f523047d84 #x32caab7b40c72493 #x3c9ebe0a15c9bebc #x431d67c49c100d4c
    #x4cc5d4becb3e42b6 #x597f299cfc657e2a #x5fcb6fab3ad6faec #x6c44198c4a475817))

(defparameter *sha512-iv*
  #(#x6a09e667f3bcc908 #xbb67ae8584caa73b #x3c6ef372fe94f82b #xa54ff53a5f1d36f1
    #x510e527fade682d1 #x9b05688c2b3e6c1f #x1f83d9abfb41bd6b #x5be0cd19137e2179))

(defparameter *sha384-iv*
  #(#xcbbb9d5dc1059ed8 #x629a292a367cd507 #x9159015a3070dd17 #x152fecd8f70e5939
    #x67332667ffc00b31 #x8eb44a8768581511 #xdb0c2e0d64f98fa7 #x47b5481dbefa4fa4))

(defun %sha-rotr32 (x n)
  (let ((u (logand x #xffffffff)))
    (logior (ash u (- n))
            (logand (ash u (- 32 n)) #xffffffff))))

(defun %sha-rotr64 (x n)
  (let ((u (logand x #xffffffffffffffff)))
    (logior (ash u (- n))
            (logand (ash u (- 64 n)) #xffffffffffffffff))))

(defun %sha-pad-bytes (bytes block-size len-bytes)
  (let* ((len (length bytes))
         (bit-len (* len 8))
         (rem-len (mod (+ len 1 len-bytes) block-size))
         (pad-zeros (if (= rem-len 0) 0 (- block-size rem-len)))
         (total (+ len 1 pad-zeros len-bytes))
         (out (make-octet-vec total 0)))
    (replace out bytes)
    (setf (aref out len) #x80)
    ;; Big-endian bit length in the trailing LEN-BYTES octets
    (dotimes (k 8)
      (setf (aref out (- total 1 k))
            (logand (ash bit-len (* -8 k)) #xff)))
    out))

(defun %sha256-digest (bytes is-224)
  (let* ((padded (%sha-pad-bytes bytes 64 8))
         (nblocks (/ (length padded) 64))
         (iv (if is-224 *sha224-iv* *sha256-iv*))
         (h (make-array 8))
         (w (make-array 64 :initial-element 0))
         (k *sha256-k*))
    (dotimes (i 8) (setf (aref h i) (aref iv i)))
    (dotimes (blk nblocks)
      (let ((base (* blk 64)))
        (dotimes (i 16)
          (setf (aref w i) (u32be-ref padded (+ base (* i 4)))))
        (loop for i from 16 below 64 do
          (let* ((w15 (aref w (- i 15)))
                 (w2  (aref w (- i 2)))
                 (s0 (logxor (%sha-rotr32 w15 7) (%sha-rotr32 w15 18) (ash w15 -3)))
                 (s1 (logxor (%sha-rotr32 w2 17) (%sha-rotr32 w2 19) (ash w2 -10))))
            (setf (aref w i)
                  (logand (+ (aref w (- i 16)) s0 (aref w (- i 7)) s1) #xffffffff)))))
      (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
            (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
        (dotimes (i 64)
          (let* ((s1 (logxor (%sha-rotr32 e 6) (%sha-rotr32 e 11) (%sha-rotr32 e 25)))
                 (ch (logxor (logand e f) (logand (logxor e #xffffffff) g)))
                 (t1 (logand (+ hh s1 ch (aref k i) (aref w i)) #xffffffff))
                 (s0 (logxor (%sha-rotr32 a 2) (%sha-rotr32 a 13) (%sha-rotr32 a 22)))
                 (maj (logxor (logand a b) (logand a c) (logand b c)))
                 (t2 (logand (+ s0 maj) #xffffffff)))
            (setq hh g g f f e e (logand (+ d t1) #xffffffff)
                  d c c b b a a (logand (+ t1 t2) #xffffffff))))
        (setf (aref h 0) (logand (+ (aref h 0) a) #xffffffff)
              (aref h 1) (logand (+ (aref h 1) b) #xffffffff)
              (aref h 2) (logand (+ (aref h 2) c) #xffffffff)
              (aref h 3) (logand (+ (aref h 3) d) #xffffffff)
              (aref h 4) (logand (+ (aref h 4) e) #xffffffff)
              (aref h 5) (logand (+ (aref h 5) f) #xffffffff)
              (aref h 6) (logand (+ (aref h 6) g) #xffffffff)
              (aref h 7) (logand (+ (aref h 7) hh) #xffffffff))))
    (let* ((words (if is-224 7 8))
           (out (make-octet-vec (* words 4))))
      (dotimes (i words out)
        (u32be-set out (* i 4) (aref h i))))))

(defun %sha512-digest (bytes is-384)
  (let* ((padded (%sha-pad-bytes bytes 128 16))
         (nblocks (/ (length padded) 128))
         (iv (if is-384 *sha384-iv* *sha512-iv*))
         (h (make-array 8))
         (w (make-array 80 :initial-element 0))
         (k *sha512-k*)
         (mask #xffffffffffffffff))
    (dotimes (i 8) (setf (aref h i) (aref iv i)))
    (dotimes (blk nblocks)
      (let ((base (* blk 128)))
        (dotimes (i 16)
          (let ((off (+ base (* i 8))))
            (setf (aref w i)
                  (logior (ash (u32be-ref padded off) 32)
                          (u32be-ref padded (+ off 4))))))
        (loop for i from 16 below 80 do
          (let* ((w15 (aref w (- i 15)))
                 (w2  (aref w (- i 2)))
                 (s0 (logxor (%sha-rotr64 w15 1) (%sha-rotr64 w15 8) (ash w15 -7)))
                 (s1 (logxor (%sha-rotr64 w2 19) (%sha-rotr64 w2 61) (ash w2 -6))))
            (setf (aref w i)
                  (logand (+ (aref w (- i 16)) s0 (aref w (- i 7)) s1) mask)))))
      (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
            (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
        (dotimes (i 80)
          (let* ((s1 (logxor (%sha-rotr64 e 14) (%sha-rotr64 e 18) (%sha-rotr64 e 41)))
                 (ch (logxor (logand e f) (logand (logxor e mask) g)))
                 (t1 (logand (+ hh s1 ch (aref k i) (aref w i)) mask))
                 (s0 (logxor (%sha-rotr64 a 28) (%sha-rotr64 a 34) (%sha-rotr64 a 39)))
                 (maj (logxor (logand a b) (logand a c) (logand b c)))
                 (t2 (logand (+ s0 maj) mask)))
            (setq hh g g f f e e (logand (+ d t1) mask)
                  d c c b b a a (logand (+ t1 t2) mask))))
        (setf (aref h 0) (logand (+ (aref h 0) a) mask)
              (aref h 1) (logand (+ (aref h 1) b) mask)
              (aref h 2) (logand (+ (aref h 2) c) mask)
              (aref h 3) (logand (+ (aref h 3) d) mask)
              (aref h 4) (logand (+ (aref h 4) e) mask)
              (aref h 5) (logand (+ (aref h 5) f) mask)
              (aref h 6) (logand (+ (aref h 6) g) mask)
              (aref h 7) (logand (+ (aref h 7) hh) mask))))
    (let* ((words (if is-384 6 8))
           (out (make-octet-vec (* words 8))))
      (dotimes (i words out)
        (let ((v (aref h i))
              (off (* i 8)))
          (u32be-set out off (logand (ash v -32) #xffffffff))
          (u32be-set out (+ off 4) (logand v #xffffffff)))))))

(defun %extra-pg-sha2 (name args)
  (require-exact-args name args 1)
  (let ((v (first args)))
    (when (sql-null-p v) (return-from %extra-pg-sha2 +sql-null+))
    (let ((bytes (%extra-pg-coerce-bytea name v)))
      (cond
        ((string= name "sha224") (%sha256-digest bytes t))
        ((string= name "sha256") (%sha256-digest bytes nil))
        ((string= name "sha384") (%sha512-digest bytes t))
        (t (%sha512-digest bytes nil))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL pg_input_is_valid(text, text)
;;;; ---------------------------------------------------------------------------

(defun %extra-pg-valid-numeric-p (s)
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (i 0)
         (digits 0)
         (int-len 0)
         (frac-len 0)
         (nz nil)
         (exp-val 0)
         (exp-neg nil))
    (when (= n 0)
      (error 'sql-runtime-error :code "22P02" :message "invalid input syntax for type numeric"))
    (let ((low (string-downcase trimmed)))
      (when (member low '("nan" "+nan" "-nan" "infinity" "+infinity" "-infinity"
                          "inf" "+inf" "-inf")
                    :test #'string=)
        (return-from %extra-pg-valid-numeric-p t)))
    (when (or (char= (char trimmed i) #\-) (char= (char trimmed i) #\+))
      (incf i))
    (loop while (and (< i n) (digit-char-p (char trimmed i))) do
      (when (and (null nz) (char/= (char trimmed i) #\0))
        (setq nz digits))
      (incf i)
      (incf int-len)
      (incf digits))
    (when (and (< i n) (char= (char trimmed i) #\.))
      (incf i)
      (loop while (and (< i n) (digit-char-p (char trimmed i))) do
        (when (and (null nz) (char/= (char trimmed i) #\0))
          (setq nz digits))
        (incf i)
        (incf frac-len)
        (incf digits)))
    (when (= digits 0)
      (error 'sql-runtime-error :code "22P02" :message "invalid input syntax for type numeric"))
    (when (and (< i n) (let ((c (char trimmed i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (when (and (< i n) (or (char= (char trimmed i) #\+) (char= (char trimmed i) #\-)))
        (when (char= (char trimmed i) #\-) (setq exp-neg t))
        (incf i))
      (let ((ed 0))
        (loop while (and (< i n) (digit-char-p (char trimmed i))) do
          (let ((d (digit-char-p (char trimmed i))))
            (setq exp-val (+ (* exp-val 10) d))
            (when (>= exp-val 1073741824)
              (error 'sql-runtime-error :code "22003"
                     :message "value overflows numeric format")))
          (incf i)
          (incf ed))
        (when (= ed 0)
          (error 'sql-runtime-error :code "22P02" :message "invalid input syntax for type numeric"))))
    (unless (= i n)
      (error 'sql-runtime-error :code "22P02" :message "invalid input syntax for type numeric"))
    (%pg-check-numeric-bounds int-len (or nz digits) digits frac-len
                              (if exp-neg (- exp-val) exp-val))
    t))

(defun %extra-pg-collapse-ws (s)
  "Trim ASCII whitespace and collapse internal whitespace runs to single spaces."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (acc nil)
         (in-ws nil))
    (dotimes (i n (coerce (nreverse acc) 'string))
      (let ((c (char trimmed i)))
        (if (sql-ws-p c)
            (unless in-ws
              (push #\Space acc)
              (setq in-ws t))
            (progn
              (push c acc)
              (setq in-ws nil)))))))

(defun %extra-pg-parse-type-typmod (raw-ty)
  "Parse RAW-TY into (VALUES base-norm typmods arr-suffix-p) or raise 42704/22023."
  (let ((norm (%extra-pg-collapse-ws (string-downcase raw-ty)))
        (arr-suffix nil)
        (typmods nil))
    (when (and (>= (length norm) 11)
               (string= norm "pg_catalog." :end1 11))
      (setq norm (%extra-pg-collapse-ws (subseq norm 11))))
    (loop while (and (>= (length norm) 2)
                     (string= (subseq norm (- (length norm) 2)) "[]"))
          do (setq arr-suffix t
                   norm (%extra-pg-collapse-ws (subseq norm 0 (- (length norm) 2)))))
    (let ((paren (position #\( norm)))
      (when paren
        (let ((close (position #\) norm :start (1+ paren))))
          (unless close
            (error 'sql-runtime-error :code "42704"
                   :message (format nil "type \"~A\" does not exist" raw-ty)))
          (let* ((before (%extra-pg-collapse-ws (subseq norm 0 paren)))
                 (inner (pg-trim-ws (subseq norm (1+ paren) close)))
                 (after (%extra-pg-collapse-ws (subseq norm (1+ close)))))
            (unless (or (= (length after) 0)
                        (and (member before '("time" "timestamp") :test #'string=)
                             (member after '("with time zone" "without time zone") :test #'string=)))
              (error 'sql-runtime-error :code "42704"
                     :message (format nil "type \"~A\" does not exist" raw-ty)))
            (when (= (length inner) 0)
              (error 'sql-runtime-error :code "42704"
                     :message (format nil "type \"~A\" does not exist" raw-ty)))
            (let ((start 0)
                  (ilen (length inner)))
              (loop
                (let* ((comma (position #\, inner :start start))
                       (part (pg-trim-ws (subseq inner start (or comma ilen))))
                       (plen (length part)))
                  (when (or (= plen 0)
                            (not (let ((s0 (if (or (char= (char part 0) #\+)
                                                   (char= (char part 0) #\-))
                                               1 0)))
                                   (and (< s0 plen)
                                        (loop for k from s0 below plen
                                              always (digit-char-p (char part k)))))))
                    (error 'sql-runtime-error :code "42704"
                           :message (format nil "type \"~A\" does not exist" raw-ty)))
                  (push (parse-integer part) typmods)
                  (unless comma (return))
                  (setq start (1+ comma)))))
            (setq typmods (nreverse typmods)
                  norm (if (> (length after) 0)
                           (concatenate 'string before " " after)
                           before))))))
    (values norm typmods arr-suffix)))

(defun %extra-pg-numeric-fits-typmod-p (s p scale)
  "Check whether validated PG numeric string S fits in NUMERIC(P, SCALE)."
  (let* ((trimmed (pg-trim-ws s))
         (low (string-downcase trimmed))
         (n (length trimmed))
         (i 0))
    (when (member low '("nan" "+nan" "-nan") :test #'string=)
      (return-from %extra-pg-numeric-fits-typmod-p t))
    (when (member low '("infinity" "+infinity" "-infinity" "inf" "+inf" "-inf")
                  :test #'string=)
      (return-from %extra-pg-numeric-fits-typmod-p nil))
    (when (or (char= (char trimmed i) #\+) (char= (char trimmed i) #\-))
      (incf i))
    (let ((digits nil)
          (int-digits 0)
          (exp-val 0)
          (exp-neg nil))
      (loop while (and (< i n) (digit-char-p (char trimmed i))) do
        (push (char trimmed i) digits)
        (incf int-digits)
        (incf i))
      (when (and (< i n) (char= (char trimmed i) #\.))
        (incf i)
        (loop while (and (< i n) (digit-char-p (char trimmed i))) do
          (push (char trimmed i) digits)
          (incf i)))
      (when (and (< i n) (or (char= (char trimmed i) #\e) (char= (char trimmed i) #\E)))
        (incf i)
        (when (and (< i n) (or (char= (char trimmed i) #\+) (char= (char trimmed i) #\-)))
          (when (char= (char trimmed i) #\-) (setq exp-neg t))
          (incf i))
        (loop while (and (< i n) (digit-char-p (char trimmed i))) do
          (setq exp-val (+ (* exp-val 10) (digit-char-p (char trimmed i))))
          (incf i)))
      (let* ((dstr (coerce (nreverse digits) 'string))
             (first-nz (position-if (lambda (c) (char/= c #\0)) dstr))
             (last-nz (position-if (lambda (c) (char/= c #\0)) dstr :from-end t)))
        (unless first-nz
          (return-from %extra-pg-numeric-fits-typmod-p t))
        (let* ((eff-exp (if exp-neg (- exp-val) exp-val))
               (msb-pos (+ (- int-digits first-nz 1) eff-exp))
               (max-pos (- p scale)))
          (cond
            ((>= msb-pos max-pos) nil)
            ((< msb-pos (1- max-pos)) t)
            (t
             (let* ((sig (subseq dstr first-nz (1+ last-nz)))
                    (sig-int (parse-integer sig))
                    ;; sig * 10^(int-digits - 1 - last-nz + eff-exp + scale)
                    (shift (+ (- int-digits 1 last-nz) eff-exp scale))
                    (scaled (if (>= shift 0)
                                (* sig-int (expt 10 shift))
                                (/ sig-int (expt 10 (- shift)))))
                    (rounded (truncate (+ scaled 1/2))))
               (< rounded (expt 10 p))))))))))

(defun %extra-pg-leap-year-p (y)
  (or (zerop (mod y 400))
      (and (zerop (mod y 4)) (not (zerop (mod y 100))))))

(defun %extra-pg-days-in-month (y m)
  (case m
    ((1 3 5 7 8 10 12) 31)
    ((4 6 9 11) 30)
    (2 (if (%extra-pg-leap-year-p y) 29 28))
    (otherwise 0)))

(defun %extra-pg-valid-date-part-p (dpart)
  "Validate calendar date string DPART (YYYY-MM-DD, YYYYMMDD, or MM/DD/YYYY)."
  (let* ((trimmed (pg-trim-ws dpart))
         (n (length trimmed)))
    (when (= n 0)
      (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type date"))
    (let ((y 0) (m 0) (d 0))
      (cond
        ((find #\- trimmed)
         (let* ((p1 (position #\- trimmed))
                (p2 (and p1 (position #\- trimmed :start (1+ p1)))))
           (unless (and p1 p2 (not (position #\- trimmed :start (1+ p2))))
             (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type date"))
           (let ((ys (subseq trimmed 0 p1))
                 (ms (subseq trimmed (1+ p1) p2))
                 (ds (subseq trimmed (1+ p2))))
             (unless (and (>= (length ys) 4) (every #'digit-char-p ys)
                          (<= 1 (length ms) 2) (every #'digit-char-p ms)
                          (<= 1 (length ds) 2) (every #'digit-char-p ds))
               (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type date"))
             (setq y (parse-integer ys) m (parse-integer ms) d (parse-integer ds)))))
        ((find #\/ trimmed)
         (let* ((p1 (position #\/ trimmed))
                (p2 (and p1 (position #\/ trimmed :start (1+ p1)))))
           (unless (and p1 p2 (not (position #\/ trimmed :start (1+ p2))))
             (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type date"))
           (let ((ms (subseq trimmed 0 p1))
                 (ds (subseq trimmed (1+ p1) p2))
                 (ys (subseq trimmed (1+ p2))))
             (unless (and (<= 1 (length ms) 2) (every #'digit-char-p ms)
                          (<= 1 (length ds) 2) (every #'digit-char-p ds)
                          (>= (length ys) 4) (every #'digit-char-p ys))
               (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type date"))
             (setq y (parse-integer ys) m (parse-integer ms) d (parse-integer ds)))))
        ((and (= n 8) (every #'digit-char-p trimmed))
         (setq y (parse-integer trimmed :end 4)
               m (parse-integer trimmed :start 4 :end 6)
               d (parse-integer trimmed :start 6 :end 8)))
        (t
         (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type date")))
      (when (or (< y 1) (< m 1) (> m 12) (< d 1) (> d (%extra-pg-days-in-month y m)))
        (error 'sql-runtime-error :code "22008" :message "date/time field value out of range")))
    t))

(defun %extra-pg-valid-date-p (s)
  (let ((low (string-downcase (pg-trim-ws s))))
    (if (member low '("infinity" "+infinity" "-infinity"
                      "today" "yesterday" "tomorrow" "now" "epoch")
                :test #'string=)
        t
        (%extra-pg-valid-date-part-p s))))

(defun %extra-pg-strip-tz-suffix (trimmed)
  "Validate optional trailing timezone on TRIMMED and return the core time/timestamp string."
  (let ((n (length trimmed)))
    (cond
      ((= n 0) trimmed)
      ((char-equal (char trimmed (1- n)) #\Z)
       (pg-trim-ws (subseq trimmed 0 (1- n))))
      ((let ((sp (position #\Space trimmed :from-end t)))
         (when (and sp (> sp 0) (< (1+ sp) n)
                    (loop for k from (1+ sp) below n always (alpha-char-p (char trimmed k))))
           (pg-trim-ws (subseq trimmed 0 sp)))))
      (t
       (let ((tz-pos (position-if (lambda (c) (or (char= c #\+) (char= c #\-)))
                                  trimmed :start 1)))
         (if (null tz-pos)
             trimmed
             ;; Avoid treating YYYY-MM-DD's '-' as a timezone sign when no time part or colon precedes it.
             (let* ((before (subseq trimmed 0 tz-pos))
                    (has-time-sep (or (find #\: before) (find #\Space before) (find #\T before :test #'char-equal)
                                      (>= (length before) 4))))
               (if (not has-time-sep)
                   trimmed
                   (let* ((tz (subseq trimmed (1+ tz-pos)))
                          (tz-len (length tz)))
                     (when (= tz-len 0)
                       (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time with time zone"))
                     (let ((c1 (position #\: tz))
                           (tz-h 0) (tz-m 0) (tz-s 0))
                       (cond
                         (c1
                          (let ((c2 (position #\: tz :start (1+ c1))))
                            (let ((hs (subseq tz 0 c1))
                                  (ms (subseq tz (1+ c1) (or c2 tz-len)))
                                  (ss (when c2 (subseq tz (1+ c2)))))
                              (unless (and (> (length hs) 0) (every #'digit-char-p hs)
                                           (= (length ms) 2) (every #'digit-char-p ms)
                                           (or (null ss) (and (= (length ss) 2) (every #'digit-char-p ss))))
                                (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time with time zone"))
                              (setq tz-h (parse-integer hs)
                                    tz-m (parse-integer ms)
                                    tz-s (if ss (parse-integer ss) 0)))))
                         ((<= tz-len 6)
                          (unless (and (every #'digit-char-p tz)
                                       (or (= tz-len 2) (= tz-len 4) (= tz-len 6)))
                            (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time with time zone"))
                          (setq tz-h (parse-integer tz :end 2)
                                tz-m (if (>= tz-len 4) (parse-integer tz :start 2 :end 4) 0)
                                tz-s (if (= tz-len 6) (parse-integer tz :start 4 :end 6) 0)))
                         (t
                          (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time with time zone")))
                       (when (or (> tz-h 15) (> tz-m 59) (> tz-s 59))
                         (error 'sql-runtime-error :code "22008" :message "time zone displacement out of range")))
                     (pg-trim-ws before))))))))))

(defun %extra-pg-valid-time-part-p (time-part)
  "Validate time-of-day string TIME-PART (HH:MM[:SS[.fff]], HHMM[SS[.fff]], or allballs)."
  (let* ((trimmed (pg-trim-ws time-part))
         (tlen (length trimmed)))
    (when (= tlen 0)
      (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time"))
    (when (string-equal trimmed "allballs")
      (return-from %extra-pg-valid-time-part-p t))
    (let ((c1 (position #\: trimmed))
          (hh 0) (mm 0) (ss 0) (has-frac-nz nil))
      (if c1
          (let* ((c2 (position #\: trimmed :start (1+ c1)))
                 (hs (subseq trimmed 0 c1))
                 (ms (subseq trimmed (1+ c1) (or c2 tlen)))
                 (sraw (when c2 (subseq trimmed (1+ c2))))
                 (dot (when sraw (position #\. sraw)))
                 (ss-part (if dot (subseq sraw 0 dot) sraw))
                 (frac (when dot (subseq sraw (1+ dot)))))
            (unless (and (<= 1 (length hs) 2) (every #'digit-char-p hs)
                         (= (length ms) 2) (every #'digit-char-p ms)
                         (or (null ss-part) (and (= (length ss-part) 2) (every #'digit-char-p ss-part)))
                         (or (null frac) (and (> (length frac) 0) (every #'digit-char-p frac))))
              (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time"))
            (setq hh (parse-integer hs)
                  mm (parse-integer ms)
                  ss (if ss-part (parse-integer ss-part) 0)
                  has-frac-nz (and frac (position-if (lambda (c) (char/= c #\0)) frac))))
          (let* ((dot (position #\. trimmed))
                 (core (if dot (subseq trimmed 0 dot) trimmed))
                 (frac (when dot (subseq trimmed (1+ dot))))
                 (clen (length core)))
            (unless (and (every #'digit-char-p core)
                         (or (= clen 4) (= clen 6))
                         (or (null frac) (and (> (length frac) 0) (every #'digit-char-p frac))))
              (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time"))
            (setq hh (parse-integer core :end 2)
                  mm (parse-integer core :start 2 :end 4)
                  ss (if (= clen 6) (parse-integer core :start 4 :end 6) 0)
                  has-frac-nz (and frac (position-if (lambda (c) (char/= c #\0)) frac)))))
      (when (or (> hh 24)
                (> mm 59)
                (> ss 59)
                (and (= hh 24) (or (/= mm 0) (/= ss 0) has-frac-nz)))
        (error 'sql-runtime-error :code "22008" :message "date/time field value out of range")))
    t))

(defun %extra-pg-valid-timetz-p (s)
  "Validate PostgreSQL TIMETZ (time with time zone) input string S."
  (let ((trimmed (pg-trim-ws s)))
    (when (= (length trimmed) 0)
      (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type time with time zone"))
    (%extra-pg-valid-time-part-p (%extra-pg-strip-tz-suffix trimmed))))

(defun %extra-pg-valid-timestamp-p (s)
  "Validate PostgreSQL TIMESTAMP / TIMESTAMPTZ input string S."
  (let* ((trimmed (pg-trim-ws s))
         (low (string-downcase trimmed)))
    (when (= (length trimmed) 0)
      (error 'sql-runtime-error :code "22007" :message "invalid input syntax for type timestamp"))
    (when (member low '("infinity" "+infinity" "-infinity"
                        "today" "yesterday" "tomorrow" "now" "epoch")
                  :test #'string=)
      (return-from %extra-pg-valid-timestamp-p t))
    ;; Find date/time boundary: whitespace or 'T'/'t'.
    (let* ((sep (position-if (lambda (c) (or (sql-ws-p c) (char-equal c #\T))) trimmed)))
      (if (null sep)
          (%extra-pg-valid-date-part-p trimmed)
          (let* ((dpart (subseq trimmed 0 sep))
                 (rest-raw (subseq trimmed (1+ sep)))
                 (tpart (pg-trim-ws rest-raw)))
            (%extra-pg-valid-date-part-p dpart)
            (when (> (length tpart) 0)
              (%extra-pg-valid-time-part-p (%extra-pg-strip-tz-suffix tpart)))
            t)))))

(defun %extra-pg-input-is-valid (args)
  (require-exact-args "pg_input_is_valid" args 2)
  (let ((val-arg (first args))
        (ty-arg (second args)))
    (when (or (sql-null-p val-arg) (sql-null-p ty-arg))
      (return-from %extra-pg-input-is-valid +sql-null+))
    (let* ((s (sql-to-text val-arg))
           (raw-ty (sql-to-text ty-arg)))
      (multiple-value-bind (norm typmods arr-suffix)
          (%extra-pg-parse-type-typmod raw-ty)
        (when arr-suffix
          (if (fboundp '%pg-cast-array)
              (let* ((base-canon (cond ((string= norm "time with time zone") "timetz")
                                       ((string= norm "time without time zone") "time")
                                       ((string= norm "timestamp with time zone") "timestamptz")
                                       ((string= norm "timestamp without time zone") "timestamp")
                                       (t norm)))
                     (arr-ty (if typmods
                                 (format nil "~A(~{~D~^,~})[]" base-canon typmods)
                                 (concatenate 'string base-canon "[]"))))
                (return-from %extra-pg-input-is-valid
                  (handler-case
                      (multiple-value-bind (_ handled)
                          (%pg-cast-array s arr-ty)
                        (declare (ignore _))
                        (if handled
                            "t"
                            (error 'sql-runtime-error :code "42704"
                                   :message (format nil "type \"~A\" does not exist" raw-ty))))
                    (sql-runtime-error () "f"))))
              (error 'sql-runtime-error :code "42704"
                     :message (format nil "type \"~A\" does not exist" raw-ty))))
        (cond
          ((member norm '("bool" "boolean") :test #'string=)
           (when typmods
             (error 'sql-runtime-error :code "22023" :message "type modifier is not allowed for type \"boolean\""))
           (handler-case (progn (pg-parse-boolean s) "t")
             (sql-runtime-error () "f")))
          ((member norm '("int2" "smallint") :test #'string=)
           (when typmods
             (error 'sql-runtime-error :code "42601" :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
           (handler-case (progn (pg-int-cast-result (pg-parse-integer s "smallint") "INT2") "t")
             (sql-runtime-error () "f")))
          ((member norm '("int4" "int" "integer") :test #'string=)
           (when typmods
             (error 'sql-runtime-error :code "42601" :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
           (handler-case (progn (pg-int-cast-result (pg-parse-integer s "integer") "INT4") "t")
             (sql-runtime-error () "f")))
          ((member norm '("int8" "bigint") :test #'string=)
           (when typmods
             (error 'sql-runtime-error :code "42601" :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
           (handler-case (progn (pg-int-cast-result (pg-parse-integer s "bigint") "INT8") "t")
             (sql-runtime-error () "f")))
          ((member norm '("float4" "real") :test #'string=)
           (when typmods
             (error 'sql-runtime-error :code "42601" :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
           (handler-case (progn (pg-coerce-float4 (pg-parse-float s "real") s) "t")
             (sql-runtime-error () "f")))
          ((member norm '("float8" "float" "double precision") :test #'string=)
           (when (and typmods (string/= norm "float"))
             (error 'sql-runtime-error :code "42601" :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
           (handler-case (progn (pg-parse-float s "double precision") "t")
             (sql-runtime-error () "f")))
          ((member norm '("numeric" "decimal") :test #'string=)
           (when typmods
             (when (> (length typmods) 2)
               (error 'sql-runtime-error :code "22023"
                      :message "NUMERIC type modifier takes at most 2 arguments"))
             (let ((p (first typmods)))
               (when (or (< p 1) (> p 1000))
                 (error 'sql-runtime-error :code "22023"
                        :message (format nil "NUMERIC precision ~D must be between 1 and 1000" p)))))
           (handler-case
               (progn
                 (%extra-pg-valid-numeric-p s)
                 (if typmods
                     (if (%extra-pg-numeric-fits-typmod-p s (first typmods) (or (second typmods) 0))
                         "t" "f")
                     "t"))
             (sql-runtime-error () "f")))
          ((member norm '("varchar" "character varying" "char" "character" "bpchar")
                   :test #'string=)
           (when typmods
             (when (> (length typmods) 1)
               (error 'sql-runtime-error :code "22023"
                      :message (format nil "type modifier for ~A takes 1 argument" norm)))
             (when (< (first typmods) 1)
               (let ((disp (cond ((member norm '("varchar" "character varying") :test #'string=) "varchar")
                                 (t "char"))))
                 (error 'sql-runtime-error :code "22023"
                        :message (format nil "length for type ~A must be at least 1" disp)))))
           (if (find (code-char 0) s)
               "f"
               (if typmods
                   (let ((eff-len (length (string-right-trim '(#\Space) s))))
                     (if (<= eff-len (first typmods)) "t" "f"))
                   "t")))
          ((member norm '("text" "name") :test #'string=)
           (when typmods
             (error 'sql-runtime-error :code "42601" :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
           (if (find (code-char 0) s) "f" "t"))
          ((string= norm "bytea")
           (when typmods
             (error 'sql-runtime-error :code "42601" :message "type modifier is not allowed for type \"bytea\""))
           (handler-case (progn (pg-parse-bytea s) "t")
             (sql-runtime-error () "f")))
          ((string= norm "json")
           (when typmods
             (error 'sql-runtime-error :code "42601" :message "type modifier is not allowed for type \"json\""))
           (handler-case
               (let ((*json-pg-strict-unicode* nil))
                 (json-parse-document s)
                 "t")
             (sql-runtime-error () "f")))
          ((string= norm "jsonb")
           (when typmods
             (error 'sql-runtime-error :code "42601" :message "type modifier is not allowed for type \"jsonb\""))
           (handler-case (progn (%pg-jsonb-parse s "jsonb") "t")
             (sql-runtime-error () "f")))
          ((member norm '("timetz" "time with time zone") :test #'string=)
           (when typmods
             (when (or (> (length typmods) 1) (< (first typmods) 0))
               (error 'sql-runtime-error :code "22023" :message "invalid type modifier for time with time zone")))
           (handler-case (progn (%extra-pg-valid-timetz-p s) "t")
             (sql-runtime-error () "f")))
          ((member norm '("time" "time without time zone") :test #'string=)
           (when typmods
             (when (or (> (length typmods) 1) (< (first typmods) 0))
               (error 'sql-runtime-error :code "22023" :message "invalid type modifier for time")))
           (handler-case (progn (%extra-pg-valid-time-part-p s) "t")
             (sql-runtime-error () "f")))
          ((string= norm "interval")
           (if (fboundp '%pg-parse-and-format-interval)
               (handler-case (progn (%pg-parse-and-format-interval s) "t")
                 (sql-runtime-error () "f"))
               "f"))
          ((string= norm "date")
           (when typmods
             (error 'sql-runtime-error :code "42601" :message "type modifier is not allowed for type \"date\""))
           (handler-case (progn (%extra-pg-valid-date-p s) "t")
             (sql-runtime-error () "f")))
          ((member norm '("timestamp" "timestamptz"
                          "timestamp without time zone" "timestamp with time zone")
                   :test #'string=)
           (when typmods
             (when (or (> (length typmods) 1) (< (first typmods) 0))
               (error 'sql-runtime-error :code "22023" :message "invalid type modifier for timestamp")))
           (handler-case (progn (%extra-pg-valid-timestamp-p s) "t")
             (sql-runtime-error () "f")))
          (t
           (error 'sql-runtime-error :code "42704"
                  :message (format nil "type \"~A\" does not exist" raw-ty))))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL ARE regex engine & regexp_* scalar functions
;;;; ---------------------------------------------------------------------------

(defstruct rx-flags
  (ci-p nil)
  (dot-nl-p t)
  (anchor-nl-p nil)
  (expanded-p nil)
  (quote-p nil)
  (global-p nil))

(defun %rx-parse-flags (flags-str allow-global fn-name)
  (let ((fl (make-rx-flags)))
    (dotimes (i (length flags-str) fl)
      (let ((ch (char flags-str i)))
        (cond
          ((char= ch #\c) (setf (rx-flags-ci-p fl) nil))
          ((char= ch #\i) (setf (rx-flags-ci-p fl) t))
          ((or (char= ch #\n) (char= ch #\m))
           (setf (rx-flags-dot-nl-p fl) nil
                 (rx-flags-anchor-nl-p fl) t))
          ((char= ch #\s)
           (setf (rx-flags-dot-nl-p fl) t
                 (rx-flags-anchor-nl-p fl) nil))
          ((char= ch #\p)
           (setf (rx-flags-dot-nl-p fl) nil
                 (rx-flags-anchor-nl-p fl) nil))
          ((char= ch #\w)
           (setf (rx-flags-dot-nl-p fl) t
                 (rx-flags-anchor-nl-p fl) t))
          ((char= ch #\x) (setf (rx-flags-expanded-p fl) t))
          ((char= ch #\q) (setf (rx-flags-quote-p fl) t))
          ((char= ch #\g)
           (unless allow-global
             (error 'sql-runtime-error :code "22023"
                    :message (format nil "~A() does not support the \"global\" option" fn-name)))
           (setf (rx-flags-global-p fl) t))
          ((or (char= ch #\e) (char= ch #\t) (char= ch #\b)) nil)
          (t
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "invalid regular expression option: \"~C\"" ch))))))))

(defun %rx-ws-p (ch)
  (let ((c (char-code ch)))
    (or (= c 32) (= c 9) (= c 10) (= c 13) (= c 11) (= c 12))))

(defun %rx-word-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_)))

(defun %rx-posix-class-pred (name)
  (cond
    ((string= name "digit") #'digit-char-p)
    ((string= name "alpha") #'alpha-char-p)
    ((string= name "alnum") #'alphanumericp)
    ((string= name "lower") #'lower-case-p)
    ((string= name "upper") #'upper-case-p)
    ((string= name "space") #'%rx-ws-p)
    ((string= name "blank") (lambda (ch) (or (char= ch #\Space) (char= ch #\Tab))))
    ((string= name "xdigit") (lambda (ch) (digit-char-p ch 16)))
    ((string= name "cntrl") (lambda (ch) (let ((c (char-code ch))) (or (< c 32) (= c 127)))))
    ((string= name "print") (lambda (ch) (let ((c (char-code ch))) (and (>= c 32) (<= c 126)))))
    ((string= name "graph") (lambda (ch) (let ((c (char-code ch))) (and (>= c 33) (<= c 126)))))
    ((string= name "punct")
     (lambda (ch)
       (let ((c (char-code ch)))
         (and (>= c 33) (<= c 126) (not (alphanumericp ch))))))
    (t nil)))

(defun %rx-parse-escape-atom (ch)
  (cond
    ((char= ch #\d) (list :cpred (lambda (c) (digit-char-p c))))
    ((char= ch #\D) (list :cpred (lambda (c) (not (digit-char-p c)))))
    ((char= ch #\s) (list :cpred #'%rx-ws-p))
    ((char= ch #\S) (list :cpred (lambda (c) (not (%rx-ws-p c)))))
    ((char= ch #\w) (list :cpred #'%rx-word-char-p))
    ((char= ch #\W) (list :cpred (lambda (c) (not (%rx-word-char-p c)))))
    ((char= ch #\a) (list :lit (code-char 7)))
    ((char= ch #\b) (list :lit (code-char 8)))
    ((char= ch #\e) (list :lit (code-char 27)))
    ((char= ch #\n) (list :lit #\Newline))
    ((char= ch #\r) (list :lit #\Return))
    ((char= ch #\t) (list :lit #\Tab))
    ((char= ch #\f) (list :lit (code-char 12)))
    ((char= ch #\v) (list :lit (code-char 11)))
    ((char= ch #\m) (list :bow))
    ((char= ch #\M) (list :eow))
    ((char= ch #\y) (list :wb))
    ((char= ch #\Y) (list :nwb))
    ((char= ch #\A) (list :bos))
    ((char= ch #\Z) (list :eos))
    ((and (char>= ch #\1) (char<= ch #\9))
     (list :backref (- (char-code ch) 48)))
    (t (list :lit ch))))

(defun %rx-parse-class (pat pos plen)
  "Parse [...] starting after '['. Returns (values node next-pos)."
  (let ((j pos)
        (negated nil)
        (items nil)
        (first-p t))
    (when (and (< j plen) (char= (char pat j) #\^))
      (setq negated t)
      (incf j))
    (loop while (< j plen) do
      (let ((c (char pat j)))
        (when (and (not first-p) (char= c #\]))
          (return-from %rx-parse-class
            (values (list :class negated (nreverse items)) (1+ j))))
        (setq first-p nil)
        (cond
          ((and (char= c #\[) (< (1+ j) plen) (char= (char pat (1+ j)) #\:))
           (let ((end (search ":]" pat :start2 (+ j 2))))
             (unless end
               (error 'sql-runtime-error :code "2201B"
                      :message "invalid regular expression: brackets [] not balanced"))
             (let* ((cname (subseq pat (+ j 2) end))
                    (pred (%rx-posix-class-pred cname)))
               (unless pred
                 (error 'sql-runtime-error :code "2201B"
                        :message (format nil "invalid regular expression: invalid character class ~A" cname)))
               (push (cons :pred pred) items)
               (setq j (+ end 2)))))
          ((and (char= c #\\) (< (1+ j) plen))
           (let ((ec (char pat (1+ j))))
             (cond
               ((char= ec #\d) (push (cons :pred (lambda (x) (digit-char-p x))) items))
               ((char= ec #\D) (push (cons :pred (lambda (x) (not (digit-char-p x)))) items))
               ((char= ec #\s) (push (cons :pred #'%rx-ws-p) items))
               ((char= ec #\S) (push (cons :pred (lambda (x) (not (%rx-ws-p x)))) items))
               ((char= ec #\w) (push (cons :pred #'%rx-word-char-p) items))
               ((char= ec #\W) (push (cons :pred (lambda (x) (not (%rx-word-char-p x)))) items))
               ((char= ec #\a) (push (cons :char (code-char 7)) items))
               ((char= ec #\b) (push (cons :char (code-char 8)) items))
               ((char= ec #\e) (push (cons :char (code-char 27)) items))
               ((char= ec #\n) (push (cons :char #\Newline) items))
               ((char= ec #\r) (push (cons :char #\Return) items))
               ((char= ec #\t) (push (cons :char #\Tab) items))
               ((char= ec #\f) (push (cons :char (code-char 12)) items))
               ((char= ec #\v) (push (cons :char (code-char 11)) items))
               (t (push (cons :char ec) items)))
             (incf j 2)))
          ((and (< (+ j 2) plen)
                (char= (char pat (1+ j)) #\-)
                (not (char= (char pat (+ j 2)) #\])))
           (let ((hi (char pat (+ j 2))))
             (when (char> c hi)
               (error 'sql-runtime-error :code "2201B"
                      :message "invalid regular expression: invalid character range"))
             (push (cons :range (cons c hi)) items)
             (incf j 3)))
          (t
           (push (cons :char c) items)
           (incf j)))))
    (error 'sql-runtime-error :code "2201B"
           :message "invalid regular expression: brackets [] not balanced")))

(defun %rx-parse-braced-quant (pat pos plen)
  "Parse {m}, {m,}, or {m,n} starting at '{'. Returns (values min max next-pos) or NIL."
  (when (and (< pos plen) (char= (char pat pos) #\{))
    (let ((close (position #\} pat :start (1+ pos))))
      (when close
        (let* ((body (subseq pat (1+ pos) close))
               (comma (position #\, body)))
          (flet ((parse-num (s)
                   (when (and (> (length s) 0)
                              (loop for k from 0 below (length s)
                                    always (digit-char-p (char s k))))
                     (parse-integer s))))
            (if comma
                (let* ((s1 (subseq body 0 comma))
                       (s2 (subseq body (1+ comma)))
                       (m (parse-num s1))
                       (n (if (= (length s2) 0) :unbounded (parse-num s2))))
                  (when (and m n)
                    (when (or (> m 255)
                              (and (integerp n) (or (> n 255) (> m n))))
                      (error 'sql-runtime-error :code "2201B"
                             :message "invalid regular expression: invalid repetition count(s)"))
                    (values m (if (eq n :unbounded) nil n) (1+ close))))
                (let ((m (parse-num body)))
                  (when m
                    (when (> m 255)
                      (error 'sql-runtime-error :code "2201B"
                             :message "invalid regular expression: invalid repetition count(s)"))
                    (values m m (1+ close)))))))))))

(defun %rx-compile (pattern flags)
  "Compile PATTERN with RX-FLAGS into (values ast num-caps)."
  (when (rx-flags-quote-p flags)
    (let ((lits nil))
      (dotimes (i (length pattern))
        (push (list :lit (char pattern i)) lits))
      (return-from %rx-compile
        (values (if (null lits) (list :seq) (cons :seq (nreverse lits))) 0))))
  (let ((plen (length pattern))
        (expanded-p (rx-flags-expanded-p flags))
        (cap-count 0))
    (labels ((skip-x (j)
               (when expanded-p
                 (loop while (< j plen) do
                   (let ((c (char pattern j)))
                     (cond
                       ((%rx-ws-p c) (incf j))
                       ((char= c #\#)
                        (let ((nl (position #\Newline pattern :start (1+ j))))
                          (setq j (if nl (1+ nl) plen))))
                       (t (return))))))
               j)
             (parse-alt (j)
               (multiple-value-bind (first-seq nj) (parse-seq j)
                 (let ((branches (list first-seq)))
                   (loop while (and (< nj plen) (char= (char pattern nj) #\|)) do
                     (multiple-value-bind (next-seq nj2) (parse-seq (1+ nj))
                       (push next-seq branches)
                       (setq nj nj2)))
                   (values (if (null (cdr branches))
                               (car branches)
                               (cons :alt (nreverse branches)))
                           nj))))
             (parse-seq (j)
               (let ((elems nil))
                 (loop
                   (setq j (skip-x j))
                   (when (>= j plen) (return))
                   (let ((c (char pattern j)))
                     (when (or (char= c #\|) (char= c #\)))
                       (return))
                     (when (or (char= c #\*) (char= c #\+) (char= c #\?))
                       (error 'sql-runtime-error :code "2201B"
                              :message "invalid regular expression: quantifier operand invalid"))
                     (multiple-value-bind (atom nj)
                         (cond
                           ((char= c #\^) (values (list :bol) (1+ j)))
                           ((char= c #\$) (values (list :eol) (1+ j)))
                           ((char= c #\.) (values (list :any) (1+ j)))
                           ((char= c #\[) (%rx-parse-class pattern (1+ j) plen))
                           ((char= c #\()
                            (cond
                              ((and (< (+ j 2) plen)
                                    (char= (char pattern (1+ j)) #\?)
                                    (char= (char pattern (+ j 2)) #\:))
                               (multiple-value-bind (inner nj2) (parse-alt (+ j 3))
                                 (unless (and (< nj2 plen) (char= (char pattern nj2) #\)))
                                   (error 'sql-runtime-error :code "2201B"
                                          :message "invalid regular expression: parentheses () not balanced"))
                                 (values inner (1+ nj2))))
                              (t
                               (let ((cid (incf cap-count)))
                                 (multiple-value-bind (inner nj2) (parse-alt (1+ j))
                                   (unless (and (< nj2 plen) (char= (char pattern nj2) #\)))
                                     (error 'sql-runtime-error :code "2201B"
                                            :message "invalid regular expression: parentheses () not balanced"))
                                   (values (list :cap cid inner) (1+ nj2)))))))
                           ((char= c #\\)
                            (if (< (1+ j) plen)
                                (values (%rx-parse-escape-atom (char pattern (1+ j))) (+ j 2))
                                (error 'sql-runtime-error :code "2201B"
                                       :message "invalid regular expression: trailing backslash")))
                           (t (values (list :lit c) (1+ j))))
                       (setq nj (skip-x nj))
                       (let ((qmin nil) (qmax nil) (qend nj) (lazy nil))
                         (when (< nj plen)
                           (let ((qc (char pattern nj)))
                             (cond
                               ((char= qc #\*) (setq qmin 0 qmax nil qend (1+ nj)))
                               ((char= qc #\+) (setq qmin 1 qmax nil qend (1+ nj)))
                               ((char= qc #\?) (setq qmin 0 qmax 1 qend (1+ nj)))
                               ((char= qc #\{)
                                (multiple-value-bind (mn mx qe)
                                    (%rx-parse-braced-quant pattern nj plen)
                                  (when mn
                                    (setq qmin mn qmax mx qend qe)))))))
                         (when qmin
                           (setq qend (skip-x qend))
                           (when (and (< qend plen) (char= (char pattern qend) #\?))
                             (setq lazy t)
                             (incf qend))
                           (setq atom (list :rep qmin qmax lazy atom)
                                 nj qend)))
                       (push atom elems)
                       (setq j nj))))
                 (values (cond ((null elems) (list :seq))
                               ((null (cdr elems)) (car elems))
                               (t (cons :seq (nreverse elems))))
                         j))))
      (multiple-value-bind (ast end-pos) (parse-alt 0)
        (when (< end-pos plen)
          (error 'sql-runtime-error :code "2201B"
                 :message "invalid regular expression: parentheses () not balanced"))
        (values ast cap-count)))))

(defun %rx-class-match-p (ch negated items ci-p)
  (let ((hit nil))
    (dolist (it items)
      (when (case (car it)
              (:char (if ci-p (sql-char-ci-equal ch (cdr it)) (char= ch (cdr it))))
              (:range
               (let ((lo (car (cdr it)))
                     (hi (cdr (cdr it))))
                 (if ci-p
                     (let ((c (char-downcase ch)))
                       (and (char>= c (char-downcase lo)) (char<= c (char-downcase hi))))
                     (and (char>= ch lo) (char<= ch hi)))))
              (:pred
               (if ci-p
                   (or (funcall (cdr it) ch)
                       (funcall (cdr it) (char-downcase ch))
                       (funcall (cdr it) (char-upcase ch)))
                   (funcall (cdr it) ch))))
        (setq hit t)
        (return)))
    (if negated (not hit) hit)))

(defun %rx-match-at (ast num-caps text start-pos flags)
  "Attempt match of compiled AST at START-POS in TEXT.
Returns (values end-pos caps-vec) or (values NIL NIL)."
  (let ((slen (length text))
        (ci-p (rx-flags-ci-p flags))
        (dot-nl-p (rx-flags-dot-nl-p flags))
        (anchor-nl-p (rx-flags-anchor-nl-p flags))
        (caps (make-array (1+ num-caps) :initial-element nil)))
    (labels ((match-node (node si cont)
               (let ((tag (car node)))
                 (case tag
                   (:bos (and (= si 0) (funcall cont si)))
                   (:eos (and (= si slen) (funcall cont si)))
                   (:bow
                    (and (< si slen)
                         (%rx-word-char-p (char text si))
                         (or (= si 0) (not (%rx-word-char-p (char text (1- si)))))
                         (funcall cont si)))
                   (:eow
                    (and (> si 0)
                         (%rx-word-char-p (char text (1- si)))
                         (or (= si slen) (not (%rx-word-char-p (char text si))))
                         (funcall cont si)))
                   (:wb
                    (let ((bow (and (< si slen)
                                    (%rx-word-char-p (char text si))
                                    (or (= si 0) (not (%rx-word-char-p (char text (1- si)))))))
                          (eow (and (> si 0)
                                    (%rx-word-char-p (char text (1- si)))
                                    (or (= si slen) (not (%rx-word-char-p (char text si)))))))
                      (and (or bow eow) (funcall cont si))))
                   (:nwb
                    (let ((bow (and (< si slen)
                                    (%rx-word-char-p (char text si))
                                    (or (= si 0) (not (%rx-word-char-p (char text (1- si)))))))
                          (eow (and (> si 0)
                                    (%rx-word-char-p (char text (1- si)))
                                    (or (= si slen) (not (%rx-word-char-p (char text si)))))))
                      (and (not (or bow eow)) (funcall cont si))))
                   (:bol
                    (and (or (= si 0)
                             (and anchor-nl-p (> si 0) (char= (char text (1- si)) #\Newline)))
                         (funcall cont si)))
                   (:eol
                    (and (or (= si slen)
                             (and anchor-nl-p (< si slen) (char= (char text si) #\Newline)))
                         (funcall cont si)))
                   (:any
                    (and (< si slen)
                         (or dot-nl-p (char/= (char text si) #\Newline))
                         (funcall cont (1+ si))))
                   (:lit
                    (and (< si slen)
                         (if ci-p
                             (sql-char-ci-equal (char text si) (second node))
                             (char= (char text si) (second node)))
                         (funcall cont (1+ si))))
                   (:cpred
                    (and (< si slen)
                         (funcall (second node) (char text si))
                         (funcall cont (1+ si))))
                   (:class
                    (and (< si slen)
                         (%rx-class-match-p (char text si) (second node) (third node) ci-p)
                         (funcall cont (1+ si))))
                   (:backref
                    (let* ((idx (second node))
                           (span (and (<= idx num-caps) (aref caps idx))))
                      (when span
                        (let* ((bs (car span))
                               (be (cdr span))
                               (blen (- be bs)))
                          (when (<= (+ si blen) slen)
                            (let ((ok t))
                              (dotimes (k blen)
                                (let ((c1 (char text (+ bs k)))
                                      (c2 (char text (+ si k))))
                                  (unless (if ci-p (sql-char-ci-equal c1 c2) (char= c1 c2))
                                    (setq ok nil)
                                    (return))))
                              (when ok (funcall cont (+ si blen)))))))))
                   (:cap
                    (let* ((cid (second node))
                           (inner (third node))
                           (saved (aref caps cid)))
                      (or (match-node inner si
                                      (lambda (si2)
                                        (setf (aref caps cid) (cons si si2))
                                        (funcall cont si2)))
                          (progn
                            (setf (aref caps cid) saved)
                            nil))))
                   (:seq
                    (match-seq (cdr node) si cont))
                   (:alt
                    (dolist (b (cdr node) nil)
                      (let ((r (match-node b si cont)))
                        (when r (return r)))))
                   (:rep
                    (match-rep (second node) (third node) (fourth node) (fifth node)
                               0 si cont))
                   (t nil))))
             (match-seq (nodes si cont)
               (if (null nodes)
                   (funcall cont si)
                   (match-node (car nodes) si
                               (lambda (si2) (match-seq (cdr nodes) si2 cont)))))
             (match-rep (qmin qmax lazy atom count si cont)
               (cond
                 ((< count qmin)
                  (match-node atom si
                              (lambda (si2)
                                (match-rep qmin qmax lazy atom (1+ count) si2 cont))))
                 ((and qmax (>= count qmax))
                  (funcall cont si))
                 (lazy
                  (or (funcall cont si)
                      (match-node atom si
                                  (lambda (si2)
                                    (and (> si2 si)
                                         (match-rep qmin qmax lazy atom (1+ count) si2 cont))))))
                 (t
                  (or (match-node atom si
                                  (lambda (si2)
                                    (and (> si2 si)
                                         (match-rep qmin qmax lazy atom (1+ count) si2 cont))))
                      (funcall cont si))))))
      (let ((end-pos (match-node ast start-pos (lambda (si) si))))
        (if end-pos
            (progn
              (setf (aref caps 0) (cons start-pos end-pos))
              (values end-pos caps))
            (values nil nil))))))

(defun %rx-find-next (ast num-caps text from-pos flags)
  "Find earliest leftmost match at or after FROM-POS.
Returns (values mstart mend caps) or (values NIL NIL NIL)."
  (let ((slen (length text)))
    (loop for p from from-pos to slen do
      (multiple-value-bind (end-pos caps)
          (%rx-match-at ast num-caps text p flags)
        (when end-pos
          (return-from %rx-find-next (values p end-pos caps)))))
    (values nil nil nil)))

(defun %rx-find-all (ast num-caps text start-0 flags &optional limit)
  "Collect list of (mstart mend caps) matches starting at START-0."
  (let ((slen (length text))
        (pos start-0)
        (out nil)
        (cnt 0))
    (when (> start-0 slen)
      (return-from %rx-find-all nil))
    (loop while (<= pos slen) do
      (multiple-value-bind (ms me caps)
          (%rx-find-next ast num-caps text pos flags)
        (unless ms (return))
        (push (list ms me caps) out)
        (incf cnt)
        (when (and limit (>= cnt limit)) (return))
        (setq pos (if (> me ms) me (1+ me)))))
    (nreverse out)))

(defun %rx-expand-replacement (repl text caps)
  (let ((rlen (length repl))
        (i 0))
    (with-output-to-string (out)
      (loop while (< i rlen) do
        (let ((ch (char repl i)))
          (cond
            ((char/= ch #\\)
             (write-char ch out)
             (incf i))
            ((>= (1+ i) rlen)
             (write-char #\\ out)
             (incf i))
            (t
             (let ((nx (char repl (1+ i))))
               (cond
                 ((char= nx #\\)
                  (write-char #\\ out)
                  (incf i 2))
                 ((char= nx #\&)
                  (let ((sp (aref caps 0)))
                    (when sp (write-string text out :start (car sp) :end (cdr sp))))
                  (incf i 2))
                 ((and (char>= nx #\1) (char<= nx #\9))
                  (let ((idx (- (char-code nx) 48)))
                    (when (< idx (length caps))
                      (let ((sp (aref caps idx)))
                        (when sp (write-string text out :start (car sp) :end (cdr sp))))))
                  (incf i 2))
                 (t
                  (write-char #\\ out)
                  (write-char nx out)
                  (incf i 2)))))))))))

(defun %extra-pg-regexp-like (args)
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (error 'sql-runtime-error :code "42883"
             :message "function regexp_like does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-regexp-like +sql-null+))
    (let* ((text (sql-to-text (first args)))
           (pat (sql-to-text (second args)))
           (fl (%rx-parse-flags (if (= n 3) (sql-to-text (third args)) "") nil "regexp_like")))
      (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
        (if (%rx-find-next ast ncaps text 0 fl) "t" "f")))))

(defun %extra-pg-regexp-count (args)
  (let ((n (length args)))
    (unless (<= 2 n 4)
      (error 'sql-runtime-error :code "42883"
             :message "function regexp_count does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-regexp-count +sql-null+))
    (let* ((text (sql-to-text (first args)))
           (pat (sql-to-text (second args)))
           (start (if (>= n 3) (sql-to-integer (third args)) 1))
           (flags-str (if (= n 4) (sql-to-text (fourth args)) "")))
      (when (< start 1)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"start\": ~D" start)))
      (let ((fl (%rx-parse-flags flags-str nil "regexp_count")))
        (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
          (length (%rx-find-all ast ncaps text (1- start) fl)))))))

(defun %extra-pg-regexp-instr (args)
  (let ((n (length args)))
    (unless (<= 2 n 7)
      (error 'sql-runtime-error :code "42883"
             :message "function regexp_instr does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-regexp-instr +sql-null+))
    (let* ((text (sql-to-text (first args)))
           (pat (sql-to-text (second args)))
           (start (if (>= n 3) (sql-to-integer (third args)) 1))
           (occ (if (>= n 4) (sql-to-integer (fourth args)) 1))
           (endopt (if (>= n 5) (sql-to-integer (fifth args)) 0))
           (flags-str (if (>= n 6) (sql-to-text (nth 5 args)) ""))
           (subexpr (if (= n 7) (sql-to-integer (nth 6 args)) 0)))
      (when (< start 1)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"start\": ~D" start)))
      (when (< occ 1)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"N\": ~D" occ)))
      (unless (or (= endopt 0) (= endopt 1))
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"endoption\": ~D" endopt)))
      (when (< subexpr 0)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"subexpr\": ~D" subexpr)))
      (let ((fl (%rx-parse-flags flags-str nil "regexp_instr")))
        (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
          (let ((matches (%rx-find-all ast ncaps text (1- start) fl occ)))
            (if (< (length matches) occ)
                0
                (let* ((m (nth (1- occ) matches))
                       (caps (third m))
                       (span (and (<= subexpr ncaps) (aref caps subexpr))))
                  (if (null span)
                      0
                      (if (= endopt 0) (1+ (car span)) (1+ (cdr span))))))))))))

(defun %extra-pg-regexp-substr (args)
  (let ((n (length args)))
    (unless (<= 2 n 6)
      (error 'sql-runtime-error :code "42883"
             :message "function regexp_substr does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-regexp-substr +sql-null+))
    (let* ((text (sql-to-text (first args)))
           (pat (sql-to-text (second args)))
           (start (if (>= n 3) (sql-to-integer (third args)) 1))
           (occ (if (>= n 4) (sql-to-integer (fourth args)) 1))
           (flags-str (if (>= n 5) (sql-to-text (fifth args)) ""))
           (subexpr (if (= n 6) (sql-to-integer (nth 5 args)) 0)))
      (when (< start 1)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"start\": ~D" start)))
      (when (< occ 1)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"N\": ~D" occ)))
      (when (< subexpr 0)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"subexpr\": ~D" subexpr)))
      (let ((fl (%rx-parse-flags flags-str nil "regexp_substr")))
        (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
          (let ((matches (%rx-find-all ast ncaps text (1- start) fl occ)))
            (if (< (length matches) occ)
                +sql-null+
                (let* ((m (nth (1- occ) matches))
                       (caps (third m))
                       (span (and (<= subexpr ncaps) (aref caps subexpr))))
                  (if (null span)
                      +sql-null+
                      (subseq text (car span) (cdr span)))))))))))

(defun %extra-pg-regexp-replace (args)
  (let ((n (length args)))
    (unless (<= 3 n 6)
      (error 'sql-runtime-error :code "42883"
             :message "function regexp_replace does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-regexp-replace +sql-null+))
    (let ((text (sql-to-text (first args)))
          (pat (sql-to-text (second args)))
          (repl (sql-to-text (third args)))
          (start 1)
          (occ 1)
          (flags-str "")
          (extended-p nil))
      (cond
        ((= n 3) nil)
        ((= n 4)
         (let ((a4 (fourth args)))
           (if (integerp a4)
               (setq start a4 occ 1 extended-p t)
               (setq flags-str (sql-to-text a4)))))
        (t
         (setq extended-p t)
         (setq start (sql-to-integer (fourth args)))
         (setq occ (sql-to-integer (fifth args)))
         (when (= n 6) (setq flags-str (sql-to-text (nth 5 args))))))
      (when (< start 1)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"start\": ~D" start)))
      (when (< occ 0)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "invalid value for parameter \"N\": ~D" occ)))
      (let ((fl (%rx-parse-flags flags-str t "regexp_replace")))
        (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
          (let* ((replace-all-p (if extended-p (= occ 0) (rx-flags-global-p fl)))
                 (limit (cond (replace-all-p nil) (extended-p occ) (t 1)))
                 (matches (%rx-find-all ast ncaps text (1- start) fl limit)))
            (cond
              ((null matches) text)
              ((and extended-p (> occ 0) (< (length matches) occ)) text)
              (t
               (let ((targets (if (and extended-p (> occ 0))
                                  (list (nth (1- occ) matches))
                                  matches))
                     (cursor 0))
                 (with-output-to-string (out)
                   (dolist (m targets)
                     (let ((ms (first m))
                           (me (second m))
                           (caps (third m)))
                       (write-string text out :start cursor :end ms)
                       (write-string (%rx-expand-replacement repl text caps) out)
                       (setq cursor me)))
                   (write-string text out :start cursor)))))))))))

(defun %extra-pg-format-array-elem (s)
  (if (or (= (length s) 0)
          (string-equal s "NULL")
          (let ((need nil))
            (dotimes (i (length s) need)
              (let ((ch (char s i)))
                (when (or (char= ch #\,) (char= ch #\{) (char= ch #\})
                          (char= ch #\") (char= ch #\\) (%rx-ws-p ch))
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
      s))

(defun %extra-pg-regexp-split-to-array (args)
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (error 'sql-runtime-error :code "42883"
             :message "function regexp_split_to_array does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-regexp-split-to-array +sql-null+))
    (let* ((text (sql-to-text (first args)))
           (pat (sql-to-text (second args)))
           (fl (%rx-parse-flags (if (= n 3) (sql-to-text (third args)) "")
                                nil "regexp_split_to_array")))
      (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
        (let ((slen (length text))
              (search-pos 0)
              (last-end 0)
              (parts nil))
          (loop while (<= search-pos slen) do
            (multiple-value-bind (ms me caps) (%rx-find-next ast ncaps text search-pos fl)
              (declare (ignore caps))
              (unless ms (return))
              (if (= ms me)
                  (progn
                    (when (= me slen) (return))
                    (when (> ms last-end)
                      (push (subseq text last-end ms) parts)
                      (setq last-end me))
                    (setq search-pos (1+ me)))
                  (progn
                    (push (subseq text last-end ms) parts)
                    (setq last-end me
                          search-pos me)))))
          (push (subseq text last-end slen) parts)
          (with-output-to-string (out)
            (write-char #\{ out)
            (let ((firstp t))
              (dolist (p (nreverse parts))
                (unless firstp (write-char #\, out))
                (setq firstp nil)
                (write-string (%extra-pg-format-array-elem p) out)))
            (write-char #\} out)))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL 17.12 tsvector FTS builtins (PG dialect only)
;;;; ---------------------------------------------------------------------------

(defparameter *extra-pg-en-stopwords*
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (w '("i" "me" "my" "myself" "we" "our" "ours" "ourselves"
                 "you" "your" "yours" "yourself" "yourselves"
                 "he" "him" "his" "himself" "she" "her" "hers" "herself"
                 "it" "its" "itself" "they" "them" "their" "theirs" "themselves"
                 "what" "which" "who" "whom" "this" "that" "these" "those"
                 "am" "is" "are" "was" "were" "be" "been" "being"
                 "have" "has" "had" "having" "do" "does" "did" "doing"
                 "a" "an" "the" "and" "but" "if" "or" "because" "as" "until"
                 "while" "of" "at" "by" "for" "with" "about" "against"
                 "between" "into" "through" "during" "before" "after"
                 "above" "below" "to" "from" "up" "down" "in" "out" "on" "off"
                 "over" "under" "again" "further" "then" "once" "here" "there"
                 "when" "where" "why" "how" "all" "any" "both" "each" "few"
                 "more" "most" "other" "some" "such" "no" "nor" "not" "only"
                 "own" "same" "so" "than" "too" "very" "s" "t" "can" "will"
                 "just" "don" "should" "now"))
      (setf (gethash w ht) t))
    ht))

(defun %extra-pg-ts-ascii-lower (s)
  (let* ((len (length s))
         (out (make-string len)))
    (dotimes (i len out)
      (let* ((ch (char s i))
             (c (char-code ch)))
        (setf (char out i)
              (if (and (>= c 65) (<= c 90))
                  (code-char (+ c 32))
                  ch))))))

(defun %extra-pg-ts-trim-ws (s)
  (string-trim '(#\Space #\Tab #\Newline #\Return) s))

(defun %extra-pg-ts-resolve-config (cfg-arg)
  (let* ((raw (%extra-pg-ts-ascii-lower (%extra-pg-ts-trim-ws (sql-to-text cfg-arg))))
         (cfg (if (and (>= (length raw) 11)
                       (string= raw "pg_catalog." :end1 11))
                  (subseq raw 11)
                  raw)))
    (cond
      ((string= cfg "english") :english)
      ((string= cfg "simple") :simple)
      (t (error 'sql-runtime-error :code "42704"
                :message (format nil "text search configuration \"~A\" does not exist"
                                 (sql-to-text cfg-arg)))))))

(defun %extra-pg-ts-en-stem (word)
  (if (string= word "false")
      "fals"
      word))

(defun %extra-pg-ts-alnum-p (ch)
  (let ((c (char-code ch)))
    (or (and (>= c 48) (<= c 57))
        (and (>= c 65) (<= c 90))
        (and (>= c 97) (<= c 122)))))

(defun %extra-pg-ts-tokenize-item (text cfg pos-box table)
  (let ((len (length text))
        (i 0)
        (emitted nil))
    (loop while (< i len) do
      (loop while (and (< i len) (not (%extra-pg-ts-alnum-p (char text i))))
            do (incf i))
      (when (< i len)
        (let ((start i))
          (loop while (and (< i len) (%extra-pg-ts-alnum-p (char text i)))
                do (incf i))
          (let* ((tok (%extra-pg-ts-ascii-lower (subseq text start i)))
                 (cur-pos (car pos-box)))
            (incf (car pos-box))
            (unless (and (eq cfg :english)
                         (gethash tok *extra-pg-en-stopwords*))
              (let ((lex (if (eq cfg :english) (%extra-pg-ts-en-stem tok) tok))
                    (p (min cur-pos 16383)))
                (push p (gethash lex table))
                (setq emitted t)))))))
    (when emitted
      (incf (car pos-box)))))

(defun %extra-pg-ts-write-lexeme (lex out)
  (write-char #\' out)
  (dotimes (i (length lex))
    (let ((ch (char lex i)))
      (cond
        ((char= ch #\') (write-string "''" out))
        ((char= ch #\\) (write-string "\\\\" out))
        (t (write-char ch out)))))
  (write-char #\' out))

(defun %extra-pg-ts-table->string (table)
  (let ((keys nil))
    (maphash (lambda (k v)
               (declare (ignore v))
               (push k keys))
             table)
    (when (null keys)
      (return-from %extra-pg-ts-table->string ""))
    (setq keys (sort keys #'string<))
    (with-output-to-string (out)
      (let ((first-lex t))
        (dolist (k keys)
          (unless first-lex (write-char #\Space out))
          (setq first-lex nil)
          (%extra-pg-ts-write-lexeme k out)
          (write-char #\: out)
          (let ((positions (sort (copy-list (gethash k table)) #'<))
                (prev nil)
                (first-pos t))
            (dolist (p positions)
              (unless (eql p prev)
                (unless first-pos (write-char #\, out))
                (setq first-pos nil)
                (format out "~D" p)
                (setq prev p)))))))))

(defun %extra-pg-ts-flag-bit (flag-str)
  (cond
    ((string= flag-str "all") #x0f)
    ((string= flag-str "key") #x01)
    ((string= flag-str "string") #x02)
    ((string= flag-str "numeric") #x04)
    ((string= flag-str "boolean") #x08)
    (t (error 'sql-runtime-error :code "22023"
              :message (format nil "wrong flag in flag array: ~S" flag-str)))))

(defun %extra-pg-ts-parse-flags (node)
  (case (jnode-kind node)
    (:object
     (error 'sql-runtime-error :code "22023"
            :message "wrong flag type, only arrays and scalars are allowed"))
    (:string
     (%extra-pg-ts-flag-bit (jnode-val node)))
    (:array
     (let ((mask 0))
       (dolist (el (jnode-items node) mask)
         (unless (eq (jnode-kind el) :string)
           (error 'sql-runtime-error :code "22023"
                  :message "flag array element is not a string"))
         (setq mask (logior mask (%extra-pg-ts-flag-bit (jnode-val el)))))))
    (t
     (error 'sql-runtime-error :code "22023"
            :message "flag array element is not a string"))))

(defun %extra-pg-ts-walk-jnode (node flags cfg pos-box table)
  (case (jnode-kind node)
    (:object
     (dolist (kv (jnode-items node))
       (when (logtest flags #x01)
         (%extra-pg-ts-tokenize-item (car kv) cfg pos-box table))
       (%extra-pg-ts-walk-jnode (cdr kv) flags cfg pos-box table)))
    (:array
     (dolist (el (jnode-items node))
       (%extra-pg-ts-walk-jnode el flags cfg pos-box table)))
    (:string
     (when (logtest flags #x02)
       (%extra-pg-ts-tokenize-item (jnode-val node) cfg pos-box table)))
    (:int
     (when (logtest flags #x04)
       (%extra-pg-ts-tokenize-item (format nil "~D" (jnode-val node)) cfg pos-box table)))
    (:pg-num
     (when (logtest flags #x04)
       (%extra-pg-ts-tokenize-item (%pg-jsonb-format-num (jnode-val node)) cfg pos-box table)))
    (:raw-num
     (when (logtest flags #x04)
       (%extra-pg-ts-tokenize-item (jnode-val node) cfg pos-box table)))
    (:real
     (when (logtest flags #x04)
       (%extra-pg-ts-tokenize-item (format-sql-float (jnode-val node)) cfg pos-box table)))
    (:true
     (when (logtest flags #x08)
       (%extra-pg-ts-tokenize-item "true" cfg pos-box table)))
    (:false
     (when (logtest flags #x08)
       (%extra-pg-ts-tokenize-item "false" cfg pos-box table)))
    (:null nil)))

(defun %extra-pg-to-tsvector (args)
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (error 'sql-runtime-error :code "42883"
             :message "function to_tsvector does not exist for given argument count"))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-to-tsvector +sql-null+))
    (let* ((cfg (if (= n 2) (%extra-pg-ts-resolve-config (first args)) :english))
           (doc (sql-to-text (if (= n 2) (second args) (first args))))
           (trimmed (%extra-pg-ts-trim-ws doc))
           (tlen (length trimmed))
           (table (make-hash-table :test #'equal))
           (pos-box (list 1)))
      (cond
        ((string= trimmed "null") "")
        ((and (> tlen 0)
              (let ((c (char trimmed 0)))
                (or (char= c #\{) (char= c #\[) (char= c #\"))))
         (let ((jnode (handler-case (json-parse-document trimmed)
                        (error () nil))))
           (if jnode
               (progn
                 (%extra-pg-ts-walk-jnode jnode #x02 cfg pos-box table)
                 (%extra-pg-ts-table->string table))
               (progn
                 (%extra-pg-ts-tokenize-item doc cfg pos-box table)
                 (%extra-pg-ts-table->string table)))))
        (t
         (%extra-pg-ts-tokenize-item doc cfg pos-box table)
         (%extra-pg-ts-table->string table))))))

(defun %extra-pg-json-to-tsvector (name args jsonb-p)
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function ~A does not exist for given argument count" name)))
    (when (builtin-null-arg-p args)
      (return-from %extra-pg-json-to-tsvector +sql-null+))
    (let* ((cfg (if (= n 3) (%extra-pg-ts-resolve-config (first args)) :english))
           (doc-raw (sql-to-text (if (= n 3) (second args) (first args))))
           (filter-raw (sql-to-text (if (= n 3) (third args) (second args))))
           (doc-node (if jsonb-p
                         (%pg-jsonb-parse doc-raw name)
                         (json-parse-document doc-raw)))
           (filter-node (if jsonb-p
                            (%pg-jsonb-parse filter-raw name)
                            (json-parse-document filter-raw)))
           (flags (%extra-pg-ts-parse-flags filter-node))
           (table (make-hash-table :test #'equal))
           (pos-box (list 1)))
      (%extra-pg-ts-walk-jnode doc-node flags cfg pos-box table)
      (%extra-pg-ts-table->string table))))

(defun %extra-pg-ts-parse-vector-lexemes (tsv)
  (let ((len (length tsv))
        (i 0)
        (lexemes nil))
    (loop while (< i len) do
      (loop while (and (< i len) (member (char tsv i) '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (when (< i len)
        (let ((lex
               (if (char= (char tsv i) #\')
                   (progn
                     (incf i)
                     (with-output-to-string (out)
                       (loop while (< i len) do
                         (let ((ch (char tsv i)))
                           (cond
                             ((and (char= ch #\\) (< (1+ i) len))
                              (write-char (char tsv (1+ i)) out)
                              (incf i 2))
                             ((char= ch #\')
                              (if (and (< (1+ i) len) (char= (char tsv (1+ i)) #\'))
                                  (progn (write-char #\' out) (incf i 2))
                                  (progn (incf i) (return))))
                             (t (write-char ch out) (incf i)))))))
                   (let ((start i))
                     (loop while (and (< i len)
                                      (not (char= (char tsv i) #\:))
                                      (not (member (char tsv i) '(#\Space #\Tab #\Newline #\Return))))
                           do (incf i))
                     (subseq tsv start i)))))
          (when (and (< i len) (char= (char tsv i) #\:))
            (loop while (and (< i len)
                             (not (member (char tsv i) '(#\Space #\Tab #\Newline #\Return))))
                  do (incf i)))
          (push lex lexemes))))
    (nreverse lexemes)))

(defun %extra-pg-tsvector-to-array (args)
  (require-exact-args "tsvector_to_array" args 1)
  (let ((v (first args)))
    (when (sql-null-p v)
      (return-from %extra-pg-tsvector-to-array +sql-null+))
    (let ((lexemes (%extra-pg-ts-parse-vector-lexemes (sql-to-text v))))
      (with-output-to-string (out)
        (write-char #\{ out)
        (let ((firstp t))
          (dolist (lex lexemes)
            (unless firstp (write-char #\, out))
            (setq firstp nil)
            (write-string (%extra-pg-format-array-elem lex) out)))
        (write-char #\} out)))))

(defun %extra-pg-ts-strip (args)
  (require-exact-args "strip" args 1)
  (let ((v (first args)))
    (when (sql-null-p v)
      (return-from %extra-pg-ts-strip +sql-null+))
    (let ((lexemes (%extra-pg-ts-parse-vector-lexemes (sql-to-text v))))
      (with-output-to-string (out)
        (let ((firstp t))
          (dolist (lex lexemes)
            (unless firstp (write-char #\Space out))
            (setq firstp nil)
            (%extra-pg-ts-write-lexeme lex out)))))))

(defun extra-scalar-func (name args)
  "Handle extended SQLite 3.53.1 scalar functions. Returns (values VALUE T) when
handled, (values NIL NIL) otherwise."
  (cond
    ;; Trig & hyperbolic
    ((string= name "sin")   (values (%extra-math-1 name args #'sin) t))
    ((string= name "cos")   (values (%extra-math-1 name args #'cos) t))
    ((string= name "tan")   (values (%extra-math-1 name args #'tan) t))
    ((string= name "asin")  (values (%extra-math-1 name args #'asin) t))
    ((string= name "acos")  (values (%extra-math-1 name args #'acos) t))
    ((string= name "atan")  (values (%extra-math-1 name args #'atan) t))
    ((string= name "atan2") (values (%extra-math-2 name args #'atan) t))
    ((or (string= name "sinh") (string= name "cosh") (string= name "tanh")
         (string= name "asinh") (string= name "acosh") (string= name "atanh"))
     (values (if (postgres-dialect-p)
                 (%extra-pg-hyperbolic name args)
                 (%extra-math-1 name args
                                (cond ((string= name "sinh") #'sinh)
                                      ((string= name "cosh") #'cosh)
                                      ((string= name "tanh") #'tanh)
                                      ((string= name "asinh") #'asinh)
                                      ((string= name "acosh") #'acosh)
                                      (t #'atanh))))
             t))
    ;; Exp / log / pow / constants / rounding
    ((string= name "exp")
     (values (if (postgres-dialect-p)
                 (%extra-pg-exp args)
                 (%extra-math-1 name args #'exp))
             t))
    ((string= name "ln")
     (values (if (postgres-dialect-p)
                 (%extra-pg-ln args)
                 (%extra-math-1 name args (lambda (x) (if (<= x 0.0d0) (error "domain") (log x)))))
             t))
    ((string= name "log2")
     (values (%extra-math-1 name args (lambda (x) (if (<= x 0.0d0) (error "domain") (log x 2.0d0)))) t))
    ((string= name "log10")
     (values (%extra-math-1 name args (lambda (x) (if (<= x 0.0d0) (error "domain") (log x 10.0d0)))) t))
    ((string= name "log")
     (cond
       ((= (length args) 1)
        (values (%extra-math-1 name args (lambda (x) (if (<= x 0.0d0) (error "domain") (log x 10.0d0)))) t))
       ((= (length args) 2)
        (values (%extra-math-2 name args
                               (lambda (b x)
                                 (if (or (<= b 0.0d0) (= b 1.0d0) (<= x 0.0d0))
                                     (error "domain")
                                     (/ (log x) (log b)))))
                t))
       (t (wrong-arg-count name))))
    ((or (string= name "pow") (string= name "power"))
     (values (if (postgres-dialect-p)
                 (%extra-pg-power args)
                 (pg-maybe-int (%extra-math-2 name args #'expt)))
             t))
    ((string= name "pi")
     (require-exact-args name args 0)
     (values (float pi 1.0d0) t))
    ((string= name "degrees")
     (values (%extra-math-1 name args (lambda (x) (* x (/ 180.0d0 (float pi 1.0d0))))) t))
    ((string= name "radians")
     (values (%extra-math-1 name args (lambda (x) (* x (/ (float pi 1.0d0) 180.0d0)))) t))
    ((string= name "trunc")
     (values (%extra-trunc args) t))
    ((string= name "div")
     (values (%extra-div args) t))
    ;; String / blob helpers
    ;; Note: SUBSTRING(s FROM a [FOR b]) is rewritten by parser.lisp to "substr"
    ;; and dispatched in operators.lisp (deferred to Wave 23); comma-form
    ;; substring(s, a[, b]) reaches here.
    ((string= name "substring")
     (if (postgres-dialect-p)
         (values (%extra-pg-substring args) t)
         (values (scalar-func "substr" args) t)))
    ((string= name "concat")
     (values (%extra-concat args) t))
    ((string= name "concat_ws")
     (values (%extra-concat-ws args) t))
    ;; PostgreSQL scalar string & time helpers
    ((string= name "now")
     (require-exact-args name args 0)
     (values (%extra-now-iso8601) t))
    ((string= name "btrim")
     (values (%extra-btrim args) t))
    ((string= name "lpad")
     (values (%extra-pad name args t) t))
    ((string= name "rpad")
     (values (%extra-pad name args nil) t))
    ((string= name "left")
     (values (%extra-left args) t))
    ((string= name "right")
     (values (%extra-right args) t))
    ((string= name "split_part")
     (values (%extra-split-part args) t))
    ((string= name "repeat")
     (values (%extra-repeat args) t))
    ((string= name "reverse")
     (values (%extra-reverse args) t))
    ((string= name "octet_length")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (values (cond ((sql-null-p v) +sql-null+)
                     ((sql-blob-p v) (length v))
                     (t (asql.util::utf8-byte-length (sql-to-text v))))
               t)))
    ((string= name "quote")
     (require-exact-args name args 1)
     (values (%extra-quote (first args)) t))
    ((string= name "unhex")
     (values (%extra-unhex args) t))
    ;; Planner hint pass-throughs
    ((or (string= name "likely") (string= name "unlikely"))
     (require-exact-args name args 1)
     (values (first args) t))
    ((string= name "likelihood")
     (require-exact-args name args 2)
     (let ((p (math-coerced-number (second args))))
       (when (or (null p) (< p 0.0d0) (> p 1.0d0))
         (error 'sql-runtime-error :code "22003"
                :message "second argument to likelihood() must be a constant between 0.0 and 1.0"))
       (values (first args) t)))
    ;; PRNG & version metadata
    ((string= name "random")
     (require-exact-args name args 0)
     (values (%extra-random-i64) t))
    ((string= name "randomblob")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (if (sql-null-p v)
           (values +sql-null+ t)
           (let ((n (max 1 (truncate (sql-to-number v)))))
             (when (> n 16777216)
               (error 'sql-runtime-error :code "54000"
                      :message "string or blob too big"))
             (let ((out (make-octet-vec n)))
               (dotimes (i n (values out t))
                 (setf (aref out i) (random 256))))))))
    ((string= name "sqlite_version")
     (require-exact-args name args 0)
     (values "3.53.1" t))
    ((string= name "sqlite_source_id")
     (require-exact-args name args 0)
     (values "arterial-sql (sqlite 3.53.1 compat)" t))
    ;; Tier-B misc functions
    ((string= name "load_extension")
     (values (%extra-load-extension args) t))
    ((string= name "sqlite_log")
     (values (%extra-sqlite-log args) t))
    ((string= name "subtype")
     (require-exact-args name args 1)
     (values 0 t))
    ((string= name "unistr")
     (values (if (postgres-dialect-p)
                 (%extra-pg-unistr args)
                 (%extra-unistr args))
             t))
    ((string= name "unistr_quote")
     (values (%extra-unistr-quote args) t))
    ;; PostgreSQL 17.12 scalar helpers (PG dialect only)
    ((and (postgres-dialect-p) (string= name "cbrt"))
     (values (%extra-pg-cbrt args) t))
    ((and (postgres-dialect-p)
          (or (string= name "sind") (string= name "cosd")
              (string= name "tand") (string= name "cotd")
              (string= name "asind") (string= name "acosd")
              (string= name "atand")))
     (values (%extra-pg-deg-trig name args) t))
    ((and (postgres-dialect-p) (string= name "atan2d"))
     (values (%extra-pg-atan2d args) t))
    ((and (postgres-dialect-p) (string= name "erf"))
     (values (%extra-pg-erf args nil) t))
    ((and (postgres-dialect-p) (string= name "erfc"))
     (values (%extra-pg-erf args t) t))
    ((and (postgres-dialect-p) (string= name "float8send"))
     (values (%extra-pg-float8send args) t))
    ((and (postgres-dialect-p) (string= name "factorial"))
     (values (%extra-pg-factorial args) t))
    ((and (postgres-dialect-p) (string= name "gcd"))
     (values (%extra-pg-gcd-lcm name args nil) t))
    ((and (postgres-dialect-p) (string= name "lcm"))
     (values (%extra-pg-gcd-lcm name args t) t))
    ((and (postgres-dialect-p) (string= name "quote_literal"))
     (require-exact-args name args 1)
     (let ((v (first args)))
       (values (if (sql-null-p v) +sql-null+ (%extra-pg-quote-literal v)) t)))
    ((and (postgres-dialect-p) (string= name "quote_nullable"))
     (require-exact-args name args 1)
     (let ((v (first args)))
       (values (if (sql-null-p v) "NULL" (%extra-pg-quote-literal v)) t)))
    ((and (postgres-dialect-p) (string= name "to_hex"))
     (values (%extra-pg-to-base name args 16) t))
    ((and (postgres-dialect-p) (string= name "to_bin"))
     (values (%extra-pg-to-base name args 2) t))
    ((and (postgres-dialect-p) (string= name "to_oct"))
     (values (%extra-pg-to-base name args 8) t))
    ((and (postgres-dialect-p) (string= name "encode"))
     (values (%extra-pg-encode args) t))
    ((and (postgres-dialect-p) (string= name "decode"))
     (values (%extra-pg-decode args) t))
    ((and (postgres-dialect-p) (string= name "chr"))
     (values (%extra-pg-chr args) t))
    ((and (postgres-dialect-p) (string= name "ascii"))
     (values (%extra-pg-ascii args) t))
    ((and (postgres-dialect-p) (string= name "strpos"))
     (values (%extra-pg-strpos args) t))
    ((and (postgres-dialect-p) (string= name "translate"))
     (values (%extra-pg-translate args) t))
    ((and (postgres-dialect-p) (string= name "initcap"))
     (values (%extra-pg-initcap args) t))
    ((and (postgres-dialect-p) (string= name "get_bit"))
     (values (%extra-pg-get-bit args) t))
    ((and (postgres-dialect-p) (string= name "set_bit"))
     (values (%extra-pg-set-bit args) t))
    ((and (postgres-dialect-p) (string= name "get_byte"))
     (values (%extra-pg-get-byte args) t))
    ((and (postgres-dialect-p) (string= name "set_byte"))
     (values (%extra-pg-set-byte args) t))
    ((and (postgres-dialect-p) (string= name "bit_count"))
     (values (%extra-pg-bit-count args) t))
    ((and (postgres-dialect-p)
          (or (string= name "sha224") (string= name "sha256")
              (string= name "sha384") (string= name "sha512")))
     (values (%extra-pg-sha2 name args) t))
    ((and (postgres-dialect-p) (string= name "pg_input_is_valid"))
     (values (%extra-pg-input-is-valid args) t))
    ((and (postgres-dialect-p) (string= name "regexp_like"))
     (values (%extra-pg-regexp-like args) t))
    ((and (postgres-dialect-p) (string= name "regexp_count"))
     (values (%extra-pg-regexp-count args) t))
    ((and (postgres-dialect-p) (string= name "regexp_instr"))
     (values (%extra-pg-regexp-instr args) t))
    ((and (postgres-dialect-p) (string= name "regexp_substr"))
     (values (%extra-pg-regexp-substr args) t))
    ((and (postgres-dialect-p) (string= name "regexp_replace"))
     (values (%extra-pg-regexp-replace args) t))
    ((and (postgres-dialect-p) (string= name "regexp_split_to_array"))
     (values (%extra-pg-regexp-split-to-array args) t))
    ((and (postgres-dialect-p) (string= name "json_build_object"))
     (values (%fn-json-build-object-pg args) t))
    ((and (postgres-dialect-p) (string= name "json_build_array"))
     (values (%fn-json-build-array-pg args) t))
    ((and (postgres-dialect-p) (string= name "json_strip_nulls"))
     (values (%fn-json-strip-nulls-pg args) t))
    ((and (postgres-dialect-p) (string= name "json_extract_path"))
     (values (%fn-json-extract-path-pg args nil) t))
    ((and (postgres-dialect-p) (string= name "json_extract_path_text"))
     (values (%fn-json-extract-path-pg args t) t))
    ((and (postgres-dialect-p) (string= name "json_typeof"))
     (values (%fn-json-typeof-pg args) t))
    ((and (postgres-dialect-p) (string= name "to_json"))
     (values (%fn-to-json-pg args) t))
    ((and (postgres-dialect-p) (string= name "array_to_json"))
     (values (%fn-array-to-json-pg args) t))
    ((and (postgres-dialect-p) (string= name "to_tsvector"))
     (values (%extra-pg-to-tsvector args) t))
    ((and (postgres-dialect-p) (string= name "json_to_tsvector"))
     (values (%extra-pg-json-to-tsvector name args nil) t))
    ((and (postgres-dialect-p) (string= name "jsonb_to_tsvector"))
     (values (%extra-pg-json-to-tsvector name args t) t))
    ((and (postgres-dialect-p) (string= name "tsvector_to_array"))
     (values (%extra-pg-tsvector-to-array args) t))
    ((and (postgres-dialect-p) (string= name "strip"))
     (values (%extra-pg-ts-strip args) t))
    (t (values nil nil))))
