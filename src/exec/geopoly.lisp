(in-package #:asql.exec)

;;;; ===========================================================================
;;;; Geopoly extension functions and virtual table helper (tierb-geopoly)
;;;; ===========================================================================
;;;
;;; Implements all 13 SQLite 3.53.1 Geopoly functions plus the
;;; CREATE VIRTUAL TABLE ... USING geopoly(...) catalog helper:
;;;   geopoly_area, geopoly_bbox, geopoly_blob, geopoly_ccw,
;;;   geopoly_contains_point, geopoly_debug, geopoly_group_bbox,
;;;   geopoly_json, geopoly_overlap, geopoly_regular, geopoly_svg,
;;;   geopoly_within, geopoly_xform, exec-create-geopoly-table.
;;;
;;; Binary blob format (verified empirically against SQLite 3.53.1):
;;;   byte 0     : endianness flag (1 = little-endian, 0 = big-endian)
;;;   bytes 1..3 : 24-bit big-endian vertex count N (N >= 3, closing vertex omitted)
;;;   bytes 4..  : N pairs of IEEE-754 binary32 (x, y) coordinates (total 4 + 8*N bytes)
;;; Output blobs always use header byte 1 (little-endian).
;;;
;;; All JSON and numeric parsing is hand-written with zero READ-FROM-STRING.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(geopoly-module-p
            geopoly-scalar-func
            geopoly-agg-group-bbox
            exec-create-geopoly-table)
          '#:asql.exec))

;;;; ---------------------------------------------------------------------------
;;;; Polygon representation
;;;; ---------------------------------------------------------------------------

(defstruct gpoly
  (n 0)       ; number of unique vertices (closing duplicate omitted), >= 3
  xs          ; simple-vector of N double-floats (rounded to IEEE-754 float32)
  ys)         ; simple-vector of N double-floats (rounded to IEEE-754 float32)

;;;; ---------------------------------------------------------------------------
;;;; IEEE-754 binary32 <-> double-float conversion (pure bit ops)
;;;; ---------------------------------------------------------------------------

(defun %geo-double-to-f32-bits (x)
  "Convert double-float X to IEEE-754 binary32 bits (round-to-nearest-even)."
  (let* ((d (float x 1.0d0))
         (dbits (double-to-u64-bits d))
         (sign (ash (logand dbits #x8000000000000000) -32))
         (exp64 (logand (ash dbits -52) #x7ff))
         (frac64 (logand dbits #xfffffffffffff)))
    (cond
      ;; Inf or NaN
      ((= exp64 #x7ff)
       (if (= frac64 0)
           (logior sign #x7f800000)
           (logior sign #x7fc00000)))
      (t
       (let ((exp32 (- exp64 896)))
         (cond
           ;; Overflow -> Inf
           ((>= exp32 255)
            (logior sign #x7f800000))
           ;; Subnormal or zero
           ((<= exp32 0)
            (if (< exp32 -24)
                sign
                (let* ((mant (logior #x10000000000000 frac64))
                       (shift (- 30 exp32))
                       (q (ash mant (- shift)))
                       (mask (1- (ash 1 shift)))
                       (rem (logand mant mask))
                       (half (ash 1 (1- shift))))
                  (when (or (> rem half) (and (= rem half) (oddp q)))
                    (incf q))
                  (logior sign q))))
           ;; Normal float32
           (t
            (let* ((q (ash frac64 -29))
                   (rem (logand frac64 #x1fffffff))
                   (half #x10000000))
              (when (or (> rem half) (and (= rem half) (oddp q)))
                (incf q))
              (when (>= q #x800000)
                (setq q 0)
                (incf exp32)
                (when (>= exp32 255)
                  (return-from %geo-double-to-f32-bits
                    (logior sign #x7f800000))))
              (logior sign (ash exp32 23) q)))))))))

(defun %geo-f32-bits-to-double (bits)
  "Convert 32-bit IEEE-754 binary32 pattern BITS to double-float."
  (let* ((u (logand bits #xffffffff))
         (sign (ash (logand u #x80000000) 32))
         (exp32 (logand (ash u -23) #xff))
         (frac32 (logand u #x7fffff)))
    (cond
      ((= exp32 0)
       (if (= frac32 0)
           (u64-bits-to-double sign)
           (let ((m frac32)
                 (e 1))
             (do () ((not (zerop (logand m #x800000))))
               (setq m (ash m 1))
               (decf e))
             (setq m (logand m #x7fffff))
             (let ((exp64 (+ e 896)))
               (u64-bits-to-double
                (logior sign (ash exp64 52) (ash m 29)))))))
      ((= exp32 #xff)
       (if (= frac32 0)
           (u64-bits-to-double (logior sign #x7ff0000000000000))
           (u64-bits-to-double (logior sign #x7ff8000000000000 (ash frac32 29)))))
      (t
       (let ((exp64 (+ exp32 896)))
         (u64-bits-to-double
          (logior sign (ash exp64 52) (ash frac32 29))))))))

(defun %geo-round-f32 (x)
  "Round double-float X to IEEE-754 single precision, returned as double-float.
Returns NIL if X overflows float32 or is non-finite (avoids constructing Inf/NaN)."
  (unless (%geo-finite-p x)
    (return-from %geo-round-f32 nil))
  (let ((bits (%geo-double-to-f32-bits x)))
    (if (= #xff (logand (ash bits -23) #xff))
        nil
        (%geo-f32-bits-to-double bits))))

(defun %geo-clean-zero (x)
  "Normalize -0.0d0 to +0.0d0."
  (if (= x 0.0d0) 0.0d0 x))

(defun %geo-finite-p (x)
  "True when X is a finite float (neither NaN nor infinity)."
  (and (floatp x) (finite-double-p x)))

;;;; ---------------------------------------------------------------------------
;;;; Blob encode / decode
;;;; ---------------------------------------------------------------------------

(defun %geo-encode-blob (poly)
  "Encode GPOLY as a little-endian (header byte 1) SQLite Geopoly blob."
  (let* ((n (gpoly-n poly))
         (xs (gpoly-xs poly))
         (ys (gpoly-ys poly))
         (out (make-octet-vec (+ 4 (* 8 n)))))
    (setf (aref out 0) 1
          (aref out 1) (logand (ash n -16) #xff)
          (aref out 2) (logand (ash n -8) #xff)
          (aref out 3) (logand n #xff))
    (dotimes (i n out)
      (let ((off (+ 4 (* i 8))))
        (u32le-set out off (%geo-double-to-f32-bits (aref xs i)))
        (u32le-set out (+ off 4) (%geo-double-to-f32-bits (aref ys i)))))))

(defun %geo-decode-blob (blob)
  "Decode a SQLite Geopoly blob (endian flag 0=BE or 1=LE). Returns GPOLY or NIL."
  (let ((blen (length blob)))
    (when (< blen 28)
      (return-from %geo-decode-blob nil))
    (let ((hdr (aref blob 0)))
      (unless (or (= hdr 0) (= hdr 1))
        (return-from %geo-decode-blob nil))
      (let ((n (logior (ash (aref blob 1) 16)
                       (ash (aref blob 2) 8)
                       (aref blob 3))))
        (when (or (< n 3) (/= blen (+ 4 (* 8 n))))
          (return-from %geo-decode-blob nil))
        (let ((xs (make-array n))
              (ys (make-array n))
              (lep (= hdr 1)))
          (dotimes (i n (make-gpoly :n n :xs xs :ys ys))
            (let* ((off (+ 4 (* i 8)))
                   (bx (if lep (u32le-ref blob off) (u32be-ref blob off)))
                   (by (if lep (u32le-ref blob (+ off 4)) (u32be-ref blob (+ off 4)))))
              (when (or (= #xff (logand (ash bx -23) #xff))
                        (= #xff (logand (ash by -23) #xff)))
                (return-from %geo-decode-blob nil))
              (setf (aref xs i) (%geo-clean-zero (%geo-f32-bits-to-double bx))
                    (aref ys i) (%geo-clean-zero (%geo-f32-bits-to-double by))))))))))

;;;; ---------------------------------------------------------------------------
;;;; Pure-CL safe JSON number and polygon parser (no READ-FROM-STRING)
;;;; ---------------------------------------------------------------------------

(defun %geo-ws-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)
      (char= ch #\Newline) (char= ch #\Return)))

(defun %geo-skip-ws (s pos len)
  (do () ((or (>= pos len) (not (%geo-ws-p (char s pos)))) pos)
    (incf pos)))

(defconstant +geo-max-double+ 1.7976931348623157d308)

(defun %geo-scale-pow10 (val exp10)
  "Multiply double-float VAL by 10^EXP10 safely without intermediate overflow.
Returns NIL on overflow."
  (handler-case
      (let ((v (float val 1.0d0))
            (e exp10))
        (cond
          ((= v 0.0d0) 0.0d0)
          ((> e 308) nil)
          ((< e -340) 0.0d0)
          ((>= e 0)
           (let ((av (abs v)))
             (do () ((< e 16))
               (when (> av (/ +geo-max-double+ 1.0d16))
                 (return-from %geo-scale-pow10 nil))
               (setq v (* v 1.0d16)
                     av (* av 1.0d16))
               (decf e 16))
             (when (> e 0)
               (let ((f (float (expt 10 e) 1.0d0)))
                 (when (> av (/ +geo-max-double+ f))
                   (return-from %geo-scale-pow10 nil))
                 (setq v (* v f))))
             (if (%geo-finite-p v) v nil)))
          (t
           (let ((pe (- e)))
             (do () ((< pe 16))
               (setq v (/ v 1.0d16))
               (decf pe 16))
             (when (> pe 0)
               (setq v (/ v (float (expt 10 pe) 1.0d0))))
             (if (%geo-finite-p v) v nil)))))
    (error () nil)))

(defun %geo-parse-json-number (s pos len)
  "Parse a strict RFC 8259 JSON number at S[POS..LEN).
Returns (values DOUBLE NEXT-POS) or (values NIL POS) on failure."
  (let ((i pos)
        (neg nil)
        (mant 0)
        (sig 0)
        (exp10 0))
    (when (and (< i len) (char= (char s i) #\-))
      (setq neg t)
      (incf i))
    (when (>= i len)
      (return-from %geo-parse-json-number (values nil pos)))
    ;; Integer part (no leading zeros like 01)
    (let ((c0 (char s i)))
      (cond
        ((char= c0 #\0)
         (incf i))
        ((and (>= (char-code c0) 49) (<= (char-code c0) 57))
         (do () ((or (>= i len) (null (digit-char-p (char s i)))))
           (let ((d (digit-char-p (char s i))))
             (if (< sig 18)
                 (progn
                   (setq mant (+ (* mant 10) d))
                   (incf sig))
                 (incf exp10)))
           (incf i)))
        (t (return-from %geo-parse-json-number (values nil pos)))))
    ;; Optional fraction part
    (when (and (< i len) (char= (char s i) #\.))
      (incf i)
      (let ((fstart i))
        (do () ((or (>= i len) (null (digit-char-p (char s i)))))
          (let ((d (digit-char-p (char s i))))
            (cond
              ((and (= mant 0) (= d 0))
               (decf exp10))
              ((< sig 18)
               (setq mant (+ (* mant 10) d))
               (incf sig)
               (decf exp10))))
          (incf i))
        (when (= i fstart)
          (return-from %geo-parse-json-number (values nil pos)))))
    ;; Optional exponent part
    (when (and (< i len) (let ((c (char s i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (let ((eneg nil)
            (eval 0)
            (estart 0))
        (when (and (< i len) (let ((c (char s i))) (or (char= c #\+) (char= c #\-))))
          (setq eneg (char= (char s i) #\-))
          (incf i))
        (setq estart i)
        (do () ((or (>= i len) (null (digit-char-p (char s i)))))
          (when (< eval 1000000)
            (setq eval (+ (* eval 10) (digit-char-p (char s i)))))
          (incf i))
        (when (= i estart)
          (return-from %geo-parse-json-number (values nil pos)))
        (if eneg
            (decf exp10 eval)
            (incf exp10 eval))))
    (handler-case
        (let* ((abs-v (if (= mant 0)
                          0.0d0
                          (%geo-scale-pow10 (float mant 1.0d0) exp10)))
               (signed-v (and abs-v (if neg (- abs-v) abs-v))))
          (if (and signed-v (%geo-finite-p signed-v))
              (values (%geo-clean-zero signed-v) i)
              (values nil pos)))
      (error () (values nil pos)))))

(defun %geo-parse-json-poly (s)
  "Parse a GeoJSON polygon ring string [[x0,y0],...,[x0,y0]] into GPOLY or NIL."
  (let* ((len (length s))
         (i (%geo-skip-ws s 0 len))
         (pts nil))
    (unless (and (< i len) (char= (char s i) #\[))
      (return-from %geo-parse-json-poly nil))
    (setq i (%geo-skip-ws s (1+ i) len))
    (when (or (>= i len) (char= (char s i) #\]))
      (return-from %geo-parse-json-poly nil))
    ;; Parse vertices
    (do () (nil)
      (setq i (%geo-skip-ws s i len))
      (unless (and (< i len) (char= (char s i) #\[))
        (return-from %geo-parse-json-poly nil))
      (setq i (%geo-skip-ws s (1+ i) len))
      (multiple-value-bind (x i1) (%geo-parse-json-number s i len)
        (unless x (return-from %geo-parse-json-poly nil))
        (setq i (%geo-skip-ws s i1 len))
        (unless (and (< i len) (char= (char s i) #\,))
          (return-from %geo-parse-json-poly nil))
        (setq i (%geo-skip-ws s (1+ i) len))
        (multiple-value-bind (y i2) (%geo-parse-json-number s i len)
          (unless y (return-from %geo-parse-json-poly nil))
          (setq i (%geo-skip-ws s i2 len))
          ;; SQLite requires any extra vertex elements [x, y, z, ...] to be numeric
          (do () ((or (>= i len) (not (char= (char s i) #\,))))
            (setq i (%geo-skip-ws s (1+ i) len))
            (multiple-value-bind (extra nxt) (%geo-parse-json-number s i len)
              (unless extra (return-from %geo-parse-json-poly nil))
              (setq i (%geo-skip-ws s nxt len))))
          (unless (and (< i len) (char= (char s i) #\]))
            (return-from %geo-parse-json-poly nil))
          (incf i)
          (let ((fx (%geo-round-f32 x))
                (fy (%geo-round-f32 y)))
            (unless (and (%geo-finite-p fx) (%geo-finite-p fy))
              (return-from %geo-parse-json-poly nil))
            (push (cons (%geo-clean-zero fx) (%geo-clean-zero fy)) pts))))
      (setq i (%geo-skip-ws s i len))
      (when (>= i len) (return-from %geo-parse-json-poly nil))
      (cond
        ((char= (char s i) #\,)
         (setq i (%geo-skip-ws s (1+ i) len))
         (when (and (< i len) (char= (char s i) #\]))
           (incf i)
           (return)))
        ((char= (char s i) #\])
         (incf i)
         (return))
        (t (return-from %geo-parse-json-poly nil))))
    ;; Reject trailing garbage
    (setq i (%geo-skip-ws s i len))
    (unless (= i len)
      (return-from %geo-parse-json-poly nil))
    ;; Validate closed ring and minimum 4 entries (3 unique edges)
    (let* ((ordered (nreverse pts))
           (total (length ordered)))
      (when (< total 4)
        (return-from %geo-parse-json-poly nil))
      (let* ((first-pt (first ordered))
             (last-pt (car (last ordered))))
        (unless (and (= (car first-pt) (car last-pt))
                     (= (cdr first-pt) (cdr last-pt)))
          (return-from %geo-parse-json-poly nil))
        (let* ((n (1- total))
               (xs (make-array n))
               (ys (make-array n))
               (cur ordered))
          (dotimes (k n (make-gpoly :n n :xs xs :ys ys))
            (setf (aref xs k) (car (car cur))
                  (aref ys k) (cdr (car cur)))
            (setq cur (cdr cur))))))))

(defun %geo-parse-poly (v)
  "Parse a SQL value (Geopoly BLOB or GeoJSON TEXT) into GPOLY, or NIL."
  (cond
    ((sql-null-p v) nil)
    ((sql-blob-p v) (%geo-decode-blob v))
    ((stringp v) (%geo-parse-json-poly v))
    (t nil)))

(defun %geo-arg-double (v)
  "SQLite sqlite3_value_double semantics: NULL/non-numeric -> 0.0d0."
  (cond
    ((sql-null-p v) 0.0d0)
    ((integerp v) (float v 1.0d0))
    ((floatp v) (if (%geo-finite-p v) v 0.0d0))
    ((stringp v)
     (let ((n (parse-numeric-prefix v)))
       (if (floatp n)
           (if (%geo-finite-p n) n 0.0d0)
           (float n 1.0d0))))
    (t 0.0d0)))

(defun %geo-arg-int (v)
  "SQLite sqlite3_value_int semantics."
  (cond
    ((sql-null-p v) 0)
    ((integerp v) v)
    ((floatp v) (if (%geo-finite-p v) (truncate v) 0))
    ((stringp v) (sql-to-integer v))
    (t 0)))

;;;; ---------------------------------------------------------------------------
;;;; Number formatting matching SQLite %!.6g (JSON) and %.6g (SVG)
;;;; ---------------------------------------------------------------------------

(defun %geo-trim-trailing-zeros (s)
  (let ((end (length s)))
    (do () ((or (<= end 0) (not (char= (char s (1- end)) #\0)))
            (subseq s 0 end))
      (decf end))))

(defun %geo-format-g (x force-dot-p)
  "Format finite double X like C %.6g (or %!.6g when FORCE-DOT-P is true)."
  (let ((cx (%geo-clean-zero (float x 1.0d0))))
    (when (= cx 0.0d0)
      (return-from %geo-format-g (if force-dot-p "0.0" "0")))
    (let* ((neg (< cx 0.0d0))
           (ax (abs cx))
           ;; Base-10 exponent floor(log10(ax))
           (exp10 (floor (log ax 10.0d0))))
      ;; Correct rare floating-point boundary error in log10 (safe for subnormals < 1e-303)
      (if (< exp10 -300)
          (let ((ax2 (%geo-scale-pow10 ax 150))
                (p2 (%geo-scale-pow10 1.0d0 (+ exp10 150))))
            (when (and ax2 p2 (>= ax2 (* p2 10.0d0))) (incf exp10))
            (when (and ax2 p2 (< ax2 p2)) (decf exp10)))
          (let ((p (%geo-scale-pow10 1.0d0 exp10)))
            (when (and p (>= ax (* p 10.0d0))) (incf exp10))
            (when (and p (< ax p)) (decf exp10))))
      ;; Scale to [10^5, 10^6) and round to 6 significant digits (two-step for < 1e-303)
      (let* ((shift (- 5 exp10))
             (scaled (cond
                       ((> shift 300)
                        (let ((mid (%geo-scale-pow10 ax 150)))
                          (and mid (%geo-scale-pow10 mid (- shift 150)))))
                       (t (%geo-scale-pow10 ax shift)))))
        (unless (and scaled (%geo-finite-p scaled))
          (return-from %geo-format-g (if force-dot-p "0.0" "0")))
        (let ((rounded (round scaled)))
        (when (>= rounded 1000000)
          (setq rounded 100000)
          (incf exp10))
        (when (< rounded 100000)
          (setq rounded 100000))
        (let* ((digits (format nil "~D" rounded))
               (sign (if neg "-" "")))
          (cond
            ;; Scientific notation when exp10 < -4 or exp10 >= 6
            ((or (< exp10 -4) (>= exp10 6))
             (let* ((frac (%geo-trim-trailing-zeros (subseq digits 1)))
                    (mant (cond
                            ((> (length frac) 0)
                             (concatenate 'string (subseq digits 0 1) "." frac))
                            (force-dot-p
                             (concatenate 'string (subseq digits 0 1) ".0"))
                            (t (subseq digits 0 1))))
                    (esign (if (< exp10 0) "-" "+"))
                    (eabs (abs exp10))
                    (estr (if (< eabs 10)
                              (format nil "0~D" eabs)
                              (format nil "~D" eabs))))
               (concatenate 'string sign mant "e" esign estr)))
            ;; Fixed decimal notation
            (t
             (let ((int-len (1+ exp10)))
               (cond
                 ((>= int-len 6)
                  ;; All digits are left of decimal point
                  (let ((out (concatenate 'string sign digits)))
                    (if force-dot-p
                        (concatenate 'string out ".0")
                        out)))
                 ((> int-len 0)
                  (let* ((ipart (subseq digits 0 int-len))
                         (fpart (%geo-trim-trailing-zeros (subseq digits int-len))))
                    (cond
                      ((> (length fpart) 0)
                       (concatenate 'string sign ipart "." fpart))
                      (force-dot-p
                       (concatenate 'string sign ipart ".0"))
                      (t (concatenate 'string sign ipart)))))
                 (t
                  ;; 0 < ax < 1, exp10 in [-4, -1]
                  (let* ((zcount (- int-len))
                         (zeros (make-string zcount :initial-element #\0))
                         (fpart (%geo-trim-trailing-zeros digits)))
                    (concatenate 'string sign "0." zeros fpart)))))))))))))

;;;; ---------------------------------------------------------------------------
;;;; Basic geometric primitives
;;;; ---------------------------------------------------------------------------

(defun %geo-signed-area (poly)
  "Signed shoelace area (positive = CCW, negative = CW), origin-shifted for accuracy."
  (let* ((n (gpoly-n poly))
         (xs (gpoly-xs poly))
         (ys (gpoly-ys poly))
         (ox (aref xs 0))
         (oy (aref ys 0))
         (sum 0.0d0))
    (dotimes (i n)
      (let* ((j (if (= (1+ i) n) 0 (1+ i)))
             (x1 (- (aref xs i) ox))
             (y1 (- (aref ys i) oy))
             (x2 (- (aref xs j) ox))
             (y2 (- (aref ys j) oy)))
        (incf sum (- (* x1 y2) (* x2 y1)))))
    (%geo-clean-zero (* 0.5d0 sum))))

(defun %geo-bbox-coords (poly)
  "Return (values minx miny maxx maxy) for GPOLY."
  (let* ((n (gpoly-n poly))
         (xs (gpoly-xs poly))
         (ys (gpoly-ys poly))
         (minx (aref xs 0))
         (maxx (aref xs 0))
         (miny (aref ys 0))
         (maxy (aref ys 0)))
    (dotimes (i n (values minx miny maxx maxy))
      (setq minx (min minx (aref xs i))
            maxx (max maxx (aref xs i))
            miny (min miny (aref ys i))
            maxy (max maxy (aref ys i))))))

(defun %geo-make-bbox-poly (minx miny maxx maxy)
  (let ((xs (make-array 4))
        (ys (make-array 4)))
    (setf (aref xs 0) minx (aref ys 0) miny
          (aref xs 1) maxx (aref ys 1) miny
          (aref xs 2) maxx (aref ys 2) maxy
          (aref xs 3) minx (aref ys 3) maxy)
    (make-gpoly :n 4 :xs xs :ys ys)))

(defun %geo-ccw-poly (poly)
  "If signed area < 0, keep vertex 0 and reverse vertices 1..N-1 (SQLite rule)."
  (if (>= (%geo-signed-area poly) 0.0d0)
      poly
      (let* ((n (gpoly-n poly))
             (oxs (gpoly-xs poly))
             (oys (gpoly-ys poly))
             (nxs (make-array n))
             (nys (make-array n)))
        (setf (aref nxs 0) (aref oxs 0)
              (aref nys 0) (aref oys 0))
        (dotimes (k (1- n) (make-gpoly :n n :xs nxs :ys nys))
          (setf (aref nxs (1+ k)) (aref oxs (- n 1 k))
                (aref nys (1+ k)) (aref oys (- n 1 k)))))))

(defun %geo-point-on-seg-p (px py x1 y1 x2 y2)
  "True when point (PX,PY) lies on closed segment [(X1,Y1),(X2,Y2)].
Scale-invariant across arbitrary coordinate magnitudes (no 1.0d0 floor)."
  (let ((scale (max (abs x1) (abs y1) (abs x2) (abs y2) (abs px) (abs py))))
    (when (= scale 0.0d0)
      (return-from %geo-point-on-seg-p t))
    (let* ((eps (* 1.0d-11 scale))
           (minx (- (min x1 x2) eps))
           (maxx (+ (max x1 x2) eps))
           (miny (- (min y1 y2) eps))
           (maxy (+ (max y1 y2) eps)))
      (when (or (< px minx) (> px maxx) (< py miny) (> py maxy))
        (return-from %geo-point-on-seg-p nil))
      (let* ((dx (- x2 x1))
             (dy (- y2 y1))
             (cross (- (* dx (- py y1)) (* dy (- px x1))))
             (elen (+ (abs dx) (abs dy))))
        (if (= elen 0.0d0)
            (and (<= (abs (- px x1)) eps) (<= (abs (- py y1)) eps))
            (<= (abs cross) (* eps elen)))))))

(defun %geo-contains-point (poly px py)
  "Point-in-polygon test: 2 = strictly inside, 1 = on boundary, 0 = outside."
  (let* ((n (gpoly-n poly))
         (xs (gpoly-xs poly))
         (ys (gpoly-ys poly))
         (inside nil))
    (dotimes (i n)
      (let* ((j (if (= (1+ i) n) 0 (1+ i)))
             (x1 (aref xs i))
             (y1 (aref ys i))
             (x2 (aref xs j))
             (y2 (aref ys j)))
        (when (%geo-point-on-seg-p px py x1 y1 x2 y2)
          (return-from %geo-contains-point 1))
        (when (not (eq (> y1 py) (> y2 py)))
          (let ((xint (+ x1 (/ (* (- py y1) (- x2 x1)) (- y2 y1)))))
            (when (< px xint)
              (setq inside (not inside)))))))
    (if inside 2 0)))

;;;; ---------------------------------------------------------------------------
;;;; Overlap / Within (exact segment subdivision + midpoint classification)
;;;; ---------------------------------------------------------------------------

(defun %geo-orient (ax ay bx by cx cy)
  (- (* (- bx ax) (- cy ay))
     (* (- by ay) (- cx ax))))

(defun %geo-seg-eps (ax ay bx by cx cy dx dy)
  (let ((s (max (abs ax) (abs ay) (abs bx) (abs by)
                (abs cx) (abs cy) (abs dx) (abs dy))))
    (* 1.0d-11 s)))

(defun %geo-seg-proper-cross-p (ax ay bx by cx cy dx dy)
  "True when segments AB and CD cross strictly in both interiors."
  (let* ((ab (+ (abs (- bx ax)) (abs (- by ay))))
         (cd (+ (abs (- dx cx)) (abs (- dy cy))))
         (eps (%geo-seg-eps ax ay bx by cx cy dx dy))
         (tab (* eps ab))
         (tcd (* eps cd))
         (o1 (%geo-orient ax ay bx by cx cy))
         (o2 (%geo-orient ax ay bx by dx dy))
         (o3 (%geo-orient cx cy dx dy ax ay))
         (o4 (%geo-orient cx cy dx dy bx by)))
    (and (or (and (> o1 tab) (< o2 (- tab)))
             (and (< o1 (- tab)) (> o2 tab)))
         (or (and (> o3 tcd) (< o4 (- tcd)))
             (and (< o3 (- tcd)) (> o4 tcd))))))

(defun %geo-seg-split-params (ax ay bx by poly)
  "Return sorted list of parameters t in [0,1] where segment AB meets edges of POLY."
  (let* ((n (gpoly-n poly))
         (xs (gpoly-xs poly))
         (ys (gpoly-ys poly))
         (dx (- bx ax))
         (dy (- by ay))
         (ts (list 0.0d0 1.0d0)))
    (dotimes (j n)
      (let* ((j2 (if (= (1+ j) n) 0 (1+ j)))
             (cx (aref xs j))
             (cy (aref ys j))
             (ex (- (aref xs j2) cx))
             (ey (- (aref ys j2) cy))
             (denom (- (* dx ey) (* dy ex)))
             (scale (max (abs dx) (abs dy) (abs ex) (abs ey)))
             (eps-cross (* 1.0d-11 scale))
             (eps-t 1.0d-11))
        (when (> scale 0.0d0)
          (cond
            ;; Non-parallel: compute single intersection parameter
            ((> (abs denom) (* 1.0d-12 (* scale scale)))
             (let* ((t1 (/ (- (* (- cx ax) ey) (* (- cy ay) ex)) denom))
                    (u1 (/ (- (* (- cx ax) dy) (* (- cy ay) dx)) denom)))
               (when (and (>= t1 (- eps-t)) (<= t1 (+ 1.0d0 eps-t))
                          (>= u1 (- eps-t)) (<= u1 (+ 1.0d0 eps-t)))
                 (push (min 1.0d0 (max 0.0d0 t1)) ts))))
            ;; Parallel / possibly collinear: project endpoints C, D onto AB
            (t
             (let ((ab2 (+ (* dx dx) (* dy dy))))
               (when (> ab2 0.0d0)
                 (let ((cross (- (* dx (- cy ay)) (* dy (- cx ax)))))
                   (when (<= (abs cross) (* eps-cross (+ (abs dx) (abs dy))))
                     (let* ((tc (/ (+ (* (- cx ax) dx) (* (- cy ay) dy)) ab2))
                            (td (/ (+ (* (- (aref xs j2) ax) dx)
                                      (* (- (aref ys j2) ay) dy)) ab2)))
                       (when (and (> tc 0.0d0) (< tc 1.0d0)) (push tc ts))
                       (when (and (> td 0.0d0) (< td 1.0d0)) (push td ts))))))))))))
    (sort ts #'<)))

(defun %geo-cycle-equal-p (p1 p2)
  "True when P1 and P2 list the exact same vertex ring (any rotation, CW or CCW)."
  (let ((n (gpoly-n p1)))
    (unless (= n (gpoly-n p2))
      (return-from %geo-cycle-equal-p nil))
    (let ((x1 (gpoly-xs p1))
          (y1 (gpoly-ys p1))
          (x2 (gpoly-xs p2))
          (y2 (gpoly-ys p2)))
      (dotimes (start n nil)
        (when (and (= (aref x1 0) (aref x2 start))
                   (= (aref y1 0) (aref y2 start)))
          ;; Check forward cyclic match
          (let ((ok t))
            (dotimes (i n)
              (let ((j (mod (+ start i) n)))
                (unless (and (= (aref x1 i) (aref x2 j))
                             (= (aref y1 i) (aref y2 j)))
                  (setq ok nil)
                  (return))))
            (when ok (return-from %geo-cycle-equal-p t)))
          ;; Check reversed cyclic match
          (let ((ok t))
            (dotimes (i n)
              (let ((j (mod (+ start (- n i)) n)))
                (unless (and (= (aref x1 i) (aref x2 j))
                             (= (aref y1 i) (aref y2 j)))
                  (setq ok nil)
                  (return))))
            (when ok (return-from %geo-cycle-equal-p t))))))))

(defun %geo-scan-edges (pa pb)
  "Classify vertices and subdivided edge midpoints of PA against PB.
Returns (values any-in any-out proper-cross)."
  (let* ((na (gpoly-n pa))
         (xas (gpoly-xs pa))
         (yas (gpoly-ys pa))
         (nb (gpoly-n pb))
         (xbs (gpoly-xs pb))
         (ybs (gpoly-ys pb))
         (any-in nil)
         (any-out nil)
         (crossed nil))
    ;; Vertices of PA vs PB
    (dotimes (i na)
      (let ((c (%geo-contains-point pb (aref xas i) (aref yas i))))
        (cond ((= c 2) (setq any-in t))
              ((= c 0) (setq any-out t)))))
    ;; Edges of PA subdivided against PB
    (dotimes (i na)
      (let* ((i2 (if (= (1+ i) na) 0 (1+ i)))
             (ax (aref xas i))
             (ay (aref yas i))
             (bx (aref xas i2))
             (by (aref yas i2)))
        (unless crossed
          (dotimes (j nb)
            (let ((j2 (if (= (1+ j) nb) 0 (1+ j))))
              (when (%geo-seg-proper-cross-p ax ay bx by
                                             (aref xbs j) (aref ybs j)
                                             (aref xbs j2) (aref ybs j2))
                (setq crossed t)
                (return)))))
        (let ((ts (%geo-seg-split-params ax ay bx by pb)))
          (loop while (cdr ts) do
            (let ((t0 (car ts))
                  (t1 (cadr ts)))
              (when (> (- t1 t0) 1.0d-9)
                (let* ((tm (* 0.5d0 (+ t0 t1)))
                       (mx (+ ax (* tm (- bx ax))))
                       (my (+ ay (* tm (- by ay))))
                       (c (%geo-contains-point pb mx my)))
                  (cond ((= c 2) (setq any-in t))
                        ((= c 0) (setq any-out t))))))
            (setq ts (cdr ts))))))
    (values any-in any-out crossed)))

(defun %geo-collinear-p (poly)
  "True when all vertices of POLY are collinear (or identical to a single point)."
  (let* ((n (gpoly-n poly))
         (xs (gpoly-xs poly))
         (ys (gpoly-ys poly))
         (x0 (aref xs 0))
         (y0 (aref ys 0))
         (far 0)
         (best-d2 0.0d0))
    (dotimes (i n)
      (let* ((dx (- (aref xs i) x0))
             (dy (- (aref ys i) y0))
             (d2 (+ (* dx dx) (* dy dy))))
        (when (> d2 best-d2)
          (setq best-d2 d2
                far i))))
    (when (= best-d2 0.0d0)
      (return-from %geo-collinear-p t))
    (let* ((x1 (aref xs far))
           (y1 (aref ys far))
           (dx (- x1 x0))
           (dy (- y1 y0))
           (elen (+ (abs dx) (abs dy)))
           (scale (max (abs x0) (abs y0) (abs x1) (abs y1)))
           (eps (* 1.0d-11 scale)))
      (dotimes (i n t)
        (let ((cross (%geo-orient x0 y0 x1 y1 (aref xs i) (aref ys i))))
          (when (> (abs cross) (* eps elen))
            (return-from %geo-collinear-p nil)))))))

(defun %geo-self-intersects-p (poly)
  "True when any two non-adjacent edges of POLY properly cross (e.g. bowtie)."
  (let* ((n (gpoly-n poly))
         (xs (gpoly-xs poly))
         (ys (gpoly-ys poly)))
    (dotimes (i n nil)
      (let ((i2 (if (= (1+ i) n) 0 (1+ i))))
        (dotimes (j n)
          (when (and (> j (1+ i))
                     (not (and (= i 0) (= j (1- n)))))
            (let ((j2 (if (= (1+ j) n) 0 (1+ j))))
              (when (%geo-seg-proper-cross-p (aref xs i) (aref ys i)
                                             (aref xs i2) (aref ys i2)
                                             (aref xs j) (aref ys j)
                                             (aref xs j2) (aref ys j2))
                (return-from %geo-self-intersects-p t)))))))))

(defun %geo-overlap (p1 p2)
  "SQLite geopoly_overlap return codes:
  0 = disjoint (or touching only at boundary/vertex, or zero-area degenerate)
  1 = partial overlap (or self-intersecting bowtie vs itself)
  2 = P1 completely inside P2
  3 = P2 completely inside P1
  4 = P1 and P2 identical (simple polygons only)."
  ;; Degenerate collinear / single-point polygons never overlap in SQLite 3.53.1
  (when (or (%geo-collinear-p p1) (%geo-collinear-p p2))
    (return-from %geo-overlap 0))
  (let ((si1 (%geo-self-intersects-p p1))
        (si2 (%geo-self-intersects-p p2)))
    (when (%geo-cycle-equal-p p1 p2)
      (return-from %geo-overlap (if si1 1 4)))
    (multiple-value-bind (minx1 miny1 maxx1 maxy1) (%geo-bbox-coords p1)
      (multiple-value-bind (minx2 miny2 maxx2 maxy2) (%geo-bbox-coords p2)
        ;; Disjoint or touching only along bbox edge/corner -> 0
        (when (or (<= maxx1 minx2) (<= maxx2 minx1)
                  (<= maxy1 miny2) (<= maxy2 miny1))
          (return-from %geo-overlap 0))))
    (multiple-value-bind (p1-in p1-out cross1) (%geo-scan-edges p1 p2)
      (multiple-value-bind (p2-in p2-out cross2) (%geo-scan-edges p2 p1)
        (let ((p1-in-p2 (and (not p1-out) (not p2-in)))
              (p2-in-p1 (and (not p2-out) (not p1-in))))
          (cond
            ((and p1-in-p2 p2-in-p1) (if (or si1 si2) 1 4))
            (p1-in-p2 2)
            (p2-in-p1 3)
            ((or p1-in p2-in cross1 cross2) 1)
            (t 0)))))))

;;;; ---------------------------------------------------------------------------
;;;; Serialization: JSON and SVG
;;;; ---------------------------------------------------------------------------

(defun %geo-to-json (poly)
  (let ((n (gpoly-n poly))
        (xs (gpoly-xs poly))
        (ys (gpoly-ys poly)))
    (with-output-to-string (out)
      (write-char #\[ out)
      (dotimes (i n)
        (write-char #\[ out)
        (write-string (%geo-format-g (aref xs i) t) out)
        (write-char #\, out)
        (write-string (%geo-format-g (aref ys i) t) out)
        (write-string "]," out))
      (write-char #\[ out)
      (write-string (%geo-format-g (aref xs 0) t) out)
      (write-char #\, out)
      (write-string (%geo-format-g (aref ys 0) t) out)
      (write-string "]]" out))))

(defun %geo-to-svg (poly attrs)
  (let ((n (gpoly-n poly))
        (xs (gpoly-xs poly))
        (ys (gpoly-ys poly)))
    (with-output-to-string (out)
      (write-string "<polyline points='" out)
      (dotimes (i n)
        (write-string (%geo-format-g (aref xs i) nil) out)
        (write-char #\, out)
        (write-string (%geo-format-g (aref ys i) nil) out)
        (write-char #\Space out))
      (write-string (%geo-format-g (aref xs 0) nil) out)
      (write-char #\, out)
      (write-string (%geo-format-g (aref ys 0) nil) out)
      (write-char #\' out)
      (dolist (a attrs)
        (unless (sql-null-p a)
          (let ((txt (sql-to-text a)))
            (when (> (length txt) 0)
              (write-char #\Space out)
              (write-string txt out)))))
      (write-string "></polyline>" out))))

;;;; ---------------------------------------------------------------------------
;;;; Regular polygon and affine transform
;;;; ---------------------------------------------------------------------------

(defun %geo-regular (cx cy r n)
  "Construct a regular N-gon centered at (CX,CY) with radius R.
Matches SQLite bounds: R <= 0 or N < 3 -> NIL; N clamped to 1000.
Uses standard libm COS/SIN (differs from SQLite's geopolySine polynomial
approximation by ~7e-5 * R)."
  (when (or (not (%geo-finite-p cx))
            (not (%geo-finite-p cy))
            (not (%geo-finite-p r))
            (<= r 0.0d0)
            (< n 3))
    (return-from %geo-regular nil))
  (let* ((sides (min n 1000))
         (xs (make-array sides))
         (ys (make-array sides))
         (two-pi (* 2.0d0 (float pi 1.0d0))))
    (dotimes (i sides (make-gpoly :n sides :xs xs :ys ys))
      (handler-case
          (let* ((ang (/ (* two-pi (float i 1.0d0)) (float sides 1.0d0)))
                 (vx (%geo-round-f32 (+ cx (* r (cos ang)))))
                 (vy (%geo-round-f32 (+ cy (* r (sin ang))))))
            (unless (and (%geo-finite-p vx) (%geo-finite-p vy))
              (return-from %geo-regular nil))
            (setf (aref xs i) (%geo-clean-zero vx)
                  (aref ys i) (%geo-clean-zero vy)))
        (error () (return-from %geo-regular nil))))))

(defun %geo-xform (poly a b c d e f)
  "Affine transform: x' = a*x + b*y + e, y' = c*x + d*y + f."
  (let* ((n (gpoly-n poly))
         (oxs (gpoly-xs poly))
         (oys (gpoly-ys poly))
         (nxs (make-array n))
         (nys (make-array n)))
    (dotimes (i n (make-gpoly :n n :xs nxs :ys nys))
      (handler-case
          (let* ((x (aref oxs i))
                 (y (aref oys i))
                 (nx (%geo-round-f32 (+ (* a x) (* b y) e)))
                 (ny (%geo-round-f32 (+ (* c x) (* d y) f))))
            (unless (and (%geo-finite-p nx) (%geo-finite-p ny))
              (return-from %geo-xform nil))
            (setf (aref nxs i) (%geo-clean-zero nx)
                  (aref nys i) (%geo-clean-zero ny)))
        (error () (return-from %geo-xform nil))))))

;;;; ---------------------------------------------------------------------------
;;;; Public exports: module predicate, scalar dispatch, aggregate, DDL helper
;;;; ---------------------------------------------------------------------------

(defun geopoly-module-p (mod)
  "True when MOD names the SQLite geopoly virtual table module."
  (and (stringp mod)
       (string-equal mod "geopoly")))

(defun geopoly-scalar-func (name args)
  "Dispatch SQLite 3.53.1 Geopoly scalar functions.
Returns (values RESULT T) when handled, (values NIL NIL) otherwise."
  (let ((nm (if (stringp name) (string-downcase name) "")))
    (cond
      ((string= nm "geopoly_blob")
       (require-exact-args nm args 1)
       (let ((p (%geo-parse-poly (first args))))
         (values (if p (%geo-encode-blob p) +sql-null+) t)))
      ((string= nm "geopoly_json")
       (require-exact-args nm args 1)
       (let ((p (%geo-parse-poly (first args))))
         (values (if p (%geo-to-json p) +sql-null+) t)))
      ((string= nm "geopoly_svg")
       (when (null args)
         (wrong-arg-count nm))
       (let ((p (%geo-parse-poly (first args))))
         (values (if p (%geo-to-svg p (rest args)) +sql-null+) t)))
      ((string= nm "geopoly_debug")
       (require-exact-args nm args 1)
       (values +sql-null+ t))
      ((string= nm "geopoly_area")
       (require-exact-args nm args 1)
       (let ((p (%geo-parse-poly (first args))))
         (values (if p (%geo-signed-area p) +sql-null+) t)))
      ((string= nm "geopoly_bbox")
       (require-exact-args nm args 1)
       (let ((p (%geo-parse-poly (first args))))
         (if p
             (multiple-value-bind (x0 y0 x1 y1) (%geo-bbox-coords p)
               (values (%geo-encode-blob (%geo-make-bbox-poly x0 y0 x1 y1)) t))
             (values +sql-null+ t))))
      ((string= nm "geopoly_ccw")
       (require-exact-args nm args 1)
       (let ((p (%geo-parse-poly (first args))))
         (values (if p (%geo-encode-blob (%geo-ccw-poly p)) +sql-null+) t)))
      ((string= nm "geopoly_contains_point")
       (require-exact-args nm args 3)
       (let ((p (%geo-parse-poly (first args))))
         (if p
             (values (%geo-contains-point p
                                          (%geo-arg-double (second args))
                                          (%geo-arg-double (third args)))
                     t)
             (values +sql-null+ t))))
      ((string= nm "geopoly_overlap")
       (require-exact-args nm args 2)
       (let ((p1 (%geo-parse-poly (first args)))
             (p2 (%geo-parse-poly (second args))))
         (values (if (and p1 p2) (%geo-overlap p1 p2) +sql-null+) t)))
      ((string= nm "geopoly_within")
       (require-exact-args nm args 2)
       (let ((p1 (%geo-parse-poly (first args)))
             (p2 (%geo-parse-poly (second args))))
         (if (and p1 p2)
             (let ((ov (%geo-overlap p1 p2)))
               (values (cond ((= ov 4) 2)
                             ((= ov 2) 1)
                             (t 0))
                       t))
             (values +sql-null+ t))))
      ((string= nm "geopoly_regular")
       (require-exact-args nm args 4)
       (let ((p (%geo-regular (%geo-arg-double (first args))
                              (%geo-arg-double (second args))
                              (%geo-arg-double (third args))
                              (%geo-arg-int (fourth args)))))
         (values (if p (%geo-encode-blob p) +sql-null+) t)))
      ((string= nm "geopoly_xform")
       (require-exact-args nm args 7)
       (let ((p (%geo-parse-poly (first args))))
         (if p
             (let ((tp (%geo-xform p
                                   (%geo-arg-double (second args))
                                   (%geo-arg-double (third args))
                                   (%geo-arg-double (fourth args))
                                   (%geo-arg-double (fifth args))
                                   (%geo-arg-double (sixth args))
                                   (%geo-arg-double (seventh args)))))
               (values (if tp (%geo-encode-blob tp) +sql-null+) t))
             (values +sql-null+ t))))
      (t (values nil nil)))))

(defun geopoly-agg-group-bbox (vals)
  "Aggregate geopoly_group_bbox over a list/sequence VALS.
Skips NULL and invalid polygons; returns +SQL-NULL+ if no valid polygon is found."
  (let ((init nil)
        (minx 0.0d0) (miny 0.0d0) (maxx 0.0d0) (maxy 0.0d0))
    (flet ((acc (v)
             (let ((p (%geo-parse-poly v)))
               (when p
                 (multiple-value-bind (x0 y0 x1 y1) (%geo-bbox-coords p)
                   (if (not init)
                       (setq init t minx x0 miny y0 maxx x1 maxy y1)
                       (progn
                         (when (< x0 minx) (setq minx x0))
                         (when (< y0 miny) (setq miny y0))
                         (when (> x1 maxx) (setq maxx x1))
                         (when (> y1 maxy) (setq maxy y1)))))))))
      (if (listp vals)
          (dolist (v vals) (acc v))
          (dotimes (i (length vals)) (acc (aref vals i)))))
    (if init
        (%geo-encode-blob (%geo-make-bbox-poly minx miny maxx maxy))
        +sql-null+)))

(defun exec-create-geopoly-table (db name module cols ine)
  "Execute CREATE VIRTUAL TABLE [IF NOT EXISTS] name USING geopoly([col, ...]).
Prepends the implicit _shape column matching SQLite 3.53.1 PRAGMA table_info."
  (when (position #\. name)
    (error 'sql-unsupported-error
           :message "schema-qualified virtual table names are not supported"))
  (let ((existing (or (find-table db name)
                      (gethash name (db-temp-tables db))
                      (gethash name (db-main-views db))
                      (gethash name (db-temp-views db)))))
    (when existing
      (if ine
          (return-from exec-create-geopoly-table
            (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name)))))
  (let ((seen (make-hash-table :test 'equal))
        (infos nil)
        (names nil)
        (key (db-catalog-key db name)))
    ;; Implicit _shape column always comes first
    (setf (gethash "_shape" seen) t)
    (push "_shape" names)
    (push (make-colinfo :name "_shape" :type "" :not-null nil :primary-key nil
                        :unique nil :default nil :type-given nil
                        :not-null-declared nil)
          infos)
    (dolist (c cols)
      (let ((cn (string-downcase c)))
        (when (nth-value 1 (gethash cn seen))
          (error 'sql-runtime-error :code "42701"
                 :message (format nil "duplicate column name: ~A" cn)))
        (setf (gethash cn seen) t)
        (push cn names)
        (push (make-colinfo :name cn :type "" :not-null nil :primary-key nil
                            :unique nil :default nil :type-given nil
                            :not-null-declared nil)
              infos)))
    (setq infos (nreverse infos)
          names (nreverse names))
    (setf (gethash key (asql-db-tables db))
          (make-asql-table :name key
                           :columns (coerce infos 'vector)
                           :rows nil))
    (let ((ft (make-fts-table :name key
                              :module (string-downcase (or module "geopoly"))
                              :columns (coerce names 'vector))))
      (setf (gethash key (db-fts-tables db)) ft))
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE")))
