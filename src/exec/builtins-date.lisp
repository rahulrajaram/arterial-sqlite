(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; Dates & times: DATE(), STRFTIME()  (SQLite 3.53.1 semantics)
;;;; ---------------------------------------------------------------------------
;;;
;;; SQLite behaviours deliberately reproduced here -- a reviewer can diff these
;;; statements against the oracle without reading the code:
;;;  * Calendar arithmetic OVERFLOWS AND NORMALIZES; it never clamps.  '+1 month'
;;;    on '2026-01-31' yields '2026-03-03' (day 31 of February carried into
;;;    March) and '+1 year' on '2024-02-29' yields '2025-03-01'.
;;;  * Modifiers apply strictly left-to-right, each renormalising, so a
;;;    hour/minute/second modifier rolls the DATE across midnight
;;;    ('2026-12-30' with '+25 hours' -> '2026-12-31'); a negative one rolls back.
;;;  * An unparseable timestring or an unknown modifier is NOT an error: it
;;;    yields NULL (unlike JSON_EXTRACT, where malformed input raises).
;;;  * Only seconds honour a fractional count; every other unit truncates the
;;;    fraction toward zero -- never rounds.
;;;  * An unknown '%X' sequence in the STRFTIME format is copied through
;;;    verbatim and a lone trailing '%' is kept.  The format string is never fed
;;;    to the date parser; only the timestring is.
;;;  * The resolved state is (DAY . SECONDS-OF-DAY): DAY is an exact integer day
;;;    number relative to 1970-01-01 in the proleptic Gregorian calendar (leap
;;;    iff mod 4 = 0 and mod 100 /= 0, or mod 400 = 0; years <= 0 are fine) and
;;;    SECONDS-OF-DAY is a double so fractional seconds survive for %f.  DATE()
;;;    and STRFTIME() share this one engine so the two cannot drift apart.

(defconstant +dt-unix-epoch-jd+ 2440588
  "SQLite's integer Julian day number for 1970-01-01 (JD 2440587.5 + 0.5).")

(defun dt-chars-to-text (chars)
  "STRING assembled from the list CHARS in the order given."
  (let* ((len (length chars))
         (s (make-string len)))
    (do ((l chars (cdr l))
         (i 0 (1+ i)))
        ((null l) s)
      (setf (char s i) (car l)))))

(defun dt-int-pad (n width)
  "Render integer N zero-padded on the left to WIDTH digits (sign kept)."
  (let* ((neg (< n 0))
         (digits (printf-unsigned-digits (if neg (- n) n) 10 nil))
         (pad (max 0 (- width (length digits)))))
    (concatenate 'string
                 (if neg "-" "")
                 (if (> pad 0) (make-string pad :initial-element #\0) "")
                 digits)))

(defun dt-days-from-civil (y m d)
  "Day number of Y-M-D relative to 1970-01-01, proleptic Gregorian."
  (let* ((yy (- y (if (<= m 2) 1 0)))
         (era (floor yy 400))
         (yoe (- yy (* era 400)))
         (mp (+ m (if (> m 2) -3 9)))
         (doy (+ (floor (+ (* 153 mp) 2) 5) (1- d))))
    (+ (* era 146097)
       (* yoe 365)
       (floor yoe 4)
       (- (floor yoe 100))
       doy
       -719468)))

(defun dt-civil-from-days (z)
  "Return (values YEAR MONTH DAY) for the day number Z."
  (let* ((zz (+ z 719468))
         (era (floor zz 146097))
         (doe (- zz (* era 146097)))
         (yoe (floor (+ (- doe (floor doe 1460))
                        (floor doe 36524)
                        (- (floor doe 146096)))
                     365))
         (y (+ yoe (* era 400)))
         (doy (- doe (+ (* 365 yoe) (floor yoe 4) (- (floor yoe 100)))))
         (mp (floor (+ (* 5 doy) 2) 153))
         (d (- doy (floor (+ (* 153 mp) 2) 5) -1))
         (m (if (< mp 10) (+ mp 3) (- mp 9))))
    (values (if (<= m 2) (1+ y) y) m d)))

(defun dt-normalize (day secs)
  "Carry overflow out of SECS into DAY, returning (values DAY SECS) with SECS
in [0,86400).  This is the SQLite normalisation step: nothing is clamped."
  (let* ((carry (floor secs 86400.0d0))
         (s (- secs (* (float carry 1.0d0) 86400.0d0))))
    (when (< s 0.0d0)
      (setq carry (1- carry) s (+ s 86400.0d0)))
    (values (+ day carry) s)))

(defun dt-mkstate (day secs)
  "Normalise (DAY SECS) into the (DAY . SECS) state cons used by the engine."
  (multiple-value-bind (d s) (dt-normalize day secs)
    (cons d s)))

(defun dt-now ()
  "Current UTC time as a (DAY . SECS) state for the 'now' timestring."
  (let* ((unix (- (get-universal-time) 2208988800)))
    (multiple-value-bind (d rem) (floor unix 86400)
      (dt-mkstate d (float rem 1.0d0)))))

(defun dt-from-julian (jd)
  "Convert the Julian day number JD to a (DAY . SECS) state."
  (let* ((shifted (+ jd 0.5d0))
         (iday (floor shifted)))
    (dt-mkstate (- iday +dt-unix-epoch-jd+)
                (* (- shifted (float iday 1.0d0)) 86400.0d0))))

(defun dt-resolved (day secs)
  "Decompose the resolved state into (values YEAR MONTH MDAY HOUR MIN SEC
WEEKDAY YEARDAY); SEC may be fractional and WEEKDAY is 0=Sunday."
  (multiple-value-bind (dy sc) (dt-normalize day secs)
    (multiple-value-bind (y m d) (dt-civil-from-days dy)
      (let* ((hour (floor sc 3600.0d0))
             (rem1 (- sc (* (float hour 1.0d0) 3600.0d0)))
             (minute (floor rem1 60.0d0))
             (sec (- rem1 (* (float minute 1.0d0) 60.0d0))))
        (values y m d hour minute sec
                (mod (+ dy 4) 7)
                (1+ (- dy (dt-days-from-civil y 1 1))))))))

(defun dt-shift-ymd (day dm dy)
  "Day number of DAY's date shifted by DM months and DY years, day-of-month
overflow carried into the following months (SQLite normalises, never clamps)."
  (multiple-value-bind (y m d) (dt-civil-from-days day)
    (let* ((yy (+ y dy))
           (mm0 (+ m dm))
           (yy2 (+ yy (floor (- mm0 1) 12)))
           (mm (+ (mod (- mm0 1) 12) 1)))
      (+ (dt-days-from-civil yy2 mm 1) (1- d)))))

;;; --- scanning the timestring ------------------------------------------------

(defun dt-scan-int (s i count)
  "Read exactly COUNT decimal digits of S at I -> (values VALUE NEXT) or NIL."
  (let ((n (length s)))
    (when (> (+ i count) n) (return-from dt-scan-int nil))
    (let ((v 0))
      (dotimes (k count)
        (let ((d (digit-char-p (char s (+ i k)))))
          (when (null d) (return-from dt-scan-int nil))
          (setq v (+ (* v 10) d))))
      (values v (+ i count)))))

(defun dt-scan-time (s i n)
  "Read HH:MM[:SS[.fff]] from S at I (bounded by N) -> (values HH MM SS NEXT)
or NIL.  SS is a double so fractional seconds are preserved."
  (multiple-value-bind (hh i1) (dt-scan-int s i 2)
    (when (null hh) (return-from dt-scan-time nil))
    (unless (and (< i1 n) (char= (char s i1) #\:))
      (return-from dt-scan-time nil))
    (multiple-value-bind (mm i2) (dt-scan-int s (1+ i1) 2)
      (when (null mm) (return-from dt-scan-time nil))
      (let ((sec 0.0d0)
            (k i2))
        (when (and (< k n) (char= (char s k) #\:))
          (let ((st (1+ k)))
            (multiple-value-bind (ss i3) (dt-scan-int s st 2)
              (when (null ss) (return-from dt-scan-time nil))
              (let ((j i3))
                (when (and (< j n) (char= (char s j) #\.))
                  (incf j)
                  (do () ((or (>= j n) (null (digit-char-p (char s j)))))
                    (incf j)))
                (let ((*read-default-float-format* 'double-float))
                  (setq sec (handler-case
                                (float (read-from-string (subseq s st j)) 1.0d0)
                              (error () 0.0d0))))
                (setq k j)))))
        (values hh mm sec k)))))

(defun dt-parse-date-part (s i n)
  "Scan '[-]YYYY-MM-DD' from S at I (bounded by N) -> (values Y M D NEXT) or NIL."
  (let ((k i)
        (neg nil))
    (when (and (< k n) (char= (char s k) #\-))
      (setq neg t)
      (incf k))
    (let ((st k))
      (do () ((or (>= k n) (null (digit-char-p (char s k))))) (incf k))
      (when (< (- k st) 4) (return-from dt-parse-date-part nil))
      (let ((y (parse-integer s :start st :end k)))
        (when neg (setq y (- y)))
        (unless (and (< k n) (char= (char s k) #\-))
          (return-from dt-parse-date-part nil))
        (multiple-value-bind (mo k2) (dt-scan-int s (1+ k) 2)
          (when (null mo) (return-from dt-parse-date-part nil))
          (unless (and (< k2 n) (char= (char s k2) #\-))
            (return-from dt-parse-date-part nil))
          (multiple-value-bind (dd k3) (dt-scan-int s (1+ k2) 2)
            (when (null dd) (return-from dt-parse-date-part nil))
            (when (or (< mo 1) (> mo 12) (< dd 1) (> dd 31))
              (return-from dt-parse-date-part nil))
            (values y mo dd k3)))))))

(defun dt-parse-zone (s i n)
  "Scan an optional trailing zone ('Z' or +-HH:MM / +-HHMM) at I.
Returns (values OFFSET-SECONDS NEXT); an unrecognised suffix consumes nothing."
  (if (>= i n)
      (values 0 i)
      (let ((c (char s i)))
        (cond
          ((or (char= c #\Z) (char= c #\z)) (values 0 (1+ i)))
          ((or (char= c #\+) (char= c #\-))
           (let* ((sign (if (char= c #\-) -1 1))
                  (k (1+ i)))
             (multiple-value-bind (hh k1) (dt-scan-int s k 2)
               (if (null hh)
                   (values 0 i)
                   (let ((k2 k1))
                     (when (and (< k2 n) (char= (char s k2) #\:)) (incf k2))
                     (multiple-value-bind (mm k3) (dt-scan-int s k2 2)
                       (if (or (null mm) (> hh 14) (> mm 59))
                           (values 0 i)
                           (values (* sign (+ (* hh 3600) (* mm 60))) k3))))))))
          (t (values 0 i))))))

(defun dt-parse-timestring (s)
  "Parse the SQLite timestring S.  Returns a (DAY . SECS) state, or NIL when S is
not a valid time value.  Accepted: 'YYYY-MM-DD', 'YYYY-MM-DD HH:MM[:SS[.fff]]',
the same with a 'T' separator, an optional trailing 'Z' or +-HH:MM zone, the
time-only form 'HH:MM[:SS[.fff]]' (pinned to 2000-01-01, as SQLite does) and
'now'."
  (let* ((n (length s))
         (i 0))
    (do () ((or (>= i n) (not (sql-ws-p (char s i))))) (incf i))
    (do () ((or (<= n i) (not (sql-ws-p (char s (1- n)))))) (decf n))
    (when (>= i n) (return-from dt-parse-timestring nil))
    (when (string-equal (subseq s i n) "now")
      (return-from dt-parse-timestring (dt-now)))
    (multiple-value-bind (y mo dd k1) (dt-parse-date-part s i n)
      (if y
          (let ((day (dt-days-from-civil y mo dd))
                (secs 0.0d0)
                (k k1))
            ;; optional time part, introduced by 'T' or by whitespace
            (let ((tk nil))
              (cond
                ((and (< k n) (or (char= (char s k) #\T) (char= (char s k) #\t)))
                 (setq tk (1+ k)))
                ((and (< k n) (sql-ws-p (char s k)))
                 (let ((j k))
                   (do () ((or (>= j n) (not (sql-ws-p (char s j))))) (incf j))
                   ;; a blank introduces a time only when a digit follows
                   (when (and (< j n) (digit-char-p (char s j))) (setq tk j)))))
              (when tk
                (multiple-value-bind (hh mm ss k2) (dt-scan-time s tk n)
                  (when (null hh) (return-from dt-parse-timestring nil))
                  (when (or (> hh 24) (> mm 59) (>= ss 60.0d0))
                    (return-from dt-parse-timestring nil))
                  (setq secs (+ (* hh 3600.0d0) (* mm 60.0d0) ss)
                        k k2))))
            (multiple-value-bind (off k2) (dt-parse-zone s k n)
              (setq secs (- secs (float off 1.0d0))
                    k k2))
            (unless (= k n) (return-from dt-parse-timestring nil))
            (dt-mkstate day secs))
          ;; time-only form
          (multiple-value-bind (hh mm ss k2) (dt-scan-time s i n)
            (when (null hh) (return-from dt-parse-timestring nil))
            (when (or (> hh 24) (> mm 59) (>= ss 60.0d0))
              (return-from dt-parse-timestring nil))
            (let ((secs (+ (* hh 3600.0d0) (* mm 60.0d0) ss))
                  (k k2))
              (multiple-value-bind (off k2b) (dt-parse-zone s k n)
                (setq secs (- secs (float off 1.0d0))
                      k k2b))
              (unless (= k n) (return-from dt-parse-timestring nil))
              (dt-mkstate (dt-days-from-civil 2000 1 1) secs)))))))

;;; --- modifiers --------------------------------------------------------------

(defun dt-tokenize (text)
  "Split TEXT on whitespace into a list of lowercase tokens."
  (let* ((s (string-downcase text))
         (n (length s))
         (out nil)
         (cur nil))
    (dotimes (i n)
      (let ((c (char s i)))
        (if (sql-ws-p c)
            (when cur
              (push (dt-chars-to-text (nreverse cur)) out)
              (setq cur nil))
            (push c cur))))
    (when cur (push (dt-chars-to-text (nreverse cur)) out))
    (nreverse out)))

(defun dt-parse-count (tok)
  "Parse a complete signed decimal token as an integer or a double; NIL when
TOK is not a number (so unknown modifiers are rejected rather than guessed)."
  (let* ((n (length tok))
         (i 0)
         (sign 1))
    (when (= n 0) (return-from dt-parse-count nil))
    (cond ((char= (char tok 0) #\-) (setq sign -1 i 1))
          ((char= (char tok 0) #\+) (setq i 1)))
    (let ((ds i))
      (do () ((or (>= i n) (null (digit-char-p (char tok i))))) (incf i))
      (when (= i ds) (return-from dt-parse-count nil))
      (let ((ipart (parse-integer tok :start ds :end i)))
        (if (and (< i n) (char= (char tok i) #\.))
            (let* ((fs (1+ i))
                   (k fs))
              (do () ((or (>= k n) (null (digit-char-p (char tok k))))) (incf k))
              (when (or (= k fs) (/= k n)) (return-from dt-parse-count nil))
              (let ((*read-default-float-format* 'double-float))
                (handler-case
                    (let ((v (float (read-from-string (subseq tok ds n)) 1.0d0)))
                      (if (< sign 0) (- v) v))
                  (error () nil))))
            (progn
              (unless (= i n) (return-from dt-parse-count nil))
              (if (< sign 0) (- ipart) ipart)))))))

(defun dt-truncate-count (n)
  "Count for the units other than seconds: SQLite discards the fraction."
  (if (integerp n) n (truncate n)))

(defun dt-parse-modifier (text)
  "Parse one modifier TEXT into a descriptor cons, or NIL when it is unknown
(an unknown modifier makes the whole DATE()/STRFTIME() result NULL)."
  (let* ((toks (dt-tokenize text))
         (ntoks (length toks)))
    (cond
      ((= ntoks 0) nil)
      ((and (= ntoks 3)
            (string= (first toks) "start")
            (string= (second toks) "of"))
       (let ((u (third toks)))
         (cond ((string= u "day") (cons :start-of-day nil))
               ((string= u "month") (cons :start-of-month nil))
               ((string= u "year") (cons :start-of-year nil))
               (t nil))))
      ((= ntoks 1)
       (let ((u (first toks)))
         (cond ((string= u "unixepoch") (cons :unixepoch nil))
               ((string= u "localtime") (cons :noop nil))
               ((string= u "utc") (cons :noop nil))
               (t nil))))
      ((= ntoks 2)
       (let ((u (second toks))
             (c (dt-parse-count (first toks))))
         (cond
           ((and (null c) (string= (first toks) "weekday"))
            nil)
           ((and (string= (first toks) "weekday") c)
            (cons :weekday (dt-truncate-count c)))
           ((null c) nil)
           ((member u '("day" "days") :test #'string=)
            (cons :day (dt-truncate-count c)))
           ((member u '("month" "months") :test #'string=)
            (cons :month (dt-truncate-count c)))
           ((member u '("year" "years") :test #'string=)
            (cons :year (dt-truncate-count c)))
           ((member u '("hour" "hours") :test #'string=)
            (cons :hour (dt-truncate-count c)))
           ((member u '("minute" "minutes") :test #'string=)
            (cons :minute (dt-truncate-count c)))
           ((member u '("second" "seconds") :test #'string=)
            (cons :second c))
           (t nil))))
      (t nil))))

(defun dt-apply-modifier (day secs mod)
  "Apply one modifier descriptor to the (DAY SECS) state, returning the new
(DAY . SECS) state cons, or NIL when MOD cannot be applied."
  (let ((kind (car mod))
        (n (cdr mod)))
    (cond
      ((eq kind :day) (dt-mkstate (+ day n) secs))
      ((eq kind :hour) (dt-mkstate day (+ secs (* (float n 1.0d0) 3600.0d0))))
      ((eq kind :minute) (dt-mkstate day (+ secs (* (float n 1.0d0) 60.0d0))))
      ((eq kind :second) (dt-mkstate day (+ secs (float n 1.0d0))))
      ((eq kind :month) (dt-mkstate (dt-shift-ymd day n 0) secs))
      ((eq kind :year) (dt-mkstate (dt-shift-ymd day 0 n) secs))
      ((eq kind :start-of-day) (dt-mkstate day 0.0d0))
      ((eq kind :start-of-month)
       (multiple-value-bind (y m d) (dt-civil-from-days day)
         (declare (ignore d))
         (dt-mkstate (dt-days-from-civil y m 1) 0.0d0)))
      ((eq kind :start-of-year)
       (multiple-value-bind (y m d) (dt-civil-from-days day)
         (declare (ignore m d))
         (dt-mkstate (dt-days-from-civil y 1 1) 0.0d0)))
      ((eq kind :weekday)
       (dt-mkstate (+ day (mod (- n (mod (+ day 4) 7)) 7)) secs))
      (t (dt-mkstate day secs)))))

(defun dt-base-state (v unixp)
  "Resolve the base time value V into a (DAY . SECS) state, or NIL when V is not
a valid time value.  An INTEGER/REAL is a Julian day number, unless UNIXP is
true (SQLite's 'unixepoch' modifier), in which case it is a Unix timestamp;
anything else is read as a timestring."
  (cond
    ((or (integerp v) (floatp v))
     (let ((x (if (integerp v) (float v 1.0d0) v)))
       (if (not (finite-double-p x))
           nil
           (if unixp
               (multiple-value-bind (d rem) (floor x 86400.0d0)
                 (dt-mkstate d rem))
               (dt-from-julian x)))))
    (t (dt-parse-timestring (sql-to-text v)))))

(defun dt-resolve (base mod-texts)
  "Parse BASE and apply MOD-TEXTS strictly left-to-right.  Returns (DAY . SECS)
or NIL when anything about the date could not be resolved (SQLite NULL)."
  (let* ((texts (mapcar #'sql-to-text mod-texts))
         (mods (mapcar #'dt-parse-modifier texts)))
    (when (member nil mods) (return-from dt-resolve nil))
    (let* ((first-unix (and texts
                            (let ((tk (dt-tokenize (first texts))))
                              (and (= (length tk) 1)
                                   (string= (first tk) "unixepoch")))))
           (state (dt-base-state base first-unix)))
      (when (null state) (return-from dt-resolve nil))
      (dolist (m mods state)
        (let ((next (dt-apply-modifier (car state) (cdr state) m)))
          (unless next (return-from dt-resolve nil))
          (setq state next))))))

;;; --- STRFTIME rendering -----------------------------------------------------

(defun dt-format-spec (spec y m d hh mi ss wd yd day secs)
  "Render one STRFTIME conversion SPEC; an unsupported SPEC keeps '%SPEC'."
  (cond
    ((char= spec #\Y) (dt-int-pad y 4))
    ((char= spec #\m) (dt-int-pad m 2))
    ((char= spec #\d) (dt-int-pad d 2))
    ((char= spec #\H) (dt-int-pad hh 2))
    ((char= spec #\M) (dt-int-pad mi 2))
    ((char= spec #\S) (dt-int-pad (floor ss) 2))
    ((char= spec #\j) (dt-int-pad yd 3))
    ((char= spec #\w) (dt-int-pad wd 1))
    ((char= spec #\%) "%")
    ((char= spec #\f)
     (let* ((whole (floor ss))
            (ms (min 999 (floor (+ (* 1000.0d0 (- ss (float whole 1.0d0))) 0.5d0)))))
       (concatenate 'string (dt-int-pad whole 2) "." (dt-int-pad ms 3))))
    ((char= spec #\s) (dt-int-pad (+ (* day 86400) (floor secs)) 1))
    ((char= spec #\T)
     (concatenate 'string (dt-int-pad hh 2) ":" (dt-int-pad mi 2) ":"
                  (dt-int-pad (floor ss) 2)))
    ((char= spec #\F)
     (concatenate 'string (dt-int-pad y 4) "-" (dt-int-pad m 2) "-"
                  (dt-int-pad d 2)))
    ((char= spec #\R)
     (concatenate 'string (dt-int-pad hh 2) ":" (dt-int-pad mi 2)))
    ((or (char= spec #\I) (char= spec #\l))
     (let ((h12 (mod hh 12)))
       (dt-int-pad (if (= h12 0) 12 h12) 2)))
    ((or (char= spec #\p) (char= spec #\P))
     (let ((s (if (< hh 12) "AM" "PM")))
       (if (char= spec #\p) s (string-downcase s))))
    (t (concatenate 'string "%" (make-string 1 :initial-element spec)))))

(defun dt-format (fmt day secs)
  "Expand the SQLite strftime format string FMT against the resolved state."
  (multiple-value-bind (y m d hh mi ss wd yd) (dt-resolved day secs)
    (let* ((n (length fmt))
           (out nil)
           (i 0))
      (do ()
          ((>= i n))
        (let ((c (char fmt i)))
          (if (and (char= c #\%) (< (1+ i) n))
              (progn
                (push (dt-format-spec (char fmt (1+ i)) y m d hh mi ss wd yd day secs)
                      out)
                (incf i 2))
              (progn
                (push (make-string 1 :initial-element c) out)
                (incf i)))))
      (let ((parts (nreverse out)))
        (if (null parts) "" (apply #'concatenate 'string parts))))))

;;; --- the two public entry points -------------------------------------------

(defun builtin-null-arg-p (args)
  "True when any argument in ARGS is SQL NULL (NULL propagation pre-check)."
  (dolist (a args nil)
    (when (sql-null-p a) (return-from builtin-null-arg-p t))))

(defun fn-date (args)
  "DATE(timestring [, modifier ...]) -> 'YYYY-MM-DD' TEXT, or NULL.
Wrong arity is an error; NULL or unparseable input yields NULL."
  (require-min-args "date" args 1)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let ((state (dt-resolve (first args) (rest args))))
            (if (null state)
                +sql-null+
                (multiple-value-bind (y m d) (dt-civil-from-days (car state))
                  (concatenate 'string (dt-int-pad y 4) "-" (dt-int-pad m 2) "-"
                               (dt-int-pad d 2)))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "date(): ~A" e))))))

(defun fn-strftime (args)
  "STRFTIME(format, timestring [, modifier ...]) -> TEXT, or NULL.
The format string is only expanded, never parsed as a date; an unknown
conversion is copied through verbatim."
  (require-min-args "strftime" args 2)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let ((state (dt-resolve (second args) (cddr args))))
            (if (null state)
                +sql-null+
                (dt-format (sql-to-text (first args)) (car state) (cdr state))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "strftime(): ~A" e))))))

(defun fn-datetime (args)
  "DATETIME(timestring [, modifier ...]) -> 'YYYY-MM-DD HH:MM:SS' TEXT, or NULL."
  (require-min-args "datetime" args 1)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let ((state (dt-resolve (first args) (rest args))))
            (if (null state)
                +sql-null+
                (dt-format "%Y-%m-%d %H:%M:%S" (car state) (cdr state))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "datetime(): ~A" e))))))

(defun fn-time (args)
  "TIME(timestring [, modifier ...]) -> 'HH:MM:SS' TEXT, or NULL."
  (require-min-args "time" args 1)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let ((state (dt-resolve (first args) (rest args))))
            (if (null state)
                +sql-null+
                (dt-format "%H:%M:%S" (car state) (cdr state))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "time(): ~A" e))))))

(defun fn-julianday (args)
  "JULIANDAY(timestring [, modifier ...]) -> REAL Julian day number, or NULL."
  (require-min-args "julianday" args 1)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let ((state (dt-resolve (first args) (rest args))))
            (if (null state)
                +sql-null+
                (+ (- (float +dt-unix-epoch-jd+ 1.0d0) 0.5d0)
                   (float (car state) 1.0d0)
                   (/ (cdr state) 86400.0d0))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "julianday(): ~A" e))))))

(defun fn-unixepoch (args)
  "UNIXEPOCH(timestring [, modifier ...]) -> INTEGER seconds (or REAL with 'subsec'), or NULL."
  (require-min-args "unixepoch" args 1)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let* ((mods (rest args))
                 (subsec (some (lambda (m)
                                 (and (stringp m) (string-equal m "subsec")))
                               mods))
                 (filt-mods (remove-if (lambda (m)
                                         (and (stringp m) (string-equal m "subsec")))
                                       mods))
                 (state (dt-resolve (first args) filt-mods)))
            (if (null state)
                +sql-null+
                (let ((secs (+ (* (car state) 86400.0d0) (cdr state))))
                  (if subsec secs (floor secs)))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "unixepoch(): ~A" e))))))


(defun dt-days-in-month (y m)
  "Number of days in month M (1..12) of proleptic Gregorian year Y."
  (cond ((= m 2)
         (if (and (= (mod y 4) 0)
                  (or (/= (mod y 100) 0) (= (mod y 400) 0)))
             29
             28))
        ((member m '(4 6 9 11)) 30)
        (t 31)))

(defun dt-timediff-add-ym (y m d dy dm)
  "Shift (Y M D) by (DY DM) months with SQLite's day-overflow normalization."
  (let* ((mtot (+ (* y 12) (1- m) (* dy 12) dm))
         (ny (floor mtot 12))
         (nm (1+ (mod mtot 12)))
         (dim (dt-days-in-month ny nm))
         (nd d))
    (when (> nd dim)
      (decf nd dim)
      (incf nm)
      (when (> nm 12)
        (setq nm 1)
        (incf ny)))
    (values ny nm nd)))

(defun dt-ms-of-day (secs)
  "Convert seconds-of-day SECS to integer milliseconds matching SQLite's 3-digit
fractional truncation/rounding (e.g. .5005 -> 500, .5006 -> 501, .9999 -> 999)."
  (let* ((isec (floor secs))
         (ms (min 999 (round (* (- secs isec) 1000.0d0)))))
    (+ (* isec 1000) ms)))

(defun dt-ymd-ms-after-p (y1 m1 d1 ms1 y2 m2 d2 ms2)
  (or (> y1 y2)
      (and (= y1 y2)
           (or (> m1 m2)
               (and (= m1 m2)
                    (or (> d1 d2)
                        (and (= d1 d2) (> ms1 ms2))))))))

(defun fn-timediff (args)
  "TIMEDIFF(a, b) -> '±YYYY-MM-DD HH:MM:SS.SSS' TEXT, or NULL (SQLite 3.53.1)."
  (require-exact-args "timediff" args 2)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let ((sa (dt-resolve (first args) nil))
                (sb (dt-resolve (second args) nil)))
            (if (or (null sa) (null sb))
                +sql-null+
                (multiple-value-bind (ya ma da) (dt-civil-from-days (car sa))
                  (multiple-value-bind (yb mb db) (dt-civil-from-days (car sb))
                    (let* ((msa (dt-ms-of-day (cdr sa)))
                           (msb (dt-ms-of-day (cdr sb)))
                           (neg (dt-ymd-ms-after-p yb mb db msb ya ma da msa))
                           (sign (if neg "-" "+"))
                           (dy (if neg (- yb ya) (- ya yb)))
                           (dm (if neg (- mb ma) (- ma mb))))
                      (when (< dm 0)
                        (incf dm 12)
                        (decf dy))
                      (let ((ay yb) (am mb) (ad db))
                        (loop
                          (multiple-value-setq (ay am ad)
                            (dt-timediff-add-ym yb mb db (if neg (- dy) dy) (if neg (- dm) dm)))
                          (unless (if neg
                                      (dt-ymd-ms-after-p ya ma da msa ay am ad msb)
                                      (dt-ymd-ms-after-p ay am ad msb ya ma da msa))
                            (return))
                          (if (> dm 0)
                              (decf dm)
                              (progn (decf dy) (setq dm 11))))
                        (let* ((day-a (dt-days-from-civil ya ma da))
                               (day-adj (dt-days-from-civil ay am ad))
                               (dd (if neg (- day-adj day-a) (- day-a day-adj)))
                               (dms (if neg (- msb msa) (- msa msb))))
                          (when (< dms 0)
                            (incf dms 86400000)
                            (decf dd))
                          (multiple-value-bind (hrs r1) (floor dms 3600000)
                            (multiple-value-bind (mins r2) (floor r1 60000)
                              (multiple-value-bind (isec ms) (floor r2 1000)
                                (format nil "~A~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D.~3,'0D"
                                        sign dy dm dd hrs mins isec ms)))))))))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "timediff(): ~A" e))))))
