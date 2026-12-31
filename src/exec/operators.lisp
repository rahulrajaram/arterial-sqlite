(in-package #:asql.exec)
;;; Volcano-style execution operators over in-memory rows (M1)
;;;
;;; A query is executed as a pipeline of operators:
;;;   build-from (seq-scan / sub-query scan / nested-loop or hash join)
;;;     -> filter (WHERE) -> aggregate (GROUP BY / HAVING) -> project
;;;     -> distinct -> sort (ORDER BY) -> limit/offset
;;;
;;; Rows are simple-vectors of SQL values.  A *rowframe* carries the column
;;; names/aliases visible for a row, grouped per table instance (*colgroup*).

;;;; ---------------------------------------------------------------------------
;;;; Frames & scopes
;;;; ---------------------------------------------------------------------------

(defstruct colgroup alias names values)
(defstruct rowframe groups)
;; EXCLUDED holds the proposed row of an INSERT ... ON CONFLICT DO UPDATE as a
;; colgroup whose alias is "excluded", so excluded.<col> resolves without ever
;; shadowing the unqualified column names of the conflicting row.
;; WIN holds the per-row hash table of precomputed window function values
;; (window call node -> value); NIL outside the projection of a windowed query,
;; which is what makes a window call anywhere else a loud misuse error.
(defstruct ectx frame outers db params agg excluded win)
(defstruct rsource groups rows)
(defstruct colref-node gi ci)          ; (group index, column index) inside a frame
(defstruct gbucket rep rows)
(defstruct orow values base-frame agg)

;;; ---------------------------------------------------------------------------
;;; Common table expressions (WITH)
;;; ---------------------------------------------------------------------------
;;;
;;; *CTE-ENV* is an alist of (NAME . (COLUMN-NAMES . ROWS)) for the CTEs of the
;;; statement being executed.  WITH materialises each CTE into it in order, so a
;;; later CTE (and the main query) can read the earlier ones.  The CTEs live only
;;; in this dynamic binding: nothing is written to the catalog.

(defvar *cte-env* nil
  "Alist of (NAME . (COLUMN-NAMES . ROWS)) for the WITH clauses in scope.")

(defun cte-lookup (name)
  "The materialised CTE named NAME in the current WITH scope, or NIL."
  (let ((p (assoc name *cte-env* :test #'string=)))
    (and p (cdr p))))

(defun row->frame (groups row)
  "Build a rowframe from the source GROUPS metadata and a combined ROW vector."
  (let ((off 0)
        (cgs nil))
    (dolist (g groups (make-rowframe :groups (nreverse cgs)))
      (let* ((alias (car g))
             (names (cdr g))
             (n (length names))
             (vals (make-array n)))
        (dotimes (i n)
          (setf (aref vals i) (aref row (+ off i))))
        (push (make-colgroup :alias alias :names names :values vals) cgs)
        (incf off n)))))

(defun make-null-vector (n)
  (make-array n :initial-element +sql-null+))

(defun rsource-width (rs)
  (let ((w 0))
    (dolist (g (rsource-groups rs) w)
      (incf w (length (cdr g))))))

(defun concat-rows (a b)
  (let* ((la (length a))
         (lb (length b))
         (out (make-array (+ la lb))))
    (dotimes (i la) (setf (aref out i) (aref a i)))
    (dotimes (i lb) (setf (aref out (+ la i)) (aref b i)))
    out))

;;;; ---------------------------------------------------------------------------
;;;; Column resolution
;;;; ---------------------------------------------------------------------------

(defun group-find-name (g name)
  (let ((names (colgroup-names g))
        (n (length (colgroup-names g))))
    (dotimes (i n nil)
      (when (string= (aref names i) name) (return i)))))

(defparameter *using-group-alias*
  "$using"
  "Alias of the synthetic column group holding the merged columns of
JOIN ... USING.  It is not a legal SQL identifier, so no user table can collide
with it; a qualified reference can therefore never address the merged values.")

(defun frame-lookup (frame table name)
  "Return (GROUP . INDEX) for TABLE.NAME in FRAME, or NIL.
An unqualified name first resolves to the JOIN ... USING merged column, which
holds COALESCE(left.c, right.c) as SQLite requires."
  (let ((matches nil)
        (merged nil))
    (dolist (g (rowframe-groups frame))
      (when (or (null table)
                (and (colgroup-alias g) (string= (colgroup-alias g) table)))
        (let ((i (group-find-name g name)))
          (when i
            (if (and (null table)
                     (stringp (colgroup-alias g))
                     (string= (colgroup-alias g) *using-group-alias*))
                (setq merged (cons g i))
                (push (cons g i) matches))))))
    (cond (merged merged)
          ((null matches) nil)
          ((null (cdr matches))
           (car matches))
          ((null table)
           (error 'sql-runtime-error :code "42702"
                  :message (format nil "ambiguous column name: ~A" name)))
          (t (car matches)))))

(defun resolve-column (ec table name)
  "Resolve TABLE.NAME (TABLE may be NIL) to (values VALUES-VECTOR INDEX)."
  (let ((exc (ectx-excluded ec)))
    (when (and exc table (string-equal table "excluded"))
      (let ((i (group-find-name exc name)))
        (if i
            (return-from resolve-column (values (colgroup-values exc) i))
            (error 'sql-runtime-error :code "42703"
                   :message (format nil "no such column: ~A.~A" table name))))))
  (let ((hit (frame-lookup (ectx-frame ec) table name)))
    (when hit
      (return-from resolve-column (values (colgroup-values (car hit)) (cdr hit))))
    (dolist (f (ectx-outers ec))
      (let ((h (frame-lookup f table name)))
        (when h
          (return-from resolve-column (values (colgroup-values (car h)) (cdr h))))))
    (error 'sql-runtime-error :code "42703"
           :message (format nil "no such column: ~A"
                            (if table
                                (concatenate 'string table "." name)
                                name)))))

;;;; ---------------------------------------------------------------------------
;;;; Aggregates
;;;; ---------------------------------------------------------------------------

(defparameter *aggregate-names*
  '("count" "sum" "avg" "total" "min" "max" "group_concat"))

(defun aggregate-func-node-p (e)
  "True when E is an aggregate function call node (not a scalar MIN/MAX and not
a window function call: `SUM(x) OVER (...)' is evaluated by the window engine
over the window frame, never by the GROUP BY aggregation)."
  (and (func-expr-p e)
       (null (func-expr-over e))
       (let ((nm (string-downcase (func-expr-name e)))
             (nargs (length (func-expr-args e))))
         (cond ((string= nm "count") (or (func-expr-star e) (= nargs 1)))
               ((member nm '("sum" "avg" "total") :test #'string=)
                (= nargs 1))
               ((string= nm "group_concat")
                (or (= nargs 1) (= nargs 2)))
               ((member nm '("min" "max") :test #'string=) (= nargs 1))
               (t nil)))))

(defun collect-agg-nodes (stmt)
  "All aggregate call nodes appearing in the SELECT list, HAVING or ORDER BY."
  (let ((acc nil))
    (labels ((scan (e)
               (when e
                 (walk-expr (lambda (x)
                              (when (aggregate-func-node-p x)
                                (pushnew x acc :test #'eq)))
                            e))))
      (dolist (it (stmt-select-columns stmt)) (scan (select-item-expr it)))
      (scan (stmt-select-having stmt))
      (dolist (oi (stmt-select-order-by stmt)) (scan (order-item-expr oi))))
    (nreverse acc)))

(defun aggregate-filter-rows (node rows groups db params outers)
  "The rows of ROWS accepted by the FILTER (WHERE ...) clause of aggregate NODE.
A row is accumulated only when the predicate is SQL-truthy (NULL, FALSE and 0
are all excluded).  The predicate is evaluated per input row with that row's
columns in scope; aggregate calls inside it are refused loudly, exactly as
SQLite forbids them (an aggregate cannot be nested in a FILTER)."
  (let ((fil (func-expr-filter node)))
    (when (null fil) (return-from aggregate-filter-rows rows))
    (walk-expr (lambda (x)
                 (when (aggregate-func-node-p x)
                   (error 'sql-runtime-error :code "42803"
                          :message "misuse of aggregate function in FILTER clause")))
               fil)
    (let ((kept nil))
      (dolist (r rows)
        (let ((ec (make-ectx :frame (row->frame groups r) :outers outers
                             :db db :params params)))
          (when (sql-truthy-p (eval-expr fil ec)) (push r kept))))
      (nreverse kept))))

(defun compute-aggregate (node rows groups db params outers)
  "Evaluate aggregate call NODE over the group's ROWS."
  (let ((nm (string-downcase (func-expr-name node)))
        (distinct (func-expr-distinct node))
        (star (func-expr-star node)))
    (setq rows (aggregate-filter-rows node rows groups db params outers))
    (when (and distinct (/= (length (func-expr-args node)) 1))
      (error 'sql-runtime-error
             :message "DISTINCT aggregates must have exactly one argument"))
    (cond
      ((string= nm "count")
       (if star
           (length rows)
           (let ((arg (first (func-expr-args node)))
                 (cnt 0)
                 (seen (make-hash-table :test 'equal)))
             (dolist (r rows)
               (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                     :db db :params params))
                      (v (eval-expr arg ec)))
                 (unless (sql-null-p v)
                   (if distinct
                       (let ((k (sql-value-key v)))
                         (unless (nth-value 1 (gethash k seen))
                           (setf (gethash k seen) t)
                           (incf cnt)))
                       (incf cnt)))))
             cnt)))
      ((string= nm "group_concat")
       (let ((arg (first (func-expr-args node)))
             (sep-expr (second (func-expr-args node)))
             (cnt 0)
             (parts nil)
             (seen (make-hash-table :test 'equal)))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (let ((k (sql-value-key v)))
                 (when (or (not distinct) (not (nth-value 1 (gethash k seen))))
                   (when distinct (setf (gethash k seen) t))
                   ;; The separator is evaluated in the same per-row context as
                   ;; the value; a NULL separator contributes no text.
                   (when (> cnt 0)
                     (if sep-expr
                         (let ((sv (eval-expr sep-expr ec)))
                           (unless (sql-null-p sv)
                             (push (sql-to-text sv) parts)))
                         (push "," parts)))
                   (push (sql-to-text v) parts)
                   (incf cnt))))))
         (if (= cnt 0)
             +sql-null+
             (apply #'concatenate 'string (nreverse parts)))))
      ((or (string= nm "sum") (string= nm "avg") (string= nm "total"))
       (let ((arg (first (func-expr-args node)))
             (total +sql-null+)
             (cnt 0)
             (seen (make-hash-table :test 'equal)))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (let ((k (sql-value-key v)))
                 (when (or (not distinct) (not (nth-value 1 (gethash k seen))))
                   (when distinct (setf (gethash k seen) t))
                   (setq total (if (sql-null-p total)
                                   v
                                   (sql-arith :add total v)))
                   (incf cnt))))))
         (cond ((string= nm "total") (if (= cnt 0) 0.0d0 (sql-to-float total)))
               ((string= nm "avg")
                (if (= cnt 0)
                    +sql-null+
                    (/ (sql-to-float total) (float cnt 1.0d0))))
               (t total))))
      ((or (string= nm "min") (string= nm "max"))
       (let ((arg (first (func-expr-args node)))
             (best +sql-null+)
             (ismin (string= nm "min")))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (if (sql-null-p best)
                   (setq best v)
                   (let ((c (sql-value-compare v best)))
                     (when (if ismin (< c 0) (> c 0)) (setq best v)))))))
         best))
      (t (error 'sql-unsupported-error
                :message (format nil "aggregate function ~A is not supported" nm))))))

(defun apply-join (parts)
  (if (null parts)
      ""
      (let ((out (first parts)))
        (dolist (p (rest parts) out)
          (setq out (concatenate 'string out "," p))))))

;;;; ---------------------------------------------------------------------------
;;;; Helpers for the core built-in scalar functions
;;;; ---------------------------------------------------------------------------

(defun wrong-arg-count (name)
  "Signal the standard wrong-arity runtime error for function NAME."
  (error 'sql-runtime-error
         :message (format nil "wrong number of arguments to function ~A()"
                          (string-downcase name))))

(defun require-exact-args (name args n)
  (unless (= (length args) n) (wrong-arg-count name)))

(defun require-min-args (name args n)
  (when (< (length args) n) (wrong-arg-count name)))

(defun finite-double-p (x)
  "True when X is a float that is neither NaN nor an infinity."
  (and (floatp x)
       (/= #x7ff (logand (ash (double-to-u64-bits (float x 1.0d0)) -52) #x7ff))))

(defun strict-string-number (s)
  "Parse S as a complete numeric literal (optional surrounding whitespace,
optional sign, digits/fraction/exponent).  Returns a DOUBLE-FLOAT, or NIL when
the whole string is not numeric -- unlike PARSE-NUMERIC-PREFIX this rejects
trailing junk such as \"2.5abc\"."
  (let* ((n (length s))
         (i 0)
         (j n))
    (do () ((or (>= i j) (not (sql-ws-p (char s i))))) (incf i))
    (do () ((or (<= j i) (not (sql-ws-p (char s (1- j)))))) (decf j))
    (when (>= i j) (return-from strict-string-number nil))
    (let ((start i)
          (digits 0))
      (when (or (char= (char s i) #\-) (char= (char s i) #\+)) (incf i))
      (do () ((or (>= i j) (not (digit-char-p (char s i)))))
        (incf i) (incf digits))
      (when (and (< i j) (char= (char s i) #\.))
        (incf i)
        (do () ((or (>= i j) (not (digit-char-p (char s i)))))
          (incf i) (incf digits)))
      (when (= digits 0) (return-from strict-string-number nil))
      (when (and (< i j) (let ((c (char s i))) (or (char= c #\e) (char= c #\E))))
        (incf i)
        (when (and (< i j) (let ((c (char s i))) (or (char= c #\+) (char= c #\-))))
          (incf i))
        (let ((ed 0))
          (do () ((or (>= i j) (not (digit-char-p (char s i)))))
            (incf i) (incf ed))
          (when (= ed 0) (return-from strict-string-number nil))))
      (unless (= i j) (return-from strict-string-number nil))
      (let ((*read-default-float-format* 'double-float))
        (handler-case
            (let ((v (float (read-from-string (subseq s start i)) 1.0d0)))
              (if (finite-double-p v) v nil))
          (error () nil))))))

(defun math-coerced-number (v)
  "Strict numeric coercion for the SQLite math functions.
INTEGER/REAL pass through; TEXT is numeric only when the whole string parses;
NULL, BLOB and non-finite floats yield NIL."
  (cond ((sql-null-p v) nil)
        ((integerp v) v)
        ((floatp v) (if (finite-double-p v) v nil))
        ((stringp v) (strict-string-number v))
        (t nil)))

(defun bytes-to-upper-hex (buf)
  "Uppercase hex string of the octets in BUF."
  (string-upcase (bytes-to-hex buf)))

(defun char-from-codepoint (code)
  "Character for Unicode code point CODE, or U+FFFD when invalid/unavailable."
  (let ((ch (handler-case
                (and (integerp code) (<= 0 code #x10ffff) (code-char code))
              (error () nil))))
    (or ch (code-char #xfffd))))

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
                       (if (null mm)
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
            (ms (floor (* 1000.0d0 (- ss (float whole 1.0d0))))))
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

(defun jp-fail ()
  (error 'sql-runtime-error :message "malformed JSON"))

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
                           ;; lone high surrogate: substitute, leave the rest
                           (push (char-from-codepoint #xfffd) acc))))
                    ((<= #xdc00 code #xdfff)
                     (push (char-from-codepoint #xfffd) acc))
                    (t (push (char-from-codepoint code) acc)))))
               (t (jp-fail)))))
          ((< (char-code c) #x20) (jp-fail))
          (t (push c acc) (incf i)))))
    (setf (jparse-pos p) i)
    (dt-chars-to-text (nreverse acc))))

(defun jp-text-to-double (text)
  "Convert a validated JSON number TEXT to a double, never signalling."
  (let ((*read-default-float-format* 'double-float))
    (handler-case (float (read-from-string text) 1.0d0)
      (error () (if (and (> (length text) 0) (char= (char text 0) #\-))
                    (u64-bits-to-double #xfff0000000000000)
                    (u64-bits-to-double #x7ff0000000000000))))))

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
          (make-jnode :kind :real :val (jp-text-to-double text) :start i :end k)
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

(defun jp-node->sql (node src)
  "Typed single-path SQL value for NODE, per SQLite json_extract typing."
  (case (jnode-kind node)
    (:string (jnode-val node))
    (:int (jnode-val node))
    (:real (jnode-val node))
    (:true 1)
    (:false 0)
    (:null +sql-null+)
    (:object (subseq src (jnode-start node) (jnode-end node)))
    (:array (subseq src (jnode-start node) (jnode-end node)))
    (t +sql-null+)))

(defun jp-node->json-text (node src)
  "JSON text for the multi-path array result: the ORIGINAL source substring
(SQLite does not reformat), or a synthesised number for the computed '[#]'."
  (if (>= (jnode-start node) 0)
      (subseq src (jnode-start node) (jnode-end node))
      (dt-int-pad (jnode-val node) 1)))

(defun fn-json-extract (args)
  "JSON_EXTRACT(json [, path ...]) -> typed value (one path) or a JSON array
TEXT (two or more paths).  Malformed JSON and malformed paths are errors; NULL
arguments propagate to NULL before any parsing."
  (require-min-args "json_extract" args 2)
  (if (builtin-null-arg-p args)
      +sql-null+
      (handler-case
          (let* ((src (sql-to-text (first args)))
                 (paths (rest args))
                 (root (json-parse-document src)))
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
                            firstp nil))
                    out))))
        (asql-error (c) (error c))
        (error (e) (error 'sql-runtime-error
                          :message (format nil "json_extract(): ~A" e))))))

;;;; ---------------------------------------------------------------------------
;;;; Scalar functions
;;;; ---------------------------------------------------------------------------

(defun scalar-func (name args)
  (setq name (string-downcase name))
  (cond
    ((string= name "abs")
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (let ((n (sql-to-number v)))
             (if (integerp n) (abs n) (abs (sql-to-float n)))))))
    ((string= name "length")
     (let ((v (first args)))
       (cond ((sql-null-p v) +sql-null+)
             ((sql-blob-p v) (length v))
             (t (length (sql-to-text v))))))
    ((string= name "lower")
     (let ((v (first args))) (if (sql-null-p v) +sql-null+ (string-downcase (sql-to-text v)))))
    ((string= name "upper")
     (let ((v (first args))) (if (sql-null-p v) +sql-null+ (string-upcase (sql-to-text v)))))
    ((string= name "coalesce")
     (let ((r +sql-null+))
       (dolist (a args r)
         (unless (sql-null-p a)
           (return-from scalar-func a)))))
    ((string= name "ifnull")
     (let ((a (first args)) (b (second args)))
       (if (sql-null-p a) b a)))
    ((string= name "nullif")
     (let ((a (first args)) (b (second args)))
       (if (sql-null-equal-p a b) +sql-null+ a)))
    ((or (string= name "min") (string= name "max"))
     (when (< (length args) 2)
       (error 'sql-runtime-error
              :message (format nil "wrong number of arguments to ~A()" name)))
     (let ((best (first args))
           (ismin (string= name "min")))
       (dolist (a args)
         (when (sql-null-p a) (return-from scalar-func +sql-null+)))
       (dolist (a (rest args) best)
         (let ((c (sql-value-compare a best)))
           (when (if ismin (< c 0) (> c 0)) (setq best a))))))
    ((string= name "round")
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (let* ((x (sql-to-float v))
                  (n (if (second args) (sql-to-integer (second args)) 0))
                  (scale (expt 10.0d0 n)))
             (/ (float (round (* x scale)) 1.0d0) scale)))))
    ((string= name "version")
     ;; PostgreSQL-style server version banner (names arterial-sql).
     (concatenate 'string
                  "PostgreSQL 15.0 (arterial-sql 1.0) on Common Lisp, "
                  "compiled by Arterial Common Lisp"))
    ((string= name "current_schema")
     "public")
    ((string= name "typeof")
     (let ((v (first args)))
       (cond ((sql-null-p v) "null")
             ((integerp v) "integer")
             ((floatp v) "real")
             ((stringp v) "text")
             ((sql-blob-p v) "blob")
             (t "null"))))
    ((or (string= name "trim") (string= name "ltrim") (string= name "rtrim"))
     (let ((v (first args))
           (cs (second args)))
       (if (sql-null-p v)
           +sql-null+
           (let* ((s (sql-to-text v))
                  (chars (if (or (null cs) (sql-null-p cs))
                             '(#\Space #\Tab #\Newline #\Return)
                             (str-to-charlist (sql-to-text cs)))))
             (cond ((string= name "trim") (string-trim chars s))
                   ((string= name "ltrim") (string-left-trim chars s))
                   (t (string-right-trim chars s)))))))
    ((string= name "substr")
     (let ((v (first args))
           (start (second args))
           (len (third args)))
       (if (or (sql-null-p v) (sql-null-p start) (and len (sql-null-p len)))
           +sql-null+
           (let* ((s (sql-to-text v))
                  (n (length s))
                  (st (sql-to-integer start))
                  (idx (if (>= st 1) (1- st) (max 0 (+ n st)))))
             (if (and len (not (sql-null-p len)))
                 (let ((l (max 0 (sql-to-integer len))))
                   (if (>= idx n) "" (subseq s idx (min n (+ idx l)))))
                 (if (>= idx n) "" (subseq s idx)))))))
    ((string= name "instr")
     (let ((a (first args)) (b (second args)))
       (if (or (sql-null-p a) (sql-null-p b))
           +sql-null+
           (let ((pos (search (sql-to-text b) (sql-to-text a))))
             (if pos (1+ pos) 0)))))
    ((string= name "replace")
     (let ((s (first args))
           (from (second args))
           (to (third args)))
       (when (< (length args) 3)
         (error 'sql-runtime-error
                :message "wrong number of arguments to replace()"))
       (if (or (sql-null-p s) (sql-null-p from) (sql-null-p to))
           +sql-null+
           (let ((ts (sql-to-text s))
                 (tf (sql-to-text from))
                 (tt (sql-to-text to)))
             (if (= 0 (length tf))
                 ts
                 (sql-replace-all ts tf tt))))))
    ;; ---- core built-in functions (P1) ------------------------------------
    ((string= name "group_concat")
     ;; A valid GROUP_CONCAT is evaluated by the aggregate path; reaching the
     ;; scalar path means the argument count is outside 1..2.
     (wrong-arg-count name))
    ((string= name "iif")
     ;; IIF is short-circuited in EVAL-IIF; this is only a safety net.
     (wrong-arg-count name))
    ((or (string= name "printf") (string= name "format"))
     (fn-printf name args))
    ;; P1: SQLite date/time + JSON built-ins.  NAME has already been
    ;; downcased by SCALAR-FUNC, so DATE/Date/date all reach the same clause.
    ((string= name "date") (fn-date args))
    ((string= name "strftime") (fn-strftime args))
    ((string= name "json_extract") (fn-json-extract args))
    ((string= name "hex")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (cond ((sql-null-p v) +sql-null+)
             ((sql-blob-p v) (bytes-to-upper-hex v))
             ((stringp v) (bytes-to-upper-hex (string-to-utf8 v)))
             ((integerp v)
              (bytes-to-upper-hex (string-to-utf8 (format nil "~D" v))))
             ((floatp v)
              (bytes-to-upper-hex (string-to-utf8 (format-sql-float v))))
             (t +sql-null+))))
    ((string= name "unicode")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (cond ((sql-null-p v) +sql-null+)
             ((stringp v)
              (if (= 0 (length v)) +sql-null+ (char-code (char v 0))))
             ((sql-blob-p v)
              (let ((s (handler-case (utf8-to-string v) (error () nil))))
                (if (or (null s) (= 0 (length s)))
                    +sql-null+
                    (char-code (char s 0)))))
             (t (let ((s (sql-to-text v)))
                  (if (= 0 (length s)) +sql-null+ (char-code (char s 0))))))))
    ((string= name "char")
     (let* ((n (length args))
            (s (make-string n))
            (i 0))
       (dolist (a args s)
         (setf (char s i) (char-from-codepoint (sql-to-integer a)))
         (incf i))))
    ((string= name "zeroblob")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (let ((n (sql-to-integer v)))
             (when (> n 16777216)
               (error 'sql-runtime-error :message "string or blob too big"))
             (make-octet-vec (max 0 n) 0)))))
    ((string= name "sqrt")
     (require-exact-args name args 1)
     (let ((num (math-coerced-number (first args))))
       (cond
         ((null num) +sql-null+)
         ((< num 0) +sql-null+)
         (t (handler-case
                (let ((r (sqrt (float num 1.0d0))))
                  (if (finite-double-p r) r +sql-null+))
              (error () +sql-null+))))))
    ((member name '("floor" "ceil" "ceiling") :test #'string=)
     (require-exact-args name args 1)
     (let ((num (math-coerced-number (first args))))
       (cond
         ((null num) +sql-null+)
         ((integerp num) num)
         (t (handler-case
                (let ((r (float (if (string= name "floor")
                                    (floor (float num 1.0d0))
                                    (ceiling (float num 1.0d0)))
                                1.0d0)))
                  (if (finite-double-p r) r +sql-null+))
              (error () +sql-null+))))))
    ((string= name "sign")
     (require-exact-args name args 1)
     (let ((num (math-coerced-number (first args))))
       (cond ((null num) +sql-null+)
             ((< num 0) -1)
             ((> num 0) 1)
             (t 0))))
    ((string= name "mod")
     (require-exact-args name args 2)
     (let ((a (math-coerced-number (first args)))
           (b (math-coerced-number (second args))))
       (cond
         ((or (null a) (null b)) +sql-null+)
         ((= b 0) +sql-null+)
         (t (handler-case
                (let ((r (rem (float a 1.0d0) (float b 1.0d0))))
                  (if (finite-double-p r) r +sql-null+))
              (error () +sql-null+))))))
    (t (error 'sql-runtime-error :code "42883"
              :message (format nil "no such function: ~A" name)))))

(defun eval-iif (e ec)
  "Evaluate IIF(COND, A, B) with short-circuiting: only the taken branch is
evaluated, so IIF(1,'a',no_such_col) does not resolve the untaken column."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 3)
      (wrong-arg-count "iif"))
    (let ((c (eval-expr (first args) ec)))
      (if (sql-truthy-p c)
          (eval-expr (second args) ec)
          (eval-expr (third args) ec)))))

;;;; ---------------------------------------------------------------------------
;;;; Expression evaluation
;;;; ---------------------------------------------------------------------------

(defun db-column-collation (db name table)
  "Declared collation of column NAME (of TABLE when qualified) in DB, or NIL
when it cannot be determined unambiguously."
  (when db
    (let ((found nil) (ambiguous nil) (count 0))
      (maphash
       (lambda (k tbl)
         (declare (ignore k))
         (let* ((tn (asql-table-name tbl))
                (base (let ((dot (position #\. tn :from-end t)))
                        (if dot (subseq tn (1+ dot)) tn))))
           (when (or (null table) (string= base table) (string= tn table))
             (let* ((cols (asql-table-columns tbl))
                    (n (length cols)))
               (dotimes (i n)
                 (let ((c (aref cols i)))
                   (when (string= (colinfo-name c) name)
                     (incf count)
                     (if (null found)
                         (setq found (colinfo-collation c))
                         (unless (string= found (colinfo-collation c))
                           (setq ambiguous t))))))))))
       (asql-db-tables db))
      (if (or ambiguous (zerop count)) nil found))))

(defun expr-collation-name (e db)
  "The collation expression E uses: an explicit COLLATE, else the declared
collation of the column it names, else BINARY."
  (cond ((collate-expr-p e) (collate-expr-collation e))
        ((col-expr-p e)
         (or (db-column-collation db (col-expr-name e) (col-expr-table e)) "BINARY"))
        (t "BINARY")))

(defun expr-explicit-collation (e)
  "The collation an explicit COLLATE node carries, or NIL."
  (and (collate-expr-p e) (collate-expr-collation e)))

(defun compare-collation (db left right)
  "Collation of `LEFT <op> RIGHT': an explicit COLLATE wins (left first), then
the declared collation of a named column, else BINARY."
  (or (expr-explicit-collation left)
      (expr-explicit-collation right)
      (let ((lc (and (col-expr-p left)
                     (db-column-collation db (col-expr-name left) (col-expr-table left))))
            (rc (and (col-expr-p right)
                     (db-column-collation db (col-expr-name right) (col-expr-table right)))))
        (cond ((and lc (not (string= lc "BINARY"))) lc)
              ((and rc (not (string= rc "BINARY"))) rc)
              (t "BINARY")))))

(defun nocase-join-p (on using db)
  "True when a hash join under this ON / USING clause would compare a NOCASE
collated column through a collation-blind hash key."
  (or (and on
           (let ((found nil))
             (walk-expr (lambda (x)
                          (when (and (col-expr-p x)
                                     (not (string= (or (db-column-collation
                                                        db (col-expr-name x)
                                                        (col-expr-table x))
                                                       "BINARY")
                                                   "BINARY")))
                            (setq found t)))
                        on)
             found))
      (and using
           (some (lambda (nm)
                   (not (string= (or (db-column-collation db nm nil) "BINARY")
                                 "BINARY")))
                 using))))

(defun eval-expr (e ec)
  (cond
    ((lit-expr-p e)
     (let ((v (lit-expr-value e))) (if (eq v :null) +sql-null+ v)))
    ((collate-expr-p e) (eval-expr (collate-expr-arg e) ec))
    ((col-expr-p e)
     (multiple-value-bind (vals idx) (resolve-column ec (col-expr-table e) (col-expr-name e))
       (aref vals idx)))
    ((colref-node-p e)
     (let ((g (nth (colref-node-gi e) (rowframe-groups (ectx-frame ec)))))
       (aref (colgroup-values g) (colref-node-ci e))))
    ((unary-expr-p e)
     (let ((v (eval-expr (unary-expr-arg e) ec)))
       (case (unary-expr-op e)
         (:neg (sql-negate v))
         (:plus (if (sql-null-p v) +sql-null+ (sql-to-number v)))
         (:not (sql-not v))
         (t (error 'sql-runtime-error
                   :message (format nil "unknown unary operator ~S" (unary-expr-op e)))))))
    ((binary-expr-p e)
     (let ((op (binary-expr-op e)))
       (cond
         ((eq op :and)
          (sql-and (eval-expr (binary-expr-left e) ec) (eval-expr (binary-expr-right e) ec)))
         ((eq op :or)
          (sql-or (eval-expr (binary-expr-left e) ec) (eval-expr (binary-expr-right e) ec)))
         (t
          (let ((l (eval-expr (binary-expr-left e) ec))
                (r (eval-expr (binary-expr-right e) ec)))
            (cond ((eq op :concat) (sql-concat l r))
                  ((member op '(:add :sub :mul :div :mod)) (sql-arith op l r))
                  ((member op '(:eq :ne :lt :le :gt :ge))
                   (sql-compare-op op l r
                                   (compare-collation (ectx-db ec)
                                                      (binary-expr-left e)
                                                      (binary-expr-right e))))
                  (t (error 'sql-runtime-error
                            :message (format nil "unknown operator ~S" op)))))))))
    ((func-expr-p e)
     (if (string= (string-downcase (func-expr-name e)) "iif")
         (eval-iif e ec)
         (eval-func e ec)))
    ((case-expr-p e) (eval-case e ec))
    ((cast-expr-p e) (sql-cast (eval-expr (cast-expr-arg e) ec) (cast-expr-type e)))
    ((between-expr-p e)
     (let* ((v (eval-expr (between-expr-arg e) ec))
            (lo (eval-expr (between-expr-low e) ec))
            (hi (eval-expr (between-expr-high e) ec))
            (coll (compare-collation (ectx-db ec) (between-expr-arg e) (between-expr-low e)))
            (r (sql-and (sql-compare-op :ge v lo coll) (sql-compare-op :le v hi coll))))
       (if (between-expr-not-p e) (sql-not r) r)))
    ((in-expr-p e) (eval-in e ec))
    ((like-expr-p e)
     (let* ((v (eval-expr (like-expr-arg e) ec))
            (p (eval-expr (like-expr-pattern e) ec))
            (r (if (like-expr-glob-p e)
                   (sql-glob v p)
                   (let ((esc (if (like-expr-escape e)
                                  (eval-expr (like-expr-escape e) ec)
                                  nil)))
                     (sql-like v p esc)))))
       (cond ((sql-null-p r) +sql-null+)
             ((like-expr-not-p e) (- 1 r))
             (t r))))
    ((is-null-expr-p e)
     (let ((v (eval-expr (is-null-expr-arg e) ec)))
       (if (eq (sql-null-p v) (not (is-null-expr-not-p e))) 1 0)))
    ((is-distinct-expr-p e)
     (let* ((a (eval-expr (is-distinct-expr-left e) ec))
            (b (eval-expr (is-distinct-expr-right e) ec))
            (same (sql-null-equal-p a b)))
       (if (is-distinct-expr-not-p e) (if same 1 0) (if same 0 1))))
    ((exists-expr-p e)
     (let* ((rows (nth-value 1 (exec-select (exists-expr-query e) (ectx-db ec)
                                            (ectx-params ec) ec)))
            (r (if rows 1 0)))
       (if (exists-expr-not-p e) (- 1 r) r)))
    ((subquery-expr-p e)
     (let ((rows (nth-value 1 (exec-select (subquery-expr-query e) (ectx-db ec)
                                           (ectx-params ec) ec))))
       (if rows (aref (first rows) 0) +sql-null+)))
    ((param-expr-p e)
     (let ((idx (param-expr-index e))
           (params (ectx-params ec)))
       (cond ((null idx) (error 'sql-unsupported-error
                                :message "positional ? parameters are not supported"))
             ((or (null params) (> idx (length params)))
              (error 'sql-runtime-error :code "42P02"
                     :message (format nil "no value supplied for parameter $~D" idx)))
             (t (aref params (1- idx))))))
    (t (error 'sql-unsupported-error
              :message (format nil "cannot evaluate expression ~S" e)))))

(defun eval-func (e ec)
  (if (func-expr-over e)
      ;; A window call is only ever evaluated from the precomputed per-row table
      ;; the window engine attaches to the projection context.  Anywhere else
      ;; (WHERE, GROUP BY, HAVING, JOIN ON, LIMIT, ORDER BY, an aggregate
      ;; argument, ...) it is a misuse, exactly as in SQLite.
      (let ((win (ectx-win ec)))
        (unless win
          (error 'sql-runtime-error :code "42803"
                 :message (format nil "misuse of window function ~A()"
                                  (string-downcase (func-expr-name e)))))
        (multiple-value-bind (v found) (gethash e win)
          (if found v +sql-null+)))
      (if (aggregate-func-node-p e)
          (let ((agg (ectx-agg ec)))
            (unless agg
              (error 'sql-runtime-error :code "42803"
                     :message (format nil "misuse of aggregate function ~A()"
                                      (func-expr-name e))))
            (multiple-value-bind (v found) (gethash e agg)
              (if found v +sql-null+)))
          (let ((args nil))
            (dolist (a (func-expr-args e))
              (push (eval-expr a ec) args))
            (scalar-func (func-expr-name e) (nreverse args))))))

(defun eval-case (e ec)
  (let ((operand (case-expr-operand e)))
    (if operand
        (let ((ov (eval-expr operand ec)))
          (dolist (w (case-expr-whens e))
            (let ((tv (eval-expr (car w) ec)))
              (when (and (not (sql-null-p ov))
                         (not (sql-null-p tv))
                         (= 0 (sql-value-compare
                               ov tv
                               (compare-collation (ectx-db ec) operand (car w)))))
                (return-from eval-case (eval-expr (cdr w) ec)))))
          (if (case-expr-else e) (eval-expr (case-expr-else e) ec) +sql-null+))
        (progn
          (dolist (w (case-expr-whens e))
            (let ((tv (eval-expr (car w) ec)))
              (when (sql-truthy-p tv)
                (return-from eval-case (eval-expr (cdr w) ec)))))
          (if (case-expr-else e) (eval-expr (case-expr-else e) ec) +sql-null+)))))

(defun eval-in (e ec)
  (let* ((v (eval-expr (in-expr-arg e) ec))
         (notp (in-expr-not-p e))
         (coll (expr-collation-name (in-expr-arg e) (ectx-db ec)))
         (found nil)
         (has-null nil)
         (empty nil))
    (if (in-expr-query e)
        (let ((rows (nth-value 1 (exec-select (in-expr-query e) (ectx-db ec)
                                              (ectx-params ec) ec))))
          (when (null rows) (setq empty t))
          (dolist (r rows)
            (let ((rv (aref r 0)))
              (cond ((sql-null-p rv) (setq has-null t))
                    ((and (not (sql-null-p v))
                          (= 0 (sql-value-compare v rv coll)))
                     (setq found t))))))
        (let ((items (in-expr-items e)))
          (when (null items) (setq empty t))
          (dolist (it items)
            (let ((rv (eval-expr it ec)))
              (cond ((sql-null-p rv) (setq has-null t))
                    ((and (not (sql-null-p v))
                          (= 0 (sql-value-compare v rv coll)))
                     (setq found t)))))))
    (cond
      (empty (if notp 1 0))
      ((sql-null-p v) +sql-null+)
      (found (if notp 0 1))
      (has-null +sql-null+)
      (t (if notp 1 0)))))

;;;; ---------------------------------------------------------------------------
;;;; FROM clause: sequential scans, sub-queries, joins
;;;; ---------------------------------------------------------------------------

;;; --- equi-join analysis (hash join) --------------------------------------
;;;
;;; A join whose ON clause is a conjunction containing at least one equality
;;; between a column of the left source and a column of the right source is
;;; executed as a hash join: the right side is bucketed on the key values (rows
;;; holding a NULL key are never bucketed, since NULL = NULL is unknown) and
;;; every left row probes its bucket.  Buckets keep the right source's order, so
;;; the emitted row order is identical to the nested-loop join.  Any remaining
;;; ON conjuncts are still evaluated on the combined row, which keeps three
;;; valued logic exact.  Non-equi predicates and complex ON clauses keep the
;;; nested-loop fallback.

(defun expr-column-free-p (e)
  "True when E mentions no column (and no subquery): it is constant per query."
  (let ((free t))
    (walk-expr (lambda (x)
                 (when (or (col-expr-p x)
                           (colref-node-p x)
                           (exists-expr-p x)
                           (subquery-expr-p x)
                           (and (in-expr-p x) (in-expr-query x)))
                   (setq free nil)))
               e)
    free))

(defun combined-group-offsets (groups)
  "Vector of the combined-row offset at which each group of GROUPS starts."
  (let ((offs (make-array (length groups)))
        (pos 0)
        (i 0))
    (dolist (g groups offs)
      (setf (aref offs i) pos)
      (incf pos (length (cdr g)))
      (incf i))))

(defun col-expr-side (e groups offs width-left)
  "Locate a plain column expression E inside the join's combined GROUPS.
Returns (values POS SIDE) with POS an offset into the left/right row vector and
SIDE :left or :right; (values nil :ambiguous) when several groups match, and
NIL when E is not a plain column or matches nothing."
  (unless (col-expr-p e) (return-from col-expr-side nil))
  (let ((table (col-expr-table e))
        (name (col-expr-name e))
        (matches 0)
        (hit nil)
        (i 0))
    (dolist (g groups)
      (when (or (null table) (and (car g) (string= (car g) table)))
        (let ((names (cdr g))
              (found nil))
          (dotimes (k (length names))
            (when (string= (aref names k) name)
              (setq found k)
              (return)))
          (when found
            (incf matches)
            (when (= matches 1) (setq hit (cons (aref offs i) found))))))
      (incf i))
    (cond ((= matches 0) nil)
          ((> matches 1) (values nil :ambiguous))
          (t (let ((pos (+ (car hit) (cdr hit))))
               (if (< pos width-left)
                   (values pos :left)
                   (values (- pos width-left) :right)))))))

(defun analyze-join-on (on groups offs width-left)
  "Decompose ON into hashable equi-join keys plus a residual predicate list.
Returns (KEYS RESIDUAL) as a two-element list, or NIL when the nested-loop
join must be used.  A single list value is returned (not multiple values) so
the result can be destructured safely on every implementation."
  (when (null on) (return-from analyze-join-on nil))
  (let ((keys nil)
        (residual nil))
    (dolist (c (conjuncts on))
      (let ((handled nil)
            (bail nil))
        (when (and (binary-expr-p c) (eq (binary-expr-op c) :eq))
          (multiple-value-bind (lpos lside)
              (col-expr-side (binary-expr-left c) groups offs width-left)
            (multiple-value-bind (rpos rside)
                (col-expr-side (binary-expr-right c) groups offs width-left)
              (if (or (eq lside :ambiguous) (eq rside :ambiguous))
                  (setq bail t)
                  (when (and lside rside (not (eq lside rside)))
                    (push (if (eq lside :left)
                              (cons lpos rpos)
                              (cons rpos lpos))
                          keys)
                    (setq handled t))))))
        (when bail (return-from analyze-join-on nil))
        (unless handled (push c residual))))
    (when (null keys) (return-from analyze-join-on nil))
    (list (nreverse keys) (nreverse residual))))

(defun join-key (row keys left-side-p)
  "Hash key for ROW over KEYS.  Returns (values KEY T), or (values NIL NIL) when
any key column holds NULL (NULL = NULL is unknown, so such a row never joins).
A single-key join hashes the value key itself, so a numeric key needs no
wrapper cons at all; multi-key joins hash the list of value keys."
  (if (null (cdr keys))
      (let ((v (aref row (if left-side-p
                             (car (car keys))
                             (cdr (car keys))))))
        (if (sql-null-p v) (values nil nil) (values (sql-value-key v) t)))
      (let ((vals nil))
        (dolist (k keys)
          (let ((v (aref row (if left-side-p (car k) (cdr k)))))
            (when (sql-null-p v) (return-from join-key (values nil nil)))
            (push (sql-value-key v) vals)))
        (values (nreverse vals) t))))

(defun hash-join-rows (lrows rrows keys residual groups outers db params jtype
                       lwidth rwidth)
  "Hash equi-join of LROWS and RROWS on KEYS; RESIDUAL conjuncts re-checked.
JTYPE is :inner, :left, :right or :full.  Rows of the preserved side that find
no partner are emitted NULL-padded on the other side, exactly like the
nested-loop join."
  (let* ((nr (length rrows))
         (rrowv (coerce rrows 'vector))
         (rmatched (make-array nr :initial-element nil))
         (ht (make-hash-table :test 'equal :size (max 16 nr)))
         (null-left (make-null-vector lwidth))
         (null-right (make-null-vector rwidth))
         (residual-expr (when residual (make-and-list residual)))
         (acc nil))
    ;; build side: the right rows, bucketed by key (a row with a NULL key is
    ;; never bucketed: NULL = NULL is unknown, so it can never join)
    (dotimes (i nr)
      (let ((rr (aref rrowv i)))
        (multiple-value-bind (k ok) (join-key rr keys nil)
          (when ok (push (cons i rr) (gethash k ht))))))
    ;; restore right-source order inside each bucket (never mutate during maphash)
    (let ((bkeys nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k bkeys)) ht)
      (dolist (k bkeys)
        (setf (gethash k ht) (nreverse (gethash k ht)))))
    ;; probe side: the left source, in order
    (dolist (lr lrows)
      (let ((matched nil))
        (multiple-value-bind (k ok) (join-key lr keys t)
          (when ok
            (dolist (pair (gethash k ht))
              (let ((combined (concat-rows lr (cdr pair))))
                (when (or (null residual-expr)
                          (sql-truthy-p
                           (eval-expr residual-expr
                                      (make-ectx :frame (row->frame groups combined)
                                                 :outers outers :db db :params params))))
                  (setq matched t)
                  (setf (aref rmatched (car pair)) t)
                  (push combined acc))))))
        (when (and (member jtype '(:left :full)) (not matched))
          (push (concat-rows lr null-right) acc))))
    ;; unmatched right rows, in right-source order (RIGHT / FULL joins)
    (when (member jtype '(:right :full))
      (dotimes (i nr)
        (unless (aref rmatched i)
          (push (concat-rows null-left (aref rrowv i)) acc))))
    (nreverse acc)))

(defun nested-loop-join (lrows rrows on groups outers db params jtype
                         lwidth rwidth)
  "Nested-loop join of LROWS and RROWS testing ON on the combined row.
Handles inner and outer joins whose ON clause is not an equi-join."
  (let* ((nr (length rrows))
         (rrowv (coerce rrows 'vector))
         (rmatched (make-array nr :initial-element nil))
         (null-left (make-null-vector lwidth))
         (null-right (make-null-vector rwidth))
         (acc nil))
    (dolist (lr lrows)
      (let ((matched nil))
        (dotimes (i nr)
          (let* ((combined (concat-rows lr (aref rrowv i))))
            (when (or (null on)
                      (sql-truthy-p
                       (eval-expr on (make-ectx :frame (row->frame groups combined)
                                                :outers outers :db db :params params))))
              (setq matched t)
              (setf (aref rmatched i) t)
              (push combined acc))))
        (when (and (member jtype '(:left :full)) (not matched))
          (push (concat-rows lr null-right) acc))))
    (when (member jtype '(:right :full))
      (dotimes (i nr)
        (unless (aref rmatched i)
          (push (concat-rows null-left (aref rrowv i)) acc))))
    (nreverse acc)))

;;; --- JOIN ... USING ------------------------------------------------------
;;;
;;; USING (c1, c2, ...) is shorthand for the join condition
;;; `left.c1 = right.c1 AND ...' (NULL never matches NULL, like SQLite).  It
;;; also merges the joined columns: an unqualified reference to c1 in the
;;; enclosing query reads COALESCE(left.c1, right.c1), which is why a
;;; RIGHT JOIN ... USING (k) reports the right row's k when the left side was
;;; NULL-padded.  The merged values live in one synthetic column group whose
;;; alias (*USING-GROUP-ALIAS*) no SQL identifier can name, so qualified
;;; references still address the two original copies.

(defun using-group-p (g)
  "True when G (an rsource group entry) is a JOIN ... USING merged group."
  (and (consp g)
       (stringp (car g))
       (string= (car g) *using-group-alias*)))

(defun rsource-column-position (groups name)
  "Absolute column position of NAME inside the rows described by GROUPS.
A merged USING column wins over the per-table copies.  Returns (values POS T),
or (values NIL NIL) when NAME is not present exactly once."
  (let ((pos 0)
        (merged nil)
        (matches 0)
        (hit nil))
    (dolist (g groups)
      (let* ((names (cdr g))
             (n (length names))
             (found nil))
        (dotimes (k n)
          (when (string= (aref names k) name) (setq found k) (return)))
        (when found
          (if (using-group-p g)
              (setq merged (+ pos found))
              (progn (incf matches)
                     (when (= matches 1) (setq hit (+ pos found)))))))
      (incf pos (length (cdr g))))
    (cond (merged (values merged t))
          ((= matches 1) (values hit t))
          (t (values nil nil)))))

(defun using-join-keys (l r using)
  "Equi-join key positions (LEFT-POS . RIGHT-POS) for JOIN ... USING (USING)."
  (let ((keys nil))
    (dolist (c using (nreverse keys))
      (multiple-value-bind (lp lok) (rsource-column-position (rsource-groups l) c)
        (multiple-value-bind (rp rok) (rsource-column-position (rsource-groups r) c)
          (unless (and lok rok)
            (error 'sql-runtime-error :code "42703"
                   :message (format nil "cannot join using column ~A - column not present in both tables"
                                    c)))
          (push (cons lp rp) keys))))))

(defun add-using-group (rows lwidth lgroups rgroups using keys)
  "Extend joined ROWS with the COALESCE values of the USING columns.
KEYS are the (LEFT-POS . RIGHT-POS) column positions of USING.  Returns
(values NEW-ROWS NEW-GROUPS), NEW-GROUPS being LGROUPS and RGROUPS followed by
the synthetic merged column group."
  (let ((names (coerce using 'vector))
        (n (length using))
        (positions (coerce keys 'vector))
        (new-rows nil))
    (dolist (row rows)
      (let ((merged (make-array n)))
        (dotimes (i n)
          (let* ((lv (aref row (car (aref positions i))))
                 (rv (aref row (+ lwidth (cdr (aref positions i))))))
            (setf (aref merged i) (if (sql-null-p lv) rv lv))))
        (push (concat-rows row merged) new-rows)))
    (values (nreverse new-rows)
            (append lgroups rgroups
                    (list (cons *using-group-alias* names))))))

;;; --- NATURAL JOIN --------------------------------------------------------
;;;
;;; `NATURAL JOIN' is `JOIN ... USING (c1, c2, ...)' where the USING column list
;;; is every column name the two inputs have in common.  Which names those are
;;; depends on the run-time schemas of the inputs (a subquery, a CTE or a
;;; parenthesised join on the right has no parse-time schema), so the list is
;;; computed here from the materialised RSOURCEs and then fed through the USING
;;; machinery unchanged: same NULL-sensitive key comparison, same merged
;;; COALESCE column group, same NULL-extended outer rows.

(defun rsource-column-name-list (rs)
  "The distinct column names of RSOURCE RS, in first-occurrence order."
  (let ((seen (make-hash-table :test 'equal))
        (out nil))
    (dolist (g (rsource-groups rs) (nreverse out))
      (let ((names (cdr g)))
        (dotimes (i (length names))
          (let* ((nm (aref names i))
                 (k (string-downcase nm)))
            (unless (gethash k seen)
              (setf (gethash k seen) t)
              (push nm out))))))))

(defun natural-join-columns (l r)
  "The column names shared by RSOURCEs L and R (a NATURAL join's USING list).
Names are matched case-insensitively, reported once each and in left-table
column order; an empty list means the join degenerates to a cross join."
  (let ((rn (make-hash-table :test 'equal)))
    (dolist (nm (rsource-column-name-list r))
      (setf (gethash (string-downcase nm) rn) t))
    (remove-if-not (lambda (nm) (gethash (string-downcase nm) rn))
                   (rsource-column-name-list l))))

;;;; ---------------------------------------------------------------------------
;;;; pg_catalog: minimal PostgreSQL introspection tables
;;;; ---------------------------------------------------------------------------
;;;
;;; These are virtual tables: they exist only for reads, are derived from the
;;; live catalog on every query (so newly created tables and indexes show up
;;; immediately) and are addressed either as `pg_catalog.NAME' or unqualified.

(defparameter *pg-type-catalog*
  '((16 "bool") (17 "bytea") (20 "int8") (21 "int2") (23 "int4")
    (25 "text") (700 "float8") (701 "float4") (705 "unknown")
    (1043 "varchar") (1082 "date") (1083 "time") (1114 "timestamp")
    (1184 "timestamptz") (1700 "numeric"))
  "pg_catalog.pg_type contents as (oid typname) pairs.")

(defparameter *pg-namespace-catalog*
  '((11 "pg_catalog") (2200 "public"))
  "pg_catalog.pg_namespace contents as (oid nspname) pairs.")

(defparameter *pg-catalog-table-names*
  '("pg_class" "pg_namespace" "pg_type")
  "Virtual tables this build serves under the pg_catalog schema.")

(defun pg-catalog-name-p (name)
  (and (stringp name)
       (member name *pg-catalog-table-names* :test #'string=)
       t))

(defun pg-catalog-ref-p (schema name)
  "True when (SCHEMA . NAME) addresses a virtual pg_catalog table."
  (and (pg-catalog-name-p name)
       (or (null schema) (string= schema "pg_catalog"))
       t))

(defun pg-real-schema-name-p (schema)
  "True when SCHEMA may name a user table (unqualified or the public schema)."
  (or (null schema) (string= schema "public")))

(defun pg-class-rows (db)
  "Dynamic pg_catalog.pg_class rows: (oid relname relkind) for tables/indexes."
  (let ((tn nil) (in nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k tn)) (asql-db-tables db))
    (maphash (lambda (k v) (declare (ignore v)) (push k in)) (asql-db-indexes db))
    (setq tn (sort tn #'string<)
          in (sort in #'string<))
    (let ((rows nil)
          (oid 16384))
      (dolist (n tn) (push (vector oid n "r") rows) (incf oid))
      (dolist (n in) (push (vector oid n "i") rows) (incf oid))
      (nreverse rows))))

(defun pg-catalog-table (db name)
  "Return (values COLUMN-NAMES ROWS) for the virtual table NAME (or NIL)."
  (cond
    ((string= name "pg_type")
     (values '("oid" "typname")
             (mapcar (lambda (p) (vector (first p) (second p)))
                     *pg-type-catalog*)))
    ((string= name "pg_namespace")
     (values '("oid" "nspname")
             (mapcar (lambda (p) (vector (first p) (second p)))
                     *pg-namespace-catalog*)))
    ((string= name "pg_class")
     (values '("oid" "relname" "relkind") (pg-class-rows db)))
    (t (values nil nil))))

(defun build-from (ref db params outers)
  (cond
    ((table-ref-p ref)
     (let* ((name (table-ref-name ref))
            (schema (asql.sql::table-ref-schema ref))
            (alias (or (table-ref-alias ref) name))
            (cte (and (pg-real-schema-name-p schema) (cte-lookup name)))
            (tbl (and (null cte) (db-schema-visible-p db schema)
                      (find-table db (db-qual-name schema name)))))
       (cond
         (cte
          (make-rsource :groups (list (cons alias (vec-copy (car cte))))
                        :rows (copy-list (cdr cte))))
         (tbl
          (make-rsource :groups (list (cons alias (table-col-name-vec tbl)))
                        :rows (copy-list (asql-table-rows tbl))))
         ((pg-catalog-ref-p schema name)
          (multiple-value-bind (cols rows) (pg-catalog-table db name)
            (if cols
                (make-rsource :groups (list (cons alias (list-to-vec cols)))
                              :rows (copy-list rows))
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "no such table: pg_catalog.~A" name)))))
         (t (error 'sql-runtime-error :code "42P01"
                   :message (format nil "no such table: ~A"
                                    (if (or (null schema) (string= schema "public"))
                                        name
                                        (concatenate 'string schema "." name))))))))
    ((subquery-ref-p ref)
     (let ((inner (make-ectx :frame (make-rowframe :groups nil) :outers outers
                             :db db :params params)))
       (multiple-value-bind (cols rws)
           (exec-select (subquery-ref-query ref) db params inner)
         (make-rsource :groups (list (cons (subquery-ref-alias ref)
                                           (vec-copy cols)))
                       :rows rws))))
    ((join-ref-p ref)
     (let* ((l (build-from (join-ref-left ref) db params outers))
            (r (build-from (join-ref-right ref) db params outers))
            (jtype (join-ref-type ref))
            (natural (join-ref-natural ref))
            (using (join-ref-using ref))
            (lgroups (rsource-groups l))
            (rgroups (rsource-groups r))
            (groups (append lgroups rgroups))
            (lrows (rsource-rows l))
            (rrows (rsource-rows r))
            (lwidth (rsource-width l))
            (rwidth (rsource-width r))
            (on (join-ref-on ref))
            (keys nil)
            (residual nil)
            (plan nil)
            (rows nil))
       ;; A NATURAL join's USING list is the set of common column names, known
       ;; only now that both inputs are materialised.  With no common column it
       ;; stays NIL and the join degenerates to a cross join (never the "column
       ;; not present in both tables" error of an explicit USING).
       (when natural
         (setq using (natural-join-columns l r)))
       (cond
         ((eq jtype :cross)
          (let ((acc nil))
            (dolist (lr lrows)
              (dolist (rr rrows)
                (push (concat-rows lr rr) acc)))
            (setq rows (nreverse acc))))
         (t
          ;; USING supplies the equi-join keys directly; otherwise try to pull
          ;; hashable key pairs out of the ON clause
          (when using
            (setq keys (using-join-keys l r using)))
          (unless keys
            (setq plan (when on
                         (analyze-join-on on groups
                                          (combined-group-offsets groups)
                                          lwidth))
                  keys (car plan)
                  residual (cadr plan)))
          ;; a NOCASE collated column would be compared through a collation-blind
          ;; hash key, so such a join falls back to the nested-loop path
          (when (and keys (nocase-join-p on using db)) (setq keys nil))
          (setq rows (if keys
                         ;; hash equi-join: bucket the right side, probe the left
                         (hash-join-rows lrows rrows keys residual groups
                                         outers db params jtype lwidth rwidth)
                         ;; nested-loop fallback for non-equi / complex ON predicates
                         (nested-loop-join lrows rrows on groups outers db params
                                           jtype lwidth rwidth)))
          ;; a USING join also merges the joined columns for unqualified lookups
          (when using
            (multiple-value-setq (rows groups)
              (add-using-group rows lwidth lgroups rgroups using keys)))))
       (make-rsource :groups groups :rows rows)))
    (t (error 'sql-unsupported-error
              :message (format nil "unsupported FROM item ~S" ref)))))

;;;; ---------------------------------------------------------------------------
;;;; Projection
;;;; ---------------------------------------------------------------------------

(defun select-item-outname (item)
  (or (select-item-alias item)
      (let ((e (select-item-expr item)))
        (cond ((col-expr-p e) (col-expr-name e))
              ((func-expr-p e) (func-expr-name e))
              (t "expr")))))

(defun collect-using-merged (groups)
  "Hash table NAME -> (GROUP-INDEX . COLUMN-INDEX) of the JOIN ... USING
merged columns in GROUPS (later merges shadow earlier ones)."
  (let ((ht (make-hash-table :test 'equal))
        (gi 0))
    (dolist (g groups ht)
      (when (using-group-p g)
        (let ((names (cdr g)))
          (dotimes (ci (length names))
            (setf (gethash (aref names ci) ht) (cons gi ci)))))
      (incf gi))))

(defun expand-projection (items groups)
  "Expand `*` / `t.*` items.  Returns an alist of (EXPR . OUTPUT-NAME).
An unqualified `*` reports each JOIN ... USING merged column once, with the
merged COALESCE value, at the position of its first copy (like SQLite)."
  (let ((out nil)
        (merged (collect-using-merged groups)))
    (dolist (it items (nreverse out))
      (let ((e (select-item-expr it)))
        (if (star-expr-p e)
            (let ((tbl (star-expr-table e))
                  (emitted (make-hash-table :test 'equal))
                  (gidx 0))
              (dolist (g groups)
                (let* ((names (cdr g))
                       (n (length names)))
                  (unless (and (null tbl) (using-group-p g))
                    (when (or (null tbl)
                              (and (car g) (string= (car g) tbl)))
                      (dotimes (i n)
                        (let ((nm (aref names i)))
                          (multiple-value-bind (mpm mergep)
                              (if tbl (values nil nil) (gethash nm merged))
                            (cond
                              ((and mergep (nth-value 1 (gethash nm emitted))) nil)
                              (mergep
                               (setf (gethash nm emitted) t)
                               (push (cons (make-colref-node :gi (car mpm)
                                                             :ci (cdr mpm))
                                           nm)
                                     out))
                              (t
                               (push (cons (make-colref-node :gi gidx :ci i) nm)
                                     out))))))))
                  (incf gidx))))
            (push (cons e (select-item-outname it)) out))))))

;;;; ---------------------------------------------------------------------------
;;;; ORDER BY / DISTINCT / LIMIT
;;;; ---------------------------------------------------------------------------

(defun order-nulls-effective (dir nulls)
  (or nulls (if (eq dir :desc) :last :first)))

(defun order-compare-values (a b dir nulls &optional coll)
  (let ((an (sql-null-p a))
        (bn (sql-null-p b)))
    (cond ((and an bn) 0)
          (an (if (eq (order-nulls-effective dir nulls) :first) -1 1))
          (bn (if (eq (order-nulls-effective dir nulls) :first) 1 -1))
          (t (let ((c (sql-value-compare a b coll)))
               (if (eq dir :desc) (- c) c))))))

(defun compare-key-lists (ka kb order-items &optional colls)
  (do ((ia ka (cdr ia))
       (ib kb (cdr ib))
       (oi order-items (cdr oi))
       (co colls (cdr co)))
      ((or (null oi) (null ia)) 0)
    (let ((c (order-compare-values (car ia) (car ib)
                                   (order-item-dir (car oi))
                                   (order-item-nulls (car oi))
                                   (car co))))
      (unless (= c 0) (return-from compare-key-lists c)))))

(defun order-keys-for (rec outnames order-items db params outers)
  "ORDER BY key values for one projected row record.
Output column names take precedence over base-table columns, so the projection
group forms the innermost frame and the base frame an outer one."
  (order-key-values (orow-values rec) outnames (orow-base-frame rec)
                    (orow-agg rec) order-items db params outers))

(defun order-key-values (rowvals outnames baseframe agg order-items db params outers)
  "ORDER BY key values for one output row (ROWVALS over OUTNAMES).
BASEFRAME / AGG are NIL for rows that have no underlying scan (compound
selects).  A bare integer ORDER BY term is a 1-based output column position,
exactly like SQLite."
  (let* ((outgroup (make-colgroup :alias nil :names outnames :values rowvals))
         (frame (make-rowframe :groups (list outgroup)))
         (ec (make-ectx :frame frame
                        :outers (if baseframe (cons baseframe outers) outers)
                        :db db :params params
                        :agg agg)))
    (mapcar (lambda (oi)
              (let* ((e (order-item-expr oi))
                     (pos (order-positional-index e outnames)))
                (if pos (aref rowvals pos) (eval-expr e ec))))
            order-items)))

(defun order-positional-index (e outnames)
  "0-based output column index when E is a bare integer ORDER BY term.
Signals a loud error when the position is out of range (SQLite does too)."
  (when (and (lit-expr-p e) (integerp (lit-expr-value e)))
    (let ((n (lit-expr-value e)))
      (when (or (< n 1) (> n (length outnames)))
        (error 'sql-runtime-error :code "42601"
               :message (format nil "ORDER BY term out of range: ~D" n)))
      (1- n))))

(defun sort-pairs-by-keys (pairs order-items &optional colls)
  "Stable sort of (ROW . KEYS) PAIRS by KEYS under ORDER-ITEMS."
  (stable-sort pairs
               (lambda (x y)
                 (< (compare-key-lists (cdr x) (cdr y) order-items colls) 0))))

(defun sort-records (records outnames order-items db params outers)
  (let ((pairs nil)
        (colls (mapcar (lambda (oi) (expr-collation-name (order-item-expr oi) db))
                       order-items)))
    (dolist (r records)
      (push (cons r (order-keys-for r outnames order-items db params outers)) pairs))
    (let ((out nil))
      (dolist (p (sort-pairs-by-keys (nreverse pairs) order-items colls) (nreverse out))
        (push (car p) out)))))

(defun sort-value-rows (rows outnames order-items db params outers)
  "Sort plain row vectors (compound-select output) with the ORDER BY machinery.
Rows have no underlying scan, so only output columns are visible."
  (let ((pairs nil)
        (colls (mapcar (lambda (oi) (expr-collation-name (order-item-expr oi) db))
                       order-items)))
    (dolist (r rows)
      (push (cons r (order-key-values r outnames nil nil order-items db params outers))
            pairs))
    (let ((out nil))
      (dolist (p (sort-pairs-by-keys (nreverse pairs) order-items colls) (nreverse out))
        (push (car p) out)))))

(defun apply-limit-offset (records limit offset db params outers)
  "Restrict RECORDS by the LIMIT / OFFSET expressions (evaluated as constants)."
  (when (or limit offset)
    (let* ((empty-ec (make-ectx :frame (make-rowframe :groups nil) :outers outers
                                :db db :params params))
           (lv (if limit (eval-expr limit empty-ec) +sql-null+))
           (ov (if offset (eval-expr offset empty-ec) +sql-null+))
           (off (if (sql-null-p ov) 0 (max 0 (sql-to-integer ov))))
           (lim (if (sql-null-p lv)
                    nil
                    (let ((n (sql-to-integer lv)))
                      (if (< n 0) nil n)))))
      (when (> off 0)
        (setq records (if (>= off (length records)) nil (nthcdr off records))))
      (when (and lim (< lim (length records)))
        (setq records (subseq records 0 lim)))))
  records)

;;;; ---------------------------------------------------------------------------
;;;; Window functions (OVER (...))
;;;; ---------------------------------------------------------------------------
;;;
;;; Window calls are evaluated once per query over the post-WHERE /
;;; post-GROUP-BY / post-HAVING row set -- before DISTINCT and before the
;;; statement level ORDER BY.  Each call is computed for every input row and its
;;; value is materialised into that row's evaluation context (ECTX-WIN) as a
;;; hash table keyed by the call's AST node, so the projection -- and any
;;; expression wrapping the call -- simply reads the precomputed value.
;;;
;;; The input records are never reordered: a window's own ORDER BY only decides
;;; the partition-internal ordering used by the ranking functions and by ROWS
;;; frames.  The output order is decided solely by the statement ORDER BY.

(defun window-func-node-p (e)
  "True when E is a function call carrying an OVER (...) specification."
  (and (func-expr-p e) (not (null (func-expr-over e)))))

(defun expr-has-window-p (e)
  "True when expression E contains a window function call."
  (let ((found nil))
    (when e
      (walk-expr (lambda (x) (when (window-func-node-p x) (setq found t))) e))
    found))

(defun window-misuse (e)
  "Signal SQLite's \"misuse of window function\" runtime error for E."
  (error 'sql-runtime-error :code "42803"
         :message (format nil "misuse of window function ~A()"
                          (string-downcase (func-expr-name e)))))

(defun window-check-misuse (e)
  "Refuse a window call inside E, a clause position where SQLite forbids one."
  (when e
    (walk-expr (lambda (x) (when (window-func-node-p x) (window-misuse x))) e)))

(defun window-check-from (ref)
  "Refuse a window call in a JOIN ... ON predicate of the FROM clause REF."
  (when ref
    (cond ((join-ref-p ref)
           (window-check-misuse (join-ref-on ref))
           (window-check-from (join-ref-left ref))
           (window-check-from (join-ref-right ref)))
          (t nil))))

(defun collect-window-nodes (stmt)
  "The distinct window call nodes of STMT's select list, in order of appearance."
  (let ((acc nil))
    (dolist (it (stmt-select-columns stmt))
      (let ((e (select-item-expr it)))
        (when e
          (walk-expr (lambda (x)
                       (when (window-func-node-p x)
                         (pushnew x acc :test #'eq)))
                     e))))
    (nreverse acc)))

(defun window-agg-arity-ok-p (node)
  "True when NODE names an aggregate that can be evaluated over a window frame
with the argument count it was written with."
  (let ((nm (string-downcase (func-expr-name node)))
        (nargs (length (func-expr-args node))))
    (cond ((string= nm "count") (or (func-expr-star node) (= nargs 1)))
          ((member nm '("sum" "avg" "total") :test #'string=) (= nargs 1))
          ((string= nm "group_concat") (or (= nargs 1) (= nargs 2)))
          ((member nm '("min" "max") :test #'string=) (= nargs 1))
          (t nil))))

(defun window-node-kind (node)
  "The evaluation kind of window call NODE: :row-number, :rank, :dense-rank,
:lag, :lead or :agg.  Unknown names and wrong arities are refused loudly."
  (let ((nm (string-downcase (func-expr-name node))))
    (cond
      ((string= nm "row_number") :row-number)
      ((string= nm "rank") :rank)
      ((string= nm "dense_rank") :dense-rank)
      ((string= nm "lag") :lag)
      ((string= nm "lead") :lead)
      ((window-agg-arity-ok-p node) :agg)
      ((member nm '("count" "sum" "avg" "total" "min" "max" "group_concat")
               :test #'string=)
       (wrong-arg-count nm))
      ((member nm '("first_value" "last_value" "nth_value" "ntile"
                    "percent_rank" "cume_dist") :test #'string=)
       (error 'sql-unsupported-error
              :message (format nil "window function ~A() is not supported" nm)))
      (t (error 'sql-runtime-error :code "42809"
                :message (format nil "~A() may not be used as a window function"
                                 nm))))))

(defun window-validate-frame (node)
  "Static frame checks SQLite reports before any row is scanned."
  (let* ((spec (func-expr-over node))
         (kind (window-spec-frame-kind spec))
         (skind (let ((b (window-spec-start spec)))
                  (and b (window-bound-kind b))))
         (ekind (let ((b (window-spec-end spec)))
                  (and b (window-bound-kind b)))))
    (unless kind (return-from window-validate-frame nil))
    (when (eq skind :unbounded-following)
      (error 'sql-runtime-error :code "42803"
             :message "frame start cannot be UNBOUNDED FOLLOWING"))
    (when (eq ekind :unbounded-preceding)
      (error 'sql-runtime-error :code "42803"
             :message "frame end cannot be UNBOUNDED PRECEDING"))
    (when (and (eq kind :range)
               (or (member skind '(:preceding :following))
                   (member ekind '(:preceding :following))))
      (error 'sql-unsupported-error
             :message "RANGE window frames with numeric offsets are not supported"))
    nil))

(defun window-validate-node (node)
  "Static validation of window call NODE.  Returns its evaluation kind."
  (let ((nm (string-downcase (func-expr-name node)))
        (kind (window-node-kind node)))
    (when (func-expr-distinct node)
      (error 'sql-runtime-error :code "42803"
             :message "DISTINCT is not supported for window functions"))
    (dolist (a (func-expr-args node))
      (when (expr-has-window-p a)
        (error 'sql-runtime-error :code "42803"
               :message "misuse of window function: nested window call")))
    (dolist (e (window-spec-subexprs (func-expr-over node)))
      (when (expr-has-window-p e)
        (error 'sql-runtime-error :code "42803"
               :message "misuse of window function: nested window call")))
    (window-check-misuse (func-expr-filter node))
    (case kind
      ((:row-number :rank :dense-rank)
       (unless (null (func-expr-args node)) (wrong-arg-count nm)))
      ((:lag :lead)
       (let ((n (length (func-expr-args node))))
         (unless (and (>= n 1) (<= n 3)) (wrong-arg-count nm))))
      (t nil))
    (window-validate-frame node)
    kind))

(defun validate-window-usage (stmt)
  "Validate every window call of STMT and refuse window calls in the clauses
that SQLite forbids them in.  Returns the select list's window call nodes."
  (let ((wins (collect-window-nodes stmt)))
    (window-check-misuse (stmt-select-where stmt))
    (dolist (e (stmt-select-group-by stmt)) (window-check-misuse e))
    (window-check-misuse (stmt-select-having stmt))
    (dolist (oi (stmt-select-order-by stmt))
      (window-check-misuse (order-item-expr oi)))
    (window-check-misuse (stmt-select-limit stmt))
    (window-check-misuse (stmt-select-offset stmt))
    (window-check-from (stmt-select-from stmt))
    (dolist (w wins) (window-validate-node w))
    wins))

(defun window-frame-offset-error (start-p)
  (error 'sql-runtime-error :code "42803"
         :message (if start-p
                      "frame starting offset must be a non-negative integer"
                      "frame ending offset must be a non-negative integer")))

(defun window-integer-arg (v start-p)
  "V as a non-negative integer window offset, or a loud error."
  (cond ((integerp v) (if (>= v 0) v (window-frame-offset-error start-p)))
        ((and (floatp v) (finite-double-p v) (>= v 0.0d0)
              (= v (float (truncate v) 1.0d0)))
         (truncate v))
        (t (window-frame-offset-error start-p))))

(defun window-bound-offset (bound start-p db params)
  "The non-negative integer offset of an `N PRECEDING' / `N FOLLOWING' bound."
  (let ((raw (eval-expr (window-bound-expr bound)
                        (make-ectx :frame (make-rowframe :groups nil)
                                   :db db :params params))))
    (window-integer-arg raw start-p)))

(defun window-order-keys (ec order-items)
  "The window ORDER BY key values of one input row."
  (mapcar (lambda (oi) (eval-expr (order-item-expr oi) ec)) order-items))

(defun window-same-key-p (ka kb)
  "True when the two window ORDER BY key vectors are peers.  Peer equality is
direction- and NULLS-order-agnostic and uses SQL value equivalence (NULL equals
NULL, 1 equals 1.0)."
  (and (= (length ka) (length kb))
       (every (lambda (a b)
                (cond ((and (sql-null-p a) (sql-null-p b)) t)
                      ((or (sql-null-p a) (sql-null-p b)) nil)
                      (t (= 0 (sql-value-compare a b)))))
              ka kb)))

(defun window-partition-groups (ecv partition)
  "Row-index lists, one per partition, in first-appearance order."
  (let ((n (length ecv)))
    (if (null partition)
        (let ((all nil))
          (dotimes (i n) (push i all))
          (list (nreverse all)))
        (let ((tbl (make-hash-table :test 'equal))
              (keys nil))
          (dotimes (i n)
            (let* ((ec (aref ecv i))
                   (key (mapcar (lambda (e) (sql-value-key (eval-expr e ec)))
                                partition)))
              (if (nth-value 1 (gethash key tbl))
                  (push i (gethash key tbl))
                  (progn (setf (gethash key tbl) (list i))
                         (push key keys)))))
          (let ((out nil))
            (dolist (k (nreverse keys) (nreverse out))
              (push (nreverse (gethash k tbl)) out)))))))

(defun window-sort-partition (grp okeys order-items)
  "Stable sort of the row indices GRP of one partition by the window ORDER BY.
Ties keep the incoming row order, so a ROWS frame over duplicate keys follows
the input order rather than an unspecified one."
  (if (null order-items)
      (coerce grp 'vector)
      (coerce (stable-sort (copy-list grp)
                           (lambda (a b)
                             (< (compare-key-lists (aref okeys a) (aref okeys b)
                                                   order-items)
                                0)))
              'vector)))

(defun window-peer-info (perm okeys)
  "Peer-group data for the sorted partition PERM.  Returns three vectors
indexed by position: the first and last position of the current row's peer
group, and the 1-based dense-rank of that group."
  (let* ((n (length perm))
         (pstart (make-array n :initial-element 0))
         (pend (make-array n :initial-element 0))
         (dense (make-array n :initial-element 0))
         (group 0)
         (p 0))
    (when (null okeys)
      ;; no window ORDER BY: every row of the partition is a peer of every other
      (dotimes (k n)
        (setf (aref pstart k) 0
              (aref pend k) (1- n)
              (aref dense k) 1))
      (return-from window-peer-info (values pstart pend dense)))
    (do ()
        ((>= p n))
      (let ((q0 p))
        (do ()
            ((or (>= (1+ p) n)
                 (not (window-same-key-p (aref okeys (aref perm p))
                                         (aref okeys (aref perm (1+ p)))))))
          (incf p))
        (incf group)
        (do ((k q0 (1+ k)))
            ((> k p))
          (setf (aref pstart k) q0
                (aref pend k) p
                (aref dense k) group))
        (incf p)))
    (values pstart pend dense)))

(defun window-frame-bounds (p n pstart pend fkind skind ekind soff eoff has-order)
  "Inclusive frame bounds (values START END) for the row at position P of a
partition of N rows.  START > END denotes the empty frame."
  (let (s e)
    (cond
      ((null fkind)
       ;; no explicit frame: the whole partition without a window ORDER BY, and
       ;; RANGE UNBOUNDED PRECEDING TO CURRENT ROW (= up to the last peer) with
       ;; one, exactly like SQLite.
       (setq s 0
             e (if has-order (aref pend p) (1- n))))
      ((eq fkind :rows)
       (setq s (cond ((eq skind :unbounded-preceding) 0)
                     ((eq skind :current-row) p)
                     ((eq skind :preceding) (- p soff))
                     (t (+ p soff)))
             e (cond ((eq ekind :unbounded-following) (1- n))
                     ((eq ekind :current-row) p)
                     ((eq ekind :preceding) (- p eoff))
                     (t (+ p eoff)))))
      (t                                    ; :range (no numeric offsets)
       (setq s (if (eq skind :current-row) (aref pstart p) 0)
             e (if (eq ekind :unbounded-following) (1- n) (aref pend p)))))
    (setq s (max 0 s)
          e (min (1- n) e))
    (values s e)))

(defun window-arg-vectors (node ecv)
  "One vector per argument expression of NODE, holding that expression's value
for every input row (indexed by row index)."
  (let ((n (length ecv))
        (out nil))
    (dolist (a (func-expr-args node) (nreverse out))
      (let ((v (make-array n :initial-element +sql-null+)))
        (unless (star-expr-p a)
          (dotimes (i n)
            (setf (aref v i) (eval-expr a (aref ecv i)))))
        (push v out)))))

(defun window-filter-vector (node ecv)
  "1/0 vector of the aggregate's FILTER (WHERE ...) predicate per row, or NIL."
  (let ((fil (func-expr-filter node)))
    (when fil
      (let* ((n (length ecv))
             (v (make-array n :initial-element 0)))
        (dotimes (i n)
          (setf (aref v i) (if (sql-truthy-p (eval-expr fil (aref ecv i))) 1 0)))
        v))))

(defun window-aggregate-over-frame (node perm s e argvecs filtvec)
  "Evaluate aggregate NODE over the frame positions S..E of the sorted
partition PERM, reusing the exact SQLite aggregate semantics of
COMPUTE-AGGREGATE (NULLs ignored, COUNT over an empty frame = 0, AVG always
REAL, SUM/AVG/MIN/MAX over an empty or all-NULL frame = NULL)."
  (let* ((nm (string-downcase (func-expr-name node)))
         (star (func-expr-star node))
         (a0 (first argvecs))
         (a1 (second argvecs))
         (cnt 0)
         (total +sql-null+)
         (best +sql-null+)
         (parts nil))
    (do ((q s (1+ q)))
        ((> q e))
      (let* ((ri (aref perm q))
             (skip (and filtvec (= 0 (aref filtvec ri)))))
        (unless skip
          (cond
            ((string= nm "count")
             (if star
                 (incf cnt)
                 (unless (sql-null-p (aref a0 ri)) (incf cnt))))
            ((string= nm "min")
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (if (sql-null-p best)
                     (setq best v)
                     (when (< (sql-value-compare v best) 0) (setq best v))))))
            ((string= nm "max")
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (if (sql-null-p best)
                     (setq best v)
                     (when (> (sql-value-compare v best) 0) (setq best v))))))
            ((string= nm "group_concat")
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (when (> cnt 0)
                   (if a1
                       (let ((sv (aref a1 ri)))
                         (unless (sql-null-p sv) (push (sql-to-text sv) parts)))
                       (push "," parts)))
                 (push (sql-to-text v) parts)
                 (incf cnt))))
            (t                          ; sum / avg / total
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (setq total (if (sql-null-p total) v (sql-arith :add total v)))
                 (incf cnt))))))))
    (cond
      ((string= nm "count") cnt)
      ((member nm '("min" "max") :test #'string=) best)
      ((string= nm "group_concat")
       (if (= cnt 0)
           +sql-null+
           (apply #'concatenate 'string (nreverse parts))))
      ((string= nm "total") (if (= cnt 0) 0.0d0 (sql-to-float total)))
      ((string= nm "avg")
       (if (= cnt 0) +sql-null+ (/ (sql-to-float total) (float cnt 1.0d0))))
      (t total))))

(defun window-lag-offset (node ecv i)
  "The non-negative integer offset of the LAG/LEAD call NODE at row I."
  (let ((v (eval-expr (second (func-expr-args node)) (aref ecv i))))
    (window-integer-arg v nil)))

(defun window-value-at (node kind p n perm pstart pend dense ekind
                        fkind skind soff eoff has-order argvecs filtvec
                        offvec ecv)
  "The value of window call NODE for the row at position P of its partition."
  (cond
    ((eq kind :row-number) (1+ p))
    ((eq kind :rank) (1+ (aref pstart p)))
    ((eq kind :dense-rank) (aref dense p))
    ((or (eq kind :lag) (eq kind :lead))
     (let* ((args (func-expr-args node))
            (off (if offvec (aref offvec (aref perm p)) 1))
            (tpos (if (eq kind :lag) (- p off) (+ p off))))
       (cond ((and (>= tpos 0) (< tpos n))
              (aref (first argvecs) (aref perm tpos)))
             ((third args)               ; default, evaluated lazily
              (eval-expr (third args) (aref ecv (aref perm p))))
             (t +sql-null+))))
    (t
     (multiple-value-bind (s e)
         (window-frame-bounds p n pstart pend fkind skind ekind soff eoff
                              has-order)
       (window-aggregate-over-frame node perm s e argvecs filtvec)))))

(defun compute-one-window (node ecv db params)
  "The per-row values of window call NODE, as a vector indexed by row index."
  (let* ((kind (window-validate-node node))
         (spec (func-expr-over node))
         (partition (window-spec-partition spec))
         (order-items (window-spec-order-by spec))
         (fkind (window-spec-frame-kind spec))
         (sb (window-spec-start spec))
         (eb (window-spec-end spec))
         (skind (and sb (window-bound-kind sb)))
         (ekind (and eb (window-bound-kind eb)))
         (soff (if (member skind '(:preceding :following))
                   (window-bound-offset sb t db params)
                   0))
         (eoff (if (member ekind '(:preceding :following))
                   (window-bound-offset eb nil db params)
                   0))
         (nrows (length ecv))
         (out (make-array nrows :initial-element +sql-null+))
         (okeys (when order-items
                  (let ((v (make-array nrows)))
                    (dotimes (i nrows)
                      (setf (aref v i)
                            (window-order-keys (aref ecv i) order-items)))
                    v)))
         (argkind (or (eq kind :agg) (eq kind :lag) (eq kind :lead)))
         (argvecs (when argkind (window-arg-vectors node ecv)))
         (filtvec (when (eq kind :agg) (window-filter-vector node ecv)))
         (offvec (when (and (or (eq kind :lag) (eq kind :lead))
                            (second (func-expr-args node)))
                   (let ((v (make-array nrows)))
                     (dotimes (i nrows)
                       (setf (aref v i) (window-lag-offset node ecv i)))
                     v))))
    (dolist (grp (window-partition-groups ecv partition))
      (let ((perm (window-sort-partition grp okeys order-items)))
        (multiple-value-bind (pstart pend dense)
            (window-peer-info perm okeys)
          (let ((n (length perm)))
            (do ((p 0 (1+ p)))
                ((>= p n))
              (setf (aref out (aref perm p))
                    (window-value-at node kind p n perm pstart pend dense ekind
                                     fkind skind soff eoff (and order-items t)
                                     argvecs filtvec offvec ecv)))))))
    out))

(defun compute-window-values (nodes row-ecs db params)
  "Evaluate every window call in NODES over the per-row contexts ROW-ECS.
Returns a list of hash tables (window node -> value), one per row, parallel to
ROW-ECS; NIL when NODES is empty."
  (when nodes
    (let* ((nrows (length row-ecs))
           (ecv (coerce row-ecs 'vector))
           (mapsv (make-array nrows)))
      (dotimes (i nrows)
        (setf (aref mapsv i) (make-hash-table :test 'eq)))
      (dolist (node nodes)
        (let ((vals (compute-one-window node ecv db params)))
          (dotimes (i nrows)
            (setf (gethash node (aref mapsv i)) (aref vals i)))))
      (coerce mapsv 'list))))

(defun attach-window-values (ecs winmaps)
  "Attach each row's window value table from WINMAPS to the matching ECTX."
  (if (null winmaps)
      ecs
      (let ((out nil))
        (dolist (ec ecs)
          (setf (ectx-win ec) (pop winmaps))
          (push ec out))
        (nreverse out))))

(defun provisional-project-values (proj ec ncols)
  "Projection values used only to resolve select aliases inside HAVING.  A
select item holding a window call has no value at HAVING time, so it
contributes NULL instead of raising a spurious misuse error."
  (let ((vals (make-array ncols))
        (i 0))
    (dolist (p proj vals)
      (setf (aref vals i)
            (if (expr-has-window-p (car p))
                +sql-null+
                (eval-expr (car p) ec)))
      (incf i))))

(defun project-records (ecs proj ncols)
  "One output record per evaluation context ECS, in the order given."
  (let ((recs nil))
    (dolist (ec ecs (nreverse recs))
      (let ((vals (make-array ncols))
            (i 0))
        (dolist (p proj)
          (setf (aref vals i) (eval-expr (car p) ec))
          (incf i))
        (push (make-orow :values vals :base-frame (ectx-frame ec)
                         :agg (ectx-agg ec))
              recs)))))

;;;; ---------------------------------------------------------------------------
;;;; Value-index acceleration for single-table WHERE predicates
;;;; ---------------------------------------------------------------------------
;;;
;;; Candidate rows come from the per-column value index (TABLE-COL-BUCKETS /
;;; TABLE-COL-SORTED in the engine): an equality picks the bucket of the
;;; compared value, a range predicate binary-searches the sorted bucket vector.
;;; The full WHERE is still evaluated on every candidate, so the rows returned
;;; are always identical to a sequential scan -- NULLs never match, and
;;; cross-type comparisons are decided by the real predicate.

(defun index-column-index (col-expr cnames alias)
  "Column position of COL-EXPR when it names a column of this table, else NIL."
  (when (col-expr-p col-expr)
    (let ((table (col-expr-table col-expr)))
      (when (or (null table) (and alias (string= table alias)))
        (let ((name (col-expr-name col-expr))
              (n (length cnames)))
          (dotimes (i n)
            (when (string= (aref cnames i) name)
              (return-from index-column-index i)))))))
  nil)

(defun index-const-value (const db params)
  "Evaluate an index bound; :asql-index-bail when it cannot be evaluated here."
  (handler-case
      (eval-expr const (make-ectx :frame (make-rowframe :groups nil)
                                  :db db :params params))
    (error () :asql-index-bail)))

(defun index-flip-op (op)
  "The comparison OP with its operands swapped."
  (case op (:lt :gt) (:gt :lt) (:le :ge) (:ge :le) (t op)))

(defun index-eq-rows (tbl colidx v)
  "Rows of column COLIDX holding the (non-NULL) value V."
  (if (sql-null-p v)
      nil
      (copy-list (gethash (sql-value-key v) (table-col-buckets tbl colidx)))))

(defun sorted-bucket-lower (sv bound strict)
  "First index of the sorted bucket vector SV whose value is >= BOUND
(or > BOUND when STRICT)."
  (let ((lo 0)
        (hi (length sv)))
    (do ()
        ((>= lo hi) lo)
      (let* ((mid (ash (+ lo hi) -1))
             (c (sql-value-compare (car (aref sv mid)) bound)))
        (if (if strict (> c 0) (>= c 0))
            (setq hi mid)
            (setq lo (1+ mid)))))))

(defun sorted-bucket-upper (sv bound strict)
  "First index of the sorted bucket vector SV whose value is > BOUND
(or >= BOUND when STRICT): the exclusive end of a <= / < range."
  (let ((lo 0)
        (hi (length sv)))
    (do ()
        ((>= lo hi) lo)
      (let* ((mid (ash (+ lo hi) -1))
             (c (sql-value-compare (car (aref sv mid)) bound)))
        (if (if strict (>= c 0) (> c 0))
            (setq hi mid)
            (setq lo (1+ mid)))))))

(defun sorted-bucket-rows (sv start end)
  "Rows of the sorted bucket entries SV[START..END)."
  (when (< start end)
    (let ((acc nil))
      (do ((i start (1+ i)))
          ((>= i end) (nreverse acc))
        (dolist (r (cdr (aref sv i)))
          (push r acc))))))

(defun index-range-rows (tbl colidx op v)
  "Rows of column COLIDX satisfying `col OP V' by binary search over the sorted
bucket vector.  Returns (values ROWS T), or (values NIL NIL) when the column
has no usable sorted index (the caller then falls back to a sequential scan)."
  (let ((sv (table-col-sorted tbl colidx)))
    (when sv
      (let* ((n (length sv))
             (start (case op
                      (:gt (sorted-bucket-lower sv v t))
                      (:ge (sorted-bucket-lower sv v nil))
                      (t 0)))
             (end (case op
                    (:lt (sorted-bucket-upper sv v t))
                    (:le (sorted-bucket-upper sv v nil))
                    (t n))))
        (values (sorted-bucket-rows sv start end) t)))))

(defun index-cmp-hit (c cnames alias)
  "When conjunct C compares a column of this table against a constant, return
(values COLUMN-INDEX OP CONST) with OP oriented column-on-the-left."
  (let ((op (binary-expr-op c)))
    (when (member op '(:eq :lt :le :gt :ge))
      (let ((colidx (index-column-index (binary-expr-left c) cnames alias)))
        (if (and colidx (expr-column-free-p (binary-expr-right c)))
            (list colidx op (binary-expr-right c))
            (let ((colidx (index-column-index (binary-expr-right c) cnames alias)))
              (when (and colidx (expr-column-free-p (binary-expr-left c)))
                (list colidx (index-flip-op op) (binary-expr-left c)))))))))

(defun index-between-hit (c cnames alias)
  "When conjunct C is `col BETWEEN low AND high', return (values COLUMN-INDEX LOW HIGH)."
  (when (and (between-expr-p c) (not (between-expr-not-p c)))
    (let ((colidx (index-column-index (between-expr-arg c) cnames alias)))
      (when (and colidx
                 (expr-column-free-p (between-expr-low c))
                 (expr-column-free-p (between-expr-high c)))
        (values colidx (between-expr-low c) (between-expr-high c))))))

(defun index-lookup-rows (db tbl alias where params)
  "Rows of TBL worth testing against WHERE (values ROWS T), or (values NIL NIL)."
  (let ((cnames (table-col-name-vec tbl)))
    (dolist (c (conjuncts where) (values nil nil))
      ;; --- one comparison against a constant -------------------------------
      (when (binary-expr-p c)
        (let ((hit (index-cmp-hit c cnames alias)))
          (when (and hit
                     (string= (colinfo-collation
                               (aref (asql-table-columns tbl) (first hit)))
                              "BINARY"))
            (let ((v (index-const-value (third hit) db params)))
              ;; a constant that cannot be evaluated here falls back to the scan
              (when (eq v :asql-index-bail)
                (return-from index-lookup-rows (values nil nil)))
              (if (eq (second hit) :eq)
                  (return-from index-lookup-rows
                    (values (index-eq-rows tbl (first hit) v) t))
                  (multiple-value-bind (rows found)
                      (index-range-rows tbl (first hit) (second hit) v)
                    (when found
                      (return-from index-lookup-rows (values rows t)))))))))
      ;; --- col BETWEEN low AND high ----------------------------------------
      (when (between-expr-p c)
        (multiple-value-bind (colidx lo hi) (index-between-hit c cnames alias)
          (when (and colidx
                     (string= (colinfo-collation
                               (aref (asql-table-columns tbl) colidx))
                              "BINARY"))
            (let ((lv (index-const-value lo db params))
                  (hv (index-const-value hi db params)))
              (when (or (eq lv :asql-index-bail) (eq hv :asql-index-bail))
                (return-from index-lookup-rows (values nil nil)))
              ;; a NULL bound makes every BETWEEN comparison unknown
              (if (or (sql-null-p lv) (sql-null-p hv))
                  (return-from index-lookup-rows (values nil t))
                  (let ((sv (table-col-sorted tbl colidx)))
                    (when sv
                      (return-from index-lookup-rows
                        (values (sorted-bucket-rows
                                 sv
                                 (sorted-bucket-lower sv lv nil)
                                 (sorted-bucket-upper sv hv nil))
                                t))))))))))))

(defun index-source (db ref where params)
  "An RSOURCE reading single-table REF through the value index, or NIL."
  (when (and where (table-ref-p ref) (not (cte-lookup (table-ref-name ref))))
    (let ((tbl (find-table db (db-qual-name (asql.sql::table-ref-schema ref)
                                            (table-ref-name ref)))))
      (when tbl
        (let ((alias (or (table-ref-alias ref) (table-ref-name ref))))
          (multiple-value-bind (rows found)
              (index-lookup-rows db tbl alias where params)
            (when found
              (make-rsource :groups (list (cons alias (table-col-name-vec tbl)))
                            :rows rows))))))))

(defun expand-group-by (group-by stmt)
  "Resolve positional GROUP BY terms (GROUP BY 1) to their select-list
expression, matching SQLite.  Non-positional terms pass through unchanged."
  (let ((items (stmt-select-columns stmt)))
    (mapcar (lambda (e)
              (if (and (lit-expr-p e) (integerp (lit-expr-value e)))
                  (let ((n (lit-expr-value e)))
                    (when (or (< n 1) (> n (length items)))
                      (error 'sql-runtime-error :code "42601"
                             :message (format nil "GROUP BY term out of range: ~D" n)))
                    (let ((inner (select-item-expr (nth (1- n) items))))
                      (when (star-expr-p inner)
                        (error 'sql-unsupported-error
                               :message "GROUP BY positional reference to a * item is not supported"))
                      inner))
                  e))
            group-by)))

(defun row-value-key (row)
  "Deduplication key for an output row vector (NULLs compare equal)."
  (vec-map-to-list #'sql-value-key row))

;;; ---------------------------------------------------------------------------
;;; Set operations (UNION [ALL] / INTERSECT / EXCEPT)
;;; ---------------------------------------------------------------------------
;;;
;;; Both branches are executed and their rows combined with SQLite's NULLS-equal
;;; duplicate semantics: every set operation except UNION ALL removes duplicate
;;; rows, and NULL is treated as equal to NULL for that purpose.  The combined
;;; rows are then ordered / limited by the compound's own ORDER BY / LIMIT,
;;; where only the output columns are visible.

(defun setop-name (op)
  (case op
    (:union-all "UNION ALL")
    (:union "UNION")
    (:intersect "INTERSECT")
    (:except "EXCEPT")
    (t (symbol-name op))))

(defun setop-dedup (rows)
  "ROWS with duplicate rows (NULLs equal) removed, first occurrence kept."
  (let ((seen (make-hash-table :test 'equal))
        (acc nil))
    (dolist (r rows)
      (let ((k (row-value-key r)))
        (unless (nth-value 1 (gethash k seen))
          (setf (gethash k seen) t)
          (push r acc))))
    (nreverse acc)))

(defun setop-combine (op lrows rrows)
  "Combine left and right row lists under set operation OP."
  (cond
    ((eq op :union-all) (append lrows rrows))
    ((eq op :union) (setop-dedup (append lrows rrows)))
    ((eq op :intersect)
     (let ((rset (make-hash-table :test 'equal))
           (acc nil))
       (dolist (r rrows) (setf (gethash (row-value-key r) rset) t))
       (dolist (r (setop-dedup lrows))
         (when (nth-value 1 (gethash (row-value-key r) rset))
           (push r acc)))
       (nreverse acc)))
    ((eq op :except)
     (let ((rset (make-hash-table :test 'equal))
           (acc nil))
       (dolist (r rrows) (setf (gethash (row-value-key r) rset) t))
       (dolist (r (setop-dedup lrows))
         (unless (nth-value 1 (gethash (row-value-key r) rset))
           (push r acc)))
       (nreverse acc)))
    (t (error 'sql-unsupported-error
              :message (format nil "unsupported set operation ~A" op)))))

(defun exec-setop (stmt db params outer-ectx)
  "Execute a compound SELECT.  Returns (values COLUMN-NAMES ROWS)."
  (let ((outers (if outer-ectx
                    (cons (ectx-frame outer-ectx) (ectx-outers outer-ectx))
                    nil)))
    (multiple-value-bind (lcols lrows)
        (exec-select (stmt-setop-left stmt) db params outer-ectx)
      (multiple-value-bind (rcols rrows)
          (exec-select (stmt-setop-right stmt) db params outer-ectx)
        (unless (= (length lcols) (length rcols))
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "SELECTs to the left and right of ~A do not have the same number of result columns"
                                  (setop-name (stmt-setop-op stmt)))))
        (let ((rows (setop-combine (stmt-setop-op stmt) lrows rrows))
              (outnames (coerce lcols 'vector)))
          (when (stmt-setop-order-by stmt)
            (setq rows (sort-value-rows rows outnames (stmt-setop-order-by stmt)
                                        db params outers)))
          (setq rows (apply-limit-offset rows
                                         (stmt-setop-limit stmt)
                                         (stmt-setop-offset stmt)
                                         db params outers))
          (values outnames rows))))))

;;;; ---------------------------------------------------------------------------
;;;; Fused hash-join aggregate fast path
;;;; ---------------------------------------------------------------------------
;;;
;;; A SELECT whose whole select list is simple COUNT/SUM/MIN/MAX aggregates
;;; over a two-table INNER equi-join (no GROUP BY / HAVING / ORDER BY / LIMIT /
;;; DISTINCT) does not need to materialise the joined row list at all.  The
;;; right side is bucketed once and every left-row match updates the
;;; accumulators in place, walking rows in exactly the same order as the
;;; general hash-join -> group -> aggregate path (so floating-point SUM and
;;; MIN/MAX ties keep their usual semantics).  Anything outside this narrow
;;; shape -- outer joins, USING, residual ON predicates, GROUP BY, DISTINCT,
;;; ORDER BY, LIMIT, complex select items -- silently falls back to the
;;; general path.

(defstruct facc kind arg count total best)
(defstruct jagg-plan ltable rtable lalias ralias lwidth rwidth key-left
  key-right accs outnames where)

(defun fused-table-info (ref db)
  "For a plain base-table REF return (values TABLE ALIAS); otherwise NIL."
  (when (table-ref-p ref)
    (let ((name (table-ref-name ref))
          (schema (asql.sql::table-ref-schema ref))
          (alias (or (table-ref-alias ref) (table-ref-name ref))))
      (when (and (db-schema-visible-p db schema)
                 (null (cte-lookup name)))
        (let ((tbl (find-table db (db-qual-name schema name))))
          (when tbl (values tbl alias)))))))

(defun fused-agg-arg-clean-p (e)
  "T when aggregate argument E holds no nested aggregate or star."
  (let ((ok t))
    (walk-expr (lambda (x)
                 (when (or (aggregate-func-node-p x) (star-expr-p x))
                   (setq ok nil)))
               e)
    ok))

(defun fused-agg-kind (e)
  "Accumulator kind for select-item expression E, or NIL to fall back."
  (when (and (func-expr-p e)
             (aggregate-func-node-p e)
             (not (func-expr-distinct e))
             ;; a FILTER (WHERE ...) aggregate needs the per-row predicate the
             ;; fused fast path does not evaluate: fall back to the general path
             (null (func-expr-filter e)))
    (let ((nm (func-expr-name e)))
      (cond
        ((string= nm "count")
         (if (func-expr-star e)
             (if (null (func-expr-args e)) :count-all nil)
             (let ((arg (first (func-expr-args e))))
               (when (and arg (fused-agg-arg-clean-p arg)) :count))))
        ((member nm '("sum" "min" "max") :test #'string=)
         (let ((arg (first (func-expr-args e))))
           (when (and arg (fused-agg-arg-clean-p arg))
             (cond ((string= nm "sum") :sum)
                   ((string= nm "min") :min)
                   (t :max)))))
        (t nil)))))

(defun fused-join-agg-plan (stmt db)
  "Plan the fused hash-join aggregate path for STMT, or NIL to fall back."
  (when (and (null (stmt-select-group-by stmt))
             (null (stmt-select-having stmt))
             (null (stmt-select-order-by stmt))
             (null (stmt-select-limit stmt))
             (null (stmt-select-offset stmt))
             (not (stmt-select-distinct stmt)))
    (let ((from (stmt-select-from stmt))
          (items (stmt-select-columns stmt)))
      (when (and (join-ref-p from)
                 (eq (join-ref-type from) :inner)
                 (null (join-ref-using from))
                 (not (join-ref-natural from))
                 (join-ref-on from)
                 items)
        (multiple-value-bind (ltbl lalias) (fused-table-info (join-ref-left from) db)
          (multiple-value-bind (rtbl ralias) (fused-table-info (join-ref-right from) db)
            (when (and ltbl rtbl)
              (let* ((lcols (table-col-name-vec ltbl))
                     (rcols (table-col-name-vec rtbl))
                     (lwidth (length lcols))
                     (rwidth (length rcols))
                     (groups (list (cons lalias lcols) (cons ralias rcols)))
                     (plan (analyze-join-on (join-ref-on from) groups
                                            (combined-group-offsets groups) lwidth))
                     (keys (car plan))
                     (residual (cadr plan)))
                (when (and plan (= (length keys) 1) (null residual))
                  (let ((accs nil)
                        (outnames nil)
                        (ok t))
                    (dolist (it items)
                      (let* ((e (select-item-expr it))
                             (kind (fused-agg-kind e)))
                        (if (null kind)
                            (setq ok nil)
                            (progn
                              (push (make-facc :kind kind
                                               :arg (first (func-expr-args e))
                                               :count 0
                                               :total +sql-null+
                                               :best +sql-null+)
                                    accs)
                              (push (select-item-outname it) outnames)))))
                    (when (and ok accs)
                      (make-jagg-plan
                       :ltable ltbl :rtable rtbl
                       :lalias lalias :ralias ralias
                       :lwidth lwidth :rwidth rwidth
                       :key-left (car (car keys))
                       :key-right (cdr (car keys))
                       :accs (nreverse accs)
                       :outnames (coerce (nreverse outnames) 'vector)
                       :where (stmt-select-where stmt)))))))))))))

(defun facc-update (a ec)
  "Fold one joined row (visible through EC) into accumulator A."
  (case (facc-kind a)
    (:count-all (incf (facc-count a)))
    (:count
     (unless (sql-null-p (eval-expr (facc-arg a) ec))
       (incf (facc-count a))))
    (:sum
     (let ((v (eval-expr (facc-arg a) ec)))
       (unless (sql-null-p v)
         (let ((total (facc-total a)))
           (setf (facc-total a)
                 (if (sql-null-p total) v (sql-arith :add total v)))))))
    (:min
     (let ((v (eval-expr (facc-arg a) ec)))
       (unless (sql-null-p v)
         (let ((best (facc-best a)))
           (when (or (sql-null-p best) (< (sql-value-compare v best) 0))
             (setf (facc-best a) v))))))
    (:max
     (let ((v (eval-expr (facc-arg a) ec)))
       (unless (sql-null-p v)
         (let ((best (facc-best a)))
           (when (or (sql-null-p best) (> (sql-value-compare v best) 0))
             (setf (facc-best a) v))))))))

(defun fused-join-aggregate (stmt db params outers)
  "Try the fused hash-join aggregate path.
Returns (values COLUMN-NAMES ROWS T) when handled, or NIL to fall back."
  (let ((plan (fused-join-agg-plan stmt db)))
    (when plan
      (let* ((lrows (asql-table-rows (jagg-plan-ltable plan)))
             (rrows (asql-table-rows (jagg-plan-rtable plan)))
             (lpos (jagg-plan-key-left plan))
             (rpos (jagg-plan-key-right plan))
             (lg (make-colgroup :alias (jagg-plan-lalias plan)
                                :names (table-col-name-vec (jagg-plan-ltable plan))
                                :values (make-array (jagg-plan-lwidth plan)
                                                    :initial-element +sql-null+)))
             (rg (make-colgroup :alias (jagg-plan-ralias plan)
                                :names (table-col-name-vec (jagg-plan-rtable plan))
                                :values (make-array (jagg-plan-rwidth plan)
                                                    :initial-element +sql-null+)))
             (ec (make-ectx :frame (make-rowframe :groups (list lg rg))
                            :outers outers :db db :params params))
             (where (jagg-plan-where plan))
             (accs (jagg-plan-accs plan))
             (ht (make-hash-table :test 'equal :size (max 16 (length rrows))))
             (bkeys nil))
        ;; build side: right rows bucketed by the join key; NULL keys never join
        (dolist (rr rrows)
          (let ((v (aref rr rpos)))
            (unless (sql-null-p v)
              (push rr (gethash (sql-value-key v) ht)))))
        ;; preserve the right source's row order inside each bucket
        (maphash (lambda (k v) (declare (ignore v)) (push k bkeys)) ht)
        (dolist (k bkeys)
          (setf (gethash k ht) (nreverse (gethash k ht))))
        ;; probe side: left rows in order; update accumulators inline
        (dolist (lr lrows)
          (let ((v (aref lr lpos)))
            (unless (sql-null-p v)
              (let ((bucket (gethash (sql-value-key v) ht)))
                (dolist (rr bucket)
                  (setf (colgroup-values lg) lr
                        (colgroup-values rg) rr)
                  (when (or (null where)
                            (sql-truthy-p (eval-expr where ec)))
                    (dolist (a accs) (facc-update a ec))))))))
        (let* ((n (length accs))
               (vals (make-array n))
               (i 0))
          (dolist (a accs)
            (setf (aref vals i)
                  (case (facc-kind a)
                    (:sum (facc-total a))
                    (:min (facc-best a))
                    (:max (facc-best a))
                    (t (facc-count a))))
            (incf i))
          (values (jagg-plan-outnames plan) (list vals) t))))))

;;;; ---------------------------------------------------------------------------
;;;; SELECT execution
;;;; ---------------------------------------------------------------------------

(defun values-column-names (ncols)
  "The SQLite column names of a VALUES result: column1, column2, ..."
  (let ((out nil))
    (do ((i ncols (1- i)))
        ((<= i 0) out)
      (push (format nil "column~D" i) out))))

(defun exec-values (stmt db params outer-ectx)
  "Execute a standalone VALUES statement.  Returns (values COLUMN-NAMES ROWS);
every row must carry the same number of terms."
  (let* ((rexprs (stmt-values-rows stmt))
         (ncols (if rexprs (length (first rexprs)) 0))
         (outers (if outer-ectx
                     (cons (ectx-frame outer-ectx) (ectx-outers outer-ectx))
                     nil))
         (ec (make-ectx :frame (make-rowframe :groups nil) :outers outers
                        :db db :params params))
         (rows nil))
    (dolist (r rexprs)
      (unless (= (length r) ncols)
        (error 'sql-runtime-error :code "42601"
               :message "all VALUES must have the same number of terms"))
      (let ((vals (make-array ncols))
            (i 0))
        (dolist (e r)
          (setf (aref vals i) (eval-expr e ec))
          (incf i))
        (push vals rows)))
    (values (list-to-vec (values-column-names ncols)) (nreverse rows))))

(defun exec-select (stmt db params outer-ectx)
  "Execute a SELECT query, simple, compound (set operations) or WITH, or a
standalone VALUES query.  Returns (values COLUMN-NAMES ROWS)."
  (cond
    ((stmt-values-p stmt) (exec-values stmt db params outer-ectx))
    ((stmt-with-p stmt) (exec-with stmt db params outer-ectx))
    ((stmt-setop-p stmt) (exec-setop stmt db params outer-ectx))
    (t (exec-select-simple stmt db params outer-ectx))))

;;;; --- WITH RECURSIVE -------------------------------------------------------

(defparameter *recursive-cte-max-iterations* 10000
  "Iteration cap for a recursive CTE; exceeding it signals SQL-RUNTIME-ERROR
instead of looping forever.")
(defparameter *recursive-cte-max-rows* 1000000
  "Row cap for a recursive CTE's accumulated result.")

(defun flatten-union-arms (stmt)
  "Flatten a left-associative UNION / UNION ALL chain into (ARMS OPS), where
ARMS are the branch statements in source order and OPS the operators joining
consecutive arms.  Returns NIL when STMT is not such a chain."
  (unless (stmt-setop-p stmt) (return-from flatten-union-arms nil))
  (let ((op (stmt-setop-op stmt)))
    (unless (member op '(:union :union-all))
      (return-from flatten-union-arms nil))
    (let ((split (flatten-union-arms (stmt-setop-left stmt)))
          (right (stmt-setop-right stmt)))
      (if split
          (list (append (first split) (list right))
                (append (second split) (list op)))
          (list (list (stmt-setop-left stmt) right) (list op))))))

(defun from-references-name-p (ref name)
  "True when the FROM item REF mentions the table NAME anywhere inside it."
  (cond
    ((table-ref-p ref) (and (string-equal (table-ref-name ref) name) t))
    ((subquery-ref-p ref) (stmt-references-name-p (subquery-ref-query ref) name))
    ((join-ref-p ref)
     (or (from-references-name-p (join-ref-left ref) name)
         (from-references-name-p (join-ref-right ref) name)))
    (t nil)))

(defun stmt-references-name-p (stmt name)
  "True when the query STMT reads the table NAME anywhere in its FROM items."
  (cond
    ((stmt-select-p stmt)
     (and (stmt-select-from stmt)
          (from-references-name-p (stmt-select-from stmt) name)))
    ((stmt-setop-p stmt)
     (or (stmt-references-name-p (stmt-setop-left stmt) name)
         (stmt-references-name-p (stmt-setop-right stmt) name)))
    ((stmt-with-p stmt)
     (or (some (lambda (c) (stmt-references-name-p (cte-def-query c) name))
               (stmt-with-ctes stmt))
         (stmt-references-name-p (stmt-with-query stmt) name)))
    (t nil)))

(defun row-set-keys (rows)
  "Hash table of the deduplication keys of ROWS (NULLs equal, like UNION)."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (r rows seen) (setf (gethash (row-value-key r) seen) t))))

(defun cte-declared-columns (def cols)
  "Apply the optional column list declared on CTE DEF to the evaluated anchor
column names COLS.  The declared names are what the recursive term (and any
self-reference) must see, so they are installed before the fixpoint loop runs.
Signals SQL-RUNTIME-ERROR when the counts disagree."
  (let ((names (cte-def-columns def)))
    (if (null names)
        cols
        (let ((nv (list-to-vec names)))
          (unless (= (length nv) (length cols))
            (error 'sql-runtime-error :code "42601"
                   :message (format nil "table ~A has ~D values for ~D columns"
                                    (cte-def-name def) (length cols)
                                    (length nv))))
          nv))))

(defun exec-cte-def (def db params env)
  "Evaluate one CTE definition DEF.  A CTE of a WITH RECURSIVE clause whose
body is an anchor UNION [ALL] recursive-term chain is evaluated as a fixpoint:
the anchor arms run once into the working and result tables, then the recursive
arm is re-evaluated against the current working table until it yields no rows.
Returns (values COLUMN-NAMES ROWS)."
  (let* ((body (cte-def-query def))
         (name (cte-def-name def))
         (split (and (cte-def-recursive def) (flatten-union-arms body)))
         (arms (first split))
         (ops (second split))
         (last-arm (and arms (car (last arms)))))
    (cond
      ;; no compound body, or the final arm never reads the CTE name: evaluate
      ;; the whole body as a plain query with the CTE name unbound, so a
      ;; self-reference falls through to a base table of that name or errors
      ;; ("no such table"), exactly like a non-recursive WITH.
      ((null split)
       (let ((*cte-env* env)) (exec-select body db params nil)))
      ((not (stmt-references-name-p last-arm name))
       (dolist (a (butlast arms))
         (when (stmt-references-name-p a name)
           (error 'sql-runtime-error :code "42P19"
                  :message (format nil "circular reference: ~A" name))))
       (let ((*cte-env* env)) (exec-select body db params nil)))
      (t
       ;; ---- anchor: the arms before the recursive one, evaluated once ------
       (let ((cols nil)
             (anchor nil)
             (idx 0))
         (dolist (a (butlast arms))
           (let ((*cte-env* env))
             (multiple-value-bind (c rs) (exec-select a db params nil)
               (if (null cols)
                   (setq cols c anchor (copy-list rs))
                   (progn
                     (unless (= (length c) (length cols))
                       (error 'sql-runtime-error :code "42601"
                              :message "SELECTs to the left and right of UNION do not have the same number of result columns"))
                     (setq anchor (setop-combine (nth (1- idx) ops) anchor rs))))))
           (incf idx))
         ;; the CTE's declared column names (if any) are what a self-reference
         ;; sees: install them before the recursive term ever runs
         (setq cols (cte-declared-columns def cols))
         ;; ---- fixpoint loop ------------------------------------------------
         (let ((rec-op (car (last ops)))
               (working (copy-list anchor))
               (result (copy-list anchor))
               (seen (make-hash-table :test 'equal))
               (iter 0))
           (when (eq rec-op :union)
             (dolist (r result) (setf (gethash (row-value-key r) seen) t)))
           (do ()
               ((null working) (values cols result))
             (incf iter)
             (when (> iter *recursive-cte-max-iterations*)
               (error 'sql-runtime-error :code "54001"
                      :message (format nil "recursive query ~A exceeded the maximum of ~D iterations"
                                       name *recursive-cte-max-iterations*)))
             (let ((newrows nil))
               ;; the CTE name is bound to the CURRENT working table before the
               ;; recursive arm runs: it shadows any base table of the same name
               ;; (and disables the index / fused pushdowns gated on CTE-LOOKUP)
               (let ((*cte-env* (acons name (cons (vec-copy cols)
                                                  (mapcar #'vec-copy working))
                                       env)))
                 (multiple-value-bind (rcols rrows) (exec-select last-arm db params nil)
                   (unless (= (length rcols) (length cols))
                     (error 'sql-runtime-error :code "42601"
                            :message "SELECTs to the left and right of UNION do not have the same number of result columns"))
                   (if (eq rec-op :union)
                       (dolist (r rrows)
                         (let ((k (row-value-key r)))
                           (unless (nth-value 1 (gethash k seen))
                             (setf (gethash k seen) t)
                             (push r newrows))))
                       (setq newrows (copy-list rrows)))))
               (setq newrows (nreverse newrows))
               (when (> (+ (length result) (length newrows)) *recursive-cte-max-rows*)
                 (error 'sql-runtime-error :code "54001"
                        :message (format nil "recursive query ~A produced more than ~D rows"
                                         name *recursive-cte-max-rows*)))
               (setq result (append result newrows)
                     working newrows)))))))))

(defun exec-with (stmt db params outer-ectx)
  "Execute a WITH query: materialise each CTE in order (so a later CTE sees the
earlier ones), then run the main query with all of them in scope.  Nothing is
written to the catalog.  Returns (values COLUMN-NAMES ROWS)."
  (let ((env *cte-env*))
    (dolist (c (stmt-with-ctes stmt))
      (let ((*cte-env* env))
        (multiple-value-bind (cols rows) (exec-cte-def c db params env)
          (let ((names (cte-def-columns c)))
            (when names
              (let ((nv (list-to-vec names)))
                (unless (= (length nv) (length cols))
                  (error 'sql-runtime-error :code "42601"
                         :message (format nil "table ~A has ~D values for ~D columns"
                                          (cte-def-name c) (length cols)
                                          (length nv))))
                (setq cols nv))))
          (setq env (acons (cte-def-name c)
                           (cons (vec-copy cols) (mapcar #'vec-copy rows))
                           env)))))
    (let ((*cte-env* env))
      (exec-select (stmt-with-query stmt) db params outer-ectx))))

(defun exec-select-simple (stmt db params outer-ectx)
  "Execute a single (non-compound) SELECT statement.
Returns (values COLUMN-NAMES ROWS)."
  (let ((outers (if outer-ectx
                    (cons (ectx-frame outer-ectx) (ectx-outers outer-ectx))
                    nil)))
    (multiple-value-bind (fcols frows fused)
        (fused-join-aggregate stmt db params outers)
      (if fused
          (values fcols frows)
          (let* ((from (stmt-select-from stmt))
         (where (stmt-select-where stmt))
         (rs (if from
                 (or (index-source db from where params)
                     (build-from from db params outers))
                 (make-rsource :groups nil :rows (list (make-array 0)))))
         (groups (rsource-groups rs))
         (width (rsource-width rs))
         (rows (rsource-rows rs))
         (proj (expand-projection (stmt-select-columns stmt) groups))
         (outnames (coerce (mapcar #'cdr proj) 'vector))
         (ncols (length proj))
         (having (stmt-select-having stmt))
         (group-by (expand-group-by (stmt-select-group-by stmt) stmt))
         (agg-nodes (collect-agg-nodes stmt))
         (is-agg (or group-by agg-nodes))
         (records nil))
    ;; ---- WHERE filter ------------------------------------------------------
    (when where
      (let ((acc nil))
        (dolist (r rows)
          (let ((ec (make-ectx :frame (row->frame groups r) :outers outers
                               :db db :params params)))
            (when (sql-truthy-p (eval-expr where ec)) (push r acc))))
        (setq rows (nreverse acc))))
    ;; ---- window function validation (before any row is touched) -------------
    (let ((win-nodes (validate-window-usage stmt)))
    ;; ---- grouping / aggregation + projection --------------------------------
    ;; Windows run over the post-WHERE / post-GROUP-BY / post-HAVING row set:
    ;; the evaluation context of every surviving row is collected first, the
    ;; window calls are computed over exactly that set, and only then are the
    ;; projection expressions evaluated with the window values attached.
    (if is-agg
        (let ((buckets nil))
          (if group-by
              (let ((tbl (make-hash-table :test 'equal))
                    (all nil))
                (dolist (r rows)
                  (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                        :db db :params params))
                         (key (mapcar (lambda (e)
                                        (sql-collate-key (eval-expr e ec)
                                                         (expr-collation-name e db)))
                                      group-by)))
                    (let ((b (gethash key tbl)))
                      (if b
                          (push r (gbucket-rows b))
                          (let ((nb (make-gbucket :rep r :rows (list r))))
                            (setf (gethash key tbl) nb)
                            (push nb all))))))
                (setq buckets (nreverse all)))
              (setq buckets
                    (list (make-gbucket :rep (or (first rows) (make-null-vector width))
                                        :rows rows))))
          (let ((having-aliases (when having
                                  (let ((aliases nil))
                                    (dolist (si (stmt-select-columns stmt))
                                      (let ((a (select-item-alias si)))
                                        (when a (push a aliases))))
                                    (when aliases
                                      (let ((found nil))
                                        (walk-expr
                                         (lambda (e)
                                           (when (and (col-expr-p e)
                                                      (null (col-expr-table e))
                                                      (member (col-expr-name e) aliases
                                                              :test #'string=))
                                             (setq found t)))
                                         having)
                                        (when found t))))))
                (passing nil))
            (dolist (b buckets)
              (let* ((amap (let ((ht (make-hash-table :test 'eq)))
                             (dolist (node agg-nodes)
                               (setf (gethash node ht)
                                     (compute-aggregate node (gbucket-rows b) groups
                                                        db params outers)))
                             ht))
                     (frame (row->frame groups (gbucket-rep b)))
                     (ec (make-ectx :frame frame :outers outers :db db :params params
                                    :agg amap)))
                (when (if having-aliases
                          (let* ((vals (provisional-project-values proj ec ncols))
                                 (alias-frame (make-rowframe
                                               :groups (list (make-colgroup
                                                              :alias nil
                                                              :names outnames
                                                              :values vals))))
                                 (hec (make-ectx :frame frame
                                                 :outers (cons alias-frame outers)
                                                 :db db :params params :agg amap)))
                            (sql-truthy-p (eval-expr having hec)))
                          (or (null having) (sql-truthy-p (eval-expr having ec))))
                  (push ec passing))))
            (setq passing (nreverse passing))
            (setq records
                  (project-records
                   (attach-window-values
                    passing (compute-window-values win-nodes passing db params))
                   proj ncols))))
        (let ((ecs nil))
          (dolist (r rows)
            (push (make-ectx :frame (row->frame groups r) :outers outers
                             :db db :params params)
                  ecs))
          (setq ecs (nreverse ecs))
          (setq records
                (project-records
                 (attach-window-values
                  ecs (compute-window-values win-nodes ecs db params))
                 proj ncols))))
    )
    ;; ---- DISTINCT ----------------------------------------------------------
    (when (stmt-select-distinct stmt)
      (let ((seen (make-hash-table :test 'equal))
            (colls (mapcar (lambda (p) (expr-collation-name (car p) db)) proj))
            (acc nil))
        (dolist (rec records)
          (let* ((vals (orow-values rec))
                 (n (length vals))
                 (key nil))
            (dotimes (i n)
              (push (sql-collate-key (aref vals i) (nth i colls)) key))
            (setq key (nreverse key))
            (unless (nth-value 1 (gethash key seen))
              (setf (gethash key seen) t)
              (push rec acc))))
        (setq records (nreverse acc))))
    ;; ---- ORDER BY ----------------------------------------------------------
    (when (stmt-select-order-by stmt)
      (setq records (sort-records records outnames
                                  (stmt-select-order-by stmt) db params outers)))
    ;; ---- LIMIT / OFFSET ----------------------------------------------------
    (setq records (apply-limit-offset records
                                      (stmt-select-limit stmt)
                                      (stmt-select-offset stmt)
                                      db params outers))
    (values outnames (mapcar #'orow-values records)))))))
