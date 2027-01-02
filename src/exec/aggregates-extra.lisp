(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; Extra SQLite 3.53.1 aggregate functions (Wave-2 slice: tierb-agg-gap-audit)
;;;; ---------------------------------------------------------------------------
;;;
;;; Implements all 9 missing aggregate functions identified by Lane D:
;;;   1-arg: json_group_array(x), jsonb_group_array(x), median(x)
;;;   2-arg: string_agg(x, sep), json_group_object(k, v), jsonb_group_object(k, v),
;;;          percentile(x, p), percentile_cont(x, p), percentile_disc(x, p)
;;;
;;; Load order dependency (Wave 3 wiring in load.lisp):
;;;   Requires value.lisp, builtins-json.lisp, and builtins-jsonb.lisp.
;;;
;;; Exported API in #:asql.exec:
;;;   (extra-agg-name-p name) -> boolean
;;;     Case-insensitive check whether NAME is one of the 9 aggregate functions.
;;;
;;;   (extra-agg-arity-p name nargs) -> boolean
;;;     Case-insensitive check whether NARGS matches SQLite 3.53.1 arity:
;;;       1 arg:  json_group_array, jsonb_group_array, median
;;;       2 args: string_agg, json_group_object, jsonb_group_object,
;;;               percentile, percentile_cont, percentile_disc
;;;
;;;   (compute-extra-aggregate name vals &optional arg2) -> sql-value
;;;     Evaluates 1-arg aggregates (json_group_array, jsonb_group_array, median)
;;;     and 2-arg aggregates where ARG2 is either a constant SQL value or a
;;;     list of per-row SQL values aligned with VALS (string_agg, percentile,
;;;     percentile_cont, percentile_disc).
;;;     Note: string_agg requires ARG2 (matching SQLite 3.53.1; 1-arg raises
;;;     "wrong number of arguments to function string_agg()").
;;;
;;;   (compute-extra-aggregate-2 name pairs) -> sql-value
;;;     Evaluates 2-arg aggregates from a list of (ARG1 . ARG2) cons pairs in
;;;     row order: json_group_object, jsonb_group_object, string_agg,
;;;     percentile, percentile_cont, percentile_disc.
;;;
;;; Notes on SQLite 3.53.1 semantics verified live:
;;;   - string_agg(x, sep): skips NULL x; empty/all-NULL -> NULL; NULL sep
;;;     contributes empty string; uses current row's sep between previous
;;;     non-NULL value and current non-NULL value (same as group_concat).
;;;     1-arg string_agg(x) is rejected by SQLite 3.53.1.
;;;   - json_group_array(x) / jsonb_group_array(x): empty -> "[]" / #x0B;
;;;     SQL NULL -> JSON null; valid JSONB blobs embed as JSON values;
;;;     non-JSONB blobs raise "JSON cannot hold BLOB values".
;;;   - json_group_object(k, v) / jsonb_group_object(k, v): empty -> "{}" / #x0C;
;;;     rows with NULL key are skipped (before checking value for BLOB error);
;;;     non-NULL keys coerced via sql-to-text; duplicate keys kept in order.
;;;   - median(x): alias for percentile(x, 50.0).
;;;   - percentile(x, p): p in [0.0, 100.0]; linear interpolation
;;;     ix = (p/100) * (n - 1); i = floor(ix); f = ix - i; a[i] + f*(a[i+1]-a[i]).
;;;   - percentile_cont(x, p): p in [0.0, 1.0]; same linear interpolation with
;;;     ix = p * (n - 1).
;;;   - percentile_disc(x, p): p in [0.0, 1.0]; discrete index
;;;     i = floor(p * (n - 1)), returns sorted[i] as SQL REAL (double-float).
;;;   - All 4 percentile/median functions: 0 input rows -> NULL (without checking
;;;     p); all-NULL non-empty rows validate p then return NULL; non-numeric x
;;;     raises "input to <fn>() is not numeric"; non-finite x raises
;;;     "Inf input to <fn>()"; varying p across rows raises
;;;     "the fraction argument to <fn>() is not the same for all input rows".
;;;   - Non-finite intermediate result on Arterial (which traps IEEE-754 overflow
;;;     rather than returning Inf) raises sql-unsupported-error (SQLSTATE 0A000).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(extra-agg-name-p
            extra-agg-arity-p
            compute-extra-aggregate
            compute-extra-aggregate-2
            agg-order-rows
            eval-quantified)
          '#:asql.exec))

(defparameter *extra-agg-1-names*
  '("json_group_array" "jsonb_group_array" "median"))

(defparameter *extra-agg-2-names*
  '("string_agg" "json_group_object" "jsonb_group_object"
    "percentile" "percentile_cont" "percentile_disc"))

(defparameter *extra-pg-agg-1-names*
  '("var_pop" "var_samp" "variance"
    "stddev_pop" "stddev_samp" "stddev"
    "any_value"
    "bit_and" "bit_or" "bit_xor"
    "mode"))

(defparameter *extra-pg-agg-2-names*
  '("regr_count" "regr_sxx" "regr_syy" "regr_sxy"
    "regr_avgx" "regr_avgy"
    "regr_r2" "regr_slope" "regr_intercept"
    "covar_pop" "covar_samp" "corr"))

(defun extra-agg-name-p (name)
  "True when NAME (case-insensitive string) is one of the extra aggregates."
  (when (stringp name)
    (let ((nm (string-downcase name)))
      (or (and (member nm *extra-agg-1-names* :test #'string=) t)
          (and (member nm *extra-agg-2-names* :test #'string=) t)
          (and (postgres-dialect-p)
               (or (member nm *extra-pg-agg-1-names* :test #'string=)
                   (member nm *extra-pg-agg-2-names* :test #'string=))
               t)))))

(defun extra-agg-arity-p (name nargs)
  "True when NAME (case-insensitive) accepts exactly NARGS arguments."
  (when (stringp name)
    (let ((nm (string-downcase name)))
      (cond
        ((member nm *extra-agg-1-names* :test #'string=) (= nargs 1))
        ((member nm *extra-agg-2-names* :test #'string=) (= nargs 2))
        ((and (postgres-dialect-p)
              (member nm *extra-pg-agg-1-names* :test #'string=))
         (= nargs 1))
        ((and (postgres-dialect-p)
              (member nm *extra-pg-agg-2-names* :test #'string=))
         (= nargs 2))
        (t nil)))))

;;; --- Shared JSON/JSONB value conversion & rendering ------------------------

(defun %agg-sql->jnode (v)
  "Convert SQL value V to a JNODE for json_group_*/jsonb_group_*.
Valid JSONB blobs embed directly; non-JSONB blobs raise 'JSON cannot hold BLOB values'.
Infinite floats are preserved as :real so encoders emit 9.0e+999/-9.0e+999; NaN -> :null."
  (cond
    ((sql-null-p v) (make-jnode :kind :null))
    ((integerp v) (make-jnode :kind :int :val v))
    ((floatp v)
     (let ((d (float v 1.0d0)))
       (if (/= d d)
           (make-jnode :kind :null)
           (make-jnode :kind :real :val d))))
    ((sql-blob-p v)
     (multiple-value-bind (node ok) (%jsonb-try-decode v)
       (if ok
           node
           (error 'sql-runtime-error :message "JSON cannot hold BLOB values"))))
    (t (make-jnode :kind :string :val (sql-to-text v)))))

(defun %agg-json-write-node (node out)
  "Render JNODE as compact RFC 8259 JSON matching SQLite 3.53.1 float formatting."
  (case (jnode-kind node)
    (:null (write-string "null" out))
    (:true (write-string "true" out))
    (:false (write-string "false" out))
    (:int (format out "~D" (jnode-val node)))
    (:real (write-string (%jsonb-format-float (jnode-val node)) out))
    (:string (%json-write-string (jnode-val node) out))
    (:array
     (write-char #\[ out)
     (let ((firstp t))
       (dolist (it (jnode-items node))
         (unless firstp (write-char #\, out))
         (setq firstp nil)
         (%agg-json-write-node it out)))
     (write-char #\] out))
    (:object
     (write-char #\{ out)
     (let ((firstp t))
       (dolist (kv (jnode-items node))
         (unless firstp (write-char #\, out))
         (setq firstp nil)
         (%json-write-string (car kv) out)
         (write-char #\: out)
         (%agg-json-write-node (cdr kv) out)))
     (write-char #\} out))))

(defun %agg-json-render (node)
  (with-output-to-string (out)
    (%agg-json-write-node node out)))

(defun %agg-group-array-node (vals)
  (let ((items nil))
    (dolist (v vals)
      (push (%agg-sql->jnode v) items))
    (make-jnode :kind :array :items (nreverse items))))

(defun %agg-group-object-node (pairs)
  (let ((items nil))
    (dolist (kv pairs)
      (let ((k (car kv))
            (v (cdr kv)))
        ;; Skip NULL keys before checking V (matches SQLite: json_group_object(NULL, X'01') -> '{}')
        (unless (sql-null-p k)
          (push (cons (sql-to-text k) (%agg-sql->jnode v)) items))))
    (make-jnode :kind :object :items (nreverse items))))

;;; --- string_agg(x, sep) ----------------------------------------------------

(defun %agg-pg-to-bytea (v)
  "Coerce non-NULL SQL value V to a byte vector for PG string_agg(bytea, bytea)."
  (cond
    ((sql-blob-p v) v)
    ((stringp v) (pg-parse-bytea v))
    (t (pg-parse-bytea (sql-to-text v)))))

(defun %agg-concat-bytea (chunks)
  "Concatenate a list of byte vectors into a single (unsigned-byte 8) simple-array."
  (let ((total 0))
    (dolist (c chunks) (incf total (length c)))
    (let ((out (make-array total :element-type '(unsigned-byte 8)))
          (pos 0))
      (dolist (c chunks out)
        (replace out c :start1 pos)
        (incf pos (length c))))))

(defun %agg-string-agg-pairs (pairs)
  "Compute string_agg(x, sep) over (VAL . SEP) pairs.
In PostgreSQL dialect, when any non-NULL value is a bytea blob, concatenate raw
bytes and return a bytea blob instead of decoding as UTF-8."
  (if (and (postgres-dialect-p)
           (some (lambda (kv)
                   (let ((v (car kv)))
                     (and (not (sql-null-p v)) (sql-blob-p v))))
                 pairs))
      (let ((cnt 0)
            (parts nil))
        (dolist (kv pairs)
          (let ((v (car kv))
                (sep (cdr kv)))
            (unless (sql-null-p v)
              (when (> cnt 0)
                (unless (sql-null-p sep)
                  (push (%agg-pg-to-bytea sep) parts)))
              (push (%agg-pg-to-bytea v) parts)
              (incf cnt))))
        (if (= cnt 0)
            +sql-null+
            (%agg-concat-bytea (nreverse parts))))
      (let ((cnt 0)
            (parts nil))
        (dolist (kv pairs)
          (let ((v (car kv))
                (sep (cdr kv)))
            (unless (sql-null-p v)
              (when (> cnt 0)
                (unless (sql-null-p sep)
                  (push (sql-to-text sep) parts)))
              (push (sql-to-text v) parts)
              (incf cnt))))
        (if (= cnt 0)
            +sql-null+
            (apply #'concatenate 'string (nreverse parts))))))

(defun %agg-string-agg (vals sep-arg)
  (if (listp sep-arg)
      (progn
        (unless (= (length vals) (length sep-arg))
          (error 'sql-runtime-error
                 :message "string_agg() separator list length must match values length"))
        (%agg-string-agg-pairs (mapcar #'cons vals sep-arg)))
      (if (and (postgres-dialect-p)
               (some (lambda (v) (and (not (sql-null-p v)) (sql-blob-p v))) vals))
          (let ((cnt 0)
                (parts nil)
                (sep-bytes (if (sql-null-p sep-arg) nil (%agg-pg-to-bytea sep-arg))))
            (dolist (v vals)
              (unless (sql-null-p v)
                (when (and (> cnt 0) sep-bytes)
                  (push sep-bytes parts))
                (push (%agg-pg-to-bytea v) parts)
                (incf cnt)))
            (if (= cnt 0)
                +sql-null+
                (%agg-concat-bytea (nreverse parts))))
          (let ((cnt 0)
                (parts nil)
                (sep-str (if (sql-null-p sep-arg) nil (sql-to-text sep-arg))))
            (dolist (v vals)
              (unless (sql-null-p v)
                (when (and (> cnt 0) sep-str)
                  (push sep-str parts))
                (push (sql-to-text v) parts)
                (incf cnt)))
            (if (= cnt 0)
                +sql-null+
                (apply #'concatenate 'string (nreverse parts)))))))

;;; --- median / percentile / percentile_cont / percentile_disc ---------------

(defun %agg-fraction-err (fn-name max-val)
  (error 'sql-runtime-error
         :message (format nil "the fraction argument to ~A() is not between 0.0 and ~A"
                          fn-name (if (= max-val 100.0d0) "100.0" "1.0"))))

(defun %agg-strict-parse-number-string (s)
  "Parse S as a complete decimal/scientific number (optional surrounding ASCII whitespace).
Returns double-float on success, or NIL if S is empty or has trailing garbage."
  (let* ((n (length s))
         (i 0)
         (digits 0))
    (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
    (let ((start i))
      (when (and (< i n) (or (char= (char s i) #\+) (char= (char s i) #\-)))
        (incf i))
      (loop while (and (< i n) (digit-char-p (char s i))) do (incf i) (incf digits))
      (when (and (< i n) (char= (char s i) #\.))
        (incf i)
        (loop while (and (< i n) (digit-char-p (char s i))) do (incf i) (incf digits)))
      (when (= digits 0) (return-from %agg-strict-parse-number-string nil))
      (when (and (< i n) (let ((c (char s i))) (or (char= c #\e) (char= c #\E))))
        (incf i)
        (when (and (< i n) (or (char= (char s i) #\+) (char= (char s i) #\-)))
          (incf i))
        (let ((edig 0))
          (loop while (and (< i n) (digit-char-p (char s i))) do (incf i) (incf edig))
          (when (= edig 0) (return-from %agg-strict-parse-number-string nil))))
      (let ((end i))
        (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
        (when (/= i n) (return-from %agg-strict-parse-number-string nil))
        (let* ((tok (subseq s start end))
               (*read-default-float-format* 'double-float))
          (handler-case
              ;; Ensure decimal point or float coercion handles '50', '+50', '1e1', '-0.0'
              (let ((parsed (read-from-string tok)))
                (if (realp parsed)
                    (float parsed 1.0d0)
                    nil))
            (error () nil)))))))

(defun %agg-parse-fraction (fn-name raw max-val)
  "Validate and return RAW as a double-float in [0.0, MAX-VAL]."
  (let ((d (cond
             ((sql-null-p raw) (%agg-fraction-err fn-name max-val))
             ((integerp raw)
              (handler-case (float raw 1.0d0)
                (error () (%agg-fraction-err fn-name max-val))))
             ((floatp raw) (float raw 1.0d0))
             ((stringp raw)
              (or (%agg-strict-parse-number-string raw)
                  (%agg-fraction-err fn-name max-val)))
             (t (%agg-fraction-err fn-name max-val)))))
    (when (or (not (finite-double-p d)) (< d 0.0d0) (> d max-val))
      (%agg-fraction-err fn-name max-val))
    ;; Normalize -0.0 to 0.0
    (if (= d 0.0d0) 0.0d0 d)))

(defun %agg-check-consistent-fraction (fn-name p-arg max-val n-rows)
  "Validate constant or per-row fraction argument across N-ROWS.
Returns the validated fraction as double-float in [0.0, MAX-VAL]."
  (if (listp p-arg)
      (progn
        (unless (= (length p-arg) n-rows)
          (error 'sql-runtime-error
                 :message (format nil "~A() fraction list length must match values length" fn-name)))
        (let ((first-p nil)
              (seen nil))
          (dolist (raw p-arg first-p)
            (let ((cur (%agg-parse-fraction fn-name raw max-val)))
              (if (not seen)
                  (setq first-p cur seen t)
                  (when (/= cur first-p)
                    (error 'sql-runtime-error
                           :message (format nil "the fraction argument to ~A() is not the same for all input rows"
                                            fn-name))))))))
      (%agg-parse-fraction fn-name p-arg max-val)))

(defun %agg-collect-numeric-sorted (fn-name vals)
  "Filter out NULLs, verify every non-NULL value is numeric and finite, and return
a sorted vector of double-floats (or NIL when all rows were NULL)."
  (let ((acc nil)
        (cnt 0))
    (dolist (v vals)
      (unless (sql-null-p v)
        (unless (sql-number-p v)
          (error 'sql-runtime-error
                 :message (format nil "input to ~A() is not numeric" fn-name)))
        (let ((d (handler-case (float v 1.0d0)
                   (arithmetic-error ()
                     (error 'sql-runtime-error
                            :message (format nil "Inf input to ~A()" fn-name))))))
          (unless (finite-double-p d)
            (error 'sql-runtime-error
                   :message (format nil "Inf input to ~A()" fn-name)))
          (push d acc)
          (incf cnt))))
    (when (= cnt 0)
      (return-from %agg-collect-numeric-sorted nil))
    (let ((vec (make-array cnt))
          (i 0))
      (dolist (d acc)
        (setf (aref vec i) d)
        (incf i))
      (sort vec #'<))))

(defun %agg-compute-percentile (fn-name vals p-arg max-val discrete-p)
  "Compute median/percentile/percentile_cont/percentile_disc matching SQLite 3.53.1."
  (when (null vals)
    (return-from %agg-compute-percentile +sql-null+))
  (let* ((p (%agg-check-consistent-fraction fn-name p-arg max-val (length vals)))
         (sorted (%agg-collect-numeric-sorted fn-name vals)))
    (when (null sorted)
      (return-from %agg-compute-percentile +sql-null+))
    (let ((n (length sorted)))
      (when (= n 1)
        (return-from %agg-compute-percentile (aref sorted 0)))
      (let* ((frac (if (= max-val 100.0d0) (/ p 100.0d0) p))
             (ix (* frac (float (1- n) 1.0d0)))
             (idx (floor ix)))
        (cond
          (discrete-p
           (aref sorted (min idx (1- n))))
          ((or (>= idx (1- n)) (= ix (float idx 1.0d0)))
           (aref sorted (min idx (1- n))))
          (t
           (let ((lo (aref sorted idx))
                 (hi (aref sorted (1+ idx)))
                 (f (- ix (float idx 1.0d0))))
             (handler-case
                 (+ lo (* f (- hi lo)))
               (arithmetic-error ()
                 (error 'sql-unsupported-error :code "0A000"
                        :message (format nil "non-finite result in ~A()" fn-name)))))))))))

;;; --- PostgreSQL 17.12 statistics, any_value, and bitwise aggregates --------

(defun %agg-pg-stats (fn-name vals sample-p stddev-p)
  "Compute PG 17.12 var_pop/var_samp/stddev_pop/stddev_samp using shifted two-pass.
Returns NULL for 0 non-NULL rows; NULL for sample stats on 1 row; 0 for pop stats on
1 finite row; 'NaN' for pop stats on 1 non-finite row or any stats on >=2 rows with
any NaN/Infinity/-Infinity. Uses exact integer/rational arithmetic when all inputs
are integers, and raises SQLSTATE 22003 on finite-input arithmetic overflow."
  (let ((n 0)
        (raw nil)
        (all-int-p t)
        (saw-special nil))
    (dolist (v vals)
      (unless (sql-null-p v)
        (incf n)
        (let ((sk (pg-special-float-kind v)))
          (cond
            (sk (setq saw-special t))
            ((integerp v)
             (unless saw-special
               (push v raw)))
            (t
             (unless saw-special
               (setq all-int-p nil))
             (let ((x (cond
                        ((floatp v)
                         (let ((d (float v 1.0d0)))
                           (if (finite-double-p d)
                               d
                               (progn (setq saw-special t) nil))))
                        ((stringp v)
                         (or (%agg-strict-parse-number-string v)
                             (error 'sql-runtime-error :code "22P02"
                                    :message (format nil "invalid input syntax for type double precision: ~S" v))))
                        (t
                         (error 'sql-runtime-error :code "42883"
                                :message (format nil "function ~A(unknown) does not exist" fn-name))))))
               (cond
                 ((null x) nil)
                 ((not (finite-double-p x)) (setq saw-special t))
                 ((not saw-special) (push x raw)))))))))
    (cond
      ((= n 0) +sql-null+)
      ((and sample-p (= n 1)) +sql-null+)
      (saw-special "NaN")
      ((= n 1) (pg-maybe-int 0.0d0))
      (all-int-p
       (let* ((denom (if sample-p (1- n) n))
              (x0 (first raw))
              (sum-dx 0))
         (dolist (x raw)
           (incf sum-dx (- x x0)))
         (let ((mean-dx (/ sum-dx n))
               (m2 0))
           (dolist (x raw)
             (let ((d (- (- x x0) mean-dx)))
               (incf m2 (* d d))))
           (let ((var-rat (/ m2 denom)))
             (when (< var-rat 0) (setq var-rat 0))
             (handler-case
                 (let ((var-d (float var-rat 1.0d0)))
                   (unless (finite-double-p var-d)
                     (error 'sql-runtime-error :code "22003"
                            :message "value out of range: overflow"))
                   (if stddev-p
                       (let ((sd (sqrt var-d)))
                         (if (finite-double-p sd)
                             (pg-maybe-int sd)
                             (error 'sql-runtime-error :code "22003"
                                    :message "value out of range: overflow")))
                       (pg-maybe-int var-d)))
               (sql-runtime-error (e) (error e))
               (arithmetic-error ()
                 (error 'sql-runtime-error :code "22003"
                        :message "value out of range: overflow")))))))
      (t
       (let ((nf (float n 1.0d0))
             (denom (float (if sample-p (1- n) n) 1.0d0))
             (xs (mapcar (lambda (v)
                           (if (integerp v)
                               (handler-case
                                   (let ((d (float v 1.0d0)))
                                     (unless (finite-double-p d)
                                       (error 'sql-runtime-error :code "22003"
                                              :message "value out of range: overflow"))
                                     d)
                                 (sql-runtime-error (e) (error e))
                                 (arithmetic-error ()
                                   (error 'sql-runtime-error :code "22003"
                                          :message "value out of range: overflow")))
                               v))
                         raw))
             (x0 nil))
         (setq x0 (first xs))
         (handler-case
             ;; Shift by x0 to avoid catastrophic cancellation on large offsets,
             ;; then apply exact two-pass variance.
             (let ((sum-dx 0.0d0))
               (dolist (x xs)
                 (incf sum-dx (- x x0)))
               (unless (finite-double-p sum-dx)
                 (error 'sql-runtime-error :code "22003"
                        :message "value out of range: overflow"))
               (let ((mean-dx (/ sum-dx nf))
                     (m2 0.0d0))
                 (dolist (x xs)
                   (let ((d (- (- x x0) mean-dx)))
                     (incf m2 (* d d))))
                 (let ((var (/ m2 denom)))
                   (cond
                     ((not (finite-double-p var))
                      (error 'sql-runtime-error :code "22003"
                             :message "value out of range: overflow"))
                     ((< var 0.0d0) (pg-maybe-int 0.0d0))
                     (stddev-p
                      (let ((sd (sqrt var)))
                        (if (finite-double-p sd)
                            (pg-maybe-int sd)
                            (error 'sql-runtime-error :code "22003"
                                   :message "value out of range: overflow"))))
                     (t (pg-maybe-int var))))))
           (sql-runtime-error (e) (error e))
           (arithmetic-error ()
             (error 'sql-runtime-error :code "22003"
                    :message "value out of range: overflow"))))))))

(defun %agg-any-value (vals)
  "PG 17.12 any_value(x): return the first non-NULL value, or NULL if empty/all-NULL."
  (dolist (v vals +sql-null+)
    (unless (sql-null-p v)
      (return-from %agg-any-value v))))

(defun %agg-bit-op (fn-name vals op)
  "PG 17.12 bit_and/bit_or/bit_xor over integer values.
Skips NULLs; empty/all-NULL returns NULL."
  (let ((acc nil))
    (dolist (v vals (or acc +sql-null+))
      (unless (sql-null-p v)
        (let ((iv (cond
                    ((integerp v) v)
                    ((floatp v)
                     (error 'sql-runtime-error :code "42883"
                            :message (format nil "function ~A(double precision) does not exist" fn-name)))
                    ((stringp v)
                     (or (ignore-errors (parse-integer v :junk-allowed nil))
                         (error 'sql-runtime-error :code "22P02"
                                :message (format nil "invalid input syntax for type integer: ~S" v))))
                    (t
                     (error 'sql-runtime-error :code "42883"
                            :message (format nil "function ~A(unknown) does not exist" fn-name))))))
          (setq acc (if (null acc) iv (funcall op acc iv))))))))

;;; --- PostgreSQL 17.12 SQL2003 binary aggregates ----------------------------

(defun %agg-pg-parse-num-arg (fn-name v)
  "Parse a non-NULL numeric arg for PG binary aggregates.
Returns (values NUM SPECIAL-KIND) where SPECIAL-KIND is :nan/:pos-inf/:neg-inf or NIL."
  (let ((sk (pg-special-float-kind v)))
    (cond
      (sk (values nil sk))
      ((integerp v) (values v nil))
      ((floatp v)
       (let ((d (float v 1.0d0)))
         (if (finite-double-p d)
             (values d nil)
             (values nil (cond ((/= d d) :nan)
                               ((< d 0.0d0) :neg-inf)
                               (t :pos-inf))))))
      ((stringp v)
       (let* ((parsed (pg-parse-float v "double precision"))
              (psk (pg-special-float-kind parsed)))
         (cond
           (psk (values nil psk))
           ((finite-double-p parsed) (values parsed nil))
           (t (values nil (cond ((/= parsed parsed) :nan)
                                ((< parsed 0.0d0) :neg-inf)
                                (t :pos-inf)))))))
      (t
       (error 'sql-runtime-error :code "42883"
              :message (format nil "function ~A(unknown, unknown) does not exist" fn-name))))))

(defun %agg-pg-to-finite-double (v)
  "Convert numeric V to a finite double-float or raise SQLSTATE 22003 on overflow."
  (handler-case
      (let ((d (float v 1.0d0)))
        (unless (finite-double-p d)
          (error 'sql-runtime-error :code "22003"
                 :message "value out of range: overflow"))
        d)
    (sql-runtime-error (e) (error e))
    (arithmetic-error ()
      (error 'sql-runtime-error :code "22003"
             :message "value out of range: overflow"))))

(defun %agg-pg-finish-double (v)
  "Convert finite numeric V to double-float (22003 on overflow).
Preserves floating-point runtime type so surrounding arithmetic (e.g. avg(x)/2)
never collapses to integer division."
  (%agg-pg-to-finite-double v))

(defun %agg-pg-binary-stats (fn-name pairs)
  "Compute PG 17.12 SQL2003 binary aggregates over (Y . X) cons pairs.
Per SQL2003 and PostgreSQL, Y is the 1st argument and X is the 2nd argument."
  ;; Fast counting-only path for regr_count (avoids materializing X/Y lists).
  (when (string= fn-name "regr_count")
    (let ((cnt 0))
      (dolist (p pairs (return-from %agg-pg-binary-stats cnt))
        (let ((y (car p))
              (x (cdr p)))
          (unless (or (sql-null-p y) (sql-null-p x))
            ;; Still validate numeric syntax on non-NULL inputs to match PG.
            (%agg-pg-parse-num-arg fn-name y)
            (%agg-pg-parse-num-arg fn-name x)
            (incf cnt))))))
  (let ((n 0)
        (xs nil)
        (ys nil)
        (all-int-p t)
        (x-special nil)
        (y-special nil))
    (dolist (kv pairs)
      (let ((yv (car kv))
            (xv (cdr kv)))
        (unless (or (sql-null-p yv) (sql-null-p xv))
          (incf n)
          (multiple-value-bind (yp ysk) (%agg-pg-parse-num-arg fn-name yv)
            (multiple-value-bind (xp xsk) (%agg-pg-parse-num-arg fn-name xv)
              (when ysk (setq y-special (pg-special-float-add-kind y-special ysk)))
              (when xsk (setq x-special (pg-special-float-add-kind x-special xsk)))
              (when (and (null ysk) (null y-special))
                (unless (integerp yp) (setq all-int-p nil))
                (push yp ys))
              (when (and (null xsk) (null x-special))
                (unless (integerp xp) (setq all-int-p nil))
                (push xp xs)))))))
    ;; Empty / all-incomplete-pairs -> NULL for all other binary aggregates.
    (when (= n 0)
      (return-from %agg-pg-binary-stats +sql-null+))
    ;; covar_samp returns NULL for n <= 1 even when the single pair has Inf/NaN.
    (when (and (string= fn-name "covar_samp") (= n 1))
      (return-from %agg-pg-binary-stats +sql-null+))
    (let ((x-zero-var nil)
          (y-zero-var nil)
          (sxx 0.0d0)
          (syy 0.0d0)
          (sxy 0.0d0)
          (avgx 0.0d0)
          (avgy 0.0d0))
      (if (and all-int-p (null x-special) (null y-special))
          ;; Exact integer/rational shifted two-pass path.
          (let* ((x0 (first xs))
                 (y0 (first ys))
                 (sum-dx 0)
                 (sum-dy 0))
            (dolist (x xs) (incf sum-dx (- x x0)))
            (dolist (y ys) (incf sum-dy (- y y0)))
            (let ((mean-dx (/ sum-dx n))
                  (mean-dy (/ sum-dy n)))
              (setq avgx (+ x0 mean-dx)
                    avgy (+ y0 mean-dy))
              (let ((rsxx 0)
                    (rsyy 0)
                    (rsxy 0))
                (do ((px xs (cdr px))
                     (py ys (cdr py)))
                    ((null px))
                  (let ((dx (- (- (car px) x0) mean-dx))
                        (dy (- (- (car py) y0) mean-dy)))
                    (incf rsxx (* dx dx))
                    (incf rsyy (* dy dy))
                    (incf rsxy (* dx dy))))
                (setq sxx rsxx
                      syy rsyy
                      sxy rsxy
                      x-zero-var (= rsxx 0)
                      y-zero-var (= rsyy 0)))))
          ;; Floating-point shifted two-pass path (handles partial special floats).
          (let ((nf (float n 1.0d0))
                (saved-mean-dx 0.0d0)
                (saved-mean-dy 0.0d0))
            (handler-case
                (progn
                  (when (null x-special)
                    (let* ((xd (mapcar #'%agg-pg-to-finite-double xs))
                           (x0 (first xd))
                           (sum-dx 0.0d0))
                      (setq xs xd)
                      (dolist (x xd) (incf sum-dx (- x x0)))
                      (unless (finite-double-p sum-dx)
                        (error 'sql-runtime-error :code "22003"
                               :message "value out of range: overflow"))
                      (let ((mean-dx (/ sum-dx nf))
                            (acc-xx 0.0d0))
                        (setq saved-mean-dx mean-dx
                              avgx (+ x0 mean-dx))
                        (unless (finite-double-p avgx)
                          (error 'sql-runtime-error :code "22003"
                                 :message "value out of range: overflow"))
                        (if (= n 1)
                            (setq sxx 0.0d0 x-zero-var t)
                            (progn
                              (dolist (x xd)
                                (let ((dx (- (- x x0) mean-dx)))
                                  (incf acc-xx (* dx dx))))
                              (unless (finite-double-p acc-xx)
                                (error 'sql-runtime-error :code "22003"
                                       :message "value out of range: overflow"))
                              (setq sxx acc-xx
                                    x-zero-var (= acc-xx 0.0d0)))))))
                  (when (null y-special)
                    (let* ((yd (mapcar #'%agg-pg-to-finite-double ys))
                           (y0 (first yd))
                           (sum-dy 0.0d0))
                      (setq ys yd)
                      (dolist (y yd) (incf sum-dy (- y y0)))
                      (unless (finite-double-p sum-dy)
                        (error 'sql-runtime-error :code "22003"
                               :message "value out of range: overflow"))
                      (let ((mean-dy (/ sum-dy nf))
                            (acc-yy 0.0d0))
                        (setq saved-mean-dy mean-dy
                              avgy (+ y0 mean-dy))
                        (unless (finite-double-p avgy)
                          (error 'sql-runtime-error :code "22003"
                                 :message "value out of range: overflow"))
                        (if (= n 1)
                            (setq syy 0.0d0 y-zero-var t)
                            (progn
                              (dolist (y yd)
                                (let ((dy (- (- y y0) mean-dy)))
                                  (incf acc-yy (* dy dy))))
                              (unless (finite-double-p acc-yy)
                                (error 'sql-runtime-error :code "22003"
                                       :message "value out of range: overflow"))
                              (setq syy acc-yy
                                    y-zero-var (= acc-yy 0.0d0)))))))
                  (when (and (null x-special) (null y-special))
                    (if (= n 1)
                        (setq sxy 0.0d0)
                        (let* ((x0 (first xs))
                               (y0 (first ys))
                               ;; Reuse the exact shifted means from the X/Y passes so
                               ;; covariance and variances share the exact same center.
                               (mean-dx saved-mean-dx)
                               (mean-dy saved-mean-dy)
                               (acc-xy 0.0d0))
                          (do ((px xs (cdr px))
                               (py ys (cdr py)))
                              ((null px))
                            (let ((dx (- (- (car px) x0) mean-dx))
                                  (dy (- (- (car py) y0) mean-dy)))
                              (incf acc-xy (* dx dy))))
                          (unless (finite-double-p acc-xy)
                            (error 'sql-runtime-error :code "22003"
                                   :message "value out of range: overflow"))
                          (setq sxy acc-xy)))))
              (sql-runtime-error (e) (error e))
              (arithmetic-error ()
                (error 'sql-runtime-error :code "22003"
                       :message "value out of range: overflow")))))
      (handler-case
          (cond
            ((string= fn-name "regr_avgx")
             (if x-special
                 (pg-special-float-string x-special)
                 (%agg-pg-finish-double avgx)))
            ((string= fn-name "regr_avgy")
             (if y-special
                 (pg-special-float-string y-special)
                 (%agg-pg-finish-double avgy)))
            ((string= fn-name "regr_sxx")
             (if x-special "NaN" (%agg-pg-finish-double sxx)))
            ((string= fn-name "regr_syy")
             (if y-special "NaN" (%agg-pg-finish-double syy)))
            ((string= fn-name "regr_sxy")
             (if (or x-special y-special) "NaN" (%agg-pg-finish-double sxy)))
            ((string= fn-name "covar_pop")
             (if (or x-special y-special)
                 "NaN"
                 (%agg-pg-finish-double (/ sxy n))))
            ((string= fn-name "covar_samp")
             (if (or x-special y-special)
                 "NaN"
                 (%agg-pg-finish-double (/ sxy (1- n)))))
            ((string= fn-name "regr_slope")
             (cond
               ((and (null x-special) x-zero-var) +sql-null+)
               ((or x-special y-special) "NaN")
               (t (%agg-pg-finish-double (/ sxy sxx)))))
            ((string= fn-name "regr_intercept")
             (cond
               ((and (null x-special) x-zero-var) +sql-null+)
               ((or x-special y-special) "NaN")
               (t (%agg-pg-finish-double (- avgy (* (/ sxy sxx) avgx))))))
            ((string= fn-name "regr_r2")
             (cond
               ;; Match PG 17.12 check order: Sxx == 0 -> NULL, then Syy == 0 -> 1.0,
               ;; then NaN/Inf propagation.
               ((and (null x-special) x-zero-var) +sql-null+)
               ((and (null y-special) y-zero-var) 1.0d0)
               ((or x-special y-special) "NaN")
               (t
                (if (and (rationalp sxx) (rationalp syy) (rationalp sxy))
                    (%agg-pg-finish-double (/ (* sxy sxy) (* sxx syy)))
                    (%agg-pg-finish-double (* (/ sxy sxx) (/ sxy syy)))))))
            ((string= fn-name "corr")
             (cond
               ((or (and (null x-special) x-zero-var)
                    (and (null y-special) y-zero-var))
                +sql-null+)
               ((or x-special y-special) "NaN")
               (t
                (let* ((dxx (%agg-pg-to-finite-double sxx))
                       (dyy (%agg-pg-to-finite-double syy))
                       (dxy (%agg-pg-to-finite-double sxy))
                       (prod (ignore-errors (* dxx dyy)))
                       (denom (if (and prod (finite-double-p prod) (> prod 0.0d0))
                                  (sqrt prod)
                                  (* (sqrt dxx) (sqrt dyy)))))
                  (%agg-pg-finish-double (/ dxy denom))))))
            (t
             (error 'sql-runtime-error
                    :message (format nil "no such aggregate function: ~A" fn-name))))
        (sql-runtime-error (e) (error e))
        (arithmetic-error ()
          (error 'sql-runtime-error :code "22003"
                 :message "value out of range: overflow"))))))

;;; --- Public dispatchers ----------------------------------------------------

(defun compute-extra-aggregate (name vals &optional (arg2 nil arg2-supplied-p))
  "Evaluate one of the extra aggregate functions over VALS (a list of SQL values).
For 2-arg aggregates (string_agg, percentile, percentile_cont, percentile_disc),
ARG2 is either a single constant SQL value or a list of per-row SQL values."
  (let ((nm (string-downcase name)))
    (cond
      ((string= nm "json_group_array")
       (when arg2-supplied-p
         (error 'sql-runtime-error
                :message "wrong number of arguments to function json_group_array()"))
       (%agg-json-render (%agg-group-array-node vals)))
      ((string= nm "jsonb_group_array")
       (when arg2-supplied-p
         (error 'sql-runtime-error
                :message "wrong number of arguments to function jsonb_group_array()"))
       (jnode->jsonb-blob (%agg-group-array-node vals)))
      ((string= nm "median")
       (when arg2-supplied-p
         (error 'sql-runtime-error
                :message "wrong number of arguments to function median()"))
       (%agg-compute-percentile "median" vals 50.0d0 100.0d0 nil))
      ((string= nm "string_agg")
       (unless arg2-supplied-p
         (error 'sql-runtime-error
                :message "wrong number of arguments to function string_agg()"))
       (%agg-string-agg vals arg2))
      ((string= nm "percentile")
       (unless arg2-supplied-p
         (error 'sql-runtime-error
                :message "wrong number of arguments to function percentile()"))
       (%agg-compute-percentile "percentile" vals arg2 100.0d0 nil))
      ((string= nm "percentile_cont")
       (unless arg2-supplied-p
         (error 'sql-runtime-error
                :message "wrong number of arguments to function percentile_cont()"))
       (%agg-compute-percentile "percentile_cont" vals arg2 1.0d0 nil))
      ((string= nm "percentile_disc")
       (unless arg2-supplied-p
         (error 'sql-runtime-error
                :message "wrong number of arguments to function percentile_disc()"))
       (%agg-compute-percentile "percentile_disc" vals arg2 1.0d0 t))
      ((or (string= nm "json_group_object") (string= nm "jsonb_group_object"))
       (error 'sql-runtime-error
              :message (format nil "use compute-extra-aggregate-2 for ~A()" nm)))
      ((and (postgres-dialect-p)
            (member nm *extra-pg-agg-1-names* :test #'string=))
       (when arg2-supplied-p
         (error 'sql-runtime-error
                :message (format nil "wrong number of arguments to function ~A()" nm)))
       (cond
         ((string= nm "var_pop") (%agg-pg-stats nm vals nil nil))
         ((or (string= nm "var_samp") (string= nm "variance"))
          (%agg-pg-stats nm vals t nil))
         ((string= nm "stddev_pop") (%agg-pg-stats nm vals nil t))
         ((or (string= nm "stddev_samp") (string= nm "stddev"))
          (%agg-pg-stats nm vals t t))
         ((string= nm "any_value") (%agg-any-value vals))
         ((string= nm "bit_and") (%agg-bit-op nm vals #'logand))
         ((string= nm "bit_or") (%agg-bit-op nm vals #'logior))
         ((string= nm "bit_xor") (%agg-bit-op nm vals #'logxor))
         ((string= nm "mode")
          (error 'sql-runtime-error :code "42809"
                 :message "WITHIN GROUP is required for ordered-set aggregate mode"))))
      ((and (postgres-dialect-p)
            (member nm *extra-pg-agg-2-names* :test #'string=))
       (error 'sql-runtime-error
              :message (format nil "use compute-extra-aggregate-2 for ~A()" nm)))
      (t
       (error 'sql-runtime-error
              :message (format nil "no such aggregate function: ~A" name))))))

(defun compute-extra-aggregate-2 (name pairs)
  "Evaluate a 2-arg extra aggregate function over PAIRS (list of (ARG1 . ARG2) conses)."
  (let ((nm (string-downcase name)))
    (cond
      ((string= nm "json_group_object")
       (%agg-json-render (%agg-group-object-node pairs)))
      ((string= nm "jsonb_group_object")
       (jnode->jsonb-blob (%agg-group-object-node pairs)))
      ((string= nm "string_agg")
       (%agg-string-agg-pairs pairs))
      ((string= nm "percentile")
       (%agg-compute-percentile "percentile" (mapcar #'car pairs) (mapcar #'cdr pairs) 100.0d0 nil))
      ((string= nm "percentile_cont")
       (when (postgres-dialect-p)
         (error 'sql-runtime-error :code "42809"
                :message "WITHIN GROUP is required for ordered-set aggregate percentile_cont"))
       (%agg-compute-percentile "percentile_cont" (mapcar #'car pairs) (mapcar #'cdr pairs) 1.0d0 nil))
      ((string= nm "percentile_disc")
       (when (postgres-dialect-p)
         (error 'sql-runtime-error :code "42809"
                :message "WITHIN GROUP is required for ordered-set aggregate percentile_disc"))
       (%agg-compute-percentile "percentile_disc" (mapcar #'car pairs) (mapcar #'cdr pairs) 1.0d0 t))
      ((and (postgres-dialect-p)
            (member nm *extra-pg-agg-2-names* :test #'string=))
       (%agg-pg-binary-stats nm pairs))
      ((or (member nm *extra-agg-1-names* :test #'string=)
           (and (postgres-dialect-p)
                (member nm *extra-pg-agg-1-names* :test #'string=)))
       (error 'sql-runtime-error
              :message (format nil "wrong number of arguments to function ~A()" nm)))
      (t
       (error 'sql-runtime-error
              :message (format nil "no such aggregate function: ~A" name))))))

;;; --- In-aggregate ORDER BY & quantified subquery comparisons (PG parity) ---

(defun agg-order-nulls-effective (dir nulls)
  "Effective NULL placement for in-aggregate ORDER BY.
PostgreSQL defaults to ASC -> NULLS LAST, DESC -> NULLS FIRST."
  (or nulls
      (if (postgres-dialect-p)
          (if (eq dir :desc) :first :last)
          (if (eq dir :desc) :last :first))))

(defun agg-order-rows (node rows groups db params outers)
  "Stably sort ROWS according to (func-expr-order-by NODE).
Returns ROWS unchanged when NODE has no ORDER BY or fewer than 2 rows."
  (let ((order-items (func-expr-order-by node)))
    (when (or (null order-items) (null rows) (null (cdr rows)))
      (return-from agg-order-rows rows))
    (let ((colls (mapcar (lambda (oi)
                           (expr-collation-name (order-item-expr oi) db groups))
                         order-items))
          (eff-items (mapcar (lambda (oi)
                               (let ((dir (order-item-dir oi)))
                                 (make-order-item
                                  :expr (order-item-expr oi)
                                  :dir dir
                                  :nulls (agg-order-nulls-effective
                                          dir (order-item-nulls oi)))))
                             order-items))
          (decorated nil)
          (idx 0))
      (dolist (r rows)
        (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                              :db db :params params))
               (keys (mapcar (lambda (oi) (eval-expr (order-item-expr oi) ec))
                             order-items)))
          (push (list keys idx r) decorated)
          (incf idx)))
      (let ((sorted (sort (nreverse decorated)
                          (lambda (a b)
                            (let ((c (compare-key-lists (first a) (first b)
                                                        eff-items colls)))
                              (if (= c 0)
                                  (< (second a) (second b))
                                  (< c 0)))))))
        (mapcar #'third sorted)))))

(defun eval-quantified (e ec)
  "Evaluate `lhs <op> ALL|ANY|SOME (subquery)' with faithful SQL 3-valued logic.
Empty subquery -> 1 for ALL, 0 for ANY (even when lhs is NULL).
Multi-column subquery -> sql-runtime-error (SQLSTATE 42601)."
  (let* ((db (ectx-db ec))
         (op (quantified-expr-op e))
         (quant (quantified-expr-quantifier e))
         (arg-e (quantified-expr-left e))
         (q (quantified-expr-query e))
         (v (eval-expr arg-e ec))
         (vaff (expr-affinity arg-e db nil ec))
         (coll (expr-collation-name arg-e db nil ec)))
    (multiple-value-bind (cols rows)
        (exec-select q db (ectx-params ec) ec)
      (unless (= (length cols) 1)
        (error 'sql-runtime-error :code "42601"
               :message (format nil "sub-select returns ~D columns - expected 1"
                                (length cols))))
      (when (null rows)
        (return-from eval-quantified (if (eq quant :all) 1 0)))
      (let ((qaff (or (%select-expr-affinity q db) :none)))
        (multiple-value-bind (laff-apply raff-apply)
            (sql-comparison-affinities vaff qaff)
          (let ((lv (if laff-apply (sql-apply-affinity v laff-apply) v))
                (has-null nil))
            (dolist (r rows)
              (let* ((raw-r (aref r 0))
                     (rv (if raff-apply (sql-apply-affinity raw-r raff-apply) raw-r))
                     (cmp (sql-compare-op op lv rv coll)))
                (cond
                  ((sql-null-p cmp) (setq has-null t))
                  ((and (eq quant :all) (eql cmp 0))
                   (return-from eval-quantified 0))
                  ((and (eq quant :any) (eql cmp 1))
                   (return-from eval-quantified 1)))))
            (cond
              (has-null +sql-null+)
              ((eq quant :all) 1)
              (t 0))))))))
