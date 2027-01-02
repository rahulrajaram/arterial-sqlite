(in-package #:asql.exec)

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

(defun window-misuse (e &optional clause)
  "Signal \"misuse of window function\" runtime error for E (SQLSTATE 42P20 in
PostgreSQL mode, 42803 in SQLite mode)."
  (if (postgres-dialect-p)
      (error 'sql-runtime-error :code "42P20"
             :message (if clause
                          (format nil "window functions are not allowed in ~A" clause)
                          (format nil "misuse of window function ~A()"
                                  (string-downcase (func-expr-name e)))))
      (error 'sql-runtime-error :code "42803"
             :message (format nil "misuse of window function ~A()"
                              (string-downcase (func-expr-name e))))))

(defun window-check-misuse (e &optional clause)
  "Refuse a window call inside E, a clause position where window calls are forbidden."
  (when e
    (walk-expr (lambda (x) (when (window-func-node-p x) (window-misuse x clause))) e)))

(defun window-check-from (ref)
  "Refuse a window call in a JOIN ... ON predicate of the FROM clause REF."
  (when ref
    (cond ((join-ref-p ref)
           (window-check-misuse (join-ref-on ref) "JOIN/ON")
           (window-check-from (join-ref-left ref))
           (window-check-from (join-ref-right ref)))
          (t nil))))

(defun collect-window-nodes (stmt)
  "The distinct window call nodes of STMT's select list (and ORDER BY in
PostgreSQL mode), in order of appearance."
  (let ((acc nil))
    (dolist (it (stmt-select-columns stmt))
      (let ((e (select-item-expr it)))
        (when e
          (walk-expr (lambda (x)
                       (when (window-func-node-p x)
                         (pushnew x acc :test #'eq)))
                     e))))
    (when (postgres-dialect-p)
      (dolist (oi (stmt-select-order-by stmt))
        (let ((e (order-item-expr oi)))
          (when e
            (walk-expr (lambda (x)
                         (when (window-func-node-p x)
                           (pushnew x acc :test #'eq)))
                       e)))))
    (nreverse acc)))

(defun window-sqlstate (pg-code &optional (sqlite-code "42803"))
  "Return PG-CODE in PostgreSQL dialect, else SQLITE-CODE."
  (if (postgres-dialect-p) pg-code sqlite-code))

(defun window-agg-arity-ok-p (node)
  "True when NODE names an aggregate that can be evaluated over a window frame
with the argument count it was written with."
  (let ((nm (string-downcase (func-expr-name node)))
        (nargs (length (func-expr-args node))))
    (cond ((string= nm "count") (or (func-expr-star node) (= nargs 1)))
          ((member nm '("sum" "avg" "total") :test #'string=) (= nargs 1))
          ((string= nm "group_concat") (or (= nargs 1) (= nargs 2)))
          ((member nm '("min" "max") :test #'string=) (= nargs 1))
          ((member nm '("bool_and" "every" "bool_or") :test #'string=) (= nargs 1))
          ((extra-agg-arity-p nm nargs) t)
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
      ((string= nm "first_value") :first-value)
      ((string= nm "last_value") :last-value)
      ((string= nm "nth_value") :nth-value)
      ((string= nm "ntile") :ntile)
      ((string= nm "percent_rank") :percent-rank)
      ((string= nm "cume_dist") :cume-dist)
      ((window-agg-arity-ok-p node) :agg)
      ((or (member nm '("count" "sum" "avg" "total" "min" "max" "group_concat"
                        "bool_and" "every" "bool_or")
                   :test #'string=)
           (extra-agg-name-p nm))
       (wrong-arg-count nm))
      (t (error 'sql-runtime-error :code "42809"
                :message (format nil "~A() may not be used as a window function"
                                 nm))))))

(defun pg-range-type-oid-and-name (type-name)
  "Map a declared or cast SQL type string to (values OID PG-DISPLAY-NAME) for
PostgreSQL RANGE offset validation, or (values NIL NIL) when unknown."
  (when (and (stringp type-name) (> (length type-name) 0))
    (let* ((lc (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) type-name)))
           (paren (position #\( lc))
           (base (if paren
                     (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq lc 0 paren))
                     lc)))
      (cond
        ((member base '("bool" "boolean") :test #'string=) (values 16 "boolean"))
        ((member base '("blob" "bytea") :test #'string=) (values 17 "bytea"))
        ((member base '("bigint" "int8") :test #'string=) (values 20 "bigint"))
        ((member base '("smallint" "int2") :test #'string=) (values 21 "smallint"))
        ((member base '("int" "integer" "int4" "serial") :test #'string=) (values 23 "integer"))
        ((member base '("text" "clob") :test #'string=) (values 25 "text"))
        ((member base '("real" "float4") :test #'string=) (values 700 "real"))
        ((member base '("double" "double precision" "float8" "float") :test #'string=)
         (values 701 "double precision"))
        ((member base '("char" "character" "bpchar") :test #'string=) (values 1042 "character"))
        ((member base '("varchar" "character varying") :test #'string=)
         (values 1043 "character varying"))
        ((string= base "date") (values 1082 "date"))
        ((member base '("time" "time without time zone") :test #'string=)
         (values 1083 "time without time zone"))
        ((member base '("timestamp" "datetime" "timestamp without time zone") :test #'string=)
         (values 1114 "timestamp without time zone"))
        ((member base '("timestamptz" "timestamp with time zone") :test #'string=)
         (values 1184 "timestamp with time zone"))
        ((string= base "interval") (values 1186 "interval"))
        ((member base '("timetz" "time with time zone") :test #'string=)
         (values 1266 "time with time zone"))
        ((member base '("numeric" "decimal") :test #'string=) (values 1700 "numeric"))
        (t (values nil nil))))))

(defun pg-expr-range-static-type (e db groups)
  "Infer (values OID PG-DISPLAY-NAME) for expression E when unambiguous in
PostgreSQL.  Untyped string literals and NULL return (values NIL NIL)."
  (cond
    ((null e) (values nil nil))
    ((cast-expr-p e) (pg-range-type-oid-and-name (cast-expr-type e)))
    ((and (unary-expr-p e) (eq (unary-expr-op e) :neg))
     (pg-expr-range-static-type (unary-expr-arg e) db groups))
    ((col-expr-p e)
     (when (and db groups)
       (multiple-value-bind (ci ok)
           (%resolve-colinfo-scoped db (col-expr-table e) (col-expr-name e) groups nil)
         (when (and ok ci (colinfo-type ci))
           (pg-range-type-oid-and-name (colinfo-type ci))))))
    ((lit-expr-p e)
     (let ((v (lit-expr-value e)))
       (cond
         ((lit-expr-bool-p e) (values 16 "boolean"))
         ((integerp v)
          (if (and (>= v -2147483648) (<= v 2147483647))
              (values 23 "integer")
              (values 20 "bigint")))
         ((floatp v) (values 1700 "numeric"))
         (t (values nil nil)))))
    (t (values nil nil))))

(defun pg-range-offset-supported-p (col-oid off-oid)
  "Return T when PostgreSQL supports RANGE offset PRECEDING/FOLLOWING for
COL-OID and OFF-OID, :no-offsets when COL-OID never supports RANGE offsets, or
NIL when the pair is unsupported."
  (cond
    ((member col-oid '(16 17 25 1042 1043)) :no-offsets)
    ((null off-oid) t)
    ((member col-oid '(20 21 23))
     (not (null (member off-oid '(20 21 23)))))
    ((eql col-oid 1700)
     (not (null (member off-oid '(20 21 23 1700)))))
    ((member col-oid '(700 701))
     (not (null (member off-oid '(20 21 23 700 701 1700)))))
    ((member col-oid '(1082 1083 1114 1184 1186 1266))
     (eql off-oid 1186))
    (t t)))

(defun window-validate-range-offset-types (spec db groups)
  "Validate PostgreSQL RANGE PRECEDING/FOLLOWING column/offset type compatibility."
  (when (and (postgres-dialect-p)
             (= (length (window-spec-order-by spec)) 1))
    (let ((ord-expr (order-item-expr (first (window-spec-order-by spec)))))
      (multiple-value-bind (col-oid col-name)
          (pg-expr-range-static-type ord-expr db groups)
        (when col-oid
          (when (eq (pg-range-offset-supported-p col-oid nil) :no-offsets)
            (error 'sql-runtime-error :code "0A000"
                   :message (format nil "RANGE with offset PRECEDING/FOLLOWING is not supported for column type ~A"
                                    col-name)))
          (dolist (b (list (window-spec-start spec) (window-spec-end spec)))
            (when (and b (member (window-bound-kind b) '(:preceding :following)))
              (multiple-value-bind (off-oid off-name)
                  (pg-expr-range-static-type (window-bound-expr b) db groups)
                (when (and off-oid (not (pg-range-offset-supported-p col-oid off-oid)))
                  (error 'sql-runtime-error :code "0A000"
                         :message (format nil "RANGE with offset PRECEDING/FOLLOWING is not supported for column type ~A and offset type ~A"
                                          col-name off-name)))))))))))

(defun window-validate-frame (node &optional db groups)
  "Static frame checks SQLite (and PostgreSQL dialect rules) report before any
row is scanned."
  (let* ((spec (func-expr-over node))
         (kind (window-spec-frame-kind spec))
         (skind (let ((b (window-spec-start spec)))
                  (and b (window-bound-kind b))))
         (ekind (let ((b (window-spec-end spec)))
                  (and b (window-bound-kind b)))))
    (unless kind (return-from window-validate-frame nil))
    (when (eq skind :unbounded-following)
      (error 'sql-runtime-error :code (window-sqlstate "42P20")
             :message "frame start cannot be UNBOUNDED FOLLOWING"))
    (when (eq ekind :unbounded-preceding)
      (error 'sql-runtime-error :code (window-sqlstate "42P20")
             :message "frame end cannot be UNBOUNDED PRECEDING"))
    (when (and (eq kind :rows)
               (or (and (eq skind :following) (eq ekind :current-row))
                   (and (eq skind :current-row) (eq ekind :preceding))
                   (and (eq skind :following) (eq ekind :preceding))))
      (error 'sql-runtime-error :code (window-sqlstate "42P20")
             :message "unsupported frame specification"))
    (when (and (eq kind :range)
               (or (member skind '(:preceding :following))
                   (member ekind '(:preceding :following))))
      (unless (= (length (window-spec-order-by spec)) 1)
        (error 'sql-runtime-error :code (window-sqlstate "42P20")
               :message "RANGE with offset PRECEDING/FOLLOWING requires one ORDER BY expression"))
      (when (or (and (eq skind :following) (eq ekind :current-row))
                (and (eq skind :current-row) (eq ekind :preceding))
                (and (eq skind :following) (eq ekind :preceding)))
        (error 'sql-runtime-error :code (window-sqlstate "42P20")
               :message "unsupported frame specification"))
      (window-validate-range-offset-types spec db groups))
    (when (eq kind :groups)
      (when (and (postgres-dialect-p) (null (window-spec-order-by spec)))
        (error 'sql-runtime-error :code "42P20"
               :message "GROUPS mode requires an ORDER BY clause"))
      (when (or (and (eq skind :following) (eq ekind :current-row))
                (and (eq skind :current-row) (eq ekind :preceding))
                (and (eq skind :following) (eq ekind :preceding)))
        (error 'sql-runtime-error :code (window-sqlstate "42P20")
               :message "unsupported frame specification")))
    nil))

(defun window-validate-node (node &optional db groups)
  "Static validation of window call NODE.  Returns its evaluation kind."
  (let ((nm (string-downcase (func-expr-name node)))
        (kind (window-node-kind node)))
    (when (func-expr-distinct node)
      (error 'sql-runtime-error :code (window-sqlstate "0A000")
             :message "DISTINCT is not supported for window functions"))
    (dolist (a (func-expr-args node))
      (when (expr-has-window-p a)
        (error 'sql-runtime-error
               :code (if (postgres-dialect-p) "42P20" "42803")
               :message "misuse of window function: nested window call")))
    (dolist (e (window-spec-subexprs (func-expr-over node)))
      (when (expr-has-window-p e)
        (error 'sql-runtime-error
               :code (if (postgres-dialect-p) "42P20" "42803")
               :message "misuse of window function: nested window call")))
    (window-check-misuse (func-expr-filter node) "FILTER")
    (case kind
      ((:row-number :rank :dense-rank :percent-rank :cume-dist)
       (unless (null (func-expr-args node)) (wrong-arg-count nm)))
      ((:first-value :last-value :ntile)
       (unless (= (length (func-expr-args node)) 1) (wrong-arg-count nm)))
      (:nth-value
       (unless (= (length (func-expr-args node)) 2) (wrong-arg-count nm)))
      ((:lag :lead)
       (let ((n (length (func-expr-args node))))
         (unless (and (>= n 1) (<= n 3)) (wrong-arg-count nm))))
      (t nil))
    (window-validate-frame node db groups)
    kind))

(defun validate-window-usage (stmt)
  "Validate every window call of STMT and refuse window calls in the clauses
that forbid them.  Returns the select list's (and in PostgreSQL mode, ORDER
BY's) window call nodes."
  (let ((wins (collect-window-nodes stmt)))
    (window-check-misuse (stmt-select-where stmt) "WHERE")
    (dolist (e (stmt-select-group-by stmt)) (window-check-misuse e "GROUP BY"))
    (window-check-misuse (stmt-select-having stmt) "HAVING")
    (unless (postgres-dialect-p)
      (dolist (oi (stmt-select-order-by stmt))
        (window-check-misuse (order-item-expr oi) "ORDER BY")))
    (window-check-misuse (stmt-select-limit stmt) "LIMIT")
    (window-check-misuse (stmt-select-offset stmt) "OFFSET")
    (window-check-from (stmt-select-from stmt))
    (dolist (w wins) (window-validate-node w))
    wins))

(defun window-frame-offset-error (start-p)
  (error 'sql-runtime-error :code (window-sqlstate "22013")
         :message (if start-p
                      "frame starting offset must be a non-negative integer"
                      "frame ending offset must be a non-negative integer")))

(defun window-range-offset-error (start-p)
  (error 'sql-runtime-error :code (window-sqlstate "22013")
         :message (if start-p
                      "frame starting offset must be a non-negative number"
                      "frame ending offset must be a non-negative number")))

;;;; ---------------------------------------------------------------------------
;;;; Temporal RANGE offset and comparison helpers (PG 17.12 semantics)
;;;; ---------------------------------------------------------------------------

(defun %window-temporal-kind (oid)
  "Map a PG temporal type OID to its keyword kind, or NIL."
  (case oid
    (1082 :date)
    (1083 :time)
    (1114 :timestamp)
    (1184 :timestamptz)
    (1186 :interval)
    (1266 :timetz)
    (t nil)))

(defun %window-parse-tz-offset-sec (tz-str)
  "Parse a timezone offset suffix into signed seconds east of UTC, or NIL."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) tz-str))
         (n (length s))
         (u (string-upcase s)))
    (when (= n 0) (return-from %window-parse-tz-offset-sec nil))
    (cond
      ((member u '("Z" "UTC" "GMT") :test #'string=) 0)
      ((member u '("BST" "CET") :test #'string=) 3600)
      ((string= u "CEST") 7200)
      ((string= u "IST") 19800)
      ((string= u "JST") 32400)
      ((string= u "EDT") -14400)
      ((member u '("EST" "CDT") :test #'string=) -18000)
      ((member u '("CST" "MDT") :test #'string=) -21600)
      ((member u '("MST" "PDT") :test #'string=) -25200)
      ((string= u "PST") -28800)
      ((or (char= (char s 0) #\+) (char= (char s 0) #\-))
       (let* ((neg (char= (char s 0) #\-))
              (rest (subseq s 1))
              (rlen (length rest))
              (c1 (position #\: rest))
              (hh 0) (mm 0) (ss 0))
         (cond
           (c1
            (let* ((c2 (position #\: rest :start (1+ c1)))
                   (hs (subseq rest 0 c1))
                   (ms (subseq rest (1+ c1) (or c2 rlen)))
                   (ss-s (when c2 (subseq rest (1+ c2)))))
              (unless (and (> (length hs) 0) (every #'digit-char-p hs)
                           (= (length ms) 2) (every #'digit-char-p ms)
                           (or (null ss-s)
                               (and (= (length ss-s) 2) (every #'digit-char-p ss-s))))
                (return-from %window-parse-tz-offset-sec nil))
              (setq hh (parse-integer hs)
                    mm (parse-integer ms)
                    ss (if ss-s (parse-integer ss-s) 0))))
           ((and (every #'digit-char-p rest)
                 (member rlen '(1 2 4 6)))
            (cond
              ((<= rlen 2) (setq hh (parse-integer rest)))
              ((= rlen 4)
               (setq hh (parse-integer rest :end 2)
                     mm (parse-integer rest :start 2 :end 4)))
              (t
               (setq hh (parse-integer rest :end 2)
                     mm (parse-integer rest :start 2 :end 4)
                     ss (parse-integer rest :start 4 :end 6)))))
           (t (return-from %window-parse-tz-offset-sec nil)))
         (when (or (> hh 15) (> mm 59) (> ss 59))
           (return-from %window-parse-tz-offset-sec nil))
         (let ((tot (+ (* hh 3600) (* mm 60) ss)))
           (if neg (- tot) tot))))
      (t nil))))

(defun %window-parse-hms-us (s &optional allow-unbounded-hours)
  "Parse [+/-]HH:MM[:SS[.ffffff]] into signed integer microseconds, or NIL."
  (let ((n (length s))
        (i 0)
        (neg nil))
    (when (= n 0) (return-from %window-parse-hms-us nil))
    (when allow-unbounded-hours
      (cond ((char= (char s 0) #\-) (setq neg t) (incf i))
            ((char= (char s 0) #\+) (incf i))))
    (let* ((body (subseq s i))
           (blen (length body))
           (c1 (position #\: body)))
      (unless c1 (return-from %window-parse-hms-us nil))
      (let* ((c2 (position #\: body :start (1+ c1)))
             (hs (subseq body 0 c1))
             (ms (subseq body (1+ c1) (or c2 blen)))
             (ss-full (when c2 (subseq body (1+ c2)))))
        (unless (and (> (length hs) 0) (every #'digit-char-p hs)
                     (> (length ms) 0) (every #'digit-char-p ms))
          (return-from %window-parse-hms-us nil))
        (let ((hh (parse-integer hs))
              (mm (parse-integer ms))
              (ss 0)
              (us-frac 0))
          (when ss-full
            (let* ((dot (position #\. ss-full))
                   (ss-int (if dot (subseq ss-full 0 dot) ss-full))
                   (frac-s (when dot (subseq ss-full (1+ dot)))))
              (unless (and (> (length ss-int) 0) (every #'digit-char-p ss-int)
                           (or (null frac-s) (every #'digit-char-p frac-s)))
                (return-from %window-parse-hms-us nil))
              (setq ss (parse-integer ss-int))
              (when (and frac-s (> (length frac-s) 0))
                (let* ((flen (length frac-s))
                       (padded (cond
                                 ((= flen 6) frac-s)
                                 ((< flen 6)
                                  (concatenate 'string frac-s
                                               (make-string (- 6 flen) :initial-element #\0)))
                                 (t (subseq frac-s 0 6)))))
                  (setq us-frac (parse-integer padded))
                  (when (and (> flen 6) (char>= (char frac-s 6) #\5))
                    (incf us-frac))))))
          (when (>= mm 60) (return-from %window-parse-hms-us nil))
          (unless allow-unbounded-hours
            (when (or (> hh 24)
                      (>= ss 60)
                      (and (= hh 24) (or (/= mm 0) (/= ss 0) (/= us-frac 0))))
              (return-from %window-parse-hms-us nil)))
          (let ((tot (+ (* hh 3600000000) (* mm 60000000) (* ss 1000000) us-frac)))
            (if neg (- tot) tot)))))))

(defun %window-split-spaces (s)
  "Split string S on ASCII whitespace into non-empty token strings."
  (let ((n (length s))
        (i 0)
        (out nil))
    (loop while (< i n) do
      (loop while (and (< i n) (window-ws-p (char s i))) do (incf i))
      (when (< i n)
        (let ((start i))
          (loop while (and (< i n) (not (window-ws-p (char s i)))) do (incf i))
          (push (subseq s start i) out))))
    (nreverse out)))

(defun %window-parse-interval-fallback (s)
  "Fallback parser for PG interval strings with units %pg-parse-and-format-interval
may reject (e.g. usec/usecs, msec/msecs, month/months).  Returns
(:interval months days us) or NIL."
  (let ((tokens (%window-split-spaces s))
        (months 0)
        (days 0)
        (us 0)
        (saw-any nil))
    (loop while tokens do
      (let* ((tok (pop tokens))
             (val (handler-case (parse-integer tok) (error () nil)))
             (unit (and tokens (string-downcase (pop tokens)))))
        (unless (and val unit)
          (return-from %window-parse-interval-fallback nil))
        (setq saw-any t)
        (cond
          ((member unit '("year" "years" "yr" "yrs") :test #'string=)
           (incf months (* val 12)))
          ((member unit '("mon" "mons" "month" "months") :test #'string=)
           (incf months val))
          ((member unit '("day" "days") :test #'string=)
           (incf days val))
          ((member unit '("hour" "hours" "hr" "hrs") :test #'string=)
           (incf us (* val 3600000000)))
          ((member unit '("min" "mins" "minute" "minutes") :test #'string=)
           (incf us (* val 60000000)))
          ((member unit '("sec" "secs" "second" "seconds") :test #'string=)
           (incf us (* val 1000000)))
          ((member unit '("msec" "msecs" "millisecond" "milliseconds") :test #'string=)
           (incf us (* val 1000)))
          ((member unit '("usec" "usecs" "microsecond" "microseconds") :test #'string=)
           (incf us val))
          (t (return-from %window-parse-interval-fallback nil)))))
    (when saw-any
      (list :interval months days us))))

(defun %window-parse-interval-parts (v)
  "Parse PostgreSQL interval value V into :pos-inf, :neg-inf,
(:interval months days us), or NIL when invalid."
  (unless (stringp v) (return-from %window-parse-interval-parts nil))
  (let ((canon (handler-case (%pg-parse-and-format-interval v)
                 (error () nil))))
    (unless canon
      (return-from %window-parse-interval-parts
        (%window-parse-interval-fallback v)))
    (cond
      ((string= canon "infinity") :pos-inf)
      ((string= canon "-infinity") :neg-inf)
      (t
       (let ((tokens (%window-split-spaces canon))
             (months 0)
             (days 0)
             (us 0))
         (loop while tokens do
           (let ((tok (pop tokens)))
             (cond
               ((position #\: tok)
                (let ((h (%window-parse-hms-us tok t)))
                  (unless h (return-from %window-parse-interval-parts nil))
                  (incf us h)))
               (t
                (let ((val (handler-case (parse-integer tok) (error () nil)))
                      (unit (and tokens (string-downcase (pop tokens)))))
                  (unless (and val unit)
                    (return-from %window-parse-interval-parts nil))
                  (cond
                    ((member unit '("year" "years") :test #'string=)
                     (incf months (* val 12)))
                    ((member unit '("mon" "mons") :test #'string=)
                     (incf months val))
                    ((member unit '("day" "days") :test #'string=)
                     (incf days val))
                    (t (return-from %window-parse-interval-parts nil))))))))
         (list :interval months days us))))))

(defun %window-interval-cmp-value (iv)
  "Standardized PG interval comparison value in exact microseconds (1 mon = 30 days)."
  (+ (* (+ (* (second iv) 30) (third iv)) 86400000000) (fourth iv)))

(defun %window-parse-interval-offset (raw start-p)
  "Validate RAW as a non-negative PG interval offset (:pos-inf or (:interval m d u))."
  (let ((iv (%window-parse-interval-parts raw)))
    (cond
      ((eq iv :pos-inf) :pos-inf)
      ((and (consp iv) (eq (first iv) :interval)
            (>= (%window-interval-cmp-value iv) 0))
       iv)
      ((postgres-dialect-p)
       (error 'sql-runtime-error :code "22013"
              :message "invalid preceding or following size in window function"))
      (t (window-range-offset-error start-p)))))

(defun %window-parse-time-us (s)
  "Parse a SQL time-without-tz string S into (:time us), or NIL."
  (unless (stringp s) (return-from %window-parse-time-us nil))
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) s))
         (us (%window-parse-hms-us trimmed nil)))
    (when us (list :time us))))

(defun %window-split-time-and-tz (s)
  "Split S into (values time-part tz-part-or-nil)."
  (let ((n (length s)))
    (when (= n 0)
      (return-from %window-split-time-and-tz (values "" nil)))
    (when (char-equal (char s (1- n)) #\Z)
      (return-from %window-split-time-and-tz
        (values (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s 0 (1- n))) "Z")))
    (let ((sp (position #\Space s :from-end t)))
      (when (and sp (> sp 0) (< (1+ sp) n)
                 (loop for k from (1+ sp) below n
                       always (alpha-char-p (char s k))))
        (return-from %window-split-time-and-tz
          (values (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s 0 sp))
                  (subseq s (1+ sp))))))
    (let ((tp (position-if (lambda (c) (or (char= c #\+) (char= c #\-))) s :start 1)))
      (when tp
        (return-from %window-split-time-and-tz
          (values (string-trim '(#\Space #\Tab #\Newline #\Return) (subseq s 0 tp))
                  (subseq s tp)))))
    (values s nil)))

(defun %window-parse-timetz (s)
  "Parse a SQL timetz string S into (:timetz utc-us neg-tz-sec), or NIL.
Matches PG timetz comparison: UTC time-of-day (unwrapped) first, tie-breaking
by zone-west-of-UTC (-tz-sec)."
  (unless (stringp s) (return-from %window-parse-timetz nil))
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) s)))
    (multiple-value-bind (tpart tzpart) (%window-split-time-and-tz trimmed)
      (let ((local-us (%window-parse-hms-us tpart nil))
            (tz-sec (if tzpart (%window-parse-tz-offset-sec tzpart) 0)))
        (when (and local-us tz-sec)
          (list :timetz (- local-us (* tz-sec 1000000)) (- tz-sec)))))))

(defun %window-parse-ymd (s)
  "Parse YYYY-MM-DD prefix string S into civil day integer, or NIL."
  (let ((p1 (position #\- s)))
    (when (and p1 (> p1 0))
      (let ((p2 (position #\- s :start (1+ p1))))
        (when (and p2 (> p2 (1+ p1)) (< (1+ p2) (length s)))
          (let ((ys (subseq s 0 p1))
                (ms (subseq s (1+ p1) p2))
                (ds (subseq s (1+ p2))))
            (when (and (every #'digit-char-p ys)
                       (every #'digit-char-p ms)
                       (every #'digit-char-p ds))
              (let ((y (parse-integer ys))
                    (m (parse-integer ms))
                    (d (parse-integer ds)))
                (when (and (>= m 1) (<= m 12)
                           (>= d 1) (<= d (dt-days-in-month y m)))
                  (dt-days-from-civil y m d))))))))))

(defun %window-parse-timestamp-parts (s tz-aware-p)
  "Parse SQL date/timestamp/timestamptz string S into :pos-inf, :neg-inf,
(:ts day us), or NIL.  When TZ-AWARE-P is true, normalizes to UTC."
  (unless (stringp s) (return-from %window-parse-timestamp-parts nil))
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) s))
         (low (string-downcase trimmed)))
    (cond
      ((= (length trimmed) 0) nil)
      ((or (string= low "infinity") (string= low "+infinity")) :pos-inf)
      ((string= low "-infinity") :neg-inf)
      (t
       (let ((sep (position-if (lambda (c) (or (char= c #\Space) (char= c #\T) (char= c #\t)))
                               trimmed)))
         (let* ((dpart (if sep (subseq trimmed 0 sep) trimmed))
                (day (%window-parse-ymd dpart)))
           (unless day (return-from %window-parse-timestamp-parts nil))
           (if (null sep)
               (list :ts day 0)
               (let ((rest (string-trim '(#\Space #\Tab) (subseq trimmed (1+ sep)))))
                 (multiple-value-bind (tpart tzpart)
                     (if tz-aware-p
                         (%window-split-time-and-tz rest)
                         (values rest nil))
                   (let ((us (%window-parse-hms-us tpart nil)))
                     (unless us (return-from %window-parse-timestamp-parts nil))
                     (when (and tz-aware-p tzpart)
                       (let ((tz-sec (%window-parse-tz-offset-sec tzpart)))
                         (unless tz-sec (return-from %window-parse-timestamp-parts nil))
                         (decf us (* tz-sec 1000000))))
                     (multiple-value-bind (dd rem-us) (floor us 86400000000)
                       (list :ts (+ day dd) rem-us))))))))))))

(defun %window-parse-temporal-key (v tkind)
  "Parse window ORDER BY key value V according to temporal kind TKIND."
  (when (sql-null-p v) (return-from %window-parse-temporal-key nil))
  (case tkind
    (:time (%window-parse-time-us v))
    (:timetz (%window-parse-timetz v))
    (:interval (%window-parse-interval-parts v))
    (:date (%window-parse-timestamp-parts v nil))
    (:timestamp (%window-parse-timestamp-parts v nil))
    (:timestamptz (%window-parse-timestamp-parts v t))
    (t nil)))

(defun %window-temporal-cmp (a b)
  "Compare two parsed temporal values A and B, returning -1, 0, or 1."
  (cond
    ((eq a :neg-inf) (if (eq b :neg-inf) 0 -1))
    ((eq a :pos-inf) (if (eq b :pos-inf) 0 1))
    ((eq b :neg-inf) 1)
    ((eq b :pos-inf) -1)
    ((eq (first a) :time)
     (let ((ua (second a)) (ub (second b)))
       (cond ((< ua ub) -1) ((> ua ub) 1) (t 0))))
    ((eq (first a) :timetz)
     (let ((ua (second a)) (ub (second b)))
       (cond ((< ua ub) -1)
             ((> ua ub) 1)
             (t (let ((za (third a)) (zb (third b)))
                  (cond ((< za zb) -1) ((> za zb) 1) (t 0)))))))
    ((eq (first a) :interval)
     (let ((va (%window-interval-cmp-value a))
           (vb (%window-interval-cmp-value b)))
       (cond ((< va vb) -1) ((> va vb) 1) (t 0))))
    ((eq (first a) :ts)
     (let ((da (second a)) (db (second b)))
       (cond ((< da db) -1)
             ((> da db) 1)
             (t (let ((ua (third a)) (ub (third b)))
                  (cond ((< ua ub) -1) ((> ua ub) 1) (t 0)))))))
    (t 0)))

(defun %window-temporal-add (cur off neg-p tkind)
  "Add (or subtract when NEG-P) finite interval OFF to finite temporal CUR."
  (let ((dm (if neg-p (- (second off)) (second off)))
        (dd (if neg-p (- (third off)) (third off)))
        (du (if neg-p (- (fourth off)) (fourth off))))
    (case tkind
      (:time (list :time (+ (second cur) du)))
      (:timetz (list :timetz (+ (second cur) du) (third cur)))
      (:interval (list :interval (+ (second cur) dm)
                       (+ (third cur) dd) (+ (fourth cur) du)))
      ((:date :timestamp :timestamptz)
       (multiple-value-bind (y mo da) (dt-civil-from-days (second cur))
         (let* ((mtot (+ (* y 12) (1- mo) dm))
                (ny (floor mtot 12))
                (nmo (1+ (mod mtot 12)))
                (nda (min da (dt-days-in-month ny nmo)))
                (base-day (+ (dt-days-from-civil ny nmo nda) dd))
                (tot-us (+ (third cur) du)))
           (multiple-value-bind (extra-d rem-us) (floor tot-us 86400000000)
             (list :ts (+ base-day extra-d) rem-us)))))
      (t cur))))

(defun %window-temporal-target (cur off bkind start-p desc-p tkind)
  "Compute the RANGE bound target for parsed temporal CUR and non-negative
interval OFF (:pos-inf or (:interval m d u)), matching PG 17.12 infinity rules."
  (let ((moving-up (if (eq bkind :preceding) desc-p (not desc-p))))
    (cond
      ((eq cur :neg-inf)
       (if (and moving-up (eq off :pos-inf))
           (if start-p
               (if desc-p :pos-inf :neg-inf)
               (if desc-p :neg-inf :pos-inf))
           :neg-inf))
      ((eq cur :pos-inf)
       (if (and (not moving-up) (eq off :pos-inf))
           (if start-p
               (if desc-p :pos-inf :neg-inf)
               (if desc-p :neg-inf :pos-inf))
           :pos-inf))
      ((eq off :pos-inf)
       (if moving-up :pos-inf :neg-inf))
      (t (%window-temporal-add cur off (not moving-up) tkind)))))

(defun %window-interval-unit-token-p (tok)
  "True when TOK is an explicit PostgreSQL interval unit keyword."
  (not (null (member (string-downcase tok)
                     '("year" "years" "yr" "yrs"
                       "mon" "mons" "month" "months"
                       "day" "days"
                       "hour" "hours" "hr" "hrs"
                       "min" "mins" "minute" "minutes"
                       "sec" "secs" "second" "seconds"
                       "msec" "msecs" "millisecond" "milliseconds"
                       "usec" "usecs" "microsecond" "microseconds")
                     :test #'string=))))

(defun %window-argvec-looks-like-interval-p (argvec nrows)
  "True when every non-null value in ARGVEC is a string parseable as a PG
interval and at least one carries an explicit interval unit keyword (so untyped
VALUES columns carrying interval casts route to interval SUM/AVG without
affecting bare numeric/float \"infinity\" values)."
  (when (and argvec (> nrows 0))
    (let ((saw-unit nil)
          (saw-any nil))
      (do ((i 0 (1+ i)))
          ((>= i nrows) (and saw-any saw-unit))
        (let ((v (aref argvec i)))
          (unless (sql-null-p v)
            (unless (and (stringp v) (%window-parse-interval-parts v))
              (return-from %window-argvec-looks-like-interval-p nil))
            (setq saw-any t)
            (unless saw-unit
              (dolist (tok (%window-split-spaces v))
                (when (%window-interval-unit-token-p tok)
                  (setq saw-unit t)
                  (return))))))))))

(defun %window-interval-agg-finalize (nm cnt inf-state sum-m sum-d sum-u)
  "Emit final canonical interval string for window SUM/AVG over interval."
  (cond
    ((= cnt 0) +sql-null+)
    ((eq inf-state :pos-inf) "infinity")
    ((eq inf-state :neg-inf) "-infinity")
    ((eq inf-state :error)
     (error 'sql-runtime-error :code "22008"
            :message "interval out of range"))
    ((string= nm "avg")
     (multiple-value-bind (avg-m rem-m) (truncate sum-m cnt)
       (let ((tot-d (+ sum-d (* rem-m 30))))
         (multiple-value-bind (avg-d rem-d) (truncate tot-d cnt)
           (let* ((tot-u (+ sum-u (* rem-d 86400000000)))
                  (avg-u (round tot-u cnt)))
             (%pg-format-interval-canon avg-m avg-d avg-u))))))
    (t (%pg-format-interval-canon sum-m sum-d sum-u))))

(defun %window-interval-agg-step (v cnt inf-state sum-m sum-d sum-u)
  "Fold one non-null interval value V into (values cnt inf-state sum-m sum-d sum-u)."
  (let ((iv (%window-parse-interval-parts v)))
    (cond
      ((eq iv :pos-inf)
       (values (1+ cnt)
               (cond ((eq inf-state :neg-inf) :error)
                     ((eq inf-state :error) :error)
                     (t :pos-inf))
               sum-m sum-d sum-u))
      ((eq iv :neg-inf)
       (values (1+ cnt)
               (cond ((eq inf-state :pos-inf) :error)
                     ((eq inf-state :error) :error)
                     (t :neg-inf))
               sum-m sum-d sum-u))
      ((and (consp iv) (eq (first iv) :interval))
       (values (1+ cnt) inf-state
               (+ sum-m (second iv))
               (+ sum-d (third iv))
               (+ sum-u (fourth iv))))
      (t (values cnt inf-state sum-m sum-d sum-u)))))

(defun window-integer-arg (v start-p)
  "V as a non-negative integer window offset, or a loud error."
  (cond ((integerp v) (if (>= v 0) v (window-frame-offset-error start-p)))
        ((and (floatp v) (finite-double-p v) (>= v 0.0d0)
              (= v (float (truncate v) 1.0d0)))
         (truncate v))
        (t (window-frame-offset-error start-p))))

(defun window-ws-p (ch)
  "ASCII whitespace accepted around numeric RANGE offset strings, including
vertical tab (0x0B) and form feed (0x0C) per SQLite."
  (or (sql-ws-p ch)
      (= (char-code ch) 11)
      (= (char-code ch) 12)))

(defun window-parse-strict-number (s)
  "Parse S as a complete SQL numeric literal (surrounding ASCII whitespace
allowed).  Returns an integer, finite double-float, :pos-inf, :neg-inf, or NIL.
Preserves sign on overflow and maps underflow / zero mantissa to 0.0d0."
  (let* ((n (length s))
         (i 0)
         (end n)
         (digits 0)
         (isfloat nil)
         (neg-p nil)
         (nonzero-p nil)
         (int-nz-len 0)
         (frac-lead 0)
         (exp-start nil)
         (exp-end nil)
         (exp-neg-p nil)
         (exp-nz-p nil))
    (do () ((or (>= i end) (not (window-ws-p (char s i))))) (incf i))
    (do () ((or (<= end i) (not (window-ws-p (char s (1- end)))))) (decf end))
    (when (>= i end) (return-from window-parse-strict-number nil))
    (when (postgres-dialect-p)
      (let ((low (string-downcase (subseq s i end))))
        (cond ((or (string= low "inf") (string= low "+inf")
                   (string= low "infinity") (string= low "+infinity"))
               (return-from window-parse-strict-number :pos-inf))
              ((or (string= low "-inf") (string= low "-infinity"))
               (return-from window-parse-strict-number :neg-inf)))))
    (let ((start i))
      (cond ((char= (char s i) #\-) (setq neg-p t) (incf i))
            ((char= (char s i) #\+) (incf i)))
      (do () ((or (>= i end) (not (digit-char-p (char s i)))))
        (let ((ch (char s i)))
          (when (or nonzero-p (char/= ch #\0))
            (setq nonzero-p t)
            (incf int-nz-len)))
        (incf i)
        (incf digits))
      (when (and (< i end) (char= (char s i) #\.))
        (setq isfloat t)
        (incf i)
        (do () ((or (>= i end) (not (digit-char-p (char s i)))))
          (let ((ch (char s i)))
            (when (not nonzero-p)
              (decf frac-lead)
              (when (char/= ch #\0) (setq nonzero-p t))))
          (incf i)
          (incf digits)))
      (when (and (> digits 0) (< i end)
                 (let ((c (char s i))) (or (char= c #\e) (char= c #\E))))
        (setq isfloat t)
        (incf i)
        (when (< i end)
          (cond ((char= (char s i) #\-) (setq exp-neg-p t) (incf i))
                ((char= (char s i) #\+) (incf i))))
        (setq exp-start i)
        (let ((edig 0))
          (do () ((or (>= i end) (not (digit-char-p (char s i)))))
            (when (char/= (char s i) #\0) (setq exp-nz-p t))
            (incf i)
            (incf edig))
          (setq exp-end i)
          (when (= edig 0) (return-from window-parse-strict-number nil))))
      (when (or (= digits 0) (/= i end))
        (return-from window-parse-strict-number nil))
      (let ((text (subseq s start end)))
        (if isfloat
            (let ((*read-default-float-format* 'double-float))
              (handler-case
                  (let ((val (float (read-from-string text) 1.0d0)))
                    (cond ((finite-double-p val) val)
                          ((or (< val 0.0d0) neg-p) :neg-inf)
                          (t :pos-inf)))
                (error ()
                  (cond ((not nonzero-p) 0.0d0)
                        ((null exp-start)
                         (if neg-p :neg-inf :pos-inf))
                        ((not exp-nz-p)
                         (if neg-p :neg-inf :pos-inf))
                        (t
                         (let* ((base-mag (if (> int-nz-len 0)
                                              (1- int-nz-len)
                                              frac-lead))
                                (exp-mag (handler-case
                                             (let ((ev (parse-integer
                                                        (subseq s exp-start exp-end))))
                                               (if exp-neg-p (- ev) ev))
                                           (error () nil))))
                           (cond ((null exp-mag)
                                  (if exp-neg-p 0.0d0 (if neg-p :neg-inf :pos-inf)))
                                 ((< (+ base-mag exp-mag) 0) 0.0d0)
                                 (t (if neg-p :neg-inf :pos-inf)))))))))
            (handler-case (parse-integer text)
              (error ()
                (if (not nonzero-p) 0 (if neg-p :neg-inf :pos-inf)))))))))

(defun window-range-arg (v start-p)
  "V as a non-negative number (or :pos-inf) for a RANGE frame offset, or a loud error."
  (let ((num (cond ((integerp v) v)
                   ((floatp v)
                    (cond ((finite-double-p v) v)
                          ((> v 0.0d0) :pos-inf)
                          ((< v 0.0d0) :neg-inf)
                          (t nil)))
                   ((stringp v) (window-parse-strict-number v))
                   (t nil))))
    (cond ((eq num :pos-inf) :pos-inf)
          ((and (numberp num) (>= num 0)) num)
          (t (window-range-offset-error start-p)))))

(defun window-bound-offset (bound fkind start-p db params &optional temp-kind)
  "The non-negative offset of an `N PRECEDING' / `N FOLLOWING' bound.
RANGE accepts any non-negative finite number (or numeric string), or a
non-negative interval when TEMP-KIND is set; ROWS and GROUPS require a
non-negative integer."
  (let ((raw (eval-expr (window-bound-expr bound)
                        (make-ectx :frame (make-rowframe :groups nil)
                                   :db db :params params))))
    (cond ((and (eq fkind :range) temp-kind)
           (%window-parse-interval-offset raw start-p))
          ((eq fkind :range)
           (window-range-arg raw start-p))
          (t (window-integer-arg raw start-p)))))

(defun window-order-keys (ec order-items)
  "The window ORDER BY key values of one input row."
  (mapcar (lambda (oi) (eval-expr (order-item-expr oi) ec)) order-items))

(defun window-order-nulls-effective (dir nulls)
  "Effective NULL placement for window ORDER BY.
PostgreSQL defaults to ASC -> NULLS LAST, DESC -> NULLS FIRST;
SQLite defaults to ASC -> NULLS FIRST, DESC -> NULLS LAST."
  (or nulls
      (if (postgres-dialect-p)
          (if (eq dir :desc) :first :last)
          (if (eq dir :desc) :last :first))))

(defun %window-special-float-rank (v)
  "Return PG numeric order rank (0=:neg-inf, 1=finite, 2=:pos-inf, 3=:nan)
when V is a finite number or canonical PG special float string, else NIL."
  (cond ((sql-number-p v) 1)
        ((stringp v)
         (case (pg-special-float-kind v)
           (:neg-inf 0)
           (:pos-inf 2)
           (:nan 3)
           (t nil)))
        (t nil)))

(defun %window-cmp-val (a b dir eff-nulls special-float-p &optional temp-kind)
  "Compare two window ORDER BY key values with fast integer/double paths,
dialect-aware NULL placement EFF-NULLS, optional PG special-float ordering,
and optional temporal ordering TEMP-KIND."
  (cond
    ((and (integerp a) (integerp b))
     (cond ((< a b) (if (eq dir :desc) 1 -1))
           ((> a b) (if (eq dir :desc) -1 1))
           (t 0)))
    ((and (floatp a) (floatp b) (= a a) (= b b))
     (cond ((< a b) (if (eq dir :desc) 1 -1))
           ((> a b) (if (eq dir :desc) -1 1))
           (t 0)))
    ((or (sql-null-p a) (sql-null-p b))
     (let ((an (sql-null-p a))
           (bn (sql-null-p b)))
       (cond ((and an bn) 0)
             (an (if (eq eff-nulls :first) -1 1))
             (t (if (eq eff-nulls :first) 1 -1)))))
    (temp-kind
     (let ((pa (%window-parse-temporal-key a temp-kind))
           (pb (%window-parse-temporal-key b temp-kind)))
       (if (and pa pb)
           (let ((c (%window-temporal-cmp pa pb)))
             (if (eq dir :desc) (- c) c))
           (order-compare-values a b dir eff-nulls))))
    ((and special-float-p
          (or (and (stringp a) (pg-special-float-kind a))
              (and (stringp b) (pg-special-float-kind b))))
     (let ((ra (%window-special-float-rank a))
           (rb (%window-special-float-rank b)))
       (if (and ra rb)
           (let ((c (cond ((< ra rb) -1)
                          ((> ra rb) 1)
                          ((/= ra 1) 0)
                          ((< a b) -1)
                          ((> a b) 1)
                          (t 0))))
             (if (eq dir :desc) (- c) c))
           (order-compare-values a b dir eff-nulls))))
    (t (order-compare-values a b dir eff-nulls))))

(defun %window-same-val-p (a b &optional temp-kind)
  "Fast peer equality of two single ORDER BY key values (NULL equals NULL, 1=1.0)."
  (cond ((and (integerp a) (integerp b)) (= a b))
        ((and (floatp a) (floatp b) (= a a) (= b b)) (= a b))
        ((and (sql-null-p a) (sql-null-p b)) t)
        ((or (sql-null-p a) (sql-null-p b)) nil)
        (temp-kind
         (let ((pa (%window-parse-temporal-key a temp-kind))
               (pb (%window-parse-temporal-key b temp-kind)))
           (if (and pa pb)
               (= 0 (%window-temporal-cmp pa pb))
               (= 0 (sql-value-compare a b)))))
        (t (= 0 (sql-value-compare a b)))))

(defun window-same-key-p (ka kb)
  "True when the two window ORDER BY key vectors are peers.  Peer equality is
direction- and NULLS-order-agnostic and uses SQL value equivalence (NULL equals
NULL, 1 equals 1.0)."
  (do ((ia ka (cdr ia))
       (ib kb (cdr ib)))
      ((or (null ia) (null ib)) (and (null ia) (null ib)))
    (unless (%window-same-val-p (car ia) (car ib))
      (return-from window-same-key-p nil))))

(defun window-partition-groups (ecv partition &optional cpartition)
  "Row-index lists, one per partition, in first-appearance order."
  (let ((n (length ecv))
        (parts (or cpartition partition)))
    (if (null parts)
        (let ((all nil))
          (dotimes (i n) (push i all))
          (list (nreverse all)))
        (let ((tbl (make-hash-table :test 'equal))
              (keys nil)
              (single-p (null (cdr parts)))
              (p0 (car parts)))
          (if single-p
              (let ((fast-colref (and (colref-node-p p0)
                                      (> n 0)
                                      (= (colref-node-gi p0) 0)
                                      (let ((gs (rowframe-groups (ectx-frame (aref ecv 0)))))
                                        (and gs (null (cdr gs)))))))
                (if fast-colref
                    (let ((ci (colref-node-ci p0)))
                      (do ((i 0 (1+ i)))
                          ((>= i n))
                        (let* ((vals (colgroup-values (car (rowframe-groups (ectx-frame (aref ecv i))))))
                               (v (aref vals ci))
                               (key (if (integerp v) v (sql-value-key v))))
                          (if (nth-value 1 (gethash key tbl))
                              (push i (gethash key tbl))
                              (progn (setf (gethash key tbl) (list i))
                                     (push key keys))))))
                    (do ((i 0 (1+ i)))
                        ((>= i n))
                      (let* ((ec (aref ecv i))
                             (v (eval-expr p0 ec))
                             (key (if (integerp v) v (sql-value-key v))))
                        (if (nth-value 1 (gethash key tbl))
                            (push i (gethash key tbl))
                            (progn (setf (gethash key tbl) (list i))
                                   (push key keys)))))))
              (do ((i 0 (1+ i)))
                  ((>= i n))
                (let* ((ec (aref ecv i))
                       (key (mapcar (lambda (e) (sql-value-key (eval-expr e ec)))
                                    parts)))
                  (if (nth-value 1 (gethash key tbl))
                      (push i (gethash key tbl))
                      (progn (setf (gethash key tbl) (list i))
                             (push key keys))))))
          (let ((out nil))
            (dolist (k (nreverse keys) (nreverse out))
              (push (nreverse (gethash k tbl)) out)))))))

(defun %window-sort-partition-vec (grp okeys okey0 okey1 order-items dirs eff-nulls sf-flags
                                   &optional tk0)
  "Stable sort of row indices GRP into a vector using specialized 1-key / 2-key
or general comparators with dialect-aware NULLS ordering and optional temporal
ordering TK0 for the primary ORDER BY key."
  (when (null order-items)
    (return-from %window-sort-partition-vec (coerce grp 'vector)))
  (let* ((n (length grp))
         (v (make-array n))
         (nk (length order-items)))
    (let ((i 0))
      (dolist (ri grp)
        (setf (aref v i) ri)
        (incf i)))
    (when (<= n 1)
      (return-from %window-sort-partition-vec v))
    (cond
      ((= nk 1)
       (let ((d0 (aref dirs 0))
             (n0 (aref eff-nulls 0))
             (sf0 (aref sf-flags 0)))
         (stable-sort v (lambda (a b)
                          (< (%window-cmp-val (aref okey0 a) (aref okey0 b) d0 n0 sf0 tk0) 0)))))
      ((= nk 2)
       (let ((d0 (aref dirs 0))
             (n0 (aref eff-nulls 0))
             (sf0 (aref sf-flags 0))
             (d1 (aref dirs 1))
             (n1 (aref eff-nulls 1))
             (sf1 (aref sf-flags 1)))
         (stable-sort v (lambda (a b)
                          (let ((c0 (%window-cmp-val (aref okey0 a) (aref okey0 b) d0 n0 sf0 tk0)))
                            (if (/= c0 0)
                                (< c0 0)
                                (< (%window-cmp-val (aref okey1 a) (aref okey1 b) d1 n1 sf1) 0)))))))
      (t
       (stable-sort v (lambda (a b)
                        (do ((ia (aref okeys a) (cdr ia))
                             (ib (aref okeys b) (cdr ib))
                             (j 0 (1+ j)))
                            ((or (>= j nk) (null ia)) nil)
                          (let ((c (%window-cmp-val (car ia) (car ib)
                                                    (aref dirs j) (aref eff-nulls j)
                                                    (aref sf-flags j))))
                            (unless (= c 0)
                              (return (< c 0)))))))))
    v))

(defun window-sort-partition (grp okeys order-items)
  "Stable sort of the row indices GRP of one partition by the window ORDER BY.
Ties keep the incoming row order, so a ROWS frame over duplicate keys follows
the input order rather than an unspecified one."
  (if (null order-items)
      (coerce grp 'vector)
      (let ((eff-items (mapcar (lambda (oi)
                                 (let ((dir (order-item-dir oi)))
                                   (make-order-item
                                    :expr (order-item-expr oi)
                                    :dir dir
                                    :nulls (window-order-nulls-effective
                                            dir (order-item-nulls oi)))))
                               order-items)))
        (coerce (stable-sort (copy-list grp)
                             (lambda (a b)
                               (< (compare-key-lists (aref okeys a) (aref okeys b)
                                                     eff-items)
                                  0)))
                'vector))))

(defun %window-peer-info-fast (perm okeys okey0 okey1 &optional tk0)
  "Peer-group data for the sorted partition PERM.  Returns three vectors
indexed by position: the first and last position of the current row's peer
group, and the 1-based dense-rank of that group."
  (let* ((n (length perm))
         (pstart (make-array n :initial-element 0))
         (pend (make-array n :initial-element 0))
         (dense (make-array n :initial-element 0))
         (group 0)
         (p 0))
    (when (and (null okeys) (null okey0))
      ;; no window ORDER BY: every row of the partition is a peer of every other
      (dotimes (k n)
        (setf (aref pstart k) 0
              (aref pend k) (1- n)
              (aref dense k) 1))
      (return-from %window-peer-info-fast (values pstart pend dense)))
    (cond
      ((and okey0 (null okey1))
       (do () ((>= p n))
         (let ((q0 p)
               (k0 (aref okey0 (aref perm p))))
           (do () ((or (>= (1+ p) n)
                       (not (%window-same-val-p k0 (aref okey0 (aref perm (1+ p))) tk0))))
             (incf p))
           (incf group)
           (do ((k q0 (1+ k))) ((> k p))
             (setf (aref pstart k) q0
                   (aref pend k) p
                   (aref dense k) group))
           (incf p))))
      ((and okey0 okey1)
       (do () ((>= p n))
         (let ((q0 p)
               (k0 (aref okey0 (aref perm p)))
               (k1 (aref okey1 (aref perm p))))
           (do () ((or (>= (1+ p) n)
                       (let ((ri (aref perm (1+ p))))
                         (not (and (%window-same-val-p k0 (aref okey0 ri) tk0)
                                   (%window-same-val-p k1 (aref okey1 ri)))))))
             (incf p))
           (incf group)
           (do ((k q0 (1+ k))) ((> k p))
             (setf (aref pstart k) q0
                   (aref pend k) p
                   (aref dense k) group))
           (incf p))))
      (t
       (do () ((>= p n))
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
           (incf p)))))
    (values pstart pend dense)))

(defun window-peer-info (perm okeys)
  "Peer-group data for the sorted partition PERM.  Returns three vectors
indexed by position: the first and last position of the current row's peer
group, and the 1-based dense-rank of that group."
  (%window-peer-info-fast perm okeys nil nil))

(defun window-group-bounds (pstart pend dense)
  "From peer-group vectors (PSTART, PEND, DENSE), return (values GSTART GEND),
vectors indexed by 0-based group index holding each group's first and last
position in the sorted partition."
  (let ((n (length pstart))
        (gs nil)
        (ge nil)
        (prev 0))
    (do ((q 0 (1+ q)))
        ((>= q n))
      (let ((g (aref dense q)))
        (when (/= g prev)
          (push (aref pstart q) gs)
          (push (aref pend q) ge)
          (setq prev g))))
    (values (list-to-vec (nreverse gs))
            (list-to-vec (nreverse ge)))))

(defun window-safe-double (x)
  "Convert numeric X to a double-float, mapping overflow to :pos-inf / :neg-inf."
  (cond ((eq x :pos-inf) :pos-inf)
        ((eq x :neg-inf) :neg-inf)
        ((floatp x)
         (cond ((finite-double-p x) x)
               ((> x 0.0d0) :pos-inf)
               ((< x 0.0d0) :neg-inf)
               (t 0.0d0)))
        (t
         (handler-case
             (let ((f (float x 1.0d0)))
               (cond ((finite-double-p f) f)
                     ((> x 0) :pos-inf)
                     ((< x 0) :neg-inf)
                     (t 0.0d0)))
           (error ()
             (if (>= x 0) :pos-inf :neg-inf))))))

(defun window-range-add (a b)
  "Compute A + B for numeric SQL values (including :pos-inf / :neg-inf),
mapping bignum-to-double and double overflow to :pos-inf / :neg-inf."
  (cond ((or (eq a :pos-inf) (eq b :pos-inf)) :pos-inf)
        ((or (eq a :neg-inf) (eq b :neg-inf)) :neg-inf)
        ((and (integerp a) (integerp b)) (+ a b))
        (t
         (let ((fa (window-safe-double a))
               (fb (window-safe-double b)))
           (cond ((or (eq fa :pos-inf) (eq fb :pos-inf)) :pos-inf)
                 ((or (eq fa :neg-inf) (eq fb :neg-inf)) :neg-inf)
                 (t
                  (handler-case
                      (let ((r (+ fa fb)))
                        (cond ((finite-double-p r) r)
                              ((> r 0.0d0) :pos-inf)
                              ((< r 0.0d0) :neg-inf)
                              (t 0.0d0)))
                    (error ()
                      (if (or (> fa 0.0d0) (> fb 0.0d0)) :pos-inf :neg-inf)))))))))

(defun window-range-sub (a b)
  (cond ((eq b :pos-inf) :neg-inf)
        ((eq b :neg-inf) :pos-inf)
        (t (window-range-add a (- b)))))

(defun %window-range-val (v sf-p)
  "Normalize V for RANGE offset comparison: map PG special float strings (when
SF-P is true) and non-finite float values to :neg-inf, :pos-inf, or :nan."
  (cond ((and sf-p (stringp v))
         (or (pg-special-float-kind v) v))
        ((floatp v)
         (if (finite-double-p v)
             v
             (let* ((bits (double-to-u64-bits (float v 1.0d0)))
                    (frac (logand bits #xfffffffffffff))
                    (neg-p (not (zerop (logand (ash bits -63) 1)))))
               (cond ((/= frac 0) :nan)
                     (neg-p :neg-inf)
                     (t :pos-inf)))))
        (t v)))

(defun window-range-cmp-num (v tgt &optional sf-p)
  "Compare numeric/infinite value V with target TGT (number, :neg-inf, :pos-inf).
When TGT is a double-float, compare in double so large integers (> 2^53) paired
with float offsets never drop the current row."
  (let ((nv (%window-range-val v sf-p)))
    (cond ((eq nv :neg-inf) (if (eq tgt :neg-inf) 0 -1))
          ((eq nv :pos-inf) (if (eq tgt :pos-inf) 0 1))
          ((eq nv :nan) 1)
          ((eq tgt :neg-inf) 1)
          ((eq tgt :pos-inf) -1)
          ((floatp tgt)
           (let ((fv (window-safe-double nv)))
             (cond ((eq fv :neg-inf) -1)
                   ((eq fv :pos-inf) 1)
                   ((< fv tgt) -1)
                   ((> fv tgt) 1)
                   (t 0))))
          (t (sql-value-compare nv tgt)))))

(defun window-range-numeric-slice (perm okeys &optional okey0 sf0 temp-kind tkey0)
  "Return (values NUM-LO NUM-HI) of the contiguous slice of finite numeric (and
+-Infinity when SF0 or non-finite float) or valid temporal (when TEMP-KIND is
non-nil) ORDER BY keys in PERM, or (values 0 -1) when none match."
  (let ((n (length perm))
        (lo nil)
        (hi -1))
    (if temp-kind
        (dotimes (q n)
          (let* ((ri (aref perm q))
                 (tk (if tkey0
                         (aref tkey0 ri)
                         (%window-parse-temporal-key
                          (if okey0 (aref okey0 ri) (first (aref okeys ri)))
                          temp-kind))))
            (when tk
              (unless lo (setq lo q))
              (setq hi q))))
        (dotimes (q n)
          (let* ((ri (aref perm q))
                 (k (if okey0 (aref okey0 ri) (first (aref okeys ri))))
                 (nk (%window-range-val k sf0)))
            (when (or (integerp nk)
                      (and (floatp nk) (finite-double-p nk))
                      (eq nk :neg-inf)
                      (eq nk :pos-inf))
              (unless lo (setq lo q))
              (setq hi q)))))
    (if lo (values lo hi) (values 0 -1))))

(defun window-range-first-ge (perm okeys num-lo num-hi desc-p tgt
                              &optional okey0 sf0 temp-kind tkey0)
  "First position in [NUM-LO, NUM-HI] matching >= TGT (ASC) or <= TGT (DESC).
Returns (1+ NUM-HI) when no row matches."
  (let ((lo num-lo)
        (hi (1+ num-hi)))
    (do () ((>= lo hi) lo)
      (let* ((mid (floor (+ lo hi) 2))
             (ri (aref perm mid))
             (cmp (if temp-kind
                      (%window-temporal-cmp
                       (if tkey0
                           (aref tkey0 ri)
                           (%window-parse-temporal-key
                            (if okey0 (aref okey0 ri) (first (aref okeys ri)))
                            temp-kind))
                       tgt)
                      (window-range-cmp-num
                       (if okey0 (aref okey0 ri) (first (aref okeys ri)))
                       tgt sf0)))
             (ok (if desc-p (<= cmp 0) (>= cmp 0))))
        (if ok (setq hi mid) (setq lo (1+ mid)))))))

(defun window-range-last-le (perm okeys num-lo num-hi desc-p tgt
                             &optional okey0 sf0 temp-kind tkey0)
  "Last position in [NUM-LO, NUM-HI] matching <= TGT (ASC) or >= TGT (DESC).
Returns (1- NUM-LO) when no row matches."
  (let ((lo num-lo)
        (hi (1+ num-hi)))
    (do () ((>= lo hi) (1- lo))
      (let* ((mid (floor (+ lo hi) 2))
             (ri (aref perm mid))
             (cmp (if temp-kind
                      (%window-temporal-cmp
                       (if tkey0
                           (aref tkey0 ri)
                           (%window-parse-temporal-key
                            (if okey0 (aref okey0 ri) (first (aref okeys ri)))
                            temp-kind))
                       tgt)
                      (window-range-cmp-num
                       (if okey0 (aref okey0 ri) (first (aref okeys ri)))
                       tgt sf0)))
             (ok (if desc-p (>= cmp 0) (<= cmp 0))))
        (if ok (setq lo (1+ mid)) (setq hi mid))))))

(defun %window-range-target (cur off bkind start-p desc-p)
  "Compute the RANGE bound target for finite/infinite CUR and non-negative OFF.
When (-Inf)+(+Inf) or (+Inf)-(+Inf) occurs with an infinite offset, live PG 17.12
in_range_float8_float8 returns true for all non-NaN values, which requires
returning opposite extreme bounds depending on START-P and DESC-P."
  (let ((moving-up (if (eq bkind :preceding) desc-p (not desc-p))))
    (cond
      ((eq cur :neg-inf)
       (if (and moving-up (eq off :pos-inf))
           (if start-p
               (if desc-p :pos-inf :neg-inf)
               (if desc-p :neg-inf :pos-inf))
           :neg-inf))
      ((eq cur :pos-inf)
       (if (and (not moving-up) (eq off :pos-inf))
           (if start-p
               (if desc-p :pos-inf :neg-inf)
               (if desc-p :neg-inf :pos-inf))
           :pos-inf))
      (moving-up (window-range-add cur off))
      (t (window-range-sub cur off)))))

(defun window-range-offset-bounds (p n perm pstart pend okeys desc-p
                                   num-lo num-hi skind ekind soff eoff
                                   &optional okey0 sf0 temp-kind tkey0)
  "Inclusive frame bounds (values START END) for a RANGE frame with numeric or
temporal offsets over a single ORDER BY expression.  For NULL / non-numeric /
NaN current keys, offset bounds match only the row's own peer group."
  (let* ((ri (aref perm p))
         (s nil)
         (e nil))
    (if temp-kind
        (let ((cur (if tkey0
                       (aref tkey0 ri)
                       (%window-parse-temporal-key
                        (if okey0 (aref okey0 ri) (first (aref okeys ri)))
                        temp-kind))))
          (if (null cur)
              (setq s (if (eq skind :unbounded-preceding) 0 (aref pstart p))
                    e (if (eq ekind :unbounded-following) (1- n) (aref pend p)))
              (progn
                (setq s (cond ((eq skind :unbounded-preceding) 0)
                              ((eq skind :current-row) (aref pstart p))
                              (t
                               (let ((tgt (%window-temporal-target cur soff skind t desc-p temp-kind)))
                                 (window-range-first-ge perm okeys num-lo num-hi desc-p tgt
                                                        okey0 sf0 temp-kind tkey0)))))
                (setq e (cond ((eq ekind :unbounded-following) (1- n))
                              ((eq ekind :current-row) (aref pend p))
                              (t
                               (let ((tgt (%window-temporal-target cur eoff ekind nil desc-p temp-kind)))
                                 (window-range-last-le perm okeys num-lo num-hi desc-p tgt
                                                       okey0 sf0 temp-kind tkey0))))))))
        (let* ((raw-cur (if okey0 (aref okey0 ri) (first (aref okeys ri))))
               (cur (%window-range-val raw-cur sf0)))
          (if (not (or (sql-number-p cur) (eq cur :neg-inf) (eq cur :pos-inf)))
              (setq s (if (eq skind :unbounded-preceding) 0 (aref pstart p))
                    e (if (eq ekind :unbounded-following) (1- n) (aref pend p)))
              (progn
                (setq s (cond ((eq skind :unbounded-preceding) 0)
                              ((eq skind :current-row) (aref pstart p))
                              (t
                               (let ((tgt (%window-range-target cur soff skind t desc-p)))
                                 (window-range-first-ge perm okeys num-lo num-hi desc-p tgt okey0 sf0)))))
                (setq e (cond ((eq ekind :unbounded-following) (1- n))
                              ((eq ekind :current-row) (aref pend p))
                              (t
                               (let ((tgt (%window-range-target cur eoff ekind nil desc-p)))
                                 (window-range-last-le perm okeys num-lo num-hi desc-p tgt okey0 sf0)))))))))
    (values (max 0 s) (min (1- n) e))))

(defun window-frame-bounds (p n perm pstart pend dense gstart gend
                            okeys desc-p num-lo num-hi
                            fkind skind ekind soff eoff has-order
                            &optional okey0 sf0 temp-kind tkey0)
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
      ((eq fkind :groups)
       (let ((g (1- (aref dense p)))
             (ng (length gstart)))
         (setq s (cond ((eq skind :unbounded-preceding) 0)
                       ((eq skind :current-row) (aref gstart g))
                       ((eq skind :preceding)
                        (let ((tg (- g soff)))
                          (if (< tg 0) 0 (aref gstart tg))))
                       (t
                        (let ((tg (+ g soff)))
                          (if (>= tg ng) n (aref gstart tg)))))
               e (cond ((eq ekind :unbounded-following) (1- n))
                       ((eq ekind :current-row) (aref gend g))
                       ((eq ekind :preceding)
                        (let ((tg (- g eoff)))
                          (if (< tg 0) -1 (aref gend tg))))
                       (t
                        (let ((tg (+ g eoff)))
                          (if (>= tg ng) (1- n) (aref gend tg))))))))
      ((and (eq fkind :range)
            (or (member skind '(:preceding :following))
                (member ekind '(:preceding :following))))
       (return-from window-frame-bounds
         (window-range-offset-bounds p n perm pstart pend okeys desc-p
                                     num-lo num-hi skind ekind soff eoff
                                     okey0 sf0 temp-kind tkey0)))
      (t                                    ; :range (no numeric offsets)
       (setq s (if (eq skind :current-row) (aref pstart p) 0)
             e (if (eq ekind :unbounded-following) (1- n) (aref pend p)))))
    (setq s (max 0 s)
          e (min (1- n) e))
    (values s e)))

(defun window-arg-vectors (node ecv &optional cargs)
  "One vector per argument expression of NODE, holding that expression's value
for every input row (indexed by row index)."
  (let ((n (length ecv))
        (exprs (or cargs (func-expr-args node)))
        (out nil))
    (dolist (a exprs (nreverse out))
      (let ((v (make-array n :initial-element +sql-null+)))
        (unless (star-expr-p a)
          (if (and (colref-node-p a)
                   (> n 0)
                   (= (colref-node-gi a) 0)
                   (let ((gs (rowframe-groups (ectx-frame (aref ecv 0)))))
                     (and gs (null (cdr gs)))))
              (let ((ci (colref-node-ci a)))
                (do ((i 0 (1+ i)))
                    ((>= i n))
                  (setf (aref v i)
                        (aref (colgroup-values (car (rowframe-groups (ectx-frame (aref ecv i))))) ci))))
              (do ((i 0 (1+ i)))
                  ((>= i n))
                (setf (aref v i) (eval-expr a (aref ecv i))))))
        (push v out)))))

(defun window-filter-vector (node ecv &optional cfilter)
  "1/0 vector of the aggregate's FILTER (WHERE ...) predicate per row, or NIL."
  (let ((fil (or cfilter (func-expr-filter node))))
    (when fil
      (let* ((n (length ecv))
             (v (make-array n :initial-element 0)))
        (do ((i 0 (1+ i)))
            ((>= i n))
          (setf (aref v i) (if (sql-truthy-p (eval-expr fil (aref ecv i))) 1 0)))
        v))))

(defun window-row-excluded-p (q p ps pe fexcl)
  "True when partition position Q is excluded from the current row P's frame
(peer group PS..PE) under frame exclusion mode FEXCL."
  (cond
    ((or (null fexcl) (eq fexcl :no-others)) nil)
    ((eq fexcl :current-row) (= q p))
    ((eq fexcl :group) (and (>= q ps) (<= q pe)))
    ((eq fexcl :ties) (and (>= q ps) (<= q pe) (/= q p)))
    (t nil)))

(defun window-frame-pos-at (s e p ps pe fexcl kind nth-k)
  "Return the partition position selected by :FIRST-VALUE, :LAST-VALUE or
:NTH-VALUE within frame S..E after applying FEXCL around row P (peer group
PS..PE), or NIL when no matching row remains."
  (when (> s e) (return-from window-frame-pos-at nil))
  (cond
    ((or (null fexcl) (eq fexcl :no-others))
     (cond ((eq kind :first-value) s)
           ((eq kind :last-value) e)
           (t (let ((pos (+ s (1- nth-k))))
                (if (<= pos e) pos nil)))))
    ((eq kind :first-value)
     (do ((q s (1+ q)))
         ((> q e) nil)
       (unless (window-row-excluded-p q p ps pe fexcl)
         (return q))))
    ((eq kind :last-value)
     (do ((q e (1- q)))
         ((< q s) nil)
       (unless (window-row-excluded-p q p ps pe fexcl)
         (return q))))
    (t
     (let ((seen 0))
       (do ((q s (1+ q)))
           ((> q e) nil)
         (unless (window-row-excluded-p q p ps pe fexcl)
           (incf seen)
           (when (= seen nth-k) (return q))))))))

(defparameter *asql-pow10-int*
  #(1 10 100 1000 10000 100000 1000000 10000000 100000000
    1000000000 10000000000 100000000000 1000000000000
    10000000000000 100000000000000 1000000000000000
    10000000000000000 100000000000000000 1000000000000000000)
  "Exact powers of 10 from 10^0 through 10^18 for fast decimal scaling.")

(defparameter *asql-pow10-double*
  #(1.0d0 1.0d1 1.0d2 1.0d3 1.0d4 1.0d5 1.0d6 1.0d7 1.0d8 1.0d9
    1.0d10 1.0d11 1.0d12 1.0d13 1.0d14 1.0d15 1.0d16 1.0d17 1.0d18
    1.0d19 1.0d20 1.0d21 1.0d22)
  "Exact IEEE-754 binary64 powers of 10 from 10^0 through 10^22.")

(defun %pg-dec-add-fast (m1 s1 m2 s2)
  "Fast exact replacement for PG-DECIMAL-ADD-PARTS avoiding EXPT for delta <= 18."
  (cond
    ((= s1 s2) (values (+ m1 m2) s1))
    ((< s1 s2)
     (let ((d (- s2 s1)))
       (if (<= d 18)
           (values (+ (* m1 (aref *asql-pow10-int* d)) m2) s2)
           (pg-decimal-add-parts m1 s1 m2 s2))))
    (t
     (let ((d (- s1 s2)))
       (if (<= d 18)
           (values (+ m1 (* m2 (aref *asql-pow10-int* d))) s1)
           (pg-decimal-add-parts m1 s1 m2 s2))))))

(defun %pg-dec-to-float-fast (mantissa scale)
  "Fast bit-identical replacement for PG-DECIMAL-PARTS-TO-FLOAT.
When |mantissa| <= 2^53 and 0 <= scale <= 22, both operands are exact in
IEEE-754 binary64 so single-rounded float division matches rational rounding
without allocating a ratio or computing GCD."
  (cond
    ((zerop mantissa) 0.0d0)
    ((and (>= scale 0) (<= scale 22) (<= (abs mantissa) 9007199254740992))
     (if (= scale 0)
         (float mantissa 1.0d0)
         (/ (float mantissa 1.0d0) (aref *asql-pow10-double* scale))))
    (t (pg-decimal-parts-to-float mantissa scale))))

(defun %pg-avg-exact-int-result (dec-m cnt)
  "Compute exact AVG for PG-mode overflowing integer sum DEC-M and count CNT.
Returns an exact integer when CNT divides DEC-M cleanly; otherwise performs
exact rational division before converting to double-float (single rounding)."
  (multiple-value-bind (q r) (truncate dec-m cnt)
    (if (zerop r)
        q
        (float (/ dec-m cnt) 1.0d0))))

(defun %window-minmax-cmp (v best pg-p)
  "Compare V vs BEST for MIN/MAX, respecting PG special floats when one operand
is a number or both are PG special float strings."
  (if (and pg-p
           (or (and (stringp v) (pg-special-float-kind v))
               (and (stringp best) (pg-special-float-kind best))))
      (let ((rv (%window-special-float-rank v))
            (rb (%window-special-float-rank best)))
        (if (and rv rb)
            (cond ((< rv rb) -1)
                  ((> rv rb) 1)
                  ((/= rv 1) 0)
                  (t (sql-value-compare v best)))
            (sql-value-compare v best)))
      (sql-value-compare v best)))

(defun %window-sum-finalize (nm cnt total overflow approx special pg-p dec-ok dec-init dec-m dec-s)
  "Emit final result for COUNT/SUM/AVG/TOTAL window aggregate accumulators."
  (cond
    ((string= nm "total")
     (cond ((= cnt 0) 0.0d0)
           (special (pg-special-float-string special))
           ((and dec-ok dec-init (or approx overflow)) (%pg-dec-to-float-fast dec-m dec-s))
           (t (sql-to-float total))))
    ((string= nm "avg")
     (cond
       ((= cnt 0) +sql-null+)
       (special (pg-special-float-string special))
       ((and pg-p dec-ok dec-init (not approx) overflow (= dec-s 0))
        (%pg-avg-exact-int-result dec-m cnt))
       (t
        (/ (if (and dec-ok dec-init (or approx overflow))
               (%pg-dec-to-float-fast dec-m dec-s)
               (sql-to-float total))
           (float cnt 1.0d0)))))
    (t
     (cond
       (special (pg-special-float-string special))
       ((and pg-p dec-ok dec-init (not approx) (= dec-s 0))
        dec-m)
       ((and overflow (not approx))
        (error 'sql-runtime-error :code "22003"
               :message "integer overflow"))
       ((and approx dec-ok dec-init (> cnt 0))
        (%pg-dec-to-float-fast dec-m dec-s))
       (t total)))))

(defun %window-expr-float-p (e db groups)
  "True when SQL AST expression E statically has a float4/float8 result type."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (let ((oid (pg-range-type-oid-and-name (cast-expr-type e))))
       (not (null (member oid '(700 701))))))
    ((col-expr-p e)
     (multiple-value-bind (oid _name) (pg-expr-range-static-type e db groups)
       (declare (ignore _name))
       (not (null (member oid '(700 701))))))
    ((unary-expr-p e)
     (and (member (unary-expr-op e) '(:neg :plus))
          (%window-expr-float-p (unary-expr-arg e) db groups)))
    ((binary-expr-p e)
     (or (%window-expr-float-p (binary-expr-left e) db groups)
         (%window-expr-float-p (binary-expr-right e) db groups)))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e)))
           (args (func-expr-args e)))
       (cond
         ((member fn '("sin" "cos" "tan" "asin" "acos" "atan" "atan2"
                       "sqrt" "cbrt" "exp" "ln" "log" "log10" "pow" "power"
                       "radians" "degrees" "pi" "random")
                  :test #'string=)
          t)
         ((member fn '("sum" "avg" "abs" "round" "trunc" "floor" "ceil" "ceiling"
                       "sign" "nullif"
                       "min" "max" "first_value" "last_value" "nth_value"
                       "lag" "lead" "var_pop" "var_samp" "variance"
                       "stddev_pop" "stddev_samp" "stddev")
                  :test #'string=)
          (and args (%window-expr-float-p (first args) db groups)))
         ((member fn '("coalesce" "ifnull" "greatest" "least") :test #'string=)
          (some (lambda (a) (%window-expr-float-p a db groups)) args))
         (t nil))))
    ((case-expr-p e)
     (or (some (lambda (w) (%window-expr-float-p (cdr w) db groups))
               (case-expr-whens e))
         (and (case-expr-else e)
              (%window-expr-float-p (case-expr-else e) db groups))))
    (t nil)))

(defun %window-parse-decimal-string (s)
  "Strictly parse decimal number string S into (VALUES mantissa scale) with scale >= 0,
or (VALUES NIL NIL) if invalid or resulting scale magnitude exceeds 1000 (PG numeric
display scale limit)."
  (let ((n (length s))
        (i 0)
        (neg nil)
        (saw-dot nil)
        (digits 0)
        (mant 0)
        (frac-len 0)
        (exp-val 0))
    (loop while (and (< i n) (window-ws-p (char s i))) do (incf i))
    (loop while (and (> n i) (window-ws-p (char s (1- n)))) do (decf n))
    (when (>= i n) (return-from %window-parse-decimal-string (values nil nil)))
    (cond ((char= (char s i) #\-) (setq neg t) (incf i))
          ((char= (char s i) #\+) (incf i)))
    (loop while (< i n) do
      (let ((ch (char s i)))
        (cond
          ((digit-char-p ch)
           (setq mant (+ (* mant 10) (- (char-code ch) 48)))
           (incf digits)
           (when saw-dot (incf frac-len))
           (incf i))
          ((and (char= ch #\.) (not saw-dot))
           (setq saw-dot t)
           (incf i))
          ((or (char= ch #\e) (char= ch #\E))
           (incf i)
           (let ((eneg nil)
                 (edig 0))
             (when (< i n)
               (cond ((char= (char s i) #\-) (setq eneg t) (incf i))
                     ((char= (char s i) #\+) (incf i))))
             (loop while (< i n) do
               (let ((ech (char s i)))
                 (unless (digit-char-p ech)
                   (return-from %window-parse-decimal-string (values nil nil)))
                 (setq exp-val (+ (* exp-val 10) (- (char-code ech) 48)))
                 (incf edig)
                 (when (> exp-val 2000)
                   (return-from %window-parse-decimal-string (values nil nil)))
                 (incf i)))
             (when (= edig 0)
               (return-from %window-parse-decimal-string (values nil nil)))
             (when eneg (setq exp-val (- exp-val)))
             (return)))
          (t (return-from %window-parse-decimal-string (values nil nil))))))
    (when (= digits 0)
      (return-from %window-parse-decimal-string (values nil nil)))
    (let ((scale (- frac-len exp-val))
          (signed (if neg (- mant) mant)))
      (if (< scale 0)
          (if (> (- scale) 1000)
              (values nil nil)
              (values (* signed (expt 10 (- scale))) 0))
          (if (> scale 1000)
              (values nil nil)
              (values signed scale))))))

(defun %window-pg-exact-numeric-stats (fn-name vals)
  "Compute exact high-precision PG 17.12 numeric string for VAR_POP/VAR_SAMP/
VARIANCE/STDDEV_POP/STDDEV_SAMP/STDDEV over VALS using exact shifted rational
arithmetic and PG select_div_scale + rounded integer sqrt.
Returns (VALUES result t) when handled, or (VALUES NIL NIL) to fall back."
  (let* ((sample-p (not (null (member fn-name '("var_samp" "variance" "stddev_samp" "stddev")
                                      :test #'string=))))
         (stddev-p (not (null (member fn-name '("stddev_pop" "stddev_samp" "stddev")
                                      :test #'string=))))
         (n 0)
         (saw-special nil)
         (parts nil)
         (max-s 0))
    (dolist (v vals)
      (unless (sql-null-p v)
        (incf n)
        (let ((nv (%window-range-val v t)))
          (cond
            ((or (eq nv :nan) (eq nv :pos-inf) (eq nv :neg-inf))
             (setq saw-special t))
            ((integerp nv)
             (unless saw-special (push (cons nv 0) parts)))
            ((floatp nv)
             (unless saw-special
               (multiple-value-bind (m s) (pg-number-decimal-parts nv)
                 (unless m (return-from %window-pg-exact-numeric-stats (values nil nil)))
                 (when (< s 0)
                   (when (> (- s) 1000)
                     (return-from %window-pg-exact-numeric-stats (values nil nil)))
                   (setq m (* m (expt 10 (- s))) s 0))
                 (when (> s 1000)
                   (return-from %window-pg-exact-numeric-stats (values nil nil)))
                 (when (> s max-s) (setq max-s s))
                 (push (cons m s) parts))))
            ((stringp nv)
             (unless saw-special
               (multiple-value-bind (m s) (%window-parse-decimal-string nv)
                 (unless m (return-from %window-pg-exact-numeric-stats (values nil nil)))
                 (when (> s max-s) (setq max-s s))
                 (push (cons m s) parts))))
            (t (return-from %window-pg-exact-numeric-stats (values nil nil)))))))
    (cond
      ((= n 0) (return-from %window-pg-exact-numeric-stats (values +sql-null+ t)))
      ((and sample-p (= n 1)) (return-from %window-pg-exact-numeric-stats (values +sql-null+ t)))
      (saw-special (return-from %window-pg-exact-numeric-stats (values "NaN" t)))
      ((= n 1) (return-from %window-pg-exact-numeric-stats (values "0" t))))
    (let* ((xs (mapcar (lambda (ms)
                         (let ((ds (- max-s (cdr ms))))
                           (if (zerop ds) (car ms) (* (car ms) (expt 10 ds)))))
                       parts))
           (x0 (first xs))
           (sum-dx 0)
           (sum-dx2 0))
      (dolist (x xs)
        (let ((d (- x x0)))
          (incf sum-dx d)
          (incf sum-dx2 (* d d))))
      (let ((num (- (* n sum-dx2) (* sum-dx sum-dx))))
        (when (<= num 0)
          (return-from %window-pg-exact-numeric-stats (values "0" t)))
        (let* ((denom (if sample-p (1- n) n))
               (den-base (* n denom))
               (scale1 (* 2 max-s))
               (pow10-scale1 (expt 10 scale1))
               (w1 0)
               (d1 0))
          (if (>= num pow10-scale1)
              (let ((cur (truncate num pow10-scale1)))
                (loop while (>= cur 10000) do
                  (setq cur (truncate cur 10000))
                  (incf w1))
                (setq d1 cur))
              (let ((cur (* num 10000)))
                (setq w1 -1)
                (loop while (< cur pow10-scale1) do
                  (setq cur (* cur 10000))
                  (decf w1))
                (setq d1 (truncate cur pow10-scale1))))
          (let ((w2 0)
                (cur den-base))
            (loop while (>= cur 10000) do
              (setq cur (truncate cur 10000))
              (incf w2))
            (let* ((d2 cur)
                   (qweight (- w1 w2 (if (<= d1 d2) 1 0)))
                   (rscale (max 4 scale1 (- 16 (* qweight 4)))))
              (when (> rscale 1000)
                (return-from %window-pg-exact-numeric-stats (values nil nil)))
              (let* ((den (* den-base pow10-scale1))
                     (scaled-num (* num (expt 10 rscale)))
                     (q (truncate scaled-num den))
                     (r (rem scaled-num den)))
                (when (>= (* 2 r) den)
                  (incf q))
                (when stddev-p
                  (let ((m (* q (expt 10 rscale))))
                    (setq q (floor (1+ (isqrt (* 4 m))) 2))))
                (values (pg-decimal-format-parts q rscale rscale) t)))))))))

(defun %window-whole-part-agg (node nm star grp argvecs filtvec
                                &optional pg-num-stats-p interval-agg-p)
  "Fast O(P) whole-partition evaluation for COUNT/SUM/AVG/TOTAL/MIN/MAX when
no rows are excluded, iterating row-index list GRP directly without PERM vector
allocation or per-row aggregate-kind dispatch."
  (let ((a0 (first argvecs))
        (pg-p (postgres-dialect-p)))
    (cond
      ((and interval-agg-p (member nm '("sum" "avg") :test #'string=))
       (let ((cnt 0) (inf-state nil) (sum-m 0) (sum-d 0) (sum-u 0))
         (dolist (ri grp)
           (when (or (null filtvec) (/= 0 (aref filtvec ri)))
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (multiple-value-setq (cnt inf-state sum-m sum-d sum-u)
                   (%window-interval-agg-step v cnt inf-state sum-m sum-d sum-u))))))
         (%window-interval-agg-finalize nm cnt inf-state sum-m sum-d sum-u)))
      ((string= nm "count")
       (let ((cnt 0))
         (if filtvec
             (if star
                 (dolist (ri grp cnt)
                   (when (/= 0 (aref filtvec ri)) (incf cnt)))
                 (dolist (ri grp cnt)
                   (when (and (/= 0 (aref filtvec ri))
                              (not (sql-null-p (aref a0 ri))))
                     (incf cnt))))
             (if star
                 (length grp)
                 (dolist (ri grp cnt)
                   (unless (sql-null-p (aref a0 ri)) (incf cnt)))))))
      ((string= nm "min")
       (let ((best +sql-null+))
         (dolist (ri grp best)
           (when (or (null filtvec) (/= 0 (aref filtvec ri)))
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (if (sql-null-p best)
                     (setq best v)
                     (when (< (%window-minmax-cmp v best pg-p) 0)
                       (setq best v)))))))))
      ((string= nm "max")
       (let ((best +sql-null+))
         (dolist (ri grp best)
           (when (or (null filtvec) (/= 0 (aref filtvec ri)))
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (if (sql-null-p best)
                     (setq best v)
                     (when (> (%window-minmax-cmp v best pg-p) 0)
                       (setq best v)))))))))
      ((member nm '("sum" "avg" "total") :test #'string=)
       (let ((cnt 0)
             (total +sql-null+)
             (overflow nil)
             (approx nil)
             (special nil)
             (dec-ok pg-p)
             (dec-init nil)
             (dec-m 0)
             (dec-s 0))
         (dolist (ri grp)
           (when (or (null filtvec) (/= 0 (aref filtvec ri)))
             (let ((v (aref a0 ri)))
               (unless (sql-null-p v)
                 (let ((sf (and pg-p (pg-special-float-kind v))))
                   (if sf
                       (setq special (pg-special-float-add-kind special sf)
                             dec-ok nil)
                       (let ((n (if (or (integerp v) (floatp v)) v (sql-to-number v))))
                         (cond
                           ((integerp n)
                            (when (and pg-p dec-ok dec-init)
                              (multiple-value-bind (nm1 ns1)
                                  (%pg-dec-add-fast dec-m dec-s n 0)
                                (setq dec-m nm1 dec-s ns1)))
                            (cond
                              ((sql-null-p total)
                               (setq total n))
                              ((and (not overflow) (not approx) (integerp total))
                               (let ((s (+ total n)))
                                 (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                                     (setq total s)
                                     (progn
                                       (when (and pg-p dec-ok (not dec-init))
                                         (setq dec-init t
                                               dec-m s
                                               dec-s 0))
                                       (setq overflow t
                                             total (float s 1.0d0))))))
                              ((not (and pg-p dec-ok))
                               (setq total (+ (sql-to-float total) (float n 1.0d0))))))
                           (t
                            (when (and pg-p dec-ok)
                              (unless dec-init
                                (setq dec-init t)
                                (cond
                                  ((sql-null-p total)
                                   (setq dec-m 0 dec-s 0))
                                  ((and (integerp total) (not approx))
                                   (setq dec-m total dec-s 0))
                                  (t
                                   (setq total (%pg-dec-to-float-fast dec-m dec-s)
                                         dec-ok nil))))
                              (when dec-ok
                                (if (and (floatp n) (zerop n))
                                    nil
                                    (multiple-value-bind (mn sn) (%pg-number-decimal-parts-fast n)
                                      (if mn
                                          (multiple-value-bind (nm1 ns1)
                                              (%pg-dec-add-fast dec-m dec-s mn sn)
                                            (setq dec-m nm1 dec-s ns1))
                                          (setq total (%pg-dec-to-float-fast dec-m dec-s)
                                                dec-ok nil))))))
                            (setq approx t)
                            (unless (and pg-p dec-ok)
                              (setq total (if (sql-null-p total)
                                              (sql-to-float n)
                                              (+ (sql-to-float total) (sql-to-float n))))))))))
                 (incf cnt)))))
         (%window-sum-finalize nm cnt total overflow approx special
                               pg-p dec-ok dec-init dec-m dec-s)))
      (t
       (let ((perm (coerce grp 'vector)))
         (window-aggregate-over-frame
          node perm 0 (1- (length perm)) 0 0 (1- (length perm)) nil argvecs filtvec
          pg-num-stats-p))))))

(defun window-aggregate-over-frame (node perm s e p ps pe fexcl argvecs filtvec
                                    &optional pg-num-stats-p interval-agg-p)
  "Evaluate aggregate NODE over the frame positions S..E of the sorted
partition PERM (applying exclusion mode FEXCL around row P, peer group PS..PE)."
  (let* ((nm (string-downcase (func-expr-name node)))
         (star (func-expr-star node))
         (a0 (first argvecs))
         (a1 (second argvecs))
         (pg-p (postgres-dialect-p)))
    (cond
      ((and interval-agg-p (member nm '("sum" "avg") :test #'string=))
       (let ((cnt 0) (inf-state nil) (sum-m 0) (sum-d 0) (sum-u 0))
         (do ((q s (1+ q)))
             ((> q e))
           (let ((ri (aref perm q)))
             (unless (or (and filtvec (= 0 (aref filtvec ri)))
                         (window-row-excluded-p q p ps pe fexcl))
               (let ((v (aref a0 ri)))
                 (unless (sql-null-p v)
                   (multiple-value-setq (cnt inf-state sum-m sum-d sum-u)
                     (%window-interval-agg-step v cnt inf-state sum-m sum-d sum-u)))))))
         (%window-interval-agg-finalize nm cnt inf-state sum-m sum-d sum-u)))
      ((member nm '("bool_and" "every" "bool_or") :test #'string=)
       (let ((is-or (string= nm "bool_or"))
             (saw-non-null nil)
             (acc nil))
         (do ((q s (1+ q)))
             ((> q e))
           (let ((ri (aref perm q)))
             (unless (or (and filtvec (= 0 (aref filtvec ri)))
                         (window-row-excluded-p q p ps pe fexcl))
               (let ((v (aref a0 ri)))
                 (unless (sql-null-p v)
                   (let ((tv (sql-truthy-p v)))
                     (cond
                       ((not saw-non-null)
                        (setq saw-non-null t acc tv))
                       (is-or (setq acc (or acc tv)))
                       (t (setq acc (and acc tv))))))))))
         (cond ((not saw-non-null) +sql-null+)
               (pg-p (if acc "t" "f"))
               (t (if acc 1 0)))))
      ((extra-agg-name-p nm)
       (if a1
           (let ((pairs nil))
             (do ((q s (1+ q)))
                 ((> q e))
               (let ((ri (aref perm q)))
                 (unless (or (and filtvec (= 0 (aref filtvec ri)))
                             (window-row-excluded-p q p ps pe fexcl))
                   (push (cons (aref a0 ri) (aref a1 ri)) pairs))))
             (compute-extra-aggregate-2 nm (nreverse pairs)))
            (let ((vals nil))
              (do ((q s (1+ q)))
                  ((> q e))
                (let ((ri (aref perm q)))
                  (unless (or (and filtvec (= 0 (aref filtvec ri)))
                              (window-row-excluded-p q p ps pe fexcl))
                    (push (aref a0 ri) vals))))
              (let ((ordered-vals (nreverse vals)))
                (when pg-num-stats-p
                  (multiple-value-bind (res handled-p)
                      (%window-pg-exact-numeric-stats nm ordered-vals)
                    (when handled-p
                      (return-from window-aggregate-over-frame res))))
                (compute-extra-aggregate nm ordered-vals)))))
      (t
       (let ((cnt 0)
             (total +sql-null+)
             (overflow nil)
             (approx nil)
             (special nil)
             (dec-ok pg-p)
             (dec-init nil)
             (dec-m 0)
             (dec-s 0)
             (best +sql-null+)
             (parts nil))
         (do ((q s (1+ q)))
             ((> q e))
           (let* ((ri (aref perm q))
                  (skip (or (and filtvec (= 0 (aref filtvec ri)))
                            (window-row-excluded-p q p ps pe fexcl))))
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
                          (when (< (%window-minmax-cmp v best pg-p) 0) (setq best v))))))
                 ((string= nm "max")
                  (let ((v (aref a0 ri)))
                    (unless (sql-null-p v)
                      (if (sql-null-p best)
                          (setq best v)
                          (when (> (%window-minmax-cmp v best pg-p) 0) (setq best v))))))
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
                 (t                     ; sum / avg / total
                  (let ((v (aref a0 ri)))
                    (unless (sql-null-p v)
                      (let ((sf (and pg-p (pg-special-float-kind v))))
                        (if sf
                            (setq special (pg-special-float-add-kind special sf)
                                  dec-ok nil)
                            (let ((n (if (or (integerp v) (floatp v)) v (sql-to-number v))))
                              (cond
                                ((integerp n)
                                 (when (and pg-p dec-ok dec-init)
                                   (multiple-value-bind (nm1 ns1)
                                       (%pg-dec-add-fast dec-m dec-s n 0)
                                     (setq dec-m nm1 dec-s ns1)))
                                 (cond
                                   ((sql-null-p total)
                                    (setq total n))
                                   ((and (not overflow) (not approx) (integerp total))
                                    (let ((s (+ total n)))
                                      (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                                          (setq total s)
                                          (progn
                                            (when (and pg-p dec-ok (not dec-init))
                                              (setq dec-init t
                                                    dec-m s
                                                    dec-s 0))
                                            (setq overflow t
                                                  total (float s 1.0d0))))))
                                   (t
                                    (setq total (+ (sql-to-float total) (float n 1.0d0))))))
                                (t
                                 (when (and pg-p dec-ok)
                                   (unless dec-init
                                     (setq dec-init t)
                                     (cond
                                       ((sql-null-p total)
                                        (setq dec-m 0 dec-s 0))
                                       ((and (integerp total) (not approx))
                                        (setq dec-m total dec-s 0))
                                       (t
                                        (setq dec-ok nil))))
                                   (when dec-ok
                                     (if (and (floatp n) (zerop n))
                                         nil
                                         (multiple-value-bind (mn sn) (%pg-number-decimal-parts-fast n)
                                           (if mn
                                               (multiple-value-bind (nm1 ns1)
                                                   (%pg-dec-add-fast dec-m dec-s mn sn)
                                                 (setq dec-m nm1 dec-s ns1))
                                               (setq dec-ok nil))))))
                                 (setq approx t)
                                 (setq total (if (sql-null-p total)
                                                 (sql-to-float n)
                                                 (+ (sql-to-float total) (sql-to-float n)))))))))
                      (incf cnt))))))))
         (cond
           ((string= nm "count") cnt)
           ((member nm '("min" "max") :test #'string=) best)
           ((string= nm "group_concat")
            (if (= cnt 0)
                +sql-null+
                (apply #'concatenate 'string (nreverse parts))))
           (t
            (%window-sum-finalize nm cnt total overflow approx special
                                  pg-p dec-ok dec-init dec-m dec-s))))))))

(defun window-lag-offset (node ecv i)
  "The integer offset of the LAG/LEAD call NODE at row I.
In PostgreSQL mode, NULL yields :NULL and negative integer offsets are allowed;
in SQLite mode, offsets must be non-negative integers."
  (let ((v (eval-expr (second (func-expr-args node)) (aref ecv i))))
    (if (postgres-dialect-p)
        (cond ((sql-null-p v) :null)
              ((integerp v) v)
              ((and (floatp v) (finite-double-p v)
                    (= v (float (truncate v) 1.0d0)))
               (truncate v))
              (t (window-frame-offset-error nil)))
        (window-integer-arg v nil))))

(defun window-value-at (node kind p n perm pstart pend dense gstart gend
                        okeys desc-p num-lo num-hi ekind
                        fkind skind soff eoff has-order fexcl argvecs filtvec
                        offvec ecv &optional okey0 sf0 pg-num-stats-p
                        temp-kind tkey0 interval-agg-p)
  "The value of window call NODE for the row at position P of its partition."
  (cond
    ((eq kind :row-number) (1+ p))
    ((eq kind :rank) (1+ (aref pstart p)))
    ((eq kind :dense-rank) (aref dense p))
    ((eq kind :percent-rank)
     (if (<= n 1) 0.0d0 (/ (float (aref pstart p) 1.0d0) (float (1- n) 1.0d0))))
    ((eq kind :cume-dist)
     (/ (float (1+ (aref pend p)) 1.0d0) (float n 1.0d0)))
    ((eq kind :ntile)
     (let ((rv (aref (first argvecs) (aref perm p))))
       (if (sql-null-p rv)
           (if (postgres-dialect-p)
               +sql-null+
               (error 'sql-runtime-error :code "22023"
                      :message "argument of ntile() must be a positive integer"))
           (let ((k (cond ((integerp rv) rv)
                          ((and (floatp rv) (finite-double-p rv)) (truncate rv))
                          (t 0))))
             (unless (> k 0)
               (error 'sql-runtime-error
                      :code (window-sqlstate "22014" "22023")
                      :message "argument of ntile() must be a positive integer"))
             (multiple-value-bind (q r) (floor n k)
               (let ((big (* r (1+ q))))
                 (1+ (if (< p big)
                         (floor p (1+ q))
                         (+ r (floor (- p big) q))))))))))
    ((or (eq kind :first-value) (eq kind :last-value) (eq kind :nth-value))
     (let ((nth-k nil))
       (when (eq kind :nth-value)
         (let ((nv (aref (second argvecs) (aref perm p))))
           (when (and (postgres-dialect-p) (sql-null-p nv))
             (return-from window-value-at +sql-null+))
           (setq nth-k
                 (cond ((sql-null-p nv) 0)
                       ((integerp nv) nv)
                       ((and (floatp nv) (finite-double-p nv)
                             (= nv (float (truncate nv) 1.0d0)))
                        (truncate nv))
                       (t 0)))
           (unless (> nth-k 0)
             (error 'sql-runtime-error
                    :code (window-sqlstate "22016" "22023")
                    :message "second argument to nth_value() must be a positive integer"))))
       (multiple-value-bind (s e)
           (window-frame-bounds p n perm pstart pend dense gstart gend
                                okeys desc-p num-lo num-hi
                                fkind skind ekind soff eoff has-order
                                okey0 sf0 temp-kind tkey0)
         (let ((pos (window-frame-pos-at s e p (aref pstart p) (aref pend p)
                                         fexcl kind nth-k)))
           (if pos
               (aref (first argvecs) (aref perm pos))
               +sql-null+)))))
    ((or (eq kind :lag) (eq kind :lead))
     (let* ((args (func-expr-args node))
            (off (if offvec (aref offvec (aref perm p)) 1)))
       (when (eq off :null)
         (return-from window-value-at +sql-null+))
       (let ((tpos (if (eq kind :lag) (- p off) (+ p off))))
         (cond ((and (>= tpos 0) (< tpos n))
                (aref (first argvecs) (aref perm tpos)))
               ((third args)             ; default, evaluated lazily
                (eval-expr (third args) (aref ecv (aref perm p))))
               (t +sql-null+)))))
    (t
     (multiple-value-bind (s e)
         (window-frame-bounds p n perm pstart pend dense gstart gend
                              okeys desc-p num-lo num-hi
                              fkind skind ekind soff eoff has-order
                              okey0 sf0 temp-kind tkey0)
       (window-aggregate-over-frame node perm s e p
                                    (aref pstart p) (aref pend p) fexcl
                                    argvecs filtvec pg-num-stats-p
                                    interval-agg-p)))))

(defun window-running-agg-partition (node nm star perm pstart pend peer-mode
                                     argvecs filtvec out)
  "O(P) running-prefix aggregate for UNBOUNDED PRECEDING TO CURRENT ROW frames
(no frame exclusion, excluding group_concat).  When PEER-MODE is true (RANGE /
default frame with ORDER BY), emits each peer group's final running value to all
rows in that peer group; otherwise (ROWS frame) emits after each row."
  (declare (ignore node))
  (let* ((n (length perm))
         (a0 (first argvecs))
         (cnt 0)
         (total +sql-null+)
         (overflow nil)
         (approx nil)
         (special nil)
         (pg-p (postgres-dialect-p))
         (dec-ok pg-p)
         (dec-init nil)
         (dec-m 0)
         (dec-s 0)
         (best +sql-null+)
         (is-count (string= nm "count"))
         (is-min (string= nm "min"))
         (is-max (string= nm "max"))
         (is-sum-like (not (or is-count is-min is-max))))
    (labels ((emit ()
               (cond
                 (is-count cnt)
                 ((or is-min is-max) best)
                 (t (%window-sum-finalize nm cnt total overflow approx special
                                          pg-p dec-ok dec-init dec-m dec-s))))
             (step-row (ri)
               (unless (and filtvec (= 0 (aref filtvec ri)))
                 (cond
                   (is-count
                    (if star
                        (incf cnt)
                        (unless (sql-null-p (aref a0 ri)) (incf cnt))))
                   (is-min
                    (let ((v (aref a0 ri)))
                      (unless (sql-null-p v)
                        (if (sql-null-p best)
                            (setq best v)
                            (when (< (%window-minmax-cmp v best pg-p) 0) (setq best v))))))
                   (is-max
                    (let ((v (aref a0 ri)))
                      (unless (sql-null-p v)
                        (if (sql-null-p best)
                            (setq best v)
                            (when (> (%window-minmax-cmp v best pg-p) 0) (setq best v))))))
                   (is-sum-like
                    (let ((v (aref a0 ri)))
                      (unless (sql-null-p v)
                        (let ((sf (and pg-p (pg-special-float-kind v))))
                          (if sf
                              (setq special (pg-special-float-add-kind special sf)
                                    dec-ok nil)
                              (let ((nv (if (or (integerp v) (floatp v)) v (sql-to-number v))))
                                (cond
                                  ((integerp nv)
                                   (when (and pg-p dec-ok dec-init)
                                     (multiple-value-bind (nm1 ns1)
                                         (%pg-dec-add-fast dec-m dec-s nv 0)
                                       (setq dec-m nm1 dec-s ns1)))
                                   (cond
                                     ((sql-null-p total)
                                      (setq total nv))
                                     ((and (not overflow) (not approx) (integerp total))
                                      (let ((s (+ total nv)))
                                        (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                                            (setq total s)
                                            (progn
                                              (when (and pg-p dec-ok (not dec-init))
                                                (setq dec-init t
                                                      dec-m s
                                                      dec-s 0))
                                              (setq overflow t
                                                    total (float s 1.0d0))))))
                                     (t
                                      (setq total (+ (sql-to-float total) (float nv 1.0d0))))))
                                  (t
                                   (when (and pg-p dec-ok)
                                     (unless dec-init
                                       (setq dec-init t)
                                       (cond
                                         ((sql-null-p total)
                                          (setq dec-m 0 dec-s 0))
                                         ((and (integerp total) (not approx))
                                          (setq dec-m total dec-s 0))
                                         (t
                                          (setq dec-ok nil))))
                                     (when dec-ok
                                       (if (and (floatp nv) (zerop nv))
                                           nil
                                           (multiple-value-bind (mn sn) (%pg-number-decimal-parts-fast nv)
                                             (if mn
                                                 (multiple-value-bind (nm1 ns1)
                                                     (%pg-dec-add-fast dec-m dec-s mn sn)
                                                   (setq dec-m nm1 dec-s ns1))
                                                 (setq dec-ok nil))))))
                                   (setq approx t)
                                   (setq total (if (sql-null-p total)
                                                   (sql-to-float nv)
                                                   (+ (sql-to-float total) (sql-to-float nv)))))))))
                        (incf cnt))))))))
      (if peer-mode
          (let ((p 0))
            (do () ((>= p n))
              (let ((ps (aref pstart p))
                    (pe (aref pend p)))
                (do ((q ps (1+ q))) ((> q pe))
                  (step-row (aref perm q)))
                (let ((val (emit)))
                  (do ((q ps (1+ q))) ((> q pe))
                    (setf (aref out (aref perm q)) val)))
                (setq p (1+ pe)))))
          (do ((p 0 (1+ p))) ((>= p n))
            (step-row (aref perm p))
            (setf (aref out (aref perm p)) (emit)))))))

(defun %window-eval-expr-vector (expr ecv nrows single-group-p)
  "Evaluate EXPR for every row in ECV (length NROWS) into a freshly allocated
vector, fast-pathing single-group COLREF-NODE lookups."
  (let ((v (make-array nrows)))
    (if (and single-group-p (colref-node-p expr) (= (colref-node-gi expr) 0))
        (let ((ci (colref-node-ci expr)))
          (do ((i 0 (1+ i)))
              ((>= i nrows) v)
            (setf (aref v i)
                  (aref (colgroup-values (car (rowframe-groups (ectx-frame (aref ecv i))))) ci))))
        (do ((i 0 (1+ i)))
            ((>= i nrows) v)
          (setf (aref v i) (eval-expr expr (aref ecv i)))))))

(defun %window-order-special-flags (order-items okeys okey0 okey1 nrows db groups)
  "Per-order-key boolean vector indicating whether PG special float strings
(\"-Infinity\", \"Infinity\", \"NaN\") should sort with numeric ordering."
  (let* ((nk (length order-items))
         (flags (make-array nk :initial-element nil)))
    (when (postgres-dialect-p)
      (let ((j 0))
        (dolist (oi order-items)
          (multiple-value-bind (oid _nm)
              (pg-expr-range-static-type (order-item-expr oi) db groups)
            (declare (ignore _nm))
            (cond
              ((member oid '(700 701 1700))
               (setf (aref flags j) t))
              ((> nrows 0)
               (let ((found-num nil))
                 (cond
                   ((and (= j 0) okey0)
                    (do ((i 0 (1+ i))) ((>= i nrows))
                      (when (sql-number-p (aref okey0 i))
                        (setq found-num t) (return))))
                   ((and (= j 1) okey1)
                    (do ((i 0 (1+ i))) ((>= i nrows))
                      (when (sql-number-p (aref okey1 i))
                        (setq found-num t) (return))))
                   (okeys
                    (do ((i 0 (1+ i))) ((>= i nrows))
                      (when (sql-number-p (nth j (aref okeys i)))
                        (setq found-num t) (return)))))
                 (when found-num
                   (setf (aref flags j) t))))))
          (incf j))))
    flags))

(defun %window-peer-equal-at (perm p q okeys okey0 okey1 &optional tk0)
  "True when partition positions P and Q of PERM belong to the same peer group."
  (let ((rp (aref perm p))
        (rq (aref perm q)))
    (cond
      ((and okey0 (null okey1))
       (%window-same-val-p (aref okey0 rp) (aref okey0 rq) tk0))
      ((and okey0 okey1)
       (and (%window-same-val-p (aref okey0 rp) (aref okey0 rq) tk0)
            (%window-same-val-p (aref okey1 rp) (aref okey1 rq))))
      (t
       (window-same-key-p (aref okeys rp) (aref okeys rq))))))

(defun %window-emit-rank-direct (kind perm n okeys okey0 okey1 out &optional tk0)
  "Compute :RANK, :DENSE-RANK, :PERCENT-RANK, or :CUME-DIST directly into OUT
without allocating PSTART/PEND/DENSE vectors or dispatching through WINDOW-VALUE-AT."
  (when (and (null okeys) (null okey0))
    (let ((val (cond ((eq kind :percent-rank) 0.0d0)
                     ((eq kind :cume-dist) 1.0d0)
                     (t 1))))
      (do ((p 0 (1+ p))) ((>= p n))
        (setf (aref out (aref perm p)) val)))
    (return-from %window-emit-rank-direct nil))
  (cond
    ((eq kind :rank)
     (let ((rank 1))
       (setf (aref out (aref perm 0)) 1)
       (do ((p 1 (1+ p))) ((>= p n))
         (unless (%window-peer-equal-at perm (1- p) p okeys okey0 okey1 tk0)
           (setq rank (1+ p)))
         (setf (aref out (aref perm p)) rank))))
    ((eq kind :dense-rank)
     (let ((drank 1))
       (setf (aref out (aref perm 0)) 1)
       (do ((p 1 (1+ p))) ((>= p n))
         (unless (%window-peer-equal-at perm (1- p) p okeys okey0 okey1 tk0)
           (incf drank))
         (setf (aref out (aref perm p)) drank))))
    ((eq kind :percent-rank)
     (if (<= n 1)
         (setf (aref out (aref perm 0)) 0.0d0)
         (let ((denom (float (1- n) 1.0d0))
               (pstart 0)
               (pr 0.0d0))
           (setf (aref out (aref perm 0)) 0.0d0)
           (do ((p 1 (1+ p))) ((>= p n))
             (unless (%window-peer-equal-at perm (1- p) p okeys okey0 okey1 tk0)
               (setq pstart p
                     pr (/ (float pstart 1.0d0) denom)))
             (setf (aref out (aref perm p)) pr)))))
    ((eq kind :cume-dist)
     (let ((nf (float n 1.0d0))
           (p 0))
       (do () ((>= p n))
         (let ((q0 p))
           (do () ((or (>= (1+ p) n)
                       (not (%window-peer-equal-at perm p (1+ p) okeys okey0 okey1 tk0))))
             (incf p))
           (let ((cd (/ (float (1+ p) 1.0d0) nf)))
             (do ((k q0 (1+ k))) ((> k p))
               (setf (aref out (aref perm k)) cd)))
           (incf p)))))))

(defun compute-one-window (node ecv db params &optional groups part-cache)
  "The per-row values of window call NODE, as a vector indexed by row index."
  (let* ((kind (window-validate-node node db groups))
         (spec (func-expr-over node))
         (partition (window-spec-partition spec))
         (cpartition (when (and groups partition)
                       (mapcar (lambda (e) (compile-query-expr e groups db)) partition)))
         (order-items (window-spec-order-by spec))
         (nk (length order-items))
         (corder-exprs (when (and groups order-items)
                         (mapcar (lambda (oi) (compile-query-expr (order-item-expr oi) groups db))
                                 order-items)))
         (fkind (window-spec-frame-kind spec))
         (fexcl (window-spec-frame-exclude spec))
         (no-excl (or (null fexcl) (eq fexcl :no-others)))
         (sb (window-spec-start spec))
         (eb (window-spec-end spec))
         (skind (and sb (window-bound-kind sb)))
         (ekind (and eb (window-bound-kind eb)))
         (agg-name (when (eq kind :agg) (string-downcase (func-expr-name node))))
         (pg-num-stats-p
           (and (postgres-dialect-p)
                agg-name
                (member agg-name '("var_pop" "var_samp" "variance"
                                   "stddev_pop" "stddev_samp" "stddev")
                        :test #'string=)
                (not (%window-expr-float-p (first (func-expr-args node)) db groups))))
         (agg-arg-oid
           (when (and (postgres-dialect-p)
                      agg-name
                      (member agg-name '("sum" "avg") :test #'string=))
             (pg-expr-range-static-type (first (func-expr-args node)) db groups)))
         (interval-agg-p
           (eql agg-arg-oid 1186))
         (order-indep-agg-p
           (and agg-name
                (member agg-name '("count" "sum" "avg" "total" "min" "max") :test #'string=)))
         (whole-part-agg-p
           (and (eq kind :agg)
                no-excl
                (or (and (null fkind) (null order-items))
                    (and (eq skind :unbounded-preceding)
                         (eq ekind :unbounded-following)))))
         (running-rows-agg-p
           (and order-indep-agg-p
                (not interval-agg-p)
                no-excl
                (eq fkind :rows)
                (eq skind :unbounded-preceding)
                (eq ekind :current-row)))
         (running-range-agg-p
           (and order-indep-agg-p
                (not interval-agg-p)
                no-excl
                (or (and (null fkind) order-items)
                    (and (eq fkind :range)
                         (eq skind :unbounded-preceding)
                         (eq ekind :current-row)))))
         (nrows (length ecv))
         (single-group-p (and (> nrows 0)
                              (let ((gs (rowframe-groups (ectx-frame (aref ecv 0)))))
                                (and gs (null (cdr gs))))))
         (range-off-p (and (eq fkind :range)
                           (or (member skind '(:preceding :following))
                               (member ekind '(:preceding :following)))))
         (temp-kind (when (and (postgres-dialect-p) order-items)
                      (multiple-value-bind (oid _nm)
                          (pg-expr-range-static-type (order-item-expr (first order-items)) db groups)
                        (declare (ignore _nm))
                        (%window-temporal-kind oid))))
         (desc-p (and order-items (eq (order-item-dir (first order-items)) :desc)))
         (soff (if (and (> nrows 0) (member skind '(:preceding :following)))
                   (window-bound-offset sb fkind t db params (and range-off-p temp-kind))
                   0))
         (eoff (if (and (> nrows 0) (member ekind '(:preceding :following)))
                   (window-bound-offset eb fkind nil db params (and range-off-p temp-kind))
                   0))
         (out (make-array nrows :initial-element +sql-null+))
         (need-sort (not (and whole-part-agg-p (or (null order-items) order-indep-agg-p))))
         (oexprs (when (and need-sort order-items)
                   (or corder-exprs (mapcar #'order-item-expr order-items))))
         (okey0 (when (and need-sort order-items (<= nk 2) (> nrows 0))
                  (%window-eval-expr-vector (first oexprs) ecv nrows single-group-p)))
         (tkey0 (when (and temp-kind okey0)
                  (let ((tv (make-array nrows)))
                    (do ((i 0 (1+ i))) ((>= i nrows) tv)
                      (setf (aref tv i)
                            (%window-parse-temporal-key (aref okey0 i) temp-kind))))))
         (okey1 (when (and need-sort order-items (= nk 2) (> nrows 0))
                  (%window-eval-expr-vector (second oexprs) ecv nrows single-group-p)))
         (okeys (when (and need-sort order-items (> nk 2))
                  (let ((v (make-array nrows)))
                    (do ((i 0 (1+ i)))
                        ((>= i nrows) v)
                      (let ((ec (aref ecv i)))
                        (setf (aref v i)
                              (mapcar (lambda (e) (eval-expr e ec)) oexprs)))))))
         (dirs (when (and need-sort order-items)
                 (let ((v (make-array nk)) (j 0))
                   (dolist (oi order-items v)
                     (setf (aref v j) (order-item-dir oi))
                     (incf j)))))
         (eff-nulls (when (and need-sort order-items)
                      (let ((v (make-array nk)) (j 0))
                        (dolist (oi order-items v)
                          (setf (aref v j)
                                (window-order-nulls-effective
                                 (order-item-dir oi) (order-item-nulls oi)))
                          (incf j)))))
         (sf-flags (when (and need-sort order-items)
                     (%window-order-special-flags order-items okeys okey0 okey1 nrows db groups)))
         (sf0 (and sf-flags (> nk 0) (aref sf-flags 0)))
         (argkind (member kind '(:agg :lag :lead :first-value :last-value :nth-value :ntile)))
         (cargs (when (and groups argkind)
                  (mapcar (lambda (a) (if (star-expr-p a) a (compile-query-expr a groups db)))
                          (func-expr-args node))))
         (argvecs (when argkind (window-arg-vectors node ecv cargs)))
         (interval-agg-p
           (or interval-agg-p
               (and (postgres-dialect-p)
                    agg-name
                    (null agg-arg-oid)
                    (member agg-name '("sum" "avg") :test #'string=)
                    (%window-argvec-looks-like-interval-p (first argvecs) nrows))))
         (running-rows-agg-p (and running-rows-agg-p (not interval-agg-p)))
         (running-range-agg-p (and running-range-agg-p (not interval-agg-p)))
         (cfilter (when (and groups (eq kind :agg) (func-expr-filter node))
                    (compile-query-expr (func-expr-filter node) groups db)))
         (filtvec (when (eq kind :agg) (window-filter-vector node ecv cfilter)))
         (offvec (when (and (or (eq kind :lag) (eq kind :lead))
                            (second (func-expr-args node)))
                   (let ((v (make-array nrows)))
                     (do ((i 0 (1+ i)))
                         ((>= i nrows))
                       (setf (aref v i) (window-lag-offset node ecv i)))
                     v)))
         (rank-direct-p (member kind '(:rank :dense-rank :percent-rank :cume-dist)))
         (need-peers (and (not (eq kind :row-number))
                          (not rank-direct-p)
                          (not (member kind '(:ntile :lag :lead)))
                          (not whole-part-agg-p)
                          (not running-rows-agg-p)))
         (part-groups (let ((cached (and part-cache (assoc partition part-cache :test #'equalp))))
                        (if cached
                            (cdr cached)
                            (window-partition-groups ecv partition cpartition)))))
    (dolist (grp part-groups)
      (if (not need-sort)
          (let ((val (%window-whole-part-agg node agg-name (func-expr-star node)
                                             grp argvecs filtvec pg-num-stats-p
                                             interval-agg-p)))
            (dolist (ri grp)
              (setf (aref out ri) val)))
          (let* ((perm (%window-sort-partition-vec grp okeys okey0 okey1
                                                   order-items dirs eff-nulls sf-flags
                                                   temp-kind))
                 (n (length perm)))
            (cond
              ((eq kind :row-number)
               (do ((p 0 (1+ p))) ((>= p n))
                 (setf (aref out (aref perm p)) (1+ p))))
              (rank-direct-p
               (when (> n 0)
                 (%window-emit-rank-direct kind perm n okeys okey0 okey1 out temp-kind)))
              (whole-part-agg-p
               (let ((val (window-aggregate-over-frame
                           node perm 0 (1- n) 0 0 (1- n) nil argvecs filtvec
                           pg-num-stats-p interval-agg-p)))
                 (do ((p 0 (1+ p))) ((>= p n))
                   (setf (aref out (aref perm p)) val))))
              (t
               (multiple-value-bind (pstart pend dense)
                   (if need-peers
                       (%window-peer-info-fast perm okeys okey0 okey1 temp-kind)
                       (values nil nil nil))
                 (if (or running-rows-agg-p running-range-agg-p)
                     (window-running-agg-partition
                      node agg-name (func-expr-star node) perm pstart pend
                      running-range-agg-p argvecs filtvec out)
                     (multiple-value-bind (gstart gend)
                         (if (eq fkind :groups)
                             (window-group-bounds pstart pend dense)
                             (values nil nil))
                       (multiple-value-bind (num-lo num-hi)
                           (if range-off-p
                               (window-range-numeric-slice perm okeys okey0 sf0 temp-kind tkey0)
                               (values 0 -1))
                         (do ((p 0 (1+ p))) ((>= p n))
                           (setf (aref out (aref perm p))
                                 (window-value-at node kind p n perm pstart pend dense
                                                  gstart gend okeys desc-p num-lo num-hi
                                                  ekind fkind skind soff eoff
                                                  (and order-items t) fexcl
                                                  argvecs filtvec offvec ecv
                                                  okey0 sf0 pg-num-stats-p
                                                  temp-kind tkey0 interval-agg-p))))))))))))
    out))

(defun compute-window-columns (nodes row-ecs db params &optional groups)
  "Evaluate every window call in NODES over ROW-ECS.
Returns a list of (NODE . VALS-VECTOR) pairs (zero per-row hash-table allocations);
NIL when NODES is empty."
  (when nodes
    (let ((ecv (coerce row-ecs 'vector))
          (part-cache nil)
          (cols nil))
      (when (cdr nodes)
        ;; Pre-share partition groupings when multiple window calls exist.
        (dolist (node nodes)
          (let ((part (window-spec-partition (func-expr-over node))))
            (unless (assoc part part-cache :test #'equalp)
              (let ((cpart (when (and groups part)
                             (mapcar (lambda (e) (compile-query-expr e groups db)) part))))
                (push (cons part (window-partition-groups ecv part cpart))
                      part-cache))))))
      (dolist (node nodes (nreverse cols))
        (push (cons node (compute-one-window node ecv db params groups part-cache))
              cols)))))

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

(defun project-records-with-windows (ecs win-cols proj ncols &optional cproj track-row-idx)
  "Project ECS using precomputed WIN-COLS ((NODE . VALS-VEC) ...) while
avoiding per-row hash-table writes for direct window calls and column refs.
When CPROJ (a vector of compiled projection expressions) is supplied, evaluates
from CPROJ instead of raw PROJ AST nodes.  When TRACK-ROW-IDX is true, returns
a second value mapping each emitted OROW (by EQ) to its row index in WIN-COLS."
  (if (null win-cols)
      (values (project-records ecs proj ncols) nil)
      (let* ((row-idx-ht (when track-row-idx (make-hash-table :test 'eq)))
             (single-group-p (and ecs
                                  (let ((gs (rowframe-groups (ectx-frame (car ecs)))))
                                    (and gs (null (cdr gs))))))
             (slot-kind (make-array ncols :initial-element :expr))
             (slot-data (make-array ncols))
             (need-win-ht nil)
             (exprs (if cproj
                        cproj
                        (let ((v (make-array ncols)) (i 0))
                          (dolist (p proj v)
                            (setf (aref v i) (car p))
                            (incf i)))))
             (recs nil)
             (ri 0))
        (do ((i 0 (1+ i))
             (pr proj (cdr pr)))
            ((>= i ncols))
          (let* ((e (aref exprs i))
                 (raw-e (caar pr))
                 (wp (and (window-func-node-p e) (assoc e win-cols :test #'eq))))
            (cond
              (wp
               (setf (aref slot-kind i) :win
                     (aref slot-data i) (cdr wp)))
              ((and single-group-p (colref-node-p e) (= (colref-node-gi e) 0))
               (setf (aref slot-kind i) :col
                     (aref slot-data i) (colref-node-ci e)))
              (t
               (setf (aref slot-kind i) :expr
                     (aref slot-data i) e)
               (when (or (expr-has-window-p e) (expr-has-window-p raw-e))
                 (setq need-win-ht t))))))
        (let ((win-ht (when need-win-ht (make-hash-table :test 'eq))))
          (dolist (ec ecs (values (nreverse recs) row-idx-ht))
            (when need-win-ht
              (dolist (pair win-cols)
                (setf (gethash (car pair) win-ht) (aref (cdr pair) ri)))
              (setf (ectx-win ec) win-ht))
            (let* ((vals (make-array ncols))
                   (rowvals (when single-group-p
                              (colgroup-values (car (rowframe-groups (ectx-frame ec)))))))
              (do ((i 0 (1+ i))) ((>= i ncols))
                (let ((sk (aref slot-kind i)))
                  (setf (aref vals i)
                        (cond
                          ((eq sk :win) (aref (aref slot-data i) ri))
                          ((eq sk :col) (aref rowvals (aref slot-data i)))
                          (t (eval-expr (aref slot-data i) ec))))))
              (let ((rec (make-orow :values vals :base-frame (ectx-frame ec)
                                    :agg (ectx-agg ec))))
                (when row-idx-ht (setf (gethash rec row-idx-ht) ri))
                (push rec recs)))
            (when need-win-ht
              (setf (ectx-win ec) nil))
            (incf ri))))))

(defun order-by-has-window-p (order-by)
  "True when any ORDER BY item expression contains a window function call."
  (some (lambda (oi) (expr-has-window-p (order-item-expr oi))) order-by))

(defun sort-records-with-windows (records win-cols row-idx-ht outnames order-items
                                  db params outers &optional groups)
  "Sort RECORDS by ORDER-ITEMS while attaching each row's precomputed window
values from WIN-COLS (indexed via ROW-IDX-HT) to the evaluation context."
  (let ((pairs nil)
        (win-ht (make-hash-table :test 'eq))
        (colls (mapcar (lambda (oi) (expr-collation-name (order-item-expr oi) db groups))
                       order-items)))
    (dolist (r records)
      (let ((ri (gethash r row-idx-ht)))
        (when ri
          (dolist (pair win-cols)
            (setf (gethash (car pair) win-ht) (aref (cdr pair) ri))))
        (let* ((outgroup (make-colgroup :alias nil :names outnames :values (orow-values r)))
               (frame (make-rowframe :groups (list outgroup)))
               (baseframe (orow-base-frame r))
               (ec (make-ectx :frame frame
                              :outers (if baseframe (cons baseframe outers) outers)
                              :db db :params params
                              :agg (orow-agg r)
                              :win (when ri win-ht)))
               (keys (mapcar (lambda (oi)
                               (let* ((e (order-item-expr oi))
                                      (pos (order-positional-index e outnames)))
                                 (if pos (aref (orow-values r) pos) (eval-expr e ec))))
                             order-items)))
          (push (cons r keys) pairs))))
    (let ((out nil))
      (dolist (p (sort-pairs-by-keys (nreverse pairs) order-items colls) (nreverse out))
        (push (car p) out)))))

;;;; ---------------------------------------------------------------------------
;;;; Bounded Top-K per-partition ROW_NUMBER() pushdown
;;;; ---------------------------------------------------------------------------

(defstruct topk-buf count rows)

(defun %topk-cmp-val (a b dir nulls)
  "Compare two SQL values using exact SQLite ORDER BY + NULLS FIRST/LAST semantics."
  (cond
    ((and (integerp a) (integerp b))
     (cond ((< a b) (if (eq dir :desc) 1 -1))
           ((> a b) (if (eq dir :desc) -1 1))
           (t 0)))
    (t (order-compare-values a b dir nulls))))

(defun %topk-cmp-rows-general (ra rb kcis kdirs knulls nk)
  "Compare row vectors RA and RB on NK ORDER BY column specs."
  (do ((j 0 (1+ j)))
      ((>= j nk) 0)
    (let* ((ci (aref kcis j))
           (c (%topk-cmp-val (aref ra ci) (aref rb ci) (aref kdirs j) (aref knulls j))))
      (unless (= c 0)
        (return-from %topk-cmp-rows-general c)))))

(defun %topk-cmp-rows-2 (ra rb k0 d0 n0 k1 d1 n1)
  "Fast 2-key comparator with zero-allocation integer fast path."
  (let* ((a0 (aref ra k0))
         (b0 (aref rb k0))
         (c0 (if (and (integerp a0) (integerp b0))
                 (cond ((< a0 b0) (if d0 1 -1))
                       ((> a0 b0) (if d0 -1 1))
                       (t 0))
                 (order-compare-values a0 b0 (if d0 :desc :asc) n0))))
    (if (/= c0 0)
        c0
        (let ((a1 (aref ra k1))
              (b1 (aref rb k1)))
          (if (and (integerp a1) (integerp b1))
              (cond ((< a1 b1) (if d1 1 -1))
                    ((> a1 b1) (if d1 -1 1))
                    (t 0))
              (order-compare-values a1 b1 (if d1 :desc :asc) n1))))))

(defun %topk-insert-2 (buf r k k0 d0 n0 k1 d1 n1)
  "Insert row R into bounded Top-K buffer BUF for 2 ORDER BY keys.
Preserves scan order on ties (strictly better only)."
  (let ((cnt (topk-buf-count buf))
        (rows (topk-buf-rows buf)))
    (cond
      ((< cnt k)
       (let ((pos cnt))
         (do () ((or (= pos 0)
                     (>= (%topk-cmp-rows-2 r (aref rows (1- pos)) k0 d0 n0 k1 d1 n1) 0)))
           (setf (aref rows pos) (aref rows (1- pos)))
           (decf pos))
         (setf (aref rows pos) r)
         (setf (topk-buf-count buf) (1+ cnt))))
      ((< (%topk-cmp-rows-2 r (aref rows (1- k)) k0 d0 n0 k1 d1 n1) 0)
       (let ((pos (1- k)))
         (do () ((or (= pos 0)
                     (>= (%topk-cmp-rows-2 r (aref rows (1- pos)) k0 d0 n0 k1 d1 n1) 0)))
           (setf (aref rows pos) (aref rows (1- pos)))
           (decf pos))
         (setf (aref rows pos) r))))))

(defun %topk-insert-general (buf r k kcis kdirs knulls nk)
  "Insert row R into bounded Top-K buffer BUF for general NK ORDER BY keys.
Preserves scan order on ties (strictly better only)."
  (let ((cnt (topk-buf-count buf))
        (rows (topk-buf-rows buf)))
    (cond
      ((< cnt k)
       (let ((pos cnt))
         (do () ((or (= pos 0)
                     (>= (%topk-cmp-rows-general r (aref rows (1- pos)) kcis kdirs knulls nk) 0)))
           (setf (aref rows pos) (aref rows (1- pos)))
           (decf pos))
         (setf (aref rows pos) r)
         (setf (topk-buf-count buf) (1+ cnt))))
      ((< (%topk-cmp-rows-general r (aref rows (1- k)) kcis kdirs knulls nk) 0)
       (let ((pos (1- k)))
         (do () ((or (= pos 0)
                     (>= (%topk-cmp-rows-general r (aref rows (1- pos)) kcis kdirs knulls nk) 0)))
           (setf (aref rows pos) (aref rows (1- pos)))
           (decf pos))
         (setf (aref rows pos) r))))))

(defun %topk-new-buf (r k)
  (let ((a (make-array k)))
    (setf (aref a 0) r)
    (make-topk-buf :count 1 :rows a)))

(defun %topk-project-row (r rn-val out-cis rn-pos ncols)
  "Build one projected output row vector from winning row R and its 1-based RN-VAL."
  (let ((v (make-array ncols)))
    (dotimes (j ncols v)
      (setf (aref v j)
            (if (= j rn-pos)
                rn-val
                (aref r (aref out-cis j)))))))

(defun %topk-emit-partitions (parts out-cis rn-pos ncols)
  "Emit projected rows with 1-based ROW_NUMBER() from partition buffer list PARTS."
  (let ((out nil))
    (if (= ncols 4)
        (let ((c0 (aref out-cis 0))
              (c1 (aref out-cis 1))
              (c2 (aref out-cis 2))
              (c3 (aref out-cis 3)))
          (dolist (buf parts (nreverse out))
            (let ((cnt (topk-buf-count buf))
                  (rows (topk-buf-rows buf)))
              (do ((i 0 (1+ i)))
                  ((>= i cnt))
                (let ((r (aref rows i))
                      (v (make-array 4)))
                  (setf (aref v 0) (if (= rn-pos 0) (1+ i) (aref r c0))
                        (aref v 1) (if (= rn-pos 1) (1+ i) (aref r c1))
                        (aref v 2) (if (= rn-pos 2) (1+ i) (aref r c2))
                        (aref v 3) (if (= rn-pos 3) (1+ i) (aref r c3)))
                  (push v out))))))
        (dolist (buf parts (nreverse out))
          (let ((cnt (topk-buf-count buf))
                (rows (topk-buf-rows buf)))
            (do ((i 0 (1+ i)))
                ((>= i cnt))
              (push (%topk-project-row (aref rows i) (1+ i) out-cis rn-pos ncols)
                    out)))))))

(defun %window-topk-exec-2key (lrows k part-ci k0 d0 n0 k1 d1 n1 out-cis rn-pos ncols)
  "Specialized single-pass O(N*K) Top-K per-partition ROW_NUMBER() for 1 partition
column and 2 ORDER BY columns.  Rejects dominated rows with a single integer compare."
  (let ((ht (make-hash-table :test 'equal))
        (parts nil)
        (km1 (1- k)))
    (dolist (r lrows)
      (let* ((pv (aref r part-ci))
             (pk (if (integerp pv) pv (sql-value-key pv)))
             (buf (gethash pk ht)))
        (cond
          ((null buf)
           (let ((nb (%topk-new-buf r k)))
             (setf (gethash pk ht) nb)
             (push nb parts)))
          ((< (topk-buf-count buf) k)
           (%topk-insert-2 buf r k k0 d0 n0 k1 d1 n1))
          (t
           (let* ((worst (aref (topk-buf-rows buf) km1))
                  (a0 (aref r k0))
                  (b0 (aref worst k0)))
             (if (and (integerp a0) (integerp b0))
                 (when (if d0
                           (or (> a0 b0)
                               (and (= a0 b0)
                                    (let ((a1 (aref r k1))
                                          (b1 (aref worst k1)))
                                      (if (and (integerp a1) (integerp b1))
                                          (if d1 (> a1 b1) (< a1 b1))
                                          (< (order-compare-values a1 b1 (if d1 :desc :asc) n1) 0)))))
                           (or (< a0 b0)
                               (and (= a0 b0)
                                    (let ((a1 (aref r k1))
                                          (b1 (aref worst k1)))
                                      (if (and (integerp a1) (integerp b1))
                                          (if d1 (> a1 b1) (< a1 b1))
                                          (< (order-compare-values a1 b1 (if d1 :desc :asc) n1) 0))))))
                   (%topk-insert-2 buf r k k0 d0 n0 k1 d1 n1))
                 (when (< (%topk-cmp-rows-2 r worst k0 d0 n0 k1 d1 n1) 0)
                   (%topk-insert-2 buf r k k0 d0 n0 k1 d1 n1))))))))
    (%topk-emit-partitions (nreverse parts) out-cis rn-pos ncols)))

(defun %window-topk-exec-general (lrows k part-ci kcis kdirs knulls nk out-cis rn-pos ncols)
  "General single-pass O(N*K) Top-K per-partition ROW_NUMBER() for 0/1 partition
column and any number of ORDER BY columns."
  (if (null part-ci)
      (if (null lrows)
          nil
          (let ((buf (%topk-new-buf (car lrows) k)))
            (dolist (r (cdr lrows))
              (%topk-insert-general buf r k kcis kdirs knulls nk))
            (%topk-emit-partitions (list buf) out-cis rn-pos ncols)))
      (let ((ht (make-hash-table :test 'equal))
            (parts nil))
        (dolist (r lrows)
          (let* ((pv (aref r part-ci))
                 (pk (if (integerp pv) pv (sql-value-key pv)))
                 (buf (gethash pk ht)))
            (if (null buf)
                (let ((nb (%topk-new-buf r k)))
                  (setf (gethash pk ht) nb)
                  (push nb parts)))
            (when buf
              (%topk-insert-general buf r k kcis kdirs knulls nk))))
        (%topk-emit-partitions (nreverse parts) out-cis rn-pos ncols))))

(defun %topk-binary-col-idx (expr cnames cols alias)
  "Return the column index when EXPR is a plain BINARY-collated column reference
on ALIAS (and not an implicit rowid alias), else NIL."
  (when (col-expr-p expr)
    (let ((ctbl (col-expr-table expr))
          (cname (col-expr-name expr)))
      (when (and (or (null ctbl) (string= ctbl alias))
                 (not (%implicit-rowid-col-name-p cname)))
        (let ((ci (position cname cnames :test #'string=)))
          (when (and ci (string-equal (colinfo-collation (aref cols ci)) "BINARY"))
            ci))))))

(defun %topk-plain-col-idx (expr cnames alias)
  "Return the column index when EXPR is a plain column reference on ALIAS
(and not an implicit rowid alias), else NIL."
  (when (col-expr-p expr)
    (let ((ctbl (col-expr-table expr))
          (cname (col-expr-name expr)))
      (when (and (or (null ctbl) (string= ctbl alias))
                 (not (%implicit-rowid-col-name-p cname)))
        (position cname cnames :test #'string=)))))

(defun %topk-extract-upper-bound (where sub-alias rn-name params)
  "Extract the tightest integer upper bound K from top-level AND conjuncts of
WHERE that bound RN-NAME (`rn <= K`, `rn < K`, `rn = K`, or flipped).
Returns (values K T) when at least one bound is found, else (values NIL NIL)."
  (let ((best nil)
        (found nil))
    (dolist (c (conjuncts where))
      (when (binary-expr-p c)
        (let ((op (binary-expr-op c)))
          (when (member op '(:le :lt :eq))
            (let ((wl (binary-expr-left c))
                  (wr (binary-expr-right c))
                  (col nil) (rhs nil) (flip nil))
              (cond
                ((and (col-expr-p wl)
                      (or (lit-expr-p wr) (and (param-expr-p wr) (param-expr-index wr))))
                 (setq col wl rhs wr))
                ((and (or (lit-expr-p wl) (and (param-expr-p wl) (param-expr-index wl)))
                      (col-expr-p wr))
                 (setq col wr rhs wl flip t)))
              (when (and col
                         (string= (col-expr-name col) rn-name)
                         (or (null (col-expr-table col))
                             (string= (col-expr-table col) sub-alias)))
                (let ((eff-op (if flip (index-flip-op op) op)))
                  (when (member eff-op '(:le :lt :eq))
                    (multiple-value-bind (val ok) (%simple-lit-or-param-val rhs params)
                      (when (and ok (integerp val))
                        (let ((ub (if (eq eff-op :lt) (1- val) val)))
                          (when (or (not found) (< ub best))
                            (setq best ub found t)))))))))))))
    (values best found)))

(defun try-window-topk-rsource (outer-stmt db params)
  "When OUTER-STMT selects from a subquery computing a single
ROW_NUMBER() OVER ([PARTITION BY col] ORDER BY col1 [dir], ...) and filters
the row-number column with an integer upper bound <= 100 (e.g. `WHERE rn <= 3`),
return an RSOURCE holding only the <= K winning rows per partition.
Returns NIL to fall back cleanly to the general window path."
  (when *cte-env* (return-from try-window-topk-rsource nil))
  (let ((from (stmt-select-from outer-stmt))
        (owhere (stmt-select-where outer-stmt)))
    (unless (and (subquery-ref-p from) owhere)
      (return-from try-window-topk-rsource nil))
    (let ((inner (subquery-ref-query from))
          (sub-alias (subquery-ref-alias from)))
      (unless (stmt-select-p inner)
        (return-from try-window-topk-rsource nil))
      (when (or (stmt-select-distinct inner)
                (stmt-select-where inner)
                (stmt-select-group-by inner)
                (stmt-select-having inner)
                (stmt-select-order-by inner)
                (stmt-select-limit inner)
                (stmt-select-offset inner))
        (return-from try-window-topk-rsource nil))
      (let ((ifrom (stmt-select-from inner)))
        (unless (table-ref-p ifrom)
          (return-from try-window-topk-rsource nil))
        (when (%temp-shadowed-table-ref-p db ifrom)
          (return-from try-window-topk-rsource nil))
        (let ((fts (asql-db-fts-tables db)))
          (when (and fts (> (hash-table-count fts) 0))
            (return-from try-window-topk-rsource nil)))
        (let ((schema (asql.sql::table-ref-schema ifrom))
              (tname (table-ref-name ifrom))
              (talias (or (table-ref-alias ifrom) (table-ref-name ifrom))))
          (unless (pg-real-schema-name-p schema)
            (return-from try-window-topk-rsource nil))
          (let ((tbl (find-table db (db-qual-name schema tname))))
            (unless tbl
              (return-from try-window-topk-rsource nil))
            (let* ((cnames (table-col-name-vec tbl))
                   (cols (asql-table-columns tbl))
                   (items (stmt-select-columns inner))
                   (ncols (length items))
                   (out-cis (make-array ncols :initial-element -1))
                   (out-names (make-array ncols))
                   (rn-pos nil)
                   (rn-node nil)
                   (idx 0))
              (when (= ncols 0)
                (return-from try-window-topk-rsource nil))
              ;; Validate every inner SELECT item: plain col refs + exactly one ROW_NUMBER()
              (dolist (it items)
                (let ((e (select-item-expr it))
                      (oname (select-item-outname it)))
                  (setf (aref out-names idx) oname)
                  (cond
                    ((window-func-node-p e)
                     (when rn-node
                       (return-from try-window-topk-rsource nil))
                     (unless (and (string-equal (func-expr-name e) "row_number")
                                  (null (func-expr-args e))
                                  (null (func-expr-distinct e))
                                  (null (func-expr-filter e)))
                       (return-from try-window-topk-rsource nil))
                     (setq rn-node e rn-pos idx))
                    ((expr-has-window-p e)
                     (return-from try-window-topk-rsource nil))
                    (t
                     (let ((ci (%topk-plain-col-idx e cnames talias)))
                       (unless ci
                         (return-from try-window-topk-rsource nil))
                       (setf (aref out-cis idx) ci)))))
                (incf idx))
              (unless (and rn-node rn-pos)
                (return-from try-window-topk-rsource nil))
              ;; Ensure the rn output column name is unambiguous in the inner projection
              (let ((rn-name (aref out-names rn-pos))
                    (matches 0))
                (dotimes (j ncols)
                  (when (string= (aref out-names j) rn-name)
                    (incf matches)))
                (unless (= matches 1)
                  (return-from try-window-topk-rsource nil))
                ;; Extract integer upper bound K from outer WHERE
                (multiple-value-bind (k has-k)
                    (%topk-extract-upper-bound owhere sub-alias rn-name params)
                  (unless (and has-k (<= k 100))
                    (return-from try-window-topk-rsource nil))
                  ;; Validate window spec: no frame clause, no exclusion, <= 1 partition col, plain ORDER BY cols
                  (let* ((spec (func-expr-over rn-node))
                         (part-exprs (window-spec-partition spec))
                         (order-items (window-spec-order-by spec)))
                    (when (or (window-spec-frame-kind spec)
                              (window-spec-frame-exclude spec)
                              (> (length part-exprs) 1))
                      (return-from try-window-topk-rsource nil))
                    (let ((part-ci nil))
                      (when part-exprs
                        (setq part-ci (%topk-binary-col-idx (car part-exprs) cnames cols talias))
                        (unless part-ci
                          (return-from try-window-topk-rsource nil)))
                      (let* ((nk (length order-items))
                             (kcis (make-array nk))
                             (kdirs (make-array nk))
                             (knulls (make-array nk))
                             (oi-idx 0))
                        (dolist (oi order-items)
                          (let ((ci (%topk-binary-col-idx (order-item-expr oi) cnames cols talias)))
                            (unless ci
                              (return-from try-window-topk-rsource nil))
                            (setf (aref kcis oi-idx) ci
                                  (aref kdirs oi-idx) (order-item-dir oi)
                                  (aref knulls oi-idx)
                                  (window-order-nulls-effective
                                   (order-item-dir oi) (order-item-nulls oi)))
                            (incf oi-idx)))
                        ;; K <= 0: ROW_NUMBER() starts at 1, so zero rows can satisfy rn <= K
                        (when (<= k 0)
                          (return-from try-window-topk-rsource
                            (make-rsource :groups (list (cons sub-alias out-names))
                                          :rows nil)))
                        (let* ((lrows (asql-table-rows tbl))
                               (result-rows
                                 (if (and part-ci (= nk 2))
                                     (%window-topk-exec-2key
                                      lrows k part-ci
                                      (aref kcis 0) (eq (aref kdirs 0) :desc) (aref knulls 0)
                                      (aref kcis 1) (eq (aref kdirs 1) :desc) (aref knulls 1)
                                      out-cis rn-pos ncols)
                                     (%window-topk-exec-general
                                      lrows k part-ci kcis kdirs knulls nk
                                      out-cis rn-pos ncols))))
                          (make-rsource :groups (list (cons sub-alias out-names))
                                        :rows result-rows))))))))))))))

