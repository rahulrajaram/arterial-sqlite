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
      ((string= nm "first_value") :first-value)
      ((string= nm "last_value") :last-value)
      ((string= nm "nth_value") :nth-value)
      ((string= nm "ntile") :ntile)
      ((string= nm "percent_rank") :percent-rank)
      ((string= nm "cume_dist") :cume-dist)
      ((window-agg-arity-ok-p node) :agg)
      ((member nm '("count" "sum" "avg" "total" "min" "max" "group_concat")
               :test #'string=)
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
      (error 'sql-runtime-error :code "42803"
             :message "frame start cannot be UNBOUNDED FOLLOWING"))
    (when (eq ekind :unbounded-preceding)
      (error 'sql-runtime-error :code "42803"
             :message "frame end cannot be UNBOUNDED PRECEDING"))
    (when (and (eq kind :range)
               (or (member skind '(:preceding :following))
                   (member ekind '(:preceding :following))))
      (unless (= (length (window-spec-order-by spec)) 1)
        (error 'sql-runtime-error :code "42803"
               :message "RANGE with offset PRECEDING/FOLLOWING requires one ORDER BY expression"))
      (when (or (and (eq skind :following) (eq ekind :current-row))
                (and (eq skind :current-row) (eq ekind :preceding))
                (and (eq skind :following) (eq ekind :preceding)))
        (error 'sql-runtime-error :code "42803"
               :message "unsupported frame specification"))
      (window-validate-range-offset-types spec db groups))
    (when (eq kind :groups)
      (when (and (postgres-dialect-p) (null (window-spec-order-by spec)))
        (error 'sql-runtime-error :code "42P20"
               :message "GROUPS mode requires an ORDER BY clause"))
      (when (or (and (eq skind :following) (eq ekind :current-row))
                (and (eq skind :current-row) (eq ekind :preceding))
                (and (eq skind :following) (eq ekind :preceding)))
        (error 'sql-runtime-error :code "42803"
               :message "unsupported frame specification")))
    nil))

(defun window-validate-node (node &optional db groups)
  "Static validation of window call NODE.  Returns its evaluation kind."
  (let ((nm (string-downcase (func-expr-name node)))
        (kind (window-node-kind node)))
    (when (func-expr-distinct node)
      (error 'sql-runtime-error :code "42803"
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
  (error 'sql-runtime-error :code "42803"
         :message (if start-p
                      "frame starting offset must be a non-negative integer"
                      "frame ending offset must be a non-negative integer")))

(defun window-range-offset-error (start-p)
  (error 'sql-runtime-error :code "42803"
         :message (if start-p
                      "frame starting offset must be a non-negative number"
                      "frame ending offset must be a non-negative number")))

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

(defun window-bound-offset (bound fkind start-p db params)
  "The non-negative offset of an `N PRECEDING' / `N FOLLOWING' bound.
RANGE accepts any non-negative finite number (or numeric string); ROWS and
GROUPS require a non-negative integer."
  (let ((raw (eval-expr (window-bound-expr bound)
                        (make-ectx :frame (make-rowframe :groups nil)
                                   :db db :params params))))
    (if (eq fkind :range)
        (window-range-arg raw start-p)
        (window-integer-arg raw start-p))))

(defun window-order-keys (ec order-items)
  "The window ORDER BY key values of one input row."
  (mapcar (lambda (oi) (eval-expr (order-item-expr oi) ec)) order-items))

(defun window-same-key-p (ka kb)
  "True when the two window ORDER BY key vectors are peers.  Peer equality is
direction- and NULLS-order-agnostic and uses SQL value equivalence (NULL equals
NULL, 1 equals 1.0)."
  (do ((ia ka (cdr ia))
       (ib kb (cdr ib)))
      ((or (null ia) (null ib)) (and (null ia) (null ib)))
    (let ((a (car ia))
          (b (car ib)))
      (cond ((and (sql-null-p a) (sql-null-p b)) nil)
            ((or (sql-null-p a) (sql-null-p b)) (return-from window-same-key-p nil))
            ((and (integerp a) (integerp b))
             (unless (= a b) (return-from window-same-key-p nil)))
            ((/= 0 (sql-value-compare a b))
             (return-from window-same-key-p nil))))))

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

(defun window-range-cmp-num (v tgt)
  "Compare finite numeric value V with target TGT (number, :neg-inf, :pos-inf).
When TGT is a double-float, compare in double so large integers (> 2^53) paired
with float offsets never drop the current row."
  (cond ((eq tgt :neg-inf) 1)
        ((eq tgt :pos-inf) -1)
        ((floatp tgt)
         (let ((fv (window-safe-double v)))
           (cond ((eq fv :neg-inf) -1)
                 ((eq fv :pos-inf) 1)
                 ((< fv tgt) -1)
                 ((> fv tgt) 1)
                 (t 0))))
        (t (sql-value-compare v tgt))))

(defun window-range-numeric-slice (perm okeys)
  "Return (values NUM-LO NUM-HI) of the contiguous slice of numeric ORDER BY
keys in PERM, or (values 0 -1) when none are numeric."
  (let ((n (length perm))
        (lo nil)
        (hi -1))
    (dotimes (q n)
      (let ((k (first (aref okeys (aref perm q)))))
        (when (sql-number-p k)
          (unless lo (setq lo q))
          (setq hi q))))
    (if lo (values lo hi) (values 0 -1))))

(defun window-range-first-ge (perm okeys num-lo num-hi desc-p tgt)
  "First position in [NUM-LO, NUM-HI] matching >= TGT (ASC) or <= TGT (DESC).
Returns (1+ NUM-HI) when no numeric row matches."
  (let ((lo num-lo)
        (hi (1+ num-hi)))
    (do () ((>= lo hi) lo)
      (let* ((mid (floor (+ lo hi) 2))
             (v (first (aref okeys (aref perm mid))))
             (cmp (window-range-cmp-num v tgt))
             (ok (if desc-p (<= cmp 0) (>= cmp 0))))
        (if ok (setq hi mid) (setq lo (1+ mid)))))))

(defun window-range-last-le (perm okeys num-lo num-hi desc-p tgt)
  "Last position in [NUM-LO, NUM-HI] matching <= TGT (ASC) or >= TGT (DESC).
Returns (1- NUM-LO) when no numeric row matches."
  (let ((lo num-lo)
        (hi (1+ num-hi)))
    (do () ((>= lo hi) (1- lo))
      (let* ((mid (floor (+ lo hi) 2))
             (v (first (aref okeys (aref perm mid))))
             (cmp (window-range-cmp-num v tgt))
             (ok (if desc-p (>= cmp 0) (<= cmp 0))))
        (if ok (setq lo (1+ mid)) (setq hi mid))))))

(defun window-range-offset-bounds (p n perm pstart pend okeys desc-p
                                   num-lo num-hi skind ekind soff eoff)
  "Inclusive frame bounds (values START END) for a RANGE frame with numeric
offsets over a single ORDER BY expression.  For non-numeric current keys (NULL,
TEXT, BLOB), offset bounds match only the row's own peer group, per SQLite."
  (let ((cur (first (aref okeys (aref perm p))))
        s e)
    (if (not (sql-number-p cur))
        (setq s (if (eq skind :unbounded-preceding) 0 (aref pstart p))
              e (if (eq ekind :unbounded-following) (1- n) (aref pend p)))
        (progn
          (setq s (cond ((eq skind :unbounded-preceding) 0)
                        ((eq skind :current-row) (aref pstart p))
                        ((eq skind :preceding)
                         (let ((tgt (if desc-p
                                        (window-range-add cur soff)
                                        (window-range-sub cur soff))))
                           (window-range-first-ge perm okeys num-lo num-hi desc-p tgt)))
                        (t
                         (let ((tgt (if desc-p
                                        (window-range-sub cur soff)
                                        (window-range-add cur soff))))
                           (window-range-first-ge perm okeys num-lo num-hi desc-p tgt)))))
          (setq e (cond ((eq ekind :unbounded-following) (1- n))
                        ((eq ekind :current-row) (aref pend p))
                        ((eq ekind :preceding)
                         (let ((tgt (if desc-p
                                        (window-range-add cur eoff)
                                        (window-range-sub cur eoff))))
                           (window-range-last-le perm okeys num-lo num-hi desc-p tgt)))
                        (t
                         (let ((tgt (if desc-p
                                        (window-range-sub cur eoff)
                                        (window-range-add cur eoff))))
                           (window-range-last-le perm okeys num-lo num-hi desc-p tgt)))))))
    (values (max 0 s) (min (1- n) e))))

(defun window-frame-bounds (p n perm pstart pend dense gstart gend
                            okeys desc-p num-lo num-hi
                            fkind skind ekind soff eoff has-order)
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
                                     num-lo num-hi skind ekind soff eoff)))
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

(defun window-aggregate-over-frame (node perm s e p ps pe fexcl argvecs filtvec)
  "Evaluate aggregate NODE over the frame positions S..E of the sorted
partition PERM (applying exclusion mode FEXCL around row P, peer group PS..PE),
reusing the exact SQLite aggregate semantics of COMPUTE-AGGREGATE (NULLs
ignored, COUNT over an empty frame = 0, AVG always REAL, SUM/AVG/MIN/MAX over
an empty or all-NULL frame = NULL)."
  (let* ((nm (string-downcase (func-expr-name node)))
         (star (func-expr-star node))
         (a0 (first argvecs))
         (a1 (second argvecs))
         (cnt 0)
         (total +sql-null+)
         (overflow nil)
         (approx nil)
         (pg-p (postgres-dialect-p))
         (dec-ok (postgres-dialect-p))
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
                 (let ((n (if (or (integerp v) (floatp v)) v (sql-to-number v))))
                   (cond
                     ((integerp n)
                      (when (and pg-p dec-ok dec-init)
                        (multiple-value-bind (nm ns)
                            (%pg-dec-add-fast dec-m dec-s n 0)
                          (setq dec-m nm dec-s ns)))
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
                                    (multiple-value-bind (nm ns)
                                        (%pg-dec-add-fast dec-m dec-s mn sn)
                                      (setq dec-m nm dec-s ns))
                                    (setq dec-ok nil))))))
                      (setq approx t)
                      (setq total (if (sql-null-p total)
                                      (sql-to-float n)
                                      (+ (sql-to-float total) (sql-to-float n)))))))
                 (incf cnt))))))))
    (cond
      ((string= nm "count") cnt)
      ((member nm '("min" "max") :test #'string=) best)
      ((string= nm "group_concat")
       (if (= cnt 0)
           +sql-null+
           (apply #'concatenate 'string (nreverse parts))))
      ((string= nm "total")
       (cond ((= cnt 0) 0.0d0)
             ((and dec-ok dec-init (or approx overflow)) (%pg-dec-to-float-fast dec-m dec-s))
             (t (sql-to-float total))))
      ((string= nm "avg")
       (cond
         ((= cnt 0) +sql-null+)
         ((and pg-p dec-ok dec-init (not approx) overflow (= dec-s 0))
          (%pg-avg-exact-int-result dec-m cnt))
         (t
          (/ (if (and dec-ok dec-init (or approx overflow))
                 (%pg-dec-to-float-fast dec-m dec-s)
                 (sql-to-float total))
             (float cnt 1.0d0)))))
      (t
       (cond
         ((and pg-p dec-ok dec-init (not approx) (= dec-s 0))
          dec-m)
         ((and overflow (not approx))
          (error 'sql-runtime-error :code "22003"
                 :message "integer overflow"))
         ((and approx dec-ok dec-init (> cnt 0))
          (%pg-dec-to-float-fast dec-m dec-s))
         (t total))))))

(defun window-lag-offset (node ecv i)
  "The non-negative integer offset of the LAG/LEAD call NODE at row I."
  (let ((v (eval-expr (second (func-expr-args node)) (aref ecv i))))
    (window-integer-arg v nil)))

(defun window-value-at (node kind p n perm pstart pend dense gstart gend
                        okeys desc-p num-lo num-hi ekind
                        fkind skind soff eoff has-order fexcl argvecs filtvec
                        offvec ecv)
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
           (error 'sql-runtime-error :code "22023"
                  :message "argument of ntile() must be a positive integer")
           (let ((k (cond ((integerp rv) rv)
                          ((and (floatp rv) (finite-double-p rv)) (truncate rv))
                          (t 0))))
             (unless (> k 0)
               (error 'sql-runtime-error :code "22023"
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
           (setq nth-k
                 (cond ((sql-null-p nv) 0)
                       ((integerp nv) nv)
                       ((and (floatp nv) (finite-double-p nv)
                             (= nv (float (truncate nv) 1.0d0)))
                        (truncate nv))
                       (t 0)))
           (unless (> nth-k 0)
             (error 'sql-runtime-error :code "22023"
                    :message "second argument to nth_value() must be a positive integer"))))
       (multiple-value-bind (s e)
           (window-frame-bounds p n perm pstart pend dense gstart gend
                                okeys desc-p num-lo num-hi
                                fkind skind ekind soff eoff has-order)
         (let ((pos (window-frame-pos-at s e p (aref pstart p) (aref pend p)
                                         fexcl kind nth-k)))
           (if pos
               (aref (first argvecs) (aref perm pos))
               +sql-null+)))))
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
         (window-frame-bounds p n perm pstart pend dense gstart gend
                              okeys desc-p num-lo num-hi
                              fkind skind ekind soff eoff has-order)
       (window-aggregate-over-frame node perm s e p
                                    (aref pstart p) (aref pend p) fexcl
                                    argvecs filtvec)))))

(defun window-running-agg-partition (node nm star perm pstart pend peer-mode
                                     argvecs filtvec out)
  "O(P) running-prefix aggregate for UNBOUNDED PRECEDING TO CURRENT ROW frames
(no frame exclusion, excluding group_concat).  When PEER-MODE is true (RANGE /
default frame with ORDER BY), emits each peer group's final running value to all
rows in that peer group; otherwise (ROWS frame) emits after each row."
  (let* ((n (length perm))
         (a0 (first argvecs))
         (cnt 0)
         (total +sql-null+)
         (overflow nil)
         (approx nil)
         (pg-p (postgres-dialect-p))
         (dec-ok pg-p)
         (dec-init nil)
         (dec-m 0)
         (dec-s 0)
         (best +sql-null+)
         (is-count (string= nm "count"))
         (is-min (string= nm "min"))
         (is-max (string= nm "max"))
         (is-total (string= nm "total"))
         (is-avg (string= nm "avg")))
    (labels ((emit ()
               (cond
                 (is-count cnt)
                 ((or is-min is-max) best)
                 (is-total
                  (cond ((= cnt 0) 0.0d0)
                        ((and dec-ok dec-init (or approx overflow))
                         (%pg-dec-to-float-fast dec-m dec-s))
                        (t (sql-to-float total))))
                 (is-avg
                  (cond
                    ((= cnt 0) +sql-null+)
                    ((and pg-p dec-ok dec-init (not approx) overflow (= dec-s 0))
                     (%pg-avg-exact-int-result dec-m cnt))
                    (t
                     (/ (if (and dec-ok dec-init (or approx overflow))
                            (%pg-dec-to-float-fast dec-m dec-s)
                            (sql-to-float total))
                        (float cnt 1.0d0)))))
                 (t
                  (cond
                    ((and pg-p dec-ok dec-init (not approx) (= dec-s 0))
                     dec-m)
                    ((and overflow (not approx))
                     (error 'sql-runtime-error :code "22003"
                            :message "integer overflow"))
                    ((and approx dec-ok dec-init (> cnt 0))
                     (%pg-dec-to-float-fast dec-m dec-s))
                    (t total)))))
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
                            (when (< (sql-value-compare v best) 0) (setq best v))))))
                   (is-max
                    (let ((v (aref a0 ri)))
                      (unless (sql-null-p v)
                        (if (sql-null-p best)
                            (setq best v)
                            (when (> (sql-value-compare v best) 0) (setq best v))))))
                   (t
                    (let ((v (aref a0 ri)))
                      (unless (sql-null-p v)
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
                                             (+ (sql-to-float total) (sql-to-float nv)))))))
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

(defun compute-one-window (node ecv db params &optional groups)
  "The per-row values of window call NODE, as a vector indexed by row index."
  (let* ((kind (window-validate-node node db groups))
         (spec (func-expr-over node))
         (partition (window-spec-partition spec))
         (cpartition (when (and groups partition)
                       (mapcar (lambda (e) (compile-query-expr e groups db)) partition)))
         (order-items (window-spec-order-by spec))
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
         (whole-part-agg-p
           (and (eq kind :agg)
                no-excl
                (or (and (null fkind) (null order-items))
                    (and (eq skind :unbounded-preceding)
                         (eq ekind :unbounded-following)))))
         (running-rows-agg-p
           (and (eq kind :agg)
                no-excl
                (not (string= agg-name "group_concat"))
                (eq fkind :rows)
                (eq skind :unbounded-preceding)
                (eq ekind :current-row)))
         (running-range-agg-p
           (and (eq kind :agg)
                no-excl
                (not (string= agg-name "group_concat"))
                (or (and (null fkind) order-items)
                    (and (eq fkind :range)
                         (eq skind :unbounded-preceding)
                         (eq ekind :current-row)))))
         (nrows (length ecv))
         (range-off-p (and (eq fkind :range)
                           (or (member skind '(:preceding :following))
                               (member ekind '(:preceding :following)))))
         (desc-p (and order-items (eq (order-item-dir (first order-items)) :desc)))
         (soff (if (and (> nrows 0) (member skind '(:preceding :following)))
                   (window-bound-offset sb fkind t db params)
                   0))
         (eoff (if (and (> nrows 0) (member ekind '(:preceding :following)))
                   (window-bound-offset eb fkind nil db params)
                   0))
         (out (make-array nrows :initial-element +sql-null+))
         (okeys (when order-items
                  (let ((v (make-array nrows))
                        (oexprs (or corder-exprs
                                    (mapcar #'order-item-expr order-items))))
                    (do ((i 0 (1+ i)))
                        ((>= i nrows))
                      (let ((ec (aref ecv i)))
                        (setf (aref v i)
                              (mapcar (lambda (e) (eval-expr e ec)) oexprs))))
                    v)))
         (argkind (member kind '(:agg :lag :lead :first-value :last-value :nth-value :ntile)))
         (cargs (when (and groups argkind)
                  (mapcar (lambda (a) (if (star-expr-p a) a (compile-query-expr a groups db)))
                          (func-expr-args node))))
         (argvecs (when argkind (window-arg-vectors node ecv cargs)))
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
         (need-peers (and (not (member kind '(:row-number :ntile :lag :lead)))
                          (not whole-part-agg-p)
                          (not running-rows-agg-p))))
    (dolist (grp (window-partition-groups ecv partition cpartition))
      (let ((perm (window-sort-partition grp okeys order-items)))
        (multiple-value-bind (pstart pend dense)
            (if need-peers
                (window-peer-info perm okeys)
                (values nil nil nil))
          (multiple-value-bind (gstart gend)
              (if (eq fkind :groups)
                  (window-group-bounds pstart pend dense)
                  (values nil nil))
            (multiple-value-bind (num-lo num-hi)
                (if range-off-p
                    (window-range-numeric-slice perm okeys)
                    (values 0 -1))
              (let ((n (length perm)))
                (cond
                  ((eq kind :row-number)
                   (do ((p 0 (1+ p)))
                       ((>= p n))
                     (setf (aref out (aref perm p)) (1+ p))))
                  (whole-part-agg-p
                   (let ((val (window-aggregate-over-frame
                               node perm 0 (1- n) 0 0 (1- n) nil argvecs filtvec)))
                     (do ((p 0 (1+ p)))
                         ((>= p n))
                       (setf (aref out (aref perm p)) val))))
                  ((or running-rows-agg-p running-range-agg-p)
                   (window-running-agg-partition
                    node agg-name (func-expr-star node) perm pstart pend
                    running-range-agg-p argvecs filtvec out))
                  (t
                   (do ((p 0 (1+ p)))
                       ((>= p n))
                     (setf (aref out (aref perm p))
                           (window-value-at node kind p n perm pstart pend dense
                                            gstart gend okeys desc-p num-lo num-hi
                                            ekind fkind skind soff eoff
                                            (and order-items t) fexcl
                                            argvecs filtvec offvec ecv)))))))))))
    out))

(defun compute-window-columns (nodes row-ecs db params &optional groups)
  "Evaluate every window call in NODES over ROW-ECS.
Returns a list of (NODE . VALS-VECTOR) pairs (zero per-row hash-table allocations);
NIL when NODES is empty."
  (when nodes
    (let ((ecv (coerce row-ecs 'vector))
          (cols nil))
      (dolist (node nodes (nreverse cols))
        (push (cons node (compute-one-window node ecv db params groups)) cols)))))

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
reusing a single EQ hash table across all rows instead of allocating one per row.
When CPROJ (a vector of compiled projection expressions) is supplied, evaluates
from CPROJ instead of raw PROJ AST nodes.  When TRACK-ROW-IDX is true, returns
a second value mapping each emitted OROW (by EQ) to its row index in WIN-COLS."
  (if (null win-cols)
      (values (project-records ecs proj ncols) nil)
      (let ((win-ht (make-hash-table :test 'eq))
            (row-idx-ht (when track-row-idx (make-hash-table :test 'eq)))
            (recs nil)
            (ri 0))
        (if cproj
            (dolist (ec ecs (values (nreverse recs) row-idx-ht))
              (dolist (pair win-cols)
                (setf (gethash (car pair) win-ht) (aref (cdr pair) ri)))
              (setf (ectx-win ec) win-ht)
              (let ((vals (make-array ncols)))
                (do ((i 0 (1+ i)))
                    ((>= i ncols))
                  (setf (aref vals i) (eval-expr (aref cproj i) ec)))
                (let ((rec (make-orow :values vals :base-frame (ectx-frame ec)
                                      :agg (ectx-agg ec))))
                  (when row-idx-ht (setf (gethash rec row-idx-ht) ri))
                  (push rec recs)))
              (setf (ectx-win ec) nil)
              (incf ri))
            (dolist (ec ecs (values (nreverse recs) row-idx-ht))
              (dolist (pair win-cols)
                (setf (gethash (car pair) win-ht) (aref (cdr pair) ri)))
              (setf (ectx-win ec) win-ht)
              (let ((vals (make-array ncols))
                    (i 0))
                (dolist (p proj)
                  (setf (aref vals i) (eval-expr (car p) ec))
                  (incf i))
                (let ((rec (make-orow :values vals :base-frame (ectx-frame ec)
                                      :agg (ectx-agg ec))))
                  (when row-idx-ht (setf (gethash rec row-idx-ht) ri))
                  (push rec recs)))
              (setf (ectx-win ec) nil)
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
                                  (aref knulls oi-idx) (order-item-nulls oi))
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

