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
      (unless (= (length (window-spec-order-by spec)) 1)
        (error 'sql-runtime-error :code "42803"
               :message "RANGE with offset PRECEDING/FOLLOWING requires one ORDER BY expression"))
      (when (or (and (eq skind :following) (eq ekind :current-row))
                (and (eq skind :current-row) (eq ekind :preceding))
                (and (eq skind :following) (eq ekind :preceding)))
        (error 'sql-runtime-error :code "42803"
               :message "unsupported frame specification")))
    (when (eq kind :groups)
      (when (or (and (eq skind :following) (eq ekind :current-row))
                (and (eq skind :current-row) (eq ekind :preceding))
                (and (eq skind :following) (eq ekind :preceding)))
        (error 'sql-runtime-error :code "42803"
               :message "unsupported frame specification")))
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
                 (let ((n (sql-to-number v)))
                   (cond
                     ((integerp n)
                      (cond
                        ((sql-null-p total)
                         (setq total n))
                        ((and (not overflow) (not approx) (integerp total))
                         (let ((s (+ total n)))
                           (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                               (setq total s)
                               (setq overflow t
                                     total (float s 1.0d0)))))
                        (t
                         (setq total (+ (sql-to-float total) (float n 1.0d0))))))
                     (t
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
      ((string= nm "total") (if (= cnt 0) 0.0d0 (sql-to-float total)))
      ((string= nm "avg")
       (if (= cnt 0) +sql-null+ (/ (sql-to-float total) (float cnt 1.0d0))))
      (t
       (when (and overflow (not approx))
         (error 'sql-runtime-error :code "22003"
                :message "integer overflow"))
       total))))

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

(defun compute-one-window (node ecv db params)
  "The per-row values of window call NODE, as a vector indexed by row index."
  (let* ((kind (window-validate-node node))
         (spec (func-expr-over node))
         (partition (window-spec-partition spec))
         (order-items (window-spec-order-by spec))
         (fkind (window-spec-frame-kind spec))
         (fexcl (window-spec-frame-exclude spec))
         (sb (window-spec-start spec))
         (eb (window-spec-end spec))
         (skind (and sb (window-bound-kind sb)))
         (ekind (and eb (window-bound-kind eb)))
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
                  (let ((v (make-array nrows)))
                    (dotimes (i nrows)
                      (setf (aref v i)
                            (window-order-keys (aref ecv i) order-items)))
                    v)))
         (argkind (member kind '(:agg :lag :lead :first-value :last-value :nth-value :ntile)))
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
          (multiple-value-bind (gstart gend)
              (if (eq fkind :groups)
                  (window-group-bounds pstart pend dense)
                  (values nil nil))
            (multiple-value-bind (num-lo num-hi)
                (if range-off-p
                    (window-range-numeric-slice perm okeys)
                    (values 0 -1))
              (let ((n (length perm)))
                (do ((p 0 (1+ p)))
                    ((>= p n))
                  (setf (aref out (aref perm p))
                        (window-value-at node kind p n perm pstart pend dense
                                         gstart gend okeys desc-p num-lo num-hi
                                         ekind fkind skind soff eoff
                                         (and order-items t) fexcl
                                         argvecs filtvec offvec ecv)))))))))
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

