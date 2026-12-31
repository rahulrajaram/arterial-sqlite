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
    ((eq kind :percent-rank)
     (if (<= n 1) 0.0d0 (/ (float (aref pstart p) 1.0d0) (float (1- n) 1.0d0))))
    ((eq kind :cume-dist)
     (/ (float (1+ (aref pend p)) 1.0d0) (float n 1.0d0)))
    ((eq kind :ntile)
     (let ((rv (aref (first argvecs) (aref perm p))))
       (if (sql-null-p rv)
           (error 'sql-runtime-error :code "22023"
                  :message "argument of ntile() must be a positive integer")
           (let ((k (if (integerp rv) rv
                        (if (and (floatp rv) (finite-double-p rv) (= rv (float (truncate rv) 1.0d0)))
                            (truncate rv)
                            0))))
             (unless (> k 0)
               (error 'sql-runtime-error :code "22023"
                      :message "argument of ntile() must be a positive integer"))
             (multiple-value-bind (q r) (floor n k)
               (let ((big (* r (1+ q))))
                 (1+ (if (< p big)
                         (floor p (1+ q))
                         (+ r (floor (- p big) q))))))))))
    ((or (eq kind :first-value) (eq kind :last-value) (eq kind :nth-value))
     (multiple-value-bind (s e)
         (window-frame-bounds p n pstart pend fkind skind ekind soff eoff has-order)
       (cond
         ((> s e) +sql-null+)
         ((eq kind :first-value) (aref (first argvecs) (aref perm s)))
         ((eq kind :last-value) (aref (first argvecs) (aref perm e)))
         (t
          (let ((nv (aref (second argvecs) (aref perm p))))
            (if (sql-null-p nv)
                +sql-null+
                (let ((k (if (integerp nv) nv
                             (if (and (floatp nv) (finite-double-p nv)
                                      (= nv (float (truncate nv) 1.0d0)))
                                 (truncate nv)
                                 0))))
                  (unless (> k 0)
                    (error 'sql-runtime-error :code "22023"
                           :message "second argument to nth_value() must be a positive integer"))
                  (let ((pos (+ s (1- k))))
                    (if (<= pos e)
                        (aref (first argvecs) (aref perm pos))
                        +sql-null+)))))))))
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

