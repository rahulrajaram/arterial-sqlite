(in-package #:asql.plan)
;;; Rule-based optimizer (M1/M2)
;;;
;;; Rules applied bottom-up:
;;;   1. constant folding of expressions (3-valued-logic safe)
;;;   2. merging of adjacent filters
;;;   3. predicate pushdown into inner/cross joins (qualified refs only)
;;;   4. sargable-column annotation on base scans (index selection hint)

;;;; ---------------------------------------------------------------------------
;;;; Constant folding
;;;; ---------------------------------------------------------------------------

(defun lit-value-p (e v)
  (and (lit-expr-p e) (equalp (lit-expr-value e) v)))

(defun lit-null-p (e) (lit-value-p e :null))

(defun lit-number-p (e)
  (and (lit-expr-p e) (numberp (lit-expr-value e))))

(defun lit-truthy-p (e)
  (and (lit-expr-p e)
       (let ((v (lit-expr-value e)))
         (and (numberp v) (/= v 0)))))

(defun lit-falsey-p (e)
  (and (lit-expr-p e)
       (let ((v (lit-expr-value e)))
         (and (numberp v) (= v 0)))))

(defun fold-compare (op a b)
  "Fold a comparison of two non-NULL numeric/string literals into 0/1."
  (flet ((cmp (x y) (cond ((< x y) -1) ((> x y) 1) (t 0))))
    (let ((c (cond ((and (numberp a) (numberp b)) (cmp a b))
                   ((and (stringp a) (stringp b)) (cmp a b))
                   (t nil))))
      (when c
        (case op
          (:eq (if (= c 0) 1 0))
          (:ne (if (= c 0) 0 1))
          (:lt (if (< c 0) 1 0))
          (:le (if (<= c 0) 1 0))
          (:gt (if (> c 0) 1 0))
          (:ge (if (>= c 0) 1 0))
          (otherwise nil))))))

(defun fold-arith (op a b)
  (cond
    ((or (eq a :null) (eq b :null)) :null)
    ((and (numberp a) (numberp b))
     (let ((both-int (and (integerp a) (integerp b))))
       (case op
         (:add (if both-int (+ a b) (+ (float a 1.0d0) (float b 1.0d0))))
         (:sub (if both-int (- a b) (- (float a 1.0d0) (float b 1.0d0))))
         (:mul (if both-int (* a b) (* (float a 1.0d0) (float b 1.0d0))))
         (:div (if (or (zerop b) (and both-int (not (zerop (mod a b)))))
                   :no-fold
                   (if both-int (truncate a b) (/ (float a 1.0d0) (float b 1.0d0)))))
         (:mod (if (or (zerop b) (not both-int))
                   :no-fold
                   (rem a b)))
         (otherwise :no-fold))))
    (t :no-fold)))

(defun fold-expr (e)
  "Return E with constant sub-expressions folded."
  (cond
    ((binary-expr-p e)
     (let ((op (binary-expr-op e))
           (l (fold-expr (binary-expr-left e)))
           (r (fold-expr (binary-expr-right e))))
       (cond
         ;; three-valued logic shortcuts
         ((eq op :and)
          (cond ((lit-falsey-p l) l)
                ((lit-falsey-p r) r)
                ((lit-truthy-p l) r)
                ((lit-truthy-p r) l)
                ((and (lit-null-p l) (lit-null-p r)) l)
                (t (make-binary-expr :op :and :left l :right r))))
         ((eq op :or)
          (cond ((lit-truthy-p l) l)
                ((lit-truthy-p r) r)
                ((lit-falsey-p l) r)
                ((lit-falsey-p r) l)
                ((and (lit-null-p l) (lit-null-p r)) l)
                (t (make-binary-expr :op :or :left l :right r))))
         ((eq op :concat)
          (if (and (lit-expr-p l) (lit-expr-p r)
                   (stringp (lit-expr-value l)) (stringp (lit-expr-value r)))
              (make-lit-expr
               :value (concatenate 'string (lit-expr-value l) (lit-expr-value r)))
              (make-binary-expr :op :concat :left l :right r)))
         ((member op '(:eq :ne :lt :le :gt :ge) :test #'eq)
          (cond
            ((or (lit-null-p l) (lit-null-p r))
             (make-lit-expr :value :null))
            ((and (lit-expr-p l) (lit-expr-p r))
             (let ((v (fold-compare op (lit-expr-value l) (lit-expr-value r))))
               (if v (make-lit-expr :value v)
                   (make-binary-expr :op op :left l :right r))))
            (t (make-binary-expr :op op :left l :right r))))
         (t
          (if (and (lit-expr-p l) (lit-expr-p r))
              (let ((v (fold-arith op (lit-expr-value l) (lit-expr-value r))))
                (if (eq v :no-fold)
                    (make-binary-expr :op op :left l :right r)
                    (make-lit-expr :value v)))
              (make-binary-expr :op op :left l :right r))))))
    ((unary-expr-p e)
     (let ((op (unary-expr-op e))
           (a (fold-expr (unary-expr-arg e))))
       (cond
         ((eq op :not)
          (cond ((lit-null-p a) a)
                ((lit-truthy-p a) (make-lit-expr :value 0))
                ((lit-falsey-p a) (make-lit-expr :value 1))
                (t (make-unary-expr :op :not :arg a))))
         ((eq op :neg)
          (if (lit-number-p a)
              (make-lit-expr :value (- (lit-expr-value a)))
              (make-unary-expr :op :neg :arg a)))
         ((eq op :plus) a)
         (t (make-unary-expr :op op :arg a)))))
    ((func-expr-p e)
     (let* ((args (mapcar #'fold-expr (func-expr-args e)))
            (name (string-downcase (func-expr-name e)))
            (n (make-func-expr :name (func-expr-name e) :args args
                               :distinct (func-expr-distinct e)
                               :star (func-expr-star e)
                                :filter (let ((f (func-expr-filter e)))
                                          (and f (fold-expr f)))
                                ;; the OVER (...) specification is carried over
                                ;; untouched: a window call must never be folded
                                ;; away or lose its window-ness
                                :over (func-expr-over e))))
       (cond
         ((and (string= name "coalesce") args (every #'lit-expr-p args))
          (let ((hit (find-if-not #'lit-null-p args)))
            (if hit hit (make-lit-expr :value :null))))
         ((and (string= name "abs") (= (length args) 1) (lit-number-p (first args)))
          (make-lit-expr :value (abs (lit-expr-value (first args)))))
         (t n))))
    ((case-expr-p e)
     (make-case-expr
      :operand (let ((o (case-expr-operand e))) (if o (fold-expr o) nil))
      :whens (mapcar (lambda (p) (cons (fold-expr (car p)) (fold-expr (cdr p))))
                     (case-expr-whens e))
      :else (let ((o (case-expr-else e))) (if o (fold-expr o) nil))))
    ((cast-expr-p e)
     (make-cast-expr :arg (fold-expr (cast-expr-arg e)) :type (cast-expr-type e)))
    ((between-expr-p e)
     (make-between-expr :arg (fold-expr (between-expr-arg e))
                        :low (fold-expr (between-expr-low e))
                        :high (fold-expr (between-expr-high e))
                        :not-p (between-expr-not-p e)))
    ((in-expr-p e)
     (make-in-expr :arg (fold-expr (in-expr-arg e))
                   :items (mapcar #'fold-expr (in-expr-items e))
                   :query (in-expr-query e)
                   :not-p (in-expr-not-p e)))
    ((like-expr-p e)
     (make-like-expr :arg (fold-expr (like-expr-arg e))
                     :pattern (fold-expr (like-expr-pattern e))
                     :escape (let ((x (like-expr-escape e))) (if x (fold-expr x) nil))
                     :not-p (like-expr-not-p e)
                     :glob-p (like-expr-glob-p e)
                     :ilike-p (like-expr-ilike-p e)))
    ((is-null-expr-p e)
     (let ((a (fold-expr (is-null-expr-arg e))))
       (if (lit-expr-p a)
           (let ((is-null (lit-null-p a)))
             (make-lit-expr :value (if (is-null-expr-not-p e)
                                       (if is-null 0 1)
                                       (if is-null 1 0))))
           (make-is-null-expr :arg a :not-p (is-null-expr-not-p e)))))
    ((is-distinct-expr-p e)
     (make-is-distinct-expr :left (fold-expr (is-distinct-expr-left e))
                            :right (fold-expr (is-distinct-expr-right e))
                            :not-p (is-distinct-expr-not-p e)))
    (t e)))

(defun fold-tree (x)
  "Fold every expression reachable from X (lists and item structs included)."
  (cond
    ((expr-node-p x) (fold-expr x))
    ((consp x) (cons (fold-tree (car x)) (fold-tree (cdr x))))
    ((select-item-p x)
     (make-select-item :expr (fold-expr (select-item-expr x))
                       :alias (select-item-alias x)))
    ((order-item-p x)
     (make-order-item :expr (fold-expr (order-item-expr x))
                      :dir (order-item-dir x)
                      :nulls (order-item-nulls x)))
    (t x)))

(defun fold-node-info (node)
  "Fold every expression stored in NODE's info plist."
  (let ((rest (plan-node-info node))
        (pairs nil)
        (out nil))
    (loop while (consp rest)
          do (let ((k (pop rest))
                   (v (if (consp rest) (pop rest) nil)))
               (push (cons k (fold-tree v)) pairs)))
    (dolist (p pairs) (setq out (list* (car p) (cdr p) out)))
    (setf (plan-node-info node) out)
    node))

;;;; ---------------------------------------------------------------------------
;;;; Predicate analysis
;;;; ---------------------------------------------------------------------------

(defun plan-table-set (node)
  "Qualifiers (aliases) provided by all base scans in NODE's subtree."
  (let ((acc nil))
    (labels ((walk (n)
               (case (plan-kind n)
                 (:scan (pushnew (or (plan-node-alias n) (plan-node-name n))
                                 acc :test #'string=))
                 (:alias (pushnew (plan-node-name n) acc :test #'string=))
                 (t (dolist (c (plan-children n)) (walk c))))))
      (walk node))
    acc))

(defun pushable-tables (e)
  "If E can safely be pushed to one side of a join, return the list of
   table qualifiers it references (every column reference must be qualified
   and E must not contain a subquery).  Otherwise return NIL."
  (let ((tables nil)
        (ok t))
    (labels ((walk (x)
               (cond
                 ((col-expr-p x)
                  (if (col-expr-table x)
                      (pushnew (col-expr-table x) tables :test #'string=)
                      (setq ok nil)))
                 ((or (subquery-expr-p x) (exists-expr-p x)) (setq ok nil))
                 ((in-expr-p x)
                  (when (in-expr-query x) (setq ok nil))
                  (walk (in-expr-arg x))
                  (dolist (i (in-expr-items x)) (walk i)))
                 (t (dolist (c (expr-subexprs x)) (walk c))))))
      (walk e))
    (and ok tables (nreverse tables))))

(defun add-filter (node pred)
  (if (eq (plan-kind node) :filter)
      (pnode :filter
             :inputs (plan-node-inputs node)
             :info (list :pred (fold-expr (make-and-expr (plan-info node :pred) pred))))
      (pnode :filter :inputs (list node) :info (list :pred (fold-expr pred)))))

;;;; ---------------------------------------------------------------------------
;;;; Rules
;;;; ---------------------------------------------------------------------------

(defun sargable-columns (pred)
  "Column names used in simple COL = LITERAL conjuncts of PRED."
  (let ((cols nil))
    (dolist (c (conjuncts pred))
      (when (and (binary-expr-p c)
                 (eq (binary-expr-op c) :eq)
                 (col-expr-p (binary-expr-left c))
                 (lit-expr-p (binary-expr-right c)))
        (pushnew (col-expr-name (binary-expr-left c)) cols :test #'string=)))
    (nreverse cols)))

(defun pushdown-filter (pred join)
  "Push the conjuncts of PRED that belong to one join input below the join.
Only inner and cross joins are transparent to a filter: moving a predicate
below a LEFT / RIGHT / FULL outer join would change which NULL-padded rows
survive, so those keep the predicate above the join (SQLite does the same)."
  (let ((jtype (plan-info join :join-type :inner))
        (left (first (plan-node-inputs join)))
        (right (second (plan-node-inputs join))))
    (if (not (member jtype '(:inner :cross)))
        ;; outer joins: keep the predicate above the join
        (pnode :filter :inputs (list join) :info (list :pred pred))
        (let ((lt (plan-table-set left))
              (rt (plan-table-set right))
              (keep nil))
          (dolist (c (conjuncts pred))
            (let ((tt (pushable-tables c)))
              (cond
                ((and tt
                      (every (lambda (x) (member x lt :test #'string=)) tt)
                      (not (some (lambda (x) (member x rt :test #'string=)) tt)))
                 (setq left (add-filter left c)))
                ((and tt
                      (every (lambda (x) (member x rt :test #'string=)) tt)
                      (not (some (lambda (x) (member x lt :test #'string=)) tt)))
                 (setq right (add-filter right c)))
                (t (push c keep)))))
          (let ((newjoin (pnode :join
                                :name (plan-node-name join)
                                :alias (plan-node-alias join)
                                :inputs (list left right)
                                :info (copy-list (plan-node-info join)))))
            (setq keep (nreverse keep))
            (if (null keep)
                newjoin
                (pnode :filter :inputs (list newjoin)
                       :info (list :pred (fold-expr (make-and-list keep))))))))))

(defun optimize-filter (node)
  (let* ((child (first (plan-node-inputs node)))
         (pred (fold-expr (plan-info node :pred))))
    (cond
      ((null child)
       (set-plan-info node :pred pred)
       node)
      ;; merge adjacent filters
      ((eq (plan-kind child) :filter)
       (set-plan-info node :pred (fold-expr (make-and-expr (plan-info child :pred) pred)))
       (setf (plan-node-inputs node) (plan-node-inputs child))
       node)
      ;; push predicates into a join
      ((eq (plan-kind child) :join) (pushdown-filter pred child))
      ;; annotate base scans with index-friendly columns
      ((eq (plan-kind child) :scan)
       (let ((cols (sargable-columns pred)))
         (when cols
           (set-plan-info child :sargable
                          (union cols (plan-info child :sargable) :test #'string=))))
       (set-plan-info node :pred pred)
       node)
      (t (set-plan-info node :pred pred) node))))

(defun optimize-node (node)
  "Apply the rewrite rules bottom-up to NODE."
  (setf (plan-node-inputs node)
        (mapcar #'optimize-node (plan-node-inputs node)))
  (fold-node-info node)
  (case (plan-kind node)
    (:filter (optimize-filter node))
    (:join (set-plan-info node :on (let ((on (plan-info node :on)))
                                     (if on (fold-expr on) nil)))
           node)
    (t node)))

(defun optimize-plan (plan)
  "Return an optimized copy of logical plan PLAN."
  (unless (plan-node-p plan)
    (setq plan (build-logical-plan plan)))
  (optimize-node plan))
