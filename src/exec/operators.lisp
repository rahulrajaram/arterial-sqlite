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
(defstruct ectx frame outers db params agg)
(defstruct rsource groups rows)
(defstruct colref-node gi ci)          ; (group index, column index) inside a frame
(defstruct gbucket rep rows)
(defstruct orow values base-frame agg)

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

(defun frame-lookup (frame table name)
  "Return (GROUP . INDEX) for TABLE.NAME in FRAME, or NIL."
  (let ((matches nil))
    (dolist (g (rowframe-groups frame))
      (when (or (null table)
                (and (colgroup-alias g) (string= (colgroup-alias g) table)))
        (let ((i (group-find-name g name)))
          (when i (push (cons g i) matches)))))
    (cond ((null matches) nil)
          ((null (cdr matches))
           (car matches))
          ((null table)
           (error 'sql-runtime-error :code "42702"
                  :message (format nil "ambiguous column name: ~A" name)))
          (t (car matches)))))

(defun resolve-column (ec table name)
  "Resolve TABLE.NAME (TABLE may be NIL) to (values VALUES-VECTOR INDEX)."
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
  "True when E is an aggregate function call node (not a scalar MIN/MAX)."
  (and (func-expr-p e)
       (let ((nm (func-expr-name e))
             (nargs (length (func-expr-args e))))
         (cond ((string= nm "count") (or (func-expr-star e) (= nargs 1)))
               ((member nm '("sum" "avg" "total" "group_concat") :test #'string=)
                (= nargs 1))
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

(defun compute-aggregate (node rows groups db params outers)
  "Evaluate aggregate call NODE over the group's ROWS."
  (let ((nm (func-expr-name node))
        (distinct (func-expr-distinct node))
        (star (func-expr-star node)))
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
      ((or (string= nm "sum") (string= nm "avg") (string= nm "total")
           (string= nm "group_concat"))
       (let ((arg (first (func-expr-args node)))
             (total +sql-null+)
             (cnt 0)
             (texts nil)
             (seen (make-hash-table :test 'equal)))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (let ((k (sql-value-key v)))
                 (when (or (not distinct) (not (nth-value 1 (gethash k seen))))
                   (when distinct (setf (gethash k seen) t))
                   (if (string= nm "group_concat")
                       (push (sql-to-text v) texts)
                       (setq total (if (sql-null-p total)
                                       v
                                       (sql-arith :add total v))))
                   (incf cnt))))))
         (cond ((string= nm "group_concat")
                (if (= cnt 0) +sql-null+ (apply-join (nreverse texts))))
               ((string= nm "total") (if (= cnt 0) 0.0d0 (sql-to-float total)))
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
;;;; Scalar functions
;;;; ---------------------------------------------------------------------------

(defun scalar-func (name args)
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
    (t (error 'sql-runtime-error :code "42883"
              :message (format nil "no such function: ~A" name)))))

;;;; ---------------------------------------------------------------------------
;;;; Expression evaluation
;;;; ---------------------------------------------------------------------------

(defun eval-expr (e ec)
  (cond
    ((lit-expr-p e)
     (let ((v (lit-expr-value e))) (if (eq v :null) +sql-null+ v)))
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
                  ((member op '(:eq :ne :lt :le :gt :ge)) (sql-compare-op op l r))
                  (t (error 'sql-runtime-error
                            :message (format nil "unknown operator ~S" op)))))))))
    ((func-expr-p e) (eval-func e ec))
    ((case-expr-p e) (eval-case e ec))
    ((cast-expr-p e) (sql-cast (eval-expr (cast-expr-arg e) ec) (cast-expr-type e)))
    ((between-expr-p e)
     (let* ((v (eval-expr (between-expr-arg e) ec))
            (lo (eval-expr (between-expr-low e) ec))
            (hi (eval-expr (between-expr-high e) ec))
            (r (sql-and (sql-compare-op :ge v lo) (sql-compare-op :le v hi))))
       (if (between-expr-not-p e) (sql-not r) r)))
    ((in-expr-p e) (eval-in e ec))
    ((like-expr-p e)
     (let* ((v (eval-expr (like-expr-arg e) ec))
            (p (eval-expr (like-expr-pattern e) ec))
            (esc (if (like-expr-escape e) (eval-expr (like-expr-escape e) ec) nil))
            (r (sql-like v p esc)))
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
        (scalar-func (func-expr-name e) (nreverse args)))))

(defun eval-case (e ec)
  (let ((operand (case-expr-operand e)))
    (if operand
        (let ((ov (eval-expr operand ec)))
          (dolist (w (case-expr-whens e))
            (let ((tv (eval-expr (car w) ec)))
              (when (and (not (sql-null-p ov))
                         (not (sql-null-p tv))
                         (= 0 (sql-value-compare ov tv)))
                (return-from eval-case (eval-expr (cdr w) ec)))))
          (if (case-expr-else e) (eval-expr (case-expr-else e) ec) +sql-null+))
        (progn
          (dolist (w (case-expr-whens e))
            (let ((tv (eval-expr (car w) ec)))
              (when (sql-truthy-p tv)
                (return-from eval-case (eval-expr (cdr w) ec)))))
          (if (case-expr-else e) (eval-expr (case-expr-else e) ec) +sql-null+)))))

(defun eval-in (e ec)
  (let ((v (eval-expr (in-expr-arg e) ec))
        (notp (in-expr-not-p e))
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
                          (= 0 (sql-value-compare v rv)))
                     (setq found t))))))
        (let ((items (in-expr-items e)))
          (when (null items) (setq empty t))
          (dolist (it items)
            (let ((rv (eval-expr it ec)))
              (cond ((sql-null-p rv) (setq has-null t))
                    ((and (not (sql-null-p v))
                          (= 0 (sql-value-compare v rv)))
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

(defun build-from (ref db params outers)
  (cond
    ((table-ref-p ref)
     (let* ((name (table-ref-name ref))
            (tbl (require-table db name))
            (alias (or (table-ref-alias ref) name))
            (names (list-to-vec (table-col-names tbl))))
       (make-rsource :groups (list (cons alias names))
                     :rows (copy-list (asql-table-rows tbl)))))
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
            (groups (append (rsource-groups l) (rsource-groups r)))
            (lrows (rsource-rows l))
            (rrows (rsource-rows r))
            (on (join-ref-on ref))
            (acc nil))
       (cond
         ((eq jtype :cross)
          (dolist (lr lrows)
            (dolist (rr rrows)
              (push (concat-rows lr rr) acc))))
         (t
          (let ((null-right (make-null-vector (rsource-width r))))
            (dolist (lr lrows)
              (let ((matched nil))
                (dolist (rr rrows)
                  (let ((combined (concat-rows lr rr)))
                    (when (or (null on)
                              (sql-truthy-p
                               (eval-expr on (make-ectx :frame (row->frame groups combined)
                                                        :outers outers :db db :params params))))
                      (setq matched t)
                      (push combined acc))))
                (when (and (eq jtype :left) (not matched))
                  (push (concat-rows lr null-right) acc)))))))
       (make-rsource :groups groups :rows (nreverse acc))))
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

(defun expand-projection (items groups)
  "Expand `*` / `t.*` items.  Returns an alist of (EXPR . OUTPUT-NAME)."
  (let ((out nil))
    (dolist (it items (nreverse out))
      (let ((e (select-item-expr it)))
        (if (star-expr-p e)
            (let ((tbl (star-expr-table e))
                  (gidx 0))
              (dolist (g groups)
                (when (or (null tbl) (and (car g) (string= (car g) tbl)))
                  (let* ((names (cdr g))
                         (n (length names)))
                    (dotimes (i n)
                      (push (cons (make-colref-node :gi gidx :ci i) (aref names i)) out))))
                (incf gidx)))
            (push (cons e (select-item-outname it)) out))))))

;;;; ---------------------------------------------------------------------------
;;;; ORDER BY / DISTINCT / LIMIT
;;;; ---------------------------------------------------------------------------

(defun order-nulls-effective (dir nulls)
  (or nulls (if (eq dir :desc) :last :first)))

(defun order-compare-values (a b dir nulls)
  (let ((an (sql-null-p a))
        (bn (sql-null-p b)))
    (cond ((and an bn) 0)
          (an (if (eq (order-nulls-effective dir nulls) :first) -1 1))
          (bn (if (eq (order-nulls-effective dir nulls) :first) 1 -1))
          (t (let ((c (sql-value-compare a b)))
               (if (eq dir :desc) (- c) c))))))

(defun compare-key-lists (ka kb order-items)
  (do ((ia ka (cdr ia))
       (ib kb (cdr ib))
       (oi order-items (cdr oi)))
      ((or (null oi) (null ia)) 0)
    (let ((c (order-compare-values (car ia) (car ib)
                                   (order-item-dir (car oi))
                                   (order-item-nulls (car oi)))))
      (unless (= c 0) (return-from compare-key-lists c)))))

(defun order-keys-for (rec outnames groups order-items db params outers)
  ;; Output column names take precedence over base-table columns, so the
  ;; projection group forms the innermost frame and the base frame an outer.
  (let* ((outgroup (make-colgroup :alias nil :names outnames :values (orow-values rec)))
         (baseframe (orow-base-frame rec))
         (frame (make-rowframe :groups (list outgroup)))
         (ec (make-ectx :frame frame
                        :outers (cons baseframe outers)
                        :db db :params params
                        :agg (orow-agg rec))))
    (mapcar (lambda (oi) (eval-expr (order-item-expr oi) ec)) order-items)))

(defun sort-records (records outnames groups order-items db params outers)
  (let ((pairs nil))
    (dolist (r records)
      (push (cons r (order-keys-for r outnames groups order-items db params outers)) pairs))
    (setq pairs (stable-sort (nreverse pairs)
                             (lambda (x y)
                               (< (compare-key-lists (cdr x) (cdr y) order-items) 0))))
    (let ((out nil))
      (dolist (p pairs (nreverse out))
        (push (car p) out)))))

;;;; ---------------------------------------------------------------------------
;;;; SELECT execution
;;;; ---------------------------------------------------------------------------

(defun exec-select (stmt db params outer-ectx)
  "Execute a SELECT statement.  Returns (values COLUMN-NAMES ROWS)."
  (let* ((outers (if outer-ectx
                     (cons (ectx-frame outer-ectx) (ectx-outers outer-ectx))
                     nil))
         (from (stmt-select-from stmt))
         (rs (if from
                 (build-from from db params outers)
                 (make-rsource :groups nil :rows (list (make-array 0)))))
         (groups (rsource-groups rs))
         (width (rsource-width rs))
         (rows (rsource-rows rs))
         (proj (expand-projection (stmt-select-columns stmt) groups))
         (outnames (coerce (mapcar #'cdr proj) 'vector))
         (ncols (length proj))
         (where (stmt-select-where stmt))
         (having (stmt-select-having stmt))
         (group-by (stmt-select-group-by stmt))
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
    ;; ---- grouping / aggregation + projection --------------------------------
    (if is-agg
        (let ((buckets nil))
          (if group-by
              (let ((tbl (make-hash-table :test 'equal))
                    (all nil))
                (dolist (r rows)
                  (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                        :db db :params params))
                         (key (mapcar (lambda (e) (sql-value-key (eval-expr e ec))) group-by)))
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
              (when (or (null having) (sql-truthy-p (eval-expr having ec)))
                (let ((vals (make-array ncols))
                      (i 0))
                  (dolist (p proj)
                    (setf (aref vals i) (eval-expr (car p) ec))
                    (incf i))
                  (push (make-orow :values vals :base-frame frame :agg amap) records))))))
        (dolist (r rows)
          (let* ((frame (row->frame groups r))
                 (ec (make-ectx :frame frame :outers outers :db db :params params))
                 (vals (make-array ncols))
                 (i 0))
            (dolist (p proj)
              (setf (aref vals i) (eval-expr (car p) ec))
              (incf i))
            (push (make-orow :values vals :base-frame frame :agg nil) records))))
    (setq records (nreverse records))
    ;; ---- DISTINCT ----------------------------------------------------------
    (when (stmt-select-distinct stmt)
      (let ((seen (make-hash-table :test 'equal))
            (acc nil))
        (dolist (rec records)
          (let ((key (vec-map-to-list #'sql-value-key (orow-values rec))))
            (unless (nth-value 1 (gethash key seen))
              (setf (gethash key seen) t)
              (push rec acc))))
        (setq records (nreverse acc))))
    ;; ---- ORDER BY ----------------------------------------------------------
    (when (stmt-select-order-by stmt)
      (setq records (sort-records records outnames groups
                                  (stmt-select-order-by stmt) db params outers)))
    ;; ---- LIMIT / OFFSET ----------------------------------------------------
    (let ((limit (stmt-select-limit stmt))
          (offset (stmt-select-offset stmt)))
      (when (or limit offset)
        (let* ((empty-ec (make-ectx :frame (make-rowframe :groups nil) :outers outers
                                    :db db :params params))
               (lv (if limit (eval-expr limit empty-ec) +sql-null+))
               (ov (if offset (eval-expr offset empty-ec) +sql-null+))
               (off (if (sql-null-p ov) 0 (max 0 (sql-to-integer ov))))
               (lim (if (sql-null-p lv) nil (max 0 (sql-to-integer lv)))))
          (when (> off 0)
            (if (>= off (length records))
                (setq records nil)
                (setq records (nthcdr off records))))
          (when (and lim (< lim (length records)))
            (setq records (subseq records 0 lim))))))
    (values outnames (mapcar #'orow-values records))))
