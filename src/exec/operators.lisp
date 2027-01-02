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
(defstruct cmp-node op left right coll laff raff) ; comparison with pre-resolved collation and affinity
(defstruct between-node arg low high not-p coll a-lo lo-a a-hi hi-a) ; BETWEEN with pre-resolved collation and affinity
(defstruct in-const-node arg not-p coll laff ht has-null empty) ; IN (const list) with prebuilt hash set
(defstruct case-node operand operand-aff whens else) ; compiled CASE (whens: list of (cond/val then) or (val then laff raff coll))
(defstruct gbucket rep rows)
(defstruct orow values base-frame agg)

;;;; ---------------------------------------------------------------------------
;;;; Pure IEEE-754 float -> decimal parts cache (PG dialect SUM/AVG/TOTAL)
;;;; ---------------------------------------------------------------------------

(defvar *pg-decimal-parts-cache* (make-hash-table :test 'eql :size 2048)
  "Bounded pure-function cache mapping finite double-floats to (mantissa . scale)
pairs matching PG-FLOAT-DECIMAL-PARTS.  Capped at 16384 entries.")

(defparameter *pg-fast-pow10-table*
  (let ((arr (make-array 31)))
    (setf (aref arr 0) 1)
    (loop for i from 1 to 30 do (setf (aref arr i) (* (aref arr (1- i)) 10)))
    arr)
  "Exact powers of 10 from 10^0 through 10^30 for fast decimal scaling.")

(defun %pg-pow10 (k)
  (if (<= k 30) (svref *pg-fast-pow10-table* k) (expt 10 k)))

(defun %pg-float-decimal-parts-fast (x)
  "Fast pure-integer shortest-decimal conversion for finite non-zero float X,
returning (VALUES mantissa scale) matching PG-FLOAT-DECIMAL-PARTS without string
formatting or parsing."
  (unless (typep x 'double-float)
    (return-from %pg-float-decimal-parts-fast (pg-float-decimal-parts x)))
  (multiple-value-bind (sig exp sgn) (integer-decode-float x)
    (when (zerop sig)
      (return-from %pg-float-decimal-parts-fast (values 0 0)))
    ;; Fast path for exact integers in (-2^53, 2^53): zero fractional bits.
    (when (and (<= -52 exp 0)
               (zerop (logand sig (1- (ash 1 (- exp))))))
      (let ((iv (ash sig exp)))
        (return-from %pg-float-decimal-parts-fast
          (values (if (< sgn 0) (- iv) iv) 0))))
    (let* ((unequal-margins (and (= sig #.(ash 1 52)) (> exp -1074)))
           (r (if (>= exp 0)
                  (ash sig (if unequal-margins (+ exp 2) (1+ exp)))
                  (ash sig (if unequal-margins 2 1))))
           (s (if (>= exp 0)
                  (if unequal-margins 4 2)
                  (ash 1 (- (if unequal-margins 2 1) exp))))
           (m+ (if (>= exp 0)
                   (ash 1 (if unequal-margins (1+ exp) exp))
                   (if unequal-margins 2 1)))
           (m- (if (>= exp 0) (ash 1 exp) 1))
           (even-p (evenp sig))
           (k 0))
      (let ((est (floor (* (- (+ (integer-length r) 1) (integer-length s)) 30103) 100000)))
        (cond
          ((> est 0)
           (setq s (* s (%pg-pow10 est))
                 k est))
          ((< est 0)
           (let ((p10 (%pg-pow10 (- est))))
             (setq r (* r p10)
                   m+ (* m+ p10)
                   m- (* m- p10)
                   k est)))))
      (loop while (if even-p (< (+ r m+) s) (<= (+ r m+) s)) do
        (setq r (* r 10)
              m+ (* m+ 10)
              m- (* m- 10)
              k (1- k)))
      (loop while (if even-p (>= (+ r m+) (* s 10)) (> (+ r m+) (* s 10))) do
        (setq s (* s 10)
              k (1+ k)))
      (let ((mant 0)
            (digits 0))
        (loop
          (multiple-value-bind (d rem) (truncate r s)
            (setq r rem)
            (let ((tc1 (if even-p (<= r m-) (< r m-)))
                  (tc2 (if even-p (>= (+ r m+) s) (> (+ r m+) s))))
              (cond
                ((and (not tc1) (not tc2))
                 (setq mant (+ (* mant 10) d))
                 (incf digits)
                 (setq r (* r 10)
                       m+ (* m+ 10)
                       m- (* m- 10)))
                ((and tc1 (not tc2))
                 (setq mant (+ (* mant 10) d))
                 (incf digits)
                 (return))
                ((and tc2 (not tc1))
                 (setq mant (+ (* mant 10) (1+ d)))
                 (incf digits)
                 (return))
                (t
                 (setq mant (+ (* mant 10) (if (< (* r 2) s) d (1+ d))))
                 (incf digits)
                 (return))))))
        (let ((pow10 (+ k (- digits) 1)))
          (when (< sgn 0) (setq mant (- mant)))
          (if (>= pow10 0)
              (values (* mant (%pg-pow10 pow10)) 0)
              (values mant (- pow10))))))))

(defun %pg-number-decimal-parts-fast (x)
  "Fast exact replacement for PG-NUMBER-DECIMAL-PARTS.
Handles integers and +/-0.0 without allocation; caches finite floats without
allocating (- x x) on cache hits."
  (cond
    ((integerp x) (values x 0))
    ((floatp x)
     (if (= x 0.0d0)
         (values 0 0)
         (multiple-value-bind (cached found) (gethash x *pg-decimal-parts-cache*)
           (if found
               (if (eq cached :nil)
                   (values nil nil)
                   (values (car cached) (cdr cached)))
               (if (and (= x x) (= (- x x) 0.0d0))
                   (multiple-value-bind (m s) (%pg-float-decimal-parts-fast x)
                     (when (< (hash-table-count *pg-decimal-parts-cache*) 16384)
                       (setf (gethash x *pg-decimal-parts-cache*)
                             (if m (cons m s) :nil)))
                     (values m s))
                   (values nil nil))))))
    (t (values nil nil))))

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

(defun %pg-resolve-tableoid (ec table)
  "Resolve PostgreSQL system column TABLEOID to (values (vector oid) 0), or NIL."
  (labels ((oid-for-group (g)
             (let ((alias (colgroup-alias g)))
               (when (and alias (> (length alias) 0))
                 (let ((db (ectx-db ec))
                       (lc (string-downcase alias)))
                   (cond
                     ((and db (fboundp 'pg-sorted-view-names)
                           (member lc (pg-sorted-view-names db) :test #'string-equal))
                      (pg-class-oid "v" lc))
                     (t (pg-class-oid "r" lc)))))))
           (find-in-frame (frame)
             (when frame
               (let ((groups (rowframe-groups frame)))
                 (if table
                     (dolist (g groups nil)
                       (when (and (colgroup-alias g)
                                  (string-equal (colgroup-alias g) table))
                         (return (oid-for-group g))))
                     (when (and groups (null (cdr groups)))
                       (oid-for-group (first groups))))))))
    (let ((oid (or (find-in-frame (ectx-frame ec))
                   (dolist (f (ectx-outers ec) nil)
                     (let ((o (find-in-frame f)))
                       (when o (return o)))))))
      (when oid
        (values (vector oid) 0)))))

(defun %pg-resolve-star-values (ec table)
  "Resolve PostgreSQL `TABLE.*' (or unqualified `*') to the colgroup VALUES vector."
  (let ((exc (ectx-excluded ec)))
    (when (and exc table (string-equal table "excluded"))
      (return-from %pg-resolve-star-values (colgroup-values exc))))
  (labels ((find-group (frame)
             (when frame
               (let ((groups (rowframe-groups frame)))
                 (if table
                     (dolist (g groups nil)
                       (when (and (colgroup-alias g)
                                  (string= (colgroup-alias g) table))
                         (return g)))
                     (first groups))))))
    (let ((g (or (find-group (ectx-frame ec))
                 (dolist (f (ectx-outers ec) nil)
                   (let ((h (find-group f)))
                     (when h (return h)))))))
      (if g
          (colgroup-values g)
          (error 'sql-runtime-error :code "42P01"
                 :message (format nil "missing FROM-clause entry for table \"~A\""
                                  (or table "")))))))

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
    (let ((th (and table (trigger-resolve-column table name))))
      (when th
        (return-from resolve-column (values (car th) (cdr th)))))
    (when (and (postgres-dialect-p) (string-equal name "tableoid"))
      (multiple-value-bind (vals idx) (%pg-resolve-tableoid ec table)
        (when vals
          (return-from resolve-column (values vals idx)))))
    (error 'sql-runtime-error :code "42703"
           :message (format nil "no such column: ~A"
                            (if table
                                (concatenate 'string table "." name)
                                name)))))

;;;; ---------------------------------------------------------------------------
;;;; Aggregates
;;;; ---------------------------------------------------------------------------

(defparameter *aggregate-names*
  '("count" "sum" "avg" "total" "min" "max" "group_concat"
    "bool_and" "every" "bool_or"
    "array_agg" "json_agg" "jsonb_agg" "json_object_agg" "jsonb_object_agg"
    "json_object_agg_unique" "jsonb_object_agg_unique"
    "geopoly_group_bbox"
    "string_agg" "json_group_array" "json_group_object"
    "jsonb_group_array" "jsonb_group_object"
    "median" "percentile" "percentile_cont" "percentile_disc"))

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
               ((member nm '("bool_and" "every" "bool_or") :test #'string=) (= nargs 1))
               ((and (postgres-dialect-p)
                     (member nm '("array_agg" "json_agg" "jsonb_agg") :test #'string=))
                (= nargs 1))
               ((and (postgres-dialect-p)
                     (member nm '("json_object_agg" "jsonb_object_agg"
                                  "json_object_agg_unique" "jsonb_object_agg_unique")
                             :test #'string=))
                (= nargs 2))
               ((and (string= nm "geopoly_group_bbox")
                     (fboundp 'geopoly-agg-group-bbox))
                (= nargs 1))
               ((and (fboundp 'extra-agg-arity-p)
                     (funcall 'extra-agg-arity-p nm nargs))
                t)
               (t nil)))))

(defun collect-agg-nodes (stmt)
  "All aggregate call nodes appearing in the SELECT list, HAVING or ORDER BY."
  (let ((acc nil)
        (pg-p (postgres-dialect-p)))
    (labels ((scan (e)
               (when e
                 (walk-expr (lambda (x)
                              (when (and pg-p
                                         (func-expr-p x)
                                         (null (func-expr-over x))
                                         (let ((nm (string-downcase (func-expr-name x))))
                                           (member nm '("mode" "percentile_cont" "percentile_disc")
                                                   :test #'string=)))
                                (error 'sql-runtime-error :code "42809"
                                       :message (format nil "WITHIN GROUP is required for ordered-set aggregate ~A"
                                                        (string-downcase (func-expr-name x)))))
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
          (when (%pg-eval-truthy-p (eval-expr fil ec) fil ec) (push r kept))))
      (nreverse kept))))

(defstruct agg-spec
  "Pre-compiled specification for one aggregate AST node in a query."
  node           ; original func-expr AST node
  canon-node     ; earlier equivalent node if deduplicated (else NIL)
  name           ; downcased aggregate name
  star           ; COUNT(*) flag
  distinct       ; DISTINCT flag
  filter         ; original filter AST node or NIL
  cfilter        ; compiled filter expr or NIL
  arg            ; original 1st arg AST node or NIL
  carg           ; compiled 1st arg expr or NIL
  csep           ; compiled 2nd arg (separator) expr or NIL
  coll           ; pre-resolved collation name (for DISTINCT or MIN/MAX)
  arr-elem-type  ; PG array element type for MIN/MAX array ordering, or NIL
  val-kind       ; PG semantic value kind (:interval, :timetz, or NIL)
  kind)          ; keyword: :count-star :count :sum :avg :total :min :max :bool-and :bool-or :group-concat :other

(defun %expr-equiv-p (a b)
  "Conservative structural equality for deduplicating aggregate nodes."
  (cond
    ((eq a b) t)
    ((or (null a) (null b)) nil)
    ((and (col-expr-p a) (col-expr-p b))
     (and (equal (col-expr-table a) (col-expr-table b))
          (equal (col-expr-name a) (col-expr-name b))))
    ((and (lit-expr-p a) (lit-expr-p b))
     (equal (lit-expr-value a) (lit-expr-value b)))
    ((and (colref-node-p a) (colref-node-p b))
     (and (= (colref-node-gi a) (colref-node-gi b))
          (= (colref-node-ci a) (colref-node-ci b))))
    ((and (func-expr-p a) (func-expr-p b))
     (and (string-equal (func-expr-name a) (func-expr-name b))
          (eq (not (null (func-expr-distinct a))) (not (null (func-expr-distinct b))))
          (eq (not (null (func-expr-star a))) (not (null (func-expr-star b))))
          (%expr-equiv-p (func-expr-filter a) (func-expr-filter b))
          (null (func-expr-order-by a)) (null (func-expr-order-by b))
          (null (func-expr-over a)) (null (func-expr-over b))
          (= (length (func-expr-args a)) (length (func-expr-args b)))
          (every #'%expr-equiv-p (func-expr-args a) (func-expr-args b))))
    (t nil)))

(defun %make-schema-ectx (groups db &optional params outers)
  "Build an execution context holding only schema metadata (GROUPS/DB) for AST type checks."
  (when (or db groups)
    (make-ectx
     :frame (when groups
              (make-rowframe
               :groups (mapcar (lambda (g)
                                 (make-colgroup :alias (car g)
                                                :names (cdr g)
                                                :values nil))
                               groups)))
     :outers outers :db db :params params)))

(defun %compile-agg-specs (agg-nodes groups db)
  "Pre-compile AGG-NODES once per query into a list of AGG-SPEC structs,
validating FILTER clauses and deduplicating equivalent nodes."
  (let ((specs nil)
        (canon-list nil))
    (dolist (node agg-nodes (nreverse specs))
      (let* ((nm (string-downcase (func-expr-name node)))
             (distinct (func-expr-distinct node))
             (star (func-expr-star node))
             (fil (func-expr-filter node))
             (args (func-expr-args node))
             (arg (first args))
             (sep (second args))
             (dup (find-if (lambda (prev) (%expr-equiv-p node prev)) canon-list)))
        (if dup
            (push (make-agg-spec :node node :canon-node dup :name nm) specs)
            (progn
              (when fil
                (walk-expr (lambda (x)
                             (when (aggregate-func-node-p x)
                               (error 'sql-runtime-error :code "42803"
                                      :message "misuse of aggregate function in FILTER clause")))
                           fil))
              (when (and distinct
                         (/= (length args) 1)
                         (not (and (postgres-dialect-p)
                                   (= (length args) 2)
                                   (member nm '("json_object_agg" "jsonb_object_agg"
                                                "json_object_agg_unique" "jsonb_object_agg_unique")
                                           :test #'string=))))
                (error 'sql-runtime-error
                       :message "DISTINCT aggregates must have exactly one argument"))
              (let* ((kind (cond
                            ((func-expr-order-by node) :other)
                            ((and (string= nm "count") star) :count-star)
                            ((string= nm "count") :count)
                            ((string= nm "sum") :sum)
                            ((string= nm "avg") :avg)
                            ((string= nm "total") :total)
                            ((string= nm "min") :min)
                            ((string= nm "max") :max)
                            ((or (string= nm "bool_and") (string= nm "every")) :bool-and)
                            ((string= nm "bool_or") :bool-or)
                            ((string= nm "group_concat") :group-concat)
                            (t :other)))
                    (cfil (when fil (compile-query-expr fil groups db)))
                    (carg (when arg (compile-query-expr arg groups db)))
                    (csep (when sep (compile-query-expr sep groups db)))
                    (coll (when (and arg (or distinct (string= nm "min") (string= nm "max")))
                            (expr-collation-name arg db groups)))
                    (agg-ec (when (and (postgres-dialect-p) arg)
                              (%make-schema-ectx groups db)))
                    (arr-el (when (and agg-ec (or (string= nm "min") (string= nm "max")))
                              (let ((arr-ty (%pg-array-declared-type arg agg-ec)))
                                (when arr-ty (%pg-array-elem-type arr-ty)))))
                    (val-kind (when (and (postgres-dialect-p) arg
                                         (member nm '("sum" "avg" "min" "max") :test #'string=))
                                (%pg-expr-val-kind arg agg-ec))))
                (push node canon-list)
                (push (make-agg-spec :node node
                                     :canon-node nil
                                     :name nm
                                     :star star
                                     :distinct distinct
                                     :filter fil
                                     :cfilter cfil
                                     :arg arg
                                     :carg carg
                                     :csep csep
                                     :coll coll
                                     :arr-elem-type arr-el
                                     :val-kind val-kind
                                     :kind kind)
                      specs))))))))

(defstruct agg-state
  "Mutable per-bucket accumulator state for one compiled AGG-SPEC."
  spec
  (cnt 0)
  (total +sql-null+)
  (overflow nil)
  (approx nil)
  (special nil)
  (dec-ok nil)
  (dec-init nil)
  (dec-m 0)
  (dec-s 0)
  (iv-months 0)
  (iv-days 0)
  (iv-us 0)
  (best +sql-null+)
  (saw-non-null nil)
  (acc nil)
  (parts nil)
  (seen nil))

(defun %init-agg-state (sp pg-p)
  (let ((kind (agg-spec-kind sp)))
    (make-agg-state
     :spec sp
     :dec-ok (and pg-p (or (eq kind :sum) (eq kind :avg) (eq kind :total)))
     :seen (when (agg-spec-distinct sp) (make-hash-table :test 'equal)))))

(defun %update-agg-state (st ec pg-p)
  "Update one accumulator state ST from the current row context EC."
  (let* ((sp (agg-state-spec st))
         (cfil (agg-spec-cfilter sp)))
    (when (and cfil (not (%pg-eval-truthy-p (eval-expr cfil ec) cfil ec)))
      (return-from %update-agg-state nil))
    (let ((kind (agg-spec-kind sp)))
      (case kind
        (:count-star
         (setf (agg-state-cnt st) (1+ (agg-state-cnt st))))
        (:count
         (let ((v (eval-expr (agg-spec-carg sp) ec)))
           (unless (sql-null-p v)
             (if (agg-spec-distinct sp)
                 (let ((k (sql-collate-key v (agg-spec-coll sp)))
                       (seen (agg-state-seen st)))
                   (unless (nth-value 1 (gethash k seen))
                     (setf (gethash k seen) t)
                     (setf (agg-state-cnt st) (1+ (agg-state-cnt st)))))
                 (setf (agg-state-cnt st) (1+ (agg-state-cnt st)))))))
        ((:sum :avg :total)
         (let ((v (eval-expr (agg-spec-carg sp) ec)))
           (unless (sql-null-p v)
             (let ((distinct (agg-spec-distinct sp)))
               (when distinct
                 (let ((k (sql-collate-key v (agg-spec-coll sp)))
                       (seen (agg-state-seen st)))
                   (when (nth-value 1 (gethash k seen))
                     (return-from %update-agg-state nil))
                   (setf (gethash k seen) t)))
               (if (and pg-p (eq (agg-spec-val-kind sp) :interval))
                   (multiple-value-bind (m d u) (%pg-parse-interval-parts (sql-to-text v))
                     (unless m
                       (error 'sql-runtime-error :code "22007"
                              :message "interval overflow/infinity not supported in aggregate"))
                     (incf (agg-state-iv-months st) m)
                     (incf (agg-state-iv-days st) d)
                     (incf (agg-state-iv-us st) u)
                     (setf (agg-state-cnt st) (1+ (agg-state-cnt st))))
                   (let ((sf (and pg-p (pg-special-float-kind v))))
                     (if sf
                         (progn
                           (setf (agg-state-special st)
                                 (pg-special-float-add-kind (agg-state-special st) sf))
                           (setf (agg-state-dec-ok st) nil)
                           (setf (agg-state-cnt st) (1+ (agg-state-cnt st))))
                         (let ((n (if (or (integerp v) (floatp v)) v (sql-to-number v)))
                               (total (agg-state-total st)))
                           (cond
                             ((integerp n)
                              (when (and pg-p (agg-state-dec-ok st) (agg-state-dec-init st))
                                (multiple-value-bind (nm ns)
                                    (pg-decimal-add-parts (agg-state-dec-m st) (agg-state-dec-s st) n 0)
                                  (setf (agg-state-dec-m st) nm
                                        (agg-state-dec-s st) ns)))
                              (cond
                                ((sql-null-p total)
                                 (setf (agg-state-total st) n))
                                ((and (not (agg-state-overflow st)) (not (agg-state-approx st)) (integerp total))
                                 (let ((s (+ total n)))
                                   (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                                       (setf (agg-state-total st) s)
                                       (setf (agg-state-overflow st) t
                                             (agg-state-total st) (float s 1.0d0)))))
                                (t
                                 (setf (agg-state-total st) (+ (sql-to-float total) (float n 1.0d0))))))
                             (t
                              (when (and pg-p (agg-state-dec-ok st))
                                (unless (agg-state-dec-init st)
                                  (setf (agg-state-dec-init st) t)
                                  (cond
                                    ((sql-null-p total)
                                     (setf (agg-state-dec-m st) 0
                                           (agg-state-dec-s st) 0))
                                    ((and (integerp total) (not (agg-state-approx st)))
                                     (setf (agg-state-dec-m st) total
                                           (agg-state-dec-s st) 0))
                                    (t
                                     (setf (agg-state-dec-ok st) nil))))
                                (if (and (floatp n) (zerop n))
                                    nil
                                    (multiple-value-bind (mn sn) (%pg-number-decimal-parts-fast n)
                                      (if mn
                                          (multiple-value-bind (nm ns)
                                              (pg-decimal-add-parts (agg-state-dec-m st) (agg-state-dec-s st) mn sn)
                                            (setf (agg-state-dec-m st) nm
                                                  (agg-state-dec-s st) ns))
                                          (setf (agg-state-dec-ok st) nil)))))
                              (setf (agg-state-approx st) t)
                              (setf (agg-state-total st)
                                    (if (sql-null-p total)
                                        (sql-to-float n)
                                        (+ (sql-to-float total) (sql-to-float n))))))
                           (setf (agg-state-cnt st) (1+ (agg-state-cnt st)))))))))))
        ((:min :max)
         (let ((v (eval-expr (agg-spec-carg sp) ec)))
           (unless (sql-null-p v)
             (let ((best (agg-state-best st)))
               (if (sql-null-p best)
                   (setf (agg-state-best st) v)
                   (let* ((aet (and pg-p (agg-spec-arr-elem-type sp)))
                          (vk (and pg-p (agg-spec-val-kind sp)))
                          (c (cond
                               (aet (%pg-array-compare-values v best aet))
                               ((eq vk :timetz) (%pg-compare-timetz-strings (sql-to-text v) (sql-to-text best)))
                               ((eq vk :interval) (%pg-compare-interval-strings (sql-to-text v) (sql-to-text best)))
                               (t (sql-value-compare v best (agg-spec-coll sp))))))
                     (when (if (eq kind :min) (< c 0) (> c 0))
                       (setf (agg-state-best st) v))))))))
        ((:bool-and :bool-or)
         (let ((v (eval-expr (agg-spec-carg sp) ec)))
           (unless (sql-null-p v)
             (when (agg-spec-distinct sp)
               (let ((k (sql-collate-key v (agg-spec-coll sp)))
                     (seen (agg-state-seen st)))
                 (when (nth-value 1 (gethash k seen))
                   (return-from %update-agg-state nil))
                 (setf (gethash k seen) t)))
             (let ((tv (%pg-eval-truthy-p v (agg-spec-carg sp) ec)))
               (cond
                 ((not (agg-state-saw-non-null st))
                  (setf (agg-state-saw-non-null st) t
                        (agg-state-acc st) tv))
                 ((eq kind :bool-or)
                  (setf (agg-state-acc st) (or (agg-state-acc st) tv)))
                 (t
                  (setf (agg-state-acc st) (and (agg-state-acc st) tv))))))))
        (:group-concat
         (let ((v (eval-expr (agg-spec-carg sp) ec)))
           (unless (sql-null-p v)
             (when (agg-spec-distinct sp)
               (let ((k (sql-collate-key v (agg-spec-coll sp)))
                     (seen (agg-state-seen st)))
                 (when (nth-value 1 (gethash k seen))
                   (return-from %update-agg-state nil))
                 (setf (gethash k seen) t)))
             (let ((parts (agg-state-parts st))
                   (csep (agg-spec-csep sp)))
               (when (> (agg-state-cnt st) 0)
                 (if csep
                     (let ((sv (eval-expr csep ec)))
                       (unless (sql-null-p sv)
                         (push (sql-to-text sv) parts)))
                     (push "," parts)))
               (push (sql-to-text v) parts)
               (setf (agg-state-parts st) parts
                     (agg-state-cnt st) (1+ (agg-state-cnt st)))))))))))

(defun %finalize-agg-state (st pg-p)
  (let* ((sp (agg-state-spec st))
         (kind (agg-spec-kind sp))
         (cnt (agg-state-cnt st)))
    (case kind
      ((:count-star :count) cnt)
      (:total
       (cond ((= cnt 0) 0.0d0)
             ((agg-state-special st) (pg-special-float-string (agg-state-special st)))
             ((and (agg-state-dec-ok st) (agg-state-approx st) (agg-state-dec-init st))
              (pg-decimal-parts-to-float (agg-state-dec-m st) (agg-state-dec-s st)))
             (t (sql-to-float (agg-state-total st)))))
      (:avg
       (cond ((= cnt 0) +sql-null+)
             ((and pg-p (eq (agg-spec-val-kind sp) :interval))
              (%pg-avg-interval-canon (agg-state-iv-months st) (agg-state-iv-days st) (agg-state-iv-us st) cnt))
             ((agg-state-special st) (pg-special-float-string (agg-state-special st)))
             (t (/ (if (and (agg-state-dec-ok st) (agg-state-approx st) (agg-state-dec-init st))
                       (pg-decimal-parts-to-float (agg-state-dec-m st) (agg-state-dec-s st))
                       (sql-to-float (agg-state-total st)))
                   (float cnt 1.0d0)))))
      (:sum
       (cond ((and pg-p (eq (agg-spec-val-kind sp) :interval))
              (if (= cnt 0)
                  +sql-null+
                  (%pg-format-interval-canon (agg-state-iv-months st) (agg-state-iv-days st) (agg-state-iv-us st))))
             ((agg-state-special st) (pg-special-float-string (agg-state-special st)))
             (t
              (when (and (agg-state-overflow st) (not (agg-state-approx st)))
                (error 'sql-runtime-error :code "22003" :message "integer overflow"))
              (if (and (agg-state-approx st) (agg-state-dec-ok st) (agg-state-dec-init st) (> cnt 0))
                  (pg-decimal-parts-to-float (agg-state-dec-m st) (agg-state-dec-s st))
                  (agg-state-total st)))))
      ((:min :max)
       (let ((b (agg-state-best st)))
         (if (and pg-p (eq (agg-spec-val-kind sp) :interval) (not (sql-null-p b)))
             (%pg-parse-and-format-interval (sql-to-text b))
             b)))
      ((:bool-and :bool-or)
       (cond ((not (agg-state-saw-non-null st)) +sql-null+)
             (pg-p (if (agg-state-acc st) "t" "f"))
             (t (if (agg-state-acc st) 1 0))))
      (:group-concat
       (if (= cnt 0)
           +sql-null+
           (apply #'concatenate 'string (nreverse (agg-state-parts st))))))))

(defun %compute-bucket-aggs (specs rows groups db params outers frame cg0 single-group-p ec pg-p)
  "Compute all compiled AGG-SPECS for one bucket's ROWS in a single pass,
returning the hash table mapping AST node -> value."
  (let ((amap (make-hash-table :test 'eq))
        (fast-states nil)
        (slow-specs nil)
        (dup-specs nil))
    (dolist (sp specs)
      (cond
        ((agg-spec-canon-node sp)
         (push sp dup-specs))
        ((eq (agg-spec-kind sp) :other)
         (push sp slow-specs))
        (t
         (push (%init-agg-state sp pg-p) fast-states))))
    (setq fast-states (nreverse fast-states))
    ;; Fast single-pass loop over all rows using the shared mutable frame/ec
    (when fast-states
      (if (and (null (cdr fast-states))
               (eq (agg-spec-kind (agg-state-spec (car fast-states))) :count-star)
               (null (agg-spec-cfilter (agg-state-spec (car fast-states)))))
          (setf (agg-state-cnt (car fast-states)) (length rows))
          (dolist (r rows)
            (when groups
              (if single-group-p
                  (setf (colgroup-values cg0) r)
                  (fill-reusable-frame frame r)))
            (dolist (st fast-states)
              (%update-agg-state st ec pg-p))))
      (dolist (st fast-states)
        (setf (gethash (agg-spec-node (agg-state-spec st)) amap)
              (%finalize-agg-state st pg-p))))
    ;; Fallback for extension / geopoly aggregates
    (dolist (sp slow-specs)
      (setf (gethash (agg-spec-node sp) amap)
            (compute-aggregate (agg-spec-node sp) rows groups db params outers)))
    ;; Copy deduplicated aggregate results
    (dolist (sp dup-specs)
      (setf (gethash (agg-spec-node sp) amap)
            (gethash (agg-spec-canon-node sp) amap)))
    amap))

(defun compute-aggregate (node rows groups db params outers)
  "Evaluate aggregate call NODE over the group's ROWS."
  (let ((nm (string-downcase (func-expr-name node)))
        (distinct (func-expr-distinct node))
        (star (func-expr-star node)))
    (setq rows (aggregate-filter-rows node rows groups db params outers))
    (when (func-expr-order-by node)
      (setq rows (agg-order-rows node rows groups db params outers)))
    (when (and distinct
               (/= (length (func-expr-args node)) 1)
               (not (and (postgres-dialect-p)
                         (= (length (func-expr-args node)) 2)
                         (member nm '("json_object_agg" "jsonb_object_agg"
                                      "json_object_agg_unique" "jsonb_object_agg_unique")
                                 :test #'string=))))
      (error 'sql-runtime-error
             :message "DISTINCT aggregates must have exactly one argument"))
    (cond
      ((string= nm "count")
       (if star
           (length rows)
           (let ((arg (first (func-expr-args node)))
                 (coll (and distinct (expr-collation-name (first (func-expr-args node)) db groups)))
                 (cnt 0)
                 (seen (when distinct (make-hash-table :test 'equal))))
             (dolist (r rows)
               (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                     :db db :params params))
                      (v (eval-expr arg ec)))
                 (unless (sql-null-p v)
                   (if distinct
                       (let ((k (sql-collate-key v coll)))
                         (unless (nth-value 1 (gethash k seen))
                           (setf (gethash k seen) t)
                           (incf cnt)))
                       (incf cnt)))))
             cnt)))
      ((string= nm "group_concat")
       (let ((arg (first (func-expr-args node)))
             (sep-expr (second (func-expr-args node)))
             (coll (and distinct (expr-collation-name (first (func-expr-args node)) db groups)))
             (cnt 0)
             (parts nil)
             (seen (when distinct (make-hash-table :test 'equal))))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (let ((k (if distinct (sql-collate-key v coll) nil)))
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
       (let* ((arg (first (func-expr-args node)))
              (coll (and distinct (expr-collation-name arg db groups)))
              (pg-p (postgres-dialect-p))
              (val-kind (when pg-p
                          (%pg-expr-val-kind
                           arg
                           (%make-schema-ectx groups db params outers))))
              (iv-months 0)
              (iv-days 0)
              (iv-us 0)
              (total +sql-null+)
              (overflow nil)
              (approx nil)
              (special nil)
              (dec-ok pg-p)
              (dec-init nil)
              (dec-m 0)
              (dec-s 0)
              (cnt 0)
              (seen (when distinct (make-hash-table :test 'equal))))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (let ((k (if distinct (sql-collate-key v coll) nil)))
                 (when (or (not distinct) (not (nth-value 1 (gethash k seen))))
                   (when distinct (setf (gethash k seen) t))
                   (if (and pg-p (eq val-kind :interval))
                       (multiple-value-bind (m d u) (%pg-parse-interval-parts (sql-to-text v))
                         (unless m
                           (error 'sql-runtime-error :code "22007"
                                  :message "interval overflow/infinity not supported in aggregate"))
                         (incf iv-months m)
                         (incf iv-days d)
                         (incf iv-us u)
                         (incf cnt))
                       (let ((sf (and pg-p (pg-special-float-kind v))))
                         (if sf
                             (setq special (pg-special-float-add-kind special sf)
                                   dec-ok nil)
                             (let ((n (if (or (integerp v) (floatp v)) v (sql-to-number v))))
                               (cond
                                 ((integerp n)
                                  (when (and dec-ok dec-init)
                                    (multiple-value-bind (nm ns)
                                        (pg-decimal-add-parts dec-m dec-s n 0)
                                      (setq dec-m nm dec-s ns)))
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
                                  (when dec-ok
                                    (unless dec-init
                                      (setq dec-init t)
                                      (cond ((sql-null-p total) (setq dec-m 0 dec-s 0))
                                            ((and (integerp total) (not approx)) (setq dec-m total dec-s 0))
                                            (t (setq dec-ok nil))))
                                    (unless (and (floatp n) (zerop n))
                                      (multiple-value-bind (mn sn) (%pg-number-decimal-parts-fast n)
                                        (if mn
                                            (multiple-value-bind (nm ns)
                                                (pg-decimal-add-parts dec-m dec-s mn sn)
                                              (setq dec-m nm dec-s ns))
                                            (setq dec-ok nil)))))
                                  (setq approx t)
                                  (setq total (if (sql-null-p total)
                                                  (sql-to-float n)
                                                  (+ (sql-to-float total) (sql-to-float n))))))))
                         (incf cnt))))))))
         (cond ((string= nm "total")
                (cond ((= cnt 0) 0.0d0)
                      (special (pg-special-float-string special))
                      ((and dec-ok approx dec-init) (pg-decimal-parts-to-float dec-m dec-s))
                      (t (sql-to-float total))))
               ((string= nm "avg")
                (cond ((= cnt 0) +sql-null+)
                      ((and pg-p (eq val-kind :interval))
                       (%pg-avg-interval-canon iv-months iv-days iv-us cnt))
                      (special (pg-special-float-string special))
                      (t (/ (if (and dec-ok approx dec-init)
                                (pg-decimal-parts-to-float dec-m dec-s)
                                (sql-to-float total))
                            (float cnt 1.0d0)))))
               (t
                (cond ((and pg-p (eq val-kind :interval))
                       (if (= cnt 0) +sql-null+ (%pg-format-interval-canon iv-months iv-days iv-us)))
                      (special (pg-special-float-string special))
                      (t
                       (when (and overflow (not approx))
                         (error 'sql-runtime-error :code "22003"
                                :message "integer overflow"))
                       (if (and approx dec-ok dec-init (> cnt 0))
                           (pg-decimal-parts-to-float dec-m dec-s)
                           total)))))))
      ((or (string= nm "min") (string= nm "max"))
       (let* ((arg (first (func-expr-args node)))
              (coll (expr-collation-name arg db groups))
              (pg-p (postgres-dialect-p))
              (val-kind (when pg-p
                          (%pg-expr-val-kind
                           arg
                           (%make-schema-ectx groups db params outers))))
              (best +sql-null+)
              (ismin (string= nm "min")))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (if (sql-null-p best)
                   (setq best v)
                   (let ((c (cond
                              ((eq val-kind :timetz)
                               (%pg-compare-timetz-strings (sql-to-text v) (sql-to-text best)))
                              ((eq val-kind :interval)
                               (%pg-compare-interval-strings (sql-to-text v) (sql-to-text best)))
                              (t (sql-value-compare v best coll)))))
                     (when (if ismin (< c 0) (> c 0)) (setq best v)))))))
         (if (and pg-p (eq val-kind :interval) (not (sql-null-p best)))
             (%pg-parse-and-format-interval (sql-to-text best))
             best)))
      ((and (postgres-dialect-p) (string= nm "array_agg"))
       (when (null rows)
         (return-from compute-aggregate +sql-null+))
       (let* ((arg (first (func-expr-args node)))
              (coll (and distinct (expr-collation-name arg db groups)))
              (base-ec (%make-schema-ectx groups db params outers))
              (arr-ty (%pg-array-declared-type arg base-ec))
              (bool-p (%pg-bool-ast-p arg base-ec))
              (seen (when distinct (make-hash-table :test 'equal)))
              (items nil))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (if distinct
                 (let ((k (sql-collate-key v coll)))
                   (unless (nth-value 1 (gethash k seen))
                     (setf (gethash k seen) t)
                     (push v items)))
                 (push v items))))
         (setq items (nreverse items))
         (if arr-ty
             ;; Array-of-arrays: combine matching-shape array elements into N+1D array.
             (let ((elem-dims nil)
                   (rendered nil))
               (dolist (v items)
                 (when (sql-null-p v)
                   (error 'sql-runtime-error :code "22004"
                          :message "array_agg of array values cannot contain NULL arrays"))
                 (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds (sql-to-text v))
                   (declare (ignore tree))
                   (when (null dims)
                     (error 'sql-runtime-error :code "2202E"
                            :message "cannot accumulate empty arrays"))
                   (if (null elem-dims)
                       (setq elem-dims dims)
                       (unless (equal elem-dims dims)
                         (error 'sql-runtime-error :code "2202E"
                                :message "cannot accumulate arrays of different dimensionality")))
                   (push (nth-value 0 (%pg-extract-array-bounds-nd (pg-trim-ws (sql-to-text v)))) rendered)))
               (%pg-format-array-values (nreverse rendered)))
             (let ((formatted nil))
               (dolist (v items)
                 (push (if (sql-null-p v)
                           "NULL"
                           (%pg-format-array-elem v bool-p))
                       formatted))
               (%pg-format-array-values (nreverse formatted))))))
      ((and (postgres-dialect-p) (member nm '("json_agg" "jsonb_agg") :test #'string=))
       (when (null rows)
         (return-from compute-aggregate +sql-null+))
       (let* ((arg (first (func-expr-args node)))
              (is-jsonb (string= nm "jsonb_agg"))
              (coll (and distinct (expr-collation-name arg db groups)))
              (seen (when distinct (make-hash-table :test 'equal)))
              (items nil))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (skip nil))
             (when distinct
               (let* ((v (eval-expr arg ec))
                      (k (sql-collate-key v coll)))
                 (if (nth-value 1 (gethash k seen))
                     (setq skip t)
                     (setf (gethash k seen) t))))
             (unless skip
               (push (if is-jsonb
                         (%pg-jsonb-expr->jnode arg ec)
                         (%pg-json-build-elem->text arg ec))
                     items))))
         (setq items (nreverse items))
         (if is-jsonb
             (%pg-op-jsonb-render (make-jnode :kind :array :items items))
             (with-output-to-string (out)
               (write-char #\[ out)
               (let ((firstp t))
                 (dolist (it items)
                   (if firstp (setq firstp nil) (write-string ", " out))
                   (write-string it out)))
               (write-char #\] out)))))
      ((and (postgres-dialect-p)
            (member nm '("json_object_agg" "jsonb_object_agg"
                         "json_object_agg_unique" "jsonb_object_agg_unique")
                    :test #'string=))
       (when (null rows)
         (return-from compute-aggregate +sql-null+))
       (let* ((args (func-expr-args node))
              (ke (first args))
              (ve (second args))
              (is-jsonb (member nm '("jsonb_object_agg" "jsonb_object_agg_unique")
                                :test #'string=))
              (is-unique (member nm '("json_object_agg_unique" "jsonb_object_agg_unique")
                                 :test #'string=))
              (base-ec (%make-schema-ectx groups db params outers))
              (seen (when distinct (make-hash-table :test 'equal)))
              (unique-keys (when is-unique (make-hash-table :test 'equal)))
              (entries nil)
              (pairs nil))
         (when (or (%pg-array-ast-p ke base-ec)
                   (member (%pg-json-ast-kind ke base-ec) '(:json :jsonb))
                   (row-expr-p ke))
           (error 'sql-runtime-error :code "22023"
                  :message "key value must be scalar, not array, composite, or json"))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (kv (eval-expr ke ec)))
             (when (sql-null-p kv)
               (if is-jsonb
                   (error 'sql-runtime-error :code "22023"
                          :message "field name must not be null")
                   (error 'sql-runtime-error :code "22004"
                          :message "null value not allowed for object key")))
             (let* ((key-str (if (%pg-bool-ast-p ke ec)
                                 (if (sql-truthy-p (%pg-coerce-bool-val kv ke ec)) "true" "false")
                                 (sql-to-text kv)))
                    (val-rep (if is-jsonb
                                 (%pg-jsonb-expr->jnode ve ec)
                                 (%pg-json-build-elem->text ve ec))))
               (when is-unique
                 (if (nth-value 1 (gethash key-str unique-keys))
                     (error 'sql-runtime-error :code "22030"
                            :message (format nil "duplicate JSON object key value: ~S" key-str))
                     (setf (gethash key-str unique-keys) t)))
               (if distinct
                   (let* ((raw-val (eval-expr ve ec))
                          (val-key (if is-jsonb
                                       (%pg-op-jsonb-render val-rep)
                                       val-rep))
                          (dk (cons key-str val-key)))
                     (unless (nth-value 1 (gethash dk seen))
                       (setf (gethash dk seen) t)
                       (push (list key-str raw-val val-rep) entries)))
                   (push (cons key-str val-rep) pairs)))))
         (when distinct
           ;; PostgreSQL sorts DISTINCT aggregate inputs ascending (NULLS LAST).
           (setq entries
                 (sort entries
                       (lambda (a b)
                         (let ((ka (first a)) (kb (first b)))
                           (cond
                             ((string< ka kb) t)
                             ((string> ka kb) nil)
                             (t
                              (let ((va (second a)) (vb (second b)))
                                (cond
                                  ((sql-null-p va) nil)
                                  ((sql-null-p vb) t)
                                  (t (< (sql-value-compare va vb nil) 0))))))))))
           (setq pairs (mapcar (lambda (e) (cons (first e) (third e))) entries)))
         (if is-jsonb
             (%pg-op-jsonb-render
              (make-jnode :kind :object
                          :items (%pg-jsonb-dedup-sort-items
                                  (if distinct (nreverse pairs) pairs))))
             (with-output-to-string (out)
               (write-char #\{ out)
               (let ((firstp t))
                 (dolist (kv (if distinct pairs (nreverse pairs)))
                   (if firstp
                       (progn (setq firstp nil) (write-char #\Space out))
                       (write-string ", " out))
                   (%json-write-string (car kv) out)
                   (write-string " : " out)
                   (write-string (cdr kv) out)))
               (write-string " }" out)))))
      ((member nm '("bool_and" "every" "bool_or") :test #'string=)
       (let ((arg (first (func-expr-args node)))
             (coll (and distinct (expr-collation-name (first (func-expr-args node)) db groups)))
             (is-or (string= nm "bool_or"))
             (saw-non-null nil)
             (acc nil)
             (seen (when distinct (make-hash-table :test 'equal))))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (unless (sql-null-p v)
               (let ((k (if distinct (sql-collate-key v coll) nil)))
                 (when (or (not distinct) (not (nth-value 1 (gethash k seen))))
                   (when distinct (setf (gethash k seen) t))
                   (let ((tv (%pg-eval-truthy-p v arg ec)))
                     (cond
                       ((not saw-non-null)
                        (setq saw-non-null t
                              acc tv))
                       (is-or (setq acc (or acc tv)))
                       (t (setq acc (and acc tv))))))))))
         (cond ((not saw-non-null) +sql-null+)
               ((postgres-dialect-p) (if acc "t" "f"))
               (t (if acc 1 0)))))
      ((and (string= nm "geopoly_group_bbox")
            (fboundp 'geopoly-agg-group-bbox))
       (let ((arg (first (func-expr-args node)))
             (coll (and distinct (expr-collation-name (first (func-expr-args node)) db groups)))
             (vals nil)
             (seen (make-hash-table :test 'equal)))
         (dolist (r rows)
           (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                 :db db :params params))
                  (v (eval-expr arg ec)))
             (if distinct
                 (let ((k (sql-collate-key v coll)))
                   (unless (nth-value 1 (gethash k seen))
                     (setf (gethash k seen) t)
                     (push v vals)))
                 (push v vals))))
         (funcall 'geopoly-agg-group-bbox (nreverse vals))))
      ((and (fboundp 'extra-agg-name-p)
            (funcall 'extra-agg-name-p nm))
       (let* ((args (func-expr-args node))
              (nargs (length args)))
         (unless (and (fboundp 'extra-agg-arity-p)
                      (funcall 'extra-agg-arity-p nm nargs))
           (wrong-arg-count nm))
         (if (= nargs 1)
             (let ((arg (first args))
                   (coll (and distinct (expr-collation-name (first args) db groups)))
                   (vals nil)
                   (seen (make-hash-table :test 'equal)))
               (dolist (r rows)
                 (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                       :db db :params params))
                        (v (eval-expr arg ec)))
                   (if distinct
                       (let ((k (sql-collate-key v coll)))
                         (unless (nth-value 1 (gethash k seen))
                           (setf (gethash k seen) t)
                           (push v vals)))
                       (push v vals))))
               (funcall 'compute-extra-aggregate nm (nreverse vals)))
             (let ((arg1 (first args))
                   (arg2 (second args))
                   (pairs nil))
               (dolist (r rows)
                 (let ((ec (make-ectx :frame (row->frame groups r) :outers outers
                                      :db db :params params)))
                   (push (cons (eval-expr arg1 ec) (eval-expr arg2 ec)) pairs)))
               (funcall 'compute-extra-aggregate-2 nm (nreverse pairs))))))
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

(defun pg-maybe-int (r)
  "In PostgreSQL dialect, return an exact integer when finite float R has no
fractional part and fits in exact IEEE-754 integer range; otherwise return R."
  (if (and (postgres-dialect-p)
           (floatp r)
           (finite-double-p r)
           (<= (abs r) 9007199254740992.0d0))
      (let ((tr (truncate r)))
        (if (= r (float tr 1.0d0)) tr r))
      r))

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
;;;; Scalar functions
;;;; ---------------------------------------------------------------------------

(defun chars-to-string (chars)
  "Convert a list of characters to a simple string (Arterial-safe)."
  (let* ((n (length chars))
         (res (make-string n)))
    (do ((l chars (cdr l))
         (k 0 (1+ k)))
        ((null l) res)
      (setf (char res k) (car l)))))

(defun pg-parse-array-elements (inner)
  "Parse the inside of a PostgreSQL 1D array literal {...}.
Returns a list where each item is either a string or +sql-null+.
Handles double-quoted elements (with commas, \\\" and \\\\ escapes),
unquoted NULL (case-insensitive) vs quoted \"NULL\", and empty elements."
  (let ((n (length inner))
        (i 0)
        (elements nil))
    (when (= n 0)
      (return-from pg-parse-array-elements nil))
    (loop
      (loop while (and (< i n) (sql-ws-p (char inner i))) do (incf i))
      (cond
        ((>= i n)
         (push "" elements)
         (return))
        ((char= (char inner i) #\")
         (incf i)
         (let ((acc nil))
           (loop while (< i n) do
             (let ((ch (char inner i)))
               (cond
                 ((and (char= ch #\\) (< (1+ i) n))
                  (push (char inner (1+ i)) acc)
                  (incf i 2))
                 ((char= ch #\")
                  (incf i)
                  (return))
                 (t
                  (push ch acc)
                  (incf i)))))
           (push (chars-to-string (nreverse acc)) elements))
         (loop while (and (< i n) (not (char= (char inner i) #\,))) do (incf i))
         (if (< i n)
             (incf i)
             (return)))
        (t
         (let ((acc nil)
               (saw-escape nil))
           (loop while (and (< i n) (not (char= (char inner i) #\,))) do
             (let ((ch (char inner i)))
               (cond
                 ((and (char= ch #\\) (< (1+ i) n))
                  (setq saw-escape t)
                  (push (char inner (1+ i)) acc)
                  (incf i 2))
                 (t
                  (push ch acc)
                  (incf i)))))
           (let ((raw (pg-trim-ws (chars-to-string (nreverse acc)))))
             (push (if (and (not saw-escape) (string-equal raw "NULL"))
                       +sql-null+
                       raw)
                   elements)))
         (if (< i n)
             (incf i)
             (return)))))
    (nreverse elements)))

(defun %pg-text-cast-type-p (type)
  (member (string-upcase (pg-trim-ws type))
          '("TEXT" "VARCHAR" "CHARACTER VARYING" "CHAR" "CHARACTER")
          :test #'string=))

(defun %pg-bool-type-name-p (ty)
  (and (stringp ty)
       (member (string-upcase (pg-trim-ws ty)) '("BOOL" "BOOLEAN") :test #'string=)))

(defparameter *pg-internal-array-type-map*
  '(("_NAME" . "NAME")
    ("_INT2" . "INT2")
    ("_INT4" . "INT4")
    ("_INT8" . "INT8")
    ("_TEXT" . "TEXT")
    ("_VARCHAR" . "VARCHAR")
    ("_BPCHAR" . "CHAR")
    ("_BOOL" . "BOOL")
    ("_FLOAT4" . "FLOAT4")
    ("_FLOAT8" . "FLOAT8")
    ("_NUMERIC" . "NUMERIC")
    ("_INTERVAL" . "INTERVAL")
    ("_TIMESTAMPTZ" . "TIMESTAMPTZ")
    ("_TIMESTAMP" . "TIMESTAMP")
    ("_DATE" . "DATE")
    ("_TIME" . "TIME")
    ("_TIMETZ" . "TIMETZ")
    ("_JSON" . "JSON")
    ("_JSONB" . "JSONB")
    ("_BYTEA" . "BYTEA")
    ("_OID" . "OID"))
  "Mapping from PostgreSQL internal underscore array type names to element type names.")

(defun %pg-array-type-name-p (ty)
  "True when TY is a PostgreSQL array type name ending in `[]' or an internal `_type' name."
  (and (stringp ty)
       (let ((s (pg-trim-ws ty)))
         (or (and (>= (length s) 2)
                  (string= (subseq s (- (length s) 2)) "[]"))
             (not (null (assoc (string-upcase s) *pg-internal-array-type-map* :test #'string=)))))))

(defun %pg-array-elem-type (ty)
  "Strip trailing `[]' suffixes or internal `_' array prefix from PG array type name TY, or NIL."
  (when (%pg-array-type-name-p ty)
    (let* ((s (pg-trim-ws ty))
           (pair (assoc (string-upcase s) *pg-internal-array-type-map* :test #'string=)))
      (if pair
          (cdr pair)
          (progn
            (loop while (and (>= (length s) 2)
                             (string= (subseq s (- (length s) 2)) "[]"))
                  do (setq s (pg-trim-ws (subseq s 0 (- (length s) 2)))))
            s)))))

(defun %pg-int-array-type-p (ty)
  (and (stringp ty)
       (member (string-upcase (pg-trim-ws ty))
               '("INT" "INTEGER" "INT2" "INT4" "INT8" "BIGINT" "SMALLINT"
                 "SERIAL" "BIGSERIAL" "SMALLSERIAL")
               :test #'string=)))

(defun %pg-numeric-array-type-p (ty)
  (and (stringp ty)
       (let ((u (string-upcase (pg-trim-ws ty))))
         (or (string= u "NUMERIC")
             (string= u "DECIMAL")
             (and (>= (length u) 8) (string= (subseq u 0 8) "NUMERIC("))
             (and (>= (length u) 8) (string= (subseq u 0 8) "DECIMAL("))))))

(defun %pg-float-only-array-type-p (ty)
  (and (stringp ty)
       (member (string-upcase (pg-trim-ws ty))
               '("REAL" "FLOAT" "FLOAT4" "FLOAT8" "DOUBLE PRECISION")
               :test #'string=)))

(defun %pg-float-array-type-p (ty)
  (or (%pg-float-only-array-type-p ty)
      (%pg-numeric-array-type-p ty)))

(defun %pg-elem-type-rank (ty)
  "Promotion precedence rank for inferred PG array element types."
  (cond
    ((%pg-numeric-array-type-p ty) 4)
    ((%pg-float-only-array-type-p ty) 3)
    ((%pg-int-array-type-p ty) 2)
    ((%pg-bool-type-name-p ty) 1)
    ((and (stringp ty) (%pg-text-cast-type-p ty)) 0)
    (t -1)))

(defun %pg-merge-elem-types (t1 t2)
  "Combine two inferred PG scalar element types by numeric widening precedence."
  (cond
    ((null t1) t2)
    ((null t2) t1)
    ((>= (%pg-elem-type-rank t1) (%pg-elem-type-rank t2)) t1)
    (t t2)))

(defun %pg-merge-array-types (lt rt)
  "Combine two PG array declared types, ignoring NIL and `anyarray'."
  (let* ((l (and lt (string/= lt "anyarray") lt))
         (r (and rt (string/= rt "anyarray") rt)))
    (cond
      ((and l r)
       (let ((em (%pg-merge-elem-types (%pg-array-elem-type l)
                                       (%pg-array-elem-type r))))
         (if em (concatenate 'string em "[]") l)))
      (l l)
      (r r)
      ((or lt rt) "anyarray")
      (t nil))))

(defun %pg-subquery-first-expr (q)
  "Return the single output expression of query AST Q (SELECT/setop/WITH/VALUES), or NIL."
  (cond
    ((stmt-select-p q)
     (let ((items (stmt-select-columns q)))
       (when (and (= (length items) 1) (select-item-p (first items)))
         (select-item-expr (first items)))))
    ((stmt-setop-p q)
     (%pg-subquery-first-expr (stmt-setop-left q)))
    ((stmt-with-p q)
     (%pg-subquery-first-expr (stmt-with-query q)))
    ((stmt-values-p q)
     (let ((r1 (first (stmt-values-rows q))))
       (when (= (length r1) 1) (first r1))))
    (t nil)))

(defun %pg-infer-scalar-type (e ec)
  "Infer the PG scalar element type of AST expression E, or NIL if unknown."
  (cond
    ((null e) nil)
    ((lit-expr-p e)
     (let ((v (lit-expr-value e)))
       (cond
         ((eq v :null) nil)
         ((lit-expr-bool-p e) "bool")
         ((integerp v) "bigint")
         ((floatp v) "float8")
         ((stringp v) "text")
         (t nil))))
    ((cast-expr-p e)
     (let ((ty (pg-trim-ws (cast-expr-type e))))
       (if (%pg-array-type-name-p ty)
           (%pg-array-elem-type ty)
           ty)))
    ((unary-expr-p e)
     (let ((op (unary-expr-op e)))
       (cond
         ((eq op :not) "bool")
         ((member op '(:neg :pos :plus :abs))
          (%pg-infer-scalar-type (unary-expr-arg e) ec))
         (t nil))))
    ((binary-expr-p e)
     (let ((op (binary-expr-op e)))
       (cond
         ((member op '(:and :or :eq :ne :lt :le :gt :ge
                       :like :not-like :ilike :not-ilike
                       :pg-regex :pg-regex-ci :pg-not-regex :pg-not-regex-ci
                       :jsonb-contains :jsonb-contained
                       :jsonb-exists :jsonb-exists-any :jsonb-exists-all
                       :jsonpath-match :jsonpath-exists
                       :pg-overlap :array-overlap))
          "bool")
         ((eq op :jsonb-delete-path) "jsonb")
         ((member op '(:add :sub :mul :div :mod))
          (%pg-merge-elem-types (%pg-infer-scalar-type (binary-expr-left e) ec)
                                (%pg-infer-scalar-type (binary-expr-right e) ec)))
         ((eq op :pow) "float8")
         (t nil))))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e))))
       (cond
         ((string= fn "__asql_pg_array_overlap") "bool")
         ((string= fn "__asql_pg_overlay")
          (let ((st (and (func-expr-args e)
                         (%pg-infer-scalar-type (first (func-expr-args e)) ec))))
            (if (and st (string-equal st "bytea")) "bytea" "text")))
         ((string= fn "__asql_pg_array_lit")
          (%pg-infer-array-elem-type (func-expr-args e) ec))
         ((member fn '("json" "json_object" "json_build_object" "json_build_array"
                       "to_json" "array_to_json" "row_to_json" "json_strip_nulls"
                       "json_extract_path" "json_agg" "json_object_agg" "json_object_agg_unique")
                  :test #'string=)
          "json")
         ((member fn '("jsonb" "jsonb_object" "jsonb_build_object" "jsonb_build_array"
                       "to_jsonb" "jsonb_set" "jsonb_set_lax" "jsonb_insert"
                       "jsonb_strip_nulls" "jsonb_concat"
                       "jsonb_delete" "jsonb_delete_path" "jsonb_extract_path"
                       "jsonb_agg" "jsonb_object_agg" "jsonb_object_agg_unique")
                  :test #'string=)
          "jsonb")
         ((member fn '("jsonb_pretty" "json_extract_path_text" "jsonb_extract_path_text"
                       "json_typeof" "jsonb_typeof")
                  :test #'string=)
          "text")
         (t nil))))
    ((subquery-expr-p e)
     (let ((fe (%pg-subquery-first-expr (subquery-expr-query e))))
       (and fe (or (%pg-array-declared-type fe ec)
                   (%pg-infer-scalar-type fe ec)))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (when (and ok ci (colinfo-type ci) (> (length (pg-trim-ws (colinfo-type ci))) 0))
         (let ((ty (pg-trim-ws (colinfo-type ci))))
           (if (%pg-array-type-name-p ty)
               (%pg-array-elem-type ty)
               ty)))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (when (< ci (length tcols))
                 (let ((ty (pg-trim-ws (colinfo-type (aref tcols ci)))))
                   (when (> (length ty) 0)
                     (if (%pg-array-type-name-p ty)
                         (%pg-array-elem-type ty)
                         ty))))))))))
    ((%pg-bool-ast-p e ec) "bool")
    (t nil)))

(defun %pg-infer-array-elem-type (args ec)
  "Infer the common element type string for `ARRAY[args...]', or NIL."
  (let ((best nil))
    (dolist (a args best)
      (setq best (%pg-merge-elem-types best (%pg-infer-scalar-type a ec))))))

(defun %pg-from-find-col-type (from tbl-alias col-name ec)
  "Find the inferred PG type of column COL-NAME (with optional TBL-ALIAS) in FROM AST."
  (cond
    ((null from) nil)
    ((join-ref-p from)
     (or (%pg-from-find-col-type (join-ref-left from) tbl-alias col-name ec)
         (%pg-from-find-col-type (join-ref-right from) tbl-alias col-name ec)))
    ((tvf-ref-p from)
     (let* ((tname (string-downcase (or (tvf-ref-name from) "")))
            (alias (or (tvf-ref-alias from) tname))
            (cals (tvf-ref-col-aliases from))
            (alias-match (or (null tbl-alias) (string-equal tbl-alias alias)))
            (col-match (or (null cals)
                           (find col-name cals :test #'string-equal)
                           (and (null tbl-alias) (string-equal col-name alias))
                           (and alias-match (string-equal col-name alias)))))
       (when (and alias-match col-match)
         (cond
           ((string= tname "generate_series")
            (let ((a1 (first (tvf-ref-args from))))
              (and a1 (%pg-infer-scalar-type a1 ec))))
           (t
            (let ((pos (and cals (position col-name cals :test #'string-equal)))
                  (ctypes (tvf-ref-col-types from)))
              (when (and pos ctypes (< pos (length ctypes)))
                (nth pos ctypes))))))))
    ((table-ref-p from)
     (let* ((tname (table-ref-name from))
            (alias (or (table-ref-alias from) tname)))
       (when (or (null tbl-alias) (string-equal tbl-alias alias))
         (cond
           ((%pg-gs-encoded-name-p tname)
            (when (or (string-equal col-name "generate_series")
                      (string-equal col-name alias))
              "bigint"))
           ((and ec (ectx-db ec))
            (let ((tbl (and (fboundp 'find-table) (find-table (ectx-db ec) tname))))
              (when tbl
                (let ((tcols (asql-table-columns tbl)))
                  (dotimes (i (length tcols) nil)
                    (let ((ci (aref tcols i)))
                      (when (string-equal (colinfo-name ci) col-name)
                        (let ((ty (colinfo-type ci)))
                          (when (and ty (> (length (pg-trim-ws ty)) 0))
                            (return (pg-trim-ws ty)))))))))))))))
    ((subquery-ref-p from)
     (let* ((alias (subquery-ref-alias from))
            (sq (subquery-ref-query from)))
       (when (and (or (null tbl-alias) (and alias (string-equal tbl-alias alias)))
                  (stmt-select-p sq))
         (dolist (it (stmt-select-columns sq))
           (when (select-item-p it)
             (let* ((ex (select-item-expr it))
                    (nm (or (select-item-alias it)
                            (and (col-expr-p ex) (col-expr-name ex)))))
               (when (and nm (string-equal nm col-name))
                 (return (or (and (col-expr-p ex)
                                  (%pg-from-find-col-type (stmt-select-from sq)
                                                          (col-expr-table ex)
                                                          (col-expr-name ex)
                                                          ec))
                             (%pg-array-declared-type ex ec)
                             (%pg-infer-scalar-type ex ec))))))))))
    (t nil)))

(defun %pg-array-declared-type (e ec)
  "Return the declared PG array type string for AST node E if provably array-typed, else NIL."
  (cond
    ((and (cast-expr-p e) (%pg-array-type-name-p (cast-expr-type e)))
     (pg-trim-ws (cast-expr-type e)))
    ((and (binary-expr-p e)
          (eq (binary-expr-op e) :concat))
     (%pg-merge-array-types (%pg-array-declared-type (binary-expr-left e) ec)
                            (%pg-array-declared-type (binary-expr-right e) ec)))
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "__asql_pg_array_lit"))
     (let ((elem (%pg-infer-array-elem-type (func-expr-args e) ec)))
       (if elem (concatenate 'string elem "[]") "anyarray")))
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "array")
          (= (length (func-expr-args e)) 1)
          (subquery-expr-p (first (func-expr-args e))))
     (let* ((fe (%pg-subquery-first-expr (subquery-expr-query (first (func-expr-args e)))))
            (elem (and fe (%pg-infer-scalar-type fe ec))))
       (if elem (concatenate 'string elem "[]") "anyarray")))
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "__asql_pg_array_slice")
          (>= (length (func-expr-args e)) 1))
     (%pg-array-declared-type (first (func-expr-args e)) ec))
    ((and (func-expr-p e)
          (member (string-downcase (func-expr-name e)) '("array_append" "array_cat") :test #'string=)
          (>= (length (func-expr-args e)) 1))
     (%pg-array-declared-type (first (func-expr-args e)) ec))
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "array_prepend")
          (>= (length (func-expr-args e)) 2))
     (%pg-array-declared-type (second (func-expr-args e)) ec))
    ((and (func-expr-p e)
          (member (string-downcase (func-expr-name e))
                  '("array_remove" "array_replace" "trim_array"
                    "array_shuffle" "array_sample")
                  :test #'string=)
          (>= (length (func-expr-args e)) 1))
     (or (%pg-array-declared-type (first (func-expr-args e)) ec) "anyarray"))
    ((and (func-expr-p e)
          (member (string-downcase (func-expr-name e))
                  '("string_to_array" "regexp_split_to_array" "regexp_matches")
                  :test #'string=))
     "text[]")
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "array_agg")
          (= (length (func-expr-args e)) 1))
     (let* ((a (first (func-expr-args e)))
            (sub-arr (%pg-array-declared-type a ec)))
       (if sub-arr
           sub-arr
           (let ((elem (%pg-infer-scalar-type a ec)))
             (if elem (concatenate 'string elem "[]") "anyarray")))))
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "array_fill")
          (>= (length (func-expr-args e)) 1))
     (let ((elem (%pg-infer-scalar-type (first (func-expr-args e)) ec)))
       (if elem (concatenate 'string elem "[]") "anyarray")))
    ((and (func-expr-p e)
          (member (string-downcase (func-expr-name e))
                  '("coalesce" "nullif" "ifnull")
                  :test #'string=))
     (some (lambda (a) (%pg-array-declared-type a ec)) (func-expr-args e)))
    ((case-expr-p e)
     (or (some (lambda (w) (%pg-array-declared-type (cdr w) ec)) (case-expr-whens e))
         (and (case-expr-else e) (%pg-array-declared-type (case-expr-else e) ec))))
    ((subquery-expr-p e)
     (let* ((q (subquery-expr-query e))
            (fe (%pg-subquery-first-expr q)))
       (when fe
         (or (and (stmt-select-p q)
                  (func-expr-p fe)
                  (string-equal (func-expr-name fe) "array_agg")
                  (= (length (func-expr-args fe)) 1)
                  (let* ((a (first (func-expr-args fe)))
                         (ty (when (col-expr-p a)
                               (%pg-from-find-col-type (stmt-select-from q)
                                                       (col-expr-table a)
                                                       (col-expr-name a)
                                                       ec))))
                    (when ty
                      (if (%pg-array-type-name-p ty)
                          ty
                          (concatenate 'string ty "[]")))))
             (%pg-array-declared-type fe ec)))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (when (and ok ci (%pg-array-type-name-p (colinfo-type ci)))
         (pg-trim-ws (colinfo-type ci)))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (when (and (< ci (length tcols))
                          (%pg-array-type-name-p (colinfo-type (aref tcols ci))))
                 (pg-trim-ws (colinfo-type (aref tcols ci))))))))))
    (t nil)))

(defun %pg-array-ast-p (e ec)
  (not (null (%pg-array-declared-type e ec))))

(defun %pg-any-all-array-rhs-p (rhs-e ec)
  "True when RHS of `op ANY/ALL (rhs)' is a PG array expression or untyped literal/NULL.
Typed non-array expressions such as `'{}'::text' or `NULL::int' return NIL so callers
raise SQLSTATE 42809 matching PostgreSQL."
  (or (%pg-array-ast-p rhs-e ec)
      (and (lit-expr-p rhs-e)
           (or (stringp (lit-expr-value rhs-e))
               (eq (lit-expr-value rhs-e) :null)))))

(defun %pg-format-array-elem (v &optional bool-p)
  "Format a single SQL scalar value V as a PostgreSQL array literal element."
  (cond
    ((sql-null-p v) "NULL")
    (bool-p (if (sql-truthy-p v) "t" "f"))
    (t
     (let ((s (sql-to-text v)))
       (if (or (= (length s) 0)
               (string-equal s "NULL")
               (let ((need nil))
                 (dotimes (i (length s) need)
                   (let ((ch (char s i)))
                     (when (or (char= ch #\,) (char= ch #\{) (char= ch #\})
                               (char= ch #\") (char= ch #\\) (sql-ws-p ch))
                       (setq need t)
                       (return t))))))
           (with-output-to-string (out)
             (write-char #\" out)
             (dotimes (i (length s))
               (let ((ch (char s i)))
                 (when (or (char= ch #\\) (char= ch #\"))
                   (write-char #\\ out))
                 (write-char ch out)))
             (write-char #\" out))
           s)))))

(defun %pg-format-array-values (vals)
  "Join preformatted PG array element strings inside `{...}'."
  (with-output-to-string (out)
    (write-char #\{ out)
    (let ((first t))
      (dolist (el vals)
        (unless first (write-char #\, out))
        (setq first nil)
        (write-string el out)))
    (write-char #\} out)))

(defun %pg-parse-strict-int (s)
  "Parse signed integer from string S with no surrounding or internal whitespace."
  (let ((n (length s)))
    (when (> n 0)
      (let ((start (if (or (char= (char s 0) #\-) (char= (char s 0) #\+)) 1 0)))
        (when (and (< start n)
                   (loop for i from start below n
                         always (digit-char-p (char s i))))
          (parse-integer s))))))

(defun %pg-validate-array-bound-pair (lb ub)
  "Validate a single PG array [lb:ub] bound pair."
  (when (or (< lb -2147483648) (> lb 2147483647)
            (< ub -2147483648) (> ub 2147483647))
    (error 'sql-runtime-error :code "54000"
           :message "array bound is out of integer range"))
  (when (< ub lb)
    (error 'sql-runtime-error :code "2202E"
           :message "upper bound cannot be less than lower bound"))
  (when (= ub 2147483647)
    (error 'sql-runtime-error :code "54000"
           :message (format nil "array upper bound is too large: ~D" ub))))

(defun %pg-extract-array-bounds (s)
  "Parse optional leading 1D `[lb:ub]=' or `[ub]=' prefix from PG array literal S.
Returns (VALUES body has-bounds lb ub)."
  (let ((n (length s)))
    (if (and (> n 0) (char= (char s 0) #\[))
        (let* ((rbrack (position #\] s :start 1))
               (colon (and rbrack (position #\: s :start 1 :end rbrack)))
               (eqpos (and rbrack (position #\= s :start (1+ rbrack)))))
          (if (and rbrack eqpos
                   (loop for i from (1+ rbrack) below eqpos
                         always (sql-ws-p (char s i))))
              (if colon
                  (if (< 1 colon rbrack)
                      (let ((lb (%pg-parse-strict-int (subseq s 1 colon)))
                            (ub (%pg-parse-strict-int (subseq s (1+ colon) rbrack))))
                        (if (and lb ub)
                            (progn
                              (%pg-validate-array-bound-pair lb ub)
                              (values (pg-trim-ws (subseq s (1+ eqpos))) t lb ub))
                            (values s nil nil nil)))
                      (values s nil nil nil))
                  (let ((ub (%pg-parse-strict-int (subseq s 1 rbrack))))
                    (if ub
                        (progn
                          (%pg-validate-array-bound-pair 1 ub)
                          (values (pg-trim-ws (subseq s (1+ eqpos))) t 1 ub))
                        (values s nil nil nil))))
              (values s nil nil nil)))
        (values s nil nil nil))))

(defun %pg-extract-array-bounds-nd (s)
  "Parse optional leading multi-D `[lb:ub]...' or `[ub]...' prefix from PG array literal S.
Returns (VALUES body has-bounds bounds), where BOUNDS is a list of (lb . ub) pairs.
Raises 22P02/2202E/54000 on malformed or out-of-range bracket prefixes."
  (let ((n (length s)))
    (when (or (= n 0) (char/= (char s 0) #\[))
      (return-from %pg-extract-array-bounds-nd (values s nil nil)))
    (labels ((fail-malformed ()
               (error 'sql-runtime-error :code "22P02"
                      :message (format nil "malformed array literal: \"~A\"" s))))
      (let ((i 0)
            (bounds nil))
        (loop
          (loop while (and (< i n) (sql-ws-p (char s i))) do (incf i))
          (when (>= i n) (fail-malformed))
          (cond
            ((char= (char s i) #\[)
             (let ((rbrack (position #\] s :start (1+ i))))
               (unless rbrack (fail-malformed))
               (let ((colon (position #\: s :start (1+ i) :end rbrack))
                     (lb nil)
                     (ub nil))
                 (if colon
                     (progn
                       (unless (< (1+ i) colon rbrack) (fail-malformed))
                       (setq lb (%pg-parse-strict-int (subseq s (1+ i) colon))
                             ub (%pg-parse-strict-int (subseq s (1+ colon) rbrack))))
                     (setq lb 1
                           ub (%pg-parse-strict-int (subseq s (1+ i) rbrack))))
                 (unless (and lb ub) (fail-malformed))
                 (%pg-validate-array-bound-pair lb ub)
                 (push (cons lb ub) bounds)
                 (when (> (length bounds) 6)
                   (error 'sql-runtime-error :code "54000"
                          :message (format nil "number of array dimensions (~D) exceeds the maximum allowed (6)"
                                           (length bounds))))
                 (setq i (1+ rbrack)))))
            ((char= (char s i) #\=)
             (unless bounds (fail-malformed))
             (return (values (pg-trim-ws (subseq s (1+ i))) t (nreverse bounds))))
            (t (fail-malformed))))))))

(defun %pg-strip-array-bounds (s)
  "If S starts with a valid `[lb:ub]=' prefix, return the substring after `='."
  (multiple-value-bind (body has-bounds) (%pg-extract-array-bounds s)
    (if has-bounds body s)))

(defun %pg-flat-1d-array-literal-p (s)
  "True when trimmed string S is a `{...}' literal with no unquoted nested `{'."
  (let ((n (length s)))
    (when (and (>= n 2) (char= (char s 0) #\{) (char= (char s (1- n)) #\}))
      (let ((i 1)
            (end (1- n))
            (in-quote nil))
        (loop while (< i end) do
          (let ((ch (char s i)))
            (cond
              ((and (char= ch #\\) (< (1+ i) end))
               (incf i 2))
              ((char= ch #\")
               (setq in-quote (not in-quote))
               (incf i))
              ((and (not in-quote) (char= ch #\{))
               (return-from %pg-flat-1d-array-literal-p nil))
              (t (incf i)))))
        t))))

(defun %pg-parse-array-1d-strict (inner orig)
  "Strictly parse the inside INNER of a flat 1D PG array literal ORIG.
Rejects empty elements (`{foo,,bar}', `{1,}'), stray quotes (`{a\"b\"}', `{\"a\"b}',
`{\"a\"\"b\"}'), and unescaped braces (`{}}', `{ }}') with SQLSTATE 22P02."
  (let ((n (length inner))
        (i 0)
        (elements nil))
    (labels ((fail ()
               (error 'sql-runtime-error :code "22P02"
                      :message (format nil "malformed array literal: \"~A\"" orig))))
      (loop
        (loop while (and (< i n) (sql-ws-p (char inner i))) do (incf i))
        (when (>= i n) (fail))
        (cond
          ((char= (char inner i) #\")
           (incf i)
           (let ((acc nil)
                 (closed nil))
             (loop while (< i n) do
               (let ((ch (char inner i)))
                 (cond
                   ((and (char= ch #\\) (< (1+ i) n))
                    (push (char inner (1+ i)) acc)
                    (incf i 2))
                   ((char= ch #\\) (fail))
                   ((char= ch #\")
                    (incf i)
                    (setq closed t)
                    (return))
                   (t
                    (push ch acc)
                    (incf i)))))
             (unless closed (fail))
             (push (chars-to-string (nreverse acc)) elements))
           (loop while (and (< i n) (sql-ws-p (char inner i))) do (incf i))
           (cond
             ((>= i n) (return))
             ((char= (char inner i) #\,) (incf i))
             (t (fail))))
          (t
           (let ((acc nil)
                 (saw-escape nil))
             (loop while (and (< i n) (char/= (char inner i) #\,)) do
               (let ((ch (char inner i)))
                 (cond
                   ((and (char= ch #\\) (< (1+ i) n))
                    (setq saw-escape t)
                    (push (char inner (1+ i)) acc)
                    (incf i 2))
                   ((char= ch #\\) (fail))
                   ((or (char= ch #\") (char= ch #\{) (char= ch #\}))
                    (fail))
                   (t
                    (push ch acc)
                    (incf i)))))
             (let ((raw (pg-trim-ws (chars-to-string (nreverse acc)))))
               (when (= (length raw) 0) (fail))
               (push (if (and (not saw-escape) (string-equal raw "NULL"))
                         +sql-null+
                         raw)
                     elements)))
           (cond
             ((>= i n) (return))
             ((char= (char inner i) #\,) (incf i))
             (t (fail)))))))
    (nreverse elements)))

(defun %pg-parse-array-literal (s)
  "Parse a 1D PostgreSQL array literal string S into a list of strings / +sql-null+.
Raises SQLSTATE 22P02 if S is not a valid `{...}' literal."
  (let ((trimmed (pg-trim-ws s)))
    (multiple-value-bind (body has-bounds lb ub)
        (%pg-extract-array-bounds trimmed)
      (let ((n (length body)))
        (unless (and (>= n 2)
                     (char= (char body 0) #\{)
                     (char= (char body (1- n)) #\}))
          (error 'sql-runtime-error :code "22P02"
                 :message (format nil "malformed array literal: \"~A\"" s)))
        (let* ((inner (pg-trim-ws (subseq body 1 (1- n))))
               (elems (if (= (length inner) 0)
                          nil
                          (%pg-parse-array-1d-strict inner s))))
          (when has-bounds
            (when (or (null elems) (/= (1+ (- ub lb)) (length elems)))
              (error 'sql-runtime-error :code "22P02"
                     :message (format nil "malformed array literal: \"~A\"" s))))
          elems)))))

(defun %pg-format-array-float (x)
  "Format float X (or canonical PG special float string) as PG array text:
integral finite values omit trailing `.0'."
  (cond
    ((pg-special-float-kind x) x)
    ((and (floatp x)
          (finite-double-p x)
          (<= (abs x) 9007199254740992.0d0)
          (= x (float (truncate x) 1.0d0)))
     (write-to-string (truncate x)))
    (t (sql-to-text x))))

(defun %pg-parse-numeric-parts (s &optional (type-name "numeric"))
  "Strictly parse PG numeric string S into normalized scientific form without float loss.
Returns (VALUES kind sign sig-digits dec-exp), where kind is one of
:nan, :pos-inf, :neg-inf, :zero, or :dec (sig-digits has no leading/trailing zeros)."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (i 0)
         (neg nil)
         (int-start 0)
         (int-end 0)
         (frac-start 0)
         (frac-end 0)
         (exp-val 0))
    (labels ((fail ()
               (error 'sql-runtime-error :code "22P02"
                      :message (format nil "invalid input syntax for type ~A: \"~A\""
                                       type-name s))))
      (when (= n 0) (fail))
      (let ((low (string-downcase trimmed)))
        (cond ((or (string= low "nan") (string= low "+nan") (string= low "-nan"))
               (return-from %pg-parse-numeric-parts (values :nan 0 "" 0)))
              ((or (string= low "infinity") (string= low "+infinity")
                   (string= low "inf") (string= low "+inf"))
               (return-from %pg-parse-numeric-parts (values :pos-inf 0 "" 0)))
              ((or (string= low "-infinity") (string= low "-inf"))
               (return-from %pg-parse-numeric-parts (values :neg-inf 0 "" 0)))))
      (when (or (char= (char trimmed i) #\-) (char= (char trimmed i) #\+))
        (setq neg (char= (char trimmed i) #\-))
        (incf i))
      (setq int-start i)
      (loop while (and (< i n) (digit-char-p (char trimmed i))) do (incf i))
      (setq int-end i)
      (when (and (< i n) (char= (char trimmed i) #\.))
        (incf i)
        (setq frac-start i)
        (loop while (and (< i n) (digit-char-p (char trimmed i))) do (incf i))
        (setq frac-end i))
      (when (and (= int-start int-end) (= frac-start frac-end))
        (fail))
      (when (and (< i n) (or (char= (char trimmed i) #\e) (char= (char trimmed i) #\E)))
        (incf i)
        (let ((es 1)
              (estart i))
          (when (and (< i n) (or (char= (char trimmed i) #\+) (char= (char trimmed i) #\-)))
            (when (char= (char trimmed i) #\-) (setq es -1))
            (incf i)
            (setq estart i))
          (loop while (and (< i n) (digit-char-p (char trimmed i))) do (incf i))
          (when (= estart i) (fail))
          (setq exp-val (* es (parse-integer (subseq trimmed estart i))))))
      (when (/= i n) (fail))
      (let* ((raw (concatenate 'string
                               (subseq trimmed int-start int-end)
                               (subseq trimmed frac-start frac-end)))
             (rlen (length raw))
             (frac-len (- frac-end frac-start))
             (nz1 (position-if (lambda (c) (char/= c #\0)) raw)))
        (unless nz1
          (return-from %pg-parse-numeric-parts (values :zero 0 "0" 0)))
        (let* ((nz2 (position-if (lambda (c) (char/= c #\0)) raw :from-end t))
               (sig (subseq raw nz1 (1+ nz2)))
               (dec-exp (+ (- rlen nz1 1) (- frac-len) exp-val)))
          (values :dec (if neg -1 1) sig dec-exp))))))

(defun %pg-format-array-numeric (s &optional (type-name "numeric"))
  "Validate and format PG numeric array element string S while preserving exact precision."
  (multiple-value-bind (kind sign sig dec-exp) (%pg-parse-numeric-parts s type-name)
    (case kind
      (:nan "NaN")
      (:pos-inf "Infinity")
      (:neg-inf "-Infinity")
      (t
       (let* ((trimmed (pg-trim-ws s))
              (has-exp (or (position #\e trimmed) (position #\E trimmed))))
         (cond
           ((and (not has-exp))
            (let* ((body (if (and (> (length trimmed) 0) (char= (char trimmed 0) #\+))
                             (subseq trimmed 1)
                             trimmed))
                   (neg (and (> (length body) 0) (char= (char body 0) #\-)))
                   (unsigned (if neg (subseq body 1) body))
                   (dot (position #\. unsigned))
                   (ip (if dot (subseq unsigned 0 dot) unsigned))
                   (fp (if dot (subseq unsigned (1+ dot)) ""))
                   (nz (position-if (lambda (c) (char/= c #\0)) ip))
                   (norm-ip (if nz (subseq ip nz) "0"))
                   (sign-s (if (and neg (not (eq kind :zero))) "-" "")))
              (if (> (length fp) 0)
                  (concatenate 'string sign-s norm-ip "." fp)
                  (concatenate 'string sign-s norm-ip))))
           ((eq kind :zero) "0")
           ((<= (abs dec-exp) 1000)
            (let ((slen (length sig))
                  (sign-s (if (< sign 0) "-" "")))
              (cond
                ((>= dec-exp (1- slen))
                 (concatenate 'string sign-s sig
                              (make-string (- dec-exp (1- slen)) :initial-element #\0)))
                ((>= dec-exp 0)
                 (let ((split (1+ dec-exp)))
                   (concatenate 'string sign-s (subseq sig 0 split) "." (subseq sig split))))
                (t
                 (concatenate 'string sign-s "0."
                              (make-string (- -1 dec-exp) :initial-element #\0)
                              sig)))))
           (t trimmed)))))))

(defun %pg-compare-numeric-strings (s1 s2)
  "Exact PG total-order comparison (-1, 0, 1) for numeric strings S1 and S2.
Matches PG numeric ordering: -Infinity < negative < 0 < positive < Infinity < NaN, NaN = NaN."
  (multiple-value-bind (k1 sgn1 sig1 e1) (%pg-parse-numeric-parts s1 "numeric")
    (multiple-value-bind (k2 sgn2 sig2 e2) (%pg-parse-numeric-parts s2 "numeric")
      (labels ((nrank (k sgn)
                 (case k
                   (:neg-inf 0)
                   (:dec (if (< sgn 0) 1 3))
                   (:zero 2)
                   (:pos-inf 4)
                   (:nan 5))))
        (let ((r1 (nrank k1 sgn1))
              (r2 (nrank k2 sgn2)))
          (cond
            ((< r1 r2) -1)
            ((> r1 r2) 1)
            ((member r1 '(0 2 4 5)) 0)
            (t
             (let ((mag (cond
                          ((< e1 e2) -1)
                          ((> e1 e2) 1)
                          ((string< sig1 sig2) -1)
                          ((string> sig1 sig2) 1)
                          (t 0))))
               (if (= r1 1) (- mag) mag)))))))))

(defun %pg-compare-float-values (v1 v2)
  "PG total-order comparison (-1, 0, 1) for floats and canonical special float strings."
  (labels ((frank (v)
             (let ((k (pg-special-float-kind v)))
               (cond ((eq k :neg-inf) 0)
                     ((eq k :pos-inf) 2)
                     ((eq k :nan) 3)
                     (t 1)))))
    (let ((r1 (frank v1))
          (r2 (frank v2)))
      (cond
        ((< r1 r2) -1)
        ((> r1 r2) 1)
        ((/= r1 1) 0)
        ((< v1 v2) -1)
        ((> v1 v2) 1)
        (t 0)))))

(defun %pg-name-type-name-p (ty)
  (and (stringp ty)
       (string= (string-upcase (pg-trim-ws ty)) "NAME")))

(defun %pg-interval-type-name-p (ty)
  (when (stringp ty)
    (let* ((u (string-upcase (pg-trim-ws ty)))
           (paren (position #\( u))
           (base (if paren (pg-trim-ws (subseq u 0 paren)) u)))
      (string= base "INTERVAL"))))

(defun %pg-datetime-type-name-p (ty)
  (and (stringp ty)
       (member (string-upcase (pg-trim-ws ty))
               '("TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE"
                 "TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE"
                 "DATE")
               :test #'string=)))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL NUMERIC(p,s) / ROUND / TIMETZ / INTERVAL helpers
;;;; ---------------------------------------------------------------------------

(defun %pg-collapse-ascii-ws (s)
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed))
         (acc nil)
         (in-ws nil))
    (dotimes (i n (coerce (nreverse acc) 'string))
      (let ((c (char trimmed i)))
        (if (sql-ws-p c)
            (unless in-ws
              (push #\Space acc)
              (setq in-ws t))
            (progn
              (push c acc)
              (setq in-ws nil)))))))

(defun %pg-parse-numeric-cast-type (ty)
  "If TY is NUMERIC/DECIMAL (optionally with (p) or (p,s)), return
(VALUES T has-typmod-p precision scale), else NIL."
  (when (stringp ty)
    (let* ((u (%pg-collapse-ascii-ws (string-upcase ty)))
           (paren (position #\( u)))
      (if (null paren)
          (when (or (string= u "NUMERIC") (string= u "DECIMAL"))
            (values t nil nil nil))
          (let ((close (position #\) u :start (1+ paren))))
            (when (and close (= close (1- (length u))))
              (let ((base (pg-trim-ws (subseq u 0 paren)))
                    (inner (pg-trim-ws (subseq u (1+ paren) close))))
                (when (and (or (string= base "NUMERIC") (string= base "DECIMAL"))
                           (> (length inner) 0))
                  (let ((comma (position #\, inner)))
                    (if comma
                        (let ((ps (pg-trim-ws (subseq inner 0 comma)))
                              (ss (pg-trim-ws (subseq inner (1+ comma)))))
                          (when (and (> (length ps) 0) (every #'digit-char-p ps)
                                     (> (length ss) 0)
                                     (let ((s0 (if (or (char= (char ss 0) #\+)
                                                       (char= (char ss 0) #\-))
                                                   1 0)))
                                       (and (< s0 (length ss))
                                            (every #'digit-char-p (subseq ss s0)))))
                            (values t t (parse-integer ps) (parse-integer ss))))
                        (when (every #'digit-char-p inner)
                          (values t t (parse-integer inner) 0))))))))))))

(defun %pg-number-to-decimal-parts (v)
  "Convert numeric SQL value V (int, float, or string) to
(VALUES kind sign sig dec-exp) via %PG-PARSE-NUMERIC-PARTS."
  (cond
    ((stringp v) (%pg-parse-numeric-parts v "numeric"))
    ((integerp v)
     (if (zerop v)
         (values :zero 0 "0" 0)
         (let* ((sgn (if (< v 0) -1 1))
                (raw (write-to-string (abs v)))
                (nz2 (position-if (lambda (c) (char/= c #\0)) raw :from-end t))
                (sig (subseq raw 0 (1+ nz2))))
           (values :dec sgn sig (1- (length raw))))))
    ((floatp v)
     (cond
       ((/= v v) (values :nan 0 "" 0))
       ((/= (- v v) 0.0d0) (values (if (> v 0.0d0) :pos-inf :neg-inf) 0 "" 0))
       ((zerop v) (values :zero 0 "0" 0))
       (t (%pg-parse-numeric-parts (format nil "~F" v) "numeric"))))
    ((sql-blob-p v) (%pg-parse-numeric-parts (utf8-to-string v) "numeric"))
    (t (error 'sql-runtime-error :code "22P02"
              :message (format nil "invalid input syntax for type numeric: \"~A\"" v)))))

(defun %pg-round-decimal-parts (kind sign sig dec-exp target-scale)
  "Round decimal (KIND SIGN SIG DEC-EXP) half-away-from-zero to TARGET-SCALE fractional digits.
Returns (VALUES rounded-kind rounded-sign rounded-mag-int target-scale msb-exp)."
  (when (or (> target-scale 16383) (< target-scale -1000))
    (error 'sql-runtime-error :code "22003"
           :message (format nil "NUMERIC scale ~D is out of range" target-scale)))
  (case kind
    ((:nan :pos-inf :neg-inf) (values kind sign 0 target-scale 0))
    (:zero (values :zero 0 0 target-scale 0))
    (t
     (let* ((slen (length sig))
            (lsd-exp (- dec-exp (1- slen)))
            (target-lsd-exp (- target-scale))
            (drop (- target-lsd-exp lsd-exp))
            (q 0))
       (cond
         ((<= drop 0)
          (setq q (* (parse-integer sig) (expt 10 (- drop)))))
         ((> drop slen)
          (setq q 0))
         (t
          (let* ((mag (parse-integer sig))
                 (divisor (expt 10 drop))
                 (quot (truncate mag divisor))
                 (remv (rem mag divisor))
                 (half (truncate divisor 2)))
            (setq q (if (>= remv half) (1+ quot) quot)))))
       (if (zerop q)
           (values :zero 0 0 target-scale 0)
           (let ((qlen (length (write-to-string q))))
             (values :dec sign q target-scale (+ target-lsd-exp (1- qlen)))))))))

(defun %pg-format-rounded-decimal (kind sign mag target-scale)
  "Format rounded decimal (KIND SIGN MAG TARGET-SCALE) as canonical plain decimal string."
  (case kind
    (:nan "NaN")
    (:pos-inf "Infinity")
    (:neg-inf "-Infinity")
    (:zero
     (if (<= target-scale 0)
         "0"
         (concatenate 'string "0." (make-string target-scale :initial-element #\0))))
    (t
     (let* ((sign-s (if (< sign 0) "-" ""))
            (qstr (write-to-string mag))
            (qlen (length qstr)))
       (cond
         ((<= target-scale 0)
          (concatenate 'string sign-s qstr
                       (make-string (- target-scale) :initial-element #\0)))
         ((> qlen target-scale)
          (let ((split (- qlen target-scale)))
            (concatenate 'string sign-s (subseq qstr 0 split) "." (subseq qstr split))))
         (t
          (concatenate 'string sign-s "0."
                       (make-string (- target-scale qlen) :initial-element #\0)
                       qstr)))))))

(defun %pg-cast-numeric (v has-typmod-p p s)
  "Evaluate PostgreSQL CAST(V AS NUMERIC) or CAST(V AS NUMERIC(P,S))."
  (when (sql-null-p v)
    (return-from %pg-cast-numeric +sql-null+))
  (cond
    ((not has-typmod-p)
     (if (stringp v)
         (multiple-value-bind (kind sign sig dec-exp) (%pg-parse-numeric-parts v "numeric")
           (declare (ignore sign))
           (case kind
             (:nan "NaN")
             (:pos-inf "Infinity")
             (:neg-inf "-Infinity")
             (t
              (if (or (> (length sig) 15)
                      (> (abs dec-exp) 300))
                  (%pg-format-array-numeric v "numeric")
                  (sql-cast v "NUMERIC")))))
         (sql-cast v "NUMERIC")))
    (t
     (when (or (< p 1) (> p 1000))
       (error 'sql-runtime-error :code "22023"
              :message (format nil "NUMERIC precision ~D must be between 1 and 1000" p)))
     (multiple-value-bind (kind sign sig dec-exp) (%pg-number-to-decimal-parts v)
       (when (or (eq kind :pos-inf) (eq kind :neg-inf))
         (error 'sql-runtime-error :code "22003"
                :message "numeric field overflow"))
       (when (eq kind :nan)
         (return-from %pg-cast-numeric "NaN"))
       (multiple-value-bind (rk rs rmag rscale msb-exp)
           (%pg-round-decimal-parts kind sign sig dec-exp s)
         (when (and (eq rk :dec) (>= msb-exp (- p s)))
           (error 'sql-runtime-error :code "22003"
                  :message "numeric field overflow"))
         (%pg-format-rounded-decimal rk rs rmag rscale))))))

(defun %pg-float-only-ast-p (e ec)
  "True when AST expression E is provably PostgreSQL float4/float8 (not numeric/int)."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (%pg-float-only-array-type-p (cast-expr-type e)))
    ((and (unary-expr-p e) (member (unary-expr-op e) '(:neg :pos :plus)))
     (%pg-float-only-ast-p (unary-expr-arg e) ec))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (and ok ci (colinfo-type ci) (%pg-float-only-array-type-p (colinfo-type ci)))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (and (< ci (length tcols))
                    (%pg-float-only-array-type-p (colinfo-type (aref tcols ci))))))))))
    (t nil)))

(defun %pg-int-cast-type-name-p (ty)
  "True when TY denotes a PostgreSQL signed integer cast target."
  (and (stringp ty)
       (member (string-upcase (pg-trim-ws ty))
               '("INTEGER" "INT" "INT2" "INT4" "INT8"
                 "BIGINT" "SMALLINT" "SERIAL" "BIGSERIAL" "SMALLSERIAL")
               :test #'string=)))

(defun %pg-numeric-ast-p (e ec)
  "True when AST expression E is provably PostgreSQL NUMERIC/DECIMAL (not float4/float8)."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (and (%pg-parse-numeric-cast-type (cast-expr-type e)) t))
    ((and (unary-expr-p e) (member (unary-expr-op e) '(:neg :pos :plus :abs)))
     (%pg-numeric-ast-p (unary-expr-arg e) ec))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e)))
           (args (func-expr-args e)))
       (cond
         ((string= fn "nullif")
          (and args (%pg-numeric-ast-p (first args) ec)))
         ((member fn '("coalesce" "ifnull") :test #'string=)
          (and (some (lambda (a) (%pg-numeric-ast-p a ec)) args)
               (not (some (lambda (a) (%pg-float-only-ast-p a ec)) args))))
         (t nil))))
    ((case-expr-p e)
     (let ((branches (append (mapcar #'cdr (case-expr-whens e))
                             (when (case-expr-else e) (list (case-expr-else e))))))
       (and (some (lambda (b) (%pg-numeric-ast-p b ec)) branches)
            (not (some (lambda (b) (%pg-float-only-ast-p b ec)) branches)))))
    ((case-node-p e)
     (let* ((has-op (not (null (case-node-operand e))))
            (branches (append (mapcar (lambda (w) (if has-op (second w) (cdr w)))
                                      (case-node-whens e))
                              (when (case-node-else e) (list (case-node-else e))))))
       (and (some (lambda (b) (%pg-numeric-ast-p b ec)) branches)
            (not (some (lambda (b) (%pg-float-only-ast-p b ec)) branches)))))
    ((subquery-expr-p e)
     (let ((fe (%pg-subquery-first-expr (subquery-expr-query e))))
       (and fe (%pg-numeric-ast-p fe ec))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (and ok ci (colinfo-type ci) (%pg-parse-numeric-cast-type (colinfo-type ci)) t)))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (and (< ci (length tcols))
                    (colinfo-type (aref tcols ci))
                    (%pg-parse-numeric-cast-type (colinfo-type (aref tcols ci)))
                    t)))))))
    (t nil)))

(defun %pg-cast-numeric-to-int (v ty)
  "Cast PostgreSQL NUMERIC value V to integer type TY with half-away-from-zero rounding."
  (when (sql-null-p v)
    (return-from %pg-cast-numeric-to-int +sql-null+))
  (let* ((u (string-upcase (pg-trim-ws ty)))
         (pg-ty (pg-int-type-name u)))
    (multiple-value-bind (kind sign sig dec-exp) (%pg-number-to-decimal-parts v)
      (when (eq kind :nan)
        (error 'sql-runtime-error :code "0A000"
               :message (format nil "cannot convert NaN to ~A" pg-ty)))
      (when (or (eq kind :pos-inf) (eq kind :neg-inf))
        (error 'sql-runtime-error :code "0A000"
               :message (format nil "cannot convert infinity to ~A" pg-ty)))
      (multiple-value-bind (rk rs rmag rscale msb-exp)
          (%pg-round-decimal-parts kind sign sig dec-exp 0)
        (declare (ignore rscale msb-exp))
        (let ((iv (if (eq rk :zero) 0 (* rs rmag))))
          (pg-int-cast-result iv u))))))

(defun %pg-eval-pg-round (args ec)
  "Evaluate PostgreSQL ROUND(x) or ROUND(x, n) matching PG 17.12 semantics."
  (when (or (< (length args) 1) (> (length args) 2))
    (wrong-arg-count "round"))
  (let* ((arg0 (first args))
         (v (eval-expr arg0 ec))
         (has-scale (= (length args) 2))
         (n-raw (when has-scale (eval-expr (second args) ec))))
    (when (or (sql-null-p v) (and has-scale (sql-null-p n-raw)))
      (return-from %pg-eval-pg-round +sql-null+))
    (when (and (not has-scale) (%pg-float-only-ast-p arg0 ec))
      (let ((sf (pg-special-float-kind v)))
        (when sf (return-from %pg-eval-pg-round (pg-special-float-string sf))))
      (let ((x (sql-to-float v)))
        (unless (finite-double-p x)
          (return-from %pg-eval-pg-round v))
        (return-from %pg-eval-pg-round
          (if (<= (abs x) 9007199254740992.0d0)
              (let ((r (float (round x) 1.0d0)))
                (if (and (= r 0.0d0) (< x 0.0d0))
                    -0.0d0
                    (pg-maybe-int r)))
              (fround x)))))
    (let ((n (if has-scale (sql-to-integer n-raw) 0)))
      (multiple-value-bind (kind sign sig dec-exp) (%pg-number-to-decimal-parts v)
        (case kind
          (:nan "NaN")
          (:pos-inf "Infinity")
          (:neg-inf "-Infinity")
          (t
           (multiple-value-bind (rk rs rmag rscale msb-exp)
               (%pg-round-decimal-parts kind sign sig dec-exp n)
             (declare (ignore msb-exp))
             (cond
               ((eq rk :zero)
                (if (<= rscale 0) 0 (%pg-format-rounded-decimal rk rs 0 rscale)))
               ((<= rscale 0)
                (let ((val (* rs rmag (expt 10 (- rscale)))))
                  (if (and (>= val +sql-int64-min+) (<= val +sql-int64-max+))
                      val
                      (%pg-format-rounded-decimal rk rs rmag rscale))))
               (t
                (let* ((fstr (%pg-format-rounded-decimal rk rs rmag rscale))
                       (mag-str (write-to-string rmag)))
                  (if (and (<= (length mag-str) 15)
                           (/= (rem rmag 10) 0))
                      (pg-decimal-parts-to-float (* rs rmag) rscale)
                      fstr)))))))))))

(defun %pg-timetz-type-precision (ty)
  "If TY denotes TIMETZ / TIME[(p)] WITH TIME ZONE, return (VALUES T precision-or-nil)."
  (when (stringp ty)
    (let* ((u (%pg-collapse-ascii-ws (string-upcase ty)))
           (paren (position #\( u)))
      (if (null paren)
          (when (or (string= u "TIMETZ") (string= u "TIME WITH TIME ZONE"))
            (values t nil))
          (let ((close (position #\) u :start (1+ paren))))
            (when close
              (let* ((before (%pg-collapse-ascii-ws (subseq u 0 paren)))
                     (inner (pg-trim-ws (subseq u (1+ paren) close)))
                     (after (%pg-collapse-ascii-ws (subseq u (1+ close)))))
                (when (and (or (and (string= before "TIMETZ") (= (length after) 0))
                               (and (string= before "TIME") (string= after "WITH TIME ZONE")))
                           (> (length inner) 0)
                           (every #'digit-char-p inner))
                  (let ((p (parse-integer inner)))
                    (values t (max 0 (min 6 p))))))))))))

(defun %pg-parse-timetz-parts (s)
  "Parse PostgreSQL TIMETZ string S into (VALUES hh mm ss frac-us tz-sign tz-h tz-m tz-s)."
  (let* ((trimmed (pg-trim-ws s))
         (n (length trimmed)))
    (labels ((fail22007 ()
               (error 'sql-runtime-error :code "22007"
                      :message (format nil "invalid input syntax for type time with time zone: \"~A\"" s)))
             (fail22008 ()
               (error 'sql-runtime-error :code "22008"
                      :message (format nil "date/time field value out of range: \"~A\"" s))))
      (when (= n 0) (fail22007))
      (when (string-equal trimmed "allballs")
        (return-from %pg-parse-timetz-parts (values 0 0 0 0 1 0 0 0)))
      (let ((time-part trimmed)
            (tz-sign 1) (tz-h 0) (tz-m 0) (tz-s 0))
        (cond
          ((char-equal (char trimmed (1- n)) #\Z)
           (setq time-part (pg-trim-ws (subseq trimmed 0 (1- n)))))
          ((let ((sp (position #\Space trimmed :from-end t)))
             (when (and sp (> sp 0) (< (1+ sp) n)
                        (loop for k from (1+ sp) below n always (alpha-char-p (char trimmed k))))
               (let ((abbr (string-upcase (subseq trimmed (1+ sp)))))
                 (unless (member abbr '("UTC" "GMT" "Z") :test #'string=)
                   (fail22007))
                 (setq time-part (pg-trim-ws (subseq trimmed 0 sp)))
                 t))))
          (t
           (let ((tz-pos (position-if (lambda (c) (or (char= c #\+) (char= c #\-)))
                                      trimmed :start 1)))
             (when tz-pos
               (setq tz-sign (if (char= (char trimmed tz-pos) #\-) -1 1))
               (let* ((tz (subseq trimmed (1+ tz-pos)))
                      (tz-len (length tz)))
                 (when (= tz-len 0) (fail22007))
                 (let ((c1 (position #\: tz)))
                   (cond
                     (c1
                      (let* ((c2 (position #\: tz :start (1+ c1)))
                             (hs (subseq tz 0 c1))
                             (ms (subseq tz (1+ c1) (or c2 tz-len)))
                             (ss (when c2 (subseq tz (1+ c2)))))
                        (unless (and (> (length hs) 0) (every #'digit-char-p hs)
                                     (= (length ms) 2) (every #'digit-char-p ms)
                                     (or (null ss) (and (= (length ss) 2) (every #'digit-char-p ss))))
                          (fail22007))
                        (setq tz-h (parse-integer hs)
                              tz-m (parse-integer ms)
                              tz-s (if ss (parse-integer ss) 0))))
                     ((<= tz-len 6)
                      (unless (and (every #'digit-char-p tz)
                                   (or (= tz-len 2) (= tz-len 4) (= tz-len 6)))
                        (fail22007))
                      (setq tz-h (parse-integer tz :end 2)
                            tz-m (if (>= tz-len 4) (parse-integer tz :start 2 :end 4) 0)
                            tz-s (if (= tz-len 6) (parse-integer tz :start 4 :end 6) 0)))
                     (t (fail22007)))
                   (when (or (> tz-h 15) (> tz-m 59) (> tz-s 59))
                     (error 'sql-runtime-error :code "22008"
                            :message "time zone displacement out of range")))
                 (setq time-part (pg-trim-ws (subseq trimmed 0 tz-pos))))))))
        (let ((tlen (length time-part)))
          (when (= tlen 0) (fail22007))
          (let ((c1 (position #\: time-part))
                (hh 0) (mm 0) (ss 0) (frac-str nil))
            (if c1
                (let* ((c2 (position #\: time-part :start (1+ c1)))
                       (hs (subseq time-part 0 c1))
                       (ms (subseq time-part (1+ c1) (or c2 tlen)))
                       (sraw (when c2 (subseq time-part (1+ c2))))
                       (dot (when sraw (position #\. sraw)))
                       (ss-part (if dot (subseq sraw 0 dot) sraw))
                       (frac (when dot (subseq sraw (1+ dot)))))
                  (unless (and (<= 1 (length hs) 2) (every #'digit-char-p hs)
                               (= (length ms) 2) (every #'digit-char-p ms)
                               (or (null ss-part) (and (= (length ss-part) 2) (every #'digit-char-p ss-part)))
                               (or (null frac) (and (> (length frac) 0) (every #'digit-char-p frac))))
                    (fail22007))
                  (setq hh (parse-integer hs)
                        mm (parse-integer ms)
                        ss (if ss-part (parse-integer ss-part) 0)
                        frac-str frac))
                (let* ((dot (position #\. time-part))
                       (core (if dot (subseq time-part 0 dot) time-part))
                       (frac (when dot (subseq time-part (1+ dot))))
                       (clen (length core)))
                  (unless (and (every #'digit-char-p core)
                               (or (= clen 4) (= clen 6))
                               (or (null frac) (and (> (length frac) 0) (every #'digit-char-p frac))))
                    (fail22007))
                  (setq hh (parse-integer core :end 2)
                        mm (parse-integer core :start 2 :end 4)
                        ss (if (= clen 6) (parse-integer core :start 4 :end 6) 0)
                        frac-str frac)))
            (let ((has-frac-nz (and frac-str (position-if (lambda (c) (char/= c #\0)) frac-str))))
              (when (or (> hh 24) (> mm 59) (> ss 59)
                        (and (= hh 24) (or (/= mm 0) (/= ss 0) has-frac-nz)))
                (fail22008)))
            (let ((frac-us 0))
              (when frac-str
                (let ((flen (length frac-str)))
                  (cond
                    ((<= flen 6)
                     (setq frac-us (* (parse-integer frac-str) (expt 10 (- 6 flen)))))
                    (t
                     (setq frac-us (parse-integer frac-str :end 6))
                     (when (char>= (char frac-str 6) #\5)
                       (incf frac-us))))))
              (let ((total-us (+ (* (+ (* hh 3600) (* mm 60) ss) 1000000) frac-us)))
                (when (> total-us 86400000000)
                  (setq total-us 86400000000))
                (let* ((tot-s (truncate total-us 1000000))
                       (fus (rem total-us 1000000))
                       (nh (truncate tot-s 3600))
                       (nm (truncate (rem tot-s 3600) 60))
                       (ns (rem tot-s 60)))
                  (values nh nm ns fus tz-sign tz-h tz-m tz-s))))))))))

(defun %pg-round-timetz-us (hh mm ss frac-us precision)
  "Round time (HH MM SS FRAC-US) half-away-from-zero to PRECISION (0..6) fractional digits."
  (if (or (null precision) (>= precision 6))
      (values hh mm ss frac-us)
      (let* ((total-us (+ (* (+ (* hh 3600) (* mm 60) ss) 1000000) frac-us))
             (step (expt 10 (- 6 precision)))
             (q (truncate total-us step))
             (r (rem total-us step))
             (rounded-us (min 86400000000 (* (if (>= r (truncate step 2)) (1+ q) q) step)))
             (tot-s (truncate rounded-us 1000000)))
        (values (truncate tot-s 3600)
                (truncate (rem tot-s 3600) 60)
                (rem tot-s 60)
                (rem rounded-us 1000000)))))

(defun %pg-format-timetz-canon (hh mm ss frac-us tz-sign tz-h tz-m tz-s)
  "Render parsed TIMETZ parts into canonical PostgreSQL ISO text."
  (let* ((base (format nil "~2,'0D:~2,'0D:~2,'0D" hh mm ss))
         (frac-part (if (= frac-us 0)
                        ""
                        (concatenate 'string "."
                                     (string-right-trim '(#\0) (format nil "~6,'0D" frac-us)))))
         (tz-sgn (if (and (< tz-sign 0) (or (> tz-h 0) (> tz-m 0) (> tz-s 0))) "-" "+"))
         (tz-part (cond
                    ((and (= tz-m 0) (= tz-s 0))
                     (format nil "~A~2,'0D" tz-sgn tz-h))
                    ((= tz-s 0)
                     (format nil "~A~2,'0D:~2,'0D" tz-sgn tz-h tz-m))
                    (t
                     (format nil "~A~2,'0D:~2,'0D:~2,'0D" tz-sgn tz-h tz-m tz-s)))))
    (concatenate 'string base frac-part tz-part)))

(defun %pg-cast-timetz (inner v precision ec)
  "Evaluate PostgreSQL CAST(V AS TIME[(precision)] WITH TIME ZONE)."
  (when (sql-null-p v)
    (return-from %pg-cast-timetz +sql-null+))
  (when (or (integerp v) (floatp v) (%pg-bool-ast-p inner ec) (sql-blob-p v))
    (let ((src-ty (cond ((%pg-bool-ast-p inner ec) "boolean")
                        ((integerp v) "integer")
                        ((floatp v) "double precision")
                        ((sql-blob-p v) "bytea")
                        (t "unknown"))))
      (error 'sql-runtime-error :code "42846"
             :message (format nil "cannot cast type ~A to time with time zone" src-ty))))
  (multiple-value-bind (hh mm ss fus tz-sign tz-h tz-m tz-s)
      (%pg-parse-timetz-parts (sql-to-text v))
    (multiple-value-bind (rh rm rs rfus)
        (%pg-round-timetz-us hh mm ss fus precision)
      (%pg-format-timetz-canon rh rm rs rfus tz-sign tz-h tz-m tz-s))))

(defun %pg-compare-timetz-strings (s1 s2)
  "Compare two PG TIMETZ strings S1 and S2 by UTC-normalized instant, then zone (-1, 0, 1)."
  (multiple-value-bind (h1 m1 sc1 f1 sg1 th1 tm1 ts1) (%pg-parse-timetz-parts s1)
    (multiple-value-bind (h2 m2 sc2 f2 sg2 th2 tm2 ts2) (%pg-parse-timetz-parts s2)
      (let* ((loc1 (+ (* (+ (* h1 3600) (* m1 60) sc1) 1000000) f1))
             (loc2 (+ (* (+ (* h2 3600) (* m2 60) sc2) 1000000) f2))
             (off1 (* sg1 (+ (* th1 3600) (* tm1 60) ts1) 1000000))
             (off2 (* sg2 (+ (* th2 3600) (* tm2 60) ts2) 1000000))
             (utc1 (- loc1 off1))
             (utc2 (- loc2 off2)))
        (cond ((< utc1 utc2) -1)
              ((> utc1 utc2) 1)
              ;; PG timetz stores zone = -offset; larger zone (smaller +offset) sorts higher.
              ((> off1 off2) -1)
              ((< off1 off2) 1)
              (t 0))))))

(defun %pg-truncate-utf8-bytes (s max-bytes)
  "Truncate string S to at most MAX-BYTES UTF-8 octets on a character boundary."
  (let ((n (length s))
        (total 0)
        (i 0))
    (loop while (< i n) do
      (let* ((c (char-code (char s i)))
             (w (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4))))
        (when (> (+ total w) max-bytes)
          (return-from %pg-truncate-utf8-bytes (subseq s 0 i)))
        (incf total w)
        (incf i)))
    s))

(defun %pg-parse-interval-decimal (tok)
  "Parse signed integer or decimal number from TOK, returning an exact rational or NIL."
  (let ((n (length tok))
        (i 0)
        (neg nil))
    (when (= n 0) (return-from %pg-parse-interval-decimal nil))
    (when (or (char= (char tok 0) #\+) (char= (char tok 0) #\-))
      (setq neg (char= (char tok 0) #\-))
      (incf i))
    (when (>= i n) (return-from %pg-parse-interval-decimal nil))
    (let ((int-start i)
          (frac-start nil)
          (frac-end nil))
      (loop while (and (< i n) (digit-char-p (char tok i))) do (incf i))
      (when (and (< i n) (char= (char tok i) #\.))
        (incf i)
        (setq frac-start i)
        (loop while (and (< i n) (digit-char-p (char tok i))) do (incf i))
        (setq frac-end i))
      (when (or (/= i n)
                (and (= int-start (if frac-start (1- frac-start) i))
                     (or (null frac-start) (= frac-start frac-end))))
        (return-from %pg-parse-interval-decimal nil))
      (let* ((int-s (subseq tok int-start (if frac-start (1- frac-start) i)))
             (frac-s (if frac-start (subseq tok frac-start frac-end) ""))
             (ip (if (> (length int-s) 0) (parse-integer int-s) 0))
             (fp (if (> (length frac-s) 0)
                     (/ (parse-integer frac-s) (expt 10 (length frac-s)))
                     0))
             (mag (+ ip fp)))
        (if neg (- mag) mag)))))

(defun %pg-parse-interval-hms (tok)
  "Parse [+/-]HH:MM[:SS[.fff]] into signed integer microseconds, or NIL."
  (let ((n (length tok))
        (i 0)
        (neg nil))
    (when (= n 0) (return-from %pg-parse-interval-hms nil))
    (when (or (char= (char tok 0) #\+) (char= (char tok 0) #\-))
      (setq neg (char= (char tok 0) #\-))
      (incf i))
    (let ((parts nil)
          (cur-start i))
      (loop while (< i n) do
        (let ((ch (char tok i)))
          (cond
            ((char= ch #\:)
             (push (subseq tok cur-start i) parts)
             (incf i)
             (setq cur-start i))
            (t (incf i)))))
      (push (subseq tok cur-start n) parts)
      (setq parts (nreverse parts))
      (unless (or (= (length parts) 2) (= (length parts) 3))
        (return-from %pg-parse-interval-hms nil))
      (let ((h-s (first parts))
            (m-s (second parts))
            (s-s (third parts)))
        (unless (and (> (length h-s) 0) (every #'digit-char-p h-s)
                     (> (length m-s) 0) (every #'digit-char-p m-s))
          (return-from %pg-parse-interval-hms nil))
        (let ((hh (parse-integer h-s))
              (mm (parse-integer m-s))
              (sec-rat 0))
          (when s-s
            (let ((r (%pg-parse-interval-decimal s-s)))
              (unless (and r (>= r 0))
                (return-from %pg-parse-interval-hms nil))
              (setq sec-rat r)))
          (when (>= mm 60)
            (return-from %pg-parse-interval-hms nil))
          (let ((tot-us (+ (* hh 3600000000)
                           (* mm 60000000)
                           (round (* sec-rat 1000000)))))
            (if neg (- tot-us) tot-us)))))))

(defun %pg-parse-interval-ym (tok)
  "Parse SQL-standard [+-]Y-M into signed integer months, or NIL."
  (let ((n (length tok))
        (i 0)
        (neg nil))
    (when (= n 0) (return-from %pg-parse-interval-ym nil))
    (when (or (char= (char tok 0) #\+) (char= (char tok 0) #\-))
      (setq neg (char= (char tok 0) #\-))
      (incf i))
    (let ((dash (position #\- tok :start i)))
      (when (and dash (> dash i) (< (1+ dash) n))
        (let ((y-s (subseq tok i dash))
              (m-s (subseq tok (1+ dash))))
          (when (and (every #'digit-char-p y-s)
                     (every #'digit-char-p m-s))
            (let ((tot (+ (* (parse-integer y-s) 12) (parse-integer m-s))))
              (if neg (- tot) tot))))))))

(defun %pg-tokenize-interval-chunk (chunk)
  "Split CHUNK at glued numeric/alpha boundaries (e.g. `1day', `1y2m') while preserving HMS and Y-M."
  (when (or (position #\: chunk) (%pg-parse-interval-ym chunk))
    (return-from %pg-tokenize-interval-chunk (list chunk)))
  (let ((n (length chunk))
        (i 0)
        (out nil))
    (loop while (< i n) do
      (let ((ch (char chunk i)))
        (cond
          ((or (digit-char-p ch)
               (and (or (char= ch #\+) (char= ch #\-))
                    (< (1+ i) n)
                    (or (digit-char-p (char chunk (1+ i)))
                        (char= (char chunk (1+ i)) #\.)))
               (and (char= ch #\.)
                    (< (1+ i) n)
                    (digit-char-p (char chunk (1+ i)))))
           (let ((start i)
                 (saw-dot nil))
             (when (or (char= ch #\+) (char= ch #\-)) (incf i))
             (loop while (< i n) do
               (let ((c (char chunk i)))
                 (cond
                   ((digit-char-p c) (incf i))
                   ((and (not saw-dot) (char= c #\.))
                    (setq saw-dot t)
                    (incf i))
                   (t (return)))))
             (push (subseq chunk start i) out)))
          ((alpha-char-p ch)
           (let ((start i))
             (loop while (and (< i n) (alpha-char-p (char chunk i))) do (incf i))
             (push (subseq chunk start i) out)))
          (t (return-from %pg-tokenize-interval-chunk (list chunk))))))
    (nreverse out)))

(defun %pg-parse-iso8601-interval (trimmed)
  "Parse ISO 8601 interval string starting with P/p into (values months days us) or NIL."
  (let ((n (length trimmed)))
    (when (and (>= n 2) (char-equal (char trimmed 0) #\P))
      (let ((rest (subseq trimmed 1))
            (months 0)
            (days 0)
            (us 0)
            (saw-any nil))
        ;; Alternative ISO 8601: PYYYY-MM-DDTHH:MM:SS[.fff]
        (let ((tpos (position #\T rest :test #'char-equal)))
          (when (and (find #\- rest) (not (find #\Y rest :test #'char-equal))
                     (not (find #\D rest :test #'char-equal))
                     (not (find #\W rest :test #'char-equal)))
            (let ((dpart (if tpos (subseq rest 0 tpos) rest))
                  (tpart (when tpos (subseq rest (1+ tpos)))))
              (let ((p1 (position #\- dpart))
                    (p2 (and (position #\- dpart)
                             (position #\- dpart :start (1+ (position #\- dpart))))))
                (when (and p1 p2 (not (position #\- dpart :start (1+ p2))))
                  (let ((ys (subseq dpart 0 p1))
                        (ms (subseq dpart (1+ p1) p2))
                        (ds (subseq dpart (1+ p2))))
                    (when (and (> (length ys) 0) (every #'digit-char-p ys)
                               (> (length ms) 0) (every #'digit-char-p ms)
                               (> (length ds) 0) (every #'digit-char-p ds))
                      (setq months (+ (* (parse-integer ys) 12) (parse-integer ms))
                            days (parse-integer ds)
                            saw-any t)
                      (when (and tpart (> (length tpart) 0))
                        (let ((hms (%pg-parse-interval-hms tpart)))
                          (unless hms (return-from %pg-parse-iso8601-interval nil))
                          (setq us hms)))
                      (return-from %pg-parse-iso8601-interval
                        (values months days us)))))))))
        ;; Standard ISO 8601: P[nY][nM][nW][nD][T[nH][nM][nS]]
        (let ((i 1)
              (in-time nil))
          (loop while (< i n) do
            (let ((ch (char trimmed i)))
              (cond
                ((and (not in-time) (char-equal ch #\T))
                 (setq in-time t)
                 (incf i)
                 (when (= i n) (return-from %pg-parse-iso8601-interval nil)))
                (t
                 (let ((start i))
                   (when (or (char= ch #\+) (char= ch #\-)) (incf i))
                   (loop while (and (< i n)
                                    (or (digit-char-p (char trimmed i))
                                        (char= (char trimmed i) #\.)))
                         do (incf i))
                   (when (or (= i start) (>= i n))
                     (return-from %pg-parse-iso8601-interval nil))
                   (let ((val (%pg-parse-interval-decimal (subseq trimmed start i)))
                         (desig (char-upcase (char trimmed i))))
                     (unless val (return-from %pg-parse-iso8601-interval nil))
                     (incf i)
                     (setq saw-any t)
                     (if in-time
                         (case desig
                           (#\H (incf us (round (* val 3600000000))))
                           (#\M (incf us (round (* val 60000000))))
                           (#\S (incf us (round (* val 1000000))))
                           (otherwise (return-from %pg-parse-iso8601-interval nil)))
                         (case desig
                           (#\Y (incf months (round (* val 12))))
                           (#\M (multiple-value-bind (wm fm) (truncate val)
                                  (incf months wm)
                                  (when (/= fm 0)
                                    (multiple-value-bind (wd fd) (truncate (* fm 30))
                                      (incf days wd)
                                      (incf us (round (* fd 86400000000)))))))
                           (#\W (multiple-value-bind (wd fd) (truncate (* val 7))
                                  (incf days wd)
                                  (incf us (round (* fd 86400000000)))))
                           (#\D (multiple-value-bind (wd fd) (truncate val)
                                  (incf days wd)
                                  (incf us (round (* fd 86400000000)))))
                           (otherwise (return-from %pg-parse-iso8601-interval nil))))))))))
          (when saw-any
            (values months days us)))))))

(defun %pg-format-interval-canon (months days us)
  "Render (MONTHS DAYS US) into PostgreSQL `postgres` interval output string."
  (let* ((years (truncate months 12))
         (rem-mons (rem months 12))
         (parts nil)
         (prev-neg nil))
    (when (/= years 0)
      (push (format nil "~D year~A" years (if (= years 1) "" "s")) parts)
      (setq prev-neg (< years 0)))
    (when (/= rem-mons 0)
      (push (format nil "~D mon~A" rem-mons (if (= rem-mons 1) "" "s")) parts)
      (setq prev-neg (< rem-mons 0)))
    (when (/= days 0)
      (push (format nil "~A~D day~A"
                    (if (and prev-neg (> days 0)) "+" "")
                    days
                    (if (= days 1) "" "s"))
            parts)
      (setq prev-neg (< days 0)))
    (when (or (/= us 0) (and (= years 0) (= rem-mons 0) (= days 0)))
      (let* ((neg (< us 0))
             (abs-us (abs us))
             (tot-s (truncate abs-us 1000000))
             (frac (rem abs-us 1000000))
             (hh (truncate tot-s 3600))
             (mm (truncate (rem tot-s 3600) 60))
             (ss (rem tot-s 60))
             (sign-str (cond (neg "-")
                             ((and prev-neg (> us 0)) "+")
                             (t "")))
             (hms (format nil "~A~2,'0D:~2,'0D:~2,'0D" sign-str hh mm ss)))
        (if (= frac 0)
            (push hms parts)
            (let* ((fs (format nil "~6,'0D" frac))
                   (trimmed-fs (string-right-trim '(#\0) fs)))
              (push (concatenate 'string hms "." trimmed-fs) parts)))))
    (format nil "~{~A~^ ~}" (nreverse parts))))

(defun %pg-parse-interval-parts (s)
  "Parse PostgreSQL interval literal S into (VALUES months days us), or (VALUES NIL NIL :pos-inf/:neg-inf)."
  (let* ((trimmed (pg-trim-ws s))
         (low (string-downcase trimmed))
         (n (length trimmed))
         (i 0)
         (tokens nil))
    (labels ((fail ()
               (error 'sql-runtime-error :code "22007"
                      :message (format nil "invalid input syntax for type interval: \"~A\"" s))))
      (when (= n 0) (fail))
      (when (or (string= low "infinity") (string= low "+infinity"))
        (return-from %pg-parse-interval-parts (values nil nil :pos-inf)))
      (when (string= low "-infinity")
        (return-from %pg-parse-interval-parts (values nil nil :neg-inf)))
      (when (char-equal (char trimmed 0) #\P)
        (multiple-value-bind (m d u) (%pg-parse-iso8601-interval trimmed)
          (unless m (fail))
          (return-from %pg-parse-interval-parts (values m d u))))
      (loop while (< i n) do
        (loop while (and (< i n) (sql-ws-p (char trimmed i))) do (incf i))
        (when (< i n)
          (if (char= (char trimmed i) #\@)
              (progn (push "@" tokens) (incf i))
              (let ((start i))
                (loop while (and (< i n)
                                 (not (sql-ws-p (char trimmed i)))
                                 (char/= (char trimmed i) #\@))
                      do (incf i))
                (dolist (sub (%pg-tokenize-interval-chunk (subseq trimmed start i)))
                  (push sub tokens))))))
      (setq tokens (nreverse tokens))
      (when (null tokens) (fail))
      (let ((months 0)
            (days 0)
            (us 0)
            (ago-p nil)
            (saw-field nil))
        (loop while tokens do
          (let ((tok (pop tokens)))
            (cond
              ((string= tok "@")
               (when (null tokens) (fail)))
              ((string-equal tok "ago")
               (when (or tokens (not saw-field)) (fail))
               (setq ago-p t))
              ((position #\: tok)
               (let ((hms-us (%pg-parse-interval-hms tok)))
                 (unless hms-us (fail))
                 (incf us hms-us)
                 (setq saw-field t)))
              ((%pg-parse-interval-ym tok)
               (incf months (%pg-parse-interval-ym tok))
               (setq saw-field t))
              (t
               (let ((val (%pg-parse-interval-decimal tok)))
                 (unless val (fail))
                 (setq saw-field t)
                 (cond
                   ((or (null tokens) (string-equal (first tokens) "ago"))
                    (incf us (round (* val 1000000))))
                   ((position #\: (first tokens))
                    (unless (integerp val) (fail))
                    (incf days val))
                   (t
                    (let ((unit (string-downcase (pop tokens))))
                      (cond
                        ((member unit '("mil" "millennium" "millennia" "millenniums") :test #'string=)
                         (incf months (round (* val 12000))))
                        ((member unit '("c" "cent" "century" "centuries") :test #'string=)
                         (incf months (round (* val 1200))))
                        ((member unit '("dec" "decade" "decades") :test #'string=)
                         (incf months (round (* val 120))))
                        ((member unit '("y" "yr" "yrs" "year" "years") :test #'string=)
                         (incf months (round (* val 12))))
                        ((member unit '("mon" "mons" "month" "months") :test #'string=)
                         (multiple-value-bind (wm fm) (truncate val)
                           (incf months wm)
                           (when (/= fm 0)
                             (multiple-value-bind (wd fd) (truncate (* fm 30))
                               (incf days wd)
                               (incf us (round (* fd 86400000000)))))))
                        ((member unit '("w" "wk" "wks" "week" "weeks") :test #'string=)
                         (multiple-value-bind (wd fd) (truncate (* val 7))
                           (incf days wd)
                           (incf us (round (* fd 86400000000)))))
                        ((member unit '("d" "day" "days") :test #'string=)
                         (multiple-value-bind (wd fd) (truncate val)
                           (incf days wd)
                           (incf us (round (* fd 86400000000)))))
                        ((member unit '("h" "hr" "hrs" "hour" "hours") :test #'string=)
                         (incf us (round (* val 3600000000))))
                        ((member unit '("m" "min" "mins" "minute" "minutes") :test #'string=)
                         (incf us (round (* val 60000000))))
                        ((member unit '("s" "sec" "secs" "second" "seconds") :test #'string=)
                         (incf us (round (* val 1000000))))
                        ((member unit '("ms" "msec" "msecs" "millisecond" "milliseconds") :test #'string=)
                         (incf us (round (* val 1000))))
                        ((member unit '("us" "usec" "usecs" "microsecond" "microseconds") :test #'string=)
                         (incf us (round val)))
                        (t (fail)))))))))))
        (unless saw-field (fail))
        (when ago-p
          (setq months (- months) days (- days) us (- us)))
        (values months days us)))))

(defun %pg-parse-and-format-interval (s)
  "Parse PostgreSQL interval literal S and return canonical postgres-style string."
  (multiple-value-bind (months days us) (%pg-parse-interval-parts s)
    (cond
      (months (%pg-format-interval-canon months days us))
      ((eq us :neg-inf) "-infinity")
      (t "infinity"))))

(defun %pg-compare-interval-strings (s1 s2)
  "Compare two PG interval strings S1 and S2 using PG 30-day-month rule (-1, 0, 1)."
  (flet ((iv-key (s)
           (multiple-value-bind (m d u) (%pg-parse-interval-parts s)
             (cond
               ((null m) (if (eq u :neg-inf) :neg-inf :pos-inf))
               (t (+ (* (+ (* m 30) d) 86400000000) u))))))
    (let ((k1 (iv-key s1))
          (k2 (iv-key s2)))
      (cond
        ((eq k1 k2) 0)
        ((eq k1 :neg-inf) -1)
        ((eq k2 :neg-inf) 1)
        ((eq k1 :pos-inf) 1)
        ((eq k2 :pos-inf) -1)
        ((< k1 k2) -1)
        ((> k1 k2) 1)
        (t 0)))))

(defun %pg-interval-compare-op (op l r)
  "Compare PG interval values L and R under comparison OP, returning 1, 0, or +SQL-NULL+."
  (if (or (sql-null-p l) (sql-null-p r))
      +sql-null+
      (let ((c (%pg-compare-interval-strings (sql-to-text l) (sql-to-text r))))
        (if (case op
              (:eq (= c 0))
              (:ne (/= c 0))
              (:lt (< c 0))
              (:le (<= c 0))
              (:gt (> c 0))
              (:ge (>= c 0))
              (t nil))
            1 0))))

(defun %pg-avg-interval-canon (months days us cnt)
  "Compute PostgreSQL interval AVG over accumulated (MONTHS DAYS US) and count CNT."
  (multiple-value-bind (qm rm) (truncate months cnt)
    (let ((tot-days (+ days (* rm 30))))
      (multiple-value-bind (qd rd) (truncate tot-days cnt)
        (let* ((tot-us (+ us (* rd 86400000000)))
               (qu (round tot-us cnt)))
          (%pg-format-interval-canon qm qd qu))))))

(defun %pg-type-val-kind (ty)
  "Classify declared/cast PG type string TY into :interval, :timetz, or NIL."
  (when (stringp ty)
    (cond
      ((%pg-interval-type-name-p ty) :interval)
      ((%pg-timetz-type-precision ty) :timetz)
      (t nil))))

(defun %pg-expr-val-kind (e ec)
  "Infer semantic PG value kind (:interval, :timetz, or NIL) for AST expression E."
  (cond
    ((null e) nil)
    ((cast-expr-p e) (%pg-type-val-kind (cast-expr-type e)))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e)))
           (args (func-expr-args e)))
       (cond
         ((member fn '("sum" "avg" "min" "max" "nullif"
                       "first_value" "last_value" "nth_value" "lag" "lead")
                  :test #'string=)
          (and args (%pg-expr-val-kind (first args) ec)))
         ((member fn '("coalesce" "ifnull") :test #'string=)
          (some (lambda (a) (%pg-expr-val-kind a ec)) args))
         (t nil))))
    ((case-expr-p e)
     (or (some (lambda (w) (%pg-expr-val-kind (cdr w) ec)) (case-expr-whens e))
         (and (case-expr-else e) (%pg-expr-val-kind (case-expr-else e) ec))))
    ((case-node-p e)
     (let ((has-op (not (null (case-node-operand e)))))
       (or (some (lambda (w) (%pg-expr-val-kind (if has-op (second w) (cdr w)) ec))
                 (case-node-whens e))
           (and (case-node-else e) (%pg-expr-val-kind (case-node-else e) ec)))))
    ((subquery-expr-p e)
     (let ((fe (%pg-subquery-first-expr (subquery-expr-query e))))
       (and fe (%pg-expr-val-kind fe ec))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (when (and ok ci (colinfo-type ci))
         (%pg-type-val-kind (colinfo-type ci)))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (when (< ci (length tcols))
                 (%pg-type-val-kind (colinfo-type (aref tcols ci))))))))))
    (t nil)))

(defun %pg-parse-and-format-datetime-elem (s type-u)
  "Parse PG date/timestamp/timestamptz array element S (supporting today/yesterday/tomorrow/now/infinity)."
  (let* ((trimmed (pg-trim-ws s))
         (low (string-downcase trimmed))
         (is-date (string= type-u "DATE"))
         (is-tz (or (string= type-u "TIMESTAMPTZ")
                    (string= type-u "TIMESTAMP WITH TIME ZONE"))))
    (cond
      ((or (string= low "infinity") (string= low "+infinity")) "infinity")
      ((string= low "-infinity") "-infinity")
      ((member low '("today" "yesterday" "tomorrow" "now") :test #'string=)
       (let* ((st (dt-now))
              (day (+ (car st)
                      (cond ((string= low "yesterday") -1)
                            ((string= low "tomorrow") 1)
                            (t 0))))
              (secs (if (string= low "now") (truncate (cdr st)) 0)))
         (multiple-value-bind (y m d) (dt-civil-from-days day)
           (if is-date
               (format nil "~4,'0D-~2,'0D-~2,'0D" y m d)
               (let* ((hh (truncate secs 3600))
                      (mm (truncate (rem secs 3600) 60))
                      (ss (rem secs 60)))
                 (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D~A"
                         y m d hh mm ss (if is-tz "+00" "")))))))
      (t (sql-cast-pg trimmed type-u)))))

(defun %pg-coerce-array-elem-for-cast (el elem-type)
  "Validate and format a single element EL for a PG array cast to ELEM-TYPE[]."
  (when (sql-null-p el)
    (return-from %pg-coerce-array-elem-for-cast "NULL"))
  (let ((u (string-upcase (pg-trim-ws elem-type))))
    (cond
      ((%pg-int-array-type-p u)
       (sql-to-text (pg-parse-integer el u)))
      ((%pg-numeric-array-type-p u)
       (%pg-format-array-numeric el u))
      ((%pg-float-only-array-type-p u)
       (%pg-format-array-float (pg-parse-float el u)))
      ((member u '("BOOL" "BOOLEAN") :test #'string=)
       (if (zerop (pg-parse-boolean el)) "f" "t"))
      ((%pg-name-type-name-p u)
       (%pg-format-array-elem (%pg-truncate-utf8-bytes (sql-to-text el) 63)))
      ((%pg-interval-type-name-p u)
       (%pg-format-array-elem (%pg-parse-and-format-interval (sql-to-text el))))
      ((%pg-timetz-type-precision u)
       (multiple-value-bind (_ prec) (%pg-timetz-type-precision u)
         (declare (ignore _))
         (multiple-value-bind (hh mm ss fus tz-sign tz-h tz-m tz-s)
             (%pg-parse-timetz-parts (sql-to-text el))
           (multiple-value-bind (rh rm rs rfus)
               (%pg-round-timetz-us hh mm ss fus prec)
             (%pg-format-array-elem
              (%pg-format-timetz-canon rh rm rs rfus tz-sign tz-h tz-m tz-s))))))
      ((%pg-datetime-type-name-p u)
       (%pg-format-array-elem (%pg-parse-and-format-datetime-elem (sql-to-text el) u)))
      ((%pg-text-cast-type-p u)
       (%pg-format-array-elem el))
      (t nil))))

(defun %pg-parse-array-tree (body orig)
  "Strictly parse PG array body BODY (0D..6D `{...}') from ORIG.
Returns (VALUES tree dims), where:
- DIMS is NIL when the array is 0-D empty (e.g. `{}' or `{{},{}}'), in which
  case TREE is NIL;
- otherwise DIMS is a list of positive dimension sizes (d1 d2 ... dn) with
  1 <= n <= 6, and TREE is a nested list of scalars (strings / +sql-null+)
  matching DIMS."
  (let ((n (length body))
        (i 0))
    (labels ((fail ()
               (error 'sql-runtime-error :code "22P02"
                      :message (format nil "malformed array literal: \"~A\"" orig)))
             (skip-ws ()
               (loop while (and (< i n) (sql-ws-p (char body i))) do (incf i)))
             (parse-quoted ()
               (incf i)
               (let ((acc nil)
                     (closed nil))
                 (loop while (< i n) do
                   (let ((ch (char body i)))
                     (cond
                       ((and (char= ch #\\) (< (1+ i) n))
                        (push (char body (1+ i)) acc)
                        (incf i 2))
                       ((char= ch #\\) (fail))
                       ((char= ch #\")
                        (incf i)
                        (setq closed t)
                        (return))
                       (t (push ch acc) (incf i)))))
                 (unless closed (fail))
                 (chars-to-string (nreverse acc))))
             (parse-unquoted ()
               (let ((acc nil)
                     (saw-escape nil))
                 (loop while (and (< i n)
                                  (char/= (char body i) #\,)
                                  (char/= (char body i) #\}))
                       do (let ((ch (char body i)))
                            (cond
                              ((and (char= ch #\\) (< (1+ i) n))
                               (setq saw-escape t)
                               (push (char body (1+ i)) acc)
                               (incf i 2))
                              ((char= ch #\\) (fail))
                              ((or (char= ch #\") (char= ch #\{))
                               (fail))
                              (t (push ch acc) (incf i)))))
                 (let ((raw (pg-trim-ws (chars-to-string (nreverse acc)))))
                   (when (= (length raw) 0) (fail))
                   (if (and (not saw-escape) (string-equal raw "NULL"))
                       +sql-null+
                       raw))))
             (parse-group (depth)
               (when (> depth 6)
                 (error 'sql-runtime-error :code "54000"
                        :message (format nil "number of array dimensions (~D) exceeds the maximum allowed (6)"
                                         depth)))
               (when (or (>= i n) (char/= (char body i) #\{))
                 (fail))
               (incf i)
               (skip-ws)
               (when (and (< i n) (char= (char body i) #\}))
                 (incf i)
                 (return-from parse-group '(:empty)))
               (let ((items nil))
                 (loop
                   (skip-ws)
                   (when (>= i n) (fail))
                   (let ((ch (char body i)))
                     (cond
                       ((char= ch #\{)
                        (push (parse-group (1+ depth)) items))
                       ((char= ch #\")
                        (push (parse-quoted) items))
                       (t
                        (push (parse-unquoted) items))))
                   (skip-ws)
                   (when (>= i n) (fail))
                   (cond
                     ((char= (char body i) #\,) (incf i))
                     ((char= (char body i) #\}) (incf i) (return))
                     (t (fail))))
                 (cons :group (nreverse items))))
             (validate-rect (node)
               "Return (VALUES dims empty-leaf-p tree)."
               (cond
                 ((and (consp node) (eq (car node) :empty))
                  (values nil t nil))
                 ((and (consp node) (eq (car node) :group))
                  (let* ((children (cdr node))
                         (len (length children))
                         (first-res (multiple-value-list (validate-rect (first children))))
                         (c-dims (first first-res))
                         (c-empty (second first-res))
                         (c-trees (list (third first-res))))
                    (dolist (ch (rest children))
                      (multiple-value-bind (d e tr) (validate-rect ch)
                        (unless (and (eq e c-empty) (equal d c-dims))
                          (fail))
                        (push tr c-trees)))
                    (if c-empty
                        (values (cons len c-dims) t nil)
                        (values (cons len c-dims) nil (nreverse c-trees)))))
                 (t (values nil nil node)))))
      (unless (and (>= n 2) (char= (char body 0) #\{))
        (fail))
      (let ((raw-tree (parse-group 1)))
        (skip-ws)
        (unless (= i n) (fail))
        (multiple-value-bind (dims empty-p tree) (validate-rect raw-tree)
          (if empty-p
              (values nil nil)
              (values tree dims)))))))

(defun %pg-array-parse-with-bounds (val)
  "Parse PG array literal VAL using %pg-extract-array-bounds-nd + %pg-parse-array-tree.
Returns (VALUES tree dims has-bounds bounds)."
  (let ((s (pg-trim-ws (sql-to-text val))))
    (multiple-value-bind (body has-bounds bounds)
        (%pg-extract-array-bounds-nd s)
      (multiple-value-bind (tree dims)
          (%pg-parse-array-tree body s)
        (when has-bounds
          (when (null dims)
            (error 'sql-runtime-error :code "22P02"
                   :message (format nil "malformed array literal: \"~A\"" s)))
          (unless (= (length bounds) (length dims))
            (error 'sql-runtime-error :code "22P02"
                   :message (format nil "malformed array literal: \"~A\"" s)))
          (loop for (lb . ub) in bounds
                for d in dims do
            (when (/= (1+ (- ub lb)) d)
              (error 'sql-runtime-error :code "22P02"
                     :message (format nil "malformed array literal: \"~A\"" s)))))
        (values tree dims has-bounds bounds)))))

(defun %pg-render-array-tree (tree depth)
  "Render parsed array TREE of dimensionality DEPTH into `{...}' literal."
  (if (= depth 0)
      (%pg-format-array-elem tree)
      (%pg-format-array-values
       (mapcar (lambda (ch) (%pg-render-array-tree ch (1- depth))) tree))))

(defun %pg-flatten-array-tree (tree depth)
  "Flatten parsed array TREE of dimensionality DEPTH in row-major order."
  (if (= depth 0)
      (list tree)
      (let ((acc nil))
        (dolist (ch tree acc)
          (setq acc (nconc acc (%pg-flatten-array-tree ch (1- depth))))))))

(defun %pg-array-add-elem (arr el prepend-p)
  (if (sql-null-p arr)
      (%pg-format-array-values (list (%pg-format-array-elem el)))
      (multiple-value-bind (tree dims has-bounds bounds)
          (%pg-array-parse-with-bounds arr)
        (cond
          ((null dims)
           (%pg-format-array-values (list (%pg-format-array-elem el))))
          ((= (length dims) 1)
           (let* ((lb (if has-bounds (car (first bounds)) 1))
                  (elems (mapcar (lambda (x) (%pg-format-array-elem x)) tree))
                  (new-elems (if prepend-p
                                 (cons (%pg-format-array-elem el) elems)
                                 (append elems (list (%pg-format-array-elem el)))))
                  (formatted (%pg-format-array-values new-elems)))
             (if (/= lb 1)
                 (format nil "[~D:~D]=~A" lb (+ lb (length new-elems) -1) formatted)
                 formatted)))
          (t
           (error 'sql-runtime-error :code "2202E"
                  :message "arrays of more than 1 dimension are not supported"))))))

(defun %pg-array-cat (a1 a2)
  (cond
    ((and (sql-null-p a1) (sql-null-p a2)) +sql-null+)
    ((sql-null-p a1) (sql-to-text a2))
    ((sql-null-p a2) (sql-to-text a1))
    (t
     (multiple-value-bind (t1 d1 hb1 b1) (%pg-array-parse-with-bounds a1)
       (multiple-value-bind (t2 d2 hb2 b2) (%pg-array-parse-with-bounds a2)
         (declare (ignore hb2 b2))
         (cond
           ((null d1) (sql-to-text a2))
           ((null d2) (sql-to-text a1))
           (t
            (let ((nd1 (length d1))
                  (nd2 (length d2)))
              (cond
                ((and (= nd1 1) (= nd2 1))
                 (let* ((lb (if hb1 (car (first b1)) 1))
                        (combined (append t1 t2))
                        (formatted (%pg-render-array-tree combined 1)))
                   (if (/= lb 1)
                       (format nil "[~D:~D]=~A" lb (+ lb (length combined) -1) formatted)
                       formatted)))
                ((and (= nd1 2) (= nd2 1) (= (second d1) (first d2)))
                 (%pg-render-array-tree (append t1 (list t2)) 2))
                ((and (= nd1 1) (= nd2 2) (= (first d1) (second d2)))
                 (%pg-render-array-tree (cons t1 t2) 2))
                ((and (= nd1 nd2) (equal (cdr d1) (cdr d2)))
                 (%pg-render-array-tree (append t1 t2) nd1))
                (t
                 (error 'sql-runtime-error :code "2202E"
                        :message "cannot concatenate incompatible arrays")))))))))))

(defun %pg-array-elem-match-p (el target)
  "Compare parsed PG array element EL (string or +sql-null+) against scalar TARGET."
  (cond
    ((sql-null-p target) (sql-null-p el))
    ((sql-null-p el) nil)
    ((or (integerp target) (floatp target))
     (handler-case
         (= 0 (%pg-compare-numeric-strings el (sql-to-text target)))
       (sql-runtime-error () (string= el (sql-to-text target)))))
    (t (string= el (sql-to-text target)))))

(defun %pg-string-to-array (str delim null-str)
  (cond
    ((sql-null-p str) +sql-null+)
    ((sql-null-p delim)
     (let* ((s (sql-to-text str))
            (ns (if (and null-str (not (sql-null-p null-str))) (sql-to-text null-str) nil))
            (n (length s))
            (out nil))
       (if (= n 0)
           "{}"
           (progn
             (dotimes (i n)
               (let ((ch (subseq s i (1+ i))))
                 (push (if (and ns (string= ch ns)) +sql-null+ ch) out)))
             (%pg-format-array-values
              (mapcar (lambda (x) (%pg-format-array-elem x)) (nreverse out)))))))
    (t
     (let ((s (sql-to-text str))
           (d (sql-to-text delim))
           (ns (if (and null-str (not (sql-null-p null-str))) (sql-to-text null-str) nil)))
       (cond
         ((= (length s) 0) "{}")
         ((= (length d) 0)
          (%pg-format-array-values
           (list (%pg-format-array-elem (if (and ns (string= s ns)) +sql-null+ s)))))
         (t
          (let ((dlen (length d))
                (slen (length s))
                (pos 0)
                (out nil))
            (loop
              (let ((hit (search d s :start2 pos)))
                (if hit
                    (let ((part (subseq s pos hit)))
                      (push (if (and ns (string= part ns)) +sql-null+ part) out)
                      (setq pos (+ hit dlen)))
                    (let ((part (subseq s pos slen)))
                      (push (if (and ns (string= part ns)) +sql-null+ part) out)
                      (return)))))
            (%pg-format-array-values
             (mapcar (lambda (x) (%pg-format-array-elem x)) (nreverse out))))))))))

(defun %pg-shuffle-vector (vec &optional (k (length vec)))
  "Fisher-Yates shuffle VEC in place up to K positions and return first K as a list."
  (let ((n (length vec)))
    (dotimes (i (min k n))
      (let ((j (+ i (random (- n i)))))
        (rotatef (aref vec i) (aref vec j))))
    (loop for i below (min k n) collect (aref vec i))))

(defun %pg-parse-float8-state-arr (val expected-len fn-name)
  "Parse a 1D PG float8[] transition state array of EXPECTED-LEN elements into a list of double-floats."
  (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds val)
    (when (or (null dims) (/= (length dims) 1) (/= (first dims) expected-len))
      (error 'sql-runtime-error :code "XX000"
             :message (format nil "~A: expected ~D-element float8 array" fn-name expected-len)))
    (mapcar (lambda (el)
              (when (or (null el) (sql-null-p el))
                (error 'sql-runtime-error :code "22004"
                       :message (format nil "~A: state array must not contain NULLs" fn-name)))
              (float (sql-to-float el) 1.0d0))
            tree)))

(defun %pg-format-float8-state-elem (x)
  "Format double-float X for PG float8[] state arrays (integers without trailing .0)."
  (let ((df (float x 1.0d0)))
    (if (and (= df (truncate df))
             (>= df -1.0d15)
             (<= df 1.0d15))
        (write-to-string (truncate df))
        (sql-to-text df))))

(defun %pg-format-float8-state-arr (vals)
  (%pg-format-array-values (mapcar #'%pg-format-float8-state-elem vals)))

(defun %pg-wb-special-rank (v)
  (case (pg-special-float-kind v)
    (:neg-inf 0)
    (:pos-inf 2)
    (:nan 3)
    (otherwise 1)))

(defun %pg-wb-num-or-nil (v)
  (cond
    ((numberp v) (float v 1.0d0))
    ((stringp v)
     (let* ((s (pg-trim-ws v))
            (len (length s))
            (i 0)
            (saw-digit nil))
       (when (and (> len 0) (or (char= (char s 0) #\+) (char= (char s 0) #\-)))
         (incf i))
       (loop while (and (< i len) (digit-char-p (char s i)))
             do (setq saw-digit t) (incf i))
       (when (and (< i len) (char= (char s i) #\.))
         (incf i)
         (loop while (and (< i len) (digit-char-p (char s i)))
               do (setq saw-digit t) (incf i)))
       (when (and saw-digit (< i len) (or (char= (char s i) #\e) (char= (char s i) #\E)))
         (incf i)
         (when (and (< i len) (or (char= (char s i) #\+) (char= (char s i) #\-)))
           (incf i))
         (let ((edig nil))
           (loop while (and (< i len) (digit-char-p (char s i)))
                 do (setq edig t) (incf i))
           (unless edig (return-from %pg-wb-num-or-nil nil))))
       (when (and saw-digit (= i len))
         (float (sql-to-number s) 1.0d0))))
    (t nil)))

(defun %pg-wb-compare (a b)
  "Compare two values for PG width_bucket(operand, thresholds) ordering (-Inf < finite < +Inf < NaN)."
  (let ((ra (%pg-wb-special-rank a))
        (rb (%pg-wb-special-rank b)))
    (cond
      ((< ra rb) -1)
      ((> ra rb) 1)
      ((/= ra 1) 0)
      (t
       (let ((fa (%pg-wb-num-or-nil a))
             (fb (%pg-wb-num-or-nil b)))
         (if (and fa fb)
             (cond ((< fa fb) -1)
                   ((> fa fb) 1)
                   (t 0))
             (sql-value-compare a b nil)))))))

(defun %pg-array-fill (val dims-arg &optional (lb-arg nil has-lb-p))
  (when (or (sql-null-p dims-arg) (and has-lb-p (sql-null-p lb-arg)))
    (error 'sql-runtime-error :code "22004"
           :message "dimension array or low bound array cannot be null"))
  (multiple-value-bind (dtree ddims) (%pg-array-parse-with-bounds dims-arg)
    (when (> (length ddims) 1)
      (error 'sql-runtime-error :code "2202E"
             :message "wrong number of array subscripts"))
    (let ((lbtree nil)
          (lbdims nil))
      (when has-lb-p
        (multiple-value-bind (lt ld) (%pg-array-parse-with-bounds lb-arg)
          (setq lbtree lt lbdims ld))
        (when (or (> (length lbdims) 1)
                  (/= (length lbdims) (length ddims))
                  (and ddims lbdims (/= (first ddims) (first lbdims))))
          (error 'sql-runtime-error :code "2202E"
                 :message "wrong number of array subscripts")))
      (when (null ddims)
        (return-from %pg-array-fill "{}"))
      (let ((dims nil)
            (lbs nil))
        (dolist (d dtree)
          (when (sql-null-p d)
            (error 'sql-runtime-error :code "22004"
                   :message "dimension values cannot be null"))
          (let ((dv (pg-parse-integer d "integer")))
            (when (< dv 0)
              (error 'sql-runtime-error :code "2202E"
                     :message "array size must not be negative"))
            (push dv dims)))
        (setq dims (nreverse dims))
        (when (> (length dims) 6)
          (error 'sql-runtime-error :code "54000"
                 :message (format nil "number of array dimensions (~D) exceeds the maximum allowed (6)"
                                  (length dims))))
        (if has-lb-p
            (progn
              (dolist (b lbtree)
                (when (sql-null-p b)
                  (error 'sql-runtime-error :code "22004"
                         :message "lower bound values cannot be null"))
                (push (pg-parse-integer b "integer") lbs))
              (setq lbs (nreverse lbs)))
            (setq lbs (make-list (length dims) :initial-element 1)))
        (when (some #'zerop dims)
          (return-from %pg-array-fill "{}"))
        (let ((fmt-val (%pg-format-array-elem val)))
          (labels ((build (ds)
                     (if (null (cdr ds))
                         (%pg-format-array-values (make-list (car ds) :initial-element fmt-val))
                         (%pg-format-array-values
                          (let ((sub (build (cdr ds))))
                            (make-list (car ds) :initial-element sub))))))
            (let ((body (build dims)))
              (if (some (lambda (lb) (/= lb 1)) lbs)
                  (with-output-to-string (out)
                    (loop for d in dims
                          for lb in lbs do
                      (format out "[~D:~D]" lb (+ lb d -1)))
                    (write-char #\= out)
                    (write-string body out))
                  body))))))))

(defun %pg-cast-array (v ty)
  "Handle 0D..6D PG array literal CAST(v AS elem[]) for supported builtin element types.
Returns (VALUES result T) if handled, or (VALUES NIL NIL) to fall back to sql-cast."
  (when (sql-null-p v)
    (return-from %pg-cast-array (values +sql-null+ t)))
  (unless (stringp v)
    (return-from %pg-cast-array (values nil nil)))
  (let* ((elem-type (%pg-array-elem-type ty))
         (u (and elem-type (string-upcase (pg-trim-ws elem-type)))))
    (unless (and u
                 (or (%pg-int-array-type-p u)
                     (%pg-float-array-type-p u)
                     (member u '("BOOL" "BOOLEAN") :test #'string=)
                     (%pg-name-type-name-p u)
                     (%pg-interval-type-name-p u)
                     (%pg-timetz-type-precision u)
                     (%pg-datetime-type-name-p u)
                     (%pg-text-cast-type-p u)))
      (return-from %pg-cast-array (values nil nil)))
    (let ((trimmed (pg-trim-ws v)))
      (multiple-value-bind (body has-bounds bounds)
          (%pg-extract-array-bounds-nd trimmed)
        (multiple-value-bind (tree dims)
            (%pg-parse-array-tree body v)
          (when has-bounds
            (when (null dims)
              (error 'sql-runtime-error :code "22P02"
                     :message (format nil "malformed array literal: \"~A\"" v)))
            (unless (= (length bounds) (length dims))
              (error 'sql-runtime-error :code "22P02"
                     :message (format nil "malformed array literal: \"~A\"" v)))
            (loop for (lb . ub) in bounds
                  for d in dims do
              (when (/= (1+ (- ub lb)) d)
                (error 'sql-runtime-error :code "22P02"
                       :message (format nil "malformed array literal: \"~A\"" v)))))
          (when (null dims)
            (return-from %pg-cast-array (values "{}" t)))
          (labels ((render-node (node depth-rem)
                     (if (= depth-rem 0)
                         (let ((fmt (%pg-coerce-array-elem-for-cast node u)))
                           (unless fmt
                             (return-from %pg-cast-array (values nil nil)))
                           fmt)
                         (%pg-format-array-values
                          (mapcar (lambda (ch) (render-node ch (1- depth-rem)))
                                  node)))))
            (let ((formatted (render-node tree (length dims)))
                  (emit-bounds (and has-bounds
                                    (some (lambda (b) (/= (car b) 1)) bounds))))
              (values (if emit-bounds
                          (with-output-to-string (out)
                            (dolist (b bounds)
                              (format out "[~D:~D]" (car b) (cdr b)))
                            (write-char #\= out)
                            (write-string formatted out))
                          formatted)
                      t))))))))

(defun %pg-array-compare-values (l r elem-type)
  "Compare two 0D..6D PG array literal strings L and R using PG element-wise ordering
followed by dimensionality, dimension sizes, and lower-bound tie-breaking.
Returns -1, 0, or 1, or NIL if either side is not a valid `{...}' literal."
  (unless (and (stringp l) (stringp r))
    (return-from %pg-array-compare-values nil))
  (let ((lt (pg-trim-ws l))
        (rt (pg-trim-ws r)))
    (unless (and (> (length lt) 0) (> (length rt) 0)
                 (or (char= (char lt 0) #\{) (char= (char lt 0) #\[))
                 (or (char= (char rt 0) #\{) (char= (char rt 0) #\[)))
      (return-from %pg-array-compare-values nil))
    (multiple-value-bind (t1 d1 hb1 b1) (%pg-array-parse-with-bounds lt)
      (multiple-value-bind (t2 d2 hb2 b2) (%pg-array-parse-with-bounds rt)
        (let* ((l-elems (if d1 (%pg-flatten-array-tree t1 (length d1)) nil))
               (r-elems (if d2 (%pg-flatten-array-tree t2 (length d2)) nil))
               (int-p (%pg-int-array-type-p elem-type))
               (num-exact-p (%pg-numeric-array-type-p elem-type))
               (flt-p (%pg-float-only-array-type-p elem-type))
               (bool-p (%pg-bool-type-name-p elem-type))
               (cmp 0))
          (loop for ls = l-elems then (cdr ls)
                for rs = r-elems then (cdr rs) do
            (cond
              ((and (null ls) (null rs)) (setq cmp 0) (return))
              ((null ls) (setq cmp -1) (return))
              ((null rs) (setq cmp 1) (return))
              (t
               (let ((le (car ls))
                     (re (car rs)))
                 (cond
                   ((and (sql-null-p le) (sql-null-p re)) nil)
                   ((sql-null-p le) (setq cmp 1) (return))
                   ((sql-null-p re) (setq cmp -1) (return))
                   (t
                    (let ((c (cond
                               (num-exact-p (%pg-compare-numeric-strings le re))
                               (flt-p (%pg-compare-float-values (pg-parse-float le)
                                                                (pg-parse-float re)))
                               (int-p (sql-value-compare (pg-parse-integer le)
                                                         (pg-parse-integer re) nil))
                               (bool-p (sql-value-compare (pg-parse-boolean le)
                                                          (pg-parse-boolean re) nil))
                               (t (sql-value-compare le re nil)))))
                      (when (/= c 0)
                        (setq cmp c)
                        (return)))))))))
          (when (= cmp 0)
            (let ((nd1 (length d1))
                  (nd2 (length d2)))
              (cond
                ((< nd1 nd2) (setq cmp -1))
                ((> nd1 nd2) (setq cmp 1))
                ((> nd1 0)
                 (loop for s1 in d1
                       for s2 in d2 do
                   (when (/= s1 s2)
                     (setq cmp (if (< s1 s2) -1 1))
                     (return)))
                 (when (and (= cmp 0) (or hb1 hb2))
                   (loop for i from 0 below nd1
                         for lb1 = (if hb1 (car (nth i b1)) 1)
                         for lb2 = (if hb2 (car (nth i b2)) 1) do
                     (when (/= lb1 lb2)
                       (setq cmp (if (< lb1 lb2) -1 1))
                       (return))))))))
          cmp)))))

(defun %pg-array-compare-op (op l r elem-type)
  "Compare two PG array literal strings L and R using PG array_cmp ordering.
Returns 0 or 1, or NIL if either side is not a PG array literal."
  (let ((cmp (%pg-array-compare-values l r elem-type)))
    (when cmp
      (if (case op
            (:eq (= cmp 0))
            (:ne (/= cmp 0))
            (:lt (< cmp 0))
            (:le (<= cmp 0))
            (:gt (> cmp 0))
            (:ge (>= cmp 0)))
          1
          0))))

(defun %pg-eval-array-lit (args ec)
  "Evaluate PostgreSQL `ARRAY[e1, e2, ...]' constructor AST node."
  (when (null args)
    (error 'sql-runtime-error :code "42P18"
           :message "cannot determine type of empty array"))
  (let ((out nil))
    (dolist (a args)
      (if (and (func-expr-p a)
               (string-equal (func-expr-name a) "__asql_pg_array_lit"))
          (push (%pg-eval-array-lit (func-expr-args a) ec) out)
          (push (%pg-format-array-elem (eval-expr a ec) (%pg-bool-ast-p a ec)) out)))
    (%pg-format-array-values (nreverse out))))

(defun %pg-eval-array-concat-operand (e v ec)
  "Classify one operand of PG `||' when concatenating arrays.
Returns (VALUES elems null-array-p array-p has-bounds lb)."
  (let ((unknown-null-p (and (lit-expr-p e) (eq (lit-expr-value e) :null)))
        (unknown-str-p (and (lit-expr-p e) (stringp (lit-expr-value e))))
        (arr-p (%pg-array-ast-p e ec)))
    (cond
      (unknown-null-p
       (values nil t nil nil nil))
      (arr-p
       (if (sql-null-p v)
           (values nil t t nil nil)
           (multiple-value-bind (_ has-b lb ub)
               (%pg-extract-array-bounds (pg-trim-ws v))
             (declare (ignore _ ub))
             (values (mapcar (lambda (x) (%pg-format-array-elem x))
                             (%pg-parse-array-literal v))
                     nil t has-b lb))))
      (unknown-str-p
       (multiple-value-bind (_ has-b lb ub)
           (%pg-extract-array-bounds (pg-trim-ws v))
         (declare (ignore _ ub))
         (values (mapcar (lambda (x) (%pg-format-array-elem x))
                         (%pg-parse-array-literal v))
                 nil t has-b lb)))
      (t
       (values (list (%pg-format-array-elem v (%pg-bool-ast-p e ec)))
               nil nil nil nil)))))

(defun %pg-eval-array-concat (le l re r ec)
  "Concatenate PostgreSQL 0D..6D arrays/scalars for `||', preserving PG NULL/unknown
rules and explicit array lower bounds:
- NULL array || NULL array -> NULL
- untyped NULL || array (or array || untyped NULL) -> array
- typed NULL scalar || array (or array || typed NULL scalar) -> appends NULL element
- untyped string literal is parsed as an array literal (22P02 if malformed)
- non-empty left array sets result lower bound; otherwise non-empty right array does.
- multidimensional array concatenation delegates to %pg-array-cat."
  (let* ((l-unk-null (and (lit-expr-p le) (eq (lit-expr-value le) :null)))
         (r-unk-null (and (lit-expr-p re) (eq (lit-expr-value re) :null)))
         (l-unk-str (and (lit-expr-p le) (stringp (lit-expr-value le))))
         (r-unk-str (and (lit-expr-p re) (stringp (lit-expr-value re))))
         (l-arr-like (or l-unk-null l-unk-str (%pg-array-ast-p le ec)))
         (r-arr-like (or r-unk-null r-unk-str (%pg-array-ast-p re ec))))
    (when (and l-arr-like r-arr-like)
      (let* ((l-val (if (or l-unk-null (sql-null-p l)) +sql-null+ l))
             (r-val (if (or r-unk-null (sql-null-p r)) +sql-null+ r))
             (l-dims (and (not (sql-null-p l-val))
                          (nth-value 1 (%pg-array-parse-with-bounds l-val))))
             (r-dims (and (not (sql-null-p r-val))
                          (nth-value 1 (%pg-array-parse-with-bounds r-val)))))
        (when (or (> (length l-dims) 1) (> (length r-dims) 1))
          (return-from %pg-eval-array-concat (%pg-array-cat l-val r-val))))))
  (multiple-value-bind (l-elems l-null-arr l-arr-p l-has-b l-lb)
      (%pg-eval-array-concat-operand le l ec)
    (multiple-value-bind (r-elems r-null-arr r-arr-p r-has-b r-lb)
        (%pg-eval-array-concat-operand re r ec)
      (if (and l-null-arr r-null-arr)
          +sql-null+
          (let* ((combined (append l-elems r-elems))
                 (formatted (%pg-format-array-values combined))
                 (out-lb (cond
                           ((and l-arr-p l-elems) (if l-has-b l-lb 1))
                           ((and r-arr-p r-elems) (if r-has-b r-lb 1))
                           (t 1))))
            (if (and combined (/= out-lb 1))
                (format nil "[~D:~D]=~A"
                        out-lb
                        (+ out-lb (length combined) -1)
                        formatted)
                formatted))))))

(defun %pg-eval-array-subquery (subq ec)
  "Evaluate PostgreSQL `ARRAY(SELECT ... | UNION ... | WITH ... | VALUES ...)' constructor."
  (let* ((q (subquery-expr-query subq))
         (first-expr (%pg-subquery-first-expr q))
         (nested-array-p (and first-expr (%pg-array-ast-p first-expr ec))))
    (multiple-value-bind (cols rows)
        (exec-select q (ectx-db ec) (ectx-params ec) ec)
      (unless (= (length cols) 1)
        (error 'sql-runtime-error :code "42601"
               :message "subquery must return only one column"))
      (let ((out nil))
        (dolist (r rows)
          (let ((v (aref r 0)))
            (if (and nested-array-p (not (sql-null-p v)) (stringp v))
                (push v out)
                (push (%pg-format-array-elem v) out))))
        (%pg-format-array-values (nreverse out))))))

(defun %pg-coerce-scalar-for-any-all (lhs-e lhs-v raw-el elem-type ec)
  "Coerce string array element RAW-EL to match LHS-V / ELEM-TYPE in op ANY/ALL."
  (cond
    ((sql-null-p raw-el) raw-el)
    ((or (%pg-bool-type-name-p elem-type)
         (and (null elem-type) (%pg-bool-ast-p lhs-e ec)))
     (if (stringp raw-el) (pg-parse-boolean raw-el) raw-el))
    ((and (%pg-float-only-array-type-p elem-type) (stringp raw-el))
     (pg-parse-float raw-el))
    ((and (integerp lhs-v) (stringp raw-el))
     (pg-parse-integer raw-el
                       (if (%pg-int-array-type-p elem-type)
                           (pg-int-type-name (string-upcase (pg-trim-ws elem-type)))
                           "bigint")))
    ((and (floatp lhs-v) (stringp raw-el))
     (pg-parse-float raw-el))
    (t raw-el)))

(defun %pg-any-all-reduce (lhs-e lhs-v rhs-e elems op quant elem-type subquery-p ec)
  "Reduce `LHS-V <op> ANY|ALL (ELEMS)' with SQL 3-valued NULL logic."
  (when (null elems)
    (return-from %pg-any-all-reduce (if (eq quant :all) 1 0)))
  (let ((has-null nil)
        (regex-p (member op '(:pg-regex :pg-regex-ci :pg-not-regex :pg-not-regex-ci)))
                   (like-p (member op '(:like :not-like :ilike :not-ilike)))
                   (jsonb-bool-p (member op '(:jsonb-contains :jsonb-contained :jsonb-exists)))
                   (coll (compare-collation (ectx-db ec) lhs-e rhs-e nil ec)))
    (dolist (raw-el elems)
      (let ((cmp (cond
                   ((or (sql-null-p lhs-v) (sql-null-p raw-el)) +sql-null+)
                   (jsonb-bool-p
                    (let ((el-lit (make-lit-expr :value raw-el)))
                      (case op
                        (:jsonb-contains (%pg-jsonb-eval-contains lhs-e lhs-v el-lit raw-el ec))
                        (:jsonb-contained (%pg-jsonb-eval-contains el-lit raw-el lhs-e lhs-v ec))
                        (:jsonb-exists (%pg-jsonb-eval-exists lhs-e lhs-v el-lit raw-el :single ec)))))
                   (regex-p
                    (case op
                      (:pg-regex (sql-regex lhs-v raw-el nil nil))
                      (:pg-regex-ci (sql-regex lhs-v raw-el t nil))
                      (:pg-not-regex (sql-regex lhs-v raw-el nil t))
                      (:pg-not-regex-ci (sql-regex lhs-v raw-el t t))))
                   (like-p
                    (let* ((ci (member op '(:ilike :not-ilike)))
                           (notp (member op '(:not-like :not-ilike)))
                           (m (if (sql-like-match-p (sql-to-text lhs-v)
                                                    (sql-to-text raw-el)
                                                    nil ci)
                                  1 0)))
                      (if notp (- 1 m) m)))
                   ((and (not subquery-p) (%pg-numeric-array-type-p elem-type))
                    (let ((c (%pg-compare-numeric-strings (sql-to-text lhs-v) raw-el)))
                      (if (case op
                            (:eq (= c 0)) (:ne (/= c 0)) (:lt (< c 0))
                            (:le (<= c 0)) (:gt (> c 0)) (:ge (>= c 0)))
                          1 0)))
                   ((and (not subquery-p) (%pg-float-only-array-type-p elem-type))
                    (let* ((rv (if (stringp raw-el) (pg-parse-float raw-el) raw-el))
                           (c (%pg-compare-float-values lhs-v rv)))
                      (if (case op
                            (:eq (= c 0)) (:ne (/= c 0)) (:lt (< c 0))
                            (:le (<= c 0)) (:gt (> c 0)) (:ge (>= c 0)))
                          1 0)))
                   (t
                    (let ((rv (if subquery-p
                                  raw-el
                                  (%pg-coerce-scalar-for-any-all lhs-e lhs-v raw-el elem-type ec))))
                      (sql-compare-op op lhs-v rv coll))))))
        (cond
          ((sql-null-p cmp) (setq has-null t))
          ((and (eq quant :all) (eql cmp 0))
           (return-from %pg-any-all-reduce 0))
          ((and (eq quant :any) (eql cmp 1))
           (return-from %pg-any-all-reduce 1)))))
    (cond
      (has-null +sql-null+)
      ((eq quant :all) 1)
      (t 0))))

(defun %pg-eval-any-all (args ec nonbool-p)
  "Evaluate PostgreSQL `lhs <op> ANY|SOME|ALL (array-expr | subquery)'."
  (let* ((op-name (string-upcase (lit-expr-value (first args))))
         (op (intern op-name "KEYWORD"))
         (quant (if (string= (lit-expr-value (second args)) "all") :all :any))
         (lhs-e (third args))
         (rhs-e (fourth args))
         (subq-flag (fifth args))
         (subq-p (and subq-flag (lit-expr-p subq-flag)
                      (eql (lit-expr-value subq-flag) 1)
                      (subquery-expr-p rhs-e)))
         (lhs-v (eval-expr lhs-e ec)))
    (when subq-p
      (when nonbool-p
        (error 'sql-runtime-error :code "42809"
               :message "op ANY/ALL (subquery) requires operator to yield boolean"))
      (multiple-value-bind (cols rows)
          (exec-select (subquery-expr-query rhs-e) (ectx-db ec) (ectx-params ec) ec)
        (unless (= (length cols) 1)
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "sub-select returns ~D columns - expected 1"
                                  (length cols))))
        (return-from %pg-eval-any-all
          (%pg-any-all-reduce lhs-e lhs-v rhs-e
                              (mapcar (lambda (r) (aref r 0)) rows)
                              op quant nil t ec))))
    (let ((rhs-v (eval-expr rhs-e ec))
          (rhs-ok-p (%pg-any-all-array-rhs-p rhs-e ec)))
      (when nonbool-p
        (if rhs-ok-p
            (error 'sql-runtime-error :code "42809"
                   :message "op ANY/ALL (array) requires operator to yield boolean")
            (error 'sql-runtime-error :code "42809"
                   :message "op ANY/ALL (array) requires array on right side")))
      (unless rhs-ok-p
        (error 'sql-runtime-error :code "42809"
               :message "op ANY/ALL (array) requires array on right side"))
      (when (sql-null-p rhs-v)
        (return-from %pg-eval-any-all +sql-null+))
      (unless (stringp rhs-v)
        (error 'sql-runtime-error :code "42809"
               :message "op ANY/ALL (array) requires array on right side"))
      (let ((elems (%pg-parse-array-literal rhs-v))
            (elem-type (%pg-array-elem-type (%pg-array-declared-type rhs-e ec))))
        (%pg-any-all-reduce lhs-e lhs-v rhs-e elems op quant elem-type nil ec)))))

(defun %pg-bool-ast-p (e &optional ec)
  "True when SQL AST expression E (raw or compiled) is provably boolean-valued."
  (or (and (lit-expr-p e) (lit-expr-bool-p e))
      (and (cast-expr-p e)
           (%pg-bool-type-name-p (cast-expr-type e)))
      (and ec (col-expr-p e) (ectx-db ec)
           (multiple-value-bind (ci ok)
               (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
             (and ok ci (%pg-bool-type-name-p (colinfo-type ci)))))
      (and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec)
           (let* ((gs (rowframe-groups (ectx-frame ec)))
                  (gi (colref-node-gi e))
                  (g (if (= gi 0) (car gs) (nth gi gs))))
             (when g
               (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
                     (ci (colref-node-ci e)))
                 (when tbl
                   (let ((tcols (asql-table-columns tbl)))
                     (and (< ci (length tcols))
                          (%pg-bool-type-name-p (colinfo-type (aref tcols ci))))))))))
      (like-expr-p e)
      (is-null-expr-p e)
      (is-distinct-expr-p e)
      (between-expr-p e)
      (between-node-p e)
      (in-expr-p e)
      (in-const-node-p e)
      (exists-expr-p e)
      (quantified-expr-p e)
      (cmp-node-p e)
      (and (unary-expr-p e) (eq (unary-expr-op e) :not))
      (and (binary-expr-p e)
           (member (binary-expr-op e)
                   '(:eq :ne :lt :le :gt :ge :and :or
                     :pg-regex :pg-regex-ci :pg-not-regex :pg-not-regex-ci
                     :jsonb-contains :jsonb-contained
                     :jsonb-exists :jsonb-exists-any :jsonb-exists-all
                     :jsonpath-match :jsonpath-exists
                     :pg-overlap :array-overlap)))
      (and (case-expr-p e)
           (or (some (lambda (w) (%pg-bool-ast-p (cdr w) ec)) (case-expr-whens e))
               (and (case-expr-else e) (%pg-bool-ast-p (case-expr-else e) ec))))
      (and (case-node-p e)
           (let ((has-op (not (null (case-node-operand e)))))
             (or (some (lambda (w) (%pg-bool-ast-p (if has-op (second w) (cdr w)) ec))
                       (case-node-whens e))
                 (and (case-node-else e) (%pg-bool-ast-p (case-node-else e) ec)))))
      (and (func-expr-p e)
           (let ((fn (string-downcase (func-expr-name e))))
             (or (member fn
                         '("bool_and" "every" "bool_or"
                           "jsonb_contains" "jsonb_contained"
                           "jsonb_exists" "jsonb_exists_any" "jsonb_exists_all"
                           "__asql_pg_any_all" "__asql_pg_any_all_nonbool"
                           "__asql_pg_array_overlap")
                         :test #'string=)
                 (and (member fn '("coalesce" "ifnull" "nullif" "greatest" "least")
                              :test #'string=)
                      (some (lambda (a) (%pg-bool-ast-p a ec)) (func-expr-args e)))
                 (and (string= fn "iif")
                      (or (%pg-bool-ast-p (second (func-expr-args e)) ec)
                          (%pg-bool-ast-p (third (func-expr-args e)) ec)))
                 (member fn '("booleq" "boolne") :test #'string=))))))

(defun %pg-coerce-bool-val (v expr ec)
  "Normalize PG boolean string values (\"t\"/\"f\"/\"true\"/\"false\") to 1/0
when EXPR is provably boolean-valued."
  (if (and (postgres-dialect-p) (stringp v) (%pg-bool-ast-p expr ec))
      (cond ((or (string= v "t") (string= v "true")) 1)
            ((or (string= v "f") (string= v "false")) 0)
            (t v))
      v))

(defun %pg-eval-truthy-p (v expr ec)
  (sql-truthy-p (%pg-coerce-bool-val v expr ec)))

(defun scalar-func (name args)
  (setq name (string-downcase name))
  (cond
    ((and (postgres-dialect-p) (string= name "random"))
     (require-exact-args name args 0)
     (/ (float (random (ash 1 53)) 1.0d0) (float (ash 1 53) 1.0d0)))
    ((and (postgres-dialect-p) (member name '("booleq" "boolne") :test #'string=))
     (require-exact-args name args 2)
     (let ((a (first args))
           (b (second args)))
       (if (or (sql-null-p a) (sql-null-p b))
           +sql-null+
           (flet ((coerce-bool (v)
                    (cond ((integerp v) (not (zerop v)))
                          ((stringp v) (not (zerop (pg-parse-boolean v))))
                          (t (error 'sql-runtime-error :code "22P02"
                                    :message (format nil "invalid input syntax for type boolean: ~S" v))))))
             (let ((eq-p (eq (coerce-bool a) (coerce-bool b))))
               (if (string= name "booleq")
                   (if eq-p 1 0)
                   (if eq-p 0 1)))))))
    ((and (postgres-dialect-p) (string= name "__asql_gs_step"))
     (let ((sv (first args))
           (ev (second args))
           (stv (third args)))
       (cond ((or (sql-null-p sv) (sql-null-p ev) (sql-null-p stv))
              +sql-null+)
             ((or (floatp sv) (floatp ev) (floatp stv))
              (error 'sql-runtime-error :code "0A000"
                     :message "generate_series() with non-integer arguments is not supported"))
             ((not (integerp stv))
              (error 'sql-runtime-error :code "22P02"
                     :message (format nil "invalid input syntax for type bigint: ~S" stv)))
             ((zerop stv)
              (error 'sql-runtime-error :code "22023"
                     :message "step size cannot equal zero"))
             (t stv))))
    ((and (postgres-dialect-p) (string= name "__asql_gs_in_range"))
     (let ((sv (first args))
           (ev (second args))
           (stv (third args)))
       (cond ((or (sql-null-p sv) (sql-null-p ev) (sql-null-p stv)) 0)
             ((or (floatp sv) (floatp ev) (floatp stv))
              (error 'sql-runtime-error :code "0A000"
                     :message "generate_series() with non-integer arguments is not supported"))
             ((and (integerp sv) (integerp ev) (integerp stv) (not (zerop stv))
                   (if (> stv 0) (<= sv ev) (>= sv ev)))
              1)
             (t 0))))
    ((and (postgres-dialect-p) (string= name "__asql_gs_can_step"))
     (let ((v (first args))
           (ev (second args))
           (stv (third args)))
       (cond ((or (sql-null-p v) (sql-null-p ev) (sql-null-p stv)) 0)
             ((or (floatp v) (floatp ev) (floatp stv))
              (error 'sql-runtime-error :code "0A000"
                     :message "generate_series() with non-integer arguments is not supported"))
             ((and (integerp v) (integerp ev) (integerp stv) (not (zerop stv))
                   (if (> stv 0) (<= (+ v stv) ev) (>= (+ v stv) ev)))
              1)
             (t 0))))
    ((string= name "abs")
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (let ((n (sql-to-number v)))
             (cond ((and (integerp n) (= n -9223372036854775808))
                    (error 'sql-runtime-error :code "22003"
                           :message "integer overflow"))
                   ((integerp n) (abs n))
                   (t (abs (sql-to-float n))))))))
    ((member name '("length" "char_length" "character_length") :test #'string=)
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
    ((or (string= name "greatest") (string= name "least"))
     (when (null args)
       (error 'sql-runtime-error
              :message (format nil "wrong number of arguments to ~A()" name)))
     (let ((best +sql-null+)
           (isleast (string= name "least")))
       (dolist (a args best)
         (unless (sql-null-p a)
           (if (sql-null-p best)
               (setq best a)
               (let ((c (sql-value-compare a best)))
                 (when (if isleast (< c 0) (> c 0))
                   (setq best a))))))))
    ((string= name "round")
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (let* ((x (sql-to-float v))
                  (has-scale (not (null (second args))))
                  (n (if has-scale (sql-to-integer (second args)) 0))
                  (scale (expt 10.0d0 n))
                  (r (/ (float (round (* x scale)) 1.0d0) scale)))
             (if (or (not has-scale) (<= n 0))
                 (pg-maybe-int r)
                 r)))))
    ((string= name "version")
     ;; PostgreSQL-style server version banner (names arterial-sql).
     (concatenate 'string
                  "PostgreSQL 15.0 (arterial-sql 1.0) on Common Lisp, "
                  "compiled by Arterial Common Lisp"))
    ((string= name "current_schema")
     "public")
    ((string= name "current_database")
     "arterial")
    ((string= name "pg_backend_pid")
     1)
    ((string= name "pg_is_in_recovery")
     0)
    ((string= name "pg_table_is_visible")
     (let ((v (first args)))
       (if (sql-null-p v) +sql-null+ 1)))
    ((string= name "format_type")
     (let ((v (first args))
           (tm (second args)))
       (if (sql-null-p v)
           +sql-null+
           (let* ((oid (sql-to-integer v))
                  (typmod (if (or (null tm) (sql-null-p tm)) -1 (sql-to-integer tm)))
                  (entry (assoc oid *pg-type-catalog*)))
             (if entry
                 (let ((base (pg-format-type-name (second entry))))
                   (if (and (> typmod 4) (or (= oid 1043) (= oid 1042)))
                       (format nil "~A(~D)" base (- typmod 4))
                       base))
                 "???")))))
    ((string= name "pg_get_userbyid")
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (let ((oid (sql-to-integer v)))
             (if (= oid 10)
                 "postgres"
                 (format nil "unknown (OID=~D)" oid))))))
    ((string= name "pg_get_expr")
     (let ((v (first args)))
       (if (or (null v) (sql-null-p v)) +sql-null+ (sql-to-text v))))
    ((string= name "pg_encoding_to_char")
     (let ((v (first args)))
       (if (or (null v) (sql-null-p v))
           +sql-null+
           (if (= (sql-to-integer v) 6) "UTF8" "SQL_ASCII"))))
    ((string= name "array_length")
     (require-exact-args name args 2)
     (let ((v (first args))
           (dim-arg (second args)))
       (if (or (sql-null-p v) (sql-null-p dim-arg))
           +sql-null+
           (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds v)
             (declare (ignore tree))
             (let ((dim (sql-to-integer dim-arg)))
               (if (or (null dims) (< dim 1) (> dim (length dims)))
                   +sql-null+
                   (nth (1- dim) dims)))))))
    ((or (string= name "array_lower") (string= name "array_upper"))
     (require-exact-args name args 2)
     (let ((v (first args))
           (dim-arg (second args))
           (upper-p (string= name "array_upper")))
       (if (or (sql-null-p v) (sql-null-p dim-arg))
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (declare (ignore tree))
             (let ((dim (sql-to-integer dim-arg)))
               (if (or (null dims) (< dim 1) (> dim (length dims)))
                   +sql-null+
                   (let ((lb (if has-bounds (car (nth (1- dim) bounds)) 1)))
                     (if upper-p
                         (+ lb (nth (1- dim) dims) -1)
                         lb))))))))
    ((string= name "array_ndims")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds v)
             (declare (ignore tree))
             (if (null dims) +sql-null+ (length dims))))))
    ((string= name "array_dims")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (declare (ignore tree))
             (if (null dims)
                 +sql-null+
                 (with-output-to-string (out)
                   (loop for d in dims
                         for i from 0
                         for lb = (if has-bounds (car (nth i bounds)) 1) do
                     (format out "[~D:~D]" lb (+ lb d -1)))))))))
    ((string= name "cardinality")
     (require-exact-args name args 1)
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds v)
             (declare (ignore tree))
             (if (null dims) 0 (reduce #'* dims))))))
    ((string= name "array_append")
     (require-exact-args name args 2)
     (%pg-array-add-elem (first args) (second args) nil))
    ((string= name "array_prepend")
     (require-exact-args name args 2)
     (%pg-array-add-elem (second args) (first args) t))
    ((string= name "array_cat")
     (require-exact-args name args 2)
     (%pg-array-cat (first args) (second args)))
    ((string= name "string_to_array")
     (when (or (< (length args) 2) (> (length args) 3))
       (wrong-arg-count name))
     (%pg-string-to-array (first args) (second args) (third args)))
    ((string= name "array_fill")
     (when (or (< (length args) 2) (> (length args) 3))
       (wrong-arg-count name))
     (if (= (length args) 3)
         (%pg-array-fill (first args) (second args) (third args))
         (%pg-array-fill (first args) (second args))))
    ((string= name "trim_array")
     (require-exact-args name args 2)
     (let ((v (first args))
           (n-arg (second args)))
       (if (or (sql-null-p v) (sql-null-p n-arg))
           +sql-null+
           (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds v)
             (let* ((d1 (if (null dims) 0 (first dims)))
                    (k (sql-to-integer n-arg)))
               (when (or (< k 0) (> k d1))
                 (error 'sql-runtime-error :code "2202E"
                        :message (format nil "number of elements to trim must be between 0 and ~D" d1)))
               (if (= (- d1 k) 0)
                   "{}"
                   (%pg-render-array-tree (subseq tree 0 (- d1 k)) (length dims))))))))
    ((string= name "array_position")
     (when (or (< (length args) 2) (> (length args) 3))
       (wrong-arg-count name))
     (let ((v (first args))
           (elem (second args))
           (has-start (= (length args) 3))
           (start-arg (third args)))
       (when (and has-start (sql-null-p start-arg))
         (error 'sql-runtime-error :code "22004"
                :message "initial position must not be null"))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (cond
               ((null dims) +sql-null+)
               ((> (length dims) 1)
                (error 'sql-runtime-error :code "0A000"
                       :message "searching for elements in multidimensional arrays is not supported"))
               (t
                (let* ((lb (if has-bounds (car (first bounds)) 1))
                       (start-idx (if has-start (max 0 (- (sql-to-integer start-arg) lb)) 0))
                       (idx 0))
                  (dolist (el tree +sql-null+)
                    (when (and (>= idx start-idx) (%pg-array-elem-match-p el elem))
                      (return (+ lb idx)))
                    (incf idx)))))))))
    ((string= name "array_positions")
     (require-exact-args name args 2)
     (let ((v (first args))
           (elem (second args)))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (cond
               ((null dims) "{}")
               ((> (length dims) 1)
                (error 'sql-runtime-error :code "0A000"
                       :message "searching for elements in multidimensional arrays is not supported"))
               (t
                (let ((lb (if has-bounds (car (first bounds)) 1))
                      (idx 0)
                      (hits nil))
                  (dolist (el tree)
                    (when (%pg-array-elem-match-p el elem)
                      (push (write-to-string (+ lb idx)) hits))
                    (incf idx))
                  (%pg-format-array-values (nreverse hits)))))))))
    ((string= name "array_remove")
     (require-exact-args name args 2)
     (let ((v (first args))
           (elem (second args)))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (cond
               ((null dims) "{}")
               ((> (length dims) 1)
                (error 'sql-runtime-error :code "0A000"
                       :message "removing elements from multidimensional arrays is not supported"))
               (t
                (let ((kept nil))
                  (dolist (el tree)
                    (unless (%pg-array-elem-match-p el elem)
                      (push el kept)))
                  (if (null kept)
                      "{}"
                      (let* ((kept-elems (nreverse kept))
                             (body (%pg-render-array-tree kept-elems 1))
                             (lb (if has-bounds (car (first bounds)) 1)))
                        (if (/= lb 1)
                            (format nil "[~D:~D]=~A" lb (+ lb (length kept-elems) -1) body)
                            body))))))))))
    ((string= name "array_replace")
     (require-exact-args name args 3)
     (let ((v (first args))
           (old-el (second args))
           (new-el (third args)))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (if (null dims)
                 "{}"
                 (let ((rep (if (sql-null-p new-el) +sql-null+ (sql-to-text new-el))))
                   (labels ((walk (node d)
                              (if (= d 0)
                                  (if (%pg-array-elem-match-p node old-el) rep node)
                                  (mapcar (lambda (ch) (walk ch (1- d))) node))))
                     (let ((body (%pg-render-array-tree (walk tree (length dims)) (length dims))))
                       (if (and has-bounds (some (lambda (b) (/= (car b) 1)) bounds))
                           (with-output-to-string (out)
                             (dolist (b bounds)
                               (format out "[~D:~D]" (car b) (cdr b)))
                             (write-char #\= out)
                             (write-string body out))
                           body)))))))))
    ((and (postgres-dialect-p) (string= name "array_shuffle"))
     (require-exact-args name args 1)
     (let ((v (first args)))
       (if (sql-null-p v)
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (if (null dims)
                 "{}"
                 (let* ((shuffled (%pg-shuffle-vector (coerce tree 'vector)))
                        (body (%pg-render-array-tree shuffled (length dims))))
                   (if (and has-bounds (some (lambda (b) (/= (car b) 1)) bounds))
                       (with-output-to-string (out)
                         (dolist (b bounds)
                           (format out "[~D:~D]" (car b) (cdr b)))
                         (write-char #\= out)
                         (write-string body out))
                       body)))))))
    ((and (postgres-dialect-p) (string= name "array_sample"))
     (require-exact-args name args 2)
     (let ((v (first args))
           (n-arg (second args)))
       (if (or (sql-null-p v) (sql-null-p n-arg))
           +sql-null+
           (multiple-value-bind (tree dims has-bounds bounds) (%pg-array-parse-with-bounds v)
             (let* ((d1 (if (null dims) 0 (first dims)))
                    (k (sql-to-integer n-arg)))
               (when (or (< k 0) (> k d1))
                 (error 'sql-runtime-error :code "22023"
                        :message (format nil "sample size must be between 0 and ~D" d1)))
               (if (= k 0)
                   "{}"
                   (let* ((sampled (%pg-shuffle-vector (coerce tree 'vector) k))
                          (body (%pg-render-array-tree sampled (length dims)))
                          (inner-bounds (cdr bounds)))
                     (if (and has-bounds (some (lambda (b) (/= (car b) 1)) inner-bounds))
                         (with-output-to-string (out)
                           (format out "[1:~D]" k)
                           (dolist (b inner-bounds)
                             (format out "[~D:~D]" (car b) (cdr b)))
                           (write-char #\= out)
                           (write-string body out))
                         body))))))))
    ((and (postgres-dialect-p) (string= name "width_bucket") (= (length args) 2))
     (let ((op (first args))
           (thresh (second args)))
       (if (or (sql-null-p op) (sql-null-p thresh))
           +sql-null+
           (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds thresh)
             (cond
               ((null dims) 0)
               ((> (length dims) 1)
                (error 'sql-runtime-error :code "2202E"
                       :message "thresholds must be one-dimensional array"))
               (t
                (let ((count 0))
                  (dolist (el tree count)
                    (when (or (null el) (sql-null-p el))
                      (error 'sql-runtime-error :code "22004"
                             :message "thresholds array must not contain NULLs"))
                    (when (>= (%pg-wb-compare op el) 0)
                      (incf count))))))))))
    ((and (postgres-dialect-p) (string= name "booland_statefunc"))
     (require-exact-args name args 2)
     (let ((a (first args)) (b (second args)))
       (if (or (sql-null-p a) (sql-null-p b))
           +sql-null+
           (if (and (sql-truthy-p a) (sql-truthy-p b)) "t" "f"))))
    ((and (postgres-dialect-p) (string= name "boolor_statefunc"))
     (require-exact-args name args 2)
     (let ((a (first args)) (b (second args)))
       (if (or (sql-null-p a) (sql-null-p b))
           +sql-null+
           (if (or (sql-truthy-p a) (sql-truthy-p b)) "t" "f"))))
    ((and (postgres-dialect-p) (string= name "float8_accum"))
     (require-exact-args name args 2)
     (let ((st-arg (first args)) (x-arg (second args)))
       (if (or (sql-null-p st-arg) (sql-null-p x-arg))
           +sql-null+
           (destructuring-bind (n sx sxx)
               (%pg-parse-float8-state-arr st-arg 3 "float8_accum")
             (let ((x (float (sql-to-float x-arg) 1.0d0)))
               (if (= n 0.0d0)
                   (%pg-format-float8-state-arr (list 1.0d0 x 0.0d0))
                   (let* ((nn (+ n 1.0d0))
                          (nsx (+ sx x))
                          (tmp (- (* x n) sx))
                          (nsxx (+ sxx (/ (* tmp tmp) (* n nn)))))
                     (%pg-format-float8-state-arr (list nn nsx nsxx)))))))))
    ((and (postgres-dialect-p) (string= name "float8_regr_accum"))
     (require-exact-args name args 3)
     (let ((st-arg (first args)) (y-arg (second args)) (x-arg (third args)))
       (if (or (sql-null-p st-arg) (sql-null-p y-arg) (sql-null-p x-arg))
           +sql-null+
           (destructuring-bind (n sx sxx sy syy sxy)
               (%pg-parse-float8-state-arr st-arg 6 "float8_regr_accum")
             (let ((y (float (sql-to-float y-arg) 1.0d0))
                   (x (float (sql-to-float x-arg) 1.0d0)))
               (if (= n 0.0d0)
                   (%pg-format-float8-state-arr (list 1.0d0 x 0.0d0 y 0.0d0 0.0d0))
                   (let* ((nn (+ n 1.0d0))
                          (nsx (+ sx x))
                          (nsy (+ sy y))
                          (tmpx (- (* x n) sx))
                          (tmpy (- (* y n) sy))
                          (scale (* n nn))
                          (nsxx (+ sxx (/ (* tmpx tmpx) scale)))
                          (nsyy (+ syy (/ (* tmpy tmpy) scale)))
                          (nsxy (+ sxy (/ (* tmpx tmpy) scale))))
                     (%pg-format-float8-state-arr (list nn nsx nsxx nsy nsyy nsxy)))))))))
    ((and (postgres-dialect-p) (string= name "float8_combine"))
     (require-exact-args name args 2)
     (let ((s1-arg (first args)) (s2-arg (second args)))
       (if (or (sql-null-p s1-arg) (sql-null-p s2-arg))
           +sql-null+
           (destructuring-bind (n1 sx1 sxx1)
               (%pg-parse-float8-state-arr s1-arg 3 "float8_combine")
             (destructuring-bind (n2 sx2 sxx2)
                 (%pg-parse-float8-state-arr s2-arg 3 "float8_combine")
               (cond
                 ((= n2 0.0d0) (%pg-format-float8-state-arr (list n1 sx1 sxx1)))
                 ((= n1 0.0d0) (%pg-format-float8-state-arr (list n2 sx2 sxx2)))
                 (t
                  (let* ((n (+ n1 n2))
                         (sx (+ sx1 sx2))
                         (tmp (- (* n2 sx1) (* n1 sx2)))
                         (sxx (+ sxx1 sxx2 (/ (* tmp tmp) (* n1 n2 n)))))
                    (%pg-format-float8-state-arr (list n sx sxx))))))))))
    ((and (postgres-dialect-p) (string= name "float8_regr_combine"))
     (require-exact-args name args 2)
     (let ((s1-arg (first args)) (s2-arg (second args)))
       (if (or (sql-null-p s1-arg) (sql-null-p s2-arg))
           +sql-null+
           (destructuring-bind (n1 sx1 sxx1 sy1 syy1 sxy1)
               (%pg-parse-float8-state-arr s1-arg 6 "float8_regr_combine")
             (destructuring-bind (n2 sx2 sxx2 sy2 syy2 sxy2)
                 (%pg-parse-float8-state-arr s2-arg 6 "float8_regr_combine")
               (cond
                 ((= n2 0.0d0) (%pg-format-float8-state-arr (list n1 sx1 sxx1 sy1 syy1 sxy1)))
                 ((= n1 0.0d0) (%pg-format-float8-state-arr (list n2 sx2 sxx2 sy2 syy2 sxy2)))
                 (t
                  (let* ((n (+ n1 n2))
                         (sx (+ sx1 sx2))
                         (sy (+ sy1 sy2))
                         (tmpx (- (* n2 sx1) (* n1 sx2)))
                         (tmpy (- (* n2 sy1) (* n1 sy2)))
                         (scale (* n1 n2 n))
                         (sxx (+ sxx1 sxx2 (/ (* tmpx tmpx) scale)))
                         (syy (+ syy1 syy2 (/ (* tmpy tmpy) scale)))
                         (sxy (+ sxy1 sxy2 (/ (* tmpx tmpy) scale))))
                    (%pg-format-float8-state-arr (list n sx sxx sy syy sxy))))))))))
    ((string= name "array_to_string")
     (when (or (< (length args) 2) (> (length args) 3))
       (wrong-arg-count name))
     (let ((v (first args))
           (delim-arg (second args))
           (null-arg (third args)))
       (if (or (null v) (sql-null-p v)
               (null delim-arg) (sql-null-p delim-arg))
           +sql-null+
           (let* ((delim (sql-to-text delim-arg))
                  (null-str (if (and null-arg (not (sql-null-p null-arg)))
                                (sql-to-text null-arg)
                                nil))
                  (s (sql-to-text v))
                  (trimmed (pg-trim-ws s)))
             (if (and (> (length trimmed) 0)
                      (or (char= (char trimmed 0) #\{)
                          (char= (char trimmed 0) #\[)
                          (postgres-dialect-p)))
                 (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds trimmed)
                   (if (null dims)
                       ""
                       (let ((flat (%pg-flatten-array-tree tree (length dims))))
                         (with-output-to-string (out)
                           (let ((firstp t))
                             (dolist (p flat)
                               (let ((item (cond ((not (sql-null-p p)) p)
                                                 (null-str null-str)
                                                 (t nil))))
                                 (when item
                                   (if firstp (setq firstp nil) (write-string delim out))
                                   (write-string item out)))))))))
                 s)))))
    ((string= name "array")
     (if (null args) +sql-null+ (first args)))
    ((string= name "any")
     (if (null args) +sql-null+ (first args)))
    ((string= name "pg_relation_is_publishable") 0)
    ((string= name "pg_get_constraintdef") "")
    ((string= name "pg_get_statisticsobjdef") "")
    ((string= name "pg_get_triggerdef") "")
    ((string= name "array_element") +sql-null+)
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
       (cond
         ((or (sql-null-p v)
              (and (= (length args) 2) (sql-null-p cs)))
          +sql-null+)
         ((and (postgres-dialect-p)
               (or (sql-blob-p v) (and cs (sql-blob-p cs))))
          (when (= (length args) 1)
            (error 'sql-runtime-error :code "42883"
                   :message (format nil "function ~A(bytea) does not exist" name)))
          (let* ((s-bytes (if (sql-blob-p v) v (pg-parse-bytea (sql-to-text v))))
                 (c-bytes (if (sql-blob-p cs) cs (pg-parse-bytea (sql-to-text cs))))
                 (mask (make-array 256 :element-type 'bit :initial-element 0))
                 (slen (length s-bytes))
                 (start 0)
                 (end slen)
                 (trim-left (or (string= name "trim") (string= name "ltrim")))
                 (trim-right (or (string= name "trim") (string= name "rtrim"))))
            (dotimes (i (length c-bytes))
              (setf (sbit mask (aref c-bytes i)) 1))
            (when trim-left
              (loop while (and (< start end) (= (sbit mask (aref s-bytes start)) 1))
                    do (incf start)))
            (when trim-right
              (loop while (and (> end start) (= (sbit mask (aref s-bytes (1- end))) 1))
                    do (decf end)))
            (let ((out (make-octet-vec (- end start))))
              (when (> end start)
                (replace out s-bytes :start2 start :end2 end))
              out)))
         (t
          (let* ((s (sql-to-text v))
                 (chars (if (or (null cs) (sql-null-p cs))
                            '(#\Space #\Tab #\Newline #\Return)
                            (str-to-charlist (sql-to-text cs)))))
            (cond ((string= name "trim") (string-trim chars s))
                  ((string= name "ltrim") (string-left-trim chars s))
                  (t (string-right-trim chars s))))))))
    ((string= name "substr")
     (let ((v (first args))
           (start (second args))
           (len (third args)))
       (if (or (sql-null-p v) (sql-null-p start) (and len (sql-null-p len)))
           +sql-null+
           (if (postgres-dialect-p)
               (let* ((st (sql-to-integer start))
                      (has-len (>= (length args) 3))
                      (l (if has-len (sql-to-integer len) 0)))
                 (when (and has-len (< l 0))
                   (error 'sql-runtime-error :code "22011"
                          :message "negative substring length not allowed"))
                 (let* ((is-blob (sql-blob-p v))
                        (seq-len (if is-blob (length v) (length (sql-to-text v))))
                        (raw-start (1- st))
                        (start0 (max 0 raw-start))
                        (end0 (if has-len
                                  (min seq-len (max start0 (+ raw-start l)))
                                  seq-len)))
                   (cond
                     ((>= start0 end0)
                      (if is-blob (make-octet-vec 0) ""))
                     (is-blob
                      (let ((out (make-octet-vec (- end0 start0))))
                        (replace out v :start2 start0 :end2 end0)
                        out))
                     (t
                      (subseq (sql-to-text v) start0 end0)))))
               (let* ((s (sql-to-text v))
                      (n (length s))
                      (st (sql-to-integer start))
                      (idx (if (>= st 1) (1- st) (max 0 (+ n st)))))
                 (if (and len (not (sql-null-p len)))
                     (let ((l (max 0 (sql-to-integer len))))
                       (if (>= idx n) "" (subseq s idx (min n (+ idx l)))))
                     (if (>= idx n) "" (subseq s idx))))))))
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
    ((and (string= name "geopoly_group_bbox")
          (fboundp 'geopoly-agg-group-bbox))
     (wrong-arg-count name))
    ((and (fboundp 'extra-agg-name-p)
          (funcall 'extra-agg-name-p name))
     (wrong-arg-count name))
    ((string= name "iif")
     ;; IIF is short-circuited in EVAL-IIF; this is only a safety net.
     (wrong-arg-count name))
    ((or (string= name "printf") (string= name "format"))
     (fn-printf name args))
    ;; P1: SQLite date/time + JSON built-ins.  NAME has already been
    ;; downcased by SCALAR-FUNC, so DATE/Date/date all reach the same clause.
    ((string= name "date") (fn-date args))
    ((string= name "datetime") (fn-datetime args))
    ((string= name "time") (fn-time args))
    ((string= name "julianday") (fn-julianday args))
    ((string= name "unixepoch") (fn-unixepoch args))
    ((string= name "strftime") (fn-strftime args))
    ((string= name "json_extract") (fn-json-extract args))
    ((string= name "->")
     (require-exact-args name args 2)
     (fn-json-arrow (first args) (second args) nil))
    ((string= name "->>")
     (require-exact-args name args 2)
     (fn-json-arrow (first args) (second args) t))
    ((string= name "json") (fn-json args))
    ((string= name "json_valid") (fn-json-valid args))
    ((string= name "json_error_position") (fn-json-error-position args))
    ((string= name "json_quote") (fn-json-quote args))
    ((string= name "json_array") (fn-json-array args))
    ((string= name "json_object") (fn-json-object args))
    ((string= name "json_type") (fn-json-type args))
    ((string= name "json_array_length") (fn-json-array-length args))
    ((string= name "json_pretty") (fn-json-pretty args))
    ((string= name "json_set") (fn-json-set args))
    ((string= name "json_insert") (fn-json-insert args))
    ((string= name "json_replace") (fn-json-replace args))
    ((string= name "json_remove") (fn-json-remove args))
    ((string= name "json_patch") (fn-json-patch args))
    ((string= name "json_array_insert") (fn-json-array-insert args))
    ((string= name "timediff") (fn-timediff args))
    ((string= name "current_date") (require-exact-args name args 0) (fn-date '("now")))
    ((string= name "current_time") (require-exact-args name args 0) (fn-time '("now")))
    ((string= name "current_timestamp") (require-exact-args name args 0) (fn-datetime '("now")))
    ((string= name "changes")
     (require-exact-args name args 0)
     (if *current-exec-db* (or (asql-db-last-changes *current-exec-db*) 0) 0))
    ((string= name "total_changes")
     (require-exact-args name args 0)
     (if *current-exec-db* (or (asql-db-total-changes *current-exec-db*) 0) 0))
    ((string= name "last_insert_rowid")
     (require-exact-args name args 0)
     (if *current-exec-db* (or (asql-db-last-insert-rowid *current-exec-db*) 0) 0))
    ((string= name "sqlite_compileoption_used")
     (require-exact-args name args 1)
     (let ((s (string-upcase (sql-to-text (first args)))))
       (if (member s '("ENABLE_FTS5" "ENABLE_JSON1" "ENABLE_RTREE" "THREADSAFE" "THREADSAFE=1")
                   :test #'string=)
           1 0)))
    ((string= name "sqlite_compileoption_get")
     (require-exact-args name args 1)
     (let ((opts '("ENABLE_FTS5" "ENABLE_JSON1" "ENABLE_RTREE" "THREADSAFE=1"))
           (idx (sql-to-integer (first args))))
       (if (and (>= idx 0) (< idx (length opts)))
           (nth idx opts)
           +sql-null+)))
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
                  (if (finite-double-p r) (pg-maybe-int r) +sql-null+))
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
                  (if (finite-double-p r) (pg-maybe-int r) +sql-null+))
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
         ((= b 0)
          (if (postgres-dialect-p)
              (error 'sql-runtime-error :code "22012" :message "division by zero")
              +sql-null+))
         ((postgres-dialect-p)
          (if (and (integerp a) (integerp b))
              (sql-int64-or-real (rem a b))
              (pg-exact-float-mod a b)))
         (t (handler-case
                (let ((r (rem (float a 1.0d0) (float b 1.0d0))))
                  (if (finite-double-p r) r +sql-null+))
              (error () +sql-null+))))))
    (t
     (multiple-value-bind (val ok) (extra-scalar-func name args)
       (if ok
           val
           (multiple-value-bind (jval jok)
               (if (fboundp 'jsonb-scalar-func)
                   (funcall 'jsonb-scalar-func name args)
                   (values nil nil))
             (if jok
                 jval
                 (multiple-value-bind (gval gok)
                     (if (fboundp 'geopoly-scalar-func)
                         (funcall 'geopoly-scalar-func name args)
                         (values nil nil))
                   (if gok
                       gval
                       (error 'sql-runtime-error :code "42883"
                              :message (format nil "no such function: ~A" name)))))))))))

(defun eval-iif (e ec)
  "Evaluate IIF(COND, A, B) with short-circuiting: only the taken branch is
evaluated, so IIF(1,'a',no_such_col) does not resolve the untaken column."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 3)
      (wrong-arg-count "iif"))
    (let ((c (eval-expr (first args) ec)))
      (if (%pg-eval-truthy-p c (first args) ec)
          (eval-expr (second args) ec)
          (eval-expr (third args) ec)))))

;;;; ---------------------------------------------------------------------------
;;;; Expression evaluation
;;;; ---------------------------------------------------------------------------

;;;; ---------------------------------------------------------------------------
;;;; SQLite type affinity (storage & comparison)
;;;; ---------------------------------------------------------------------------

(defun sql-type-affinity (decl)
  "Determine SQLite column affinity (:integer, :text, :blob, :real, or :numeric)
from declared column datatype DECL (datatypes3.html section 3.1)."
  (let ((trimmed (and (stringp decl)
                      (string-trim '(#\Space #\Tab #\Newline #\Return) decl))))
    (if (or (null trimmed) (= (length trimmed) 0))
        :blob
        (let ((u (string-upcase trimmed)))
          (cond
            ((search "INT" u) :integer)
            ((or (search "CHAR" u) (search "CLOB" u) (search "TEXT" u)) :text)
            ((search "BLOB" u) :blob)
            ((or (search "REAL" u) (search "FLOA" u) (search "DOUB" u)) :real)
            (t :numeric))))))

(defun %sql-float-exact-int (v)
  "When double-float V is finite, within safe exact integer range, and has zero
fractional part, return its integer value; otherwise NIL."
  (when (and (floatp v) (= v v) (<= (abs v) 9007199254740992.0d0))
    (let ((tr (truncate v)))
      (when (= v (float tr 1.0d0)) tr))))

(defun sql-parse-affinity-number (s)
  "Parse S as a complete well-formed SQL numeric literal for column affinity
conversion (optional surrounding SQL whitespace including \\v/\\f, sign,
digits/fraction/exponent).  Returns an INTEGER (when no fraction/exponent and
within int64 range), a DOUBLE-FLOAT (with underflow classifying to 0.0d0 via
%JP-CLASSIFY-FLOAT-RANGE when loaded), or NIL when S is not a complete numeric
literal."
  (let* ((slen (length s))
         (start 0)
         (end slen))
    (do () ((or (>= start end) (not (sql-ws-p (char s start))))) (incf start))
    (do () ((or (<= end start) (not (sql-ws-p (char s (1- end)))))) (decf end))
    (let* ((t1 (if (and (= start 0) (= end slen)) s (subseq s start end)))
           (n (length t1)))
      (when (> n 0)
        (let ((i 0) (isfloat nil) (digits 0))
          (when (and (< i n) (let ((c (char t1 i))) (or (char= c #\+) (char= c #\-))))
            (incf i))
          (do () ((or (>= i n) (not (digit-char-p (char t1 i))))) (incf i) (incf digits))
          (when (and (< i n) (char= (char t1 i) #\.))
            (setq isfloat t)
            (incf i)
            (do () ((or (>= i n) (not (digit-char-p (char t1 i))))) (incf i) (incf digits)))
          (when (and (> digits 0) (< i n)
                     (let ((c (char t1 i))) (or (char= c #\e) (char= c #\E))))
            (setq isfloat t)
            (incf i)
            (when (and (< i n) (let ((c (char t1 i))) (or (char= c #\+) (char= c #\-))))
              (incf i))
            (let ((ed 0))
              (do () ((or (>= i n) (not (digit-char-p (char t1 i))))) (incf i) (incf ed))
              (when (= ed 0) (return-from sql-parse-affinity-number nil))))
          (when (and (> digits 0) (= i n))
            (if isfloat
                (let ((*read-default-float-format* 'double-float))
                  (handler-case
                      (let ((v (float (read-from-string t1) 1.0d0)))
                        (if (finite-double-p v) v nil))
                    (error ()
                      (when (fboundp '%jp-classify-float-range)
                        (let ((ft (if (char= (char t1 0) #\+) (subseq t1 1) t1)))
                          (when (member (funcall '%jp-classify-float-range ft)
                                        '(:zero :underflow))
                            0.0d0))))))
                (handler-case
                    (let ((iv (parse-integer t1)))
                      (if (and (>= iv +sql-int64-min+) (<= iv +sql-int64-max+))
                          iv
                          (float iv 1.0d0)))
                  (error ()
                    (let ((*read-default-float-format* 'double-float))
                      (handler-case
                          (let ((v (float (read-from-string (concatenate 'string t1 ".0")) 1.0d0)))
                            (if (finite-double-p v) v nil))
                        (error () nil))))))))))))

(defun sql-apply-affinity (v aff)
  "Apply SQLite non-STRICT affinity AFF (:integer, :numeric, :real, :text,
:blob, :none, or NIL) to value V."
  (cond
    ((or (null aff) (eq aff :blob) (eq aff :none) (sql-null-p v) (sql-blob-p v)) v)
    ((eq aff :text)
     (cond ((stringp v) v)
           ((or (integerp v) (floatp v)) (sql-to-text v))
           (t v)))
    ((eq aff :real)
     (cond ((floatp v) v)
           ((integerp v) (float v 1.0d0))
           ((stringp v)
            (let ((n (sql-parse-affinity-number v)))
              (cond ((null n) v)
                    ((floatp n) n)
                    (t (float n 1.0d0)))))
           (t v)))
    ((or (eq aff :integer) (eq aff :numeric))
     (cond ((integerp v) v)
           ((floatp v) (or (%sql-float-exact-int v) v))
           ((stringp v)
            (let ((n (sql-parse-affinity-number v)))
              (cond ((null n) v)
                    ((integerp n) n)
                    ((floatp n) (or (%sql-float-exact-int n) n))
                    (t v))))
           (t v)))
    (t v)))

(defun sql-numeric-affinity-p (aff)
  (or (eq aff :integer) (eq aff :real) (eq aff :numeric)))

(defun sql-comparison-affinities (laff raff)
  "Given operand affinities (:integer/:real/:numeric/:text/:blob/:none), return
(values APPLY-TO-LEFT APPLY-TO-RIGHT), each NIL, :numeric, or :text
(SQLite datatypes3.html section 4.2)."
  (let ((ln (sql-numeric-affinity-p laff))
        (rn (sql-numeric-affinity-p raff)))
    (cond
      ((and ln (not rn)) (values nil :numeric))
      ((and rn (not ln)) (values :numeric nil))
      ((and (eq laff :text) (eq raff :none)) (values nil :text))
      ((and (eq raff :text) (eq laff :none)) (values :text nil))
      (t (values nil nil)))))

(defvar *query-affinity-cache* nil
  "Optional per-query cache (DB . ENTRIES) for DB-COLUMN-AFFINITY.
Each entry is (TABLE NAME AFFINITY-OR-NIL); bound fresh per SELECT/statement so
DDL changes between statements can never observe stale affinities.  When NIL
and *QUERY-COLLATION-CACHE* is bound for DB, affinity entries share that
per-query cache tagged with :AFF (and owner-table mappings tagged with :CVEC).")

(defun %cvec-owner-table (db alias cnames)
  "Return the catalog table in DB whose cached column-name vector is EQ to
CNAMES (unwrapping implicit-rowid augmented vectors through
*IMPLICIT-ROWID-ORIG-COLS* when active), or NIL when CNAMES belongs to a
derived subquery, CTE, view, or USING merged group.  Resolves table aliases
(e.g. `FROM leak a') cleanly and caches results per query inside
*QUERY-COLLATION-CACHE* when bound."
  (when (and db cnames)
    (let* ((raw-map (and (boundp '*implicit-rowid-orig-cols*)
                         (symbol-value '*implicit-rowid-orig-cols*)))
           (key-cnames (or (and raw-map (> (hash-table-count raw-map) 0)
                                (gethash cnames raw-map))
                           cnames)))
      (when (and (stringp alias) (not (cte-lookup alias)))
        (let ((tbl (find-table db alias)))
          (when (and tbl (eq key-cnames (table-col-name-vec tbl)))
            (return-from %cvec-owner-table tbl))))
      (let ((cache *query-collation-cache*))
        (when (and cache (eq (car cache) db))
          (dolist (e (cdr cache))
            (when (and (eq (car e) :cvec) (eq (cadr e) key-cnames))
              (return-from %cvec-owner-table (caddr e))))))
      (let ((hit nil))
        (maphash (lambda (k tbl)
                   (declare (ignore k))
                   (when (and (null hit) (eq key-cnames (table-col-name-vec tbl)))
                     (setq hit tbl)))
                 (asql-db-tables db))
        (when (and (null hit) (asql-db-temp-tables db))
          (maphash (lambda (k tbl)
                     (declare (ignore k))
                     (when (and (null hit) (eq key-cnames (table-col-name-vec tbl)))
                       (setq hit tbl)))
                   (asql-db-temp-tables db)))
        (let ((cache *query-collation-cache*))
          (when (and cache (eq (car cache) db))
            (setf (cdr cache) (cons (list :cvec key-cnames hit) (cdr cache)))))
        hit))))

(defun %groups-colinfo (db groups table name)
  "Unambiguous COLINFO for TABLE.NAME within GROUPS (list of (ALIAS . NAMES-VEC))
in DB.  Returns (values COLINFO RESOLVED-P): RESOLVED-P is T whenever TABLE.NAME
matched a group in GROUPS (including derived subquery/CTE/view/ambiguous groups,
for which COLINFO is NIL so callers MUST NOT fall back to searching unrelated
catalog tables)."
  (when (and db groups)
    (let ((found nil)
          (count 0))
      (dolist (g groups)
        (let ((alias (car g))
              (cnames (cdr g)))
          (when (or (null table) (and alias (stringp alias) (string= alias table)))
            (let ((n (length cnames)))
              (dotimes (i n)
                (when (string= (aref cnames i) name)
                  (incf count)
                  (when (= count 1)
                    (let ((tbl (%cvec-owner-table db alias cnames)))
                      (when tbl
                        (let ((tcols (asql-table-columns tbl)))
                          (when (< i (length tcols))
                            (setq found (aref tcols i)))))))
                  (return)))))))
      (cond ((= count 1) (values found t))
            ((> count 1) (values nil t))
            (t (values nil nil))))))

(defun %rowframe-colinfo (db frame table name)
  "Resolve TABLE.NAME inside a single ROWFRAME without allocating.
Returns (values COLINFO RESOLVED-P)."
  (when (and db frame)
    (let ((groups (rowframe-groups frame))
          (found nil)
          (count 0))
      (when groups
        (dolist (cg groups)
          (let ((alias (colgroup-alias cg))
                (cnames (colgroup-names cg)))
            (when (or (null table) (and alias (stringp alias) (string= alias table)))
              (let ((n (length cnames)))
                (dotimes (i n)
                  (when (string= (aref cnames i) name)
                    (incf count)
                    (when (= count 1)
                      (let ((tbl (%cvec-owner-table db alias cnames)))
                        (when tbl
                          (let ((tcols (asql-table-columns tbl)))
                            (when (< i (length tcols))
                              (setq found (aref tcols i)))))))
                    (return)))))))
        (cond ((= count 1) (values found t))
              ((> count 1) (values nil t))
              (t (values nil nil)))))))

(defun %ectx-colinfo (db ec table name)
  "Resolve TABLE.NAME against EC's frame and outer frames.
Returns (values COLINFO RESOLVED-P)."
  (when (and db ec)
    (multiple-value-bind (ci ok) (%rowframe-colinfo db (ectx-frame ec) table name)
      (when ok (return-from %ectx-colinfo (values ci t))))
    (dolist (of (ectx-outers ec))
      (multiple-value-bind (ci ok) (%rowframe-colinfo db of table name)
        (when ok (return-from %ectx-colinfo (values ci t))))))
  (values nil nil))

(defun %resolve-colinfo-scoped (db table name groups ec)
  "Resolve TABLE.NAME in GROUPS or EC.  Returns (values COLINFO RESOLVED-P)."
  (when groups
    (multiple-value-bind (ci ok) (%groups-colinfo db groups table name)
      (when ok (return-from %resolve-colinfo-scoped (values ci t)))))
  (when ec
    (multiple-value-bind (ci ok) (%ectx-colinfo db ec table name)
      (when ok (return-from %resolve-colinfo-scoped (values ci t)))))
  (values nil nil))

(defun %db-column-affinity-uncached (db name table)
  "Declared SQLite affinity of column NAME (of TABLE when qualified) in DB, or
NIL when it cannot be determined unambiguously."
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
                     (let ((aff (sql-type-affinity (colinfo-type c))))
                       (if (null found)
                           (setq found aff)
                           (unless (eq found aff)
                             (setq ambiguous t)))))))))))
       (asql-db-tables db))
      (if (or ambiguous (zerop count)) nil found))))

(defun %db-column-affinity-cached (db name table)
  "Cached catalog lookup for DB-COLUMN-AFFINITY when no GROUPS/EC matched."
  (let ((acache *query-affinity-cache*))
    (cond
      ((and acache (eq (car acache) db))
       (let ((entries (cdr acache)))
         (dolist (e entries
                  (let ((v (%db-column-affinity-uncached db name table)))
                    (setf (cdr acache) (cons (list table name v) entries))
                    v))
           (when (and (equal (car e) table) (string= (cadr e) name))
             (return (caddr e))))))
      ((and *query-collation-cache* (eq (car *query-collation-cache*) db))
       (let ((entries (cdr *query-collation-cache*)))
         (dolist (e entries
                  (let ((v (%db-column-affinity-uncached db name table)))
                    (setf (cdr *query-collation-cache*)
                          (cons (list :aff table name v) entries))
                    v))
           (when (and (eq (car e) :aff)
                      (equal (cadr e) table)
                      (string= (caddr e) name))
             (return (cadddr e))))))
      (t (%db-column-affinity-uncached db name table)))))

(defun db-column-affinity (db name table &optional groups ec)
  "Declared SQLite affinity of column NAME (of TABLE when qualified) in DB,
preferring unambiguous resolution within GROUPS / EC.  When GROUPS or EC
matches a derived subquery/CTE/view column, returns NIL instead of leaking an
unrelated catalog table's affinity."
  (when db
    (multiple-value-bind (ci resolved) (%resolve-colinfo-scoped db table name groups ec)
      (if resolved
          (and ci (sql-type-affinity (colinfo-type ci)))
          (%db-column-affinity-cached db name table)))))

(defun %select-expr-affinity (q db)
  "Affinity of the single projected column of SELECT Q, or :none.
Only resolves column affinity from an explicit base table in Q's FROM clause,
never by searching unrelated catalog tables (so derived subqueries such as
`SELECT b FROM (SELECT 10 AS b)' stay :none, matching SQLite)."
  (when (and (stmt-select-p q)
             (= (length (stmt-select-columns q)) 1))
    (let ((it (first (stmt-select-columns q))))
      (when (select-item-p it)
        (let ((e (select-item-expr it))
              (from (stmt-select-from q)))
          (do () ((not (collate-expr-p e)))
            (setq e (collate-expr-arg e)))
          (cond
            ((cast-expr-p e) (sql-type-affinity (cast-expr-type e)))
            ((subquery-expr-p e)
             (or (%select-expr-affinity (subquery-expr-query e) db) :none))
            ((col-expr-p e)
             (let* ((ctbl (col-expr-table e))
                    (cname (col-expr-name e)))
               (if (and (table-ref-p from)
                        (not (cte-lookup (table-ref-name from))))
                   (let* ((alias (or (table-ref-alias from) (table-ref-name from)))
                          (tbl (find-table db (db-qual-name
                                               (asql.sql::table-ref-schema from)
                                               (table-ref-name from)))))
                     (if (and tbl
                              (or (null ctbl)
                                  (string= ctbl alias)
                                  (string= ctbl (asql-table-name tbl))))
                         (let* ((cols (asql-table-columns tbl))
                                (n (length cols)))
                           (or (dotimes (i n nil)
                                 (let ((c (aref cols i)))
                                   (when (string= (colinfo-name c) cname)
                                     (return (sql-type-affinity (colinfo-type c))))))
                               :none))
                         :none))
                   :none)))
            (t :none)))))))

(defun expr-affinity (e db &optional groups ec)
  "SQLite expression affinity of E (:integer, :real, :numeric, :text, :blob, or :none)."
  (cond
    ((collate-expr-p e) (expr-affinity (collate-expr-arg e) db groups ec))
    ((col-expr-p e)
     (or (db-column-affinity db (col-expr-name e) (col-expr-table e) groups ec) :none))
    ((cast-expr-p e) (sql-type-affinity (cast-expr-type e)))
    ((subquery-expr-p e)
     (or (%select-expr-affinity (subquery-expr-query e) db) :none))
    (t :none)))

(defvar *query-collation-cache* nil
  "Optional per-query cache (DB . ENTRIES) for DB-COLUMN-COLLATION.
Each entry is (TABLE NAME COLLATION-OR-NIL); bound fresh per SELECT so DDL
changes between statements can never observe stale collations.")

(defun %db-column-collation-uncached (db name table)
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

(defun db-column-collation (db name table &optional groups ec)
  "Declared collation of column NAME (of TABLE when qualified) in DB, or NIL
when it cannot be determined unambiguously.  Prefers unambiguous resolution
within GROUPS / EC; when GROUPS or EC matches a derived subquery/CTE/view
column, returns NIL instead of leaking an unrelated catalog table's collation."
  (when db
    (multiple-value-bind (ci resolved) (%resolve-colinfo-scoped db table name groups ec)
      (if resolved
          (and ci (colinfo-collation ci))
          (let ((cache *query-collation-cache*))
            (if (and cache (eq (car cache) db))
                (let ((entries (cdr cache)))
                  (dolist (e entries
                           (let ((v (%db-column-collation-uncached db name table)))
                             (setf (cdr cache) (cons (list table name v) entries))
                             v))
                    (when (and (equal (car e) table) (string= (cadr e) name))
                      (return (caddr e)))))
                (%db-column-collation-uncached db name table)))))))

(defun expr-collation-name (e db &optional groups ec)
  "The collation expression E uses: an explicit COLLATE, else the declared
collation of the column it names, else BINARY.  In PostgreSQL mode, interval
expressions return the internal sentinel \"__PG_INTERVAL__\" so ORDER BY uses
standardized microsecond comparison."
  (cond ((collate-expr-p e) (collate-expr-collation e))
        ((and (postgres-dialect-p)
              (eq (%pg-expr-val-kind e (or ec (%make-schema-ectx groups db))) :interval))
         "__PG_INTERVAL__")
        ((col-expr-p e)
         (or (db-column-collation db (col-expr-name e) (col-expr-table e) groups ec) "BINARY"))
        (t "BINARY")))

(defun expr-explicit-collation (e)
  "The collation an explicit COLLATE node carries, or NIL."
  (and (collate-expr-p e) (collate-expr-collation e)))

(defun compare-collation (db left right &optional groups ec)
  "Collation of `LEFT <op> RIGHT': an explicit COLLATE wins (left first), then
the declared collation of a named column, else BINARY."
  (or (expr-explicit-collation left)
      (expr-explicit-collation right)
      (let ((lc (and (col-expr-p left)
                     (db-column-collation db (col-expr-name left) (col-expr-table left) groups ec))))
        (if (and lc (not (string= lc "BINARY")))
            lc
            (let ((rc (and (col-expr-p right)
                           (db-column-collation db (col-expr-name right) (col-expr-table right) groups ec))))
              (if (and rc (not (string= rc "BINARY")))
                  rc
                  "BINARY"))))))

(defun %normalize-coll (coll)
  "Represent default BINARY collation as NIL so SQL-VALUE-COMPARE skips collation checks."
  (if (and coll (string= coll "BINARY")) nil coll))

(defun %resolve-col-gi-ci (groups table name)
  "Resolve TABLE.NAME against RSource GROUPS (list of (ALIAS . NAMES-VEC))
using FRAME-LOOKUP rules, returning (values GI CI) or NIL when missing,
ambiguous, excluded, or shadowed by trigger NEW/OLD."
  (when (null groups) (return-from %resolve-col-gi-ci nil))
  (when (and table (string-equal table "excluded"))
    (return-from %resolve-col-gi-ci nil))
  (let ((merged-gi nil) (merged-ci nil)
        (hit-gi nil) (hit-ci nil)
        (matches 0)
        (gi 0))
    (dolist (g groups)
      (let ((alias (car g))
            (names (cdr g)))
        (when (or (null table)
                  (and alias (stringp alias) (string= alias table)))
          (let ((n (length names)))
            (dotimes (ci n)
              (when (string= (aref names ci) name)
                (if (and (null table)
                         (stringp alias)
                         (string= alias *using-group-alias*))
                    (setq merged-gi gi merged-ci ci)
                    (progn
                      (incf matches)
                      (when (= matches 1)
                        (setq hit-gi gi hit-ci ci))))
                (return))))))
      (incf gi))
    (cond (merged-gi (values merged-gi merged-ci))
          ((= matches 1) (values hit-gi hit-ci))
          (t nil))))

(defparameter *fts5-aux-func-names*
  '("bm25" "highlight" "snippet" "fts5" "fts5_locale" "fts5_get_locale" "fts5_insttoken"
    "rtreecheck" "rtreedepth" "rtreenode")
  "FTS5 and R-Tree functions that inspect raw COL-EXPR AST nodes for table names.")

(defvar *pg-suppress-const-fold* nil
  "Non-NIL inside unreachable PG CASE branches so nested CASE folding is skipped.")

(defun %pg-const-expr-p (e)
  "True when AST expression E is a pure constant tree (no columns/params/subqueries/calls)."
  (cond
    ((null e) nil)
    ((lit-expr-p e) t)
    ((unary-expr-p e) (%pg-const-expr-p (unary-expr-arg e)))
    ((binary-expr-p e)
     (and (%pg-const-expr-p (binary-expr-left e))
          (%pg-const-expr-p (binary-expr-right e))))
    ((cast-expr-p e) (%pg-const-expr-p (cast-expr-arg e)))
    ((collate-expr-p e) (%pg-const-expr-p (collate-expr-arg e)))
    ((is-null-expr-p e) (%pg-const-expr-p (is-null-expr-arg e)))
    ((is-distinct-expr-p e)
     (and (%pg-const-expr-p (is-distinct-expr-left e))
          (%pg-const-expr-p (is-distinct-expr-right e))))
    ((between-expr-p e)
     (and (%pg-const-expr-p (between-expr-arg e))
          (%pg-const-expr-p (between-expr-low e))
          (%pg-const-expr-p (between-expr-high e))))
    ((case-expr-p e)
     (and (or (null (case-expr-operand e))
              (%pg-const-expr-p (case-expr-operand e)))
          (every (lambda (w)
                   (and (%pg-const-expr-p (car w))
                        (%pg-const-expr-p (cdr w))))
                 (case-expr-whens e))
          (or (null (case-expr-else e))
              (%pg-const-expr-p (case-expr-else e)))))
    (t nil)))

(defun %pg-check-case-reachable-consts (e db groups)
  "Replicate PostgreSQL planner eval_const_expressions on CASE: evaluate constant
THEN/ELSE branches that are not proven unreachable by earlier constant WHENs."
  (let ((operand (case-expr-operand e))
        (ec (make-ectx :db db))
        (decided nil))
    (if operand
        (if (%pg-const-expr-p operand)
            (let ((ov (eval-expr operand ec))
                  (oa (expr-affinity operand db groups)))
              (dolist (w (case-expr-whens e))
                (when decided (return))
                (let ((we (car w))
                      (te (cdr w)))
                  (if (%pg-const-expr-p we)
                      (let ((tv (eval-expr we ec)))
                        (when (and (not (sql-null-p ov)) (not (sql-null-p tv)))
                          (multiple-value-bind (laff raff)
                              (sql-comparison-affinities oa (expr-affinity we db groups))
                            (when (= 0 (sql-value-compare
                                        (if laff (sql-apply-affinity ov laff) ov)
                                        (if raff (sql-apply-affinity tv raff) tv)
                                        (%normalize-coll (compare-collation db operand we groups))))
                              (when (%pg-const-expr-p te) (eval-expr te ec))
                              (setq decided t)))))
                      (when (%pg-const-expr-p te) (eval-expr te ec))))))
            (dolist (w (case-expr-whens e))
              (when (%pg-const-expr-p (cdr w))
                (eval-expr (cdr w) ec))))
        (dolist (w (case-expr-whens e))
          (when decided (return))
          (let ((we (car w))
                (te (cdr w)))
            (if (%pg-const-expr-p we)
                (let ((cv (eval-expr we ec)))
                  (when (%pg-eval-truthy-p cv we ec)
                    (when (%pg-const-expr-p te) (eval-expr te ec))
                    (setq decided t)))
                (when (%pg-const-expr-p te) (eval-expr te ec))))))
    (when (and (not decided) (case-expr-else e) (%pg-const-expr-p (case-expr-else e)))
      (eval-expr (case-expr-else e) ec))))

(defun compile-query-expr (e groups db)
  "Produce a query-local copy of expression E with unambiguous column refs
pre-resolved to COLREF-NODE and comparison/BETWEEN collations hoisted into
CMP-NODE / BETWEEN-NODE.  Never mutates cached AST nodes."
  (cond
    ((null e) nil)
    ((col-expr-p e)
     (multiple-value-bind (gi ci)
         (%resolve-col-gi-ci groups (col-expr-table e) (col-expr-name e))
       (if gi (make-colref-node :gi gi :ci ci) e)))
    ((lit-expr-p e) e)
    ((colref-node-p e) e)
    ((cmp-node-p e) e)
    ((between-node-p e) e)
    ((in-const-node-p e) e)
    ((case-node-p e) e)
    ((binary-expr-p e)
     (let* ((op (binary-expr-op e))
            (orig-l (binary-expr-left e))
            (orig-r (binary-expr-right e)))
       (cond
         ((and (member op '(:eq :ne :lt :le :gt :ge))
               (or (%row-like-p orig-l) (%row-like-p orig-r)
                   (subquery-expr-p orig-l) (subquery-expr-p orig-r)))
          ;; Keep row-value / subquery comparisons intact so expr-affinity and
          ;; compare-collation see the original col-expr nodes.
          e)
         ((member op '(:eq :ne :lt :le :gt :ge))
          (let* ((coll (%normalize-coll (compare-collation db orig-l orig-r groups)))
                 (la (expr-affinity orig-l db groups))
                 (ra (expr-affinity orig-r db groups)))
            (multiple-value-bind (al ar) (sql-comparison-affinities la ra)
              (let ((nl (compile-query-expr orig-l groups db))
                    (nr (compile-query-expr orig-r groups db)))
                (make-cmp-node :op op :left nl :right nr :coll coll
                               :laff al :raff ar)))))
         (t
          (let ((nl (compile-query-expr orig-l groups db))
                (nr (compile-query-expr orig-r groups db)))
            (if (and (eq nl orig-l) (eq nr orig-r))
                e
                (make-binary-expr :op op :left nl :right nr)))))))
    ((row-expr-p e) e)
    ((unary-expr-p e)
     (let* ((orig (unary-expr-arg e))
            (na (compile-query-expr orig groups db)))
       (if (eq na orig) e (make-unary-expr :op (unary-expr-op e) :arg na))))
    ((collate-expr-p e)
     (let* ((orig (collate-expr-arg e))
            (na (compile-query-expr orig groups db)))
       (if (eq na orig) e (make-collate-expr :arg na :collation (collate-expr-collation e)))))
    ((between-expr-p e)
     (let* ((oa (between-expr-arg e))
            (ol (between-expr-low e))
            (oh (between-expr-high e)))
       (if (or (%row-like-p oa) (%row-like-p ol) (%row-like-p oh)
               (subquery-expr-p oa) (subquery-expr-p ol) (subquery-expr-p oh))
           e
           (let* ((coll (%normalize-coll (compare-collation db oa ol groups)))
                  (aa (expr-affinity oa db groups))
                  (la (expr-affinity ol db groups))
                  (ha (expr-affinity oh db groups)))
             (multiple-value-bind (a-lo lo-a) (sql-comparison-affinities aa la)
               (multiple-value-bind (a-hi hi-a) (sql-comparison-affinities aa ha)
                 (let ((na (compile-query-expr oa groups db))
                       (nl (compile-query-expr ol groups db))
                       (nh (compile-query-expr oh groups db)))
                   (make-between-node :arg na :low nl :high nh
                                      :not-p (between-expr-not-p e) :coll coll
                                      :a-lo a-lo :lo-a lo-a :a-hi a-hi :hi-a hi-a))))))))
    ((is-null-expr-p e)
     (let* ((orig (is-null-expr-arg e))
            (na (compile-query-expr orig groups db)))
       (if (eq na orig) e (make-is-null-expr :arg na :not-p (is-null-expr-not-p e)))))
    ((is-distinct-expr-p e)
     (let* ((ol (is-distinct-expr-left e))
            (or- (is-distinct-expr-right e))
            (nl (compile-query-expr ol groups db))
            (nr (compile-query-expr or- groups db)))
       (if (and (eq nl ol) (eq nr or-))
           e
           (make-is-distinct-expr :left nl :right nr :not-p (is-distinct-expr-not-p e)))))
    ((cast-expr-p e)
     (let* ((orig (cast-expr-arg e))
            (na (compile-query-expr orig groups db)))
       (if (eq na orig) e (make-cast-expr :arg na :type (cast-expr-type e)))))
    ((like-expr-p e)
     (let* ((oa (like-expr-arg e))
            (op (like-expr-pattern e))
            (oe (like-expr-escape e))
            (na (compile-query-expr oa groups db))
            (np (compile-query-expr op groups db))
            (ne (compile-query-expr oe groups db)))
       (if (and (eq na oa) (eq np op) (eq ne oe))
           e
           (make-like-expr :arg na :pattern np :escape ne
                           :not-p (like-expr-not-p e)
                           :glob-p (like-expr-glob-p e)
                           :ilike-p (like-expr-ilike-p e)))))
    ((func-expr-p e)
     (if (or (func-expr-over e)
             (func-expr-filter e)
             (func-expr-order-by e)
             (aggregate-func-node-p e)
             (member (string-downcase (func-expr-name e))
                     *fts5-aux-func-names* :test #'string=))
         e
         (let* ((orig-args (func-expr-args e))
                (changed nil)
                (new-args nil))
           (dolist (a orig-args)
             (let ((na (compile-query-expr a groups db)))
               (unless (eq na a) (setq changed t))
               (push na new-args)))
           (if changed
               (make-func-expr :name (func-expr-name e)
                               :args (nreverse new-args)
                               :distinct (func-expr-distinct e)
                               :star (func-expr-star e)
                               :filter nil
                               :over nil)
               e))))
    ((in-expr-p e)
     (let* ((q (in-expr-query e))
            (arg-e (in-expr-arg e))
            (items (in-expr-items e)))
       (if (or q
               (%row-like-p arg-e)
               (subquery-expr-p arg-e)
               (not (or (lit-expr-p arg-e)
                        (colref-node-p arg-e)
                        (and (col-expr-p arg-e)
                             (%resolve-col-gi-ci groups (col-expr-table arg-e) (col-expr-name arg-e))))))
           e
           (let ((all-lit t))
             (dolist (it items)
               (unless (and (lit-expr-p it)
                            (not (%row-like-p it)))
                 (setq all-lit nil)
                 (return)))
             (if (not all-lit)
                 e
                 (let* ((vaff (expr-affinity arg-e db groups))
                        (coll (%normalize-coll (expr-collation-name arg-e db groups)))
                        (has-null nil)
                        (empty (null items))
                        (shared-init nil)
                        (shared-laff nil)
                        (shared-raff nil)
                        (aff-ok t)
                        (ht (when items (make-hash-table :test 'equal :size (max 8 (* 2 (length items)))))))
                   (dolist (it items)
                     (let ((rv (let ((raw (lit-expr-value it)))
                                 (if (eq raw :null) +sql-null+ raw))))
                       (if (sql-null-p rv)
                           (setq has-null t)
                           (multiple-value-bind (laff raff)
                               (sql-comparison-affinities vaff (expr-affinity it db groups))
                             (if (not shared-init)
                                 (setq shared-init t
                                       shared-laff laff
                                       shared-raff raff)
                                 (unless (and (eq laff shared-laff) (eq raff shared-raff))
                                   (setq aff-ok nil)
                                   (return)))
                             (let ((rk (sql-collate-key
                                        (if raff (sql-apply-affinity rv raff) rv)
                                        coll)))
                               (setf (gethash rk ht) t))))))
                   (if (not aff-ok)
                       e
                       (make-in-const-node :arg (compile-query-expr arg-e groups db)
                                           :not-p (in-expr-not-p e)
                                           :coll coll
                                           :laff shared-laff
                                           :ht ht
                                           :has-null has-null
                                           :empty empty))))))))
    ((case-expr-p e)
     (when (and (postgres-dialect-p) (not *pg-suppress-const-fold*))
       (%pg-check-case-reachable-consts e db groups))
     (let ((operand (case-expr-operand e))
           (*pg-suppress-const-fold* t))
       (if operand
           (let ((oa (expr-affinity operand db groups))
                 (cwhens nil))
             (dolist (w (case-expr-whens e))
               (let ((we (car w))
                     (te (cdr w)))
                 (multiple-value-bind (laff raff)
                     (sql-comparison-affinities oa (expr-affinity we db groups))
                   (let ((coll (%normalize-coll (compare-collation db operand we groups))))
                     (push (list (compile-query-expr we groups db)
                                 (compile-query-expr te groups db)
                                 laff raff coll)
                           cwhens)))))
             (make-case-node :operand (compile-query-expr operand groups db)
                             :operand-aff oa
                             :whens (nreverse cwhens)
                             :else (compile-query-expr (case-expr-else e) groups db)))
           (let ((cwhens nil))
             (dolist (w (case-expr-whens e))
               (push (cons (compile-query-expr (car w) groups db)
                           (compile-query-expr (cdr w) groups db))
                     cwhens))
             (make-case-node :operand nil
                             :operand-aff nil
                             :whens (nreverse cwhens)
                             :else (compile-query-expr (case-expr-else e) groups db))))))
    ;; Keep match-expr, exists-expr, subquery-expr, param-expr,
    ;; raise-expr, star-expr untouched (they either inspect col-expr directly for
    ;; collations/table names or run their own SELECT compilation).
    (t e)))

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

(defvar *current-exec-db* nil
  "Active ASQL-DB bound dynamically during statement execution (for changes/last_insert_rowid).")

(defun sql-like-cs-match-p (text pattern esc)
  "Case-sensitive LIKE matcher (for PRAGMA case_sensitive_like = ON)."
  (let ((slen (length text))
        (plen (length pattern)))
    (labels ((rec (si pj)
               (cond
                 ((>= pj plen) (>= si slen))
                 (t (let ((pc (char pattern pj)))
                      (cond
                        ((and esc (char= pc esc))
                         (if (>= (1+ pj) plen)
                             (and (< si slen)
                                  (char= (char text si) pc)
                                  (rec (1+ si) (1+ pj)))
                             (and (< si slen)
                                  (char= (char text si) (char pattern (1+ pj)))
                                  (rec (1+ si) (+ pj 2)))))
                        ((char= pc #\%) (or (rec si (1+ pj))
                                            (and (< si slen) (rec (1+ si) pj))))
                        ((char= pc #\_) (and (< si slen) (rec (1+ si) (1+ pj))))
                        (t (and (< si slen)
                                (char= (char text si) pc)
                                (rec (1+ si) (1+ pj))))))))))
      (rec 0 0))))

(defun sql-like-cs (text pattern esc)
  "NULL-propagating case-sensitive LIKE. Returns 1/0/NULL."
  (if (or (sql-null-p text) (sql-null-p pattern))
      +sql-null+
      (let* ((ttext (sql-to-text text))
             (tpat (sql-to-text pattern))
             (esc-ch (cond ((or (null esc) (sql-null-p esc)) nil)
                           (t (let ((es (sql-to-text esc)))
                                (when (/= (length es) 1)
                                  (error 'sql-runtime-error
                                         :message "ESCAPE expression must be a single character"))
                                (char es 0))))))
        (if (sql-like-cs-match-p ttext tpat esc-ch) 1 0))))

(defun %sql-regex-ch-eq (a b ci-p)
  (if ci-p (sql-char-ci-equal a b) (char= a b)))

(defun %sql-regex-in-range-p (tc lo hi ci-p)
  (if ci-p
      (let ((c (char-downcase tc))
            (l (char-downcase lo))
            (h (char-downcase hi)))
        (and (char>= c l) (char<= c h)))
      (and (char>= tc lo) (char<= tc hi))))

(defun %sql-regex-parse-class (pattern pos plen)
  "Parse [...] starting after '['. Returns (CONS (:class negated items) next-pos)."
  (let ((j pos)
        (negated nil)
        (items nil)
        (first-p t))
    (when (and (< j plen) (char= (char pattern j) #\^))
      (setq negated t)
      (incf j))
    (loop while (< j plen) do
      (let ((c (char pattern j)))
        (when (and (not first-p) (char= c #\]))
          (return-from %sql-regex-parse-class
            (cons (list :class negated (nreverse items)) (1+ j))))
        (setq first-p nil)
        (cond
          ((and (char= c #\\) (< (1+ j) plen))
           (let ((ec (char pattern (1+ j))))
             (push ec items)
             (incf j 2)))
          ((and (< (+ j 2) plen)
                (char= (char pattern (1+ j)) #\-)
                (not (char= (char pattern (+ j 2)) #\])))
           (push (cons c (char pattern (+ j 2))) items)
           (incf j 3))
          (t
           (push c items)
           (incf j)))))
    ;; Unterminated '[': treat opening '[' as literal
    (cons (list :lit #\[) pos)))

(defun %sql-regex-parse-alt (pattern pos plen)
  "Parse alternation (branch | branch ...). Returns (CONS node next-pos)."
  (let ((res (%sql-regex-parse-seq pattern pos plen)))
    (let ((branches (list (car res)))
          (j (cdr res)))
      (loop while (and (< j plen) (char= (char pattern j) #\|)) do
        (let ((next (%sql-regex-parse-seq pattern (1+ j) plen)))
          (push (car next) branches)
          (setq j (cdr next))))
      (if (null (cdr branches))
          (cons (car branches) j)
          (cons (cons :alt (nreverse branches)) j)))))

(defun %sql-regex-parse-seq (pattern pos plen)
  "Parse concatenation of quantified atoms. Returns (CONS node next-pos)."
  (let ((elems nil)
        (j pos))
    (loop while (< j plen) do
      (let ((c (char pattern j)))
        (when (or (char= c #\|) (char= c #\)))
          (return))
        (let ((atom-res
                (cond
                  ((char= c #\^) (cons (list :bol) (1+ j)))
                  ((char= c #\$) (cons (list :eol) (1+ j)))
                  ((char= c #\.) (cons (list :any) (1+ j)))
                  ((char= c #\[) (%sql-regex-parse-class pattern (1+ j) plen))
                  ((char= c #\()
                   (let ((inner (%sql-regex-parse-alt pattern (1+ j) plen)))
                     (if (and (< (cdr inner) plen) (char= (char pattern (cdr inner)) #\)))
                         (cons (car inner) (1+ (cdr inner)))
                         inner)))
                  ((char= c #\\)
                   (if (< (1+ j) plen)
                       (cons (list :lit (char pattern (1+ j))) (+ j 2))
                       (cons (list :lit #\\) (1+ j))))
                  (t (cons (list :lit c) (1+ j))))))
          (let ((atom (car atom-res))
                (nj (cdr atom-res)))
            (if (and (< nj plen)
                     (let ((q (char pattern nj)))
                       (or (char= q #\*) (char= q #\+) (char= q #\?))))
                (let ((q (char pattern nj)))
                  (push (list :quant
                              (cond ((char= q #\*) :*)
                                    ((char= q #\+) :+)
                                    (t :?))
                              atom)
                        elems)
                  (setq j (1+ nj)))
                (progn
                  (push atom elems)
                  (setq j nj)))))))
    (cond ((null elems) (cons (list :seq) j))
          ((null (cdr elems)) (cons (car elems) j))
          (t (cons (cons :seq (nreverse elems)) j)))))

(defun %sql-regex-match-class-p (tc negated items ci-p)
  (let ((hit nil))
    (dolist (it items)
      (when (if (consp it)
                (%sql-regex-in-range-p tc (car it) (cdr it) ci-p)
                (%sql-regex-ch-eq tc it ci-p))
        (setq hit t)
        (return)))
    (if negated (not hit) hit)))

(defun sql-regex-match-p (text pattern &optional ci-p)
  "Unanchored POSIX ERE matcher supporting ^, $, ., *, +, ?, [...], (...), |, \\x.
When CI-P is true, character matching is case-insensitive."
  (let* ((slen (length text))
         (plen (length pattern))
         (ast (car (%sql-regex-parse-alt pattern 0 plen))))
    (labels ((match-node (node si cont)
               (let ((tag (car node)))
                 (cond
                   ((eq tag :bol)
                    (and (= si 0) (funcall cont si)))
                   ((eq tag :eol)
                    (and (= si slen) (funcall cont si)))
                   ((eq tag :any)
                    (and (< si slen) (funcall cont (1+ si))))
                   ((eq tag :lit)
                    (and (< si slen)
                         (%sql-regex-ch-eq (char text si) (second node) ci-p)
                         (funcall cont (1+ si))))
                   ((eq tag :class)
                    (and (< si slen)
                         (%sql-regex-match-class-p (char text si)
                                                   (second node)
                                                   (third node)
                                                   ci-p)
                         (funcall cont (1+ si))))
                   ((eq tag :seq)
                    (match-seq (cdr node) si cont))
                   ((eq tag :alt)
                    (dolist (b (cdr node) nil)
                      (when (match-node b si cont)
                        (return t))))
                   ((eq tag :quant)
                    (let ((kind (second node))
                          (atom (third node)))
                      (cond
                        ((eq kind :?)
                         (or (match-node atom si cont)
                             (funcall cont si)))
                        ((eq kind :*)
                         (match-star atom si cont))
                        ((eq kind :+)
                         (match-node atom si
                                     (lambda (si2)
                                       (match-star atom si2 cont))))
                        (t nil))))
                   (t nil))))
             (match-star (atom si cont)
               (or (match-node atom si
                               (lambda (si2)
                                 (and (> si2 si)
                                      (match-star atom si2 cont))))
                   (funcall cont si)))
             (match-seq (nodes si cont)
               (if (null nodes)
                   (funcall cont si)
                   (match-node (car nodes) si
                               (lambda (si2)
                                 (match-seq (cdr nodes) si2 cont))))))
      (dotimes (start (1+ slen) nil)
        (when (match-node ast start (lambda (si) (declare (ignore si)) t))
          (return t))))))

(defun sql-regex (text pattern ci-p not-p)
  "NULL-propagating POSIX ERE match (~, ~*, !~, !~*). Returns 1/0/NULL."
  (if (or (sql-null-p text) (sql-null-p pattern))
      +sql-null+
      (let ((matched (sql-regex-match-p (sql-to-text text) (sql-to-text pattern) ci-p)))
        (if not-p
            (if matched 0 1)
            (if matched 1 0)))))

(defun %row-value-misused ()
  (error 'sql-runtime-error :code "21000" :message "row value misused"))

(defun %pg-row-constructor-p (e)
  "True when E is a PostgreSQL `ROW(...)' constructor call."
  (and (postgres-dialect-p)
       (func-expr-p e)
       (not (func-expr-over e))
       (not (func-expr-filter e))
       (string-equal (func-expr-name e) "row")))

(defun %row-like-p (e)
  "True when E is a ROW-EXPR or a PostgreSQL `ROW(...)' constructor."
  (or (row-expr-p e) (%pg-row-constructor-p e)))

(defun %row-like-items (e)
  "Element AST expressions for a ROW-EXPR or PostgreSQL `ROW(...)' constructor."
  (if (row-expr-p e)
      (row-expr-items e)
      (func-expr-args e)))

(defun %pg-eval-row-elem (a ec)
  "Evaluate one field AST A of a PG record constructor for composite formatting."
  (let ((v (eval-expr a ec)))
    (cond
      ((sql-null-p v) +sql-null+)
      ((%pg-bool-ast-p a ec)
       (if (sql-truthy-p (%pg-coerce-bool-val v a ec)) "t" "f"))
      ((eq (%pg-expr-val-kind a ec) :interval)
       (%pg-parse-and-format-interval (sql-to-text v)))
      ((sql-blob-p v)
       (concatenate 'string "\\x" (bytes-to-hex v)))
      (t v))))

(defun %pg-eval-row-constructor (items ec)
  "Evaluate PostgreSQL `ROW(...)' or parenthesized record constructor ITEMS to composite text."
  (let ((vals nil))
    (dolist (it items)
      (if (star-expr-p it)
          (let ((sv (%pg-resolve-star-values ec (star-expr-table it))))
            (dotimes (j (length sv))
              (push (aref sv j) vals)))
          (push (%pg-eval-row-elem it ec) vals)))
    (%pg-json-format-composite-row (coerce (nreverse vals) 'simple-vector))))

(defun %nested-row-vec-p (v)
  "True when V is a nested row-value vector (not a string or bytea blob)."
  (and (vectorp v) (not (stringp v)) (not (sql-blob-p v))))

(defun %nested-row-elems (e)
  "Element AST list when E is a ROW-EXPR or PG ROW(...) constructor, else NIL."
  (when (and e (%row-like-p e))
    (%row-like-items e)))

(defun eval-row-or-scalar (e ec)
  "Evaluate E as either (values VECTOR :row) for row values / multi-column
subqueries, or (values VALUE :scalar) for ordinary expressions and 1-column
subqueries."
  (cond
    ((and (postgres-dialect-p) (star-expr-p e))
     (values (%pg-resolve-star-values ec (star-expr-table e)) :row))
    ((%row-like-p e)
     (let* ((items (%row-like-items e))
            (vals nil))
       (dolist (it items (values (coerce (nreverse vals) 'simple-vector) :row))
         (cond
           ((and (postgres-dialect-p) (star-expr-p it))
            (let ((sv (%pg-resolve-star-values ec (star-expr-table it))))
              (dotimes (j (length sv))
                (push (aref sv j) vals))))
           ((and (postgres-dialect-p) (%row-like-p it))
            (multiple-value-bind (nested nkind) (eval-row-or-scalar it ec)
              (declare (ignore nkind))
              (push nested vals)))
           (t
            (push (eval-expr it ec) vals))))))
    ((subquery-expr-p e)
     (let ((q (subquery-expr-query e)))
       (multiple-value-bind (cval chit) (%try-eval-corr-scalar-count q (ectx-db ec) ec)
         (if chit
             (values cval :scalar)
             (multiple-value-bind (cols rows)
                 (exec-select q (ectx-db ec) (ectx-params ec) ec)
               (let ((ncols (length cols)))
                 (cond ((= ncols 1)
                        (values (if rows (aref (first rows) 0) +sql-null+) :scalar))
                       ((> ncols 1)
                        (values (if rows (first rows) (make-null-vector ncols)) :row))
                       (t (values +sql-null+ :scalar)))))))))
    (t (values (eval-expr e ec) :scalar))))

(defun %safe-select-elem-exprs (stmt)
  "Extract context-free element metadata (explicit COLLATE / CAST) from a
simple SELECT's output columns, returning NIL for columns whose affinity or
collation depends on the subquery's own FROM scope (since EXEC-SELECT does not
yet return per-column affinity/collation metadata).
Strip inner expression args (keeping only an immediate CAST type, if any) so
EXPR-AFFINITY cannot unwrap COLLATE and leak outer-table column affinity."
  (when (stmt-select-p stmt)
    (let ((cols (stmt-select-columns stmt)))
      (unless (some (lambda (it) (star-expr-p (select-item-expr it))) cols)
        (mapcar (lambda (it)
                  (let ((e (select-item-expr it)))
                    (cond
                      ((collate-expr-p e)
                       (let ((base (collate-expr-arg e)))
                         (do () ((not (collate-expr-p base)))
                           (setq base (collate-expr-arg base)))
                         (make-collate-expr
                          :arg (if (cast-expr-p base)
                                   (make-cast-expr :arg (make-lit-expr :value :null)
                                                   :type (cast-expr-type base))
                                   (make-lit-expr :value :null))
                          :collation (collate-expr-collation e))))
                      ((cast-expr-p e)
                       (make-cast-expr :arg (make-lit-expr :value :null)
                                       :type (cast-expr-type e)))
                      (t nil))))
                cols)))))

(defun %row-operand-elems (e &optional (row-idx 0))
  "Element AST expressions for row-value operand E (ROW-EXPR, ROW(), or SUBQUERY-EXPR)
used for per-element collation/affinity resolution, or NIL when unavailable."
  (cond
    ((%row-like-p e) (%row-like-items e))
    ((subquery-expr-p e)
     (let ((q (subquery-expr-query e)))
       (cond
         ((stmt-values-p q) (nth row-idx (stmt-values-rows q)))
         ((stmt-select-p q) (%safe-select-elem-exprs q))
         (t nil))))
    (t nil)))

(defun %row-pair-affinity-and-coll (db le re ec)
  (let ((la (if le (expr-affinity le db nil ec) :none))
        (ra (if re (expr-affinity re db nil ec) :none))
        (coll (if (or le re) (compare-collation db le re nil ec) "BINARY")))
    (multiple-value-bind (al ar) (sql-comparison-affinities la ra)
      (values al ar coll))))

(defun %row-elem-compare (lv rv le re coll ec)
  "Compare two non-NULL row elements LV/RV, honoring PG interval comparison."
  (if (and (postgres-dialect-p)
           (or (eq (%pg-expr-val-kind le ec) :interval)
               (eq (%pg-expr-val-kind re ec) :interval)))
      (%pg-compare-interval-strings (sql-to-text lv) (sql-to-text rv))
      (sql-value-compare lv rv coll)))

(defun %pg-record-cmp-tri (lvec rvec &optional lelems relems db ec)
  "PostgreSQL `record_cmp' three-way comparison for nested composite fields.
Returns -1, 0, or 1; NULL equals NULL and sorts greater than non-NULL."
  (let ((n (length lvec)))
    (unless (= n (length rvec))
      (%row-value-misused))
    (dotimes (i n 0)
      (let ((lv (aref lvec i))
            (rv (aref rvec i)))
        (cond
          ((and (sql-null-p lv) (sql-null-p rv)) nil)
          ((sql-null-p lv) (return-from %pg-record-cmp-tri 1))
          ((sql-null-p rv) (return-from %pg-record-cmp-tri -1))
          ((or (%nested-row-vec-p lv) (%nested-row-vec-p rv))
           (unless (and (%nested-row-vec-p lv) (%nested-row-vec-p rv))
             (%row-value-misused))
           (let* ((lelem (and lelems (nth i lelems)))
                  (relem (and relems (nth i relems)))
                  (c (%pg-record-cmp-tri lv rv
                                         (%nested-row-elems lelem)
                                         (%nested-row-elems relem)
                                         db ec)))
             (unless (zerop c)
               (return-from %pg-record-cmp-tri c))))
          (t
           (let ((lelem (and lelems (nth i lelems)))
                 (relem (and relems (nth i relems))))
             (multiple-value-bind (al ar coll)
                 (%row-pair-affinity-and-coll db lelem relem ec)
               (when al (setq lv (sql-apply-affinity lv al)))
               (when ar (setq rv (sql-apply-affinity rv ar)))
               (let ((c (%row-elem-compare lv rv lelem relem coll ec)))
                 (unless (zerop c)
                   (return-from %pg-record-cmp-tri (if (< c 0) -1 1))))))))))))

(defun %row-compare-order-tri (lvec rvec &optional lelems relems db ec)
  "Three-way recursive row-value comparison returning -1, 0, 1, or +SQL-NULL+."
  (let ((n (length lvec)))
    (unless (= n (length rvec))
      (%row-value-misused))
    (dotimes (i n 0)
      (let ((lv (aref lvec i))
            (rv (aref rvec i)))
        (when (or (sql-null-p lv) (sql-null-p rv))
          (return-from %row-compare-order-tri +sql-null+))
        (let ((lelem (and lelems (nth i lelems)))
              (relem (and relems (nth i relems))))
          (if (and (postgres-dialect-p)
                   (or (%nested-row-vec-p lv) (%nested-row-vec-p rv)))
              (progn
                (unless (and (%nested-row-vec-p lv) (%nested-row-vec-p rv))
                  (%row-value-misused))
                (let ((c (%pg-record-cmp-tri lv rv
                                             (%nested-row-elems lelem)
                                             (%nested-row-elems relem)
                                             db ec)))
                  (unless (zerop c)
                    (return-from %row-compare-order-tri c))))
              (multiple-value-bind (al ar coll)
                  (%row-pair-affinity-and-coll db lelem relem ec)
                (when al (setq lv (sql-apply-affinity lv al)))
                (when ar (setq rv (sql-apply-affinity rv ar)))
                (let ((c (%row-elem-compare lv rv lelem relem coll ec)))
                  (unless (zerop c)
                    (return-from %row-compare-order-tri (if (< c 0) -1 1)))))))))))

(defun sql-compare-rows (op lvec rvec &optional lelems relems db ec)
  "SQLite row-value comparison (=, !=, <, <=, >, >=) returning 1, 0 or +SQL-NULL+."
  (let ((n (length lvec)))
    (unless (= n (length rvec))
      (%row-value-misused))
    (cond
      ((or (eq op :eq) (eq op :ne))
       (let ((saw-null nil))
         (dotimes (i n (if saw-null +sql-null+ (if (eq op :eq) 1 0)))
           (let ((lv (aref lvec i))
                 (rv (aref rvec i)))
             (cond
               ((or (sql-null-p lv) (sql-null-p rv))
                (setq saw-null t))
               ((and (postgres-dialect-p)
                     (or (%nested-row-vec-p lv) (%nested-row-vec-p rv)))
                (unless (and (%nested-row-vec-p lv) (%nested-row-vec-p rv))
                  (%row-value-misused))
                (let* ((lelem (and lelems (nth i lelems)))
                       (relem (and relems (nth i relems)))
                       (c (%pg-record-cmp-tri lv rv
                                              (%nested-row-elems lelem)
                                              (%nested-row-elems relem)
                                              db ec)))
                  (when (/= c 0)
                    (return-from sql-compare-rows (if (eq op :eq) 0 1)))))
               (t
                (let ((lelem (and lelems (nth i lelems)))
                      (relem (and relems (nth i relems))))
                  (multiple-value-bind (al ar coll)
                      (%row-pair-affinity-and-coll db lelem relem ec)
                    (when al (setq lv (sql-apply-affinity lv al)))
                    (when ar (setq rv (sql-apply-affinity rv ar)))
                    (when (/= (%row-elem-compare lv rv lelem relem coll ec) 0)
                      (return-from sql-compare-rows (if (eq op :eq) 0 1)))))))))))
      (t
       (let ((c (%row-compare-order-tri lvec rvec lelems relems db ec)))
         (cond ((sql-null-p c) +sql-null+)
               ((< c 0) (if (or (eq op :lt) (eq op :le)) 1 0))
               ((> c 0) (if (or (eq op :gt) (eq op :ge)) 1 0))
               (t (if (or (eq op :le) (eq op :ge)) 1 0))))))))

(defun sql-rows-null-equal-p (lvec rvec &optional lelems relems db ec)
  "SQLite row-value IS / IS NOT / IS [NOT] DISTINCT FROM equality,
honouring per-element affinity and collation."
  (let ((n (length lvec)))
    (unless (= n (length rvec))
      (%row-value-misused))
    (dotimes (i n t)
      (let ((lv (aref lvec i))
            (rv (aref rvec i)))
        (cond
          ((and (sql-null-p lv) (sql-null-p rv)) nil)
          ((or (sql-null-p lv) (sql-null-p rv)) (return nil))
          ((and (postgres-dialect-p)
                (or (%nested-row-vec-p lv) (%nested-row-vec-p rv)))
           (unless (and (%nested-row-vec-p lv) (%nested-row-vec-p rv))
             (%row-value-misused))
           (let ((lelem (and lelems (nth i lelems)))
                 (relem (and relems (nth i relems))))
             (unless (sql-rows-null-equal-p lv rv
                                            (%nested-row-elems lelem)
                                            (%nested-row-elems relem)
                                            db ec)
               (return nil))))
          (t
           (let ((lelem (and lelems (nth i lelems)))
                 (relem (and relems (nth i relems))))
             (multiple-value-bind (al ar coll)
                 (%row-pair-affinity-and-coll db lelem relem ec)
               (when al (setq lv (sql-apply-affinity lv al)))
               (when ar (setq rv (sql-apply-affinity rv ar)))
               (unless (= 0 (%row-elem-compare lv rv lelem relem coll ec))
                 (return nil))))))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL JSON / JSONB CAST and operators (PG dialect mode)
;;;; ---------------------------------------------------------------------------

(defun %pg-json-type-name-p (ty)
  (and (stringp ty)
       (string= (string-upcase (pg-trim-ws ty)) "JSON")))

(defun %pg-jsonb-type-name-p (ty)
  (and (stringp ty)
       (string= (string-upcase (pg-trim-ws ty)) "JSONB")))

(defun %pg-json-or-jsonb-type-name-p (ty)
  (or (%pg-json-type-name-p ty) (%pg-jsonb-type-name-p ty)))

(defun %pg-json-fail (&optional (code "22P02") (msg "invalid input syntax for type json"))
  (error 'sql-runtime-error :code code :message msg))

(defun %pg-json-untyped-str-lit-p (e)
  (and (lit-expr-p e) (stringp (lit-expr-value e))))

(defun %pg-json-untyped-null-lit-p (e)
  (and (lit-expr-p e) (eq (lit-expr-value e) :null)))

(defun %pg-json-parse-string (p strict-unicode)
  "Parse a JSON double-quoted string at P. When STRICT-UNICODE is true,
reject \\u0000 with 22P05 and lone surrogates with 22P02; otherwise accept any
valid 4-hex-digit \\uXXXX escape as PG json input validation does."
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (i (jparse-pos p))
         (acc nil))
    (unless (and (< i n) (char= (char s i) #\")) (%pg-json-fail))
    (incf i)
    (loop
      (when (>= i n) (%pg-json-fail))
      (let ((c (char s i)))
        (cond
          ((char= c #\")
           (incf i)
           (return))
          ((char= c #\\)
           (incf i)
           (when (>= i n) (%pg-json-fail))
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
                (when (> (+ i 4) n) (%pg-json-fail))
                (let ((code 0))
                  (dotimes (k 4)
                    (let ((d (digit-char-p (char s (+ i k)) 16)))
                      (unless d (%pg-json-fail))
                      (setq code (+ (* code 16) d))))
                  (incf i 4)
                  (cond
                    ((= code 0)
                     (when strict-unicode
                       (%pg-json-fail "22P05" "unsupported Unicode escape sequence"))
                     (push (char-from-codepoint 0) acc))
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
                           (if strict-unicode
                               (%pg-json-fail)
                               (push (char-from-codepoint #xfffd) acc)))))
                    ((<= #xdc00 code #xdfff)
                     (if strict-unicode
                         (%pg-json-fail)
                         (push (char-from-codepoint #xfffd) acc)))
                    (t (push (char-from-codepoint code) acc)))))
               (t (%pg-json-fail)))))
          ((< (char-code c) #x20) (%pg-json-fail))
          (t (push c acc) (incf i)))))
    (setf (jparse-pos p) i)
    (chars-to-string (nreverse acc))))

(defun %pg-jsonb-normalize-number (text)
  "Normalize validated RFC 8259 JSON number TEXT to PostgreSQL numeric string."
  (let* ((n (length text))
         (i 0)
         (neg nil)
         (int-start 0)
         (int-end 0)
         (frac-start 0)
         (frac-end 0)
         (exp-val 0)
         (exp-neg nil)
         (exp-clamped nil))
    (when (and (< i n) (char= (char text i) #\-))
      (setq neg t)
      (incf i))
    (setq int-start i)
    (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
    (setq int-end i)
    (when (and (< i n) (char= (char text i) #\.))
      (incf i)
      (setq frac-start i)
      (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
      (setq frac-end i))
    (when (and (< i n) (let ((c (char text i))) (or (char= c #\e) (char= c #\E))))
      (incf i)
      (when (and (< i n) (let ((c (char text i))) (or (char= c #\+) (char= c #\-))))
        (when (char= (char text i) #\-) (setq exp-neg t))
        (incf i))
      (loop while (< i n) do
        (let ((d (digit-char-p (char text i))))
          (when d
            (if (> exp-val 200000)
                (setq exp-clamped t)
                (setq exp-val (+ (* exp-val 10) d)))))
        (incf i))
      (when exp-neg (setq exp-val (- exp-val))))
    (let* ((int-str (subseq text int-start int-end))
           (frac-str (subseq text frac-start frac-end))
           (all-digits (concatenate 'string int-str frac-str))
           (nz (position-if (lambda (c) (char/= c #\0)) all-digits)))
      (unless nz
        ;; Zero value: -0 -> 0; keep explicit trailing zeros when scaled to >0 frac digits
        (let ((dscale (max 0 (- (length frac-str) exp-val))))
          (when (and exp-clamped (< exp-val 0))
            (setq dscale 200000))
          (when (> dscale 16383)
            (%pg-json-fail "22003" "value overflows numeric format"))
          (return-from %pg-jsonb-normalize-number
            (if (> dscale 0)
                (concatenate 'string "0." (make-string dscale :initial-element #\0))
                "0"))))
      (when exp-clamped
        (%pg-json-fail "22003" "value overflows numeric format"))
      (let* ((sig (subseq all-digits nz))
             (dot-pos (- (+ (length int-str) exp-val) nz))
             (sci-exp (1- dot-pos))
             (dscale (max 0 (- (length sig) dot-pos))))
        (when (or (> sci-exp 131071) (> dscale 16383))
          (%pg-json-fail "22003" "value overflows numeric format"))
        (let ((sign-s (if neg "-" ""))
              (slen (length sig)))
          (cond
            ((<= dot-pos 0)
             (concatenate 'string sign-s "0."
                          (make-string (- dot-pos) :initial-element #\0)
                          sig))
            ((>= dot-pos slen)
             (concatenate 'string sign-s sig
                          (make-string (- dot-pos slen) :initial-element #\0)))
            (t
             (concatenate 'string sign-s
                          (subseq sig 0 dot-pos) "."
                          (subseq sig dot-pos)))))))))

(defun %pg-json-parse-number (p normalize-p)
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (i (jparse-pos p))
         (k i))
    (when (and (< k n) (char= (char s k) #\-)) (incf k))
    (when (>= k n) (%pg-json-fail))
    (cond
      ((char= (char s k) #\0) (incf k))
      ((and (>= (char-code (char s k)) 49) (<= (char-code (char s k)) 57))
       (incf k)
       (loop while (and (< k n) (digit-char-p (char s k))) do (incf k)))
      (t (%pg-json-fail)))
    (when (and (< k n) (char= (char s k) #\.))
      (incf k)
      (let ((ds k))
        (loop while (and (< k n) (digit-char-p (char s k))) do (incf k))
        (when (= k ds) (%pg-json-fail))))
    (when (and (< k n) (let ((c (char s k))) (or (char= c #\e) (char= c #\E))))
      (incf k)
      (when (and (< k n) (let ((c (char s k))) (or (char= c #\+) (char= c #\-))))
        (incf k))
      (let ((ds k))
        (loop while (and (< k n) (digit-char-p (char s k))) do (incf k))
        (when (= k ds) (%pg-json-fail))))
    (setf (jparse-pos p) k)
    (let ((raw (subseq s i k)))
      (make-jnode :kind :raw-num
                  :val (if normalize-p (%pg-jsonb-normalize-number raw) raw)
                  :start i :end k))))

(defun %pg-json-skip-ws (p)
  (let ((s (jparse-src p))
        (n (jparse-len p))
        (i (jparse-pos p)))
    (loop while (and (< i n)
                     (let ((c (char s i)))
                       (or (char= c #\Space) (char= c #\Tab)
                           (char= c #\Newline) (char= c #\Return))))
          do (incf i))
    (setf (jparse-pos p) i)))

(defun %pg-json-expect (p text)
  (let* ((s (jparse-src p))
         (i (jparse-pos p))
         (len (length text)))
    (when (or (> (+ i len) (jparse-len p))
              (not (string= s text :start1 i :end1 (+ i len))))
      (%pg-json-fail))
    (setf (jparse-pos p) (+ i len))))

(defun %pg-op-jsonb-key< (a b)
  "PostgreSQL jsonb object key ordering: UTF-8 byte length, then unsigned UTF-8 bytes."
  (let* ((ba (string-to-utf8 a))
         (bb (string-to-utf8 b))
         (la (length ba))
         (lb (length bb)))
    (cond
      ((< la lb) t)
      ((> la lb) nil)
      (t
       (dotimes (i la nil)
         (let ((xa (aref ba i))
               (xb (aref bb i)))
           (when (< xa xb) (return-from %pg-op-jsonb-key< t))
           (when (> xa xb) (return-from %pg-op-jsonb-key< nil))))))))

(defun %pg-jsonb-dedup-sort-items (rev-items)
  "Deduplicate REV-ITEMS (newest-first alist) with last-key-wins and sort by PG jsonb key order."
  (let ((seen (make-hash-table :test 'equal))
        (unique nil))
    (dolist (kv rev-items)
      (unless (gethash (car kv) seen)
        (setf (gethash (car kv) seen) t)
        (push kv unique)))
    (sort unique #'%pg-op-jsonb-key< :key #'car)))

(defun %pg-json-parse-value (p depth jsonb-p strict-unicode)
  (when (> depth 1200)
    (%pg-json-fail "54001" "stack depth limit exceeded"))
  (%pg-json-skip-ws p)
  (let* ((s (jparse-src p))
         (n (jparse-len p))
         (i (jparse-pos p)))
    (when (>= i n) (%pg-json-fail))
    (let ((c (char s i)))
      (cond
        ((char= c #\{)
         (setf (jparse-pos p) (1+ i))
         (%pg-json-skip-ws p)
         (let ((rev-items nil))
           (if (and (< (jparse-pos p) n) (char= (char s (jparse-pos p)) #\}))
               (incf (jparse-pos p))
               (loop
                 (%pg-json-skip-ws p)
                 (let ((key (%pg-json-parse-string p strict-unicode)))
                   (%pg-json-skip-ws p)
                   (unless (and (< (jparse-pos p) n)
                                (char= (char s (jparse-pos p)) #\:))
                     (%pg-json-fail))
                   (incf (jparse-pos p))
                   (push (cons key (%pg-json-parse-value p (1+ depth) jsonb-p strict-unicode))
                         rev-items)
                   (%pg-json-skip-ws p)
                   (cond
                     ((>= (jparse-pos p) n) (%pg-json-fail))
                     ((char= (char s (jparse-pos p)) #\,) (incf (jparse-pos p)))
                     ((char= (char s (jparse-pos p)) #\})
                      (incf (jparse-pos p))
                      (return))
                     (t (%pg-json-fail))))))
           (make-jnode :kind :object
                       :items (if jsonb-p
                                  (%pg-jsonb-dedup-sort-items rev-items)
                                  (nreverse rev-items))
                       :start i :end (jparse-pos p))))
        ((char= c #\[)
         (setf (jparse-pos p) (1+ i))
         (%pg-json-skip-ws p)
         (let ((items nil))
           (if (and (< (jparse-pos p) n) (char= (char s (jparse-pos p)) #\]))
               (incf (jparse-pos p))
               (loop
                 (push (%pg-json-parse-value p (1+ depth) jsonb-p strict-unicode) items)
                 (%pg-json-skip-ws p)
                 (cond
                   ((>= (jparse-pos p) n) (%pg-json-fail))
                   ((char= (char s (jparse-pos p)) #\,) (incf (jparse-pos p)))
                   ((char= (char s (jparse-pos p)) #\])
                    (incf (jparse-pos p))
                    (return))
                   (t (%pg-json-fail)))))
           (make-jnode :kind :array :items (nreverse items) :start i :end (jparse-pos p))))
        ((char= c #\")
         (let ((txt (%pg-json-parse-string p strict-unicode)))
           (make-jnode :kind :string :val txt :start i :end (jparse-pos p))))
        ((char= c #\t) (%pg-json-expect p "true")
         (make-jnode :kind :true :start i :end (+ i 4)))
        ((char= c #\f) (%pg-json-expect p "false")
         (make-jnode :kind :false :start i :end (+ i 5)))
        ((char= c #\n) (%pg-json-expect p "null")
         (make-jnode :kind :null :start i :end (+ i 4)))
        (t (%pg-json-parse-number p jsonb-p))))))

(defun %pg-json-parse-doc (text jsonb-p &optional (strict-unicode jsonb-p))
  (let ((p (make-jparse :src text :pos 0 :len (length text))))
    (let ((node (%pg-json-parse-value p 0 jsonb-p strict-unicode)))
      (%pg-json-skip-ws p)
      (unless (= (jparse-pos p) (jparse-len p)) (%pg-json-fail))
      node)))

(defun %pg-op-jsonb-write-node (node out)
  (case (jnode-kind node)
    (:null (write-string "null" out))
    (:true (write-string "true" out))
    (:false (write-string "false" out))
    (:raw-num (write-string (jnode-val node) out))
    (:int (format out "~D" (jnode-val node)))
    (:real (write-string (format-sql-float (jnode-val node)) out))
    (:string (%json-write-string (jnode-val node) out))
    (:array
     (let ((items (jnode-items node)))
       (if (null items)
           (write-string "[]" out)
           (progn
             (write-char #\[ out)
             (let ((firstp t))
               (dolist (it items)
                 (if firstp (setq firstp nil) (write-string ", " out))
                 (%pg-op-jsonb-write-node it out)))
             (write-char #\] out)))))
    (:object
     (let ((items (jnode-items node)))
       (if (null items)
           (write-string "{}" out)
           (progn
             (write-char #\{ out)
             (let ((firstp t))
               (dolist (kv items)
                 (if firstp (setq firstp nil) (write-string ", " out))
                 (%json-write-string (car kv) out)
                 (write-string ": " out)
                 (%pg-op-jsonb-write-node (cdr kv) out)))
             (write-char #\} out)))))))

(defun %pg-op-jsonb-render (node)
  (with-output-to-string (out)
    (%pg-op-jsonb-write-node node out)))

(defun %pg-jsonb-num-canonical (num-str)
  "Canonicalize normalized decimal NUM-STR for PG numeric equality (1 == 1.0, -0 == 0)."
  (let* ((dot (position #\. num-str))
         (s (if dot
                (let ((end (length num-str)))
                  (loop while (and (> end (1+ dot))
                                   (char= (char num-str (1- end)) #\0))
                        do (decf end))
                  (if (= end (1+ dot))
                      (subseq num-str 0 dot)
                      (subseq num-str 0 end)))
                num-str)))
    (if (string= s "-0") "0" s)))

(defun %pg-jsonb-scalar-eq-p (a b)
  (let ((ka (jnode-kind a))
        (kb (jnode-kind b)))
    (and (eq ka kb)
         (case ka
           ((:null :true :false) t)
           (:string (string= (jnode-val a) (jnode-val b)))
           (:raw-num (string= (%pg-jsonb-num-canonical (jnode-val a))
                              (%pg-jsonb-num-canonical (jnode-val b))))
           (t nil)))))

(defun %pg-op-jsonb-contains-p (a b)
  "PostgreSQL jsonb @> containment semantics."
  (let ((ka (jnode-kind a))
        (kb (jnode-kind b)))
    (cond
      ((and (eq ka :object) (eq kb :object))
       (let ((aitems (jnode-items a)))
         (dolist (kv (jnode-items b) t)
           (let ((hit (assoc (car kv) aitems :test #'string=)))
             (unless (and hit (%pg-op-jsonb-contains-p (cdr hit) (cdr kv)))
               (return-from %pg-op-jsonb-contains-p nil))))))
      ((and (eq ka :array) (eq kb :array))
       (let ((aitems (jnode-items a)))
         (dolist (eb (jnode-items b) t)
           (unless (some (lambda (ea) (%pg-op-jsonb-contains-p ea eb)) aitems)
             (return-from %pg-op-jsonb-contains-p nil)))))
      ((and (eq ka :array) (member kb '(:null :true :false :string :raw-num)))
       (some (lambda (ea) (%pg-jsonb-scalar-eq-p ea b)) (jnode-items a)))
      ((and (member ka '(:null :true :false :string :raw-num))
            (member kb '(:null :true :false :string :raw-num)))
       (%pg-jsonb-scalar-eq-p a b))
      (t nil))))

(defun %pg-json-parse-text-array (val flatten-p)
  "Parse PostgreSQL text[] literal VAL. Returns (VALUES flat-list ndim).
Raises 2202E when FLATTEN-P is NIL and ndim > 1, or 22P02 when malformed."
  (unless (stringp val)
    (error 'sql-runtime-error :code "22P02"
           :message (format nil "malformed array literal: \"~A\"" val)))
  (let* ((trimmed (pg-trim-ws val))
         (body (%pg-strip-array-bounds trimmed))
         (n (length body)))
    (unless (and (>= n 2) (char= (char body 0) #\{) (char= (char body (1- n)) #\}))
      (error 'sql-runtime-error :code "22P02"
             :message (format nil "malformed array literal: \"~A\"" val)))
    (labels ((fail ()
               (error 'sql-runtime-error :code "22P02"
                      :message (format nil "malformed array literal: \"~A\"" val)))
             (parse-brace (pos depth)
               (when (> depth 64) (fail))
               (unless (and (< pos n) (char= (char body pos) #\{)) (fail))
               (let ((i (1+ pos)))
                 (loop while (and (< i n) (sql-ws-p (char body i))) do (incf i))
                 (when (and (< i n) (char= (char body i) #\}))
                   (return-from parse-brace (values nil 0 (1+ i) 1 nil)))
                 (when (>= i n) (fail))
                 (if (char= (char body i) #\{)
                     (let ((acc nil) (child-dim nil) (child-bdepth nil) (child-dims nil) (child-count 0))
                       (loop
                         (loop while (and (< i n) (sql-ws-p (char body i))) do (incf i))
                         (multiple-value-bind (cflat cdim next cbdepth cdims) (parse-brace i (1+ depth))
                           (if (null child-dim)
                               (setq child-dim cdim
                                     child-bdepth cbdepth
                                     child-dims cdims)
                               (when (or (/= child-dim cdim)
                                         (/= child-bdepth cbdepth)
                                         (not (equal child-dims cdims)))
                                 (fail)))
                           (incf child-count)
                           (dolist (el cflat) (push el acc))
                           (setq i next))
                         (loop while (and (< i n) (sql-ws-p (char body i))) do (incf i))
                         (cond
                           ((>= i n) (fail))
                           ((char= (char body i) #\,) (incf i))
                           ((char= (char body i) #\})
                            (return-from parse-brace
                              (values (nreverse acc)
                                      (if (zerop child-dim) 0 (1+ child-dim))
                                      (1+ i)
                                      (1+ child-bdepth)
                                      (if (zerop child-dim) nil (cons child-count child-dims)))))
                           (t (fail)))))
                     (let ((elems nil))
                       (loop
                         (loop while (and (< i n) (sql-ws-p (char body i))) do (incf i))
                         (when (>= i n) (fail))
                         (cond
                           ((char= (char body i) #\")
                            (incf i)
                            (let ((chars nil) (closed nil))
                              (loop while (< i n) do
                                (let ((ch (char body i)))
                                  (cond
                                    ((and (char= ch #\\) (< (1+ i) n))
                                     (push (char body (1+ i)) chars)
                                     (incf i 2))
                                    ((char= ch #\\) (fail))
                                    ((char= ch #\") (incf i) (setq closed t) (return))
                                    (t (push ch chars) (incf i)))))
                              (unless closed (fail))
                              (push (chars-to-string (nreverse chars)) elems)))
                           (t
                            (let ((chars nil) (saw-esc nil))
                              (loop while (and (< i n)
                                               (let ((ch (char body i)))
                                                 (and (char/= ch #\,) (char/= ch #\}))))
                                    do
                                      (let ((ch (char body i)))
                                        (cond
                                          ((and (char= ch #\\) (< (1+ i) n))
                                           (setq saw-esc t)
                                           (push (char body (1+ i)) chars)
                                           (incf i 2))
                                          ((char= ch #\\) (fail))
                                          ((or (char= ch #\") (char= ch #\{)) (fail))
                                          (t (push ch chars) (incf i)))))
                              (let ((raw (pg-trim-ws (chars-to-string (nreverse chars)))))
                                (when (= (length raw) 0) (fail))
                                (push (if (and (not saw-esc) (string-equal raw "NULL"))
                                          +sql-null+
                                          raw)
                                      elems)))))
                         (loop while (and (< i n) (sql-ws-p (char body i))) do (incf i))
                         (cond
                           ((>= i n) (fail))
                           ((char= (char body i) #\,) (incf i))
                           ((char= (char body i) #\})
                            (let ((res (nreverse elems)))
                              (return-from parse-brace (values res 1 (1+ i) 1 (list (length res))))))
                           (t (fail)))))))))
      (multiple-value-bind (flat ndim end-pos bdepth) (parse-brace 0 0)
        (declare (ignore bdepth))
        (when (/= end-pos n) (fail))
        (when (and (not flatten-p) (> ndim 1))
          (error 'sql-runtime-error :code "2202E"
                 :message "wrong number of array subscripts"))
        (values flat ndim)))))

(defun %pg-json-ast-kind (e ec)
  "Classify AST expression E for PG JSON/JSONB cast & operator type checking.
Returns :json, :jsonb, :text, :unknown, or (:disallowed <pg-type-name>)."
  (cond
    ((null e) :unknown)
    ((lit-expr-p e)
     (let ((v (lit-expr-value e)))
       (cond
         ((eq v :null) :unknown)
         ((lit-expr-bool-p e) '(:disallowed "boolean"))
         ((integerp v) '(:disallowed "integer"))
         ((floatp v) '(:disallowed "numeric"))
         ((sql-blob-p v) '(:disallowed "bytea"))
         ((stringp v) :unknown)
         (t :unknown))))
    ((cast-expr-p e)
     (let ((ty (string-upcase (pg-trim-ws (cast-expr-type e)))))
       (cond
         ((string= ty "JSON") :json)
         ((string= ty "JSONB") :jsonb)
         ((%pg-text-cast-type-p ty) :text)
         ((%pg-array-type-name-p ty) '(:disallowed "array"))
         ((%pg-bool-type-name-p ty) '(:disallowed "boolean"))
         ((member ty '("INTEGER" "INT" "INT2" "INT4" "INT8" "BIGINT" "SMALLINT"
                       "SERIAL" "BIGSERIAL" "SMALLSERIAL")
                  :test #'string=)
          '(:disallowed "integer"))
         ((member ty '("NUMERIC" "DECIMAL") :test #'string=) '(:disallowed "numeric"))
         ((member ty '("REAL" "FLOAT4") :test #'string=) '(:disallowed "real"))
         ((member ty '("FLOAT" "FLOAT8" "DOUBLE PRECISION") :test #'string=)
          '(:disallowed "double precision"))
         ((member ty '("BYTEA" "BLOB") :test #'string=) '(:disallowed "bytea"))
         (t (list :disallowed (string-downcase ty))))))
    ((unary-expr-p e)
     (if (eq (unary-expr-op e) :not)
         '(:disallowed "boolean")
         (%pg-json-ast-kind (unary-expr-arg e) ec)))
    ((binary-expr-p e)
     (let ((op (binary-expr-op e)))
       (cond
         ((member op '(:and :or :eq :ne :lt :le :gt :ge
                       :like :not-like :ilike :not-ilike
                       :pg-regex :pg-regex-ci :pg-not-regex :pg-not-regex-ci
                       :jsonb-contains :jsonb-contained
                       :jsonb-exists :jsonb-exists-any :jsonb-exists-all
                       :jsonpath-match :jsonpath-exists
                       :pg-overlap :array-overlap))
          '(:disallowed "boolean"))
         ((eq op :jsonb-delete-path) :jsonb)
         ((member op '(:json-arrow :json-path))
          (if (eq (%pg-json-ast-kind (binary-expr-left e) ec) :jsonb) :jsonb :json))
         ((member op '(:json-arrow2 :json-path-text)) :text)
         ((eq op :concat)
          (let ((lk (%pg-json-ast-kind (binary-expr-left e) ec))
                (rk (%pg-json-ast-kind (binary-expr-right e) ec)))
            (if (and (or (eq lk :jsonb) (eq rk :jsonb))
                     (not (eq lk :text)) (not (eq rk :text))
                     (not (eq lk :json)) (not (eq rk :json)))
                :jsonb
                :text)))
         ((and (eq op :sub)
               (eq (%pg-json-ast-kind (binary-expr-left e) ec) :jsonb))
          :jsonb)
         ((member op '(:add :sub :mul :div :mod :pow :lshift :rshift))
          '(:disallowed "numeric"))
         (t :unknown))))
    ((%row-like-p e) '(:disallowed "record"))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e))))
       (cond
         ((string= fn "__asql_pg_array_overlap") '(:disallowed "boolean"))
         ((string= fn "__asql_pg_overlay")
          (let ((a0 (first (func-expr-args e))))
            (if (and a0 (equal (%pg-json-ast-kind a0 ec) '(:disallowed "bytea")))
                '(:disallowed "bytea")
                :text)))
         ((string= fn "__asql_pg_array_lit") '(:disallowed "array"))
         ((member fn '("json" "json_object" "json_build_object" "json_build_array"
                       "to_json" "array_to_json" "row_to_json" "json_strip_nulls"
                       "json_extract_path" "json_agg" "json_object_agg" "json_object_agg_unique")
                  :test #'string=)
          :json)
         ((member fn '("jsonb" "jsonb_object" "jsonb_build_object" "jsonb_build_array"
                       "to_jsonb" "jsonb_set" "jsonb_set_lax" "jsonb_insert"
                       "jsonb_strip_nulls" "jsonb_concat"
                       "jsonb_delete" "jsonb_delete_path" "jsonb_extract_path"
                       "jsonb_agg" "jsonb_object_agg" "jsonb_object_agg_unique")
                  :test #'string=)
          :jsonb)
         ((member fn '("json_extract_path_text" "jsonb_extract_path_text"
                       "jsonb_pretty" "json_typeof" "jsonb_typeof" "repeat" "lower" "upper"
                       "substr" "substring" "trim" "ltrim" "rtrim" "replace")
                  :test #'string=)
          :text)
         ((%pg-bool-ast-p e ec) '(:disallowed "boolean"))
         (t :unknown))))
    ((or (like-expr-p e) (is-null-expr-p e) (is-distinct-expr-p e)
         (between-expr-p e) (between-node-p e) (in-expr-p e) (in-const-node-p e)
         (exists-expr-p e) (quantified-expr-p e) (cmp-node-p e))
     '(:disallowed "boolean"))
    ((subquery-expr-p e)
     (let ((fe (%pg-subquery-first-expr (subquery-expr-query e))))
       (if fe (%pg-json-ast-kind fe ec) :unknown)))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (if (and ok ci (colinfo-type ci) (> (length (pg-trim-ws (colinfo-type ci))) 0))
           (%pg-json-decl-kind (colinfo-type ci))
           :unknown)))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (if g
           (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
                 (ci (colref-node-ci e)))
             (if tbl
                 (let ((tcols (asql-table-columns tbl)))
                   (if (< ci (length tcols))
                       (%pg-json-decl-kind (colinfo-type (aref tcols ci)))
                       :unknown))
                 :unknown))
           :unknown)))
    (t :unknown)))

(defun %pg-json-decl-kind (decl)
  (let* ((raw (string-upcase (pg-trim-ws (or decl ""))))
         (paren (position #\( raw))
         (ty (if paren (pg-trim-ws (subseq raw 0 paren)) raw)))
    (cond
      ((= (length ty) 0) :unknown)
      ((string= ty "JSON") :json)
      ((string= ty "JSONB") :jsonb)
      ((%pg-text-cast-type-p ty) :text)
      ((%pg-array-type-name-p raw) '(:disallowed "array"))
      ((%pg-bool-type-name-p ty) '(:disallowed "boolean"))
      ((member ty '("INTEGER" "INT" "INT2" "INT4" "INT8" "BIGINT" "SMALLINT"
                    "SERIAL" "BIGSERIAL" "SMALLSERIAL")
               :test #'string=)
       '(:disallowed "integer"))
      ((member ty '("NUMERIC" "DECIMAL") :test #'string=) '(:disallowed "numeric"))
      ((member ty '("REAL" "FLOAT4") :test #'string=) '(:disallowed "real"))
      ((member ty '("FLOAT" "FLOAT8" "DOUBLE PRECISION") :test #'string=)
       '(:disallowed "double precision"))
      ((member ty '("BYTEA" "BLOB") :test #'string=) '(:disallowed "bytea"))
      (t (list :disallowed (string-downcase ty))))))

(defun %pg-cast-to-json-or-jsonb (inner v target-ty ec)
  "Handle PostgreSQL CAST(x AS json) and CAST(x AS jsonb)."
  (let ((src-kind (%pg-json-ast-kind inner ec))
        (jsonb-p (%pg-jsonb-type-name-p target-ty))
        (tname (if (%pg-jsonb-type-name-p target-ty) "jsonb" "json")))
    (when (and (consp src-kind) (eq (car src-kind) :disallowed))
      (error 'sql-runtime-error :code "42846"
             :message (format nil "cannot cast type ~A to ~A" (second src-kind) tname)))
    (when (sql-null-p v)
      (return-from %pg-cast-to-json-or-jsonb +sql-null+))
    (unless (stringp v)
      (error 'sql-runtime-error :code "42846"
             :message (format nil "cannot cast non-text value to ~A" tname)))
    (let* ((canon-p (or jsonb-p (eq src-kind :jsonb)))
           (node (%pg-json-parse-doc v canon-p)))
      (if canon-p
          (%pg-op-jsonb-render node)
          v))))

(defun %pg-jsonb-decimal-round-int (num-str)
  "Round normalized decimal NUM-STR half-away-from-zero to an exact integer."
  (let* ((neg (and (> (length num-str) 0) (char= (char num-str 0) #\-)))
         (body (if neg (subseq num-str 1) num-str))
         (dot (position #\. body))
         (int-s (if dot (subseq body 0 dot) body))
         (frac-s (if dot (subseq body (1+ dot)) ""))
         (mag (parse-integer int-s)))
    (when (and (> (length frac-s) 0) (char>= (char frac-s 0) #\5))
      (incf mag))
    (if neg (- mag) mag)))

(defun %pg-cast-from-jsonb (v target-ty)
  "Handle PostgreSQL CAST(jsonb_val AS integer/numeric/float/boolean)."
  (when (sql-null-p v)
    (return-from %pg-cast-from-jsonb +sql-null+))
  (let* ((u (string-upcase (pg-trim-ws target-ty)))
         (node (%pg-json-parse-doc (sql-to-text v) t))
         (kind (jnode-kind node)))
    (cond
      ((member u '("INTEGER" "INT" "INT2" "INT4" "INT8" "BIGINT" "SMALLINT"
                   "SERIAL" "BIGSERIAL" "SMALLSERIAL")
               :test #'string=)
       (unless (eq kind :raw-num)
         (error 'sql-runtime-error :code "22023"
                :message (format nil "cannot cast jsonb value to type ~A" (string-downcase u))))
       (pg-int-cast-result (%pg-jsonb-decimal-round-int (jnode-val node)) u))
      ((member u '("NUMERIC" "DECIMAL") :test #'string=)
       (unless (eq kind :raw-num)
         (error 'sql-runtime-error :code "22023"
                :message (format nil "cannot cast jsonb value to type ~A" (string-downcase u))))
       (jnode-val node))
      ((member u '("REAL" "FLOAT4" "FLOAT" "FLOAT8" "DOUBLE PRECISION")
               :test #'string=)
       (unless (eq kind :raw-num)
         (error 'sql-runtime-error :code "22023"
                :message (format nil "cannot cast jsonb value to type ~A" (string-downcase u))))
       (sql-cast-pg (jnode-val node) u))
      ((%pg-bool-type-name-p u)
       (case kind
         (:true 1)
         (:false 0)
         (t (error 'sql-runtime-error :code "22023"
                   :message "cannot cast jsonb value to type boolean"))))
      (t
       (error 'sql-runtime-error :code "42846"
              :message (format nil "cannot cast type jsonb to ~A" (string-downcase u)))))))

(defun %pg-json-lookup-object-key (items key)
  (let ((hit nil))
    (dolist (kv items hit)
      (when (string= (car kv) key)
        (setq hit (cdr kv))))))

(defun %pg-json-eval-path-steps (root steps)
  (let ((cur root))
    (dolist (step steps cur)
      (when (sql-null-p step)
        (return-from %pg-json-eval-path-steps nil))
      (case (jnode-kind cur)
        (:object
         (setq cur (%pg-json-lookup-object-key (jnode-items cur) step)))
        (:array
         (let ((idx (%pg-parse-strict-int step)))
           (unless idx
             (return-from %pg-json-eval-path-steps nil))
           (let* ((items (jnode-items cur))
                  (len (length items))
                  (pos (if (< idx 0) (+ len idx) idx)))
             (if (and (>= pos 0) (< pos len))
                 (setq cur (nth pos items))
                 (return-from %pg-json-eval-path-steps nil)))))
        (t (return-from %pg-json-eval-path-steps nil)))
      (unless cur
        (return-from %pg-json-eval-path-steps nil)))))

(defun %pg-json-path-extract (le l re r unwrap-p ec)
  "Evaluate PostgreSQL #> (UNWRAP-P=NIL) and #>> (UNWRAP-P=T)."
  (when (and (%pg-json-untyped-str-lit-p le) (%pg-json-untyped-str-lit-p re))
    (error 'sql-runtime-error :code "42725"
           :message "operator is not unique: unknown #> unknown"))
  (let ((lk (%pg-json-ast-kind le ec))
        (rk (%pg-json-ast-kind re ec))
        (arr-ty (%pg-array-declared-type re ec)))
    (when (or (eq lk :text)
              (and (consp lk) (eq (car lk) :disallowed)))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for left operand of #>/#>>"))
    (when (or (eq rk :json) (eq rk :jsonb) (eq rk :text)
              (and (consp rk) (eq (car rk) :disallowed)
                   (not (string= (second rk) "array"))))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for right operand of #>/#>>"))
    (when arr-ty
      (let ((et (%pg-array-elem-type arr-ty)))
        (when (and et (not (%pg-text-cast-type-p et)))
          (error 'sql-runtime-error :code "42883"
                 :message (format nil "operator does not exist: json #> ~A" arr-ty)))))
    (when (or (sql-null-p l) (sql-null-p r))
      (return-from %pg-json-path-extract +sql-null+))
    (unless (and (stringp l) (stringp r))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for #>/#>>"))
    (let* ((jsonb-p (eq lk :jsonb))
           (root (%pg-json-parse-doc l jsonb-p t))
           (steps (%pg-json-parse-text-array r t))
           (node (%pg-json-eval-path-steps root steps)))
      (cond
        ((null node) +sql-null+)
        (jsonb-p
         (if (not unwrap-p)
             (%pg-op-jsonb-render node)
             (case (jnode-kind node)
               (:null +sql-null+)
               (:string (jnode-val node))
               (t (%pg-op-jsonb-render node)))))
        (t
         (if (not unwrap-p)
             (subseq l (jnode-start node) (jnode-end node))
             (case (jnode-kind node)
               (:null +sql-null+)
               (:string
                ;; Strict unicode check on extracted json text leaf
                (let ((p (make-jparse :src l :pos (jnode-start node) :len (jnode-end node))))
                  (%pg-json-parse-string p t)))
               (:true "true")
               (:false "false")
               (t (subseq l (jnode-start node) (jnode-end node))))))))))

(defun %pg-jsonb-arrow-eval (l re r unwrap-p ec)
  "Evaluate PostgreSQL jsonb -> (UNWRAP-P=NIL) and ->> (UNWRAP-P=T)."
  (when (%pg-bool-ast-p re ec)
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist: jsonb -> boolean"))
  (when (or (sql-null-p l) (sql-null-p r))
    (return-from %pg-jsonb-arrow-eval +sql-null+))
  (unless (and (stringp l) (or (integerp r) (stringp r)))
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist for jsonb ->"))
  (let* ((root (%pg-json-parse-doc l t))
         (node (cond
                 ((integerp r)
                  (when (eq (jnode-kind root) :array)
                    (let* ((items (jnode-items root))
                           (len (length items))
                           (idx (if (< r 0) (+ len r) r)))
                      (when (and (>= idx 0) (< idx len))
                        (nth idx items)))))
                 (t
                  (when (eq (jnode-kind root) :object)
                    (cdr (assoc r (jnode-items root) :test #'string=)))))))
    (cond
      ((null node) +sql-null+)
      ((not unwrap-p) (%pg-op-jsonb-render node))
      (t
       (case (jnode-kind node)
         (:null +sql-null+)
         (:string (jnode-val node))
         (t (%pg-op-jsonb-render node)))))))

(defun %pg-array-overlap-elem-eq-p (a b elem-type)
  "Return T when two non-NULL PG array elements A and B are equal under ELEM-TYPE."
  (cond
    ((or (null a) (null b) (sql-null-p a) (sql-null-p b)) nil)
    ((%pg-numeric-array-type-p elem-type)
     (= 0 (%pg-compare-numeric-strings (sql-to-text a) (sql-to-text b))))
    ((%pg-float-only-array-type-p elem-type)
     (= 0 (%pg-compare-float-values (if (stringp a) (pg-parse-float a) a)
                                    (if (stringp b) (pg-parse-float b) b))))
    ((%pg-int-array-type-p elem-type)
     (= (if (integerp a) a (pg-parse-integer (sql-to-text a)))
        (if (integerp b) b (pg-parse-integer (sql-to-text b)))))
    ((%pg-bool-type-name-p elem-type)
     (eql (pg-parse-boolean (sql-to-text a))
          (pg-parse-boolean (sql-to-text b))))
    (t (string= (sql-to-text a) (sql-to-text b)))))

(defun %pg-array-overlap-elem-key (el elem-type)
  "Return a canonical EQUAL hash key for non-NULL PG array element EL under ELEM-TYPE."
  (cond
    ((%pg-numeric-array-type-p elem-type)
     (multiple-value-bind (k sgn sig dec-exp)
         (%pg-parse-numeric-parts (sql-to-text el) "numeric")
       (if (eq k :dec)
           (list :dec sgn sig dec-exp)
           k)))
    ((%pg-float-only-array-type-p elem-type)
     (let* ((v (if (stringp el) (pg-parse-float el) el))
            (k (pg-special-float-kind v)))
       (cond (k k)
             ((= v 0.0d0) 0.0d0)
             ((realp v) (float v 1.0d0))
             (t v))))
    ((%pg-int-array-type-p elem-type)
     (if (integerp el) el (pg-parse-integer (sql-to-text el))))
    ((%pg-bool-type-name-p elem-type)
     (pg-parse-boolean (sql-to-text el)))
    (t (sql-to-text el))))

(defun %pg-array-overlap-p (left-val right-val &optional elem-type)
  "Return T when PG arrays LEFT-VAL and RIGHT-VAL share at least one non-NULL element.
NULL elements never overlap with NULL elements, matching PG 17.12 `&&' semantics."
  (multiple-value-bind (ltree ldims) (%pg-array-parse-with-bounds left-val)
    (multiple-value-bind (rtree rdims) (%pg-array-parse-with-bounds right-val)
      (let ((lflat (if (null ldims) nil (%pg-flatten-array-tree ltree (length ldims))))
            (rflat (if (null rdims) nil (%pg-flatten-array-tree rtree (length rdims)))))
        (when (or (null lflat) (null rflat))
          (return-from %pg-array-overlap-p nil))
        (let ((ll (length lflat))
              (rl (length rflat)))
          (if (and (> ll 16) (> rl 16))
              (let ((small (if (<= ll rl) lflat rflat))
                    (large (if (<= ll rl) rflat lflat))
                    (ht (make-hash-table :test #'equal :size (min ll rl))))
                (dolist (el small)
                  (unless (or (null el) (sql-null-p el))
                    (setf (gethash (%pg-array-overlap-elem-key el elem-type) ht) t)))
                (when (zerop (hash-table-count ht))
                  (return-from %pg-array-overlap-p nil))
                (dolist (el large nil)
                  (unless (or (null el) (sql-null-p el))
                    (when (gethash (%pg-array-overlap-elem-key el elem-type) ht)
                      (return t)))))
              (dolist (lel lflat nil)
                (unless (or (null lel) (sql-null-p lel))
                  (dolist (rel rflat)
                    (when (%pg-array-overlap-elem-eq-p lel rel elem-type)
                      (return-from %pg-array-overlap-p t)))))))))))

(defun %pg-array-eval-overlap-op (le l re r ec)
  "Evaluate PG array overlap `&&' returning 1, 0, or +SQL-NULL+ (STRICT on NULL args)."
  (when (or (sql-null-p l) (sql-null-p r))
    (return-from %pg-array-eval-overlap-op +sql-null+))
  (let* ((arr-ty (%pg-merge-array-types (%pg-array-declared-type le ec)
                                        (%pg-array-declared-type re ec)))
         (elem-type (and arr-ty (%pg-array-elem-type arr-ty))))
    (if (%pg-array-overlap-p l r elem-type) 1 0)))

(defun %pg-eval-array-overlap (args ec)
  "Evaluate `__asql_pg_array_overlap(a, b)' with PG 17.12 `&&' semantics."
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function __asql_pg_array_overlap does not exist for given argument count"))
  (let* ((le (first args))
         (re (second args))
         (l (eval-expr le ec))
         (r (eval-expr re ec)))
    (%pg-array-eval-overlap-op le l re r ec)))

(defun %pg-eval-overlay (args ec)
  "Evaluate `__asql_pg_overlay(s, rep, start [, len])' with PG 17.12 OVERLAY() semantics."
  (let ((argc (length args)))
    (unless (or (= argc 3) (= argc 4))
      (error 'sql-runtime-error :code "42883"
             :message "function __asql_pg_overlay does not exist for given argument count"))
    (let* ((s (eval-expr (first args) ec))
           (rep (eval-expr (second args) ec))
           (st-val (eval-expr (third args) ec))
           (len-val (when (= argc 4) (eval-expr (fourth args) ec))))
      (when (or (sql-null-p s)
                (sql-null-p rep)
                (sql-null-p st-val)
                (and (= argc 4) (sql-null-p len-val)))
        (return-from %pg-eval-overlay +sql-null+))
      (let* ((raw-start (%pg-coerce-subscript-int st-val))
             (start (pg-int-cast-result raw-start "INT4"))
             (bytea-p (and (sql-blob-p s) (sql-blob-p rep))))
        (when (<= start 0)
          (error 'sql-runtime-error :code "22011"
                 :message "negative substring length not allowed"))
        (cond
          (bytea-p
           (let* ((slen (length s))
                  (rlen (length rep))
                  (len (if (= argc 4)
                           (pg-int-cast-result (%pg-coerce-subscript-int len-val) "INT4")
                           rlen)))
             (when (< len 0)
               (error 'sql-runtime-error :code "22011"
                      :message "negative substring length not allowed"))
             (when (> (+ start len) 2147483647)
               (error 'sql-runtime-error :code "22003"
                      :message "integer out of range"))
             (let* ((prefix-end (min slen (1- start)))
                    (suffix-start (min slen (1- (+ start len))))
                    (suffix-len (- slen suffix-start))
                    (out (make-octet-vec (+ prefix-end rlen suffix-len))))
               (when (> prefix-end 0)
                 (replace out s :start1 0 :end1 prefix-end :start2 0 :end2 prefix-end))
               (when (> rlen 0)
                 (replace out rep :start1 prefix-end :end1 (+ prefix-end rlen) :start2 0 :end2 rlen))
               (when (> suffix-len 0)
                 (replace out s :start1 (+ prefix-end rlen) :start2 suffix-start :end2 slen))
               out)))
          (t
           (let* ((ts (sql-to-text s))
                  (tr (sql-to-text rep))
                  (slen (length ts))
                  (rlen (length tr))
                  (len (if (= argc 4)
                           (pg-int-cast-result (%pg-coerce-subscript-int len-val) "INT4")
                           rlen)))
             (when (< len 0)
               (error 'sql-runtime-error :code "22011"
                      :message "negative substring length not allowed"))
             (when (> (+ start len) 2147483647)
               (error 'sql-runtime-error :code "22003"
                      :message "integer out of range"))
             (let* ((prefix-end (min slen (1- start)))
                    (suffix-start (min slen (1- (+ start len)))))
               (concatenate 'string
                            (if (> prefix-end 0) (subseq ts 0 prefix-end) "")
                            tr
                            (if (< suffix-start slen) (subseq ts suffix-start) ""))))))))))

(defun %pg-parse-char-cast-type (ty)
  "Parse PG CHAR/CHARACTER/BPCHAR/VARCHAR/CHARACTER VARYING [(n)] cast type.
Returns (VALUES kind max-len) where KIND is :bpchar or :varchar and MAX-LEN
is an integer or NIL, or NIL if TY is not a character cast type."
  (when (stringp ty)
    (let* ((u (string-upcase (pg-trim-ws ty)))
           (paren (position #\( u))
           (base (if paren (pg-trim-ws (subseq u 0 paren)) u))
           (kind (cond
                   ((member base '("CHAR" "CHARACTER" "BPCHAR") :test #'string=) :bpchar)
                   ((member base '("VARCHAR" "CHARACTER VARYING") :test #'string=) :varchar)
                   (t nil))))
      (when kind
        (if (null paren)
            (values kind nil)
            (let ((close (position #\) u :start (1+ paren))))
              (when (and close (= close (1- (length u))))
                (let ((inner (pg-trim-ws (subseq u (1+ paren) close))))
                  (when (and (> (length inner) 0)
                             (every #'digit-char-p inner))
                    (values kind (parse-integer inner)))))))))))

(defun %pg-format-char-cast (s kind max-len)
  "Format string S for explicit PG CHAR(N)/BPCHAR(N)/VARCHAR(N) cast."
  (let ((len (length s)))
    (cond
      ((null max-len) s)
      ((<= max-len 0)
       (error 'sql-runtime-error :code "22023"
              :message (format nil "length for type ~A must be at least 1"
                               (if (eq kind :bpchar) "char" "varchar"))))
      ((> len max-len) (subseq s 0 max-len))
      ((and (eq kind :bpchar) (< len max-len))
       (concatenate 'string s (make-string (- max-len len) :initial-element #\Space)))
      (t s))))

(defun %pg-bpchar-ast-p (e ec)
  "True when SQL AST expression E is provably PostgreSQL CHAR/CHARACTER/BPCHAR."
  (cond
    ((cast-expr-p e)
     (eq (%pg-parse-char-cast-type (cast-expr-type e)) :bpchar))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (and ok ci (eq (%pg-parse-char-cast-type (colinfo-type ci)) :bpchar))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (and (< ci (length tcols))
                    (eq (%pg-parse-char-cast-type (colinfo-type (aref tcols ci))) :bpchar))))))))
    (t nil)))

(defun %pg-parse-bit-cast-type (ty)
  "Parse PG BIT / VARBIT / BIT VARYING [(n)] cast type (with optional pg_catalog. prefix).
Returns (VALUES kind has-typmod-p max-len) where KIND is :bit or :varbit,
HAS-TYPMOD-P is boolean, and MAX-LEN is a signed integer or NIL; or NIL if TY
is not a bit-string type."
  (when (stringp ty)
    (let* ((s (pg-trim-ws ty))
           (s (if (and (>= (length s) 11)
                       (string-equal (subseq s 0 11) "pg_catalog."))
                  (subseq s 11)
                  s))
           (u (string-upcase (pg-trim-ws s)))
           (paren (position #\( u))
           (base (if paren (pg-trim-ws (subseq u 0 paren)) u))
           (kind (cond
                   ((member base '("VARBIT" "BIT VARYING") :test #'string=) :varbit)
                   ((string= base "BIT") :bit)
                   (t nil))))
      (when kind
        (if (null paren)
            (values kind nil nil)
            (let ((close (position #\) u :start (1+ paren))))
              (when (and close (= close (1- (length u))))
                (let* ((inner (pg-trim-ws (subseq u (1+ paren) close)))
                       (n (length inner)))
                  (when (> n 0)
                    (let ((start (if (or (char= (char inner 0) #\-)
                                         (char= (char inner 0) #\+))
                                     1
                                     0)))
                      (when (and (< start n)
                                 (every #'digit-char-p (subseq inner start)))
                        (values kind t (parse-integer inner)))))))))))))

(defun %pg-smallint-ast-p (e ec)
  "True when AST expression E is provably PostgreSQL SMALLINT/INT2."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (let ((u (string-upcase (pg-trim-ws (cast-expr-type e)))))
       (and (member u '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=) t)))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (and ok ci (colinfo-type ci)
            (member (string-upcase (pg-trim-ws (colinfo-type ci)))
                    '("INT2" "SMALLINT" "SMALLSERIAL")
                    :test #'string=)
            t)))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (and (< ci (length tcols))
                    (colinfo-type (aref tcols ci))
                    (member (string-upcase (pg-trim-ws (colinfo-type (aref tcols ci))))
                            '("INT2" "SMALLINT" "SMALLSERIAL")
                            :test #'string=)
                    t)))))))
    (t nil)))

(defun %pg-bit-ast-kind (e ec)
  "Return :bit or :varbit when AST expression E is provably a PG bit-string type."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (%pg-parse-bit-cast-type (cast-expr-type e)))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (and ok ci (colinfo-type ci) (%pg-parse-bit-cast-type (colinfo-type ci)))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (and (< ci (length tcols))
                    (colinfo-type (aref tcols ci))
                    (%pg-parse-bit-cast-type (colinfo-type (aref tcols ci))))))))))
    (t nil)))

(defun %pg-parse-bit-string (s)
  "Parse PostgreSQL bit string literal text S (optional B/b or X/x prefix).
Does not trim whitespace. Signals 22P02 on invalid binary or hex digits."
  (let ((len (length s)))
    (cond
      ((= len 0) "")
      ((let ((c0 (char s 0))) (or (char= c0 #\x) (char= c0 #\X)))
       (let ((out (make-string (* 4 (1- len)))))
         (loop for i from 1 below len
               for ch = (char s i)
               for nib = (digit-char-p ch 16)
               for off = (* 4 (1- i))
               do (unless nib
                    (error 'sql-runtime-error :code "22P02"
                           :message (format nil "\"~C\" is not a valid hexadecimal digit" ch)))
                  (setf (char out off)       (if (logbitp 3 nib) #\1 #\0)
                        (char out (+ off 1)) (if (logbitp 2 nib) #\1 #\0)
                        (char out (+ off 2)) (if (logbitp 1 nib) #\1 #\0)
                        (char out (+ off 3)) (if (logbitp 0 nib) #\1 #\0)))
         out))
      (t
       (let ((start (let ((c0 (char s 0)))
                      (if (or (char= c0 #\b) (char= c0 #\B)) 1 0))))
         (loop for i from start below len
               for ch = (char s i)
               do (unless (or (char= ch #\0) (char= ch #\1))
                    (error 'sql-runtime-error :code "22P02"
                           :message (format nil "\"~C\" is not a valid binary digit" ch))))
         (if (= start 0) s (subseq s start)))))))

(defun %pg-bytes-to-bit-string (bytes)
  "Convert octet vector BYTES to MSB-first binary digit string (8 bits per byte)."
  (let* ((n (length bytes))
         (out (make-string (* 8 n))))
    (dotimes (i n out)
      (let ((b (aref bytes i))
            (off (* 8 i)))
        (dotimes (k 8)
          (setf (char out (+ off k))
                (if (logbitp (- 7 k) b) #\1 #\0)))))))

(defun %pg-format-bit-cast (bits kind eff-len)
  "Apply PG BIT(n) right-pad/truncate or VARBIT(n) truncate to binary string BITS."
  (let ((len (length bits)))
    (cond
      ((null eff-len) bits)
      ((> len eff-len) (subseq bits 0 eff-len))
      ((and (eq kind :bit) (< len eff-len))
       (let ((out (make-string eff-len :initial-element #\0)))
         (replace out bits)
         out))
      (t bits))))

(defun %pg-int-to-bit-string (val n)
  "Format integer VAL as an N-bit two's-complement MSB-first binary string."
  (let ((out (make-string n)))
    (dotimes (i n out)
      (setf (char out i) (if (logbitp (- n 1 i) val) #\1 #\0)))))

(defun %pg-cast-bit (inner v ty ec)
  "Handle PostgreSQL CAST(v AS bit[(n)] | varbit[(n)] | bit varying[(n)])."
  (multiple-value-bind (kind has-tm max-len) (%pg-parse-bit-cast-type ty)
    (let ((err-type (if (eq kind :bit) "bit" "varbit"))
          (dst-type (if (eq kind :bit) "bit" "bit varying")))
      (when has-tm
        (when (<= max-len 0)
          (error 'sql-runtime-error :code "22023"
                 :message (format nil "length for type ~A must be at least 1" err-type)))
        (when (> max-len 83886080)
          (error 'sql-runtime-error :code "22023"
                 :message (format nil "length for type ~A cannot exceed 83886080" err-type))))
      (when (sql-null-p v)
        (return-from %pg-cast-bit +sql-null+))
      (let ((eff-len (if (eq kind :bit)
                         (if has-tm max-len 1)
                         (if has-tm max-len nil))))
        (cond
          ((%pg-bool-ast-p inner ec)
           (error 'sql-runtime-error :code "42846"
                  :message (format nil "cannot cast type boolean to ~A" dst-type)))
          ((%pg-numeric-ast-p inner ec)
           (error 'sql-runtime-error :code "42846"
                  :message (format nil "cannot cast type numeric to ~A" dst-type)))
          ((or (floatp v) (pg-special-float-kind v))
           (error 'sql-runtime-error :code "42846"
                  :message (format nil "cannot cast type double precision to ~A" dst-type)))
          ((eq (%pg-expr-val-kind inner ec) :interval)
           (error 'sql-runtime-error :code "42846"
                  :message (format nil "cannot cast type interval to ~A" dst-type)))
          ((sql-blob-p v)
           (if (lit-expr-p inner)
               (%pg-format-bit-cast (%pg-bytes-to-bit-string v) kind eff-len)
               (error 'sql-runtime-error :code "42846"
                      :message (format nil "cannot cast type bytea to ~A" dst-type))))
          ((integerp v)
           (cond
             ((eq kind :varbit)
              (error 'sql-runtime-error :code "42846"
                     :message "cannot cast type integer to bit varying"))
             ((%pg-smallint-ast-p inner ec)
              (error 'sql-runtime-error :code "42846"
                     :message "cannot cast type smallint to bit"))
             (t
              (%pg-int-to-bit-string v eff-len))))
          ((stringp v)
           (%pg-format-bit-cast (%pg-parse-bit-string v) kind eff-len))
          (t
           (error 'sql-runtime-error :code "42846"
                  :message (format nil "cannot cast type unknown to ~A" dst-type))))))))

(defun %pg-cast-bit-to-int (v src-kind ty)
  "Handle PostgreSQL CAST(bit_val AS int4|int8) with exact PG errors for varbit/int2."
  (when (sql-null-p v)
    (return-from %pg-cast-bit-to-int +sql-null+))
  (let* ((target-name (pg-int-type-name (string-upcase (pg-trim-ws ty)))))
    (when (eq src-kind :varbit)
      (error 'sql-runtime-error :code "42846"
             :message (format nil "cannot cast type bit varying to ~A" target-name)))
    (when (string= target-name "smallint")
      (error 'sql-runtime-error :code "42846"
             :message "cannot cast type bit to smallint"))
    (let* ((bits (sql-to-text v))
           (n (length bits))
           (width (if (string= target-name "bigint") 64 32)))
      (when (> n width)
        (error 'sql-runtime-error :code "22003"
               :message (format nil "~A out of range" target-name)))
      (let ((val 0))
        (dotimes (i n)
          (setq val (+ (* val 2) (if (char= (char bits i) #\1) 1 0))))
        (when (and (= n width) (char= (char bits 0) #\1))
          (decf val (ash 1 width)))
        val))))

(defun %pg-array-contains-p (left-val right-val)
  "Return T when PG array LEFT-VAL contains all elements of PG array RIGHT-VAL (NULL is never contained)."
  (multiple-value-bind (ltree ldims) (%pg-array-parse-with-bounds left-val)
    (multiple-value-bind (rtree rdims) (%pg-array-parse-with-bounds right-val)
      (let ((lflat (if (null ldims) nil (%pg-flatten-array-tree ltree (length ldims))))
            (rflat (if (null rdims) nil (%pg-flatten-array-tree rtree (length rdims)))))
        (dolist (rel rflat t)
          (when (or (null rel) (sql-null-p rel))
            (return nil))
          (unless (find rel lflat :test (lambda (a b)
                                          (and (not (null b))
                                               (not (sql-null-p b))
                                               (equal (sql-to-text a) (sql-to-text b)))))
            (return nil)))))))

(defun %pg-jsonb-eval-contains (le l re r ec)
  (when (and (or (%pg-array-ast-p le ec) (%pg-array-ast-p re ec))
             (not (eq (%pg-json-ast-kind le ec) :jsonb))
             (not (eq (%pg-json-ast-kind re ec) :jsonb)))
    (when (or (sql-null-p l) (sql-null-p r))
      (return-from %pg-jsonb-eval-contains +sql-null+))
    (return-from %pg-jsonb-eval-contains
      (if (%pg-array-contains-p l r) 1 0)))
  (when (and (%pg-json-untyped-str-lit-p le) (%pg-json-untyped-str-lit-p re))
    (error 'sql-runtime-error :code "42725"
           :message "operator is not unique: unknown @> unknown"))
  (let ((lk (%pg-json-ast-kind le ec))
        (rk (%pg-json-ast-kind re ec)))
    (when (or (eq lk :json) (eq rk :json)
              (eq lk :text) (eq rk :text)
              (and (consp lk) (eq (car lk) :disallowed))
              (and (consp rk) (eq (car rk) :disallowed)))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for @>/<@")))
  (when (or (sql-null-p l) (sql-null-p r))
    (return-from %pg-jsonb-eval-contains +sql-null+))
  (unless (and (stringp l) (stringp r))
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist for @>/<@"))
  (if (%pg-op-jsonb-contains-p (%pg-json-parse-doc l t) (%pg-json-parse-doc r t))
      1
      0))

(defun %pg-jsonb-has-key-p (node key)
  (case (jnode-kind node)
    (:object (not (null (assoc key (jnode-items node) :test #'string=))))
    (:array (some (lambda (el)
                    (and (eq (jnode-kind el) :string)
                         (string= (jnode-val el) key)))
                  (jnode-items node)))
    (:string (string= (jnode-val node) key))
    (t nil)))

(defun %pg-jsonb-eval-exists (le l re r mode ec)
  "Evaluate PG jsonb ?, ?|, ?& (MODE in :single, :any, :all)."
  (let ((lk (%pg-json-ast-kind le ec))
        (rk (%pg-json-ast-kind re ec)))
    (when (or (eq lk :json) (eq lk :text)
              (and (consp lk) (eq (car lk) :disallowed)))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for left operand of ?/?|/?&"))
    (if (eq mode :single)
        (when (or (eq rk :json) (eq rk :jsonb)
                  (and (consp rk) (eq (car rk) :disallowed)))
          (error 'sql-runtime-error :code "42883"
                 :message "operator does not exist: jsonb ? non-text"))
        (let ((arr-ty (%pg-array-declared-type re ec)))
          (when (or (eq rk :json) (eq rk :jsonb) (eq rk :text)
                    (and (consp rk) (eq (car rk) :disallowed)
                         (not (string= (second rk) "array"))))
            (error 'sql-runtime-error :code "42883"
                   :message "operator does not exist: jsonb ?|/?& non-text[]"))
          (when arr-ty
            (let ((et (%pg-array-elem-type arr-ty)))
              (when (and et (not (%pg-text-cast-type-p et)))
                (error 'sql-runtime-error :code "42883"
                       :message (format nil "operator does not exist: jsonb ?| ~A" arr-ty))))))))
  (when (or (sql-null-p l) (sql-null-p r))
    (return-from %pg-jsonb-eval-exists +sql-null+))
  (unless (and (stringp l) (stringp r))
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist for ?/?|/?&"))
  (let ((node (%pg-json-parse-doc l t)))
    (case mode
      (:single (if (%pg-jsonb-has-key-p node r) 1 0))
      (:any
       (let ((keys (%pg-json-parse-text-array r t)))
         (if (some (lambda (k)
                     (and (not (sql-null-p k))
                          (%pg-jsonb-has-key-p node k)))
                   keys)
             1 0)))
      (:all
       (let ((keys (%pg-json-parse-text-array r t)))
         (if (every (lambda (k)
                      (or (sql-null-p k)
                          (%pg-jsonb-has-key-p node k)))
                    keys)
             1 0))))))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL jsonpath parser & evaluator (@@ and @?)
;;;; ---------------------------------------------------------------------------

(defun %pg-jsonpath-fail (&optional (msg "syntax error in jsonpath input"))
  (error 'sql-runtime-error :code "22023" :message msg))

(defun %pg-jsonpath-ident-start-p (ch)
  (or (alpha-char-p ch) (char= ch #\_) (> (char-code ch) 127)))

(defun %pg-jsonpath-ident-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_) (char= ch #\$) (> (char-code ch) 127)))

(defun %pg-jsonpath-num->str (node)
  (case (jnode-kind node)
    (:raw-num (jnode-val node))
    (:int (format nil "~D" (jnode-val node)))
    (:real (format-sql-float (jnode-val node)))
    (t nil)))

(defun %pg-jsonpath-parse (path-str)
  "Parse PostgreSQL jsonpath string PATH-STR into an AST (:jp-doc mode expr).
Raises SQLSTATE 22023 on invalid syntax."
  (unless (stringp path-str)
    (%pg-jsonpath-fail "invalid jsonpath value"))
  (let ((n (length path-str))
        (pos 0)
        (filter-depth 0))
    (labels ((skip-ws ()
               (loop while (and (< pos n)
                                (let ((c (char path-str pos)))
                                  (or (char= c #\Space) (char= c #\Tab)
                                      (char= c #\Newline) (char= c #\Return))))
                     do (incf pos)))
             (peek ()
               (skip-ws)
               (when (< pos n) (char path-str pos)))
             (match-str (s)
               (skip-ws)
               (let ((len (length s)))
                 (when (and (<= (+ pos len) n)
                            (string= path-str s :start1 pos :end1 (+ pos len)))
                   (incf pos len)
                   t)))
             (match-kw (kw)
               (skip-ws)
               (let ((len (length kw)))
                 (when (and (<= (+ pos len) n)
                            (string-equal path-str kw :start1 pos :end1 (+ pos len))
                            (or (= (+ pos len) n)
                                (not (%pg-jsonpath-ident-char-p (char path-str (+ pos len))))))
                   (incf pos len)
                   t)))
             (parse-dq-string ()
               (unless (and (< pos n) (char= (char path-str pos) #\"))
                 (%pg-jsonpath-fail))
               (incf pos)
               (let ((acc nil))
                 (loop
                   (when (>= pos n)
                     (%pg-jsonpath-fail "unterminated string in jsonpath"))
                   (let ((c (char path-str pos)))
                     (cond
                       ((char= c #\")
                        (incf pos)
                        (return (chars-to-string (nreverse acc))))
                       ((char= c #\\)
                        (incf pos)
                        (when (>= pos n)
                          (%pg-jsonpath-fail "unterminated escape in jsonpath"))
                        (let ((e (char path-str pos)))
                          (incf pos)
                          (case e
                            (#\" (push #\" acc))
                            (#\\ (push #\\ acc))
                            (#\/ (push #\/ acc))
                            (#\b (push #\Backspace acc))
                            (#\f (push #\Page acc))
                            (#\n (push #\Newline acc))
                            (#\r (push #\Return acc))
                            (#\t (push #\Tab acc))
                            (#\u
                             (when (> (+ pos 4) n)
                               (%pg-jsonpath-fail "invalid unicode escape in jsonpath"))
                             (let ((code (parse-integer path-str :start pos :end (+ pos 4)
                                                        :radix 16 :junk-allowed t)))
                               (unless code
                                 (%pg-jsonpath-fail "invalid unicode escape in jsonpath"))
                               (incf pos 4)
                               (push (code-char code) acc)))
                            (t (%pg-jsonpath-fail "invalid escape sequence in jsonpath")))))
                       ((< (char-code c) 32)
                        (%pg-jsonpath-fail "unescaped control character in jsonpath"))
                       (t (push c acc) (incf pos)))))))
             (parse-number ()
               (let ((start pos))
                 (when (and (< pos n) (or (char= (char path-str pos) #\-)
                                          (char= (char path-str pos) #\+)))
                   (incf pos))
                 (let ((dstart pos))
                   (loop while (and (< pos n) (digit-char-p (char path-str pos)))
                         do (incf pos))
                   (when (= pos dstart) (%pg-jsonpath-fail "invalid number in jsonpath")))
                 (when (and (< pos n) (char= (char path-str pos) #\.))
                   (incf pos)
                   (let ((fstart pos))
                     (loop while (and (< pos n) (digit-char-p (char path-str pos)))
                           do (incf pos))
                     (when (= pos fstart) (%pg-jsonpath-fail "invalid number in jsonpath"))))
                 (when (and (< pos n) (let ((c (char path-str pos)))
                                        (or (char= c #\e) (char= c #\E))))
                   (incf pos)
                   (when (and (< pos n) (let ((c (char path-str pos)))
                                          (or (char= c #\+) (char= c #\-))))
                     (incf pos))
                   (let ((estart pos))
                     (loop while (and (< pos n) (digit-char-p (char path-str pos)))
                           do (incf pos))
                     (when (= pos estart) (%pg-jsonpath-fail "invalid exponent in jsonpath"))))
                 (%pg-jsonb-normalize-number (subseq path-str start pos))))
             (parse-int-literal ()
               (skip-ws)
               (let ((start pos))
                 (when (and (< pos n) (or (char= (char path-str pos) #\-)
                                          (char= (char path-str pos) #\+)))
                   (incf pos))
                 (let ((dstart pos))
                   (loop while (and (< pos n) (digit-char-p (char path-str pos)))
                         do (incf pos))
                   (when (= pos dstart)
                     (%pg-jsonpath-fail "expected integer index in jsonpath")))
                 (parse-integer path-str :start start :end pos)))
             (parse-idx-atom ()
               (skip-ws)
               (cond
                 ((match-kw "last")
                  (skip-ws)
                  (cond
                    ((and (< pos n) (char= (char path-str pos) #\+))
                     (incf pos)
                     (list :last-off (parse-int-literal)))
                    ((and (< pos n) (char= (char path-str pos) #\-))
                     (incf pos)
                     (list :last-off (- (parse-int-literal))))
                    (t '(:last-off 0))))
                 (t (list :int (parse-int-literal)))))
             (parse-ident ()
               (let ((start pos))
                 (unless (and (< pos n) (%pg-jsonpath-ident-start-p (char path-str pos)))
                   (%pg-jsonpath-fail))
                 (incf pos)
                 (loop while (and (< pos n) (%pg-jsonpath-ident-char-p (char path-str pos)))
                       do (incf pos))
                 (subseq path-str start pos)))
             (parse-steps (depth)
               (when (> depth 64)
                 (%pg-jsonpath-fail "jsonpath nesting too deep"))
               (let ((steps nil))
                 (loop
                   (let ((ch (peek)))
                     (cond
                       ((eql ch #\.)
                        (incf pos)
                        (skip-ws)
                        (when (>= pos n) (%pg-jsonpath-fail))
                        (let ((nc (char path-str pos)))
                          (cond
                            ((char= nc #\*)
                             (incf pos)
                             (push '(:any-key) steps))
                            ((char= nc #\")
                             (push (list :key (parse-dq-string)) steps))
                            ((%pg-jsonpath-ident-start-p nc)
                             (push (list :key (parse-ident)) steps))
                            (t (%pg-jsonpath-fail)))))
                       ((eql ch #\[)
                        (incf pos)
                        (skip-ws)
                        (when (>= pos n) (%pg-jsonpath-fail))
                        (cond
                          ((char= (char path-str pos) #\*)
                           (incf pos)
                           (unless (match-str "]") (%pg-jsonpath-fail))
                           (push '(:any-elem) steps))
                          ((char= (char path-str pos) #\])
                           (%pg-jsonpath-fail "empty subscript in jsonpath"))
                          (t
                           (let ((specs nil))
                             (loop
                               (let ((lo (parse-idx-atom)))
                                 (if (match-kw "to")
                                     (let ((hi (parse-idx-atom)))
                                       (push (list :range lo hi) specs))
                                     (push (list :idx lo) specs)))
                               (let ((sep (peek)))
                                 (cond
                                   ((eql sep #\,) (incf pos))
                                   ((eql sep #\]) (incf pos) (return))
                                   (t (%pg-jsonpath-fail)))))
                             (push (list :subscripts (nreverse specs)) steps)))))
                       ((eql ch #\?)
                        (incf pos)
                        (unless (match-str "(")
                          (%pg-jsonpath-fail "expected '(' after '?' in jsonpath"))
                        (incf filter-depth)
                        (let ((pred (unwind-protect (parse-or (1+ depth))
                                      (decf filter-depth))))
                          (unless (match-str ")")
                            (%pg-jsonpath-fail "expected ')' closing filter in jsonpath"))
                          (push (list :filter pred) steps)))
                       (t (return)))))
                 (nreverse steps)))
             (parse-term (depth)
               (when (> depth 64)
                 (%pg-jsonpath-fail "jsonpath nesting too deep"))
               (let ((ch (peek)))
                 (when (null ch)
                   (%pg-jsonpath-fail "unexpected end of jsonpath input"))
                 (cond
                   ((char= ch #\()
                    (incf pos)
                    (let ((inner (parse-or (1+ depth))))
                      (unless (match-str ")")
                        (%pg-jsonpath-fail "expected ')' in jsonpath"))
                      (let ((steps (parse-steps (1+ depth))))
                        (if steps
                            (list :jp-path inner steps)
                            inner))))
                   ((char= ch #\")
                    (list :jp-lit (make-jnode :kind :string :val (parse-dq-string))))
                   ((char= ch #\$)
                    (incf pos)
                    (list :jp-path :root (parse-steps (1+ depth))))
                   ((char= ch #\@)
                    (when (zerop filter-depth)
                      (%pg-jsonpath-fail "@ is not allowed in root expressions"))
                    (incf pos)
                    (list :jp-path :current (parse-steps (1+ depth))))
                   ((or (digit-char-p ch)
                        (and (or (char= ch #\-) (char= ch #\+))
                             (< (1+ pos) n)
                             (digit-char-p (char path-str (1+ pos)))))
                    (list :jp-lit (make-jnode :kind :raw-num :val (parse-number))))
                   ((%pg-jsonpath-ident-start-p ch)
                    (let ((id (parse-ident)))
                      (cond
                        ((string-equal id "exists")
                         (unless (match-str "(")
                           (%pg-jsonpath-fail "expected '(' after exists in jsonpath"))
                         (let ((inner (parse-or (1+ depth))))
                           (unless (match-str ")")
                             (%pg-jsonpath-fail "expected ')' closing exists in jsonpath"))
                           (list :jp-exists inner)))
                        ((string= id "null")
                         (list :jp-lit (make-jnode :kind :null)))
                        ((string= id "true")
                         (list :jp-lit (make-jnode :kind :true)))
                        ((string= id "false")
                         (list :jp-lit (make-jnode :kind :false)))
                        (t (%pg-jsonpath-fail (format nil "syntax error in jsonpath near ~S" id))))))
                   (t (%pg-jsonpath-fail)))))
             (parse-cmp (depth)
               (let ((lhs (parse-term depth)))
                 (skip-ws)
                 (cond
                   ((match-kw "is")
                    (unless (match-kw "unknown")
                      (%pg-jsonpath-fail "expected UNKNOWN after IS in jsonpath"))
                    (list :jp-is-unknown lhs))
                   ((match-str "==") (list :jp-cmp :eq lhs (parse-term depth)))
                   ((or (match-str "!=") (match-str "<>"))
                    (list :jp-cmp :ne lhs (parse-term depth)))
                   ((match-str "<=") (list :jp-cmp :le lhs (parse-term depth)))
                   ((match-str ">=") (list :jp-cmp :ge lhs (parse-term depth)))
                   ((match-str "<") (list :jp-cmp :lt lhs (parse-term depth)))
                   ((match-str ">") (list :jp-cmp :gt lhs (parse-term depth)))
                   (t lhs))))
             (parse-not (depth)
               (when (> depth 64)
                 (%pg-jsonpath-fail "jsonpath nesting too deep"))
               (skip-ws)
               (if (and (< pos n)
                        (char= (char path-str pos) #\!)
                        (not (and (< (1+ pos) n) (char= (char path-str (1+ pos)) #\=))))
                   (progn
                     (incf pos)
                     (list :jp-not (parse-not (1+ depth))))
                   (parse-cmp depth)))
             (parse-and (depth)
               (let ((acc (parse-not depth)))
                 (loop while (match-str "&&")
                       do (setq acc (list :jp-and acc (parse-not depth))))
                 acc))
             (parse-or (depth)
               (let ((acc (parse-and depth)))
                 (loop while (match-str "||")
                       do (setq acc (list :jp-or acc (parse-and depth))))
                 acc)))
      (let ((mode (cond
                    ((match-kw "lax") :lax)
                    ((match-kw "strict") :strict)
                    (t :lax))))
        (let ((expr (parse-or 0)))
          (skip-ws)
          (when (< pos n)
            (%pg-jsonpath-fail "syntax error at end of jsonpath input"))
          (list :jp-doc mode expr))))))

(defun %pg-jsonpath-lax-unwrap (items)
  "Unwrap one level of JSON array items in PostgreSQL lax mode."
  (let ((out nil))
    (dolist (it items (nreverse out))
      (if (eq (jnode-kind it) :array)
          (dolist (el (jnode-items it)) (push el out))
          (push it out)))))

(defun %pg-jsonpath-cmp-pair (op a b)
  "Compare two jnodes A and B under jsonpath OP. Returns :true, :false, or :unknown."
  (let ((ka (jnode-kind a))
        (kb (jnode-kind b)))
    (cond
      ((or (eq ka :null) (eq kb :null))
       (let ((both-null (and (eq ka :null) (eq kb :null))))
         (case op
           (:eq (if both-null :true :false))
           (:ne (if both-null :false :true))
           ((:le :ge) (if both-null :true :false))
           ((:lt :gt) :false))))
      ((and (member ka '(:raw-num :int :real))
            (member kb '(:raw-num :int :real)))
       (let ((c (%pg-compare-numeric-strings (%pg-jsonpath-num->str a)
                                             (%pg-jsonpath-num->str b))))
         (if (case op
               (:eq (= c 0)) (:ne (/= c 0)) (:lt (< c 0))
               (:le (<= c 0)) (:gt (> c 0)) (:ge (>= c 0)))
             :true :false)))
      ((and (eq ka :string) (eq kb :string))
       (let ((sa (jnode-val a))
             (sb (jnode-val b)))
         (if (case op
               (:eq (string= sa sb)) (:ne (string/= sa sb)) (:lt (string< sa sb))
               (:le (string<= sa sb)) (:gt (string> sa sb)) (:ge (string>= sa sb)))
             :true :false)))
      ((and (member ka '(:true :false)) (member kb '(:true :false)))
       (let ((ba (if (eq ka :true) 1 0))
             (bb (if (eq kb :true) 1 0)))
         (if (case op
               (:eq (= ba bb)) (:ne (/= ba bb)) (:lt (< ba bb))
               (:le (<= ba bb)) (:gt (> ba bb)) (:ge (>= ba bb)))
             :true :false)))
      (t :unknown))))

(defun %pg-jsonpath-pred-p (node)
  (and (consp node)
       (member (first node)
               '(:jp-or :jp-and :jp-not :jp-is-unknown :jp-exists :jp-cmp))))

(defun %pg-jsonpath-eval-items (node root current strict-p)
  "Evaluate jsonpath AST NODE. Returns (values items err-p)."
  (cond
    ((%pg-jsonpath-pred-p node)
     (let ((r (%pg-jsonpath-eval-pred node root current strict-p)))
       (values (list (make-jnode :kind (case r (:true :true) (:false :false) (t :null))))
               nil)))
    ((eq (first node) :jp-lit)
     (values (list (second node)) nil))
    ((eq (first node) :jp-path)
     (let ((base (second node))
           (steps (third node)))
       (multiple-value-bind (cur err-p)
           (cond
             ((eq base :root) (values (list root) nil))
             ((eq base :current) (values (if current (list current) nil) nil))
             (t (%pg-jsonpath-eval-items base root current strict-p)))
         (when err-p (return-from %pg-jsonpath-eval-items (values nil t)))
         (dolist (st steps (values cur nil))
           (multiple-value-bind (next-cur step-err)
               (%pg-jsonpath-eval-step cur st root strict-p)
             (when step-err (return-from %pg-jsonpath-eval-items (values nil t)))
             (setq cur next-cur))))))
    (t (values nil nil))))

(defun %pg-jsonpath-eval-step (items step root strict-p)
  "Apply one jsonpath STEP to ITEMS. Returns (values next-items err-p)."
  (let ((kind (first step)))
    (case kind
      (:key
       (let ((k (second step))
             (work (if strict-p items (%pg-jsonpath-lax-unwrap items)))
             (out nil))
         (dolist (it work (values (nreverse out) nil))
           (if (eq (jnode-kind it) :object)
               (let ((hit (assoc k (jnode-items it) :test #'string=)))
                 (if hit
                     (push (cdr hit) out)
                     (when strict-p (return-from %pg-jsonpath-eval-step (values nil t)))))
               (when strict-p (return-from %pg-jsonpath-eval-step (values nil t)))))))
      (:any-key
       (let ((work (if strict-p items (%pg-jsonpath-lax-unwrap items)))
             (out nil))
         (dolist (it work (values (nreverse out) nil))
           (if (eq (jnode-kind it) :object)
               (dolist (kv (jnode-items it)) (push (cdr kv) out))
               (when strict-p (return-from %pg-jsonpath-eval-step (values nil t)))))))
      (:any-elem
       (let ((out nil))
         (dolist (it items (values (nreverse out) nil))
           (cond
             ((eq (jnode-kind it) :array)
              (dolist (el (jnode-items it)) (push el out)))
             (strict-p (return-from %pg-jsonpath-eval-step (values nil t)))
             (t (push it out))))))
      (:subscripts
       (let ((specs (second step))
             (out nil))
         (dolist (it items (values (nreverse out) nil))
           (when (and strict-p (not (eq (jnode-kind it) :array)))
             (return-from %pg-jsonpath-eval-step (values nil t)))
           (let* ((elems (if (eq (jnode-kind it) :array) (jnode-items it) (list it)))
                  (len (length elems))
                  (vec (coerce elems 'vector)))
             (flet ((eval-idx (atom)
                      (if (eq (first atom) :int)
                          (second atom)
                          (+ (1- len) (second atom)))))
               (dolist (sp specs)
                 (case (first sp)
                   (:idx
                    (let ((idx (eval-idx (second sp))))
                      (if (and (>= idx 0) (< idx len))
                          (push (aref vec idx) out)
                          (when strict-p
                            (return-from %pg-jsonpath-eval-step (values nil t))))))
                   (:range
                    (let ((lo (eval-idx (second sp)))
                          (hi (eval-idx (third sp))))
                      (when (and strict-p (or (< lo 0) (>= hi len) (> lo hi)))
                        (return-from %pg-jsonpath-eval-step (values nil t)))
                      (let ((clamped-lo (max 0 lo))
                            (clamped-hi (min (1- len) hi)))
                        (loop for i from clamped-lo to clamped-hi
                              do (push (aref vec i) out))))))))))))
      (:filter
       (let ((pred (second step))
             (work (if strict-p items (%pg-jsonpath-lax-unwrap items)))
             (out nil))
         (dolist (it work (values (nreverse out) nil))
           (when (eq (%pg-jsonpath-eval-pred pred root it strict-p) :true)
             (push it out)))))
      (t (values nil nil)))))

(defun %pg-jsonpath-eval-pred (expr root current strict-p)
  "Evaluate jsonpath predicate EXPR under 3VL (:true, :false, or :unknown)."
  (case (first expr)
    (:jp-or
     (let ((a (%pg-jsonpath-eval-pred (second expr) root current strict-p)))
       (if (eq a :true)
           :true
           (let ((b (%pg-jsonpath-eval-pred (third expr) root current strict-p)))
             (cond ((eq b :true) :true)
                   ((and (eq a :false) (eq b :false)) :false)
                   (t :unknown))))))
    (:jp-and
     (let ((a (%pg-jsonpath-eval-pred (second expr) root current strict-p)))
       (if (eq a :false)
           :false
           (let ((b (%pg-jsonpath-eval-pred (third expr) root current strict-p)))
             (cond ((eq b :false) :false)
                   ((and (eq a :true) (eq b :true)) :true)
                   (t :unknown))))))
    (:jp-not
     (case (%pg-jsonpath-eval-pred (second expr) root current strict-p)
       (:true :false)
       (:false :true)
       (t :unknown)))
    (:jp-is-unknown
     (if (eq (%pg-jsonpath-eval-pred (second expr) root current strict-p) :unknown)
         :true
         :false))
    (:jp-exists
     (multiple-value-bind (items err-p)
         (%pg-jsonpath-eval-items (second expr) root current strict-p)
       (cond
         (err-p (if strict-p :unknown :false))
         (items :true)
         (t :false))))
    (:jp-cmp
     (let ((op (second expr)))
       (multiple-value-bind (l-items l-err)
           (%pg-jsonpath-eval-items (third expr) root current strict-p)
         (when l-err (return-from %pg-jsonpath-eval-pred :unknown))
         (multiple-value-bind (r-items r-err)
             (%pg-jsonpath-eval-items (fourth expr) root current strict-p)
           (when r-err (return-from %pg-jsonpath-eval-pred :unknown))
           (when (or (null l-items) (null r-items))
             (return-from %pg-jsonpath-eval-pred :false))
           (let ((saw-unk nil))
             (dolist (li l-items)
               (dolist (ri r-items)
                 (case (%pg-jsonpath-cmp-pair op li ri)
                   (:true (return-from %pg-jsonpath-eval-pred :true))
                   (:unknown (setq saw-unk t)))))
             (if saw-unk :unknown :false))))))
    (t
     (multiple-value-bind (items err-p)
         (%pg-jsonpath-eval-items expr root current strict-p)
       (if (or err-p (/= (length items) 1))
           :unknown
           (case (jnode-kind (first items))
             (:true :true)
             (:false :false)
             (t :unknown)))))))

(defun %pg-jsonpath-eval-op (le l re r mode ec)
  "Evaluate PostgreSQL jsonb @@ (MODE = :match) or @? (MODE = :exists)."
  (declare (ignore re))
  (let ((lk (%pg-json-ast-kind le ec)))
    (when (or (eq lk :json)
              (and (eq mode :exists) (eq lk :text))
              (and (consp lk) (eq (car lk) :disallowed)))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "operator does not exist for ~A"
                              (if (eq mode :match) "@@" "@?")))))
  ;; PG validates jsonpath syntax even when the jsonb LHS is NULL.
  (let ((doc (unless (sql-null-p r)
               (%pg-jsonpath-parse (sql-to-text r)))))
    (when (or (sql-null-p l) (sql-null-p r))
      (return-from %pg-jsonpath-eval-op +sql-null+))
    (unless (stringp l)
      (error 'sql-runtime-error :code "42883"
             :message (format nil "operator does not exist for ~A"
                              (if (eq mode :match) "@@" "@?"))))
    (let* ((root (%pg-json-parse-doc l t))
           (strict-p (eq (second doc) :strict))
           (expr (third doc)))
      (multiple-value-bind (items err-p)
          (%pg-jsonpath-eval-items expr root nil strict-p)
        (when err-p
          (return-from %pg-jsonpath-eval-op +sql-null+))
        (if (eq mode :exists)
            (if items 1 0)
            (if (= (length items) 1)
                (case (jnode-kind (first items))
                  (:true 1)
                  (:false 0)
                  (t +sql-null+))
                +sql-null+))))))

(defun %pg-jsonb-delete-at-steps (node steps pos)
  (when (null steps)
    (return-from %pg-jsonb-delete-at-steps node))
  (let ((st (first steps))
        (rest-steps (rest steps)))
    (case (jnode-kind node)
      (:object
       (let ((items (jnode-items node))
             (hit (assoc st (jnode-items node) :test #'string=)))
         (cond
           ((null hit) node)
           ((null rest-steps)
            (make-jnode :kind :object
                        :items (remove st items :key #'car :test #'string=)))
           ((member (jnode-kind (cdr hit)) '(:object :array))
            (let ((new-child (%pg-jsonb-delete-at-steps (cdr hit) rest-steps (1+ pos))))
              (if (eq new-child (cdr hit))
                  node
                  (make-jnode :kind :object
                              :items (mapcar (lambda (kv)
                                               (if (string= (car kv) st)
                                                   (cons st new-child)
                                                   kv))
                                             items)))))
           (t node))))
      (:array
       (let ((idx (%pg-parse-strict-int st)))
         (unless idx
           (error 'sql-runtime-error :code "22P02"
                  :message (format nil "path element at position ~D is not an integer: ~S"
                                   pos st)))
         (let* ((items (jnode-items node))
                (len (length items))
                (target (if (< idx 0) (+ len idx) idx)))
           (cond
             ((or (< target 0) (>= target len)) node)
             ((null rest-steps)
              (let ((out nil) (i 0))
                (dolist (it items)
                  (unless (= i target) (push it out))
                  (incf i))
                (make-jnode :kind :array :items (nreverse out))))
             ((member (jnode-kind (nth target items)) '(:object :array))
              (let* ((orig (nth target items))
                     (new-child (%pg-jsonb-delete-at-steps orig rest-steps (1+ pos))))
                (if (eq new-child orig)
                    node
                    (let ((out nil) (i 0))
                      (dolist (it items)
                        (push (if (= i target) new-child it) out)
                        (incf i))
                      (make-jnode :kind :array :items (nreverse out))))))
             (t node)))))
      (t node))))

(defun %pg-jsonb-eval-delete-path (le l re r ec)
  (let ((lk (%pg-json-ast-kind le ec))
        (rk (%pg-json-ast-kind re ec))
        (arr-ty (%pg-array-declared-type re ec)))
    (when (or (eq lk :json) (eq lk :text)
              (and (consp lk) (eq (car lk) :disallowed)))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for left operand of #-"))
    (when (or (eq rk :json) (eq rk :jsonb) (eq rk :text)
              (and (consp rk) (eq (car rk) :disallowed)
                   (not (string= (second rk) "array"))))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for right operand of #-"))
    (when arr-ty
      (let ((et (%pg-array-elem-type arr-ty)))
        (when (and et (not (%pg-text-cast-type-p et)))
          (error 'sql-runtime-error :code "42883"
                 :message (format nil "operator does not exist: jsonb #- ~A" arr-ty))))))
  (when (or (sql-null-p l) (sql-null-p r))
    (return-from %pg-jsonb-eval-delete-path +sql-null+))
  (unless (and (stringp l) (stringp r))
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist for #-"))
  (let ((node (%pg-json-parse-doc l t))
        (steps (%pg-json-parse-text-array r nil)))
    (let ((pos 1))
      (dolist (st steps)
        (when (sql-null-p st)
          (error 'sql-runtime-error :code "22004"
                 :message (format nil "path element at position ~D is null" pos)))
        (incf pos)))
    (unless (member (jnode-kind node) '(:object :array))
      (error 'sql-runtime-error :code "22023"
             :message "cannot delete path in scalar"))
    (when (null (jnode-items node))
      (return-from %pg-jsonb-eval-delete-path (%pg-op-jsonb-render node)))
    (%pg-op-jsonb-render (%pg-jsonb-delete-at-steps node steps 1))))

(defun %pg-jsonb-eval-concat (le l re r ec)
  (let ((lk (%pg-json-ast-kind le ec))
        (rk (%pg-json-ast-kind re ec)))
    (when (or (eq lk :json) (eq rk :json)
              (and (consp lk) (eq (car lk) :disallowed))
              (and (consp rk) (eq (car rk) :disallowed)))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for jsonb ||")))
  (when (or (sql-null-p l) (sql-null-p r))
    (return-from %pg-jsonb-eval-concat +sql-null+))
  (unless (and (stringp l) (stringp r))
    (error 'sql-runtime-error :code "42883"
           :message "operator does not exist for jsonb ||"))
  (let* ((ln (%pg-json-parse-doc l t))
         (rn (%pg-json-parse-doc r t))
         (lk (jnode-kind ln))
         (rk (jnode-kind rn))
         (res (cond
                ((and (eq lk :object) (eq rk :object))
                 (let ((rev nil))
                   (dolist (kv (jnode-items ln)) (push kv rev))
                   (dolist (kv (jnode-items rn)) (push kv rev))
                   (make-jnode :kind :object :items (%pg-jsonb-dedup-sort-items rev))))
                ((and (eq lk :array) (eq rk :array))
                 (make-jnode :kind :array :items (append (jnode-items ln) (jnode-items rn))))
                ((eq lk :array)
                 (make-jnode :kind :array :items (append (jnode-items ln) (list rn))))
                ((eq rk :array)
                 (make-jnode :kind :array :items (cons ln (jnode-items rn))))
                (t
                 (make-jnode :kind :array :items (list ln rn))))))
    (%pg-op-jsonb-render res)))

(defun %pg-jsonb-eval-sub (l re r ec)
  (let ((rk (%pg-json-ast-kind re ec))
        (arr-ty (%pg-array-declared-type re ec)))
    (when (or (eq rk :json) (eq rk :jsonb)
              (and (consp rk) (eq (car rk) :disallowed)
                   (not (member (second rk) '("integer" "array") :test #'string=))))
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for jsonb -"))
    (when arr-ty
      (let ((et (%pg-array-elem-type arr-ty)))
        (when (and et (not (%pg-text-cast-type-p et)))
          (error 'sql-runtime-error :code "42883"
                 :message (format nil "operator does not exist: jsonb - ~A" arr-ty)))))
    (when (or (sql-null-p l) (sql-null-p r))
      (return-from %pg-jsonb-eval-sub +sql-null+))
    (unless (stringp l)
      (error 'sql-runtime-error :code "42883"
             :message "operator does not exist for jsonb -"))
    (let* ((node (%pg-json-parse-doc l t))
           (kind (jnode-kind node)))
      (cond
        ((%pg-array-ast-p re ec)
         (let ((keys (%pg-json-parse-text-array r nil)))
           (unless (member kind '(:object :array))
             (error 'sql-runtime-error :code "22023"
                    :message "cannot delete from scalar"))
           (let ((kset (remove-if #'sql-null-p keys)))
             (%pg-op-jsonb-render
              (if (eq kind :object)
                  (make-jnode :kind :object
                              :items (remove-if (lambda (kv) (member (car kv) kset :test #'string=))
                                                (jnode-items node)))
                  (make-jnode :kind :array
                              :items (remove-if (lambda (el)
                                                  (and (eq (jnode-kind el) :string)
                                                       (member (jnode-val el) kset :test #'string=)))
                                                (jnode-items node))))))))
        ((and (integerp r) (not (%pg-bool-ast-p re ec)))
         (cond
           ((eq kind :array)
            (let* ((items (jnode-items node))
                   (len (length items))
                   (idx (if (< r 0) (+ len r) r)))
              (if (or (< idx 0) (>= idx len))
                  (%pg-op-jsonb-render node)
                  (let ((out nil) (i 0))
                    (dolist (it items)
                      (unless (= i idx) (push it out))
                      (incf i))
                    (%pg-op-jsonb-render (make-jnode :kind :array :items (nreverse out)))))))
           ((eq kind :object)
            (error 'sql-runtime-error :code "22023"
                   :message "cannot delete from object using integer index"))
           (t
            (error 'sql-runtime-error :code "22023"
                   :message "cannot delete from scalar"))))
        ((stringp r)
         (cond
           ((eq kind :object)
            (%pg-op-jsonb-render
             (make-jnode :kind :object
                         :items (remove r (jnode-items node) :key #'car :test #'string=))))
           ((eq kind :array)
            (%pg-op-jsonb-render
             (make-jnode :kind :array
                         :items (remove-if (lambda (el)
                                             (and (eq (jnode-kind el) :string)
                                                  (string= (jnode-val el) r)))
                                           (jnode-items node)))))
           (t
            (error 'sql-runtime-error :code "22023"
                   :message "cannot delete from scalar"))))
        (t
         (error 'sql-runtime-error :code "42883"
                :message "operator does not exist for jsonb -"))))))

(defun %pg-eval-abs (v arg ec)
  "Evaluate PostgreSQL unary @ (abs) operator on value V with AST ARG."
  (when (sql-null-p v)
    (return-from %pg-eval-abs +sql-null+))
  (let ((sk (pg-special-float-kind v)))
    (case sk
      (:nan (return-from %pg-eval-abs "NaN"))
      ((:pos-inf :neg-inf) (return-from %pg-eval-abs "Infinity"))))
  (cond
    ((integerp v)
     (let* ((ty (and arg (%pg-infer-scalar-type arg ec)))
            (u (and ty (string-upcase (pg-trim-ws ty)))))
       (cond
         ((and (member u '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=)
               (= v -32768))
          (error 'sql-runtime-error :code "22003"
                 :message "smallint out of range"))
         ((and (member u '("INT4" "INT" "INTEGER" "SERIAL") :test #'string=)
               (= v -2147483648))
          (error 'sql-runtime-error :code "22003"
                 :message "integer out of range"))
         ((= v -9223372036854775808)
          (error 'sql-runtime-error :code "22003"
                 :message "bigint out of range"))
         (t (abs v)))))
    ((floatp v)
     (if (= v 0.0d0) 0.0d0 (abs v)))
    ((stringp v)
     (let* ((ty (and arg (%pg-infer-scalar-type arg ec)))
            (fmt (%pg-format-array-numeric v (or ty "numeric"))))
       (cond
         ((string= fmt "NaN") "NaN")
         ((or (string= fmt "Infinity") (string= fmt "-Infinity")) "Infinity")
         ((and (> (length fmt) 0) (char= (char fmt 0) #\-))
          (subseq fmt 1))
         (t fmt))))
    (t
     (error 'sql-runtime-error :code "42883"
            :message "operator does not exist: @"))))

(defun eval-expr (e ec)
  (cond
    ((lit-expr-p e)
     (let ((v (lit-expr-value e))) (if (eq v :null) +sql-null+ v)))
    ((colref-node-p e)
     (let* ((gi (colref-node-gi e))
            (gs (rowframe-groups (ectx-frame ec)))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (aref (colgroup-values g) (colref-node-ci e))))
    ((cmp-node-p e)
     (let* ((le (cmp-node-left e))
            (re (cmp-node-right e))
            (l (%pg-coerce-bool-val (eval-expr le ec) le ec))
            (r (%pg-coerce-bool-val (eval-expr re ec) re ec))
            (al (cmp-node-laff e))
            (ar (cmp-node-raff e))
            (lv (if al (sql-apply-affinity l al) l))
            (rv (if ar (sql-apply-affinity r ar) r)))
       (when (postgres-dialect-p)
         (cond
           ((and (integerp lv) (lit-expr-p re) (stringp rv)
                 (> (length rv) 0) (every #'digit-char-p rv))
            (setq rv (parse-integer rv)))
           ((and (integerp rv) (lit-expr-p le) (stringp lv)
                 (> (length lv) 0) (every #'digit-char-p lv))
            (setq lv (parse-integer lv)))))
       (let ((arr-cmp (and (postgres-dialect-p)
                           (let ((merged (%pg-merge-array-types
                                          (%pg-array-declared-type le ec)
                                          (%pg-array-declared-type re ec))))
                             (when merged
                               (%pg-array-compare-op (cmp-node-op e) lv rv
                                                     (%pg-array-elem-type merged)))))))
         (cond
           (arr-cmp arr-cmp)
           ((and (postgres-dialect-p)
                 (or (eq (%pg-expr-val-kind le ec) :interval)
                     (eq (%pg-expr-val-kind re ec) :interval)))
            (%pg-interval-compare-op (cmp-node-op e) lv rv))
           (t (sql-compare-op (cmp-node-op e) lv rv (cmp-node-coll e)))))))
    ((between-node-p e)
     (let* ((ae (between-node-arg e))
            (le (between-node-low e))
            (he (between-node-high e))
            (v (eval-expr ae ec))
            (lo (eval-expr le ec))
            (hi (eval-expr he ec))
            (coll (between-node-coll e))
            (a-lo (between-node-a-lo e))
            (lo-a (between-node-lo-a e))
            (a-hi (between-node-a-hi e))
            (hi-a (between-node-hi-a e))
            (iv-p (and (postgres-dialect-p)
                       (or (eq (%pg-expr-val-kind ae ec) :interval)
                           (eq (%pg-expr-val-kind le ec) :interval)
                           (eq (%pg-expr-val-kind he ec) :interval))))
            (v-lo (if a-lo (sql-apply-affinity v a-lo) v))
            (lo-v (if lo-a (sql-apply-affinity lo lo-a) lo))
            (v-hi (if a-hi (sql-apply-affinity v a-hi) v))
            (hi-v (if hi-a (sql-apply-affinity hi hi-a) hi))
            (r (sql-and (if iv-p
                            (%pg-interval-compare-op :ge v-lo lo-v)
                            (sql-compare-op :ge v-lo lo-v coll))
                        (if iv-p
                            (%pg-interval-compare-op :le v-hi hi-v)
                            (sql-compare-op :le v-hi hi-v coll)))))
       (if (between-node-not-p e) (sql-not r) r)))
    ((in-const-node-p e)
     (let* ((notp (in-const-node-not-p e)))
       (if (in-const-node-empty e)
           (if notp 1 0)
           (let ((v (eval-expr (in-const-node-arg e) ec)))
             (if (sql-null-p v)
                 +sql-null+
                 (let* ((laff (in-const-node-laff e))
                        (lv (if laff (sql-apply-affinity v laff) v))
                        (k (sql-collate-key lv (in-const-node-coll e)))
                        (found (nth-value 1 (gethash k (in-const-node-ht e)))))
                   (cond
                     (found (if notp 0 1))
                     ((in-const-node-has-null e) +sql-null+)
                     (t (if notp 1 0)))))))))
    ((case-node-p e)
     (let ((operand (case-node-operand e)))
       (if operand
           (let ((ov (eval-expr operand ec)))
             (dolist (w (case-node-whens e)
                        (let ((el (case-node-else e)))
                          (if el (eval-expr el ec) +sql-null+)))
               (let ((tv (eval-expr (first w) ec)))
                 (when (and (not (sql-null-p ov)) (not (sql-null-p tv)))
                   (let ((laff (third w))
                         (raff (fourth w))
                         (coll (fifth w)))
                     (when (= 0 (sql-value-compare
                                 (if laff (sql-apply-affinity ov laff) ov)
                                 (if raff (sql-apply-affinity tv raff) tv)
                                 coll))
                       (return (eval-expr (second w) ec))))))))
           (dolist (w (case-node-whens e)
                      (let ((el (case-node-else e)))
                        (if el (eval-expr el ec) +sql-null+)))
             (when (%pg-eval-truthy-p (eval-expr (car w) ec) (car w) ec)
               (return (eval-expr (cdr w) ec)))))))
    ((collate-expr-p e) (eval-expr (collate-expr-arg e) ec))
    ((raise-expr-p e) (eval-raise-expr e ec))
    ((match-expr-p e) (fts5-eval-match e ec))
    ((col-expr-p e)
     ;; the hidden `rank' column of an FTS5 virtual table carries bm25(TABLE)
     (let ((name (col-expr-name e)))
       (when (and (= (length name) 4)
                  (let ((c0 (char name 0)))
                    (or (char= c0 #\r) (char= c0 #\R))))
         (multiple-value-bind (hv hidden) (fts5-hidden-column-value e ec)
           (when hidden
             (return-from eval-expr hv))))
       (multiple-value-bind (vals idx)
           (resolve-column ec (col-expr-table e) name)
         (aref vals idx))))
    ((unary-expr-p e)
     (let* ((arg (unary-expr-arg e))
            (v (eval-expr arg ec)))
       (case (unary-expr-op e)
         (:neg (sql-negate v))
         (:plus (if (sql-null-p v) +sql-null+ (sql-to-number v)))
         (:not (sql-not (%pg-coerce-bool-val v arg ec)))
         (:abs (if (postgres-dialect-p)
                   (%pg-eval-abs v arg ec)
                   (error 'sql-runtime-error
                          :message (format nil "unknown unary operator ~S" (unary-expr-op e)))))
         (t (error 'sql-runtime-error
                   :message (format nil "unknown unary operator ~S" (unary-expr-op e)))))))
    ((binary-expr-p e)
     (let ((op (binary-expr-op e)))
       (cond
         ((eq op :and)
          (let* ((le (binary-expr-left e))
                 (lv (%pg-coerce-bool-val (eval-expr le ec) le ec)))
            (if (and (integerp lv) (zerop lv))
                0
                (let ((re (binary-expr-right e)))
                  (sql-and lv (%pg-coerce-bool-val (eval-expr re ec) re ec))))))
         ((eq op :or)
          (let* ((le (binary-expr-left e))
                 (lv (%pg-coerce-bool-val (eval-expr le ec) le ec)))
            (if (and (integerp lv) (not (zerop lv)))
                1
                (let ((re (binary-expr-right e)))
                  (sql-or lv (%pg-coerce-bool-val (eval-expr re ec) re ec))))))
         ((and (member op '(:eq :ne :lt :le :gt :ge))
               (or (%row-like-p (binary-expr-left e))
                   (%row-like-p (binary-expr-right e))
                   (and (postgres-dialect-p)
                        (or (star-expr-p (binary-expr-left e))
                            (star-expr-p (binary-expr-right e))))
                   (subquery-expr-p (binary-expr-left e))
                   (subquery-expr-p (binary-expr-right e))))
          (let ((db (ectx-db ec))
                (le (binary-expr-left e))
                (re (binary-expr-right e)))
            (multiple-value-bind (lv lkind) (eval-row-or-scalar le ec)
              (multiple-value-bind (rv rkind) (eval-row-or-scalar re ec)
                (cond
                  ((and (eq lkind :row) (eq rkind :row))
                   (sql-compare-rows op lv rv
                                     (%row-operand-elems le)
                                     (%row-operand-elems re)
                                     db ec))
                  ((and (eq lkind :scalar) (eq rkind :scalar))
                   (let ((la (expr-affinity le db nil ec))
                         (ra (expr-affinity re db nil ec)))
                     (multiple-value-bind (al ar) (sql-comparison-affinities la ra)
                       (sql-compare-op op
                                       (if al (sql-apply-affinity lv al) lv)
                                       (if ar (sql-apply-affinity rv ar) rv)
                                       (compare-collation db le re nil ec)))))
                  (t (%row-value-misused)))))))
         (t
          (let ((le (binary-expr-left e))
                (re (binary-expr-right e))
                (l (eval-expr (binary-expr-left e) ec))
                (r (eval-expr (binary-expr-right e) ec)))
            (cond ((eq op :concat)
                   (if (postgres-dialect-p)
                       (let ((l-arr (%pg-array-declared-type le ec))
                             (r-arr (%pg-array-declared-type re ec))
                             (lk (%pg-json-ast-kind le ec))
                             (rk (%pg-json-ast-kind re ec)))
                         (cond
                           ((or l-arr r-arr)
                            (let* ((arr-ty (if l-arr l-arr r-arr))
                                   (other-k (if l-arr rk lk))
                                   (elem-ty (%pg-array-elem-type arr-ty)))
                              (when (and (or (eq other-k :json) (eq other-k :jsonb))
                                         (not (and l-arr r-arr))
                                         (not (and elem-ty
                                                   (string-equal elem-ty (symbol-name other-k)))))
                                (error 'sql-runtime-error :code "42883"
                                       :message (format nil "operator does not exist: ~A || ~A"
                                                        (if l-arr arr-ty (string-downcase (symbol-name lk)))
                                                        (if r-arr arr-ty (string-downcase (symbol-name rk)))))))
                            (%pg-eval-array-concat le l re r ec))
                           ((or (and (or (eq lk :jsonb) (eq rk :jsonb))
                                     (not (eq lk :text)) (not (eq rk :text)))
                                (and (or (eq lk :json) (eq rk :json))
                                     (not (eq lk :text)) (not (eq rk :text))
                                     (not (eq lk :unknown)) (not (eq rk :unknown))))
                            (%pg-jsonb-eval-concat le l re r ec))
                           (t
                            (let ((ls (if (and (stringp l) (%pg-bpchar-ast-p le ec))
                                          (string-right-trim '(#\Space) l)
                                          l))
                                  (rs (if (and (stringp r) (%pg-bpchar-ast-p re ec))
                                          (string-right-trim '(#\Space) r)
                                          r)))
                              (sql-concat ls rs)))))
                       (sql-concat l r)))
                  ((eq op :json-arrow)
                   (if (and (postgres-dialect-p)
                            (eq (%pg-json-ast-kind le ec) :jsonb))
                       (%pg-jsonb-arrow-eval l re r nil ec)
                       (fn-json-arrow l r nil)))
                  ((eq op :json-arrow2)
                   (if (and (postgres-dialect-p)
                            (eq (%pg-json-ast-kind le ec) :jsonb))
                       (%pg-jsonb-arrow-eval l re r t ec)
                       (fn-json-arrow l r t)))
                  ((and (postgres-dialect-p) (eq op :jsonb-contains))
                   (%pg-jsonb-eval-contains le l re r ec))
                  ((and (postgres-dialect-p) (eq op :jsonb-contained))
                   (%pg-jsonb-eval-contains re r le l ec))
                  ((and (postgres-dialect-p) (member op '(:pg-overlap :array-overlap)))
                   (%pg-array-eval-overlap-op le l re r ec))
                  ((and (postgres-dialect-p) (eq op :jsonb-exists))
                   (%pg-jsonb-eval-exists le l re r :single ec))
                  ((and (postgres-dialect-p) (eq op :jsonb-exists-any))
                   (%pg-jsonb-eval-exists le l re r :any ec))
                  ((and (postgres-dialect-p) (eq op :jsonb-exists-all))
                   (%pg-jsonb-eval-exists le l re r :all ec))
                  ((and (postgres-dialect-p) (eq op :json-path))
                   (%pg-json-path-extract le l re r nil ec))
                  ((and (postgres-dialect-p) (eq op :json-path-text))
                   (%pg-json-path-extract le l re r t ec))
                  ((and (postgres-dialect-p) (eq op :jsonb-delete-path))
                   (%pg-jsonb-eval-delete-path le l re r ec))
                  ((and (postgres-dialect-p) (eq op :jsonpath-match))
                   (%pg-jsonpath-eval-op le l re r :match ec))
                  ((and (postgres-dialect-p) (eq op :jsonpath-exists))
                   (%pg-jsonpath-eval-op le l re r :exists ec))
                  ((eq op :pg-regex) (sql-regex l r nil nil))
                  ((eq op :pg-regex-ci) (sql-regex l r t nil))
                  ((eq op :pg-not-regex) (sql-regex l r nil t))
                  ((eq op :pg-not-regex-ci) (sql-regex l r t t))
                  ((and (postgres-dialect-p) (eq op :sub)
                        (eq (%pg-json-ast-kind le ec) :jsonb))
                   (%pg-jsonb-eval-sub l re r ec))
                  ((and (postgres-dialect-p) (eq op :sub)
                        (not (sql-null-p l))
                        (not (sql-null-p r))
                        (or (%pg-timestamp-ast-p le ec)
                            (%pg-timestamp-ast-p re ec)))
                   (let* ((ls (string-downcase (pg-trim-ws (sql-to-text l))))
                          (rs (string-downcase (pg-trim-ws (sql-to-text r))))
                          (linf (cond ((or (string= ls "infinity") (string= ls "+infinity")) 1)
                                      ((string= ls "-infinity") -1)
                                      (t 0)))
                          (rinf (cond ((or (string= rs "infinity") (string= rs "+infinity")) 1)
                                      ((string= rs "-infinity") -1)
                                      (t 0))))
                     (cond
                       ((and (/= linf 0) (/= rinf 0))
                        (if (= linf rinf)
                            (error 'sql-runtime-error :code "22008"
                                   :message "timestamp out of range")
                            (if (> linf 0) "infinity" "-infinity")))
                       ((> linf 0) "infinity")
                       ((< linf 0) "-infinity")
                       ((> rinf 0) "-infinity")
                       ((< rinf 0) "infinity")
                       (t (sql-arith op l r)))))
                  ((member op '(:add :sub :mul :div :mod)) (sql-arith op l r))
                  ((and (postgres-dialect-p) (eq op :pow))
                   (%extra-pg-power (list l r)))
                  ((member op '(:lshift :rshift))
                   (if (or (sql-null-p l) (sql-null-p r))
                       +sql-null+
                       (let* ((a (logand (truncate (sql-to-number l)) #xFFFFFFFFFFFFFFFF))
                              (b (truncate (sql-to-number r)))
                              (u (cond
                                   ((eq op :lshift)
                                    (cond ((>= b 64) 0)
                                          ((<= b -64) 0)
                                          ((>= b 0) (logand (ash a b) #xFFFFFFFFFFFFFFFF))
                                          (t (let ((sa (if (>= a #x8000000000000000)
                                                           (- a #x10000000000000000) a)))
                                               (logand (ash sa b) #xFFFFFFFFFFFFFFFF)))))
                                   (t
                                    (let ((sa (if (>= a #x8000000000000000)
                                                  (- a #x10000000000000000) a)))
                                      (cond ((>= b 64) (if (< sa 0) #xFFFFFFFFFFFFFFFF 0))
                                            ((<= b -64) 0)
                                            ((>= b 0) (logand (ash sa (- b)) #xFFFFFFFFFFFFFFFF))
                                            (t (logand (ash a (- b)) #xFFFFFFFFFFFFFFFF))))))))
                         (if (>= u #x8000000000000000)
                             (- u #x10000000000000000)
                             u))))
                  ((member op '(:eq :ne :lt :le :gt :ge))
                   (let* ((db (ectx-db ec))
                          (le (binary-expr-left e))
                          (re (binary-expr-right e))
                          (l (%pg-coerce-bool-val l le ec))
                          (r (%pg-coerce-bool-val r re ec))
                          (la (expr-affinity le db nil ec))
                          (ra (expr-affinity re db nil ec)))
                     (multiple-value-bind (al ar) (sql-comparison-affinities la ra)
                       (let ((lv (if al (sql-apply-affinity l al) l))
                             (rv (if ar (sql-apply-affinity r ar) r)))
                         (when (postgres-dialect-p)
                           (cond
                             ((and (integerp lv) (lit-expr-p re) (stringp rv)
                                   (> (length rv) 0) (every #'digit-char-p rv))
                              (setq rv (parse-integer rv)))
                             ((and (integerp rv) (lit-expr-p le) (stringp lv)
                                   (> (length lv) 0) (every #'digit-char-p lv))
                              (setq lv (parse-integer lv)))))
                         (let ((arr-cmp (and (postgres-dialect-p)
                                             (let ((merged (%pg-merge-array-types
                                                            (%pg-array-declared-type le ec)
                                                            (%pg-array-declared-type re ec))))
                                               (when merged
                                                 (%pg-array-compare-op op lv rv
                                                                       (%pg-array-elem-type merged)))))))
                           (cond
                             (arr-cmp arr-cmp)
                             ((and (postgres-dialect-p)
                                   (or (eq (%pg-expr-val-kind le ec) :interval)
                                       (eq (%pg-expr-val-kind re ec) :interval)))
                              (%pg-interval-compare-op op lv rv))
                             (t (sql-compare-op op lv rv
                                                (compare-collation db le re nil ec)))))))))
                  (t (error 'sql-runtime-error
                            :message (format nil "unknown operator ~S" op)))))))))
    ((func-expr-p e)
     (if (string= (string-downcase (func-expr-name e)) "iif")
         (eval-iif e ec)
         (eval-func e ec)))
    ((case-expr-p e) (eval-case e ec))
    ((cast-expr-p e)
     (let* ((inner (cast-expr-arg e))
            (ty (cast-expr-type e))
            (regclass->oid-p (and (postgres-dialect-p)
                                  (%pg-oid-type-name-p ty)
                                  (cast-expr-p inner)
                                  (%pg-regclass-type-name-p (cast-expr-type inner))))
            (num-cast-int-p (and (postgres-dialect-p)
                                 (%pg-int-cast-type-name-p ty)
                                 (%pg-numeric-ast-p inner ec)))
            (bit-cast-int-kind (and (postgres-dialect-p)
                                    (%pg-int-cast-type-name-p ty)
                                    (%pg-bit-ast-kind inner ec)))
            (raw-num-lit-p (and num-cast-int-p
                                (cast-expr-p inner)
                                (not (nth-value 1 (%pg-parse-numeric-cast-type (cast-expr-type inner))))
                                (lit-expr-p (cast-expr-arg inner))
                                (stringp (lit-expr-value (cast-expr-arg inner)))))
            (v (cond
                 (regclass->oid-p
                  (eval-expr (cast-expr-arg inner) ec))
                 (raw-num-lit-p
                  (lit-expr-value (cast-expr-arg inner)))
                 ((and (postgres-dialect-p)
                       (or (%pg-array-type-name-p ty)
                           (%pg-vector-type-name-p ty))
                       (func-expr-p inner)
                       (string-equal (func-expr-name inner) "__asql_pg_array_lit")
                       (null (func-expr-args inner)))
                  "{}")
                 (t (eval-expr inner ec)))))
       (cond
         (regclass->oid-p
          (%pg-regclass->oid v (ectx-db ec)))
         (num-cast-int-p
          (%pg-cast-numeric-to-int v ty))
         (bit-cast-int-kind
          (%pg-cast-bit-to-int v bit-cast-int-kind ty))
         ((and (postgres-dialect-p) (%pg-vector-type-name-p ty))
          (%pg-cast-vector inner v ty ec))
         ((and (postgres-dialect-p)
               (not (sql-null-p v))
               (%pg-text-cast-type-p ty)
               (%pg-bool-ast-p inner ec))
          (cond ((stringp v)
                 (cond ((or (string= v "t") (string= v "true")) "true")
                       ((or (string= v "f") (string= v "false")) "false")
                       (t (if (sql-truthy-p v) "true" "false"))))
                ((sql-truthy-p v) "true")
                (t "false")))
         ((and (postgres-dialect-p)
               (not (sql-null-p v))
               (%pg-text-cast-type-p ty)
               (eq (%pg-expr-val-kind inner ec) :interval))
          (sql-cast (%pg-parse-and-format-interval (sql-to-text v)) ty))
         ((and (postgres-dialect-p) (%pg-name-type-name-p ty))
          (if (sql-null-p v)
              +sql-null+
              (cond
                ((eq (%pg-json-ast-kind inner ec) :jsonb)
                 (error 'sql-runtime-error :code "42846"
                        :message "cannot cast type jsonb to name"))
                ((eq (%pg-json-ast-kind inner ec) :json)
                 (error 'sql-runtime-error :code "42846"
                        :message "cannot cast type json to name"))
                ((%pg-bool-ast-p inner ec)
                 (error 'sql-runtime-error :code "42846"
                        :message "cannot cast type boolean to name"))
                ((or (integerp v) (floatp v) (sql-blob-p v))
                 (let ((src-ty (cond ((integerp v) "integer")
                                     ((floatp v) "double precision")
                                     ((sql-blob-p v) "bytea")
                                     (t "unknown"))))
                   (error 'sql-runtime-error :code "42846"
                          :message (format nil "cannot cast type ~A to name" src-ty))))
                (t
                 (%pg-truncate-utf8-bytes (sql-to-text v) 63)))))
         ((and (postgres-dialect-p)
               (%pg-parse-char-cast-type ty))
          (if (sql-null-p v)
              +sql-null+
              (multiple-value-bind (kind max-len) (%pg-parse-char-cast-type ty)
                (let ((s (cond
                           ((%pg-bool-ast-p inner ec)
                            (cond ((stringp v)
                                   (cond ((or (string= v "t") (string= v "true")) "true")
                                         ((or (string= v "f") (string= v "false")) "false")
                                         (t (if (sql-truthy-p v) "true" "false"))))
                                  ((sql-truthy-p v) "true")
                                  (t "false")))
                           ((eq (%pg-expr-val-kind inner ec) :interval)
                            (%pg-parse-and-format-interval (sql-to-text v)))
                           (t (sql-to-text v)))))
                  (%pg-format-char-cast s kind max-len)))))
         ((and (postgres-dialect-p)
               (string-equal (pg-trim-ws ty) "record")
               (%row-like-p inner))
          v)
         ((and (postgres-dialect-p)
               (%pg-regclass-type-name-p ty))
          (%pg-oid->regclass v (ectx-db ec)))
         ((and (postgres-dialect-p) (%pg-json-or-jsonb-type-name-p ty))
          (%pg-cast-to-json-or-jsonb inner v ty ec))
         ((and (postgres-dialect-p)
               (eq (%pg-json-ast-kind inner ec) :json)
               (not (%pg-text-cast-type-p ty)))
          (error 'sql-runtime-error :code "42846"
                 :message (format nil "cannot cast type json to ~A" (string-downcase ty))))
         ((and (postgres-dialect-p)
               (eq (%pg-json-ast-kind inner ec) :jsonb)
               (not (%pg-text-cast-type-p ty)))
          (%pg-cast-from-jsonb v ty))
         ((and (postgres-dialect-p) (%pg-parse-bit-cast-type ty))
          (%pg-cast-bit inner v ty ec))
         ((and (postgres-dialect-p) (%pg-interval-type-name-p ty))
          (cond
            ((sql-null-p v) +sql-null+)
            ((or (integerp v) (floatp v) (%pg-bool-ast-p inner ec) (sql-blob-p v))
             (let ((src-ty (cond ((%pg-bool-ast-p inner ec) "boolean")
                                 ((integerp v) "integer")
                                 ((floatp v) "double precision")
                                 ((sql-blob-p v) "bytea")
                                 (t "unknown"))))
               (error 'sql-runtime-error :code "42846"
                      :message (format nil "cannot cast type ~A to interval" src-ty))))
            (t (%pg-parse-and-format-interval (sql-to-text v)))))
         ((and (postgres-dialect-p) (%pg-array-type-name-p ty))
          (multiple-value-bind (res handled) (%pg-cast-array v ty)
            (if handled res (sql-cast v ty))))
         ((and (postgres-dialect-p) (%pg-timetz-type-precision ty))
          (multiple-value-bind (_ prec) (%pg-timetz-type-precision ty)
            (declare (ignore _))
            (%pg-cast-timetz inner v prec ec)))
         ((and (postgres-dialect-p) (%pg-parse-numeric-cast-type ty))
          (multiple-value-bind (_ has-tm p s) (%pg-parse-numeric-cast-type ty)
            (declare (ignore _))
            (%pg-cast-numeric v has-tm p s)))
         (t (sql-cast v ty)))))
    ((between-expr-p e)
     (let* ((db (ectx-db ec))
            (ae (between-expr-arg e))
            (le (between-expr-low e))
            (he (between-expr-high e)))
       (if (or (%row-like-p ae) (%row-like-p le) (%row-like-p he)
               (subquery-expr-p ae) (subquery-expr-p le) (subquery-expr-p he))
           (multiple-value-bind (av ak) (eval-row-or-scalar ae ec)
             (multiple-value-bind (lv lk) (eval-row-or-scalar le ec)
               (multiple-value-bind (hv hk) (eval-row-or-scalar he ec)
                 (cond
                   ((and (eq ak :row) (eq lk :row) (eq hk :row))
                    (let* ((ae-i (%row-operand-elems ae))
                           (le-i (%row-operand-elems le))
                           (he-i (%row-operand-elems he))
                           (r (sql-and (sql-compare-rows :ge av lv ae-i le-i db ec)
                                       (sql-compare-rows :le av hv ae-i he-i db ec))))
                      (if (between-expr-not-p e) (sql-not r) r)))
                   ((and (eq ak :scalar) (eq lk :scalar) (eq hk :scalar))
                    (let ((coll (compare-collation db ae le nil ec))
                          (aa (expr-affinity ae db nil ec))
                          (la (expr-affinity le db nil ec))
                          (ha (expr-affinity he db nil ec)))
                      (multiple-value-bind (a-lo lo-a) (sql-comparison-affinities aa la)
                        (multiple-value-bind (a-hi hi-a) (sql-comparison-affinities aa ha)
                          (let ((r (sql-and (sql-compare-op :ge
                                                            (if a-lo (sql-apply-affinity av a-lo) av)
                                                            (if lo-a (sql-apply-affinity lv lo-a) lv)
                                                            coll)
                                            (sql-compare-op :le
                                                            (if a-hi (sql-apply-affinity av a-hi) av)
                                                            (if hi-a (sql-apply-affinity hv hi-a) hv)
                                                            coll))))
                            (if (between-expr-not-p e) (sql-not r) r))))))
                   (t (%row-value-misused))))))
           (let* ((v (eval-expr ae ec))
                  (lo (eval-expr le ec))
                  (hi (eval-expr he ec))
                  (coll (compare-collation db ae le nil ec))
                  (aa (expr-affinity ae db nil ec))
                  (la (expr-affinity le db nil ec))
                  (ha (expr-affinity he db nil ec)))
             (multiple-value-bind (a-lo lo-a) (sql-comparison-affinities aa la)
               (multiple-value-bind (a-hi hi-a) (sql-comparison-affinities aa ha)
                 (let* ((iv-p (and (postgres-dialect-p)
                                   (or (eq (%pg-expr-val-kind ae ec) :interval)
                                       (eq (%pg-expr-val-kind le ec) :interval)
                                       (eq (%pg-expr-val-kind he ec) :interval))))
                        (v-lo (if a-lo (sql-apply-affinity v a-lo) v))
                        (lo-v (if lo-a (sql-apply-affinity lo lo-a) lo))
                        (v-hi (if a-hi (sql-apply-affinity v a-hi) v))
                        (hi-v (if hi-a (sql-apply-affinity hi hi-a) hi))
                        (r (sql-and (if iv-p
                                        (%pg-interval-compare-op :ge v-lo lo-v)
                                        (sql-compare-op :ge v-lo lo-v coll))
                                    (if iv-p
                                        (%pg-interval-compare-op :le v-hi hi-v)
                                        (sql-compare-op :le v-hi hi-v coll)))))
                   (if (between-expr-not-p e) (sql-not r) r))))))))
    ((in-expr-p e) (eval-in e ec))
    ((like-expr-p e)
     (let* ((v (eval-expr (like-expr-arg e) ec))
            (p (eval-expr (like-expr-pattern e) ec))
            (r (if (like-expr-glob-p e)
                   (sql-glob v p)
                   (let ((esc (if (like-expr-escape e)
                                  (eval-expr (like-expr-escape e) ec)
                                  nil)))
                     (cond ((like-expr-ilike-p e)
                            (sql-like-ci v p esc))
                           ((and (fboundp 'tier-b-case-sensitive-like-p)
                                 (funcall 'tier-b-case-sensitive-like-p (ectx-db ec)))
                            (sql-like-cs v p esc))
                           (t (sql-like v p esc)))))))
       (cond ((sql-null-p r) +sql-null+)
             ((like-expr-not-p e) (- 1 r))
             (t r))))
    ((is-null-expr-p e)
     (let ((arg (is-null-expr-arg e))
           (notp (is-null-expr-not-p e)))
       (if (and (postgres-dialect-p) (or (%row-like-p arg) (star-expr-p arg)))
           (let ((vals (if (star-expr-p arg)
                           (coerce (%pg-resolve-star-values ec (star-expr-table arg)) 'list)
                           (mapcar (lambda (it) (eval-expr it ec)) (%row-like-items arg)))))
             (if notp
                 (if (every (lambda (v) (not (sql-null-p v))) vals) 1 0)
                 (if (every #'sql-null-p vals) 1 0)))
           (let ((v (eval-expr arg ec)))
             (if (eq (sql-null-p v) (not notp)) 1 0)))))
    ((is-distinct-expr-p e)
     (let ((le (is-distinct-expr-left e))
           (re (is-distinct-expr-right e)))
       (if (or (%row-like-p le) (%row-like-p re)
               (and (postgres-dialect-p)
                    (or (star-expr-p le) (star-expr-p re)))
               (subquery-expr-p le) (subquery-expr-p re))
           (multiple-value-bind (a ak) (eval-row-or-scalar le ec)
             (multiple-value-bind (b bk) (eval-row-or-scalar re ec)
               (let ((same (cond
                             ((and (eq ak :row) (eq bk :row))
                              (sql-rows-null-equal-p a b
                                                     (%row-operand-elems le)
                                                     (%row-operand-elems re)
                                                     (ectx-db ec) ec))
                             ((and (eq ak :scalar) (eq bk :scalar))
                              (sql-null-equal-p a b))
                             (t (%row-value-misused)))))
                 (if (is-distinct-expr-not-p e) (if same 1 0) (if same 0 1)))))
           (let* ((a (eval-expr le ec))
                  (b (eval-expr re ec))
                  (same (sql-null-equal-p a b)))
             (if (is-distinct-expr-not-p e) (if same 1 0) (if same 0 1))))))
    ((and (postgres-dialect-p) (star-expr-p e))
     (%pg-json-format-composite-row (%pg-resolve-star-values ec (star-expr-table e))))
    ((row-expr-p e)
     (if (postgres-dialect-p)
         (%pg-eval-row-constructor (row-expr-items e) ec)
         (%row-value-misused)))
    ((exists-expr-p e)
     (let* ((q (exists-expr-query e))
            (r (multiple-value-bind (ev ehit) (%try-eval-corr-exists q (ectx-db ec) ec)
                 (if ehit
                     ev
                     (let ((rows (nth-value 1 (exec-select q (ectx-db ec)
                                                           (ectx-params ec) ec))))
                       (if rows 1 0))))))
       (if (exists-expr-not-p e) (- 1 r) r)))
    ((quantified-expr-p e) (eval-quantified e ec))
    ((subquery-expr-p e)
     (let ((q (subquery-expr-query e)))
       (multiple-value-bind (cval chit) (%try-eval-corr-scalar-count q (ectx-db ec) ec)
         (if chit
             cval
             (let ((rows (nth-value 1 (exec-select q (ectx-db ec)
                                                   (ectx-params ec) ec))))
               (if rows (aref (first rows) 0) +sql-null+))))))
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

(defun %pg-get-indexdef (db eval-args)
  (let ((oid-v (first eval-args)))
    (if (or (null oid-v) (sql-null-p oid-v))
        +sql-null+
        (let ((target (sql-to-integer oid-v))
              (res "INDEX"))
          (dolist (iname (pg-sorted-index-names db) res)
            (when (= (pg-class-oid "i" iname) target)
              (let* ((idx (gethash iname (asql-db-indexes db)))
                     (tname (asql-index-table idx))
                     (cols-raw (asql-index-columns idx))
                     (cols (if (vectorp cols-raw) (vec-to-list cols-raw) cols-raw)))
                (setq res (format nil "CREATE ~AINDEX ~A ON public.~A USING btree (~{~A~^, ~})"
                                  (if (asql-index-unique idx) "UNIQUE " "")
                                  iname tname cols)))))))))

(defun %pg-array-to-jnode (arr-str arr-ty)
  "Convert a PG array literal string ARR-STR of type ARR-TY into a nested :array jnode."
  (let* ((elem-type (%pg-array-elem-type arr-ty))
         (u (and elem-type (string-upcase (pg-trim-ws elem-type))))
         (body (nth-value 0 (%pg-extract-array-bounds-nd (pg-trim-ws arr-str)))))
    (multiple-value-bind (tree dims)
        (%pg-parse-array-tree body arr-str)
      (when (null dims)
        (return-from %pg-array-to-jnode (make-jnode :kind :array :items nil)))
      (labels ((conv-leaf (el)
                 (cond
                   ((sql-null-p el) (make-jnode :kind :null))
                   ((%pg-bool-type-name-p u)
                    (make-jnode :kind (if (zerop (pg-parse-boolean el)) :false :true)))
                   ((%pg-int-array-type-p u)
                    (make-jnode :kind :int :val (pg-parse-integer el u)))
                   ((%pg-numeric-array-type-p u)
                    (make-jnode :kind :raw-num :val (%pg-format-array-numeric el u)))
                   ((%pg-float-only-array-type-p u)
                    (let ((fv (pg-parse-float el u)))
                      (if (stringp fv)
                          (make-jnode :kind :string :val fv)
                          (make-jnode :kind :raw-num
                                      :val (if (= fv 0.0d0) "0.0" (%pg-format-array-float fv))))))
                   ((member u '("JSON" "JSONB") :test #'string=)
                    (%pg-json-parse-doc el t))
                   (t (make-jnode :kind :string :val el))))
               (conv-node (node depth-rem)
                 (if (= depth-rem 0)
                     (conv-leaf node)
                     (make-jnode :kind :array
                                 :items (mapcar (lambda (ch) (conv-node ch (1- depth-rem)))
                                                node)))))
        (conv-node tree (length dims))))))

(defun %pg-row-to-jnode (row-e ec)
  "Convert a ROW-EXPR or PostgreSQL `ROW(...)' constructor to a :object jnode."
  (let ((rev-pairs nil)
        (idx 1))
    (dolist (it (%row-like-items row-e))
      (push (cons (format nil "f~D" idx) (%pg-jsonb-expr->jnode it ec)) rev-pairs)
      (incf idx))
    (make-jnode :kind :object :items (%pg-jsonb-dedup-sort-items rev-pairs))))

(defun %pg-row-to-json-text (row-e pretty-p ec)
  "Render a ROW-EXPR or PostgreSQL `ROW(...)' constructor as JSON object text."
  (let ((items (%row-like-items row-e)))
    (if (null items)
        "{}"
        (with-output-to-string (out)
          (write-char #\{ out)
          (let ((idx 1))
            (dolist (it items)
              (when (> idx 1)
                (write-char #\, out)
                (when pretty-p
                  (write-char #\Newline out)
                  (write-char #\Space out)))
              (%json-write-string (format nil "f~D" idx) out)
              (write-char #\: out)
              (write-string (%pg-json-build-elem->text it ec) out)
              (incf idx)))
          (write-char #\} out)))))

(defun %pg-jsonb-expr->jnode (expr ec)
  "Evaluate EXPR in EC and convert to a JSONB jnode using PG AST type information."
  (when (%row-like-p expr)
    (return-from %pg-jsonb-expr->jnode (%pg-row-to-jnode expr ec)))
  (let ((v (eval-expr expr ec)))
    (cond
      ((sql-null-p v) (make-jnode :kind :null))
      ((%pg-bool-ast-p expr ec)
       (let ((bv (%pg-coerce-bool-val v expr ec)))
         (make-jnode :kind (if (sql-truthy-p bv) :true :false))))
      ((member (%pg-json-ast-kind expr ec) '(:json :jsonb))
       (%pg-json-parse-doc (sql-to-text v) t))
      ((%pg-array-ast-p expr ec)
       (%pg-array-to-jnode (sql-to-text v) (%pg-array-declared-type expr ec)))
      ((%pg-timestamp-ast-p expr ec)
       (make-jnode :kind :string :val (%pg-format-timestamp-iso (sql-to-text v))))
      ((integerp v) (make-jnode :kind :int :val v))
      ((floatp v)
       (if (finite-double-p v)
           (make-jnode :kind :raw-num
                       :val (if (= v 0.0d0) "0.0" (format-sql-float v)))
           (error 'sql-runtime-error :code "22P02"
                  :message "cannot convert non-finite float to jsonb")))
      ((sql-blob-p v)
       (make-jnode :kind :string
                   :val (concatenate 'string "\\x" (bytes-to-hex v))))
      ((stringp v) (make-jnode :kind :string :val v))
      (t (make-jnode :kind :string :val (sql-to-text v))))))

(defun %pg-timestamp-type-name-p (ty)
  "True when PG type string TY denotes TIMESTAMP or TIMESTAMPTZ (with optional precision)."
  (when (stringp ty)
    (let* ((u (string-upcase (pg-trim-ws ty)))
           (lp (position #\( u))
           (rp (and lp (position #\) u :start lp)))
           (base (if (and lp rp)
                     (pg-trim-ws
                      (concatenate 'string
                                   (subseq u 0 lp)
                                   (subseq u (1+ rp))))
                     u)))
      (member base '("TIMESTAMP" "TIMESTAMP WITHOUT TIME ZONE"
                     "TIMESTAMPTZ" "TIMESTAMP WITH TIME ZONE")
              :test #'string=))))

(defun %pg-timestamp-ast-p (e ec)
  "True when AST expression E is provably a PostgreSQL TIMESTAMP or TIMESTAMPTZ."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (%pg-timestamp-type-name-p (cast-expr-type e)))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e))))
       (cond
         ((member fn '("now" "current_timestamp" "clock_timestamp"
                       "statement_timestamp" "transaction_timestamp")
                  :test #'string=)
          t)
         ((member fn '("coalesce" "nullif" "ifnull") :test #'string=)
          (some (lambda (a) (%pg-timestamp-ast-p a ec)) (func-expr-args e)))
         (t nil))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (and ok ci (%pg-timestamp-type-name-p (colinfo-type ci)))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (and (< ci (length tcols))
                    (%pg-timestamp-type-name-p (colinfo-type (aref tcols ci))))))))))
    (t nil)))

(defun %pg-format-timestamp-iso (s)
  "Format PG timestamp/timestamptz string S as ISO-8601 for JSON (`T' separator and `:00' tz minutes)."
  (let* ((sp (position #\Space s))
         (iso (if (and sp (> sp 0) (< (1+ sp) (length s))
                       (digit-char-p (char s (1- sp)))
                       (digit-char-p (char s (1+ sp))))
                  (let ((copy (copy-seq s)))
                    (setf (char copy sp) #\T)
                    copy)
                  s))
         (n (length iso)))
    (if (and (>= n 14)
             (position #\T iso)
             (let ((sign (char iso (- n 3))))
               (or (char= sign #\+) (char= sign #\-)))
             (digit-char-p (char iso (- n 2)))
             (digit-char-p (char iso (- n 1)))
             (digit-char-p (char iso (- n 4))))
        (concatenate 'string iso ":00")
        iso)))

(defun %pg-compact-jnode-render (node)
  "Render JNODE compactly (no spaces after `,' or `:') matching PG array_to_json/to_json."
  (with-output-to-string (out)
    (labels ((emit (nd)
               (case (jnode-kind nd)
                 (:null (write-string "null" out))
                 (:true (write-string "true" out))
                 (:false (write-string "false" out))
                 (:raw-num (write-string (jnode-val nd) out))
                 (:int (format out "~D" (jnode-val nd)))
                 (:real (write-string (format-sql-float (jnode-val nd)) out))
                 (:string (%json-write-string (jnode-val nd) out))
                 (:array
                  (write-char #\[ out)
                  (let ((firstp t))
                    (dolist (it (jnode-items nd))
                      (if firstp (setq firstp nil) (write-char #\, out))
                      (emit it)))
                  (write-char #\] out))
                 (:object
                  (write-char #\{ out)
                  (let ((firstp t))
                    (dolist (kv (jnode-items nd))
                      (if firstp (setq firstp nil) (write-char #\, out))
                      (%json-write-string (car kv) out)
                      (write-char #\: out)
                      (emit (cdr kv))))
                  (write-char #\} out)))))
      (emit node))))

(defun %pg-json-build-elem->text (expr ec)
  "Evaluate EXPR in EC and render as a JSON fragment string for json_build_*."
  (when (%row-like-p expr)
    (return-from %pg-json-build-elem->text (%pg-row-to-json-text expr nil ec)))
  (let ((v (eval-expr expr ec)))
    (cond
      ((sql-null-p v) "null")
      ((%pg-bool-ast-p expr ec)
       (let ((bv (%pg-coerce-bool-val v expr ec)))
         (if (sql-truthy-p bv) "true" "false")))
      ((eq (%pg-json-ast-kind expr ec) :json)
       (let ((s (sql-to-text v)))
         (%pg-json-parse-doc s nil)
         s))
      ((eq (%pg-json-ast-kind expr ec) :jsonb)
       (%pg-op-jsonb-render (%pg-json-parse-doc (sql-to-text v) t)))
      ((%pg-array-ast-p expr ec)
       (%pg-compact-jnode-render
        (%pg-array-to-jnode (sql-to-text v) (%pg-array-declared-type expr ec))))
      ((%pg-timestamp-ast-p expr ec)
       (with-output-to-string (out)
         (%json-write-string (%pg-format-timestamp-iso (sql-to-text v)) out)))
      ((integerp v) (write-to-string v))
      ((floatp v)
       (if (finite-double-p v)
           (format-sql-float v)
           (with-output-to-string (out)
             (%json-write-string
              (cond ((/= v v) "NaN")
                    ((> v 0.0d0) "Infinity")
                    (t "-Infinity"))
              out))))
      ((sql-blob-p v)
       (with-output-to-string (out)
         (%json-write-string (concatenate 'string "\\x" (bytes-to-hex v)) out)))
      ((stringp v)
       (with-output-to-string (out)
         (%json-write-string v out)))
      (t
       (with-output-to-string (out)
         (%json-write-string (sql-to-text v) out))))))

(defun %pg-eval-json-build-array (arg-exprs ec)
  (with-output-to-string (out)
    (write-char #\[ out)
    (let ((firstp t))
      (dolist (a arg-exprs)
        (if firstp (setq firstp nil) (write-string ", " out))
        (write-string (%pg-json-build-elem->text a ec) out)))
    (write-char #\] out)))

(defun %pg-eval-json-build-object (arg-exprs ec)
  (when (oddp (length arg-exprs))
    (error 'sql-runtime-error :code "22023"
           :message "argument list must have even number of elements"))
  (let ((pairs nil)
        (cur arg-exprs))
    (loop while cur do
      (let ((ke (first cur))
            (ve (second cur)))
        (when (or (%pg-array-ast-p ke ec)
                  (member (%pg-json-ast-kind ke ec) '(:json :jsonb))
                  (%row-like-p ke))
          (error 'sql-runtime-error :code "22023"
                 :message "key value must be scalar, not array, composite, or json"))
        (let ((kv (eval-expr ke ec))
              (vf (%pg-json-build-elem->text ve ec)))
          (when (sql-null-p kv)
            (error 'sql-runtime-error :code "22004"
                   :message "null value not allowed for object key"))
          (let ((key-str (if (%pg-bool-ast-p ke ec)
                             (if (sql-truthy-p (%pg-coerce-bool-val kv ke ec)) "true" "false")
                             (sql-to-text kv))))
            (push (cons key-str vf) pairs))))
      (setq cur (cddr cur)))
    (with-output-to-string (out)
      (write-char #\{ out)
      (let ((firstp t))
        (dolist (kv (nreverse pairs))
          (if firstp (setq firstp nil) (write-string ", " out))
          (%json-write-string (car kv) out)
          (write-string " : " out)
          (write-string (cdr kv) out)))
      (write-char #\} out))))

(defun %pg-eval-jsonb-build-array (arg-exprs ec)
  (%pg-op-jsonb-render
   (make-jnode :kind :array
               :items (mapcar (lambda (a) (%pg-jsonb-expr->jnode a ec)) arg-exprs))))

(defun %pg-eval-jsonb-build-object (arg-exprs ec)
  (when (oddp (length arg-exprs))
    (error 'sql-runtime-error :code "22023"
           :message "argument list must have even number of elements"))
  (let ((rev-pairs nil)
        (cur arg-exprs)
        (arg-idx 1))
    (loop while cur do
      (let ((ke (first cur))
            (ve (second cur)))
        (when (or (%pg-array-ast-p ke ec)
                  (member (%pg-json-ast-kind ke ec) '(:json :jsonb))
                  (%row-like-p ke))
          (error 'sql-runtime-error :code "22023"
                 :message "key value must be scalar, not array, composite, or json"))
        (let ((kv (eval-expr ke ec))
              (vv (%pg-jsonb-expr->jnode ve ec)))
          (when (sql-null-p kv)
            (error 'sql-runtime-error :code "22023"
                   :message (format nil "argument ~D: key must not be null" arg-idx)))
          (let ((key-str (if (%pg-bool-ast-p ke ec)
                             (if (sql-truthy-p (%pg-coerce-bool-val kv ke ec)) "true" "false")
                             (sql-to-text kv))))
            (push (cons key-str vv) rev-pairs))))
      (incf arg-idx 2)
      (setq cur (cddr cur)))
    (%pg-op-jsonb-render
     (make-jnode :kind :object
                 :items (%pg-jsonb-dedup-sort-items rev-pairs)))))

(defun %pg-int8-type-name-p (ty)
  (and (stringp ty)
       (member (string-upcase (pg-trim-ws ty))
               '("BIGINT" "INT8" "BIGSERIAL")
               :test #'string=)))

(defun %pg-int8-expr-p (e ec &optional val)
  "True when PG expression E should use 64-bit integer width for to_hex/to_bin/to_oct."
  (cond
    ((and (integerp val) (or (< val -2147483648) (> val 2147483647))) t)
    ((null e) nil)
    ((lit-expr-p e)
     (let ((lv (lit-expr-value e)))
       (and (integerp lv) (or (< lv -2147483648) (> lv 2147483647)))))
    ((cast-expr-p e)
     (%pg-int8-type-name-p (cast-expr-type e)))
    ((unary-expr-p e)
     (and (member (unary-expr-op e) '(:neg :pos :plus :abs :bitnot))
          (if (and (eq (unary-expr-op e) :neg)
                   (lit-expr-p (unary-expr-arg e))
                   (eql (lit-expr-value (unary-expr-arg e)) 2147483648))
              nil
              (%pg-int8-expr-p (unary-expr-arg e) ec))))
    ((binary-expr-p e)
     (and (member (binary-expr-op e) '(:add :sub :mul :div :mod :lshift :rshift))
          (or (%pg-int8-expr-p (binary-expr-left e) ec)
              (%pg-int8-expr-p (binary-expr-right e) ec))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (and ok ci (%pg-int8-type-name-p (colinfo-type ci)))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (and (< ci (length tcols))
                    (%pg-int8-type-name-p (colinfo-type (aref tcols ci))))))))))
    ((case-expr-p e)
     (or (some (lambda (w) (%pg-int8-expr-p (cdr w) ec)) (case-expr-whens e))
         (and (case-expr-else e) (%pg-int8-expr-p (case-expr-else e) ec))))
    ((case-node-p e)
     (let ((has-op (not (null (case-node-operand e)))))
       (or (some (lambda (w) (%pg-int8-expr-p (if has-op (second w) (cdr w)) ec))
                 (case-node-whens e))
           (and (case-node-else e) (%pg-int8-expr-p (case-node-else e) ec)))))
    ((subquery-expr-p e)
     (let ((fe (%pg-subquery-first-expr (subquery-expr-query e))))
       (and fe (%pg-int8-expr-p fe ec))))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e))))
       (cond
         ((member fn '("coalesce" "ifnull" "nullif" "greatest" "least") :test #'string=)
          (some (lambda (a) (%pg-int8-expr-p a ec)) (func-expr-args e)))
         ((string= fn "iif")
          (or (%pg-int8-expr-p (second (func-expr-args e)) ec)
              (%pg-int8-expr-p (third (func-expr-args e)) ec)))
         (t nil))))
    (t nil)))

(defun %pg-eval-to-base (name radix arg-exprs ec)
  (unless (= (length arg-exprs) 1)
    (wrong-arg-count name))
  (let* ((ae (first arg-exprs))
         (v (eval-expr ae ec)))
    (when (sql-null-p v)
      (return-from %pg-eval-to-base +sql-null+))
    (unless (integerp v)
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function ~A expects an integer argument" name)))
    (let ((u (cond
               ((>= v 0) v)
               ((%pg-int8-expr-p ae ec v) (logand v #xFFFFFFFFFFFFFFFF))
               (t (logand v #xFFFFFFFF)))))
      (string-downcase (format nil "~VR" radix u)))))

(defun %pg-vector-type-name-p (ty)
  (and (stringp ty)
       (member (string-upcase (pg-trim-ws ty)) '("INT2VECTOR" "OIDVECTOR") :test #'string=)))

(defun %pg-cast-vector (inner v ty ec)
  "Handle PostgreSQL CAST(x AS int2vector | oidvector)."
  (let* ((u (string-upcase (pg-trim-ws ty)))
         (int2-p (string= u "INT2VECTOR"))
         (tname (if int2-p "int2vector" "oidvector"))
         (array-lit-p (and (func-expr-p inner)
                           (string-equal (func-expr-name inner) "__asql_pg_array_lit")))
         (empty-arr-p (and array-lit-p (null (func-expr-args inner))))
         (arr-ty (unless array-lit-p (%pg-array-declared-type inner ec))))
    (when arr-ty
      (error 'sql-runtime-error :code "42846"
             :message (format nil "cannot cast type ~A to ~A" (string-downcase arr-ty) tname)))
    (when (or empty-arr-p array-lit-p arr-ty)
      (when (sql-null-p v)
        (return-from %pg-cast-vector +sql-null+))
      (multiple-value-bind (tree dims)
          (%pg-array-parse-with-bounds v)
        (when (or (null dims) (/= (length dims) 1))
          (error 'sql-runtime-error :code "42804"
                 :message (format nil "array is not a valid ~A" tname)))
        (let ((out nil))
          (dolist (el tree)
            (when (sql-null-p el)
              (error 'sql-runtime-error :code "42804"
                     :message (format nil "array is not a valid ~A" tname)))
            (let ((n (pg-parse-integer el (if int2-p "smallint" "bigint"))))
              (if int2-p
                  (push (write-to-string (pg-int-cast-result n "INT2")) out)
                  (progn
                    (when (or (< n -2147483648) (> n 4294967295))
                      (error 'sql-runtime-error :code "22003"
                             :message "OID out of range"))
                    (push (write-to-string (logand n #xFFFFFFFF)) out)))))
          (return-from %pg-cast-vector
            (with-output-to-string (s)
              (let ((firstp t))
                (dolist (tok (nreverse out))
                  (if firstp (setq firstp nil) (write-char #\Space s))
                  (write-string tok s))))))))
    (when (sql-null-p v)
      (return-from %pg-cast-vector +sql-null+))
    (let* ((str (sql-to-text v))
           (n (length str))
           (i 0)
           (out nil))
      (loop
        (loop while (and (< i n) (sql-ws-p (char str i))) do (incf i))
        (when (>= i n) (return))
        (let ((start i))
          (loop while (and (< i n) (not (sql-ws-p (char str i)))) do (incf i))
          (let* ((tok (subseq str start i))
                 (num (pg-parse-integer tok (if int2-p "smallint" "bigint"))))
            (if int2-p
                (push (write-to-string (pg-int-cast-result num "INT2")) out)
                (progn
                  (when (or (< num -2147483648) (> num 4294967295))
                    (error 'sql-runtime-error :code "22003"
                           :message (format nil "value \"~A\" is out of range for type oid" tok)))
                  (push (write-to-string (logand num #xFFFFFFFF)) out))))))
      (with-output-to-string (s)
        (let ((firstp t))
          (dolist (tok (nreverse out))
            (if firstp (setq firstp nil) (write-char #\Space s))
            (write-string tok s)))))))

(defun %pg-eval-array-to-json (arg-exprs ec)
  "Evaluate PG array_to_json(arr [, pretty]) when ARR has declared json[]/jsonb[] element type."
  (let* ((n (length arg-exprs))
         (arr-e (first arg-exprs))
         (arr-v (eval-expr arr-e ec))
         (pretty-v (when (= n 2) (eval-expr (second arg-exprs) ec)))
         (arr-ty (%pg-array-declared-type arr-e ec))
         (elem-ty (and arr-ty (string-upcase (pg-trim-ws (%pg-array-elem-type arr-ty))))))
    (when (or (sql-null-p arr-v) (and (= n 2) (sql-null-p pretty-v)))
      (return-from %pg-eval-array-to-json +sql-null+))
    (let ((pretty-p (when (= n 2)
                      (cond ((integerp pretty-v) (not (zerop pretty-v)))
                            ((floatp pretty-v) (not (= pretty-v 0.0d0)))
                            ((stringp pretty-v) (not (zerop (pg-parse-boolean pretty-v))))
                            (t (error 'sql-runtime-error :code "42883"
                                      :message "array_to_json() expects boolean second argument"))))))
      (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds arr-v)
        (when (null dims)
          (return-from %pg-eval-array-to-json "[]"))
        (let ((jsonb-p (string= elem-ty "JSONB")))
          (labels ((render-leaf (el)
                     (if (sql-null-p el)
                         "null"
                         (let ((node (%pg-json-parse-doc el jsonb-p)))
                           (if jsonb-p
                               (%pg-op-jsonb-render node)
                               (pg-trim-ws el)))))
                   (render-node (node depth-rem top-p)
                     (if (= depth-rem 0)
                         (render-leaf node)
                         (with-output-to-string (out)
                           (write-char #\[ out)
                           (let ((firstp t))
                             (dolist (ch node)
                               (unless firstp
                                 (write-char #\, out)
                                 (when (and top-p pretty-p)
                                   (write-char #\Newline out)
                                   (write-char #\Space out)))
                               (setq firstp nil)
                               (write-string (render-node ch (1- depth-rem) nil) out)))
                           (write-char #\] out)))))
            (render-node tree (length dims) t)))))))

(defun %pg-vector-ast-p (e ec)
  "Return the PG vector type name (INT2VECTOR/OIDVECTOR) if E has vector AST type, else NIL."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (when (%pg-vector-type-name-p (cast-expr-type e))
       (string-upcase (pg-trim-ws (cast-expr-type e)))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (when (and ok ci (%pg-vector-type-name-p (colinfo-type ci)))
         (string-upcase (pg-trim-ws (colinfo-type ci))))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (when (and (< ci (length tcols))
                          (%pg-vector-type-name-p (colinfo-type (aref tcols ci))))
                 (string-upcase (pg-trim-ws (colinfo-type (aref tcols ci)))))))))))
    (t nil)))

(defun %pg-subscriptable-scalar-type-p (ty)
  (member (string-upcase (pg-trim-ws ty))
          '("JSONB" "NAME" "POINT" "LSEG" "BOX" "PATH" "LINE" "POLYGON")
          :test #'string=))

(defun %pg-pretty-type-name (ty)
  (let ((u (string-upcase (pg-trim-ws ty))))
    (cond
      ((string= u "TIMESTAMPTZ") "timestamp with time zone")
      ((string= u "TIMESTAMP") "timestamp without time zone")
      ((or (string= u "INT") (string= u "INT4")) "integer")
      ((string= u "INT2") "smallint")
      ((string= u "INT8") "bigint")
      ((string= u "FLOAT8") "double precision")
      ((string= u "FLOAT4") "real")
      ((string= u "BOOL") "boolean")
      (t (string-downcase u)))))

(defun %pg-non-subscriptable-type-name (e ec)
  "Return PG type name if E is provably a non-subscriptable type, else NIL."
  (when (or (%pg-array-declared-type e ec)
            (%pg-vector-ast-p e ec)
            (eq (%pg-json-ast-kind e ec) :jsonb))
    (return-from %pg-non-subscriptable-type-name nil))
  (cond
    ((cast-expr-p e)
     (let ((ty (cast-expr-type e)))
       (unless (or (%pg-array-type-name-p ty)
                   (%pg-vector-type-name-p ty)
                   (%pg-subscriptable-scalar-type-p ty))
         (%pg-pretty-type-name ty))))
    ((func-expr-p e)
     (let ((fn (string-downcase (func-expr-name e))))
       (cond
         ((member fn '("now" "current_timestamp" "clock_timestamp"
                       "statement_timestamp" "transaction_timestamp")
                  :test #'string=)
          "timestamp with time zone")
         ((member fn '("json" "json_object" "json_build_object" "json_build_array"
                       "to_json" "array_to_json" "row_to_json" "json_strip_nulls"
                       "json_extract_path")
                  :test #'string=)
          "json")
         ((%pg-bool-ast-p e ec) "boolean")
         (t nil))))
    ((lit-expr-p e)
     (let ((v (lit-expr-value e)))
       (cond
         ((lit-expr-bool-p e) "boolean")
         ((integerp v) "integer")
         ((floatp v) "double precision")
         ((sql-blob-p v) "bytea")
         (t nil))))
    ((and ec (col-expr-p e) (ectx-db ec))
     (multiple-value-bind (ci ok)
         (%resolve-colinfo-scoped (ectx-db ec) (col-expr-table e) (col-expr-name e) nil ec)
       (when (and ok ci (colinfo-type ci) (> (length (pg-trim-ws (colinfo-type ci))) 0))
         (let ((ty (pg-trim-ws (colinfo-type ci))))
           (unless (or (%pg-array-type-name-p ty)
                       (%pg-vector-type-name-p ty)
                       (%pg-subscriptable-scalar-type-p ty))
             (%pg-pretty-type-name ty))))))
    ((and ec (colref-node-p e) (ectx-db ec) (ectx-frame ec))
     (let* ((gs (rowframe-groups (ectx-frame ec)))
            (gi (colref-node-gi e))
            (g (if (= gi 0) (car gs) (nth gi gs))))
       (when g
         (let ((tbl (%cvec-owner-table (ectx-db ec) (colgroup-alias g) (colgroup-names g)))
               (ci (colref-node-ci e)))
           (when tbl
             (let ((tcols (asql-table-columns tbl)))
               (when (< ci (length tcols))
                 (let ((ty (pg-trim-ws (colinfo-type (aref tcols ci)))))
                   (when (> (length ty) 0)
                     (unless (or (%pg-array-type-name-p ty)
                                 (%pg-vector-type-name-p ty)
                                 (%pg-subscriptable-scalar-type-p ty))
                       (%pg-pretty-type-name ty)))))))))))
    ((or (unary-expr-p e) (like-expr-p e) (between-expr-p e) (between-node-p e)
         (in-expr-p e) (in-const-node-p e) (exists-expr-p e)
         (quantified-expr-p e) (cmp-node-p e))
     "scalar")
    ((and (binary-expr-p e) (not (eq (binary-expr-op e) :concat)))
     "scalar")
    (t nil)))

(defun %pg-coerce-subscript-int (sv)
  "Coerce non-NULL subscript SV to integer using PG int4 semantics."
  (cond
    ((integerp sv) sv)
    ((floatp sv) (pg-int-cast-result (round sv) "INT4"))
    ((stringp sv) (pg-parse-integer sv "integer"))
    (t (error 'sql-runtime-error :code "22P02"
              :message (format nil "invalid input syntax for type integer: \"~A\"" sv)))))

(defun %pg-eval-array-element (e ec)
  "Evaluate nested PG array_element(base, idx)... subscript chain."
  (let ((subscripts nil)
        (cur e))
    (loop while (and (func-expr-p cur)
                     (string-equal (func-expr-name cur) "array_element")
                     (= (length (func-expr-args cur)) 2))
          do (push (second (func-expr-args cur)) subscripts)
             (setq cur (first (func-expr-args cur))))
    (when (eq (%pg-json-ast-kind cur ec) :jsonb)
      (dolist (s subscripts)
        (when (or (and (lit-expr-p s) (floatp (lit-expr-value s)))
                  (%pg-bool-ast-p s ec))
          (error 'sql-runtime-error :code "42804"
                 :message "cannot subscript type jsonb because key is not integer or text")))
      (let* ((base-val (eval-expr cur ec))
             (sub-vals (mapcar (lambda (s) (eval-expr s ec)) subscripts)))
        (when (or (sql-null-p base-val) (some #'sql-null-p sub-vals))
          (return-from %pg-eval-array-element +sql-null+))
        (unless (stringp base-val)
          (return-from %pg-eval-array-element +sql-null+))
        (let ((node (%pg-json-parse-doc base-val t)))
          (dolist (sv sub-vals)
            (when (floatp sv)
              (error 'sql-runtime-error :code "42804"
                     :message "cannot subscript type jsonb because key is not integer or text"))
            (setq node
                  (cond
                    ((and (integerp sv) (eq (jnode-kind node) :array))
                     (let* ((items (jnode-items node))
                            (len (length items))
                            (idx (if (< sv 0) (+ len sv) sv)))
                       (when (and (>= idx 0) (< idx len))
                         (nth idx items))))
                    ((and (stringp sv) (eq (jnode-kind node) :object))
                     (cdr (assoc sv (jnode-items node) :test #'string=)))
                    (t nil)))
            (unless node
              (return-from %pg-eval-array-element +sql-null+)))
          (return-from %pg-eval-array-element (%pg-op-jsonb-render node)))))
    (let ((non-sub (%pg-non-subscriptable-type-name cur ec)))
      (when non-sub
        (error 'sql-runtime-error :code "42804"
               :message (format nil "cannot subscript type ~A because it does not support subscripting"
                                non-sub))))
    (when (> (length subscripts) 6)
      (error 'sql-runtime-error :code "54000"
             :message (format nil "number of array dimensions (~D) exceeds the maximum allowed (6)"
                              (length subscripts))))
    (let* ((base-val (eval-expr cur ec))
           (sub-vals (mapcar (lambda (s) (eval-expr s ec)) subscripts))
           (any-null nil)
           (sub-ints nil))
      (dolist (sv sub-vals)
        (if (sql-null-p sv)
            (setq any-null t)
            (push (%pg-coerce-subscript-int sv) sub-ints)))
      (setq sub-ints (nreverse sub-ints))
      (when (or (sql-null-p base-val) any-null)
        (return-from %pg-eval-array-element +sql-null+))
      (let ((vec-ty (%pg-vector-ast-p cur ec)))
        (when vec-ty
          (when (> (length sub-ints) 1)
            (return-from %pg-eval-array-element +sql-null+))
          (let* ((str (sql-to-text base-val))
                 (n (length str))
                 (i 0)
                 (toks nil))
            (loop
              (loop while (and (< i n) (sql-ws-p (char str i))) do (incf i))
              (when (>= i n) (return))
              (let ((st i))
                (loop while (and (< i n) (not (sql-ws-p (char str i)))) do (incf i))
                (push (subseq str st i) toks)))
            (setq toks (nreverse toks))
            (let ((idx (first sub-ints)))
              (return-from %pg-eval-array-element
                (if (and (>= idx 0) (< idx (length toks)))
                    (parse-integer (nth idx toks))
                    +sql-null+))))))
      (multiple-value-bind (tree dims has-bounds bounds)
          (%pg-array-parse-with-bounds base-val)
        (when (or (null dims) (/= (length sub-ints) (length dims)))
          (return-from %pg-eval-array-element +sql-null+))
        (let ((node tree))
          (loop for sub-i in sub-ints
                for d in dims
                for dim-idx from 0
                for lb = (if has-bounds (car (nth dim-idx bounds)) 1)
                for off = (- sub-i lb) do
            (when (or (< off 0) (>= off d))
              (return-from %pg-eval-array-element +sql-null+))
            (setq node (nth off node)))
          (when (sql-null-p node)
            (return-from %pg-eval-array-element +sql-null+))
          (let* ((arr-ty (%pg-array-declared-type cur ec))
                 (elem-ty (and arr-ty (%pg-array-elem-type arr-ty))))
            (cond
              ((and elem-ty (%pg-int-array-type-p elem-ty))
               (pg-parse-integer node elem-ty))
              ((and elem-ty (%pg-float-only-array-type-p elem-ty))
               (pg-parse-float node elem-ty))
              (t node))))))))

(defun %pg-eval-array-slice (e ec)
  "Evaluate S96 `__asql_pg_array_slice(base, dim1, ...)' AST with PG 17.12 semantics.
Supports `__asql_pg_slice_range(lo, hi)' (with `:__asql_omitted__' distinct from NULL)
and `__asql_pg_slice_index(idx)' (treated as `[:idx]' when slicing, matching PG)."
  (let* ((args (func-expr-args e))
         (base (first args))
         (dim-exprs (rest args)))
    (when (eq (%pg-json-ast-kind base ec) :jsonb)
      (error 'sql-runtime-error :code "42804"
             :message "jsonb subscripting does not support slices"))
    (let ((non-sub (%pg-non-subscriptable-type-name base ec)))
      (when non-sub
        (error 'sql-runtime-error :code "42804"
               :message (format nil "cannot subscript type ~A because it does not support subscripting"
                                non-sub))))
    (when (> (length dim-exprs) 6)
      (error 'sql-runtime-error :code "54000"
             :message (format nil "number of array dimensions (~D) exceeds the maximum allowed (6)"
                              (length dim-exprs))))
    (labels ((eval-bound (b)
               (if (and (lit-expr-p b) (eq (lit-expr-value b) :__asql_omitted__))
                   (values :omitted nil)
                   (let ((v (eval-expr b ec)))
                     (if (sql-null-p v)
                         (values nil t)
                         (values (%pg-coerce-subscript-int v) nil))))))
      (let ((base-val (eval-expr base ec))
            (any-null nil)
            (dim-specs nil))
        (dolist (d dim-exprs)
          (let ((dname (and (func-expr-p d) (string-downcase (func-expr-name d))))
                (dargs (and (func-expr-p d) (func-expr-args d))))
            (cond
              ((string= dname "__asql_pg_slice_range")
               (multiple-value-bind (lo lo-null) (eval-bound (first dargs))
                 (multiple-value-bind (hi hi-null) (eval-bound (second dargs))
                   (when (or lo-null hi-null) (setq any-null t))
                   (push (cons lo hi) dim-specs))))
              ((string= dname "__asql_pg_slice_index")
               (multiple-value-bind (hi hi-null) (eval-bound (first dargs))
                 (when hi-null (setq any-null t))
                 (push (cons 1 hi) dim-specs)))
              (t (error 'sql-runtime-error :code "42601"
                        :message "invalid array slice AST node")))))
        (setq dim-specs (nreverse dim-specs))
        (when (or (sql-null-p base-val) any-null)
          (return-from %pg-eval-array-slice +sql-null+))
        (let ((vec-ty (%pg-vector-ast-p base ec)))
          (when vec-ty
            (when (> (length dim-specs) 1)
              (return-from %pg-eval-array-slice "{}"))
            (let* ((str (sql-to-text base-val))
                   (n (length str))
                   (i 0)
                   (toks nil))
              (loop
                (loop while (and (< i n) (sql-ws-p (char str i))) do (incf i))
                (when (>= i n) (return))
                (let ((st i))
                  (loop while (and (< i n) (not (sql-ws-p (char str i)))) do (incf i))
                  (push (subseq str st i) toks)))
              (setq toks (nreverse toks))
              (let* ((len (length toks))
                     (spec (first dim-specs))
                     (lo (car spec))
                     (hi (cdr spec))
                     (eff-lo (if (eq lo :omitted) 0 (max lo 0)))
                     (eff-hi (if (eq hi :omitted) (1- len) (min hi (1- len)))))
                (return-from %pg-eval-array-slice
                  (if (or (zerop len) (> eff-lo eff-hi))
                      "{}"
                      (%pg-render-array-tree (subseq toks eff-lo (1+ eff-hi)) 1)))))))
        (multiple-value-bind (tree dims has-bounds bounds)
            (%pg-array-parse-with-bounds base-val)
          (when (or (null dims) (> (length dim-specs) (length dims)))
            (return-from %pg-eval-array-slice "{}"))
          (let ((ndim (length dims))
                (ranges nil))
            (loop for dim-idx from 0 below ndim
                  for d in dims do
              (let* ((lb (if has-bounds (car (nth dim-idx bounds)) 1))
                     (ub (+ lb d -1))
                     (spec (nth dim-idx dim-specs))
                     (lo (if spec (car spec) :omitted))
                     (hi (if spec (cdr spec) :omitted))
                     (eff-lo (if (eq lo :omitted) lb (max lo lb)))
                     (eff-hi (if (eq hi :omitted) ub (min hi ub))))
                (when (> eff-lo eff-hi)
                  (return-from %pg-eval-array-slice "{}"))
                (push (cons (- eff-lo lb) (1+ (- eff-hi lb))) ranges)))
            (setq ranges (nreverse ranges))
            (labels ((slice-tree (node rem-ranges)
                       (if (null rem-ranges)
                           node
                           (let* ((r (first rem-ranges))
                                  (sub (subseq node (car r) (cdr r))))
                             (if (null (rest rem-ranges))
                                 sub
                                 (mapcar (lambda (ch) (slice-tree ch (rest rem-ranges)))
                                         sub))))))
              (%pg-render-array-tree (slice-tree tree ranges) ndim))))))))

;;; ---- Wave 44 S213: PG subscripted UPDATE array assignment helpers ----

(defun %pg-array-null-tree (dims)
  "Build a nested rectangular list tree of +SQL-NULL+ with shape DIMS."
  (if (null dims)
      +sql-null+
      (let ((d (first dims))
            (rest (rest dims)))
        (if (null rest)
            (make-list d :initial-element +sql-null+)
            (loop repeat d collect (%pg-array-null-tree rest))))))

(defun %pg-array-wrap-singleton-tree (val ndim)
  "Wrap scalar VAL in NDIM singleton lists."
  (if (<= ndim 0)
      val
      (list (%pg-array-wrap-singleton-tree val (1- ndim)))))

(defun %pg-array-format-with-bounds (tree dims lbs)
  "Render TREE of shape DIMS and lower bounds LBS with PG [lb:ub]= prefix
only when at least one dimension has lower bound /= 1."
  (let ((body (%pg-render-array-tree tree (length dims))))
    (if (some (lambda (lb) (/= lb 1)) lbs)
        (with-output-to-string (out)
          (loop for lb in lbs
                for d in dims
                do (format out "[~D:~D]" lb (+ lb d -1)))
          (write-char #\= out)
          (write-string body out))
        body)))

(defun %pg-array-check-max-size (dims)
  "Signal SQLSTATE 54000 if product of DIMS exceeds PG 17.12 MaxArraySize (134217727)."
  (let ((total 1))
    (dolist (d dims)
      (when (<= d 0)
        (return-from %pg-array-check-max-size nil))
      (setq total (* total d))
      (when (> total 134217727)
        (error 'sql-runtime-error :code "54000"
               :message "array size exceeds the maximum allowed (134217727)")))))

(defun %pg-array-pad-nd-tree (node dims lbs new-lbs new-dims)
  "Return a fresh ND tree padded with +SQL-NULL+ from (LBS, DIMS) to (NEW-LBS, NEW-DIMS)."
  (if (null dims)
      node
      (let* ((d (first dims))
             (lb (first lbs))
             (nlb (first new-lbs))
             (nd (first new-dims))
             (pre (- lb nlb))
             (post (- (+ nlb nd) (+ lb d)))
             (rest-dims (rest dims))
             (rest-lbs (rest lbs))
             (rest-nlbs (rest new-lbs))
             (rest-ndims (rest new-dims))
             (pre-list (if (null rest-dims)
                           (make-list pre :initial-element +sql-null+)
                           (loop repeat pre collect (%pg-array-null-tree rest-ndims))))
             (mid-list (if (null rest-dims)
                           (copy-list node)
                           (mapcar (lambda (ch)
                                     (%pg-array-pad-nd-tree ch rest-dims rest-lbs
                                                            rest-nlbs rest-ndims))
                                   node)))
             (post-list (if (null rest-dims)
                            (make-list post :initial-element +sql-null+)
                            (loop repeat post collect (%pg-array-null-tree rest-ndims)))))
        (nconc pre-list mid-list post-list))))

(defun %pg-array-set-nd-tree (node offsets new-val)
  "Return a fresh tree with element at 0-based OFFSETS replaced by NEW-VAL."
  (let ((idx (first offsets))
        (rest (rest offsets)))
    (loop for el in node
          for i from 0
          collect (if (= i idx)
                      (if (null rest)
                          new-val
                          (%pg-array-set-nd-tree el rest new-val))
                      el))))

(defun %pg-array-chunk-tree (flat dims)
  "Build an ND tree of shape DIMS from row-major FLAT list (or vector)."
  (if (null dims)
      (first flat)
      (let ((d (first dims))
            (rest (rest dims)))
        (if (null rest)
            (subseq flat 0 d)
            (let ((stride (reduce #'* rest :initial-value 1)))
              (loop for i from 0 below d
                    for off = (* i stride)
                    collect (%pg-array-chunk-tree (subseq flat off (+ off stride)) rest)))))))

(defun %pg-array-sub-set (args)
  "Implement PG 17.12 `__asql_pg_array_sub_set(arr, val, idx1 [, idx2 ...])'.
Updates a 1D or ND PG array literal at 1-based subscript(s), auto-extending
with NULLs when idx > ub or idx < lb. Preserves/emits [lb:ub]= prefix when
any lower bound /= 1."
  (when (< (length args) 3)
    (error 'sql-runtime-error :code "42883"
           :message "function __asql_pg_array_sub_set does not exist for given argument count"))
  (let* ((arr (first args))
         (val (second args))
         (raw-idxs (cddr args))
         (ndim (length raw-idxs)))
    (when (> ndim 6)
      (error 'sql-runtime-error :code "54000"
             :message (format nil "number of array dimensions (~D) exceeds the maximum allowed (6)"
                              ndim)))
    (let ((sub-ints (mapcar (lambda (s)
                              (when (sql-null-p s)
                                (error 'sql-runtime-error :code "22004"
                                       :message "array subscript in assignment must not be null"))
                              (%pg-coerce-subscript-int s))
                            raw-idxs))
          (elem-val (if (sql-null-p val) +sql-null+ val)))
      (multiple-value-bind (tree dims has-bounds bounds)
          (if (sql-null-p arr)
              (values nil nil nil nil)
              (%pg-array-parse-with-bounds arr))
        (cond
          ((null dims)
           (let ((new-dims (make-list ndim :initial-element 1))
                 (new-tree (%pg-array-wrap-singleton-tree elem-val ndim)))
             (%pg-array-format-with-bounds new-tree new-dims sub-ints)))
          ((/= ndim (length dims))
           (error 'sql-runtime-error :code "2202E"
                  :message (format nil "wrong number of array subscripts (~D for ~D-dimensional array)"
                                   ndim (length dims))))
          (t
           (let* ((lbs (loop for dim-idx from 0 below ndim
                             collect (if has-bounds (car (nth dim-idx bounds)) 1)))
                  (ubs (loop for lb in lbs for d in dims collect (+ lb d -1)))
                  (new-lbs (mapcar #'min lbs sub-ints))
                  (new-ubs (mapcar #'max ubs sub-ints))
                  (new-dims (loop for nlb in new-lbs for nub in new-ubs collect (1+ (- nub nlb))))
                  (offsets (mapcar #'- sub-ints new-lbs)))
             (%pg-array-check-max-size new-dims)
             (let* ((padded (%pg-array-pad-nd-tree tree dims lbs new-lbs new-dims))
                    (updated (%pg-array-set-nd-tree padded offsets elem-val)))
               (%pg-array-format-with-bounds updated new-dims new-lbs)))))))))

(defun %pg-array-write-slice-nd (node rel-los slice-dims src-vec src-pos)
  "Return a fresh ND tree where elements in [REL-LOS .. REL-LOS+SLICE-DIMS-1]
are replaced in row-major order from SRC-VEC starting at SRC-POS."
  (let* ((lo (first rel-los))
         (cnt (first slice-dims))
         (hi (+ lo cnt))
         (rest-los (rest rel-los))
         (rest-dims (rest slice-dims))
         (sub-stride (if rest-dims (reduce #'* rest-dims :initial-value 1) 1)))
    (loop for el in node
          for i from 0
          collect (if (and (>= i lo) (< i hi))
                      (let ((off (+ src-pos (* (- i lo) sub-stride))))
                        (if (null rest-dims)
                            (aref src-vec off)
                            (%pg-array-write-slice-nd el rest-los rest-dims src-vec off)))
                      el))))

(defun %pg-array-slice-set (args)
  "Implement PG 17.12 `__asql_pg_array_slice_set(arr, val, lo1, hi1 [, lo2, hi2 ...])'.
Updates single- or multi-dimensional slice (lo or hi may be NULL for omitted
bound), auto-extending with NULLs when out of bounds and raising PG 17.12
SQLSTATEs for missing bounds on NULL/empty target (2202E), inverted bounds
(2202E), source array too small (2202E), dimension mismatch (2202E), and
array size overflow (54000)."
  (let ((nargs (length args)))
    (when (or (< nargs 4) (oddp nargs))
      (error 'sql-runtime-error :code "42883"
             :message "function __asql_pg_array_slice_set does not exist for given argument count"))
    (let* ((arr (first args))
           (val (second args))
           (raw-bounds (cddr args))
           (nspec (/ (length raw-bounds) 2)))
      (when (> nspec 6)
        (error 'sql-runtime-error :code "54000"
               :message (format nil "number of array dimensions (~D) exceeds the maximum allowed (6)"
                                nspec)))
      (when (sql-null-p val)
        (return-from %pg-array-slice-set
          (if (sql-null-p arr) +sql-null+ (sql-to-text arr))))
      (multiple-value-bind (src-tree src-dims)
          (%pg-array-parse-with-bounds val)
        (let* ((src-flat (if src-dims
                             (%pg-flatten-array-tree src-tree (length src-dims))
                             nil))
               (src-len (length src-flat))
               (src-vec (coerce src-flat 'vector)))
          (multiple-value-bind (target-tree target-dims target-has-bounds target-bounds)
              (if (sql-null-p arr)
                  (values nil nil nil nil)
                  (%pg-array-parse-with-bounds arr))
            (labels ((omitted-p (x)
                       (or (sql-null-p x) (eq x :__asql_omitted__))))
              (cond
                ((null target-dims)
                 (let ((eff-los nil)
                       (eff-his nil)
                       (slice-dims nil))
                   (loop for k from 0 below nspec
                         for raw-lo = (nth (* 2 k) raw-bounds)
                         for raw-hi = (nth (1+ (* 2 k)) raw-bounds) do
                     (when (or (omitted-p raw-lo) (omitted-p raw-hi))
                       (error 'sql-runtime-error :code "2202E"
                              :message "array slice subscript must provide both boundaries"))
                     (let ((lo (%pg-coerce-subscript-int raw-lo))
                           (hi (%pg-coerce-subscript-int raw-hi)))
                       (when (< hi lo)
                         (error 'sql-runtime-error :code "2202E"
                                :message "upper bound cannot be less than lower bound"))
                       (push lo eff-los)
                       (push hi eff-his)
                       (push (1+ (- hi lo)) slice-dims)))
                   (setq eff-los (nreverse eff-los)
                         eff-his (nreverse eff-his)
                         slice-dims (nreverse slice-dims))
                   (%pg-array-check-max-size slice-dims)
                   (let ((needed (reduce #'* slice-dims :initial-value 1)))
                     (when (< src-len needed)
                       (error 'sql-runtime-error :code "2202E"
                              :message "source array too small"))
                     (%pg-array-format-with-bounds
                      (%pg-array-chunk-tree (subseq src-flat 0 needed) slice-dims)
                      slice-dims
                      eff-los))))
                ((> nspec (length target-dims))
                 (error 'sql-runtime-error :code "2202E"
                        :message (format nil "wrong number of array subscripts (~D for ~D-dimensional array)"
                                         nspec (length target-dims))))
                (t
                 (let* ((ndim (length target-dims))
                        (lbs (loop for dim-idx from 0 below ndim
                                   collect (if target-has-bounds (car (nth dim-idx target-bounds)) 1)))
                        (ubs (loop for lb in lbs for d in target-dims collect (+ lb d -1)))
                        (eff-los nil)
                        (eff-his nil))
                   (loop for k from 0 below ndim
                         for lb in lbs
                         for ub in ubs do
                     (let* ((has-spec (< k nspec))
                            (raw-lo (when has-spec (nth (* 2 k) raw-bounds)))
                            (raw-hi (when has-spec (nth (1+ (* 2 k)) raw-bounds)))
                            (lo (if (or (not has-spec) (omitted-p raw-lo))
                                    lb
                                    (%pg-coerce-subscript-int raw-lo)))
                            (hi (if (or (not has-spec) (omitted-p raw-hi))
                                    ub
                                    (%pg-coerce-subscript-int raw-hi))))
                       (when (< hi lo)
                         (error 'sql-runtime-error :code "2202E"
                                :message "upper bound cannot be less than lower bound"))
                       (push lo eff-los)
                       (push hi eff-his)))
                   (setq eff-los (nreverse eff-los)
                         eff-his (nreverse eff-his))
                   (let* ((slice-dims (loop for lo in eff-los for hi in eff-his collect (1+ (- hi lo))))
                          (new-lbs (mapcar #'min lbs eff-los))
                          (new-ubs (mapcar #'max ubs eff-his))
                          (new-dims (loop for nlb in new-lbs for nub in new-ubs collect (1+ (- nub nlb))))
                          (rel-los (mapcar #'- eff-los new-lbs))
                          (needed (reduce #'* slice-dims :initial-value 1)))
                     (%pg-array-check-max-size new-dims)
                     (when (< src-len needed)
                       (error 'sql-runtime-error :code "2202E"
                              :message "source array too small"))
                     (let* ((padded (%pg-array-pad-nd-tree target-tree target-dims lbs new-lbs new-dims))
                            (updated (%pg-array-write-slice-nd padded rel-los slice-dims src-vec 0)))
                       (%pg-array-format-with-bounds updated new-dims new-lbs)))))))))))))

(defun %pg-eval-array-sub-set (args ec)
  (when (< (length args) 3)
    (error 'sql-runtime-error :code "42883"
           :message "function __asql_pg_array_sub_set does not exist for given argument count"))
  (let* ((target-ast (first args))
         (target-val (eval-expr target-ast ec))
         (rhs-val (eval-expr (second args) ec))
         (idx-vals (mapcar (lambda (a) (eval-expr a ec)) (cddr args))))
    (if (and (eq (%pg-json-ast-kind target-ast ec) :jsonb)
             (fboundp '%fn-pg-jsonb-sub-set))
        (let ((path-elems
                (loop for iv in idx-vals
                      for pos from 1
                      when (sql-null-p iv)
                        do (error 'sql-runtime-error :code "22004"
                                  :message "jsonb subscript in assignment must not be null")
                      collect (%pg-format-array-elem iv))))
          (%fn-pg-jsonb-sub-set
           (list target-val (%pg-format-array-values path-elems) rhs-val)))
        (%pg-array-sub-set (list* target-val rhs-val idx-vals)))))

(defun %pg-eval-array-slice-set (args ec)
  (%pg-array-slice-set (mapcar (lambda (a) (eval-expr a ec)) args)))

;;; ---- Wave 38 S175: pg_typeof, regexp_matches, tsquery/to_tsquery, ts_headline ----

(defun %pg-strip-type-mod (s)
  "Strip trailing parenthesized type modifier from trimmed type string S."
  (let ((paren (position #\( s)))
    (if paren
        (pg-trim-ws (subseq s 0 paren))
        s)))

(defun %pg-canonical-scalar-type (ty)
  "Map PG type spelling TY to its canonical pg_typeof() display name."
  (let* ((s (pg-trim-ws (or ty "")))
         (s (if (and (>= (length s) 11)
                     (string-equal (subseq s 0 11) "pg_catalog."))
                (subseq s 11)
                s))
         (base (string-downcase (%pg-strip-type-mod s))))
    (cond
      ((member base '("int" "int4" "integer" "serial" "serial4") :test #'string=) "integer")
      ((member base '("int8" "bigint" "bigserial" "serial8") :test #'string=) "bigint")
      ((member base '("int2" "smallint" "smallserial" "serial2") :test #'string=) "smallint")
      ((member base '("float8" "double precision" "float") :test #'string=) "double precision")
      ((member base '("float4" "real") :test #'string=) "real")
      ((member base '("numeric" "decimal") :test #'string=) "numeric")
      ((string= base "text") "text")
      ((member base '("varchar" "character varying") :test #'string=) "character varying")
      ((member base '("char" "bpchar" "character") :test #'string=) "character")
      ((member base '("bool" "boolean") :test #'string=) "boolean")
      ((string= base "bytea") "bytea")
      ((string= base "json") "json")
      ((string= base "jsonb") "jsonb")
      ((string= base "date") "date")
      ((member base '("timestamp" "timestamp without time zone") :test #'string=)
       "timestamp without time zone")
      ((member base '("timestamptz" "timestamp with time zone") :test #'string=)
       "timestamp with time zone")
      ((member base '("time" "time without time zone") :test #'string=)
       "time without time zone")
      ((member base '("timetz" "time with time zone") :test #'string=)
       "time with time zone")
      ((string= base "interval") "interval")
      ((member base '("varbit" "bit varying") :test #'string=) "bit varying")
      ((string= base "bit") "bit")
      ((string= base "oid") "oid")
      ((string= base "uuid") "uuid")
      ((string= base "name") "name")
      ((string= base "int2vector") "int2vector")
      ((string= base "oidvector") "oidvector")
      ((string= base "tsquery") "tsquery")
      ((string= base "tsvector") "tsvector")
      ((string= base "regclass") "regclass")
      ((string= base "regtype") "regtype")
      ((string= base "regproc") "regproc")
      ((string= base "anyarray") "anyarray")
      ((string= base "unknown") "unknown")
      ((> (length base) 0) base)
      (t "unknown"))))

(defun %pg-canonical-type-name (ty)
  "Map PG scalar or array type string TY to canonical pg_typeof() name."
  (when (and (stringp ty) (> (length (pg-trim-ws ty)) 0))
    (let ((s (pg-trim-ws ty)))
      (if (%pg-array-type-name-p s)
          (concatenate 'string
                       (%pg-canonical-scalar-type (%pg-array-elem-type s))
                       "[]")
          (%pg-canonical-scalar-type s)))))

(defun %pg-typeof-from-value (val)
  "Fallback canonical PG type name inferred purely from runtime value VAL."
  (cond
    ((sql-null-p val) "unknown")
    ((integerp val)
     (if (and (>= val -2147483648) (<= val 2147483647))
         "integer"
         "bigint"))
    ((floatp val) "double precision")
    ((sql-blob-p val) "bytea")
    ((stringp val) "text")
    (t "unknown")))

(defun %pg-wb-type-category (canon-ty)
  "Coarse PG type family for 2-arg width_bucket(operand, thresholds) checking."
  (cond
    ((or (null canon-ty) (string= canon-ty "unknown") (string= canon-ty "anyarray")) nil)
    ((member canon-ty '("smallint" "integer" "bigint" "numeric" "real" "double precision" "oid")
             :test #'string=)
     :numeric)
    ((member canon-ty '("text" "character varying" "character" "name")
             :test #'string=)
     :text)
    ((string= canon-ty "boolean") :bool)
    ((member canon-ty '("date" "timestamp without time zone" "timestamp with time zone")
             :test #'string=)
     :datetime)
    ((member canon-ty '("time without time zone" "time with time zone")
             :test #'string=)
     :time)
    ((string= canon-ty "interval") :interval)
    ((string= canon-ty "bytea") :bytea)
    ((member canon-ty '("json" "jsonb") :test #'string=) canon-ty)
    (t canon-ty)))

(defun %pg-wb-typed-scalar-type (e ec)
  "Canonical scalar type name for E when explicitly typed (returns NIL for untyped string/NULL literals)."
  (cond
    ((null e) nil)
    ((lit-expr-p e)
     (let ((v (lit-expr-value e)))
       (cond
         ((or (eq v :null) (stringp v)) nil)
         ((lit-expr-bool-p e) "boolean")
         ((integerp v) (if (and (>= v -2147483648) (<= v 2147483647)) "integer" "bigint"))
         ((floatp v) "double precision")
         (t nil))))
    ((cast-expr-p e)
     (%pg-canonical-type-name (cast-expr-type e)))
    (t
     (let ((inferred (%pg-infer-scalar-type e ec)))
       (when inferred (%pg-canonical-scalar-type inferred))))))

(defun %pg-eval-width-bucket-2 (args ec)
  "Evaluate 2-arg PG width_bucket(operand, thresholds) with AST type compatibility checking."
  (let* ((op-e (first args))
         (arr-e (second args))
         (op-canon (%pg-wb-typed-scalar-type op-e ec))
         (arr-ty (%pg-array-declared-type arr-e ec))
         (elem-raw (and arr-ty (%pg-array-elem-type arr-ty)))
         (elem-canon (and elem-raw (%pg-canonical-scalar-type elem-raw)))
         (op-cat (%pg-wb-type-category op-canon))
         (elem-cat (%pg-wb-type-category elem-canon)))
    (when (and op-cat elem-cat (not (equal op-cat elem-cat)))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function width_bucket(~A, ~A[]) does not exist"
                              op-canon elem-canon)))
    (let ((op (eval-expr op-e ec))
          (thresh (eval-expr arr-e ec)))
      (if (or (sql-null-p op) (sql-null-p thresh))
          +sql-null+
          (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds thresh)
            (cond
              ((null dims) 0)
              ((> (length dims) 1)
               (error 'sql-runtime-error :code "2202E"
                      :message "thresholds must be one-dimensional array"))
              (t
               (let ((count 0))
                 (dolist (el tree count)
                   (when (or (null el) (sql-null-p el))
                     (error 'sql-runtime-error :code "22004"
                            :message "thresholds array must not contain NULLs"))
                   (when (>= (%pg-wb-compare op el) 0)
                     (incf count)))))))))))

(defun %pg-eval-pg-typeof (args ec)
  "Evaluate PostgreSQL pg_typeof(any) returning the canonical type name text."
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function pg_typeof() with ~D arguments does not exist"
                            (length args))))
  (let* ((arg (first args))
         (val (eval-expr arg ec))
         (ty
           (cond
             ((cast-expr-p arg)
              (%pg-canonical-type-name (cast-expr-type arg)))
             ((%pg-array-declared-type arg ec)
              (%pg-canonical-type-name (%pg-array-declared-type arg ec)))
             ((and (func-expr-p arg)
                   (let ((fn (string-downcase (func-expr-name arg))))
                     (cond
                       ((and (string= fn "unnest")
                             (= (length (func-expr-args arg)) 1))
                        (let ((arr-ty (%pg-array-declared-type (first (func-expr-args arg)) ec)))
                          (when arr-ty
                            (%pg-canonical-scalar-type (%pg-array-elem-type arr-ty)))))
                       ((member fn '("tsquery" "to_tsquery" "plainto_tsquery"
                                     "phraseto_tsquery" "websearch_to_tsquery")
                                :test #'string=)
                        "tsquery")
                       ((member fn '("to_tsvector" "json_to_tsvector"
                                     "jsonb_to_tsvector" "strip")
                                :test #'string=)
                        "tsvector")
                       ((string= fn "pg_typeof") "regtype")
                       (t nil)))))
             ((lit-expr-p arg)
              (let ((lv (lit-expr-value arg)))
                (cond
                  ((eq lv :null) "unknown")
                  ((lit-expr-bool-p arg) "boolean")
                  ((integerp lv)
                   (if (and (>= lv -2147483648) (<= lv 2147483647))
                       "integer"
                       "bigint"))
                  ((floatp lv) "double precision")
                  ((stringp lv) "unknown")
                  (t (%pg-typeof-from-value val)))))
             (t
              (let ((inferred (%pg-infer-scalar-type arg ec)))
                (if inferred
                    (%pg-canonical-type-name inferred)
                    (%pg-typeof-from-value val)))))))
    (or ty (%pg-typeof-from-value val))))

(defun %pg-format-rx-matches-array (text ncaps match)
  "Format a single regex match (mstart mend caps) as a PG text[] literal string."
  (let ((ms (first match))
        (me (second match))
        (caps (third match)))
    (if (= ncaps 0)
        (concatenate 'string "{" (%extra-pg-format-array-elem (subseq text ms me)) "}")
        (with-output-to-string (out)
          (write-char #\{ out)
          (loop for idx from 1 to ncaps do
            (when (> idx 1) (write-char #\, out))
            (let ((span (aref caps idx)))
              (if (null span)
                  (write-string "NULL" out)
                  (write-string (%extra-pg-format-array-elem
                                 (subseq text (car span) (cdr span)))
                                out))))
          (write-char #\} out)))))

(defun %pg-eval-regexp-matches (args ec)
  "Evaluate PostgreSQL regexp_matches(text, pattern [, flags]).
Validates flags (22023) and pattern (2201B), returning text[] for the first match
or NULL when no match is found.  (Note: multi-row SRF expansion for flag 'g' and
0-row omission require SELECT-level SRF expansion in select.lisp.)"
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function regexp_matches() with ~D arguments does not exist" n)))
    (let ((eval-args (mapcar (lambda (a) (eval-expr a ec)) args)))
      (when (some #'sql-null-p eval-args)
        (return-from %pg-eval-regexp-matches +sql-null+))
      (let* ((text (sql-to-text (first eval-args)))
             (pat (sql-to-text (second eval-args)))
             (flags-str (if (= n 3) (sql-to-text (third eval-args)) ""))
             (fl (%rx-parse-flags flags-str t "regexp_matches")))
        (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
          (let ((matches (%rx-find-all ast ncaps text 0 fl
                                       (if (rx-flags-global-p fl) nil 1))))
            (if (null matches)
                +sql-null+
                (%pg-format-rx-matches-array text ncaps (first matches)))))))))

(defun %pg-tsq-op-char-p (ch)
  (or (char= ch #\&) (char= ch #\|) (char= ch #\!)))

(defun %pg-tsq-lexeme-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_) (char= ch #\-) (char= ch #\.)))

(defun %pg-tsquery-normalize (raw-text)
  "Validate and normalize a PostgreSQL tsquery string into canonical form."
  (let* ((s (pg-trim-ws (or raw-text "")))
         (len (length s))
         (i 0)
         (tokens nil)
         (depth 0)
         (expect-operand t))
    (when (= len 0)
      (return-from %pg-tsquery-normalize ""))
    (loop while (< i len) do
      (let ((ch (char s i)))
        (cond
          ((or (char= ch #\Space) (char= ch #\Tab) (char= ch #\Newline) (char= ch #\Return))
           (incf i))
          ((char= ch #\()
           (unless expect-operand
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "syntax error in tsquery: \"~A\"" s)))
           (incf depth)
           (push "(" tokens)
           (incf i))
          ((char= ch #\))
           (when (or expect-operand (<= depth 0))
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "syntax error in tsquery: \"~A\"" s)))
           (decf depth)
           (push ")" tokens)
           (incf i))
          ((char= ch #\!)
           (unless expect-operand
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "syntax error in tsquery: \"~A\"" s)))
           (push "!" tokens)
           (incf i))
          ((or (char= ch #\&) (char= ch #\|))
           (when expect-operand
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "syntax error in tsquery: \"~A\"" s)))
           (push (string ch) tokens)
           (setq expect-operand t)
           (incf i))
          ((char= ch #\<)
           (when expect-operand
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "syntax error in tsquery: \"~A\"" s)))
           (let ((close (position #\> s :start (1+ i))))
             (unless close
               (error 'sql-runtime-error :code "42601"
                      :message (format nil "syntax error in tsquery: \"~A\"" s)))
             (push (subseq s i (1+ close)) tokens)
             (setq expect-operand t)
             (setq i (1+ close))))
          ((char= ch #\')
           (unless expect-operand
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "syntax error in tsquery: \"~A\"" s)))
           (incf i)
           (let ((word (with-output-to-string (out)
                         (let ((closed nil))
                           (loop while (< i len) do
                             (let ((c (char s i)))
                               (cond
                                 ((char= c #\')
                                  (if (and (< (1+ i) len) (char= (char s (1+ i)) #\'))
                                      (progn (write-char #\' out) (incf i 2))
                                      (progn (setq closed t) (incf i) (return))))
                                 (t (write-char c out) (incf i)))))
                           (unless closed
                             (error 'sql-runtime-error :code "42601"
                                    :message (format nil "syntax error in tsquery: \"~A\"" s)))))))
             (let ((suffix ""))
               (when (and (< i len) (char= (char s i) #\:))
                 (let ((start-suf i))
                   (incf i)
                   (loop while (and (< i len) (not (or (char= (char s i) #\Space)
                                                       (char= (char s i) #\Tab)
                                                       (char= (char s i) #\Newline)
                                                       (char= (char s i) #\Return)
                                                       (char= (char s i) #\))
                                                       (char= (char s i) #\()
                                                       (char= (char s i) #\<)
                                                       (%pg-tsq-op-char-p (char s i)))))
                         do (incf i))
                   (setq suffix (subseq s start-suf i))))
               (push (concatenate 'string "'" (string-downcase word) "'" suffix) tokens)
               (setq expect-operand nil))))
          ((%pg-tsq-lexeme-char-p ch)
           (unless expect-operand
             (error 'sql-runtime-error :code "42601"
                    :message (format nil "syntax error in tsquery: \"~A\"" s)))
           (let ((start i))
             (loop while (and (< i len) (%pg-tsq-lexeme-char-p (char s i)))
                   do (incf i))
             (let ((word (subseq s start i))
                   (suffix ""))
               (when (and (< i len) (char= (char s i) #\:))
                 (let ((start-suf i))
                   (incf i)
                   (loop while (and (< i len) (not (or (char= (char s i) #\Space)
                                                       (char= (char s i) #\Tab)
                                                       (char= (char s i) #\Newline)
                                                       (char= (char s i) #\Return)
                                                       (char= (char s i) #\))
                                                       (char= (char s i) #\()
                                                       (char= (char s i) #\<)
                                                       (%pg-tsq-op-char-p (char s i)))))
                         do (incf i))
                   (setq suffix (subseq s start-suf i))))
               (push (concatenate 'string "'" (string-downcase word) "'" suffix) tokens)
               (setq expect-operand nil))))
          (t
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "syntax error in tsquery: \"~A\"" s))))))
    (when (or (/= depth 0) expect-operand)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "syntax error in tsquery: \"~A\"" s)))
    (let ((toks (nreverse tokens)))
      (with-output-to-string (out)
        (let ((prev nil))
          (dolist (tok toks)
            (when (and prev
                       (not (string= prev "!")))
              (write-char #\Space out))
            (write-string tok out)
            (setq prev tok)))))))

(defun %pg-eval-tsquery (args ec)
  "Evaluate PostgreSQL tsquery(text)."
  (unless (= (length args) 1)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function tsquery() with ~D arguments does not exist" (length args))))
  (let ((v (eval-expr (first args) ec)))
    (if (sql-null-p v)
        +sql-null+
        (%pg-tsquery-normalize (sql-to-text v)))))

(defun %pg-eval-to-tsquery (args ec)
  "Evaluate PostgreSQL to_tsquery([regconfig,] text)."
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function to_tsquery() with ~D arguments does not exist" n)))
    (let ((eval-args (mapcar (lambda (a) (eval-expr a ec)) args)))
      (if (some #'sql-null-p eval-args)
          +sql-null+
          (%pg-tsquery-normalize (sql-to-text (if (= n 2) (second eval-args) (first eval-args))))))))

(defun %pg-tsquery-positive-terms (tsq-str)
  "Extract lowercased positive lexemes from a normalized tsquery string."
  (let ((len (length tsq-str))
        (i 0)
        (neg nil)
        (terms nil))
    (loop while (< i len) do
      (let ((ch (char tsq-str i)))
        (cond
          ((char= ch #\!)
           (setq neg (not neg))
           (incf i))
          ((or (char= ch #\&) (char= ch #\|))
           (setq neg nil)
           (incf i))
          ((char= ch #\')
           (incf i)
           (let ((w (with-output-to-string (out)
                      (loop while (< i len) do
                        (let ((c (char tsq-str i)))
                          (if (char= c #\')
                              (if (and (< (1+ i) len) (char= (char tsq-str (1+ i)) #\'))
                                  (progn (write-char #\' out) (incf i 2))
                                  (progn (incf i) (return)))
                              (progn (write-char c out) (incf i))))))))
             (when (and (not neg) (> (length w) 0))
               (pushnew (string-downcase w) terms :test #'string=))
             (setq neg nil)))
          (t (incf i)))))
    (nreverse terms)))

(defun %pg-ts-headline-parse-options (opts-str)
  "Parse StartSel / StopSel options from a ts_headline options string."
  (let ((start-sel "<b>")
        (stop-sel "</b>"))
    (when (and (stringp opts-str) (> (length opts-str) 0))
      (let ((start 0)
            (len (length opts-str)))
        (loop while (<= start len) do
          (let* ((comma (position #\, opts-str :start start))
                 (seg (pg-trim-ws (subseq opts-str start (or comma len))))
                 (eq-pos (position #\= seg)))
            (when eq-pos
              (let ((k (string-downcase (pg-trim-ws (subseq seg 0 eq-pos))))
                    (v (pg-trim-ws (subseq seg (1+ eq-pos)))))
                (cond
                  ((string= k "startsel") (setq start-sel v))
                  ((string= k "stopsel") (setq stop-sel v)))))
            (if comma
                (setq start (1+ comma))
                (return))))))
    (values start-sel stop-sel)))

(defun %pg-ts-headline-highlight-text (text terms start-sel stop-sel)
  "Highlight word-boundary matches of TERMS in TEXT with START-SEL and STOP-SEL."
  (if (or (null terms) (= (length text) 0))
      text
      (let ((len (length text))
            (i 0))
        (with-output-to-string (out)
          (loop while (< i len) do
            (let ((ch (char text i)))
              (if (or (alphanumericp ch) (char= ch #\_))
                  (let ((wstart i))
                    (loop while (and (< i len)
                                     (let ((c (char text i)))
                                       (or (alphanumericp c) (char= c #\_))))
                          do (incf i))
                    (let* ((word (subseq text wstart i))
                           (lc (string-downcase word)))
                      (if (member lc terms :test #'string=)
                          (progn
                            (write-string start-sel out)
                            (write-string word out)
                            (write-string stop-sel out))
                          (write-string word out))))
                  (progn
                    (write-char ch out)
                    (incf i)))))))))

(defun %pg-json-compact-write-node (node out)
  "Write a jnode using PostgreSQL json (compact, no extra spaces) formatting."
  (let ((k (jnode-kind node)))
    (case k
      (:null (write-string "null" out))
      (:true (write-string "true" out))
      (:false (write-string "false" out))
      (:string (%json-write-string (jnode-val node) out))
      (:raw-num (write-string (jnode-val node) out))
      (:array
       (write-char #\[ out)
       (let ((firstp t))
         (dolist (el (jnode-items node))
           (if firstp (setq firstp nil) (write-char #\, out))
           (%pg-json-compact-write-node el out)))
       (write-char #\] out))
      (:object
       (write-char #\{ out)
       (let ((firstp t))
         (dolist (kv (jnode-items node))
           (if firstp (setq firstp nil) (write-char #\, out))
           (%json-write-string (car kv) out)
           (write-char #\: out)
           (%pg-json-compact-write-node (cdr kv) out)))
       (write-char #\} out)))))

(defun %pg-ts-headline-walk-jnode (node terms start-sel stop-sel)
  "Return a new jnode with matching terms highlighted in all JSON string values."
  (case (jnode-kind node)
    (:string
     (make-jnode :kind :string
                 :val (%pg-ts-headline-highlight-text (jnode-val node) terms start-sel stop-sel)))
    (:array
     (make-jnode :kind :array
                 :items (mapcar (lambda (el)
                                  (%pg-ts-headline-walk-jnode el terms start-sel stop-sel))
                                (jnode-items node))))
    (:object
     (make-jnode :kind :object
                 :items (mapcar (lambda (kv)
                                  (cons (car kv)
                                        (%pg-ts-headline-walk-jnode (cdr kv) terms start-sel stop-sel)))
                                (jnode-items node))))
    (t node)))

(defun %pg-ts-headline-doc-kind (doc-ast ec)
  "Return :json, :jsonb, or :text for ts_headline document argument."
  (let ((ty (or (and (cast-expr-p doc-ast) (cast-expr-type doc-ast))
                (%pg-infer-scalar-type doc-ast ec))))
    (when (stringp ty)
      (let ((lc (string-downcase (pg-trim-ws ty))))
        (cond
          ((string= lc "jsonb") (return-from %pg-ts-headline-doc-kind :jsonb))
          ((string= lc "json") (return-from %pg-ts-headline-doc-kind :json)))))
    :text))

(defun %pg-eval-ts-headline (args ec)
  "Evaluate PostgreSQL ts_headline([config,] document, query [, options])."
  (let ((n (length args)))
    (unless (<= 2 n 4)
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function ts_headline() with ~D arguments does not exist" n)))
    (let* ((doc-idx 0)
           (qry-idx 1)
           (opt-idx nil))
      (cond
        ((= n 2)
         (setq doc-idx 0 qry-idx 1 opt-idx nil))
        ((= n 4)
         (setq doc-idx 1 qry-idx 2 opt-idx 3))
        (t
         ;; 3 args: either (config, doc, query) or (doc, query, options)
         (let ((a1-kind (%pg-ts-headline-doc-kind (second args) ec)))
           (if (or (eq a1-kind :json) (eq a1-kind :jsonb)
                   (and (func-expr-p (third args))
                        (member (string-downcase (func-expr-name (third args)))
                                '("tsquery" "to_tsquery" "plainto_tsquery"
                                  "phraseto_tsquery" "websearch_to_tsquery")
                                :test #'string=)))
               (setq doc-idx 1 qry-idx 2 opt-idx nil)
               (setq doc-idx 0 qry-idx 1 opt-idx 2)))))
      (let* ((doc-ast (nth doc-idx args))
             (doc-kind (%pg-ts-headline-doc-kind doc-ast ec))
             (eval-args (mapcar (lambda (a) (eval-expr a ec)) args)))
        (when (some #'sql-null-p eval-args)
          (return-from %pg-eval-ts-headline +sql-null+))
        (let* ((doc-str (sql-to-text (nth doc-idx eval-args)))
               (qry-str (sql-to-text (nth qry-idx eval-args)))
               (opts-str (when opt-idx (sql-to-text (nth opt-idx eval-args))))
               (terms (%pg-tsquery-positive-terms qry-str)))
          (multiple-value-bind (start-sel stop-sel)
              (%pg-ts-headline-parse-options opts-str)
            (cond
              ((eq doc-kind :jsonb)
               (let* ((node (%pg-json-parse-doc doc-str t))
                      (hl (%pg-ts-headline-walk-jnode node terms start-sel stop-sel)))
                 (%pg-op-jsonb-render hl)))
              ((eq doc-kind :json)
               (let* ((node (%pg-json-parse-doc doc-str nil))
                      (hl (%pg-ts-headline-walk-jnode node terms start-sel stop-sel)))
                 (with-output-to-string (out)
                   (%pg-json-compact-write-node hl out))))
              (t
               (%pg-ts-headline-highlight-text doc-str terms start-sel stop-sel)))))))))

;;; ---- Wave 39 S186: jsonb_populate_record_valid, scalar json_populate_record*, pg_get_viewdef ----

(defun %pg-make-catalog-type-resolver (db)
  "Return a type resolver closure for DB covering PG composite types and domains."
  (when (and db
             (or (fboundp 'resolve-composite-type-fields)
                 (fboundp 'resolve-domain-type)))
    (lambda (ty)
      (or (and (fboundp 'resolve-composite-type-fields)
               (funcall 'resolve-composite-type-fields db ty))
          (and (fboundp 'resolve-domain-type)
               (funcall 'resolve-domain-type db ty))))))

(defun %pg-anon-record-cast-p (base-arg)
  "True when BASE-ARG is a cast to anonymous PostgreSQL RECORD type."
  (and (cast-expr-p base-arg)
       (stringp (cast-expr-type base-arg))
       (string-equal (string-trim '(#\Space #\Tab #\Newline #\Return #\")
                                  (cast-expr-type base-arg))
                     "record")))

(defun %pg-resolve-populate-record-type (db type-name)
  "Resolve TYPE-NAME to (values col-specs domain-check-fn), unwrapping PG
domains over composite types."
  (let ((check-fn nil)
        (eff-type type-name))
    (when (and db (fboundp 'resolve-domain-type))
      (let ((dom (funcall 'resolve-domain-type db type-name)))
        (when (and (consp dom) (eq (first dom) :domain))
          (setq eff-type (second dom)
                check-fn (third dom)))))
    (if (fboundp '%tvf-resolve-table-cols)
        (values (funcall '%tvf-resolve-table-cols db eff-type) check-fn)
        (error 'sql-runtime-error :code "42704"
               :message (format nil "type \"~A\" does not exist" type-name)))))

(defun %pg-eval-populate-base-row-safe (base-arg ec)
  "Evaluate BASE-ARG to a base row vector or NIL when SQL NULL."
  (cond
    ((cast-expr-p base-arg)
     (let ((inner (cast-expr-arg base-arg)))
       (cond
         ((or (row-expr-p inner)
              (and (func-expr-p inner)
                   (stringp (func-expr-name inner))
                   (string-equal (func-expr-name inner) "row")))
          (let ((items (if (func-expr-p inner)
                           (func-expr-args inner)
                           (%row-like-items inner))))
            (map 'vector (lambda (a) (eval-expr a ec)) items)))
         ((fboundp '%tvf-eval-populate-base-row)
          (funcall '%tvf-eval-populate-base-row base-arg ec))
         (t
          (let ((v (eval-expr base-arg ec)))
            (unless (sql-null-p v) v))))))
    ((or (row-expr-p base-arg)
         (and (func-expr-p base-arg)
              (stringp (func-expr-name base-arg))
              (string-equal (func-expr-name base-arg) "row")))
     (let ((items (if (func-expr-p base-arg)
                      (func-expr-args base-arg)
                      (%row-like-items base-arg))))
       (map 'vector (lambda (a) (eval-expr a ec)) items)))
    (t
     (let ((v (eval-expr base-arg ec)))
       (cond
         ((sql-null-p v) nil)
         ((and (vectorp v) (not (stringp v)) (not (sql-blob-p v))) v)
         ((and (stringp v)
               (let ((tr (pg-trim-ws v)))
                 (and (>= (length tr) 2)
                      (char= (char tr 0) #\()
                      (char= (char tr (1- (length tr))) #\))))
               (fboundp '%pg-json-parse-composite-literal))
          (let ((items (funcall '%pg-json-parse-composite-literal v)))
            (map 'vector (lambda (el) (if (null el) +sql-null+ el)) items)))
         (t nil))))))

(defun %pg-anon-row-col-specs (base-row)
  "Build anonymous (\"f1\" . \"text\") ... col-specs matching BASE-ROW length."
  (let ((n (length base-row))
        (out nil))
    (dotimes (i n (nreverse out))
      (push (cons (format nil "f~D" (1+ i)) "text") out))))

(defun %pg-eval-jsonb-populate-record-valid (args ec)
  "Evaluate PG jsonb_populate_record_valid(base, doc) with resolved composite
type and domain validation."
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message "function jsonb_populate_record_valid does not exist for given argument count"))
  (let* ((base-arg (first args))
         (doc (eval-expr (second args) ec))
         (db (ectx-db ec))
         (resolver (%pg-make-catalog-type-resolver db)))
    (when (sql-null-p doc)
      (return-from %pg-eval-jsonb-populate-record-valid +sql-null+))
    (if (and (cast-expr-p base-arg) (not (%pg-anon-record-cast-p base-arg)))
        (multiple-value-bind (col-specs check-fn)
            (%pg-resolve-populate-record-type db (cast-expr-type base-arg))
          (declare (ignore check-fn))
          (let ((base-row (%pg-eval-populate-base-row-safe base-arg ec)))
            (funcall '%pg-jsonb-populate-record-valid
                     base-row doc col-specs :resolve-type resolver)))
        (funcall '%pg-jsonb-populate-record-valid
                 nil doc nil :resolve-type resolver))))

(defun %pg-eval-json-populate-record-scalar (fname args ec recordset-p &optional jsonb-p)
  "Scalar dispatch for PG json(b)_populate_record(base, doc) and
json(b)_populate_recordset(base, doc)."
  (unless (= (length args) 2)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function ~A does not exist for given argument count" fname)))
  (let* ((base-arg (first args))
         (doc (eval-expr (second args) ec))
         (db (ectx-db ec))
         (resolver (%pg-make-catalog-type-resolver db)))
    (when (%pg-anon-record-cast-p base-arg)
      (error 'sql-runtime-error :code "0A000"
             :message (format nil "could not determine row type for result of ~A" fname)))
    (multiple-value-bind (base-row col-specs check-fn)
        (if (cast-expr-p base-arg)
            (multiple-value-bind (specs cfn)
                (%pg-resolve-populate-record-type db (cast-expr-type base-arg))
              (values (%pg-eval-populate-base-row-safe base-arg ec) specs cfn))
            (let ((brow (%pg-eval-populate-base-row-safe base-arg ec)))
              (unless (and brow (vectorp brow) (not (stringp brow)) (not (sql-blob-p brow)))
                (error 'sql-runtime-error :code "0A000"
                       :message (format nil "could not determine row type for result of ~A" fname)))
              (values brow (%pg-anon-row-col-specs brow) nil)))
      (if recordset-p
          (let ((rows (funcall (if jsonb-p
                                   '%pg-jsonb-populate-recordset-rows
                                   '%pg-json-populate-recordset-rows)
                               base-row doc col-specs :resolve-type resolver)))
            (unless (= (length rows) 1)
              (error 'sql-unsupported-error
                     :message (format nil "set-returning ~A() returning ~D rows in scalar context is not supported"
                                      fname (length rows))))
            (let ((formatted (%pg-json-format-composite-row (first rows))))
              (when check-fn (funcall check-fn formatted))
              formatted))
          (let* ((row (funcall (if jsonb-p
                                   '%pg-jsonb-populate-record-row
                                   '%pg-json-populate-record-row)
                               base-row doc col-specs :resolve-type resolver))
                 (formatted (%pg-json-format-composite-row row)))
            (when check-fn (funcall check-fn formatted))
            formatted)))))

(defun %pg-lookup-view-by-arg (db view-arg)
  "Look up an ASQL-VIEW struct in DB by OID integer or view name string."
  (when (null db)
    (return-from %pg-lookup-view-by-arg nil))
  (let ((main-ht (and (fboundp 'asql-db-views) (asql-db-views db)))
        (temp-ht (and (fboundp 'asql-db-temp-views) (asql-db-temp-views db))))
    (cond
      ((integerp view-arg)
       (flet ((scan (ht)
                (when ht
                  (maphash (lambda (k v)
                             (when (= (pg-class-oid "v" k) view-arg)
                               (return-from %pg-lookup-view-by-arg v)))
                           ht))))
         (scan temp-ht)
         (scan main-ht)
         nil))
      ((stringp view-arg)
       (let* ((trimmed (pg-trim-ws view-arg))
              (dot (position #\. trimmed :from-end t))
              (schema (when dot
                        (string-downcase
                         (string-trim '(#\Space #\Tab #\Newline #\Return #\")
                                      (subseq trimmed 0 dot)))))
              (vname (string-downcase
                      (string-trim '(#\Space #\Tab #\Newline #\Return #\")
                                   (if dot (subseq trimmed (1+ dot)) trimmed)))))
         (cond
           ((and schema (string= schema "pg_temp"))
            (and temp-ht (gethash vname temp-ht)))
           ((and schema (not (string= schema "public")))
            nil)
           (t
            (or (and temp-ht (gethash vname temp-ht))
                (and main-ht (gethash vname main-ht)))))))
      (t nil))))

(defun %pg-eval-pg-get-viewdef (args ec)
  "Evaluate PostgreSQL pg_get_viewdef(view [, pretty_or_wrap]).
Looks up view definition text in the catalog or signals SQLSTATE 42P01."
  (let ((n (length args)))
    (unless (or (= n 1) (= n 2))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function pg_get_viewdef() with ~D arguments does not exist" n)))
    (let ((view-arg (eval-expr (first args) ec)))
      (when (= n 2)
        (eval-expr (second args) ec))
      (when (sql-null-p view-arg)
        (return-from %pg-eval-pg-get-viewdef +sql-null+))
      (let ((view (%pg-lookup-view-by-arg (ectx-db ec) view-arg)))
        (unless view
          (error 'sql-runtime-error :code "42P01"
                 :message (format nil "relation \"~A\" does not exist" view-arg)))
        (let ((qt (asql-view-query-text view)))
          (cond
            ((or (null qt) (not (stringp qt)) (zerop (length qt))) "")
            (t
             (let ((tr (pg-trim-ws qt)))
               (if (and (> (length tr) 0)
                        (char= (char tr (1- (length tr))) #\;))
                   tr
                   (concatenate 'string tr ";"))))))))))

(defun eval-func (e ec)
  (let ((raw-name (string-downcase (func-expr-name e))))
    (cond
      ((and (postgres-dialect-p) (string= raw-name "array_element")
            (= (length (func-expr-args e)) 2))
       (return-from eval-func (%pg-eval-array-element e ec)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_array_slice")
            (>= (length (func-expr-args e)) 2))
       (return-from eval-func (%pg-eval-array-slice e ec)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_array_sub_set"))
       (return-from eval-func (%pg-eval-array-sub-set (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_array_slice_set"))
       (return-from eval-func (%pg-eval-array-slice-set (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_array_overlap"))
       (return-from eval-func (%pg-eval-array-overlap (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_overlay"))
       (return-from eval-func (%pg-eval-overlay (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_array_lit"))
       (return-from eval-func (%pg-eval-array-lit (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_any_all"))
       (return-from eval-func (%pg-eval-any-all (func-expr-args e) ec nil)))
      ((and (postgres-dialect-p) (string= raw-name "__asql_pg_any_all_nonbool"))
       (return-from eval-func (%pg-eval-any-all (func-expr-args e) ec t)))
      ((and (postgres-dialect-p)
            (string= raw-name "array")
            (= (length (func-expr-args e)) 1)
            (subquery-expr-p (first (func-expr-args e))))
       (return-from eval-func (%pg-eval-array-subquery (first (func-expr-args e)) ec)))
      ((and (postgres-dialect-p) (string= raw-name "array_to_json")
            (not (func-expr-over e))
            (member (length (func-expr-args e)) '(1 2))
            (let* ((arr-ty (%pg-array-declared-type (first (func-expr-args e)) ec))
                   (elem-ty (and arr-ty (string-upcase (pg-trim-ws (%pg-array-elem-type arr-ty))))))
              (member elem-ty '("JSON" "JSONB") :test #'string=)))
       (return-from eval-func (%pg-eval-array-to-json (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "json_build_array")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-json-build-array (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "json_build_object")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-json-build-object (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "row")
            (not (func-expr-over e))
            (not (func-expr-filter e)))
       (return-from eval-func (%pg-eval-row-constructor (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (member raw-name '("to_json" "to_jsonb") :test #'string=)
            (not (func-expr-over e))
            (= (length (func-expr-args e)) 1)
            (%row-like-p (first (func-expr-args e))))
       (return-from eval-func
         (if (string= raw-name "to_json")
             (%pg-row-to-json-text (first (func-expr-args e)) nil ec)
             (%pg-op-jsonb-render (%pg-row-to-jnode (first (func-expr-args e)) ec)))))
      ((and (postgres-dialect-p) (string= raw-name "row_to_json")
            (not (func-expr-over e))
            (member (length (func-expr-args e)) '(1 2))
            (%row-like-p (first (func-expr-args e))))
       (let* ((args (func-expr-args e))
              (pretty-v (when (= (length args) 2) (eval-expr (second args) ec)))
              (pretty-p (when (and (= (length args) 2) (not (sql-null-p pretty-v)))
                          (cond ((integerp pretty-v) (not (zerop pretty-v)))
                                ((floatp pretty-v) (not (= pretty-v 0.0d0)))
                                ((stringp pretty-v) (not (zerop (pg-parse-boolean pretty-v))))
                                (t (error 'sql-runtime-error :code "42883"
                                          :message "row_to_json() expects boolean second argument"))))))
         (return-from eval-func (%pg-row-to-json-text (first args) pretty-p ec))))
      ((and (postgres-dialect-p) (member raw-name '("to_json" "to_jsonb") :test #'string=)
            (not (func-expr-over e))
            (= (length (func-expr-args e)) 1)
            (%pg-timestamp-ast-p (first (func-expr-args e)) ec))
       (let ((v (eval-expr (first (func-expr-args e)) ec)))
         (return-from eval-func
           (if (sql-null-p v)
               +sql-null+
               (with-output-to-string (out)
                 (%json-write-string (%pg-format-timestamp-iso (sql-to-text v)) out))))))
      ((and (postgres-dialect-p) (string= raw-name "jsonb_build_array")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-jsonb-build-array (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "jsonb_build_object")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-jsonb-build-object (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "to_hex")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-to-base "to_hex" 16 (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "to_bin")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-to-base "to_bin" 2 (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "round")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-pg-round (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "to_oct")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-to-base "to_oct" 8 (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "width_bucket")
            (not (func-expr-over e))
            (= (length (func-expr-args e)) 2))
       (return-from eval-func (%pg-eval-width-bucket-2 (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "pg_typeof")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-pg-typeof (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "regexp_matches")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-regexp-matches (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "tsquery")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-tsquery (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "to_tsquery")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-to-tsquery (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "ts_headline")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-ts-headline (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "jsonb_populate_record_valid")
            (not (func-expr-over e))
            (fboundp '%pg-jsonb-populate-record-valid))
       (return-from eval-func (%pg-eval-jsonb-populate-record-valid (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (string= raw-name "json_populate_record")
            (not (func-expr-over e))
            (fboundp '%pg-json-populate-record-row))
       (return-from eval-func (%pg-eval-json-populate-record-scalar raw-name (func-expr-args e) ec nil nil)))
      ((and (postgres-dialect-p) (string= raw-name "json_populate_recordset")
            (not (func-expr-over e))
            (fboundp '%pg-json-populate-recordset-rows))
       (return-from eval-func (%pg-eval-json-populate-record-scalar raw-name (func-expr-args e) ec t nil)))
      ((and (postgres-dialect-p) (string= raw-name "jsonb_populate_record")
            (not (func-expr-over e))
            (fboundp '%pg-jsonb-populate-record-row))
       (return-from eval-func (%pg-eval-json-populate-record-scalar raw-name (func-expr-args e) ec nil t)))
      ((and (postgres-dialect-p) (string= raw-name "jsonb_populate_recordset")
            (not (func-expr-over e))
            (fboundp '%pg-jsonb-populate-recordset-rows))
       (return-from eval-func (%pg-eval-json-populate-record-scalar raw-name (func-expr-args e) ec t t)))
      ((and (postgres-dialect-p) (string= raw-name "pg_get_viewdef")
            (not (func-expr-over e)))
       (return-from eval-func (%pg-eval-pg-get-viewdef (func-expr-args e) ec)))
      ((and (postgres-dialect-p) (member raw-name '("nextval" "currval") :test #'string=)
            (not (func-expr-over e)))
       (let ((args (func-expr-args e)))
         (unless (= (length args) 1)
           (error 'sql-runtime-error :code "42883"
                  :message (format nil "function ~A() with ~D arguments does not exist"
                                   raw-name (length args))))
         (let ((arg (eval-expr (first args) ec)))
           (if (sql-null-p arg)
               (return-from eval-func +sql-null+)
               (error 'sql-runtime-error :code "42P01"
                      :message (format nil "relation \"~A\" does not exist"
                                       (sql-to-text arg)))))))
      ((and (postgres-dialect-p) (string= raw-name "lastval")
            (not (func-expr-over e)))
       (let ((args (func-expr-args e)))
         (unless (null args)
           (error 'sql-runtime-error :code "42883"
                  :message (format nil "function lastval() with ~D arguments does not exist"
                                   (length args))))
         (error 'sql-runtime-error :code "55000"
                :message "lastval is not yet defined in this session")))
      ((and (postgres-dialect-p) (string= raw-name "pg_relation_size")
            (not (func-expr-over e)))
       (let ((args (func-expr-args e)))
         (unless (member (length args) '(1 2))
           (error 'sql-runtime-error :code "42883"
                  :message (format nil "function pg_relation_size() with ~D arguments does not exist"
                                   (length args))))
         (let* ((rel-arg (eval-expr (first args) ec))
                (fork-arg (when (= (length args) 2) (eval-expr (second args) ec)))
                (db (ectx-db ec)))
           (when (or (sql-null-p rel-arg) (and (= (length args) 2) (sql-null-p fork-arg)))
             (return-from eval-func +sql-null+))
           (let ((oid (cond ((integerp rel-arg) rel-arg)
                            ((stringp rel-arg)
                             (let ((trimmed (pg-trim-ws rel-arg)))
                               (handler-case (parse-integer trimmed)
                                 (error ()
                                   (let ((lc (string-downcase trimmed)))
                                     (cond ((and db (gethash lc (asql-db-tables db)))
                                            (pg-class-oid "r" lc))
                                           ((and db (gethash lc (asql-db-indexes db)))
                                            (pg-class-oid "i" lc))
                                           (t 0)))))))
                            (t 0))))
             (when (or (null db) (<= oid 0))
               (return-from eval-func +sql-null+))
             (dolist (n (pg-sorted-table-names db))
               (when (= (pg-class-oid "r" n) oid)
                 (let* ((tbl (gethash n (asql-db-tables db)))
                        (pages (ceiling (length (asql-table-rows tbl)) 100)))
                   (return-from eval-func (* pages 8192)))))
             (dolist (n (pg-sorted-index-names db))
               (when (= (pg-class-oid "i" n) oid)
                 (return-from eval-func 8192)))
             (return-from eval-func +sql-null+)))))))
  (if (func-expr-over e)
      ;; A window call is only ever evaluated from the precomputed per-row table
      ;; the window engine attaches to the projection context.  Anywhere else
      ;; (WHERE, GROUP BY, HAVING, JOIN ON, LIMIT, ORDER BY, an aggregate
      ;; argument, ...) it is a misuse, exactly as in SQLite.
      (let ((win (ectx-win ec)))
        (unless win
          (error 'sql-runtime-error
                 :code (if (postgres-dialect-p) "42P20" "42803")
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
          (multiple-value-bind (fv handled) (fts5-scalar-function (func-expr-name e) e ec)
            (if handled
                fv
                (multiple-value-bind (rv rhandled)
                    (if (fboundp 'rtree-scalar-func)
                        (funcall 'rtree-scalar-func (func-expr-name e) e ec)
                        (values nil nil))
                  (if rhandled
                      rv
                      (let ((args nil))
                        (dolist (a (func-expr-args e))
                          (push (eval-expr a ec) args))
                        (let ((fname (func-expr-name e))
                              (eval-args (nreverse args)))
                          (if (string-equal fname "pg_get_indexdef")
                              (%pg-get-indexdef (ectx-db ec) eval-args)
                              (scalar-func fname eval-args)))))))))))

(defun eval-case (e ec)
  (let ((operand (case-expr-operand e)))
    (if operand
        (let ((ov (eval-expr operand ec))
              (db (ectx-db ec))
              (oa (expr-affinity operand (ectx-db ec) nil ec)))
          (dolist (w (case-expr-whens e))
            (let ((tv (eval-expr (car w) ec)))
              (when (and (not (sql-null-p ov))
                         (not (sql-null-p tv)))
                (multiple-value-bind (al ar)
                    (sql-comparison-affinities oa (expr-affinity (car w) db nil ec))
                  (when (= 0 (sql-value-compare
                              (if al (sql-apply-affinity ov al) ov)
                              (if ar (sql-apply-affinity tv ar) tv)
                              (compare-collation db operand (car w) nil ec)))
                    (return-from eval-case (eval-expr (cdr w) ec)))))))
          (if (case-expr-else e) (eval-expr (case-expr-else e) ec) +sql-null+))
        (progn
          (dolist (w (case-expr-whens e))
            (let ((tv (eval-expr (car w) ec)))
              (when (%pg-eval-truthy-p tv (car w) ec)
                (return-from eval-case (eval-expr (cdr w) ec)))))
          (if (case-expr-else e) (eval-expr (case-expr-else e) ec) +sql-null+)))))

(defvar *in-subquery-cache* nil
  "Per-statement equal hash table mapping (IN-EXPR-QUERY . COLLATION-KW) ->
(EMPTY HAS-NULL HASH-SET) for strictly uncorrelated IN (SELECT ...) subqueries,
eliminating O(N^2)/O(N^3) re-scans.")

(defun %collect-from-tables (ref db)
  "Return (values ALIAS-LIST COL-NAME-SET JOIN-ONS OK-P) for a FROM clause when
every leaf is an unqualified, unshadowed catalog table."
  (let ((aliases nil)
        (cols (make-hash-table :test 'equal))
        (join-ons nil)
        (ok t))
    (labels ((rec (r)
               (cond
                 ((null r) nil)
                 ((table-ref-p r)
                  (let* ((name (table-ref-name r))
                         (alias (or (table-ref-alias r) name))
                         (schema (asql.sql::table-ref-schema r))
                         (tbl (and db (null schema)
                                   (not (cte-lookup name))
                                   (not (gethash name (db-temp-tables db)))
                                   (find-table db name))))
                    (if (null tbl)
                        (setq ok nil)
                        (progn
                          (push (string-downcase alias) aliases)
                          (let ((cv (asql-table-columns tbl)))
                            (dotimes (i (length cv))
                              (setf (gethash (string-downcase (colinfo-name (aref cv i))) cols) t)))))))
                 ((join-ref-p r)
                  (rec (join-ref-left r))
                  (rec (join-ref-right r))
                  (when (join-ref-on r)
                    (push (join-ref-on r) join-ons)))
                 (t (setq ok nil)))))
      (rec ref))
    (values aliases cols join-ons ok)))

(defun %expr-local-p (expr aliases cols db)
  "Conservative check: T iff EXPR references only columns present in ALIASES/COLS
and no non-deterministic functions (any nested subquery is checked recursively)."
  (let ((ok t))
    (labels
        ((walk (e al cs)
           (when (and ok e)
             (cond
               ((col-expr-p e)
                (let ((tbl (col-expr-table e))
                      (nm (string-downcase (col-expr-name e))))
                  (if tbl
                      (unless (member (string-downcase tbl) al :test #'string=)
                        (setq ok nil))
                      (unless (gethash nm cs)
                        (setq ok nil)))))
               ((and (func-expr-p e)
                     (member (string-downcase (func-expr-name e))
                             '("random" "randomblob" "changes" "last_insert_rowid" "total_changes")
                             :test #'string=))
                (setq ok nil))
               ((in-expr-p e)
                (walk (in-expr-arg e) al cs)
                (dolist (it (in-expr-items e)) (walk it al cs))
                (when (in-expr-query e)
                  (unless (%select-self-contained-p (in-expr-query e) db)
                    (setq ok nil))))
               ((exists-expr-p e)
                (unless (%select-self-contained-p (exists-expr-query e) db)
                  (setq ok nil)))
               ((quantified-expr-p e)
                (walk (quantified-expr-left e) al cs)
                (unless (%select-self-contained-p (quantified-expr-query e) db)
                  (setq ok nil)))
               ((subquery-expr-p e)
                (unless (%select-self-contained-p (subquery-expr-query e) db)
                  (setq ok nil)))
               (t
                (dolist (sub (asql.sql::expr-subexprs e))
                  (walk sub al cs))))))
         (%select-self-contained-p (q d)
           (if (not (stmt-select-p q))
               nil
               (multiple-value-bind (qal qcs qons qok) (%collect-from-tables (stmt-select-from q) d)
                 (if (not qok)
                     nil
                     (let ((saved ok))
                       (setq ok t)
                       (dolist (j qons) (walk j qal qcs))
                       (dolist (it (stmt-select-columns q))
                         (when (select-item-p it)
                           (walk (select-item-expr it) qal qcs)))
                       (walk (stmt-select-where q) qal qcs)
                       (dolist (g (stmt-select-group-by q)) (walk g qal qcs))
                       (walk (stmt-select-having q) qal qcs)
                       (dolist (ob (stmt-select-order-by q))
                         (walk (if (asql.sql::order-item-p ob)
                                   (asql.sql::order-item-expr ob)
                                   ob)
                               qal qcs))
                       (walk (stmt-select-limit q) qal qcs)
                       (walk (stmt-select-offset q) qal qcs)
                       (let ((res ok))
                         (setq ok saved)
                         res)))))))
      (walk expr aliases cols)
      ok)))

(defun %in-select-uncorrelated-p (q db)
  (and (stmt-select-p q)
       (multiple-value-bind (al cs qons qok) (%collect-from-tables (stmt-select-from q) db)
         (and qok
              (every (lambda (j) (%expr-local-p j al cs db)) qons)
              (every (lambda (it)
                       (or (not (select-item-p it))
                           (%expr-local-p (select-item-expr it) al cs db)))
                     (stmt-select-columns q))
              (%expr-local-p (stmt-select-where q) al cs db)
              (every (lambda (g) (%expr-local-p g al cs db))
                     (stmt-select-group-by q))
              (%expr-local-p (stmt-select-having q) al cs db)
              (every (lambda (ob)
                       (%expr-local-p (if (asql.sql::order-item-p ob)
                                          (asql.sql::order-item-expr ob)
                                          ob)
                                      al cs db))
                     (stmt-select-order-by q))
              (%expr-local-p (stmt-select-limit q) al cs db)
              (%expr-local-p (stmt-select-offset q) al cs db)))))

(defun %in-eval-cached-query (q db params ec coll raff-apply)
  "Evaluate uncorrelated IN subquery Q once per statement and cache an O(1) hash set."
  (declare (ignore ec))
  (let* ((cache *in-subquery-cache*)
         (ht-cache (if (or (null cache) (eq cache :lazy)) nil cache))
         (ckw (cond ((and coll (string-equal coll "NOCASE")) :nocase)
                    ((and coll (string-equal coll "RTRIM")) :rtrim)
                    (t :binary)))
         (ckey (list q ckw raff-apply))
         (entry (and ht-cache (gethash ckey ht-cache))))
    (unless entry
      (multiple-value-bind (cols rows)
          (let ((*in-subquery-cache* :lazy))
            (exec-select q db params nil))
        (unless (= (length cols) 1)
          (error 'sql-runtime-error :code "21000"
                 :message (format nil "sub-select returns ~D columns - expected 1"
                                  (length cols))))
        (let ((empty (null rows))
              (has-null nil)
              (ht (make-hash-table :test 'equal)))
          (dolist (r rows)
            (let ((rv (aref r 0)))
              (if (sql-null-p rv)
                  (setq has-null t)
                  (let ((cv (if raff-apply (sql-apply-affinity rv raff-apply) rv)))
                    (setf (gethash (sql-collate-key cv coll) ht) t)))))
          (setq entry (list empty has-null ht))
          (when cache
            (let ((ht-store (if (eq cache :lazy)
                                (setf *in-subquery-cache* (make-hash-table :test 'equal))
                                cache)))
              (setf (gethash ckey ht-store) entry))))))
    entry))

;;;; ---------------------------------------------------------------------------
;;;; Per-statement hash-index acceleration for correlated EXISTS & COUNT(*)
;;;; ---------------------------------------------------------------------------
;;;;
;;;; Reuses *IN-SUBQUERY-CACHE*, which EXEC-SELECT-SIMPLE binds freshly per
;;;; statement (:lazy), so cached hash indexes are strictly statement-scoped
;;;; and never persist across statements or mutating DML contexts (where the
;;;; dynamic variable is NIL).

(defun %corr-cache-get (key)
  (let ((cache *in-subquery-cache*))
    (when (hash-table-p cache)
      (gethash key cache))))

(defun %corr-cache-put (key val)
  (let ((cache *in-subquery-cache*))
    (when cache
      (let ((ht (if (eq cache :lazy)
                    (setf *in-subquery-cache* (make-hash-table :test 'equal))
                    cache)))
        (setf (gethash key ht) val)))))

(defun %corr-and-conjuncts (expr)
  (cond ((null expr) nil)
        ((and (binary-expr-p expr) (eq (binary-expr-op expr) :and))
         (nconc (%corr-and-conjuncts (binary-expr-left expr))
                (%corr-and-conjuncts (binary-expr-right expr))))
        (t (list expr))))

(defun %corr-flip-cmp-op (op)
  (case op
    (:eq :eq)
    (:ne :ne)
    (:lt :gt)
    (:le :ge)
    (:gt :lt)
    (:ge :le)
    (t nil)))

(defun %corr-inner-col-index (e inner-alias-lc inner-name-lc inner-cols)
  (when (col-expr-p e)
    (let ((tbl (col-expr-table e))
          (nm (col-expr-name e)))
      (when (or (null tbl)
                (string= (string-downcase tbl) inner-alias-lc)
                (string= (string-downcase tbl) inner-name-lc))
        (let ((n (length inner-cols)))
          (dotimes (i n nil)
            (when (string= (aref inner-cols i) nm)
              (return i))))))))

(defun %corr-outer-col-p (e inner-alias-lc inner-name-lc)
  (and (col-expr-p e)
       (let ((tbl (col-expr-table e)))
         (and tbl
              (let ((tlc (string-downcase tbl)))
                (and (not (string= tlc inner-alias-lc))
                     (not (string= tlc inner-name-lc))))))))

(defun %corr-outer-col-resolvable-p (e ec)
  (let ((tbl (col-expr-table e))
        (nm (col-expr-name e)))
    (or (and (frame-lookup (ectx-frame ec) tbl nm) t)
        (dolist (f (ectx-outers ec) nil)
          (when (frame-lookup f tbl nm)
            (return t))))))

(defun %corr-simple-table-info (q db)
  (when (and db (stmt-select-p q)
             (null (stmt-select-group-by q))
             (null (stmt-select-having q))
             (null (stmt-select-limit q))
             (null (stmt-select-offset q))
             (null (stmt-select-distinct-on q))
             (stmt-select-where q))
    (let ((from (stmt-select-from q)))
      (when (and (table-ref-p from)
                 (null (asql.sql::table-ref-schema from))
                 (not (%op-temp-shadowed-p db from))
                 (not (cte-lookup (table-ref-name from)))
                 (not (string-equal (table-ref-name from) "dbstat")))
        (let* ((name (table-ref-name from))
               (fts (asql-db-fts-tables db)))
          (unless (and fts (gethash name fts))
            (let ((tbl (find-table db name)))
              (when tbl
                (let* ((alias (or (table-ref-alias from) name))
                       (cols (table-col-name-vec tbl))
                       (colset (make-hash-table :test 'equal)))
                  (dotimes (i (length cols))
                    (setf (gethash (string-downcase (aref cols i)) colset) t))
                  (values tbl alias name cols colset))))))))))

(defun %corr-classify-where (where inner-alias inner-name inner-cols inner-colset db)
  "Split WHERE into (values EQ-ITEM CMP-ITEMS LOCALS OK-P).
EQ-ITEM is (INNER-COL INNER-CI OUTER-COL).
CMP-ITEMS is a list of (OP INNER-COL INNER-CI OUTER-COL) with INNER on the left.
LOCALS is a list of strictly inner-table residual conjuncts."
  (let ((ialc (string-downcase inner-alias))
        (inlc (string-downcase inner-name))
        (al-list (list (string-downcase inner-alias)))
        (eq-item nil)
        (cmps nil)
        (locals nil)
        (ok t))
    (dolist (c (%corr-and-conjuncts where))
      (when ok
        (cond
          ((and (binary-expr-p c)
                (member (binary-expr-op c) '(:eq :ne :lt :le :gt :ge)))
           (let* ((op (binary-expr-op c))
                  (le (binary-expr-left c))
                  (re (binary-expr-right c))
                  (l-ci (%corr-inner-col-index le ialc inlc inner-cols))
                  (r-ci (%corr-inner-col-index re ialc inlc inner-cols))
                  (l-out (%corr-outer-col-p le ialc inlc))
                  (r-out (%corr-outer-col-p re ialc inlc)))
             (cond
               ((and l-ci r-out)
                (if (and (eq op :eq) (null eq-item))
                    (setq eq-item (list le l-ci re))
                    (push (list op le l-ci re) cmps)))
               ((and r-ci l-out)
                (let ((fop (%corr-flip-cmp-op op)))
                  (if (and (eq fop :eq) (null eq-item))
                      (setq eq-item (list re r-ci le))
                      (push (list fop re r-ci le) cmps))))
               ((%expr-local-p c al-list inner-colset db)
                (push c locals))
               (t (setq ok nil)))))
          ((%expr-local-p c al-list inner-colset db)
           (let ((has-raise nil))
             (walk-expr (lambda (x) (when (raise-expr-p x) (setq has-raise t))) c)
             (if has-raise
                 (setq ok nil)
                 (push c locals))))
          (t (setq ok nil)))))
    (if (and ok eq-item)
        (values eq-item (nreverse cmps) (nreverse locals) t)
        (values nil nil nil nil))))

(defun %corr-build-residual-pred (locals inner-groups db)
  (when locals
    (let ((expr (first locals)))
      (dolist (c (rest locals))
        (setq expr (make-binary-expr :op :and :left expr :right c)))
      (compile-query-expr expr inner-groups db))))

(defun %corr-resolve-cmp-meta (inner-col outer-col inner-groups db ec)
  (let* ((la (expr-affinity inner-col db inner-groups nil))
         (ra (expr-affinity outer-col db nil ec))
         (lc (expr-collation-name inner-col db inner-groups nil))
         (rc (expr-collation-name outer-col db nil ec))
         (coll (%normalize-coll
                (or (expr-explicit-collation inner-col)
                    (expr-explicit-collation outer-col)
                    (if (and lc (not (string= lc "BINARY"))) lc nil)
                    (if (and rc (not (string= rc "BINARY"))) rc nil)
                    "BINARY"))))
    (multiple-value-bind (al ar) (sql-comparison-affinities la ra)
      (values al ar coll))))

(defun %corr-exists-select-clean-p (stmt &optional alias cols)
  (let ((ok t)
        (eq-fn (if (postgres-dialect-p) #'string= #'string-equal)))
    (dolist (it (stmt-select-columns stmt) ok)
      (when (select-item-p it)
        (walk-expr (lambda (x)
                     (cond
                       ((or (aggregate-func-node-p x)
                            (and (func-expr-p x)
                                 (or (func-expr-over x)
                                     (member (string-downcase (func-expr-name x))
                                             '("random" "randomblob" "changes"
                                               "last_insert_rowid" "total_changes")
                                             :test #'string=)))
                            (exists-expr-p x)
                            (quantified-expr-p x)
                            (subquery-expr-p x)
                            (in-expr-p x)
                            (raise-expr-p x))
                        (setq ok nil))
                       ((star-expr-p x)
                        (let ((tbl (star-expr-table x)))
                          (when (and tbl
                                     (not (and alias (funcall eq-fn tbl alias))))
                            (setq ok nil))))
                       ((col-expr-p x)
                        (let ((tbl (col-expr-table x))
                              (cn (col-expr-name x)))
                          (cond
                            ((null cols) (setq ok nil))
                            ((null tbl)
                             (unless (position cn cols :test eq-fn)
                               (setq ok nil)))
                            ((and alias (funcall eq-fn tbl alias))
                             (unless (position cn cols :test eq-fn)
                               (setq ok nil)))
                            (t (setq ok nil)))))))
                   (select-item-expr it))))))

(defun %corr-scalar-count-star-p (stmt)
  (and (not (stmt-select-distinct stmt))
       (let ((items (stmt-select-columns stmt)))
         (and (= (length items) 1)
              (let ((it (first items)))
                (and (select-item-p it)
                     (let ((e (select-item-expr it)))
                       (and (func-expr-p e)
                            (string-equal (func-expr-name e) "count")
                            (func-expr-star e)
                            (null (func-expr-distinct e))
                            (null (func-expr-filter e))
                            (null (func-expr-over e))))))))))

(defun %corr-cmp-spec-match-p (row spec ec)
  (let* ((op (first spec))
         (ci (second spec))
         (outer-col (third spec))
         (al (fourth spec))
         (ar (fifth spec))
         (coll (sixth spec))
         (iv (aref row ci))
         (ov (eval-expr outer-col ec)))
    (and (not (sql-null-p iv))
         (not (sql-null-p ov))
         (sql-truthy-p (sql-compare-op op
                                       (if al (sql-apply-affinity iv al) iv)
                                       (if ar (sql-apply-affinity ov ar) ov)
                                       coll)))))

(defun %try-eval-corr-exists (q db ec)
  "Evaluate a single-table correlated EXISTS subquery using a per-statement
hash index. Returns (values 0-or-1 T) when handled, else (values NIL NIL)."
  (when (null *in-subquery-cache*)
    (return-from %try-eval-corr-exists (values nil nil)))
  (let* ((ckey (list :corr-exists q))
         (entry (%corr-cache-get ckey)))
    (when (eq entry :unsupported)
      (return-from %try-eval-corr-exists (values nil nil)))
    (unless entry
      (multiple-value-bind (tbl alias name cols colset)
          (%corr-simple-table-info q db)
        (unless (and tbl (%corr-exists-select-clean-p q alias cols))
          (%corr-cache-put ckey :unsupported)
          (return-from %try-eval-corr-exists (values nil nil)))
        (multiple-value-bind (eq-item cmps locals ok)
            (%corr-classify-where (stmt-select-where q) alias name cols colset db)
          (unless (and ok
                       (%corr-outer-col-resolvable-p (third eq-item) ec)
                       (every (lambda (c) (%corr-outer-col-resolvable-p (fourth c) ec)) cmps))
            (%corr-cache-put ckey :unsupported)
            (return-from %try-eval-corr-exists (values nil nil)))
          (let* ((inner-groups (list (cons alias cols)))
                 (eq-inner-col (first eq-item))
                 (eq-ci (second eq-item))
                 (eq-outer-col (third eq-item))
                 (rows (asql-table-rows tbl))
                 (res-pred (%corr-build-residual-pred locals inner-groups db))
                 (cg (make-colgroup :alias alias :names cols
                                    :values (make-array (length cols)
                                                        :initial-element +sql-null+)))
                 (rec-ec (make-ectx :frame (make-rowframe :groups (list cg))
                                    :outers nil :db db :params (ectx-params ec)))
                 (ht (make-hash-table :test 'equal :size (max 16 (length rows)))))
            (multiple-value-bind (eq-al eq-ar eq-coll)
                (%corr-resolve-cmp-meta eq-inner-col eq-outer-col inner-groups db ec)
              (let ((*in-subquery-cache* :lazy))
                (if (null cmps)
                    (progn
                      (dolist (r rows)
                        (setf (colgroup-values cg) r)
                        (when (or (null res-pred) (sql-truthy-p (eval-expr res-pred rec-ec)))
                          (let ((iv (aref r eq-ci)))
                            (unless (sql-null-p iv)
                              (let ((kv (if eq-al (sql-apply-affinity iv eq-al) iv)))
                                (setf (gethash (sql-collate-key kv eq-coll) ht) t))))))
                      (setq entry (list :set ht eq-outer-col eq-ar eq-coll)))
                    (let ((specs (mapcar (lambda (c)
                                           (multiple-value-bind (al ar coll)
                                               (%corr-resolve-cmp-meta (second c) (fourth c)
                                                                       inner-groups db ec)
                                             (list (first c) (third c) (fourth c) al ar coll)))
                                         cmps)))
                      (dolist (r rows)
                        (setf (colgroup-values cg) r)
                        (when (or (null res-pred) (sql-truthy-p (eval-expr res-pred rec-ec)))
                          (let ((iv (aref r eq-ci)))
                            (unless (sql-null-p iv)
                              (let ((kv (if eq-al (sql-apply-affinity iv eq-al) iv)))
                                (push r (gethash (sql-collate-key kv eq-coll) ht)))))))
                      (setq entry (list :rows ht eq-outer-col eq-ar eq-coll specs)))))
              (%corr-cache-put ckey entry))))))
    (let* ((kind (first entry))
           (ht (second entry))
           (eq-outer-col (third entry))
           (eq-ar (fourth entry))
           (eq-coll (fifth entry))
           (ov (eval-expr eq-outer-col ec)))
      (when (sql-null-p ov)
        (return-from %try-eval-corr-exists (values 0 t)))
      (let ((okv (sql-collate-key (if eq-ar (sql-apply-affinity ov eq-ar) ov) eq-coll)))
        (if (eq kind :set)
            (values (if (nth-value 1 (gethash okv ht)) 1 0) t)
            (let ((bucket (gethash okv ht))
                  (specs (sixth entry)))
              (dolist (r bucket (values 0 t))
                (when (every (lambda (sp) (%corr-cmp-spec-match-p r sp ec)) specs)
                  (return-from %try-eval-corr-exists (values 1 t))))))))))

(defun %try-eval-corr-scalar-count (q db ec)
  "Evaluate a single-table correlated `SELECT COUNT(*) FROM t WHERE eq AND ...`
subquery using a per-statement hash index. Returns (values COUNT T) or (values NIL NIL)."
  (when (null *in-subquery-cache*)
    (return-from %try-eval-corr-scalar-count (values nil nil)))
  (let* ((ckey (list :corr-count q))
         (entry (%corr-cache-get ckey)))
    (when (eq entry :unsupported)
      (return-from %try-eval-corr-scalar-count (values nil nil)))
    (unless entry
      (multiple-value-bind (tbl alias name cols colset)
          (%corr-simple-table-info q db)
        (unless (and tbl (%corr-scalar-count-star-p q))
          (%corr-cache-put ckey :unsupported)
          (return-from %try-eval-corr-scalar-count (values nil nil)))
        (multiple-value-bind (eq-item cmps locals ok)
            (%corr-classify-where (stmt-select-where q) alias name cols colset db)
          (unless (and ok
                       (%corr-outer-col-resolvable-p (third eq-item) ec)
                       (every (lambda (c) (%corr-outer-col-resolvable-p (fourth c) ec)) cmps))
            (%corr-cache-put ckey :unsupported)
            (return-from %try-eval-corr-scalar-count (values nil nil)))
          (let* ((inner-groups (list (cons alias cols)))
                 (eq-inner-col (first eq-item))
                 (eq-ci (second eq-item))
                 (eq-outer-col (third eq-item))
                 (rows (asql-table-rows tbl))
                 (res-pred (%corr-build-residual-pred locals inner-groups db))
                 (cg (make-colgroup :alias alias :names cols
                                    :values (make-array (length cols)
                                                        :initial-element +sql-null+)))
                 (rec-ec (make-ectx :frame (make-rowframe :groups (list cg))
                                    :outers nil :db db :params (ectx-params ec)))
                 (ht (make-hash-table :test 'equal :size (max 16 (length rows)))))
            (multiple-value-bind (eq-al eq-ar eq-coll)
                (%corr-resolve-cmp-meta eq-inner-col eq-outer-col inner-groups db ec)
              (let ((*in-subquery-cache* :lazy))
                (cond
                  ((null cmps)
                   (dolist (r rows)
                     (setf (colgroup-values cg) r)
                     (when (or (null res-pred) (sql-truthy-p (eval-expr res-pred rec-ec)))
                       (let ((iv (aref r eq-ci)))
                         (unless (sql-null-p iv)
                           (let ((k (sql-collate-key
                                     (if eq-al (sql-apply-affinity iv eq-al) iv)
                                     eq-coll)))
                             (incf (gethash k ht 0)))))))
                   (setq entry (list :count ht eq-outer-col eq-ar eq-coll)))
                  ((null (cdr cmps))
                   (let ((c (first cmps)))
                     (multiple-value-bind (al ar coll)
                         (%corr-resolve-cmp-meta (second c) (fourth c)
                                                 inner-groups db ec)
                       (let ((cci (third c))
                             (cop (first c))
                             (cout (fourth c)))
                         (dolist (r rows)
                           (setf (colgroup-values cg) r)
                           (when (or (null res-pred) (sql-truthy-p (eval-expr res-pred rec-ec)))
                             (let ((iv (aref r eq-ci))
                                   (cv (aref r cci)))
                               (unless (or (sql-null-p iv) (sql-null-p cv))
                                 (let ((k (sql-collate-key
                                           (if eq-al (sql-apply-affinity iv eq-al) iv)
                                           eq-coll))
                                       (cv-aff (if al (sql-apply-affinity cv al) cv)))
                                   (push cv-aff (gethash k ht))))))
                         (setq entry (list :cmp1 ht eq-outer-col eq-ar eq-coll
                                           cop cout ar coll)))))))
                  (t
                   (let ((specs (mapcar (lambda (c)
                                          (multiple-value-bind (al ar coll)
                                              (%corr-resolve-cmp-meta (second c) (fourth c)
                                                                      inner-groups db ec)
                                            (list (first c) (third c) (fourth c) al ar coll)))
                                        cmps)))
                     (dolist (r rows)
                       (setf (colgroup-values cg) r)
                       (when (or (null res-pred) (sql-truthy-p (eval-expr res-pred rec-ec)))
                         (let ((iv (aref r eq-ci)))
                           (unless (sql-null-p iv)
                             (let ((k (sql-collate-key
                                       (if eq-al (sql-apply-affinity iv eq-al) iv)
                                       eq-coll)))
                               (push r (gethash k ht)))))))
                     (setq entry (list :rows ht eq-outer-col eq-ar eq-coll specs))))))
              (%corr-cache-put ckey entry))))))
    (let* ((kind (first entry))
           (ht (second entry))
           (eq-outer-col (third entry))
           (eq-ar (fourth entry))
           (eq-coll (fifth entry))
           (ov (eval-expr eq-outer-col ec)))
      (when (sql-null-p ov)
        (return-from %try-eval-corr-scalar-count (values 0 t)))
      (let ((okv (sql-collate-key (if eq-ar (sql-apply-affinity ov eq-ar) ov) eq-coll)))
        (case kind
          (:count
           (values (gethash okv ht 0) t))
          (:cmp1
           (let ((bucket (gethash okv ht)))
             (if (null bucket)
                 (values 0 t)
                 (let* ((cop (sixth entry))
                        (cout (seventh entry))
                        (cmp-ar (eighth entry))
                        (ccoll (ninth entry))
                        (cv-out (eval-expr cout ec)))
                   (if (sql-null-p cv-out)
                       (values 0 t)
                       (let ((ov2 (if cmp-ar (sql-apply-affinity cv-out cmp-ar) cv-out))
                             (cnt 0))
                         (dolist (iv2 bucket (values cnt t))
                           (when (sql-truthy-p (sql-compare-op cop iv2 ov2 ccoll))
                             (incf cnt)))))))))
          (t
           (let ((bucket (gethash okv ht))
                 (specs (sixth entry))
                 (cnt 0))
             (dolist (r bucket (values cnt t))
               (when (every (lambda (sp) (%corr-cmp-spec-match-p r sp ec)) specs)
                 (incf cnt))))))))))

(defun %pg-composite-select-expr-p (q)
  "True when query Q is a single-column SELECT (or setop of such) returning a ROW/composite expression."
  (cond
    ((stmt-select-p q)
     (let ((cols (stmt-select-columns q)))
       (and (= (length cols) 1)
            (%row-like-p (select-item-expr (first cols))))))
    ((stmt-setop-p q)
     (%pg-composite-select-expr-p (stmt-setop-left q)))
    (t nil)))

(defun %pg-decode-composite-scalar (s shape)
  "Coerce parsed composite field string S (or NIL for SQL NULL) to match SHAPE's scalar type."
  (cond
    ((null s) +sql-null+)
    ((integerp shape)
     (handler-case (pg-parse-integer s "bigint")
       (error () s)))
    ((floatp shape)
     (handler-case (pg-parse-float s)
       (error () s)))
    (t s)))

(defun %pg-decode-composite-like (val shape)
  "Recursively parse PG composite string VAL into nested row vectors matching SHAPE when arity aligns."
  (if (and (%nested-row-vec-p shape) (stringp val))
      (let* ((fields (handler-case (%pg-json-parse-composite-literal val)
                       (error () (return-from %pg-decode-composite-like val))))
             (n (length shape))
             ;; PG formats a 1-field composite containing NULL as "()", which parses as NIL.
             (fields (if (and (null fields) (= n 1)) (list nil) fields)))
        (if (= (length fields) n)
            (let ((out (make-array n))
                  (i 0))
              (dolist (f fields out)
                (let ((sh (aref shape i)))
                  (setf (aref out i)
                        (cond
                          ((null f) +sql-null+)
                          ((%nested-row-vec-p sh) (%pg-decode-composite-like f sh))
                          (t (%pg-decode-composite-scalar f sh)))))
                (incf i)))
            val))
      val))

(defun eval-in-row (arg-e lvec lelems e ec)
  "Evaluate `ROW [NOT] IN (...)' with exact SQLite NULL semantics."
  (declare (ignore arg-e))
  (let* ((db (ectx-db ec))
         (n (length lvec))
         (notp (in-expr-not-p e))
         (q (in-expr-query e))
         (found nil)
         (has-null nil)
         (empty nil))
    (if q
        (multiple-value-bind (cols rows)
            (exec-select q db (ectx-params ec) ec)
          (unless (= (length cols) n)
            (error 'sql-runtime-error :code "21000"
                   :message (format nil "sub-select returns ~D columns - expected ~D"
                                    (length cols) n)))
          (if (null rows)
              (setq empty t)
              (let ((vrows (and (stmt-values-p q) (stmt-values-rows q)))
                    (selems (and (stmt-select-p q) (%safe-select-elem-exprs q)))
                    (decode-comp-p (and (postgres-dialect-p)
                                        (= n 1)
                                        (%nested-row-vec-p (aref lvec 0))
                                        (%pg-composite-select-expr-p q))))
                (do ((rs rows (cdr rs))
                     (vs vrows (and vs (cdr vs))))
                    ((null rs))
                  (let* ((rvec (if decode-comp-p
                                   (vector (%pg-decode-composite-like (aref (car rs) 0) (aref lvec 0)))
                                   (car rs)))
                         (cmp (sql-compare-rows :eq lvec rvec lelems
                                                (if vs (car vs) selems)
                                                db ec)))
                    (cond ((eql cmp 1) (setq found t))
                          ((sql-null-p cmp) (setq has-null t))))))))
        (let ((items (in-expr-items e)))
          (if (null items)
              (setq empty t)
              (dolist (it items)
                (multiple-value-bind (rv rk) (eval-row-or-scalar it ec)
                  (unless (eq rk :row) (%row-value-misused))
                  (let ((cmp (sql-compare-rows :eq lvec rv lelems
                                               (%row-operand-elems it)
                                               db ec)))
                    (cond ((eql cmp 1) (setq found t))
                          ((sql-null-p cmp) (setq has-null t)))))))))
    (cond
      (empty (if notp 1 0))
      (found (if notp 0 1))
      (has-null +sql-null+)
      (t (if notp 1 0)))))

(defun eval-in (e ec)
  (let* ((db (ectx-db ec))
         (arg-e (in-expr-arg e))
         (pre-v nil)
         (have-v nil))
    (when (or (%row-like-p arg-e) (subquery-expr-p arg-e))
      (multiple-value-bind (lv lkind) (eval-row-or-scalar arg-e ec)
        (when (eq lkind :row)
          (return-from eval-in
            (eval-in-row arg-e lv (%row-operand-elems arg-e) e ec)))
        (setq pre-v lv
              have-v t)))
    (let* ((v (if have-v pre-v (eval-expr arg-e ec)))
           (vaff (expr-affinity arg-e db nil ec))
           (notp (in-expr-not-p e))
           (coll (expr-collation-name arg-e db nil ec))
           (found nil)
           (has-null nil)
           (empty nil)
           (q (in-expr-query e)))
    (cond
      ((and q *in-subquery-cache*
            (not (string-equal coll "__PG_INTERVAL__"))
            (%in-select-uncorrelated-p q db))
       (let ((qaff (or (%select-expr-affinity q db) :none)))
         (multiple-value-bind (laff-apply raff-apply)
             (sql-comparison-affinities vaff qaff)
           (let* ((entry (%in-eval-cached-query q db (ectx-params ec) ec coll raff-apply))
                  (ht (third entry))
                  (lv (if laff-apply (sql-apply-affinity v laff-apply) v)))
             (setq empty (first entry)
                   has-null (second entry))
             (unless (or empty (sql-null-p lv))
               (setq found (nth-value 1 (gethash (sql-collate-key lv coll) ht))))))))
      (q
       (let ((qaff (or (%select-expr-affinity q db) :none)))
         (multiple-value-bind (laff-apply raff-apply)
             (sql-comparison-affinities vaff qaff)
           (let ((lv (if laff-apply (sql-apply-affinity v laff-apply) v)))
             (multiple-value-bind (cols rows)
                 (exec-select q db (ectx-params ec) ec)
               (unless (= (length cols) 1)
                 (error 'sql-runtime-error :code "21000"
                        :message (format nil "sub-select returns ~D columns - expected 1"
                                         (length cols))))
               (when (null rows) (setq empty t))
               (dolist (r rows)
                 (let ((rv (aref r 0)))
                   (cond ((sql-null-p rv) (setq has-null t))
                         ((and (not (sql-null-p lv))
                               (if (string-equal coll "__PG_INTERVAL__")
                                   (= 0 (%pg-compare-interval-strings (sql-to-text lv) (sql-to-text rv)))
                                   (= 0 (sql-value-compare
                                         lv
                                         (if raff-apply (sql-apply-affinity rv raff-apply) rv)
                                         coll))))
                          (setq found t))))))))))
      (t
       (let ((items (in-expr-items e)))
         (when (null items) (setq empty t))
         (dolist (it items)
           (let ((rv (eval-expr it ec)))
             (cond ((sql-null-p rv) (setq has-null t))
                   ((not (sql-null-p v))
                    (multiple-value-bind (laff-apply raff-apply)
                        (sql-comparison-affinities vaff (expr-affinity it db nil ec))
                      (let ((lv (if laff-apply (sql-apply-affinity v laff-apply) v))
                            (rv2 (if raff-apply (sql-apply-affinity rv raff-apply) rv)))
                        (when (if (or (string-equal coll "__PG_INTERVAL__")
                                      (and (postgres-dialect-p)
                                           (eq (%pg-expr-val-kind it ec) :interval)))
                                  (= 0 (%pg-compare-interval-strings (sql-to-text lv) (sql-to-text rv2)))
                                  (= 0 (sql-value-compare lv rv2 coll)))
                          (setq found t)))))))))))
    (cond
      (empty (if notp 1 0))
      ((sql-null-p v) +sql-null+)
      (found (if notp 0 1))
      (has-null +sql-null+)
      (t (if notp 1 0))))))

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
                           (quantified-expr-p x)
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
         (need-right (or (eq jtype :right) (eq jtype :full)))
         (need-left (or (eq jtype :left) (eq jtype :full)))
         (single-key (null (cdr keys)))
         (sk-l (when single-key (car (car keys))))
         (sk-r (when single-key (cdr (car keys))))
         (ht (make-hash-table :test 'equal :size (max 16 nr)))
         (residual-expr (when residual (compile-query-expr (make-and-list residual) groups db)))
         (res-frame (when residual-expr (make-reusable-frame groups)))
         (res-ec (when residual-expr
                   (make-ectx :frame res-frame :outers outers :db db :params params)))
         (acc nil))
    (if need-right
        (let ((rrowv (coerce rrows 'vector))
              (rmatched (make-array nr :initial-element nil))
              (null-left (make-null-vector lwidth))
              (null-right (make-null-vector rwidth)))
          ;; Build right rows in reverse order so each bucket is already in forward order.
          (do ((i (1- nr) (1- i)))
              ((< i 0))
            (let ((rr (aref rrowv i)))
              (if single-key
                  (let ((v (aref rr sk-r)))
                    (unless (sql-null-p v)
                      (let ((k (if (integerp v) v (sql-value-key v))))
                        (push (cons i rr) (gethash k ht)))))
                  (multiple-value-bind (k ok) (join-key rr keys nil)
                    (when ok (push (cons i rr) (gethash k ht)))))))
          ;; Probe side: the left source, in order
          (dolist (lr lrows)
            (let ((matched nil)
                  (bucket (if single-key
                              (let ((v (aref lr sk-l)))
                                (unless (sql-null-p v)
                                  (gethash (if (integerp v) v (sql-value-key v)) ht)))
                              (multiple-value-bind (k ok) (join-key lr keys t)
                                (when ok (gethash k ht))))))
              (dolist (pair bucket)
                (let ((combined (concat-rows lr (cdr pair))))
                  (when (or (null residual-expr)
                            (progn
                              (fill-reusable-frame res-frame combined)
                              (sql-truthy-p (eval-expr residual-expr res-ec))))
                    (setq matched t)
                    (setf (aref rmatched (car pair)) t)
                    (push combined acc))))
              (when (and need-left (not matched))
                (push (concat-rows lr null-right) acc))))
          ;; Unmatched right rows, in right-source order
          (dotimes (i nr)
            (unless (aref rmatched i)
              (push (concat-rows null-left (aref rrowv i)) acc)))
          (nreverse acc))
        ;; Fast path for :inner and :left joins: no rmatched array, no (cons i rr) wrappers.
        (let ((null-right (when need-left (make-null-vector rwidth))))
          (dolist (rr (reverse rrows))
            (if single-key
                (let ((v (aref rr sk-r)))
                  (unless (sql-null-p v)
                    (let ((k (if (integerp v) v (sql-value-key v))))
                      (push rr (gethash k ht)))))
                (multiple-value-bind (k ok) (join-key rr keys nil)
                  (when ok (push rr (gethash k ht))))))
          (dolist (lr lrows)
            (let ((matched nil)
                  (bucket (if single-key
                              (let ((v (aref lr sk-l)))
                                (unless (sql-null-p v)
                                  (gethash (if (integerp v) v (sql-value-key v)) ht)))
                              (multiple-value-bind (k ok) (join-key lr keys t)
                                (when ok (gethash k ht))))))
              (dolist (rr bucket)
                (let ((combined (concat-rows lr rr)))
                  (when (or (null residual-expr)
                            (progn
                              (fill-reusable-frame res-frame combined)
                              (sql-truthy-p (eval-expr residual-expr res-ec))))
                    (setq matched t)
                    (push combined acc))))
              (when (and need-left (not matched))
                (push (concat-rows lr null-right) acc))))
          (nreverse acc)))))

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

(defun rsource-column-position (groups name &optional orig-map)
  "Absolute column position of NAME inside the rows described by GROUPS.
A merged USING column wins over the per-table copies.  When ORIG-MAP is
supplied, synthetic implicit rowid/_rowid_/oid columns absent from ORIG-MAP
are ignored.  Returns (values POS T), or (values NIL NIL) when NAME is not
present exactly once."
  (let ((pos 0)
        (merged nil)
        (matches 0)
        (hit nil))
    (dolist (g groups)
      (let* ((names (cdr g))
             (orig (and orig-map (gethash names orig-map)))
             (search-names (or orig names))
             (n (length search-names))
             (found nil))
        (dotimes (k n)
          (when (string= (aref search-names k) name) (setq found k) (return)))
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
  "Equi-join key positions (LEFT-POS . RIGHT-POS) for JOIN ... USING (USING).
Excludes synthetic implicit rowid/_rowid_/oid columns recorded in
*IMPLICIT-ROWID-ORIG-COLS* so JOIN ... USING (rowid) matches SQLite."
  (let* ((keys nil)
         (raw-map (and (boundp '*implicit-rowid-orig-cols*)
                       (symbol-value '*implicit-rowid-orig-cols*)))
         (orig-map (and raw-map (> (hash-table-count raw-map) 0) raw-map)))
    (dolist (c using (nreverse keys))
      (multiple-value-bind (lp lok) (rsource-column-position (rsource-groups l) c orig-map)
        (multiple-value-bind (rp rok) (rsource-column-position (rsource-groups r) c orig-map)
          (unless (and lok rok)
            (error 'sql-runtime-error :code "42703"
                   :message (format nil "cannot join using column ~A - column not present in both tables"
                                    c)))
          (push (cons lp rp) keys))))))

(defvar *using-group-span-map* (make-hash-table :test 'eq)
  "Maps a JOIN ... USING synthetic group cons to the count of preceding left+right groups.")

(defun add-using-group (rows lwidth lgroups rgroups using keys)
  "Extend joined ROWS with the COALESCE values of the USING columns.
KEYS are the (LEFT-POS . RIGHT-POS) column positions of USING.  Returns
(values NEW-ROWS NEW-GROUPS), NEW-GROUPS being LGROUPS and RGROUPS followed by
the synthetic merged column group."
  (let ((names (coerce using 'vector))
        (n (length using))
        (positions (coerce keys 'vector))
        (new-rows nil)
        (ugrp nil))
    (dolist (row rows)
      (let ((merged (make-array n)))
        (dotimes (i n)
          (let* ((lv (aref row (car (aref positions i))))
                 (rv (aref row (+ lwidth (cdr (aref positions i))))))
            (setf (aref merged i) (if (sql-null-p lv) rv lv))))
        (push (concat-rows row merged) new-rows)))
    (setq ugrp (cons *using-group-alias* names))
    (when (>= (hash-table-count *using-group-span-map*) 4096)
      (clrhash *using-group-span-map*))
    (setf (gethash ugrp *using-group-span-map*) (+ (length lgroups) (length rgroups)))
    (values (nreverse new-rows)
            (append lgroups rgroups (list ugrp)))))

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
;;;; pg_catalog & information_schema: PostgreSQL introspection virtual tables
;;;; ---------------------------------------------------------------------------
;;;
;;; These are virtual tables: they exist only for reads, are derived from the
;;; live catalog on every query (so newly created tables, views and indexes show
;;; up immediately). `pg_catalog' tables are addressed either as
;;; `pg_catalog.NAME' or unqualified; `information_schema' tables require the
;;; `information_schema.' schema qualifier.

(defparameter *pg-type-catalog*
  ;; (oid typname typnamespace typtype typbasetype typcategory typlen typbyval typelem typarray)
  '((16   "bool"        11 "b" 0 "B"  1 1 0 1000)
    (17   "bytea"       11 "b" 0 "U" -1 0 0 1001)
    (20   "int8"        11 "b" 0 "N"  8 1 0 1016)
    (21   "int2"        11 "b" 0 "N"  2 1 0 1005)
    (23   "int4"        11 "b" 0 "N"  4 1 0 1007)
    (25   "text"        11 "b" 0 "S" -1 0 0 1009)
    (700  "float4"      11 "b" 0 "N"  4 1 0 1021)
    (701  "float8"      11 "b" 0 "N"  8 1 0 1022)
    (705  "unknown"     11 "p" 0 "X" -2 0 0    0)
    (1042 "bpchar"      11 "b" 0 "S" -1 0 0 1014)
    (1043 "varchar"     11 "b" 0 "S" -1 0 0 1015)
    (1082 "date"        11 "b" 0 "D"  4 1 0 1182)
    (1083 "time"        11 "b" 0 "D"  8 1 0 1183)
    (1114 "timestamp"   11 "b" 0 "D"  8 1 0 1115)
    (1184 "timestamptz" 11 "b" 0 "D"  8 1 0 1185)
    (1700 "numeric"     11 "b" 0 "N" -1 0 0 1231))
  "pg_catalog.pg_type rows as (oid typname typnamespace typtype typbasetype
typcategory typlen typbyval typelem typarray).")

(defparameter *pg-am-catalog*
  '((2 "heap") (403 "btree"))
  "pg_catalog.pg_am contents as (oid amname) pairs.")

(defparameter *pg-namespace-catalog*
  '((11 "pg_catalog" 10) (2200 "public" 10) (13441 "information_schema" 10))
  "pg_catalog.pg_namespace contents as (oid nspname nspowner) triples.")

(defparameter *pg-default-settings*
  '(("DateStyle" "ISO, MDY")
    ("TimeZone" "UTC")
    ("client_encoding" "UTF8")
    ("is_superuser" "on")
    ("max_connections" "100")
    ("search_path" "public")
    ("server_encoding" "UTF8")
    ("server_version" "15.0")
    ("server_version_num" "150000")
    ("standard_conforming_strings" "on"))
  "Baseline pg_catalog.pg_settings (name setting) pairs.")

(defparameter *pg-catalog-table-names*
  '("pg_class" "pg_namespace" "pg_type" "pg_am"
    "pg_attribute" "pg_attrdef" "pg_collation" "pg_database" "pg_index" "pg_policy"
    "pg_statistic_ext" "pg_constraint" "pg_trigger" "pg_inherits"
    "pg_publication" "pg_publication_namespace" "pg_publication_rel"
    "pg_publication_tables" "generate_series" "pg_settings"
    "pg_roles" "pg_user"
    "pg_tables" "pg_views" "pg_indexes")
  "Virtual tables this build serves under the pg_catalog schema.")

(defparameter *information-schema-table-names*
  '("schemata" "tables" "columns" "views")
  "Virtual tables this build serves under the information_schema schema.")

(defparameter *pg-gs-prefix* "__asql_gs__")
(defparameter *pg-gs-max-rows* 10000000
  "Safety ceiling for eagerly materialized generate_series() row sets.")

(defun %pg-gs-ascii-digits-p (s start)
  (and (< start (length s))
       (loop for i from start below (length s)
             for ch = (char s i)
             always (char<= #\0 ch #\9))))

(defun %pg-gs-decode-token (tok)
  "Strictly decode a generate_series encoded token.
Returns (values decoded-value ok-p)."
  (cond
    ((string-equal tok "null")
     (values :null t))
    ((= (length tok) 0)
     (values nil nil))
    (t
     (let* ((first (char tok 0))
            (neg (or (char= first #\n) (char= first #\N)))
            (start (if neg 1 0)))
       (if (%pg-gs-ascii-digits-p tok start)
           (let ((n (parse-integer tok :start start :junk-allowed nil)))
             (values (if neg (- n) n) t))
           (values nil nil))))))

(defun %pg-gs-parse-encoded (name)
  "Parse __asql_gs__<start>_<stop>_<step>.
Returns (values start stop step ok-p)."
  (if (and (postgres-dialect-p)
           (stringp name)
           (> (length name) (length *pg-gs-prefix*))
           (string-equal name *pg-gs-prefix* :end1 (length *pg-gs-prefix*)))
      (let* ((body (subseq name (length *pg-gs-prefix*)))
             (p1 (position #\_ body))
             (p2 (and p1 (position #\_ body :start (1+ p1))))
             (p3 (and p2 (position #\_ body :start (1+ p2)))))
        (if (and p1 p2 (not p3))
            (multiple-value-bind (start ok1) (%pg-gs-decode-token (subseq body 0 p1))
              (multiple-value-bind (stop ok2) (%pg-gs-decode-token (subseq body (1+ p1) p2))
                (multiple-value-bind (step ok3) (%pg-gs-decode-token (subseq body (1+ p2)))
                  (if (and ok1 ok2 ok3)
                      (values start stop step t)
                      (values nil nil nil nil)))))
            (values nil nil nil nil)))
      (values nil nil nil nil)))

(defun %pg-gs-encoded-name-p (name)
  (multiple-value-bind (start stop step ok) (%pg-gs-parse-encoded name)
    (declare (ignore start stop step))
    ok))

(defun %pg-gs-rows-from-encoded (name)
  "Decode __asql_gs__<start>_<stop>_<step> and return (values '(\"generate_series\") ROWS)."
  (multiple-value-bind (start stop step ok) (%pg-gs-parse-encoded name)
    (unless ok
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "no such table: pg_catalog.~A" name)))
    (cond
      ((or (eq start :null) (eq stop :null) (eq step :null))
       (values '("generate_series") nil))
      ((zerop step)
       (error 'sql-runtime-error :code "22023"
              :message "step size cannot equal zero"))
      (t
       (let ((count (if (or (and (> step 0) (> start stop))
                            (and (< step 0) (< start stop)))
                        0
                        (1+ (truncate (- stop start) step)))))
         (when (> count *pg-gs-max-rows*)
           (error 'sql-unsupported-error :code "0A000"
                  :message (format nil "generate_series range exceeds materialization limit (~D rows)"
                                   *pg-gs-max-rows*)))
         (let ((rows nil)
               (cur start))
           (dotimes (_ count)
             (declare (ignore _))
             (push (vector cur) rows)
             (incf cur step))
           (values '("generate_series") (nreverse rows))))))))

(defun pg-catalog-name-p (name)
  (and (stringp name)
       (or (%pg-gs-encoded-name-p name)
           (member (string-downcase name) *pg-catalog-table-names* :test #'string=))
       t))

(defun pg-catalog-ref-p (schema name)
  "True when (SCHEMA . NAME) addresses a virtual pg_catalog table."
  (and (pg-catalog-name-p name)
       (or (null schema) (string-equal schema "pg_catalog"))
       t))

(defun information-schema-name-p (name)
  (and (stringp name)
       (member (string-downcase name) *information-schema-table-names* :test #'string=)
       t))

(defun information-schema-ref-p (schema name)
  "True when (SCHEMA . NAME) addresses a virtual information_schema table."
  (and (stringp schema)
       (string-equal schema "information_schema")
       (information-schema-name-p name)
       t))

(defun pg-real-schema-name-p (schema)
  "True when SCHEMA may name a user table (unqualified or the public schema)."
  (or (null schema) (string= schema "public")))

(defun pg-class-oid (relkind name)
  "Stable deterministic OID in [16384, 2147483647] derived from RELKIND and NAME.
Uses FNV-1a 32-bit so adding or dropping other relations never shifts OIDs."
  (let ((key (concatenate 'string relkind ":" name))
        (h 2166136261))
    (dotimes (i (length key))
      (setf h (logand #xffffffff (logxor h (char-code (char key i)))))
      (setf h (logand #xffffffff (* h 16777619))))
    (+ 16384 (mod h (- 2147483647 16384)))))

(defparameter *pg-catalog-relname-oids*
  '(("pg_class" . 1259)
    ("pg_type" . 1247)
    ("pg_attribute" . 1249)
    ("pg_namespace" . 2615)
    ("pg_constraint" . 2606)
    ("pg_index" . 2610)
    ("pg_attrdef" . 2604)
    ("pg_trigger" . 2620)
    ("pg_inherits" . 2611)
    ("pg_proc" . 1255)
    ("pg_database" . 1262)
    ("pg_am" . 2601)
    ("pg_collation" . 3456)
    ("pg_policy" . 3256)
    ("pg_statistic_ext" . 3381)
    ("pg_publication" . 6104)
    ("pg_publication_rel" . 6106)
    ("pg_publication_namespace" . 6237))
  "Canonical PostgreSQL 17.12 pg_catalog relation OIDs.")

(defun %pg-regclass-type-name-p (ty)
  (and (stringp ty)
       (let ((s (pg-trim-ws ty)))
         (or (string-equal s "regclass")
             (string-equal s "pg_catalog.regclass")))))

(defun %pg-oid-type-name-p (ty)
  (and (stringp ty)
       (let ((s (pg-trim-ws ty)))
         (or (string-equal s "oid")
             (string-equal s "pg_catalog.oid")))))

(defun %pg-regclass-unquote-part (raw)
  "Normalize one identifier part for regclass parsing (case-folds unquoted names)."
  (let* ((s (pg-trim-ws raw))
         (n (length s)))
    (when (= n 0)
      (error 'sql-runtime-error :code "42602" :message "invalid name syntax"))
    (if (and (>= n 2) (char= (char s 0) #\") (char= (char s (1- n)) #\"))
        (let ((out nil)
              (i 1)
              (end (1- n)))
          (loop while (< i end) do
            (let ((ch (char s i)))
              (cond
                ((char= ch #\")
                 (when (or (>= (1+ i) end) (char/= (char s (1+ i)) #\"))
                   (error 'sql-runtime-error :code "42602" :message "invalid name syntax"))
                 (push #\" out)
                 (incf i 2))
                (t (push ch out) (incf i)))))
          (when (null out)
            (error 'sql-runtime-error :code "42602" :message "invalid name syntax"))
          (coerce (nreverse out) 'string))
        (string-downcase s))))

(defun %pg-parse-regclass-ident (raw)
  "Parse optional schema-qualified relation name RAW into (VALUES schema relname)."
  (let* ((s (pg-trim-ws raw))
         (n (length s))
         (parts nil)
         (start 0)
         (in-q nil)
         (i 0))
    (when (= n 0)
      (error 'sql-runtime-error :code "42602" :message "invalid name syntax"))
    (loop while (< i n) do
      (let ((ch (char s i)))
        (cond
          ((char= ch #\")
           (if (and in-q (< (1+ i) n) (char= (char s (1+ i)) #\"))
               (incf i 2)
               (progn (setq in-q (not in-q)) (incf i))))
          ((and (not in-q) (char= ch #\.))
           (push (subseq s start i) parts)
           (setq start (1+ i))
           (incf i))
          (t (incf i)))))
    (when in-q
      (error 'sql-runtime-error :code "42602" :message "invalid name syntax"))
    (push (subseq s start n) parts)
    (let ((plist (nreverse parts)))
      (cond
        ((= (length plist) 1)
         (values nil (%pg-regclass-unquote-part (first plist))))
        ((= (length plist) 2)
         (values (%pg-regclass-unquote-part (first plist))
                 (%pg-regclass-unquote-part (second plist))))
        (t
         (error 'sql-runtime-error :code "42602" :message "invalid name syntax"))))))

(defun %pg-lookup-ht-relname (ht relkind name)
  (when ht
    (multiple-value-bind (val found) (gethash name ht)
      (declare (ignore val))
      (if found
          (values (pg-class-oid relkind name) name)
          (let ((hit nil))
            (maphash (lambda (k v)
                       (declare (ignore v))
                       (when (and (null hit) (string-equal k name))
                         (setq hit k)))
                     ht)
            (when hit
              (values (pg-class-oid relkind hit) hit)))))))

(defun %pg-resolve-regclass-name (raw db)
  "Resolve PostgreSQL relation name RAW to (VALUES oid canonical-name), raising 42P01/42602."
  (multiple-value-bind (schema name) (%pg-parse-regclass-ident raw)
    (flet ((find-catalog ()
             (let ((hit (assoc name *pg-catalog-relname-oids* :test #'string=)))
               (when hit
                 (return-from %pg-resolve-regclass-name
                   (values (cdr hit) (car hit))))))
           (find-temp ()
             (when db
               (multiple-value-bind (oid nm)
                   (%pg-lookup-ht-relname (asql-db-temp-tables db) "r" name)
                 (when oid
                   (return-from %pg-resolve-regclass-name (values oid nm))))
               (when (fboundp 'asql-db-temp-views)
                 (multiple-value-bind (oid nm)
                     (%pg-lookup-ht-relname (asql-db-temp-views db) "v" name)
                   (when oid
                     (return-from %pg-resolve-regclass-name (values oid nm)))))))
           (find-main ()
             (when db
               (multiple-value-bind (oid nm)
                   (%pg-lookup-ht-relname (asql-db-tables db) "r" name)
                 (when oid
                   (return-from %pg-resolve-regclass-name (values oid nm))))
               (multiple-value-bind (oid nm)
                   (%pg-lookup-ht-relname (asql-db-indexes db) "i" name)
                 (when oid
                   (return-from %pg-resolve-regclass-name (values oid nm))))
               (multiple-value-bind (oid nm)
                   (%pg-lookup-ht-relname (db-main-views db) "v" name)
                 (when oid
                   (return-from %pg-resolve-regclass-name (values oid nm)))))))
      (cond
        ((and schema (string= schema "pg_catalog")) (find-catalog))
        ((and schema (string= schema "pg_temp")) (find-temp))
        ((and schema (string= schema "public")) (find-main))
        (schema nil)
        (t (find-temp)
           (find-main)
           (find-catalog)))
      (error 'sql-runtime-error :code "42P01"
             :message (format nil "relation \"~A\" does not exist"
                              (pg-trim-ws raw))))))

(defun %pg-regclass-numeric-str-p (s)
  "True when trimmed string S is a decimal integer literal suitable for regclass OID input."
  (let* ((n (length s))
         (start (if (and (> n 0) (or (char= (char s 0) #\-) (char= (char s 0) #\+))) 1 0)))
    (and (> n start)
         (every #'digit-char-p (subseq s start)))))

(defun %pg-regclass->oid (v db)
  "Resolve PostgreSQL regclass input V to its numeric OID, raising 42P01/42602 as needed."
  (cond
    ((sql-null-p v) +sql-null+)
    ((integerp v) (pg-coerce-oid-int v))
    ((stringp v)
     (let ((trimmed (pg-trim-ws v)))
       (cond
         ((= (length trimmed) 0)
          (error 'sql-runtime-error :code "42602" :message "invalid name syntax"))
         ((%pg-regclass-numeric-str-p trimmed)
          (pg-parse-oid trimmed))
         (t
          (nth-value 0 (%pg-resolve-regclass-name trimmed db))))))
    (t (sql-cast-pg v "OID"))))

(defun %pg-oid->regclass (v db)
  "Resolve a PostgreSQL relation OID (or text relation name) to a regclass name."
  (cond
    ((sql-null-p v) +sql-null+)
    (t
     (let* ((trimmed (when (stringp v) (pg-trim-ws v)))
            (oid (cond ((integerp v) (pg-coerce-oid-int v))
                       ((and trimmed (%pg-regclass-numeric-str-p trimmed))
                        (pg-parse-oid trimmed))
                       (t nil))))
       (cond
         ((and (null oid) (stringp v))
          (nth-value 1 (%pg-resolve-regclass-name v db)))
         ((null oid) (sql-to-text v))
         ((= oid 0) "-")
         (t
          (or (car (rassoc oid *pg-catalog-relname-oids*))
              (and db
                   (or (dolist (n (pg-sorted-table-names db))
                         (when (= (pg-class-oid "r" n) oid) (return n)))
                       (let ((tt (asql-db-temp-tables db))
                             (hit nil))
                         (when tt
                           (maphash (lambda (n tbl)
                                      (declare (ignore tbl))
                                      (when (and (null hit) (= (pg-class-oid "r" n) oid))
                                        (setq hit n)))
                                    tt))
                         hit)
                       (dolist (n (pg-sorted-index-names db))
                         (when (= (pg-class-oid "i" n) oid) (return n)))
                       (dolist (n (pg-sorted-view-names db))
                         (when (= (pg-class-oid "v" n) oid) (return n)))))
              (sql-to-text oid))))))))

(defun pg-format-type-name (typname)
  "Format a pg_type.typname the way PostgreSQL's format_type(oid, -1) does."
  (cond ((string= typname "bool") "boolean")
        ((string= typname "int2") "smallint")
        ((string= typname "int4") "integer")
        ((string= typname "int8") "bigint")
        ((string= typname "float4") "real")
        ((string= typname "float8") "double precision")
        ((string= typname "varchar") "character varying")
        ((string= typname "bpchar") "character")
        ((string= typname "time") "time without time zone")
        ((string= typname "timestamptz") "timestamp with time zone")
        ((string= typname "timestamp") "timestamp without time zone")
        (t typname)))

(defun pg-type-oid-for-declared-type (type-name)
  "Map a column's declared SQL type string to a pg_type OID."
  (if (or (null type-name) (= (length type-name) 0))
      25
      (let* ((lc (string-downcase (string-trim '(#\Space #\Tab) type-name)))
             (paren (position #\( lc))
             (base (if paren (string-trim '(#\Space #\Tab) (subseq lc 0 paren)) lc)))
        (cond ((or (string= base "bool") (string= base "boolean")) 16)
              ((or (string= base "blob") (string= base "bytea")) 17)
              ((or (string= base "bigint") (string= base "int8")) 20)
              ((or (string= base "smallint") (string= base "int2")) 21)
              ((or (string= base "int") (string= base "integer")
                   (string= base "int4") (string= base "serial")) 23)
              ((or (string= base "text") (string= base "clob")) 25)
              ((or (string= base "real") (string= base "float4")) 700)
              ((or (string= base "double") (string= base "double precision")
                   (string= base "float8") (string= base "float")) 701)
              ((or (string= base "char") (string= base "character")
                   (string= base "bpchar")) 1042)
              ((or (string= base "varchar") (string= base "character varying")) 1043)
              ((string= base "date") 1082)
              ((string= base "time") 1083)
              ((or (string= base "timestamp") (string= base "datetime")) 1114)
              ((or (string= base "timestamptz")
                   (string= base "timestamp with time zone")) 1184)
              ((or (string= base "numeric") (string= base "decimal")) 1700)
              (t 25)))))

(defun pg-info-schema-type-name (type-name)
  "Format a column's declared SQL type for information_schema.columns.data_type."
  (let* ((oid (pg-type-oid-for-declared-type type-name))
         (entry (assoc oid *pg-type-catalog*)))
    (if entry (pg-format-type-name (second entry)) "text")))

(defun pg-sorted-table-names (db)
  (let ((names nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k names)) (asql-db-tables db))
    (sort names #'string<)))

(defun pg-sorted-index-names (db)
  (let ((names nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k names)) (asql-db-indexes db))
    (sort names #'string<)))

(defun pg-sorted-view-names (db)
  (let ((names nil))
    (maphash (lambda (k v) (declare (ignore v)) (push k names)) (db-main-views db))
    (sort names #'string<)))

(defun pg-table-has-index-p (db tname)
  (let ((found nil))
    (maphash (lambda (k idx)
               (declare (ignore k))
               (when (string= (asql-index-table idx) tname)
                 (setq found t)))
             (asql-db-indexes db))
    found))

(defun pg-table-check-count (tbl)
  (let ((cnt (length (asql-table-checks tbl)))
        (cols (asql-table-columns tbl)))
    (dotimes (i (length cols) cnt)
      (incf cnt (length (colinfo-checks (aref cols i)))))))

(defun pg-class-rows (db)
  "Dynamic pg_catalog.pg_class rows with stable deterministic OIDs."
  (let ((rows nil))
    ;; Built-in pg_class self-row (canonical PostgreSQL RelationRelationId = 1259).
    (push (vector 1259 "pg_class" 11 10 "r" 0 0 "p" 1 0 2
                  0 0 0 0 0 0 0 "d" 0)
          rows)
    (dolist (n (pg-sorted-table-names db))
      (let* ((tbl (gethash n (asql-db-tables db)))
             (nrows (length (asql-table-rows tbl)))
             (pages (ceiling nrows 100)))
        (push (vector (pg-class-oid "r" n) n 2200 10 "r" nrows pages "p"
                      (if (pg-table-has-index-p db n) 1 0)
                      (pg-table-check-count tbl)
                      2
                      0 0 0 0 0 0 0 "d" 0)
              rows)))
    (dolist (n (pg-sorted-index-names db))
      (let* ((idx (gethash n (asql-db-indexes db)))
             (nrows (length (asql-index-entries idx))))
        (push (vector (pg-class-oid "i" n) n 2200 10 "i" nrows 1 "p" 0 0 403
                      0 0 0 0 0 0 0 "d" 0)
              rows)))
    (dolist (n (pg-sorted-view-names db))
      (push (vector (pg-class-oid "v" n) n 2200 10 "v" 0 0 "p" 0 0 0
                    0 0 0 0 0 0 0 "d" 0)
            rows))
    (nreverse rows)))

(defun pg-attribute-rows (db)
  "Dynamic pg_catalog.pg_attribute rows for live table columns."
  (let ((rows nil))
    (dolist (tname (pg-sorted-table-names db))
      (let* ((tbl (gethash tname (asql-db-tables db)))
             (oid (pg-class-oid "r" tname))
             (cols (asql-table-columns tbl)))
        (dotimes (i (length cols))
          (let ((c (aref cols i)))
            (push (vector oid
                          (colinfo-name c)
                          (pg-type-oid-for-declared-type (colinfo-type c))
                          (1+ i)
                          (if (or (colinfo-not-null c) (colinfo-primary-key c)) 1 0)
                          0
                          -1 0 0 "" "")
                  rows)))))
    (nreverse rows)))

(defun pg-settings-rows (db)
  "Dynamic pg_catalog.pg_settings rows merging defaults with live session settings."
  (let ((ht (make-hash-table :test 'equal))
        (names nil))
    (dolist (pair *pg-default-settings*)
      (setf (gethash (first pair) ht) (second pair)))
    (when (asql-db-settings db)
      (maphash (lambda (k v)
                 (setf (gethash k ht) (if (stringp v) v (sql-to-text v))))
               (asql-db-settings db)))
    (maphash (lambda (k v) (declare (ignore v)) (push k names)) ht)
    (mapcar (lambda (k) (vector k (gethash k ht)))
            (sort names #'string<))))

(defun pg-indexes-rows (db)
  "Dynamic pg_catalog.pg_indexes rows."
  (let ((rows nil))
    (dolist (iname (pg-sorted-index-names db))
      (let* ((idx (gethash iname (asql-db-indexes db)))
             (tname (asql-index-table idx))
             (cols-raw (asql-index-columns idx))
             (cols (if (vectorp cols-raw) (vec-to-list cols-raw) cols-raw))
             (def (format nil "CREATE ~AINDEX ~A ON ~A (~{~A~^, ~})"
                          (if (asql-index-unique idx) "UNIQUE " "")
                          iname tname cols)))
        (push (vector "public" tname iname def) rows)))
    (nreverse rows)))

(defun pg-catalog-table (db name)
  "Return (values COLUMN-NAMES ROWS) for the virtual pg_catalog table NAME (or NIL)."
  (let ((lc (string-downcase name)))
    (cond
      ((string= lc "pg_type")
       (values '("oid" "typname" "typnamespace" "typtype" "typbasetype"
                 "typcategory" "typlen" "typbyval" "typelem" "typarray" "typcollation")
               (mapcar (lambda (row) (list-to-vec (append row '(0)))) *pg-type-catalog*)))
      ((string= lc "pg_am")
       (values '("oid" "amname")
               (mapcar (lambda (p) (vector (first p) (second p)))
                       *pg-am-catalog*)))
      ((string= lc "pg_namespace")
       (values '("oid" "nspname" "nspowner")
               (mapcar (lambda (p) (vector (first p) (second p) (third p)))
                       *pg-namespace-catalog*)))
      ((string= lc "pg_class")
       (values '("oid" "relname" "relnamespace" "relowner" "relkind"
                 "reltuples" "relpages" "relpersistence" "relhasindex" "relchecks" "relam"
                 "relhasrules" "relhastriggers" "relrowsecurity" "relforcerowsecurity"
                 "relispartition" "reltablespace" "reloftype" "relreplident" "reltoastrelid")
               (pg-class-rows db)))
      ((string= lc "pg_attribute")
       (values '("attrelid" "attname" "atttypid" "attnum" "attnotnull" "attisdropped"
                 "atttypmod" "atthasdef" "attcollation" "attidentity" "attgenerated")
               (pg-attribute-rows db)))
      ((string= lc "pg_attrdef")
       (values '("adrelid" "adnum" "adbin") nil))
      ((string= lc "pg_collation")
       (values '("oid" "collname") (list (vector 100 "default"))))
      ((string= lc "pg_policy")
       (values '("polname" "polpermissive" "polroles" "polqual" "polwithcheck" "polcmd" "polrelid")
               nil))
      ((string= lc "pg_statistic_ext")
       (values '("oid" "stxrelid" "stxnamespace" "stxname" "stxkind" "stxkeys" "stxexprs" "stxstattarget")
               nil))
      ((string= lc "pg_constraint")
       (values '("oid" "conname" "connamespace" "contype" "condeferrable" "condeferred"
                 "convalidated" "conrelid" "contypid" "conindid" "conparentid" "confrelid"
                 "conkey" "confkey" "consrc" "conislocal" "coninhcount")
               nil))
      ((string= lc "pg_trigger")
       (values '("oid" "tgrelid" "tgname" "tgfoid" "tgtype" "tgenabled" "tgisinternal" "tgconstrrelid")
               nil))
      ((string= lc "pg_inherits")
       (values '("inhrelid" "inhparent" "inhseqno") nil))
      ((string= lc "pg_publication_tables")
       (values '("pubname" "schemaname" "tablename") nil))
      ((string= lc "pg_publication")
       (values '("oid" "pubname" "puballtables") nil))
      ((string= lc "pg_publication_namespace")
       (values '("pnpubid" "pnnspid") nil))
      ((string= lc "pg_publication_rel")
       (values '("prpubid" "prrelid" "prqual" "prattrs") nil))
      ((%pg-gs-encoded-name-p lc)
       (%pg-gs-rows-from-encoded lc))
      ((string= lc "generate_series")
       (values '("generate_series") nil))
      ((string= lc "pg_database")
       (values '("oid" "datname" "datdba" "encoding" "datlocprovider"
                 "datcollate" "datctype" "daticulocale" "datacl" "dattablespace")
               (list (vector 13442 "arterial" 10 6 "c"
                             "en_US.UTF-8" "en_US.UTF-8" +sql-null+ +sql-null+ 1663))))
      ((string= lc "pg_index")
       (values '("indexrelid" "indrelid" "indisunique" "indisprimary" "indkey"
                 "indisclustered" "indisvalid" "indisreplident" "indnullsnotdistinct")
               (let ((rows nil))
                 (dolist (iname (pg-sorted-index-names db))
                   (let* ((idx (gethash iname (asql-db-indexes db)))
                          (tname (asql-index-table idx)))
                     (push (vector (pg-class-oid "i" iname)
                                   (pg-class-oid "r" tname)
                                   (if (asql-index-unique idx) 1 0)
                                   0
                                   "1"
                                   0 1 0 0)
                           rows)))
                 (nreverse rows))))
      ((string= lc "pg_settings")
       (values '("name" "setting")
               (pg-settings-rows db)))
      ((or (string= lc "pg_roles") (string= lc "pg_user"))
       (values '("oid" "rolname" "rolsuper" "rolcanlogin"
                 "rolinherit" "rolcreaterole" "rolcreatedb"
                 "rolconnlimit" "rolvaliduntil" "rolreplication" "rolbypassrls")
               (list (vector 10 "postgres" 1 1 1 1 1 -1 +sql-null+ 1 1))))
      ((string= lc "pg_tables")
       (values '("schemaname" "tablename" "tableowner")
               (mapcar (lambda (n) (vector "public" n "postgres"))
                       (pg-sorted-table-names db))))
      ((string= lc "pg_views")
       (values '("schemaname" "viewname" "viewowner" "definition")
               (mapcar (lambda (n)
                         (let ((v (gethash n (db-main-views db))))
                           (vector "public" n "postgres"
                                   (or (asql-view-query-text v) ""))))
                       (pg-sorted-view-names db))))
      ((string= lc "pg_indexes")
       (values '("schemaname" "tablename" "indexname" "indexdef")
               (pg-indexes-rows db)))
      (t (values nil nil)))))

(defun information-schema-table (db name)
  "Return (values COLUMN-NAMES ROWS) for the virtual information_schema table NAME (or NIL)."
  (let ((lc (string-downcase name)))
    (cond
      ((string= lc "schemata")
       (values '("catalog_name" "schema_name" "schema_owner")
               (list (vector "arterial" "public" "postgres")
                     (vector "arterial" "pg_catalog" "postgres")
                     (vector "arterial" "information_schema" "postgres"))))
      ((string= lc "tables")
       (let ((rows nil))
         (dolist (n (pg-sorted-table-names db))
           (push (vector "arterial" "public" n "BASE TABLE") rows))
         (dolist (n (pg-sorted-view-names db))
           (push (vector "arterial" "public" n "VIEW") rows))
         (values '("table_catalog" "table_schema" "table_name" "table_type")
                 (sort rows #'string< :key (lambda (r) (aref r 2))))))
      ((string= lc "columns")
       (let ((rows nil))
         (dolist (tname (pg-sorted-table-names db))
           (let* ((tbl (gethash tname (asql-db-tables db)))
                  (cols (asql-table-columns tbl)))
             (dotimes (i (length cols))
               (let ((c (aref cols i)))
                 (push (vector "arterial"
                               "public"
                               tname
                               (colinfo-name c)
                               (1+ i)
                               (if (or (colinfo-not-null c) (colinfo-primary-key c))
                                   "NO" "YES")
                               (pg-info-schema-type-name (colinfo-type c)))
                       rows)))))
         (values '("table_catalog" "table_schema" "table_name" "column_name"
                   "ordinal_position" "is_nullable" "data_type")
                 (nreverse rows))))
      ((string= lc "views")
       (values '("table_catalog" "table_schema" "table_name" "view_definition")
               (mapcar (lambda (n)
                         (let ((v (gethash n (db-main-views db))))
                           (vector "arterial" "public" n
                                   (or (asql-view-query-text v) ""))))
                       (pg-sorted-view-names db))))
      (t (values nil nil)))))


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

(defun %pg-expand-star-using-order (groups)
  "Expand unqualified `*' in PostgreSQL mode so each JOIN ... USING places its
merged USING columns first (in USING list order), followed by remaining left and
right columns of that join."
  (let ((stack nil)
        (gidx 0))
    (dolist (g groups)
      (cond
        ((using-group-p g)
         (let* ((names (cdr g))
                (n (length names))
                (span (or (gethash g *using-group-span-map*) gidx))
                (scope-start (max 0 (- gidx span)))
                (popped nil)
                (merged-items nil)
                (rest-items nil))
           (loop while (and stack (>= (caar stack) scope-start))
                 do (push (pop stack) popped))
           (dotimes (ci n)
             (push (cons (make-colref-node :gi gidx :ci ci) (aref names ci))
                   merged-items))
           (dolist (entry popped)
             (dolist (item (cdr entry))
               (unless (find (cdr item) names :test #'string-equal)
                 (push item rest-items))))
           (push (cons scope-start (append (nreverse merged-items) (nreverse rest-items)))
                 stack)))
        (t
         (let* ((names (cdr g))
                (n (length names))
                (items nil))
           (dotimes (i n)
             (push (cons (make-colref-node :gi gidx :ci i) (aref names i)) items))
           (push (cons gidx (nreverse items)) stack))))
      (incf gidx))
    (let ((out nil))
      (dolist (entry (nreverse stack))
        (dolist (item (cdr entry))
          (push item out)))
      (nreverse out))))

(defun expand-projection (items groups)
  "Expand `*` / `t.*` items.  Returns an alist of (EXPR . OUTPUT-NAME).
An unqualified `*` reports each JOIN ... USING merged column once: in PostgreSQL
mode, USING columns appear first per join; in SQLite mode, at first copy."
  (let ((out nil)
        (pg-p (postgres-dialect-p))
        (merged (collect-using-merged groups)))
    (dolist (it items (nreverse out))
      (let ((e (select-item-expr it)))
        (if (star-expr-p e)
            (let ((tbl (star-expr-table e)))
              (if (and pg-p (null tbl))
                  (dolist (pair (%pg-expand-star-using-order groups))
                    (push pair out))
                  (let ((emitted (make-hash-table :test 'equal))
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
                        (incf gidx))))))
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
          (t (let ((c (if (and coll (string-equal coll "__PG_INTERVAL__"))
                          (handler-case
                              (%pg-compare-interval-strings (sql-to-text a) (sql-to-text b))
                            (sql-runtime-error () (sql-value-compare a b nil)))
                          (sql-value-compare a b coll))))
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

(defun sort-records (records outnames order-items db params outers &optional groups)
  (let ((pairs nil)
        (colls (mapcar (lambda (oi) (expr-collation-name (order-item-expr oi) db groups))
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
  "Rows of TBL worth testing against WHERE (values ROWS T), or (values NIL NIL).
Combines all single-column range bounds (e.g. `k >= lo AND k < hi') into a
single [start, end) binary search on the sorted bucket vector."
  (let ((cnames (table-col-name-vec tbl))
        (bounds (make-hash-table :test 'eql))
        (bound-cols nil))
    (dolist (c (conjuncts where))
      ;; --- one comparison against a constant -------------------------------
      (when (binary-expr-p c)
        (let ((hit (index-cmp-hit c cnames alias)))
          (when (and hit
                     (let ((ci (aref (asql-table-columns tbl) (first hit))))
                       (and (string= (colinfo-collation ci) "BINARY")
                            (not (and (postgres-dialect-p)
                                      (%pg-interval-type-name-p (colinfo-type ci)))))))
            (let ((v (index-const-value (third hit) db params)))
              ;; a constant that cannot be evaluated here falls back to the scan
              (unless (eq v :asql-index-bail)
                (let* ((colidx (first hit))
                       (op (second hit))
                       (caff (sql-type-affinity
                              (colinfo-type (aref (asql-table-columns tbl) colidx))))
                       (rhs-aff (expr-affinity (third hit) db)))
                  (multiple-value-bind (c-apply v-apply)
                      (sql-comparison-affinities caff rhs-aff)
                    (when c-apply (return-from index-lookup-rows (values nil nil)))
                    (when v-apply (setq v (sql-apply-affinity v v-apply))))
                  (if (eq op :eq)
                      (return-from index-lookup-rows
                        (values (index-eq-rows tbl colidx v) t))
                      (let ((entry (gethash colidx bounds)))
                        (unless entry
                          (setq entry (list nil nil nil nil))
                          (setf (gethash colidx bounds) entry)
                          (push colidx bound-cols))
                        ;; entry = (lo-val lo-strict hi-val hi-strict)
                        (cond
                          ((or (eq op :gt) (eq op :ge))
                           (let ((strict (eq op :gt)))
                             (when (or (null (first entry))
                                       (let ((cmp (sql-value-compare v (first entry))))
                                         (or (> cmp 0) (and (= cmp 0) strict (not (second entry))))))
                               (setf (first entry) v
                                     (second entry) strict))))
                          ((or (eq op :lt) (eq op :le))
                           (let ((strict (eq op :lt)))
                             (when (or (null (third entry))
                                       (let ((cmp (sql-value-compare v (third entry))))
                                         (or (< cmp 0) (and (= cmp 0) strict (not (fourth entry))))))
                               (setf (third entry) v
                                     (fourth entry) strict)))))))))))))
      ;; --- col BETWEEN low AND high ----------------------------------------
      (when (between-expr-p c)
        (multiple-value-bind (colidx lo hi) (index-between-hit c cnames alias)
          (when (and colidx
                     (let ((ci (aref (asql-table-columns tbl) colidx)))
                       (and (string= (colinfo-collation ci) "BINARY")
                            (not (and (postgres-dialect-p)
                                      (%pg-interval-type-name-p (colinfo-type ci)))))))
            (let ((lv (index-const-value lo db params))
                  (hv (index-const-value hi db params)))
              (when (or (eq lv :asql-index-bail) (eq hv :asql-index-bail))
                (return-from index-lookup-rows (values nil nil)))
              (let ((caff (sql-type-affinity
                           (colinfo-type (aref (asql-table-columns tbl) colidx))))
                    (laff (expr-affinity lo db))
                    (haff (expr-affinity hi db)))
                (multiple-value-bind (c-lo lo-apply)
                    (sql-comparison-affinities caff laff)
                  (multiple-value-bind (c-hi hi-apply)
                      (sql-comparison-affinities caff haff)
                    (when (or c-lo c-hi)
                      (return-from index-lookup-rows (values nil nil)))
                    (when lo-apply (setq lv (sql-apply-affinity lv lo-apply)))
                    (when hi-apply (setq hv (sql-apply-affinity hv hi-apply))))))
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
                                t))))))))))
    ;; Pick the tightest bounded column (prefer two-sided bounds).
    (let ((best-col nil) (best-entry nil) (best-span most-positive-fixnum))
      (dolist (colidx bound-cols)
        (let* ((entry (gethash colidx bounds))
               (lo (first entry)) (lo-s (second entry))
               (hi (third entry)) (hi-s (fourth entry))
               (sv (table-col-sorted tbl colidx)))
          (when sv
            (let* ((n (length sv))
                   (start (if lo (sorted-bucket-lower sv lo lo-s) 0))
                   (end (if hi (sorted-bucket-upper sv hi hi-s) n))
                   (span (max 0 (- end start))))
              (when (or (null best-col) (< span best-span))
                (setq best-col colidx
                      best-entry (list sv start end)
                      best-span span))))))
      (if best-col
          (values (sorted-bucket-rows (first best-entry) (second best-entry) (third best-entry)) t)
          (values nil nil)))))

(defun %op-temp-shadowed-p (db ref)
  "T when table-ref REF names explicit schema \"temp\" or is shadowed by a TEMP table/view."
  (when (table-ref-p ref)
    (let ((schema (asql.sql::table-ref-schema ref))
          (name (table-ref-name ref)))
      (or (and schema (string-equal schema "temp"))
          (and (or (null schema) (string= schema "") (string-equal schema "public"))
               (let ((tt (asql-db-temp-tables db))
                     (tv (asql-db-temp-views db)))
                 (or (and tt (> (hash-table-count tt) 0) (gethash name tt))
                     (and tv (> (hash-table-count tv) 0) (gethash name tv)))))))))

(defun index-source (db ref where params)
  "An RSOURCE reading single-table REF through the value index, or NIL."
  (when (and where (table-ref-p ref)
             (not (%op-temp-shadowed-p db ref))
             (not (cte-lookup (table-ref-name ref))))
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

(defstruct facc kind arg count total best overflow approx dec-ok dec-m dec-s)
(defstruct jagg-plan ltable rtable lalias ralias lwidth rwidth key-left
  key-right accs outnames where)

(defun fused-table-info (ref db)
  "For a plain base-table REF return (values TABLE ALIAS); otherwise NIL."
  (when (table-ref-p ref)
    (let ((name (table-ref-name ref))
          (schema (asql.sql::table-ref-schema ref))
          (alias (or (table-ref-alias ref) (table-ref-name ref))))
      (when (and (db-schema-visible-p db schema)
                 (not (%op-temp-shadowed-p db ref))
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
                (when (and plan (= (length keys) 1) (null residual)
                           (not (nocase-join-p (join-ref-on from) nil db)))
                  (let ((accs nil)
                        (outnames nil)
                        (ok t))
                    (dolist (it items)
                      (let* ((e (select-item-expr it))
                             (kind (fused-agg-kind e)))
                        (if (or (null kind)
                                (and (postgres-dialect-p)
                                     (first (func-expr-args e))
                                     (%pg-expr-val-kind
                                      (first (func-expr-args e))
                                      (%make-schema-ectx groups db))))
                            (setq ok nil)
                            (let ((arg (first (func-expr-args e))))
                              (push (make-facc :kind kind
                                               :arg (when arg (compile-query-expr arg groups db))
                                               :count 0
                                               :total +sql-null+
                                               :best +sql-null+
                                               :dec-ok (postgres-dialect-p)
                                               :dec-m 0
                                               :dec-s 0)
                                    accs)
                              (push (select-item-outname it) outnames)))))
                    (when (and ok accs)
                      (let ((w (stmt-select-where stmt)))
                        (make-jagg-plan
                         :ltable ltbl :rtable rtbl
                         :lalias lalias :ralias ralias
                         :lwidth lwidth :rwidth rwidth
                         :key-left (car (car keys))
                         :key-right (cdr (car keys))
                         :accs (nreverse accs)
                         :outnames (coerce (nreverse outnames) 'vector)
                         :where (when w (compile-query-expr w groups db)))))))))))))))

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
         (incf (facc-count a))
         (let ((n (sql-to-number v))
               (total (facc-total a)))
           (when (facc-dec-ok a)
             (multiple-value-bind (mn sn) (pg-number-decimal-parts n)
               (if mn
                   (multiple-value-bind (nm ns)
                       (pg-decimal-add-parts (facc-dec-m a) (facc-dec-s a) mn sn)
                     (setf (facc-dec-m a) nm
                           (facc-dec-s a) ns))
                   (setf (facc-dec-ok a) nil))))
           (cond
             ((integerp n)
              (cond
                ((sql-null-p total)
                 (setf (facc-total a) n))
                ((and (not (facc-overflow a))
                      (not (facc-approx a))
                      (integerp total))
                 (let ((s (+ total n)))
                   (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                       (setf (facc-total a) s)
                       (setf (facc-overflow a) t
                             (facc-total a) (float s 1.0d0)))))
                (t
                 (setf (facc-total a)
                       (+ (sql-to-float total) (float n 1.0d0))))))
             (t
              (setf (facc-approx a) t
                    (facc-total a) (if (sql-null-p total)
                                       (sql-to-float n)
                                       (+ (sql-to-float total)
                                          (sql-to-float n))))))))))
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
                            (%pg-eval-truthy-p (eval-expr where ec) where ec))
                    (dolist (a accs) (facc-update a ec))))))))
        (let* ((n (length accs))
               (vals (make-array n))
               (i 0))
          (dolist (a accs)
            (setf (aref vals i)
                  (case (facc-kind a)
                    (:sum
                     (when (and (facc-overflow a) (not (facc-approx a)))
                       (error 'sql-runtime-error :code "22003"
                              :message "integer overflow"))
                     (if (and (facc-approx a) (facc-dec-ok a) (> (facc-count a) 0))
                         (pg-decimal-parts-to-float (facc-dec-m a) (facc-dec-s a))
                         (facc-total a)))
                    (:min (facc-best a))
                    (:max (facc-best a))
                    (t (facc-count a))))
            (incf i))
          (values (jagg-plan-outnames plan) (list vals) t))))))

