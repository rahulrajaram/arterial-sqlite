(in-package #:asql.plan)
;;; Logical plan nodes & CLOS lowering (M1)
;;;
;;; Every node is a PLAN-NODE struct:
;;;   kind   -> keyword (:scan :filter :project :aggregate :distinct :sort :limit
;;;                    :join :alias :const :insert :update :delete :ddl :txn)
;;;   name   -> table / index / savepoint name (string or NIL)
;;;   alias  -> table alias (string or NIL)
;;;   inputs -> list of child PLAN-NODEs
;;;   info   -> plist of node specific properties
;;;
;;; Expression payloads in INFO are the AST expression nodes from ASQL.SQL.

(defstruct plan-node kind name alias inputs info)

(defun pnode (kind &key name alias inputs info)
  (make-plan-node :kind kind :name name :alias alias :inputs inputs :info info))

(defparameter *asql-missing* (list 'missing))

(defun plan-info (node key &optional default)
  (let ((v (getf (plan-node-info node) key *asql-missing*)))
    (if (eq v *asql-missing*) default v)))

(defun set-plan-info (node key value)
  (setf (getf (plan-node-info node) key) value)
  value)

(defgeneric plan-kind (node)
  (:documentation "Kind keyword of a plan node."))
(defmethod plan-kind ((node plan-node)) (plan-node-kind node))
(defmethod plan-kind (node) (declare (ignore node)) nil)

(defgeneric plan-children (node)
  (:documentation "Child nodes of a plan node."))
(defmethod plan-children ((node plan-node)) (plan-node-inputs node))
(defmethod plan-children (node) (declare (ignore node)) nil)

;;;; ---------------------------------------------------------------------------
;;;; Aggregates
;;;; ---------------------------------------------------------------------------

;; Kept in sync with ASQL.EXEC::*AGGREGATE-NAMES* (which is the executor's list
;; and includes TOTAL): any divergence would make a plan-level aggregate
;; detection (GROUP BY / FILTER / aggregate collection) miss a real aggregate.
(defparameter *aggregate-names*
  '("count" "sum" "avg" "total" "min" "max" "group_concat"
    "geopoly_group_bbox"
    "string_agg" "json_group_array" "json_group_object"
    "jsonb_group_array" "jsonb_group_object"
    "bool_and" "every" "bool_or"
    "var_pop" "var_samp" "variance"
    "stddev_pop" "stddev_samp" "stddev"
    "any_value"
    "bit_and" "bit_or" "bit_xor"
    "median" "percentile" "percentile_cont" "percentile_disc"))

(defparameter *pg-only-aggregate-names*
  '("mode"
    "regr_count" "regr_sxx" "regr_syy" "regr_sxy"
    "regr_avgx" "regr_avgy"
    "regr_r2" "regr_slope" "regr_intercept"
    "covar_pop" "covar_samp" "corr"))

(defun aggregate-name-p (name)
  (and (stringp name)
       (let ((nm (string-downcase name)))
         (or (member nm *aggregate-names* :test #'string=)
             (and (asql.exec::postgres-dialect-p)
                  (member nm *pg-only-aggregate-names* :test #'string=))))
       t))

(defun collect-aggregates (exprs)
  "All aggregate calls found in EXPRS (in order, de-duplicated)."
  (let ((found nil)
        (pg-p (asql.exec::postgres-dialect-p)))
    (dolist (e exprs)
      (when e
        (walk-expr (lambda (x)
                     (when (and (func-expr-p x)
                                (null (func-expr-over x))
                                (aggregate-name-p (func-expr-name x)))
                       (when pg-p
                         (let ((nm (string-downcase (func-expr-name x))))
                           (when (member nm '("mode" "percentile_cont" "percentile_disc")
                                         :test #'string=)
                             (error 'sql-runtime-error :code "42809"
                                    :message (format nil "WITHIN GROUP is required for ordered-set aggregate ~A" nm)))))
                       (push x found)))
                   e)))
    (remove-duplicates (nreverse found) :test #'equalp)))

(defun expr-has-aggregate-p (e)
  (not (null (collect-aggregates (list e)))))

;;;; ---------------------------------------------------------------------------
;;;; FROM lowering
;;;; ---------------------------------------------------------------------------

(defun plan-from (ref)
  (cond
    ((table-ref-p ref)
     (pnode :scan
            :name (table-ref-name ref)
            :alias (or (table-ref-alias ref) (table-ref-name ref))))
    ((subquery-ref-p ref)
     (pnode :alias
            :name (subquery-ref-alias ref)
            :inputs (list (build-logical-plan (subquery-ref-query ref)))))
    ((join-ref-p ref)
     (pnode :join
            :inputs (list (plan-from (join-ref-left ref))
                          (plan-from (join-ref-right ref)))
            :info (list :join-type (join-ref-type ref)
                        :on (join-ref-on ref)
                        :using (join-ref-using ref)
                        :natural (join-ref-natural ref))))
    (t (error 'sql-unsupported-error
              :message "unsupported FROM item in plan lowering"))))

;;;; ---------------------------------------------------------------------------
;;;; SELECT lowering
;;;; ---------------------------------------------------------------------------

(defun plan-select (stmt)
  (let* ((from (stmt-select-from stmt))
         (items (stmt-select-columns stmt))
         (where (stmt-select-where stmt))
         (group-by (stmt-select-group-by stmt))
         (having (stmt-select-having stmt))
         (order-by (stmt-select-order-by stmt))
         (limit (stmt-select-limit stmt))
         (offset (stmt-select-offset stmt))
         (node (if from
                   (plan-from from)
                   (pnode :const :alias "row")))
         (aggs (collect-aggregates
                (append (mapcar #'select-item-expr items)
                        (list having)
                        group-by
                        (mapcar #'order-item-expr order-by)))))
    ;; WHERE
    (when where
      (setq node (pnode :filter :inputs (list node) :info (list :pred where))))
    ;; GROUP BY / aggregates / HAVING
    (when (or group-by aggs)
      (setq node (pnode :aggregate
                        :inputs (list node)
                        :info (list :group-by group-by
                                    :having having
                                    :aggregates aggs))))
    ;; projection
    (setq node (pnode :project :inputs (list node) :info (list :items items)))
    (when (stmt-select-distinct stmt)
      (setq node (pnode :distinct :inputs (list node))))
    ;; ORDER BY
    (when order-by
      (setq node (pnode :sort :inputs (list node) :info (list :order order-by))))
    ;; LIMIT / OFFSET
    (when (or limit offset)
      (setq node (pnode :limit :inputs (list node)
                        :info (list :limit limit :offset offset))))
    node))

;;;; ---------------------------------------------------------------------------
;;;; DML / DDL / transaction lowering
;;;; ---------------------------------------------------------------------------

(defun plan-dml-target (table alias where)
  (let ((scan (pnode :scan :name table :alias (or alias table))))
    (if where
        (pnode :filter :inputs (list scan) :info (list :pred where))
        scan)))

(defun plan-statement (stmt)
  (cond
    ((stmt-select-p stmt) (plan-select stmt))
    ((stmt-setop-p stmt)
     ;; A compound select: the two branches are the inputs, ORDER BY / LIMIT
     ;; apply to the combined result.
     (pnode :setop
            :name (symbol-name (stmt-setop-op stmt))
            :inputs (list (build-logical-plan (stmt-setop-left stmt))
                          (build-logical-plan (stmt-setop-right stmt)))
            :info (list :op (stmt-setop-op stmt)
                        :order (stmt-setop-order-by stmt)
                        :limit (stmt-setop-limit stmt)
                        :offset (stmt-setop-offset stmt))))
    ((stmt-alter-add-p stmt)
     (pnode :ddl :name (stmt-alter-add-table stmt)
                  :info (list :op :alter-add-column
                              :column (stmt-alter-add-col stmt))))
    ((stmt-insert-p stmt)
     (pnode :insert
            :name (stmt-insert-table stmt)
            :inputs (if (stmt-insert-query stmt)
                        (list (build-logical-plan (stmt-insert-query stmt)))
                        nil)
            :info (list :columns (stmt-insert-columns stmt)
                        :rows (stmt-insert-rows stmt))))
    ((stmt-update-p stmt)
     (pnode :update
            :name (stmt-update-table stmt)
            :inputs (list (plan-dml-target (stmt-update-table stmt)
                                           (stmt-update-alias stmt)
                                           (stmt-update-where stmt)))
            :info (list :sets (stmt-update-sets stmt))))
    ((stmt-delete-p stmt)
     (pnode :delete
            :name (stmt-delete-table stmt)
            :inputs (list (plan-dml-target (stmt-delete-table stmt)
                                           (stmt-delete-alias stmt)
                                           (stmt-delete-where stmt)))))
    ((stmt-create-table-p stmt)
     (pnode :ddl :name (stmt-create-table-name stmt)
                  :info (list :op :create-table
                              :columns (stmt-create-table-columns stmt)
                              :if-not-exists (stmt-create-table-if-not-exists stmt))))
    ((stmt-create-table-as-p stmt)
     ;; CREATE TABLE ... AS SELECT: the query is the single input, the DDL node
     ;; creates the table from its output columns and rows.
     (pnode :ddl :name (stmt-create-table-as-name stmt)
                  :inputs (list (build-logical-plan (stmt-create-table-as-query stmt)))
                  :info (list :op :create-table-as
                              :if-not-exists (stmt-create-table-as-if-not-exists stmt))))
    ((stmt-alter-rename-table-p stmt)
     (pnode :ddl :name (stmt-alter-rename-table-table stmt)
                  :info (list :op :alter-rename-table
                              :new-name (stmt-alter-rename-table-new-name stmt))))
    ((stmt-alter-rename-column-p stmt)
     (pnode :ddl :name (stmt-alter-rename-column-table stmt)
                  :info (list :op :alter-rename-column
                              :old-name (stmt-alter-rename-column-old-name stmt)
                              :new-name (stmt-alter-rename-column-new-name stmt))))
    ((stmt-drop-table-p stmt)
     (pnode :ddl :name (stmt-drop-table-name stmt)
                  :info (list :op :drop-table
                              :if-exists (stmt-drop-table-if-exists stmt))))
    ((stmt-create-index-p stmt)
     (pnode :ddl :name (stmt-create-index-name stmt)
                  :info (list :op :create-index
                              :table (stmt-create-index-table stmt)
                              :columns (stmt-create-index-columns stmt)
                              :unique (stmt-create-index-unique stmt)
                              :if-not-exists (stmt-create-index-if-not-exists stmt))))
    ((stmt-drop-index-p stmt)
     (pnode :ddl :name (stmt-drop-index-name stmt)
                  :info (list :op :drop-index
                              :if-exists (stmt-drop-index-if-exists stmt))))
    ((stmt-begin-p stmt) (pnode :txn :name "begin" :info (list :op :begin)))
    ((stmt-commit-p stmt) (pnode :txn :name "commit" :info (list :op :commit)))
    ((stmt-rollback-p stmt) (pnode :txn :name "rollback" :info (list :op :rollback)))
    ((stmt-rollback-to-p stmt)
     (pnode :txn :name "rollback-to"
                  :info (list :op :rollback-to :savepoint (stmt-rollback-to-name stmt))))
    ((stmt-savepoint-p stmt)
     (pnode :txn :name "savepoint"
                  :info (list :op :savepoint :savepoint (stmt-savepoint-name stmt))))
    ((stmt-release-p stmt)
     (pnode :txn :name "release"
                  :info (list :op :release :savepoint (stmt-release-name stmt))))
    (t (error 'sql-unsupported-error
              :message "cannot build a logical plan for this statement"))))

(defun build-logical-plan (stmt)
  "Lower a statement AST node (or a raw SQL string) into a logical plan."
  (when (stringp stmt) (setq stmt (parse-sql stmt)))
  (unless (stmt-node-p stmt)
    (error 'sql-unsupported-error :message "not a SQL statement"))
  (let ((plan (plan-statement stmt)))
    (set-plan-info plan :stmt stmt)
    plan))
