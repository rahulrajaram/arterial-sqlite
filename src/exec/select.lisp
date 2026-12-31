(in-package #:asql.exec)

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
