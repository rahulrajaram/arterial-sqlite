(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; SELECT execution
;;;; ---------------------------------------------------------------------------

;; The FTS5 MATCH query active for the SELECT being evaluated.  It is defined
;; here (rather than only in fts5.lisp, which is loaded later) so that the
;; binding below is a special binding; see the FTS5 auxiliary-function section
;; of fts5.lisp for the bm25()/rank/highlight()/snippet() implementation.
(defvar *fts5-match-context* nil
  "The FTS5 MATCH query active for the SELECT being evaluated, or NIL.")
(defvar *fts5-match-ctx-cache* nil
  "Per-SELECT hash table mapping (FT CIDX NODE) -> FTS5-QUERY-CTX, or NIL.")
(defvar *implicit-rowid-active* nil
  "T while executing a SELECT that references implicit rowid/_rowid_/oid.")
(defvar *implicit-rowid-orig-cols* nil
  "EQ hash table mapping augmented column-name vector -> original vector.")

(defun pg-cast-outname (type-name)
  "Map a canonical PostgreSQL CAST target type name to PostgreSQL's default
output column name."
  (let* ((raw (if (stringp type-name)
                  (string-trim '(#\Space #\Tab #\Newline #\Return) type-name)
                  (princ-to-string type-name)))
         (paren (position #\( raw))
         (base (string-upcase
                (string-trim '(#\Space #\Tab #\Newline #\Return)
                             (if paren (subseq raw 0 paren) raw)))))
    (cond
      ((member base '("INTEGER" "INT" "INT4") :test #'string=) "int4")
      ((member base '("BIGINT" "INT8") :test #'string=) "int8")
      ((member base '("SMALLINT" "INT2") :test #'string=) "int2")
      ((member base '("BOOLEAN" "BOOL") :test #'string=) "bool")
      ((member base '("REAL" "FLOAT4") :test #'string=) "float4")
      ((member base '("DOUBLE PRECISION" "FLOAT8" "FLOAT") :test #'string=) "float8")
      ((member base '("NUMERIC" "DECIMAL") :test #'string=) "numeric")
      ((string= base "TEXT") "text")
      ((member base '("VARCHAR" "CHARACTER VARYING") :test #'string=) "varchar")
      ((member base '("BYTEA" "BLOB") :test #'string=) "bytea")
      ((string= base "DATE") "date")
      ((string= base "TIME") "time")
      ((string= base "TIMESTAMP") "timestamp")
      ((string= base "TIMESTAMPTZ") "timestamptz")
      (t (string-downcase base)))))

;; Overrides SELECT-ITEM-OUTNAME from src/exec/operators.lisp (loaded earlier
;; in load.lisp) to emit PostgreSQL-compatible names for unaliased expressions
;; when (postgres-dialect-p) is true while leaving SQLite untouched.
(defun select-item-outname (item)
  (or (select-item-alias item)
      (let ((e (select-item-expr item)))
        (cond ((col-expr-p e) (col-expr-name e))
              ((func-expr-p e) (func-expr-name e))
              ((postgres-dialect-p)
               (if (cast-expr-p e)
                   (pg-cast-outname (cast-expr-type e))
                   "?column?"))
              (t "expr")))))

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
             (let ((dedup nil))
               (dolist (r anchor)
                 (let ((k (row-value-key r)))
                   (unless (nth-value 1 (gethash k seen))
                     (setf (gethash k seen) t)
                     (push r dedup))))
               (setq dedup (nreverse dedup)
                     working (copy-list dedup)
                     result dedup)))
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
                       (progn
                         (dolist (r rrows)
                           (let ((k (row-value-key r)))
                             (unless (nth-value 1 (gethash k seen))
                               (setf (gethash k seen) t)
                               (push r newrows))))
                         (setq newrows (nreverse newrows)))
                       (setq newrows (copy-list rrows)))))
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

(defun %collect-expr-group-indices (expr groups)
  "Return the list of integer indices into GROUPS referenced by EXPR, or
:UNKNOWN if EXPR contains a subquery, ambiguous/unknown column, or aggregate."
  (let ((indices nil)
        (bail nil))
    (labels ((rec (e)
               (cond
                 (bail nil)
                 ((null e) nil)
                 ((or (asql.sql::subquery-expr-p e)
                      (asql.sql::exists-expr-p e)
                      (and (asql.sql::in-expr-p e) (asql.sql::in-expr-query e)))
                  (setq bail t))
                 ((asql.sql::col-expr-p e)
                  (let ((tbl (asql.sql::col-expr-table e))
                        (col (asql.sql::col-expr-name e))
                        (found nil)
                        (ambig nil)
                        (gi 0))
                    (dolist (g groups)
                      (let ((alias (car g))
                            (cvec (cdr g)))
                        (when (or (null tbl) (string= tbl alias))
                          (let ((n (length cvec)))
                            (dotimes (i n)
                              (when (string= (aref cvec i) col)
                                (if (and found (not (= found gi)))
                                    (setq ambig t)
                                    (setq found gi)))))))
                      (incf gi))
                    (if (or ambig (null found))
                        (setq bail t)
                        (pushnew found indices :test #'=))))
                 ((asql.sql::binary-expr-p e)
                  (rec (asql.sql::binary-expr-left e))
                  (rec (asql.sql::binary-expr-right e)))
                 ((asql.sql::unary-expr-p e)
                  (rec (asql.sql::unary-expr-arg e)))
                 ((asql.sql::is-null-expr-p e)
                  (rec (asql.sql::is-null-expr-arg e)))
                 ((asql.sql::is-distinct-expr-p e)
                  (rec (asql.sql::is-distinct-expr-left e))
                  (rec (asql.sql::is-distinct-expr-right e)))
                 ((asql.sql::between-expr-p e)
                  (rec (asql.sql::between-expr-arg e))
                  (rec (asql.sql::between-expr-low e))
                  (rec (asql.sql::between-expr-high e)))
                 ((asql.sql::like-expr-p e)
                  (rec (asql.sql::like-expr-arg e))
                  (rec (asql.sql::like-expr-pattern e))
                  (rec (asql.sql::like-expr-escape e)))
                 ((asql.sql::in-expr-p e)
                  (rec (asql.sql::in-expr-arg e))
                  (dolist (it (asql.sql::in-expr-items e)) (rec it)))
                 ((asql.sql::cast-expr-p e)
                  (rec (asql.sql::cast-expr-arg e)))
                 ((asql.sql::collate-expr-p e)
                  (rec (asql.sql::collate-expr-arg e)))
                 ((asql.sql::case-expr-p e)
                  (rec (asql.sql::case-expr-operand e))
                  (dolist (w (asql.sql::case-expr-whens e))
                    (rec (car w)) (rec (cdr w)))
                  (rec (asql.sql::case-expr-else e)))
                 ((asql.sql::func-expr-p e)
                  (if (or (asql.sql::func-expr-over e)
                          (asql.sql::func-expr-filter e))
                      (setq bail t)
                      (dolist (a (asql.sql::func-expr-args e)) (rec a))))
                 ((asql.sql::lit-expr-p e) nil)
                 ((asql.sql::param-expr-p e) nil)
                 (t (setq bail t)))))
      (rec expr)
      (if bail :unknown indices))))

(defun %filter-rsource (rs pred-expr db params outers)
  (if (null pred-expr)
      rs
      (let* ((groups (rsource-groups rs))
             (single-group-p (and groups (null (cdr groups))))
             (cpred (compile-query-expr pred-expr groups db))
             (frame (make-reusable-frame groups))
             (cg0 (when single-group-p (car (rowframe-groups frame))))
             (ec (make-ectx :frame frame :outers outers :db db :params params))
             (acc nil))
        (dolist (r (rsource-rows rs))
          (when groups
            (if single-group-p
                (setf (colgroup-values cg0) r)
                (fill-reusable-frame frame r)))
          (when (sql-truthy-p (eval-expr cpred ec))
            (push r acc)))
        (make-rsource :groups groups :rows (nreverse acc)))))

(defun %pure-inner-join-p (ref)
  "True when REF is a JOIN-REF tree of plain :INNER joins without USING/NATURAL."
  (and (join-ref-p ref)
       (eq (join-ref-type ref) :inner)
       (null (join-ref-using ref))
       (not (join-ref-natural ref))
       (let ((l (join-ref-left ref))
             (r (join-ref-right ref)))
         (and (or (table-ref-p l) (%pure-inner-join-p l))
              (or (table-ref-p r) (%pure-inner-join-p r))))))

(defun %build-inner-join-with-preds (ref preds db params outers)
  "Build a pure :INNER join tree, pushing single-table WHERE conjuncts down onto
leaf table scans while preserving exact join order and returning unpushed
conjuncts as (values RSOURCE REMAINING-PREDS).  Only pushes a conjunct when it
resolves uniquely to a single leaf across ALL joined tables (so ambiguous
unqualified column names still raise 42702)."
  (let ((leaf-rsrcs nil)
        (all-groups nil)
        (remaining preds)
        (leaf-idx 0))
    ;; 1. Materialize all leaf sources in join order to collect full group schema.
    (labels ((load-leaves (n)
               (if (table-ref-p n)
                   (let ((rs (build-from n db params outers)))
                     (push (cons n rs) leaf-rsrcs)
                     (setq all-groups (append all-groups (rsource-groups rs))))
                   (progn
                     (load-leaves (join-ref-left n))
                     (load-leaves (join-ref-right n)))))
             (build-node (n)
               (if (table-ref-p n)
                   (let* ((rs (cdr (assoc n leaf-rsrcs :test #'eq)))
                          (my-idx leaf-idx)
                          (local nil)
                          (keep nil))
                     (incf leaf-idx)
                     (dolist (p remaining)
                       (let ((gi (%collect-expr-group-indices p all-groups)))
                         (if (and (listp gi) (= (length gi) 1) (= (car gi) my-idx))
                             (push p local)
                             (push p keep))))
                     (setq remaining (nreverse keep))
                     (if local
                         (%filter-rsource rs (make-and-list (nreverse local)) db params outers)
                         rs))
                   (let* ((l (build-node (join-ref-left n)))
                          (r (build-node (join-ref-right n)))
                          (lgroups (rsource-groups l))
                          (rgroups (rsource-groups r))
                          (groups (append lgroups rgroups))
                          (lrows (rsource-rows l))
                          (rrows (rsource-rows r))
                          (lwidth (rsource-width l))
                          (rwidth (rsource-width r))
                          (on (join-ref-on n))
                          (plan (when on (analyze-join-on on groups (combined-group-offsets groups) lwidth)))
                          (keys (car plan))
                          (residual (cadr plan))
                          (rows (cond
                                  ((or (null lrows) (null rrows)) nil)
                                  ((and keys
                                        (not (nocase-join-p on nil db))
                                        (not (%mixed-affinity-join-p on nil lgroups rgroups db)))
                                   (hash-join-rows lrows rrows keys residual groups outers db params
                                                   :inner lwidth rwidth))
                                  (t
                                   (nested-loop-join lrows rrows on groups outers db params
                                                     :inner lwidth rwidth)))))
                     (make-rsource :groups groups :rows rows)))))
      (load-leaves ref)
      (values (build-node ref) remaining))))

(defun %mixed-affinity-join-p (on using lgroups rgroups db)
  "True in SQLite mode when an equi-join ON / USING clause compares columns
whose declared affinities require SQLite comparison coercion (e.g. INTEGER vs
BLOB/TEXT or TEXT vs NONE), which a raw hash-join key cannot honor."
  (when (postgres-dialect-p)
    (return-from %mixed-affinity-join-p nil))
  (let ((groups (append lgroups rgroups)))
    (flet ((pair-needs-coercion-p (laff raff)
             (multiple-value-bind (al ar) (sql-comparison-affinities laff raff)
               (or al ar))))
      (or (and on
               (let ((found nil))
                 (dolist (c (conjuncts on))
                   (when (and (binary-expr-p c) (eq (binary-expr-op c) :eq))
                     (let ((le (binary-expr-left c))
                           (re (binary-expr-right c)))
                       (when (and (col-expr-p le) (col-expr-p re))
                         (let ((laff (db-column-affinity db (col-expr-name le) (col-expr-table le) groups))
                               (raff (db-column-affinity db (col-expr-name re) (col-expr-table re) groups)))
                           (when (pair-needs-coercion-p laff raff)
                             (setq found t)))))))
                 found))
          (and using
               (some (lambda (nm)
                       (let ((la nil) (ra nil) (lfound nil) (rfound nil))
                         (dolist (g lgroups)
                           (when (find nm (cdr g) :test #'string=)
                             (setq la (db-column-affinity db nm (car g) lgroups)
                                   lfound t)
                             (return)))
                         (dolist (g rgroups)
                           (when (find nm (cdr g) :test #'string=)
                             (setq ra (db-column-affinity db nm (car g) rgroups)
                                   rfound t)
                             (return)))
                         (and lfound rfound (pair-needs-coercion-p la ra))))
                     using))))))

(defun %sqlite-expr-has-bare-col-p (expr group-by)
  "True when EXPR references a column outside aggregate calls that is not
equivalent to any GROUP BY expression."
  (let ((found nil))
    (labels ((walk (e)
               (cond
                 ((or (null e) found) nil)
                 ((aggregate-func-node-p e) nil)
                 ((col-expr-p e)
                  (unless (some (lambda (g) (%expr-equiv-p e g)) group-by)
                    (setq found t)))
                 (t
                  (dolist (child (expr-subexprs e))
                    (walk child))))))
      (walk expr))
    found))

(defun %sqlite-minmax-bare-col-spec (agg-specs proj having group-by pg-p)
  "In SQLite mode, when there is a single distinct-free MIN/MAX aggregate and
the SELECT list or HAVING clause references a bare ungrouped column, return
that AGG-SPEC so bucket representative rows come from the winning MIN/MAX row."
  (when (not pg-p)
    (let ((cand nil)
          (cnt 0))
      (dolist (sp agg-specs)
        (when (and (null (agg-spec-canon-node sp))
                   (or (eq (agg-spec-kind sp) :min)
                       (eq (agg-spec-kind sp) :max)))
          (incf cnt)
          (setq cand sp)))
      (when (and (= cnt 1)
                 (not (agg-spec-distinct cand))
                 (null (func-expr-order-by (agg-spec-node cand)))
                 (or (some (lambda (p) (%sqlite-expr-has-bare-col-p (car p) group-by)) proj)
                     (and having (%sqlite-expr-has-bare-col-p having group-by))))
        cand))))

(defun %compute-bucket-aggs-with-mm-row (specs mm-spec default-rep rows groups db params outers frame cg0 single-group-p ec pg-p)
  "Compute AGG-SPECS for one bucket's ROWS in a single pass while capturing
the winning row for MM-SPEC (for SQLite bare ungrouped columns).
Returns (values AMAP WINNING-ROW)."
  (let ((amap (make-hash-table :test 'eq))
        (fast-states nil)
        (mm-state nil)
        (best-row nil)
        (slow-specs nil)
        (dup-specs nil))
    (dolist (sp specs)
      (cond
        ((agg-spec-canon-node sp)
         (push sp dup-specs))
        ((eq (agg-spec-kind sp) :other)
         (push sp slow-specs))
        (t
         (let ((st (%init-agg-state sp pg-p)))
           (when (eq sp mm-spec)
             (setq mm-state st))
           (push st fast-states)))))
    (setq fast-states (nreverse fast-states))
    (when fast-states
      (dolist (r rows)
        (when groups
          (if single-group-p
              (setf (colgroup-values cg0) r)
              (fill-reusable-frame frame r)))
        (dolist (st fast-states)
          (if (eq st mm-state)
              (let ((prev (agg-state-best st)))
                (%update-agg-state st ec pg-p)
                (when (not (eq (agg-state-best st) prev))
                  (setq best-row r)))
              (%update-agg-state st ec pg-p))))
      (dolist (st fast-states)
        (setf (gethash (agg-spec-node (agg-state-spec st)) amap)
              (%finalize-agg-state st pg-p))))
    (dolist (sp slow-specs)
      (setf (gethash (agg-spec-node sp) amap)
            (compute-aggregate (agg-spec-node sp) rows groups db params outers)))
    (dolist (sp dup-specs)
      (setf (gethash (agg-spec-node sp) amap)
            (gethash (agg-spec-canon-node sp) amap)))
    (values amap (or best-row default-rep))))

(defun %has-cross-join-p (ref)
  (and (join-ref-p ref)
       (or (eq (join-ref-type ref) :cross)
           (%has-cross-join-p (join-ref-left ref))
           (%has-cross-join-p (join-ref-right ref)))))

(defun %flatten-cross-leaves (ref)
  "Flatten a tree of :CROSS JOIN-REFs into an ordered list of leaf FROM nodes."
  (if (and (join-ref-p ref) (eq (join-ref-type ref) :cross))
      (append (%flatten-cross-leaves (join-ref-left ref))
              (%flatten-cross-leaves (join-ref-right ref)))
      (list ref)))

(defun %restore-cross-leaf-order (acc orig-leaves joined-leaves)
  "Restore ORIG-LEAVES group and column order on ACC when greedy joining
reordered leaves into JOINED-LEAVES.  Returns ACC untouched when the order
already matches."
  (let ((same t))
    (do ((x orig-leaves (cdr x))
         (y joined-leaves (cdr y)))
        ((or (null x) (null y))
         (when (or x y) (setq same nil)))
      (unless (eq (car x) (car y))
        (setq same nil)
        (return)))
    (when same
      (return-from %restore-cross-leaf-order acc)))
  (let ((src-info nil)
        (src-off 0))
    (dolist (lf joined-leaves)
      (let ((w (rsource-width lf)))
        (push (list lf src-off w) src-info)
        (incf src-off w)))
    (let ((orig-groups nil)
          (segs nil)
          (dst-off 0))
      (dolist (lf orig-leaves)
        (setq orig-groups (append orig-groups (rsource-groups lf)))
        (let* ((info (assoc lf src-info :test #'eq))
               (s (second info))
               (w (third info)))
          (when (> w 0)
            (push (list s dst-off w) segs))
          (incf dst-off w)))
      (setq segs (nreverse segs))
      (let ((rows (rsource-rows acc)))
        (if (null rows)
            (make-rsource :groups orig-groups :rows nil)
            (let ((out nil))
              (dolist (r rows)
                (let ((nr (make-array dst-off)))
                  (dolist (seg segs)
                    (let ((s (first seg))
                          (d (second seg))
                          (w (third seg)))
                      (dotimes (i w)
                        (setf (aref nr (+ d i)) (aref r (+ s i))))))
                  (push nr out)))
              (make-rsource :groups orig-groups :rows (nreverse out))))))))

(defun %build-cross-with-preds (ref preds db params outers)
  "Flatten :CROSS joins, apply single-table WHERE filters to every leaf first,
then greedily order joins: start with the smallest filtered leaf and repeatedly
join the smallest remaining leaf connected by a WHERE predicate (using
HASH-JOIN-ROWS for equi-join predicates).  Prevents Cartesian blowup on
multi-way joins like SQLite's 17-table select5.test queries."
  (let* ((leaf-refs (%flatten-cross-leaves ref))
         (leaves nil)
         (empty-p nil))
    ;; 1. Build and locally filter every leaf table independently.
    (dolist (lr leaf-refs)
      (let* ((rs (build-from lr db params outers))
             (groups (rsource-groups rs))
             (local-preds nil))
        (dolist (p preds)
          (let ((gi (%collect-expr-group-indices p groups)))
            (when (listp gi)
              (push p local-preds))))
        (when local-preds
          (setq rs (%filter-rsource rs (make-and-list (nreverse local-preds))
                                    db params outers)))
        (when (null (rsource-rows rs))
          (setq empty-p t))
        (push rs leaves)))
    (setq leaves (nreverse leaves))
    ;; If any leaf is empty, an inner/cross join produces zero rows immediately.
    (when empty-p
      (let ((all-groups nil))
        (dolist (lf leaves)
          (setq all-groups (append all-groups (rsource-groups lf))))
        (return-from %build-cross-with-preds
          (make-rsource :groups all-groups :rows nil))))
    ;; 2. Pick the smallest filtered leaf as the initial accumulator.
    (let ((best (first leaves)))
      (dolist (lf (rest leaves))
        (when (< (length (rsource-rows lf)) (length (rsource-rows best)))
          (setq best lf)))
      (let ((acc best)
            (joined-leaves (list best))
            (rem (remove best leaves :test #'eq :count 1)))
        ;; 3. Greedily attach the next best remaining leaf.
        (loop while rem do
          (let* ((acc-groups (rsource-groups acc))
                 (nl (length acc-groups))
                 (chosen nil)
                 (chosen-preds nil)
                 (chosen-has-equi nil)
                 (chosen-size most-positive-fixnum))
            (dolist (cand rem)
              (let* ((cand-groups (rsource-groups cand))
                     (combined (append acc-groups cand-groups))
                     (cpreds nil))
                (dolist (p preds)
                  (let ((gi (%collect-expr-group-indices p combined)))
                    (when (and (listp gi)
                               (some (lambda (k) (< k nl)) gi)
                               (some (lambda (k) (>= k nl)) gi))
                      (push p cpreds))))
                (let* ((csize (length (rsource-rows cand)))
                       (has-pred (not (null cpreds)))
                       (on-try (when has-pred (make-and-list cpreds)))
                       (has-equi (and on-try
                                      (car (analyze-join-on on-try combined
                                                            (combined-group-offsets combined)
                                                            (rsource-width acc)))
                                      t))
                       ;; Priority: equi-join > any predicate > cross; tie-break by smallest rows
                       (better (cond
                                 ((null chosen) t)
                                 ((and has-equi (not chosen-has-equi)) t)
                                 ((and (not has-equi) chosen-has-equi) nil)
                                 ((and has-pred (null chosen-preds)) t)
                                 ((and (not has-pred) (not (null chosen-preds))) nil)
                                 ((< csize chosen-size) t)
                                 (t nil))))
                  (when better
                    (setq chosen cand
                          chosen-preds (nreverse cpreds)
                          chosen-has-equi has-equi
                          chosen-size csize)))))
            (let* ((lgroups (rsource-groups acc))
                   (rgroups (rsource-groups chosen))
                   (groups (append lgroups rgroups))
                   (lrows (rsource-rows acc))
                   (rrows (rsource-rows chosen))
                   (lwidth (rsource-width acc))
                   (rwidth (rsource-width chosen))
                   (on-expr (when chosen-preds (make-and-list chosen-preds)))
                   (plan (when on-expr
                           (analyze-join-on on-expr groups (combined-group-offsets groups) lwidth)))
                   (keys (car plan))
                   (residual (cadr plan))
                   (rows (cond
                           ((or (null lrows) (null rrows)) nil)
                           ((and keys
                                 (not (nocase-join-p on-expr nil db))
                                 (not (%mixed-affinity-join-p on-expr nil lgroups rgroups db)))
                            (hash-join-rows lrows rrows keys residual groups outers db params
                                            :inner lwidth rwidth))
                           (on-expr
                            (nested-loop-join lrows rrows on-expr groups outers db params
                                              :inner lwidth rwidth))
                           (t
                            (let ((out nil))
                              (dolist (lr lrows)
                                (dolist (rr rrows) (push (concat-rows lr rr) out)))
                              (nreverse out))))))
              (setq acc (make-rsource :groups groups :rows rows)
                    joined-leaves (cons chosen joined-leaves)
                    rem (remove chosen rem :test #'eq :count 1)))))
        (%restore-cross-leaf-order acc leaves (nreverse joined-leaves))))))

(defun make-reusable-frame (groups)
  "Build a mutable ROWFRAME skeleton matching RSource GROUPS."
  (let ((cgs nil))
    (dolist (g groups (make-rowframe :groups (nreverse cgs)))
      (push (make-colgroup :alias (car g)
                           :names (cdr g)
                           :values (make-array (length (cdr g))))
            cgs))))

(defun fill-reusable-frame (frame row)
  "Populate a multi-group reusable FRAME from combined ROW vector."
  (let ((off 0))
    (dolist (cg (rowframe-groups frame))
      (let* ((vals (colgroup-values cg))
             (n (length vals)))
        (dotimes (i n)
          (setf (aref vals i) (aref row (+ off i))))
        (incf off n)))))

(defun %vtab-input-col-p (expr alias)
  "True when EXPR references the `input' column (unqualified or via ALIAS)."
  (and (col-expr-p expr)
       (string-equal (col-expr-name expr) "input")
       (let ((tbl (col-expr-table expr)))
         (or (null tbl)
             (string-equal tbl alias)))))

(defun %vtab-extract-input-expr (where alias)
  "Extract the expression equated to `input' in WHERE for an fts3tokenize scan,
or NIL when no `input = EXPR' conjunct is present."
  (when where
    (dolist (c (conjuncts where) nil)
      (when (and (binary-expr-p c)
                 (eq (binary-expr-op c) :eq))
        (let ((l (binary-expr-left c))
              (r (binary-expr-right c)))
          (cond
            ((%vtab-input-col-p l alias) (return r))
            ((%vtab-input-col-p r alias) (return l))))))))

(defun %vtab-row-source (ref db where params outers)
  "Return an RSOURCE when REF names a computed virtual table (fts5vocab,
fts4aux, fts3tokenize) or eponymous dbstat, or NIL for ordinary tables so the
p2-exec-perf scan path stays untouched."
  (when (table-ref-p ref)
    (let ((schema (asql.sql::table-ref-schema ref))
          (name (table-ref-name ref)))
      (when (and (pg-real-schema-name-p schema)
                 (not (cte-lookup name)))
        (let* ((alias (or (table-ref-alias ref) name))
               (key (db-catalog-key db name))
               (ht (db-fts-tables db))
               (ft (and ht (> (hash-table-count ht) 0)
                        (or (gethash key ht)
                            (gethash (db-catalog-key db (string-downcase name)) ht)))))
          (cond
            ((and ft (fboundp 'fts-table-index) (fboundp 'fts-table-columns))
             (let* ((meta (funcall 'fts-table-index ft))
                    (kind (and (consp meta) (getf meta :kind))))
               (cond
                 ((and (or (eq kind :fts5vocab) (eq kind :fts4aux))
                       (fboundp 'fts34-vocab-rows))
                  (make-rsource :groups (list (cons alias (vec-copy (funcall 'fts-table-columns ft))))
                                :rows (funcall 'fts34-vocab-rows db (funcall 'fts-table-name ft))))
                 ((and (eq kind :fts3tokenize)
                       (fboundp 'fts3tokenize-rows))
                  (let* ((in-expr (%vtab-extract-input-expr where alias))
                         (in-val (when in-expr
                                   (eval-expr in-expr
                                              (make-ectx :frame (make-rowframe :groups nil)
                                                         :outers outers
                                                         :db db :params params))))
                         (tok (or (getf meta :tokenizer) "simple")))
                    (make-rsource :groups (list (cons alias (vec-copy (funcall 'fts-table-columns ft))))
                                  :rows (when in-expr
                                          (funcall 'fts3tokenize-rows tok in-val)))))
                 (t nil))))
            ((and (fboundp 'dbstat-module-p)
                  (fboundp 'dbstat-column-names)
                  (fboundp 'dbstat-rows)
                  (funcall 'dbstat-module-p name)
                  (not (relation-resolve db schema name)))
             (make-rsource :groups (list (cons alias (list-to-vec (funcall 'dbstat-column-names))))
                           :rows (mapcar #'list-to-vec (funcall 'dbstat-rows db))))
            (t nil)))))))

(defun %implicit-rowid-col-name-p (name)
  "True when NAME is one of SQLite's implicit rowid aliases."
  (and (stringp name)
       (let ((lc (string-downcase name)))
         (or (string= lc "rowid")
             (string= lc "_rowid_")
             (string= lc "oid")))))

(defun %expr-uses-implicit-rowid-p (expr)
  "True when EXPR (or any nested query/filter/window spec) references
rowid, _rowid_, or oid."
  (let ((found nil))
    (labels ((rec (e)
               (cond
                 (found nil)
                 ((null e) nil)
                 ((col-expr-p e)
                  (when (%implicit-rowid-col-name-p (col-expr-name e))
                    (setq found t)))
                 ((binary-expr-p e)
                  (rec (binary-expr-left e))
                  (rec (binary-expr-right e)))
                 ((unary-expr-p e) (rec (unary-expr-arg e)))
                 ((is-null-expr-p e) (rec (is-null-expr-arg e)))
                 ((is-distinct-expr-p e)
                  (rec (is-distinct-expr-left e))
                  (rec (is-distinct-expr-right e)))
                 ((between-expr-p e)
                  (rec (between-expr-arg e))
                  (rec (between-expr-low e))
                  (rec (between-expr-high e)))
                 ((like-expr-p e)
                  (rec (like-expr-arg e))
                  (rec (like-expr-pattern e))
                  (rec (like-expr-escape e)))
                 ((match-expr-p e)
                  (rec (match-expr-left e))
                  (rec (match-expr-right e)))
                 ((raise-expr-p e)
                  (rec (raise-expr-message-expr e)))
                 ((in-expr-p e)
                  (rec (in-expr-arg e))
                  (dolist (it (in-expr-items e)) (rec it))
                  (when (in-expr-query e)
                    (when (%stmt-uses-implicit-rowid-p (in-expr-query e))
                      (setq found t))))
                 ((cast-expr-p e) (rec (cast-expr-arg e)))
                 ((collate-expr-p e) (rec (collate-expr-arg e)))
                 ((case-expr-p e)
                  (rec (case-expr-operand e))
                  (dolist (w (case-expr-whens e))
                    (rec (car w)) (rec (cdr w)))
                  (rec (case-expr-else e)))
                 ((func-expr-p e)
                  (dolist (a (func-expr-args e)) (rec a))
                  (when (func-expr-filter e) (rec (func-expr-filter e)))
                  (let ((ov (func-expr-over e)))
                    (when ov
                      (dolist (p (asql.sql::window-spec-partition ov)) (rec p))
                      (dolist (o (asql.sql::window-spec-order-by ov))
                        (rec (order-item-expr o)))
                      (let ((st (asql.sql::window-spec-start ov))
                            (en (asql.sql::window-spec-end ov)))
                        (when (consp st) (rec (cdr st)))
                        (when (consp en) (rec (cdr en)))))))
                 ((subquery-expr-p e)
                  (when (%stmt-uses-implicit-rowid-p (subquery-expr-query e))
                    (setq found t)))
                 ((exists-expr-p e)
                  (when (%stmt-uses-implicit-rowid-p (exists-expr-query e))
                    (setq found t)))
                 (t nil))))
      (rec expr)
      found)))

(defun %from-uses-implicit-rowid-p (ref)
  "True when any JOIN ON expression in FROM item REF references an implicit rowid."
  (cond
    ((null ref) nil)
    ((join-ref-p ref)
     (or (%from-uses-implicit-rowid-p (join-ref-left ref))
         (%from-uses-implicit-rowid-p (join-ref-right ref))
         (and (join-ref-on ref) (%expr-uses-implicit-rowid-p (join-ref-on ref)))))
    (t nil)))

(defun %stmt-uses-implicit-rowid-p (stmt)
  "True when query STMT references rowid, _rowid_, or oid anywhere."
  (cond
    ((null stmt) nil)
    ((stmt-select-p stmt)
     (or (some (lambda (it) (%expr-uses-implicit-rowid-p (select-item-expr it)))
               (stmt-select-columns stmt))
         (%from-uses-implicit-rowid-p (stmt-select-from stmt))
         (and (stmt-select-where stmt)
              (%expr-uses-implicit-rowid-p (stmt-select-where stmt)))
         (some #'%expr-uses-implicit-rowid-p (stmt-select-group-by stmt))
         (and (stmt-select-having stmt)
              (%expr-uses-implicit-rowid-p (stmt-select-having stmt)))
         (some (lambda (oi) (%expr-uses-implicit-rowid-p (order-item-expr oi)))
               (stmt-select-order-by stmt))
         (and (stmt-select-limit stmt)
              (%expr-uses-implicit-rowid-p (stmt-select-limit stmt)))
         (and (stmt-select-offset stmt)
              (%expr-uses-implicit-rowid-p (stmt-select-offset stmt)))))
    ((stmt-setop-p stmt)
     (or (%stmt-uses-implicit-rowid-p (stmt-setop-left stmt))
         (%stmt-uses-implicit-rowid-p (stmt-setop-right stmt))))
    ((stmt-with-p stmt)
     (or (some (lambda (c) (%stmt-uses-implicit-rowid-p (cte-def-query c)))
               (stmt-with-ctes stmt))
         (%stmt-uses-implicit-rowid-p (stmt-with-query stmt))))
    (t nil)))

(defun %expand-projection-excluding-rowid (items groups orig-map)
  "Like EXPAND-PROJECTION, but `*` / `t.*` only expand original table columns
recorded in ORIG-MAP, never synthetic rowid/_rowid_/oid columns."
  (let ((out nil)
        (merged (collect-using-merged groups)))
    (dolist (it items (nreverse out))
      (let ((e (select-item-expr it)))
        (if (star-expr-p e)
            (let ((tbl (star-expr-table e))
                  (emitted (make-hash-table :test 'equal))
                  (gidx 0))
              (dolist (g groups)
                (let* ((names (cdr g))
                       (orig (or (and orig-map (gethash names orig-map)) names))
                       (n (length orig)))
                  (unless (and (null tbl) (using-group-p g))
                    (when (or (null tbl)
                              (and (car g) (string= (car g) tbl)))
                      (dotimes (i n)
                        (let ((nm (aref orig i)))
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
                  (incf gidx))))
            (push (cons e (select-item-outname it)) out))))))

(defun %resolve-simple-proj-cols (items cnames alias)
  "Resolve plain column-ref SELECT items to (values CIS OUTNAMES), or (values NIL NIL)."
  (let* ((ncols (length items))
         (cis (make-array ncols))
         (outnames (make-array ncols))
         (idx 0))
    (dolist (it items (values cis outnames))
      (let ((e (select-item-expr it)))
        (unless (and (col-expr-p e)
                     (or (null (col-expr-table e))
                         (string= (col-expr-table e) alias))
                     (not (%implicit-rowid-col-name-p (col-expr-name e))))
          (return-from %resolve-simple-proj-cols (values nil nil)))
        (let ((ci (position (col-expr-name e) cnames :test #'string=)))
          (unless ci
            (return-from %resolve-simple-proj-cols (values nil nil)))
          (setf (aref cis idx) ci
                (aref outnames idx) (select-item-outname it))
          (incf idx))))))

(defun %project-row-list-fast (bucket cis)
  "Project rows in BUCKET through integer column indices CIS into fresh row vectors."
  (let ((ncols (length cis))
        (acc nil))
    (when bucket
      (case ncols
        (1 (let ((c0 (aref cis 0)))
             (dolist (r bucket)
               (let ((v (make-array 1)))
                 (setf (aref v 0) (aref r c0))
                 (push v acc)))))
        (2 (let ((c0 (aref cis 0))
                 (c1 (aref cis 1)))
             (dolist (r bucket)
               (let ((v (make-array 2)))
                 (setf (aref v 0) (aref r c0)
                       (aref v 1) (aref r c1))
                 (push v acc)))))
        (3 (let ((c0 (aref cis 0))
                 (c1 (aref cis 1))
                 (c2 (aref cis 2)))
             (dolist (r bucket)
               (let ((v (make-array 3)))
                 (setf (aref v 0) (aref r c0)
                       (aref v 1) (aref r c1)
                       (aref v 2) (aref r c2))
                 (push v acc)))))
        (4 (let ((c0 (aref cis 0))
                 (c1 (aref cis 1))
                 (c2 (aref cis 2))
                 (c3 (aref cis 3)))
             (dolist (r bucket)
               (let ((v (make-array 4)))
                 (setf (aref v 0) (aref r c0)
                       (aref v 1) (aref r c1)
                       (aref v 2) (aref r c2)
                       (aref v 3) (aref r c3))
                 (push v acc)))))
        (otherwise
         (dolist (r bucket)
           (let ((v (make-array ncols)))
             (dotimes (j ncols)
               (setf (aref v j) (aref r (aref cis j))))
             (push v acc))))))
    (nreverse acc)))

(defun %simple-lit-or-param-val (expr params)
  "Resolve a literal or numbered parameter ($1..$N) expression against PARAMS.
Returns (values VAL T) on success, or (values NIL NIL) to bail to the normal path
(including positional ? parameters so eval-expr raises sql-unsupported-error)."
  (cond
    ((lit-expr-p expr)
     (values (lit-expr-value expr) t))
    ((param-expr-p expr)
     (let ((idx (param-expr-index expr)))
       (cond
         ((null idx) (values nil nil))
         ((or (null params) (<= idx 0) (> idx (length params)))
          (error 'sql-runtime-error :code "42P02"
                 :message (format nil "no value supplied for parameter $~D" idx)))
         (t (values (aref params (1- idx)) t)))))
    (t (values nil nil))))

(defun %project-sorted-range-fast (sv start end cis)
  "Project all rows in sorted bucket vector SV over [START, END) through integer
column indices CIS into fresh row vectors."
  (let ((ncols (length cis))
        (acc nil))
    (when (< start end)
      (case ncols
        (1 (let ((c0 (aref cis 0)))
             (do ((k start (1+ k)))
                 ((>= k end))
               (dolist (r (cdr (aref sv k)))
                 (push (vector (aref r c0)) acc)))))
        (2 (let ((c0 (aref cis 0))
                 (c1 (aref cis 1)))
             (do ((k start (1+ k)))
                 ((>= k end))
               (dolist (r (cdr (aref sv k)))
                 (push (vector (aref r c0) (aref r c1)) acc)))))
        (3 (let ((c0 (aref cis 0))
                 (c1 (aref cis 1))
                 (c2 (aref cis 2)))
             (do ((k start (1+ k)))
                 ((>= k end))
               (dolist (r (cdr (aref sv k)))
                 (push (vector (aref r c0) (aref r c1) (aref r c2)) acc)))))
        (4 (let ((c0 (aref cis 0))
                 (c1 (aref cis 1))
                 (c2 (aref cis 2))
                 (c3 (aref cis 3)))
             (do ((k start (1+ k)))
                 ((>= k end))
               (dolist (r (cdr (aref sv k)))
                 (push (vector (aref r c0) (aref r c1) (aref r c2) (aref r c3)) acc)))))
        (otherwise
         (do ((k start (1+ k)))
             ((>= k end))
           (dolist (r (cdr (aref sv k)))
             (let ((v (make-array ncols)))
               (dotimes (j ncols)
                 (setf (aref v j) (aref r (aref cis j))))
               (push v acc)))))))
    (nreverse acc)))

(defun %extract-simple-cmp (expr alias)
  "Extract (values COL-NAME OP RHS-EXPR) for `col <op> expr` / `expr <op> col`
where OP is :eq/:lt/:le/:gt/:ge and RHS-EXPR is a literal or numbered parameter,
else NIL."
  (when (binary-expr-p expr)
    (let ((op (binary-expr-op expr)))
      (when (member op '(:eq :lt :le :gt :ge))
        (let ((wl (binary-expr-left expr))
              (wr (binary-expr-right expr))
              (col nil) (rhs nil) (flip nil))
          (cond
            ((and (col-expr-p wl)
                  (or (lit-expr-p wr) (and (param-expr-p wr) (param-expr-index wr))))
             (setq col wl rhs wr))
            ((and (or (lit-expr-p wl) (and (param-expr-p wl) (param-expr-index wl)))
                  (col-expr-p wr))
             (setq col wr rhs wl flip t))
            (t (return-from %extract-simple-cmp nil)))
          (let ((ctbl (col-expr-table col))
                (cname (col-expr-name col)))
            (when (and (or (null ctbl) (string= ctbl alias))
                       (not (%implicit-rowid-col-name-p cname)))
              (values cname (if flip (index-flip-op op) op) rhs))))))))

(defun %temp-shadowed-table-ref-p (db ref)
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

(defvar *prepared-point-lookup-cache* (make-hash-table :test 'eq)
  "Bounded EQ-keyed cache (max 1024 entries) mapping a simple single-table
equality SELECT statement to a resolved plan vector:
  0: tbl       (asql-table, EQ checked against (gethash name (asql-db-tables db)))
  1: cols      (column vector, EQ checked; ALTER TABLE replaces it)
  2: name      (unqualified table name string, no dot)
  3: wci       (WHERE column index)
  4: caff      (WHERE column affinity keyword)
  5: cis       (projected column index vector)
  6: outnames  (projected output column name vector)
  7: param-idx (1-based parameter index for $N, or NIL for literal)
  8: lit-val   (literal value when param-idx is NIL)
  9: ncols     (number of projected columns)
 10: ch        (last seen asql-table-col-hash, EQ checked)
 11: rows      (last seen asql-table-rows, EQ checked)
 12: buckets   (last seen bucket hash table for wci)
 13: c0        (first projected column index, when ncols >= 1)
 14: c1        (second projected column index, when ncols >= 2)")

(defun %project-bucket-2 (bucket c0 c1)
  "Project a 2-column row bucket into fresh 2-element vectors, preserving order."
  (let ((acc nil))
    (dolist (r bucket)
      (let ((v (make-array 2)))
        (setf (aref v 0) (aref r c0)
              (aref v 1) (aref r c1))
        (push v acc)))
    (nreverse acc)))

(defun %project-sorted-range-limit-fast (sv start end desc-p tie-ci tie-desc-p
                                         tie-nulls-first-p limit cis c0 c1 ncols)
  "Project up to LIMIT rows from sorted bucket vector SV over [START, END).
Walks buckets forward (ASC) or backward (DESC). When TIE-CI is non-NIL, each
visited bucket with >1 row is stably sorted by column TIE-CI with TIE-DESC-P
and TIE-NULLS-FIRST-P, preserving table order for remaining ties."
  (when (or (<= limit 0) (>= start end))
    (return-from %project-sorted-range-limit-fast nil))
  (let ((acc nil)
        (remaining limit)
        (step (if desc-p -1 1))
        (cur (if desc-p (1- end) start))
        (stop (if desc-p (1- start) end))
        (tie-cmp (when tie-ci
                   (lambda (a b)
                     (let ((va (aref a tie-ci))
                           (vb (aref b tie-ci)))
                       (cond
                         ((and (integerp va) (integerp vb))
                          (if tie-desc-p (> va vb) (< va vb)))
                         (t
                          (let ((an (sql-null-p va))
                                (bn (sql-null-p vb)))
                            (cond ((and an bn) nil)
                                  (an tie-nulls-first-p)
                                  (bn (not tie-nulls-first-p))
                                  (t (let ((c (sql-value-compare va vb)))
                                       (if tie-desc-p (> c 0) (< c 0)))))))))))))
    (do ((k cur (+ k step)))
        ((or (= k stop) (<= remaining 0)) (nreverse acc))
      (let ((bucket (cdr (aref sv k))))
        (when (and tie-cmp (cdr bucket))
          (setq bucket (stable-sort (copy-list bucket) tie-cmp)))
        (case ncols
          (1 (dolist (r bucket)
               (let ((v (make-array 1)))
                 (setf (aref v 0) (aref r c0))
                 (push v acc))
               (when (= (decf remaining) 0) (return))))
          (2 (dolist (r bucket)
               (let ((v (make-array 2)))
                 (setf (aref v 0) (aref r c0)
                       (aref v 1) (aref r c1))
                 (push v acc))
               (when (= (decf remaining) 0) (return))))
          (otherwise
           (dolist (r bucket)
             (let ((v (make-array ncols)))
               (dotimes (j ncols)
                 (setf (aref v j) (aref r (aref cis j))))
               (push v acc))
             (when (= (decf remaining) 0) (return)))))))))

(defun %exec-range-limit-plan (plan params db)
  "Execute a cached 22-element range-scan ORDER BY LIMIT plan vector.
Returns (values OUTNAMES ROWS T) when handled, or (values NIL NIL NIL) to bail."
  (let ((tt (asql-db-temp-tables db))
        (tv (asql-db-temp-views db))
        (fts (asql-db-fts-tables db))
        (att (asql-db-attached db)))
    (when (and (or (null tt) (= (hash-table-count tt) 0))
               (or (null tv) (= (hash-table-count tv) 0))
               (or (null fts) (= (hash-table-count fts) 0))
               (or (null att) (= (hash-table-count att) 0)))
      (let ((tbl (svref plan 0))
            (name (svref plan 2)))
        (when (and (eq tbl (gethash name (asql-db-tables db)))
                   (eq (asql-table-columns tbl) (svref plan 1)))
          (let ((pidx (svref plan 9))
                (lim-pidx (svref plan 11))
                (lval nil)
                (lim nil)
                (ok t))
            (cond
              ((null pidx) (setq lval (svref plan 10)))
              ((and (vectorp params) (>= pidx 1) (<= pidx (length params)))
               (setq lval (aref params (1- pidx))))
              (t (setq ok nil)))
            (when ok
              (cond
                ((null lim-pidx) (setq lim (svref plan 12)))
                ((and (vectorp params) (>= lim-pidx 1) (<= lim-pidx (length params)))
                 (setq lim (aref params (1- lim-pidx))))
                (t (setq ok nil))))
            (when (and ok (integerp lim) (>= lim 0))
              (let ((outnames (svref plan 7)))
                (when (= lim 0)
                  (return-from %exec-range-limit-plan (values outnames nil t)))
                (when (or (eq lval :null) (eq lval +sql-null+))
                  (return-from %exec-range-limit-plan (values outnames nil t)))
                (when (integerp lval)
                  (let* ((ch (asql-table-col-hash tbl))
                         (rows (asql-table-rows tbl))
                         (cached-sv (svref plan 19))
                         (sv (if (and cached-sv ch
                                      (eq ch (svref plan 17))
                                      (eq rows (svref plan 18)))
                                 cached-sv
                                 (let ((built (table-col-sorted tbl (svref plan 3))))
                                   (when (vectorp built)
                                     (setf (svref plan 17) (asql-table-col-hash tbl)
                                           (svref plan 18) (asql-table-rows tbl)
                                           (svref plan 19) built))
                                   built))))
                    (when sv
                      (let* ((n (length sv))
                             (wop (svref plan 5))
                             (start (case wop
                                      (:gt (sorted-bucket-lower sv lval t))
                                      (:ge (sorted-bucket-lower sv lval nil))
                                      (t 0)))
                             (end (case wop
                                    (:lt (sorted-bucket-upper sv lval t))
                                    (:le (sorted-bucket-upper sv lval nil))
                                    (t n))))
                        (return-from %exec-range-limit-plan
                          (values outnames
                                  (%project-sorted-range-limit-fast
                                   sv start end
                                   (svref plan 13)
                                   (svref plan 14) (svref plan 15) (svref plan 16)
                                   lim (svref plan 6)
                                   (svref plan 20) (svref plan 21) (svref plan 8))
                                  t)))))))))))))
  (values nil nil nil))

(defun %try-exec-simple-range-limit (stmt db params)
  "Fast path for single-table:
  SELECT col1, ... FROM tbl WHERE col op val ORDER BY col [ASC|DESC][, col2 [ASC|DESC] [NULLS FIRST|LAST]] LIMIT N
where op is :gt/:ge/:lt/:le, col and optional col2 use BINARY collation,
col has non-TEXT affinity, and val/N are literals or numbered parameters.
Returns (values OUTNAMES ROWS T) when handled, or (values NIL NIL NIL) to bail."
  (let ((from (stmt-select-from stmt))
        (where (stmt-select-where stmt))
        (items (stmt-select-columns stmt))
        (order-by (stmt-select-order-by stmt))
        (limit (stmt-select-limit stmt)))
    (unless (and items order-by (null (cddr order-by)) limit
                 (table-ref-p from) (binary-expr-p where)
                 (or (lit-expr-p limit)
                     (and (param-expr-p limit) (param-expr-index limit))))
      (return-from %try-exec-simple-range-limit (values nil nil nil)))
    (let ((fts (asql-db-fts-tables db)))
      (when (and fts (> (hash-table-count fts) 0))
        (return-from %try-exec-simple-range-limit (values nil nil nil))))
    (when (%temp-shadowed-table-ref-p db from)
      (return-from %try-exec-simple-range-limit (values nil nil nil)))
    (let* ((name (table-ref-name from))
           (schema (asql.sql::table-ref-schema from))
           (alias (or (table-ref-alias from) name))
           (wop (binary-expr-op where)))
      (unless (member wop '(:gt :ge :lt :le))
        (return-from %try-exec-simple-range-limit (values nil nil nil)))
      (multiple-value-bind (wname op rhs) (%extract-simple-cmp where alias)
        (unless (and wname (member op '(:gt :ge :lt :le)))
          (return-from %try-exec-simple-range-limit (values nil nil nil)))
        (let* ((oi1 (first order-by))
               (e1 (order-item-expr oi1))
               (oi2 (second order-by))
               (e2 (when oi2 (order-item-expr oi2))))
          (unless (and (col-expr-p e1)
                       (or (null (col-expr-table e1))
                           (string= (col-expr-table e1) alias))
                       (not (%implicit-rowid-col-name-p (col-expr-name e1)))
                       (string= (col-expr-name e1) wname))
            (return-from %try-exec-simple-range-limit (values nil nil nil)))
          (when oi2
            (unless (and (col-expr-p e2)
                         (or (null (col-expr-table e2))
                             (string= (col-expr-table e2) alias))
                         (not (%implicit-rowid-col-name-p (col-expr-name e2))))
              (return-from %try-exec-simple-range-limit (values nil nil nil))))
          (let ((tbl (find-table db (db-qual-name schema name))))
            (unless tbl
              (return-from %try-exec-simple-range-limit (values nil nil nil)))
            (let* ((cnames (table-col-name-vec tbl))
                   (cols (asql-table-columns tbl))
                   (wci (position wname cnames :test #'string=))
                   (tie-ci (when oi2
                             (position (col-expr-name e2) cnames :test #'string=))))
              (unless (and wci (or (null oi2) tie-ci))
                (return-from %try-exec-simple-range-limit (values nil nil nil)))
              (let* ((wcol (aref cols wci))
                     (caff (sql-type-affinity (colinfo-type wcol))))
                (unless (and (string= (colinfo-collation wcol) "BINARY")
                             (not (eq caff :text)))
                  (return-from %try-exec-simple-range-limit (values nil nil nil)))
                (when tie-ci
                  (unless (string= (colinfo-collation (aref cols tie-ci)) "BINARY")
                    (return-from %try-exec-simple-range-limit (values nil nil nil))))
                (multiple-value-bind (cis outnames)
                    (%resolve-simple-proj-cols items cnames alias)
                  (unless cis
                    (return-from %try-exec-simple-range-limit (values nil nil nil)))
                  ;; Bail if an output alias shadows an ORDER BY column with a different base column.
                  (let ((p1 (position wname outnames :test #'string=)))
                    (when (and p1 (/= (aref cis p1) wci))
                      (return-from %try-exec-simple-range-limit (values nil nil nil))))
                  (when tie-ci
                    (let ((p2 (position (col-expr-name e2) outnames :test #'string=)))
                      (when (and p2 (/= (aref cis p2) tie-ci))
                        (return-from %try-exec-simple-range-limit (values nil nil nil)))))
                  (let* ((ncols (length cis))
                         (c0 (if (>= ncols 1) (aref cis 0) 0))
                         (c1 (if (>= ncols 2) (aref cis 1) 0))
                         (desc-p (eq (order-item-dir oi1) :desc))
                         (tie-dir (when oi2 (if (eq (order-item-dir oi2) :desc) :desc :asc)))
                         (tie-desc-p (eq tie-dir :desc))
                         (tie-nulls-first-p
                           (when oi2
                             (eq (order-nulls-effective tie-dir (order-item-nulls oi2)) :first))))
                    ;; Populate bounded cache when unqualified, non-dotted, no ATTACH/TEMP/FTS.
                    (let ((tt (asql-db-temp-tables db))
                          (tv (asql-db-temp-views db))
                          (att (asql-db-attached db)))
                      (when (and (null schema)
                                 (not (find #\. name))
                                 (or (null tt) (= (hash-table-count tt) 0))
                                 (or (null tv) (= (hash-table-count tv) 0))
                                 (or (null att) (= (hash-table-count att) 0))
                                 (eq tbl (gethash name (asql-db-tables db)))
                                 (or (lit-expr-p rhs)
                                     (and (param-expr-p rhs) (param-expr-index rhs))))
                        (let ((new-plan (make-array 22)))
                          (setf (aref new-plan 0) tbl
                                (aref new-plan 1) cols
                                (aref new-plan 2) name
                                (aref new-plan 3) wci
                                (aref new-plan 4) caff
                                (aref new-plan 5) op
                                (aref new-plan 6) cis
                                (aref new-plan 7) outnames
                                (aref new-plan 8) ncols
                                (aref new-plan 9) (if (param-expr-p rhs) (param-expr-index rhs) nil)
                                (aref new-plan 10) (if (lit-expr-p rhs) (lit-expr-value rhs) nil)
                                (aref new-plan 11) (if (param-expr-p limit) (param-expr-index limit) nil)
                                (aref new-plan 12) (if (lit-expr-p limit) (lit-expr-value limit) nil)
                                (aref new-plan 13) desc-p
                                (aref new-plan 14) tie-ci
                                (aref new-plan 15) tie-desc-p
                                (aref new-plan 16) tie-nulls-first-p
                                (aref new-plan 17) nil
                                (aref new-plan 18) nil
                                (aref new-plan 19) nil
                                (aref new-plan 20) c0
                                (aref new-plan 21) c1)
                          (when (>= (hash-table-count *prepared-point-lookup-cache*) 1024)
                            (clrhash *prepared-point-lookup-cache*))
                          (setf (gethash stmt *prepared-point-lookup-cache*) new-plan))))
                    (multiple-value-bind (lim ok-lim)
                        (%simple-lit-or-param-val limit params)
                      (unless (and ok-lim (integerp lim) (>= lim 0))
                        (return-from %try-exec-simple-range-limit (values nil nil nil)))
                      (multiple-value-bind (lval ok-val)
                          (%simple-lit-or-param-val rhs params)
                        (unless ok-val
                          (return-from %try-exec-simple-range-limit (values nil nil nil)))
                        (when (= lim 0)
                          (return-from %try-exec-simple-range-limit (values outnames nil t)))
                        (when (or (eq lval :null) (eq lval +sql-null+))
                          (return-from %try-exec-simple-range-limit (values outnames nil t)))
                        (unless (integerp lval)
                          (return-from %try-exec-simple-range-limit (values nil nil nil)))
                        (let ((sv (table-col-sorted tbl wci)))
                          (unless sv
                            (return-from %try-exec-simple-range-limit (values nil nil nil)))
                          (let* ((n (length sv))
                                 (start (case op
                                          (:gt (sorted-bucket-lower sv lval t))
                                          (:ge (sorted-bucket-lower sv lval nil))
                                          (t 0)))
                                 (end (case op
                                        (:lt (sorted-bucket-upper sv lval t))
                                        (:le (sorted-bucket-upper sv lval nil))
                                        (t n))))
                            (return-from %try-exec-simple-range-limit
                              (values outnames
                                      (%project-sorted-range-limit-fast
                                       sv start end desc-p
                                       tie-ci tie-desc-p tie-nulls-first-p
                                       lim cis c0 c1 ncols)
                                      t))))))))))))))))

(defun %exec-simple-point-lookup (stmt db params)
  "Zero-overhead fast path for single-table `SELECT col1, ... FROM tbl WHERE col = val`
or `WHERE col op1 val1 AND col op2 val2` (range on one BINARY column), where val is a
literal or numbered parameter ($1..$N), with no aggregates, windows, GROUP BY, HAVING,
ORDER BY, LIMIT, OFFSET, DISTINCT, CTEs, virtual tables, implicit rowid refs, or
affinity-converting comparisons.
Also dispatches cached/uncached single-table `WHERE col op val ORDER BY col [ASC|DESC][, col2 ...] LIMIT N`.
Returns (values OUTNAMES ROWS T) when handled, or (values NIL NIL NIL) to fall back."
  (when *cte-env*
    (return-from %exec-simple-point-lookup (values nil nil nil)))
  ;; Fast path: bounded EQ-keyed cache hit for single-table `col = $N` / `col = lit`
  ;; (15-slot vector) or range-scan ORDER BY LIMIT (22-slot vector).
  (let ((plan (gethash stmt *prepared-point-lookup-cache*)))
    (when plan
      (when (= (length plan) 22)
        (multiple-value-bind (rcols rrows rhit)
            (%exec-range-limit-plan plan params db)
          (when rhit
            (return-from %exec-simple-point-lookup (values rcols rrows t))))
        (return-from %exec-simple-point-lookup (values nil nil nil)))
      (let ((tt (asql-db-temp-tables db))
            (tv (asql-db-temp-views db))
            (fts (asql-db-fts-tables db))
            (att (asql-db-attached db)))
        (when (and (or (null tt) (= (hash-table-count tt) 0))
                   (or (null tv) (= (hash-table-count tv) 0))
                   (or (null fts) (= (hash-table-count fts) 0))
                   (or (null att) (= (hash-table-count att) 0)))
          (let* ((tbl (svref plan 0))
                 (name (svref plan 2)))
            (when (and (eq tbl (gethash name (asql-db-tables db)))
                       (eq (asql-table-columns tbl) (svref plan 1)))
              (let* ((pidx (svref plan 7))
                     (lval nil)
                     (ok nil))
                (cond
                  ((null pidx)
                   (setq lval (svref plan 8) ok t))
                  ((and (vectorp params) (>= pidx 1) (<= pidx (length params)))
                   (setq lval (aref params (1- pidx)) ok t)))
                (when ok
                  (let ((outnames (svref plan 6)))
                    (when (or (eq lval :null) (eq lval +sql-null+))
                      (return-from %exec-simple-point-lookup (values outnames nil t)))
                    (let ((caff (svref plan 4)))
                      (when (or (and (integerp lval) (not (eq caff :text)))
                                (and (stringp lval) (not (sql-numeric-affinity-p caff))))
                        (let* ((ch (asql-table-col-hash tbl))
                               (rows (asql-table-rows tbl))
                               (buckets (if (and ch
                                                 (eq ch (svref plan 10))
                                                 (eq rows (svref plan 11)))
                                            (svref plan 12)
                                            (let ((b (table-col-buckets tbl (svref plan 3))))
                                              (setf (svref plan 10) (asql-table-col-hash tbl)
                                                    (svref plan 11) (asql-table-rows tbl)
                                                    (svref plan 12) b)
                                              b)))
                               (bucket (gethash lval buckets))
                               (ncols (svref plan 9)))
                          (return-from %exec-simple-point-lookup
                            (values outnames
                                    (if (null bucket)
                                        nil
                                        (if (= ncols 2)
                                            (%project-bucket-2 bucket (svref plan 13) (svref plan 14))
                                            (%project-row-list-fast bucket (svref plan 5))))
                                    t))))))))))))))
  (when (or (stmt-select-group-by stmt)
            (stmt-select-having stmt)
            (stmt-select-offset stmt)
            (stmt-select-distinct stmt)
            (stmt-select-distinct-on stmt))
    (return-from %exec-simple-point-lookup (values nil nil nil)))
  (when (or (stmt-select-order-by stmt)
            (stmt-select-limit stmt))
    (return-from %exec-simple-point-lookup
      (%try-exec-simple-range-limit stmt db params)))
  (let ((from (stmt-select-from stmt))
        (where (stmt-select-where stmt))
        (items (stmt-select-columns stmt)))
    (unless (and items (table-ref-p from) (binary-expr-p where))
      (return-from %exec-simple-point-lookup (values nil nil nil)))
    (let ((fts (asql-db-fts-tables db)))
      (when (and fts (> (hash-table-count fts) 0))
        (return-from %exec-simple-point-lookup (values nil nil nil))))
    (let* ((name (table-ref-name from))
           (schema (asql.sql::table-ref-schema from))
           (alias (or (table-ref-alias from) name))
           (wop (binary-expr-op where)))
      ;; Bail to normal exec-select-simple when SCHEMA is explicit "temp", or when
      ;; unqualified/public and a TEMP table or TEMP view shadows NAME.
      (when (%temp-shadowed-table-ref-p db from)
        (return-from %exec-simple-point-lookup (values nil nil nil)))
      ;; Case 1: single equality `col = expr` / `expr = col`
      (when (eq wop :eq)
        (multiple-value-bind (wname op rhs) (%extract-simple-cmp where alias)
          (declare (ignore op))
          (unless wname
            (return-from %exec-simple-point-lookup (values nil nil nil)))
          (let ((tbl (find-table db (db-qual-name schema name))))
            (unless tbl
              (return-from %exec-simple-point-lookup (values nil nil nil)))
            (let* ((cnames (table-col-name-vec tbl))
                   (cols (asql-table-columns tbl))
                   (wci (position wname cnames :test #'string=)))
              (unless wci
                (return-from %exec-simple-point-lookup (values nil nil nil)))
              (let* ((wcol (aref cols wci))
                     (caff (sql-type-affinity (colinfo-type wcol))))
                (unless (string= (colinfo-collation wcol) "BINARY")
                  (return-from %exec-simple-point-lookup (values nil nil nil)))
                (multiple-value-bind (cis outnames)
                    (%resolve-simple-proj-cols items cnames alias)
                  (unless cis
                    (return-from %exec-simple-point-lookup (values nil nil nil)))
                  ;; Populate bounded cache when unqualified, non-dotted, no ATTACH/TEMP/FTS.
                  (let ((tt (asql-db-temp-tables db))
                        (tv (asql-db-temp-views db))
                        (att (asql-db-attached db)))
                    (when (and (null schema)
                               (not (find #\. name))
                               (or (null tt) (= (hash-table-count tt) 0))
                               (or (null tv) (= (hash-table-count tv) 0))
                               (or (null att) (= (hash-table-count att) 0))
                               (eq tbl (gethash name (asql-db-tables db)))
                               (or (lit-expr-p rhs)
                                   (and (param-expr-p rhs) (param-expr-index rhs))))
                      (let* ((ncols (length cis))
                             (pidx (if (param-expr-p rhs) (param-expr-index rhs) nil))
                             (lval-cache (if (lit-expr-p rhs) (lit-expr-value rhs) nil))
                             (new-plan (make-array 15)))
                        (setf (aref new-plan 0) tbl
                              (aref new-plan 1) cols
                              (aref new-plan 2) name
                              (aref new-plan 3) wci
                              (aref new-plan 4) caff
                              (aref new-plan 5) cis
                              (aref new-plan 6) outnames
                              (aref new-plan 7) pidx
                              (aref new-plan 8) lval-cache
                              (aref new-plan 9) ncols
                              (aref new-plan 10) nil
                              (aref new-plan 11) nil
                              (aref new-plan 12) nil
                              (aref new-plan 13) (if (>= ncols 1) (aref cis 0) 0)
                              (aref new-plan 14) (if (>= ncols 2) (aref cis 1) 0))
                        (when (>= (hash-table-count *prepared-point-lookup-cache*) 1024)
                          (clrhash *prepared-point-lookup-cache*))
                        (setf (gethash stmt *prepared-point-lookup-cache*) new-plan))))
                  (multiple-value-bind (lval ok)
                      (%simple-lit-or-param-val rhs params)
                    (unless ok
                      (return-from %exec-simple-point-lookup (values nil nil nil)))
                    (when (or (eq lval :null) (eq lval +sql-null+))
                      (return-from %exec-simple-point-lookup (values outnames nil t)))
                    (unless (and (or (integerp lval) (stringp lval))
                                 (if (integerp lval)
                                     (not (eq caff :text))
                                     (not (sql-numeric-affinity-p caff))))
                      (return-from %exec-simple-point-lookup (values nil nil nil)))
                    (let ((bucket (gethash lval (table-col-buckets tbl wci))))
                      (return-from %exec-simple-point-lookup
                        (values outnames (%project-row-list-fast bucket cis) t))))))))))
      ;; Case 2: two-sided range `col op1 expr1 AND col op2 expr2` on one integer-bound column
      (when (eq wop :and)
        (multiple-value-bind (c1 op1 e1) (%extract-simple-cmp (binary-expr-left where) alias)
          (unless (and c1 (member op1 '(:gt :ge :lt :le)))
            (return-from %exec-simple-point-lookup (values nil nil nil)))
          (multiple-value-bind (c2 op2 e2) (%extract-simple-cmp (binary-expr-right where) alias)
            (unless (and c2 (string= c1 c2) (member op2 '(:gt :ge :lt :le)))
              (return-from %exec-simple-point-lookup (values nil nil nil)))
            (let ((tbl (find-table db (db-qual-name schema name))))
              (unless tbl
                (return-from %exec-simple-point-lookup (values nil nil nil)))
              (let* ((cnames (table-col-name-vec tbl))
                     (cols (asql-table-columns tbl))
                     (wci (position c1 cnames :test #'string=)))
                (unless wci
                  (return-from %exec-simple-point-lookup (values nil nil nil)))
                (let* ((wcol (aref cols wci))
                       (caff (sql-type-affinity (colinfo-type wcol))))
                  (unless (and (string= (colinfo-collation wcol) "BINARY")
                               (not (eq caff :text)))
                    (return-from %exec-simple-point-lookup (values nil nil nil)))
                  (multiple-value-bind (cis outnames)
                      (%resolve-simple-proj-cols items cnames alias)
                    (unless cis
                      (return-from %exec-simple-point-lookup (values nil nil nil)))
                    (multiple-value-bind (v1 ok1) (%simple-lit-or-param-val e1 params)
                      (unless ok1
                        (return-from %exec-simple-point-lookup (values nil nil nil)))
                      (multiple-value-bind (v2 ok2) (%simple-lit-or-param-val e2 params)
                        (unless ok2
                          (return-from %exec-simple-point-lookup (values nil nil nil)))
                        (when (or (eq v1 :null) (eq v1 +sql-null+)
                                  (eq v2 :null) (eq v2 +sql-null+))
                          (return-from %exec-simple-point-lookup (values outnames nil t)))
                        (unless (and (integerp v1) (integerp v2))
                          (return-from %exec-simple-point-lookup (values nil nil nil)))
                        (let ((sv (table-col-sorted tbl wci)))
                          (unless sv
                            (return-from %exec-simple-point-lookup (values nil nil nil)))
                          ;; Compute tightest [lo, hi) bounds without list allocation
                          (let ((lo nil) (lo-s nil) (hi nil) (hi-s nil))
                            (cond
                              ((or (eq op1 :gt) (eq op1 :ge))
                               (setq lo v1 lo-s (eq op1 :gt)))
                              ((or (eq op1 :lt) (eq op1 :le))
                               (setq hi v1 hi-s (eq op1 :lt))))
                            (cond
                              ((or (eq op2 :gt) (eq op2 :ge))
                               (let ((st (eq op2 :gt)))
                                 (when (or (null lo)
                                           (> v2 lo)
                                           (and (= v2 lo) st (not lo-s)))
                                   (setq lo v2 lo-s st))))
                              ((or (eq op2 :lt) (eq op2 :le))
                               (let ((st (eq op2 :lt)))
                                 (when (or (null hi)
                                           (< v2 hi)
                                           (and (= v2 hi) st (not hi-s)))
                                   (setq hi v2 hi-s st)))))
                            (let* ((n (length sv))
                                   (start (if lo (sorted-bucket-lower sv lo lo-s) 0))
                                   (end (if hi (sorted-bucket-upper sv hi hi-s) n)))
                              (return-from %exec-simple-point-lookup
                                (values outnames (%project-sorted-range-fast sv start end cis) t))))))))))))))))
  (values nil nil nil))

(defun %compile-facc-fast-spec (acc)
  "Compile a FACC into a compact fast-eval spec, or NIL to fall back.
Specs:
  (:count-all)
  (:count-col left-p ci)
  (:sum-col left-p ci)
  (:sum-bin op left1-p ci1 left2-p ci2)   ; op in (:add :sub :mul)
  (:min-col left-p ci)
  (:max-col left-p ci)"
  (let ((kind (facc-kind acc))
        (arg (facc-arg acc)))
    (cond
      ((eq kind :count-all) '(:count-all))
      ((colref-node-p arg)
       (let ((lp (= (colref-node-gi arg) 0))
             (ci (colref-node-ci arg)))
         (case kind
           (:count (list :count-col lp ci))
           (:sum (list :sum-col lp ci))
           (:min (list :min-col lp ci))
           (:max (list :max-col lp ci))
           (otherwise nil))))
      ((and (eq kind :sum)
            (binary-expr-p arg)
            (member (binary-expr-op arg) '(:add :sub :mul))
            (colref-node-p (binary-expr-left arg))
            (colref-node-p (binary-expr-right arg)))
       (let ((l (binary-expr-left arg))
             (r (binary-expr-right arg)))
         (list :sum-bin (binary-expr-op arg)
               (= (colref-node-gi l) 0) (colref-node-ci l)
               (= (colref-node-gi r) 0) (colref-node-ci r))))
      (t nil))))

(defun %facc-finalize-val (v)
  (if (and (consp v) (eq (car v) :pg-dec))
      (pg-decimal-parts-to-float (cadr v) (cddr v))
      v))

(defun %facc-sum-add-val (total v &optional pg-p)
  (let ((nv (if (eq v :sql-null) v (sql-to-number v))))
    (cond
      ((eq nv :sql-null) total)
      ((eq total :sql-null) nv)
      ((and (integerp total) (integerp nv))
       (let ((s (+ total nv)))
         (if (or (< s +sql-int64-min+) (> s +sql-int64-max+))
             (error 'sql-runtime-error :code "22003" :message "integer overflow")
             s)))
      (pg-p
       (if (and (consp total) (eq (car total) :pg-dec))
           (multiple-value-bind (mn sn) (pg-number-decimal-parts nv)
             (if mn
                 (multiple-value-bind (nm ns)
                     (pg-decimal-add-parts (cadr total) (cddr total) mn sn)
                   (cons :pg-dec (cons nm ns)))
                 (+ (pg-decimal-parts-to-float (cadr total) (cddr total))
                    (sql-to-float nv))))
           (multiple-value-bind (m1 s1) (pg-number-decimal-parts total)
             (if m1
                 (multiple-value-bind (m2 s2) (pg-number-decimal-parts nv)
                   (if m2
                       (multiple-value-bind (nm ns)
                           (pg-decimal-add-parts m1 s1 m2 s2)
                         (cons :pg-dec (cons nm ns)))
                       (sql-arith :add total nv)))
                 (sql-arith :add total nv)))))
      (t (sql-arith :add total nv)))))

(defun %facc-spec-update (resv i sp lr rr &optional pg-p)
  "Apply one compiled fast-eval spec SP to accumulator slot I of RESV for pair (LR, RR).
Kept in a separate function to avoid Arterial c55 dotimes+let+setf(aref) miscompile."
  (let ((kind (first sp)))
    (cond
      ((eq kind :count-all)
       (setf (aref resv i) (1+ (aref resv i))))
      ((eq kind :count-col)
       (let ((v (aref (if (second sp) lr rr) (third sp))))
         (unless (eq v :sql-null)
           (setf (aref resv i) (1+ (aref resv i))))))
      ((eq kind :sum-col)
       (let ((v (aref (if (second sp) lr rr) (third sp))))
         (unless (eq v :sql-null)
           (setf (aref resv i) (%facc-sum-add-val (aref resv i) v pg-p)))))
      ((eq kind :sum-bin)
       (let* ((op (second sp))
              (x (aref (if (third sp) lr rr) (fourth sp)))
              (y (aref (if (fifth sp) lr rr) (sixth sp))))
         (unless (or (eq x :sql-null) (eq y :sql-null))
           (let ((v (if (and (integerp x) (integerp y)
                             (>= x -1000000000000000) (<= x 1000000000000000)
                             (>= y -1000000000000000) (<= y 1000000000000000))
                        (cond ((eq op :add) (+ x y))
                              ((eq op :sub) (- x y))
                              (t (sql-int64-or-real (* x y))))
                        (sql-arith op x y))))
             (setf (aref resv i) (%facc-sum-add-val (aref resv i) v pg-p))))))
      ((eq kind :min-col)
       (let ((v (aref (if (second sp) lr rr) (third sp))))
         (unless (eq v :sql-null)
           (let ((best (aref resv i)))
             (when (or (eq best :sql-null) (< (sql-value-compare v best) 0))
               (setf (aref resv i) v))))))
      ((eq kind :max-col)
       (let ((v (aref (if (second sp) lr rr) (third sp))))
         (unless (eq v :sql-null)
           (let ((best (aref resv i)))
             (when (or (eq best :sql-null) (> (sql-value-compare v best) 0))
               (setf (aref resv i) v)))))))))

(defun %fused-join-aggregate-fast (stmt db params outers)
  "Like FUSED-JOIN-AGGREGATE, but bypasses EVAL-EXPR and COLGROUP mutation for
simple COUNT(*)/COUNT(col)/SUM(col)/SUM(col op col)/MIN(col)/MAX(col) accumulators
when WHERE is absent."
  (let ((plan (fused-join-agg-plan stmt db)))
    (when plan
      (let* ((where (jagg-plan-where plan))
             (accs (jagg-plan-accs plan))
             (specs (when (null where)
                      (let ((out nil) (ok t))
                        (dolist (a accs (when ok (nreverse out)))
                          (let ((sp (%compile-facc-fast-spec a)))
                            (if sp (push sp out) (progn (setq ok nil) (return)))))))))
        (unless specs
          (return-from %fused-join-aggregate-fast
            (fused-join-aggregate stmt db params outers)))
        (let* ((lrows (asql-table-rows (jagg-plan-ltable plan)))
               (rrows (asql-table-rows (jagg-plan-rtable plan)))
               (lpos (jagg-plan-key-left plan))
               (rpos (jagg-plan-key-right plan))
               (ht (make-hash-table :test 'equal :size (max 16 (length rrows))))
               (bkeys nil)
               (nspecs (length specs))
               (pg-p (postgres-dialect-p)))
          ;; build side: skip sql-value-key for integer keys (99%+ case)
          (dolist (rr rrows)
            (let ((v (aref rr rpos)))
              (unless (eq v :sql-null)
                (let ((k (if (integerp v) v (sql-value-key v))))
                  (push rr (gethash k ht))))))
          ;; preserve right-source row order inside each bucket
          (maphash (lambda (k v) (declare (ignore v)) (push k bkeys)) ht)
          (dolist (k bkeys)
            (setf (gethash k ht) (nreverse (gethash k ht))))
          ;; ultra-fast inline path for COUNT(*) + SUM(col1 + col2)
          ;; Uses literal fixnum guard (-1e15..1e15) instead of global bignum
          ;; +sql-int64-min/max+ so Arterial c55 keeps the loop pure fixnum.
          (when (and (= nspecs 2)
                     (eq (first (first specs)) :count-all)
                     (eq (first (second specs)) :sum-bin)
                     (eq (second (second specs)) :add))
            (let* ((s2 (second specs))
                   (lp1 (third s2)) (ci1 (fourth s2))
                   (lp2 (fifth s2)) (ci2 (sixth s2))
                   (cnt 0)
                   (int-sum 0)
                   (any-non-null nil)
                   (slow nil)
                   (total :sql-null))
              ;; Hoist left/right side selection out of the inner pair loop.
              (if (and lp1 (not lp2))
                  (dolist (lr lrows)
                    (let ((kv (aref lr lpos)))
                      (unless (eq kv :sql-null)
                        (let ((bucket (gethash (if (integerp kv) kv (sql-value-key kv)) ht)))
                          (dolist (rr bucket)
                            (incf cnt)
                            (let ((x (aref lr ci1))
                                  (y (aref rr ci2)))
                              (unless (or (eq x :sql-null) (eq y :sql-null))
                                (if (and (not slow) (integerp x) (integerp y)
                                         (>= x -1000000000000000) (<= x 1000000000000000)
                                         (>= y -1000000000000000) (<= y 1000000000000000)
                                         (>= int-sum -1000000000000000) (<= int-sum 1000000000000000))
                                    (progn
                                      (setq any-non-null t)
                                      (incf int-sum (+ x y)))
                                    (progn
                                      (unless slow
                                        (setq slow t
                                              total (if any-non-null int-sum :sql-null)))
                                      (setq total (%facc-sum-add-val total (sql-arith :add x y) pg-p)))))))))))
                  (dolist (lr lrows)
                    (let ((kv (aref lr lpos)))
                      (unless (eq kv :sql-null)
                        (let ((bucket (gethash (if (integerp kv) kv (sql-value-key kv)) ht)))
                          (dolist (rr bucket)
                            (incf cnt)
                            (let ((x (aref (if lp1 lr rr) ci1))
                                  (y (aref (if lp2 lr rr) ci2)))
                              (unless (or (eq x :sql-null) (eq y :sql-null))
                                (if (and (not slow) (integerp x) (integerp y)
                                         (>= x -1000000000000000) (<= x 1000000000000000)
                                         (>= y -1000000000000000) (<= y 1000000000000000)
                                         (>= int-sum -1000000000000000) (<= int-sum 1000000000000000))
                                    (progn
                                      (setq any-non-null t)
                                      (incf int-sum (+ x y)))
                                    (progn
                                      (unless slow
                                        (setq slow t
                                              total (if any-non-null int-sum :sql-null)))
                                      (setq total (%facc-sum-add-val total (sql-arith :add x y) pg-p))))))))))))
              (let ((final-total (cond (slow (%facc-finalize-val total))
                                       (any-non-null int-sum)
                                       (t :sql-null))))
                (return-from %fused-join-aggregate-fast
                  (values (jagg-plan-outnames plan) (list (vector cnt final-total)) t)))))
          ;; general compiled-spec path (zero eval-expr / zero colgroup mutation)
          ;; Build initial resv via dolist + coerce (avoids dotimes+let+setf aref).
          (let* ((specv (coerce specs 'vector))
                 (resv (let ((init nil))
                         (dolist (sp specs (coerce (nreverse init) 'vector))
                           (let ((k (first sp)))
                             (push (if (or (eq k :count-all) (eq k :count-col)) 0 :sql-null)
                                   init))))))
            (dolist (lr lrows)
              (let ((kv (aref lr lpos)))
                (unless (eq kv :sql-null)
                  (let ((bucket (gethash (if (integerp kv) kv (sql-value-key kv)) ht)))
                    (dolist (rr bucket)
                      (dotimes (i nspecs)
                        (%facc-spec-update resv i (aref specv i) lr rr pg-p)))))))
            (when pg-p
              (do ((i 0 (1+ i)))
                  ((>= i nspecs))
                (setf (aref resv i) (%facc-finalize-val (aref resv i)))))
            (values (jagg-plan-outnames plan) (list resv) t)))))))

(defun %dedup-distinct-on (records distinct-on outnames db params outers groups)
  "Deduplicate OROW RECORDS by DISTINCT-ON key expressions, keeping the first
row seen per key tuple (call after ORDER BY when ORDER BY is present)."
  (let ((seen (make-hash-table :test 'equal))
        (colls (mapcar (lambda (e) (expr-collation-name e db groups)) distinct-on))
        (acc nil))
    (dolist (rec records (nreverse acc))
      (let* ((baseframe (orow-base-frame rec))
             (outgroup (make-colgroup :alias nil :names outnames :values (orow-values rec)))
             (ec (make-ectx :frame (or baseframe (make-rowframe :groups (list outgroup)))
                            :outers (if baseframe
                                        (cons (make-rowframe :groups (list outgroup)) outers)
                                        outers)
                            :db db :params params
                            :agg (orow-agg rec)))
             (key nil))
        (do ((es distinct-on (cdr es))
             (cs colls (cdr cs)))
            ((null es))
          (push (sql-collate-key (eval-expr (car es) ec) (car cs)) key))
        (setq key (nreverse key))
        (unless (nth-value 1 (gethash key seen))
          (setf (gethash key seen) t)
          (push rec acc))))))

(defun %sort-records-fast (records outnames proj order-by db params outers groups)
  "Fast ORDER BY for projected OROW RECORDS when every sort term is either a
1-based integer output position or an unqualified column name uniquely matching
OUTNAMES.  Reads keys directly via AREF without per-row ROWFRAME/ECTX allocation.
Falls back to SORT-RECORDS otherwise."
  (when (or (null records) (null (cdr records)))
    (return-from %sort-records-fast records))
  (let* ((nk (length order-by))
         (kcis (make-array nk))
         (kdirs (make-array nk))
         (knulls (make-array nk))
         (kcolls (make-array nk))
         (ncols (length outnames))
         (idx 0))
    (dolist (oi order-by)
      (let* ((e (order-item-expr oi))
             (pos (cond
                    ((and (lit-expr-p e) (integerp (lit-expr-value e)))
                     (let ((n (lit-expr-value e)))
                       (when (or (< n 1) (> n ncols))
                         (error 'sql-runtime-error :code "42601"
                                :message (format nil "ORDER BY term out of range: ~D" n)))
                       (1- n)))
                    ((and (col-expr-p e) (null (col-expr-table e)))
                     (let ((nm (col-expr-name e))
                           (hit nil)
                           (matches 0))
                       (do ((j 0 (1+ j)))
                           ((>= j ncols))
                         (when (string= (aref outnames j) nm)
                           (setq hit j)
                           (incf matches)))
                       (when (= matches 1) hit)))
                    (t nil))))
        (unless pos
          (return-from %sort-records-fast
            (sort-records records outnames order-by db params outers groups)))
        (let* ((pe (car (nth pos proj)))
               (coll (expr-collation-name pe db groups)))
          (setf (aref kcis idx) pos
                (aref kdirs idx) (order-item-dir oi)
                (aref knulls idx) (order-item-nulls oi)
                (aref kcolls idx) coll)
          (incf idx))))
    (cond
      ((= nk 1)
       (let ((c0 (aref kcis 0))
             (d0 (aref kdirs 0))
             (n0 (aref knulls 0))
             (co0 (aref kcolls 0)))
         (stable-sort records
                      (lambda (ra rb)
                        (let ((va (aref (orow-values ra) c0))
                              (vb (aref (orow-values rb) c0)))
                          (if (and (integerp va) (integerp vb))
                              (if (eq d0 :desc) (> va vb) (< va vb))
                              (< (order-compare-values va vb d0 n0 co0) 0)))))))
      ((= nk 2)
       (let ((c0 (aref kcis 0)) (d0 (aref kdirs 0)) (n0 (aref knulls 0)) (co0 (aref kcolls 0))
             (c1 (aref kcis 1)) (d1 (aref kdirs 1)) (n1 (aref knulls 1)) (co1 (aref kcolls 1)))
         (stable-sort records
                      (lambda (ra rb)
                        (let* ((xa (orow-values ra))
                               (xb (orow-values rb))
                               (a0 (aref xa c0))
                               (b0 (aref xb c0))
                               (cmp0 (if (and (integerp a0) (integerp b0))
                                         (cond ((< a0 b0) (if (eq d0 :desc) 1 -1))
                                               ((> a0 b0) (if (eq d0 :desc) -1 1))
                                               (t 0))
                                         (order-compare-values a0 b0 d0 n0 co0))))
                          (if (/= cmp0 0)
                              (< cmp0 0)
                              (let ((a1 (aref xa c1))
                                    (b1 (aref xb c1)))
                                (if (and (integerp a1) (integerp b1))
                                    (if (eq d1 :desc) (> a1 b1) (< a1 b1))
                                    (< (order-compare-values a1 b1 d1 n1 co1) 0)))))))))
      ((= nk 3)
       (let ((c0 (aref kcis 0)) (d0 (aref kdirs 0)) (n0 (aref knulls 0)) (co0 (aref kcolls 0))
             (c1 (aref kcis 1)) (d1 (aref kdirs 1)) (n1 (aref knulls 1)) (co1 (aref kcolls 1))
             (c2 (aref kcis 2)) (d2 (aref kdirs 2)) (n2 (aref knulls 2)) (co2 (aref kcolls 2)))
         (stable-sort records
                      (lambda (ra rb)
                        (let* ((xa (orow-values ra))
                               (xb (orow-values rb))
                               (a0 (aref xa c0))
                               (b0 (aref xb c0))
                               (cmp0 (if (and (integerp a0) (integerp b0))
                                         (cond ((< a0 b0) (if (eq d0 :desc) 1 -1))
                                               ((> a0 b0) (if (eq d0 :desc) -1 1))
                                               (t 0))
                                         (order-compare-values a0 b0 d0 n0 co0))))
                          (if (/= cmp0 0)
                              (< cmp0 0)
                              (let* ((a1 (aref xa c1))
                                     (b1 (aref xb c1))
                                     (cmp1 (if (and (integerp a1) (integerp b1))
                                               (cond ((< a1 b1) (if (eq d1 :desc) 1 -1))
                                                     ((> a1 b1) (if (eq d1 :desc) -1 1))
                                                     (t 0))
                                               (order-compare-values a1 b1 d1 n1 co1))))
                                (if (/= cmp1 0)
                                    (< cmp1 0)
                                    (let ((a2 (aref xa c2))
                                          (b2 (aref xb c2)))
                                      (if (and (integerp a2) (integerp b2))
                                          (if (eq d2 :desc) (> a2 b2) (< a2 b2))
                                          (< (order-compare-values a2 b2 d2 n2 co2) 0)))))))))))
      (t
       (stable-sort records
                    (lambda (ra rb)
                      (let ((xa (orow-values ra))
                            (xb (orow-values rb)))
                        (do ((j 0 (1+ j)))
                            ((>= j nk) nil)
                          (let* ((ci (aref kcis j))
                                 (va (aref xa ci))
                                 (vb (aref xb ci))
                                 (dj (aref kdirs j))
                                 (cmp (if (and (integerp va) (integerp vb))
                                          (cond ((< va vb) (if (eq dj :desc) 1 -1))
                                                ((> va vb) (if (eq dj :desc) -1 1))
                                                (t 0))
                                          (order-compare-values va vb dj
                                                                (aref knulls j)
                                                                (aref kcolls j)))))
                            (when (/= cmp 0)
                              (return (< cmp 0))))))))))))

(defstruct fused-gb-group rep accs)
(defstruct fused-agg-slot (cnt 0) (total +sql-null+) (overflow nil) (approx nil)
                          (dec-ok nil) (dec-init nil) (dec-m 0) (dec-s 0)
                          (special nil) (best +sql-null+))

(defun %fused-gb-key-part (v)
  (cond ((integerp v) v)
        ((stringp v) v)
        (t (sql-value-key v))))

(defun %fused-gb-update-slot (st kind flat-ci r pg-p)
  "Update one FUSED-AGG-SLOT in place from combined row vector R."
  (cond
    ((eq kind :count-star)
     (setf (fused-agg-slot-cnt st) (1+ (fused-agg-slot-cnt st))))
    ((eq kind :count)
     (unless (sql-null-p (aref r flat-ci))
       (setf (fused-agg-slot-cnt st) (1+ (fused-agg-slot-cnt st)))))
    ((or (eq kind :min) (eq kind :max))
     (let ((v (aref r flat-ci)))
       (unless (sql-null-p v)
         (let ((best (fused-agg-slot-best st)))
           (if (sql-null-p best)
               (setf (fused-agg-slot-best st) v)
               (let ((c (sql-value-compare v best "BINARY")))
                 (when (if (eq kind :min) (< c 0) (> c 0))
                   (setf (fused-agg-slot-best st) v))))))))
    (t ; :sum / :avg / :total
     (let ((v (aref r flat-ci)))
       (unless (sql-null-p v)
         (let ((sf (and pg-p (pg-special-float-kind v))))
           (cond
             (sf
              (setf (fused-agg-slot-special st)
                    (pg-special-float-add-kind (fused-agg-slot-special st) sf))
              (setf (fused-agg-slot-dec-ok st) nil)
              (setf (fused-agg-slot-cnt st) (1+ (fused-agg-slot-cnt st))))
             ((fused-agg-slot-special st)
              ;; Special float already established: validate numeric syntax if string,
              ;; but skip finite accumulator arithmetic so large finite values cannot overflow.
              (unless (or (integerp v) (floatp v)) (sql-to-number v))
              (setf (fused-agg-slot-cnt st) (1+ (fused-agg-slot-cnt st))))
             (t
              (let ((nv (if (or (integerp v) (floatp v)) v (sql-to-number v)))
                    (total (fused-agg-slot-total st)))
                (cond
                  ((integerp nv)
                   (when (and pg-p (fused-agg-slot-dec-ok st) (fused-agg-slot-dec-init st))
                     (multiple-value-bind (nm ns)
                         (%pg-dec-add-fast (fused-agg-slot-dec-m st)
                                           (fused-agg-slot-dec-s st) nv 0)
                       (setf (fused-agg-slot-dec-m st) nm
                             (fused-agg-slot-dec-s st) ns)))
                   (cond
                     ((sql-null-p total)
                      (setf (fused-agg-slot-total st) nv))
                     ((and (not (fused-agg-slot-overflow st))
                           (not (fused-agg-slot-approx st))
                           (integerp total))
                      (let ((s (+ total nv)))
                        (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                            (setf (fused-agg-slot-total st) s)
                            (progn
                              (when (and pg-p (fused-agg-slot-dec-ok st)
                                         (not (fused-agg-slot-dec-init st)))
                                (setf (fused-agg-slot-dec-init st) t
                                      (fused-agg-slot-dec-m st) s
                                      (fused-agg-slot-dec-s st) 0))
                              (setf (fused-agg-slot-overflow st) t
                                    (fused-agg-slot-total st) (float s 1.0d0))))))
                     (t
                      (setf (fused-agg-slot-total st) (+ (sql-to-float total) (float nv 1.0d0))))))
                  (t
                   (when (and pg-p (fused-agg-slot-dec-ok st))
                     (unless (fused-agg-slot-dec-init st)
                       (setf (fused-agg-slot-dec-init st) t)
                       (cond
                         ((sql-null-p total)
                          (setf (fused-agg-slot-dec-m st) 0
                                (fused-agg-slot-dec-s st) 0))
                         ((and (integerp total) (not (fused-agg-slot-approx st)))
                          (setf (fused-agg-slot-dec-m st) total
                                (fused-agg-slot-dec-s st) 0))
                         (t
                          (setf (fused-agg-slot-dec-ok st) nil))))
                     (when (fused-agg-slot-dec-ok st)
                       (if (and (floatp nv) (zerop nv))
                           nil
                           (multiple-value-bind (mn sn) (%pg-number-decimal-parts-fast nv)
                             (if mn
                                 (multiple-value-bind (nm ns)
                                     (%pg-dec-add-fast (fused-agg-slot-dec-m st)
                                                       (fused-agg-slot-dec-s st) mn sn)
                                   (setf (fused-agg-slot-dec-m st) nm
                                         (fused-agg-slot-dec-s st) ns))
                                 (setf (fused-agg-slot-dec-ok st) nil))))))
                   (setf (fused-agg-slot-approx st) t)
                   (setf (fused-agg-slot-total st)
                         (if (sql-null-p total)
                             (sql-to-float nv)
                             (+ (sql-to-float total) (sql-to-float nv))))))
                (setf (fused-agg-slot-cnt st) (1+ (fused-agg-slot-cnt st))))))))))))

(defun %fused-gb-finalize-slot (st kind)
  (let ((cnt (fused-agg-slot-cnt st)))
    (cond
      ((or (eq kind :count-star) (eq kind :count)) cnt)
      ((or (eq kind :min) (eq kind :max)) (fused-agg-slot-best st))
      ((eq kind :total)
       (cond ((= cnt 0) 0.0d0)
             ((fused-agg-slot-special st)
              (pg-special-float-string (fused-agg-slot-special st)))
             ((and (fused-agg-slot-dec-ok st)
                   (fused-agg-slot-approx st)
                   (fused-agg-slot-dec-init st))
              (%pg-dec-to-float-fast (fused-agg-slot-dec-m st)
                                     (fused-agg-slot-dec-s st)))
             (t (sql-to-float (fused-agg-slot-total st)))))
      ((eq kind :avg)
       (cond ((= cnt 0) +sql-null+)
             ((fused-agg-slot-special st)
              (pg-special-float-string (fused-agg-slot-special st)))
             (t (/ (if (and (fused-agg-slot-dec-ok st)
                            (fused-agg-slot-approx st)
                            (fused-agg-slot-dec-init st))
                       (%pg-dec-to-float-fast (fused-agg-slot-dec-m st)
                                              (fused-agg-slot-dec-s st))
                       (sql-to-float (fused-agg-slot-total st)))
                   (float cnt 1.0d0)))))
      (t
       (cond ((fused-agg-slot-special st)
              (pg-special-float-string (fused-agg-slot-special st)))
             (t
              (when (and (fused-agg-slot-overflow st) (not (fused-agg-slot-approx st)))
                (error 'sql-runtime-error :code "22003" :message "integer overflow"))
              (if (and (fused-agg-slot-approx st)
                       (fused-agg-slot-dec-ok st)
                       (fused-agg-slot-dec-init st)
                       (> cnt 0))
                  (%pg-dec-to-float-fast (fused-agg-slot-dec-m st)
                                         (fused-agg-slot-dec-s st))
                  (fused-agg-slot-total st))))))))

(defun %fused-gb-new-group (rep nagg kinds pg-p)
  (let ((accs (make-array nagg)))
    (do ((i 0 (1+ i)))
        ((>= i nagg))
      (let ((k (aref kinds i)))
        (setf (aref accs i)
              (make-fused-agg-slot
               :dec-ok (and pg-p (or (eq k :sum) (eq k :avg) (eq k :total)))))))
    (make-fused-gb-group :rep rep :accs accs)))

(defun %fused-gb-update-group (grp r nagg kinds acis pg-p)
  (let ((accs (fused-gb-group-accs grp)))
    (do ((i 0 (1+ i)))
        ((>= i nagg))
      (%fused-gb-update-slot (aref accs i) (aref kinds i) (aref acis i) r pg-p))))

(defun %try-fused-group-by (rows groups proj ncols group-by agg-nodes pg-p db)
  "Single-pass fused GROUP BY + simple aggregates (COUNT(*), COUNT(col), SUM(col),
AVG(col), TOTAL(col), MIN(col), MAX(col)) with zero GBUCKET-ROWS lists, zero
per-bucket AMAP hash tables, and zero ROW->FRAME allocations.
Returns (values OUT-ROWS T) when applicable, or (values NIL NIL) to fall back."
  (when (null group-by)
    (return-from %try-fused-group-by (values nil nil)))
  (let* ((offs (combined-group-offsets groups))
         (ngby (length group-by))
         (gcis (make-array ngby))
         (gi 0))
    ;; Validate GROUP BY expressions: all must compile to BINARY colref-nodes.
    (dolist (e group-by)
      (unless (string-equal (expr-collation-name e db groups) "BINARY")
        (return-from %try-fused-group-by (values nil nil)))
      (let ((ce (compile-query-expr e groups db)))
        (unless (colref-node-p ce)
          (return-from %try-fused-group-by (values nil nil)))
        (setf (aref gcis gi) (+ (aref offs (colref-node-gi ce)) (colref-node-ci ce)))
        (incf gi)))
    ;; Validate aggregate nodes: simple COUNT(*)/COUNT/SUM/AVG/TOTAL/MIN/MAX over colref-node.
    (let* ((nagg (length agg-nodes))
           (kinds (make-array nagg))
           (acis (make-array nagg))
           (agg-map (make-hash-table :test 'eq))
           (ai 0))
      (dolist (node agg-nodes)
        (when (or (func-expr-distinct node)
                  (func-expr-filter node)
                  (func-expr-order-by node))
          (return-from %try-fused-group-by (values nil nil)))
        (let* ((nm (string-downcase (func-expr-name node)))
               (star (func-expr-star node))
               (args (func-expr-args node))
               (kind (cond
                       ((and (string= nm "count") star) :count-star)
                       ((and (string= nm "count") (= (length args) 1)) :count)
                       ((and (string= nm "sum") (= (length args) 1)) :sum)
                       ((and (string= nm "avg") (= (length args) 1)) :avg)
                       ((and (string= nm "total") (= (length args) 1)) :total)
                       ((and (string= nm "min") (= (length args) 1)) :min)
                       ((and (string= nm "max") (= (length args) 1)) :max)
                       (t nil))))
          (unless kind
            (return-from %try-fused-group-by (values nil nil)))
          (let ((flat-ci 0))
            (unless (eq kind :count-star)
              (let ((arg (first args)))
                (when (and (or (eq kind :min) (eq kind :max))
                           (not (string-equal (expr-collation-name arg db groups) "BINARY")))
                  (return-from %try-fused-group-by (values nil nil)))
                (let ((carg (compile-query-expr arg groups db)))
                  (unless (colref-node-p carg)
                    (return-from %try-fused-group-by (values nil nil)))
                  (setq flat-ci (+ (aref offs (colref-node-gi carg)) (colref-node-ci carg))))))
            (setf (aref kinds ai) kind
                  (aref acis ai) flat-ci
                  (gethash node agg-map) ai)
            (incf ai))))
      ;; Validate projection items: each must be a plain agg-node or a colref-node.
      (let ((proj-is-agg (make-array ncols))
            (proj-idx (make-array ncols))
            (pidx 0))
        (dolist (p proj)
          (let* ((e (car p))
                 (aidx (gethash e agg-map)))
            (cond
              (aidx
               (setf (aref proj-is-agg pidx) t
                     (aref proj-idx pidx) aidx))
              (t
               (let ((ce (compile-query-expr e groups db)))
                 (unless (colref-node-p ce)
                   (return-from %try-fused-group-by (values nil nil)))
                 (setf (aref proj-is-agg pidx) nil
                       (aref proj-idx pidx)
                       (+ (aref offs (colref-node-gi ce)) (colref-node-ci ce))))))
            (incf pidx)))
        ;; Single-pass hash grouping + in-place aggregation.
        (let ((tbl (make-hash-table :test 'equal :size (max 16 (truncate (length rows) 2))))
              (all nil))
          (cond
            ((= ngby 1)
             (let ((g0 (aref gcis 0)))
               (dolist (r rows)
                 (let* ((key (%fused-gb-key-part (aref r g0)))
                        (grp (gethash key tbl)))
                   (unless grp
                     (setq grp (%fused-gb-new-group r nagg kinds pg-p))
                     (setf (gethash key tbl) grp)
                     (push grp all))
                   (%fused-gb-update-group grp r nagg kinds acis pg-p)))))
            ((= ngby 2)
             (let ((g0 (aref gcis 0))
                   (g1 (aref gcis 1)))
               (dolist (r rows)
                 (let* ((key (cons (%fused-gb-key-part (aref r g0))
                                   (%fused-gb-key-part (aref r g1))))
                        (grp (gethash key tbl)))
                   (unless grp
                     (setq grp (%fused-gb-new-group r nagg kinds pg-p))
                     (setf (gethash key tbl) grp)
                     (push grp all))
                   (%fused-gb-update-group grp r nagg kinds acis pg-p)))))
            ((= ngby 3)
             (let ((g0 (aref gcis 0))
                   (g1 (aref gcis 1))
                   (g2 (aref gcis 2)))
               (dolist (r rows)
                 (let* ((key (list (%fused-gb-key-part (aref r g0))
                                   (%fused-gb-key-part (aref r g1))
                                   (%fused-gb-key-part (aref r g2))))
                        (grp (gethash key tbl)))
                   (unless grp
                     (setq grp (%fused-gb-new-group r nagg kinds pg-p))
                     (setf (gethash key tbl) grp)
                     (push grp all))
                   (%fused-gb-update-group grp r nagg kinds acis pg-p)))))
            (t
             (dolist (r rows)
               (let ((key nil))
                 (do ((k (1- ngby) (1- k)))
                     ((< k 0))
                   (push (%fused-gb-key-part (aref r (aref gcis k))) key))
                 (let ((grp (gethash key tbl)))
                   (unless grp
                     (setq grp (%fused-gb-new-group r nagg kinds pg-p))
                     (setf (gethash key tbl) grp)
                     (push grp all))
                   (%fused-gb-update-group grp r nagg kinds acis pg-p))))))
          ;; Emit projected row vectors directly in first-appearance order.
          (let ((out nil))
            (dolist (grp all)
              (let ((rep (fused-gb-group-rep grp))
                    (accs (fused-gb-group-accs grp))
                    (vals (make-array ncols)))
                (do ((j 0 (1+ j)))
                    ((>= j ncols))
                  (let ((idx (aref proj-idx j)))
                    (setf (aref vals j)
                          (if (aref proj-is-agg j)
                              (%fused-gb-finalize-slot (aref accs idx) (aref kinds idx))
                              (aref rep idx)))))
                (push vals out)))
            (values out t)))))))

;;;; --- Fused conditional/filtered GROUP BY (+ optional 2-table inner join) ---

(defstruct fgbc-slot
  (cnt 0) (total +sql-null+) (overflow nil) (approx nil) (special nil)
  (dec-ok nil) (dec-init nil) (dec-m 0) (dec-s 0) (best +sql-null+))

(defstruct fgbc-group rep-l rep-r slots)

(defstruct fgbc-agg-plan kind filter-spec val-spec coll)

(defun %fgbc-resolve-col (expr groups offs split-p)
  "Resolve COL-EXPR uniquely against GROUPS.
When SPLIT-P is T (2-table join), returns (values :left|:right ci gi ci).
Otherwise returns (values :flat flat-ci gi ci). Returns NIL values if missing/ambiguous."
  (when (col-expr-p expr)
    (let ((tbl (col-expr-table expr))
          (col (col-expr-name expr))
          (found-gi nil)
          (found-ci nil)
          (ambig nil)
          (gi 0))
      (dolist (g groups)
        (let ((alias (car g))
              (cvec (cdr g)))
          (when (or (null tbl) (and alias (string= tbl alias)))
            (let ((n (length cvec)))
              (do ((ci 0 (1+ ci)))
                  ((>= ci n))
                (when (string= (aref cvec ci) col)
                  (if (and found-gi (or (/= found-gi gi) (/= found-ci ci)))
                      (setq ambig t)
                      (setq found-gi gi found-ci ci)))))))
        (incf gi))
      (when (and found-gi (not ambig))
        (if split-p
            (values (if (= found-gi 0) :left :right) found-ci found-gi found-ci)
            (values :flat (+ (aref offs found-gi) found-ci) found-gi found-ci))))))

(defun %fgbc-read-col (side ci lr rr)
  (if (eq side :right)
      (aref rr ci)
      (aref lr ci)))

(defun %fgbc-compile-pred (expr groups offs split-p db)
  "Compile a side-effect-free predicate into a compact flat-row spec, or :BAIL."
  (cond
    ((is-null-expr-p expr)
     (multiple-value-bind (side ci) (%fgbc-resolve-col (is-null-expr-arg expr) groups offs split-p)
       (if side
           (list (if (is-null-expr-not-p expr) :is-not-null :is-null) side ci)
           :bail)))
    ((and (binary-expr-p expr) (eq (binary-expr-op expr) :and))
     (let ((p1 (%fgbc-compile-pred (binary-expr-left expr) groups offs split-p db))
           (p2 (%fgbc-compile-pred (binary-expr-right expr) groups offs split-p db)))
       (if (or (eq p1 :bail) (eq p2 :bail))
           :bail
           (list :and p1 p2))))
    ((and (binary-expr-p expr) (eq (binary-expr-op expr) :or))
     (let ((p1 (%fgbc-compile-pred (binary-expr-left expr) groups offs split-p db))
           (p2 (%fgbc-compile-pred (binary-expr-right expr) groups offs split-p db)))
       (if (or (eq p1 :bail) (eq p2 :bail))
           :bail
           (list :or p1 p2))))
    ((and (binary-expr-p expr)
          (let ((op (binary-expr-op expr)))
            (or (eq op :eq) (eq op :ne))))
     (let* ((op (binary-expr-op expr))
            (l (binary-expr-left expr))
            (r (binary-expr-right expr))
            (col (cond ((and (col-expr-p l) (lit-expr-p r)) l)
                       ((and (lit-expr-p l) (col-expr-p r)) r)
                       (t nil)))
            (lit (cond ((and (col-expr-p l) (lit-expr-p r)) r)
                       ((and (lit-expr-p l) (col-expr-p r)) l)
                       (t nil))))
       (if (null col)
           :bail
           (let ((lv (lit-expr-value lit)))
             (if (or (eq lv :sql-null) (eq lv :null) (null lv))
                 :bail
                 (multiple-value-bind (side ci) (%fgbc-resolve-col col groups offs split-p)
                   (if (not side)
                       :bail
                       (let ((coll (expr-collation-name col db groups))
                             (aff (expr-affinity col db groups)))
                         (cond
                           ((not (string-equal coll "BINARY")) :bail)
                           ((and (stringp lv) (eq aff :text))
                            (list (if (eq op :eq) :eq-str :ne-str) side ci lv))
                           ((and (integerp lv)
                                 (or (eq aff :integer) (eq aff :real) (eq aff :numeric)))
                            (list (if (eq op :eq) :eq-int :ne-int) side ci lv))
                           (t :bail))))))))))
    ((and (in-expr-p expr)
          (not (in-expr-not-p expr))
          (null (in-expr-query expr))
          (col-expr-p (in-expr-arg expr)))
     (let* ((col (in-expr-arg expr))
            (items (in-expr-items expr))
            (nitems (length items)))
       (if (or (= nitems 0) (> nitems 8))
           :bail
           (multiple-value-bind (side ci) (%fgbc-resolve-col col groups offs split-p)
             (if (not side)
                 :bail
                 (let ((coll (expr-collation-name col db groups))
                       (aff (expr-affinity col db groups))
                       (vals nil)
                       (all-str t)
                       (all-int t))
                   (if (not (string-equal coll "BINARY"))
                       :bail
                       (progn
                         (dolist (it items)
                           (if (not (lit-expr-p it))
                               (progn (setq all-str nil all-int nil) (return))
                               (let ((v (lit-expr-value it)))
                                 (unless (stringp v) (setq all-str nil))
                                 (unless (integerp v) (setq all-int nil))
                                 (push v vals))))
                         (setq vals (nreverse vals))
                         (cond
                           ((and all-str (eq aff :text))
                            (if (= nitems 2)
                                (list :in-str-2 side ci (first vals) (second vals))
                                (list :in-str side ci vals)))
                           ((and all-int
                                 (or (eq aff :integer) (eq aff :real) (eq aff :numeric)))
                            (list :in-int side ci vals))
                           (t :bail))))))))))
    (t :bail)))

(defun %fgbc-eval-pred (spec lr rr)
  "Evaluate compiled flat predicate SPEC on (LR, RR). Returns T when SQL-truthy."
  (let ((kind (first spec)))
    (case kind
      (:is-null
       (eq (%fgbc-read-col (second spec) (third spec) lr rr) :sql-null))
      (:is-not-null
       (not (eq (%fgbc-read-col (second spec) (third spec) lr rr) :sql-null)))
      (:eq-str
       (let ((v (%fgbc-read-col (second spec) (third spec) lr rr))
             (lit (fourth spec)))
         (cond ((stringp v) (string= v lit))
               ((eq v :sql-null) nil)
               (t (= 0 (sql-value-compare v lit "BINARY"))))))
      (:ne-str
       (let ((v (%fgbc-read-col (second spec) (third spec) lr rr))
             (lit (fourth spec)))
         (cond ((stringp v) (not (string= v lit)))
               ((eq v :sql-null) nil)
               (t (/= 0 (sql-value-compare v lit "BINARY"))))))
      (:eq-int
       (let ((v (%fgbc-read-col (second spec) (third spec) lr rr))
             (lit (fourth spec)))
         (cond ((integerp v) (= v lit))
               ((eq v :sql-null) nil)
               (t (= 0 (sql-value-compare v lit "BINARY"))))))
      (:ne-int
       (let ((v (%fgbc-read-col (second spec) (third spec) lr rr))
             (lit (fourth spec)))
         (cond ((integerp v) (/= v lit))
               ((eq v :sql-null) nil)
               (t (/= 0 (sql-value-compare v lit "BINARY"))))))
      (:in-str-2
       (let ((v (%fgbc-read-col (second spec) (third spec) lr rr))
             (s1 (fourth spec))
             (s2 (fifth spec)))
         (cond ((stringp v) (or (string= v s1) (string= v s2)))
               ((eq v :sql-null) nil)
               (t (or (= 0 (sql-value-compare v s1 "BINARY"))
                      (= 0 (sql-value-compare v s2 "BINARY")))))))
      (:in-str
       (let ((v (%fgbc-read-col (second spec) (third spec) lr rr))
             (lits (fourth spec)))
         (cond ((stringp v)
                (dolist (s lits nil)
                  (when (string= v s) (return t))))
               ((eq v :sql-null) nil)
               (t (dolist (s lits nil)
                    (when (= 0 (sql-value-compare v s "BINARY")) (return t)))))))
      (:in-int
       (let ((v (%fgbc-read-col (second spec) (third spec) lr rr))
             (lits (fourth spec)))
         (cond ((integerp v)
                (dolist (k lits nil)
                  (when (= v k) (return t))))
               ((eq v :sql-null) nil)
               (t (dolist (k lits nil)
                    (when (= 0 (sql-value-compare v k "BINARY")) (return t)))))))
      (:and
       (and (%fgbc-eval-pred (second spec) lr rr)
            (%fgbc-eval-pred (third spec) lr rr)))
      (:or
       (or (%fgbc-eval-pred (second spec) lr rr)
           (%fgbc-eval-pred (third spec) lr rr)))
      (t nil))))

(defun %fgbc-compile-val (expr groups offs split-p db)
  "Compile a side-effect-free value expression into a compact flat-row spec, or :BAIL."
  (cond
    ((lit-expr-p expr)
     (let ((v (lit-expr-value expr)))
       (list :lit (if (eq v :null) +sql-null+ v))))
    ((col-expr-p expr)
     (multiple-value-bind (side ci) (%fgbc-resolve-col expr groups offs split-p)
       (if side
           (list :col side ci)
           :bail)))
    ((and (case-expr-p expr) (null (case-expr-operand expr)))
     (let ((whens (case-expr-whens expr))
           (cwhens nil)
           (ok t))
       (dolist (w whens)
         (let ((p (%fgbc-compile-pred (car w) groups offs split-p db))
               (tv (%fgbc-compile-val (cdr w) groups offs split-p db)))
           (if (or (eq p :bail) (eq tv :bail))
               (progn (setq ok nil) (return))
               (push (cons p tv) cwhens))))
       (if (not ok)
           :bail
           (let ((ev (if (case-expr-else expr)
                         (%fgbc-compile-val (case-expr-else expr) groups offs split-p db)
                         (list :lit +sql-null+))))
             (if (eq ev :bail)
                 :bail
                 (progn
                   (setq cwhens (nreverse cwhens))
                   (if (and cwhens (null (cdr cwhens)))
                       (list :case1 (car (first cwhens)) (cdr (first cwhens)) ev)
                       (list :case cwhens ev))))))))
    (t :bail)))

(defun %fgbc-eval-val (spec lr rr)
  "Evaluate compiled flat value SPEC on (LR, RR)."
  (let ((kind (first spec)))
    (case kind
      (:lit (second spec))
      (:col (%fgbc-read-col (second spec) (third spec) lr rr))
      (:case1
       (if (%fgbc-eval-pred (second spec) lr rr)
           (%fgbc-eval-val (third spec) lr rr)
           (%fgbc-eval-val (fourth spec) lr rr)))
      (:case
       (dolist (w (second spec) (%fgbc-eval-val (third spec) lr rr))
         (when (%fgbc-eval-pred (car w) lr rr)
           (return (%fgbc-eval-val (cdr w) lr rr))))))))

(defun %fgbc-update-slot (st kind val pg-p coll)
  "Update FGBC-SLOT ST in place with evaluated VAL, matching %UPDATE-AGG-STATE."
  (cond
    ((eq kind :count-star)
     (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))
    ((eq kind :count)
     (unless (eq val :sql-null)
       (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st)))))
    ((or (eq kind :min) (eq kind :max))
     (unless (eq val :sql-null)
       (let ((best (fgbc-slot-best st)))
         (if (eq best :sql-null)
             (setf (fgbc-slot-best st) val)
             (let ((c (sql-value-compare val best coll)))
               (when (if (eq kind :min) (< c 0) (> c 0))
                 (setf (fgbc-slot-best st) val)))))))
    (t ; :sum / :avg / :total
     (unless (eq val :sql-null)
       (let ((sf (and pg-p (pg-special-float-kind val))))
         (cond
           (sf
            (setf (fgbc-slot-special st)
                  (pg-special-float-add-kind (fgbc-slot-special st) sf))
            (setf (fgbc-slot-dec-ok st) nil)
            (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))
           ((fgbc-slot-special st)
            (unless (or (integerp val) (floatp val)) (sql-to-number val))
            (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))
           (t
            (let ((n (if (or (integerp val) (floatp val)) val (sql-to-number val)))
                  (total (fgbc-slot-total st)))
              (cond
                ((integerp n)
                 (when (and pg-p (fgbc-slot-dec-ok st) (fgbc-slot-dec-init st))
                   (multiple-value-bind (nm ns)
                       (%pg-dec-add-fast (fgbc-slot-dec-m st) (fgbc-slot-dec-s st) n 0)
                     (setf (fgbc-slot-dec-m st) nm
                           (fgbc-slot-dec-s st) ns)))
                 (cond
                   ((eq total :sql-null)
                    (setf (fgbc-slot-total st) n))
                   ((and (not (fgbc-slot-overflow st))
                         (not (fgbc-slot-approx st))
                         (integerp total))
                    (let ((s (+ total n)))
                      (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                          (setf (fgbc-slot-total st) s)
                          (progn
                            (when (and pg-p (fgbc-slot-dec-ok st)
                                       (not (fgbc-slot-dec-init st)))
                              (setf (fgbc-slot-dec-init st) t
                                    (fgbc-slot-dec-m st) s
                                    (fgbc-slot-dec-s st) 0))
                            (setf (fgbc-slot-overflow st) t
                                  (fgbc-slot-total st) (float s 1.0d0))))))
                   (t
                    (setf (fgbc-slot-total st)
                          (+ (sql-to-float total) (float n 1.0d0))))))
                (t
                 (when (and pg-p (fgbc-slot-dec-ok st))
                   (unless (fgbc-slot-dec-init st)
                     (setf (fgbc-slot-dec-init st) t)
                     (cond
                       ((eq total :sql-null)
                        (setf (fgbc-slot-dec-m st) 0
                              (fgbc-slot-dec-s st) 0))
                       ((and (integerp total) (not (fgbc-slot-approx st)))
                        (setf (fgbc-slot-dec-m st) total
                              (fgbc-slot-dec-s st) 0))
                       (t
                        (setf (fgbc-slot-dec-ok st) nil))))
                   (when (and (fgbc-slot-dec-ok st)
                              (not (and (floatp n) (zerop n))))
                     (multiple-value-bind (mn sn) (%pg-number-decimal-parts-fast n)
                       (if mn
                           (multiple-value-bind (nm ns)
                               (%pg-dec-add-fast (fgbc-slot-dec-m st)
                                                 (fgbc-slot-dec-s st) mn sn)
                             (setf (fgbc-slot-dec-m st) nm
                                   (fgbc-slot-dec-s st) ns))
                           (setf (fgbc-slot-dec-ok st) nil)))))
                 (setf (fgbc-slot-approx st) t)
                 (setf (fgbc-slot-total st)
                       (cond
                         ((and (floatp n) (zerop n))
                          (if (eq total :sql-null) (sql-to-float n) (sql-to-float total)))
                         ((eq total :sql-null) (sql-to-float n))
                         (t (+ (sql-to-float total) (sql-to-float n)))))))
              (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st)))))))))))

(defun %fgbc-finalize-slot (st kind)
  (let ((cnt (fgbc-slot-cnt st)))
    (cond
      ((or (eq kind :count-star) (eq kind :count)) cnt)
      ((or (eq kind :min) (eq kind :max)) (fgbc-slot-best st))
      ((eq kind :total)
       (cond ((= cnt 0) 0.0d0)
             ((fgbc-slot-special st) (pg-special-float-string (fgbc-slot-special st)))
             ((and (fgbc-slot-dec-ok st) (fgbc-slot-approx st) (fgbc-slot-dec-init st))
              (%pg-dec-to-float-fast (fgbc-slot-dec-m st) (fgbc-slot-dec-s st)))
             (t (sql-to-float (fgbc-slot-total st)))))
      ((eq kind :avg)
       (cond ((= cnt 0) +sql-null+)
             ((fgbc-slot-special st) (pg-special-float-string (fgbc-slot-special st)))
             (t (/ (if (and (fgbc-slot-dec-ok st) (fgbc-slot-approx st) (fgbc-slot-dec-init st))
                       (%pg-dec-to-float-fast (fgbc-slot-dec-m st) (fgbc-slot-dec-s st))
                       (sql-to-float (fgbc-slot-total st)))
                   (float cnt 1.0d0)))))
      (t
       (cond ((fgbc-slot-special st) (pg-special-float-string (fgbc-slot-special st)))
             (t
              (when (and (fgbc-slot-overflow st) (not (fgbc-slot-approx st)))
                (error 'sql-runtime-error :code "22003" :message "integer overflow"))
              (if (and (fgbc-slot-approx st)
                       (fgbc-slot-dec-ok st)
                       (fgbc-slot-dec-init st)
                       (> cnt 0))
                  (%pg-dec-to-float-fast (fgbc-slot-dec-m st) (fgbc-slot-dec-s st))
                  (fgbc-slot-total st))))))))

(defun %fgbc-new-group (lr rr agg-vec nagg pg-p)
  (let ((slots (make-array nagg)))
    (do ((i 0 (1+ i)))
        ((>= i nagg))
      (let ((k (fgbc-agg-plan-kind (aref agg-vec i))))
        (setf (aref slots i)
              (make-fgbc-slot
               :dec-ok (and pg-p (or (eq k :sum) (eq k :avg) (eq k :total)))))))
    (make-fgbc-group :rep-l lr :rep-r rr :slots slots)))

(defun %fgbc-sum-add-int (st n pg-p)
  "Fast exact integer addition into FGBC-SLOT ST (for SUM/AVG/TOTAL)."
  (when (fgbc-slot-special st)
    (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st)))
    (return-from %fgbc-sum-add-int))
  (let ((total (fgbc-slot-total st)))
    (if (zerop n)
        (when (eq total :sql-null)
          (setf (fgbc-slot-total st) 0))
        (progn
          (when (and pg-p (fgbc-slot-dec-ok st) (fgbc-slot-dec-init st))
            (multiple-value-bind (nm ns)
                (%pg-dec-add-fast (fgbc-slot-dec-m st) (fgbc-slot-dec-s st) n 0)
              (setf (fgbc-slot-dec-m st) nm
                    (fgbc-slot-dec-s st) ns)))
          (cond
            ((eq total :sql-null)
             (setf (fgbc-slot-total st) n))
            ((and (not (fgbc-slot-overflow st))
                  (not (fgbc-slot-approx st))
                  (integerp total))
             (let ((s (+ total n)))
               (if (and (>= s +sql-int64-min+) (<= s +sql-int64-max+))
                   (setf (fgbc-slot-total st) s)
                   (progn
                     (when (and pg-p (fgbc-slot-dec-ok st)
                                (not (fgbc-slot-dec-init st)))
                       (setf (fgbc-slot-dec-init st) t
                             (fgbc-slot-dec-m st) s
                             (fgbc-slot-dec-s st) 0))
                     (setf (fgbc-slot-overflow st) t
                           (fgbc-slot-total st) (float s 1.0d0))))))
            (t
             (setf (fgbc-slot-total st)
                   (+ (sql-to-float total) (float n 1.0d0)))))))
    (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st)))))

(defun %fgbc-sum-add-zero-float (st pg-p)
  "Fast exact addition of 0.0d0 into FGBC-SLOT ST (for SUM/AVG/TOTAL)."
  (when (fgbc-slot-special st)
    (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st)))
    (return-from %fgbc-sum-add-zero-float))
  (unless (and (fgbc-slot-approx st) (or (not pg-p) (fgbc-slot-dec-init st)))
    (let ((total (fgbc-slot-total st)))
      (when (and pg-p (fgbc-slot-dec-ok st) (not (fgbc-slot-dec-init st)))
        (setf (fgbc-slot-dec-init st) t)
        (cond
          ((eq total :sql-null)
           (setf (fgbc-slot-dec-m st) 0
                 (fgbc-slot-dec-s st) 0))
          ((and (integerp total) (not (fgbc-slot-approx st)))
           (setf (fgbc-slot-dec-m st) total
                 (fgbc-slot-dec-s st) 0))
          (t
           (setf (fgbc-slot-dec-ok st) nil))))
      (setf (fgbc-slot-approx st) t)
      (setf (fgbc-slot-total st)
            (if (eq total :sql-null) 0.0d0 (sql-to-float total)))))
  (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))

(defun %fgbc-compile-pred-fn (spec)
  "Compile a flat predicate spec into a specialized (lambda (lr rr) ...) closure."
  (let ((kind (first spec)))
    (case kind
      (:is-null
       (let ((ci (third spec)))
         (if (eq (second spec) :right)
             (lambda (lr rr) (declare (ignore lr)) (eq (aref rr ci) :sql-null))
             (lambda (lr rr) (declare (ignore rr)) (eq (aref lr ci) :sql-null)))))
      (:is-not-null
       (let ((ci (third spec)))
         (if (eq (second spec) :right)
             (lambda (lr rr) (declare (ignore lr)) (not (eq (aref rr ci) :sql-null)))
             (lambda (lr rr) (declare (ignore rr)) (not (eq (aref lr ci) :sql-null))))))
      (:eq-str
       (let ((ci (third spec)) (lit (fourth spec)))
         (if (eq (second spec) :right)
             (lambda (lr rr)
               (declare (ignore lr))
               (let ((v (aref rr ci)))
                 (cond ((stringp v) (string= v lit))
                       ((eq v :sql-null) nil)
                       (t (= 0 (sql-value-compare v lit "BINARY"))))))
             (lambda (lr rr)
               (declare (ignore rr))
               (let ((v (aref lr ci)))
                 (cond ((stringp v) (string= v lit))
                       ((eq v :sql-null) nil)
                       (t (= 0 (sql-value-compare v lit "BINARY")))))))))
      (:ne-str
       (let ((ci (third spec)) (lit (fourth spec)))
         (if (eq (second spec) :right)
             (lambda (lr rr)
               (declare (ignore lr))
               (let ((v (aref rr ci)))
                 (cond ((stringp v) (not (string= v lit)))
                       ((eq v :sql-null) nil)
                       (t (/= 0 (sql-value-compare v lit "BINARY"))))))
             (lambda (lr rr)
               (declare (ignore rr))
               (let ((v (aref lr ci)))
                 (cond ((stringp v) (not (string= v lit)))
                       ((eq v :sql-null) nil)
                       (t (/= 0 (sql-value-compare v lit "BINARY")))))))))
      (:eq-int
       (let ((ci (third spec)) (lit (fourth spec)))
         (if (eq (second spec) :right)
             (lambda (lr rr)
               (declare (ignore lr))
               (let ((v (aref rr ci)))
                 (cond ((integerp v) (= v lit))
                       ((eq v :sql-null) nil)
                       (t (= 0 (sql-value-compare v lit "BINARY"))))))
             (lambda (lr rr)
               (declare (ignore rr))
               (let ((v (aref lr ci)))
                 (cond ((integerp v) (= v lit))
                       ((eq v :sql-null) nil)
                       (t (= 0 (sql-value-compare v lit "BINARY")))))))))
      (:ne-int
       (let ((ci (third spec)) (lit (fourth spec)))
         (if (eq (second spec) :right)
             (lambda (lr rr)
               (declare (ignore lr))
               (let ((v (aref rr ci)))
                 (cond ((integerp v) (/= v lit))
                       ((eq v :sql-null) nil)
                       (t (/= 0 (sql-value-compare v lit "BINARY"))))))
             (lambda (lr rr)
               (declare (ignore rr))
               (let ((v (aref lr ci)))
                 (cond ((integerp v) (/= v lit))
                       ((eq v :sql-null) nil)
                       (t (/= 0 (sql-value-compare v lit "BINARY")))))))))
      (:in-str-2
       (let ((ci (third spec)) (s1 (fourth spec)) (s2 (fifth spec)))
         (if (eq (second spec) :right)
             (lambda (lr rr)
               (declare (ignore lr))
               (let ((v (aref rr ci)))
                 (cond ((stringp v) (or (string= v s1) (string= v s2)))
                       ((eq v :sql-null) nil)
                       (t (or (= 0 (sql-value-compare v s1 "BINARY"))
                              (= 0 (sql-value-compare v s2 "BINARY")))))))
             (lambda (lr rr)
               (declare (ignore rr))
               (let ((v (aref lr ci)))
                 (cond ((stringp v) (or (string= v s1) (string= v s2)))
                       ((eq v :sql-null) nil)
                       (t (or (= 0 (sql-value-compare v s1 "BINARY"))
                              (= 0 (sql-value-compare v s2 "BINARY"))))))))))
      (:and
       (let ((f1 (%fgbc-compile-pred-fn (second spec)))
             (f2 (%fgbc-compile-pred-fn (third spec))))
         (lambda (lr rr) (and (funcall f1 lr rr) (funcall f2 lr rr)))))
      (:or
       (let ((f1 (%fgbc-compile-pred-fn (second spec)))
             (f2 (%fgbc-compile-pred-fn (third spec))))
         (lambda (lr rr) (or (funcall f1 lr rr) (funcall f2 lr rr)))))
      (t
       (lambda (lr rr) (%fgbc-eval-pred spec lr rr))))))

(defun %fgbc-compile-slot-fn (ap pg-p)
  "Compile a FGBC-AGG-PLAN into a specialized (lambda (st lr rr) ...) updater."
  (let* ((kind (fgbc-agg-plan-kind ap))
         (fspec (fgbc-agg-plan-filter-spec ap))
         (vspec (fgbc-agg-plan-val-spec ap))
         (coll (fgbc-agg-plan-coll ap))
         (pfn (when fspec (%fgbc-compile-pred-fn fspec))))
    (cond
      ((and (eq kind :count-star) (null pfn))
       (lambda (st lr rr)
         (declare (ignore lr rr))
         (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st)))))
      ((eq kind :count-star)
       (lambda (st lr rr)
         (when (funcall pfn lr rr)
           (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))))
      ((and (or (eq kind :sum) (eq kind :avg) (eq kind :total))
            (null pfn)
            (consp vspec)
            (eq (first vspec) :case1))
       (let ((cpfn (%fgbc-compile-pred-fn (second vspec)))
             (tv (third vspec))
             (ev (fourth vspec)))
         (cond
           ;; SUM(CASE WHEN pred THEN int-lit ELSE int-lit END)
           ((and (eq (first tv) :lit) (integerp (second tv))
                 (eq (first ev) :lit) (integerp (second ev)))
            (let ((k1 (second tv)) (k2 (second ev)))
              (lambda (st lr rr)
                (%fgbc-sum-add-int st (if (funcall cpfn lr rr) k1 k2) pg-p))))
           ;; SUM(CASE WHEN pred THEN col ELSE 0.0d0 END)
           ((and (eq (first tv) :col)
                 (eq (first ev) :lit) (floatp (second ev)) (zerop (second ev)))
            (let ((ci (third tv)))
              (if (eq (second tv) :right)
                  (lambda (st lr rr)
                    (if (funcall cpfn lr rr)
                        (%fgbc-update-slot st kind (aref rr ci) pg-p coll)
                        (%fgbc-sum-add-zero-float st pg-p)))
                  (lambda (st lr rr)
                    (if (funcall cpfn lr rr)
                        (%fgbc-update-slot st kind (aref lr ci) pg-p coll)
                        (%fgbc-sum-add-zero-float st pg-p))))))
           ;; SUM(CASE WHEN pred THEN 0.0d0 ELSE col END)
           ((and (eq (first ev) :col)
                 (eq (first tv) :lit) (floatp (second tv)) (zerop (second tv)))
            (let ((ci (third ev)))
              (if (eq (second ev) :right)
                  (lambda (st lr rr)
                    (if (funcall cpfn lr rr)
                        (%fgbc-sum-add-zero-float st pg-p)
                        (%fgbc-update-slot st kind (aref rr ci) pg-p coll)))
                  (lambda (st lr rr)
                    (if (funcall cpfn lr rr)
                        (%fgbc-sum-add-zero-float st pg-p)
                        (%fgbc-update-slot st kind (aref lr ci) pg-p coll))))))
           (t
            (lambda (st lr rr)
              (%fgbc-update-slot st kind (%fgbc-eval-val vspec lr rr) pg-p coll))))))
      ((null pfn)
       (lambda (st lr rr)
         (%fgbc-update-slot st kind (%fgbc-eval-val vspec lr rr) pg-p coll)))
      (t
       (lambda (st lr rr)
         (when (funcall pfn lr rr)
           (%fgbc-update-slot st kind (%fgbc-eval-val vspec lr rr) pg-p coll)))))))

(defun %fgbc-compile-update-fns (agg-vec nagg pg-p)
  (let ((fns (make-array nagg)))
    (do ((i 0 (1+ i)))
        ((>= i nagg) fns)
      (setf (aref fns i) (%fgbc-compile-slot-fn (aref agg-vec i) pg-p)))))

(defun %fgbc-update-group (grp fn-vec nagg lr rr)
  (let ((slots (fgbc-group-slots grp)))
    (do ((i 0 (1+ i)))
        ((>= i nagg))
      (funcall (aref fn-vec i) (aref slots i) lr rr))))

(defun %fgbc-compile-agg (node groups offs split-p db)
  "Compile an aggregate FUNC-EXPR into a FGBC-AGG-PLAN, or :BAIL."
  (when (or (not (func-expr-p node))
            (func-expr-distinct node)
            (func-expr-order-by node)
            (func-expr-over node))
    (return-from %fgbc-compile-agg :bail))
  (let* ((nm (string-downcase (func-expr-name node)))
         (star (func-expr-star node))
         (args (func-expr-args node))
         (kind (cond
                 ((and (string= nm "count") star) :count-star)
                 ((and (string= nm "count") (= (length args) 1)) :count)
                 ((and (string= nm "sum") (= (length args) 1)) :sum)
                 ((and (string= nm "avg") (= (length args) 1)) :avg)
                 ((and (string= nm "total") (= (length args) 1)) :total)
                 ((and (string= nm "min") (= (length args) 1)) :min)
                 ((and (string= nm "max") (= (length args) 1)) :max)
                 (t nil))))
    (unless kind
      (return-from %fgbc-compile-agg :bail))
    (let ((fil (func-expr-filter node))
          (fspec nil))
      (when fil
        (walk-expr (lambda (x)
                     (when (aggregate-func-node-p x)
                       (return-from %fgbc-compile-agg :bail)))
                   fil)
        (setq fspec (%fgbc-compile-pred fil groups offs split-p db))
        (when (eq fspec :bail)
          (return-from %fgbc-compile-agg :bail)))
      (let ((vspec nil)
            (coll nil))
        (unless (eq kind :count-star)
          (let ((arg (first args)))
            (setq vspec (%fgbc-compile-val arg groups offs split-p db))
            (when (eq vspec :bail)
              (return-from %fgbc-compile-agg :bail))
            (when (or (eq kind :min) (eq kind :max))
              (setq coll (expr-collation-name arg db groups)))))
        (make-fgbc-agg-plan :kind kind :filter-spec fspec :val-spec vspec :coll coll)))))

(defun %fgbc-proj-spec-grouped-p (sp gsides gcis ngby)
  "True when every :COL reference inside projection spec SP is a GROUP BY key."
  (let ((kind (first sp)))
    (case kind
      (:col
       (let ((side (second sp))
             (ci (third sp)))
         (dotimes (i ngby nil)
           (when (and (eq (aref gsides i) side)
                      (= (aref gcis i) ci))
             (return t)))))
      (:coalesce
       (every (lambda (sub) (%fgbc-proj-spec-grouped-p sub gsides gcis ngby))
              (second sp)))
      (t t))))

(defun %fgbc-compile-proj-item (expr groups offs split-p db add-agg-fn)
  "Compile one projection expression into a compact spec:
  (:col side ci gi orig-ci)
  (:agg aidx)
  (:lit val)
  (:coalesce (sub-spec ...))
or :BAIL."
  (cond
    ((lit-expr-p expr)
     (let ((v (lit-expr-value expr)))
       (list :lit (if (eq v :null) +sql-null+ v))))
    ((col-expr-p expr)
     (multiple-value-bind (side ci gi oci) (%fgbc-resolve-col expr groups offs split-p)
       (if side
           (list :col side ci gi oci)
           :bail)))
    ((and (func-expr-p expr) (aggregate-func-node-p expr))
     (let ((ap (%fgbc-compile-agg expr groups offs split-p db)))
       (if (eq ap :bail)
           :bail
           (list :agg (funcall add-agg-fn ap)))))
    ((and (func-expr-p expr)
          (string= (string-downcase (func-expr-name expr)) "coalesce")
          (null (func-expr-over expr))
          (null (func-expr-filter expr))
          (not (func-expr-distinct expr))
          (null (func-expr-order-by expr))
          (func-expr-args expr))
     (let ((subspecs nil)
           (ok t))
       (dolist (a (func-expr-args expr))
         (let ((sp (%fgbc-compile-proj-item a groups offs split-p db add-agg-fn)))
           (if (eq sp :bail)
               (progn (setq ok nil) (return))
               (push sp subspecs))))
       (if ok
           (list :coalesce (nreverse subspecs))
           :bail)))
    (t :bail)))

(defun %fgbc-eval-proj-spec (sp rep-l rep-r final-aggs)
  (let ((kind (first sp)))
    (case kind
      (:lit (second sp))
      (:col (%fgbc-read-col (second sp) (third sp) rep-l rep-r))
      (:agg (aref final-aggs (second sp)))
      (:coalesce
       (dolist (sub (second sp) +sql-null+)
         (let ((v (%fgbc-eval-proj-spec sub rep-l rep-r final-aggs)))
           (unless (eq v :sql-null)
             (return v))))))))

(defun %fgbc-compile-order-by (order-by outnames proj-exprs proj-specs groups offs split-p db)
  "Compile ORDER BY items to (values KCIS KDIRS KNULLS KCOLLS) or NIL to bail."
  (when (null order-by)
    (return-from %fgbc-compile-order-by (values :none nil nil nil)))
  (let* ((nk (length order-by))
         (ncols (length outnames))
         (kcis (make-array nk))
         (kdirs (make-array nk))
         (knulls (make-array nk))
         (kcolls (make-array nk))
         (idx 0))
    (dolist (oi order-by)
      (let* ((e (order-item-expr oi))
             (pos nil))
        (cond
          ((and (lit-expr-p e) (integerp (lit-expr-value e)))
           (let ((n (lit-expr-value e)))
             (when (or (< n 1) (> n ncols))
               (error 'sql-runtime-error
                      :code (if (postgres-dialect-p) "42P10" "42601")
                      :message (format nil "ORDER BY term out of range: ~D" n)))
             (setq pos (1- n))))
          ((and (col-expr-p e) (null (col-expr-table e)))
           (let ((nm (col-expr-name e))
                 (hit nil)
                 (matches 0))
             (do ((j 0 (1+ j)))
                 ((>= j ncols))
               (when (string= (aref outnames j) nm)
                 (setq hit j)
                 (incf matches)))
             (when (= matches 1) (setq pos hit))))
          ((col-expr-p e)
           (multiple-value-bind (side ci gi oci) (%fgbc-resolve-col e groups offs split-p)
             (declare (ignore side ci))
             (when gi
               (do ((j 0 (1+ j)))
                   ((>= j ncols))
                 (let ((ps (aref proj-specs j)))
                   (when (and (eq (first ps) :col)
                              (= (fourth ps) gi)
                              (= (fifth ps) oci))
                     (setq pos j)
                     (return))))))))
        (unless pos
          (return-from %fgbc-compile-order-by (values nil nil nil nil)))
        (setf (aref kcis idx) pos
              (aref kdirs idx) (order-item-dir oi)
              (aref knulls idx) (order-item-nulls oi)
              (aref kcolls idx) (expr-collation-name (aref proj-exprs pos) db groups))
        (incf idx)))
    (values kcis kdirs knulls kcolls)))

(defun %fgbc-sort-rows (out kcis kdirs knulls kcolls)
  (when (or (eq kcis :none) (null out) (null (cdr out)))
    (return-from %fgbc-sort-rows out))
  (let ((nk (length kcis)))
    (cond
      ((= nk 1)
       (let ((c0 (aref kcis 0))
             (d0 (aref kdirs 0))
             (n0 (aref knulls 0))
             (co0 (aref kcolls 0)))
         (stable-sort out
                      (lambda (xa xb)
                        (let ((va (aref xa c0))
                              (vb (aref xb c0)))
                          (if (and (integerp va) (integerp vb))
                              (if (eq d0 :desc) (> va vb) (< va vb))
                              (< (order-compare-values va vb d0 n0 co0) 0)))))))
      (t
       (stable-sort out
                    (lambda (xa xb)
                      (do ((j 0 (1+ j)))
                          ((>= j nk) nil)
                        (let* ((ci (aref kcis j))
                               (va (aref xa ci))
                               (vb (aref xb ci))
                               (dj (aref kdirs j))
                               (cmp (if (and (integerp va) (integerp vb))
                                        (cond ((< va vb) (if (eq dj :desc) 1 -1))
                                              ((> va vb) (if (eq dj :desc) -1 1))
                                              (t 0))
                                        (order-compare-values va vb dj
                                                              (aref knulls j)
                                                              (aref kcolls j)))))
                          (when (/= cmp 0)
                            (return (< cmp 0)))))))))))

(defun %fgbc-compile-plan (stmt proj-items groups offs split-p db)
  "Compile a GROUP BY SELECT (with optional FILTER/CASE/COALESCE/ORDER BY) into
a plan vector, or NIL to fall back.
Plan vector slots:
  0: gsides  1: gcis  2: ngby  3: agg-vec  4: nagg
  5: proj-specs  6: outnames  7: ncols
  8: kcis  9: kdirs  10: knulls  11: kcolls"
  (let ((group-by (expand-group-by (stmt-select-group-by stmt) stmt)))
    (when (null group-by)
      (return-from %fgbc-compile-plan nil))
    (let* ((ngby (length group-by))
           (gsides (make-array ngby))
           (gcis (make-array ngby))
           (gi 0))
      (dolist (e group-by)
        (unless (and (col-expr-p e)
                     (string-equal (expr-collation-name e db groups) "BINARY"))
          (return-from %fgbc-compile-plan nil))
        (multiple-value-bind (side ci) (%fgbc-resolve-col e groups offs split-p)
          (unless side
            (return-from %fgbc-compile-plan nil))
          (setf (aref gsides gi) side
                (aref gcis gi) ci)
          (incf gi)))
      (let* ((ncols (length proj-items))
             (outnames (make-array ncols))
             (proj-exprs (make-array ncols))
             (proj-specs (make-array ncols))
             (aggs nil)
             (nagg 0)
             (pidx 0))
        (labels ((add-agg (ap)
                   (let ((id nagg))
                     (push ap aggs)
                     (incf nagg)
                     id)))
          (dolist (it proj-items)
            (let ((pe (car it))
                  (nm (cdr it)))
              (when (star-expr-p pe)
                (return-from %fgbc-compile-plan nil))
              (let ((sp (%fgbc-compile-proj-item pe groups offs split-p db #'add-agg)))
                (when (or (eq sp :bail)
                          (not (%fgbc-proj-spec-grouped-p sp gsides gcis ngby)))
                  (return-from %fgbc-compile-plan nil))
                (setf (aref outnames pidx) nm
                      (aref proj-exprs pidx) pe
                      (aref proj-specs pidx) sp)
                (incf pidx)))))
        (multiple-value-bind (kcis kdirs knulls kcolls)
            (%fgbc-compile-order-by (stmt-select-order-by stmt) outnames
                                    proj-exprs proj-specs groups offs split-p db)
          (unless kcis
            (return-from %fgbc-compile-plan nil))
          (let ((agg-vec (list-to-vec (nreverse aggs)))
                (plan (make-array 12)))
            (setf (aref plan 0) gsides
                  (aref plan 1) gcis
                  (aref plan 2) ngby
                  (aref plan 3) agg-vec
                  (aref plan 4) nagg
                  (aref plan 5) proj-specs
                  (aref plan 6) outnames
                  (aref plan 7) ncols
                  (aref plan 8) kcis
                  (aref plan 9) kdirs
                  (aref plan 10) knulls
                  (aref plan 11) kcolls)
            plan))))))

(defun %fgbc-finalize-groups (all plan)
  (let* ((agg-vec (aref plan 3))
         (nagg (aref plan 4))
         (proj-specs (aref plan 5))
         (ncols (aref plan 7))
         (out nil))
    (dolist (grp all)
      (let ((rep-l (fgbc-group-rep-l grp))
            (rep-r (fgbc-group-rep-r grp))
            (slots (fgbc-group-slots grp))
            (final-aggs (make-array nagg))
            (vals (make-array ncols)))
        (do ((i 0 (1+ i)))
            ((>= i nagg))
          (setf (aref final-aggs i)
                (%fgbc-finalize-slot (aref slots i) (fgbc-agg-plan-kind (aref agg-vec i)))))
        (do ((j 0 (1+ j)))
            ((>= j ncols))
          (setf (aref vals j)
                (%fgbc-eval-proj-spec (aref proj-specs j) rep-l rep-r final-aggs)))
        (push vals out)))
    (%fgbc-sort-rows out (aref plan 8) (aref plan 9) (aref plan 10) (aref plan 11))))

(defun %fgbc-row-key (gsides gcis ngby lr rr)
  (cond
    ((= ngby 1)
     (%fused-gb-key-part (%fgbc-read-col (aref gsides 0) (aref gcis 0) lr rr)))
    ((= ngby 2)
     (cons (%fused-gb-key-part (%fgbc-read-col (aref gsides 0) (aref gcis 0) lr rr))
           (%fused-gb-key-part (%fgbc-read-col (aref gsides 1) (aref gcis 1) lr rr))))
    (t
     (let ((key nil))
       (do ((k (1- ngby) (1- k)))
           ((< k 0) key)
         (push (%fused-gb-key-part (%fgbc-read-col (aref gsides k) (aref gcis k) lr rr))
               key))))))

(defun %try-fused-group-by-cond (stmt rows groups proj-items pg-p db)
  "Single-pass fused GROUP BY + FILTER/CASE/COALESCE/ORDER BY over materialized ROWS.
Returns (values OUT-ROWS T) on match, or (values NIL NIL) to fall back."
  (let* ((offs (combined-group-offsets groups))
         (plan (%fgbc-compile-plan stmt proj-items groups offs nil db)))
    (unless plan
      (return-from %try-fused-group-by-cond (values nil nil)))
    (let ((gsides (aref plan 0))
          (gcis (aref plan 1))
          (ngby (aref plan 2))
          (agg-vec (aref plan 3))
          (nagg (aref plan 4))
          (fn-vec (%fgbc-compile-update-fns (aref plan 3) (aref plan 4) pg-p))
          (ht (make-hash-table :test 'equal :size (max 16 (truncate (length rows) 4))))
          (all nil))
      (dolist (r rows)
        (let* ((key (%fgbc-row-key gsides gcis ngby r nil))
               (grp (gethash key ht)))
          (unless grp
            (setq grp (%fgbc-new-group r nil agg-vec nagg pg-p))
            (setf (gethash key ht) grp)
            (push grp all))
          (%fgbc-update-group grp fn-vec nagg r nil)))
      (values (%fgbc-finalize-groups all plan) t))))

(defun %fgbc-extract-join-keys (on-expr lgroups rgroups db)
  "Extract (values LCI RCI) for a single equi-join ON `l.a = r.b` or `r.b = l.a`
where both columns have BINARY collation and compatible affinities, else NIL."
  (unless (and (binary-expr-p on-expr) (eq (binary-expr-op on-expr) :eq))
    (return-from %fgbc-extract-join-keys (values nil nil)))
  (let* ((groups (append lgroups rgroups))
         (e1 (binary-expr-left on-expr))
         (e2 (binary-expr-right on-expr)))
    (unless (and (col-expr-p e1) (col-expr-p e2))
      (return-from %fgbc-extract-join-keys (values nil nil)))
    (multiple-value-bind (s1 c1) (%fgbc-resolve-col e1 groups nil t)
      (multiple-value-bind (s2 c2) (%fgbc-resolve-col e2 groups nil t)
        (unless (and s1 s2 (not (eq s1 s2)))
          (return-from %fgbc-extract-join-keys (values nil nil)))
        (let ((coll1 (expr-collation-name e1 db groups))
              (coll2 (expr-collation-name e2 db groups))
              (aff1 (expr-affinity e1 db groups))
              (aff2 (expr-affinity e2 db groups)))
          (unless (and (string-equal coll1 "BINARY")
                       (string-equal coll2 "BINARY")
                       (or (postgres-dialect-p)
                           (and (eq aff1 aff2) (not (eq aff1 :text)))
                           (and (eq aff1 :text) (eq aff2 :text))))
            (return-from %fgbc-extract-join-keys (values nil nil)))
          (if (eq s1 :left)
              (values c1 c2)
              (values c2 c1)))))))

(defun %exec-fused-join-group-by-cond (stmt db params outers)
  "Single-pass fused 2-table INNER equi-join + GROUP BY + FILTER/CASE/COALESCE/ORDER BY.
Eliminates CONCAT-ROWS allocations, GBUCKET lists, ROWFRAME/ECTX mutation, and EVAL-EXPR.
Returns (values OUTNAMES ROWS T) on match, or (values NIL NIL NIL) to fall back."
  (when *cte-env*
    (return-from %exec-fused-join-group-by-cond (values nil nil nil)))
  (let ((from (stmt-select-from stmt)))
    (unless (and (null (stmt-select-where stmt))
                 (null (stmt-select-having stmt))
                 (null (stmt-select-distinct stmt))
                 (null (stmt-select-distinct-on stmt))
                 (stmt-select-group-by stmt)
                 (stmt-select-columns stmt)
                 (join-ref-p from)
                 (eq (join-ref-type from) :inner)
                 (null (join-ref-using from))
                 (not (join-ref-natural from))
                 (table-ref-p (join-ref-left from))
                 (table-ref-p (join-ref-right from))
                 (join-ref-on from))
      (return-from %exec-fused-join-group-by-cond (values nil nil nil)))
    (let ((fts (asql-db-fts-tables db)))
      (when (and fts (> (hash-table-count fts) 0))
        (return-from %exec-fused-join-group-by-cond (values nil nil nil))))
    (let ((lref (join-ref-left from))
          (rref (join-ref-right from)))
      (when (or (%temp-shadowed-table-ref-p db lref)
                (%temp-shadowed-table-ref-p db rref)
                (string-equal (table-ref-name lref) "dbstat")
                (string-equal (table-ref-name rref) "dbstat"))
        (return-from %exec-fused-join-group-by-cond (values nil nil nil)))
      (let ((ltbl (find-table db (db-qual-name (asql.sql::table-ref-schema lref)
                                               (table-ref-name lref))))
            (rtbl (find-table db (db-qual-name (asql.sql::table-ref-schema rref)
                                               (table-ref-name rref)))))
        (unless (and ltbl rtbl)
          (return-from %exec-fused-join-group-by-cond (values nil nil nil)))
        (let* ((lalias (or (table-ref-alias lref) (table-ref-name lref)))
               (ralias (or (table-ref-alias rref) (table-ref-name rref)))
               (lgroups (list (cons lalias (table-col-name-vec ltbl))))
               (rgroups (list (cons ralias (table-col-name-vec rtbl))))
               (groups (append lgroups rgroups)))
          (multiple-value-bind (lkey rkey)
              (%fgbc-extract-join-keys (join-ref-on from) lgroups rgroups db)
            (unless lkey
              (return-from %exec-fused-join-group-by-cond (values nil nil nil)))
            (let ((proj-items (mapcar (lambda (it) (cons (select-item-expr it)
                                                         (select-item-outname it)))
                                      (stmt-select-columns stmt))))
              (let ((plan (%fgbc-compile-plan stmt proj-items groups nil t db)))
                (unless plan
                  (return-from %exec-fused-join-group-by-cond (values nil nil nil)))
                (let* ((lrows (asql-table-rows ltbl))
                       (rrows (asql-table-rows rtbl))
                       (outnames (aref plan 6)))
                  (when (or (null lrows) (null rrows))
                    (apply-limit-offset nil
                                        (stmt-select-limit stmt)
                                        (stmt-select-offset stmt)
                                        db params outers)
                    (return-from %exec-fused-join-group-by-cond (values outnames nil t)))
                  (let* ((pg-p (postgres-dialect-p))
                         (gsides (aref plan 0))
                         (gcis (aref plan 1))
                         (ngby (aref plan 2))
                         (agg-vec (aref plan 3))
                         (nagg (aref plan 4))
                         (fn-vec (%fgbc-compile-update-fns agg-vec nagg pg-p))
                         (jht (make-hash-table :test 'equal :size (max 16 (length rrows))))
                         (ght (make-hash-table :test 'equal :size 16))
                         (all nil))
                    ;; Build right-side hash table in forward row order per bucket
                    (dolist (rr (reverse rrows))
                      (let ((v (aref rr rkey)))
                        (unless (eq v :sql-null)
                          (push rr (gethash (%fused-gb-key-part v) jht)))))
                    ;; Single-pass probe + group + in-place aggregate (zero concat-rows)
                    (if (= ngby 1)
                        (let ((gs0 (aref gsides 0))
                              (gc0 (aref gcis 0)))
                          (dolist (lr lrows)
                            (let ((kv (aref lr lkey)))
                              (unless (eq kv :sql-null)
                                (let ((bucket (gethash (%fused-gb-key-part kv) jht)))
                                  (dolist (rr bucket)
                                    (let* ((gkey (%fused-gb-key-part
                                                  (if (eq gs0 :right) (aref rr gc0) (aref lr gc0))))
                                           (grp (gethash gkey ght)))
                                      (unless grp
                                        (setq grp (%fgbc-new-group lr rr agg-vec nagg pg-p))
                                        (setf (gethash gkey ght) grp)
                                        (push grp all))
                                      (%fgbc-update-group grp fn-vec nagg lr rr))))))))
                        (dolist (lr lrows)
                          (let ((kv (aref lr lkey)))
                            (unless (eq kv :sql-null)
                              (let ((bucket (gethash (%fused-gb-key-part kv) jht)))
                                (dolist (rr bucket)
                                  (let* ((gkey (%fgbc-row-key gsides gcis ngby lr rr))
                                         (grp (gethash gkey ght)))
                                    (unless grp
                                      (setq grp (%fgbc-new-group lr rr agg-vec nagg pg-p))
                                      (setf (gethash gkey ght) grp)
                                      (push grp all))
                                    (%fgbc-update-group grp fn-vec nagg lr rr))))))))
                    (let ((out-rows (%fgbc-finalize-groups all plan)))
                      (setq out-rows (apply-limit-offset out-rows
                                                         (stmt-select-limit stmt)
                                                         (stmt-select-offset stmt)
                                                         db params outers))
                      (values outnames out-rows t))))))))))))

;;;; ---------------------------------------------------------------------------
;;;; Fused 2-table INNER/LEFT equi-join + left WHERE/EXISTS semi-join +
;;;; GROUP BY + aggregate CSE + HAVING + ORDER BY executor (S58)
;;;; ---------------------------------------------------------------------------

(defun %fljg-spec-equal-p (a b)
  "Case-sensitive structural equality for compiled FLJG/FGBC specs and plans."
  (cond
    ((eq a b) t)
    ((and (fgbc-agg-plan-p a) (fgbc-agg-plan-p b))
     (and (eq (fgbc-agg-plan-kind a) (fgbc-agg-plan-kind b))
          (equal (fgbc-agg-plan-coll a) (fgbc-agg-plan-coll b))
          (%fljg-spec-equal-p (fgbc-agg-plan-filter-spec a) (fgbc-agg-plan-filter-spec b))
          (%fljg-spec-equal-p (fgbc-agg-plan-val-spec a) (fgbc-agg-plan-val-spec b))))
    ((and (stringp a) (stringp b)) (string= a b))
    ((and (numberp a) (numberp b)) (eql a b))
    ((and (consp a) (consp b))
     (and (%fljg-spec-equal-p (car a) (car b))
          (%fljg-spec-equal-p (cdr a) (cdr b))))
    (t (eql a b))))

(defun %fljg-pred-left-only-p (spec)
  "True when compiled FGBC predicate SPEC references only :LEFT columns."
  (let ((kind (first spec)))
    (case kind
      ((:and :or)
       (and (%fljg-pred-left-only-p (second spec))
            (%fljg-pred-left-only-p (third spec))))
      (t
       (eq (second spec) :left)))))

(defun %fljg-spec-grouped-p (sp gsides gcis ngby)
  "True when every :COL reference in compiled FLJG spec SP is a GROUP BY key."
  (let ((kind (first sp)))
    (case kind
      (:col
       (let ((side (second sp))
             (ci (third sp)))
         (dotimes (i ngby nil)
           (when (and (eq (aref gsides i) side)
                      (= (aref gcis i) ci))
             (return t)))))
      (:coalesce
       (every (lambda (sub) (%fljg-spec-grouped-p sub gsides gcis ngby))
              (second sp)))
      ((:arith :cmp)
       (and (%fljg-spec-grouped-p (third sp) gsides gcis ngby)
            (%fljg-spec-grouped-p (fourth sp) gsides gcis ngby)))
      ((:and :or)
       (and (%fljg-spec-grouped-p (second sp) gsides gcis ngby)
            (%fljg-spec-grouped-p (third sp) gsides gcis ngby)))
      (t t))))

(defun %fljg-numeric-spec-p (sp db groups)
  "Conservative check that compiled FLJG spec SP always produces numeric or NULL."
  (let ((kind (first sp)))
    (case kind
      (:lit
       (let ((v (second sp)))
         (or (eq v :sql-null) (integerp v) (floatp v))))
      (:arith t)
      (:agg (third sp)) ; precomputed numeric-result flag on (:agg id numeric-p)
      (:coalesce
       (every (lambda (sub) (%fljg-numeric-spec-p sub db groups)) (second sp)))
      (:col
       (let* ((gi (fourth sp))
              (ci (fifth sp))
              (g (nth gi groups))
              (col-name (aref (cdr g) ci))
              (aff (db-column-affinity db col-name (car g) groups)))
         (or (eq aff :integer) (eq aff :real) (eq aff :numeric))))
      (t nil))))

(defun %fljg-compile-expr (expr groups db add-agg-fn)
  "Compile a projection/HAVING expression into a compact FLJG spec, or :BAIL.
Supports literals, columns, deduplicated aggregates, COALESCE, +/-/*, comparisons,
and boolean AND/OR."
  (cond
    ((lit-expr-p expr)
     (let ((v (lit-expr-value expr)))
       (list :lit (if (eq v :null) +sql-null+ v))))
    ((col-expr-p expr)
     (multiple-value-bind (side ci gi oci) (%fgbc-resolve-col expr groups nil t)
       (if side
           (list :col side ci gi oci)
           :bail)))
    ((aggregate-func-node-p expr)
     (let ((ap (%fgbc-compile-agg expr groups nil t db)))
       (if (eq ap :bail)
           :bail
           (let ((k (fgbc-agg-plan-kind ap)))
             (list :agg
                   (funcall add-agg-fn ap)
                   (or (eq k :count-star) (eq k :count)
                       (eq k :sum) (eq k :avg) (eq k :total)))))))
    ((and (func-expr-p expr)
          (string-equal (func-expr-name expr) "coalesce")
          (not (func-expr-star expr))
          (not (func-expr-over expr))
          (not (func-expr-distinct expr))
          (null (func-expr-order-by expr))
          (func-expr-args expr))
     (let ((subspecs nil)
           (ok t))
       (dolist (a (func-expr-args expr))
         (let ((sp (%fljg-compile-expr a groups db add-agg-fn)))
           (if (eq sp :bail)
               (progn (setq ok nil) (return))
               (push sp subspecs))))
       (if ok
           (list :coalesce (nreverse subspecs))
           :bail)))
    ((binary-expr-p expr)
     (let ((op (binary-expr-op expr))
           (le (binary-expr-left expr))
           (re (binary-expr-right expr)))
       (cond
         ((or (eq op :add) (eq op :sub) (eq op :mul))
          (let ((sl (%fljg-compile-expr le groups db add-agg-fn))
                (sr (%fljg-compile-expr re groups db add-agg-fn)))
            (if (or (eq sl :bail) (eq sr :bail))
                :bail
                (list :arith op sl sr))))
         ((or (eq op :eq) (eq op :ne) (eq op :lt) (eq op :le) (eq op :gt) (eq op :ge))
          (if (or (row-expr-p le) (row-expr-p re)
                  (subquery-expr-p le) (subquery-expr-p re))
              :bail
              (let ((sl (%fljg-compile-expr le groups db add-agg-fn))
                    (sr (%fljg-compile-expr re groups db add-agg-fn)))
                (if (or (eq sl :bail) (eq sr :bail)
                        (not (%fljg-numeric-spec-p sl db groups))
                        (not (%fljg-numeric-spec-p sr db groups)))
                    :bail
                    (let ((coll (compare-collation db le re groups)))
                      (if (and coll (not (string-equal coll "BINARY")))
                          :bail
                          (list :cmp op sl sr (or coll "BINARY"))))))))
         ((or (eq op :and) (eq op :or))
          (let ((sl (%fljg-compile-expr le groups db add-agg-fn))
                (sr (%fljg-compile-expr re groups db add-agg-fn)))
            (if (or (eq sl :bail) (eq sr :bail))
                :bail
                (list op sl sr))))
         (t :bail))))
    (t :bail)))

(defun %fljg-bool-spec-p (sp raw-expr)
  "True when compiled FLJG spec SP (compiled from RAW-EXPR) is provably boolean-valued."
  (case (first sp)
    ((:cmp :and :or :is-null :is-not-null) t)
    (:lit (and (lit-expr-p raw-expr) (lit-expr-bool-p raw-expr)))
    (t nil)))

(defun %fljg-eval-spec (sp rep-l rep-r final-aggs)
  (let ((kind (first sp)))
    (case kind
      (:lit (second sp))
      (:col (%fgbc-read-col (second sp) (third sp) rep-l rep-r))
      (:agg (aref final-aggs (second sp)))
      (:coalesce
       (dolist (sub (second sp) +sql-null+)
         (let ((v (%fljg-eval-spec sub rep-l rep-r final-aggs)))
           (unless (eq v :sql-null)
             (return v)))))
      (:arith
       (let ((op (second sp))
             (v1 (%fljg-eval-spec (third sp) rep-l rep-r final-aggs))
             (v2 (%fljg-eval-spec (fourth sp) rep-l rep-r final-aggs)))
         (if (and (floatp v1) (floatp v2)
                  (finite-double-p v1) (finite-double-p v2)
                  (or (eq op :sub) (eq op :add)))
             (handler-case
                 (let ((r (if (eq op :sub) (- v1 v2) (+ v1 v2))))
                   (if (finite-double-p r) r (sql-arith op v1 v2)))
               (arithmetic-error () (sql-arith op v1 v2)))
             (sql-arith op v1 v2))))
      (:cmp
       (let ((op (second sp))
             (v1 (%fljg-eval-spec (third sp) rep-l rep-r final-aggs))
             (v2 (%fljg-eval-spec (fourth sp) rep-l rep-r final-aggs)))
         (if (and (or (and (floatp v1) (= v1 v1)) (integerp v1))
                  (or (and (floatp v2) (= v2 v2)) (integerp v2)))
             (if (case op
                   (:gt (> v1 v2))
                   (:ge (>= v1 v2))
                   (:lt (< v1 v2))
                   (:le (<= v1 v2))
                   (:eq (= v1 v2))
                   (:ne (/= v1 v2)))
                 1 0)
             (sql-compare-op op v1 v2 (fifth sp)))))
      (:and
       (sql-and (%fljg-eval-spec (second sp) rep-l rep-r final-aggs)
                (%fljg-eval-spec (third sp) rep-l rep-r final-aggs)))
      (:or
       (sql-or (%fljg-eval-spec (second sp) rep-l rep-r final-aggs)
               (%fljg-eval-spec (third sp) rep-l rep-r final-aggs))))))

(defun %fljg-single-pk-ci (tbl)
  "Return the column index when TBL has a single-column PRIMARY KEY, else NIL."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (pk nil)
         (cnt 0))
    (do ((i 0 (1+ i)))
        ((>= i n) (when (= cnt 1) pk))
      (when (colinfo-primary-key (aref cols i))
        (setq pk i)
        (incf cnt)))))

(defun %fljg-sort-rows (out kcis kdirs knulls kcolls)
  "Fast specialized sort for BINARY float/int/string keys, falling back to
%FGBC-SORT-ROWS / ORDER-COMPARE-VALUES for NULLs, mixed types, or non-BINARY collations."
  (when (or (eq kcis :none) (null out) (null (cdr out)))
    (return-from %fljg-sort-rows out))
  (let ((nk (length kcis)))
    (if (and (= nk 2)
             (string-equal (aref kcolls 0) "BINARY")
             (string-equal (aref kcolls 1) "BINARY"))
        (let ((c0 (aref kcis 0)) (d0 (aref kdirs 0)) (n0 (aref knulls 0)) (co0 (aref kcolls 0))
              (c1 (aref kcis 1)) (d1 (aref kdirs 1)) (n1 (aref knulls 1)) (co1 (aref kcolls 1)))
          (let ((desc0 (eq d0 :desc))
                (desc1 (eq d1 :desc)))
            (stable-sort out
                         (lambda (xa xb)
                           (let* ((a0 (aref xa c0))
                                  (b0 (aref xb c0))
                                  (cmp0 (cond
                                          ((and (floatp a0) (floatp b0) (= a0 a0) (= b0 b0))
                                           (cond ((< a0 b0) (if desc0 1 -1))
                                                 ((> a0 b0) (if desc0 -1 1))
                                                 (t 0)))
                                          ((and (integerp a0) (integerp b0))
                                           (cond ((< a0 b0) (if desc0 1 -1))
                                                 ((> a0 b0) (if desc0 -1 1))
                                                 (t 0)))
                                          ((and (stringp a0) (stringp b0))
                                           (cond ((string< a0 b0) (if desc0 1 -1))
                                                 ((string> a0 b0) (if desc0 -1 1))
                                                 (t 0)))
                                          (t (order-compare-values a0 b0 d0 n0 co0)))))
                             (if (/= cmp0 0)
                                 (< cmp0 0)
                                 (let ((a1 (aref xa c1))
                                       (b1 (aref xb c1)))
                                   (cond
                                     ((and (stringp a1) (stringp b1))
                                      (if desc1 (string> a1 b1) (string< a1 b1)))
                                     ((and (floatp a1) (floatp b1) (= a1 a1) (= b1 b1))
                                      (if desc1 (> a1 b1) (< a1 b1)))
                                     ((and (integerp a1) (integerp b1))
                                      (if desc1 (> a1 b1) (< a1 b1)))
                                     (t (< (order-compare-values a1 b1 d1 n1 co1) 0))))))))))
        (%fgbc-sort-rows out kcis kdirs knulls kcolls))))

(defun %fljg-select-list-simple-p (cols s-alias s-cvec)
  "True when every SELECT item in an EXISTS subquery is a literal, star
(unqualified or matching S-ALIAS), or a column validated against S-CVEC."
  (dolist (it cols t)
    (let ((e (select-item-expr it)))
      (unless (or (lit-expr-p e)
                  (and (star-expr-p e)
                       (or (null (star-expr-table e))
                           (string= (star-expr-table e) s-alias)))
                  (and (col-expr-p e)
                       (let ((tbl (col-expr-table e))
                             (col (col-expr-name e)))
                         (and (or (null tbl) (string= tbl s-alias))
                              (find col s-cvec :test #'string=)))))
        (return nil)))))

(defun %fljg-resolve-exists-col (e s-alias s-name s-cvec l-alias l-name l-cvec r-alias r-name r-cvec)
  "Resolve E in an EXISTS subquery against inner table S and the full outer
namespace (both left table L and right table R).
Returns (values :inner ci) or (values :outer-left ci), or NIL if invalid,
ambiguous, or referencing the outer right table."
  (declare (ignore s-name l-name r-name))
  (when (col-expr-p e)
    (let ((tbl (col-expr-table e))
          (col (col-expr-name e)))
      (cond
        ((null tbl)
         (let ((n (length s-cvec)))
           (do ((ci 0 (1+ ci)))
               ((>= ci n))
             (when (string= (aref s-cvec ci) col)
               (return-from %fljg-resolve-exists-col (values :inner ci)))))
         (let ((l-ci nil)
               (r-hit nil))
           (let ((n (length l-cvec)))
             (do ((ci 0 (1+ ci)))
                 ((>= ci n))
               (when (string= (aref l-cvec ci) col)
                 (setq l-ci ci)
                 (return))))
           (let ((n (length r-cvec)))
             (do ((ci 0 (1+ ci)))
                 ((>= ci n))
               (when (string= (aref r-cvec ci) col)
                 (setq r-hit t)
                 (return))))
           (cond
             ((and l-ci r-hit) nil)
             (r-hit nil)
             (l-ci (values :outer-left l-ci))
             (t nil))))
        ((string= tbl s-alias)
         (let ((n (length s-cvec)))
           (do ((ci 0 (1+ ci)))
               ((>= ci n) nil)
             (when (string= (aref s-cvec ci) col)
               (return-from %fljg-resolve-exists-col (values :inner ci))))))
        ((string= tbl r-alias) nil)
        ((string= tbl l-alias)
         (let ((n (length l-cvec)))
           (do ((ci 0 (1+ ci)))
               ((>= ci n) nil)
             (when (string= (aref l-cvec ci) col)
               (return-from %fljg-resolve-exists-col (values :outer-left ci))))))
        (t nil)))))

(defun %fljg-aff-compat-p (a1 a2)
  "True when two column affinities can be safely hash-joined on %FUSED-GB-KEY-PART
without cross-type TEXT/numeric coercion."
  (or (and (eq a1 :text) (eq a2 :text))
      (and (or (eq a1 :integer) (eq a1 :real) (eq a1 :numeric))
           (or (eq a2 :integer) (eq a2 :real) (eq a2 :numeric)))))

(defun %fljg-col-aff (tbl ci)
  (sql-type-affinity (colinfo-type (aref (asql-table-columns tbl) ci))))

(defun %fljg-compile-exists-semi (ex-expr not-p lgroups ltbl l-alias l-name l-cvec r-alias r-name r-cvec db)
  "Compile a single-table correlated EXISTS/NOT EXISTS semi-join subquery into
(list STBL SKEY-CI LKEY-CI LOCAL-PRED-FN NOT-P), or NIL to bail."
  (let ((q (exists-expr-query ex-expr)))
    (unless (and (stmt-select-p q)
                 (null (stmt-select-distinct q))
                 (null (stmt-select-distinct-on q))
                 (null (stmt-select-group-by q))
                 (null (stmt-select-having q))
                 (null (stmt-select-windows q))
                 (null (stmt-select-order-by q))
                 (null (stmt-select-limit q))
                 (null (stmt-select-offset q))
                 (stmt-select-where q)
                 (table-ref-p (stmt-select-from q)))
      (return-from %fljg-compile-exists-semi nil))
    (let ((sref (stmt-select-from q)))
      (when (or (%temp-shadowed-table-ref-p db sref)
                (string-equal (table-ref-name sref) "dbstat"))
        (return-from %fljg-compile-exists-semi nil))
      (let ((stbl (find-table db (db-qual-name (asql.sql::table-ref-schema sref)
                                               (table-ref-name sref)))))
        (unless stbl
          (return-from %fljg-compile-exists-semi nil))
        (let* ((s-name (table-ref-name sref))
               (s-alias (or (table-ref-alias sref) s-name))
               (s-cvec (table-col-name-vec stbl))
               (s-groups (list (cons s-alias s-cvec)))
               (s-offs (vector 0))
               (eq-s-ci nil)
               (eq-l-ci nil)
               (local-preds nil)
               (pg-p (postgres-dialect-p)))
          (dolist (it (stmt-select-columns q))
            (let ((e (select-item-expr it)))
              (when (col-expr-p e)
                (let ((tbl (col-expr-table e))
                      (col (col-expr-name e)))
                  (when (and tbl (string= tbl s-alias)
                             (not (find col s-cvec :test #'string=)))
                    (error 'sql-runtime-error :code "42703"
                           :message (format nil "no such column: ~A.~A" tbl col)))))))
          (unless (%fljg-select-list-simple-p (stmt-select-columns q) s-alias s-cvec)
            (return-from %fljg-compile-exists-semi nil))
          (dolist (conj (conjuncts (stmt-select-where q)))
            (let ((handled-eq nil))
              (when (and (binary-expr-p conj)
                         (eq (binary-expr-op conj) :eq)
                         (col-expr-p (binary-expr-left conj))
                         (col-expr-p (binary-expr-right conj)))
                (let ((e1 (binary-expr-left conj))
                      (e2 (binary-expr-right conj)))
                  (multiple-value-bind (w1 c1)
                      (%fljg-resolve-exists-col e1 s-alias s-name s-cvec l-alias l-name l-cvec r-alias r-name r-cvec)
                    (multiple-value-bind (w2 c2)
                        (%fljg-resolve-exists-col e2 s-alias s-name s-cvec l-alias l-name l-cvec r-alias r-name r-cvec)
                      (when (and w1 w2 (not (eq w1 w2)))
                        (when eq-s-ci
                          (return-from %fljg-compile-exists-semi nil))
                        (let* ((scol (if (eq w1 :inner) e1 e2))
                               (lcol (if (eq w1 :inner) e2 e1))
                               (scoll (expr-collation-name scol db s-groups))
                               (lcoll (expr-collation-name lcol db lgroups))
                               (s-ci (if (eq w1 :inner) c1 c2))
                               (l-ci (if (eq w1 :inner) c2 c1))
                               (saff (%fljg-col-aff stbl s-ci))
                               (laff (%fljg-col-aff ltbl l-ci)))
                          (declare (ignore pg-p))
                          (unless (and (string-equal scoll "BINARY")
                                       (string-equal lcoll "BINARY")
                                       (%fljg-aff-compat-p saff laff))
                            (return-from %fljg-compile-exists-semi nil))
                          (setq eq-s-ci s-ci
                                eq-l-ci l-ci
                                handled-eq t)))))))
              (unless handled-eq
                (let ((ps (%fgbc-compile-pred conj s-groups s-offs nil db)))
                  (when (eq ps :bail)
                    (return-from %fljg-compile-exists-semi nil))
                  (push (%fgbc-compile-pred-fn ps) local-preds)))))
          (unless eq-s-ci
            (return-from %fljg-compile-exists-semi nil))
          (list stbl eq-s-ci eq-l-ci (nreverse local-preds) not-p))))))

(defun %fljg-compile-where (where lgroups ltbl l-alias l-name l-cvec r-alias r-name r-cvec groups db)
  "Partition WHERE conjuncts into (values LEFT-PRED-FNS SEMI-JOINS OK-P)."
  (when (null where)
    (return-from %fljg-compile-where (values nil nil t)))
  (let ((left-fns nil)
        (semis nil))
    (dolist (conj (conjuncts where))
      (cond
        ((exists-expr-p conj)
         (let ((sm (%fljg-compile-exists-semi
                    conj (exists-expr-not-p conj) lgroups ltbl l-alias l-name l-cvec r-alias r-name r-cvec db)))
           (unless sm
             (return-from %fljg-compile-where (values nil nil nil)))
           (push sm semis)))
        ((and (unary-expr-p conj)
              (eq (unary-expr-op conj) :not)
              (exists-expr-p (unary-expr-arg conj)))
         (let* ((ex (unary-expr-arg conj))
                (sm (%fljg-compile-exists-semi
                     ex (not (exists-expr-not-p ex)) lgroups ltbl l-alias l-name l-cvec r-alias r-name r-cvec db)))
           (unless sm
             (return-from %fljg-compile-where (values nil nil nil)))
           (push sm semis)))
        (t
         (let ((ps (%fgbc-compile-pred conj groups nil t db)))
           (when (or (eq ps :bail) (not (%fljg-pred-left-only-p ps)))
             (return-from %fljg-compile-where (values nil nil nil)))
           (push (%fgbc-compile-pred-fn ps) left-fns)))))
    (values (nreverse left-fns) (nreverse semis) t)))

(defun %fljg-having-uses-alias-p (having select-cols)
  "True when HAVING references an unqualified column name matching a SELECT alias."
  (when (null having)
    (return-from %fljg-having-uses-alias-p nil))
  (let ((aliases nil))
    (dolist (si select-cols)
      (let ((a (select-item-alias si)))
        (when a (push a aliases))))
    (when aliases
      (let ((found nil))
        (walk-expr
         (lambda (e)
           (when (and (col-expr-p e)
                      (null (col-expr-table e))
                      (member (col-expr-name e) aliases :test #'string=))
             (setq found t)))
         having)
        found))))

(defun %exec-fused-join-group-by-semi (stmt db params outers)
  "Fused 2-table INNER/LEFT equi-join + left-only WHERE + correlated EXISTS/NOT EXISTS
semi-join hash sets + GROUP BY + aggregate CSE + HAVING + ORDER BY executor.
Eliminates CONCAT-ROWS, GBUCKET lists, ROWFRAME/ECTX mutation, AMAP hash tables, and
duplicate aggregate evaluation. Returns (values OUTNAMES ROWS T) or (values NIL NIL NIL)."
  (when *cte-env*
    (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
  (let ((from (stmt-select-from stmt)))
    (unless (and (null (stmt-select-distinct stmt))
                 (null (stmt-select-distinct-on stmt))
                 (null (stmt-select-windows stmt))
                 (stmt-select-group-by stmt)
                 (stmt-select-columns stmt)
                 (join-ref-p from)
                 (let ((jt (join-ref-type from)))
                   (or (eq jt :inner) (eq jt :left)))
                 (null (join-ref-using from))
                 (not (join-ref-natural from))
                 (table-ref-p (join-ref-left from))
                 (table-ref-p (join-ref-right from))
                 (join-ref-on from))
      (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
    (let ((fts (asql-db-fts-tables db)))
      (when (and fts (> (hash-table-count fts) 0))
        (return-from %exec-fused-join-group-by-semi (values nil nil nil))))
    (let ((having (stmt-select-having stmt)))
      (when (%fljg-having-uses-alias-p having (stmt-select-columns stmt))
        (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
      (let ((lref (join-ref-left from))
            (rref (join-ref-right from)))
        (when (or (%temp-shadowed-table-ref-p db lref)
                  (%temp-shadowed-table-ref-p db rref)
                  (string-equal (table-ref-name lref) "dbstat")
                  (string-equal (table-ref-name rref) "dbstat"))
          (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
        (let ((ltbl (find-table db (db-qual-name (asql.sql::table-ref-schema lref)
                                                 (table-ref-name lref))))
              (rtbl (find-table db (db-qual-name (asql.sql::table-ref-schema rref)
                                                 (table-ref-name rref)))))
          (unless (and ltbl rtbl)
            (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
          (let* ((jtype (join-ref-type from))
                 (l-name (table-ref-name lref))
                 (l-alias (or (table-ref-alias lref) l-name))
                 (r-name (table-ref-name rref))
                 (r-alias (or (table-ref-alias rref) r-name))
                 (l-cvec (table-col-name-vec ltbl))
                 (r-cvec (table-col-name-vec rtbl))
                 (lgroups (list (cons l-alias l-cvec)))
                 (rgroups (list (cons r-alias r-cvec)))
                 (groups (append lgroups rgroups)))
            (multiple-value-bind (lkey rkey)
                (%fgbc-extract-join-keys (join-ref-on from) lgroups rgroups db)
              (unless (and lkey
                           (%fljg-aff-compat-p (%fljg-col-aff ltbl lkey)
                                               (%fljg-col-aff rtbl rkey)))
                (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
              (multiple-value-bind (left-fns semis where-ok)
                  (%fljg-compile-where (stmt-select-where stmt)
                                       lgroups ltbl l-alias l-name l-cvec r-alias r-name r-cvec groups db)
                (unless where-ok
                  (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                (let ((group-by (expand-group-by (stmt-select-group-by stmt) stmt)))
                  (unless group-by
                    (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                  (let* ((ngby (length group-by))
                         (gsides (make-array ngby))
                         (gcis (make-array ngby))
                         (all-left-gby t)
                         (gi 0))
                    (dolist (e group-by)
                      (unless (and (col-expr-p e)
                                   (string-equal (expr-collation-name e db groups) "BINARY"))
                        (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                      (multiple-value-bind (side ci) (%fgbc-resolve-col e groups nil t)
                        (unless side
                          (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                        (when (eq side :right)
                          (setq all-left-gby nil))
                        (setf (aref gsides gi) side
                              (aref gcis gi) ci)
                        (incf gi)))
                    (let* ((proj-items (mapcar (lambda (it)
                                                 (cons (select-item-expr it)
                                                       (select-item-outname it)))
                                               (stmt-select-columns stmt)))
                           (ncols (length proj-items))
                           (outnames (make-array ncols))
                           (proj-exprs (make-array ncols))
                           (proj-specs (make-array ncols))
                           (agg-plans nil)
                           (nagg 0)
                           (pidx 0))
                      (labels ((add-agg (ap)
                                 ;; Exact case-sensitive CSE over compiled aggregate plans.
                                 (let ((idx (1- nagg)))
                                   (dolist (existing agg-plans)
                                     (when (%fljg-spec-equal-p existing ap)
                                       (return-from add-agg idx))
                                     (decf idx)))
                                 (let ((id nagg))
                                   (push ap agg-plans)
                                   (incf nagg)
                                   id)))
                        (dolist (it proj-items)
                          (let ((pe (car it))
                                (nm (cdr it)))
                            (when (star-expr-p pe)
                              (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                            (let ((sp (%fljg-compile-expr pe groups db #'add-agg)))
                              (when (or (eq sp :bail)
                                        (not (%fljg-spec-grouped-p sp gsides gcis ngby)))
                                (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                              (setf (aref outnames pidx) nm
                                    (aref proj-exprs pidx) pe
                                    (aref proj-specs pidx) sp)
                              (incf pidx))))
                        (let ((hspec (when having
                                       (let ((sp (%fljg-compile-expr having groups db #'add-agg)))
                                         (when (or (eq sp :bail)
                                                   (not (%fljg-spec-grouped-p sp gsides gcis ngby))
                                                   (and (postgres-dialect-p)
                                                        (not (%fljg-bool-spec-p sp having))))
                                           (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                                         sp))))
                          (multiple-value-bind (kcis kdirs knulls kcolls)
                              (%fgbc-compile-order-by (stmt-select-order-by stmt) outnames
                                                      proj-exprs proj-specs groups nil t db)
                            (unless kcis
                              (return-from %exec-fused-join-group-by-semi (values nil nil nil)))
                            (let* ((lrows (asql-table-rows ltbl))
                                   (rrows (asql-table-rows rtbl))
                                   (left-p (eq jtype :left)))
                              (when (or (null lrows) (and (not left-p) (null rrows)))
                                (apply-limit-offset nil
                                                    (stmt-select-limit stmt)
                                                    (stmt-select-offset stmt)
                                                    db params outers)
                                (return-from %exec-fused-join-group-by-semi (values outnames nil t)))
                              ;; Build semi-join hash sets for correlated EXISTS / NOT EXISTS.
                              (let ((semi-checks nil))
                                (dolist (sm semis)
                                  (let* ((stbl (first sm))
                                         (skey (second sm))
                                         (slkey (third sm))
                                         (spreds (fourth sm))
                                         (snotp (fifth sm))
                                         (srows (asql-table-rows stbl))
                                         (sht (make-hash-table :test 'equal :size (max 16 (length srows)))))
                                    (if (null spreds)
                                        (dolist (sr srows)
                                          (let ((kv (aref sr skey)))
                                            (unless (eq kv :sql-null)
                                              (setf (gethash (%fused-gb-key-part kv) sht) t))))
                                        (let ((sp0 (and (null (cdr spreds)) (first spreds))))
                                          (dolist (sr srows)
                                            (when (if sp0
                                                      (funcall sp0 sr nil)
                                                      (every (lambda (fn) (funcall fn sr nil)) spreds))
                                              (let ((kv (aref sr skey)))
                                                (unless (eq kv :sql-null)
                                                  (setf (gethash (%fused-gb-key-part kv) sht) t)))))))
                                    ;; Short-circuit if any positive EXISTS has zero matching inner rows.
                                    (when (and (not snotp) (= (hash-table-count sht) 0))
                                      (apply-limit-offset nil
                                                          (stmt-select-limit stmt)
                                                          (stmt-select-offset stmt)
                                                          db params outers)
                                      (return-from %exec-fused-join-group-by-semi (values outnames nil t)))
                                    (push (list sht slkey snotp) semi-checks)))
                                (setq semi-checks (nreverse semi-checks))
                                ;; Build right-side hash table in forward row order per bucket.
                                (let* ((pg-p (postgres-dialect-p))
                                       (agg-vec (list-to-vec (nreverse agg-plans)))
                                       (fn-vec (%fgbc-compile-update-fns agg-vec nagg pg-p))
                                       (jht (make-hash-table :test 'equal :size (max 16 (length rrows))))
                                       (null-right (when left-p (make-null-vector (length r-cvec))))
                                       (ght (make-hash-table :test 'equal :size (max 16 (truncate (length lrows) 4))))
                                       (pk-gby-ci (when all-left-gby
                                                    (let ((pk (%fljg-single-pk-ci ltbl)))
                                                      (when pk
                                                        (dotimes (i ngby nil)
                                                          (when (= (aref gcis i) pk)
                                                            (return pk)))))))
                                       (all nil)
                                       (lf0 (and left-fns (null (cdr left-fns)) (first left-fns)))
                                       (sc0 (and semi-checks (null (cdr semi-checks)) (first semi-checks))))
                                  (dolist (rr (reverse rrows))
                                    (let ((v (aref rr rkey)))
                                      (unless (eq v :sql-null)
                                        (push rr (gethash (%fused-gb-key-part v) jht)))))
                                  ;; Scan left rows, apply WHERE & semi-joins BEFORE join probe,
                                  ;; group & aggregate in place without CONCAT-ROWS.
                                  (dolist (lr lrows)
                                    (when (and (cond ((null left-fns) t)
                                                     (lf0 (funcall lf0 lr nil))
                                                     (t (every (lambda (fn) (funcall fn lr nil)) left-fns)))
                                               (cond ((null semi-checks) t)
                                                     (sc0
                                                      (let* ((sht (first sc0))
                                                             (slkey (second sc0))
                                                             (snotp (third sc0))
                                                             (okv (aref lr slkey))
                                                             (hit (and (not (eq okv :sql-null))
                                                                       (nth-value 1 (gethash (%fused-gb-key-part okv) sht)))))
                                                        (if snotp (not hit) hit)))
                                                     (t
                                                      (every (lambda (sc)
                                                               (let* ((sht (first sc))
                                                                      (slkey (second sc))
                                                                      (snotp (third sc))
                                                                      (okv (aref lr slkey))
                                                                      (hit (and (not (eq okv :sql-null))
                                                                                (nth-value 1 (gethash (%fused-gb-key-part okv) sht)))))
                                                                 (if snotp (not hit) hit)))
                                                             semi-checks))))
                                      (let* ((kv (aref lr lkey))
                                             (bucket (unless (eq kv :sql-null)
                                                       (gethash (%fused-gb-key-part kv) jht))))
                                        (cond
                                          (all-left-gby
                                           (when (or bucket left-p)
                                             (let* ((gkey (if pk-gby-ci
                                                              (let ((pv (aref lr pk-gby-ci)))
                                                                (if (eq pv :sql-null)
                                                                    (%fgbc-row-key gsides gcis ngby lr nil)
                                                                    (%fused-gb-key-part pv)))
                                                              (%fgbc-row-key gsides gcis ngby lr nil)))
                                                    (grp (gethash gkey ght)))
                                               (unless grp
                                                 (setq grp (%fgbc-new-group lr (or (first bucket) null-right)
                                                                            agg-vec nagg pg-p))
                                                 (setf (gethash gkey ght) grp)
                                                 (push grp all))
                                               (if bucket
                                                   (dolist (rr bucket)
                                                     (%fgbc-update-group grp fn-vec nagg lr rr))
                                                   (%fgbc-update-group grp fn-vec nagg lr null-right)))))
                                          (bucket
                                           (dolist (rr bucket)
                                             (let* ((gkey (%fgbc-row-key gsides gcis ngby lr rr))
                                                    (grp (gethash gkey ght)))
                                               (unless grp
                                                 (setq grp (%fgbc-new-group lr rr agg-vec nagg pg-p))
                                                 (setf (gethash gkey ght) grp)
                                                 (push grp all))
                                               (%fgbc-update-group grp fn-vec nagg lr rr))))
                                          (left-p
                                           (let* ((gkey (%fgbc-row-key gsides gcis ngby lr null-right))
                                                  (grp (gethash gkey ght)))
                                             (unless grp
                                               (setq grp (%fgbc-new-group lr null-right agg-vec nagg pg-p))
                                               (setf (gethash gkey ght) grp)
                                               (push grp all))
                                             (%fgbc-update-group grp fn-vec nagg lr null-right)))))))
                                  ;; Finalize aggregates, filter HAVING, project, sort, and limit.
                                  (let ((out nil))
                                    (dolist (grp all)
                                      (let ((rep-l (fgbc-group-rep-l grp))
                                            (rep-r (fgbc-group-rep-r grp))
                                            (slots (fgbc-group-slots grp))
                                            (final-aggs (make-array nagg)))
                                        (do ((i 0 (1+ i)))
                                            ((>= i nagg))
                                          (setf (aref final-aggs i)
                                                (%fgbc-finalize-slot (aref slots i)
                                                                     (fgbc-agg-plan-kind (aref agg-vec i)))))
                                        (when (or (null hspec)
                                                  (sql-truthy-p (%fljg-eval-spec hspec rep-l rep-r final-aggs)))
                                          (let ((vals (make-array ncols)))
                                            (do ((j 0 (1+ j)))
                                                ((>= j ncols))
                                              (setf (aref vals j)
                                                    (%fljg-eval-spec (aref proj-specs j) rep-l rep-r final-aggs)))
                                            (push vals out)))))
                                    (setq out (%fljg-sort-rows out kcis kdirs knulls kcolls))
                                    (setq out (apply-limit-offset out
                                                                  (stmt-select-limit stmt)
                                                                  (stmt-select-offset stmt)
                                                                  db params outers))
                                    (values outnames out t)))))))))))))))))))

(defun exec-select-simple (stmt db params outer-ectx)
  "Execute a single (non-compound) SELECT statement.
Returns (values COLUMN-NAMES ROWS)."
  ;; Fast path for plain single-table point lookup `SELECT c1, ... FROM t WHERE k = lit`.
  (when (null outer-ectx)
    (multiple-value-bind (pcols prows phit)
        (%exec-simple-point-lookup stmt db params)
      (when phit
        (return-from exec-select-simple (values pcols prows)))))
  (let* ((outers (if outer-ectx
                     (cons (ectx-frame outer-ectx) (ectx-outers outer-ectx))
                     nil))
         (use-rowid (%stmt-uses-implicit-rowid-p stmt))
         ;; a MATCH evaluated anywhere in this statement records itself here,
         ;; which is what bm25()/rank/highlight()/snippet() read back.
         ;; Hash tables are allocated lazily on first use.
         (*fts5-match-context* nil)
         (*fts5-match-ctx-cache* :lazy)
         (*in-subquery-cache* :lazy)
         (*query-collation-cache* (cons db nil))
         (*implicit-rowid-active* use-rowid)
         (*implicit-rowid-orig-cols* (when use-rowid (make-hash-table :test 'eq))))
    (multiple-value-bind (fcols frows fused)
        (if use-rowid
            (values nil nil nil)
            (%fused-join-aggregate-fast stmt db params outers))
      (when (and (not fused) (not use-rowid) (null outer-ectx))
        (multiple-value-setq (fcols frows fused)
          (%exec-fused-join-group-by-cond stmt db params outers)))
      (when (and (not fused) (not use-rowid) (null outer-ectx))
        (multiple-value-setq (fcols frows fused)
          (%exec-fused-join-group-by-semi stmt db params outers)))
      (if fused
          (values fcols frows)
          (let* ((from (stmt-select-from stmt))
                 (where (stmt-select-where stmt))
                 (remaining-where where)
                 (rs (if from
                         (or (let ((fts (asql-db-fts-tables db)))
                               (when (or (and fts (> (hash-table-count fts) 0))
                                         (and (table-ref-p from)
                                              (string-equal (table-ref-name from) "dbstat")))
                                 (%vtab-row-source from db where params outers)))
                             (unless (or use-rowid (%temp-shadowed-table-ref-p db from))
                               (index-source db from where params))
                             (unless use-rowid
                               (try-window-topk-rsource stmt db params))
                             (if (and where (%has-cross-join-p from))
                                 (%build-cross-with-preds from (conjuncts where) db params outers)
                                 (if (and where (not use-rowid) (%pure-inner-join-p from))
                                     (multiple-value-bind (jrs rem)
                                         (%build-inner-join-with-preds from (conjuncts where) db params outers)
                                       (setq remaining-where (when rem (make-and-list rem)))
                                       jrs)
                                     (build-from from db params outers))))
                         (make-rsource :groups nil :rows (list (make-array 0)))))
                 (groups (rsource-groups rs))
                 (width (rsource-width rs))
                 (rows (rsource-rows rs))
                 (proj (if (and *implicit-rowid-orig-cols*
                                (> (hash-table-count *implicit-rowid-orig-cols*) 0))
                           (%expand-projection-excluding-rowid
                            (stmt-select-columns stmt) groups *implicit-rowid-orig-cols*)
                           (expand-projection (stmt-select-columns stmt) groups)))
                 (outnames (coerce (mapcar #'cdr proj) 'vector))
                 (ncols (length proj))
                 (having (stmt-select-having stmt))
                 (group-by (expand-group-by (stmt-select-group-by stmt) stmt))
                 (agg-nodes (collect-agg-nodes stmt))
                 (is-agg (or group-by agg-nodes))
                 (cwhere (when remaining-where (compile-query-expr remaining-where groups db)))
                 (single-group-p (and groups (null (cdr groups))))
                 (win-nodes (validate-window-usage stmt)))
            (if (and (null is-agg) (null win-nodes))
                ;; ---- Fused non-aggregate, non-window fast path -------------
                ;; Reuses one mutable ROWFRAME/ECTX across all scanned rows,
                ;; compiles projection expressions once, and skips OROW wrapping
                ;; whenever ORDER BY is absent.  Output row vectors are always
                ;; freshly allocated per surviving row.
                (let* ((cproj (make-array ncols))
                       (frame (make-reusable-frame groups))
                       (cg0 (when single-group-p (car (rowframe-groups frame))))
                       (ec (make-ectx :frame frame :outers outers
                                      :db db :params params))
                       (order-by (stmt-select-order-by stmt))
                       (distinct (stmt-select-distinct stmt))
                       (distinct-on (stmt-select-distinct-on stmt))
                       (acc nil))
                  (let ((pidx 0))
                    (dolist (p proj)
                      (setf (aref cproj pidx) (compile-query-expr (car p) groups db))
                      (incf pidx)))
                  (if (or order-by distinct-on)
                      (progn
                        (dolist (r rows)
                          (when groups
                            (if single-group-p
                                (setf (colgroup-values cg0) r)
                                (fill-reusable-frame frame r)))
                          (when (or (null cwhere) (sql-truthy-p (eval-expr cwhere ec)))
                            (let ((vals (make-array ncols)))
                              (dotimes (i ncols)
                                (setf (aref vals i) (eval-expr (aref cproj i) ec)))
                              (push (make-orow :values vals
                                               :base-frame (row->frame groups r)
                                               :agg nil)
                                    acc))))
                        (let ((records (nreverse acc)))
                          (cond
                            (distinct-on
                             (when order-by
                               (setq records (sort-records records outnames order-by db params outers groups)))
                             (setq records (%dedup-distinct-on records distinct-on outnames db params outers groups)))
                            (t
                             (when distinct
                               (let ((seen (make-hash-table :test 'equal))
                                     (colls (mapcar (lambda (p) (expr-collation-name (car p) db groups)) proj))
                                     (dacc nil))
                                 (dolist (rec records)
                                   (let* ((vals (orow-values rec))
                                          (n (length vals))
                                          (key nil))
                                     (dotimes (i n)
                                       (push (sql-collate-key (aref vals i) (nth i colls)) key))
                                     (setq key (nreverse key))
                                     (unless (nth-value 1 (gethash key seen))
                                       (setf (gethash key seen) t)
                                       (push rec dacc))))
                                 (setq records (nreverse dacc))))
                             (when order-by
                               (setq records (sort-records records outnames order-by db params outers groups)))))
                          (setq records (apply-limit-offset records
                                                            (stmt-select-limit stmt)
                                                            (stmt-select-offset stmt)
                                                            db params outers))
                          (values outnames (mapcar #'orow-values records))))
                      ;; No ORDER BY: emit plain fresh row vectors without OROW wrapping.
                      (progn
                        (dolist (r rows)
                          (when groups
                            (if single-group-p
                                (setf (colgroup-values cg0) r)
                                (fill-reusable-frame frame r)))
                          (when (or (null cwhere) (sql-truthy-p (eval-expr cwhere ec)))
                            (let ((vals (make-array ncols)))
                              (dotimes (i ncols)
                                (setf (aref vals i) (eval-expr (aref cproj i) ec)))
                              (push vals acc))))
                        (let ((out-rows (nreverse acc)))
                          (when distinct
                            (let ((seen (make-hash-table :test 'equal))
                                  (colls (mapcar (lambda (p) (expr-collation-name (car p) db groups)) proj))
                                  (dacc nil))
                              (dolist (vals out-rows)
                                (let ((n (length vals))
                                      (key nil))
                                  (dotimes (i n)
                                    (push (sql-collate-key (aref vals i) (nth i colls)) key))
                                  (setq key (nreverse key))
                                  (unless (nth-value 1 (gethash key seen))
                                    (setf (gethash key seen) t)
                                    (push vals dacc))))
                              (setq out-rows (nreverse dacc))))
                          (setq out-rows (apply-limit-offset out-rows
                                                             (stmt-select-limit stmt)
                                                             (stmt-select-offset stmt)
                                                             db params outers))
                          (values outnames out-rows)))))
                ;; ---- Aggregate and/or windowed path ------------------------
                (let ((records nil)
                      (win-cols nil)
                      (win-row-idx nil)
                      (win-ob-p (and win-nodes (order-by-has-window-p (stmt-select-order-by stmt)))))
                  (when cwhere
                    (let* ((frame (make-reusable-frame groups))
                           (cg0 (when single-group-p (car (rowframe-groups frame))))
                           (ec (make-ectx :frame frame :outers outers
                                          :db db :params params))
                           (acc nil))
                      (dolist (r rows)
                        (when groups
                          (if single-group-p
                              (setf (colgroup-values cg0) r)
                              (fill-reusable-frame frame r)))
                        (when (sql-truthy-p (eval-expr cwhere ec)) (push r acc)))
                      (setq rows (nreverse acc))))
                  ;; Windows run over the post-WHERE / post-GROUP-BY / post-HAVING row set:
                  ;; the evaluation context of every surviving row is collected first, the
                  ;; window calls are computed over exactly that set, and only then are the
                  ;; projection expressions evaluated with the window values attached.
                  (if is-agg
                      (let ((pg-p (postgres-dialect-p)))
                        ;; Single-pass fused GROUP BY + simple/conditional aggregates fast path
                        (when (and group-by
                                   (null having)
                                   (null win-nodes)
                                   (null (stmt-select-distinct stmt))
                                   (null (stmt-select-distinct-on stmt)))
                          (when (null (stmt-select-order-by stmt))
                            (multiple-value-bind (frows fhit)
                                (%try-fused-group-by rows groups proj ncols group-by agg-nodes pg-p db)
                              (when fhit
                                (setq frows (apply-limit-offset frows
                                                                (stmt-select-limit stmt)
                                                                (stmt-select-offset stmt)
                                                                db params outers))
                                (return-from exec-select-simple (values outnames frows)))))
                          (multiple-value-bind (frows fhit)
                              (%try-fused-group-by-cond stmt rows groups proj pg-p db)
                            (when fhit
                              (setq frows (apply-limit-offset frows
                                                              (stmt-select-limit stmt)
                                                              (stmt-select-offset stmt)
                                                              db params outers))
                              (return-from exec-select-simple (values outnames frows)))))
                        (let* ((frame (make-reusable-frame groups))
                               (cg0 (when single-group-p (car (rowframe-groups frame))))
                               (rec-ec (make-ectx :frame frame :outers outers
                                                  :db db :params params))
                               (agg-specs (%compile-agg-specs agg-nodes groups db))
                               (buckets nil))
                        (if group-by
                            (let* ((tbl (make-hash-table :test 'equal))
                                   (cgby (mapcar (lambda (e) (compile-query-expr e groups db)) group-by))
                                   (gcolls (mapcar (lambda (e) (expr-collation-name e db groups)) group-by))
                                   (ngby (length cgby))
                                   (all nil))
                              (cond
                                ((= ngby 1)
                                 (let ((e0 (first cgby))
                                       (c0 (first gcolls)))
                                   (dolist (r rows)
                                     (when groups
                                       (if single-group-p
                                           (setf (colgroup-values cg0) r)
                                           (fill-reusable-frame frame r)))
                                     (let* ((key (sql-collate-key (eval-expr e0 rec-ec) c0))
                                            (b (gethash key tbl)))
                                       (if b
                                           (push r (gbucket-rows b))
                                           (let ((nb (make-gbucket :rep r :rows (list r))))
                                             (setf (gethash key tbl) nb)
                                             (push nb all)))))))
                                ((= ngby 2)
                                 (let ((e0 (first cgby))
                                       (e1 (second cgby))
                                       (c0 (first gcolls))
                                       (c1 (second gcolls)))
                                   (dolist (r rows)
                                     (when groups
                                       (if single-group-p
                                           (setf (colgroup-values cg0) r)
                                           (fill-reusable-frame frame r)))
                                     (let* ((key (cons (sql-collate-key (eval-expr e0 rec-ec) c0)
                                                       (sql-collate-key (eval-expr e1 rec-ec) c1)))
                                            (b (gethash key tbl)))
                                       (if b
                                           (push r (gbucket-rows b))
                                           (let ((nb (make-gbucket :rep r :rows (list r))))
                                             (setf (gethash key tbl) nb)
                                             (push nb all)))))))
                                (t
                                 (dolist (r rows)
                                   (when groups
                                     (if single-group-p
                                         (setf (colgroup-values cg0) r)
                                         (fill-reusable-frame frame r)))
                                   (let ((key nil))
                                     (do ((es cgby (cdr es))
                                          (cs gcolls (cdr cs)))
                                         ((null es))
                                       (push (sql-collate-key (eval-expr (car es) rec-ec) (car cs)) key))
                                     (setq key (nreverse key))
                                     (let ((b (gethash key tbl)))
                                       (if b
                                           (push r (gbucket-rows b))
                                           (let ((nb (make-gbucket :rep r :rows (list r))))
                                             (setf (gethash key tbl) nb)
                                             (push nb all))))))))
                              (dolist (b all)
                                (setf (gbucket-rows b) (nreverse (gbucket-rows b))))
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
                              (mm-spec (%sqlite-minmax-bare-col-spec agg-specs proj having group-by pg-p))
                              (passing nil))
                          (when (and pg-p having
                                     (or (and (lit-expr-p having)
                                              (not (lit-expr-bool-p having))
                                              (not (sql-null-p (lit-expr-value having)))
                                              (not (eq (lit-expr-value having) :null)))
                                         (and (aggregate-func-node-p having)
                                              (not (%pg-bool-ast-p having)))
                                         (and (binary-expr-p having)
                                              (member (binary-expr-op having) '(:add :sub :mul :div :mod)))))
                            (error 'sql-runtime-error :code "42804"
                                   :message "argument of HAVING must be type boolean"))
                          (dolist (b buckets)
                            (multiple-value-bind (amap rep)
                                (if mm-spec
                                    (%compute-bucket-aggs-with-mm-row
                                     agg-specs mm-spec (gbucket-rep b) (gbucket-rows b)
                                     groups db params outers frame cg0 single-group-p rec-ec pg-p)
                                    (values (%compute-bucket-aggs
                                             agg-specs (gbucket-rows b) groups
                                             db params outers frame cg0 single-group-p rec-ec pg-p)
                                            (gbucket-rep b)))
                              (let* ((bframe (row->frame groups rep))
                                     (ec (make-ectx :frame bframe :outers outers :db db :params params
                                                    :agg amap)))
                                (when (if having-aliases
                                          (let* ((vals (provisional-project-values proj ec ncols))
                                                 (alias-frame (make-rowframe
                                                               :groups (list (make-colgroup
                                                                              :alias nil
                                                                              :names outnames
                                                                              :values vals))))
                                                 (hec (make-ectx :frame bframe
                                                                 :outers (cons alias-frame outers)
                                                                 :db db :params params :agg amap)))
                                            (sql-truthy-p (eval-expr having hec)))
                                          (or (null having) (sql-truthy-p (eval-expr having ec))))
                                  (push ec passing)))))
                          (setq passing (nreverse passing))
                          (let ((cproj (when win-nodes
                                         (let ((v (make-array ncols))
                                               (pidx 0))
                                           (dolist (p proj v)
                                             (setf (aref v pidx) (compile-query-expr (car p) groups db))
                                             (incf pidx))))))
                            (setq win-cols (compute-window-columns win-nodes passing db params groups))
                            (multiple-value-setq (records win-row-idx)
                              (project-records-with-windows passing win-cols proj ncols cproj win-ob-p))))))
                      (let ((ecs nil)
                            (cproj (when win-nodes
                                     (let ((v (make-array ncols))
                                           (pidx 0))
                                       (dolist (p proj v)
                                         (setf (aref v pidx) (compile-query-expr (car p) groups db))
                                         (incf pidx))))))
                        (dolist (r rows)
                          (push (make-ectx :frame (row->frame groups r) :outers outers
                                           :db db :params params)
                                ecs))
                        (setq ecs (nreverse ecs))
                        (setq win-cols (compute-window-columns win-nodes ecs db params groups))
                        (multiple-value-setq (records win-row-idx)
                          (project-records-with-windows ecs win-cols proj ncols cproj win-ob-p))))
                  ;; ---- DISTINCT / DISTINCT ON / ORDER BY -----------------
                  (let ((distinct-on (stmt-select-distinct-on stmt))
                        (order-by (stmt-select-order-by stmt)))
                    (cond
                      (distinct-on
                       (when order-by
                         (setq records
                               (if win-row-idx
                                   (sort-records-with-windows records win-cols win-row-idx
                                                              outnames order-by db params outers groups)
                                   (%sort-records-fast records outnames proj
                                                       order-by db params outers groups))))
                       (setq records (%dedup-distinct-on records distinct-on outnames
                                                         db params outers groups)))
                      (t
                       (when (stmt-select-distinct stmt)
                         (let ((seen (make-hash-table :test 'equal))
                               (colls (mapcar (lambda (p) (expr-collation-name (car p) db groups)) proj))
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
                       (when order-by
                         (setq records
                               (if win-row-idx
                                   (sort-records-with-windows records win-cols win-row-idx
                                                              outnames order-by db params outers groups)
                                   (%sort-records-fast records outnames proj
                                                       order-by db params outers groups)))))))
                  ;; ---- LIMIT / OFFSET ----------------------------------------------------
                  (setq records (apply-limit-offset records
                                                    (stmt-select-limit stmt)
                                                    (stmt-select-offset stmt)
                                                    db params outers))
                  (values outnames (mapcar #'orow-values records)))))))))
