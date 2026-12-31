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
      (let ((groups (rsource-groups rs))
            (acc nil))
        (dolist (r (rsource-rows rs))
          (let ((ec (make-ectx :frame (row->frame groups r) :outers outers
                               :db db :params params)))
            (when (sql-truthy-p (eval-expr pred-expr ec))
              (push r acc))))
        (make-rsource :groups groups :rows (nreverse acc)))))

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
                           ((and keys (not (nocase-join-p on-expr nil db)))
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
                    rem (remove chosen rem :test #'eq :count 1)))))
        acc))))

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

(defun exec-select-simple (stmt db params outer-ectx)
  "Execute a single (non-compound) SELECT statement.
Returns (values COLUMN-NAMES ROWS)."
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
            (fused-join-aggregate stmt db params outers))
      (if fused
          (values fcols frows)
          (let* ((from (stmt-select-from stmt))
                 (where (stmt-select-where stmt))
                 (rs (if from
                         (or (%vtab-row-source from db where params outers)
                             (unless use-rowid
                               (index-source db from where params))
                             (if (and where (%has-cross-join-p from))
                                 (%build-cross-with-preds from (conjuncts where) db params outers)
                                 (build-from from db params outers)))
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
                 (cwhere (when where (compile-query-expr where groups db)))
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
                       (acc nil))
                  (let ((pidx 0))
                    (dolist (p proj)
                      (setf (aref cproj pidx) (compile-query-expr (car p) groups db))
                      (incf pidx)))
                  (if order-by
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
                          (setq records (sort-records records outnames order-by db params outers groups))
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
                (let ((records nil))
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
                  ;; ---- DISTINCT ----------------------------------------------------------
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
                  ;; ---- ORDER BY ----------------------------------------------------------
                  (when (stmt-select-order-by stmt)
                    (setq records (sort-records records outnames
                                                (stmt-select-order-by stmt) db params outers groups)))
                  ;; ---- LIMIT / OFFSET ----------------------------------------------------
                  (setq records (apply-limit-offset records
                                                    (stmt-select-limit stmt)
                                                    (stmt-select-offset stmt)
                                                    db params outers))
                  (values outnames (mapcar #'orow-values records)))))))))
