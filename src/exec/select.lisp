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
(defvar *implicit-tableoid-active* nil
  "T while executing a PG SELECT that references tableoid on an INHERITS scan.")

(defun pg-cast-outname (type-name &optional arg)
  "Map a PostgreSQL CAST target type name (and optional inner expression ARG)
to PostgreSQL's default output column name."
  (when arg
    (let ((cur arg))
      (loop while (cast-expr-p cur) do
        (setq cur (cast-expr-arg cur)))
      (cond
        ((col-expr-p cur)
         (return-from pg-cast-outname (col-expr-name cur)))
        ((and (func-expr-p cur)
              (let ((fn (func-expr-name cur)))
                (not (and (>= (length fn) 7)
                          (string= (subseq fn 0 7) "__asql_")))))
         (return-from pg-cast-outname (func-expr-name cur))))))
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
                   (pg-cast-outname (cast-expr-type e) (cast-expr-arg e))
                   "?column?"))
              (t "expr")))))

(defun values-column-names (ncols)
  "The SQLite column names of a VALUES result: column1, column2, ..."
  (let ((out nil))
    (do ((i ncols (1- i)))
        ((<= i 0) out)
      (push (format nil "column~D" i) out))))

(defun %pg-values-column-cast-types (rexprs ncols)
  "Infer per-column PostgreSQL target cast type strings from explicit CAST
expressions in VALUES rows REXPRS.  Returns a vector of length NCOLS where
each element is a type string when all explicit casts in that column agree
canonically (and are not \"unknown\"), or NIL otherwise.  When typmods differ
within the same base type (e.g. varchar(3) vs varchar(5)), falls back to the
typmod-free canonical base type so uncast literals are not wrongly truncated."
  (when (and (postgres-dialect-p) (> ncols 0) rexprs)
    (let ((types (make-array ncols :initial-element nil))
          (canons (make-array ncols :initial-element nil))
          (conflicts (make-array ncols :initial-element nil)))
      (dolist (r rexprs)
        (when (= (length r) ncols)
          (let ((i 0))
            (dolist (e r)
              (when (and (not (aref conflicts i)) (cast-expr-p e))
                (let* ((raw (cast-expr-type e))
                       (trimmed (if (stringp raw)
                                    (string-trim '(#\Space #\Tab #\Newline #\Return) raw)
                                    (princ-to-string raw)))
                       (canon (%pg-canon-col-type trimmed)))
                  (when (and canon (not (string= canon "")) (not (string= canon "unknown")))
                    (cond
                      ((null (aref canons i))
                       (setf (aref types i) trimmed
                             (aref canons i) canon))
                      ((not (string= (aref canons i) canon))
                       (setf (aref types i) nil
                             (aref conflicts i) t))
                      ((not (string-equal (aref types i) trimmed))
                       (setf (aref types i) canon))))))
              (incf i)))))
      types)))

(defun %pg-values-col-array-type (vstmt col-name)
  "When VSTMT is a STMT-VALUES and COL-NAME is `columnN' (1-based), return the
unambiguous PG array type string for column N, or NIL."
  (when (and (stmt-values-p vstmt) col-name (stringp col-name)
             (> (length col-name) 6)
             (string-equal col-name "column" :end1 6))
    (let* ((idx-str (subseq col-name 6))
           (idx (and (every #'digit-char-p idx-str) (parse-integer idx-str)))
           (rexprs (stmt-values-rows vstmt)))
      (when (and idx (>= idx 1) rexprs)
        (let* ((ncols (length (first rexprs)))
               (col-idx (1- idx)))
          (when (< col-idx ncols)
            (let* ((col-types (%pg-values-column-cast-types rexprs ncols))
                   (ct (and col-types (aref col-types col-idx))))
              (cond
                ((and ct (%pg-array-type-name-p ct)) ct)
                (t
                 (let ((found nil) (conflict nil))
                   (dolist (r rexprs)
                     (when (and (not conflict) (= (length r) ncols))
                       (let* ((e (nth col-idx r))
                              (ty (%pg-array-declared-type e nil)))
                         (cond
                           (ty
                            (if (null found)
                                (setq found ty)
                                (unless (string-equal found ty)
                                  (setq found (or (%pg-merge-array-types found ty)
                                                  "anyarray")))))
                           ((and (lit-expr-p e) (eq (lit-expr-value e) :null)) nil)
                           ((and (cast-expr-p e) (not (%pg-array-type-name-p (cast-expr-type e))))
                            (setq found nil conflict t))))))
                   found))))))))))

(defun %pg-infer-scalar-type-in-from (e from ec)
  "Infer PG scalar type for AST expression E in the context of FROM clause FROM."
  (cond
    ((null e) nil)
    ((cast-expr-p e)
     (let ((ty (pg-trim-ws (cast-expr-type e))))
       (if (%pg-array-type-name-p ty)
           (%pg-array-elem-type ty)
           ty)))
    ((col-expr-p e)
     (let ((ty (and from
                    (%pg-from-find-col-type from (col-expr-table e) (col-expr-name e) ec))))
       (cond
         (ty (if (%pg-array-type-name-p ty) (%pg-array-elem-type ty) ty))
         (t (%pg-infer-scalar-type e ec)))))
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "__asql_pg_array_lit"))
     (let ((best nil))
       (dolist (a (func-expr-args e) best)
         (setq best (%pg-merge-elem-types best (%pg-infer-scalar-type-in-from a from ec))))))
    ((and (func-expr-p e)
          (string-equal (func-expr-name e) "array_agg")
          (= (length (func-expr-args e)) 1))
     (%pg-infer-scalar-type-in-from (first (func-expr-args e)) from ec))
    (t (%pg-infer-scalar-type e ec))))

(defun %pg-expr-array-type-in-from (ex from ec)
  "Resolve the declared PG array type string for AST node EX using FROM for
column references (handles nested subqueries, array_agg, ARRAY[...], casts,
and array-returning functions)."
  (cond
    ((null ex) nil)
    ((and (cast-expr-p ex) (%pg-array-type-name-p (cast-expr-type ex)))
     (pg-trim-ws (cast-expr-type ex)))
    ((col-expr-p ex)
     (or (and from (%pg-from-col-array-type from (col-expr-table ex) (col-expr-name ex) ec))
         (%pg-array-declared-type ex ec)))
    ((and (func-expr-p ex)
          (string-equal (func-expr-name ex) "array_agg")
          (= (length (func-expr-args ex)) 1))
     (let* ((a (first (func-expr-args ex)))
            (sub-arr (%pg-expr-array-type-in-from a from ec)))
       (if (and sub-arr (not (string-equal sub-arr "anyarray")))
           sub-arr
           (let ((elem (%pg-infer-scalar-type-in-from a from ec)))
             (if elem (concatenate 'string elem "[]") (or sub-arr "anyarray"))))))
    ((and (func-expr-p ex)
          (string-equal (func-expr-name ex) "__asql_pg_array_lit"))
     (let ((best nil))
       (dolist (a (func-expr-args ex))
         (setq best (%pg-merge-elem-types best (%pg-infer-scalar-type-in-from a from ec))))
       (if best (concatenate 'string best "[]") "anyarray")))
    ((and (func-expr-p ex)
          (member (string-downcase (func-expr-name ex))
                  '("array_append" "array_cat" "array_remove" "array_replace"
                    "trim_array" "array_shuffle" "array_sample"
                    "__asql_pg_array_slice")
                  :test #'string=)
          (>= (length (func-expr-args ex)) 1))
     (or (%pg-expr-array-type-in-from (first (func-expr-args ex)) from ec)
         (%pg-array-declared-type ex ec)))
    ((and (func-expr-p ex)
          (string-equal (func-expr-name ex) "array_prepend")
          (>= (length (func-expr-args ex)) 2))
     (or (%pg-expr-array-type-in-from (second (func-expr-args ex)) from ec)
         (%pg-array-declared-type ex ec)))
    ((and (func-expr-p ex)
          (member (string-downcase (func-expr-name ex))
                  '("coalesce" "nullif" "ifnull")
                  :test #'string=))
     (some (lambda (a) (%pg-expr-array-type-in-from a from ec)) (func-expr-args ex)))
    ((case-expr-p ex)
     (or (some (lambda (w) (%pg-expr-array-type-in-from (cdr w) from ec)) (case-expr-whens ex))
         (and (case-expr-else ex) (%pg-expr-array-type-in-from (case-expr-else ex) from ec))))
    (t (%pg-array-declared-type ex ec))))

(defun %pg-from-col-array-type (from tbl-alias col-name ec)
  "Resolve the PG array type string for column COL-NAME (with optional TBL-ALIAS)
from a FROM AST node, recursing through JOINs and SUBQUERY-REFs (SELECT/VALUES)."
  (cond
    ((null from) nil)
    ((join-ref-p from)
     (or (%pg-from-col-array-type (join-ref-left from) tbl-alias col-name ec)
         (%pg-from-col-array-type (join-ref-right from) tbl-alias col-name ec)))
    ((subquery-ref-p from)
     (let* ((alias (subquery-ref-alias from))
            (sq (subquery-ref-query from)))
       (when (or (null tbl-alias) (and alias (string-equal tbl-alias alias)))
         (cond
           ((stmt-values-p sq)
            (%pg-values-col-array-type sq col-name))
           ((stmt-select-p sq)
            (dolist (it (stmt-select-columns sq))
              (when (select-item-p it)
                (let* ((ex (select-item-expr it))
                       (nm (or (select-item-alias it)
                               (and (col-expr-p ex) (col-expr-name ex)))))
                  (when (and nm (string-equal nm col-name))
                    (let ((ty (%pg-expr-array-type-in-from ex (stmt-select-from sq) ec)))
                      (return (when (and ty (or (string-equal ty "anyarray")
                                                (%pg-array-type-name-p ty)))
                                ty))))))))
           (t nil)))))
    (t
     (let ((ty (%pg-from-find-col-type from tbl-alias col-name ec)))
       (when (and ty (or (string-equal ty "anyarray") (%pg-array-type-name-p ty)))
         ty)))))

(defun %pg-array-agg-arg-type (arg from base-ec)
  "When ARG is a column reference whose PG array type is provable from FROM
(derived SELECT/VALUES subqueries), return that array type string; else NIL."
  (when (and from (col-expr-p arg))
    (%pg-from-col-array-type from (col-expr-table arg) (col-expr-name arg) base-ec)))

(defun %pg-eval-array-agg-arrays (node rows groups db params outers)
  "Evaluate PG array_agg(anyarray) over ROWS when the argument's array type was
resolved from the query's FROM clause (e.g. VALUES or derived SELECT subquery)."
  (let ((distinct (func-expr-distinct node)))
    (setq rows (aggregate-filter-rows node rows groups db params outers))
    (when (func-expr-order-by node)
      (setq rows (agg-order-rows node rows groups db params outers)))
    (when (null rows)
      (return-from %pg-eval-array-agg-arrays +sql-null+))
    (let* ((arg (first (func-expr-args node)))
           (coll (and distinct (expr-collation-name arg db groups)))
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
        (%pg-format-array-values (nreverse rendered))))))

(defun %pg-override-derived-array-aggs (amap agg-specs from rows groups db params outers)
  "Re-evaluate array_agg(col) entries in AMAP when COL is provably array-typed
via FROM (derived SELECT/VALUES) even though %pg-array-declared-type returned NIL."
  (when (and from agg-specs)
    (let ((base-ec nil))
      (dolist (sp agg-specs)
        (when (and (null (agg-spec-canon-node sp))
                   (string-equal (agg-spec-name sp) "array_agg")
                   (= (length (func-expr-args (agg-spec-node sp))) 1))
          (let ((arg (first (func-expr-args (agg-spec-node sp)))))
            (when (col-expr-p arg)
              (unless base-ec
                (setq base-ec (%make-schema-ectx groups db params outers)))
              (when (and (null (%pg-array-declared-type arg base-ec))
                         (%pg-array-agg-arg-type arg from base-ec))
                (setf (gethash (agg-spec-node sp) amap)
                      (%pg-eval-array-agg-arrays (agg-spec-node sp) rows groups db params outers)))))))
      (dolist (sp agg-specs)
        (let ((canon (agg-spec-canon-node sp)))
          (when (and canon (string-equal (agg-spec-name sp) "array_agg"))
            (setf (gethash (agg-spec-node sp) amap)
                  (gethash canon amap))))))))

(defun exec-values (stmt db params outer-ectx)
  "Execute a standalone VALUES statement.  Returns (values COLUMN-NAMES ROWS);
every row must carry the same number of terms."
  (let* ((rexprs (stmt-values-rows stmt))
         (ncols (if rexprs (length (first rexprs)) 0))
         (outers (if outer-ectx
                     (cons (ectx-frame outer-ectx) (ectx-outers outer-ectx))
                     nil))
         (ec (make-ectx :frame (make-rowframe :groups nil) :outers outers
                        :db db :params params
                        :excluded (and outer-ectx (ectx-excluded outer-ectx))))
         (col-types (%pg-values-column-cast-types rexprs ncols))
         (rows nil))
    (dolist (r rexprs)
      (unless (= (length r) ncols)
        (error 'sql-runtime-error :code "42601"
               :message "all VALUES must have the same number of terms"))
      (let ((vals (make-array ncols))
            (i 0))
        (dolist (e r)
          (let* ((ct (and col-types (aref col-types i)))
                 (eff (if (and ct (lit-expr-p e) (stringp (lit-expr-value e)))
                          (make-cast-expr :arg e :type ct)
                          e)))
            (setf (aref vals i) (eval-expr eff ec)))
          (incf i))
        (push vals rows)))
    (values (list-to-vec (values-column-names ncols)) (nreverse rows))))

(defun %setop-op-name (op)
  "Human-readable SQL name for set operation keyword OP."
  (case op
    (:intersect-all "INTERSECT ALL")
    (:except-all "EXCEPT ALL")
    (t (setop-name op))))

(defun %setop-count-rows (rows)
  "Return a hash table mapping row-value-key (NULLs equal) to multiplicity in ROWS."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (r rows counts)
      (incf (gethash (row-value-key r) counts 0)))))

(defun %setop-combine-bag (op lrows rrows)
  "Combine left and right row lists under OP, adding exact bag/multiset semantics
with NULLs-equal for :INTERSECT-ALL (min(cL, cR)) and :EXCEPT-ALL (max(0, cL - cR))."
  (cond
    ((eq op :intersect-all)
     (let ((rcounts (%setop-count-rows rrows))
           (acc nil))
       (dolist (r lrows (nreverse acc))
         (let* ((k (row-value-key r))
                (rem (gethash k rcounts 0)))
           (when (> rem 0)
             (setf (gethash k rcounts) (1- rem))
             (push r acc))))))
    ((eq op :except-all)
     (let ((rcounts (%setop-count-rows rrows))
           (acc nil))
       (dolist (r lrows (nreverse acc))
         (let* ((k (row-value-key r))
                (rem (gethash k rcounts 0)))
           (if (> rem 0)
               (setf (gethash k rcounts) (1- rem))
               (push r acc))))))
    (t (setop-combine op lrows rrows))))

(defun %setop-collect-select-exprs (stmt)
  "Collect the SELECT-ITEM expression lists of plain STMT-SELECT arms in a
setop tree, or NIL if any arm is not a plain STMT-SELECT or contains a star."
  (cond
    ((stmt-select-p stmt)
     (let ((items (stmt-select-columns stmt)))
       (when (and items
                  (every (lambda (it)
                           (and (select-item-p it)
                                (select-item-expr it)
                                (not (asql.sql::star-expr-p (select-item-expr it)))))
                         items))
         (list (mapcar #'select-item-expr items)))))
    ((stmt-setop-p stmt)
     (let ((ls (%setop-collect-select-exprs (stmt-setop-left stmt)))
           (rs (%setop-collect-select-exprs (stmt-setop-right stmt))))
       (when (and ls rs)
         (append ls rs))))
    (t nil)))

(defun %setop-pg-numeric-target-type (raw)
  "Return the canonical typmod-free PostgreSQL numeric type name for RAW when
it belongs to the numeric family, or NIL otherwise."
  (let ((canon (%pg-canon-col-type raw)))
    (when (member canon '("integer" "bigint" "smallint" "real"
                          "double precision" "numeric")
                  :test #'string=)
      canon)))

(defun %setop-pg-rewrite-casts (stmt col-types)
  "Return a shallow copy of STMT with untyped string literal SELECT items
wrapped in CAST(... AS numeric-type) according to COL-TYPES."
  (cond
    ((stmt-select-p stmt)
     (let* ((items (stmt-select-columns stmt))
            (changed nil)
            (new-items
              (let ((i 0) (acc nil))
                (dolist (it items (nreverse acc))
                  (let* ((e (select-item-expr it))
                         (raw-ct (aref col-types i))
                         (ct (and raw-ct (%setop-pg-numeric-target-type raw-ct))))
                    (if (and ct (lit-expr-p e)
                             (not (lit-expr-bool-p e))
                             (stringp (lit-expr-value e)))
                        (progn
                          (setq changed t)
                          (push (make-select-item
                                 :expr (make-cast-expr :arg e :type ct)
                                 :alias (select-item-alias it))
                                acc))
                        (push it acc)))
                  (incf i)))))
       (if changed
           (let ((cp (asql.sql::copy-stmt-select stmt)))
             (setf (stmt-select-columns cp) new-items)
             cp)
           stmt)))
    ((stmt-setop-p stmt)
     (let ((nl (%setop-pg-rewrite-casts (stmt-setop-left stmt) col-types))
           (nr (%setop-pg-rewrite-casts (stmt-setop-right stmt) col-types)))
       (if (and (eq nl (stmt-setop-left stmt)) (eq nr (stmt-setop-right stmt)))
           stmt
           (make-stmt-setop :op (stmt-setop-op stmt)
                            :left nl
                            :right nr
                            :order-by (stmt-setop-order-by stmt)
                            :limit (stmt-setop-limit stmt)
                            :offset (stmt-setop-offset stmt)))))
    (t stmt)))

(defun %setop-pg-coerce-untyped-literals (stmt)
  "In PostgreSQL mode, coerce untyped string literals in compound SELECT arms
to the matching explicit numeric cast type from sibling arms
(e.g. SELECT '3.4'::numeric UNION SELECT 'foo' -> 22P02)."
  (when (postgres-dialect-p)
    (let ((expr-rows (%setop-collect-select-exprs stmt)))
      (when (and expr-rows (cdr expr-rows))
        (let* ((ncols (length (first expr-rows)))
               (col-types (when (every (lambda (r) (= (length r) ncols)) expr-rows)
                            (%pg-values-column-cast-types expr-rows ncols))))
          (when (and col-types (some #'identity col-types))
            (return-from %setop-pg-coerce-untyped-literals
              (%setop-pg-rewrite-casts stmt col-types)))))))
  stmt)

(defun %exec-setop-select (stmt db params outer-ectx)
  "Execute a compound SELECT including INTERSECT ALL and EXCEPT ALL bag semantics."
  (let* ((stmt (%setop-pg-coerce-untyped-literals stmt))
         (op (stmt-setop-op stmt)))
    (if (not (or (eq op :intersect-all) (eq op :except-all)))
        (exec-setop stmt db params outer-ectx)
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
                                        (%setop-op-name op))))
              (let ((rows (%setop-combine-bag op lrows rrows))
                    (outnames (coerce lcols 'vector)))
                (when (stmt-setop-order-by stmt)
                  (setq rows (sort-value-rows rows outnames (stmt-setop-order-by stmt)
                                              db params outers)))
                (setq rows (apply-limit-offset rows
                                               (stmt-setop-limit stmt)
                                               (stmt-setop-offset stmt)
                                               db params outers))
                (values outnames rows))))))))

(defun exec-select (stmt db params outer-ectx)
  "Execute a SELECT query, simple, compound (set operations) or WITH, or a
standalone VALUES query.  Returns (values COLUMN-NAMES ROWS)."
  (cond
    ((stmt-values-p stmt) (exec-values stmt db params outer-ectx))
    ((stmt-with-p stmt) (exec-with stmt db params outer-ectx))
    ((stmt-setop-p stmt) (%exec-setop-select stmt db params outer-ectx))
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
    ((table-ref-p ref)
     (let ((schema (asql.sql::table-ref-schema ref)))
       (and (or (null schema) (string= schema ""))
            (string-equal (table-ref-name ref) name)
            t)))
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
            (error 'sql-runtime-error
                   :code (if (postgres-dialect-p) "42P10" "42601")
                   :message (if (postgres-dialect-p)
                                (format nil "WITH query \"~A\" has ~D columns available but ~D columns specified"
                                        (cte-def-name def) (length cols) (length nv))
                                (format nil "table ~A has ~D values for ~D columns"
                                        (cte-def-name def) (length cols)
                                        (length nv)))))
          nv))))

(defun %cte-safe-pass-through-p (stmt cte-name)
  "True when STMT is a plain single-table SELECT reading only CTE-NAME with no
WHERE, GROUP BY, HAVING, DISTINCT, ORDER BY, window, join, aggregate, or
subquery — so a parent LIMIT can soundly stop CTE fixpoint evaluation early."
  (and (stmt-select-p stmt)
       (null (stmt-select-distinct stmt))
       (null (stmt-select-distinct-on stmt))
       (null (stmt-select-where stmt))
       (null (stmt-select-group-by stmt))
       (null (stmt-select-having stmt))
       (null (stmt-select-order-by stmt))
       (null (stmt-select-windows stmt))
       (let ((from (stmt-select-from stmt)))
         (and (table-ref-p from)
              (let ((schema (asql.sql::table-ref-schema from)))
                (and (or (null schema) (string= schema ""))
                     (string-equal (table-ref-name from) cte-name)))))
       (every (lambda (item)
                (and (select-item-p item)
                     (let ((e (select-item-expr item)))
                       (or (star-expr-p e)
                           (col-expr-p e)
                           (lit-expr-p e)))))
              (stmt-select-columns stmt))))

(defun %cte-eval-nonneg-int (expr db params outer-ectx)
  "Evaluate a LIMIT/OFFSET expression when it is a literal integer (or simple
parameter) returning a non-negative integer, else NIL."
  (declare (ignore db outer-ectx))
  (cond
    ((null expr) 0)
    ((and (lit-expr-p expr) (integerp (lit-expr-value expr)) (>= (lit-expr-value expr) 0))
     (lit-expr-value expr))
    ((and (param-expr-p expr) params)
     (let ((idx (param-expr-index expr)))
       (when (and idx (> idx 0) (<= idx (length params)))
         (let ((v (aref params (1- idx))))
           (when (and (integerp v) (>= v 0)) v)))))
    (t nil)))

(defun %cte-outer-row-limit (stmt cte-name db params outer-ectx)
  "Return the exact max row count needed from CTE-NAME for STMT, or NIL if
unbounded or unsafe to short-circuit."
  (when (and (%cte-safe-pass-through-p stmt cte-name)
             (stmt-select-limit stmt))
    (let ((lim (%cte-eval-nonneg-int (stmt-select-limit stmt) db params outer-ectx))
          (off (%cte-eval-nonneg-int (stmt-select-offset stmt) db params outer-ectx)))
      (when (and lim off)
        (+ lim off)))))

(defun %cte-nested-with-limit (stmt limit db params outer-ectx)
  "If STMT is a WITH whose body passes through its last CTE without filtering,
return the tighter of LIMIT and STMT's own outer limit (if any)."
  (when (and limit (stmt-with-p stmt))
    (let* ((ctes (stmt-with-ctes stmt))
           (last-cte (car (last ctes))))
      (when (and last-cte
                 (= (length ctes) 1)
                 (%cte-safe-pass-through-p (stmt-with-query stmt) (cte-def-name last-cte)))
        (let ((own (%cte-outer-row-limit (stmt-with-query stmt) (cte-def-name last-cte)
                                         db params outer-ectx)))
          (if own (min limit own) limit))))))

(defun %cte-check-direct-agg-p (expr)
  "True when EXPR contains an aggregate function call outside any nested
expression subquery."
  (cond
    ((null expr) nil)
    ((or (subquery-expr-p expr) (exists-expr-p expr)) nil)
    ((and (in-expr-p expr) (in-expr-query expr))
     (or (%cte-check-direct-agg-p (in-expr-arg expr))
         (some #'%cte-check-direct-agg-p (in-expr-items expr))))
    ((quantified-expr-p expr)
     (%cte-check-direct-agg-p (quantified-expr-left expr)))
    ((aggregate-func-node-p expr) t)
    (t (some #'%cte-check-direct-agg-p (expr-subexprs expr)))))

(defun %from-has-direct-self-ref-p (ref name)
  "True when FROM tree REF directly references table NAME at this query level
(does not descend into derived-table subqueries or nested WITH CTEs)."
  (cond
    ((null ref) nil)
    ((table-ref-p ref)
     (let ((schema (asql.sql::table-ref-schema ref)))
       (and (or (null schema) (string= schema ""))
            (string-equal (table-ref-name ref) name)
            t)))
    ((join-ref-p ref)
     (or (%from-has-direct-self-ref-p (join-ref-left ref) name)
         (%from-has-direct-self-ref-p (join-ref-right ref) name)))
    (t nil)))

(defun %validate-recursive-cte-term (body last-arm name)
  "Validate PostgreSQL well-formedness rules for a recursive CTE term:
- No top-level ORDER BY / OFFSET / LIMIT on the recursive compound query (0A000).
- No recursive reference on the nullable side of an outer join (42P19).
- No recursive reference on the RHS of EXCEPT, or either side of EXCEPT ALL /
  INTERSECT ALL (42P19).
- No recursive reference inside an expression subquery (42P19).
- At most one recursive reference in the recursive term (42P19).
- No aggregate functions directly at the same query level as a direct recursive
  reference (42P19).
Allows nested WITH CTEs and FROM subqueries when they contain at most one
linear reference in a non-nullable, non-forbidden-setop position, honoring
PostgreSQL simultaneous sibling scoping for nested WITH RECURSIVE."
  (when (stmt-setop-p body)
    (when (stmt-setop-order-by body)
      (error 'sql-unsupported-error :code "0A000"
             :message "ORDER BY in a recursive query is not implemented"))
    (when (stmt-setop-offset body)
      (error 'sql-unsupported-error :code "0A000"
             :message "OFFSET in a recursive query is not implemented"))
    (when (stmt-setop-limit body)
      (error 'sql-unsupported-error :code "0A000"
             :message "LIMIT in a recursive query is not implemented")))
  (let ((ref-count 0))
    (labels
        ((walk-expr-rec (e in-nullable in-except in-intersect-all)
           (cond
             ((null e) nil)
             ((subquery-expr-p e)
              (walk-stmt (subquery-expr-query e) in-nullable in-except in-intersect-all t))
             ((exists-expr-p e)
              (walk-stmt (exists-expr-query e) in-nullable in-except in-intersect-all t))
             ((in-expr-p e)
              (walk-expr-rec (in-expr-arg e) in-nullable in-except in-intersect-all)
              (dolist (it (in-expr-items e))
                (walk-expr-rec it in-nullable in-except in-intersect-all))
              (when (in-expr-query e)
                (walk-stmt (in-expr-query e) in-nullable in-except in-intersect-all t)))
             ((quantified-expr-p e)
              (walk-expr-rec (quantified-expr-left e) in-nullable in-except in-intersect-all)
              (when (quantified-expr-query e)
                (walk-stmt (quantified-expr-query e) in-nullable in-except in-intersect-all t)))
             (t
              (dolist (ch (expr-subexprs e))
                (walk-expr-rec ch in-nullable in-except in-intersect-all)))))
         (walk-from (ref in-nullable in-except in-intersect-all in-subq)
           (cond
             ((null ref) nil)
             ((table-ref-p ref)
              (let ((schema (asql.sql::table-ref-schema ref)))
                (when (and (or (null schema) (string= schema ""))
                           (string-equal (table-ref-name ref) name))
                  (when in-subq
                    (error 'sql-runtime-error :code "42P19"
                           :message (format nil "recursive reference to query \"~A\" must not appear within a subquery" name)))
                  (when in-nullable
                    (error 'sql-runtime-error :code "42P19"
                           :message (format nil "recursive reference to query \"~A\" must not appear within an outer join" name)))
                  (when in-except
                    (error 'sql-runtime-error :code "42P19"
                           :message (format nil "recursive reference to query \"~A\" must not appear within EXCEPT" name)))
                  (when in-intersect-all
                    (error 'sql-runtime-error :code "42P19"
                           :message (format nil "recursive reference to query \"~A\" must not appear within INTERSECT" name)))
                  (incf ref-count)
                  (when (> ref-count 1)
                    (error 'sql-runtime-error :code "42P19"
                           :message (format nil "recursive reference to query \"~A\" must not appear more than once" name))))))
             ((subquery-ref-p ref)
              (walk-stmt (subquery-ref-query ref) in-nullable in-except in-intersect-all in-subq))
             ((join-ref-p ref)
              (let ((jt (join-ref-type ref)))
                (case jt
                  (:left
                   (walk-from (join-ref-left ref) in-nullable in-except in-intersect-all in-subq)
                   (walk-from (join-ref-right ref) t in-except in-intersect-all in-subq))
                  (:right
                   (walk-from (join-ref-left ref) t in-except in-intersect-all in-subq)
                   (walk-from (join-ref-right ref) in-nullable in-except in-intersect-all in-subq))
                  (:full
                   (walk-from (join-ref-left ref) t in-except in-intersect-all in-subq)
                   (walk-from (join-ref-right ref) t in-except in-intersect-all in-subq))
                  (otherwise
                   (walk-from (join-ref-left ref) in-nullable in-except in-intersect-all in-subq)
                   (walk-from (join-ref-right ref) in-nullable in-except in-intersect-all in-subq)))
                (when (join-ref-on ref)
                  (walk-expr-rec (join-ref-on ref) in-nullable in-except in-intersect-all))))))
         (walk-stmt (s in-nullable in-except in-intersect-all in-subq)
           (cond
             ((null s) nil)
             ((stmt-select-p s)
              (when (and (not in-subq)
                         (%from-has-direct-self-ref-p (stmt-select-from s) name))
                (when (or (some (lambda (it) (%cte-check-direct-agg-p (select-item-expr it)))
                                (stmt-select-columns s))
                          (%cte-check-direct-agg-p (stmt-select-having s))
                          (some (lambda (oi) (%cte-check-direct-agg-p (order-item-expr oi)))
                                (stmt-select-order-by s)))
                  (error 'sql-runtime-error :code "42P19"
                         :message "aggregate functions are not allowed in a recursive query's recursive term")))
              (walk-from (stmt-select-from s) in-nullable in-except in-intersect-all in-subq)
              (dolist (it (stmt-select-columns s))
                (walk-expr-rec (select-item-expr it) in-nullable in-except in-intersect-all))
              (walk-expr-rec (stmt-select-where s) in-nullable in-except in-intersect-all)
              (dolist (g (stmt-select-group-by s))
                (walk-expr-rec g in-nullable in-except in-intersect-all))
              (walk-expr-rec (stmt-select-having s) in-nullable in-except in-intersect-all)
              (dolist (oi (stmt-select-order-by s))
                (walk-expr-rec (order-item-expr oi) in-nullable in-except in-intersect-all))
              (dolist (d (stmt-select-distinct-on s))
                (walk-expr-rec d in-nullable in-except in-intersect-all)))
             ((stmt-setop-p s)
              (let ((op (stmt-setop-op s)))
                (cond
                  ((eq op :except-all)
                   (walk-stmt (stmt-setop-left s) in-nullable t in-intersect-all in-subq)
                   (walk-stmt (stmt-setop-right s) in-nullable t in-intersect-all in-subq))
                  ((eq op :intersect-all)
                   (walk-stmt (stmt-setop-left s) in-nullable in-except t in-subq)
                   (walk-stmt (stmt-setop-right s) in-nullable in-except t in-subq))
                  ((eq op :except)
                   (walk-stmt (stmt-setop-left s) in-nullable in-except in-intersect-all in-subq)
                   (walk-stmt (stmt-setop-right s) in-nullable t in-intersect-all in-subq))
                  (t
                   (walk-stmt (stmt-setop-left s) in-nullable in-except in-intersect-all in-subq)
                   (walk-stmt (stmt-setop-right s) in-nullable in-except in-intersect-all in-subq)))))
             ((stmt-with-p s)
              (let ((ctes (stmt-with-ctes s)))
                (if (some #'cte-def-recursive ctes)
                    ;; PG WITH RECURSIVE: all sibling CTE names are in scope
                    ;; simultaneously before any sibling definition is analyzed.
                    (unless (find name ctes :key #'cte-def-name :test #'string-equal)
                      (dolist (c ctes)
                        (walk-stmt (cte-def-query c) in-nullable in-except in-intersect-all in-subq))
                      (walk-stmt (stmt-with-query s) in-nullable in-except in-intersect-all in-subq))
                    ;; Non-recursive WITH: incremental scoping (each CTE sees
                    ;; only earlier siblings; body sees all siblings).
                    (let ((shadowed nil))
                      (dolist (c ctes)
                        (walk-stmt (cte-def-query c) in-nullable in-except in-intersect-all in-subq)
                        (when (string-equal (cte-def-name c) name)
                          (setq shadowed t)
                          (return)))
                      (unless shadowed
                        (walk-stmt (stmt-with-query s) in-nullable in-except in-intersect-all in-subq))))))
             ((stmt-values-p s)
              (dolist (row (stmt-values-rows s))
                (dolist (e row)
                  (walk-expr-rec e in-nullable in-except in-intersect-all)))))))
      (walk-stmt last-arm nil nil nil nil))))

(defun %cte-stmt-refs (stmt targets)
  "Return the list of CTE names in TARGETS referenced by STMT (respecting
inner WITH shadowing and expression subqueries)."
  (let ((found nil))
    (labels
        ((add-name (nm)
           (let ((hit (find nm targets :test #'string-equal)))
             (when (and hit (not (member hit found :test #'string=)))
               (push hit found))))
         (walk-e (e shadowed)
           (cond
             ((null e) nil)
             ((subquery-expr-p e) (walk-s (subquery-expr-query e) shadowed))
             ((exists-expr-p e) (walk-s (exists-expr-query e) shadowed))
             ((in-expr-p e)
              (walk-e (in-expr-arg e) shadowed)
              (dolist (it (in-expr-items e)) (walk-e it shadowed))
              (when (in-expr-query e) (walk-s (in-expr-query e) shadowed)))
             ((quantified-expr-p e)
              (walk-e (quantified-expr-left e) shadowed)
              (when (quantified-expr-query e) (walk-s (quantified-expr-query e) shadowed)))
             (t (dolist (ch (expr-subexprs e)) (walk-e ch shadowed)))))
         (walk-f (ref shadowed)
           (cond
             ((null ref) nil)
             ((table-ref-p ref)
              (let ((schema (asql.sql::table-ref-schema ref))
                    (nm (table-ref-name ref)))
                (when (and (or (null schema) (string= schema ""))
                           (not (member nm shadowed :test #'string-equal)))
                  (add-name nm))))
             ((subquery-ref-p ref) (walk-s (subquery-ref-query ref) shadowed))
             ((join-ref-p ref)
              (walk-f (join-ref-left ref) shadowed)
              (walk-f (join-ref-right ref) shadowed)
              (when (join-ref-on ref) (walk-e (join-ref-on ref) shadowed)))))
         (walk-dml-ctes (ctes shadowed)
           (let ((sh shadowed))
             (if (some #'cte-def-recursive ctes)
                 (progn
                   (dolist (c ctes)
                     (push (cte-def-name c) sh))
                   (dolist (c ctes)
                     (walk-s (cte-def-query c) sh)))
                 (dolist (c ctes)
                   (walk-s (cte-def-query c) sh)
                   (push (cte-def-name c) sh)))
             sh))
         (walk-s (s shadowed)
           (cond
             ((null s) nil)
             ((stmt-select-p s)
              (walk-f (stmt-select-from s) shadowed)
              (dolist (it (stmt-select-columns s)) (walk-e (select-item-expr it) shadowed))
              (walk-e (stmt-select-where s) shadowed)
              (dolist (g (stmt-select-group-by s)) (walk-e g shadowed))
              (walk-e (stmt-select-having s) shadowed)
              (dolist (oi (stmt-select-order-by s)) (walk-e (order-item-expr oi) shadowed))
              (walk-e (stmt-select-limit s) shadowed)
              (walk-e (stmt-select-offset s) shadowed)
              (dolist (d (stmt-select-distinct-on s)) (walk-e d shadowed))
              (dolist (w (stmt-select-windows s))
                (let ((spec (cdr w)))
                  (when spec
                    (dolist (p (asql.sql::window-spec-partition spec))
                      (walk-e p shadowed))
                    (dolist (oi (asql.sql::window-spec-order-by spec))
                      (walk-e (order-item-expr oi) shadowed))
                    (let ((sb (asql.sql::window-spec-start spec))
                          (eb (asql.sql::window-spec-end spec)))
                      (when (and sb (window-bound-expr sb))
                        (walk-e (window-bound-expr sb) shadowed))
                      (when (and eb (window-bound-expr eb))
                        (walk-e (window-bound-expr eb) shadowed)))))))
             ((stmt-setop-p s)
              (walk-s (stmt-setop-left s) shadowed)
              (walk-s (stmt-setop-right s) shadowed)
              (dolist (oi (stmt-setop-order-by s)) (walk-e (order-item-expr oi) shadowed))
              (walk-e (stmt-setop-offset s) shadowed)
              (walk-e (stmt-setop-limit s) shadowed))
             ((stmt-with-p s)
              (let ((sh (walk-dml-ctes (stmt-with-ctes s) shadowed)))
                (walk-s (stmt-with-query s) sh)))
             ((stmt-insert-p s)
              (let ((sh (walk-dml-ctes (stmt-insert-ctes s) shadowed)))
                (dolist (row (stmt-insert-rows s))
                  (dolist (e row) (walk-e e sh)))
                (walk-s (stmt-insert-query s) sh)
                (dolist (st (stmt-insert-upsert-sets s)) (walk-e (cdr st) sh))
                (walk-e (stmt-insert-upsert-where s) sh)
                (dolist (it (stmt-insert-returning s)) (walk-e (select-item-expr it) sh))))
             ((stmt-update-p s)
              (let ((sh (walk-dml-ctes (stmt-update-ctes s) shadowed)))
                (dolist (st (stmt-update-sets s)) (walk-e (cdr st) sh))
                (walk-f (stmt-update-from s) sh)
                (walk-e (stmt-update-where s) sh)
                (dolist (it (stmt-update-returning s)) (walk-e (select-item-expr it) sh))))
             ((stmt-delete-p s)
              (let ((sh (walk-dml-ctes (stmt-delete-ctes s) shadowed)))
                (walk-f (stmt-delete-using s) sh)
                (walk-e (stmt-delete-where s) sh)
                (dolist (it (stmt-delete-returning s)) (walk-e (select-item-expr it) sh))))
             ((stmt-values-p s)
              (dolist (row (stmt-values-rows s))
                (dolist (e row) (walk-e e shadowed)))))))
      (walk-s stmt nil))
    found))

(defun %check-mutual-recursion (ctes)
  "Reject mutual recursion (any dependency cycle of length >= 2) among WITH
items in PostgreSQL mode with SQLSTATE 0A000, and return CTES ordered
topologically (dependencies before dependents, source order on ties) so forward
references inside WITH RECURSIVE resolve cleanly."
  (if (and (postgres-dialect-p)
           (cdr ctes)
           (some #'cte-def-recursive ctes))
      (let* ((names (mapcar #'cte-def-name ctes))
             (by-name (make-hash-table :test 'equal))
             (deps (make-hash-table :test 'equal))
             (state (make-hash-table :test 'equal))
             (ordered nil))
        (dolist (c ctes)
          (let ((nm (cte-def-name c)))
            (setf (gethash nm by-name) c)
            (setf (gethash nm deps)
                  (remove nm (%cte-stmt-refs (cte-def-query c) names)
                          :test #'string-equal))))
        ;; DFS for any cycle of length >= 2 (self-edges already excluded above)
        ;; while building dependency-first topological order.
        (labels ((visit (n)
                   (setf (gethash n state) :active)
                   (dolist (d (gethash n deps))
                     (let ((st (gethash d state)))
                       (cond
                         ((eq st :active)
                          (error 'sql-unsupported-error :code "0A000"
                                 :message "mutual recursion between WITH items is not implemented"))
                         ((null st)
                          (visit d)))))
                   (setf (gethash n state) :done)
                   (push (gethash n by-name) ordered)))
          (dolist (nm names)
            (unless (gethash nm state)
              (visit nm))))
        (nreverse ordered))
      ctes))

(defun exec-dml-with-ctes (stmt db params)
  "Execute a data-modifying CTE body (INSERT / UPDATE / DELETE, with optional
RETURNING) and return (values COLUMN-NAMES ROWS) as vectors suitable for
binding into *CTE-ENV*.  When the DML has no RETURNING clause, executes it for
its side effects and returns empty (values #() nil)."
  (let ((res (cond
               ((stmt-insert-p stmt) (exec-insert db stmt params))
               ((stmt-update-p stmt) (exec-update db stmt params))
               ((stmt-delete-p stmt) (exec-delete db stmt params))
               (t (error 'sql-unsupported-error
                         :message (format nil "unsupported data-modifying CTE statement: ~S"
                                          (type-of stmt)))))))
    (if (exec-result-p res)
        (let ((cols (exec-result-columns res))
              (rows (exec-result-rows res)))
          (values (if (vectorp cols) cols (coerce cols 'vector))
                  (mapcar (lambda (r) (if (vectorp r) r (coerce r 'vector))) rows)))
        (values (vector) nil))))

(defun %cte-contains-dml-p (stmt)
  "True when STMT is a data-modifying statement (INSERT / UPDATE / DELETE) or a
WITH statement whose body or any CTE contains one."
  (cond
    ((null stmt) nil)
    ((or (stmt-insert-p stmt) (stmt-update-p stmt) (stmt-delete-p stmt)) t)
    ((stmt-with-p stmt)
     (or (some (lambda (c) (%cte-contains-dml-p (cte-def-query c)))
               (stmt-with-ctes stmt))
         (%cte-contains-dml-p (stmt-with-query stmt))))
    (t nil)))

(defun %cte-dml-without-returning-p (stmt)
  "True when STMT is a data-modifying statement without a RETURNING clause."
  (or (and (stmt-insert-p stmt) (null (stmt-insert-returning stmt)))
      (and (stmt-update-p stmt) (null (stmt-update-returning stmt)))
      (and (stmt-delete-p stmt) (null (stmt-delete-returning stmt)))))

(defvar *cte-search-seq-meta* nil
  "When executing a WITH statement containing CTE SEARCH clauses, a hash table
mapping formatted search-sequence strings to (MODE . STRUCTURED-KEY) cons cells
so ORDER BY on the sequence column uses exact PG breadth/depth ordering.")

(defun %cte-sc-find-col (cols name)
  "Return the 0-based index of NAME in vector COLS (case-insensitive), or NIL."
  (let ((n (length cols)))
    (dotimes (i n nil)
      (when (string-equal (aref cols i) name)
        (return i)))))

(defun %cte-sc-resolve-cols (base-cols col-names clause-label)
  "Resolve COL-NAMES against BASE-COLS (case-insensitive).
Signals 42601 for unknown columns and 42701 for duplicate column names."
  (let ((seen nil)
        (idxs nil))
    (dolist (nm col-names (nreverse idxs))
      (let ((idx (%cte-sc-find-col base-cols nm)))
        (unless idx
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "~A column \"~A\" not in WITH query column list"
                                  (string-downcase clause-label) nm)))
        (when (member nm seen :test #'string-equal)
          (error 'sql-runtime-error :code "42701"
                 :message (format nil "~A column \"~A\" specified more than once"
                                  (string-downcase clause-label) nm)))
        (push nm seen)
        (push idx idxs)))))

(defun %cte-sc-extract-tuple (row idxs)
  "Extract a list of SQL values from ROW vector at column indices IDXS."
  (mapcar (lambda (i) (aref row i)) idxs))

(defun %cte-sc-format-tuple (vals)
  "Format a list of SQL values as a PG composite literal `(v1,v2,...)'."
  (%pg-json-format-composite-row (list-to-vec vals)))

(defun %cte-sc-format-tuple-array (tuples)
  "Format a list of value-lists as a PG composite array literal `{\"(1,2)\",...}'."
  (%pg-format-array-values
   (mapcar (lambda (tup) (%pg-format-array-elem (%cte-sc-format-tuple tup)))
           tuples)))

(defun %cte-sc-compare-val (a b)
  "Compare two SQL values A and B using PG default ASC order (NULLs last)."
  (cond
    ((and (sql-null-p a) (sql-null-p b)) 0)
    ((sql-null-p a) 1)
    ((sql-null-p b) -1)
    (t (sql-value-compare a b))))

(defun %cte-sc-compare-tuple (ta tb)
  "Lexicographically compare two tuples (lists of SQL values)."
  (do ((a ta (cdr a))
       (b tb (cdr b)))
      ((or (null a) (null b))
       (cond ((and (null a) (null b)) 0)
             ((null a) -1)
             (t 1)))
    (let ((c (%cte-sc-compare-val (car a) (car b))))
      (unless (= c 0)
        (return c)))))

(defun %cte-sc-compare-key (ka kb)
  "Compare two structured search-seq keys (MODE . KEY)."
  (let ((ma (car ka))
        (va (cdr ka))
        (mb (car kb))
        (vb (cdr kb)))
    (cond
      ((and (eq ma :depth) (eq mb :depth))
       (do ((a va (cdr a))
            (b vb (cdr b)))
           ((or (null a) (null b))
            (cond ((and (null a) (null b)) 0)
                  ((null a) -1)
                  (t 1)))
         (let ((c (%cte-sc-compare-tuple (car a) (car b))))
           (unless (= c 0)
             (return c)))))
      ((and (eq ma :breadth) (eq mb :breadth))
       (%cte-sc-compare-tuple va vb))
      (t 0))))

(defun %cte-sc-order-compare (va vb dir nulls coll)
  "Compare VA and VB for ORDER BY, using *CTE-SEARCH-SEQ-META* when both
values are registered search sequence strings."
  (let* ((ht *cte-search-seq-meta*)
         (ka (and ht (stringp va) (gethash va ht)))
         (kb (and ht (stringp vb) (gethash vb ht))))
    (if (and ka kb (eq (car ka) (car kb)))
        (let ((c (%cte-sc-compare-key ka kb)))
          (if (eq dir :desc) (- c) c))
        (order-compare-values va vb dir nulls coll))))

(defun %cte-sc-eval-const (expr db params)
  "Evaluate a constant CYCLE mark expression EXPR with an empty row context."
  (let ((ec (make-ectx :frame (make-rowframe :groups nil) :outers nil
                       :db db :params params)))
    (eval-expr expr ec)))

(defun %cte-sc-expr-kind (expr db params)
  "Classify a constant CYCLE mark AST expression for basic type-match checking."
  (cond
    ((%pg-bool-ast-p expr nil) :bool)
    ((lit-expr-p expr)
     (let ((v (lit-expr-value expr)))
       (cond ((sql-null-p v) :null)
             ((integerp v) :int)
             ((floatp v) :real)
             ((stringp v) :text)
             (t :other))))
    (t
     (let ((v (%cte-sc-eval-const expr db params)))
       (cond ((sql-null-p v) :null)
             ((integerp v) :int)
             ((floatp v) :real)
             ((stringp v) :text)
             (t :other))))))

(defun %cte-sc-prepare (def base-cols db params)
  "Validate SEARCH/CYCLE clauses on DEF against BASE-COLS and return a state
plist describing indices, column names, and evaluated mark defaults, or NIL."
  (let ((sc (cte-def-search-clause def))
        (cc (cte-def-cycle-clause def)))
    (unless (and (postgres-dialect-p) (or sc cc))
      (return-from %cte-sc-prepare nil))
    (let ((s-mode nil) (s-idxs nil) (s-seq-col nil)
          (c-idxs nil) (c-mark-col nil) (c-path-col nil)
          (c-true-val "t") (c-false-val "f")
          (extra-cols nil))
      (when sc
        (setq s-mode (getf sc :mode))
        (setq s-idxs (%cte-sc-resolve-cols base-cols (getf sc :cols) "SEARCH"))
        (setq s-seq-col (getf sc :seq-col))
        (when (%cte-sc-find-col base-cols s-seq-col)
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "search sequence column name \"~A\" already used in WITH query column list"
                                  s-seq-col)))
        (push s-seq-col extra-cols))
      (when cc
        (setq c-idxs (%cte-sc-resolve-cols base-cols (getf cc :cols) "CYCLE"))
        (setq c-mark-col (getf cc :mark-col))
        (setq c-path-col (getf cc :path-col))
        (when (%cte-sc-find-col base-cols c-mark-col)
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "cycle mark column name \"~A\" already used in WITH query column list"
                                  c-mark-col)))
        (when (%cte-sc-find-col base-cols c-path-col)
          (error 'sql-runtime-error :code "42601"
                 :message (format nil "cycle path column name \"~A\" already used in WITH query column list"
                                  c-path-col)))
        (when (string-equal c-mark-col c-path-col)
          (error 'sql-runtime-error :code "42601"
                 :message "cycle mark column name and cycle path column name are the same"))
        (when (and s-seq-col (string-equal s-seq-col c-mark-col))
          (error 'sql-runtime-error :code "42601"
                 :message "search sequence column name and cycle mark column name are the same"))
        (when (and s-seq-col (string-equal s-seq-col c-path-col))
          (error 'sql-runtime-error :code "42601"
                 :message "search sequence column name and cycle path column name are the same"))
        (let ((te (getf cc :true-val))
              (fe (getf cc :false-val)))
          (when (and te fe)
            (let ((tk (%cte-sc-expr-kind te db params))
                  (fk (%cte-sc-expr-kind fe db params)))
              (unless (or (eq tk :null) (eq fk :null) (eq tk fk)
                          (and (member tk '(:int :real)) (member fk '(:int :real))))
                (error 'sql-runtime-error :code "42804"
                       :message "cycle mark value and default value must be of the same data type"))))
          (when te
            (setq c-true-val (if (%pg-bool-ast-p te nil)
                                 (if (sql-truthy-p (%cte-sc-eval-const te db params)) "t" "f")
                                 (%cte-sc-eval-const te db params))))
          (when fe
            (setq c-false-val (if (%pg-bool-ast-p fe nil)
                                  (if (sql-truthy-p (%cte-sc-eval-const fe db params)) "t" "f")
                                  (%cte-sc-eval-const fe db params)))))
        (push c-mark-col extra-cols)
        (push c-path-col extra-cols))
      (list :has-search (not (null sc))
            :s-mode s-mode
            :s-idxs s-idxs
            :s-seq-col s-seq-col
            :has-cycle (not (null cc))
            :c-idxs c-idxs
            :c-mark-col c-mark-col
            :c-path-col c-path-col
            :c-true-val c-true-val
            :c-false-val c-false-val
            :full-cols (list-to-vec (append (vec-to-list base-cols) (nreverse extra-cols)))))))

(defun %cte-sc-augment-row (base-row sc-state parent-meta)
  "Build an augmented row vector and metadata plist for BASE-ROW under SC-STATE.
PARENT-META is NIL for anchor rows, or a plist (:s-key :depth :c-path :c-pkeys)."
  (let ((extra nil)
        (s-key nil)
        (depth 0)
        (c-path nil)
        (c-pkeys nil)
        (is-cyclic nil))
    (when (getf sc-state :has-search)
      (let* ((s-mode (getf sc-state :s-mode))
             (tup (%cte-sc-extract-tuple base-row (getf sc-state :s-idxs)))
             (seq-val nil))
        (if (eq s-mode :depth)
            (progn
              (setq s-key (if parent-meta
                              (append (getf parent-meta :s-key) (list tup))
                              (list tup)))
              (setq seq-val (%cte-sc-format-tuple-array s-key)))
            (progn
              (setq depth (if parent-meta (1+ (getf parent-meta :depth)) 0))
              (setq s-key (cons depth tup))
              (setq seq-val (%cte-sc-format-tuple s-key))))
        (when *cte-search-seq-meta*
          (setf (gethash seq-val *cte-search-seq-meta*) (cons s-mode s-key)))
        (push seq-val extra)))
    (when (getf sc-state :has-cycle)
      (let* ((tup (%cte-sc-extract-tuple base-row (getf sc-state :c-idxs)))
             (tkey (mapcar #'sql-value-key tup)))
        (when parent-meta
          (setq is-cyclic (not (null (member tkey (getf parent-meta :c-pkeys) :test #'equal)))))
        (setq c-path (if parent-meta
                         (append (getf parent-meta :c-path) (list tup))
                         (list tup)))
        (setq c-pkeys (if parent-meta
                          (cons tkey (getf parent-meta :c-pkeys))
                          (list tkey)))
        (let ((mark-val (if is-cyclic
                            (getf sc-state :c-true-val)
                            (getf sc-state :c-false-val)))
              (path-val (%cte-sc-format-tuple-array c-path)))
          (push mark-val extra)
          (push path-val extra))))
    (values (list-to-vec (append (vec-to-list base-row) (nreverse extra)))
            (list :s-key s-key :depth depth :c-path c-path :c-pkeys c-pkeys :is-cyclic is-cyclic))))

(defun exec-cte-def (def db params env &optional row-limit)
  "Evaluate one CTE definition DEF.  A CTE of a WITH RECURSIVE clause whose
body is an anchor UNION [ALL] recursive-term chain is evaluated as a fixpoint:
the anchor arms run once into the working and result tables, then the recursive
arm is re-evaluated against the current working table until it yields no rows
(or ROW-LIMIT rows have been accumulated when supplied by a safe pass-through
outer LIMIT).
Returns (values COLUMN-NAMES ROWS)."
  (let* ((body (cte-def-query def))
         (name (cte-def-name def))
         (split (and (cte-def-recursive def) (flatten-union-arms body)))
         (arms (first split))
         (ops (second split))
         (last-arm (and arms (car (last arms)))))
    (cond
      ;; PG 42P19: recursive CTE body that references itself and contains DML
      ((and (postgres-dialect-p)
            (cte-def-recursive def)
            (%cte-contains-dml-p body)
            (member name (%cte-stmt-refs body (list name)) :test #'string-equal))
       (error 'sql-runtime-error :code "42P19"
              :message (format nil "recursive query \"~A\" must not contain data-modifying statements"
                               name)))
      ;; data-modifying CTE body (INSERT/UPDATE/DELETE [RETURNING])
      ((or (stmt-insert-p body) (stmt-update-p body) (stmt-delete-p body))
       (let ((*cte-env* env)) (exec-dml-with-ctes body db params)))
      ;; no compound body, or the final arm never reads the CTE name: evaluate
      ;; the whole body as a plain query with the CTE name unbound, so a
      ;; self-reference falls through to a base table of that name or errors
      ;; ("no such table"), exactly like a non-recursive WITH.
      ((null split)
       (when (and (postgres-dialect-p)
                  (cte-def-recursive def)
                  (member name (%cte-stmt-refs body (list name)) :test #'string-equal))
         (error 'sql-runtime-error :code "42P19"
                :message (format nil "recursive query \"~A\" does not have the form non-recursive-term UNION [ALL] recursive-term"
                                 name)))
       (let ((*cte-env* env)) (exec-select body db params nil)))
      ((not (if (postgres-dialect-p)
                (member name (%cte-stmt-refs last-arm (list name)) :test #'string-equal)
                (stmt-references-name-p last-arm name)))
       (when (and (postgres-dialect-p)
                  (stmt-setop-p body)
                  (member name (%cte-stmt-refs body (list name)) :test #'string-equal))
         (when (stmt-setop-order-by body)
           (error 'sql-unsupported-error :code "0A000"
                  :message "ORDER BY in a recursive query is not implemented"))
         (when (stmt-setop-offset body)
           (error 'sql-unsupported-error :code "0A000"
                  :message "OFFSET in a recursive query is not implemented"))
         (when (stmt-setop-limit body)
           (error 'sql-unsupported-error :code "0A000"
                  :message "LIMIT in a recursive query is not implemented")))
       (dolist (a (butlast arms))
         (when (if (postgres-dialect-p)
                   (member name (%cte-stmt-refs a (list name)) :test #'string-equal)
                   (stmt-references-name-p a name))
           (error 'sql-runtime-error :code "42P19"
                  :message (format nil "circular reference: ~A" name))))
       (let ((*cte-env* env)) (exec-select body db params nil)))
      (t
       (when (postgres-dialect-p)
         (when (and (or (cte-def-search-clause def) (cte-def-cycle-clause def))
                    (stmt-setop-p body)
                    (not (stmt-select-p (stmt-setop-left body))))
           (error 'sql-unsupported-error :code "0A000"
                  :message "with a SEARCH or CYCLE clause, the left side of the UNION must be a SELECT"))
         (when (or (cte-def-search-clause def) (cte-def-cycle-clause def))
           (cond
             ((and (stmt-with-p last-arm) (stmt-select-p (stmt-with-query last-arm)))
              (when (some (lambda (inner-cte)
                            (member name (%cte-stmt-refs (cte-def-query inner-cte) (list name))
                                    :test #'string-equal))
                          (stmt-with-ctes last-arm))
                (error 'sql-unsupported-error :code "0A000"
                       :message (format nil "with a SEARCH or CYCLE clause, the recursive reference to WITH query \"~A\" must be at the top level of its right-hand SELECT"
                                        name))))
             ((not (stmt-select-p last-arm))
              (error 'sql-runtime-error :code "42601"
                     :message "with a SEARCH or CYCLE clause, the right side of the UNION must be a SELECT"))))
         (%validate-recursive-cte-term body last-arm name)
         ;; PG 0A000: recursive UNION DISTINCT on varbit/bit (unhashable in PG recursive union).
         (when (member :union ops)
           (labels ((bit-type-p (ty)
                      (and (stringp ty)
                           (let ((u (string-upcase (pg-trim-ws ty))))
                             (or (search "VARBIT" u)
                                 (string= u "BIT")
                                 (and (>= (length u) 4) (string= (subseq u 0 4) "BIT("))
                                 (and (>= (length u) 11) (string= (subseq u 0 11) "BIT VARYING"))))))
                    (expr-bit-p (e)
                      (let ((found nil))
                        (when e
                          (walk-expr (lambda (x)
                                       (when (and (not found)
                                                  (asql.sql::cast-expr-p x)
                                                  (bit-type-p (asql.sql::cast-expr-type x)))
                                         (setq found t)))
                                     e))
                        found))
                    (arm-has-bit-p (arm)
                      (cond
                        ((stmt-values-p arm)
                         (some (lambda (row) (some #'expr-bit-p row)) (stmt-values-rows arm)))
                        ((stmt-select-p arm)
                         (some (lambda (it)
                                 (and (select-item-p it)
                                      (expr-bit-p (select-item-expr it))))
                               (stmt-select-columns arm)))
                        (t nil))))
             (when (some #'arm-has-bit-p (butlast arms))
               (error 'sql-unsupported-error :code "0A000"
                      :message "could not implement recursive UNION"))))
         (dolist (a (butlast arms))
           (when (member name (%cte-stmt-refs a (list name)) :test #'string-equal)
             (error 'sql-runtime-error :code "42P19"
                    :message (format nil "circular reference: ~A" name)))))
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
                     (setq anchor (%setop-combine-bag (nth (1- idx) ops) anchor rs))))))
           (incf idx))
         ;; the CTE's declared column names (if any) are what a self-reference
         ;; sees: install them before the recursive term ever runs
         (setq cols (cte-declared-columns def cols))
         ;; ---- SEARCH / CYCLE path (PG only, untouched fast path otherwise) --
         (let ((sc-state (%cte-sc-prepare def cols db params)))
           (when sc-state
             (let* ((base-ncols (length cols))
                    (full-cols (getf sc-state :full-cols))
                    (rec-op (car (last ops)))
                    (working nil) ;; list of (aug-row . meta-plist)
                    (result-head nil)
                    (result-tail nil)
                    (result-len 0)
                    (seen (make-hash-table :test 'equal))
                    (iter 0))
               (labels ((append-row (r)
                          (let ((cell (list r)))
                            (if result-tail
                                (setf (cdr result-tail) cell
                                      result-tail cell)
                                (setf result-head cell
                                      result-tail cell))
                            (incf result-len))))
                 (dolist (ar anchor)
                   (multiple-value-bind (aug-r meta)
                       (%cte-sc-augment-row ar sc-state nil)
                     (if (eq rec-op :union)
                         (let ((k (row-value-key aug-r)))
                           (unless (nth-value 1 (gethash k seen))
                             (setf (gethash k seen) t)
                             (append-row aug-r)
                             (unless (getf meta :is-cyclic)
                               (push (cons aug-r meta) working))))
                         (progn
                           (append-row aug-r)
                           (unless (getf meta :is-cyclic)
                             (push (cons aug-r meta) working))))))
                 (setq working (nreverse working))
                 (do ()
                     ((or (null working)
                          (and row-limit (>= result-len row-limit)))
                      (return-from exec-cte-def
                        (values full-cols (if row-limit
                                              (subseq result-head 0 (min result-len row-limit))
                                              result-head))))
                   (incf iter)
                   (when (> iter *recursive-cte-max-iterations*)
                     (error 'sql-runtime-error :code "54001"
                            :message (format nil "recursive query ~A exceeded the maximum of ~D iterations"
                                             name *recursive-cte-max-iterations*)))
                   (let ((next-working nil))
                     (dolist (entry working)
                       (when (and row-limit (>= result-len row-limit))
                         (return))
                       (let* ((p-row (car entry))
                              (p-meta (cdr entry))
                              (*cte-env* (acons name (cons (vec-copy full-cols)
                                                           (list (vec-copy p-row)))
                                                env)))
                         (multiple-value-bind (rcols rrows)
                             (exec-select last-arm db params nil)
                           ;; In PG, SELECT * inside a recursive CTE arm expands
                           ;; only to the base columns (not the SEARCH/CYCLE cols).
                           (when (and (= (length rcols) (length full-cols))
                                      (> (length full-cols) base-ncols)
                                      (let ((match t))
                                        (do ((i base-ncols (1+ i)))
                                            ((>= i (length full-cols)) match)
                                          (unless (string-equal (aref rcols i) (aref full-cols i))
                                            (setq match nil)
                                            (return nil)))))
                             (setq rcols (subseq rcols 0 base-ncols))
                             (setq rrows (mapcar (lambda (r) (subseq r 0 base-ncols)) rrows)))
                           (unless (= (length rcols) base-ncols)
                             (error 'sql-runtime-error :code "42601"
                                    :message "SELECTs to the left and right of UNION do not have the same number of result columns"))
                           (dolist (rr rrows)
                             (when (and row-limit (>= result-len row-limit))
                               (return))
                             (multiple-value-bind (aug-r meta)
                                 (%cte-sc-augment-row rr sc-state p-meta)
                               (let ((keep (if (eq rec-op :union)
                                               (let ((k (row-value-key aug-r)))
                                                 (unless (nth-value 1 (gethash k seen))
                                                   (setf (gethash k seen) t)
                                                   t))
                                               t)))
                                 (when keep
                                   (when (and (null row-limit)
                                              (>= result-len *recursive-cte-max-rows*))
                                     (error 'sql-runtime-error :code "54001"
                                            :message (format nil "recursive query ~A produced more than ~D rows"
                                                             name *recursive-cte-max-rows*)))
                                   (append-row aug-r)
                                   (unless (getf meta :is-cyclic)
                                     (push (cons aug-r meta) next-working)))))))))
                     (setq working (nreverse next-working))))))))
         ;; ---- fixpoint loop ------------------------------------------------
         (let* ((rec-op (car (last ops)))
                (working (copy-list anchor))
                (result-head nil)
                (result-tail nil)
                (result-len 0)
                (seen (make-hash-table :test 'equal))
                (iter 0))
           (labels ((append-rows (rows)
                      (dolist (r rows)
                        (let ((cell (list r)))
                          (if result-tail
                              (setf (cdr result-tail) cell
                                    result-tail cell)
                              (setf result-head cell
                                    result-tail cell))
                          (incf result-len)))))
             (if (eq rec-op :union)
                 (let ((dedup nil))
                   (dolist (r anchor)
                     (let ((k (row-value-key r)))
                       (unless (nth-value 1 (gethash k seen))
                         (setf (gethash k seen) t)
                         (push r dedup))))
                   (setq dedup (nreverse dedup)
                         working (copy-list dedup))
                   (append-rows dedup))
                 (append-rows anchor))
             (do ()
                 ((or (null working)
                      (and row-limit (>= result-len row-limit)))
                  (values cols (if row-limit
                                   (subseq result-head 0 (min result-len row-limit))
                                   result-head)))
               (incf iter)
               (when (> iter *recursive-cte-max-iterations*)
                 (error 'sql-runtime-error :code "54001"
                        :message (format nil "recursive query ~A exceeded the maximum of ~D iterations"
                                         name *recursive-cte-max-iterations*)))
               (let ((newrows nil)
                     (rem (and row-limit (max 0 (- row-limit result-len)))))
                 ;; the CTE name is bound to the CURRENT working table before the
                 ;; recursive arm runs: it shadows any base table of the same name
                 ;; (and disables the index / fused pushdowns gated on CTE-LOOKUP)
                 (let ((*cte-env* (acons name (cons (vec-copy cols)
                                                    (mapcar #'vec-copy working))
                                         env)))
                   (multiple-value-bind (rcols rrows)
                       (let ((sub-lim (and rem (stmt-with-p last-arm)
                                           (%cte-nested-with-limit last-arm rem db params nil))))
                         (if sub-lim
                             (exec-with last-arm db params nil sub-lim)
                             (exec-select last-arm db params nil)))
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
                 (when (and (null row-limit)
                            (> (+ result-len (length newrows)) *recursive-cte-max-rows*))
                   (error 'sql-runtime-error :code "54001"
                          :message (format nil "recursive query ~A produced more than ~D rows"
                                           name *recursive-cte-max-rows*)))
                 (append-rows newrows)
                 (setq working newrows))))))))))

(defun exec-with (stmt db params outer-ectx &optional row-limit-override)
  "Execute a WITH query: materialise each CTE in order (so a later CTE sees the
earlier ones), then run the main query with all of them in scope.  Nothing is
written to the catalog.  Returns (values COLUMN-NAMES ROWS)."
  (let* ((env *cte-env*)
         (ctes (stmt-with-ctes stmt))
         (query (stmt-with-query stmt))
         (tail-ctes ctes)
         (*cte-search-seq-meta*
           (if (some (lambda (c) (cte-def-search-clause c)) ctes)
               (or *cte-search-seq-meta* (make-hash-table :test 'equal))
               *cte-search-seq-meta*)))
    (setq tail-ctes (%check-mutual-recursion ctes))
    (when (postgres-dialect-p)
      (loop for rem on tail-ctes do
        (let* ((c (car rem))
               (rest (cdr rem))
               (cname (cte-def-name c)))
          (when (%cte-dml-without-returning-p (cte-def-query c))
            (let ((referenced nil)
                  (shadowed nil))
              (dolist (other rest)
                (when (%cte-stmt-refs (cte-def-query other) (list cname))
                  (setq referenced t)
                  (return))
                (when (string-equal (cte-def-name other) cname)
                  (setq shadowed t)
                  (return)))
              (when (and (not referenced)
                         (not shadowed)
                         (%cte-stmt-refs query (list cname)))
                (setq referenced t))
              (when referenced
                (error 'sql-unsupported-error :code "0A000"
                       :message (format nil "WITH query \"~A\" does not have a RETURNING clause"
                                        cname))))))))
    (loop while tail-ctes do
      (let* ((c (car tail-ctes))
             (rest (cdr tail-ctes))
             (cname (cte-def-name c))
             (lim (and (cte-def-recursive c)
                       (not (some (lambda (other) (stmt-references-name-p (cte-def-query other) cname))
                                  rest))
                       (or (and (null rest) row-limit-override
                                (%cte-safe-pass-through-p query cname)
                                (let ((own (%cte-outer-row-limit query cname db params outer-ectx)))
                                  (if own (min row-limit-override own) row-limit-override)))
                           (%cte-outer-row-limit query cname db params outer-ectx)))))
        (let ((*cte-env* env))
          (multiple-value-bind (cols rows) (exec-cte-def c db params env lim)
            (let ((names (cte-def-columns c)))
              (when (and names
                         (not (and (postgres-dialect-p)
                                   (or (cte-def-search-clause c)
                                       (cte-def-cycle-clause c)))))
                (let ((nv (list-to-vec names)))
                  (unless (= (length nv) (length cols))
                    (error 'sql-runtime-error
                           :code (if (postgres-dialect-p) "42P10" "42601")
                           :message (if (postgres-dialect-p)
                                        (format nil "WITH query \"~A\" has ~D columns available but ~D columns specified"
                                                cname (length cols) (length nv))
                                        (format nil "table ~A has ~D values for ~D columns"
                                                cname (length cols)
                                                (length nv)))))
                  (setq cols nv))))
            (setq env (acons cname
                             (cons (vec-copy cols) (mapcar #'vec-copy rows))
                             env))))
        (setq tail-ctes rest)))
    (let ((*cte-env* env))
      (exec-select query db params outer-ectx))))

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
                   (let ((rs (%select-build-from n db params outers)))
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

(defun %count-unqualified-col-in-leaf-groups (col leaf-groups)
  "Count how many ambiguous column targets COL matches within LEAF-GROUPS.
A JOIN ... USING merged column ($using) resolves COL to a single target (1)
inside that leaf even though the underlying left/right groups also hold COL."
  (dolist (g leaf-groups)
    (when (and (using-group-p g)
               (find col (cdr g) :test #'string=))
      (return-from %count-unqualified-col-in-leaf-groups 1)))
  (let ((cnt 0))
    (dolist (g leaf-groups cnt)
      (when (find col (cdr g) :test #'string=)
        (incf cnt)))))

(defun %check-pg-ambiguous-cross-preds (preds raw-leaves)
  "In PG mode, raise 42702 immediately when any WHERE conjunct references an
unqualified column present in more than one joined leaf (even on empty tables)."
  (dolist (p preds)
    (walk-expr
     (lambda (e)
       (when (and (col-expr-p e) (null (col-expr-table e)))
         (let ((col (col-expr-name e))
               (total 0))
           (dolist (rs raw-leaves)
             (incf total (%count-unqualified-col-in-leaf-groups col (rsource-groups rs))))
           (when (> total 1)
             (error 'sql-runtime-error :code "42702"
                    :message (format nil "column reference \"~A\" is ambiguous" col))))))
     p)))

(defun %expr-volatile-p (expr)
  (let ((vol nil))
    (walk-expr
     (lambda (e)
       (when (and (func-expr-p e)
                  (member (string-downcase (func-expr-name e))
                          '("random" "randomblob") :test #'string=))
         (setq vol t)))
     expr)
    vol))

(defun %build-cross-with-preds (ref preds db params outers)
  "Flatten :CROSS joins, apply single-table WHERE filters to every leaf first,
then greedily order joins: start with the smallest filtered leaf and repeatedly
join the smallest remaining leaf connected by a WHERE predicate (using
HASH-JOIN-ROWS for equi-join predicates).  Prevents Cartesian blowup on
multi-way joins like SQLite's 17-table select5.test queries."
  (let* ((leaf-refs (%flatten-cross-leaves ref))
         (raw-leaves (mapcar (lambda (lr) (%select-build-from lr db params outers))
                             leaf-refs))
         (all-groups nil)
         (leaf-ranges nil)
         (gi-off 0))
    (dolist (rs raw-leaves)
      (let* ((gs (rsource-groups rs))
             (ng (length gs)))
        (setq all-groups (append all-groups gs))
        (push (cons gi-off (+ gi-off ng)) leaf-ranges)
        (incf gi-off ng)))
    (setq leaf-ranges (nreverse leaf-ranges))
    (when (postgres-dialect-p)
      (%check-pg-ambiguous-cross-preds preds raw-leaves))
    (let ((pred-all-gis (mapcar (lambda (p)
                                  (cons p (%collect-expr-group-indices p all-groups)))
                                preds))
          (leaves nil)
          (empty-p nil))
      ;; 1. Filter each leaf independently using only conjuncts that resolve
      ;; unambiguously within that leaf across ALL joined leaves.
      (do ((lrs raw-leaves (cdr lrs))
           (rngs leaf-ranges (cdr rngs)))
          ((null lrs))
        (let* ((rs (car lrs))
               (start-gi (caar rngs))
               (end-gi (cdar rngs))
               (local-preds nil))
          (dolist (entry pred-all-gis)
            (let ((p (car entry))
                  (gi (cdr entry)))
              (when (and (listp gi)
                         (if (null gi)
                             (not (%expr-volatile-p p))
                             (every (lambda (k) (and (>= k start-gi) (< k end-gi))) gi)))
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
        (let ((empty-groups nil))
          (dolist (lf leaves)
            (setq empty-groups (append empty-groups (rsource-groups lf))))
          (return-from %build-cross-with-preds
            (make-rsource :groups empty-groups :rows nil))))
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
                  (dolist (entry pred-all-gis)
                    (let ((p (car entry)))
                      (when (listp (cdr entry))
                        (let ((gi (%collect-expr-group-indices p combined)))
                          (when (and (listp gi)
                                     (some (lambda (k) (< k nl)) gi)
                                     (some (lambda (k) (>= k nl)) gi))
                            (push p cpreds))))))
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
          (%restore-cross-leaf-order acc leaves (nreverse joined-leaves)))))))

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
                 (not (and (or (null schema) (string= schema ""))
                           (cte-lookup name))))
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

(defun %expr-uses-tableoid-p (expr)
  "True when EXPR references PostgreSQL system column tableoid."
  (cond
    ((null expr) nil)
    ((col-expr-p expr)
     (string-equal (col-expr-name expr) "tableoid"))
    ((subquery-expr-p expr)
     (%stmt-uses-tableoid-p (subquery-expr-query expr)))
    ((exists-expr-p expr)
     (%stmt-uses-tableoid-p (exists-expr-query expr)))
    ((and (in-expr-p expr) (in-expr-query expr))
     (or (%expr-uses-tableoid-p (in-expr-arg expr))
         (%stmt-uses-tableoid-p (in-expr-query expr))))
    ((and (quantified-expr-p expr) (quantified-expr-query expr))
     (or (%expr-uses-tableoid-p (quantified-expr-left expr))
         (%stmt-uses-tableoid-p (quantified-expr-query expr))))
    (t (some #'%expr-uses-tableoid-p (expr-subexprs expr)))))

(defun %from-uses-tableoid-p (ref)
  "True when any JOIN ON expression in FROM item REF references tableoid."
  (cond
    ((null ref) nil)
    ((join-ref-p ref)
     (or (%from-uses-tableoid-p (join-ref-left ref))
         (%from-uses-tableoid-p (join-ref-right ref))
         (and (join-ref-on ref) (%expr-uses-tableoid-p (join-ref-on ref)))))
    (t nil)))

(defun %stmt-uses-tableoid-p (stmt)
  "True when query STMT references PostgreSQL system column tableoid."
  (cond
    ((null stmt) nil)
    ((stmt-select-p stmt)
     (or (some (lambda (it) (%expr-uses-tableoid-p (select-item-expr it)))
               (stmt-select-columns stmt))
         (%from-uses-tableoid-p (stmt-select-from stmt))
         (and (stmt-select-where stmt)
              (%expr-uses-tableoid-p (stmt-select-where stmt)))
         (some #'%expr-uses-tableoid-p (stmt-select-group-by stmt))
         (and (stmt-select-having stmt)
              (%expr-uses-tableoid-p (stmt-select-having stmt)))
         (some (lambda (oi) (%expr-uses-tableoid-p (order-item-expr oi)))
               (stmt-select-order-by stmt))
         (and (stmt-select-limit stmt)
              (%expr-uses-tableoid-p (stmt-select-limit stmt)))
         (and (stmt-select-offset stmt)
              (%expr-uses-tableoid-p (stmt-select-offset stmt)))))
    ((stmt-setop-p stmt)
     (or (%stmt-uses-tableoid-p (stmt-setop-left stmt))
         (%stmt-uses-tableoid-p (stmt-setop-right stmt))))
    ((stmt-with-p stmt)
     (or (some (lambda (c) (%stmt-uses-tableoid-p (cte-def-query c)))
               (stmt-with-ctes stmt))
         (%stmt-uses-tableoid-p (stmt-with-query stmt))))
    (t nil)))

(defun %select-inherits-catalog-nonempty-p (db)
  "O(1) lock-free check for whether DB has any registered INHERITS edges."
  (or (and (boundp '*db-inherits*)
           (let ((ht (gethash db (symbol-value '*db-inherits*))))
             (and ht (> (hash-table-count ht) 0))))
      (and (boundp '*db-temp-inherits*)
           (let ((ht (gethash db (symbol-value '*db-temp-inherits*))))
             (and ht (> (hash-table-count ht) 0))))))

(defun %select-table-ref-inherits-info (db ref)
  "When REF is a non-ONLY PG base table with INHERITS descendants, return
(values PARENT-TBL PARENT-LC DESCENDANTS). Otherwise return NIL."
  (when (and (postgres-dialect-p)
             (%select-inherits-catalog-nonempty-p db)
             (fboundp 'collect-inherits-descendants)
             (table-ref-p ref)
             (not (and (fboundp 'asql.sql::table-ref-only-p)
                       (funcall 'asql.sql::table-ref-only-p ref))))
    (let* ((name (table-ref-name ref))
           (schema (asql.sql::table-ref-schema ref))
           (s (and schema (string-downcase schema))))
      (unless (and (pg-real-schema-name-p schema) (cte-lookup name))
        (multiple-value-bind (kind obj) (relation-resolve db schema name)
          (when (eq kind :table)
            (let* ((allow-temp (or (null s) (string= s "temp") (string= s "pg_temp")))
                   (parent-temp-p (and allow-temp
                                       (not (null (gethash name (db-temp-tables db))))))
                   (rel-name (if (and s (not allow-temp)
                                      (not (member s '("main" "public") :test #'string=)))
                                 (concatenate 'string s "." name)
                                 name))
                   (descs (funcall 'collect-inherits-descendants db rel-name :temp parent-temp-p)))
              (when descs
                (values obj (string-downcase rel-name) descs)))))))))

(defun %inherits-from-has-descendants-p (db ref)
  "True when FROM subtree REF contains any non-ONLY base table with INHERITS descendants."
  (when (and (postgres-dialect-p)
             (%select-inherits-catalog-nonempty-p db)
             (fboundp 'collect-inherits-descendants))
    (cond
      ((null ref) nil)
      ((table-ref-p ref)
       (not (null (%select-table-ref-inherits-info db ref))))
      ((join-ref-p ref)
       (or (%inherits-from-has-descendants-p db (join-ref-left ref))
           (%inherits-from-has-descendants-p db (join-ref-right ref))))
      (t nil))))

(defun %select-maybe-union-inherits (ref rs db)
  "When REF is a non-ONLY PG base table with INHERITS descendants, append all
descendants' rows aligned to the parent's column names (and populate per-row
tableoid when *IMPLICIT-TABLEOID-ACTIVE* is true)."
  (multiple-value-bind (parent-tbl parent-lc descs)
      (%select-table-ref-inherits-info db ref)
    (if (null descs)
        rs
        (let* ((g (first (rsource-groups rs)))
               (alias (car g))
               (pcols (cdr g))
               (orig-pcols (or (and *implicit-rowid-orig-cols*
                                    (gethash pcols *implicit-rowid-orig-cols*))
                               pcols))
               (plen (length pcols))
               (need-tableoid (and *implicit-tableoid-active*
                                   *implicit-rowid-orig-cols*
                                   (null (position "tableoid" pcols :test #'string-equal))))
               (out-cols (if need-tableoid
                             (let ((v (make-array (1+ plen))))
                               (replace v pcols)
                               (setf (aref v plen) "tableoid")
                               (setf (gethash v *implicit-rowid-orig-cols*) orig-pcols)
                               v)
                             pcols))
               (parent-oid (when need-tableoid (pg-class-oid "r" parent-lc)))
               (acc nil))
          ;; Parent rows first (preserving parent scan order).
          (dolist (prow (rsource-rows rs))
            (if need-tableoid
                (let ((nv (make-array (1+ plen))))
                  (replace nv prow)
                  (setf (aref nv plen) parent-oid)
                  (push nv acc))
                (push prow acc)))
          ;; Descendant rows aligned by parent column names.
          (dolist (spec descs)
            (let* ((dname-lc (string-downcase (car spec)))
                   (dtemp-p (not (null (cdr spec))))
                   (desc-tbl (if dtemp-p
                                 (gethash dname-lc (db-temp-tables db))
                                 (find-table db dname-lc))))
              (when desc-tbl
                (let* ((dcols (table-col-name-vec desc-tbl))
                       (didx-vec (make-array plen))
                       (same-layout t)
                       (desc-oid (when need-tableoid (pg-class-oid "r" dname-lc))))
                  (dotimes (i plen)
                    (let ((di (position (aref pcols i) dcols :test #'string=)))
                      (setf (aref didx-vec i) di)
                      (unless (eql di i)
                        (setq same-layout nil))))
                  (let ((exact-reuse (and same-layout
                                          (not need-tableoid)
                                          (= (length dcols) plen))))
                    (dolist (drow (asql-table-rows desc-tbl))
                      (if exact-reuse
                          (push drow acc)
                          (let ((nv (make-array (if need-tableoid (1+ plen) plen))))
                            (dotimes (i plen)
                              (let ((di (aref didx-vec i)))
                                (setf (aref nv i)
                                      (if (and di (< di (length drow)))
                                          (aref drow di)
                                          +sql-null+))))
                            (when need-tableoid
                              (setf (aref nv plen) desc-oid))
                            (push nv acc)))))))))
          (make-rsource :groups (list (cons alias out-cols))
                        :rows (nreverse acc))))))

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
                              (< (%cte-sc-order-compare va vb d0 n0 co0) 0)))))))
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
                                         (%cte-sc-order-compare a0 b0 d0 n0 co0))))
                          (if (/= cmp0 0)
                              (< cmp0 0)
                              (let ((a1 (aref xa c1))
                                    (b1 (aref xb c1)))
                                (if (and (integerp a1) (integerp b1))
                                    (if (eq d1 :desc) (> a1 b1) (< a1 b1))
                                    (< (%cte-sc-order-compare a1 b1 d1 n1 co1) 0)))))))))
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
                                         (%cte-sc-order-compare a0 b0 d0 n0 co0))))
                          (if (/= cmp0 0)
                              (< cmp0 0)
                              (let* ((a1 (aref xa c1))
                                     (b1 (aref xb c1))
                                     (cmp1 (if (and (integerp a1) (integerp b1))
                                               (cond ((< a1 b1) (if (eq d1 :desc) 1 -1))
                                                     ((> a1 b1) (if (eq d1 :desc) -1 1))
                                                     (t 0))
                                               (%cte-sc-order-compare a1 b1 d1 n1 co1))))
                                (if (/= cmp1 0)
                                    (< cmp1 0)
                                    (let ((a2 (aref xa c2))
                                          (b2 (aref xb c2)))
                                      (if (and (integerp a2) (integerp b2))
                                          (if (eq d2 :desc) (> a2 b2) (< a2 b2))
                                          (< (%cte-sc-order-compare a2 b2 d2 n2 co2) 0)))))))))))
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
                                          (%cte-sc-order-compare va vb dj
                                                                 (aref knulls j)
                                                                 (aref kcolls j)))))
                            (when (/= cmp 0)
                              (return (< cmp 0))))))))))))

(defun %fast-pg-dec2-parts (x)
  "Fast exact decimal parts (values mantissa scale) for finite double-float X
whose value is exactly m/100 for integer |m| <= 9e13; NIL otherwise."
  (when (and (floatp x) (= x x) (= (- x x) 0.0d0)
             (<= (abs x) 90071992547409.0d0))
    (if (zerop x)
        (values 0 0)
        (let* ((m (round (* x 100.0d0))))
          (when (= x (/ (float m 1.0d0) 100.0d0))
            (values m 2))))))

(defun %pg-number-decimal-parts-inline (x)
  "Fast decimal-parts extraction avoiding format/cache on 2-decimal money floats."
  (if (integerp x)
      (values x 0)
      (multiple-value-bind (m s) (%fast-pg-dec2-parts x)
        (if m
            (values m s)
            (%pg-number-decimal-parts-fast x)))))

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
      ((and (eq kind :count) (null pfn) (consp vspec) (eq (first vspec) :col))
       (let ((ci (third vspec)))
         (if (eq (second vspec) :right)
             (lambda (st lr rr)
               (declare (ignore lr))
               (unless (eq (aref rr ci) :sql-null)
                 (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st)))))
             (lambda (st lr rr)
               (declare (ignore rr))
               (unless (eq (aref lr ci) :sql-null)
                 (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))))))
      ((and (or (eq kind :sum) (eq kind :avg) (eq kind :total))
            (null pfn) (consp vspec) (eq (first vspec) :col))
       (let ((ci (third vspec)))
         (if (eq (second vspec) :right)
             (lambda (st lr rr)
               (declare (ignore lr))
               (%fgbc-update-slot st kind (aref rr ci) pg-p coll))
             (lambda (st lr rr)
               (declare (ignore rr))
               (%fgbc-update-slot st kind (aref lr ci) pg-p coll)))))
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
                              (< (%cte-sc-order-compare va vb d0 n0 co0) 0)))))))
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

;;;; ---------------------------------------------------------------------------
;;;; Fused N-table pure-INNER equi-join + leaf WHERE + GROUP BY +
;;;; streaming aggregates (incl. COUNT(DISTINCT col)) + HAVING + ORDER BY (S63)
;;;; ---------------------------------------------------------------------------

(defstruct fmjg-agg-plan
  kind        ; :count-star :count :count-distinct :sum :avg :total :min :max
  leaf        ; leaf table index (or NIL for :count-star)
  ci          ; column index within leaf (or NIL for :count-star)
  filter-leaf ; leaf index for FILTER pred (or NIL)
  filter-fn   ; compiled 1-leaf pred fn (or NIL)
  coll        ; collation name for MIN/MAX or COUNT(DISTINCT)
  bin-p)      ; T when coll is BINARY

(defstruct fmjg-dslot
  (cnt 0)
  (seen nil)
  (ht nil))

(defstruct fmjg-group
  reps        ; vector of length L holding representative leaf row per leaf (for GROUP BY cols)
  slots)      ; vector of length nagg holding fgbc-slot or fmjg-dslot

(defun %fmjg-resolve-col (expr leaf-aliases leaf-cvecs)
  "Resolve COL-EXPR EXPR unambiguously against LEAF-ALIASES / LEAF-CVECS.
Returns (values LEAF-IDX COL-IDX) or (values NIL NIL)."
  (unless (col-expr-p expr)
    (return-from %fmjg-resolve-col (values nil nil)))
  (let ((tbl (col-expr-table expr))
        (name (col-expr-name expr))
        (n (length leaf-aliases))
        (found-li nil)
        (found-ci nil)
        (cnt 0))
    (do ((li 0 (1+ li)))
        ((>= li n) (if (= cnt 1) (values found-li found-ci) (values nil nil)))
      (let ((al (aref leaf-aliases li)))
        (when (or (null tbl) (string= tbl al))
          (let* ((cv (aref leaf-cvecs li))
                 (nc (length cv)))
            (do ((ci 0 (1+ ci)))
                ((>= ci nc))
              (when (string= (aref cv ci) name)
                (setq found-li li found-ci ci)
                (incf cnt)
                (return)))))))))

(defun %fmjg-collect-join-tree (from)
  "Flatten a pure :INNER join tree (no USING/NATURAL) into
(values LEAF-REFS EDGE-ONS) where each EDGE-ONS element is
(ON-EXPR VIS-START VIS-END) giving the contiguous 0-based leaf index range
visible to that ON clause, or (values NIL NIL)."
  (let ((leaves nil)
        (ons nil)
        (count 0)
        (ok t))
    (labels ((walk (n)
               (when ok
                 (cond
                   ((table-ref-p n)
                    (push n leaves)
                    (incf count))
                   ((and (join-ref-p n)
                         (eq (join-ref-type n) :inner)
                         (null (join-ref-using n))
                         (not (join-ref-natural n))
                         (join-ref-on n))
                    (let ((start count))
                      (walk (join-ref-left n))
                      (walk (join-ref-right n))
                      (push (list (join-ref-on n) start count) ons)))
                   (t (setq ok nil))))))
      (walk from)
      (if ok
          (values (nreverse leaves) (nreverse ons))
          (values nil nil)))))

(defun %fmjg-extract-edge (on-entry leaf-aliases leaf-cvecs groups db pg-p outers)
  "Extract (list LA CA LB CB) for a single equi-join `a.x = b.y` across two distinct
visible leaves with BINARY collation and compatible affinities, else NIL.
In PG mode (without outer scopes), a column reference outside ON-ENTRY's visible
leaf range signals 42P01."
  (let ((on-expr (first on-entry))
        (vis-start (second on-entry))
        (vis-end (third on-entry)))
    (unless (and (binary-expr-p on-expr) (eq (binary-expr-op on-expr) :eq))
      (return-from %fmjg-extract-edge nil))
    (let ((e1 (binary-expr-left on-expr))
          (e2 (binary-expr-right on-expr)))
      (unless (and (col-expr-p e1) (col-expr-p e2))
        (return-from %fmjg-extract-edge nil))
      (multiple-value-bind (l1 c1) (%fmjg-resolve-col e1 leaf-aliases leaf-cvecs)
        (multiple-value-bind (l2 c2) (%fmjg-resolve-col e2 leaf-aliases leaf-cvecs)
          (when (and l1 (or (< l1 vis-start) (>= l1 vis-end)))
            (if (and pg-p (null outers) (col-expr-table e1))
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "missing FROM-clause entry for table \"~A\""
                                        (aref leaf-aliases l1)))
                (return-from %fmjg-extract-edge nil)))
          (when (and l2 (or (< l2 vis-start) (>= l2 vis-end)))
            (if (and pg-p (null outers) (col-expr-table e2))
                (error 'sql-runtime-error :code "42P01"
                       :message (format nil "missing FROM-clause entry for table \"~A\""
                                        (aref leaf-aliases l2)))
                (return-from %fmjg-extract-edge nil)))
          (unless (and l1 l2 (/= l1 l2))
            (return-from %fmjg-extract-edge nil))
          (let ((coll1 (expr-collation-name e1 db groups))
                (coll2 (expr-collation-name e2 db groups))
                (aff1 (expr-affinity e1 db groups))
                (aff2 (expr-affinity e2 db groups)))
            (unless (and (string-equal coll1 "BINARY")
                         (string-equal coll2 "BINARY")
                         (or (and (eq aff1 aff2) (not (and (not pg-p) (eq aff1 :text))))
                             (and (eq aff1 :text) (eq aff2 :text))
                             (and pg-p
                                  (member aff1 '(:integer :real :numeric))
                                  (member aff2 '(:integer :real :numeric)))))
              (return-from %fmjg-extract-edge nil))
            (list l1 c1 l2 c2)))))))

(defun %fmjg-dslot-add (st val coll bin-p)
  "Insert non-NULL VAL into FMJG-DSLOT ST. Uses an inline list up to 16 distinct
items and promotes to an EQUAL hash table on the 17th item."
  (unless (eq val :sql-null)
    (let ((k (if (and bin-p (integerp val))
                 val
                 (if bin-p
                     (%fused-gb-key-part val)
                     (sql-collate-key val coll))))
          (ht (fmjg-dslot-ht st)))
      (if ht
          (unless (nth-value 1 (gethash k ht))
            (setf (gethash k ht) t)
            (setf (fmjg-dslot-cnt st) (1+ (fmjg-dslot-cnt st))))
          (let ((seen (fmjg-dslot-seen st)))
            (if (integerp k)
                (dolist (x seen)
                  (when (eql x k) (return-from %fmjg-dslot-add)))
                (dolist (x seen)
                  (when (equal x k) (return-from %fmjg-dslot-add))))
            (let ((nc (1+ (fmjg-dslot-cnt st))))
              (setf (fmjg-dslot-cnt st) nc)
              (if (>= nc 16)
                  (let ((nht (make-hash-table :test 'equal :size 64)))
                    (dolist (y seen) (setf (gethash y nht) t))
                    (setf (gethash k nht) t
                          (fmjg-dslot-seen st) nil
                          (fmjg-dslot-ht st) nht))
                  (setf (fmjg-dslot-seen st) (cons k seen)))))))))

(defun %fmjg-compile-agg (node leaf-aliases leaf-cvecs groups db)
  "Compile aggregate AST NODE into an FMJG-AGG-PLAN, or NIL to bail."
  (unless (and (aggregate-func-node-p node)
               (null (func-expr-over node))
               (null (func-expr-order-by node)))
    (return-from %fmjg-compile-agg nil))
  (let* ((nm (string-downcase (func-expr-name node)))
         (distinct (func-expr-distinct node))
         (star (func-expr-star node))
         (args (func-expr-args node))
         (nargs (length args))
         (fil (func-expr-filter node))
         (fleaf nil)
         (ffn nil))
    (when fil
      (let ((bad nil))
        (walk-expr (lambda (x) (when (aggregate-func-node-p x) (setq bad t))) fil)
        (when bad (return-from %fmjg-compile-agg nil)))
      (let ((gi (%collect-expr-group-indices fil groups)))
        (unless (and (listp gi) (= (length gi) 1))
          (return-from %fmjg-compile-agg nil))
        (let* ((li (car gi))
               (lg (list (nth li groups)))
               (fspec (%fgbc-compile-pred fil lg #(0) nil db)))
          (when (eq fspec :bail)
            (return-from %fmjg-compile-agg nil))
          (setq fleaf li
                ffn (%fgbc-compile-pred-fn fspec)))))
    (cond
      ((and (string= nm "count") star (not distinct))
       (make-fmjg-agg-plan :kind :count-star :filter-leaf fleaf :filter-fn ffn))
      ((and (= nargs 1) (col-expr-p (first args)))
       (let ((arg (first args)))
         (multiple-value-bind (li ci) (%fmjg-resolve-col arg leaf-aliases leaf-cvecs)
           (unless li (return-from %fmjg-compile-agg nil))
           (let* ((coll (expr-collation-name arg db groups))
                  (bin-p (string-equal coll "BINARY")))
             (cond
               ((and (string= nm "count") distinct)
                (make-fmjg-agg-plan :kind :count-distinct :leaf li :ci ci
                                    :filter-leaf fleaf :filter-fn ffn
                                    :coll coll :bin-p bin-p))
               ((and (string= nm "count") (not distinct))
                (make-fmjg-agg-plan :kind :count :leaf li :ci ci
                                    :filter-leaf fleaf :filter-fn ffn
                                    :coll coll :bin-p bin-p))
               (distinct nil)
               ((member nm '("sum" "avg" "total" "min" "max") :test #'string=)
                (make-fmjg-agg-plan :kind (cond ((string= nm "sum") :sum)
                                                ((string= nm "avg") :avg)
                                                ((string= nm "total") :total)
                                                ((string= nm "min") :min)
                                                (t :max))
                                    :leaf li :ci ci
                                    :filter-leaf fleaf :filter-fn ffn
                                    :coll coll :bin-p bin-p))
               (t nil))))))
      (t nil))))

(defun %fmjg-spec-grouped-p (sp gleaves gcis ngby)
  "True when every column ref in flat expr spec SP appears in the GROUP BY key."
  (cond
    ((null sp) t)
    ((eq (car sp) :lit) t)
    ((eq (car sp) :agg) t)
    ((eq (car sp) :col)
     (let ((li (second sp))
           (ci (third sp)))
       (do ((i 0 (1+ i)))
           ((>= i ngby) nil)
         (when (and (= li (aref gleaves i)) (= ci (aref gcis i)))
           (return t)))))
    ((eq (car sp) :neg)
     (%fmjg-spec-grouped-p (second sp) gleaves gcis ngby))
    ((eq (car sp) :is-null)
     (%fmjg-spec-grouped-p (second sp) gleaves gcis ngby))
    ((eq (car sp) :is-not-null)
     (%fmjg-spec-grouped-p (second sp) gleaves gcis ngby))
    ((eq (car sp) :bin)
     (and (%fmjg-spec-grouped-p (third sp) gleaves gcis ngby)
          (%fmjg-spec-grouped-p (fourth sp) gleaves gcis ngby)))
    ((eq (car sp) :coalesce)
     (every (lambda (x) (%fmjg-spec-grouped-p x gleaves gcis ngby)) (cdr sp)))
    (t nil)))

(defun %fmjg-compile-expr (expr leaf-aliases leaf-cvecs add-agg-fn db groups)
  "Compile SELECT/HAVING expression EXPR into a compact spec, or :BAIL.
Bails on comparisons requiring non-BINARY collation, affinity coercion, or PG
digit-string literal coercion so the ordinary evaluator handles them identically."
  (cond
    ((null expr) nil)
    ((lit-expr-p expr)
     (let ((v (lit-expr-value expr)))
       (list :lit (if (or (eq v :sql-null) (eq v :null) (null v)) :sql-null v))))
    ((col-expr-p expr)
     (multiple-value-bind (li ci) (%fmjg-resolve-col expr leaf-aliases leaf-cvecs)
       (if li
           (list :col li ci)
           :bail)))
    ((aggregate-func-node-p expr)
     (let ((idx (funcall add-agg-fn expr)))
       (if idx (list :agg idx) :bail)))
    ((is-null-expr-p expr)
     (let ((sub (%fmjg-compile-expr (is-null-expr-arg expr) leaf-aliases leaf-cvecs add-agg-fn db groups)))
       (if (eq sub :bail)
           :bail
           (list (if (is-null-expr-not-p expr) :is-not-null :is-null) sub))))
    ((and (unary-expr-p expr) (eq (unary-expr-op expr) :neg))
     (let ((sub (%fmjg-compile-expr (unary-expr-arg expr) leaf-aliases leaf-cvecs add-agg-fn db groups)))
       (if (eq sub :bail) :bail (list :neg sub))))
    ((and (binary-expr-p expr)
          (member (binary-expr-op expr)
                  '(:add :sub :mul :div :eq :ne :lt :le :gt :ge :and :or)))
     (let ((op (binary-expr-op expr))
           (le (binary-expr-left expr))
           (re (binary-expr-right expr)))
       (when (member op '(:eq :ne :lt :le :gt :ge))
         (let ((coll (compare-collation db le re groups)))
           (when (and coll (not (string-equal coll "BINARY")))
             (return-from %fmjg-compile-expr :bail)))
         (multiple-value-bind (al ar)
             (sql-comparison-affinities (expr-affinity le db groups)
                                        (expr-affinity re db groups))
           (when (or al ar)
             (return-from %fmjg-compile-expr :bail)))
         (when (and (postgres-dialect-p)
                    (or (and (lit-expr-p le) (stringp (lit-expr-value le)))
                        (and (lit-expr-p re) (stringp (lit-expr-value re)))))
           (return-from %fmjg-compile-expr :bail)))
       (let ((l (%fmjg-compile-expr le leaf-aliases leaf-cvecs add-agg-fn db groups))
             (r (%fmjg-compile-expr re leaf-aliases leaf-cvecs add-agg-fn db groups)))
         (if (or (eq l :bail) (eq r :bail))
             :bail
             (list :bin op l r)))))
    ((and (func-expr-p expr)
          (null (func-expr-over expr))
          (null (func-expr-filter expr))
          (string-equal (func-expr-name expr) "coalesce")
          (func-expr-args expr))
     (let ((subs nil))
       (dolist (a (func-expr-args expr) (cons :coalesce (nreverse subs)))
         (let ((s (%fmjg-compile-expr a leaf-aliases leaf-cvecs add-agg-fn db groups)))
           (when (eq s :bail) (return :bail))
           (push s subs)))))
    (t :bail)))

(defun %fmjg-bool-spec-p (sp raw-expr)
  "True when compiled HAVING spec SP is guaranteed boolean-typed in PG mode."
  (cond
    ((null sp) t)
    ((member (car sp) '(:is-null :is-not-null)) t)
    ((and (eq (car sp) :bin)
          (member (second sp) '(:eq :ne :lt :le :gt :ge)))
     t)
    ((and (eq (car sp) :bin)
          (member (second sp) '(:and :or)))
     (and (binary-expr-p raw-expr)
          (%fmjg-bool-spec-p (third sp) (binary-expr-left raw-expr))
          (%fmjg-bool-spec-p (fourth sp) (binary-expr-right raw-expr))))
    ((and (eq (car sp) :lit)
          (or (eq (second sp) :sql-null)
              (and (lit-expr-p raw-expr) (lit-expr-bool-p raw-expr))))
     t)
    (t nil)))

(defun %fmjg-definitely-non-bool-p (expr)
  "True when EXPR is unambiguously non-boolean in PostgreSQL HAVING/AND/OR position."
  (cond
    ((lit-expr-p expr)
     (let ((v (lit-expr-value expr)))
       (and (not (lit-expr-bool-p expr))
            (not (sql-null-p v))
            (not (eq v :null)))))
    ((aggregate-func-node-p expr)
     (not (%pg-bool-ast-p expr)))
    ((and (binary-expr-p expr)
          (member (binary-expr-op expr) '(:add :sub :mul :div :mod)))
     t)
    ((and (binary-expr-p expr)
          (member (binary-expr-op expr) '(:and :or)))
     (or (%fmjg-definitely-non-bool-p (binary-expr-left expr))
         (%fmjg-definitely-non-bool-p (binary-expr-right expr))))
    (t nil)))

(defun %fmjg-eval-spec (sp reps final-aggs)
  "Evaluate compiled FMJG expr spec SP on leaf row vector REPS and FINAL-AGGS."
  (let ((k (car sp)))
    (cond
      ((eq k :agg) (aref final-aggs (second sp)))
      ((eq k :col) (aref (aref reps (second sp)) (third sp)))
      ((eq k :lit) (second sp))
      ((eq k :is-null)
       (if (eq (%fmjg-eval-spec (second sp) reps final-aggs) :sql-null) 1 0))
      ((eq k :is-not-null)
       (if (eq (%fmjg-eval-spec (second sp) reps final-aggs) :sql-null) 0 1))
      ((eq k :neg)
       (let ((v (%fmjg-eval-spec (second sp) reps final-aggs)))
         (if (eq v :sql-null) :sql-null (sql-arith :sub 0 v))))
      ((eq k :coalesce)
       (dolist (s (cdr sp) :sql-null)
         (let ((v (%fmjg-eval-spec s reps final-aggs)))
           (unless (eq v :sql-null) (return v)))))
      ((eq k :bin)
       (let ((op (second sp))
             (lv (%fmjg-eval-spec (third sp) reps final-aggs)))
         (cond
           ((eq op :and)
            (if (and (not (eq lv :sql-null)) (not (sql-truthy-p lv)))
                0
                (let ((rv (%fmjg-eval-spec (fourth sp) reps final-aggs)))
                  (cond ((and (not (eq rv :sql-null)) (not (sql-truthy-p rv))) 0)
                        ((or (eq lv :sql-null) (eq rv :sql-null)) :sql-null)
                        (t 1)))))
           ((eq op :or)
            (if (and (not (eq lv :sql-null)) (sql-truthy-p lv))
                1
                (let ((rv (%fmjg-eval-spec (fourth sp) reps final-aggs)))
                  (cond ((and (not (eq rv :sql-null)) (sql-truthy-p rv)) 1)
                        ((or (eq lv :sql-null) (eq rv :sql-null)) :sql-null)
                        (t 0)))))
           (t
            (let ((rv (%fmjg-eval-spec (fourth sp) reps final-aggs)))
              (cond
                ((or (eq lv :sql-null) (eq rv :sql-null)) :sql-null)
                ((and (integerp lv) (integerp rv))
                 (cond ((eq op :ge) (if (>= lv rv) 1 0))
                       ((eq op :gt) (if (> lv rv) 1 0))
                       ((eq op :le) (if (<= lv rv) 1 0))
                       ((eq op :lt) (if (< lv rv) 1 0))
                       ((eq op :eq) (if (= lv rv) 1 0))
                       ((eq op :ne) (if (/= lv rv) 1 0))
                       (t (sql-arith op lv rv))))
                ((member op '(:eq :ne :lt :le :gt :ge))
                 (let ((c (sql-value-compare lv rv)))
                   (if (cond ((eq op :eq) (= c 0))
                             ((eq op :ne) (/= c 0))
                             ((eq op :lt) (< c 0))
                             ((eq op :le) (<= c 0))
                             ((eq op :gt) (> c 0))
                             (t (>= c 0)))
                       1 0)))
                (t (sql-arith op lv rv))))))))
      (t :sql-null))))

(defun %fmjg-cmp-val (a b desc-p nulls coll)
  "Compare two sort values with fast paths for BINARY int/float/string."
  (cond
    ((and (integerp a) (integerp b))
     (cond ((< a b) (if desc-p 1 -1))
           ((> a b) (if desc-p -1 1))
           (t 0)))
    ((and (finite-double-p a) (finite-double-p b))
     (cond ((< a b) (if desc-p 1 -1))
           ((> a b) (if desc-p -1 1))
           (t 0)))
    ((and (integerp a) (finite-double-p b)
          (>= a -9007199254740992) (<= a 9007199254740992))
     (let ((fa (float a 1.0d0)))
       (cond ((< fa b) (if desc-p 1 -1))
             ((> fa b) (if desc-p -1 1))
             (t 0))))
    ((and (finite-double-p a) (integerp b)
          (>= b -9007199254740992) (<= b 9007199254740992))
     (let ((fb (float b 1.0d0)))
       (cond ((< a fb) (if desc-p 1 -1))
             ((> a fb) (if desc-p -1 1))
             (t 0))))
    ((and (stringp a) (stringp b))
     (cond ((string< a b) (if desc-p 1 -1))
           ((string> a b) (if desc-p -1 1))
           (t 0)))
    (t (order-compare-values a b (if desc-p :desc :asc) nulls coll))))

(defun %fmjg-sort-rows (out kcis kdirs knulls kcolls)
  "Fast specialized sort for 1, 2, or 3 BINARY keys, falling back to %FGBC-SORT-ROWS."
  (when (or (eq kcis :none) (null out) (null (cdr out)))
    (return-from %fmjg-sort-rows out))
  (let ((nk (length kcis)))
    (cond
      ((and (= nk 3)
            (string-equal (aref kcolls 0) "BINARY")
            (string-equal (aref kcolls 1) "BINARY")
            (string-equal (aref kcolls 2) "BINARY"))
       (let ((c0 (aref kcis 0)) (d0 (eq (aref kdirs 0) :desc)) (n0 (aref knulls 0)) (co0 (aref kcolls 0))
             (c1 (aref kcis 1)) (d1 (eq (aref kdirs 1) :desc)) (n1 (aref knulls 1)) (co1 (aref kcolls 1))
             (c2 (aref kcis 2)) (d2 (eq (aref kdirs 2) :desc)) (n2 (aref knulls 2)) (co2 (aref kcolls 2)))
         (stable-sort out
                      (lambda (xa xb)
                        (let ((cmp0 (%fmjg-cmp-val (aref xa c0) (aref xb c0) d0 n0 co0)))
                          (if (/= cmp0 0)
                              (< cmp0 0)
                              (let ((cmp1 (%fmjg-cmp-val (aref xa c1) (aref xb c1) d1 n1 co1)))
                                (if (/= cmp1 0)
                                    (< cmp1 0)
                                    (< (%fmjg-cmp-val (aref xa c2) (aref xb c2) d2 n2 co2) 0)))))))))
      ((and (<= nk 2)
            (every (lambda (c) (string-equal c "BINARY")) kcolls))
       (%fljg-sort-rows out kcis kdirs knulls kcolls))
      (t (%fgbc-sort-rows out kcis kdirs knulls kcolls)))))

(defun %fmjg-build-ht (rows key-ci)
  "Build a hash table mapping non-NULL key at KEY-CI -> row vector (unique) or
list of row vectors (duplicates, forward row order)."
  (let ((ht (make-hash-table :test 'equal :size (max 16 (length rows)))))
    (dolist (r (reverse rows) ht)
      (let ((v (aref r key-ci)))
        (unless (eq v :sql-null)
          (let* ((k (%fused-gb-key-part v))
                 (cur (gethash k ht)))
            (cond ((null cur) (setf (gethash k ht) r))
                  ((vectorp cur) (setf (gethash k ht) (list r cur)))
                  (t (setf (gethash k ht) (cons r cur))))))))))

(defun %fmjg-new-group (cur-rows nleaves agg-vec nagg pg-p)
  (let ((reps (make-array nleaves))
        (slots (make-array nagg)))
    (do ((i 0 (1+ i)))
        ((>= i nleaves))
      (setf (aref reps i) (aref cur-rows i)))
    (do ((i 0 (1+ i)))
        ((>= i nagg))
      (let ((k (fmjg-agg-plan-kind (aref agg-vec i))))
        (setf (aref slots i)
              (if (eq k :count-distinct)
                  (make-fmjg-dslot)
                  (make-fgbc-slot
                   :dec-ok (and pg-p (or (eq k :sum) (eq k :avg) (eq k :total))))))))
    (make-fmjg-group :reps reps :slots slots)))

(defun %fmjg-build-dict (rows ci coll bin-p)
  "Map each row vector in ROWS (by EQ pointer identity) to a dense integer ID
0..D-1 grouped by the value at column CI under collation COLL.
Returns (values ROW->ID-HT NUM-DISTINCT)."
  (let ((val-ht (make-hash-table :test 'equal :size (max 16 (length rows))))
        (row-ht (make-hash-table :test 'eq :size (max 16 (length rows))))
        (next-id 0))
    (dolist (r rows (values row-ht next-id))
      (let* ((v (aref r ci))
             (k (if bin-p
                    (%fused-gb-key-part v)
                    (sql-collate-key v coll)))
             (id (gethash k val-ht)))
        (unless id
          (setq id next-id)
          (incf next-id)
          (setf (gethash k val-ht) id))
        (setf (gethash r row-ht) id)))))

(defun %fmjg-update-group-fast (grp cur-rows a-kinds a-leaves a-cis a-flfs a-ffns a-colls a-bins nagg pg-p)
  "Update every aggregate slot in GRP directly from leaf row vector CUR-ROWS
using flat pre-extracted metadata vectors (zero struct derefs on plan)."
  (let ((slots (fmjg-group-slots grp)))
    (do ((i 0 (1+ i)))
        ((>= i nagg))
      (let ((ffn (aref a-ffns i)))
        (when (or (null ffn)
                  (funcall ffn (aref cur-rows (aref a-flfs i)) nil))
          (let ((st (aref slots i))
                (kind (aref a-kinds i)))
            (cond
              ((eq kind :count-star)
               (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))
              ((eq kind :count-distinct)
               (let ((v (aref (aref cur-rows (aref a-leaves i)) (aref a-cis i))))
                 (unless (eq v :sql-null)
                   (%fmjg-dslot-add st v (aref a-colls i) (aref a-bins i)))))
              ((eq kind :count)
               (let ((v (aref (aref cur-rows (aref a-leaves i)) (aref a-cis i))))
                 (unless (eq v :sql-null)
                   (setf (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))))
              ((or (eq kind :sum) (eq kind :avg) (eq kind :total))
               (let ((v (aref (aref cur-rows (aref a-leaves i)) (aref a-cis i))))
                 (unless (eq v :sql-null)
                   (if (and (integerp v)
                            (not (fgbc-slot-approx st))
                            (not (fgbc-slot-overflow st))
                            (not (fgbc-slot-special st))
                            (not (fgbc-slot-dec-init st))
                            (>= v -1000000000000000) (<= v 1000000000000000))
                       (let ((total (fgbc-slot-total st)))
                         (cond
                           ((eq total :sql-null)
                            (setf (fgbc-slot-total st) v
                                  (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))
                           ((and (integerp total)
                                 (>= total -1000000000000000)
                                 (<= total 1000000000000000))
                            (setf (fgbc-slot-total st) (+ total v)
                                  (fgbc-slot-cnt st) (1+ (fgbc-slot-cnt st))))
                           (t (%fgbc-update-slot st kind v pg-p (aref a-colls i)))))
                       (%fgbc-update-slot st kind v pg-p (aref a-colls i))))))
              (t
               (let ((v (aref (aref cur-rows (aref a-leaves i)) (aref a-cis i))))
                 (%fgbc-update-slot st kind v pg-p (aref a-colls i)))))))))))

(defun %fmjg-row-key (gleaves gcis gcolls gbins ngby cur-rows)
  "Build GROUP BY hash key directly from leaf row vector CUR-ROWS."
  (cond
    ((= ngby 1)
     (let ((v (aref (aref cur-rows (aref gleaves 0)) (aref gcis 0))))
       (if (aref gbins 0)
           (%fused-gb-key-part v)
           (sql-collate-key v (aref gcolls 0)))))
    ((= ngby 2)
     (let ((v0 (aref (aref cur-rows (aref gleaves 0)) (aref gcis 0)))
           (v1 (aref (aref cur-rows (aref gleaves 1)) (aref gcis 1))))
       (cons (if (aref gbins 0)
                 (%fused-gb-key-part v0)
                 (sql-collate-key v0 (aref gcolls 0)))
             (if (aref gbins 1)
                 (%fused-gb-key-part v1)
                 (sql-collate-key v1 (aref gcolls 1))))))
    (t
     (let ((key nil))
       (do ((i 0 (1+ i)))
           ((>= i ngby) (nreverse key))
         (let ((v (aref (aref cur-rows (aref gleaves i)) (aref gcis i))))
           (push (if (aref gbins i)
                     (%fused-gb-key-part v)
                     (sql-collate-key v (aref gcolls i)))
                 key)))))))

(defun %exec-fused-multi-join-group-by (stmt db params outers)
  "Single-pass fused N-table pure-INNER equi-join + leaf WHERE pushdown +
GROUP BY + streaming aggregates (incl. COUNT(DISTINCT col)) + HAVING + ORDER BY.
Eliminates CONCAT-ROWS allocations, GBUCKET lists, ROWFRAME/ECTX mutation, and EVAL-EXPR.
Returns (values OUTNAMES ROWS T) on match, or (values NIL NIL NIL) to fall back."
  (when *cte-env*
    (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
  (let ((from (stmt-select-from stmt)))
    (unless (and (null (stmt-select-distinct stmt))
                 (null (stmt-select-distinct-on stmt))
                 (stmt-select-group-by stmt)
                 (stmt-select-columns stmt)
                 (join-ref-p from))
      (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
    (let ((fts (asql-db-fts-tables db)))
      (when (and fts (> (hash-table-count fts) 0))
        (return-from %exec-fused-multi-join-group-by (values nil nil nil))))
    (multiple-value-bind (leaf-refs edge-ons) (%fmjg-collect-join-tree from)
      (let ((nleaves (length leaf-refs)))
        (unless (and (>= nleaves 2) (<= nleaves 16) (= (length edge-ons) (1- nleaves)))
          (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
        (let ((leaf-tbls (make-array nleaves))
              (leaf-aliases (make-array nleaves))
              (leaf-cvecs (make-array nleaves))
              (groups nil))
          ;; Resolve tables and ensure distinct aliases.
          (let ((idx 0)
                (seen-al nil))
            (dolist (lref leaf-refs)
              (when (or (%temp-shadowed-table-ref-p db lref)
                        (string-equal (table-ref-name lref) "dbstat"))
                (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
              (let ((tbl (find-table db (db-qual-name (asql.sql::table-ref-schema lref)
                                                      (table-ref-name lref))))
                    (al (or (table-ref-alias lref) (table-ref-name lref))))
                (unless (and tbl (not (member al seen-al :test #'string=)))
                  (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                (push al seen-al)
                (let ((cv (table-col-name-vec tbl)))
                  (setf (aref leaf-tbls idx) tbl
                        (aref leaf-aliases idx) al
                        (aref leaf-cvecs idx) cv)
                  (push (cons al cv) groups)
                  (incf idx)))))
          (setq groups (nreverse groups))
          ;; Extract equi-join edges.
          (let ((pg-p (postgres-dialect-p))
                (edges nil))
            (dolist (on edge-ons)
              (let ((ed (%fmjg-extract-edge on leaf-aliases leaf-cvecs groups db pg-p outers)))
                (unless ed
                  (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                (push ed edges)))
            (setq edges (nreverse edges))
            ;; Partition and compile WHERE conjuncts onto single leaves.
            (let ((leaf-preds (make-array nleaves :initial-element nil))
                  (leaf-has-pred (make-array nleaves :initial-element nil))
                  (where (stmt-select-where stmt)))
              (when where
                (dolist (c (conjuncts where))
                  (let ((gi (%collect-expr-group-indices c groups)))
                    (unless (and (listp gi) (= (length gi) 1))
                      (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                    (let* ((li (car gi))
                           (lg (list (nth li groups)))
                           (pspec (%fgbc-compile-pred c lg #(0) nil db)))
                      (when (eq pspec :bail)
                        (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                      (push (%fgbc-compile-pred-fn pspec) (aref leaf-preds li))
                      (setf (aref leaf-has-pred li) t)))))
              ;; Compile GROUP BY columns.
              (let* ((group-by (expand-group-by (stmt-select-group-by stmt) stmt))
                     (ngby (length group-by)))
                (when (= ngby 0)
                  (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                (let ((gleaves (make-array ngby))
                      (gcis (make-array ngby))
                      (gcolls (make-array ngby))
                      (gbins (make-array ngby)))
                  (let ((i 0))
                    (dolist (ge group-by)
                      (multiple-value-bind (li ci) (%fmjg-resolve-col ge leaf-aliases leaf-cvecs)
                        (unless li
                          (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                        (let ((coll (expr-collation-name ge db groups)))
                          (setf (aref gleaves i) li
                                (aref gcis i) ci
                                (aref gcolls i) coll
                                (aref gbins i) (string-equal coll "BINARY"))
                          (incf i)))))
                  ;; Compile HAVING, SELECT projection, and deduplicated aggregates (CSE).
                  (let ((having (stmt-select-having stmt)))
                    (when (and having (%fljg-having-uses-alias-p having (stmt-select-columns stmt)))
                      (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                    (let ((agg-nodes nil)
                          (agg-plans nil)
                          (nagg 0))
                      (flet ((add-agg (node)
                               (let ((pos (1- nagg)))
                                 (dolist (prev agg-nodes)
                                   (when (%expr-equiv-p node prev)
                                     (return-from add-agg pos))
                                   (decf pos)))
                               (let ((ap (%fmjg-compile-agg node leaf-aliases leaf-cvecs groups db)))
                                 (unless ap
                                   (return-from add-agg nil))
                                 (let ((idx nagg))
                                   (push node agg-nodes)
                                   (push ap agg-plans)
                                   (incf nagg)
                                   idx))))
                        (let* ((proj-items (mapcar (lambda (it)
                                                     (cons (select-item-expr it)
                                                           (select-item-outname it)))
                                                   (stmt-select-columns stmt)))
                               (ncols (length proj-items))
                               (outnames (coerce (mapcar #'cdr proj-items) 'vector))
                               (proj-exprs (coerce (mapcar #'car proj-items) 'vector))
                               (proj-specs (make-array ncols))
                               (hspec nil))
                          ;; Compile SELECT items (skip `*` / complex nodes).
                          (let ((j 0))
                            (dolist (it proj-items)
                              (let ((pe (car it)))
                                (when (or (and (col-expr-p pe) (string= (col-expr-name pe) "*"))
                                          (null pe))
                                  (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                                (let ((sp (%fmjg-compile-expr pe leaf-aliases leaf-cvecs #'add-agg db groups)))
                                  (when (or (eq sp :bail)
                                            (not (%fmjg-spec-grouped-p sp gleaves gcis ngby)))
                                    (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                                  (setf (aref proj-specs j) sp)
                                  (incf j)))))
                          ;; Compile HAVING.
                          (when having
                            (setq hspec (%fmjg-compile-expr having leaf-aliases leaf-cvecs #'add-agg db groups))
                            (when (and pg-p
                                       (%fmjg-definitely-non-bool-p having)
                                       (or (eq hspec :bail)
                                           (not (%fmjg-bool-spec-p hspec having))))
                              (error 'sql-runtime-error :code "42804"
                                     :message "argument of HAVING must be type boolean"))
                            (when (or (eq hspec :bail)
                                      (not (%fmjg-spec-grouped-p hspec gleaves gcis ngby))
                                      (and pg-p (not (%fmjg-bool-spec-p hspec having))))
                              (return-from %exec-fused-multi-join-group-by (values nil nil nil))))
                          ;; Compile ORDER BY (must map to output columns).
                          (let ((order-by (stmt-select-order-by stmt))
                                (kcis :none)
                                (kdirs nil)
                                (knulls nil)
                                (kcolls nil))
                            (when order-by
                              (let ((nk (length order-by)))
                                (setq kcis (make-array nk)
                                      kdirs (make-array nk)
                                      knulls (make-array nk)
                                      kcolls (make-array nk))
                                (let ((k 0))
                                  (dolist (oi order-by)
                                    (let* ((oe (order-item-expr oi))
                                           (found nil)
                                           (coll (expr-collation-name oe db groups)))
                                      (cond
                                        ((and (lit-expr-p oe) (integerp (lit-expr-value oe)))
                                         (let ((pos (1- (lit-expr-value oe))))
                                           (when (and (>= pos 0) (< pos ncols))
                                             (setq found pos
                                                   coll (expr-collation-name (aref proj-exprs pos) db groups)))))
                                        ((and (col-expr-p oe) (null (col-expr-table oe)))
                                         (let ((matches 0)
                                               (hit nil))
                                           (do ((j 0 (1+ j)))
                                               ((>= j ncols))
                                             (when (string= (aref outnames j) (col-expr-name oe))
                                               (setq hit j)
                                               (incf matches)))
                                           (cond
                                             ((> matches 1)
                                              (if pg-p
                                                  (error 'sql-runtime-error :code "42702"
                                                         :message (format nil "ORDER BY \"~A\" is ambiguous"
                                                                          (col-expr-name oe)))
                                                  (return-from %exec-fused-multi-join-group-by (values nil nil nil))))
                                             ((= matches 1)
                                              (setq found hit
                                                    coll (expr-collation-name (aref proj-exprs hit) db groups)))))))
                                      (unless found
                                        (do ((j 0 (1+ j)))
                                            ((>= j ncols))
                                          (when (%expr-equiv-p oe (aref proj-exprs j))
                                            (setq found j
                                                  coll (expr-collation-name (aref proj-exprs j) db groups))
                                            (return))))
                                      (unless found
                                        (return-from %exec-fused-multi-join-group-by (values nil nil nil)))
                                      (setf (aref kcis k) found
                                            (aref kdirs k) (or (order-item-dir oi) :asc)
                                            (aref knulls k) (order-item-nulls oi)
                                            (aref kcolls k) (or coll "BINARY"))
                                      (incf k))))))
                            ;; Check no extra aggregates hidden in ORDER BY that weren't compiled.
                            (let ((agg-vec (coerce (nreverse agg-plans) 'vector))
                                  (leaf-rows (make-array nleaves)))
                              ;; Filter each leaf once.
                              (do ((li 0 (1+ li)))
                                  ((>= li nleaves))
                                (let* ((raw (asql-table-rows (aref leaf-tbls li)))
                                       (fns (aref leaf-preds li)))
                                  (if (null fns)
                                      (setf (aref leaf-rows li) raw)
                                      (let ((kept nil))
                                        (if (null (cdr fns))
                                            (let ((f0 (car fns)))
                                              (dolist (r raw)
                                                (when (funcall f0 r nil) (push r kept))))
                                            (dolist (r raw)
                                              (when (every (lambda (fn) (funcall fn r nil)) fns)
                                                (push r kept))))
                                        (setf (aref leaf-rows li) (nreverse kept))))
                                  ;; Any empty leaf -> empty GROUP BY result.
                                  (when (null (aref leaf-rows li))
                                    (apply-limit-offset nil
                                                        (stmt-select-limit stmt)
                                                        (stmt-select-offset stmt)
                                                        db params outers)
                                    (return-from %exec-fused-multi-join-group-by
                                      (values outnames nil t)))))
                              ;; Choose largest filtered leaf as driver.
                              (let ((driver 0)
                                    (best-len (length (aref leaf-rows 0))))
                                (do ((li 1 (1+ li)))
                                    ((>= li nleaves))
                                  (let ((len (length (aref leaf-rows li))))
                                    (when (> len best-len)
                                      (setq driver li best-len len))))
                                ;; Build BFS probe order from driver; prefer filtered children first.
                                (let* ((bound (make-array nleaves :initial-element nil))
                                       (used (make-array (length edges) :initial-element nil))
                                       (nsteps (1- nleaves))
                                       (step-p (make-array nsteps))
                                       (step-pci (make-array nsteps))
                                       (step-c (make-array nsteps))
                                       (step-ht (make-array nsteps)))
                                  (setf (aref bound driver) t)
                                  (do ((s 0 (1+ s)))
                                      ((>= s nsteps))
                                    (let ((chosen-ei nil)
                                          (chosen-p nil) (chosen-pci nil)
                                          (chosen-c nil) (chosen-cci nil)
                                          (chosen-score -1)
                                          (ei 0))
                                      (dolist (ed edges)
                                        (unless (aref used ei)
                                          (let* ((l1 (first ed)) (c1 (second ed))
                                                 (l2 (third ed)) (c2 (fourth ed))
                                                 (b1 (aref bound l1))
                                                 (b2 (aref bound l2)))
                                            (when (or (and b1 (not b2)) (and b2 (not b1)))
                                              (let* ((pl (if b1 l1 l2))
                                                     (pc (if b1 c1 c2))
                                                     (cl (if b1 l2 l1))
                                                     (cc (if b1 c2 c1))
                                                     ;; Prefer filtered children, then smaller tables
                                                     (score (if (aref leaf-has-pred cl) 1000000 0)))
                                                (when (> score chosen-score)
                                                  (setq chosen-ei ei
                                                        chosen-p pl chosen-pci pc
                                                        chosen-c cl chosen-cci cc
                                                        chosen-score score))))))
                                        (incf ei))
                                      (unless chosen-ei
                                        (return-from %exec-fused-multi-join-group-by
                                          (values nil nil nil)))
                                      (setf (aref used chosen-ei) t
                                            (aref bound chosen-c) t
                                            (aref step-p s) chosen-p
                                            (aref step-pci s) chosen-pci
                                            (aref step-c s) chosen-c
                                            (aref step-ht s) (%fmjg-build-ht (aref leaf-rows chosen-c) chosen-cci))))
                                  ;; Build compact dict-encoded dense integer IDs for small GROUP BY columns.
                                  (let ((dict-hts (when (and (<= ngby 2)
                                                             (let ((ok t))
                                                               (do ((i 0 (1+ i)))
                                                                   ((>= i ngby) ok)
                                                                 (when (> (length (aref leaf-rows (aref gleaves i))) 10000)
                                                                   (setq ok nil) (return)))))
                                                    (make-array ngby)))
                                        (dict-dims (make-array ngby :initial-element 0))
                                        (direct-arr nil)
                                        (use-direct nil)
                                        (a-kinds (make-array nagg))
                                        (a-leaves (make-array nagg))
                                        (a-cis (make-array nagg))
                                        (a-flfs (make-array nagg))
                                        (a-ffns (make-array nagg))
                                        (a-colls (make-array nagg))
                                        (a-bins (make-array nagg)))
                                    (do ((i 0 (1+ i)))
                                        ((>= i nagg))
                                      (let ((ap (aref agg-vec i)))
                                        (setf (aref a-kinds i) (fmjg-agg-plan-kind ap)
                                              (aref a-leaves i) (fmjg-agg-plan-leaf ap)
                                              (aref a-cis i) (fmjg-agg-plan-ci ap)
                                              (aref a-flfs i) (fmjg-agg-plan-filter-leaf ap)
                                              (aref a-ffns i) (fmjg-agg-plan-filter-fn ap)
                                              (aref a-colls i) (fmjg-agg-plan-coll ap)
                                              (aref a-bins i) (fmjg-agg-plan-bin-p ap))))
                                    (when dict-hts
                                      (let ((prod 1))
                                        (do ((i 0 (1+ i)))
                                            ((>= i ngby))
                                          (multiple-value-bind (rh nd)
                                              (%fmjg-build-dict (aref leaf-rows (aref gleaves i))
                                                                (aref gcis i)
                                                                (aref gcolls i)
                                                                (aref gbins i))
                                            (setf (aref dict-hts i) rh
                                                  (aref dict-dims i) nd)
                                            (setq prod (* prod nd))))
                                        (when (and (> prod 0) (<= prod 4096))
                                          (setq direct-arr (make-array prod :initial-element nil)
                                                use-direct t))))
                                    ;; Stream driver rows through hash probes -> group -> update slots.
                                    (let ((cur-rows (make-array nleaves))
                                          (ght (unless use-direct
                                                 (make-hash-table :test (if dict-hts 'eql 'equal)
                                                                  :size (max 16 (truncate best-len 8)))))
                                          (gl0 (aref gleaves 0))
                                          (gl1 (when (>= ngby 2) (aref gleaves 1)))
                                          (dh0 (when dict-hts (aref dict-hts 0)))
                                          (dh1 (when (and dict-hts (>= ngby 2)) (aref dict-hts 1)))
                                          (dd1 (when (>= ngby 2) (aref dict-dims 1)))
                                          (all nil))
                                      (labels ((record-match ()
                                                 (let ((grp nil))
                                                   (cond
                                                     (use-direct
                                                      (let ((gidx (if (= ngby 1)
                                                                      (gethash (aref cur-rows gl0) dh0)
                                                                      (+ (* (gethash (aref cur-rows gl0) dh0) dd1)
                                                                         (gethash (aref cur-rows gl1) dh1)))))
                                                        (setq grp (aref direct-arr gidx))
                                                        (unless grp
                                                          (setq grp (%fmjg-new-group cur-rows nleaves agg-vec nagg pg-p))
                                                          (setf (aref direct-arr gidx) grp)
                                                          (push grp all))))
                                                     (dict-hts
                                                      (let* ((gkey (if (= ngby 1)
                                                                       (gethash (aref cur-rows gl0) dh0)
                                                                       (+ (* (gethash (aref cur-rows gl0) dh0) dd1)
                                                                          (gethash (aref cur-rows gl1) dh1)))))
                                                        (setq grp (gethash gkey ght))
                                                        (unless grp
                                                          (setq grp (%fmjg-new-group cur-rows nleaves agg-vec nagg pg-p))
                                                          (setf (gethash gkey ght) grp)
                                                          (push grp all))))
                                                     (t
                                                      (let ((gkey (%fmjg-row-key gleaves gcis gcolls gbins ngby cur-rows)))
                                                        (setq grp (gethash gkey ght))
                                                        (unless grp
                                                          (setq grp (%fmjg-new-group cur-rows nleaves agg-vec nagg pg-p))
                                                          (setf (gethash gkey ght) grp)
                                                          (push grp all)))))
                                                   (%fmjg-update-group-fast grp cur-rows a-kinds a-leaves a-cis a-flfs a-ffns a-colls a-bins nagg pg-p)))
                                               (probe-step (s)
                                                 (if (>= s nsteps)
                                                     (record-match)
                                                     (let ((kv (aref (aref cur-rows (aref step-p s))
                                                                     (aref step-pci s))))
                                                       (unless (eq kv :sql-null)
                                                         (let ((hit (gethash (if (integerp kv) kv (%fused-gb-key-part kv))
                                                                             (aref step-ht s))))
                                                           (cond
                                                             ((null hit) nil)
                                                             ((vectorp hit)
                                                              (setf (aref cur-rows (aref step-c s)) hit)
                                                              (probe-step (1+ s)))
                                                             (t
                                                              (let ((cl (aref step-c s))
                                                                    (ns (1+ s)))
                                                                (dolist (cr hit)
                                                                  (setf (aref cur-rows cl) cr)
                                                                  (probe-step ns)))))))))))
                                        (if (= nsteps 3)
                                            ;; Unrolled 3-edge (4-table) zero-recursion, zero-cons fast path
                                            (let ((p0 (aref step-p 0)) (pci0 (aref step-pci 0)) (c0 (aref step-c 0)) (ht0 (aref step-ht 0))
                                                  (p1 (aref step-p 1)) (pci1 (aref step-pci 1)) (c1 (aref step-c 1)) (ht1 (aref step-ht 1))
                                                  (p2 (aref step-p 2)) (pci2 (aref step-pci 2)) (c2 (aref step-c 2)) (ht2 (aref step-ht 2)))
                                              (labels ((step2 ()
                                                         (let ((k2 (aref (aref cur-rows p2) pci2)))
                                                           (unless (eq k2 :sql-null)
                                                             (let ((h2 (gethash (if (integerp k2) k2 (%fused-gb-key-part k2)) ht2)))
                                                               (when h2
                                                                 (if (vectorp h2)
                                                                     (progn
                                                                       (setf (aref cur-rows c2) h2)
                                                                       (record-match))
                                                                     (dolist (r2 h2)
                                                                       (setf (aref cur-rows c2) r2)
                                                                       (record-match))))))))
                                                       (step1 ()
                                                         (let ((k1 (aref (aref cur-rows p1) pci1)))
                                                           (unless (eq k1 :sql-null)
                                                             (let ((h1 (gethash (if (integerp k1) k1 (%fused-gb-key-part k1)) ht1)))
                                                               (when h1
                                                                 (if (vectorp h1)
                                                                     (progn
                                                                       (setf (aref cur-rows c1) h1)
                                                                       (step2))
                                                                     (dolist (r1 h1)
                                                                       (setf (aref cur-rows c1) r1)
                                                                       (step2)))))))))
                                                (dolist (dr (aref leaf-rows driver))
                                                  (setf (aref cur-rows driver) dr)
                                                  (let ((k0 (aref (aref cur-rows p0) pci0)))
                                                    (unless (eq k0 :sql-null)
                                                      (let ((h0 (gethash (if (integerp k0) k0 (%fused-gb-key-part k0)) ht0)))
                                                        (when h0
                                                          (if (vectorp h0)
                                                              (progn
                                                                (setf (aref cur-rows c0) h0)
                                                                (step1))
                                                              (dolist (r0 h0)
                                                                (setf (aref cur-rows c0) r0)
                                                                (step1))))))))))
                                            (dolist (dr (aref leaf-rows driver))
                                              (setf (aref cur-rows driver) dr)
                                              (probe-step 0))))
                                      ;; Finalize groups, apply HAVING, project, sort, and LIMIT/OFFSET.
                                      (let ((out nil))
                                        (dolist (grp all)
                                          (let ((reps (fmjg-group-reps grp))
                                                (slots (fmjg-group-slots grp))
                                                (final-aggs (make-array nagg)))
                                            (do ((i 0 (1+ i)))
                                                ((>= i nagg))
                                              (let ((k (aref a-kinds i)))
                                                (setf (aref final-aggs i)
                                                      (if (eq k :count-distinct)
                                                          (fmjg-dslot-cnt (aref slots i))
                                                          (%fgbc-finalize-slot (aref slots i) k)))))
                                            (when (or (null hspec)
                                                      (sql-truthy-p (%fmjg-eval-spec hspec reps final-aggs)))
                                              (let ((vals (make-array ncols)))
                                                (do ((j 0 (1+ j)))
                                                    ((>= j ncols))
                                                  (setf (aref vals j)
                                                        (%fmjg-eval-spec (aref proj-specs j) reps final-aggs)))
                                                (push vals out)))))
                                        (setq out (%fmjg-sort-rows out kcis kdirs knulls kcolls))
                                        (setq out (apply-limit-offset out
                                                                      (stmt-select-limit stmt)
                                                                      (stmt-select-offset stmt)
                                                                      db params outers))
                                        (values outnames out t)))))))))))))))))))))

(defun %table-ref-schema-qualified-p (ref)
  (and (table-ref-p ref)
       (let ((s (asql.sql::table-ref-schema ref)))
         (and s (not (string= s ""))))))

(defun %from-collect-schema-cte-names (ref)
  "Collect (values qualified-cte-names unqualified-cte-names) referenced directly in REF."
  (let ((q nil) (u nil))
    (labels ((walk (r)
               (cond
                 ((null r) nil)
                 ((table-ref-p r)
                  (let ((nm (table-ref-name r)))
                    (when (cte-lookup nm)
                      (if (%table-ref-schema-qualified-p r)
                          (pushnew nm q :test #'string=)
                          (pushnew nm u :test #'string=)))))
                 ((join-ref-p r)
                  (walk (join-ref-left r))
                  (walk (join-ref-right r)))
                 ((subquery-ref-p r)
                  nil)
                 ((tvf-ref-p r)
                  nil))))
      (walk ref))
    (values q u)))

(defun %rewrite-mixed-schema-cte-join (ref db)
  "When a JOIN-REF mixes qualified `public.t` and unqualified `t` for a CTE `t`,
replace `public.t` with `main.t` when `t` resolves as a real main relation."
  (cond
    ((table-ref-p ref)
     (let ((schema (asql.sql::table-ref-schema ref))
           (name (table-ref-name ref)))
       (if (and schema (string-equal schema "public") (cte-lookup name))
           (multiple-value-bind (kind obj) (relation-resolve db schema name)
             (declare (ignore obj))
             (if kind
                 (asql.sql::make-table-ref :schema "main"
                                           :name name
                                           :alias (or (table-ref-alias ref) name))
                 (error 'sql-runtime-error :code "42P01"
                        :message (format nil "no such table: ~A" name))))
           ref)))
    ((join-ref-p ref)
     (let ((nr (asql.sql::copy-join-ref ref)))
       (setf (asql.sql::join-ref-left nr)
             (%rewrite-mixed-schema-cte-join (join-ref-left ref) db)
             (asql.sql::join-ref-right nr)
             (%rewrite-mixed-schema-cte-join (join-ref-right ref) db))
       nr))
    (t ref)))

(defun %select-index-source (db ref where params)
  "Call INDEX-SOURCE without letting CTEs shadow schema-qualified table refs."
  (if (and *cte-env* (%table-ref-schema-qualified-p ref))
      (let ((*cte-env* nil))
        (index-source db ref where params))
      (index-source db ref where params)))

(defun %from-has-tvf-or-lateral-p (ref)
  "True when FROM subtree REF contains a `tvf-ref' or a LATERAL `subquery-ref'."
  (cond
    ((null ref) nil)
    ((tvf-ref-p ref) t)
    ((subquery-ref-p ref) (and (subquery-ref-lateral ref) t))
    ((join-ref-p ref)
     (or (%from-has-tvf-or-lateral-p (join-ref-left ref))
         (%from-has-tvf-or-lateral-p (join-ref-right ref))))
    (t nil)))

(defun %tvf-split-type-schema (type-name)
  "Split TYPE-NAME like \"public.t\" into (values schema-or-nil name)."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) (sql-to-text type-name)))
         (dot (position #\. s :from-end t)))
    (if dot
        (values (string-downcase (string-trim '(#\Space #\") (subseq s 0 dot)))
                (string-downcase (string-trim '(#\Space #\") (subseq s (1+ dot)))))
        (values nil (string-downcase (string-trim '(#\Space #\") s))))))

(defun %tvf-resolve-table-cols (db type-name)
  "Resolve TYPE-NAME (from NULL::tbl) to a list of COLINFO structs.
In PostgreSQL dialect, falls back to registered CREATE TYPE composite types
when no matching table exists."
  (multiple-value-bind (schema tname) (%tvf-split-type-schema type-name)
    (let ((tbl (cond
                 ((and schema (string-equal schema "pg_temp"))
                  (when (fboundp 'db-temp-tables)
                    (gethash (string-downcase tname) (db-temp-tables db))))
                 (t
                  (multiple-value-bind (kind obj) (relation-resolve db schema tname)
                    (when (eq kind :table) obj))))))
      (when (and (null tbl) (null schema))
        (setq tbl (find-table-for-query db tname)))
      (when (and (null tbl)
                 (postgres-dialect-p)
                 (fboundp 'resolve-composite-type-fields))
        (let* ((lookup-name (if schema (format nil "~A.~A" schema tname) tname))
               (resolved (funcall 'resolve-composite-type-fields db lookup-name)))
          (when (and (consp resolved) (eq (car resolved) :composite))
            (return-from %tvf-resolve-table-cols
              (mapcar (lambda (f)
                        (make-colinfo :name (car f) :type (cdr f)))
                      (second resolved))))))
      (unless tbl
        (error 'sql-runtime-error :code "42704"
               :message (format nil "type \"~A\" does not exist" type-name)))
      (coerce (asql-table-columns tbl) 'list))))

(defun %tvf-record-cast-p (base-arg)
  "True when BASE-ARG is a cast to anonymous PostgreSQL RECORD type."
  (and (cast-expr-p base-arg)
       (stringp (cast-expr-type base-arg))
       (string-equal (string-trim '(#\Space #\Tab #\Newline #\Return #\")
                                  (cast-expr-type base-arg))
                     "record")))

(defun %tvf-anon-row-arg-p (base-arg)
  "True when BASE-ARG is an uncast ROW(...) constructor."
  (or (row-expr-p base-arg)
      (and (func-expr-p base-arg)
           (stringp (func-expr-name base-arg))
           (string-equal (func-expr-name base-arg) "row"))))

(defun %tvf-norm-type-name (ty)
  "Normalize common PG type aliases for anonymous-record column-def matching."
  (let ((s (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return #\") (or ty "")))))
    (cond
      ((member s '("int" "int4" "integer") :test #'string=) "integer")
      ((member s '("int8" "bigint") :test #'string=) "bigint")
      ((member s '("int2" "smallint") :test #'string=) "smallint")
      ((member s '("bool" "boolean") :test #'string=) "boolean")
      ((member s '("float8" "double precision") :test #'string=) "double precision")
      ((member s '("float4" "real") :test #'string=) "real")
      (t s))))

(defun %tvf-anon-row-expr-type (e)
  "Best-effort PG type name for an element of an anonymous ROW(...) argument."
  (cond
    ((cast-expr-p e) (%tvf-norm-type-name (cast-expr-type e)))
    ((lit-expr-p e)
     (let ((v (lit-expr-value e)))
       (cond
         ((integerp v) "integer")
         ((stringp v) "text")
         ((floatp v) "double precision")
         (t "unknown"))))
    (t nil)))

(defun %tvf-check-anon-row-col-types (base-arg col-types)
  "Raise SQLSTATE 42804 when an anonymous ROW(...) base argument's arity or
known element types do not match query-specified COL-TYPES."
  (let ((items (if (func-expr-p base-arg)
                   (func-expr-args base-arg)
                   (%row-like-items base-arg))))
    (unless (= (length items) (length col-types))
      (error 'sql-runtime-error :code "42804"
             :message "function return row and query-specified return row do not match"))
    (loop for item in items
          for cty in col-types
          for ity = (%tvf-anon-row-expr-type item)
          when (and ity
                    (not (string= ity "unknown"))
                    (not (string= ity (%tvf-norm-type-name cty))))
            do (error 'sql-runtime-error :code "42804"
                      :message "function return row and query-specified return row do not match"))))

(defun %tvf-resolve-record-specs (ref has-base-p base-arg db)
  "Resolve (values col-specs default-col-names) for json(b)_populate_record* /
json(b)_to_record* calls."
  (let ((col-aliases (tvf-ref-col-aliases ref))
        (col-types (tvf-ref-col-types ref)))
    (cond
      ((and has-base-p col-aliases col-types (%tvf-anon-row-arg-p base-arg))
       (%tvf-check-anon-row-col-types base-arg col-types)
       (values (mapcar #'cons col-aliases col-types)
               (copy-list col-aliases)))
      ((and has-base-p col-aliases col-types (not (%tvf-record-cast-p base-arg)))
       (error 'sql-runtime-error :code "42601"
              :message "a column definition list is redundant for a function returning a named composite type"))
      ((and col-aliases col-types (= (length col-aliases) (length col-types)))
       (values (mapcar #'cons col-aliases col-types)
               (copy-list col-aliases)))
      ((and has-base-p (cast-expr-p base-arg))
       (when (%tvf-record-cast-p base-arg)
         (error 'sql-runtime-error :code "0A000"
                :message "record type has not been registered"))
       (let* ((cols (%tvf-resolve-table-cols db (cast-expr-type base-arg)))
              (names (mapcar #'colinfo-name cols)))
         (values cols names)))
      (t
       (error 'sql-runtime-error :code "42601"
              :message "a column definition list is required for functions returning \"record\"")))))

(defun %tvf-eval-generate-series (args ec)
  "Execute generate_series(start, stop [, step]) as a FROM table-valued function."
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function generate_series with ~D arguments does not exist" n)))
    (let* ((vec (%pg-eval-gs-vec args ec))
           (len (length vec))
           (rows nil))
      (dotimes (i len)
        (push (vector (aref vec i)) rows))
      (values (list "generate_series") (nreverse rows)))))

(defun %pg-parse-vector-elems (val int2-p)
  "Split a PG int2vector/oidvector text value into a list of integer elements."
  (let* ((str (sql-to-text val))
         (n (length str))
         (i 0)
         (out nil))
    (loop
      (loop while (and (< i n) (sql-ws-p (char str i))) do (incf i))
      (when (>= i n) (return (nreverse out)))
      (let ((start i))
        (loop while (and (< i n) (not (sql-ws-p (char str i)))) do (incf i))
        (let* ((tok (subseq str start i))
               (num (pg-parse-integer tok (if int2-p "smallint" "bigint"))))
          (if int2-p
              (push (pg-int-cast-result num "INT2") out)
              (progn
                (when (or (< num -2147483648) (> num 4294967295))
                  (error 'sql-runtime-error :code "22003"
                         :message (format nil "value \"~A\" is out of range for type oid" tok)))
                (push (logand num #xFFFFFFFF) out))))))))

(defun %pg-unnest-vector-type (arg raw-arg from ec)
  "Return \"INT2VECTOR\" or \"OIDVECTOR\" when unnest argument is vector-typed, else NIL."
  (or (%pg-vector-ast-p arg ec)
      (and raw-arg (%pg-vector-ast-p raw-arg ec))
      (and raw-arg from (col-expr-p raw-arg)
           (let ((ty (%pg-from-find-col-type from (col-expr-table raw-arg) (col-expr-name raw-arg) ec)))
             (when (and ty (%pg-vector-type-name-p ty))
               (string-upcase (pg-trim-ws ty)))))))

(defun %tvf-eval-unnest (args ec)
  "Execute unnest(arr [, ...]) as a FROM table-valued function."
  (let ((nargs (length args)))
    (when (zerop nargs)
      (error 'sql-runtime-error :code "42883"
             :message "function unnest() does not exist"))
    (let ((arg-lists nil)
          (max-len 0))
      (dolist (arg args)
        (let ((val (eval-expr arg ec)))
          (if (sql-null-p val)
              (push nil arg-lists)
              (let* ((arr-ty (%pg-array-declared-type arg ec))
                     (vec-ty (unless arr-ty (%pg-vector-ast-p arg ec))))
                (if vec-ty
                    (let ((converted (%pg-parse-vector-elems val (string= vec-ty "INT2VECTOR"))))
                      (when (> (length converted) max-len)
                        (setq max-len (length converted)))
                      (push converted arg-lists))
                    (let* ((elem-ty (when arr-ty (%pg-array-elem-type arr-ty)))
                           (elems (multiple-value-bind (tree dims)
                                      (%pg-array-parse-with-bounds val)
                                    (if (null dims)
                                        nil
                                        (%pg-flatten-array-tree tree (length dims)))))
                           (converted
                             (mapcar (lambda (el)
                                       (cond
                                         ((or (null el) (eq el :null) (sql-null-p el))
                                          +sql-null+)
                                         (elem-ty
                                          (eval-expr (make-cast-expr
                                                      :arg (make-lit-expr :value el)
                                                      :type elem-ty)
                                                     ec))
                                         (t el)))
                                     elems)))
                      (when (> (length converted) max-len)
                        (setq max-len (length converted)))
                      (push converted arg-lists)))))))
      (setq arg-lists (nreverse arg-lists))
      (let ((rows nil)
            (vecs (mapcar (lambda (l) (coerce l 'vector)) arg-lists)))
        (dotimes (i max-len)
          (let ((row (make-array nargs :initial-element +sql-null+))
                (j 0))
            (dolist (v vecs)
              (when (< i (length v))
                (setf (aref row j) (aref v i)))
              (incf j))
            (push row rows)))
        (values (make-list nargs :initial-element "unnest")
                (nreverse rows))))))

(defun %tvf-eval-string-to-table (args ec)
  "Execute string_to_table(str, delim [, null_str]) as a FROM table-valued function."
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function string_to_table with ~D arguments does not exist" n)))
    (let ((str (eval-expr (first args) ec))
          (delim (eval-expr (second args) ec))
          (null-str (when (= n 3) (eval-expr (third args) ec))))
      (when (sql-null-p str)
        (return-from %tvf-eval-string-to-table
          (values (list "string_to_table") nil)))
      (let* ((s (sql-to-text str))
             (slen (length s))
             (ns (when (and null-str (not (sql-null-p null-str)))
                   (sql-to-text null-str)))
             (rows nil))
        (cond
          ((zerop slen)
           nil)
          ((sql-null-p delim)
           (dotimes (i slen)
             (let ((ch (subseq s i (1+ i))))
               (push (vector (if (and ns (string= ch ns)) +sql-null+ ch)) rows))))
          (t
           (let* ((d (sql-to-text delim))
                  (dlen (length d)))
             (if (zerop dlen)
                 (push (vector (if (and ns (string= s ns)) +sql-null+ s)) rows)
                 (let ((pos 0))
                   (loop
                     (let ((hit (search d s :start2 pos)))
                       (if hit
                           (let ((part (subseq s pos hit)))
                             (push (vector (if (and ns (string= part ns)) +sql-null+ part)) rows)
                             (setq pos (+ hit dlen)))
                           (let ((part (subseq s pos slen)))
                             (push (vector (if (and ns (string= part ns)) +sql-null+ part)) rows)
                             (return))))))))))
        (values (list "string_to_table") (nreverse rows))))))

(defun %tvf-eval-regexp-split-to-table (args ec)
  "Execute regexp_split_to_table(str, pattern [, flags]) as a FROM TVF (PG 17)."
  (let ((n (length args)))
    (unless (or (= n 2) (= n 3))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function regexp_split_to_table with ~D arguments does not exist" n)))
    (let ((eval-args (mapcar (lambda (a) (eval-expr a ec)) args)))
      (when (some #'sql-null-p eval-args)
        (return-from %tvf-eval-regexp-split-to-table
          (values (list "regexp_split_to_table") nil)))
      (let* ((text (sql-to-text (first eval-args)))
             (pat (sql-to-text (second eval-args)))
             (flags-str (if (= n 3) (sql-to-text (third eval-args)) ""))
             (fl (%rx-parse-flags flags-str nil "regexp_split_to_table")))
        (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
          (let ((slen (length text))
                (search-pos 0)
                (last-end 0)
                (rows nil))
            (loop while (<= search-pos slen) do
              (multiple-value-bind (ms me caps) (%rx-find-next ast ncaps text search-pos fl)
                (declare (ignore caps))
                (unless ms (return))
                (if (= ms me)
                    (progn
                      (when (= me slen) (return))
                      (when (> ms last-end)
                        (push (vector (subseq text last-end ms)) rows)
                        (setq last-end me))
                      (setq search-pos (1+ me)))
                    (progn
                      (push (vector (subseq text last-end ms)) rows)
                      (setq last-end me
                            search-pos me)))))
            (push (vector (subseq text last-end slen)) rows)
            (values (list "regexp_split_to_table") (nreverse rows))))))))

(defun %tvf-apply-ordinality-and-aliases (ref base-cols rows)
  "Apply optional WITH ORDINALITY and AS alias(col1, ...) to TVF output."
  (let* ((ord-p (tvf-ref-ordinality ref))
         (cols (if ord-p
                   (append base-cols (list "ordinality"))
                   (copy-list base-cols)))
         (out-rows (if ord-p
                       (let ((acc nil)
                             (idx 1))
                         (dolist (rv rows (nreverse acc))
                           (let* ((n (length rv))
                                  (nv (make-array (1+ n))))
                             (replace nv rv)
                             (setf (aref nv n) idx)
                             (push nv acc)
                             (incf idx))))
                       rows))
         (col-aliases (tvf-ref-col-aliases ref))
         (col-vec (coerce cols 'vector))
         (alias (or (tvf-ref-alias ref)
                    (string-downcase (tvf-ref-name ref)))))
    (cond
      (col-aliases
       (when (> (length col-aliases) (length col-vec))
         (error 'sql-runtime-error :code "42P10"
                :message (format nil "table \"~A\" has ~D columns available but ~D columns specified"
                                 alias (length col-vec) (length col-aliases))))
       (let ((i 0))
         (dolist (ca col-aliases)
           (setf (aref col-vec i) ca)
           (incf i))))
      ((and (postgres-dialect-p)
            (tvf-ref-alias ref)
            (string-equal (tvf-ref-name ref) "regexp_split_to_table")
            (= (length base-cols) 1))
       (setf (aref col-vec 0) (tvf-ref-alias ref))))
    (make-rsource :groups (list (cons alias col-vec))
                  :rows out-rows)))

(defun %tvf-expect-arity (fname args expected)
  (unless (= (length args) expected)
    (error 'sql-runtime-error :code "42883"
           :message (format nil "function ~A with ~D arguments does not exist"
                            fname (length args)))))

(defun %tvf-eval-populate-base-row (base-arg ec)
  "Evaluate BASE-ARG for json(b)_populate_record*(base, doc).
Avoids failing on NULL::composite_type or ROW(...)::composite_type casts
after %tvf-resolve-record-specs has already validated the target type."
  (cond
    ((and (cast-expr-p base-arg)
          (lit-expr-p (cast-expr-arg base-arg))
          (sql-null-p (lit-expr-value (cast-expr-arg base-arg))))
     nil)
    ((and (postgres-dialect-p)
          (cast-expr-p base-arg)
          (let ((inner (cast-expr-arg base-arg)))
            (or (row-expr-p inner)
                (and (func-expr-p inner)
                     (stringp (func-expr-name inner))
                     (string-equal (func-expr-name inner) "row")))))
     (let ((inner (cast-expr-arg base-arg)))
       (if (func-expr-p inner)
           (map 'vector (lambda (a) (eval-expr a ec)) (func-expr-args inner))
           (let ((val (eval-expr inner ec)))
             (unless (sql-null-p val) val)))))
    (t
     (let ((base-val (eval-expr base-arg ec)))
       (unless (sql-null-p base-val) base-val)))))

(defun %pg-json-input-ended-unexpectedly-p (s)
  "True when JSON text S fails with an unexpected EOF (matching PG 17.12
jsonapi.c detail \"The input string ended unexpectedly.\") rather than a
syntax error before end-of-input."
  (let ((n (length s))
        (i 0))
    (labels ((ws ()
               (loop while (and (< i n)
                                (let ((c (char s i)))
                                  (or (char= c #\Space) (char= c #\Tab)
                                      (char= c #\Newline) (char= c #\Return))))
                     do (incf i)))
             (eof-fail () (throw 'json-eof t))
             (syn-fail () (throw 'json-eof nil))
             (parse-str ()
               (when (>= i n) (eof-fail))
               (unless (char= (char s i) #\") (syn-fail))
               (incf i)
               (loop
                 (when (>= i n) (eof-fail))
                 (let ((c (char s i)))
                   (cond
                     ((char= c #\") (incf i) (return))
                     ((char= c #\\)
                      (incf i)
                      (when (>= i n) (eof-fail))
                      (let ((ec (char s i)))
                        (cond
                          ((member ec '(#\" #\\ #\/ #\b #\f #\n #\r #\t))
                           (incf i))
                          ((char= ec #\u)
                           (incf i)
                           (dotimes (k 4)
                             (when (>= i n) (eof-fail))
                             (unless (digit-char-p (char s i) 16) (syn-fail))
                             (incf i)))
                          (t (syn-fail)))))
                     ((< (char-code c) 32) (syn-fail))
                     (t (incf i))))))
             (parse-lit (lit)
               (dotimes (k (length lit))
                 (when (>= i n) (syn-fail))
                 (unless (char= (char s i) (char lit k)) (syn-fail))
                 (incf i)))
             (parse-num ()
               (when (and (< i n) (char= (char s i) #\-)) (incf i))
               (when (>= i n) (syn-fail))
               (cond
                 ((char= (char s i) #\0) (incf i))
                 ((and (char>= (char s i) #\1) (char<= (char s i) #\9))
                  (incf i)
                  (loop while (and (< i n) (digit-char-p (char s i))) do (incf i)))
                 (t (syn-fail)))
               (when (and (< i n) (char= (char s i) #\.))
                 (incf i)
                 (let ((ds i))
                   (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
                   (when (= i ds) (syn-fail))))
               (when (and (< i n) (let ((c (char s i))) (or (char= c #\e) (char= c #\E))))
                 (incf i)
                 (when (and (< i n) (let ((c (char s i))) (or (char= c #\+) (char= c #\-))))
                   (incf i))
                 (let ((ds i))
                   (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
                   (when (= i ds) (syn-fail)))))
             (parse-val (depth)
               (when (> depth 500) (syn-fail))
               (ws)
               (when (>= i n) (eof-fail))
               (let ((c (char s i)))
                 (cond
                   ((char= c #\{)
                    (incf i) (ws)
                    (when (>= i n) (eof-fail))
                    (if (char= (char s i) #\})
                        (incf i)
                        (loop
                          (ws)
                          (when (>= i n) (eof-fail))
                          (parse-str)
                          (ws)
                          (when (>= i n) (eof-fail))
                          (unless (char= (char s i) #\:) (syn-fail))
                          (incf i)
                          (parse-val (1+ depth))
                          (ws)
                          (when (>= i n) (eof-fail))
                          (cond
                            ((char= (char s i) #\,) (incf i))
                            ((char= (char s i) #\}) (incf i) (return))
                            (t (syn-fail))))))
                   ((char= c #\[)
                    (incf i) (ws)
                    (when (>= i n) (eof-fail))
                    (if (char= (char s i) #\])
                        (incf i)
                        (loop
                          (parse-val (1+ depth))
                          (ws)
                          (when (>= i n) (eof-fail))
                          (cond
                            ((char= (char s i) #\,) (incf i))
                            ((char= (char s i) #\]) (incf i) (return))
                            (t (syn-fail))))))
                   ((char= c #\") (parse-str))
                   ((char= c #\t) (parse-lit "true"))
                   ((char= c #\f) (parse-lit "false"))
                   ((char= c #\n) (parse-lit "null"))
                   (t (parse-num))))))
      (catch 'json-eof
        (parse-val 0)
        nil))))

(defun %pg-json-error-detail (s code)
  (when (and code (string= code "22P02")
             (%pg-json-input-ended-unexpectedly-p s))
    "The input string ended unexpectedly."))

(defun %pg-validate-input-error-info (s raw-ty)
  "Validate S against PostgreSQL type string RAW-TY using Arterial's own type
parsers/validators.  Returns (VALUES NIL NIL NIL) when valid, or
(VALUES SQLSTATE MESSAGE DETAIL) when input parsing fails.  Invalid type names
and invalid type modifiers signal SQL-RUNTIME-ERROR directly, matching PG 17."
  (multiple-value-bind (norm typmods arr-suffix)
      (%extra-pg-parse-type-typmod raw-ty)
    (when arr-suffix
      (if (fboundp '%pg-cast-array)
          (let* ((base-canon (cond ((string= norm "time with time zone") "timetz")
                                   ((string= norm "time without time zone") "time")
                                   ((string= norm "timestamp with time zone") "timestamptz")
                                   ((string= norm "timestamp without time zone") "timestamp")
                                   (t norm)))
                 (arr-ty (if typmods
                             (format nil "~A(~{~D~^,~})[]" base-canon typmods)
                             (concatenate 'string base-canon "[]"))))
            (return-from %pg-validate-input-error-info
              (multiple-value-bind (code msg unknown-p)
                  (handler-case
                      (multiple-value-bind (_ handled)
                          (%pg-cast-array s arr-ty)
                        (declare (ignore _))
                        (if handled
                            (values nil nil nil)
                            (values nil nil t)))
                    (sql-runtime-error (c)
                      (values (asql-error-code c) (asql-error-message c) nil)))
                (if unknown-p
                    (error 'sql-runtime-error :code "42704"
                           :message (format nil "type \"~A\" does not exist" raw-ty))
                    (values code msg)))))
          (error 'sql-runtime-error :code "42704"
                 :message (format nil "type \"~A\" does not exist" raw-ty))))
    (flet ((catch-err (thunk)
             (handler-case (progn (funcall thunk) (values nil nil))
               (sql-runtime-error (c)
                 (values (asql-error-code c) (asql-error-message c))))))
      (cond
        ((member norm '("bool" "boolean") :test #'string=)
         (when typmods
           (error 'sql-runtime-error :code "22023"
                  :message "type modifier is not allowed for type \"boolean\""))
         (catch-err (lambda () (pg-parse-boolean s))))
        ((member norm '("int2" "smallint") :test #'string=)
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
         (catch-err (lambda () (pg-int-cast-result (pg-parse-integer s "smallint") "INT2"))))
        ((member norm '("int4" "int" "integer") :test #'string=)
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
         (catch-err (lambda () (pg-int-cast-result (pg-parse-integer s "integer") "INT4"))))
        ((member norm '("int8" "bigint") :test #'string=)
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
         (catch-err (lambda () (pg-int-cast-result (pg-parse-integer s "bigint") "INT8"))))
        ((member norm '("float4" "real") :test #'string=)
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
         (catch-err (lambda () (pg-coerce-float4 (pg-parse-float s "real") s))))
        ((member norm '("float8" "float" "double precision") :test #'string=)
         (when (and typmods (string/= norm "float"))
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
         (catch-err (lambda () (pg-parse-float s "double precision"))))
        ((member norm '("numeric" "decimal") :test #'string=)
         (when typmods
           (when (> (length typmods) 2)
             (error 'sql-runtime-error :code "22023"
                    :message "NUMERIC type modifier takes at most 2 arguments"))
           (let ((p (first typmods)))
             (when (or (< p 1) (> p 1000))
               (error 'sql-runtime-error :code "22023"
                      :message (format nil "NUMERIC precision ~D must be between 1 and 1000" p)))))
         (catch-err
           (lambda ()
             (%extra-pg-valid-numeric-p s)
             (when (and typmods
                        (not (%extra-pg-numeric-fits-typmod-p s (first typmods)
                                                              (or (second typmods) 0))))
               (error 'sql-runtime-error :code "22003"
                      :message "numeric field overflow")))))
        ((member norm '("varchar" "character varying" "char" "character" "bpchar")
                 :test #'string=)
         (when typmods
           (when (> (length typmods) 1)
             (error 'sql-runtime-error :code "22023"
                    :message (format nil "type modifier for ~A takes 1 argument" norm)))
           (when (< (first typmods) 1)
             (let ((disp (cond ((member norm '("varchar" "character varying") :test #'string=) "varchar")
                               (t "char"))))
               (error 'sql-runtime-error :code "22023"
                      :message (format nil "length for type ~A must be at least 1" disp)))))
         (cond
           ((find (code-char 0) s)
            (values "22021" "invalid byte sequence for encoding \"UTF8\": 0x00"))
           ((and typmods (> (length (string-right-trim '(#\Space) s)) (first typmods)))
            (values "22001"
                    (format nil "value too long for type ~A(~D)"
                            (if (member norm '("varchar" "character varying") :test #'string=)
                                "character varying" "character")
                            (first typmods))))
           (t (values nil nil))))
        ((member norm '("text" "name") :test #'string=)
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message (format nil "type modifier is not allowed for type \"~A\"" norm)))
         (if (find (code-char 0) s)
             (values "22021" "invalid byte sequence for encoding \"UTF8\": 0x00")
             (values nil nil)))
        ((string= norm "bytea")
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message "type modifier is not allowed for type \"bytea\""))
         (catch-err (lambda () (pg-parse-bytea s))))
        ((string= norm "json")
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message "type modifier is not allowed for type \"json\""))
         (multiple-value-bind (code msg)
             (catch-err
               (lambda ()
                 (let ((*json-pg-strict-unicode* nil))
                   (json-parse-document s))))
           (values code msg (%pg-json-error-detail s code))))
        ((string= norm "jsonb")
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message "type modifier is not allowed for type \"jsonb\""))
         (multiple-value-bind (code msg)
             (catch-err (lambda () (%pg-jsonb-parse s "jsonb")))
           (values code msg (%pg-json-error-detail s code))))
        ((member norm '("timetz" "time with time zone") :test #'string=)
         (when typmods
           (when (or (> (length typmods) 1) (< (first typmods) 0))
             (error 'sql-runtime-error :code "22023"
                    :message "invalid type modifier for time with time zone")))
         (catch-err (lambda () (%extra-pg-valid-timetz-p s))))
        ((member norm '("time" "time without time zone") :test #'string=)
         (when typmods
           (when (or (> (length typmods) 1) (< (first typmods) 0))
             (error 'sql-runtime-error :code "22023"
                    :message "invalid type modifier for time")))
         (catch-err (lambda () (%extra-pg-valid-time-part-p s))))
        ((string= norm "interval")
         (if (fboundp '%pg-parse-and-format-interval)
             (catch-err (lambda () (%pg-parse-and-format-interval s)))
             (values "22007" (format nil "invalid input syntax for type interval: \"~A\"" s))))
        ((string= norm "date")
         (when typmods
           (error 'sql-runtime-error :code "42601"
                  :message "type modifier is not allowed for type \"date\""))
         (catch-err (lambda () (%extra-pg-valid-date-p s))))
        ((member norm '("timestamp" "timestamptz"
                        "timestamp without time zone" "timestamp with time zone")
                 :test #'string=)
         (when typmods
           (when (or (> (length typmods) 1) (< (first typmods) 0))
             (error 'sql-runtime-error :code "22023"
                    :message "invalid type modifier for timestamp")))
         (catch-err (lambda () (%extra-pg-valid-timestamp-p s))))
        (t
         (error 'sql-runtime-error :code "42704"
                :message (format nil "type \"~A\" does not exist" raw-ty)))))))

(defun %tvf-eval-pg-input-error-info (args ec)
  "Evaluate pg_input_error_info(string, type) in FROM.
Returns one row with PG 17 columns (message, detail, hint, sql_error_code)."
  (%tvf-expect-arity "pg_input_error_info" args 2)
  (let ((cols '("message" "detail" "hint" "sql_error_code"))
        (val-arg (eval-expr (first args) ec))
        (ty-arg (eval-expr (second args) ec)))
    (if (or (sql-null-p val-arg) (sql-null-p ty-arg))
        (values cols (list (vector +sql-null+ +sql-null+ +sql-null+ +sql-null+)))
        (multiple-value-bind (code msg detail)
            (%pg-validate-input-error-info (sql-to-text val-arg) (sql-to-text ty-arg))
          (if (null code)
              (values cols (list (vector +sql-null+ +sql-null+ +sql-null+ +sql-null+)))
              (values cols (list (vector (or msg +sql-null+)
                                         (or detail +sql-null+)
                                         +sql-null+
                                         code))))))))

(defun %select-exec-tvf (ref db params outers)
  "Execute a `tvf-ref' AST node and return an RSource."
  (let* ((schema (tvf-ref-schema ref))
         (fname (string-downcase (tvf-ref-name ref)))
         (args (tvf-ref-args ref))
         (ec (make-ectx :frame (make-rowframe :groups nil)
                        :outers outers :db db :params params)))
    (when (and schema (not (or (string-equal schema "pg_catalog")
                               (string-equal schema "public"))))
      (error 'sql-runtime-error :code "42883"
             :message (format nil "function ~A.~A() does not exist" schema fname)))
    (multiple-value-bind (base-cols rows)
        (cond
          ((string= fname "generate_series")
           (%tvf-eval-generate-series args ec))
          ((string= fname "unnest")
           (%tvf-eval-unnest args ec))
          ((string= fname "string_to_table")
           (%tvf-eval-string-to-table args ec))
          ((and (postgres-dialect-p) (string= fname "regexp_split_to_table"))
           (%tvf-eval-regexp-split-to-table args ec))
          ((and (postgres-dialect-p) (string= fname "pg_input_error_info"))
           (%tvf-eval-pg-input-error-info args ec))
          ;; json_* record helpers
          ((string= fname "json_populate_record")
           (%tvf-expect-arity fname args 2)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref t (first args) db)
             (let* ((base-row (%tvf-eval-populate-base-row (first args) ec))
                    (doc (eval-expr (second args) ec)))
               (values names (list (%pg-json-populate-record-row base-row doc specs))))))
          ((string= fname "json_populate_recordset")
           (%tvf-expect-arity fname args 2)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref t (first args) db)
             (let* ((base-row (%tvf-eval-populate-base-row (first args) ec))
                    (doc (eval-expr (second args) ec)))
               (values names (%pg-json-populate-recordset-rows base-row doc specs)))))
          ((string= fname "json_to_record")
           (%tvf-expect-arity fname args 1)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref nil nil db)
             (let ((doc (eval-expr (first args) ec)))
               (values names (list (%pg-json-to-record-row doc specs))))))
          ((string= fname "json_to_recordset")
           (%tvf-expect-arity fname args 1)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref nil nil db)
             (let ((doc (eval-expr (first args) ec)))
               (values names (%pg-json-to-recordset-rows doc specs)))))
          ((string= fname "json_each")
           (%tvf-expect-arity fname args 1)
           (values '("key" "value") (%pg-json-each-rows (eval-expr (first args) ec) nil)))
          ((string= fname "json_each_text")
           (%tvf-expect-arity fname args 1)
           (values '("key" "value") (%pg-json-each-rows (eval-expr (first args) ec) t)))
          ((string= fname "json_array_elements")
           (%tvf-expect-arity fname args 1)
           (values '("value") (%pg-json-array-elements-rows (eval-expr (first args) ec) nil)))
          ((string= fname "json_array_elements_text")
           (%tvf-expect-arity fname args 1)
           (values '("value") (%pg-json-array-elements-rows (eval-expr (first args) ec) t)))
          ((string= fname "json_object_keys")
           (%tvf-expect-arity fname args 1)
           (values '("json_object_keys") (%pg-json-object-keys-rows (eval-expr (first args) ec))))
          ;; jsonb_* record helpers
          ((string= fname "jsonb_populate_record")
           (%tvf-expect-arity fname args 2)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref t (first args) db)
             (let* ((base-row (%tvf-eval-populate-base-row (first args) ec))
                    (doc (eval-expr (second args) ec)))
               (values names (list (%pg-jsonb-populate-record-row base-row doc specs))))))
          ((string= fname "jsonb_populate_recordset")
           (%tvf-expect-arity fname args 2)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref t (first args) db)
             (let* ((base-row (%tvf-eval-populate-base-row (first args) ec))
                    (doc (eval-expr (second args) ec)))
               (values names (%pg-jsonb-populate-recordset-rows base-row doc specs)))))
          ((string= fname "jsonb_to_record")
           (%tvf-expect-arity fname args 1)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref nil nil db)
             (let ((doc (eval-expr (first args) ec)))
               (values names (list (%pg-jsonb-to-record-row doc specs))))))
          ((string= fname "jsonb_to_recordset")
           (%tvf-expect-arity fname args 1)
           (multiple-value-bind (specs names)
               (%tvf-resolve-record-specs ref nil nil db)
             (let ((doc (eval-expr (first args) ec)))
               (values names (%pg-jsonb-to-recordset-rows doc specs)))))
          ((string= fname "jsonb_each")
           (%tvf-expect-arity fname args 1)
           (values '("key" "value") (%pg-jsonb-each-rows (eval-expr (first args) ec) nil)))
          ((string= fname "jsonb_each_text")
           (%tvf-expect-arity fname args 1)
           (values '("key" "value") (%pg-jsonb-each-rows (eval-expr (first args) ec) t)))
          ((string= fname "jsonb_array_elements")
           (%tvf-expect-arity fname args 1)
           (values '("value") (%pg-jsonb-array-elements-rows (eval-expr (first args) ec) nil)))
          ((string= fname "jsonb_array_elements_text")
           (%tvf-expect-arity fname args 1)
           (values '("value") (%pg-jsonb-array-elements-rows (eval-expr (first args) ec) t)))
          ((string= fname "jsonb_object_keys")
           (%tvf-expect-arity fname args 1)
           (values '("jsonb_object_keys") (%pg-jsonb-object-keys-rows (eval-expr (first args) ec))))
          (t
           (error 'sql-unsupported-error
                  :message (format nil "table-valued function ~A() in FROM is not supported" fname))))
      (%tvf-apply-ordinality-and-aliases ref base-cols rows))))

(defun %from-has-explicit-lateral-p (ref)
  "True when FROM subtree REF explicitly specifies LATERAL."
  (cond
    ((null ref) nil)
    ((tvf-ref-p ref) (and (tvf-ref-lateral ref) t))
    ((subquery-ref-p ref) (and (subquery-ref-lateral ref) t))
    ((join-ref-p ref)
     (or (%from-has-explicit-lateral-p (join-ref-left ref))
         (%from-has-explicit-lateral-p (join-ref-right ref))))
    (t nil)))

(defun %expr-refs-groups-p (expr groups)
  "True when EXPR references any table alias or column name present in GROUPS."
  (cond
    ((null expr) nil)
    ((col-expr-p expr)
     (let ((tbl (col-expr-table expr))
           (nm (col-expr-name expr)))
       (if tbl
           (and (find tbl groups :key #'car :test #'string-equal) t)
           (and (some (lambda (g) (find nm (cdr g) :test #'string-equal)) groups) t))))
    ((binary-expr-p expr)
     (or (%expr-refs-groups-p (binary-expr-left expr) groups)
         (%expr-refs-groups-p (binary-expr-right expr) groups)))
    ((unary-expr-p expr)
     (%expr-refs-groups-p (unary-expr-arg expr) groups))
    ((cast-expr-p expr)
     (%expr-refs-groups-p (cast-expr-arg expr) groups))
    ((func-expr-p expr)
     (some (lambda (a) (%expr-refs-groups-p a groups)) (func-expr-args expr)))
    ((case-expr-p expr)
     (or (%expr-refs-groups-p (case-expr-operand expr) groups)
         (some (lambda (br)
                 (or (%expr-refs-groups-p (car br) groups)
                     (%expr-refs-groups-p (cdr br) groups)))
               (case-expr-whens expr))
         (%expr-refs-groups-p (case-expr-else expr) groups)))
    ((is-null-expr-p expr)
     (%expr-refs-groups-p (is-null-expr-arg expr) groups))
    ((like-expr-p expr)
     (or (%expr-refs-groups-p (like-expr-arg expr) groups)
         (%expr-refs-groups-p (like-expr-pattern expr) groups)
         (%expr-refs-groups-p (like-expr-escape expr) groups)))
    ((between-expr-p expr)
     (or (%expr-refs-groups-p (between-expr-arg expr) groups)
         (%expr-refs-groups-p (between-expr-low expr) groups)
         (%expr-refs-groups-p (between-expr-high expr) groups)))
    ((in-expr-p expr)
     (or (%expr-refs-groups-p (in-expr-arg expr) groups)
         (some (lambda (it) (%expr-refs-groups-p it groups)) (in-expr-items expr))))
    (t nil)))

(defun %from-refs-groups-p (ref groups)
  "True when any TVF argument expression in REF references GROUPS."
  (cond
    ((null ref) nil)
    ((tvf-ref-p ref)
     (some (lambda (a) (%expr-refs-groups-p a groups)) (tvf-ref-args ref)))
    ((join-ref-p ref)
     (or (%from-refs-groups-p (join-ref-left ref) groups)
         (%from-refs-groups-p (join-ref-right ref) groups)))
    (t nil)))

(defun %tvf-static-out-groups (ref db)
  "Derive output GROUPS for FROM node REF statically without evaluating RHS
expressions (used for empty-left LATERAL schema discovery)."
  (cond
    ((tvf-ref-p ref)
     (let* ((schema (tvf-ref-schema ref))
            (fname (string-downcase (tvf-ref-name ref)))
            (args (tvf-ref-args ref)))
       (when (and schema (not (or (string-equal schema "pg_catalog")
                                  (string-equal schema "public"))))
         (error 'sql-runtime-error :code "42883"
                :message (format nil "function ~A.~A() does not exist" schema fname)))
       (let ((base-cols
               (cond
                 ((string= fname "generate_series")
                  (unless (or (= (length args) 2) (= (length args) 3))
                    (error 'sql-runtime-error :code "42883"
                           :message (format nil "function generate_series with ~D arguments does not exist" (length args))))
                  '("generate_series"))
                 ((string= fname "unnest")
                  (when (zerop (length args))
                    (error 'sql-runtime-error :code "42883"
                           :message "function unnest() does not exist"))
                  (make-list (length args) :initial-element "unnest"))
                 ((string= fname "string_to_table")
                  (unless (or (= (length args) 2) (= (length args) 3))
                    (error 'sql-runtime-error :code "42883"
                           :message (format nil "function string_to_table with ~D arguments does not exist" (length args))))
                  '("string_to_table"))
                 ((and (postgres-dialect-p) (string= fname "regexp_split_to_table"))
                  (unless (or (= (length args) 2) (= (length args) 3))
                    (error 'sql-runtime-error :code "42883"
                           :message (format nil "function regexp_split_to_table with ~D arguments does not exist" (length args))))
                  '("regexp_split_to_table"))
                 ((and (postgres-dialect-p) (string= fname "pg_input_error_info"))
                  (%tvf-expect-arity fname args 2)
                  '("message" "detail" "hint" "sql_error_code"))
                 ((member fname '("json_populate_record" "json_populate_recordset"
                                  "jsonb_populate_record" "jsonb_populate_recordset")
                          :test #'string=)
                  (%tvf-expect-arity fname args 2)
                  (nth-value 1 (%tvf-resolve-record-specs ref t (first args) db)))
                 ((member fname '("json_to_record" "json_to_recordset"
                                  "jsonb_to_record" "jsonb_to_recordset")
                          :test #'string=)
                  (%tvf-expect-arity fname args 1)
                  (nth-value 1 (%tvf-resolve-record-specs ref nil nil db)))
                 ((member fname '("json_each" "json_each_text"
                                  "jsonb_each" "jsonb_each_text")
                          :test #'string=)
                  (%tvf-expect-arity fname args 1)
                  '("key" "value"))
                 ((member fname '("json_array_elements" "json_array_elements_text"
                                  "jsonb_array_elements" "jsonb_array_elements_text")
                          :test #'string=)
                  (%tvf-expect-arity fname args 1)
                  '("value"))
                 ((member fname '("json_object_keys" "jsonb_object_keys")
                          :test #'string=)
                  (%tvf-expect-arity fname args 1)
                  (list fname))
                 (t
                  (error 'sql-unsupported-error
                         :message (format nil "table-valued function ~A() in FROM is not supported" fname))))))
         (rsource-groups (%tvf-apply-ordinality-and-aliases ref base-cols nil)))))
    ((subquery-ref-p ref)
     (multiple-value-bind (subq col-aliases wrapped-p)
         (%pg-unwrap-col-alias-subquery (subquery-ref-query ref))
       (let* ((cv (%subquery-stmt-outcols subq))
              (alias (subquery-ref-alias ref))
              (out-cols (cond
                          ((null cv) (vector))
                          (wrapped-p (%pg-apply-subquery-col-aliases cv col-aliases alias))
                          (t (vec-copy cv)))))
         (list (cons alias out-cols)))))
    ((join-ref-p ref)
     (let ((gs (append (%tvf-static-out-groups (join-ref-left ref) db)
                       (%tvf-static-out-groups (join-ref-right ref) db)))
           (ua (%join-ref-using-alias-safe ref)))
       (if (and (postgres-dialect-p) ua (null (join-ref-using ref)))
           (nth-value 1 (%collapse-paren-join-alias nil gs ua))
           gs)))
    ((table-ref-p ref)
     (let* ((name (table-ref-name ref))
            (schema (asql.sql::table-ref-schema ref))
            (alias (or (table-ref-alias ref) name))
            (cte (and (pg-real-schema-name-p schema) (cte-lookup name))))
       (if cte
           (list (cons alias (vec-copy (car cte))))
           (multiple-value-bind (kind obj) (relation-resolve db schema name)
             (cond
               ((eq kind :table)
                (list (cons alias (table-col-name-vec obj))))
               (t
                (prepare-from ref db nil nil)))))))
    (t nil)))

(defun %build-using-eq-expr (lgroups rgroups using)
  "Build equality conjunction expression for JOIN ... USING / NATURAL JOIN."
  (let ((eqs nil))
    (dolist (col using)
      (let ((lg (find-if (lambda (g) (find col (cdr g) :test #'string=)) lgroups))
            (rg (find-if (lambda (g) (find col (cdr g) :test #'string=)) rgroups)))
        (unless (and lg rg)
          (error 'sql-runtime-error :code "42703"
                 :message (format nil "column \"~A\" specified in USING clause does not exist in both tables" col)))
        (push (make-binary-expr
               :op :eq
               :left (make-col-expr :table (car lg) :name col)
               :right (make-col-expr :table (car rg) :name col))
              eqs)))
    (when eqs
      (reduce (lambda (a b)
                (make-binary-expr :op :and :left a :right b))
              (nreverse eqs)))))

(defvar *query-using-alias-groups* nil
  "List of synthetic JOIN ... USING (...) AS alias group conses created during
the current EXEC-SELECT-SIMPLE call, excluded from unqualified `*' expansion.")

(defvar *query-paren-join-alias-groups* nil
  "List of collapsed non-USING parenthesized join alias group conses created
during the current EXEC-SELECT-SIMPLE call, tracked for PostgreSQL 42702
duplicate-column ambiguity checks.")

(defun %join-ref-using-alias-safe (ref)
  "Return the USING alias of JOIN-REF REF when present, guarded for pre-merge
ASTs lacking ASQL.SQL::JOIN-REF-USING-ALIAS."
  (and (join-ref-p ref)
       (fboundp 'asql.sql::join-ref-using-alias)
       (funcall 'asql.sql::join-ref-using-alias ref)))

(defun %paren-join-alias-ref-p (ref)
  "True in PostgreSQL mode when REF is a non-USING JOIN-REF carrying a
parenthesized join alias (S273 sets JOIN-REF-USING-ALIAS on
`(t1 JOIN t2 ON ...) AS tx' with USING NIL)."
  (and (postgres-dialect-p)
       (join-ref-p ref)
       (not (null (%join-ref-using-alias-safe ref)))
       (null (join-ref-using ref))))

(defun %from-has-paren-join-alias-p (ref)
  "True when FROM subtree REF contains any non-USING parenthesized join alias."
  (and (join-ref-p ref)
       (or (%paren-join-alias-ref-p ref)
           (%from-has-paren-join-alias-p (join-ref-left ref))
           (%from-has-paren-join-alias-p (join-ref-right ref)))))

(defun %from-has-using-alias-p (ref)
  "True when FROM subtree REF contains a JOIN ... USING (...) AS alias or a
non-USING parenthesized join alias."
  (and (join-ref-p ref)
       (or (not (null (%join-ref-using-alias-safe ref)))
           (%from-has-using-alias-p (join-ref-left ref))
           (%from-has-using-alias-p (join-ref-right ref)))))

(defun %collect-paren-join-hidden-aliases (ref)
  "Collect inner relation/alias names hidden by non-USING parenthesized join
aliases in FROM subtree REF (without hiding each node's own outer alias)."
  (let ((hidden nil))
    (labels ((add-all-inner (r)
               (cond
                 ((null r) nil)
                 ((table-ref-p r)
                  (let ((al (or (table-ref-alias r) (table-ref-name r))))
                    (when al (pushnew al hidden :test #'string=))))
                 ((subquery-ref-p r)
                  (let ((al (subquery-ref-alias r)))
                    (when al (pushnew al hidden :test #'string=))))
                 ((tvf-ref-p r)
                  (let ((al (or (tvf-ref-alias r) (tvf-ref-name r))))
                    (when al (pushnew al hidden :test #'string=))))
                 ((join-ref-p r)
                  (let ((ua (%join-ref-using-alias-safe r)))
                    (when ua (pushnew ua hidden :test #'string=)))
                  (add-all-inner (join-ref-left r))
                  (add-all-inner (join-ref-right r)))))
             (walk (r)
               (when (join-ref-p r)
                 (if (%paren-join-alias-ref-p r)
                     (progn
                       (add-all-inner (join-ref-left r))
                       (add-all-inner (join-ref-right r)))
                     (progn
                       (walk (join-ref-left r))
                       (walk (join-ref-right r)))))))
      (walk ref))
    hidden))

(defun %group-has-alias-p (tbl groups outers outer-excluded)
  "True when qualifier TBL is visible in GROUPS, OUTERS, or OUTER-EXCLUDED."
  (or (and outer-excluded (string-equal tbl "excluded"))
      (some (lambda (g) (and (car g) (string= (car g) tbl))) groups)
      (some (lambda (f)
              (some (lambda (cg)
                      (and (colgroup-alias cg)
                           (string= (colgroup-alias cg) tbl)))
                    (rowframe-groups f)))
            outers)))

(defun %count-col-in-group (g name)
  "Count occurrences of column NAME in group G (case-sensitive STRING=)."
  (let ((names (cdr g))
        (cnt 0))
    (dotimes (i (length names) cnt)
      (when (string= (aref names i) name)
        (incf cnt)))))

(defun %check-bare-output-alias-match (nm outnames proj &optional (clause-label "ORDER BY"))
  "Check bare root identifier NM against OUTNAMES/PROJ for ORDER BY or DISTINCT ON.
Returns T when NM uniquely resolves to output column(s) (single match or
equivalent expressions), NIL when NM is not in OUTNAMES, and raises 42702 when
multiple non-equivalent output columns share name NM."
  (let ((n (length outnames))
        (first-expr nil)
        (matches 0))
    (dotimes (i n)
      (when (string= (aref outnames i) nm)
        (let ((ex (when proj (car (nth i proj)))))
          (incf matches)
          (cond
            ((= matches 1)
             (setq first-expr ex))
            ((or (null proj) (not (%expr-equiv-p first-expr ex)))
             (error 'sql-runtime-error :code "42702"
                    :message (format nil "~A \"~A\" is ambiguous" clause-label nm)))))))
    (> matches 0)))

(defun %count-logical-unqualified-col-with-pja (groups nm pja-groups ua-groups)
  "Return (values TOTAL SAW-PJA) for unqualified column NM across GROUPS,
collapsing each USING group's own span to 1 logical occurrence without
suppressing sibling joins."
  (let ((stack nil)
        (gi 0))
    (dolist (g groups)
      (cond
        ((and ua-groups (member g ua-groups :test #'eq))
         nil)
        ((using-group-p g)
         (let ((c (%count-col-in-group g nm)))
           (when (> c 0)
             (let* ((span (or (gethash g *using-group-span-map*) gi))
                    (scope-start (max 0 (- gi span))))
               (loop while (and stack (>= (car (first stack)) scope-start))
                     do (pop stack))
               (push (list scope-start 1 nil) stack)))))
        (t
         (let ((c (%count-col-in-group g nm)))
           (push (list gi c (and (> c 0) (member g pja-groups :test #'eq)))
                 stack))))
      (incf gi))
    (let ((total 0)
          (saw-pja nil))
      (dolist (entry stack (values total saw-pja))
        (incf total (second entry))
        (when (third entry)
          (setq saw-pja t))))))

(defun %validate-paren-join-expr (expr groups hidden-aliases outers &optional outer-excluded outnames-for-bare proj-for-bare (clause-label "ORDER BY"))
  "In PostgreSQL mode, reject references to table aliases hidden by a non-USING
parenthesized join alias (42P01) and ambiguous column references involving a
collapsed paren-join alias group (42702)."
  (when (and expr (postgres-dialect-p))
    (let ((pja-groups (when (boundp '*query-paren-join-alias-groups*)
                        *query-paren-join-alias-groups*))
          (ua-groups (when (boundp '*query-using-alias-groups*)
                       *query-using-alias-groups*))
          (skip-root-bare (and outnames-for-bare
                               (col-expr-p expr)
                               (null (col-expr-table expr))
                               (%check-bare-output-alias-match
                                (col-expr-name expr) outnames-for-bare proj-for-bare clause-label))))
      (when (or hidden-aliases pja-groups)
        (walk-expr
         (lambda (e)
           (cond
             ((star-expr-p e)
              (let ((tbl (star-expr-table e)))
                (when (and tbl hidden-aliases
                           (member tbl hidden-aliases :test #'string=)
                           (not (%group-has-alias-p tbl groups outers outer-excluded)))
                  (error 'sql-runtime-error :code "42P01"
                         :message (format nil "invalid reference to FROM-clause entry for table \"~A\"" tbl)))))
             ((col-expr-p e)
              (let ((tbl (col-expr-table e))
                    (nm (col-expr-name e)))
                (cond
                  (tbl
                   (when (and hidden-aliases
                              (member tbl hidden-aliases :test #'string=)
                              (not (%group-has-alias-p tbl groups outers outer-excluded)))
                     (error 'sql-runtime-error :code "42P01"
                            :message (format nil "invalid reference to FROM-clause entry for table \"~A\"" tbl)))
                   (when pja-groups
                     (let ((g (find-if (lambda (grp)
                                         (and (car grp) (string= (car grp) tbl)))
                                       groups)))
                       (when (and g (member g pja-groups :test #'eq)
                                  (> (%count-col-in-group g nm) 1))
                         (error 'sql-runtime-error :code "42702"
                                :message (format nil "column reference \"~A\" is ambiguous" nm))))))
                  ((and pja-groups
                        (not (and skip-root-bare (eq e expr))))
                   (multiple-value-bind (total saw-pja)
                       (%count-logical-unqualified-col-with-pja groups nm pja-groups ua-groups)
                     (when (and saw-pja (> total 1))
                       (error 'sql-runtime-error :code "42702"
                              :message (format nil "column reference \"~A\" is ambiguous" nm))))))))))
         expr)))))

(defun %collapse-paren-join-alias (rows groups alias)
  "Collapse join output GROUPS and ROWS into a single visible group
(ALIAS . #(col1 col2 ...)), hiding all inner table/join aliases.
Preserves merged USING column order and omits synthetic USING-alias groups
when present; zero-copy for plain non-USING joins."
  (let* ((star-groups (%mask-using-alias-groups groups))
         (has-using (some #'using-group-p groups))
         (masked-p (not (eq star-groups groups))))
    (if (and (not has-using) (not masked-p))
        (let ((total 0))
          (dolist (g groups)
            (incf total (length (cdr g))))
          (let ((out-names (make-array total))
                (pos 0))
            (dolist (g groups)
              (let* ((names (cdr g))
                     (n (length names)))
                (dotimes (i n)
                  (setf (aref out-names pos) (aref names i))
                  (incf pos))))
            (let ((ag (cons alias out-names)))
              (when (boundp '*query-paren-join-alias-groups*)
                (push ag *query-paren-join-alias-groups*))
              (values rows (list ag)))))
        (let* ((proj (expand-projection
                      (list (make-select-item :expr (make-star-expr :table nil)))
                      star-groups))
               (ncols (length proj))
               (out-names (make-array ncols))
               (ng (length groups))
               (g-offs (make-array ng :initial-element 0))
               (flat-idxs (make-array ncols :initial-element 0)))
          (let ((off 0) (gi 0))
            (dolist (g groups)
              (setf (aref g-offs gi) off)
              (incf off (length (cdr g)))
              (incf gi)))
          (let ((k 0))
            (dolist (p proj)
              (let ((node (car p)))
                (setf (aref out-names k) (cdr p)
                      (aref flat-idxs k) (+ (aref g-offs (colref-node-gi node))
                                            (colref-node-ci node)))
                (incf k))))
          (let ((new-rows nil))
            (dolist (r rows)
              (let ((nr (make-array ncols)))
                (dotimes (k ncols)
                  (setf (aref nr k) (aref r (aref flat-idxs k))))
                (push nr new-rows)))
            (let ((ag (cons alias out-names)))
              (when (boundp '*query-paren-join-alias-groups*)
                (push ag *query-paren-join-alias-groups*))
              (values (nreverse new-rows) (list ag))))))))

(defun %attach-using-alias-group (rows groups using-alias using)
  "Append a synthetic group (USING-ALIAS . #(using...)) mirroring the coalesced
USING group appended by ADD-USING-GROUP, and register it in
*QUERY-USING-ALIAS-GROUPS* so unqualified `*' expansion skips it."
  (when (and using-alias using)
    ;; PostgreSQL 42712: USING alias may not collide with any table/alias
    ;; already visible in the joined left/right inputs.
    (dolist (g groups)
      (when (and (car g)
                 (not (using-group-p g))
                 (string-equal (car g) using-alias))
        (error 'sql-runtime-error :code "42712"
               :message (format nil "table name \"~A\" specified more than once"
                                using-alias))))
    (let ((ugrp (car (last groups))))
      (unless (and ugrp (using-group-p ugrp))
        (return-from %attach-using-alias-group (values rows groups)))
      (let* ((u-names (cdr ugrp))
             (nu (length u-names))
             (base-offset (reduce #'+ (butlast groups)
                                  :key (lambda (g) (length (cdr g)))
                                  :initial-value 0))
             (new-rows nil)
             (alias-grp (cons using-alias (vec-copy u-names))))
        (dolist (row rows)
          (let ((av (make-array nu)))
            (dotimes (i nu)
              (setf (aref av i) (aref row (+ base-offset i))))
            (push (concat-rows row av) new-rows)))
        (when (boundp '*query-using-alias-groups*)
          (push alias-grp *query-using-alias-groups*))
        (values (nreverse new-rows)
                (append groups (list alias-grp)))))))

(defun %mask-using-alias-groups (groups)
  "Return a copy of GROUPS with synthetic JOIN ... USING alias groups replaced
by empty *USING-GROUP-ALIAS* placeholders, preserving group indices and
*USING-GROUP-SPAN-MAP* spans for unqualified `*' expansion."
  (if (and (boundp '*query-using-alias-groups*) *query-using-alias-groups*)
      (mapcar (lambda (g)
                (if (member g *query-using-alias-groups* :test #'eq)
                    (cons *using-group-alias* #())
                    g))
              groups)
      groups))

(defun %expand-projection-smart (items groups orig-map)
  "Expand projection ITEMS over GROUPS, skipping synthetic USING-alias groups
only for unqualified `*' while keeping them visible for `alias.*', and
excluding implicit rowid columns when ORIG-MAP is non-empty."
  (let ((star-groups (%mask-using-alias-groups groups))
        (has-orig (and orig-map (> (hash-table-count orig-map) 0))))
    (if (eq star-groups groups)
        (if has-orig
            (%expand-projection-excluding-rowid items groups orig-map)
            (expand-projection items groups))
        (let ((out nil))
          (dolist (it items (nreverse out))
            (let* ((e (select-item-expr it))
                   (eff-groups (if (and (star-expr-p e) (null (star-expr-table e)))
                                   star-groups
                                   groups))
                   (part (if has-orig
                             (%expand-projection-excluding-rowid (list it) eff-groups orig-map)
                             (expand-projection (list it) eff-groups))))
              (dolist (p part)
                (push p out))))))))

(defun %select-build-lateral-join (jtype l rref on using natural db params outers &optional using-alias hidden-aliases)
  "Nested-loop execution for LATERAL (or implicitly lateral TVF) right side RREF."
  (when (member jtype '(:right :full))
    (error 'sql-runtime-error :code "42P10"
           :message "invalid reference to FROM-clause entry in RIGHT/FULL JOIN LATERAL"))
  (let* ((lgroups (rsource-groups l))
         (lrows (rsource-rows l))
         (lwidth (rsource-width l))
         (lframe (make-reusable-frame lgroups))
         (row-outers (cons lframe outers))
         (rgroups nil)
         (rwidth 0)
         (orig-using using)
         (eff-using using)
         (eff-on on)
         (comb-groups nil)
         (cframe nil)
         (cec nil)
         (c-on nil)
         (acc nil))
    (flet ((init-right (groups-in width-in)
             (unless rgroups
               (setq rgroups groups-in
                     rwidth width-in
                     comb-groups (append lgroups rgroups))
               (when natural
                 (setq eff-using
                       (natural-join-columns (%strip-rowid-rsource (make-rsource :groups lgroups :rows nil))
                                             (%strip-rowid-rsource (make-rsource :groups rgroups :rows nil)))))
               (when (and (null eff-on) eff-using)
                 (setq eff-on (%build-using-eq-expr lgroups rgroups eff-using)))
               (when (and eff-on (not (eq jtype :cross)))
                 (%validate-paren-join-expr eff-on comb-groups hidden-aliases outers)
                 (setq cframe (make-reusable-frame comb-groups)
                       cec (make-ectx :frame cframe :outers outers :db db :params params)
                       c-on (compile-query-expr eff-on comb-groups db))))))
      (if (null lrows)
          (progn
            (when (and (postgres-dialect-p) (subquery-ref-p rref))
              (let ((sq (subquery-ref-query rref)))
                (when (and (stmt-select-p sq) (null (stmt-select-from sq)))
                  (let ((vis (append lgroups
                                     (mapcan (lambda (f)
                                               (mapcar (lambda (cg)
                                                         (cons (colgroup-alias cg)
                                                               (colgroup-names cg)))
                                                       (rowframe-groups f)))
                                             outers))))
                    (labels ((chk-empty-lat-expr (ex)
                               (when ex
                                 (walk-expr
                                  (lambda (e)
                                    (when (and (col-expr-p e) (col-expr-table e))
                                      (let ((tbl (col-expr-table e))
                                            (nm (col-expr-name e)))
                                        (let ((match-g (find-if (lambda (g)
                                                                  (and (car g) (string= (car g) tbl)))
                                                                vis)))
                                          (cond
                                            ((null match-g)
                                             (error 'sql-runtime-error :code "42P01"
                                                    :message (format nil "missing FROM-clause entry for table \"~A\"" tbl)))
                                            ((and (cdr match-g)
                                                  (not (find nm (cdr match-g) :test #'string=)))
                                             (error 'sql-runtime-error :code "42703"
                                                    :message (format nil "column ~A.~A does not exist" tbl nm))))))))
                                  ex))))
                      (dolist (it (stmt-select-columns sq))
                        (chk-empty-lat-expr (select-item-expr it)))
                      (chk-empty-lat-expr (stmt-select-where sq))
                      (dolist (gb (stmt-select-group-by sq))
                        (chk-empty-lat-expr gb))
                      (chk-empty-lat-expr (stmt-select-having sq))
                      (dolist (d (stmt-select-distinct-on sq))
                        (chk-empty-lat-expr d))
                      (dolist (oi (stmt-select-order-by sq))
                        (chk-empty-lat-expr (order-item-expr oi))))))))
            (let ((sg (%tvf-static-out-groups rref db)))
              (init-right sg (reduce #'+ sg :key (lambda (g) (length (cdr g))) :initial-value 0))))
          (dolist (lr lrows)
            (fill-reusable-frame lframe lr)
            (let* ((r-rs (%select-build-from rref db params row-outers))
                   (matched nil))
              (init-right (rsource-groups r-rs) (rsource-width r-rs))
              (dolist (rr (rsource-rows r-rs))
                (let ((combined (concat-rows lr rr)))
                  (when (or (eq jtype :cross)
                            (null c-on)
                            (progn
                              (fill-reusable-frame cframe combined)
                              (sql-truthy-p (eval-expr c-on cec))))
                    (setq matched t)
                    (push combined acc))))
              (when (and (eq jtype :left) (not matched))
                (push (concat-rows lr (make-array rwidth :initial-element +sql-null+))
                      acc))))))
    (let ((out-rows (nreverse acc))
          (out-groups (append lgroups rgroups)))
      (when eff-using
        (let ((ukeys (using-join-keys (make-rsource :groups lgroups :rows nil)
                                      (make-rsource :groups rgroups :rows nil)
                                      eff-using)))
          (multiple-value-setq (out-rows out-groups)
            (add-using-group out-rows lwidth lgroups rgroups eff-using ukeys))
          (when (and using-alias orig-using)
            (multiple-value-setq (out-rows out-groups)
              (%attach-using-alias-group out-rows out-groups using-alias eff-using)))))
      (when (and (postgres-dialect-p) using-alias (null orig-using))
        (multiple-value-setq (out-rows out-groups)
          (%collapse-paren-join-alias out-rows out-groups using-alias)))
      (make-rsource :groups out-groups
                    :rows out-rows))))

(defun %select-build-from (ref db params outers)
  "Call BUILD-FROM without ever resolving a schema-qualified table reference to a CTE.
Also executes Wave 28 `tvf-ref' and LATERAL joins directly."
  (cond
    ((tvf-ref-p ref)
     (%select-exec-tvf ref db params outers))
    ((and (join-ref-p ref)
          (or (%from-has-tvf-or-lateral-p ref)
              (%inherits-from-has-descendants-p db ref)
              (%from-has-using-alias-p ref)))
     (let* ((lref (join-ref-left ref))
            (rref (join-ref-right ref))
            (jtype (join-ref-type ref))
            (on (join-ref-on ref))
            (orig-using (join-ref-using ref))
            (using orig-using)
            (using-alias (%join-ref-using-alias-safe ref))
            (natural (join-ref-natural ref))
            (child-hidden (nconc (%collect-paren-join-hidden-aliases lref)
                                 (%collect-paren-join-hidden-aliases rref)))
            (l (%select-build-from lref db params outers)))
       (if (and (%from-has-tvf-or-lateral-p rref)
                (or (%from-has-explicit-lateral-p rref)
                    (%from-refs-groups-p rref (rsource-groups l))))
           (%select-build-lateral-join jtype l rref on using natural db params outers using-alias child-hidden)
           ;; Uncorrelated TVF or only left side has TVF/LATERAL; materialize right side independently.
           (let* ((r (%select-build-from rref db params outers))
                  (lgroups (rsource-groups l))
                  (rgroups (rsource-groups r))
                  (groups (append lgroups rgroups))
                  (lrows (rsource-rows l))
                  (rrows (rsource-rows r))
                  (lwidth (rsource-width l))
                  (rwidth (rsource-width r))
                  (ukeys nil)
                  (rows nil))
             (when (and on (not (eq jtype :cross)))
               (%validate-paren-join-expr on groups child-hidden outers))
             (when natural
               (setq using (natural-join-columns (%strip-rowid-rsource l)
                                                 (%strip-rowid-rsource r))))
             (if (eq jtype :cross)
                 (let ((acc nil))
                   (dolist (lr lrows)
                     (dolist (rr rrows) (push (concat-rows lr rr) acc)))
                   (setq rows (nreverse acc)))
                 (progn
                   (when using
                     (setq ukeys (using-join-keys l r using)))
                   (if (and ukeys
                            (not (nocase-join-p on using db))
                            (not (%mixed-affinity-join-p on using lgroups rgroups db)))
                       (setq rows (hash-join-rows lrows rrows ukeys nil groups outers db params
                                                  jtype lwidth rwidth))
                       (let ((eff-on (if (and (null on) using)
                                         (%build-using-eq-expr lgroups rgroups using)
                                         on)))
                         (setq rows (nested-loop-join lrows rrows eff-on groups outers db params
                                                      jtype lwidth rwidth))))))
             (when using
               (unless ukeys
                 (setq ukeys (using-join-keys l r using)))
               (multiple-value-setq (rows groups)
                 (add-using-group rows lwidth lgroups rgroups using ukeys))
               (when (and using-alias orig-using)
                 (multiple-value-setq (rows groups)
                   (%attach-using-alias-group rows groups using-alias using))))
             (when (and (postgres-dialect-p) using-alias (null orig-using))
               (multiple-value-setq (rows groups)
                 (%collapse-paren-join-alias rows groups using-alias)))
             (make-rsource :groups groups :rows rows)))))
    ((null *cte-env*)
     (%select-maybe-union-inherits ref (build-from ref db params outers) db))
    ((table-ref-p ref)
     (if (%table-ref-schema-qualified-p ref)
         (let ((*cte-env* nil))
           (%select-maybe-union-inherits ref (build-from ref db params outers) db))
         (%select-maybe-union-inherits ref (build-from ref db params outers) db)))
    ((join-ref-p ref)
     (multiple-value-bind (q u) (%from-collect-schema-cte-names ref)
       (cond
         ((null q)
          (build-from ref db params outers))
         ((not (some (lambda (nm) (member nm u :test #'string=)) q))
          (if (labels ((has-subq-p (r)
                         (cond ((subquery-ref-p r) t)
                               ((join-ref-p r)
                                (or (has-subq-p (join-ref-left r))
                                    (has-subq-p (join-ref-right r))))
                               (t nil))))
                (has-subq-p ref))
              (build-from (%rewrite-mixed-schema-cte-join ref db) db params outers)
              (let ((*cte-env* (remove-if (lambda (entry)
                                            (member (car entry) q :test #'string=))
                                          *cte-env*)))
                (build-from ref db params outers))))
         (t
          (build-from (%rewrite-mixed-schema-cte-join ref db) db params outers)))))
    (t
     (build-from ref db params outers))))

(defun %subquery-stmt-outcols (sq)
  "Best-effort output column name vector for subquery statement SQ, or NIL."
  (when (stmt-with-p sq)
    (setq sq (stmt-with-query sq)))
  (cond
    ((stmt-select-p sq)
     (let ((items (stmt-select-columns sq)))
       (unless (some (lambda (it) (star-expr-p (select-item-expr it))) items)
         (coerce (mapcar #'select-item-outname items) 'vector))))
    ((and (stmt-setop-p sq) (stmt-select-p (stmt-setop-left sq)))
     (let ((items (stmt-select-columns (stmt-setop-left sq))))
       (unless (some (lambda (it) (star-expr-p (select-item-expr it))) items)
         (coerce (mapcar #'select-item-outname items) 'vector))))
    ((and (stmt-values-p sq) (stmt-values-rows sq))
     (let ((ncols (length (first (stmt-values-rows sq)))))
       (coerce (loop for i from 1 to ncols collect (format nil "column~D" i)) 'vector)))
    (t nil)))

(defun %subquery-from-scope (sub-stmt db cte-scopes)
  "Return (values SCOPE CHILD-CTE-SCOPES) for SUB-STMT where SCOPE is
(ENTRIES . OPAQUE-P) and ENTRIES is a list of (ALIAS . COL-VEC-OR-NIL)."
  (let ((cscopes cte-scopes))
    (when (stmt-with-p sub-stmt)
      (dolist (c (stmt-with-ctes sub-stmt))
        (let* ((nm (string-downcase (cte-def-name c)))
               (explicit (cte-def-columns c))
               (cv (if explicit
                       (coerce (mapcar #'string-downcase explicit) 'vector)
                       (%subquery-stmt-outcols (cte-def-query c)))))
          (push (cons nm cv) cscopes)))
      (setq sub-stmt (stmt-with-query sub-stmt)))
    (unless (stmt-select-p sub-stmt)
      (return-from %subquery-from-scope (values (cons nil t) cscopes)))
    (let ((entries nil)
          (opaque nil))
      (labels ((add-from (ref)
                 (cond
                   ((null ref) nil)
                   ((join-ref-p ref)
                    (let ((ua (%join-ref-using-alias-safe ref)))
                      (if (and (postgres-dialect-p) ua (null (join-ref-using ref)))
                          (let* ((saved entries)
                                 (saved-op opaque)
                                 (child-entries nil)
                                 (child-op nil))
                            (setq entries nil opaque nil)
                            (add-from (join-ref-left ref))
                            (add-from (join-ref-right ref))
                            (setq child-entries (nreverse entries)
                                  child-op opaque
                                  entries saved
                                  opaque saved-op)
                            (if (or child-op
                                    (join-ref-natural ref)
                                    (some (lambda (e) (null (cdr e))) child-entries))
                                (progn
                                  (push (cons ua nil) entries)
                                  (setq opaque t))
                                (let ((total 0))
                                  (dolist (e child-entries)
                                    (incf total (length (cdr e))))
                                  (let ((cv (make-array total))
                                        (pos 0))
                                    (dolist (e child-entries)
                                      (let* ((ecv (cdr e))
                                             (en (length ecv)))
                                        (dotimes (i en)
                                          (setf (aref cv pos) (aref ecv i))
                                          (incf pos))))
                                    (push (cons ua cv) entries)))))
                          (progn
                            (add-from (join-ref-left ref))
                            (add-from (join-ref-right ref))
                            (when (and ua (join-ref-using ref))
                              (push (cons ua (coerce (join-ref-using ref) 'vector)) entries))))))
                   ((table-ref-p ref)
                    (let* ((nm (table-ref-name ref))
                           (sch (asql.sql::table-ref-schema ref))
                           (al (or (table-ref-alias ref) nm))
                           (cte-hit (and (null sch)
                                         (or (assoc nm cscopes :test #'string=)
                                             (let ((ce (assoc nm *cte-env* :test #'string=)))
                                               (when ce (cons nm (cadr ce))))))))
                      (cond
                        (cte-hit
                         (if (cdr cte-hit)
                             (push (cons al (cdr cte-hit)) entries)
                             (progn (push (cons al nil) entries) (setq opaque t))))
                        (t
                         (let ((tbl (find-table db (db-qual-name sch nm))))
                           (if tbl
                               (push (cons al (table-col-name-vec tbl)) entries)
                               (let ((vw (or (and (null sch)
                                                  (asql-db-temp-views db)
                                                  (gethash nm (asql-db-temp-views db)))
                                             (and (asql-db-views db)
                                                  (gethash (db-qual-name sch nm)
                                                           (asql-db-views db))))))
                                 (if (and vw (asql-view-columns vw))
                                     (push (cons al (coerce (asql-view-columns vw) 'vector))
                                           entries)
                                     (progn
                                       (push (cons al nil) entries)
                                       (setq opaque t))))))))))
                   ((subquery-ref-p ref)
                    (let ((al (subquery-ref-alias ref))
                          (cv (%subquery-stmt-outcols (subquery-ref-query ref))))
                      (if cv
                          (push (cons al cv) entries)
                          (progn (push (cons al nil) entries) (setq opaque t)))))
                   (t (setq opaque t)))))
        (add-from (stmt-select-from sub-stmt)))
      (values (cons (nreverse entries) opaque) cscopes))))

(defun %scope-resolve-col (col-expr scope)
  "Non-NIL when COL-EXPR resolves in SCOPE (either (:groups . GROUPS) or
(:scope . (ENTRIES . OPAQUE-P))).  Returns :EXACT or :OPAQUE."
  (let ((tbl (col-expr-table col-expr))
        (nm (col-expr-name col-expr)))
    (if (eq (car scope) :groups)
        (dolist (g (cdr scope) nil)
          (when (and (or (null tbl) (and (car g) (string= tbl (car g))))
                     (find nm (cdr g) :test #'string=))
            (return :exact)))
        (let ((entries (cadr scope))
              (opaque (cddr scope)))
          (dolist (e entries)
            (when (or (null tbl) (and (car e) (string= tbl (car e))))
              (cond
                ((and (cdr e) (find nm (cdr e) :test #'string=))
                 (return-from %scope-resolve-col :exact))
                ((null (cdr e))
                 (return-from %scope-resolve-col :opaque)))))
          (when (and opaque (null tbl))
            :opaque)))))

(defun %collect-free-cols-in-expr (expr bound-scopes db cte-scopes)
  "Return list of COL-EXPR nodes referenced inside EXPR (including nested
subqueries) that are not resolved by any scope in BOUND-SCOPES."
  (let ((free nil))
    (labels ((walk-e (e bscopes cscopes)
               (when e
                 (walk-expr
                  (lambda (x)
                    (cond
                      ((col-expr-p x)
                       (unless (some (lambda (sc) (%scope-resolve-col x sc)) bscopes)
                         (push x free)))
                      ((subquery-expr-p x)
                       (walk-q (subquery-expr-query x) bscopes cscopes))
                      ((exists-expr-p x)
                       (walk-q (exists-expr-query x) bscopes cscopes))
                      ((and (in-expr-p x) (in-expr-query x))
                       (walk-q (in-expr-query x) bscopes cscopes))
                      ((quantified-expr-p x)
                       (walk-q (quantified-expr-query x) bscopes cscopes))))
                  e)))
             (walk-q (q bscopes cscopes)
               (cond
                 ((null q) nil)
                 ((stmt-with-p q)
                  (multiple-value-bind (sc next-cs) (%subquery-from-scope q db cscopes)
                    (dolist (c (stmt-with-ctes q))
                      (walk-q (cte-def-query c) bscopes next-cs))
                    (walk-q-inner (stmt-with-query q)
                                  (cons (cons :scope sc) bscopes)
                                  next-cs)))
                 ((stmt-setop-p q)
                  (walk-q (stmt-setop-left q) bscopes cscopes)
                  (walk-q (stmt-setop-right q) bscopes cscopes)
                  (dolist (oi (stmt-setop-order-by q))
                    (walk-e (order-item-expr oi) bscopes cscopes)))
                 ((stmt-select-p q)
                  (multiple-value-bind (sc next-cs) (%subquery-from-scope q db cscopes)
                    (walk-q-inner q (cons (cons :scope sc) bscopes) next-cs)))
                 ((stmt-values-p q)
                  (dolist (row (stmt-values-rows q))
                    (dolist (cell row)
                      (walk-e cell bscopes cscopes))))))
             (walk-q-inner (sel bscopes cscopes)
               (when (stmt-select-p sel)
                 (labels ((walk-join (ref)
                            (when (join-ref-p ref)
                              (walk-join (join-ref-left ref))
                              (walk-join (join-ref-right ref))
                              (walk-e (join-ref-on ref) bscopes cscopes))))
                   (walk-join (stmt-select-from sel)))
                 (dolist (it (stmt-select-columns sel))
                   (walk-e (select-item-expr it) bscopes cscopes))
                 (walk-e (stmt-select-where sel) bscopes cscopes)
                 (dolist (g (stmt-select-group-by sel))
                   (walk-e g bscopes cscopes))
                 (walk-e (stmt-select-having sel) bscopes cscopes)
                 (dolist (oi (stmt-select-order-by sel))
                   (walk-e (order-item-expr oi) bscopes cscopes)))))
      (walk-e expr bound-scopes cte-scopes))
    (nreverse free)))

(defun %agg-belongs-to-outer-stmt-p (agg scopes db cte-scopes)
  "True when aggregate FUNC-EXPR AGG inside a nested subquery has its lowest
column reference in the outermost scope of SCOPES (the enclosing query's GROUPS)."
  (let ((free (%collect-free-cols-in-expr agg nil db cte-scopes)))
    (when free
      (let ((outer-idx (1- (length scopes)))
            (min-idx nil))
        (dolist (col free)
          (let ((idx 0)
                (hit nil))
            (dolist (sc scopes)
              (when (%scope-resolve-col col sc)
                (setq hit idx)
                (return))
              (incf idx))
            (when hit
              (when (or (null min-idx) (< hit min-idx))
                (setq min-idx hit)))))
        (and min-idx (= min-idx outer-idx))))))

(defun %collect-lifted-outer-aggs (stmt groups db outer-agg-map)
  "Collect aggregate FUNC-EXPR nodes inside scalar/EXISTS/IN/quantified
subqueries of STMT's SELECT/HAVING/ORDER BY whose column references bind to
STMT's GROUPS rather than any intermediate subquery."
  (when (null groups)
    (return-from %collect-lifted-outer-aggs nil))
  (let ((outer-scopes (list (cons :groups groups)))
        (lifted nil)
        (pg-p (postgres-dialect-p)))
    (labels ((scan-outer-expr (e in-agg-p)
               (when e
                 (cond
                   ((aggregate-func-node-p e)
                    (dolist (a (func-expr-args e)) (scan-outer-expr a t))
                    (scan-outer-expr (func-expr-filter e) t)
                    (dolist (oi (func-expr-order-by e))
                      (scan-outer-expr (order-item-expr oi) t)))
                   ((subquery-expr-p e)
                    (scan-subquery (subquery-expr-query e) outer-scopes nil in-agg-p))
                   ((exists-expr-p e)
                    (scan-subquery (exists-expr-query e) outer-scopes nil in-agg-p))
                   ((in-expr-p e)
                    (scan-outer-expr (in-expr-arg e) in-agg-p)
                    (dolist (it (in-expr-items e)) (scan-outer-expr it in-agg-p))
                    (when (in-expr-query e)
                      (scan-subquery (in-expr-query e) outer-scopes nil in-agg-p)))
                   ((quantified-expr-p e)
                    (scan-outer-expr (quantified-expr-left e) in-agg-p)
                    (scan-subquery (quantified-expr-query e) outer-scopes nil in-agg-p))
                   (t
                    (dolist (c (expr-subexprs e))
                      (scan-outer-expr c in-agg-p))))))
             (scan-sub-expr (e scopes cscopes in-agg-p)
               (when e
                 (cond
                   ((and (aggregate-func-node-p e)
                         (not (and outer-agg-map
                                   (nth-value 1 (gethash e outer-agg-map))))
                         (%agg-belongs-to-outer-stmt-p e scopes db cscopes))
                    (when (and in-agg-p pg-p)
                      (error 'sql-runtime-error :code "42803"
                             :message "aggregate function calls cannot be nested"))
                    (pushnew e lifted :test #'eq))
                   ((subquery-expr-p e)
                    (scan-subquery (subquery-expr-query e) scopes cscopes in-agg-p))
                   ((exists-expr-p e)
                    (scan-subquery (exists-expr-query e) scopes cscopes in-agg-p))
                   ((in-expr-p e)
                    (scan-sub-expr (in-expr-arg e) scopes cscopes in-agg-p)
                    (dolist (it (in-expr-items e))
                      (scan-sub-expr it scopes cscopes in-agg-p))
                    (when (in-expr-query e)
                      (scan-subquery (in-expr-query e) scopes cscopes in-agg-p)))
                   ((quantified-expr-p e)
                    (scan-sub-expr (quantified-expr-left e) scopes cscopes in-agg-p)
                    (scan-subquery (quantified-expr-query e) scopes cscopes in-agg-p))
                   (t
                    (dolist (c (expr-subexprs e))
                      (scan-sub-expr c scopes cscopes in-agg-p))))))
             (scan-subquery (q scopes cscopes in-agg-p)
               (cond
                 ((null q) nil)
                 ((stmt-with-p q)
                  (multiple-value-bind (sc next-cs) (%subquery-from-scope q db cscopes)
                    (scan-sub-select (stmt-with-query q)
                                     (cons (cons :scope sc) scopes)
                                     next-cs
                                     in-agg-p)))
                 ((stmt-setop-p q)
                  (scan-subquery (stmt-setop-left q) scopes cscopes in-agg-p)
                  (scan-subquery (stmt-setop-right q) scopes cscopes in-agg-p)
                  (dolist (oi (stmt-setop-order-by q))
                    (scan-sub-expr (order-item-expr oi) scopes cscopes in-agg-p)))
                 ((stmt-select-p q)
                  (multiple-value-bind (sc next-cs) (%subquery-from-scope q db cscopes)
                    (scan-sub-select q (cons (cons :scope sc) scopes) next-cs in-agg-p)))
                 ((stmt-values-p q)
                  (dolist (row (stmt-values-rows q))
                    (dolist (cell row)
                      (scan-sub-expr cell scopes cscopes in-agg-p))))))
             (scan-sub-select (sel scopes cscopes in-agg-p)
               (when (stmt-select-p sel)
                 (labels ((walk-join (ref)
                            (when (join-ref-p ref)
                              (walk-join (join-ref-left ref))
                              (walk-join (join-ref-right ref))
                              (scan-sub-expr (join-ref-on ref) scopes cscopes in-agg-p))))
                   (walk-join (stmt-select-from sel)))
                 (dolist (it (stmt-select-columns sel))
                   (scan-sub-expr (select-item-expr it) scopes cscopes in-agg-p))
                 (scan-sub-expr (stmt-select-where sel) scopes cscopes in-agg-p)
                 (scan-sub-expr (stmt-select-having sel) scopes cscopes in-agg-p)
                 (dolist (oi (stmt-select-order-by sel))
                   (scan-sub-expr (order-item-expr oi) scopes cscopes in-agg-p)))))
      (dolist (it (stmt-select-columns stmt))
        (scan-outer-expr (select-item-expr it) nil))
      (scan-outer-expr (stmt-select-having stmt) nil)
      (dolist (oi (stmt-select-order-by stmt))
        (scan-outer-expr (order-item-expr oi) nil)))
    (nreverse lifted)))

(defun %pg-canon-col-type (raw)
  "Normalize a PostgreSQL column type string for USING coercion comparison."
  (when (stringp raw)
    (let* ((s (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) raw)))
           (p (position #\( s))
           (base (if p (string-trim '(#\Space #\Tab) (subseq s 0 p)) s)))
      (cond
        ((member base '("int" "int4" "integer" "serial" "serial4") :test #'string=) "integer")
        ((member base '("bigint" "int8" "bigserial" "serial8") :test #'string=) "bigint")
        ((member base '("smallint" "int2" "smallserial" "serial2") :test #'string=) "smallint")
        ((member base '("real" "float4") :test #'string=) "real")
        ((member base '("double precision" "float8" "float") :test #'string=) "double precision")
        ((member base '("bool" "boolean") :test #'string=) "boolean")
        ((member base '("varchar" "character varying") :test #'string=) "character varying")
        ((member base '("char" "character" "bpchar") :test #'string=) "character")
        ((member base '("decimal" "numeric") :test #'string=) "numeric")
        ((member base '("timestamptz" "timestamp with time zone") :test #'string=) "timestamp with time zone")
        ((member base '("timestamp" "timestamp without time zone") :test #'string=) "timestamp")
        (t base)))))

(defun %pg-using-common-type (t1 t2)
  "Return the PG merged USING column type for canonical types T1 and T2,
or NIL if unknown."
  (cond
    ((or (null t1) (null t2)) nil)
    ((string= t1 t2) t1)
    (t (let ((num '("smallint" "integer" "bigint" "numeric" "real" "double precision"))
             (str '("character" "character varying" "text"))
             (dt  '("date" "timestamp" "timestamp with time zone")))
         (labels ((pick (order)
                    (let ((p1 (position t1 order :test #'string=))
                          (p2 (position t2 order :test #'string=)))
                      (when (and p1 p2)
                        (nth (max p1 p2) order)))))
           (or (pick num) (pick str) (pick dt)))))))

(defun %from-subtree-has-alias-p (ref alias)
  "True when FROM item REF introduces table/subquery alias ALIAS."
  (cond
    ((null ref) nil)
    ((table-ref-p ref)
     (string-equal (or (table-ref-alias ref) (table-ref-name ref)) alias))
    ((subquery-ref-p ref)
     (and (subquery-ref-alias ref)
          (string-equal (subquery-ref-alias ref) alias)))
    ((tvf-ref-p ref)
     (string-equal (or (tvf-ref-alias ref) (tvf-ref-name ref)) alias))
    ((join-ref-p ref)
     (let ((ua (%join-ref-using-alias-safe ref)))
       (if (and (postgres-dialect-p) ua (null (join-ref-using ref)))
           (string-equal ua alias)
           (or (and ua (string-equal ua alias))
               (%from-subtree-has-alias-p (join-ref-left ref) alias)
               (%from-subtree-has-alias-p (join-ref-right ref) alias)))))
    (t nil)))

(defun %from-find-col-type (ref col db)
  "Best-effort canonical PG column type of COL in FROM subtree REF."
  (cond
    ((null ref) nil)
    ((table-ref-p ref)
     (let ((schema (asql.sql::table-ref-schema ref))
           (tname (table-ref-name ref)))
       (when (or (and schema (not (string= schema "")))
                 (not (cte-lookup tname)))
         (multiple-value-bind (kind obj)
             (relation-resolve db schema tname)
           (when (eq kind :table)
             (let ((cols (asql-table-columns obj)))
               (dotimes (i (length cols))
                 (let ((c (aref cols i)))
                   (when (string-equal (colinfo-name c) col)
                     (return-from %from-find-col-type
                       (%pg-canon-col-type (colinfo-type c))))))))))))
    ((join-ref-p ref)
     (let ((lt (%from-find-col-type (join-ref-left ref) col db))
           (rt (%from-find-col-type (join-ref-right ref) col db))
           (using (join-ref-using ref)))
       (if (and using (member col using :test #'string-equal) lt rt)
           (or (%pg-using-common-type lt rt) lt)
           (or lt rt))))
    (t nil)))

(defun %from-find-alias-col-type (ref alias col db)
  "Best-effort canonical PG column type of ALIAS.COL in FROM subtree REF."
  (cond
    ((null ref) nil)
    ((table-ref-p ref)
     (when (string-equal (or (table-ref-alias ref) (table-ref-name ref)) alias)
       (%from-find-col-type ref col db)))
    ((join-ref-p ref)
     (or (%from-find-alias-col-type (join-ref-left ref) alias col db)
         (%from-find-alias-col-type (join-ref-right ref) alias col db)))
    (t nil)))

(defun %using-ref-invalid-for-group-by-p (from tbl col db)
  "True when qualified TBL.COL cannot be satisfied by unqualified COL in GROUP BY
because TBL is on the nullable side of the JOIN ... USING or TBL.COL itself was
coerced when forming the merged USING column (the uncoerced input stays valid)."
  (labels ((walk (ref)
             (when (join-ref-p ref)
               (let* ((l (join-ref-left ref))
                      (r (join-ref-right ref))
                      (using (join-ref-using ref))
                      (jt (join-ref-type ref)))
                 (when (and using (member col using :test #'string-equal))
                   (let ((in-l (%from-subtree-has-alias-p l tbl))
                         (in-r (%from-subtree-has-alias-p r tbl)))
                     (when (or in-l in-r)
                       (when (or (eq jt :full)
                                 (and (eq jt :left) in-r)
                                 (and (eq jt :right) in-l))
                         (return-from %using-ref-invalid-for-group-by-p t))
                       (let* ((lt (%from-find-col-type l col db))
                              (rt (%from-find-col-type r col db))
                              (self-t (%from-find-alias-col-type (if in-l l r) tbl col db))
                              (common (%pg-using-common-type lt rt)))
                         (cond
                           ((and self-t common)
                            (when (not (string= self-t common))
                              (return-from %using-ref-invalid-for-group-by-p t)))
                           ((and lt rt (not (string= lt rt)))
                            (return-from %using-ref-invalid-for-group-by-p t)))))))
                 (walk l)
                 (walk r)))))
    (walk from)
    nil))

(defun %check-pg-using-group-by (stmt from groups group-by db)
  "Enforce PostgreSQL 42803 when a qualified JOIN ... USING column appears
outside aggregates and only the unqualified merged USING column is in GROUP BY
(nullable side or type-coerced)."
  (let ((using-gby nil)
        (qual-gby nil))
    (dolist (g group-by)
      (when (col-expr-p g)
        (let ((tbl (col-expr-table g))
              (nm (col-expr-name g)))
          (if tbl
              (push (cons tbl nm) qual-gby)
              (when (some (lambda (grp)
                            (and (using-group-p grp)
                                 (find nm (cdr grp) :test #'string-equal)))
                          groups)
                (push nm using-gby))))))
    (when using-gby
      (labels ((check-e (e)
                 (cond
                   ((null e) nil)
                   ((or (aggregate-func-node-p e)
                        (subquery-expr-p e)
                        (exists-expr-p e)
                        (quantified-expr-p e))
                    nil)
                   ((and (in-expr-p e) (in-expr-query e))
                    (check-e (in-expr-arg e))
                    (dolist (it (in-expr-items e)) (check-e it)))
                   ((col-expr-p e)
                    (let ((tbl (col-expr-table e))
                          (nm (col-expr-name e)))
                      (when (and tbl
                                 (member nm using-gby :test #'string-equal)
                                 (not (find-if (lambda (p)
                                                 (and (string-equal (car p) tbl)
                                                      (string-equal (cdr p) nm)))
                                               qual-gby))
                                 (%using-ref-invalid-for-group-by-p from tbl nm db))
                        (error 'sql-runtime-error :code "42803"
                               :message (format nil "column \"~A.~A\" must appear in the GROUP BY clause or be used in an aggregate function"
                                                tbl nm)))))
                   (t (dolist (ch (expr-subexprs e)) (check-e ch))))))
        (dolist (si (stmt-select-columns stmt))
          (check-e (select-item-expr si)))
        (check-e (stmt-select-having stmt))
        (dolist (oi (stmt-select-order-by stmt))
          (check-e (order-item-expr oi)))))))

(defun %validate-unresolved-cols-empty (expr ec)
  "Walk a compiled or raw expression outside nested subqueries and call
RESOLVE-COLUMN on any remaining unresolved COL-EXPR so empty result sets still
report 42703.  Does not exempt SELECT output aliases inside subexpressions."
  (cond
    ((null expr) nil)
    ((or (lit-expr-p expr) (colref-node-p expr) (in-const-node-p expr) (functionp expr)) nil)
    ((col-expr-p expr)
     (resolve-column ec (col-expr-table expr) (col-expr-name expr)))
    ((or (subquery-expr-p expr) (exists-expr-p expr)) nil)
    ((and (in-expr-p expr) (in-expr-query expr))
     (%validate-unresolved-cols-empty (in-expr-arg expr) ec)
     (dolist (it (in-expr-items expr))
       (%validate-unresolved-cols-empty it ec)))
    ((quantified-expr-p expr)
     (%validate-unresolved-cols-empty (quantified-expr-left expr) ec))
    ((cmp-node-p expr)
     (%validate-unresolved-cols-empty (cmp-node-left expr) ec)
     (%validate-unresolved-cols-empty (cmp-node-right expr) ec))
    ((between-node-p expr)
     (%validate-unresolved-cols-empty (between-node-arg expr) ec)
     (%validate-unresolved-cols-empty (between-node-low expr) ec)
     (%validate-unresolved-cols-empty (between-node-high expr) ec))
    ((case-node-p expr)
     (%validate-unresolved-cols-empty (case-node-operand expr) ec)
     (dolist (w (case-node-whens expr))
       (%validate-unresolved-cols-empty (car w) ec)
       (%validate-unresolved-cols-empty (cdr w) ec))
     (%validate-unresolved-cols-empty (case-node-else expr) ec))
    ((func-expr-p expr)
     (dolist (ch (expr-subexprs expr))
       (%validate-unresolved-cols-empty ch ec))
     (let ((w (func-expr-over expr)))
       (when w
         (let ((sb (window-spec-start w))
               (eb (window-spec-end w)))
           (when (and sb (window-bound-expr sb))
             (%validate-unresolved-cols-empty (window-bound-expr sb) ec))
           (when (and eb (window-bound-expr eb))
             (%validate-unresolved-cols-empty (window-bound-expr eb) ec))))))
    (t (dolist (ch (expr-subexprs expr))
         (%validate-unresolved-cols-empty ch ec)))))

(defun %validate-bare-alias-or-cols-empty (expr aliases ec)
  "Validate EXPR on empty result sets, allowing a SELECT output alias only as
a bare top-level unqualified COL-EXPR (never nested inside subexpressions)."
  (unless (and aliases
               (col-expr-p expr)
               (null (col-expr-table expr))
               (find (col-expr-name expr) aliases :test #'string-equal))
    (%validate-unresolved-cols-empty expr ec)))

(defun %validate-order-by-empty (order-by outnames ec)
  "Validate ORDER BY expressions on empty result sets, allowing unqualified
output column aliases only as bare top-level COL-EXPRs."
  (dolist (oi order-by)
    (let ((e (order-item-expr oi)))
      (unless (and (lit-expr-p e) (integerp (lit-expr-value e)))
        (%validate-bare-alias-or-cols-empty e outnames ec)))))

(defun %pg-gs-func-node-p (e)
  "True when E is a plain generate_series(...) or pg_catalog.generate_series(...) call."
  (and (func-expr-p e)
       (not (func-expr-distinct e))
       (not (func-expr-star e))
       (not (func-expr-filter e))
       (not (func-expr-over e))
       (not (func-expr-order-by e))
       (let ((nm (func-expr-name e)))
         (and (stringp nm)
              (or (string-equal nm "generate_series")
                  (string-equal nm "pg_catalog.generate_series"))))))

(defun %pg-unnest-func-node-p (e)
  "True when E is a plain unnest(...) or pg_catalog.unnest(...) call."
  (and (func-expr-p e)
       (not (func-expr-distinct e))
       (not (func-expr-star e))
       (not (func-expr-filter e))
       (not (func-expr-over e))
       (not (func-expr-order-by e))
       (let ((nm (func-expr-name e)))
         (and (stringp nm)
              (or (string-equal nm "unnest")
                  (string-equal nm "pg_catalog.unnest"))))))

(defun %pg-regexp-matches-func-node-p (e)
  "True when E is a plain regexp_matches(...) or pg_catalog.regexp_matches(...) call."
  (and (postgres-dialect-p)
       (func-expr-p e)
       (not (func-expr-distinct e))
       (not (func-expr-star e))
       (not (func-expr-filter e))
       (not (func-expr-over e))
       (not (func-expr-order-by e))
       (let ((nm (func-expr-name e)))
         (and (stringp nm)
              (or (string-equal nm "regexp_matches")
                  (string-equal nm "pg_catalog.regexp_matches"))))))

(defun %pg-json-srf-func-kind (e)
  "Return the keyword kind when E is a supported PG JSON/JSONB SELECT-list SRF call, else NIL."
  (when (and (postgres-dialect-p)
             (func-expr-p e)
             (not (func-expr-distinct e))
             (not (func-expr-star e))
             (not (func-expr-filter e))
             (not (func-expr-over e))
             (not (func-expr-order-by e))
             (stringp (func-expr-name e)))
    (let* ((raw (string-downcase (func-expr-name e)))
           (nm (cond
                 ((and (> (length raw) 11) (string= raw "pg_catalog." :end1 11))
                  (subseq raw 11))
                 ((and (> (length raw) 7) (string= raw "public." :end1 7))
                  (subseq raw 7))
                 (t raw))))
      (cond
        ((string= nm "json_object_keys") :json-object-keys)
        ((string= nm "jsonb_object_keys") :jsonb-object-keys)
        ((string= nm "json_array_elements") :json-array-elements)
        ((string= nm "json_array_elements_text") :json-array-elements-text)
        ((string= nm "jsonb_array_elements") :jsonb-array-elements)
        ((string= nm "jsonb_array_elements_text") :jsonb-array-elements-text)
        ((string= nm "json_each") :json-each)
        ((string= nm "json_each_text") :json-each-text)
        ((string= nm "jsonb_each") :jsonb-each)
        ((string= nm "jsonb_each_text") :jsonb-each-text)
        ((string= nm "json_populate_recordset") :json-populate-recordset)
        ((string= nm "jsonb_populate_recordset") :jsonb-populate-recordset)
        (t nil)))))

(defun %pg-json-srf-name (kind)
  (ecase kind
    (:json-object-keys "json_object_keys")
    (:jsonb-object-keys "jsonb_object_keys")
    (:json-array-elements "json_array_elements")
    (:json-array-elements-text "json_array_elements_text")
    (:jsonb-array-elements "jsonb_array_elements")
    (:jsonb-array-elements-text "jsonb_array_elements_text")
    (:json-each "json_each")
    (:json-each-text "json_each_text")
    (:jsonb-each "jsonb_each")
    (:jsonb-each-text "jsonb_each_text")
    (:json-populate-recordset "json_populate_recordset")
    (:jsonb-populate-recordset "jsonb_populate_recordset")))

(defun %pg-eval-json-populate-recordset-vec (kind args ec)
  "Evaluate PG json_populate_recordset(base, doc) or
jsonb_populate_recordset(base, doc) in a SELECT list and return a vector of
formatted composite record strings."
  (let* ((fname (%pg-json-srf-name kind))
         (jsonb-p (eq kind :jsonb-populate-recordset))
         (base-arg (first args))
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
      (let ((rows (if jsonb-p
                      (%pg-jsonb-populate-recordset-rows
                       base-row doc col-specs :resolve-type resolver)
                      (%pg-json-populate-recordset-rows
                       base-row doc col-specs :resolve-type resolver))))
        (coerce
         (mapcar (lambda (rv)
                   (let ((formatted (%pg-json-format-composite-row rv)))
                     (when check-fn (funcall check-fn formatted))
                     formatted))
                 rows)
         'vector)))))

(defun %pg-eval-json-srf-vec (kind args ec)
  "Evaluate a PostgreSQL JSON/JSONB set-returning function in a SELECT list
and return a vector of single-column values."
  (when (member kind '(:json-populate-recordset :jsonb-populate-recordset))
    (return-from %pg-eval-json-srf-vec
      (%pg-eval-json-populate-recordset-vec kind args ec)))
  (let* ((val (eval-expr (first args) ec))
         (rows (ecase kind
                 (:json-object-keys (%pg-json-object-keys-rows val))
                 (:jsonb-object-keys (%pg-jsonb-object-keys-rows val))
                 (:json-array-elements (%pg-json-array-elements-rows val nil))
                 (:json-array-elements-text (%pg-json-array-elements-rows val t))
                 (:jsonb-array-elements (%pg-jsonb-array-elements-rows val nil))
                 (:jsonb-array-elements-text (%pg-jsonb-array-elements-rows val t))
                 (:json-each (%pg-json-each-rows val nil))
                 (:json-each-text (%pg-json-each-rows val t))
                 (:jsonb-each (%pg-jsonb-each-rows val nil))
                 (:jsonb-each-text (%pg-jsonb-each-rows val t))))
         (composite-p (member kind '(:json-each :json-each-text :jsonb-each :jsonb-each-text))))
    (coerce
     (mapcar (lambda (rv)
               (if composite-p
                   (%pg-json-format-composite-row rv)
                   (aref rv 0)))
             rows)
     'vector)))

(defun %pg-srf-func-kind (e)
  "Return :GENERATE-SERIES, :UNNEST, :REGEXP-MATCHES, or a JSON SRF keyword
when E is a supported SELECT-list SRF call, else NIL."
  (cond
    ((%pg-gs-func-node-p e) :generate-series)
    ((%pg-unnest-func-node-p e) :unnest)
    ((%pg-regexp-matches-func-node-p e) :regexp-matches)
    (t (%pg-json-srf-func-kind e))))

(defun %pg-expr-has-gs-p (expr)
  "True when EXPR contains a generate_series(...) or unnest(...) call outside nested subqueries."
  (let ((found nil))
    (labels ((rec (e)
               (unless (or found (null e)
                           (subquery-expr-p e) (exists-expr-p e))
                 (if (%pg-srf-func-kind e)
                     (setq found t)
                     (dolist (ch (expr-subexprs e))
                       (rec ch))))))
      (rec expr))
    found))

(defun %pg-proj-has-gs-p (proj)
  "True when any projection expression in PROJ contains generate_series(...)."
  (some (lambda (p) (%pg-expr-has-gs-p (car p))) proj))

(defun %pg-subst-gs-expr (e gs-map &optional gs-ty-map)
  "Return a copy of AST expression E with each generate_series node in GS-MAP
replaced by its current-step LIT-EXPR.  When GS-TY-MAP maps an SRF node to a
type name string (e.g. \"oid\"), rewrite pg_typeof(srf) directly to that type
string literal.  Does not descend into nested subqueries."
  (when (null e) (return-from %pg-subst-gs-expr nil))
  (multiple-value-bind (rep hit) (gethash e gs-map)
    (when hit (return-from %pg-subst-gs-expr rep)))
  (when (and gs-ty-map
             (func-expr-p e)
             (not (func-expr-over e))
             (not (func-expr-filter e))
             (= (length (func-expr-args e)) 1)
             (let ((fn (func-expr-name e)))
               (and (stringp fn)
                    (or (string-equal fn "pg_typeof")
                        (string-equal fn "pg_catalog.pg_typeof")))))
    (let ((ty (gethash (first (func-expr-args e)) gs-ty-map)))
      (when ty
        (return-from %pg-subst-gs-expr (make-lit-expr :value ty)))))
  (cond
    ((or (lit-expr-p e) (col-expr-p e) (star-expr-p e) (param-expr-p e)
         (colref-node-p e) (in-const-node-p e)
         (subquery-expr-p e) (exists-expr-p e))
     e)
    ((unary-expr-p e)
     (make-unary-expr :op (unary-expr-op e)
                      :arg (%pg-subst-gs-expr (unary-expr-arg e) gs-map gs-ty-map)))
    ((binary-expr-p e)
     (make-binary-expr :op (binary-expr-op e)
                       :left (%pg-subst-gs-expr (binary-expr-left e) gs-map gs-ty-map)
                       :right (%pg-subst-gs-expr (binary-expr-right e) gs-map gs-ty-map)))
    ((func-expr-p e)
     (make-func-expr :name (func-expr-name e)
                     :args (mapcar (lambda (a) (%pg-subst-gs-expr a gs-map gs-ty-map))
                                   (func-expr-args e))
                     :distinct (func-expr-distinct e)
                     :star (func-expr-star e)
                     :filter (when (func-expr-filter e)
                               (%pg-subst-gs-expr (func-expr-filter e) gs-map gs-ty-map))
                     :over (func-expr-over e)
                     :order-by (when (func-expr-order-by e)
                                 (mapcar (lambda (oi)
                                           (make-order-item
                                            :expr (%pg-subst-gs-expr (order-item-expr oi) gs-map gs-ty-map)
                                            :dir (order-item-dir oi)
                                            :nulls (order-item-nulls oi)))
                                         (func-expr-order-by e)))))
    ((case-expr-p e)
     (make-case-expr :operand (when (case-expr-operand e)
                                (%pg-subst-gs-expr (case-expr-operand e) gs-map gs-ty-map))
                     :whens (mapcar (lambda (w)
                                      (cons (%pg-subst-gs-expr (car w) gs-map gs-ty-map)
                                            (%pg-subst-gs-expr (cdr w) gs-map gs-ty-map)))
                                    (case-expr-whens e))
                     :else (when (case-expr-else e)
                             (%pg-subst-gs-expr (case-expr-else e) gs-map gs-ty-map))))
    ((cast-expr-p e)
     (make-cast-expr :arg (%pg-subst-gs-expr (cast-expr-arg e) gs-map gs-ty-map)
                     :type (cast-expr-type e)))
    ((between-expr-p e)
     (make-between-expr :arg (%pg-subst-gs-expr (between-expr-arg e) gs-map gs-ty-map)
                        :low (%pg-subst-gs-expr (between-expr-low e) gs-map gs-ty-map)
                        :high (%pg-subst-gs-expr (between-expr-high e) gs-map gs-ty-map)
                        :not-p (between-expr-not-p e)))
    ((in-expr-p e)
     (make-in-expr :arg (%pg-subst-gs-expr (in-expr-arg e) gs-map gs-ty-map)
                   :items (mapcar (lambda (it) (%pg-subst-gs-expr it gs-map gs-ty-map))
                                  (in-expr-items e))
                   :query (in-expr-query e)
                   :not-p (in-expr-not-p e)))
    ((like-expr-p e)
     (make-like-expr :arg (%pg-subst-gs-expr (like-expr-arg e) gs-map gs-ty-map)
                     :pattern (%pg-subst-gs-expr (like-expr-pattern e) gs-map gs-ty-map)
                     :escape (when (like-expr-escape e)
                               (%pg-subst-gs-expr (like-expr-escape e) gs-map gs-ty-map))
                     :not-p (like-expr-not-p e)
                     :glob-p (like-expr-glob-p e)
                     :ilike-p (like-expr-ilike-p e)))
    ((is-null-expr-p e)
     (make-is-null-expr :arg (%pg-subst-gs-expr (is-null-expr-arg e) gs-map gs-ty-map)
                        :not-p (is-null-expr-not-p e)))
    ((is-distinct-expr-p e)
     (make-is-distinct-expr :left (%pg-subst-gs-expr (is-distinct-expr-left e) gs-map gs-ty-map)
                            :right (%pg-subst-gs-expr (is-distinct-expr-right e) gs-map gs-ty-map)
                            :not-p (is-distinct-expr-not-p e)))
    ((quantified-expr-p e)
     (make-quantified-expr :op (quantified-expr-op e)
                           :quantifier (quantified-expr-quantifier e)
                           :left (%pg-subst-gs-expr (quantified-expr-left e) gs-map gs-ty-map)
                           :query (quantified-expr-query e)))
    ((collate-expr-p e)
     (make-collate-expr :arg (%pg-subst-gs-expr (collate-expr-arg e) gs-map gs-ty-map)
                        :collation (collate-expr-collation e)))
    ((match-expr-p e)
     (make-match-expr :left (%pg-subst-gs-expr (match-expr-left e) gs-map gs-ty-map)
                      :right (%pg-subst-gs-expr (match-expr-right e) gs-map gs-ty-map)))
    ((row-expr-p e)
     (make-row-expr :items (mapcar (lambda (it) (%pg-subst-gs-expr it gs-map gs-ty-map))
                                   (row-expr-items e))))
    (t e)))

(defun %pg-compile-select-gs-plan (proj groups db)
  "Build a lockstep ProjectSet plan for SELECT projection PROJ containing
generate_series(...) or unnest(...) calls.  Returns (values col-specs srf-specs)."
  (let ((srf-list nil)
        (srf-idx 0)
        (col-specs (make-array (length proj)))
        (ci 0))
    (labels ((register-srf (node)
               (let ((kind (%pg-srf-func-kind node))
                     (args (func-expr-args node)))
                 (cond
                   ((eq kind :generate-series)
                    (unless (or (= (length args) 2) (= (length args) 3))
                      (error 'sql-runtime-error :code "42883"
                             :message (format nil "function generate_series() with ~D arguments does not exist"
                                              (length args))))
                    (dolist (a args)
                      (when (%pg-expr-has-gs-p a)
                        (error 'sql-unsupported-error :code "0A000"
                               :message "set-returning functions cannot be nested inside generate_series arguments"))))
                   ((eq kind :unnest)
                    (when (zerop (length args))
                      (error 'sql-runtime-error :code "42883"
                             :message "function unnest() does not exist"))
                    (unless (= (length args) 1)
                      (error 'sql-runtime-error :code "42883"
                             :message (format nil "function unnest() with ~D arguments does not exist"
                                              (length args))))
                    (when (%pg-expr-has-gs-p (first args))
                      (error 'sql-unsupported-error :code "0A000"
                             :message "set-returning functions cannot be nested inside unnest arguments")))
                   ((eq kind :regexp-matches)
                    (unless (or (= (length args) 2) (= (length args) 3))
                      (error 'sql-runtime-error :code "42883"
                             :message (format nil "function regexp_matches() with ~D arguments does not exist"
                                              (length args))))
                    (dolist (a args)
                      (when (%pg-expr-has-gs-p a)
                        (error 'sql-unsupported-error :code "0A000"
                               :message "set-returning functions cannot be nested inside regexp_matches arguments"))))
                   ((member kind '(:json-object-keys :jsonb-object-keys
                                   :json-array-elements :json-array-elements-text
                                   :jsonb-array-elements :jsonb-array-elements-text
                                   :json-each :json-each-text
                                   :jsonb-each :jsonb-each-text))
                    (unless (= (length args) 1)
                      (error 'sql-runtime-error :code "42883"
                             :message (format nil "function ~A with ~D arguments does not exist"
                                              (%pg-json-srf-name kind) (length args))))
                    (when (%pg-expr-has-gs-p (first args))
                      (error 'sql-unsupported-error :code "0A000"
                             :message (format nil "set-returning functions cannot be nested inside ~A arguments"
                                              (%pg-json-srf-name kind)))))
                   ((member kind '(:json-populate-recordset :jsonb-populate-recordset))
                    (unless (= (length args) 2)
                      (error 'sql-runtime-error :code "42883"
                             :message (format nil "function ~A with ~D arguments does not exist"
                                              (%pg-json-srf-name kind) (length args))))
                    (dolist (a args)
                      (when (%pg-expr-has-gs-p a)
                        (error 'sql-unsupported-error :code "0A000"
                               :message (format nil "set-returning functions cannot be nested inside ~A arguments"
                                                (%pg-json-srf-name kind)))))))
                 (let ((idx srf-idx)
                       (cargs (mapcar (lambda (a) (compile-query-expr a groups db)) args)))
                   (incf srf-idx)
                   (push (list idx node cargs kind args) srf-list)
                   idx)))
             (collect-srfs (e acc)
               (cond
                 ((or (null e) (subquery-expr-p e) (exists-expr-p e)) acc)
                 ((case-expr-p e)
                  (when (and (case-expr-operand e) (%pg-expr-has-gs-p (case-expr-operand e)))
                    (error 'sql-unsupported-error :code "0A000"
                           :message "set-returning functions are not allowed in CASE"))
                  (dolist (w (case-expr-whens e))
                    (when (%pg-expr-has-gs-p (car w))
                      (if (null (case-expr-operand e))
                          (error 'sql-runtime-error :code "42804"
                                 :message "argument of CASE/WHEN must not return a set")
                          (error 'sql-unsupported-error :code "0A000"
                                 :message "set-returning functions are not allowed in CASE")))
                    (when (%pg-expr-has-gs-p (cdr w))
                      (error 'sql-unsupported-error :code "0A000"
                             :message "set-returning functions are not allowed in CASE")))
                  (when (and (case-expr-else e) (%pg-expr-has-gs-p (case-expr-else e)))
                    (error 'sql-unsupported-error :code "0A000"
                           :message "set-returning functions are not allowed in CASE"))
                  acc)
                 ((%pg-srf-func-kind e)
                  (let ((idx (register-srf e)))
                    (cons (cons idx e) acc)))
                 (t
                  (dolist (ch (expr-subexprs e) acc)
                    (setq acc (collect-srfs ch acc)))))))
      (dolist (p proj)
        (let ((expr (car p)))
          (cond
            ((%pg-srf-func-kind expr)
             (setf (aref col-specs ci) (list :direct (register-srf expr))))
            ((%pg-expr-has-gs-p expr)
             (let ((local-srfs (nreverse (collect-srfs expr nil))))
               (setf (aref col-specs ci) (list :compound expr local-srfs))))
            (t
             (setf (aref col-specs ci) (list :plain (compile-query-expr expr groups db))))))
        (incf ci)))
    (values col-specs (coerce (nreverse srf-list) 'vector))))

(defun %pg-eval-gs-vec (cargs ec)
  "Evaluate compiled generate_series arguments CARGS under EC and return a
vector of generated integer values (empty vector on NULL arg or empty range)."
  (let* ((start (eval-expr (first cargs) ec))
         (stop (eval-expr (second cargs) ec))
         (step (if (third cargs) (eval-expr (third cargs) ec) 1)))
    (when (or (sql-null-p start) (sql-null-p stop) (sql-null-p step))
      (return-from %pg-eval-gs-vec #()))
    (unless (and (integerp start) (integerp stop) (integerp step))
      (error 'sql-unsupported-error :code "0A000"
             :message "generate_series() with non-integer arguments is not supported"))
    (when (zerop step)
      (error 'sql-runtime-error :code "22023"
             :message "step size cannot equal zero"))
    (let ((count (if (or (and (> step 0) (> start stop))
                         (and (< step 0) (< start stop)))
                     0
                     (1+ (truncate (- stop start) step)))))
      (when (> count *pg-gs-max-rows*)
        (error 'sql-unsupported-error :code "0A000"
               :message (format nil "generate_series range exceeds materialization limit (~D rows)"
                                *pg-gs-max-rows*)))
      (let ((out (make-array count))
            (cur start))
        (dotimes (i count out)
          (setf (aref out i) cur)
          (incf cur step))))))

(defun %pg-eval-regexp-matches-vec (cargs ec)
  "Evaluate compiled regexp_matches(text, pattern [, flags]) under EC and return
a vector of text[] match strings (empty vector on NULL arg or no match)."
  (let* ((n (length cargs))
         (eval-args (mapcar (lambda (a) (eval-expr a ec)) cargs)))
    (when (some #'sql-null-p eval-args)
      (return-from %pg-eval-regexp-matches-vec #()))
    (let* ((text (sql-to-text (first eval-args)))
           (pat (sql-to-text (second eval-args)))
           (flags-str (if (= n 3) (sql-to-text (third eval-args)) ""))
           (fl (%rx-parse-flags flags-str t "regexp_matches")))
      (multiple-value-bind (ast ncaps) (%rx-compile pat fl)
        (let ((matches (%rx-find-all ast ncaps text 0 fl
                                     (if (rx-flags-global-p fl) nil 1))))
          (if (null matches)
              #()
              (coerce (mapcar (lambda (m)
                                (%pg-format-rx-matches-array text ncaps m))
                              matches)
                      'vector)))))))

(defun %pg-eval-unnest-vec (cargs ec &optional raw-args from)
  "Evaluate compiled single-argument unnest(arr) under EC and return
(values vec preserved-elem-ty) where VEC is a vector of flattened element
values (empty vector on NULL or empty array) and PRESERVED-ELEM-TY is the
element type name for vector types (int2vector/oidvector or arrays thereof), else NIL."
  (let* ((arg (first cargs))
         (raw-arg (first raw-args))
         (val (eval-expr arg ec))
         (arr-ty (or (%pg-array-declared-type arg ec)
                     (and raw-arg from
                          (%pg-expr-array-type-in-from raw-arg from ec))))
         (vec-ty (unless arr-ty (%pg-unnest-vector-type arg raw-arg from ec)))
         (elem-ty (when arr-ty (%pg-array-elem-type arr-ty)))
         (preserved-ty (cond
                         (vec-ty (if (string= vec-ty "INT2VECTOR") "smallint" "oid"))
                         ((and elem-ty (%pg-vector-type-name-p elem-ty)) elem-ty)
                         (t nil))))
    (when (sql-null-p val)
      (return-from %pg-eval-unnest-vec (values #() preserved-ty)))
    (when vec-ty
      (let ((velems (%pg-parse-vector-elems val (string= vec-ty "INT2VECTOR"))))
        (return-from %pg-eval-unnest-vec
          (values (if velems (coerce velems 'vector) #()) preserved-ty))))
    (let ((elems (multiple-value-bind (tree dims)
                     (%pg-array-parse-with-bounds val)
                   (if (null dims)
                       nil
                       (%pg-flatten-array-tree tree (length dims))))))
      (when (null elems)
        (return-from %pg-eval-unnest-vec (values #() preserved-ty)))
      (let ((out (make-array (length elems)))
            (i 0))
        (dolist (el elems (values out preserved-ty))
          (setf (aref out i)
                (cond
                  ((or (null el) (eq el :null) (sql-null-p el))
                   +sql-null+)
                  (elem-ty
                   (eval-expr (make-cast-expr
                               :arg (make-lit-expr :value el)
                               :type elem-ty)
                              ec))
                  (t el)))
          (incf i))))))

(defun %pg-gs-static-limit-cap (limit-expr offset-expr params)
  "Return non-negative (+ OFFSET LIMIT) when LIMIT-EXPR (and optional OFFSET-EXPR)
are static integer literals or bound parameters, else NIL."
  (labels ((static-int (e default-val)
             (cond
               ((null e) default-val)
               ((lit-expr-p e)
                (let ((v (lit-expr-value e)))
                  (when (and (integerp v) (>= v 0)) v)))
               ((and (param-expr-p e) (vectorp params))
                (let ((idx (1- (param-expr-index e))))
                  (when (and (>= idx 0) (< idx (length params)))
                    (let ((v (aref params idx)))
                      (when (and (integerp v) (>= v 0)) v)))))
               (t nil))))
    (when limit-expr
      (let ((lim (static-int limit-expr nil))
            (off (static-int offset-expr 0)))
        (when (and lim off)
          (+ off lim))))))

(defun %pg-expand-gs-row (col-specs srf-specs ec groups db emit-fn &optional remaining-cap from)
  "Evaluate one surviving input row through COL-SPECS/SRF-SPECS using PG 10+
lockstep ProjectSet semantics, calling (FUNCALL EMIT-FN VALS) per output row.
:PLAIN expressions are evaluated once per emitted row (so volatile functions
produce distinct values per row and empty ranges skip evaluation).
Returns the number of emitted rows; stops once REMAINING-CAP rows are emitted."
  (when (and remaining-cap (<= remaining-cap 0))
    (return-from %pg-expand-gs-row 0))
  (let* ((ncols (length col-specs))
         (nsrf (length srf-specs))
         (srf-vecs (make-array nsrf))
         (srf-elem-types (make-array nsrf :initial-element nil))
         (max-len 0)
         (emitted 0))
    (dotimes (si nsrf)
      (let* ((s (aref srf-specs si))
             (kind (fourth s)))
        (multiple-value-bind (vec elem-ty)
            (cond
              ((eq kind :unnest)
               (%pg-eval-unnest-vec (third s) ec (fifth s) from))
              ((eq kind :generate-series)
               (%pg-eval-gs-vec (third s) ec))
              ((eq kind :regexp-matches)
               (%pg-eval-regexp-matches-vec (third s) ec))
              (t
               (%pg-eval-json-srf-vec kind (third s) ec)))
          (let ((len (length vec)))
            (setf (aref srf-vecs si) vec)
            (setf (aref srf-elem-types si) elem-ty)
            (when (> len max-len) (setq max-len len))))))
    (when (and remaining-cap (> max-len remaining-cap))
      (setq max-len remaining-cap))
    (when (> max-len 0)
      (let ((gs-map (make-hash-table :test 'eq))
            (gs-ty-map (make-hash-table :test 'eq)))
        (dotimes (k max-len)
          (let ((vals (make-array ncols)))
            (dotimes (i ncols)
              (let ((spec (aref col-specs i)))
                (case (car spec)
                  (:plain
                   (setf (aref vals i) (eval-expr (second spec) ec)))
                  (:direct
                   (let ((vec (aref srf-vecs (second spec))))
                     (setf (aref vals i)
                           (if (< k (length vec)) (aref vec k) +sql-null+))))
                  (:compound
                   (clrhash gs-map)
                   (clrhash gs-ty-map)
                   (dolist (pair (third spec))
                     (let* ((si (car pair))
                            (vec (aref srf-vecs si))
                            (elem-ty (aref srf-elem-types si))
                            (lit (make-lit-expr :value (if (< k (length vec))
                                                           (aref vec k)
                                                           +sql-null+))))
                       (setf (gethash (cdr pair) gs-map)
                             (if (and elem-ty (not (string-equal elem-ty "oid")))
                                 (make-cast-expr :arg lit :type elem-ty)
                                 lit))
                       (when (and elem-ty (string-equal elem-ty "oid"))
                         (setf (gethash (cdr pair) gs-ty-map) "oid"))))
                   (let ((rewritten (%pg-subst-gs-expr (second spec) gs-map gs-ty-map)))
                     (setf (aref vals i)
                           (eval-expr (compile-query-expr rewritten groups db) ec)))))))
            (funcall emit-fn vals)
            (incf emitted)))))
    emitted))

(defun %pg-find-from-node-by-alias (from alias)
  "Locate the FROM AST node whose effective alias matches ALIAS, or NIL."
  (cond
    ((null from) nil)
    ((join-ref-p from)
     (or (%pg-find-from-node-by-alias (join-ref-left from) alias)
         (%pg-find-from-node-by-alias (join-ref-right from) alias)))
    ((subquery-ref-p from)
     (when (and (subquery-ref-alias from)
                (string-equal (subquery-ref-alias from) alias))
       from))
    ((table-ref-p from)
     (let ((eff (or (table-ref-alias from) (table-ref-name from))))
       (when (and eff (string-equal eff alias))
         from)))
    (t nil)))

(defun %pg-ast-expr-timestamp-p (expr from db)
  "True when SELECT-list AST expression EXPR in a query with FROM/DB is provably
a PostgreSQL TIMESTAMP or TIMESTAMPTZ."
  (cond
    ((null expr) nil)
    ((cast-expr-p expr)
     (and (fboundp '%pg-timestamp-type-name-p)
          (%pg-timestamp-type-name-p (cast-expr-type expr))))
    ((func-expr-p expr)
     (let ((fn (string-downcase (func-expr-name expr))))
       (cond
         ((member fn '("now" "current_timestamp" "clock_timestamp"
                       "statement_timestamp" "transaction_timestamp")
                  :test #'string=)
          t)
         ((member fn '("coalesce" "nullif" "ifnull") :test #'string=)
          (some (lambda (a) (%pg-ast-expr-timestamp-p a from db))
                (func-expr-args expr)))
         (t nil))))
    ((col-expr-p expr)
     (let ((tbl-alias (col-expr-table expr))
           (cname (col-expr-name expr)))
       (if tbl-alias
           (%pg-from-col-timestamp-p (%pg-find-from-node-by-alias from tbl-alias)
                                     cname db)
           (%pg-from-col-timestamp-p from cname db))))
    (t nil)))

(defun %pg-from-col-timestamp-p (from cname db)
  "True when output column CNAME from FROM subtree is provably a PostgreSQL
TIMESTAMP or TIMESTAMPTZ."
  (cond
    ((or (null from) (null cname)) nil)
    ((join-ref-p from)
     (or (%pg-from-col-timestamp-p (join-ref-left from) cname db)
         (%pg-from-col-timestamp-p (join-ref-right from) cname db)))
    ((table-ref-p from)
     (let* ((schema (asql.sql::table-ref-schema from))
            (tname (table-ref-name from))
            (tbl (when (and db (db-schema-visible-p db schema))
                   (find-table db (db-qual-name schema tname)))))
       (when (and tbl (fboundp '%pg-timestamp-type-name-p))
         (let ((ci (find cname (asql-table-columns tbl)
                         :key #'colinfo-name :test #'string-equal)))
           (and ci (%pg-timestamp-type-name-p (colinfo-type ci)))))))
    ((subquery-ref-p from)
     (multiple-value-bind (subq col-aliases wrapped-p)
         (%pg-unwrap-col-alias-subquery (subquery-ref-query from))
       (let ((target-name cname))
         ;; Map alias back to underlying subquery column position when wrapped.
         (when (and wrapped-p col-aliases (stmt-select-p subq))
           (let ((pos (position cname col-aliases :test #'string-equal)))
             (when (and pos (< pos (length (stmt-select-columns subq))))
               (let ((it (nth pos (stmt-select-columns subq))))
                 (return-from %pg-from-col-timestamp-p
                   (%pg-ast-expr-timestamp-p (select-item-expr it)
                                             (stmt-select-from subq) db))))))
         (when (stmt-select-p subq)
           (dolist (it (stmt-select-columns subq) nil)
             (let ((ex (select-item-expr it))
                   (al (select-item-alias it)))
               (cond
                 ((and al (string-equal al target-name))
                  (return (%pg-ast-expr-timestamp-p ex (stmt-select-from subq) db)))
                 ((and (null al) (col-expr-p ex)
                       (string-equal (col-expr-name ex) target-name))
                  (return (%pg-ast-expr-timestamp-p ex (stmt-select-from subq) db)))
                 ((star-expr-p ex)
                  (let* ((st (star-expr-table ex))
                         (src (if st
                                  (%pg-find-from-node-by-alias (stmt-select-from subq) st)
                                  (stmt-select-from subq))))
                    (when (%pg-from-col-timestamp-p src target-name db)
                      (return t)))))))))))
    (t nil)))

(defun %pg-ast-expr-json-type (expr from db)
  "Return \"json\" or \"jsonb\" when SELECT-list AST expression EXPR in a query
with FROM/DB is provably a PostgreSQL JSON or JSONB value, else NIL."
  (cond
    ((null expr) nil)
    ((cast-expr-p expr)
     (let ((ty (cast-expr-type expr)))
       (cond
         ((and (fboundp '%pg-jsonb-type-name-p) (%pg-jsonb-type-name-p ty)) "jsonb")
         ((and (fboundp '%pg-json-type-name-p) (%pg-json-type-name-p ty)) "json")
         (t nil))))
    ((func-expr-p expr)
     (let ((fn (string-downcase (func-expr-name expr))))
       (cond
         ((member fn '("to_json" "array_to_json" "row_to_json"
                       "json_build_object" "json_build_array"
                       "json_object" "json_agg" "json_object_agg"
                       "json_strip_nulls")
                  :test #'string=)
          "json")
         ((member fn '("to_jsonb" "jsonb_build_object" "jsonb_build_array"
                       "jsonb_object" "jsonb_agg" "jsonb_object_agg"
                       "jsonb_strip_nulls" "jsonb_set" "jsonb_set_lax"
                       "jsonb_insert")
                  :test #'string=)
          "jsonb")
         ((member fn '("coalesce" "nullif" "ifnull") :test #'string=)
          (some (lambda (a) (%pg-ast-expr-json-type a from db))
                (func-expr-args expr)))
         (t nil))))
    ((col-expr-p expr)
     (let ((tbl-alias (col-expr-table expr))
           (cname (col-expr-name expr)))
       (if tbl-alias
           (%pg-from-col-json-type (%pg-find-from-node-by-alias from tbl-alias)
                                   cname db)
           (%pg-from-col-json-type from cname db))))
    (t nil)))

(defun %pg-from-col-json-type (from cname db)
  "Return \"json\" or \"jsonb\" when output column CNAME from FROM subtree is
provably a PostgreSQL JSON or JSONB column, else NIL."
  (cond
    ((or (null from) (null cname)) nil)
    ((join-ref-p from)
     (or (%pg-from-col-json-type (join-ref-left from) cname db)
         (%pg-from-col-json-type (join-ref-right from) cname db)))
    ((table-ref-p from)
     (let* ((schema (asql.sql::table-ref-schema from))
            (tname (table-ref-name from))
            (tbl (when (and db (db-schema-visible-p db schema))
                   (find-table db (db-qual-name schema tname)))))
       (when tbl
         (let ((ci (find cname (asql-table-columns tbl)
                         :key #'colinfo-name :test #'string-equal)))
           (when ci
             (let ((ty (colinfo-type ci)))
               (cond
                 ((and (fboundp '%pg-jsonb-type-name-p) (%pg-jsonb-type-name-p ty)) "jsonb")
                 ((and (fboundp '%pg-json-type-name-p) (%pg-json-type-name-p ty)) "json")
                 (t nil))))))))
    ((subquery-ref-p from)
     (multiple-value-bind (subq col-aliases wrapped-p)
         (%pg-unwrap-col-alias-subquery (subquery-ref-query from))
       (let ((target-name cname))
         (when (and wrapped-p col-aliases (stmt-select-p subq))
           (let ((pos (position cname col-aliases :test #'string-equal)))
             (when (and pos (< pos (length (stmt-select-columns subq))))
               (let ((it (nth pos (stmt-select-columns subq))))
                 (return-from %pg-from-col-json-type
                   (%pg-ast-expr-json-type (select-item-expr it)
                                           (stmt-select-from subq) db))))))
         (when (stmt-select-p subq)
           (dolist (it (stmt-select-columns subq) nil)
             (let ((ex (select-item-expr it))
                   (al (select-item-alias it)))
               (cond
                 ((and al (string-equal al target-name))
                  (return (%pg-ast-expr-json-type ex (stmt-select-from subq) db)))
                 ((and (null al) (col-expr-p ex)
                       (string-equal (col-expr-name ex) target-name))
                  (return (%pg-ast-expr-json-type ex (stmt-select-from subq) db)))
                 ((star-expr-p ex)
                  (let* ((st (star-expr-table ex))
                         (src (if st
                                  (%pg-find-from-node-by-alias (stmt-select-from subq) st)
                                  (stmt-select-from subq))))
                    (let ((hit (%pg-from-col-json-type src target-name db)))
                      (when hit (return hit))))))))))))
    (t nil)))

(defun %pg-type-name-json-schema (ty)
  "Convert a PG type name string TY into a JSON schema node."
  (if (and (stringp ty) (%pg-array-type-name-p ty))
      (cons :array (%pg-type-name-json-schema (%pg-array-elem-type ty)))
      (cons :scalar (when (stringp ty) (pg-trim-ws ty)))))

(defun %pg-schema-has-row-p (schema)
  "True when JSON schema node SCHEMA is or contains a :ROW composite schema."
  (and (consp schema)
       (or (eq (car schema) :row)
           (and (eq (car schema) :array)
                (%pg-schema-has-row-p (cdr schema))))))

(defun %pg-star-field-json-schemas (star from db)
  "Expand a STAR-EXPR inside ROW(...) into a list of field JSON schemas."
  (let* ((alias (star-expr-table star))
         (node (when (and alias from) (%pg-find-from-node-by-alias from alias))))
    (cond
      ((null node) (list (cons :scalar nil)))
      ((tvf-ref-p node)
       (let ((tname (string-downcase (or (tvf-ref-name node) ""))))
         (cond
           ((string= tname "generate_series")
            (let ((a1 (first (tvf-ref-args node))))
              (list (cons :scalar (and a1 (%pg-infer-scalar-type a1 nil))))))
           ((tvf-ref-col-types node)
            (mapcar #'%pg-type-name-json-schema (tvf-ref-col-types node)))
           ((tvf-ref-col-aliases node)
            (make-list (length (tvf-ref-col-aliases node))
                       :initial-element (cons :scalar nil)))
           (t (list (cons :scalar nil))))))
      ((table-ref-p node)
       (let ((tname (table-ref-name node)))
         (cond
           ((%pg-gs-encoded-name-p tname)
            (list (cons :scalar "bigint")))
           (db
            (let* ((schema (asql.sql::table-ref-schema node))
                   (tbl (when (db-schema-visible-p db schema)
                          (find-table db (db-qual-name schema tname)))))
              (if tbl
                  (map 'list (lambda (ci) (%pg-type-name-json-schema (colinfo-type ci)))
                       (asql-table-columns tbl))
                  (list (cons :scalar nil)))))
           (t (list (cons :scalar nil))))))
      ((subquery-ref-p node)
       (multiple-value-bind (subq col-aliases wrapped-p)
           (%pg-unwrap-col-alias-subquery (subquery-ref-query node))
         (declare (ignore col-aliases wrapped-p))
         (if (stmt-select-p subq)
             (mapcar (lambda (it)
                       (%pg-expr-json-schema (select-item-expr it)
                                             (stmt-select-from subq) db))
                     (stmt-select-columns subq))
             (list (cons :scalar nil)))))
      (t (list (cons :scalar nil))))))

(defun %pg-expr-json-schema (expr from db)
  "Infer a JSON serialization schema for AST expression EXPR within FROM/DB.
Handles anonymous ROW(...), ARRAY[...], casts, literals, and column refs."
  (cond
    ((null expr) (cons :scalar nil))
    ((%row-like-p expr)
     (let ((schemas nil))
       (dolist (it (%row-like-items expr))
         (if (star-expr-p it)
             (dolist (fs (%pg-star-field-json-schemas it from db))
               (push fs schemas))
             (push (%pg-expr-json-schema it from db) schemas)))
       (let ((fields nil)
             (idx 1))
         (dolist (sc (nreverse schemas) (cons :row (nreverse fields)))
           (push (cons (format nil "f~D" idx) sc) fields)
           (incf idx)))))
    ((and (func-expr-p expr)
          (string-equal (func-expr-name expr) "__asql_pg_array_lit"))
     (let ((elem-schema nil))
       (dolist (a (func-expr-args expr))
         (unless (and (lit-expr-p a) (eq (lit-expr-value a) :null))
           (setq elem-schema (%pg-expr-json-schema a from db))
           (return)))
       (cons :array (or elem-schema (cons :scalar nil)))))
    ((cast-expr-p expr)
     (%pg-type-name-json-schema (cast-expr-type expr)))
    ((lit-expr-p expr)
     (let ((v (lit-expr-value expr)))
       (cond
         ((eq v :null) (cons :scalar nil))
         ((lit-expr-bool-p expr) (cons :scalar "boolean"))
         ((integerp v) (cons :scalar "integer"))
         ((floatp v) (cons :scalar "double precision"))
         ((stringp v) (cons :scalar "text"))
         ((sql-blob-p v) (cons :scalar "bytea"))
         (t (cons :scalar nil)))))
    ((col-expr-p expr)
     (or (%pg-from-col-json-schema from (col-expr-name expr) db
                                    (col-expr-table expr))
         (let ((ty (%pg-from-find-col-type from (col-expr-table expr)
                                           (col-expr-name expr) nil)))
           (if ty
               (%pg-type-name-json-schema ty)
               (cons :scalar nil)))))
    (t
     (let ((jty (%pg-ast-expr-json-type expr from db)))
       (cond
         (jty (cons :scalar jty))
         ((%pg-ast-expr-timestamp-p expr from db) (cons :scalar "timestamp"))
         (t (cons :scalar (%pg-infer-scalar-type expr nil))))))))

(defun %pg-from-col-json-schema (from cname db &optional tbl-alias)
  "Resolve JSON schema for output column CNAME from FROM subtree when available."
  (cond
    ((or (null from) (null cname)) nil)
    ((join-ref-p from)
     (or (%pg-from-col-json-schema (join-ref-left from) cname db tbl-alias)
         (%pg-from-col-json-schema (join-ref-right from) cname db tbl-alias)))
    ((subquery-ref-p from)
     (when (or (null tbl-alias)
               (and (subquery-ref-alias from)
                    (string-equal (subquery-ref-alias from) tbl-alias)))
       (multiple-value-bind (subq col-aliases wrapped-p)
           (%pg-unwrap-col-alias-subquery (subquery-ref-query from))
         (when (and wrapped-p col-aliases (stmt-select-p subq))
           (let ((pos (position cname col-aliases :test #'string-equal)))
             (when (and pos (< pos (length (stmt-select-columns subq))))
               (let ((it (nth pos (stmt-select-columns subq))))
                 (return-from %pg-from-col-json-schema
                   (%pg-expr-json-schema (select-item-expr it)
                                         (stmt-select-from subq) db))))))
         (when (stmt-select-p subq)
           (dolist (it (stmt-select-columns subq) nil)
             (let ((ex (select-item-expr it))
                   (al (select-item-alias it)))
               (cond
                 ((and al (string-equal al cname))
                  (return (%pg-expr-json-schema ex (stmt-select-from subq) db)))
                 ((and (null al) (col-expr-p ex)
                       (string-equal (col-expr-name ex) cname))
                  (return (%pg-expr-json-schema ex (stmt-select-from subq) db)))
                 ((star-expr-p ex)
                  (let* ((st (star-expr-table ex))
                         (src (if st
                                  (%pg-find-from-node-by-alias (stmt-select-from subq) st)
                                  (stmt-select-from subq))))
                    (let ((hit (%pg-from-col-json-schema src cname db)))
                      (when hit (return hit))))))))))))
    (t nil)))

(defun %pg-write-value-with-json-schema (val schema out)
  "Write SQL value VAL to stream OUT as compact JSON according to SCHEMA."
  (when (or (null val) (eq val :null) (sql-null-p val))
    (write-string "null" out)
    (return-from %pg-write-value-with-json-schema))
  (case (car schema)
    (:scalar
     (let* ((ty (cdr schema))
            (u (and (stringp ty) (string-upcase (pg-trim-ws ty)))))
       (cond
         ((member u '("REAL" "FLOAT" "FLOAT4" "FLOAT8" "DOUBLE PRECISION"
                      "NUMERIC" "DECIMAL")
                  :test #'string=)
          (let ((fv (if (floatp val) val (pg-parse-float (sql-to-text val) u))))
            (if (stringp fv)
                (%json-write-string fv out)
                (write-string (if (= fv 0.0d0) "0.0" (format-sql-float fv)) out))))
         (ty
          (write-string (%pg-to-json-typed val ty) out))
         (t
          (write-string (%json-render (%pg-json-sql->jnode val)) out)))))
    (:array
     (let ((elem-schema (cdr schema)))
       (multiple-value-bind (tree dims)
           (%pg-array-parse-with-bounds val)
         (if (null dims)
             (write-string "[]" out)
             (labels ((emit-arr (node depth)
                        (if (zerop depth)
                            (%pg-write-value-with-json-schema node elem-schema out)
                            (progn
                              (write-char #\[ out)
                              (let ((firstp t))
                                (dolist (ch node)
                                  (if firstp (setq firstp nil) (write-char #\, out))
                                  (emit-arr ch (1- depth))))
                              (write-char #\] out)))))
               (emit-arr tree (length dims)))))))
    (:row
     (let ((fields (cdr schema))
           (vals (%pg-json-parse-composite-literal (sql-to-text val))))
       (write-char #\{ out)
       (let ((firstp t))
         (dolist (f fields)
           (if firstp (setq firstp nil) (write-char #\, out))
           (%json-write-string (car f) out)
           (write-char #\: out)
           (%pg-write-value-with-json-schema (pop vals) (cdr f) out)))
       (write-char #\} out)))
    (t
     (write-string (%json-render (%pg-json-sql->jnode val)) out))))

(defun %pg-render-value-with-json-schema (val schema)
  "Render SQL value VAL as compact JSON text according to SCHEMA."
  (with-output-to-string (out)
    (%pg-write-value-with-json-schema val schema out)))

(defun %pg-compile-row-to-json-proj (expr groups db &optional from)
  "When EXPR is `row_to_json(alias [, pretty])' where ALIAS is a table/subquery
alias in GROUPS (not a column name), return a closure (lambda (ec) ...) that
renders that group's row as a compact JSON object.  Otherwise return NIL."
  (when (and (postgres-dialect-p)
             (func-expr-p expr)
             (not (func-expr-over expr))
             (string-equal (func-expr-name expr) "row_to_json"))
    (let* ((args (func-expr-args expr))
           (nargs (length args)))
      (let* ((a0 (first args))
             (star-p (and (star-expr-p a0) (star-expr-table a0)))
             (col-p (and (col-expr-p a0) (null (col-expr-table a0)))))
        (when (and (or (= nargs 1) (= nargs 2))
                   (or star-p col-p))
          (let* ((alias (if star-p (star-expr-table a0) (col-expr-name a0)))
                 (grp (find alias groups :key #'car :test #'string-equal))
                 (col-hit (and col-p
                               (some (lambda (g)
                                       (find alias (cdr g) :test #'string-equal))
                                     groups))))
            (when (and grp (not col-hit))
            (let* ((cnames (cdr grp))
                   (ncols (length cnames))
                   (col-specs (make-array ncols))
                   (from-node (when from (%pg-find-from-node-by-alias from alias)))
                   (pretty-expr (when (= nargs 2) (compile-query-expr (second args) groups db))))
              (dotimes (i ncols)
                (let* ((cn (aref cnames i))
                       (ce (make-col-expr :table (car grp) :name cn))
                       (cce (compile-query-expr ce groups db))
                       (ts-p (when from-node (%pg-from-col-timestamp-p from-node cn db)))
                       (json-ty (when from-node (%pg-from-col-json-type from-node cn db)))
                       (jschema (when (and from-node (null json-ty))
                                  (let ((sc (%pg-from-col-json-schema from-node cn db)))
                                    (when (%pg-schema-has-row-p sc) sc)))))
                  (setf (aref col-specs i) (list cn cce ts-p json-ty jschema))))
              (lambda (ec)
                (let ((pretty-val (when pretty-expr (eval-expr pretty-expr ec))))
                  (if (and pretty-expr (sql-null-p pretty-val))
                      +sql-null+
                      (let ((pretty-p (and pretty-expr (sql-truthy-p pretty-val)))
                            (pairs nil))
                        (dotimes (i ncols)
                          (let* ((spec (aref col-specs i))
                                 (cn (first spec))
                                 (cce (second spec))
                                 (ts-p (third spec))
                                 (json-ty (fourth spec))
                                 (jschema (fifth spec))
                                 (val (eval-expr cce ec))
                                 (jn (cond
                                       ((sql-null-p val) (make-jnode :kind :null))
                                       ((and json-ty (fboundp '%pg-to-json-typed))
                                        (make-jnode :kind :raw-num
                                                    :val (%pg-to-json-typed val json-ty)))
                                       (jschema
                                        (make-jnode :kind :raw-num
                                                    :val (%pg-render-value-with-json-schema val jschema)))
                                       ((or ts-p
                                            (and (fboundp '%pg-timestamp-ast-p)
                                                 (%pg-timestamp-ast-p cce ec)))
                                        (make-jnode :kind :string
                                                    :val (%pg-format-timestamp-iso (sql-to-text val))))
                                       (t (%pg-json-sql->jnode val)))))
                            (push (cons cn jn) pairs)))
                        (let ((obj (make-jnode :kind :object :items (nreverse pairs))))
                          (if pretty-p
                              (%pg-json-build-render obj)
                              (%json-render obj)))))))))))))))

(defun %pg-eval-cproj-item (sp ec)
  (if (functionp sp)
      (funcall sp ec)
      (eval-expr sp ec)))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL WITHIN GROUP ordered-set & hypothetical-set aggregates (S230)
;;;; ---------------------------------------------------------------------------

(defparameter *pg-ordered-set-agg-names*
  '("percentile_cont" "percentile_disc" "mode"))

(defparameter *pg-hypothetical-set-agg-names*
  '("rank" "dense_rank" "percent_rank" "cume_dist"))

(defun %func-expr-within-group-safe (node)
  "Return the WITHIN GROUP order-item list of FUNC-EXPR NODE when present,
guarded for pre-merge ASTs lacking FUNC-EXPR-WITHIN-GROUP."
  (and (func-expr-p node)
       (fboundp 'asql.sql::func-expr-within-group)
       (funcall 'asql.sql::func-expr-within-group node)))

(defun %wg-node-p (node)
  (not (null (%func-expr-within-group-safe node))))

(defun %wg-subexprs-no-subquery (e)
  "Direct sub-expressions of E including WITHIN GROUP ORDER BY items,
never entering subqueries."
  (let ((wg (%func-expr-within-group-safe e)))
    (if wg
        (append (expr-subexprs e) (mapcar #'order-item-expr wg))
        (expr-subexprs e))))

(defun %wg-expr-has-any-p (e)
  (when e
    (or (%wg-node-p e)
        (some #'%wg-expr-has-any-p (%wg-subexprs-no-subquery e)))))

(defun %wg-stmt-has-any-p (stmt)
  "True when STMT references any WITHIN GROUP call in its clauses."
  (or (some (lambda (it) (%wg-expr-has-any-p (select-item-expr it)))
            (stmt-select-columns stmt))
      (%wg-expr-has-any-p (stmt-select-where stmt))
      (some #'%wg-expr-has-any-p (stmt-select-group-by stmt))
      (%wg-expr-has-any-p (stmt-select-having stmt))
      (some (lambda (oi) (%wg-expr-has-any-p (order-item-expr oi)))
            (stmt-select-order-by stmt))))

(defun %wg-expr-has-agg-p (e)
  "True when E contains any regular aggregate or WITHIN GROUP aggregate call
(never entering subqueries)."
  (when e
    (or (%wg-node-p e)
        (aggregate-func-node-p e)
        (some #'%wg-expr-has-agg-p (%wg-subexprs-no-subquery e)))))

(defun %wg-validate-node (node)
  "Validate a WITHIN GROUP FUNC-EXPR NODE against PostgreSQL 17.12 rules."
  (let* ((nm (string-downcase (func-expr-name node)))
         (wg-items (%func-expr-within-group-safe node))
         (args (func-expr-args node))
         (nargs (length args))
         (nwg (length wg-items)))
    (when (func-expr-over node)
      (error 'sql-runtime-error :code "42809"
             :message (format nil "cannot use WITHIN GROUP with window specification for ~A" nm)))
    (when (func-expr-distinct node)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "DISTINCT is not allowed in ordered-set aggregate ~A" nm)))
    (when (func-expr-star node)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "(*) is not allowed in ordered-set aggregate ~A" nm)))
    (unless (or (member nm *pg-ordered-set-agg-names* :test #'string=)
                (member nm *pg-hypothetical-set-agg-names* :test #'string=))
      (error 'sql-runtime-error :code "42809"
             :message (format nil "~A is not an ordered-set aggregate, so it cannot have WITHIN GROUP" nm)))
    (dolist (a args)
      (when (%wg-expr-has-agg-p a)
        (error 'sql-runtime-error :code "42803"
               :message "aggregate function calls cannot be nested")))
    (when (and (func-expr-filter node) (%wg-expr-has-agg-p (func-expr-filter node)))
      (error 'sql-runtime-error :code "42803"
             :message "misuse of aggregate function in FILTER clause"))
    (dolist (oi wg-items)
      (when (%wg-expr-has-agg-p (order-item-expr oi))
        (error 'sql-runtime-error :code "42803"
               :message "aggregate function calls cannot be nested")))
    (cond
      ((or (string= nm "percentile_cont") (string= nm "percentile_disc"))
       (unless (= nargs 1)
         (error 'sql-runtime-error :code "42883"
                :message (format nil "ordered-set aggregate ~A requires 1 direct argument" nm)))
       (unless (= nwg 1)
         (error 'sql-runtime-error :code "42883"
                :message (format nil "ordered-set aggregate ~A requires 1 WITHIN GROUP ORDER BY item" nm))))
      ((string= nm "mode")
       (unless (= nargs 0)
         (error 'sql-runtime-error :code "42883"
                :message "ordered-set aggregate mode takes no direct arguments"))
       (unless (= nwg 1)
         (error 'sql-runtime-error :code "42883"
                :message "ordered-set aggregate mode requires 1 WITHIN GROUP ORDER BY item")))
      (t
       (unless (and (>= nargs 1) (= nargs nwg))
         (error 'sql-runtime-error :code "42883"
                :message (format nil "hypothetical-set aggregate ~A requires matching direct and WITHIN GROUP argument counts" nm)))
       (when (postgres-dialect-p)
         (do ((a-it args (cdr a-it))
              (w-it wg-items (cdr w-it)))
             ((null a-it))
           (let ((d-coll (expr-explicit-collation (car a-it)))
                 (w-coll (expr-explicit-collation (order-item-expr (car w-it)))))
             (when (and d-coll w-coll (not (string= d-coll w-coll)))
               (error 'sql-runtime-error :code "42P21"
                      :message (format nil "collation mismatch between explicit collations ~S and ~S"
                                       d-coll w-coll))))))))))

(defun %select-collect-agg-and-wg-nodes (stmt)
  "Collect (VALUES REGULAR-AGG-NODES WITHIN-GROUP-NODES) for STMT, validating
WITHIN GROUP usage without delegating to operators.lisp COLLECT-AGG-NODES."
  (let ((reg-acc nil)
        (wg-acc nil)
        (pg-p (postgres-dialect-p)))
    (when (%wg-expr-has-any-p (stmt-select-where stmt))
      (error 'sql-runtime-error :code "42803"
             :message "aggregate functions are not allowed in WHERE"))
    (when (some #'%wg-expr-has-any-p (stmt-select-group-by stmt))
      (error 'sql-runtime-error :code "42803"
             :message "aggregate functions are not allowed in GROUP BY"))
    (labels ((scan (e)
               (when e
                 (cond
                   ((%wg-node-p e)
                    (%wg-validate-node e)
                    (pushnew e wg-acc :test #'eq))
                   (t
                    (when (and pg-p
                               (func-expr-p e)
                               (null (func-expr-over e))
                               (let ((nm (string-downcase (func-expr-name e))))
                                 (member nm *pg-ordered-set-agg-names* :test #'string=)))
                      (error 'sql-runtime-error :code "42809"
                             :message (format nil "WITHIN GROUP is required for ordered-set aggregate ~A"
                                              (string-downcase (func-expr-name e)))))
                    (when (aggregate-func-node-p e)
                      (pushnew e reg-acc :test #'eq))
                    (dolist (c (expr-subexprs e))
                      (scan c)))))))
      (dolist (it (stmt-select-columns stmt)) (scan (select-item-expr it)))
      (scan (stmt-select-having stmt))
      (dolist (oi (stmt-select-order-by stmt)) (scan (order-item-expr oi))))
    (values (nreverse reg-acc) (nreverse wg-acc))))

(defun %wg-resolve-col-pos (col groups)
  "Resolve COL-EXPR against GROUPS to (GI . CI), or NIL if not found in GROUPS."
  (let ((tbl (col-expr-table col))
        (nm (col-expr-name col))
        (eq-fn (if (postgres-dialect-p) #'string= #'string-equal))
        (gi 0))
    (dolist (g groups nil)
      (when (or (null tbl) (and (car g) (funcall eq-fn (car g) tbl)))
        (let ((names (cdr g)))
          (dotimes (ci (length names))
            (when (funcall eq-fn (aref names ci) nm)
              (return-from %wg-resolve-col-pos (cons gi ci))))))
      (incf gi))))

(defun %wg-expr-in-group-by-p (expr group-by groups)
  "True when EXPR matches any expression in GROUP-BY (directly or by resolved column)."
  (some (lambda (g)
          (or (%expr-equiv-p expr g)
              (and (col-expr-p expr)
                   (col-expr-p g)
                   (let ((p1 (%wg-resolve-col-pos expr groups))
                         (p2 (%wg-resolve-col-pos g groups)))
                     (and p1 p2 (equal p1 p2))))))
        group-by))

(defun %wg-resolve-col-in-frame (col frame)
  "True when COL-EXPR resolves to a column in ROWFRAME FRAME."
  (let ((tbl (col-expr-table col))
        (nm (col-expr-name col))
        (eq-fn (if (postgres-dialect-p) #'string= #'string-equal)))
    (some (lambda (cg)
            (and (or (null tbl)
                     (and (colgroup-alias cg) (funcall eq-fn (colgroup-alias cg) tbl)))
                 (let ((names (colgroup-names cg)))
                   (dotimes (i (length names) nil)
                     (when (funcall eq-fn (aref names i) nm)
                       (return t))))))
          (rowframe-groups frame))))

(defun %wg-col-level (col groups outers)
  "Return the nesting level of COL-EXPR: 0 for current GROUPS, 1+ for OUTER
frames, or NIL if unresolved."
  (cond
    ((and groups (%wg-resolve-col-pos col groups)) 0)
    (t
     (let ((lvl 1))
       (dolist (frame outers nil)
         (when (and (rowframe-p frame) (%wg-resolve-col-in-frame col frame))
           (return lvl))
         (incf lvl))))))

(defun %wg-agg-level (node groups outers)
  "Compute the nesting level of a WITHIN GROUP aggregate NODE: the minimum
(innermost) variable level referenced in its WITHIN GROUP ORDER BY items and
FILTER clause, or 0 if none resolve."
  (let ((min-lvl nil))
    (labels ((scan (e)
               (when e
                 (cond
                   ((col-expr-p e)
                    (let ((lvl (%wg-col-level e groups outers)))
                      (when (and lvl (or (null min-lvl) (< lvl min-lvl)))
                        (setq min-lvl lvl))))
                   (t
                    (dolist (c (expr-subexprs e))
                      (scan c)))))))
      (dolist (oi (%func-expr-within-group-safe node))
        (scan (order-item-expr oi)))
      (scan (func-expr-filter node)))
    (or min-lvl 0)))

(defun %wg-validate-direct-arg-grouping (wg-nodes group-by groups &optional outers)
  "In PostgreSQL mode, reject (42803) either:
(a) a direct argument containing a variable at a strictly lower query level
    than an outer-level WITHIN GROUP aggregate, or
(b) ungrouped local columns in direct arguments of WITHIN GROUP aggregates."
  (when (postgres-dialect-p)
    (when outers
      (dolist (node wg-nodes)
        (let ((agg-lvl (%wg-agg-level node groups outers)))
          (when (> agg-lvl 0)
            (labels ((check-level (e)
                       (when e
                         (cond
                           ((col-expr-p e)
                            (let ((lvl (%wg-col-level e groups outers)))
                              (when (and lvl (< lvl agg-lvl))
                                (error 'sql-runtime-error :code "42803"
                                       :message "outer-level aggregate cannot contain a lower-level variable in its direct arguments"))))
                           (t
                            (dolist (c (expr-subexprs e))
                              (check-level c)))))))
              (dolist (a (func-expr-args node))
                (check-level a)))))))
    (when groups
      (labels ((check (e)
                 (when e
                   (cond
                     ((%wg-expr-in-group-by-p e group-by groups) nil)
                     ((col-expr-p e)
                      (when (%wg-resolve-col-pos e groups)
                        (let ((label (if (col-expr-table e)
                                         (format nil "~A.~A" (col-expr-table e) (col-expr-name e))
                                         (col-expr-name e))))
                          (error 'sql-runtime-error :code "42803"
                                 :message (format nil "column \"~A\" must appear in the GROUP BY clause or be used in an aggregate function"
                                                  label)))))
                     (t
                      (dolist (c (expr-subexprs e))
                        (check c)))))))
        (dolist (node wg-nodes)
          (dolist (a (func-expr-args node))
            (check a)))))))

(defun %wg-parse-fraction (val)
  "Parse and validate a single percentile fraction in [0, 1].
Returns :NULL for SQL NULL, or a finite double-float in [0.0d0, 1.0d0].
Raises SQLSTATE 22023 for NaN, Infinity, < 0, or > 1."
  (cond
    ((or (sql-null-p val) (eq val :null)) :null)
    ((let ((sk (pg-special-float-kind val)))
       (when sk
         (error 'sql-runtime-error :code "22023"
                :message (format nil "percentile value ~A is not between 0 and 1"
                                 (pg-special-float-string sk)))))
     nil)
    ((integerp val)
     (let ((p (float val 1.0d0)))
       (when (or (< p 0.0d0) (> p 1.0d0))
         (error 'sql-runtime-error :code "22023"
                :message (format nil "percentile value ~A is not between 0 and 1" val)))
       p))
    ((floatp val)
     (cond
       ((/= val val)
        (error 'sql-runtime-error :code "22023"
               :message "percentile value NaN is not between 0 and 1"))
       ((/= (- val val) 0.0d0)
        (error 'sql-runtime-error :code "22023"
               :message (format nil "percentile value ~A is not between 0 and 1"
                                (if (< val 0.0d0) "-Infinity" "Infinity"))))
       (t
        (let ((p (float val 1.0d0)))
          (when (or (< p 0.0d0) (> p 1.0d0))
            (error 'sql-runtime-error :code "22023"
                   :message (format nil "percentile value ~A is not between 0 and 1"
                                    (sql-to-text p))))
          p))))
    ((stringp val)
     (let* ((parsed (pg-parse-float val "double precision"))
            (sk (pg-special-float-kind parsed)))
       (when sk
         (error 'sql-runtime-error :code "22023"
                :message (format nil "percentile value ~A is not between 0 and 1"
                                 (pg-special-float-string sk))))
       (let ((p (float parsed 1.0d0)))
         (when (or (/= p p) (< p 0.0d0) (> p 1.0d0))
           (error 'sql-runtime-error :code "22023"
                  :message (format nil "percentile value ~A is not between 0 and 1"
                                   (sql-to-text p))))
         p)))
    (t
     (error 'sql-runtime-error :code "22023"
            :message (format nil "percentile value ~A is not between 0 and 1" val)))))

(defun %wg-array-arg-p (arg-expr arg-val ec)
  (and (not (sql-null-p arg-val))
       (or (%pg-array-ast-p arg-expr ec)
           (and (stringp arg-val)
                (let ((ts (pg-trim-ws arg-val)))
                  (and (>= (length ts) 2)
                       (or (char= (char ts 0) #\{)
                           (char= (char ts 0) #\[))))))))

(defun %wg-validate-fraction-tree (tree depth)
  (if (= depth 0)
      (%wg-parse-fraction tree)
      (dolist (ch tree)
        (%wg-validate-fraction-tree ch (1- depth)))))

(defun %wg-numeric-value (val fn-name)
  (cond
    ((integerp val) (float val 1.0d0))
    ((floatp val)
     (cond ((/= val val) "NaN")
           ((/= (- val val) 0.0d0) (if (< val 0.0d0) "-Infinity" "Infinity"))
           (t (float val 1.0d0))))
    ((stringp val)
     (let ((sk (pg-special-float-kind val)))
       (if sk
           (pg-special-float-string sk)
           (pg-parse-float val "double precision"))))
    (t
     (error 'sql-runtime-error :code "22P02"
            :message (format nil "~A requires numeric input" fn-name)))))

(defun %wg-compare-numeric (a b dir coll)
  (let* ((sa (pg-special-float-kind a))
         (sb (pg-special-float-kind b))
         (c (cond
              ((or sa sb)
               (let ((ra (case sa (:neg-inf 0) ((nil) 1) (:pos-inf 2) (:nan 3)))
                     (rb (case sb (:neg-inf 0) ((nil) 1) (:pos-inf 2) (:nan 3))))
                 (cond ((< ra rb) -1) ((> ra rb) 1) (t 0))))
              (t (sql-value-compare a b coll)))))
    (if (eq dir :desc) (- c) c)))

(defun %wg-percentile-cont-scalar (p vec has-nan)
  (when has-nan
    (return-from %wg-percentile-cont-scalar "NaN"))
  (let* ((n (length vec))
         (rn (* p (float (1- n) 1.0d0)))
         (frn (floor rn))
         (crn (ceiling rn))
         (lo (aref vec frn))
         (hi (aref vec crn)))
    (if (= frn crn)
        lo
        (let ((slo (pg-special-float-kind lo))
              (shi (pg-special-float-kind hi)))
          (cond
            ((or slo shi)
             (cond
               ((or (eq slo :nan) (eq shi :nan)) "NaN")
               ((and slo shi (not (eq slo shi))) "NaN")
               (slo lo)
               (t hi)))
            (t
             (+ lo (* (- rn (float frn 1.0d0)) (- hi lo)))))))))

(defun %wg-percentile-disc-scalar (p vec)
  (let* ((n (length vec))
         (idx (max 0 (min (1- n) (1- (ceiling (* p (float n 1.0d0))))))))
    (aref vec idx)))

(defun %wg-collect-sorted-single (oi wg-rows groups db params outers numeric-p fn-name)
  "Evaluate OI over WG-ROWS, drop NULLs, and sort non-NULL values.
Returns (VALUES SORTED-VEC HAS-NAN)."
  (let* ((expr (order-item-expr oi))
         (dir (order-item-dir oi))
         (nulls (agg-order-nulls-effective dir (order-item-nulls oi)))
         (coll (expr-collation-name expr db groups))
         (vals nil)
         (has-nan nil))
    (dolist (r wg-rows)
      (let* ((ec (make-ectx :frame (row->frame groups r) :outers outers
                            :db db :params params))
             (v (eval-expr expr ec)))
        (unless (sql-null-p v)
          (if numeric-p
              (let ((nv (%wg-numeric-value v fn-name)))
                (when (eq (pg-special-float-kind nv) :nan)
                  (setq has-nan t))
                (push nv vals))
              (push v vals)))))
    (if (null vals)
        (values (make-array 0) nil)
        (let ((sorted (sort vals
                            (lambda (a b)
                              (< (if numeric-p
                                     (%wg-compare-numeric a b dir coll)
                                     (order-compare-values a b dir nulls coll))
                                 0)))))
          (values (coerce sorted 'vector) has-nan)))))

(defun %wg-eval-percentile (node is-disc-p wg-rows groups db params outers direct-ec)
  (let* ((fn-name (if is-disc-p "percentile_disc" "percentile_cont"))
         (arg-expr (first (func-expr-args node)))
         (oi (first (%func-expr-within-group-safe node)))
         (arg-val (eval-expr arg-expr direct-ec)))
    (if (%wg-array-arg-p arg-expr arg-val direct-ec)
        (multiple-value-bind (tree dims) (%pg-array-parse-with-bounds arg-val)
          (when (null dims)
            (return-from %wg-eval-percentile "{}"))
          (let ((depth (length dims)))
            (%wg-validate-fraction-tree tree depth)
            (multiple-value-bind (vec has-nan)
                (%wg-collect-sorted-single oi wg-rows groups db params outers
                                           (not is-disc-p) fn-name)
              (when (= (length vec) 0)
                (return-from %wg-eval-percentile +sql-null+))
              (labels ((map-tree (tr d)
                         (if (= d 0)
                             (let ((p (%wg-parse-fraction tr)))
                               (if (eq p :null)
                                   +sql-null+
                                   (if is-disc-p
                                       (%wg-percentile-disc-scalar p vec)
                                       (%wg-percentile-cont-scalar p vec has-nan))))
                             (mapcar (lambda (ch) (map-tree ch (1- d))) tr))))
                (%pg-render-array-tree (map-tree tree depth) depth)))))
        (let ((p (%wg-parse-fraction arg-val)))
          (when (eq p :null)
            (return-from %wg-eval-percentile +sql-null+))
          (multiple-value-bind (vec has-nan)
              (%wg-collect-sorted-single oi wg-rows groups db params outers
                                         (not is-disc-p) fn-name)
            (when (= (length vec) 0)
              (return-from %wg-eval-percentile +sql-null+))
            (if is-disc-p
                (%wg-percentile-disc-scalar p vec)
                (%wg-percentile-cont-scalar p vec has-nan)))))))

(defun %wg-eval-mode (node wg-rows groups db params outers)
  (let* ((oi (first (%func-expr-within-group-safe node)))
         (dir (order-item-dir oi))
         (nulls (agg-order-nulls-effective dir (order-item-nulls oi)))
         (coll (expr-collation-name (order-item-expr oi) db groups)))
    (multiple-value-bind (vec _has-nan)
        (%wg-collect-sorted-single oi wg-rows groups db params outers nil "mode")
      (declare (ignore _has-nan))
      (let ((n (length vec)))
        (when (= n 0)
          (return-from %wg-eval-mode +sql-null+))
        (let ((best-val (aref vec 0))
              (best-cnt 1)
              (cur-val (aref vec 0))
              (cur-cnt 1))
          (loop for i from 1 below n do
            (let ((v (aref vec i)))
              (if (= (order-compare-values v cur-val dir nulls coll) 0)
                  (incf cur-cnt)
                  (progn
                    (when (> cur-cnt best-cnt)
                      (setq best-val cur-val best-cnt cur-cnt))
                    (setq cur-val v cur-cnt 1)))))
          (when (> cur-cnt best-cnt)
            (setq best-val cur-val))
          best-val)))))

(defun %wg-coerce-hyp-val (val sample-val)
  (cond
    ((sql-null-p val) val)
    ((and (stringp val) (integerp sample-val))
     (pg-parse-integer val "integer"))
    ((and (stringp val) (floatp sample-val))
     (pg-parse-float val "double precision"))
    ((and (or (integerp val) (floatp val))
          (stringp sample-val)
          (null (pg-special-float-kind sample-val)))
     (error 'sql-runtime-error :code "42804"
            :message (format nil "WITHIN GROUP types text and ~A cannot be matched"
                             (if (integerp val) "integer" "double precision"))))
    (t val)))

(defun %wg-eval-hypothetical (node nm wg-rows groups db params outers direct-ec)
  (let* ((wg-items (%func-expr-within-group-safe node))
         (eff-items (mapcar (lambda (oi)
                              (let ((dir (order-item-dir oi)))
                                (make-order-item
                                 :expr (order-item-expr oi)
                                 :dir dir
                                 :nulls (agg-order-nulls-effective
                                         dir (order-item-nulls oi)))))
                            wg-items))
         (colls (mapcar (lambda (oi a)
                          (or (expr-explicit-collation (order-item-expr oi))
                              (expr-explicit-collation a)
                              (expr-collation-name (order-item-expr oi) db groups)))
                        wg-items (func-expr-args node)))
         (hyp-raw (mapcar (lambda (a) (eval-expr a direct-ec))
                          (func-expr-args node)))
         (row-keys nil))
    (dolist (r wg-rows)
      (let ((ec (make-ectx :frame (row->frame groups r) :outers outers
                           :db db :params params)))
        (push (mapcar (lambda (oi) (eval-expr (order-item-expr oi) ec))
                      wg-items)
              row-keys)))
    (setq row-keys (nreverse row-keys))
    ;; Coerce hypothetical direct arguments against sample non-NULL column values
    (let ((hyp-vals nil)
          (j 0))
      (dolist (hv hyp-raw)
        (let ((sample nil))
          (dolist (rk row-keys)
            (let ((cv (nth j rk)))
              (unless (sql-null-p cv)
                (setq sample cv)
                (return))))
          (push (if sample (%wg-coerce-hyp-val hv sample) hv) hyp-vals))
        (incf j))
      (setq hyp-vals (nreverse hyp-vals))
      (let ((n (length row-keys))
            (strict-before 0)
            (equal-count 0)
            (before-keys nil))
        (dolist (rk row-keys)
          (let ((c (compare-key-lists rk hyp-vals eff-items colls)))
            (cond ((< c 0)
                   (incf strict-before)
                   (push rk before-keys))
                  ((= c 0)
                   (incf equal-count)))))
        (cond
          ((string= nm "rank")
           (1+ strict-before))
          ((string= nm "dense_rank")
           (let ((distinct-before 0))
             (when before-keys
               (let ((sorted (sort before-keys
                                   (lambda (a b)
                                     (< (compare-key-lists a b eff-items colls) 0)))))
                 (setq distinct-before 1)
                 (let ((prev (first sorted)))
                   (dolist (k (rest sorted))
                     (when (/= (compare-key-lists k prev eff-items colls) 0)
                       (incf distinct-before)
                       (setq prev k))))))
             (1+ distinct-before)))
          ((string= nm "percent_rank")
           (if (zerop n)
               0.0d0
               (float (/ strict-before n) 1.0d0)))
          ((string= nm "cume_dist")
           (float (/ (+ strict-before equal-count 1) (1+ n)) 1.0d0)))))))

(defun %wg-compute-bucket-values (wg-nodes rows groups db params outers bframe amap)
  "Evaluate all WITHIN GROUP aggregate nodes for one bucket and return an EQ hash table."
  (let ((wg-amap (make-hash-table :test 'eq))
        (direct-ec (make-ectx :frame bframe :outers outers :db db :params params :agg amap)))
    (dolist (node wg-nodes wg-amap)
      (let* ((nm (string-downcase (func-expr-name node)))
             (wg-rows (aggregate-filter-rows node rows groups db params outers))
             (val (cond
                    ((string= nm "percentile_cont")
                     (%wg-eval-percentile node nil wg-rows groups db params outers direct-ec))
                    ((string= nm "percentile_disc")
                     (%wg-eval-percentile node t wg-rows groups db params outers direct-ec))
                    ((string= nm "mode")
                     (%wg-eval-mode node wg-rows groups db params outers))
                    (t
                     (%wg-eval-hypothetical node nm wg-rows groups db params outers direct-ec)))))
        (setf (gethash node wg-amap) val)))))

(defun %wg-subst-expr (e wg-amap)
  "Return a copy of expression E with every node present in WG-AMAP replaced
by a LIT-EXPR holding its computed bucket value.  Preserves EQ identity for
subtrees containing no WG-AMAP keys (so window-node hashes remain valid)."
  (cond
    ((null e) nil)
    ((and (func-expr-p e) (nth-value 1 (gethash e wg-amap)))
     (let ((v (gethash e wg-amap)))
       (make-lit-expr :value (if (sql-null-p v) :null v))))
    ((not (%wg-expr-has-any-p e)) e)
    ((unary-expr-p e)
     (make-unary-expr :op (unary-expr-op e)
                      :arg (%wg-subst-expr (unary-expr-arg e) wg-amap)))
    ((binary-expr-p e)
     (make-binary-expr :op (binary-expr-op e)
                       :left (%wg-subst-expr (binary-expr-left e) wg-amap)
                       :right (%wg-subst-expr (binary-expr-right e) wg-amap)))
    ((func-expr-p e)
     (let ((wg (%func-expr-within-group-safe e)))
       (if wg
           (make-func-expr :name (func-expr-name e)
                           :args (mapcar (lambda (a) (%wg-subst-expr a wg-amap))
                                         (func-expr-args e))
                           :distinct (func-expr-distinct e)
                           :star (func-expr-star e)
                           :filter (when (func-expr-filter e)
                                     (%wg-subst-expr (func-expr-filter e) wg-amap))
                           :over (func-expr-over e)
                           :order-by (func-expr-order-by e)
                           :within-group wg)
           (make-func-expr :name (func-expr-name e)
                           :args (mapcar (lambda (a) (%wg-subst-expr a wg-amap))
                                         (func-expr-args e))
                           :distinct (func-expr-distinct e)
                           :star (func-expr-star e)
                           :filter (when (func-expr-filter e)
                                     (%wg-subst-expr (func-expr-filter e) wg-amap))
                           :over (func-expr-over e)
                           :order-by (func-expr-order-by e)))))
    ((case-expr-p e)
     (make-case-expr :operand (when (case-expr-operand e)
                                (%wg-subst-expr (case-expr-operand e) wg-amap))
                     :whens (mapcar (lambda (w)
                                      (cons (%wg-subst-expr (car w) wg-amap)
                                            (%wg-subst-expr (cdr w) wg-amap)))
                                    (case-expr-whens e))
                     :else (when (case-expr-else e)
                             (%wg-subst-expr (case-expr-else e) wg-amap))))
    ((cast-expr-p e)
     (make-cast-expr :arg (%wg-subst-expr (cast-expr-arg e) wg-amap)
                     :type (cast-expr-type e)))
    ((between-expr-p e)
     (make-between-expr :arg (%wg-subst-expr (between-expr-arg e) wg-amap)
                        :low (%wg-subst-expr (between-expr-low e) wg-amap)
                        :high (%wg-subst-expr (between-expr-high e) wg-amap)
                        :not-p (between-expr-not-p e)))
    ((in-expr-p e)
     (make-in-expr :arg (%wg-subst-expr (in-expr-arg e) wg-amap)
                   :items (mapcar (lambda (it) (%wg-subst-expr it wg-amap))
                                  (in-expr-items e))
                   :query (in-expr-query e)
                   :not-p (in-expr-not-p e)))
    ((like-expr-p e)
     (make-like-expr :arg (%wg-subst-expr (like-expr-arg e) wg-amap)
                     :pattern (%wg-subst-expr (like-expr-pattern e) wg-amap)
                     :escape (when (like-expr-escape e)
                               (%wg-subst-expr (like-expr-escape e) wg-amap))
                     :not-p (like-expr-not-p e)
                     :glob-p (like-expr-glob-p e)
                     :ilike-p (like-expr-ilike-p e)))
    ((is-null-expr-p e)
     (make-is-null-expr :arg (%wg-subst-expr (is-null-expr-arg e) wg-amap)
                        :not-p (is-null-expr-not-p e)))
    ((is-distinct-expr-p e)
     (make-is-distinct-expr :left (%wg-subst-expr (is-distinct-expr-left e) wg-amap)
                            :right (%wg-subst-expr (is-distinct-expr-right e) wg-amap)
                            :not-p (is-distinct-expr-not-p e)))
    ((collate-expr-p e)
     (make-collate-expr :arg (%wg-subst-expr (collate-expr-arg e) wg-amap)
                        :collation (collate-expr-collation e)))
    ((row-expr-p e)
     (make-row-expr :items (mapcar (lambda (it) (%wg-subst-expr it wg-amap))
                                   (row-expr-items e))))
    (t e)))

(defun %wg-sort-records (records outnames order-items rec-wg-map db params outers groups)
  "Sort OROW RECORDS when ORDER-ITEMS contains WITHIN GROUP aggregate nodes.
Check positional indices against the original ORDER-ITEM expression so a
substituted integer aggregate result (e.g. 10) is never misinterpreted as
an ORDER BY column position."
  (let ((pairs nil)
        (colls (mapcar (lambda (oi) (expr-collation-name (order-item-expr oi) db groups))
                       order-items)))
    (dolist (rec records)
      (let* ((wg-amap (gethash rec rec-wg-map))
             (rowvals (orow-values rec))
             (outgroup (make-colgroup :alias nil :names outnames :values rowvals))
             (frame (make-rowframe :groups (list outgroup)))
             (baseframe (orow-base-frame rec))
             (ec (make-ectx :frame frame
                            :outers (if baseframe (cons baseframe outers) outers)
                            :db db :params params
                            :agg (orow-agg rec)))
             (keys (mapcar (lambda (oi)
                             (let* ((orig-e (order-item-expr oi))
                                    (pos (order-positional-index orig-e outnames)))
                               (if pos
                                   (aref rowvals pos)
                                   (eval-expr (if wg-amap
                                                  (%wg-subst-expr orig-e wg-amap)
                                                  orig-e)
                                              ec))))
                           order-items)))
        (push (cons rec keys) pairs)))
    (mapcar #'car (sort-pairs-by-keys (nreverse pairs) order-items colls))))

(defun exec-select-simple (stmt db params outer-ectx)
  "Execute a single (non-compound) SELECT statement.
Returns (values COLUMN-NAMES ROWS)."
  (let ((has-inh (and (postgres-dialect-p)
                      (%inherits-from-has-descendants-p db (stmt-select-from stmt))))
        (has-wg (%wg-stmt-has-any-p stmt)))
    ;; Fast path for plain single-table point lookup `SELECT c1, ... FROM t WHERE k = lit`.
    (when (and (null outer-ectx) (not has-inh) (not has-wg))
      (multiple-value-bind (pcols prows phit)
          (%exec-simple-point-lookup stmt db params)
        (when phit
          (return-from exec-select-simple (values pcols prows)))))
    (let* ((outers (if outer-ectx
                       (cons (ectx-frame outer-ectx) (ectx-outers outer-ectx))
                       nil))
           (use-rowid (%stmt-uses-implicit-rowid-p stmt))
           (use-tableoid (and (postgres-dialect-p)
                              (%select-inherits-catalog-nonempty-p db)
                              (%stmt-uses-tableoid-p stmt)))
           ;; a MATCH evaluated anywhere in this statement records itself here,
           ;; which is what bm25()/rank/highlight()/snippet() read back.
           ;; Hash tables are allocated lazily on first use.
           (*fts5-match-context* nil)
           (*fts5-match-ctx-cache* :lazy)
           (*in-subquery-cache* :lazy)
           (*query-collation-cache* (cons db nil))
           (*implicit-rowid-active* use-rowid)
           (*implicit-tableoid-active* use-tableoid)
           (outer-excluded (and outer-ectx (ectx-excluded outer-ectx)))
           (*query-using-alias-groups* nil)
           (*query-paren-join-alias-groups* nil)
           (has-pja (%from-has-paren-join-alias-p (stmt-select-from stmt)))
           (*implicit-rowid-orig-cols* (when (or use-rowid use-tableoid)
                                         (make-hash-table :test 'eq))))
      (multiple-value-bind (fcols frows fused)
          (if (or use-rowid has-inh has-wg has-pja)
              (values nil nil nil)
              (%fused-join-aggregate-fast stmt db params outers))
        (when (and (not fused) (not use-rowid) (not has-inh) (not has-wg) (not has-pja) (null outer-ectx))
          (multiple-value-setq (fcols frows fused)
            (%exec-fused-join-group-by-cond stmt db params outers)))
        (when (and (not fused) (not use-rowid) (not has-inh) (not has-wg) (not has-pja) (null outer-ectx))
          (multiple-value-setq (fcols frows fused)
            (%exec-fused-join-group-by-semi stmt db params outers)))
        (when (and (not fused) (not use-rowid) (not has-inh) (not has-wg) (not has-pja) (null outer-ectx))
          (multiple-value-setq (fcols frows fused)
            (%exec-fused-multi-join-group-by stmt db params outers)))
        (if fused
            (values fcols frows)
            (let* ((from (stmt-select-from stmt))
                   (where (stmt-select-where stmt))
                   (remaining-where where)
                   (rs (if from
                           (let ((has-tvf-lat (or (%from-has-tvf-or-lateral-p from) has-pja)))
                             (or (unless has-tvf-lat
                                   (let ((fts (asql-db-fts-tables db)))
                                     (when (or (and fts (> (hash-table-count fts) 0))
                                               (and (table-ref-p from)
                                                    (string-equal (table-ref-name from) "dbstat")))
                                       (%vtab-row-source from db where params outers))))
                                 (unless (or has-tvf-lat use-rowid has-inh (%temp-shadowed-table-ref-p db from))
                                   (%select-index-source db from where params))
                                 (unless (or has-tvf-lat use-rowid has-inh)
                                   (try-window-topk-rsource stmt db params))
                               (if (and where (not has-tvf-lat) (%has-cross-join-p from))
                                   (%build-cross-with-preds from (conjuncts where) db params outers)
                                   (if (and where (not has-tvf-lat) (not use-rowid) (%pure-inner-join-p from))
                                       (multiple-value-bind (jrs rem)
                                           (%build-inner-join-with-preds from (conjuncts where) db params outers)
                                         (setq remaining-where (when rem (make-and-list rem)))
                                         jrs)
                                       (%select-build-from from db params outers)))))
                         (make-rsource :groups nil :rows (list (make-array 0)))))
                 (groups (rsource-groups rs))
                 (eff-excluded (when (and outer-excluded
                                          (not (some (lambda (g)
                                                       (and (car g)
                                                            (string-equal (car g) "excluded")))
                                                     groups)))
                                 outer-excluded))
                 (width (rsource-width rs))
                 (rows (rsource-rows rs))
                 (pja-hidden (when (and has-pja (postgres-dialect-p))
                               (%collect-paren-join-hidden-aliases from)))
                 (proj (progn
                         (when (and (postgres-dialect-p) (or pja-hidden *query-paren-join-alias-groups*))
                           (dolist (it (stmt-select-columns stmt))
                             (%validate-paren-join-expr (select-item-expr it) groups pja-hidden outers eff-excluded))
                           (%validate-paren-join-expr remaining-where groups pja-hidden outers eff-excluded)
                           (dolist (g (stmt-select-group-by stmt))
                             (%validate-paren-join-expr g groups pja-hidden outers eff-excluded))
                           (%validate-paren-join-expr (stmt-select-having stmt) groups pja-hidden outers eff-excluded))
                         (%expand-projection-smart
                          (stmt-select-columns stmt) groups *implicit-rowid-orig-cols*)))
                 (outnames (progn
                             (let ((ons (coerce (mapcar #'cdr proj) 'vector)))
                               (when (and (postgres-dialect-p) (or pja-hidden *query-paren-join-alias-groups*))
                                 (dolist (d (stmt-select-distinct-on stmt))
                                   (%validate-paren-join-expr d groups pja-hidden outers eff-excluded ons proj "DISTINCT ON"))
                                 (dolist (oi (stmt-select-order-by stmt))
                                   (%validate-paren-join-expr (order-item-expr oi) groups pja-hidden outers eff-excluded ons proj "ORDER BY")))
                               ons)))
                 (ncols (length proj))
                 (having (stmt-select-having stmt))
                 (win-nodes (validate-window-usage stmt))
                 (group-by (expand-group-by (stmt-select-group-by stmt) stmt))
                 (outer-agg-map (and outer-ectx (ectx-agg outer-ectx)))
                 (wg-nodes nil)
                 (own-agg-nodes (let ((raw (if has-wg
                                               (multiple-value-bind (reg wg)
                                                   (%select-collect-agg-and-wg-nodes stmt)
                                                 (setq wg-nodes wg)
                                                 reg)
                                               (collect-agg-nodes stmt))))
                                  (if outer-agg-map
                                      (remove-if (lambda (n)
                                                   (nth-value 1 (gethash n outer-agg-map)))
                                                 raw)
                                      raw)))
                 (lifted-agg-nodes (%collect-lifted-outer-aggs stmt groups db outer-agg-map))
                 (agg-nodes (nconc own-agg-nodes lifted-agg-nodes))
                 (is-agg (or group-by agg-nodes wg-nodes))
                 (cwhere (when remaining-where
                           (let* ((cs (conjuncts remaining-where))
                                  (has-sq-p nil))
                             (labels ((sq-p (e)
                                        (cond
                                          ((null e) nil)
                                          ((or (subquery-expr-p e)
                                               (exists-expr-p e)
                                               (and (in-expr-p e) (in-expr-query e))
                                               (and (quantified-expr-p e) (quantified-expr-query e)))
                                           t)
                                          (t (some #'sq-p (expr-subexprs e))))))
                               (setq has-sq-p (and (cdr cs) (some #'sq-p cs)))
                               (let ((ordered (if (and has-sq-p (some (lambda (c) (not (sq-p c))) cs))
                                                  (make-and-list
                                                   (nconc (remove-if #'sq-p cs)
                                                          (remove-if-not #'sq-p cs)))
                                                  remaining-where)))
                                 (compile-query-expr ordered groups db))))))
                 (single-group-p (and groups (null (cdr groups)))))
            (dolist (e group-by)
              (window-check-misuse e "GROUP BY"))
            (when (and (postgres-dialect-p) group-by (some #'using-group-p groups))
              (%check-pg-using-group-by stmt from groups group-by db))
            (if (and (null is-agg) (null win-nodes))
                ;; ---- Fused non-aggregate, non-window fast path -------------
                ;; Reuses one mutable ROWFRAME/ECTX across all scanned rows,
                ;; compiles projection expressions once, and skips OROW wrapping
                ;; whenever ORDER BY is absent.  Output row vectors are always
                ;; freshly allocated per surviving row.
                (let* ((has-gs (and (postgres-dialect-p) (%pg-proj-has-gs-p proj)))
                       (cproj (unless has-gs (make-array ncols)))
                       (gs-col-specs nil)
                       (gs-srf-specs nil)
                       (frame (make-reusable-frame groups))
                       (cg0 (when single-group-p (car (rowframe-groups frame))))
                       (ec (make-ectx :frame frame :outers outers
                                      :db db :params params :agg outer-agg-map
                                      :excluded eff-excluded))
                       (order-by (stmt-select-order-by stmt))
                       (distinct (stmt-select-distinct stmt))
                       (distinct-on (stmt-select-distinct-on stmt))
                       (acc nil))
                  (if has-gs
                      (multiple-value-setq (gs-col-specs gs-srf-specs)
                        (%pg-compile-select-gs-plan proj groups db))
                      (let ((pidx 0))
                        (dolist (p proj)
                          (setf (aref cproj pidx)
                                (or (%pg-compile-row-to-json-proj (car p) groups db
                                                                  (stmt-select-from stmt))
                                    (compile-query-expr (car p) groups db)))
                          (incf pidx))))
                  (when (and (postgres-dialect-p) (null outer-ectx) (null rows))
                    (%validate-unresolved-cols-empty cwhere ec))
                  (if (or order-by distinct-on)
                      (progn
                        (dolist (r rows)
                          (when groups
                            (if single-group-p
                                (setf (colgroup-values cg0) r)
                                (fill-reusable-frame frame r)))
                          (when (or (null cwhere) (sql-truthy-p (eval-expr cwhere ec)))
                            (if has-gs
                                (%pg-expand-gs-row
                                 gs-col-specs gs-srf-specs ec groups db
                                 (lambda (vals)
                                   (push (make-orow :values vals
                                                    :base-frame (row->frame groups r)
                                                    :agg nil)
                                         acc))
                                 nil
                                 from)
                                (let ((vals (make-array ncols)))
                                  (dotimes (i ncols)
                                    (setf (aref vals i) (%pg-eval-cproj-item (aref cproj i) ec)))
                                  (push (make-orow :values vals
                                                   :base-frame (row->frame groups r)
                                                   :agg nil)
                                        acc)))))
                        (when (and (postgres-dialect-p) (null outer-ectx) (null acc))
                          (if has-gs
                              (dolist (p proj)
                                (%validate-unresolved-cols-empty (car p) ec))
                              (dotimes (i ncols)
                                (%validate-unresolved-cols-empty (aref cproj i) ec)))
                          (dolist (d distinct-on)
                            (%validate-bare-alias-or-cols-empty d outnames ec))
                          (%validate-order-by-empty order-by outnames ec))
                        (let ((records (nreverse acc)))
                          (cond
                            (distinct-on
                             (when order-by
                               (setq records
                                     (if *cte-search-seq-meta*
                                         (%sort-records-fast records outnames proj order-by db params outers groups)
                                         (sort-records records outnames order-by db params outers groups))))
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
                               (setq records
                                     (if *cte-search-seq-meta*
                                         (%sort-records-fast records outnames proj order-by db params outers groups)
                                         (sort-records records outnames order-by db params outers groups))))))
                          (setq records (apply-limit-offset records
                                                            (stmt-select-limit stmt)
                                                            (stmt-select-offset stmt)
                                                            db params outers))
                          (values outnames (mapcar #'orow-values records))))
                      ;; No ORDER BY: emit plain fresh row vectors without OROW wrapping.
                      (let ((gs-stop-cap (when (and has-gs (not distinct))
                                           (%pg-gs-static-limit-cap
                                            (stmt-select-limit stmt)
                                            (stmt-select-offset stmt)
                                            params)))
                            (gs-emitted 0))
                        (dolist (r rows)
                          (when (and gs-stop-cap (>= gs-emitted gs-stop-cap))
                            (return))
                          (when groups
                            (if single-group-p
                                (setf (colgroup-values cg0) r)
                                (fill-reusable-frame frame r)))
                          (when (or (null cwhere) (sql-truthy-p (eval-expr cwhere ec)))
                            (if has-gs
                                (incf gs-emitted
                                      (%pg-expand-gs-row
                                       gs-col-specs gs-srf-specs ec groups db
                                       (lambda (vals) (push vals acc))
                                       (when gs-stop-cap (- gs-stop-cap gs-emitted))
                                       from))
                                (let ((vals (make-array ncols)))
                                  (dotimes (i ncols)
                                    (setf (aref vals i) (%pg-eval-cproj-item (aref cproj i) ec)))
                                  (push vals acc)))))
                        (when (and (postgres-dialect-p) (null outer-ectx) (null acc))
                          (if has-gs
                              (dolist (p proj)
                                (%validate-unresolved-cols-empty (car p) ec))
                              (dotimes (i ncols)
                                (%validate-unresolved-cols-empty (aref cproj i) ec))))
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
                      (rec-wg-map (when wg-nodes (make-hash-table :test 'eq)))
                      (wg-order-by-p (and wg-nodes
                                          (some (lambda (oi)
                                                  (%wg-expr-has-any-p (order-item-expr oi)))
                                                (stmt-select-order-by stmt))))
                      (win-ob-p (and win-nodes (order-by-has-window-p (stmt-select-order-by stmt)))))
                  (when cwhere
                    (let* ((frame (make-reusable-frame groups))
                           (cg0 (when single-group-p (car (rowframe-groups frame))))
                           (ec (make-ectx :frame frame :outers outers
                                          :db db :params params :agg outer-agg-map
                                          :excluded eff-excluded))
                           (acc nil))
                      (dolist (r rows)
                        (when groups
                          (if single-group-p
                              (setf (colgroup-values cg0) r)
                              (fill-reusable-frame frame r)))
                        (when (sql-truthy-p (eval-expr cwhere ec)) (push r acc)))
                      (setq rows (nreverse acc))))
                  (when (and (postgres-dialect-p) (null outer-ectx) (null rows))
                    (let* ((vframe (make-reusable-frame groups))
                           (vec (make-ectx :frame vframe :outers outers
                                           :db db :params params :agg outer-agg-map))
                           (alias-names (loop for si in (stmt-select-columns stmt)
                                              when (select-item-alias si)
                                                collect (select-item-alias si))))
                      (%validate-unresolved-cols-empty cwhere vec)
                      (dolist (p proj)
                        (%validate-unresolved-cols-empty (car p) vec))
                      (dolist (g group-by)
                        (%validate-bare-alias-or-cols-empty g alias-names vec))
                      (%validate-unresolved-cols-empty having vec)
                      (dolist (d (stmt-select-distinct-on stmt))
                        (%validate-bare-alias-or-cols-empty d outnames vec))
                      (%validate-order-by-empty (stmt-select-order-by stmt) outnames vec)))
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
                                   (null wg-nodes)
                                   (null lifted-agg-nodes)
                                   (null outer-agg-map)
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
                                                  :db db :params params
                                                  :excluded eff-excluded))
                               (agg-specs (%compile-agg-specs agg-nodes groups db))
                               (buckets nil))
                        (when wg-nodes
                          (%wg-validate-direct-arg-grouping wg-nodes group-by groups outers))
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
                              (passing nil)
                              (passing-wg nil))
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
                              (when pg-p
                                (%pg-override-derived-array-aggs
                                 amap agg-specs from (gbucket-rows b) groups db params outers))
                              (when outer-agg-map
                                (maphash (lambda (k v)
                                           (unless (nth-value 1 (gethash k amap))
                                             (setf (gethash k amap) v)))
                                         outer-agg-map))
                              (let* ((bframe (row->frame groups rep))
                                     (wg-amap (when wg-nodes
                                                (%wg-compute-bucket-values
                                                 wg-nodes (gbucket-rows b) groups
                                                 db params outers bframe amap)))
                                     (eff-having (if (and wg-amap having)
                                                     (%wg-subst-expr having wg-amap)
                                                     having))
                                     (ec (make-ectx :frame bframe :outers outers :db db :params params
                                                    :agg amap :excluded eff-excluded)))
                                (when (if having-aliases
                                          (let* ((eff-proj (if wg-amap
                                                               (mapcar (lambda (p)
                                                                         (cons (%wg-subst-expr (car p) wg-amap)
                                                                               (cdr p)))
                                                                       proj)
                                                               proj))
                                                 (vals (provisional-project-values eff-proj ec ncols))
                                                 (alias-frame (make-rowframe
                                                               :groups (list (make-colgroup
                                                                              :alias nil
                                                                              :names outnames
                                                                              :values vals))))
                                                 (hec (make-ectx :frame bframe
                                                                 :outers (cons alias-frame outers)
                                                                 :db db :params params :agg amap
                                                                 :excluded eff-excluded)))
                                            (sql-truthy-p (eval-expr eff-having hec)))
                                          (or (null eff-having) (sql-truthy-p (eval-expr eff-having ec))))
                                  (push ec passing)
                                  (when wg-amap
                                    (push wg-amap passing-wg))))))
                          (setq passing (nreverse passing))
                          (when wg-nodes
                            (setq passing-wg (nreverse passing-wg)))
                          (if wg-nodes
                              (progn
                                (setq win-cols (compute-window-columns win-nodes passing db params groups))
                                (let ((row-idx-ht (when win-ob-p (make-hash-table :test 'eq)))
                                      (win-ht (when win-cols (make-hash-table :test 'eq)))
                                      (recs nil)
                                      (ri 0))
                                  (do ((ecs-it passing (cdr ecs-it))
                                       (wg-it passing-wg (cdr wg-it)))
                                      ((null ecs-it))
                                    (let ((ec (car ecs-it))
                                          (wg-amap (car wg-it)))
                                      (when win-ht
                                        (clrhash win-ht)
                                        (dolist (wc win-cols)
                                          (setf (gethash (car wc) win-ht) (aref (cdr wc) ri))))
                                      (let* ((eval-ec (if win-ht
                                                          (make-ectx :frame (ectx-frame ec)
                                                                     :outers (ectx-outers ec)
                                                                     :db (ectx-db ec)
                                                                     :params (ectx-params ec)
                                                                     :agg (ectx-agg ec)
                                                                     :excluded (ectx-excluded ec)
                                                                     :win win-ht)
                                                          ec))
                                             (vals (make-array ncols))
                                             (i 0))
                                        (dolist (p proj)
                                          (setf (aref vals i)
                                                (eval-expr (%wg-subst-expr (car p) wg-amap) eval-ec))
                                          (incf i))
                                        (let ((rec (make-orow :values vals
                                                              :base-frame (ectx-frame ec)
                                                              :agg (ectx-agg ec))))
                                          (setf (gethash rec rec-wg-map) wg-amap)
                                          (when row-idx-ht
                                            (setf (gethash rec row-idx-ht) ri))
                                          (push rec recs))))
                                    (incf ri))
                                  (setq records (nreverse recs))
                                  (setq win-row-idx row-idx-ht)))
                              (let ((cproj (when win-nodes
                                             (let ((v (make-array ncols))
                                                   (pidx 0))
                                               (dolist (p proj v)
                                                 (setf (aref v pidx) (compile-query-expr (car p) groups db))
                                                 (incf pidx))))))
                                (setq win-cols (compute-window-columns win-nodes passing db params groups))
                                (multiple-value-setq (records win-row-idx)
                                  (project-records-with-windows passing win-cols proj ncols cproj win-ob-p)))))))
                      (let ((ecs nil)
                            (cproj (when win-nodes
                                     (let ((v (make-array ncols))
                                           (pidx 0))
                                       (dolist (p proj v)
                                         (setf (aref v pidx) (compile-query-expr (car p) groups db))
                                         (incf pidx))))))
                        (dolist (r rows)
                          (push (make-ectx :frame (row->frame groups r) :outers outers
                                           :db db :params params :agg outer-agg-map
                                           :excluded eff-excluded)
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
                               (cond
                                 (win-row-idx
                                  (sort-records-with-windows records win-cols win-row-idx
                                                             outnames order-by db params outers groups))
                                 (wg-order-by-p
                                  (%wg-sort-records records outnames order-by rec-wg-map db params outers groups))
                                 (t
                                  (%sort-records-fast records outnames proj
                                                      order-by db params outers groups)))))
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
                               (cond
                                 (win-row-idx
                                  (sort-records-with-windows records win-cols win-row-idx
                                                             outnames order-by db params outers groups))
                                 (wg-order-by-p
                                  (%wg-sort-records records outnames order-by rec-wg-map db params outers groups))
                                 (t
                                  (%sort-records-fast records outnames proj
                                                      order-by db params outers groups))))))))
                  ;; ---- LIMIT / OFFSET ----------------------------------------------------
                  (setq records (apply-limit-offset records
                                                    (stmt-select-limit stmt)
                                                    (stmt-select-offset stmt)
                                                    db params outers))
                  (values outnames (mapcar #'orow-values records))))))))))
