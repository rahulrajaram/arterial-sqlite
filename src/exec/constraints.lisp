(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; Constraint validation
;;;; ---------------------------------------------------------------------------

(defun table-check-list (tbl)
  "Every CHECK constraint of TBL as a list of (LABEL . EXPRESSION)."
  (let* ((cols (asql-table-columns tbl))
        (ncols (length cols))
        (out nil))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (dolist (e (colinfo-checks c))
          (push (cons (concatenate 'string (asql-table-name tbl) "."
                                   (colinfo-name c))
                      e)
                out))))
    (dolist (e (asql-table-checks tbl))
      (push (cons (asql-table-name tbl) e) out))
    (nreverse out)))

(defun table-fk-list (tbl)
  "Every FOREIGN KEY of TBL as (CHILD-COLIDX PARENT-TABLE PARENT-COLS)."
  (let* ((cols (asql-table-columns tbl))
        (ncols (length cols))
        (out nil))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (dolist (fk (colinfo-fks c))
          (push (list i (fk-def-parent fk) (fk-def-cols fk)
                      (fk-def-on-delete fk)
                      (fk-def-deferrable fk)
                      (fk-def-initially-deferred fk))
                out))))
    (nreverse out)))

(defun fk-parent-col-name (db spec)
  "Parent column of FOREIGN KEY SPEC; the parent's single-column PRIMARY KEY
when the REFERENCES clause named no column, matching SQLite.  Returns NIL when
the parent has a composite PRIMARY KEY."
  (let ((pcols (third spec)))
    (if pcols
        (first pcols)
        (let ((ptbl (find-table db (second spec))))
          (when ptbl
            (let* ((pcs (asql-table-columns ptbl))
                   (n (length pcs))
                   (name nil)
                   (pk-count 0))
              (dotimes (i n (when (= pk-count 1) name))
                (when (colinfo-primary-key (aref pcs i))
                  (incf pk-count)
                  (setq name (colinfo-name (aref pcs i)))))))))))

(defun fk-foreign-key-mismatch (child parent)
  "Signal SQLite's clean 'foreign key mismatch' error (never 23503 with NIL)."
  (error 'sql-runtime-error :code "XX000"
         :message (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                          child parent)))

(defun fk-parent-key-ok-p (db ptbl pos)
  "T when PTBL's column at POS may be the target of a FOREIGN KEY: it must be
a single-column PRIMARY KEY, a single-column UNIQUE constraint, or covered by
a non-partial, non-expression single-column UNIQUE index on PTBL."
  (let* ((cols (asql-table-columns ptbl))
         (c (aref cols pos))
         (pk-count 0))
    (dotimes (i (length cols))
      (when (colinfo-primary-key (aref cols i))
        (incf pk-count)))
    (or (and (colinfo-primary-key c) (= pk-count 1))
        (colinfo-unique c)
        (when db
          (let ((cname (colinfo-name c))
                (found nil))
            (dolist (ix (table-indexes db ptbl) found)
              (when (and (asql-index-unique ix)
                         (null (asql-index-predicate ix))
                         (null (asql-index-key-exprs ix))
                         (equal (asql-index-columns ix) (list cname)))
                (setq found t))))))))

(defun fk-parent-target-error (db child-name spec)
  "NIL when SPEC's referenced parent key resolves to a PRIMARY KEY or UNIQUE
key of an existing parent table, else the foreign key mismatch message."
  (let* ((ptable (second spec))
         (ptbl (find-table db ptable)))
    (if ptbl
        (let* ((pcol (fk-parent-col-name db spec))
               (pos (and pcol
                         (position pcol (table-col-names ptbl) :test #'string=))))
          (if (and pos (fk-parent-key-ok-p db ptbl pos))
              nil
              (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                      child-name (asql-table-name ptbl))))
        (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                child-name ptable))))

(defun fk-resolve-parent (db child-name spec)
  "Resolve SPEC's referenced parent key for a foreign key of CHILD-NAME.
Returns (values PARENT-TABLE PARENT-COLUMN-NAME); signals a clean foreign key
mismatch error when the parent table or key cannot be resolved."
  (let ((err (fk-parent-target-error db child-name spec)))
    (when err
      (error 'sql-runtime-error :code "XX000" :message err))
    (let* ((ptbl (find-table db (second spec)))
           (pcol (fk-parent-col-name db spec))
           (pos (position pcol (table-col-names ptbl) :test #'string=)))
      (values (asql-table-name ptbl)
              (colinfo-name (aref (asql-table-columns ptbl) pos))))))

(defun validate-checks (tbl rows db params)
  "Evaluate every CHECK constraint of TBL against ROWS.  A CHECK fails only when
it evaluates to FALSE: NULL (unknown) passes, as SQL and SQLite require."
  (let ((checks (table-check-list tbl)))
    (when checks
      (let ((groups (list (cons (asql-table-name tbl) (table-col-name-vec tbl)))))
        (dolist (r rows)
          (let ((ec (make-ectx :frame (row->frame groups r) :db db :params params)))
            (dolist (ck checks)
              (let ((v (eval-expr (cdr ck) ec)))
                (when (and (not (sql-null-p v)) (not (sql-truthy-p v)))
                  (error 'sql-runtime-error :code "23514"
                         :message (format nil "CHECK constraint failed: ~A" (car ck)))))))))))
  t)

(defun fk-parent-buckets (db parent-table parent-col)
  "Value buckets of PARENT-TABLE's PARENT-COL, or NIL when it cannot be resolved."
  (let ((ptbl (find-table db parent-table)))
    (when ptbl
      (let ((pos (position parent-col (table-col-names ptbl) :test #'string=)))
        (when pos (table-col-buckets ptbl pos))))))

(defun %fk-child-deferred-p (db spec)
  "True when a child-side FOREIGN KEY check (INSERT/UPDATE of child) must be
deferred to COMMIT.  ON DELETE RESTRICT governs parent DELETE/UPDATE, not
child INSERT/UPDATE."
  (and (or (asql-db-defer-fk-all db)
           (and (fifth spec) (sixth spec)))
       t))

(defun fk-deferred-p (db spec)
  "True when FOREIGN KEY SPEC must be checked at COMMIT, not per statement.
ON DELETE RESTRICT always fires immediately on parent change, even when the
constraint is declared DEFERRABLE INITIALLY DEFERRED or defer_foreign_keys
is ON (matching SQLite)."
  (and (not (eq (fourth spec) :restrict))
       (%fk-child-deferred-p db spec)))

(defun validate-foreign-keys (tbl rows db &optional force-deferred self-mode self-rows)
  "Enforce TBL's FOREIGN KEYs on ROWS when PRAGMA foreign_keys is ON.
A NULL child value always satisfies the constraint (SQL standard).  A
DEFERRABLE INITIALLY DEFERRED foreign key is skipped here (recording that a
COMMIT-time check is due) unless FORCE-DEFERRED is true, as it is for the
COMMIT-time sweep run by VALIDATE-ALL-FOREIGN-KEYS.
When SELF-MODE is :APPEND or :REPLACE, self-referencing FKs validate parent
keys against SELF-ROWS (combined with existing buckets for :APPEND, or
replacing them for :REPLACE) so multi-row self-referencing INSERT/UPDATE
matches SQLite."
  (when (and db (asql-db-foreign-keys db))
    (let ((cols (asql-table-columns tbl))
          (tname (asql-table-name tbl)))
      (dolist (spec (table-fk-list tbl))
        (if (and (not force-deferred) (%fk-child-deferred-p db spec))
            (setf (asql-db-deferred-fk-pending db) t)
            (multiple-value-bind (ptable pcol)
                (fk-resolve-parent db tname spec)
              (let* ((cidx (first spec))
                     (self-p (and self-mode (string= ptable tname)))
                     (buckets (unless (and self-p (eq self-mode :replace))
                                (fk-parent-buckets db ptable pcol)))
                     (extra-keys (when self-p
                                   (let ((pidx (position pcol (table-col-names tbl) :test #'string=)))
                                     (when pidx
                                       (let ((ht (make-hash-table :test 'equal)))
                                         (dolist (sr self-rows ht)
                                           (let ((sv (aref sr pidx)))
                                             (unless (sql-null-p sv)
                                               (setf (gethash (sql-value-key sv) ht) t))))))))))
                (dolist (r rows)
                  (let ((v (aref r cidx)))
                    (unless (sql-null-p v)
                      (let ((k (sql-value-key v)))
                        (unless (or (and buckets (nth-value 1 (gethash k buckets)))
                                    (and extra-keys (nth-value 1 (gethash k extra-keys))))
                          (error 'sql-runtime-error :code "23503"
                                 :message (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                                  tname
                                                  (colinfo-name (aref cols cidx))
                                                  ptable pcol)))))))))))))
  t)

(defun validate-all-foreign-keys (db)
  "Re-check every FOREIGN KEY of every table of DB (the COMMIT-time deferred
check).  Deferred constraints are evaluated too (FORCE-DEFERRED is true).
Signals SQLSTATE 23503 (or a foreign key mismatch) on the first violation."
  (when (and db (asql-db-foreign-keys db))
    (maphash (lambda (k v)
               (declare (ignore k))
               (validate-foreign-keys v (asql-table-rows v) db t))
             (asql-db-tables db)))
  t)

(defun db-deferred-fk-active-p (db)
  "True when DB declares a DEFERRABLE INITIALLY DEFERRED foreign key (or
PRAGMA defer_foreign_keys is ON) and foreign key enforcement is enabled."
  (and db (asql-db-foreign-keys db)
       (or (asql-db-defer-fk-all db)
           (let ((found nil))
             (maphash (lambda (k v)
                        (declare (ignore k))
                        (unless found
                          (dolist (spec (table-fk-list v))
                            (when (and (fifth spec) (sixth spec)) (setq found t)))))
                      (asql-db-tables db))
             found))))

(defun fk-deferred-commit (db)
  "Discharge DB's deferred FOREIGN KEY obligations.  Called at COMMIT and at
the implicit commit of an autocommit statement."
  (when (asql-db-deferred-fk-pending db)
    (validate-all-foreign-keys db)
    (setf (asql-db-deferred-fk-pending db) nil))
  t)

(defparameter *strict-types* '("INT" "INTEGER" "REAL" "TEXT" "BLOB" "ANY")
  "The only column datatypes a STRICT table may declare.")

(defparameter *non-deterministic-funcs*
  '("random" "randomblob" "changes" "last_insert_rowid" "total_changes"
    "sqlite_version" "sqlite_source_id" "fts5_locale")
  "SQL functions that may not appear in a generated column or index key.")

(defun strict-value-kind (v)
  (cond ((sql-null-p v) "NULL") ((integerp v) "INTEGER") ((floatp v) "REAL")
        ((stringp v) "TEXT") ((sql-blob-p v) "BLOB") (t "value")))

(defun strict-numeric-text (s)
  "Numeric value of S when S is a complete well-formed SQL numeric literal,
else NIL (the TEXT -> number affinity conversion of a STRICT table)."
  (let* ((t1 (string-trim '(#\Space #\Tab #\Newline #\Return) s))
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
            (when (= ed 0) (return-from strict-numeric-text nil))))
        (when (and (> digits 0) (= i n))
          (if isfloat
              (let ((*read-default-float-format* 'double-float))
                (handler-case (float (read-from-string t1) 1.0d0)
                  (error () nil)))
              (handler-case (parse-integer t1) (error () nil))))))))

(defun strict-coerce-value (decl v)
  "Coerce V into STRICT storage class DECL, or :asql-strict-fail."
  (cond
    ((sql-null-p v) v)
    ((string= decl "ANY") v)
    ((string= decl "BLOB") (if (sql-blob-p v) v :asql-strict-fail))
    ((member decl '("INT" "INTEGER") :test #'string=)
     (cond ((integerp v) v)
           ((floatp v) (if (and (= v v) (<= (abs v) 9007199254740992d0)
                                (= v (float (truncate v) 1.0d0)))
                           (truncate v)
                           :asql-strict-fail))
           ((stringp v) (let ((n (strict-numeric-text v)))
                          (if (integerp n) n :asql-strict-fail)))
           (t :asql-strict-fail)))
    ((string= decl "REAL")
     (cond ((floatp v) v)
           ((integerp v) (float v 1.0d0))
           ((stringp v) (let ((n (strict-numeric-text v)))
                          (cond ((null n) :asql-strict-fail)
                                ((floatp n) n)
                                (t (float n 1.0d0)))))
           (t :asql-strict-fail)))
    ((string= decl "TEXT")
     (cond ((stringp v) v)
           ((or (integerp v) (floatp v)) (sql-to-text v))
           (t :asql-strict-fail)))
    (t v)))

(defun strict-check-value (tname c v)
  "Enforce column C's STRICT storage class on V; returns the stored value."
  (let* ((tp (colinfo-type c))
         (u (and (stringp tp) (string-upcase (string-trim '(#\Space #\Tab) tp))))
         (decl (if (and u (member u *strict-types* :test #'string=))
                   u
                   (error 'sql-runtime-error :code "42000"
                          :message (format nil "unknown datatype for ~A.~A: ~A"
                                           tname (colinfo-name c) (or tp "")))))
         (r (strict-coerce-value decl v)))
    (if (eq r :asql-strict-fail)
        (error 'sql-runtime-error :code "23000"
               :message (format nil "cannot store ~A value in STRICT column ~A.~A"
                                (strict-value-kind v) tname (colinfo-name c)))
        r)))

(defun validate-key-expression (e tname cnames what label)
  "Refuse a generated column expression or index key E that SQLite forbids:
subqueries, aggregates, window functions, non-deterministic functions, other
tables and unknown columns."
  (walk-expr
   (lambda (x)
     (cond
       ((or (subquery-expr-p x) (exists-expr-p x)
            (and (in-expr-p x) (in-expr-query x)))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "~A ~A may not use a subquery" what label)))
       ((and (func-expr-p x)
             (or (aggregate-func-node-p x) (func-expr-over x)))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "~A ~A may not use an aggregate or window function" what label)))
       ((and (func-expr-p x)
             (member (string-downcase (func-expr-name x))
                     *non-deterministic-funcs* :test #'string=))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "~A ~A may not use the non-deterministic function ~A()"
                                what label (string-downcase (func-expr-name x)))))
       ((col-expr-p x)
        (when (and (col-expr-table x) (not (string= (col-expr-table x) tname)))
          (error 'sql-runtime-error :code "42000"
                 :message (format nil "~A ~A may not reference another table" what label)))
        (unless (member (col-expr-name x) cnames :test #'string=)
          (error 'sql-runtime-error :code "42703"
                 :message (format nil "no such column: ~A" (col-expr-name x)))))))
   e)
  t)

(defun %generated-col-deps (expr cnames)
  "Deduplicated list of column indices referenced by generated-column EXPR."
  (let ((deps nil))
    (walk-expr
     (lambda (x)
       (when (col-expr-p x)
         (let ((pos (position (col-expr-name x) cnames :test #'string=)))
           (when pos (pushnew pos deps)))))
     expr)
    (nreverse deps)))

(defun %generated-column-order (tname cols)
  "Return generated column indices of COLS in topological dependency order
(dependencies before dependents).  Signals SQLSTATE 42000 on self-references
or circular dependencies."
  (let* ((cvec (if (vectorp cols) cols (coerce cols 'vector)))
         (n (length cvec))
         (cnames (make-array n))
         (state (make-array n :initial-element 0)) ; 0=unvisited, 1=visiting, 2=done
         (post nil))
    (dotimes (i n)
      (setf (aref cnames i) (colinfo-name (aref cvec i))))
    (labels ((visit (i)
               (let ((c (aref cvec i)))
                 (when (colinfo-generated-expr c)
                   (setf (aref state i) 1)
                   (dolist (dep (%generated-col-deps (colinfo-generated-expr c) cnames))
                     (cond
                       ((= dep i)
                        (error 'sql-runtime-error :code "42000"
                               :message (format nil "generated column ~A.~A may not reference itself"
                                                tname (colinfo-name c))))
                       ((colinfo-generated-expr (aref cvec dep))
                        (case (aref state dep)
                          (1 (error 'sql-runtime-error :code "42000"
                                    :message (format nil "generated column ~A.~A has a circular reference through ~A"
                                                     tname (colinfo-name c)
                                                     (colinfo-name (aref cvec dep)))))
                          (0 (visit dep))))))
                   (setf (aref state i) 2)
                   (push i post)))))
      (dotimes (i n)
        (when (= (aref state i) 0)
          (visit i))))
    (nreverse post)))

(defun validate-generated-columns (tname infos)
  "Refuse an ill-formed generated column definition at CREATE TABLE time."
  (let ((cnames (mapcar #'colinfo-name infos)))
    (dolist (c infos)
      (let ((e (colinfo-generated-expr c)))
        (when e
          (when (colinfo-primary-key c)
            (error 'sql-runtime-error :code "42000"
                   :message (format nil "generated column ~A.~A cannot be a PRIMARY KEY"
                                    tname (colinfo-name c))))
          (validate-key-expression e tname cnames "generated column"
                                   (concatenate 'string tname "." (colinfo-name c))))))
    (%generated-column-order tname infos))
  t)

(defun compute-generated-columns (tbl row db params)
  "Fill in every generated column of ROW in topological dependency order."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (has-gen nil))
    (dotimes (i n)
      (when (colinfo-generated-expr (aref cols i))
        (setq has-gen t)
        (return)))
    (when has-gen
      (let* ((tname (asql-table-name tbl))
             (order (%generated-column-order tname cols))
             (groups (list (cons tname (table-col-name-vec tbl)))))
        (dolist (i order)
          (let ((ec (make-ectx :frame (row->frame groups row)
                               :outers nil :db db :params params)))
            (setf (aref row i) (eval-expr (colinfo-generated-expr (aref cols i)) ec)))))))
  row)

(defun check-expression-indexes (tbl all-rows db params)
  "Enforce the UNIQUE constraint of every expression index of TBL.  A NULL in
any key part makes the row distinct, exactly like SQLite."
  (when (and db (asql-db-indexes db))
    (let ((tname (asql-table-name tbl))
          (cnamev (table-col-name-vec tbl)))
      (maphash
       (lambda (k ix)
         (declare (ignore k))
         (when (and (string= (asql-index-table ix) tname)
                    (asql-index-unique ix)
                    (asql-index-key-exprs ix))
           (let ((seen (make-hash-table :test 'equal)))
             (dolist (r all-rows)
               (let* ((ec (make-ectx :frame (row->frame (list (cons tname cnamev)) r)
                                     :db db :params params))
                      (nulls nil)
                      (keys (mapcar (lambda (e)
                                      (let ((v (eval-expr e ec)))
                                        (when (sql-null-p v) (setq nulls t))
                                        (sql-collate-key v (expr-collation-name e db))))
                                    (asql-index-key-exprs ix))))
                 (unless nulls
                   (when (nth-value 1 (gethash keys seen))
                     (error 'sql-runtime-error :code "23505"
                            :message (format nil "UNIQUE constraint failed: index ~A"
                                             (asql-index-name ix))))
                   (setf (gethash keys seen) t)))))))
       (asql-db-indexes db))))
  t)

(defun clear-table-row-caches (tbl)
  "Drop row-derived caches on TBL after any non-append row mutation."
  (setf (asql-table-col-hash tbl) nil
        (asql-table-rows-tail tbl) nil
        (asql-table-unique-cache tbl) nil))

(defun ensure-table-unique-cache (tbl)
  "Return ((COLS COLLS HT) ...) for TBL's PK/UNIQUE constraints, built lazily
once and kept in sync across O(1) EXEC-INSERT appends."
  (let* ((rows (asql-table-rows tbl))
         (cols (asql-table-columns tbl))
         (uc (asql-table-unique-cache tbl)))
    (if (and uc (eq (car uc) rows))
        (cdr uc)
        (let ((entries nil))
          (dolist (cs (unique-constraint-columns tbl))
            (let ((colls (mapcar (lambda (ci) (colinfo-collation (aref cols ci))) cs))
                  (ht (make-hash-table :test 'equal)))
              (dolist (r rows)
                (let ((nulls nil))
                  (dolist (ci cs)
                    (when (sql-null-p (aref r ci)) (setq nulls t)))
                  (unless nulls
                    (setf (gethash (unique-key-values r cs colls) ht) t))))
              (push (list cs colls ht) entries)))
          (setq entries (nreverse entries))
          (setf (asql-table-unique-cache tbl) (cons rows entries))
          entries))))

(defun insert-append-rows-fast (tbl new-rows db params)
  "Validate NEW-ROWS against TBL in O(|NEW-ROWS|) amortized time using the
cached uniqueness hash tables, then append in O(1) via ROWS-TAIL only after
every check succeeds.  Leaves TBL untouched on any error."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (tname (asql-table-name tbl)))
    ;; 1. STRICT / column affinity / NOT NULL on new rows
    (let ((strict-p (asql-table-strict tbl))
          (affs (unless (asql-table-strict tbl)
                  (let ((v (make-array ncols)))
                    (dotimes (i ncols v)
                      (setf (aref v i) (sql-type-affinity (colinfo-type (aref cols i)))))))))
      (dolist (r new-rows)
        (dotimes (i ncols)
          (let ((c (aref cols i)))
            (if strict-p
                (setf (aref r i) (strict-check-value tname c (aref r i)))
                (let ((aff (aref affs i)))
                  (unless (eq aff :blob)
                    (let* ((ov (aref r i))
                           (nv (sql-apply-affinity ov aff)))
                      (unless (eq nv ov) (setf (aref r i) nv))))))
            (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
              (error 'sql-runtime-error :code "23502"
                     :message (format nil "NOT NULL constraint failed: ~A.~A"
                                      tname (colinfo-name c))))))))
    ;; 2. PK / UNIQUE check against cached hash tables (no mutation yet)
    (let ((entries (ensure-table-unique-cache tbl))
          (pending-keys nil))
      (dolist (ent entries)
        (let* ((cs (first ent))
               (colls (second ent))
               (ht (third ent))
               (batch-seen (when (cdr new-rows) (make-hash-table :test 'equal)))
               (ekeys nil))
          (dolist (r new-rows)
            (let ((nulls nil))
              (dolist (ci cs)
                (when (sql-null-p (aref r ci)) (setq nulls t)))
              (unless nulls
                (let ((k (unique-key-values r cs colls)))
                  (when (or (nth-value 1 (gethash k ht))
                            (and batch-seen (nth-value 1 (gethash k batch-seen))))
                    (error 'sql-runtime-error :code "23505"
                           :message (unique-violation-message tbl cs)))
                  (when batch-seen (setf (gethash k batch-seen) t))
                  (push k ekeys)))))
          (push (cons ht ekeys) pending-keys)))
      ;; 3. Unique/expression indexes (skip immediately if none exist on TBL)
      (let ((has-uniq-ix nil)
            (has-expr-ix nil))
        (dolist (ix (table-indexes db tbl))
          (when (asql-index-unique ix)
            (if (asql-index-key-exprs ix)
                (setq has-expr-ix t)
                (setq has-uniq-ix t))))
        (when (or has-uniq-ix has-expr-ix)
          (let ((all (append (asql-table-rows tbl) new-rows)))
            (when has-uniq-ix (validate-unique-indexes tbl all db params))
            (when has-expr-ix (check-expression-indexes tbl all db params)))))
      ;; 4. CHECK & FOREIGN KEY on new rows only
      (validate-checks tbl new-rows db params)
      (validate-foreign-keys tbl new-rows db nil :append new-rows)
      ;; 5. Commit in-memory mutations atomically in O(1)
      (dolist (pe pending-keys)
        (let ((ht (car pe)))
          (dolist (k (cdr pe)) (setf (gethash k ht) t))))
      (let ((old (asql-table-rows tbl)))
        (if old
            (let* ((rt (asql-table-rows-tail tbl))
                   (tail (if (and rt (eq (car rt) old)) (cdr rt) (last old))))
              (setf (cdr tail) new-rows
                    (asql-table-rows-tail tbl) (cons old (last new-rows))))
            (setf (asql-table-rows tbl) new-rows
                  (asql-table-rows-tail tbl) (cons new-rows (last new-rows))
                  (asql-table-unique-cache tbl) (cons new-rows entries)))
        (setf (asql-table-col-hash tbl) nil)))))

(defun validate-row-set (tbl all-rows check-rows db params)
  "Validate constraints for a statement whose post-statement rows are ALL-ROWS.
NOT NULL / CHECK / FOREIGN KEY are evaluated only on CHECK-ROWS (the rows the
statement actually wrote), so loading N rows stays linear instead of re-checking
every stored row per statement; PRIMARY KEY / UNIQUE uniqueness still has to
compare against EVERY row of ALL-ROWS."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (strict-p (asql-table-strict tbl))
         (affs (unless strict-p
                 (let ((v (make-array ncols)))
                   (dotimes (i ncols v)
                     (setf (aref v i) (sql-type-affinity (colinfo-type (aref cols i)))))))))
    (dolist (r check-rows)
      (dotimes (i ncols)
        (let ((c (aref cols i)))
          (if strict-p
              (setf (aref r i) (strict-check-value (asql-table-name tbl) c (aref r i)))
              (let ((aff (aref affs i)))
                (unless (eq aff :blob)
                  (let* ((ov (aref r i))
                         (nv (sql-apply-affinity ov aff)))
                    (unless (eq nv ov) (setf (aref r i) nv))))))
          (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
            (error 'sql-runtime-error :code "23502"
                   :message (format nil "NOT NULL constraint failed: ~A.~A"
                                    (asql-table-name tbl) (colinfo-name c)))))))
    (dolist (cs (unique-constraint-columns tbl))
      (let ((seen (make-hash-table :test 'equal))
            (colls (mapcar (lambda (ci) (colinfo-collation (aref cols ci))) cs)))
        (dolist (r all-rows)
          (let ((nulls nil))
            (dolist (ci cs)
              (when (sql-null-p (aref r ci)) (setq nulls t)))
            (unless nulls
              (let ((k (unique-key-values r cs colls)))
                (when (nth-value 1 (gethash k seen))
                  (error 'sql-runtime-error :code "23505"
                         :message (unique-violation-message tbl cs)))
                (setf (gethash k seen) t))))))))
    (validate-unique-indexes tbl all-rows db params)
    (check-expression-indexes tbl all-rows db params)
  (validate-checks tbl check-rows db params)
  (validate-foreign-keys tbl check-rows db nil :replace all-rows)
  t)

(defun validate-rows (tbl rows db params)
  "Validate NOT NULL / PRIMARY KEY / UNIQUE / CHECK / FOREIGN KEY constraints
for ROWS of TBL when ROWS is the complete post-statement row set."
  (validate-row-set tbl rows rows db params))

(defun table-col-names (tbl)
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (out nil))
    (do ((i (1- n) (1- i)))
        ((< i 0) out)
      (push (colinfo-name (aref cols i)) out))))

(defun table-col-name-vec (tbl)
  "Vector of TBL's column names, cached against the live column vector.
ALTER TABLE installs a fresh column vector, so the cache invalidates itself."
  (let* ((cols (asql-table-columns tbl))
         (cache (asql-table-col-names-cache tbl)))
    (if (and cache (eq (car cache) cols))
        (cdr cache)
        (let ((v (list-to-vec (table-col-names tbl))))
          (setf (asql-table-col-names-cache tbl) (cons cols v))
          v))))

;;; ---------------------------------------------------------------------------
;;; In-memory per-column value index (lookup / range acceleration)
;;; ---------------------------------------------------------------------------
;;;
;;; TABLE-COL-BUCKETS maps every distinct non-NULL value of one column to the
;;; rows holding it, in table order.  TABLE-COL-SORTED returns the same buckets
;;; as a vector sorted by SQL-VALUE-COMPARE, which supports binary-searched
;;; range scans.  Both caches are tagged with the table's current row list, so
;;; any statement that replaces the rows (INSERT, UPDATE, DELETE, ROLLBACK)
;;; invalidates them automatically: a cached bucket can never disagree with the
;;; table it describes.  NULL is never bucketed because `col <op> const` is
;;; unknown for NULL.

(defun table-col-index (tbl colidx)
  "Cache entry #(ROWS BUCKETS SORTED) for column COLIDX of TBL, built on demand."
  (let* ((cache (or (asql-table-col-hash tbl)
                    (setf (asql-table-col-hash tbl) (make-hash-table :test 'eql))))
         (rows (asql-table-rows tbl))
         (entry (gethash colidx cache)))
    (if (and entry (eq (aref entry 0) rows))
        entry
        (let ((ht (make-hash-table :test 'equal))
              (keys nil))
          (dolist (r rows)
            (let ((v (aref r colidx)))
              (unless (sql-null-p v)
                (push r (gethash (sql-value-key v) ht)))))
          ;; restore table order inside each bucket (never mutate during maphash)
          (maphash (lambda (k v) (declare (ignore v)) (push k keys)) ht)
          (dolist (k keys)
            (setf (gethash k ht) (nreverse (gethash k ht))))
          (let ((new (vector rows ht nil)))
            (setf (gethash colidx cache) new)
            new)))))

(defun table-col-buckets (tbl colidx)
  "Hash table mapping SQL-VALUE-KEY of column COLIDX to that column's rows."
  (aref (table-col-index tbl colidx) 1))

(defun %sorted-buckets-from (ht colidx)
  "Sorted vector of (VALUE . ROWS) bucket entries for the bucket table HT, or
the keyword :UNSORTED when the column's values cannot be ordered safely."
  (handler-case
      (let ((acc nil)
            (unordered nil))
        (maphash (lambda (k rows)
                   (declare (ignore k))
                   (let ((v (aref (car rows) colidx)))
                     ;; NaN compares 0 against every number, which would break
                     ;; binary search; such a column keeps the sequential scan.
                     (when (and (floatp v) (not (= v v)))
                       (setq unordered t))
                     (push (cons v rows) acc)))
                 ht)
        (if unordered
            :unsorted
            (list-to-vec
             (stable-sort acc
                          (lambda (a b)
                            (< (sql-value-compare (car a) (car b)) 0))))))
    (error () :unsorted)))

(defun table-col-sorted (tbl colidx)
  "Sorted vector of (VALUE . ROWS) for column COLIDX, or NIL when the column
cannot be binary-searched (the caller then falls back to a full scan)."
  (let* ((entry (table-col-index tbl colidx))
         (sv (aref entry 2)))
    (cond ((vectorp sv) sv)
          ((eq sv :unsorted) nil)
          (t (let ((built (%sorted-buckets-from (aref entry 1) colidx)))
               (if (vectorp built)
                   (progn (setf (aref entry 2) built) built)
                   (progn (setf (aref entry 2) :unsorted) nil)))))))

(defun make-default-row (tbl db params)
  (let* ((cols (asql-table-columns tbl))
         (n (length cols))
         (row (make-array n :initial-element +sql-null+))
         (ec (make-ectx :frame (make-rowframe :groups nil) :db db :params params)))
    (dotimes (i n row)
      (let ((d (colinfo-default (aref cols i))))
        (when d (setf (aref row i) (eval-expr d ec)))))))

