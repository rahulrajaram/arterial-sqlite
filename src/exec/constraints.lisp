(in-package #:asql.exec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*fk-validation-child-temp-p*
            fk-spec-child-col-idxs
            fk-spec-on-delete
            fk-spec-on-update
            fk-spec-match-type
            fk-parent-col-names
            fk-resolve-parent-cols
            fk-action-for-event
            fk-validate-action
            fk-default-values-for-cols
            fk-key-change-map
            fk-apply-set-null-rows
            fk-apply-set-default-rows
            fk-apply-cascade-update-rows
            fk-validate-restrict-or-no-action
            clear-generated-column-order-cache
            unique-deferred-commit
            unique-deferred-clear)
          '#:asql.exec))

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

(defun fk-spec-child-col-idxs (spec)
  "List of child column indices referenced by FK SPEC (single integer or list/vector)."
  (let ((c (first spec)))
    (cond ((listp c) c)
          ((vectorp c) (coerce c 'list))
          (t (list c)))))

(defun fk-spec-on-delete (spec)
  "ON DELETE referential action keyword of FK SPEC."
  (or (fourth spec) :no-action))

(defun fk-spec-on-update (spec)
  "ON UPDATE referential action keyword of FK SPEC."
  (or (seventh spec) :no-action))

(defun fk-spec-match-type (spec)
  "MATCH type keyword of FK SPEC (:simple, :full, or :partial)."
  (or (eighth spec) :simple))

(defun fk-action-for-event (spec event)
  "Effective referential action keyword of FK SPEC for parent EVENT (:DELETE or :UPDATE)."
  (case event
    (:update (fk-spec-on-update spec))
    (t (fk-spec-on-delete spec))))

(defun fk-validate-action (action what)
  "Verify ACTION is a supported SQLite referential action for ON WHAT."
  (unless (member action '(:no-action :restrict :set-null :set-default :cascade))
    (error 'sql-runtime-error :code "42000"
           :message (format nil "unsupported ON ~A action: ~A" what action)))
  action)

(defun table-fk-list (tbl)
  "Every FOREIGN KEY of TBL as
(CHILD-COLIDX PARENT-TABLE PARENT-COLS ON-DELETE DEFERRABLE INITIALLY-DEFERRED ON-UPDATE MATCH-TYPE).
Includes single-column FKs from COLINFO-FKS and composite table-level FKs from
(ASQL-TABLE-FOREIGN-KEYS TBL) when that slot is present on the table struct.
For composite FKs, CHILD-COLIDX is a list of column indices."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (out nil))
    (dotimes (i ncols)
      (let ((c (aref cols i)))
        (dolist (fk (colinfo-fks c))
          (push (list i (fk-def-parent fk) (fk-def-cols fk)
                      (fk-def-on-delete fk)
                      (fk-def-deferrable fk)
                      (fk-def-initially-deferred fk)
                      (fk-def-on-update fk)
                      (or (fk-def-match-type fk) :simple))
                out))))
    (when (fboundp 'asql-table-foreign-keys)
      (let ((tfks (funcall 'asql-table-foreign-keys tbl)))
        (when tfks
          (let ((cnames (table-col-names tbl)))
            (dolist (entry tfks)
              (unless (and (consp entry)
                           (consp (cdr entry))
                           (null (cddr entry))
                           (let ((cn (first entry)))
                             (and (listp cn) cn (every #'stringp cn)))
                           (fk-def-p (second entry)))
                (fk-foreign-key-mismatch
                 (asql-table-name tbl)
                 (if (and (consp entry) (consp (cdr entry)) (fk-def-p (second entry)))
                     (fk-def-parent (second entry))
                     "<invalid>")))
              (let* ((child-names (first entry))
                     (fk (second entry))
                     (cidxs (mapcar (lambda (cn)
                                      (let ((pos (position cn cnames :test #'string=)))
                                        (unless pos
                                          (fk-foreign-key-mismatch (asql-table-name tbl)
                                                                   (fk-def-parent fk)))
                                        pos))
                                    child-names)))
                (push (list (if (and cidxs (null (cdr cidxs))) (first cidxs) cidxs)
                            (fk-def-parent fk)
                            (fk-def-cols fk)
                            (fk-def-on-delete fk)
                            (fk-def-deferrable fk)
                            (fk-def-initially-deferred fk)
                            (fk-def-on-update fk)
                            (or (fk-def-match-type fk) :simple))
                      out)))))))
    (nreverse out)))

(defun %fk-parent-pk-cols (ptbl)
  "Parent table PTBL's PRIMARY KEY column names in PK-ORDINAL order (or table
order if ordinals are unset)."
  (let* ((pcs (asql-table-columns ptbl))
         (n (length pcs))
         (entries nil)
         (has-ord nil))
    (dotimes (i n)
      (let ((c (aref pcs i)))
        (when (colinfo-primary-key c)
          (let ((ord (colinfo-pk-ordinal c)))
            (when (and ord (> ord 0)) (setq has-ord t))
            (push (cons (or ord 0) (colinfo-name c)) entries)))))
    (setq entries (nreverse entries))
    (when has-ord
      (setq entries (stable-sort entries #'< :key #'car)))
    (mapcar #'cdr entries)))

(defvar *fk-validation-child-temp-p* :unspecified
  "When bound to a boolean (not :UNSPECIFIED), tells %FK-CHILD-TEMP-P whether
an ASQL-TABLE child struct (such as a synthetic validation probe in
EXEC-ALTER-ADD-CONSTRAINT at src/exec/engine-ddl-core.lisp:9988) belongs to
the session TEMP catalog instead of relying on EQ table identity.
Callers wrapping VALIDATE-FOREIGN-KEYS around a fresh probe must bind:
  (let ((*fk-validation-child-temp-p* (table-temp-p db tbl))) ...).")

(defun %fk-child-temp-p (db child)
  "True only when CHILD unambiguously identifies a TEMP table in DB.
Accepts an ASQL-TABLE struct (honoring *FK-VALIDATION-CHILD-TEMP-P* when bound
by a caller validating a synthetic probe, else checking exact EQ identity via
TABLE-TEMP-P), an explicit temp./pg_temp. qualified name, or an unqualified
name that exists only in TEMP.  NIL and permanent tables return NIL so a
permanent child never binds to a shadowing TEMP parent."
  (cond
    ((asql-table-p child)
     (if (not (eq *fk-validation-child-temp-p* :unspecified))
         (and *fk-validation-child-temp-p* t)
         (let ((tt (asql-db-temp-tables db)))
           (and tt (eq child (gethash (asql-table-name child) tt))))))
    ((stringp child)
     (let* ((dot (position #\. child))
            (ws '(#\Space #\Tab #\Newline #\Return))
            (schema (and dot (string-downcase (string-trim ws (subseq child 0 dot)))))
            (base (string-trim ws (if dot (subseq child (1+ dot)) child))))
       (cond
         ((or (equal schema "temp") (equal schema "pg_temp"))
          (not (null (gethash base (db-temp-tables db)))))
         (dot
          ;; Explicitly schema-qualified permanent/attached table (e.g. main.t, public.t).
          nil)
         (t
          ;; Unqualified string: permanent takes precedence so a shadowing TEMP
          ;; table never causes a permanent child to bind to a TEMP parent.
          (and (null (find-table db base))
               (not (null (gethash base (db-temp-tables db)))))))))
    (t nil)))

(defun %fk-find-parent-table (db child ptable)
  "Resolve parent table PTABLE for an FK owned by CHILD (an ASQL-TABLE,
table name string, or NIL).  TEMP tables are searched before main/attached
tables only when CHILD identifies a TEMP table; permanent child tables and
NIL/omitted CHILD never bind to a TEMP parent table."
  (when db
    (if (%fk-child-temp-p db child)
        (find-table-for-query db ptable)
        (find-table db ptable))))

(defun fk-parent-col-names (db spec &optional child-name)
  "List of parent column names of FOREIGN KEY SPEC; resolves to the parent's
PRIMARY KEY (single or composite, in PK-ORDINAL order) when REFERENCES named
no columns, matching SQLite.  Searches TEMP tables only when CHILD-NAME
identifies a TEMP table."
  (let ((pcols (third spec)))
    (if pcols
        (if (listp pcols)
            pcols
            (if (and (vectorp pcols) (not (stringp pcols))) (coerce pcols 'list) (list pcols)))
        (let ((ptbl (%fk-find-parent-table db child-name (second spec))))
          (when ptbl (%fk-parent-pk-cols ptbl))))))

(defun fk-parent-col-name (db spec &optional child-name)
  "Single parent column of FOREIGN KEY SPEC; the parent's single-column PRIMARY
KEY when the REFERENCES clause named no column, matching SQLite.  Returns NIL
when the parent key is composite or cannot be resolved.  Searches TEMP tables
only when CHILD-NAME identifies a TEMP table."
  (let ((names (fk-parent-col-names db spec child-name)))
    (when (and names (null (cdr names)))
      (first names))))

(defun fk-foreign-key-mismatch (child parent)
  "Signal SQLite's clean 'foreign key mismatch' error (never 23503 with NIL)."
  (error 'sql-runtime-error :code "XX000"
         :message (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                          child parent)))

(defun %same-col-set-p (a b)
  "T when column name lists A and B contain the exact same distinct names."
  (and (= (length a) (length b))
       (let ((seen nil))
         (every (lambda (x)
                  (and (not (member x seen :test #'string=))
                       (progn (push x seen)
                              (member x b :test #'string=))))
                a))))

(defun fk-parent-key-ok-p (db ptbl pos)
  "T when PTBL's column index POS (integer for single-column FK, or list/vector
of indices for a composite FK) may be the target of a FOREIGN KEY: it must match
the full PRIMARY KEY, a full UNIQUE constraint, or a full non-partial,
non-expression UNIQUE index on PTBL (column order may differ, matching SQLite)."
  (let* ((cols (asql-table-columns ptbl))
         (ncols (length cols))
         (positions (cond ((listp pos) pos)
                          ((vectorp pos) (coerce pos 'list))
                          (t (list pos)))))
    (when (and positions
               (every (lambda (p) (and (integerp p) (>= p 0) (< p ncols)))
                      positions))
      (let* ((req-names (mapcar (lambda (p) (colinfo-name (aref cols p))) positions))
             (pk-names (%fk-parent-pk-cols ptbl)))
        (or (and pk-names (%same-col-set-p req-names pk-names))
            (and (null (cdr positions))
                 (colinfo-unique (aref cols (first positions))))
            (some (lambda (uc) (%same-col-set-p req-names uc))
                  (asql-table-uniques ptbl))
            (when db
              (let ((found nil))
                (dolist (ix (table-indexes db ptbl) found)
                  (when (and (asql-index-unique ix)
                             (null (asql-index-predicate ix))
                             (null (asql-index-key-exprs ix))
                             (%same-col-set-p req-names (asql-index-columns ix)))
                    (setq found t))))))))))

(defun fk-parent-target-error (db child-name spec)
  "NIL when SPEC's referenced parent key resolves to a PRIMARY KEY or UNIQUE
key of an existing parent table (single or composite), else the foreign key
mismatch message."
  (let* ((ptable (second spec))
         (cname-str (if (asql-table-p child-name) (asql-table-name child-name) child-name))
         (ptbl (%fk-find-parent-table db child-name ptable)))
    (if ptbl
        (let* ((cidxs (fk-spec-child-col-idxs spec))
               (pcols (fk-parent-col-names db spec child-name))
               (cnames (table-col-names ptbl))
               (positions (and pcols
                               (= (length pcols) (length cidxs))
                               (mapcar (lambda (cn) (position cn cnames :test #'string=))
                                       pcols))))
          (if (and positions
                   (every #'identity positions)
                   (fk-parent-key-ok-p db ptbl positions))
              nil
              (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                      cname-str (asql-table-name ptbl))))
        (format nil "foreign key mismatch - \"~A\" referencing \"~A\""
                cname-str ptable))))

(defun fk-resolve-parent-cols (db child-name spec)
  "Resolve SPEC's referenced parent key for a foreign key of CHILD-NAME.
Returns (values PARENT-TABLE PARENT-COLUMN-NAME-LIST).  In PostgreSQL dialect,
when the parent table exists, signals 42704 when omitted referenced columns have
no parent PRIMARY KEY, 42703 when an explicit referenced column does not exist,
and 42830 when referenced columns disagree in count or lack a matching PRIMARY
KEY or UNIQUE constraint; preserves XX000 when the parent table cannot be found
(including S67's permanent-to-TEMP contract) and in SQLite dialect."
  (let ((err (fk-parent-target-error db child-name spec)))
    (when err
      (when (postgres-dialect-p)
        (let ((ptbl (%fk-find-parent-table db child-name (second spec))))
          (when ptbl
            (let* ((cidxs (fk-spec-child-col-idxs spec))
                   (pcols (fk-parent-col-names db spec child-name))
                   (cnames (table-col-names ptbl)))
              (cond
                ((and (null (third spec)) (null (%fk-parent-pk-cols ptbl)))
                 (error 'sql-runtime-error :code "42704"
                        :message (format nil "there is no primary key for referenced table \"~A\""
                                         (asql-table-name ptbl))))
                (pcols
                 (dolist (pc pcols)
                   (unless (member pc cnames :test #'string=)
                     (error 'sql-runtime-error :code "42703"
                            :message (format nil "column \"~A\" referenced in foreign key constraint does not exist"
                                             pc))))
                 (unless (= (length pcols) (length cidxs))
                   (error 'sql-runtime-error :code "42830"
                          :message "number of referencing and referenced columns for foreign key disagree"))
                 (let ((positions (mapcar (lambda (cn) (position cn cnames :test #'string=))
                                          pcols)))
                   (unless (fk-parent-key-ok-p db ptbl positions)
                     (error 'sql-runtime-error :code "42830"
                            :message (format nil "there is no unique constraint matching given keys for referenced table \"~A\""
                                             (asql-table-name ptbl)))))))))))
      (error 'sql-runtime-error :code "XX000" :message err))
    (let* ((ptbl (%fk-find-parent-table db child-name (second spec)))
           (cnames (table-col-names ptbl))
           (cols (asql-table-columns ptbl))
           (pcols (fk-parent-col-names db spec child-name)))
      (values (asql-table-name ptbl)
              (mapcar (lambda (cn)
                        (colinfo-name (aref cols (position cn cnames :test #'string=))))
                      pcols)))))

(defun fk-resolve-parent (db child-name spec)
  "Resolve SPEC's referenced parent key for a foreign key of CHILD-NAME.
Returns (values PARENT-TABLE PARENT-COLUMN-NAME) for single-column FKs and
(values PARENT-TABLE PARENT-COLUMN-NAME-LIST) for composite FKs; signals a
clean foreign key mismatch error when the parent table or key cannot be resolved."
  (multiple-value-bind (ptable pcols)
      (fk-resolve-parent-cols db child-name spec)
    (values ptable (if (null (cdr pcols)) (first pcols) pcols))))

(defun %table-has-checks-p (tbl)
  "Cached check whether TBL has any column- or table-level CHECK constraint."
  (or (asql-table-checks tbl)
      (svref (%cached-table-col-meta (asql-table-columns tbl)) 2)))

(defun validate-checks (tbl rows db params)
  "Evaluate every CHECK constraint of TBL against ROWS.  A CHECK fails only when
it evaluates to FALSE: NULL (unknown) passes, as SQL and SQLite require."
  (when (%table-has-checks-p tbl)
    (let ((checks (table-check-list tbl)))
      (when checks
        (let ((groups (list (cons (asql-table-name tbl) (table-col-name-vec tbl)))))
          (dolist (r rows)
            (let ((ec (make-ectx :frame (row->frame groups r) :db db :params params)))
              (dolist (ck checks)
                (let ((v (eval-expr (cdr ck) ec)))
                  (when (and (not (sql-null-p v)) (not (sql-truthy-p v)))
                    (error 'sql-runtime-error :code "23514"
                           :message (format nil "CHECK constraint failed: ~A" (car ck))))))))))))
  t)

(defun fk-parent-buckets (db parent-table parent-col &optional child)
  "Value buckets of PARENT-TABLE's PARENT-COL (a column name string for a
single-column FK, or a list/vector of column names for a composite FK), or NIL
when it cannot be resolved.  Parent rows with a NULL in any key column are
omitted (MATCH SIMPLE).  Resolves TEMP tables only when CHILD identifies a
TEMP table; when CHILD is NIL or omitted, searches permanent tables only."
  (let ((ptbl (%fk-find-parent-table db child parent-table)))
    (when ptbl
      (let ((pcols (cond ((listp parent-col) parent-col)
                         ((and (vectorp parent-col) (not (stringp parent-col))) (coerce parent-col 'list))
                         (t (list parent-col))))
            (cnames (table-col-names ptbl)))
        (cond
          ((null pcols) nil)
          ((null (cdr pcols))
           (let ((pos (position (first pcols) cnames :test #'string=)))
             (when pos (table-col-buckets ptbl pos))))
          (t
           (let ((positions (mapcar (lambda (cn) (position cn cnames :test #'string=))
                                    pcols)))
             (when (every #'identity positions)
               (let ((ht (make-hash-table :test 'equal)))
                 (dolist (r (asql-table-rows ptbl) ht)
                   (let ((has-null nil)
                         (key nil))
                     (dolist (p positions)
                       (let ((v (aref r p)))
                         (if (sql-null-p v)
                             (setq has-null t)
                             (push (sql-value-key v) key))))
                     (unless has-null
                       (push r (gethash (nreverse key) ht))))))))))))))

(defun %fk-row-key (row col-idxs)
  "Lookup key for ROW at COL-IDXS (string for single col, list of strings for
composite), or NIL when any key column is SQL NULL (MATCH SIMPLE)."
  (if (null (cdr col-idxs))
      (let ((v (aref row (first col-idxs))))
        (unless (sql-null-p v)
          (sql-value-key v)))
      (let ((key nil))
        (dolist (ci col-idxs (nreverse key))
          (let ((v (aref row ci)))
            (when (sql-null-p v)
              (return-from %fk-row-key nil))
            (push (sql-value-key v) key))))))

(defun %fk-format-cols (names)
  (format nil "~{~A~^, ~}" names))

(defun %fk-child-deferred-p (db spec)
  "True when a child-side FOREIGN KEY check (INSERT/UPDATE of child) must be
deferred to COMMIT.  ON DELETE/UPDATE RESTRICT governs parent DELETE/UPDATE, not
child INSERT/UPDATE.  In PostgreSQL dialect mode, consults active tx-scoped
SET CONSTRAINTS mode via %DEFERRED-CONSTRAINT-MODE when bound (ALL mode only;
named FK lookup requires constraint name/table on SPEC).  Non-deferrable FKs
stay immediate even under :DEFERRED."
  (let ((deferrable-p (and (fifth spec) t))
        (init-deferred-p (and (sixth spec) t)))
    (cond
      ((asql-db-defer-fk-all db) t)
      ((and (postgres-dialect-p) (fboundp '%deferred-constraint-mode))
       (case (funcall '%deferred-constraint-mode db nil)
         (:immediate nil)
         (:deferred deferrable-p)
         (otherwise (and deferrable-p init-deferred-p))))
      (t (and deferrable-p init-deferred-p)))))

(defun fk-deferred-p (db spec &optional (event :delete))
  "True when FOREIGN KEY SPEC must be checked at COMMIT, not per statement.
ON DELETE/UPDATE RESTRICT always fires immediately on parent change, even when
the constraint is declared DEFERRABLE INITIALLY DEFERRED or defer_foreign_keys
is ON (matching SQLite)."
  (and (not (eq (fk-action-for-event spec event) :restrict))
       (%fk-child-deferred-p db spec)))

(defun fk-default-values-for-cols (tbl col-idxs db params)
  "Evaluate the declared DEFAULT expression (or +SQL-NULL+ when none) for each
column index in COL-IDXS of TBL."
  (let ((cols (asql-table-columns tbl))
        (ec (make-ectx :frame (make-rowframe :groups nil) :db db :params params)))
    (mapcar (lambda (ci)
              (let ((d (colinfo-default (aref cols ci))))
                (if d (eval-expr d ec) +sql-null+)))
            col-idxs)))

(defun %fk-float-sign-changed-p (orow nrow idx-list)
  "True when any column in IDX-LIST is a non-NaN float whose sign bit changed
between OROW and NROW (e.g. -0.0d0 -> +0.0d0, which share SQL-VALUE-KEY 0).
Guards against NaN so (= ov nv) never signals FLOATING-POINT-INVALID-OPERATION."
  (some (lambda (ci)
          (let ((ov (aref orow ci))
                (nv (aref nrow ci)))
            (and (floatp ov) (floatp nv)
                 (not (or #+sbcl (or (sb-ext:float-nan-p ov)
                                     (sb-ext:float-nan-p nv))
                          #-sbcl (and (fboundp 'rtree-nan-p)
                                      (or (rtree-nan-p ov)
                                          (rtree-nan-p nv)))))
                 (handler-case
                     (and (= ov nv)
                          (not (eql (float-sign ov) (float-sign nv))))
                   (arithmetic-error () nil)))))
        idx-list))

(defun fk-key-change-map (old-rows new-rows pidxs)
  "Compare OLD-ROWS and NEW-ROWS across parent key indices PIDXS.
Returns (values REMOVED-HT UPDATED-HT) where:
- REMOVED-HT maps each non-NULL key present in OLD-ROWS but absent in NEW-ROWS to T.
- UPDATED-HT maps each old non-NULL key to the list of new column values when
  OLD-ROWS and NEW-ROWS have equal length and pair positionally with a changed
  non-NULL key.  In PostgreSQL dialect mode, a float sign-bit change such as
  -0.0d0 -> +0.0d0 (same SQL-VALUE-KEY) is also recorded so ON UPDATE CASCADE
  propagates the new representation.
Note: callers performing UPDATE must pass OLD-ROWS and NEW-ROWS in matching
positional row order (as EXEC-UPDATE does); when row counts differ (e.g. DELETE
or INSERT), UPDATED-HT is empty and only REMOVED-HT is populated."
  (let ((idx-list (cond ((listp pidxs) pidxs)
                        ((vectorp pidxs) (coerce pidxs 'list))
                        (t (list pidxs))))
        (pg-p (postgres-dialect-p))
        (gone (make-hash-table :test 'equal))
        (live (make-hash-table :test 'equal))
        (removed (make-hash-table :test 'equal))
        (updated (make-hash-table :test 'equal)))
    (dolist (r old-rows)
      (let ((k (%fk-row-key r idx-list)))
        (when k (setf (gethash k gone) t))))
    (dolist (r new-rows)
      (let ((k (%fk-row-key r idx-list)))
        (when k (setf (gethash k live) t))))
    (maphash (lambda (k v)
               (declare (ignore v))
               (unless (nth-value 1 (gethash k live))
                 (setf (gethash k removed) t)))
             gone)
    (when (and old-rows new-rows (= (length old-rows) (length new-rows)))
      (mapc (lambda (orow nrow)
              (let ((ok (%fk-row-key orow idx-list))
                    (nk (%fk-row-key nrow idx-list)))
                (when (and ok nk
                           (or (not (equal ok nk))
                               (and pg-p
                                    (%fk-float-sign-changed-p orow nrow idx-list))))
                  (setf (gethash ok updated)
                        (mapcar (lambda (pidx) (aref nrow pidx)) idx-list)))))
            old-rows new-rows))
    (values removed updated)))

(defun fk-apply-set-null-rows (ctbl cidxs match-fn db params)
  "Return (values NEW-ROWS CHANGED-ROWS) with every column in CIDXS set to SQL
NULL for rows matching MATCH-FN, generated columns recomputed, and validated
via VALIDATE-ROW-SET without mutating CTBL."
  (let ((idx-list (cond ((listp cidxs) cidxs)
                        ((vectorp cidxs) (coerce cidxs 'list))
                        (t (list cidxs))))
        (newrows nil)
        (changed nil))
    (dolist (r (asql-table-rows ctbl))
      (if (funcall match-fn r)
          (let ((nr (vec-copy r)))
            (dolist (ci idx-list)
              (setf (aref nr ci) +sql-null+))
            (compute-generated-columns ctbl nr db params)
            (push nr changed)
            (push nr newrows))
          (push r newrows)))
    (setq newrows (nreverse newrows)
          changed (nreverse changed))
    (when changed
      (validate-row-set ctbl newrows changed db params))
    (values newrows changed)))

(defun fk-apply-set-default-rows (ctbl cidxs match-fn db params)
  "Return (values NEW-ROWS CHANGED-ROWS) with every column in CIDXS reset to its
declared DEFAULT (or SQL NULL when omitted, evaluated lazily on the first
matching row) for rows matching MATCH-FN, generated columns recomputed, and
validated via VALIDATE-ROW-SET without mutating CTBL."
  (let ((idx-list (cond ((listp cidxs) cidxs)
                        ((vectorp cidxs) (coerce cidxs 'list))
                        (t (list cidxs))))
        (defaults nil)
        (defaults-ready nil)
        (newrows nil)
        (changed nil))
    (dolist (r (asql-table-rows ctbl))
      (if (funcall match-fn r)
          (progn
            (unless defaults-ready
              (setq defaults (fk-default-values-for-cols ctbl idx-list db params)
                    defaults-ready t))
            (let ((nr (vec-copy r)))
              (mapc (lambda (ci dv) (setf (aref nr ci) dv)) idx-list defaults)
              (compute-generated-columns ctbl nr db params)
              (push nr changed)
              (push nr newrows)))
          (push r newrows)))
    (setq newrows (nreverse newrows)
          changed (nreverse changed))
    (when changed
      (validate-row-set ctbl newrows changed db params))
    (values newrows changed)))

(defun fk-apply-cascade-update-rows (ctbl cidxs updated-ht db params)
  "Return (values NEW-ROWS CHANGED-ROWS) with child key columns CIDXS updated
using UPDATED-HT (mapping old key -> list of new column values), generated
columns recomputed, and validated via VALIDATE-ROW-SET without mutating CTBL."
  (let ((idx-list (cond ((listp cidxs) cidxs)
                        ((vectorp cidxs) (coerce cidxs 'list))
                        (t (list cidxs))))
        (newrows nil)
        (changed nil))
    (dolist (r (asql-table-rows ctbl))
      (let* ((k (%fk-row-key r idx-list))
             (nvals (and k (gethash k updated-ht))))
        (if nvals
            (let ((nr (vec-copy r)))
              (mapc (lambda (ci nv) (setf (aref nr ci) nv)) idx-list nvals)
              (compute-generated-columns ctbl nr db params)
              (push nr changed)
              (push nr newrows))
            (push r newrows))))
    (setq newrows (nreverse newrows)
          changed (nreverse changed))
    (when changed
      (validate-row-set ctbl newrows changed db params))
    (values newrows changed)))

(defun fk-validate-restrict-or-no-action (db ctname ctbl cidxs ptable pcols
                                          fkspec &optional (event :delete))
  "Enforce RESTRICT (always immediate) or NO ACTION (deferrable at COMMIT)
for a referencing child violation."
  (if (fk-deferred-p db fkspec event)
      (progn
        (setf (asql-db-deferred-fk-pending db) t)
        :deferred)
      (let* ((cols (asql-table-columns ctbl))
             (idx-list (cond ((listp cidxs) cidxs)
                             ((vectorp cidxs) (coerce cidxs 'list))
                             (t (list cidxs))))
             (pcol-list (cond ((listp pcols) pcols)
                              ((and (vectorp pcols) (not (stringp pcols))) (coerce pcols 'list))
                              (t (list pcols))))
             (cnames (mapcar (lambda (ci) (colinfo-name (aref cols ci))) idx-list)))
        (error 'sql-runtime-error :code "23503"
               :message (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                ctname
                                (%fk-format-cols cnames)
                                ptable
                                (%fk-format-cols pcol-list))))))

(defun %fk-row-has-mixed-null-p (row col-idxs)
  "True when ROW has at least one SQL NULL and at least one non-NULL value across COL-IDXS."
  (let ((has-null nil)
        (has-non-null nil))
    (dolist (ci col-idxs)
      (if (sql-null-p (aref row ci))
          (setq has-null t)
          (setq has-non-null t)))
    (and has-null has-non-null)))

(defun validate-foreign-keys (tbl rows db &optional force-deferred self-mode self-rows skip-self-fk)
  "Enforce TBL's FOREIGN KEYs (single-column and composite) on ROWS when PRAGMA
foreign_keys is ON.  Under MATCH SIMPLE (the default), a NULL in any child key
column satisfies the constraint.  Under MATCH FULL, mixed NULL/non-NULL composite
keys fail with SQLSTATE 23503.  A DEFERRABLE INITIALLY DEFERRED foreign key is
skipped here (recording that a COMMIT-time check is due) unless FORCE-DEFERRED
is true, as it is for the COMMIT-time sweep run by VALIDATE-ALL-FOREIGN-KEYS.
When SELF-MODE is :APPEND or :REPLACE, self-referencing FKs validate parent
keys against SELF-ROWS (combined with existing buckets for :APPEND, or
replacing them for :REPLACE) so multi-row self-referencing INSERT/UPDATE
matches SQLite.  When SKIP-SELF-FK is true, self-referencing FKs are deferred
to the caller's post-cascade validation pass."
  (when (and db (asql-db-foreign-keys db))
    (let ((cols (asql-table-columns tbl))
          (tname (asql-table-name tbl)))
      (dolist (spec (table-fk-list tbl))
        (if (and (not force-deferred) (%fk-child-deferred-p db spec))
            (setf (asql-db-deferred-fk-pending db) t)
            (multiple-value-bind (ptable pcols)
                (fk-resolve-parent-cols db tbl spec)
              (let* ((cidxs (fk-spec-child-col-idxs spec))
                     (is-self-p (or (eq (%fk-find-parent-table db tbl (second spec)) tbl)
                                    (and (not (table-temp-p db tbl))
                                         (string= ptable tname)))))
                (when (postgres-dialect-p)
                  ;; Call via FUNCALL to avoid a forward-reference compile warning
                  ;; (engine-ddl-core.lisp defines %PG-FK-TYPES-COMPATIBLE-P later in load order),
                  ;; without silently skipping when missing.
                  (let* ((ptbl (%fk-find-parent-table db tbl (second spec)))
                         (pcnames (and ptbl (table-col-names ptbl)))
                         (pcol-vec (and ptbl (asql-table-columns ptbl))))
                    (when ptbl
                      (loop for cidx in cidxs
                            for pn in pcols
                            for pidx = (position pn pcnames :test #'string=)
                            when (and pidx
                                      (not (funcall '%pg-fk-types-compatible-p
                                                    (aref cols cidx)
                                                    (aref pcol-vec pidx))))
                            do (let ((child-names (mapcar (lambda (ci)
                                                            (colinfo-name (aref cols ci)))
                                                          cidxs)))
                                 (error 'sql-runtime-error :code "42804"
                                        :message (format nil "foreign key constraint \"~A_~{~A~^_~}_fkey\" cannot be implemented"
                                                         tname child-names)))))))
                (unless (and skip-self-fk is-self-p)
                  (let* ((self-p (and self-mode is-self-p))
                         (match-full-p (and (eq (fk-spec-match-type spec) :full)
                                            (not (null (cdr cidxs)))))
                         (buckets (unless (and self-p (eq self-mode :replace))
                                    (fk-parent-buckets db ptable pcols tbl)))
                         (extra-keys (when self-p
                                       (let* ((tcnames (table-col-names tbl))
                                              (pidxs (mapcar (lambda (pn)
                                                               (position pn tcnames :test #'string=))
                                                             pcols)))
                                         (when (every #'identity pidxs)
                                           (let ((ht (make-hash-table :test 'equal)))
                                             (dolist (sr self-rows ht)
                                               (let ((sk (%fk-row-key sr pidxs)))
                                                 (when sk
                                                   (setf (gethash sk ht) t))))))))))
                    (dolist (r rows)
                      (let ((k (%fk-row-key r cidxs)))
                        (cond
                          ((and match-full-p (null k) (%fk-row-has-mixed-null-p r cidxs))
                           (let ((child-names (mapcar (lambda (ci) (colinfo-name (aref cols ci)))
                                                      cidxs)))
                             (error 'sql-runtime-error :code "23503"
                                    :message (format nil "FOREIGN KEY constraint failed (MATCH FULL): ~A.~A references ~A(~A)"
                                                     tname
                                                     (%fk-format-cols child-names)
                                                     ptable
                                                     (%fk-format-cols pcols)))))
                          (k
                           (unless (or (and buckets (nth-value 1 (gethash k buckets)))
                                       (and extra-keys (nth-value 1 (gethash k extra-keys))))
                             (let ((child-names (mapcar (lambda (ci) (colinfo-name (aref cols ci)))
                                                        cidxs)))
                               (error 'sql-runtime-error :code "23503"
                                      :message (format nil "FOREIGN KEY constraint failed: ~A.~A references ~A(~A)"
                                                       tname
                                                       (%fk-format-cols child-names)
                                                       ptable
                                                       (%fk-format-cols pcols)))))))))))))))))
  t)

(defun validate-all-foreign-keys (db)
  "Re-check every non-empty table of DB (including TEMP tables) for the
COMMIT-time deferred check.  Deferred constraints are evaluated too
(FORCE-DEFERRED is true).  Signals SQLSTATE 23503 (or a foreign key mismatch) on
the first violation."
  (when (and db (asql-db-foreign-keys db))
    (flet ((check-ht (ht)
             (when ht
               (maphash (lambda (k v)
                          (declare (ignore k))
                          (let ((rows (asql-table-rows v)))
                            (when rows
                              (validate-foreign-keys v rows db t))))
                        ht))))
      (check-ht (asql-db-tables db))
      (check-ht (asql-db-temp-tables db))))
  t)

(defun db-deferred-fk-active-p (db)
  "True when DB declares a DEFERRABLE INITIALLY DEFERRED foreign key (including
on TEMP tables) or PRAGMA defer_foreign_keys is ON and foreign key enforcement
is enabled."
  (and db (asql-db-foreign-keys db)
       (or (asql-db-defer-fk-all db)
           (flet ((has-deferred-fk-p (ht)
                    (when ht
                      (maphash (lambda (k v)
                                 (declare (ignore k))
                                 (dolist (spec (table-fk-list v))
                                   (when (and (fifth spec) (sixth spec))
                                     (return-from has-deferred-fk-p t))))
                               ht))))
             (or (has-deferred-fk-p (asql-db-tables db))
                 (has-deferred-fk-p (asql-db-temp-tables db)))))))

(defvar *db-deferred-unique-lock*
  #+sbcl (sb-thread:make-mutex :name "asql-deferred-unique-lock")
  #-sbcl nil
  "Serializes access to *DB-DEFERRED-UNIQUE-PENDING*.")

(defvar *db-deferred-unique-pending*
  #+sbcl (make-hash-table :test 'eq :weakness :key)
  #-sbcl (make-hash-table :test 'eq)
  "Weak map ASQL-DB -> T recording pending deferred UNIQUE/PRIMARY KEY checks.")

(defmacro %with-deferred-unique-lock (&body body)
  #+sbcl `(sb-thread:with-mutex (*db-deferred-unique-lock*) ,@body)
  #-sbcl `(progn ,@body))

(defun %mark-unique-deferred-pending (db)
  (when db
    (%with-deferred-unique-lock
      (setf (gethash db *db-deferred-unique-pending*) t)))
  t)

(defun %unique-deferred-pending-p (db)
  (when db
    (%with-deferred-unique-lock
      (gethash db *db-deferred-unique-pending*))))

(defun unique-deferred-clear (db)
  "Clear DB's pending deferred UNIQUE/PRIMARY KEY obligation flag."
  (when db
    (%with-deferred-unique-lock
      (remhash db *db-deferred-unique-pending*)))
  t)

(defun %unique-deferred-p (db tbl col-idxs)
  "True when UNIQUE/PRIMARY KEY constraint COL-IDXS on TBL must be deferred to
COMMIT in PostgreSQL dialect mode.  Consults PG-UNIQUE-CONSTRAINT-DEFERRABLE-INFO
via FBOUNDP/FUNCALL so constraints.lisp loads cleanly before engine-ddl-core.lisp."
  (when (and db tbl
             (postgres-dialect-p)
             (asql-db-tx-active db)
             (fboundp 'pg-unique-constraint-deferrable-info))
    (let ((info (funcall 'pg-unique-constraint-deferrable-info db tbl col-idxs)))
      (when (and info (getf info :deferrable))
        (let* ((cname (getf info :name))
               (init-deferred-p (and (getf info :initially-deferred) t))
               (ckey (and cname
                          (fboundp '%table-constraint-key)
                          (cons (funcall '%table-constraint-key db tbl) cname)))
               (mode (and (fboundp '%deferred-constraint-mode)
                          (funcall '%deferred-constraint-mode db ckey))))
          (case mode
            (:deferred t)
            (:immediate nil)
            (otherwise init-deferred-p)))))))

(defun %unique-cols-nnd-p (db tbl col-idxs nnd-entries)
  "True when COL-IDXS on TBL matches an active UNIQUE NULLS NOT DISTINCT
constraint in NND-ENTRIES."
  (declare (ignore db))
  (when (and nnd-entries (postgres-dialect-p))
    (let* ((cols (asql-table-columns tbl))
           (req-names (mapcar (lambda (ci) (colinfo-name (aref cols ci))) col-idxs)))
      (some (lambda (uc) (%same-col-set-p req-names uc)) nnd-entries))))

(defun %unique-row-key-nnd (row cs colls)
  "Collation-aware key list for ROW over CS treating SQL NULL as equal
(:SQL-NULL), matching %NND-ROW-KEY in engine-ddl-core.lisp."
  (mapcar (lambda (ci coll)
            (let ((v (aref row ci)))
              (if (sql-null-p v)
                  :sql-null
                  (sql-collate-key v coll))))
          cs colls))

(defun %validate-table-uniques (db tbl)
  "Re-check every PRIMARY KEY / UNIQUE constraint on TBL against its current rows.
Respects UNIQUE NULLS NOT DISTINCT via %UNIQUE-NND-ENTRIES when loaded.
Signals SQLSTATE 23505 on the first duplicate found."
  (let ((rows (asql-table-rows tbl)))
    (when (and rows (cdr rows))
      (let* ((cols (asql-table-columns tbl))
             (nnd-entries (and db
                               (postgres-dialect-p)
                               (fboundp '%unique-nnd-entries)
                               (funcall '%unique-nnd-entries db tbl))))
        (dolist (cs (unique-constraint-columns tbl))
          (let ((seen (make-hash-table :test 'equal :size (max 16 (length rows))))
                (colls (mapcar (lambda (ci) (colinfo-collation (aref cols ci))) cs))
                (nnd-p (%unique-cols-nnd-p db tbl cs nnd-entries)))
            (dolist (r rows)
              (if nnd-p
                  (let ((k (%unique-row-key-nnd r cs colls)))
                    (when (nth-value 1 (gethash k seen))
                      (error 'sql-runtime-error :code "23505"
                             :message (unique-violation-message tbl cs)))
                    (setf (gethash k seen) t))
                  (let ((nulls nil))
                    (dolist (ci cs)
                      (when (sql-null-p (aref r ci)) (setq nulls t)))
                    (unless nulls
                      (let ((k (unique-key-values r cs colls)))
                        (when (nth-value 1 (gethash k seen))
                          (error 'sql-runtime-error :code "23505"
                                 :message (unique-violation-message tbl cs)))
                        (setf (gethash k seen) t))))))))))))

(defun unique-deferred-commit (db)
  "Discharge DB's deferred UNIQUE/PRIMARY KEY obligations by re-checking every
permanent and TEMP table in DB.  Raises SQLSTATE 23505 on any remaining duplicate
and clears the pending flag only when all tables pass."
  (when (%unique-deferred-pending-p db)
    (flet ((check-ht (ht)
             (when ht
               (maphash (lambda (k tbl)
                          (declare (ignore k))
                          (%validate-table-uniques db tbl))
                        ht))))
      (check-ht (asql-db-tables db))
      (check-ht (asql-db-temp-tables db)))
    (unique-deferred-clear db))
  t)

(defun fk-deferred-commit (db)
  "Discharge DB's deferred FOREIGN KEY and UNIQUE/PRIMARY KEY obligations.
Called at COMMIT, SET CONSTRAINTS ALL IMMEDIATE, and at the implicit commit of
an autocommit statement."
  (when (asql-db-deferred-fk-pending db)
    (validate-all-foreign-keys db)
    (setf (asql-db-deferred-fk-pending db) nil))
  (unique-deferred-commit db)
  t)

(defparameter *strict-types* '("INT" "INTEGER" "REAL" "TEXT" "BLOB" "ANY")
  "The only column datatypes a STRICT table may declare.")

(defparameter *pg-strict-types*
  '("INT" "INTEGER" "INT2" "INT4" "INT8" "BIGINT" "SMALLINT"
    "SERIAL" "BIGSERIAL" "SMALLSERIAL"
    "BOOLEAN" "BOOL"
    "NUMERIC" "DECIMAL" "REAL" "FLOAT" "FLOAT4" "FLOAT8" "DOUBLE PRECISION"
    "TEXT" "VARCHAR" "CHARACTER VARYING" "CHAR" "CHARACTER"
    "BLOB" "BYTEA"
    "DATE" "TIME" "TIMESTAMP" "TIMESTAMPTZ"
    "TIMESTAMP WITH TIME ZONE" "TIMESTAMP WITHOUT TIME ZONE"
    "UUID" "JSON" "JSONB"
    "ANY")
  "Column datatypes accepted in PostgreSQL dialect mode (in addition to SQLite STRICT types).")

(defun %pg-base-type-name (tp)
  "Normalized uppercase base type name for TP, stripping trailing (length/precision)."
  (if (not (stringp tp))
      ""
      (let* ((trimmed (pg-trim-ws tp))
             (paren (position #\( trimmed))
             (base (if paren (pg-trim-ws (subseq trimmed 0 paren)) trimmed)))
        (string-upcase base))))

(defun pg-allowed-type-p (raw)
  "T when RAW is a recognized column datatype under ASQL_DIALECT=pg."
  (let ((base (%pg-base-type-name raw)))
    (and (> (length base) 0)
         (not (null (member base *pg-strict-types* :test #'string=))))))

(defun %pg-int-type-label (base)
  (cond ((member base '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=) "smallint")
        ((member base '("INT" "INTEGER" "INT4" "SERIAL") :test #'string=) "integer")
        (t "bigint")))

(defun %pg-float-nan-p (v)
  #+sbcl (sb-ext:float-nan-p v)
  #-sbcl (or (and (fboundp 'rtree-nan-p) (rtree-nan-p v))
             (handler-case (not (= v v)) (arithmetic-error () t))))

(defun %pg-check-int-range (base val)
  "Verify integer VAL fits in PostgreSQL integer column type BASE.
Signals SQLSTATE 22003 on overflow; returns VAL otherwise."
  (cond
    ((member base '("INT2" "SMALLINT" "SMALLSERIAL") :test #'string=)
     (when (or (< val -32768) (> val 32767))
       (error 'sql-runtime-error :code "22003"
              :message "smallint out of range"))
     val)
    ((member base '("INT" "INTEGER" "INT4" "SERIAL") :test #'string=)
     (when (or (< val -2147483648) (> val 2147483647))
       (error 'sql-runtime-error :code "22003"
              :message "integer out of range"))
     val)
    ((member base '("INT8" "BIGINT" "BIGSERIAL") :test #'string=)
     (when (or (< val -9223372036854775808) (> val 9223372036854775807))
       (error 'sql-runtime-error :code "22003"
              :message "bigint out of range"))
     val)
    (t (sql-clamp-int64 val))))

(defun pg-check-column-value (tname c v)
  "Enforce PostgreSQL strict column typing for column C of table TNAME on value V.
Bypasses SQLite manifest affinity coercion and raises SQLSTATE 22P02 on incompatible values
and SQLSTATE 22003 on out-of-range integer values."
  (when (sql-null-p v)
    (return-from pg-check-column-value v))
  (let ((base (%pg-base-type-name (colinfo-type c))))
    (when (zerop (length base))
      (return-from pg-check-column-value v))
    (cond
      ((member base '("INT" "INTEGER" "INT2" "INT4" "INT8"
                      "BIGINT" "SMALLINT" "SERIAL" "BIGSERIAL" "SMALLSERIAL")
               :test #'string=)
       (cond ((integerp v) (%pg-check-int-range base v))
             ((floatp v)
              (cond
                ((or (%pg-float-nan-p v)
                     (< v -9223372036854775808d0)
                     (>= v 9223372036854775808d0))
                 (error 'sql-runtime-error :code "22003"
                        :message (format nil "~A out of range" (%pg-int-type-label base))))
                ((or (>= (abs v) 4503599627370496d0)
                     (= v (float (truncate v) 1.0d0)))
                 (%pg-check-int-range base (truncate v)))
                (t
                 ;; Check bounds on the rounded value (PG uses round-half-to-even)
                 ;; so out-of-range fractional floats report 22003; keep 22P02
                 ;; for in-range fractional floats per test_pg_ddl.py.
                 (%pg-check-int-range base (round v))
                 (error 'sql-runtime-error :code "22P02"
                        :message (format nil "invalid input syntax for type ~A in column ~A.~A: \"~A\""
                                         base tname (colinfo-name c) v)))))
             ((stringp v)
              (%pg-check-int-range base (pg-parse-integer v (%pg-int-type-label base))))
             (t (error 'sql-runtime-error :code "22P02"
                       :message (format nil "invalid input syntax for type ~A in column ~A.~A: \"~A\""
                                        base tname (colinfo-name c) v)))))
      ((member base '("REAL" "FLOAT" "FLOAT4" "FLOAT8"
                      "DOUBLE PRECISION" "NUMERIC" "DECIMAL")
               :test #'string=)
       (cond ((floatp v) v)
             ((integerp v) (float v 1.0d0))
             ((stringp v) (pg-parse-float v))
             (t (error 'sql-runtime-error :code "22P02"
                       :message (format nil "invalid input syntax for type ~A in column ~A.~A: \"~A\""
                                        base tname (colinfo-name c) v)))))
      ((member base '("BOOLEAN" "BOOL") :test #'string=)
       (cond ((integerp v)
              (if (or (= v 0) (= v 1))
                  v
                  (error 'sql-runtime-error :code "22P02"
                         :message (format nil "invalid input syntax for type boolean in column ~A.~A: \"~A\""
                                          tname (colinfo-name c) v))))
             ((stringp v) (pg-parse-boolean v))
             (t (error 'sql-runtime-error :code "22P02"
                       :message (format nil "invalid input syntax for type boolean in column ~A.~A: \"~A\""
                                        tname (colinfo-name c) v)))))
      ((member base '("BLOB" "BYTEA") :test #'string=)
       (cond ((sql-blob-p v) v)
             ((stringp v) (string-to-utf8 v))
             (t (error 'sql-runtime-error :code "22P02"
                       :message (format nil "invalid input syntax for type ~A in column ~A.~A: \"~A\""
                                        base tname (colinfo-name c) v)))))
      (t v))))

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
  (when (postgres-dialect-p)
    (let ((tp (colinfo-type c)))
      (unless (pg-allowed-type-p tp)
        (error 'sql-runtime-error :code "42000"
               :message (format nil "unknown datatype for ~A.~A: ~A"
                                tname (colinfo-name c) (or tp ""))))
      (return-from strict-check-value (pg-check-column-value tname c v))))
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

(defvar *gencol-order-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping a table's column vector (EQ identity) to its cached
topological generated-column evaluation order list (or NIL when the table has
no generated columns).  ALTER TABLE installs a fresh column vector, so entries
invalidate automatically.")

(defun clear-generated-column-order-cache ()
  "Clear the cached generated-column topological evaluation order table."
  (clrhash *gencol-order-cache*)
  t)

(defun %generated-column-order (tname cols)
  "Return generated column indices of COLS in topological dependency order
(dependencies before dependents).  Caches results keyed by COLS (EQ identity)
when COLS is a vector.  Signals SQLSTATE 42000 on self-references or circular
dependencies."
  (when (vectorp cols)
    (multiple-value-bind (cached hit)
        (gethash cols *gencol-order-cache*)
      (when hit
        (return-from %generated-column-order cached))))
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
    (let ((order (nreverse post)))
      (when (vectorp cols)
        (when (>= (hash-table-count *gencol-order-cache*) 4096)
          (clrhash *gencol-order-cache*))
        (setf (gethash cols *gencol-order-cache*) order))
      order)))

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
  "Fill in every generated column of ROW in topological dependency order,
using the cached schema-keyed order to avoid re-running DFS per row."
  (let* ((cols (asql-table-columns tbl))
         (tname (asql-table-name tbl))
         (order (%generated-column-order tname cols)))
    (when order
      (let ((groups (list (cons tname (table-col-name-vec tbl)))))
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
  "Return ((COLS COLLS UC-NODE) ...) for TBL's PK/UNIQUE constraints, built lazily
once and kept in sync across O(1) EXEC-INSERT appends and CoW detached views."
  (let* ((rows (asql-table-rows tbl))
         (cols (asql-table-columns tbl))
         (uc (asql-table-unique-cache tbl)))
    (if (and uc (eq (car uc) rows))
        (cdr uc)
        (let ((entries nil))
          (dolist (cs (unique-constraint-columns tbl))
            (let ((colls (mapcar (lambda (ci) (colinfo-collation (aref cols ci))) cs))
                  (ht (make-hash-table :test 'equal :size (max 16 (length rows)))))
              (dolist (r rows)
                (let ((nulls nil))
                  (dolist (ci cs)
                    (when (sql-null-p (aref r ci)) (setq nulls t)))
                  (unless nulls
                    (setf (gethash (unique-key-values r cs colls) ht) t))))
              (push (list cs colls (make-uc-node :ht ht
                                                 :parent nil
                                                 :size (hash-table-count ht)
                                                 :depth 0
                                                 :shared-p nil))
                    entries)))
          (setq entries (nreverse entries))
          (setf (asql-table-unique-cache tbl) (cons rows entries))
          entries))))

(defun %cached-table-affs (cols)
  (svref (%cached-table-col-meta cols) 0))

(defvar *index-flags-gen* 0
  "Monotonic generation counter incremented whenever any index hash may have
changed (CREATE/DROP INDEX, DROP TABLE, ALTER TABLE, REINDEX, ATTACH/DETACH,
ROLLBACK).  Guarantees zero stale entries in *INDEX-FLAGS-CACHE*.")

(defvar *index-flags-cache* (make-hash-table :test 'eq)
  "Bounded cache mapping an index hash table IH (EQ identity) to
#(GEN COUNT TABLE-BITS-HT), where TABLE-BITS-HT maps table name to a bitmask:
bit 0 = has-unique-index, bit 1 = has-expression-index.")

(defun %invalidate-index-flags-cache ()
  (incf *index-flags-gen*)
  (when (>= (hash-table-count *index-flags-cache*) 256)
    (clrhash *index-flags-cache*))
  (values))

(defun %table-has-unique-or-expr-index-p (db tbl)
  "Cached zero-list-allocation check returning (values HAS-UNIQ-IX HAS-EXPR-IX) for TBL."
  (let* ((tname (asql-table-name tbl))
         (tt (asql-db-temp-tables db))
         (temp (and tt (> (hash-table-count tt) 0)
                    (eq tbl (gethash tname tt))))
         (att (unless temp (asql-db-attached db)))
         (ih (cond (temp (asql-db-temp-indexes db))
                   ((and att (> (hash-table-count att) 0))
                    (db-index-hash-for-table db tname))
                   (t (asql-db-indexes db))))
         (icount (if ih (hash-table-count ih) 0)))
    (when (= icount 0)
      (return-from %table-has-unique-or-expr-index-p (values nil nil)))
    (let ((entry (gethash ih *index-flags-cache*))
          (gen *index-flags-gen*))
      (when (and entry
                 (= (svref entry 0) gen)
                 (= (svref entry 1) icount))
        (let ((bits (gethash tname (svref entry 2))))
          (when bits
            (return-from %table-has-unique-or-expr-index-p
              (values (logtest bits 1) (logtest bits 2))))))
      (let ((has-uniq-ix nil)
            (has-expr-ix nil))
        (maphash (lambda (k ix)
                   (declare (ignore k))
                   (when (and (asql-index-unique ix)
                              (string= (asql-index-table ix) tname))
                     (if (asql-index-key-exprs ix)
                         (setq has-expr-ix t)
                         (setq has-uniq-ix t))))
                 ih)
        (let ((inner (if (and entry
                              (= (svref entry 0) gen)
                              (= (svref entry 1) icount))
                         (svref entry 2)
                         (let ((new-inner (make-hash-table :test 'equal)))
                           (when (>= (hash-table-count *index-flags-cache*) 256)
                             (clrhash *index-flags-cache*))
                           (setf (gethash ih *index-flags-cache*)
                                 (vector gen icount new-inner))
                           new-inner))))
          (when (< (hash-table-count inner) 1024)
            (setf (gethash tname inner)
                  (logior (if has-uniq-ix 1 0) (if has-expr-ix 2 0)))))
        (values has-uniq-ix has-expr-ix)))))

(defun insert-append-rows-fast (tbl new-rows db params)
  "Validate NEW-ROWS against TBL in O(|NEW-ROWS|) amortized time using the
cached uniqueness hash tables, then append in O(1) via ROWS-TAIL only after
every check succeeds.  Leaves TBL untouched on any error."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (tname (asql-table-name tbl))
         (single-row-p (null (cdr new-rows))))
    ;; 1. STRICT / PG strict typing / column affinity / NOT NULL on new rows
    (cond
      ((asql-table-strict tbl)
       (dolist (r new-rows)
         (dotimes (i ncols)
           (let ((c (aref cols i)))
             (setf (aref r i) (strict-check-value tname c (aref r i)))
             (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
               (error 'sql-runtime-error :code "23502"
                      :message (format nil "NOT NULL constraint failed: ~A.~A"
                                       tname (colinfo-name c))))))))
      ((postgres-dialect-p)
       (let ((any-nn (svref (%cached-table-col-meta cols) 1)))
         (dolist (r new-rows)
           (dotimes (i ncols)
             (let* ((c (aref cols i))
                    (ov (aref r i))
                    (nv (pg-check-column-value tname c ov)))
               (unless (eq nv ov)
                 (setf (aref r i) nv))
               (when (and any-nn (colinfo-not-null c) (sql-null-p nv))
                 (error 'sql-runtime-error :code "23502"
                        :message (format nil "NOT NULL constraint failed: ~A.~A"
                                         tname (colinfo-name c)))))))))
      (t
       (let* ((meta (%cached-table-col-meta cols))
              (affs (svref meta 0))
              (any-nn (svref meta 1)))
         (dolist (r new-rows)
           (dotimes (i ncols)
             (let ((aff (aref affs i))
                   (ov (aref r i)))
               (unless (or (eq aff :blob)
                           (and (integerp ov) (or (eq aff :integer) (eq aff :numeric)))
                           (and (stringp ov) (eq aff :text))
                           (and (floatp ov) (eq aff :real)))
                 (let ((nv (sql-apply-affinity ov aff)))
                   (unless (eq nv ov)
                     (setf (aref r i) nv)
                     (setq ov nv))))
               (when (and any-nn (colinfo-not-null (aref cols i)) (sql-null-p ov))
                 (error 'sql-runtime-error :code "23502"
                        :message (format nil "NOT NULL constraint failed: ~A.~A"
                                         tname (colinfo-name (aref cols i)))))))))))
    ;; 2. PK / UNIQUE check against cached CoW UC-NODEs (no mutation yet)
    (let ((entries (ensure-table-unique-cache tbl))
          (pending-keys nil)
          (single-ent nil)
          (single-key nil)
          (single-has-key nil)
          (pg-tx-p (and db (postgres-dialect-p) (asql-db-tx-active db)))
          (any-deferred-unique nil))
      (if (and single-row-p entries (null (cdr entries)) (null (cdr (first (car entries))))
               (not pg-tx-p))
          ;; Fast path: single row, single unique constraint, single column.
          (let* ((r (car new-rows))
                 (ent (car entries))
                 (cs (first ent))
                 (ci (car cs))
                 (node (third ent))
                 (v (aref r ci)))
            (unless (sql-null-p v)
              (let ((k (if (integerp v) v (sql-collate-key v (car (second ent))))))
                (when (uc-node-has-key-p node k)
                  (error 'sql-runtime-error :code "23505"
                         :message (unique-violation-message tbl cs)))
                (setq single-ent ent single-key k single-has-key t))))
          (dolist (ent entries)
            (let* ((cs (first ent))
                   (colls (second ent))
                   (node (third ent))
                   (deferred-p (and pg-tx-p (%unique-deferred-p db tbl cs)))
                   (batch-seen (when (not single-row-p) (make-hash-table :test 'equal)))
                   (ekeys nil))
              (dolist (r new-rows)
                (let ((nulls nil))
                  (dolist (ci cs)
                    (when (sql-null-p (aref r ci)) (setq nulls t)))
                  (unless nulls
                    (let ((k (unique-key-values r cs colls)))
                      (when (or (uc-node-has-key-p node k)
                                (and batch-seen (nth-value 1 (gethash k batch-seen))))
                        (if deferred-p
                            (setq any-deferred-unique t)
                            (error 'sql-runtime-error :code "23505"
                                   :message (unique-violation-message tbl cs))))
                      (when batch-seen (setf (gethash k batch-seen) t))
                      (push k ekeys)))))
              (when ekeys
                (push (cons ent ekeys) pending-keys)))))
      ;; 3. Unique/expression indexes (skip with zero list allocation when none apply)
      (multiple-value-bind (has-uniq-ix has-expr-ix)
          (%table-has-unique-or-expr-index-p db tbl)
        (when (or has-uniq-ix has-expr-ix)
          (let ((all (append (asql-table-rows tbl) new-rows)))
            (when has-uniq-ix (validate-unique-indexes tbl all db params))
            (when has-expr-ix (check-expression-indexes tbl all db params)))))
      ;; 4. CHECK & FOREIGN KEY on new rows only
      (when (%table-has-checks-p tbl)
        (validate-checks tbl new-rows db params))
      (when (and db (asql-db-foreign-keys db))
        (validate-foreign-keys tbl new-rows db nil :append new-rows))
      ;; 5. Commit in-memory mutations atomically in O(1) amortized (CoW-safe)
      (when any-deferred-unique
        (%mark-unique-deferred-pending db))
      (if single-has-key
          (let ((m (uc-node-ensure-mutable (third single-ent) 1)))
            (uc-node-add-key m single-key)
            (setf (third single-ent) m))
          (dolist (pe pending-keys)
            (let* ((ent (car pe))
                   (ekeys (cdr pe))
                   (m (uc-node-ensure-mutable (third ent) (length ekeys))))
              (dolist (k ekeys) (uc-node-add-key m k))
              (setf (third ent) m))))
      (let ((old (asql-table-rows tbl))
            (new-last (if single-row-p new-rows (last new-rows))))
        (if old
            (let ((rt (asql-table-rows-tail tbl)))
              (if (and rt (eq (car rt) old))
                  (setf (cdr (cdr rt)) new-rows
                        (cdr rt) new-last)
                  (let ((tail (last old)))
                    (setf (cdr tail) new-rows
                          (asql-table-rows-tail tbl) (cons old new-last)))))
            (setf (asql-table-rows tbl) new-rows
                  (asql-table-rows-tail tbl) (cons new-rows new-last)
                  (asql-table-unique-cache tbl) (cons new-rows entries)))
        (when (asql-table-col-hash tbl)
          (setf (asql-table-col-hash tbl) nil))))))

(defun validate-row-set (tbl all-rows check-rows db params &optional skip-self-fk)
  "Validate constraints for a statement whose post-statement rows are ALL-ROWS.
NOT NULL / CHECK / FOREIGN KEY are evaluated only on CHECK-ROWS (the rows the
statement actually wrote), so loading N rows stays linear instead of re-checking
every stored row per statement; PRIMARY KEY / UNIQUE uniqueness still has to
compare against EVERY row of ALL-ROWS."
  (let* ((cols (asql-table-columns tbl))
         (ncols (length cols))
         (strict-p (asql-table-strict tbl))
         (pg-p (postgres-dialect-p))
         (pg-tx-p (and db pg-p (asql-db-tx-active db)))
         (any-deferred-unique nil)
         (affs (unless (or strict-p pg-p)
                 (let ((v (make-array ncols)))
                   (dotimes (i ncols v)
                     (setf (aref v i) (sql-type-affinity (colinfo-type (aref cols i)))))))))
    (dolist (r check-rows)
      (dotimes (i ncols)
        (let ((c (aref cols i)))
          (cond
            (strict-p
             (setf (aref r i) (strict-check-value (asql-table-name tbl) c (aref r i))))
            (pg-p
             (let* ((ov (aref r i))
                    (nv (pg-check-column-value (asql-table-name tbl) c ov)))
               (unless (eq nv ov) (setf (aref r i) nv))))
            (t
             (let ((aff (aref affs i)))
               (unless (eq aff :blob)
                 (let* ((ov (aref r i))
                        (nv (sql-apply-affinity ov aff)))
                   (unless (eq nv ov) (setf (aref r i) nv)))))))
          (when (and (colinfo-not-null c) (sql-null-p (aref r i)))
            (error 'sql-runtime-error :code "23502"
                   :message (format nil "NOT NULL constraint failed: ~A.~A"
                                    (asql-table-name tbl) (colinfo-name c)))))))
    (let ((nnd-entries (and pg-p db
                            (fboundp '%unique-nnd-entries)
                            (funcall '%unique-nnd-entries db tbl))))
      (dolist (cs (unique-constraint-columns tbl))
        (let ((seen (make-hash-table :test 'equal))
              (colls (mapcar (lambda (ci) (colinfo-collation (aref cols ci))) cs))
              (deferred-p (and pg-tx-p (%unique-deferred-p db tbl cs)))
              (nnd-p (%unique-cols-nnd-p db tbl cs nnd-entries)))
          (dolist (r all-rows)
            (if nnd-p
                (let ((k (%unique-row-key-nnd r cs colls)))
                  (if (nth-value 1 (gethash k seen))
                      (if deferred-p
                          (setq any-deferred-unique t)
                          (error 'sql-runtime-error :code "23505"
                                 :message (unique-violation-message tbl cs)))
                      (setf (gethash k seen) t)))
                (let ((nulls nil))
                  (dolist (ci cs)
                    (when (sql-null-p (aref r ci)) (setq nulls t)))
                  (unless nulls
                    (let ((k (unique-key-values r cs colls)))
                      (if (nth-value 1 (gethash k seen))
                          (if deferred-p
                              (setq any-deferred-unique t)
                              (error 'sql-runtime-error :code "23505"
                                     :message (unique-violation-message tbl cs)))
                          (setf (gethash k seen) t))))))))))
    (validate-unique-indexes tbl all-rows db params)
    (check-expression-indexes tbl all-rows db params)
    (validate-checks tbl check-rows db params)
    (validate-foreign-keys tbl check-rows db nil :replace all-rows skip-self-fk)
    (when any-deferred-unique
      (%mark-unique-deferred-pending db)))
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

