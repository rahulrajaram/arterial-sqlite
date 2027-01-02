(in-package #:asql.exec)

;;;; ===========================================================================
;;;; P1-TRIGGERS: CREATE/DROP TRIGGER, NEW/OLD bindings, RAISE(), per-row firing
;;;; on INSERT/UPDATE/DELETE, recursion guard, statement atomicity.
;;;; ===========================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(has-instead-of-triggers-p exec-instead-of-triggers) '#:asql.exec))

(defstruct asql-trigger
  name table timing event of-columns when body-stmts body-text (temp nil) (seq 0))

(defvar *trigger-depth* 0 "Current nested trigger depth.")
(defparameter *max-trigger-depth* 64 "Maximum nested trigger depth (slice value).")
(defvar *trigger-source-table* nil
  "Table on which the innermost executing trigger was defined; used to suppress
re-firing for changes to that table when recursive_triggers is off.")
(defvar *trigger-bindings* nil
  "Alist of (ALIAS . (COLUMN-NAMES . VALUES)) for NEW / OLD inside a trigger.")
(defvar *validated-trigger-key* nil
  "List (TABLE-KEY EVENT VALIDATED-SET-COLS) already validated for active
triggers in the current frame; VALIDATED-SET-COLS is T when all columns were
validated (non-UPDATE events or UPDATE with unspecified columns).")

(defun %validated-trigger-key-covers-p (key table event set-cols)
  "T when KEY already covers validation of active triggers on TABLE for EVENT
(and SET-COLS, when EVENT is :UPDATE)."
  (and key
       (string= (first key) table)
       (eq (second key) event)
       (or (not (eq event :update))
           (let ((vcols (third key)))
             (or (eq vcols t)
                 (and set-cols vcols
                      (every (lambda (c) (member c vcols :test #'string=))
                             set-cols)))))))

(define-condition trigger-ignore (error) ())

(define-condition sql-trigger-raise (sql-runtime-error)
  ((action :initarg :action :reader sql-trigger-raise-action)))

;;;; ---------------------------------------------------------------------------
;;;; Catalog storage helpers
;;;; ---------------------------------------------------------------------------

(defun db-main-triggers (db)
  "The (writable) main-catalog trigger hash of DB."
  (let ((shared (asql-db-shared db)))
    (if (and shared (not (db-isolated-p db)))
        (or (asql-db-triggers shared)
            (setf (asql-db-triggers shared) (make-hash-table :test 'equal)))
        (or (asql-db-triggers db)
            (setf (asql-db-triggers db) (make-hash-table :test 'equal))))))

(defun %main-trigger-hash (db)
  "The main-catalog trigger hash of DB without allocating one, or NIL."
  (let ((shared (asql-db-shared db)))
    (if (and shared (not (db-isolated-p db)))
        (asql-db-triggers shared)
        (asql-db-triggers db))))

(defun db-temp-triggers (db)
  (or (asql-db-temp-triggers db)
      (setf (asql-db-temp-triggers db) (make-hash-table :test 'equal))))

;;;; ---------------------------------------------------------------------------
;;;; Matching / ordering
;;;; ---------------------------------------------------------------------------

(defun trigger-of-matches-p (tr event set-cols)
  (let ((of (asql-trigger-of-columns tr)))
    (cond ((null of) t)
          ((not (eq event :update)) t)
          ((null set-cols) t)
          (t (not (null (some (lambda (c) (member c set-cols :test #'string=))
                              of)))))))

(defun collect-triggers (db table event &optional timing set-cols)
  "Triggers on TABLE for EVENT (and TIMING, when non-NIL) in SQLite firing order:
the most recently created trigger first."
  (let ((out nil)
        (mh (%main-trigger-hash db))
        (th (asql-db-temp-triggers db)))
    (flet ((scan (ht)
             (when ht
               (maphash
                (lambda (k v)
                  (declare (ignore k))
                  (when (and (string= (asql-trigger-table v) table)
                             (eq (asql-trigger-event v) event)
                             (or (null timing) (eq (asql-trigger-timing v) timing))
                             (trigger-of-matches-p v event set-cols))
                    (push v out)))
                ht))))
      (scan mh)
      (scan th))
    (when out (sort out #'> :key #'asql-trigger-seq))))

(defun triggers-present-p (db table event &optional set-cols)
  (not (null (collect-triggers db table event nil set-cols))))

(defun trigger-fire-enabled-p (db table event &optional set-cols)
  "T when triggers on TABLE for EVENT should fire right now.  With
recursive_triggers off, a trigger body's change to its own table does not fire
triggers again."
  (and (not (and (null (asql-db-recursive-triggers db))
                 (equal table *trigger-source-table*)))
       (triggers-present-p db table event set-cols)))

;;;; ---------------------------------------------------------------------------
;;;; NEW / OLD column resolution (called from operators.lisp RESOLVE-COLUMN)
;;;; ---------------------------------------------------------------------------

(defun trigger-resolve-column (table name)
  "Resolve TABLE.NAME against the active NEW/OLD trigger bindings.
Returns (VALUES-VECTOR . INDEX), NIL when TABLE is not a trigger pseudo-table."
  (when (and table *trigger-bindings*)
    (let ((p (assoc table *trigger-bindings* :test #'string-equal)))
      (when p
        (let* ((names (cadr p))
               (vals (cddr p))
               (i (position name names :test #'string-equal)))
          (if i
              (cons vals i)
              (error 'sql-runtime-error :code "42703"
                     :message (format nil "no such column: ~A.~A" table name))))))))

;;;; ---------------------------------------------------------------------------
;;;; RAISE() evaluation (called from operators.lisp EVAL-EXPR)
;;;; ---------------------------------------------------------------------------

(defun eval-raise-expr (e ec)
  (let* ((kind (raise-expr-kind e))
         (mexpr (raise-expr-message-expr e))
         (msg (if mexpr
                  (let ((v (eval-expr mexpr ec)))
                    (if (sql-null-p v) "RAISE" (sql-to-text v)))
                  "RAISE")))
    (case kind
      (:ignore (error 'trigger-ignore))
      (t (error 'sql-trigger-raise :action kind :code "23000" :message msg)))))

;;;; ---------------------------------------------------------------------------
;;;; Firing
;;;; ---------------------------------------------------------------------------

(defun %split-schema-name (name)
  "Return (values SCHEMA BARE-NAME) where SCHEMA is lowercased or NIL."
  (let ((dot (and (stringp name) (position #\. name))))
    (if dot
        (values (string-downcase (subseq name 0 dot)) (subseq name (1+ dot)))
        (values nil name))))

(defun %trigger-target-view-key (vw)
  "Canonical trigger target key for view VW: \"temp.<name>\" for TEMP views,
bare \"<name>\" for main views, so main.v and temp.v triggers never collide."
  (if (asql-view-temp vw)
      (concatenate 'string "temp." (asql-view-name vw))
      (asql-view-name vw)))

(defun %trigger-lookup-view (db name)
  "Look up a view by NAME, honoring an optional main./temp. schema prefix."
  (multiple-value-bind (schema bare) (%split-schema-name name)
    (db-lookup-view db schema bare)))

(defun %trigger-view-key (db view-name)
  "Canonical stored trigger target key for VIEW-NAME."
  (let ((vw (%trigger-lookup-view db view-name)))
    (if vw (%trigger-target-view-key vw) view-name)))

(defun %trigger-resolve-target (db name)
  "Resolve trigger target NAME to (values KIND OBJ) where KIND is :table,
:view, or NIL.  Explicit temp.<name> checks TEMP views before main tables, and
unqualified names honor SQLite resolution order: temp table, temp view, main
table, main view."
  (multiple-value-bind (schema bare) (%split-schema-name name)
    (cond
      ((and schema (string= schema "temp"))
       (let ((tvw (db-lookup-view db "temp" bare)))
         (if tvw
             (values :view tvw)
             (let ((ttbl (and (asql-db-temp-tables db)
                              (gethash bare (asql-db-temp-tables db)))))
               (if ttbl (values :table ttbl) (values nil nil))))))
      ((null schema)
       (let ((ttbl (and (asql-db-temp-tables db)
                        (gethash bare (asql-db-temp-tables db)))))
         (if ttbl
             (values :table ttbl)
             (let ((tvw (db-lookup-view db "temp" bare)))
               (if tvw
                   (values :view tvw)
                   (let ((mtbl (find-table-for-query db bare)))
                     (if mtbl
                         (values :table mtbl)
                         (let ((mvw (db-lookup-view db "main" bare)))
                           (if mvw (values :view mvw) (values nil nil))))))))))
      (t
       (let ((tbl (find-table-for-query db name)))
         (if tbl
             (values :table tbl)
             (let ((vw (db-lookup-view db schema bare)))
               (if vw (values :view vw) (values nil nil)))))))))

(defun %trigger-target-cnames (db name)
  "Column-name vector for trigger target NAME (table or view), or NIL."
  (multiple-value-bind (kind obj) (%trigger-resolve-target db name)
    (case kind
      (:table (table-col-name-vec obj))
      (:view (let ((cols (prepare-view-cols db obj)))
               (when cols (list-to-vec cols))))
      (t nil))))

(defun has-instead-of-triggers-p (db view-name event)
  "Return T iff any :INSTEAD-OF trigger matches (VIEW-NAME, EVENT)."
  (not (null (collect-triggers db (%trigger-view-key db view-name) event :instead-of))))

(defun fire-one-trigger (db tr old-row new-row params &optional cnames-override)
  (let* ((table (asql-trigger-table tr))
         (cnames (or cnames-override (%trigger-target-cnames db table))))
    (when cnames
      (let ((*trigger-bindings*
              (append (when old-row (list (cons "old" (cons cnames old-row))))
                      (when new-row (list (cons "new" (cons cnames new-row))))))
            (when-expr (asql-trigger-when tr)))
        (let ((ok (or (null when-expr)
                      (let ((ec (make-ectx :frame (make-rowframe :groups nil)
                                           :db db :params params)))
                        (sql-truthy-p (eval-expr when-expr ec))))))
          (when ok
            (when (>= *trigger-depth* *max-trigger-depth*)
              (error 'sql-runtime-error :code "54001"
                     :message "too many levels of trigger recursion"))
            (let ((*trigger-depth* (1+ *trigger-depth*))
                  (*trigger-source-table* table)
                  (*cte-env* nil)
                  (saved-rowid (asql-db-last-insert-rowid db))
                  (saved-changes (asql-db-last-changes db)))
              (unwind-protect
                   (dolist (stmt (asql-trigger-body-stmts tr))
                     (exec-statement-1 db stmt params))
                (setf (asql-db-last-insert-rowid db) saved-rowid
                      (asql-db-last-changes db) saved-changes)))))))))

(defun exec-instead-of-triggers (db view-name event params old-row new-row
                                 &optional set-cols)
  "Fire matching :INSTEAD-OF triggers on VIEW-NAME for EVENT in SQLite LIFO
order, honoring WHEN, OF-COLUMNS, RAISE(IGNORE), recursive_triggers, statement
rollback on ABORT/ROLLBACK, and the view's column list for OLD/NEW bindings.
Returns T if any :INSTEAD-OF trigger existed for (VIEW-NAME, EVENT), else NIL."
  (let* ((vkey (%trigger-view-key db view-name))
         (all-trs (collect-triggers db vkey event :instead-of)))
    (unless all-trs
      (return-from exec-instead-of-triggers nil))
    (when (and (null (asql-db-recursive-triggers db))
               (equal vkey *trigger-source-table*))
      (return-from exec-instead-of-triggers t))
    (let ((matching (collect-triggers db vkey event :instead-of set-cols)))
      (unless matching
        (return-from exec-instead-of-triggers nil))
      (let* ((vw (%trigger-lookup-view db view-name))
             (col-list (when vw (prepare-view-cols db vw)))
             (cnames (when col-list (list-to-vec col-list)))
             (old-v (if (and old-row (not (vectorp old-row)))
                        (list-to-vec old-row)
                        old-row))
             (new-v (if (and new-row (not (vectorp new-row)))
                        (list-to-vec new-row)
                        new-row)))
        (call-triggered-statement
         db
         (lambda ()
           (when (and col-list
                      (not (%validated-trigger-key-covers-p
                            *validated-trigger-key* vkey event set-cols)))
             (dolist (tr matching)
               (%validate-trigger-spec-cols (asql-trigger-event tr)
                                            (asql-trigger-when tr)
                                            (asql-trigger-body-stmts tr)
                                            col-list)))
           (let ((*validated-trigger-key*
                   (list vkey event (if (eq event :update) (or set-cols t) t))))
             (dolist (tr matching)
               (let ((ignored nil))
                 (handler-case
                     (fire-one-trigger db tr old-v new-v params cnames)
                   (trigger-ignore () (setq ignored t)))
                 (when ignored
                   (return-from exec-instead-of-triggers nil)))))))))
    t))

(defun %fire-trigger-list (db trs table event set-cols params old-row new-row)
  "Fire precollected TRS for one row.  Returns :IGNORE when a BEFORE trigger
raised RAISE(IGNORE)."
  (when (or (null trs)
            (and (null (asql-db-recursive-triggers db))
                 (equal table *trigger-source-table*)))
    (return-from %fire-trigger-list nil))
  (unless (%validated-trigger-key-covers-p *validated-trigger-key* table event set-cols)
    (let ((tbl (or (find-table-for-query db table) (find-table db table))))
      (when tbl
        (validate-active-triggers db tbl event set-cols))))
  (let ((*validated-trigger-key*
          (list table event (if (eq event :update) (or set-cols t) t))))
    (dolist (tr trs)
      (let ((ignored nil))
        (handler-case (fire-one-trigger db tr old-row new-row params)
          (trigger-ignore () (setq ignored t)))
        (when ignored
          (return-from %fire-trigger-list :ignore)))))
  nil)

(defun fire-trigger-phase (db table timing event set-cols params old-row new-row)
  "Fire the matching triggers for one row at TIMING.  Returns :IGNORE when a
BEFORE trigger raised RAISE(IGNORE)."
  (when (and (null (asql-db-recursive-triggers db))
             (equal table *trigger-source-table*))
    (return-from fire-trigger-phase nil))
  (%fire-trigger-list db (collect-triggers db table event timing set-cols)
                      table event set-cols params old-row new-row))

;;;; ---------------------------------------------------------------------------
;;;; Statement snapshot / atomicity
;;;; ---------------------------------------------------------------------------

(defun snapshot-trigger-state (db)
  "Row lists of every table (main + TEMP) and the AUTOINCREMENT marks, so a
failed triggering statement can be rolled back completely."
  (let ((tables nil)
        (autoinc nil))
    (maphash (lambda (k v)
               (declare (ignore k))
               (push (cons v (copy-list (asql-table-rows v))) tables))
             (asql-db-tables db))
    (let ((tt (asql-db-temp-tables db)))
      (when tt
        (maphash (lambda (k v)
                   (declare (ignore k))
                   (push (cons v (copy-list (asql-table-rows v))) tables))
                 tt)))
    (push (cons (db-main-autoinc db) (copy-hash-shallow (db-main-autoinc db))) autoinc)
    (let ((th (asql-db-temp-autoinc db)))
      (when th
        (push (cons th (copy-hash-shallow th)) autoinc)))
    (list (nreverse tables) autoinc)))

(defun restore-trigger-state (state)
  (dolist (p (first state))
    (setf (asql-table-rows (car p)) (cdr p))
    (clear-table-row-caches (car p)))
  (dolist (p (second state))
    (let ((target (car p))
          (src (cdr p)))
      (when (and target src)
        (clrhash target)
        (maphash (lambda (k v) (setf (gethash k target) v)) src))))
  (values))

(defun restore-trigger-error (db snap e)
  "React to error E raised while a triggering statement ran.  Returns T when the
handler dealt with SNAP: RAISE(FAIL) keeps the changes, RAISE(ROLLBACK) rolls
the transaction back, any other error restores SNAP (and returns NIL so callers
can fall back to their own restore)."
  (cond
    ((and (typep e 'sql-trigger-raise) (eq (sql-trigger-raise-action e) :fail)) t)
    ((and (typep e 'sql-trigger-raise) (eq (sql-trigger-raise-action e) :rollback)
          (asql-db-tx-active db))
     (ignore-errors (exec-rollback db))
     t)
    ((typep e 'sql-trigger-raise)
     (when snap (restore-trigger-state snap))
     t)
    (t (when snap (restore-trigger-state snap)) nil)))

(defun call-triggered-statement (db fn)
  "Run FN (the body of a triggering DML statement) with statement atomicity: any
error rolls every table back to its pre-statement rows, unless RAISE(FAIL)."
  (if (> *trigger-depth* 0)
      (funcall fn)
      (let ((snap (snapshot-trigger-state db)))
        (handler-case (funcall fn)
          (sql-trigger-raise (c)
            (restore-trigger-error db snap c)
            (error c))
          (trigger-ignore ()
            (restore-trigger-state snap)
            (make-exec-result :command-p t :tag "SELECT"))
          (error (e)
            (restore-trigger-state snap)
            (error e))))))

;;;; ---------------------------------------------------------------------------
;;;; CREATE TRIGGER / DROP TRIGGER
;;;; ---------------------------------------------------------------------------

(defun trigger-scan-expr (fn e)
  "Call FN on E and every sub-expression, descending into subquery bodies."
  (when e
    (funcall fn e)
    (cond
      ((in-expr-p e)
       (trigger-scan-expr fn (in-expr-arg e))
       (dolist (i (in-expr-items e)) (trigger-scan-expr fn i))
       (when (in-expr-query e) (trigger-scan-query fn (in-expr-query e))))
      ((exists-expr-p e) (trigger-scan-query fn (exists-expr-query e)))
      ((subquery-expr-p e) (trigger-scan-query fn (subquery-expr-query e)))
      (t (dolist (c (expr-subexprs e)) (trigger-scan-expr fn c))))))

(defun trigger-scan-from (fn ref)
  (cond
    ((subquery-ref-p ref) (trigger-scan-query fn (subquery-ref-query ref)))
    ((join-ref-p ref)
     (trigger-scan-from fn (join-ref-left ref))
     (trigger-scan-from fn (join-ref-right ref))
     (when (join-ref-on ref) (trigger-scan-expr fn (join-ref-on ref))))))

(defun %trigger-scan-set-entry (fn entry)
  "Scan the RHS expression or query of assignment ENTRY (plain or :MULTI-COL)."
  (let ((e (%assignment-entry-expr entry)))
    (when e
      (if (and (%multi-col-set-p entry)
               (not (subquery-expr-p e))
               (%multi-col-subquery-stmt e))
          (trigger-scan-query fn e)
          (trigger-scan-expr fn e)))))

(defun trigger-scan-query (fn q)
  (cond
    ((stmt-select-p q)
     (dolist (it (stmt-select-columns q))
       (trigger-scan-expr fn (select-item-expr it)))
     (when (stmt-select-from q) (trigger-scan-from fn (stmt-select-from q)))
     (when (stmt-select-where q) (trigger-scan-expr fn (stmt-select-where q)))
     (dolist (g (stmt-select-group-by q)) (trigger-scan-expr fn g))
     (when (stmt-select-having q) (trigger-scan-expr fn (stmt-select-having q)))
     (dolist (oi (stmt-select-order-by q)) (trigger-scan-expr fn (order-item-expr oi)))
     (when (stmt-select-limit q) (trigger-scan-expr fn (stmt-select-limit q)))
     (when (stmt-select-offset q) (trigger-scan-expr fn (stmt-select-offset q))))
    ((stmt-setop-p q)
     (trigger-scan-query fn (stmt-setop-left q))
     (trigger-scan-query fn (stmt-setop-right q))
     (dolist (oi (stmt-setop-order-by q)) (trigger-scan-expr fn (order-item-expr oi)))
     (when (stmt-setop-limit q) (trigger-scan-expr fn (stmt-setop-limit q)))
     (when (stmt-setop-offset q) (trigger-scan-expr fn (stmt-setop-offset q))))
    ((stmt-with-p q)
     (dolist (cte (stmt-with-ctes q))
       (trigger-scan-query fn (cte-def-query cte)))
     (trigger-scan-query fn (stmt-with-query q)))
    ((stmt-values-p q)
     (dolist (row (stmt-values-rows q))
       (dolist (e row) (trigger-scan-expr fn e))))
    ((stmt-insert-p q)
     (dolist (row (stmt-insert-rows q))
       (dolist (e row) (trigger-scan-expr fn e)))
     (when (stmt-insert-query q) (trigger-scan-query fn (stmt-insert-query q)))
     (dolist (s (stmt-insert-upsert-sets q))
       (%trigger-scan-set-entry fn s))
     (when (stmt-insert-upsert-where q)
       (trigger-scan-expr fn (stmt-insert-upsert-where q)))
     (dolist (it (stmt-insert-returning q))
       (trigger-scan-expr fn (select-item-expr it))))
    ((stmt-update-p q)
     (dolist (s (stmt-update-sets q))
       (%trigger-scan-set-entry fn s))
     (when (stmt-update-from q) (trigger-scan-from fn (stmt-update-from q)))
     (when (stmt-update-where q) (trigger-scan-expr fn (stmt-update-where q)))
     (dolist (it (stmt-update-returning q))
       (trigger-scan-expr fn (select-item-expr it))))
    ((stmt-delete-p q)
     (when (stmt-delete-where q) (trigger-scan-expr fn (stmt-delete-where q)))
     (dolist (it (stmt-delete-returning q))
       (trigger-scan-expr fn (select-item-expr it))))))

(defun %trigger-from-aliases (ref)
  "Lower-cased table names/aliases introduced by FROM clause REF."
  (cond
    ((null ref) nil)
    ((table-ref-p ref)
     (let ((a (or (table-ref-alias ref) (table-ref-name ref))))
       (when a (list (string-downcase a)))))
    ((subquery-ref-p ref)
     (when (subquery-ref-alias ref)
       (list (string-downcase (subquery-ref-alias ref)))))
    ((join-ref-p ref)
     (nconc (%trigger-from-aliases (join-ref-left ref))
            (%trigger-from-aliases (join-ref-right ref))))))

(defun %validate-trigger-col (x cnames allow-new allow-old shadowed)
  (when (col-expr-p x)
    (let ((tt (col-expr-table x))
          (cn (col-expr-name x)))
      (cond
        ((and tt (string-equal tt "new")
              (not (member "new" shadowed :test #'string=)))
         (unless (and allow-new (member cn cnames :test #'string-equal))
           (error 'sql-runtime-error :code "42703"
                  :message (format nil "no such column: NEW.~A" cn))))
        ((and tt (string-equal tt "old")
              (not (member "old" shadowed :test #'string=)))
         (unless (and allow-old (member cn cnames :test #'string-equal))
           (error 'sql-runtime-error :code "42703"
                  :message (format nil "no such column: OLD.~A" cn))))))))

(defun %validate-trigger-expr (e cnames allow-new allow-old shadowed)
  (when e
    (%validate-trigger-col e cnames allow-new allow-old shadowed)
    (cond
      ((in-expr-p e)
       (%validate-trigger-expr (in-expr-arg e) cnames allow-new allow-old shadowed)
       (dolist (i (in-expr-items e))
         (%validate-trigger-expr i cnames allow-new allow-old shadowed))
       (when (in-expr-query e)
         (%validate-trigger-query (in-expr-query e) cnames allow-new allow-old shadowed)))
      ((exists-expr-p e)
       (%validate-trigger-query (exists-expr-query e) cnames allow-new allow-old shadowed))
      ((subquery-expr-p e)
       (%validate-trigger-query (subquery-expr-query e) cnames allow-new allow-old shadowed))
      (t
       (dolist (c (expr-subexprs e))
         (%validate-trigger-expr c cnames allow-new allow-old shadowed))))))

(defun %validate-trigger-from (ref cnames allow-new allow-old outer-shadowed join-shadowed)
  (cond
    ((subquery-ref-p ref)
     (%validate-trigger-query (subquery-ref-query ref) cnames allow-new allow-old outer-shadowed))
    ((join-ref-p ref)
     (%validate-trigger-from (join-ref-left ref) cnames allow-new allow-old outer-shadowed join-shadowed)
     (%validate-trigger-from (join-ref-right ref) cnames allow-new allow-old outer-shadowed join-shadowed)
     (when (join-ref-on ref)
       (%validate-trigger-expr (join-ref-on ref) cnames allow-new allow-old join-shadowed)))))

(defun %validate-trigger-set-entry (entry cnames allow-new allow-old shadowed)
  "Validate NEW/OLD references in assignment ENTRY (plain or :MULTI-COL)."
  (let ((e (%assignment-entry-expr entry)))
    (when e
      (if (and (%multi-col-set-p entry)
               (not (subquery-expr-p e))
               (%multi-col-subquery-stmt e))
          (%validate-trigger-query e cnames allow-new allow-old shadowed)
          (%validate-trigger-expr e cnames allow-new allow-old shadowed)))))

(defun %validate-trigger-query (q cnames allow-new allow-old shadowed)
  (cond
    ((stmt-select-p q)
     (let ((sh (append (%trigger-from-aliases (stmt-select-from q)) shadowed)))
       (dolist (it (stmt-select-columns q))
         (%validate-trigger-expr (select-item-expr it) cnames allow-new allow-old sh))
       (when (stmt-select-from q)
         (%validate-trigger-from (stmt-select-from q) cnames allow-new allow-old shadowed sh))
       (when (stmt-select-where q)
         (%validate-trigger-expr (stmt-select-where q) cnames allow-new allow-old sh))
       (dolist (g (stmt-select-group-by q))
         (%validate-trigger-expr g cnames allow-new allow-old sh))
       (when (stmt-select-having q)
         (%validate-trigger-expr (stmt-select-having q) cnames allow-new allow-old sh))
       (dolist (oi (stmt-select-order-by q))
         (%validate-trigger-expr (order-item-expr oi) cnames allow-new allow-old sh))
       (when (stmt-select-limit q)
         (%validate-trigger-expr (stmt-select-limit q) cnames allow-new allow-old sh))
       (when (stmt-select-offset q)
         (%validate-trigger-expr (stmt-select-offset q) cnames allow-new allow-old sh))))
    ((stmt-setop-p q)
     (%validate-trigger-query (stmt-setop-left q) cnames allow-new allow-old shadowed)
     (%validate-trigger-query (stmt-setop-right q) cnames allow-new allow-old shadowed)
     (dolist (oi (stmt-setop-order-by q))
       (%validate-trigger-expr (order-item-expr oi) cnames allow-new allow-old shadowed))
     (when (stmt-setop-limit q)
       (%validate-trigger-expr (stmt-setop-limit q) cnames allow-new allow-old shadowed))
     (when (stmt-setop-offset q)
       (%validate-trigger-expr (stmt-setop-offset q) cnames allow-new allow-old shadowed)))
    ((stmt-with-p q)
     (dolist (cte (stmt-with-ctes q))
       (%validate-trigger-query (cte-def-query cte) cnames allow-new allow-old shadowed))
     (%validate-trigger-query (stmt-with-query q) cnames allow-new allow-old shadowed))
    ((stmt-values-p q)
     (dolist (row (stmt-values-rows q))
       (dolist (e row)
         (%validate-trigger-expr e cnames allow-new allow-old shadowed))))
    ((stmt-insert-p q)
     (dolist (row (stmt-insert-rows q))
       (dolist (e row)
         (%validate-trigger-expr e cnames allow-new allow-old shadowed)))
     (when (stmt-insert-query q)
       (%validate-trigger-query (stmt-insert-query q) cnames allow-new allow-old shadowed))
     (dolist (s (stmt-insert-upsert-sets q))
       (%validate-trigger-set-entry s cnames allow-new allow-old shadowed))
     (when (stmt-insert-upsert-where q)
       (%validate-trigger-expr (stmt-insert-upsert-where q) cnames allow-new allow-old shadowed))
     (dolist (it (stmt-insert-returning q))
       (%validate-trigger-expr (select-item-expr it) cnames allow-new allow-old shadowed)))
    ((stmt-update-p q)
     (let* ((ta (or (stmt-update-alias q) (stmt-update-table q)))
            (sh (append (when ta (list (string-downcase ta)))
                        (%trigger-from-aliases (stmt-update-from q))
                        shadowed)))
       (dolist (s (stmt-update-sets q))
         (%validate-trigger-set-entry s cnames allow-new allow-old sh))
       (when (stmt-update-from q)
         (%validate-trigger-from (stmt-update-from q) cnames allow-new allow-old shadowed sh))
       (when (stmt-update-where q)
         (%validate-trigger-expr (stmt-update-where q) cnames allow-new allow-old sh))
       (dolist (it (stmt-update-returning q))
         (%validate-trigger-expr (select-item-expr it) cnames allow-new allow-old sh))))
    ((stmt-delete-p q)
     (let* ((ta (or (stmt-delete-alias q) (stmt-delete-table q)))
            (sh (if ta (cons (string-downcase ta) shadowed) shadowed)))
       (when (stmt-delete-where q)
         (%validate-trigger-expr (stmt-delete-where q) cnames allow-new allow-old sh))
       (dolist (it (stmt-delete-returning q))
         (%validate-trigger-expr (select-item-expr it) cnames allow-new allow-old sh))))))

(defun %validate-trigger-spec-cols (event when-expr body-stmts cnames)
  "Validate NEW/OLD column references for a trigger against column-name list
CNAMES, matching SQLite 3.53.1 (raises 42703 `no such column: NEW/OLD.<col>'
on invalid qualifier or missing column)."
  (let ((allow-new (not (eq event :delete)))
        (allow-old (not (eq event :insert))))
    (when when-expr
      (%validate-trigger-expr when-expr cnames allow-new allow-old nil))
    (dolist (s body-stmts)
      (%validate-trigger-query s cnames allow-new allow-old nil)))
  t)

(defun %validate-trigger-spec (event when-expr body-stmts tbl)
  "Validate NEW/OLD column references for a trigger against target table TBL."
  (%validate-trigger-spec-cols event when-expr body-stmts (table-col-names tbl)))

(defun validate-trigger-references (stmt tbl)
  "Check NEW/OLD column references of a CREATE TRIGGER statement against TBL."
  (%validate-trigger-spec (stmt-create-trigger-event stmt)
                          (stmt-create-trigger-when stmt)
                          (stmt-create-trigger-body-stmts stmt)
                          tbl))

(defun validate-trigger-for-table (tr tbl)
  "Check NEW/OLD column references of compiled trigger TR against TBL."
  (%validate-trigger-spec (asql-trigger-event tr)
                          (asql-trigger-when tr)
                          (asql-trigger-body-stmts tr)
                          tbl))

(defun validate-active-triggers (db tbl event &optional set-cols)
  "Validate all matching triggers (BEFORE and AFTER) on TBL for EVENT before
DML executes, matching SQLite 3.53.1 prepare-time trigger validation even for
0-row statements, false WHEN clauses, or recursive_triggers = OFF."
  (let ((tkey (asql-table-name tbl)))
    (dolist (tr (collect-triggers db tkey event nil set-cols))
      (validate-trigger-for-table tr tbl)))
  t)

(defun exec-create-trigger (db stmt)
  (let* ((name (stmt-create-trigger-name stmt))
         (temp (stmt-create-trigger-temp stmt))
         (table (stmt-create-trigger-table stmt))
         (timing (stmt-create-trigger-timing stmt))
         (event (stmt-create-trigger-event stmt))
         (text (stmt-create-trigger-body-text stmt))
         (ifne (stmt-create-trigger-if-not-exists stmt))
         (th (if temp (db-temp-triggers db) (db-main-triggers db))))
    ;; namespace: triggers share table/view/index namespace per schema
    (cond
      ((nth-value 1 (gethash name th))
       (if ifne
           (return-from exec-create-trigger
             (make-exec-result :command-p t :tag "CREATE TRIGGER"))
           (error 'sql-runtime-error :code "42P07"
                  :message (format nil "trigger ~A already exists" name))))
      ((or (and temp (gethash name (db-temp-tables db)))
           (find-table db name))
       (error 'sql-runtime-error :code "42P07"
              :message (format nil "there is already a table named ~A" name)))
      ((or (gethash name (db-main-views db))
           (gethash name (db-temp-views db)))
       (error 'sql-runtime-error :code "42P07"
              :message (format nil "there is already a view named ~A" name)))
      ((or (gethash name (asql-db-indexes db))
           (gethash name (db-temp-indexes db)))
       (error 'sql-runtime-error :code "42P07"
              :message (format nil "there is already an index named ~A" name))))
    ;; target table / view resolution (explicit temp. view wins over main table)
    (multiple-value-bind (kind obj) (%trigger-resolve-target db table)
      (cond
        ((eq kind :table)
         (when (eq timing :instead-of)
           (error 'sql-runtime-error :code "42000"
                  :message (format nil "cannot create INSTEAD OF trigger on table: ~A" table))))
        ((eq kind :view)
         (unless (eq timing :instead-of)
           (error 'sql-runtime-error :code "42000"
                  :message (format nil "cannot create ~A trigger on view: ~A"
                                   (string-upcase (symbol-name timing)) table))))
        (t
         (error 'sql-runtime-error :code "42P01"
                :message (format nil "no such table: main.~A" table))))
      ;; SQLite 3.53.1 defers NEW/OLD column validation until a triggering
      ;; DML statement is prepared/executed rather than rejecting CREATE TRIGGER.
      (let ((seq (incf (asql-db-trigger-seq db)))
            (target-name (if (eq kind :table)
                             (asql-table-name obj)
                             (%trigger-target-view-key obj))))
        (setf (gethash name th)
              (make-asql-trigger :name name
                                 :table target-name
                                 :timing timing
                                 :event event
                                 :of-columns (stmt-create-trigger-of-columns stmt)
                                 :when (stmt-create-trigger-when stmt)
                                 :body-stmts (stmt-create-trigger-body-stmts stmt)
                                 :body-text text
                                 :temp temp
                                 :seq seq)))
      (unless temp (db-mark-schema-dirty db))
      (make-exec-result :command-p t :tag "CREATE TRIGGER"))))

(defun exec-drop-trigger (db stmt)
  (let ((name (stmt-drop-trigger-name stmt))
        (ie (stmt-drop-trigger-if-exists stmt)))
    (cond
      ((nth-value 1 (gethash name (db-temp-triggers db)))
       (remhash name (db-temp-triggers db))
       (make-exec-result :command-p t :tag "DROP TRIGGER"))
      ((nth-value 1 (gethash name (db-main-triggers db)))
       (remhash name (db-main-triggers db))
       (db-mark-schema-dirty db)
       (make-exec-result :command-p t :tag "DROP TRIGGER"))
      ((or (find-table db name) (gethash name (db-temp-tables db)))
       (error 'sql-runtime-error :code "42809"
              :message (format nil "use DROP TABLE to delete table ~A" name)))
      ((or (gethash name (db-main-views db)) (gethash name (db-temp-views db)))
       (error 'sql-runtime-error :code "42809"
              :message (format nil "use DROP VIEW to delete view ~A" name)))
      ((or (gethash name (asql-db-indexes db)) (gethash name (db-temp-indexes db)))
       (error 'sql-runtime-error :code "42809"
              :message (format nil "use DROP INDEX to delete index ~A" name)))
      (ie (make-exec-result :command-p t :tag "DROP TRIGGER"))
      (t (error 'sql-runtime-error :code "42P01"
                :message (format nil "no such trigger: ~A" name))))))

(defun drop-triggers-for-table (ht table)
  "Remove from trigger hash HT every trigger whose target table is TABLE."
  (when ht
    (let ((dead nil))
      (maphash (lambda (k v)
                 (when (string= (asql-trigger-table v) table)
                   (push k dead)))
               ht)
      (dolist (k dead) (remhash k ht))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; ALTER TABLE hooks: rewrite / refusal
;;;; ---------------------------------------------------------------------------

(defun sql-rewrite-identifiers (sql mapping)
  "Rewrite identifier tokens of SQL whose lower-cased spelling is a key of
MAPPING (an alist of (OLD . NEW)) to the new name."
  (handler-case
      (let* ((toks (asql.sql::tokenize-vec sql))
             (n (length toks))
             (out (make-array 64 :element-type 'character :fill-pointer 0 :adjustable t))
             (prev 0)
             (changed nil))
        (dotimes (i n)
          (let* ((tok (aref toks i))
                 (end (token-pos tok)))
            (when (eq (token-kind tok) :eof)
              (return))
            (let* ((seg (subseq sql prev end))
                   (lead 0))
              (loop while (and (< lead (length seg))
                               (member (char seg lead) '(#\Space #\Tab #\Newline #\Return)))
                    do (incf lead))
              (let ((rep (and (or (eq (token-kind tok) :ident) (eq (token-kind tok) :qident))
                              (let ((p (assoc (token-val tok) mapping :test #'string=)))
                                (and p (cdr p))))))
                (when rep (setq changed t))
                (if rep
                    (progn
                      (dotimes (k lead) (vector-push-extend (char seg k) out))
                      (loop for c across rep do (vector-push-extend c out)))
                    (loop for c across seg do (vector-push-extend c out))))
              (setq prev end))))
        (if (not changed)
            sql
            (let ((tail (subseq sql prev)))
              (loop for c across tail do (vector-push-extend c out))
              (coerce out 'string))))
    (error () sql)))

(defun rewrite-trigger-struct (tr mapping)
  (let ((new-text (sql-rewrite-identifiers (asql-trigger-body-text tr) mapping)))
    (if (string= new-text (asql-trigger-body-text tr))
        tr
        (let ((stmts (handler-case (asql.sql:parse-sql-all new-text)
                       (error () nil))))
          (if (and stmts (null (cdr stmts)) (stmt-create-trigger-p (first stmts)))
              (let* ((st (first stmts))
                     (p (assoc (asql-trigger-table tr) mapping :test #'string=)))
                (make-asql-trigger
                 :name (asql-trigger-name tr)
                 :table (if p (cdr p) (asql-trigger-table tr))
                 :timing (stmt-create-trigger-timing st)
                 :event (stmt-create-trigger-event st)
                 :of-columns (stmt-create-trigger-of-columns st)
                 :when (stmt-create-trigger-when st)
                 :body-stmts (stmt-create-trigger-body-stmts st)
                 :body-text new-text
                 :temp (asql-trigger-temp tr)
                 :seq (asql-trigger-seq tr)))
              tr)))))

(defun triggers-rewrite (db mapping &optional table-filter)
  (flet ((rewrite (ht)
           (when ht
             (let ((updates nil))
               (maphash (lambda (k v)
                          (when (or (null table-filter)
                                    (funcall table-filter v))
                            (let ((nt (rewrite-trigger-struct v mapping)))
                              (when (not (eq nt v))
                                (push (cons k nt) updates)))))
                        ht)
               (dolist (u updates) (setf (gethash (car u) ht) (cdr u)))))))
    (rewrite (%main-trigger-hash db))
    (rewrite (asql-db-temp-triggers db))))

(defun triggers-rename-table (db old new)
  (triggers-rewrite db (list (cons old new)))
  ;; make sure a trigger whose target table was OLD is repointed even when its
  ;; stored text needed no token rewrite
  (flet ((fix (ht)
           (when ht
             (maphash (lambda (k v)
                        (when (string= (asql-trigger-table v) old)
                          (setf (gethash k ht)
                                (make-asql-trigger
                                 :name (asql-trigger-name v) :table new
                                 :timing (asql-trigger-timing v)
                                 :event (asql-trigger-event v)
                                 :of-columns (asql-trigger-of-columns v)
                                 :when (asql-trigger-when v)
                                 :body-stmts (asql-trigger-body-stmts v)
                                 :body-text (asql-trigger-body-text v)
                                 :temp (asql-trigger-temp v)
                                 :seq (asql-trigger-seq v)))))
                      ht))))
    (fix (%main-trigger-hash db))
    (fix (asql-db-temp-triggers db)))
  (values))

(defun triggers-rename-column (db tname old new)
  (triggers-rewrite
   db (list (cons old new))
   (lambda (tr)
     (or (string= (asql-trigger-table tr) tname)
         (and (search tname (asql-trigger-body-text tr)) t))))
  (values))

(defun trigger-references-column-p (tr col)
  (or (member col (asql-trigger-of-columns tr) :test #'string=)
      (let ((hit nil))
        (flet ((chk (x)
                 (when (and (col-expr-p x) (string= (col-expr-name x) col))
                   (setq hit t))))
          (when (asql-trigger-when tr)
            (trigger-scan-expr #'chk (asql-trigger-when tr)))
          (dolist (s (asql-trigger-body-stmts tr))
            (trigger-scan-query #'chk s)))
        hit)))

(defun check-trigger-column-drop (db tname col)
  (flet ((chk (ht)
           (when ht
             (maphash (lambda (k v)
                        (declare (ignore k))
                        (when (and (string= (asql-trigger-table v) tname)
                                   (trigger-references-column-p v col))
                          (error 'sql-unsupported-error
                                 :message (format nil "cannot drop column ~S: trigger ~A refers to it"
                                                  col (asql-trigger-name v)))))
                      ht))))
    (chk (%main-trigger-hash db))
    (chk (asql-db-temp-triggers db)))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Trigger-aware DML paths
;;;; ---------------------------------------------------------------------------

(defun exec-insert-triggered (db stmt params)
  "Plain INSERT executed row-by-row so BEFORE/AFTER INSERT triggers fire once
per inserted row with autoincrement values already assigned."
  (call-triggered-statement
   db
   (lambda ()
     (let* ((name (stmt-insert-table stmt))
            (tbl (require-table db name))
            (stmt-cols (stmt-insert-columns stmt))
            (returning (stmt-insert-returning stmt))
            (idxs (resolve-insert-columns tbl stmt-cols))
            (tkey (asql-table-name tbl)))
       (validate-active-triggers db tbl :insert nil)
       (let ((*validated-trigger-key* (list tkey :insert t))
             (before-trs (collect-triggers db tkey :insert :before nil))
             (after-trs (collect-triggers db tkey :insert :after nil))
             (new-rows (insert-candidate-rows db stmt tbl idxs params))
             (inserted nil)
             (count 0))
       (when new-rows
         (let ((h (db-main-or-temp-autoinc db tbl))
               (nm tkey)
               (auto-idx (table-autoincrement-colidx tbl))
               (idx (or (table-autoincrement-colidx tbl)
                        (table-integer-pk-colidx tbl))))
           (when idx
             (let ((need-max (or auto-idx
                                 (some (lambda (r) (sql-null-p (aref r idx)))
                                       new-rows))))
               (when need-max
                 (let ((next (max (if auto-idx (or (gethash nm h) 0) 0)
                                  (current-max-col-int tbl idx)))
                       (newmark nil))
                   (dolist (r new-rows)
                     (let ((v (aref r idx)))
                       (cond ((sql-null-p v)
                              (when (and auto-idx (>= next +sqlite-max-rowid+))
                                (error 'sql-runtime-error :code "53000"
                                       :message "database or disk is full"))
                              (incf next) (setf (aref r idx) next)
                              (when auto-idx (setq newmark next)))
                             ((integerp v) (when (> v next) (setq next v))
                              (when auto-idx (setq newmark next))))))
                   (when (and auto-idx newmark (> newmark (or (gethash nm h) 0)))
                     (setf (gethash nm h) newmark)))))))
       (dolist (r new-rows)
         (let ((ignored nil))
           (when (eq (%fire-trigger-list db before-trs tkey :insert nil params nil r)
                     :ignore)
             (setq ignored t))
           (unless ignored
             (insert-append-rows-fast tbl (list r) db params)
             (%record-inserted-rowid db tbl r 1)
             (incf count)
             (push r inserted)
             (%fire-trigger-list db after-trs tkey :insert nil params nil r))))
       (when (> count 0)
         (when (fboundp 'sort-without-rowid-rows)
           (funcall 'sort-without-rowid-rows tbl))
         (db-mark-table-dirty db name))
       (let ((inserted (nreverse inserted)))
         (if returning
             (let* ((cnamev (table-col-name-vec tbl))
                    (plan (returning-plan returning name cnamev)))
               (multiple-value-bind (rcnames rrows)
                   (returning-result plan name cnamev inserted db params)
                 (make-exec-result :columns rcnames :rows rrows :command-p t
                                   :tag (format nil "INSERT 0 ~D" count))))
             (make-exec-result :command-p t
                               :tag (format nil "INSERT 0 ~D" count))))))))))

(defun set-column-names (tbl resolved)
  (let ((cols (asql-table-columns tbl)))
    (mapcar (lambda (s) (colinfo-name (aref cols (car s)))) resolved)))

(defun exec-update-triggered (db stmt params)
  (call-triggered-statement
   db
   (lambda ()
     (let* ((tname (stmt-update-table stmt))
            (tbl (require-table db tname))
            (cnamev (table-col-name-vec tbl))
            (alias (or (stmt-update-alias stmt) tname))
            (groups (list (cons alias cnamev)))
            (resolved (resolve-assignment-columns tbl (stmt-update-sets stmt)))
            (setcols (set-column-names tbl resolved))
            (where (stmt-update-where stmt))
            (from (stmt-update-from stmt))
            (returning (stmt-update-returning stmt))
            (tkey (asql-table-name tbl))
            (orig (copy-list (asql-table-rows tbl)))
            (src (when from (build-from from db params nil)))
            (fgroups (when src (rsource-groups src)))
            (frows (when src (rsource-rows src)))
            (allgroups (when src (append groups fgroups)))
            (pg-ret-from (and (postgres-dialect-p) returning from))
            (rplan (when returning
                     (if pg-ret-from
                         (%returning-plan-groups returning allgroups)
                         (returning-plan returning alias cnamev))))
            (count 0)
            (changed nil)
            (ret-rows nil))
       (validate-active-triggers db tbl :update setcols)
       (let ((*validated-trigger-key* (list tkey :update (or setcols t)))
             (before-trs (collect-triggers db tkey :update :before setcols))
             (after-trs (collect-triggers db tkey :update :after setcols)))
       (dolist (r orig)
         (let ((matched nil)
               (newrow nil)
               (match-fr nil))
           (if from
               (dolist (fr frows)
                 (unless matched
                   (let ((ec (make-ectx :frame (row->frame allgroups (concat-rows r fr))
                                        :outers nil :db db :params params)))
                     (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                       (let ((nr (vec-copy r)))
                         (dolist (s resolved)
                           (setf (aref nr (car s)) (eval-expr (cdr s) ec)))
                         (compute-generated-columns tbl nr db params)
                         (setq matched t newrow nr match-fr fr))))))
               (let ((ec (make-ectx :frame (row->frame groups r)
                                    :outers nil :db db :params params)))
                 (when (or (null where) (sql-truthy-p (eval-expr where ec)))
                   (let ((nr (vec-copy r)))
                     (dolist (s resolved)
                       (setf (aref nr (car s)) (eval-expr (cdr s) ec)))
                     (compute-generated-columns tbl nr db params)
                     (setq matched t newrow nr)))))
           (when matched
             (when (fboundp 'fts5-reject-locale-blob)
               (funcall 'fts5-reject-locale-blob db tbl (list newrow)))
             (unless (eq (%fire-trigger-list db before-trs tkey :update setcols params
                                             r newrow)
                         :ignore)
               (let ((rows (asql-table-rows tbl)))
                 (if (member r rows :test #'eq)
                     (setf (asql-table-rows tbl) (substitute newrow r rows :test #'eq))
                     (setf (asql-table-rows tbl) (append rows (list newrow)))))
               (clear-table-row-caches tbl)
               (validate-row-set tbl (asql-table-rows tbl) (list newrow) db params)
               (incf count)
               (push newrow changed)
               (when (and pg-ret-from rplan)
                 (let ((ret-ec (make-ectx
                                :frame (row->frame allgroups (concat-rows newrow match-fr))
                                :outers nil :db db :params params)))
                   (push (mapcar (lambda (p) (eval-expr (car p) ret-ec)) rplan)
                         ret-rows)))
               (%fire-trigger-list db after-trs tkey :update setcols params
                                   r newrow)))))
       (when (> count 0)
         (fk-enforce-parent-change db tname orig (asql-table-rows tbl) params :update)
         (when (fboundp 'sort-without-rowid-rows)
           (funcall 'sort-without-rowid-rows tbl))
         (db-mark-table-dirty db tname))
       (let ((changed (nreverse changed))
             (ret-rows (nreverse ret-rows)))
         (if rplan
             (make-exec-result :columns (mapcar #'cdr rplan)
                               :rows (if pg-ret-from
                                         ret-rows
                                         (mapcar (lambda (r)
                                                   (returning-eval rplan alias cnamev r
                                                                   db params))
                                                 changed))
                               :command-p t :tag (format nil "UPDATE ~D" count))
             (make-exec-result :command-p t :tag (format nil "UPDATE ~D" count)))))))))

(defun exec-delete-triggered (db stmt params)
  (call-triggered-statement
   db
   (lambda ()
     (let* ((tname (stmt-delete-table stmt))
            (tbl (require-table db tname))
            (cnamev (table-col-name-vec tbl))
            (alias (or (stmt-delete-alias stmt) tname))
            (groups (list (cons alias cnamev)))
            (where (stmt-delete-where stmt))
            (returning (stmt-delete-returning stmt))
            (rplan (when returning (returning-plan returning alias cnamev)))
            (tkey (asql-table-name tbl))
            (orig (copy-list (asql-table-rows tbl)))
            (count 0)
            (gone nil))
       (validate-active-triggers db tbl :delete nil)
       (let ((*validated-trigger-key* (list tkey :delete t))
             (before-trs (collect-triggers db tkey :delete :before nil))
             (after-trs (collect-triggers db tkey :delete :after nil)))
       (dolist (r orig)
         (let ((ec (make-ectx :frame (row->frame groups r)
                              :outers nil :db db :params params)))
           (when (or (null where) (sql-truthy-p (eval-expr where ec)))
             (unless (eq (%fire-trigger-list db before-trs tkey :delete nil params r nil)
                         :ignore)
               (setf (asql-table-rows tbl)
                     (remove r (asql-table-rows tbl) :test #'eq :count 1))
               (when (null (asql-table-rows tbl))
                 (setf (asql-table-max-rowid tbl) 0))
               (clear-table-row-caches tbl)
               (incf count)
               (push r gone)
               (%fire-trigger-list db after-trs tkey :delete nil params r nil)))))
       (when (> count 0)
         (fk-enforce-parent-change db tname orig (asql-table-rows tbl) params)
         (db-mark-table-dirty db tname))
       (let ((gone (nreverse gone)))
         (if rplan
             (make-exec-result :columns (mapcar #'cdr rplan)
                               :rows (mapcar (lambda (r)
                                               (returning-eval rplan alias cnamev r
                                                               db params))
                                             gone)
                               :command-p t :tag (format nil "DELETE ~D" count))
             (make-exec-result :command-p t :tag (format nil "DELETE ~D" count)))))))))
