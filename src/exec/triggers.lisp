(in-package #:asql.exec)

;;;; ===========================================================================
;;;; P1-TRIGGERS: CREATE/DROP TRIGGER, NEW/OLD bindings, RAISE(), per-row firing
;;;; on INSERT/UPDATE/DELETE, recursion guard, statement atomicity.
;;;; ===========================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(has-instead-of-triggers-p exec-instead-of-triggers
            fire-statement-triggers
            pg-trigger-descriptor
            trigger-events
            trigger-matches-event-p
            trigger-for-each
            trigger-statement-level-p
            trigger-referencing
            call-with-transition-tables
            *trigger-context*
            *trigger-transition-tables*
            *pg-trigger-functions*)
          '#:asql.exec))

(defstruct asql-trigger
  name table timing event of-columns when body-stmts body-text (temp nil) (seq 0)
  (pg-meta nil))

(defvar *trigger-depth* 0 "Current nested trigger depth.")
(defparameter *max-trigger-depth* 64 "Maximum nested trigger depth (slice value).")
(defvar *trigger-source-table* nil
  "Table on which the innermost executing trigger was defined; used to suppress
re-firing for changes to that table when recursive_triggers is off.")
(defvar *trigger-bindings* nil
  "Alist of (ALIAS . (COLUMN-NAMES . VALUES)) for NEW / OLD inside a trigger.")
(defvar *trigger-context* nil
  "Plist of active PostgreSQL trigger metadata (:TG-OP :TG-NAME :TG-TABLE-NAME
:TG-WHEN :TG-LEVEL :TG-ARGV :NEW :OLD :CNAMES :OLD-ROWS :NEW-ROWS
:TRANSITION-TABLES) while executing a PG trigger function.")
(defvar *trigger-transition-tables* nil
  "Alist of (NAME . (COLUMN-NAMES . ROWS)) for active PG REFERENCING transition
tables, scoped with UNWIND-PROTECT.")
(defvar *pg-trigger-functions* (make-hash-table :test 'equal)
  "Registry mapping lower-cased function names to callables (lambda (db ctx) ...)
for PostgreSQL trigger EXECUTE FUNCTION/PROCEDURE dispatch.")
(defvar *in-triggered-statement* nil
  "T while executing inside CALL-TRIGGERED-STATEMENT at depth 0, preventing
redundant full-table snapshots.")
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
;;;; PostgreSQL trigger descriptor & transition-table helpers
;;;; ---------------------------------------------------------------------------

(defun %pg-trigger-descriptor-p (x)
  "T when X is a PostgreSQL trigger descriptor plist (:PG-TRIGGER ...)."
  (and (consp x) (eq (car x) :pg-trigger)))

(defun %extract-pg-trigger-descriptor (body-stmts)
  "Extract a (:PG-TRIGGER ...) plist from BODY-STMTS, accepting either the
plist directly or a single-element list wrapping it."
  (cond
    ((%pg-trigger-descriptor-p body-stmts) body-stmts)
    ((and (consp body-stmts) (%pg-trigger-descriptor-p (car body-stmts)))
     (car body-stmts))
    (t nil)))

(defun %pg-trigger-get (desc key &optional default)
  (if (%pg-trigger-descriptor-p desc)
      (getf (cdr desc) key default)
      default))

(defun pg-trigger-descriptor (tr)
  "Return the (:PG-TRIGGER ...) descriptor plist for ASQL-TRIGGER TR, or NIL
for plain SQLite triggers."
  (or (asql-trigger-pg-meta tr)
      (%extract-pg-trigger-descriptor (asql-trigger-body-stmts tr))))

(defun trigger-events (tr)
  "Return the list of event keywords handled by trigger TR."
  (let* ((desc (pg-trigger-descriptor tr))
         (ev-list (and desc (%pg-trigger-get desc :events))))
    (cond
      ((and ev-list (listp ev-list)) ev-list)
      ((consp (asql-trigger-event tr)) (asql-trigger-event tr))
      ((asql-trigger-event tr) (list (asql-trigger-event tr)))
      (t nil))))

(defun trigger-matches-event-p (tr event)
  "Return T when trigger TR fires on EVENT, supporting both single-event SQLite
triggers and multi-event PostgreSQL trigger descriptors."
  (let ((desc (pg-trigger-descriptor tr)))
    (if desc
        (let ((ev-list (%pg-trigger-get desc :events)))
          (if (and ev-list (listp ev-list))
              (not (null (member event ev-list :test #'eq)))
              (eq (asql-trigger-event tr) event)))
        (let ((ev (asql-trigger-event tr)))
          (if (consp ev)
              (not (null (member event ev :test #'eq)))
              (eq ev event))))))

(defun trigger-for-each (tr)
  "Return :ROW or :STATEMENT for trigger TR (defaults to :ROW)."
  (let ((desc (pg-trigger-descriptor tr)))
    (if (and desc (eq (%pg-trigger-get desc :for-each) :statement))
        :statement
        :row)))

(defun trigger-statement-level-p (tr)
  "Return T iff trigger TR is a FOR EACH STATEMENT trigger."
  (eq (trigger-for-each tr) :statement))

(defun trigger-referencing (tr)
  "Return the REFERENCING transition-table spec from TR's PG descriptor, or NIL."
  (let ((desc (pg-trigger-descriptor tr)))
    (and desc (%pg-trigger-get desc :referencing))))

(defun %referencing-table-names (referencing)
  "Parse a PG REFERENCING spec into (values OLD-TABLE-NAME NEW-TABLE-NAME).
Accepts plists (:old \"o\" :new \"n\" / :old-table \"o\" :new-table \"n\"),
alists ((:old . \"o\") ...), or lists of pairs/plists."
  (let ((old-name nil)
        (new-name nil))
    (flet ((record (k v)
             (when (and (stringp v) (> (length v) 0))
               (case k
                 ((:old :old-table) (setf old-name v))
                 ((:new :new-table) (setf new-name v))))))
      (cond
        ((null referencing) nil)
        ((and (consp referencing) (keywordp (car referencing)))
         (loop for (k v) on referencing by #'cddr
               do (record k v)))
        ((listp referencing)
         (dolist (entry referencing)
           (cond
             ((not (consp entry)) nil)
             ((eq (car entry) :kind)
              (record (getf entry :kind) (or (getf entry :name) (getf entry :table))))
             ((keywordp (car entry))
              (record (car entry)
                      (if (consp (cdr entry)) (cadr entry) (cdr entry)))))))))
    (values old-name new-name)))

(defun %copy-row-vec (r)
  "Return a fresh vector copy of row R (vector or list) so trigger callbacks
cannot mutate stored table rows or RETURNING results in place."
  (if (vectorp r)
      (copy-seq r)
      (list-to-vec r)))

(defun call-with-transition-tables (referencing cnames old-rows new-rows fn)
  "Stage OLD/NEW REFERENCING transition rowsets for the dynamic extent of FN.
Both *TRIGGER-TRANSITION-TABLES* and *CTE-ENV* are scoped with UNWIND-PROTECT
so nested or failing triggers never leak transition state.  Each row vector is
copied so callbacks cannot mutate live table rows."
  (multiple-value-bind (old-name new-name) (%referencing-table-names referencing)
    (if (and (null old-name) (null new-name))
        (let ((*trigger-transition-tables* nil)
              (*cte-env* nil))
          (funcall fn))
        (let* ((saved-tt *trigger-transition-tables*)
               (saved-cte *cte-env*)
               (entries nil)
               (cvec (cond ((null cnames) #())
                           ((vectorp cnames) (copy-seq cnames))
                           (t (list-to-vec cnames)))))
          (when old-name
            (let ((rows (mapcar #'%copy-row-vec (or old-rows nil))))
              (push (cons (string-downcase old-name) (cons cvec rows)) entries)))
          (when new-name
            (let ((rows (mapcar #'%copy-row-vec (or new-rows nil))))
              (push (cons (string-downcase new-name) (cons cvec rows)) entries)))
          (let ((next-tt entries)
                (next-cte entries))
            (unwind-protect
                 (let ((*trigger-transition-tables* next-tt)
                       (*cte-env* next-cte))
                   (funcall fn))
              (setf *trigger-transition-tables* saved-tt
                    *cte-env* saved-cte)))))))

(defun %pg-trigger-tg-when (timing)
  (case timing
    (:before "BEFORE")
    (:after "AFTER")
    (:instead-of "INSTEAD OF")
    (t (if timing (string-upcase (symbol-name timing)) ""))))

(defun %build-pg-trigger-context (tr event old-row new-row cnames exec-args
                                  &optional old-rows new-rows exec-kind)
  "Build the PG trigger context plist bound to *TRIGGER-CONTEXT* and passed to
registered Lisp trigger functions.  Row vectors are copied so callbacks cannot
mutate live table rows or RETURNING results without constraint validation."
  (list :tg-op (if event (string-upcase (symbol-name event)) "")
        :tg-name (asql-trigger-name tr)
        :tg-table-name (asql-trigger-table tr)
        :tg-when (%pg-trigger-tg-when (asql-trigger-timing tr))
        :tg-level (if (trigger-statement-level-p tr) "STATEMENT" "ROW")
        :tg-argv (coerce (or exec-args nil) 'list)
        :tg-exec-kind (or exec-kind :function)
        :cnames (when cnames (%copy-row-vec cnames))
        :new (when new-row (%copy-row-vec new-row))
        :old (when old-row (%copy-row-vec old-row))
        :old-rows (when old-rows (mapcar #'%copy-row-vec old-rows))
        :new-rows (when new-rows (mapcar #'%copy-row-vec new-rows))
        :transition-tables *trigger-transition-tables*))

(defun %lookup-pg-trigger-lisp-fn (name)
  "Look up NAME in *PG-TRIGGER-FUNCTIONS* (lowercased, stripping optional
public. prefix).  Returns (values ENTRY FOUND-P)."
  (when (and (hash-table-p *pg-trigger-functions*)
             (stringp name) (> (length name) 0))
    (let ((key (string-downcase name)))
      (multiple-value-bind (val found) (gethash key *pg-trigger-functions*)
        (if found
            (values val t)
            (when (and (> (length key) 7)
                       (string= key "public." :end1 7))
              (gethash (subseq key 7) *pg-trigger-functions*)))))))

(defun %invoke-pg-trigger-function (db tr desc event old-row new-row cnames params
                                    &optional old-rows new-rows)
  "Dispatch a PostgreSQL trigger's EXECUTE FUNCTION/PROCEDURE target.
Resolves :EXEC-FUNC from *PG-TRIGGER-FUNCTIONS* or the DB SQL function catalog
(FIND-FUNCTION-DEF), binding *TRIGGER-CONTEXT* with NEW/OLD/TG_* metadata.
Signals sql-runtime-error with SQLSTATE 0A000 when missing or not callable."
  (let ((func-name (%pg-trigger-get desc :exec-func))
        (exec-args (%pg-trigger-get desc :exec-args))
        (exec-kind (%pg-trigger-get desc :exec-kind :function)))
    (unless (and (stringp func-name) (> (length func-name) 0))
      (error 'sql-runtime-error :code "0A000"
             :message (format nil "trigger ~A has no EXECUTE ~A target"
                              (asql-trigger-name tr)
                              (string-upcase (symbol-name exec-kind)))))
    (let* ((ctx (%build-pg-trigger-context tr event old-row new-row cnames exec-args
                                           old-rows new-rows exec-kind))
           (*trigger-context* ctx))
      (multiple-value-bind (lisp-entry found-p) (%lookup-pg-trigger-lisp-fn func-name)
        (when found-p
          (unless (or (functionp lisp-entry)
                      (and (symbolp lisp-entry)
                           (fboundp lisp-entry)
                           (not (macro-function lisp-entry))
                           (not (special-operator-p lisp-entry))))
            (error 'sql-runtime-error :code "0A000"
                   :message (format nil "trigger function ~A is not callable" func-name)))
          (return-from %invoke-pg-trigger-function
            (funcall lisp-entry db ctx))))
      (let ((fn-def (when (fboundp 'find-function-def)
                      (find-function-def db func-name 0))))
        (unless fn-def
          (error 'sql-runtime-error :code "0A000"
                 :message (format nil "trigger function ~A does not exist" func-name)))
        (let ((ret (asql-func-def-return-type fn-def))
              (lang (asql-func-def-language fn-def))
              (body (asql-func-def-body fn-def)))
          (unless (and (stringp ret)
                       (string-equal (string-trim '(#\Space #\Tab #\Newline #\Return) ret)
                                     "trigger"))
            (error 'sql-runtime-error :code "0A000"
                   :message (format nil "trigger function ~A must return type trigger"
                                    func-name)))
          (unless (and (stringp lang) (string-equal lang "sql")
                       (stringp body)
                       (> (length (string-trim '(#\Space #\Tab #\Newline #\Return) body)) 0))
            (error 'sql-runtime-error :code "0A000"
                   :message (format nil "trigger function ~A (language ~A) is not callable"
                                    func-name (or lang "unknown"))))
          (let ((stmts (handler-case (asql.sql:parse-sql-all body)
                         (error (e)
                           (error 'sql-runtime-error :code "0A000"
                                  :message (format nil "trigger function ~A cannot be parsed: ~A"
                                                   func-name e))))))
            (unless stmts
              (error 'sql-runtime-error :code "0A000"
                     :message (format nil "trigger function ~A has no executable statements"
                                      func-name)))
            (dolist (s stmts)
              (exec-statement-1 db s params))
            (let ((ret-row (if (eq event :delete) old-row new-row)))
              (if (vectorp ret-row) (copy-seq ret-row) ret-row))))))))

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

(defun collect-triggers (db table event &optional timing set-cols level)
  "Triggers on TABLE for EVENT (and TIMING, LEVEL when non-NIL) in SQLite
firing order: the most recently created trigger first.  LEVEL may be :ROW,
:STATEMENT, or NIL (all levels).  Supports multi-event PG triggers."
  (let ((out nil)
        (mh (%main-trigger-hash db))
        (th (asql-db-temp-triggers db)))
    (flet ((scan (ht)
             (when ht
               (maphash
                (lambda (k v)
                  (declare (ignore k))
                  (when (and (string= (asql-trigger-table v) table)
                             (trigger-matches-event-p v event)
                             (or (null timing) (eq (asql-trigger-timing v) timing))
                             (or (null level) (eq (trigger-for-each v) level))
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

(defun fire-one-trigger (db tr old-row new-row params
                         &optional cnames-override event old-rows new-rows)
  "Execute trigger TR once for the given row/statement context.
Returns (values RESULT FIRED-P) where FIRED-P is T iff the trigger's WHEN clause
passed and its body/function ran.  Always isolates transition tables and
*CTE-ENV* before evaluating WHEN so nested triggers never see parent transition
tables or reuse stale bindings."
  (let* ((table (asql-trigger-table tr))
         (cnames (or cnames-override (%trigger-target-cnames db table)))
         (pg-desc (pg-trigger-descriptor tr))
         (is-stmt (and pg-desc (trigger-statement-level-p tr)))
         (ref (and pg-desc (%pg-trigger-get pg-desc :referencing)))
         (eff-event (or event
                        (let ((ev (asql-trigger-event tr)))
                          (if (consp ev) (car ev) ev)))))
    (unless cnames
      (return-from fire-one-trigger (values nil nil)))
    (let ((eval-and-run
            (lambda ()
              (let ((*trigger-bindings*
                      (unless is-stmt
                        (append (when old-row (list (cons "old" (cons cnames old-row))))
                                (when new-row (list (cons "new" (cons cnames new-row)))))))
                    (when-expr (asql-trigger-when tr)))
                (let ((ok (or (null when-expr)
                              (let ((ec (make-ectx :frame (make-rowframe :groups nil)
                                                   :db db :params params)))
                                (sql-truthy-p (eval-expr when-expr ec))))))
                  (if (not ok)
                      (values nil nil)
                      (progn
                        (when (>= *trigger-depth* *max-trigger-depth*)
                          (error 'sql-runtime-error :code "54001"
                                 :message "too many levels of trigger recursion"))
                        (let ((*trigger-depth* (1+ *trigger-depth*))
                              (*trigger-source-table* table)
                              (saved-rowid (asql-db-last-insert-rowid db))
                              (saved-changes (asql-db-last-changes db)))
                          (let ((res (unwind-protect
                                          (if pg-desc
                                              (%invoke-pg-trigger-function
                                               db tr pg-desc eff-event old-row new-row
                                               cnames params old-rows new-rows)
                                              (dolist (stmt (asql-trigger-body-stmts tr))
                                                (exec-statement-1 db stmt params)))
                                       (setf (asql-db-last-insert-rowid db) saved-rowid
                                             (asql-db-last-changes db) saved-changes))))
                            (values res t))))))))))
      (if ref
          (call-with-transition-tables
           ref cnames
           (or old-rows (when old-row (list old-row)))
           (or new-rows (when new-row (list new-row)))
           eval-and-run)
          (let ((*trigger-transition-tables* nil)
                (*cte-env* nil))
            (funcall eval-and-run))))))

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
  "Fire precollected row-level TRS for one row.  FOR EACH STATEMENT triggers are
filtered out so they never fire per-row.  For PG BEFORE ROW triggers, returning
NIL skips the row (:IGNORE) and returning a row vector replaces NEW-ROW after
verifying column count.  Returns :IGNORE when a BEFORE trigger skipped the row."
  (let ((row-trs (remove-if #'trigger-statement-level-p trs)))
    (when (or (null row-trs)
              (and (null (asql-db-recursive-triggers db))
                   (equal table *trigger-source-table*)))
      (return-from %fire-trigger-list nil))
    (unless (%validated-trigger-key-covers-p *validated-trigger-key* table event set-cols)
      (let ((tbl (or (find-table-for-query db table) (find-table db table))))
        (when tbl
          (validate-active-triggers db tbl event set-cols))))
    (let ((*validated-trigger-key*
            (list table event (if (eq event :update) (or set-cols t) t)))
          (cur-new new-row)
          (new-modified-p nil))
      (dolist (tr row-trs)
        (let ((ignored nil)
              (res nil)
              (fired-p nil)
              (pg-before-row-p (and (pg-trigger-descriptor tr)
                                    (eq (asql-trigger-timing tr) :before)
                                    (not (trigger-statement-level-p tr)))))
          (handler-case
              (multiple-value-setq (res fired-p)
                (fire-one-trigger db tr old-row cur-new params nil event))
            (trigger-ignore () (setq ignored t)))
          (when ignored
            (return-from %fire-trigger-list :ignore))
          (when (and pg-before-row-p fired-p)
            (cond
              ((null res)
               (return-from %fire-trigger-list :ignore))
              ((vectorp res)
               (let ((expected-len (cond (cur-new (length cur-new))
                                         (old-row (length old-row))
                                         (t (let ((cn (%trigger-target-cnames db table)))
                                              (if cn (length cn) (length res)))))))
                 (unless (= (length res) expected-len)
                   (error 'sql-runtime-error :code "42601"
                          :message (format nil "trigger ~A returned row with ~D columns, expected ~D"
                                           (asql-trigger-name tr) (length res) expected-len)))
                 (when cur-new
                   (setq cur-new (copy-seq res)
                         new-modified-p t))))))))
      (when (and new-modified-p (vectorp new-row) (vectorp cur-new)
                 (= (length new-row) (length cur-new)))
        (replace new-row cur-new))))
  nil)

(defun fire-trigger-phase (db table timing event set-cols params old-row new-row)
  "Fire the matching row-level triggers for one row at TIMING.  Returns :IGNORE
when a BEFORE trigger raised RAISE(IGNORE)."
  (when (and (null (asql-db-recursive-triggers db))
             (equal table *trigger-source-table*))
    (return-from fire-trigger-phase nil))
  (%fire-trigger-list db (collect-triggers db table event timing set-cols :row)
                      table event set-cols params old-row new-row))

(defun fire-statement-triggers (db table timing event
                                &key set-cols params old-rows new-rows cnames)
  "Fire all FOR EACH STATEMENT triggers on TABLE matching TIMING and EVENT once
for the statement, even when OLD-ROWS and NEW-ROWS are empty.  Enforces
*MAX-TRIGGER-DEPTH*, recursion guard, statement snapshot isolation, and
UNWIND-PROTECT-scoped REFERENCING transition tables.  Returns :IGNORE if a
trigger raised RAISE(IGNORE), else NIL."
  (when (and (null (asql-db-recursive-triggers db))
             (equal table *trigger-source-table*))
    (return-from fire-statement-triggers nil))
  (let ((trs (collect-triggers db table event timing set-cols :statement)))
    (when (null trs)
      (return-from fire-statement-triggers nil))
    (when (>= *trigger-depth* *max-trigger-depth*)
      (error 'sql-runtime-error :code "54001"
             :message "too many levels of trigger recursion"))
    (call-triggered-statement
     db
     (lambda ()
       (let ((cnames (or cnames (%trigger-target-cnames db table))))
         (dolist (tr trs)
           (let ((ignored nil))
             (handler-case
                 (fire-one-trigger db tr nil nil params cnames event
                                   old-rows new-rows)
               (trigger-ignore () (setq ignored t)))
             (when ignored
               (return-from fire-statement-triggers :ignore)))))
       nil))))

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
  (if (or (> *trigger-depth* 0) *in-triggered-statement*)
      (funcall fn)
      (let ((snap (snapshot-trigger-state db))
            (*in-triggered-statement* t))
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

(defun %validate-pg-trigger-when (desc event when-expr tbl)
  "Validate NEW/OLD references in a PG trigger's WHEN clause against TBL."
  (when when-expr
    (let* ((cnames (table-col-names tbl))
           (evs (%pg-trigger-get desc :events))
           (events (cond ((and evs (listp evs)) evs)
                         ((consp event) event)
                         (event (list event))
                         (t nil)))
           (is-row (not (eq (%pg-trigger-get desc :for-each) :statement)))
           (allow-new (and is-row
                           (not (null (some (lambda (ev)
                                              (member ev '(:insert :update) :test #'eq))
                                            events)))))
           (allow-old (and is-row
                           (not (null (some (lambda (ev)
                                              (member ev '(:update :delete) :test #'eq))
                                            events))))))
      (%validate-trigger-expr when-expr cnames allow-new allow-old nil)))
  t)

(defun validate-trigger-references (stmt tbl)
  "Check NEW/OLD column references of a CREATE TRIGGER statement against TBL."
  (let ((desc (%extract-pg-trigger-descriptor (stmt-create-trigger-body-stmts stmt))))
    (if desc
        (%validate-pg-trigger-when desc (stmt-create-trigger-event stmt)
                                   (stmt-create-trigger-when stmt) tbl)
        (%validate-trigger-spec (stmt-create-trigger-event stmt)
                                (stmt-create-trigger-when stmt)
                                (stmt-create-trigger-body-stmts stmt)
                                tbl))))

(defun validate-trigger-for-table (tr tbl)
  "Check NEW/OLD column references of compiled trigger TR against TBL."
  (let ((desc (pg-trigger-descriptor tr)))
    (if desc
        (%validate-pg-trigger-when desc (asql-trigger-event tr)
                                   (asql-trigger-when tr) tbl)
        (%validate-trigger-spec (asql-trigger-event tr)
                                (asql-trigger-when tr)
                                (asql-trigger-body-stmts tr)
                                tbl))))

(defun validate-active-triggers (db tbl event &optional set-cols)
  "Validate all matching triggers (BEFORE and AFTER) on TBL for EVENT before
DML executes, matching SQLite 3.53.1 prepare-time trigger validation even for
0-row statements, false WHEN clauses, or recursive_triggers = OFF."
  (let ((tkey (asql-table-name tbl)))
    (dolist (tr (collect-triggers db tkey event nil set-cols))
      (validate-trigger-for-table tr tbl)))
  t)

(defun %validate-pg-trigger-descriptor (desc timing event name)
  "Validate a PostgreSQL :PG-TRIGGER descriptor's timing, level, and event list
before creating or replacing a catalog trigger entry."
  (unless (member timing '(:before :after :instead-of) :test #'eq)
    (error 'sql-runtime-error :code "42601"
           :message (format nil "invalid timing ~S for trigger ~A" timing name)))
  (let ((for-each (%pg-trigger-get desc :for-each))
        (events (getf (cdr desc) :events :%missing%)))
    (when (and for-each (not (member for-each '(:row :statement) :test #'eq)))
      (error 'sql-runtime-error :code "42601"
             :message (format nil "invalid FOR EACH level ~S for trigger ~A" for-each name)))
    (let ((eff-events (if (eq events :%missing%)
                          (cond ((and (consp event) (null (cdr (last event)))) event)
                                ((consp event) :%invalid%)
                                (event (list event))
                                (t nil))
                          events)))
      (unless (and (consp eff-events)
                   (null (cdr (last eff-events)))
                   (every (lambda (ev)
                            (member ev '(:insert :update :delete :truncate) :test #'eq))
                          eff-events))
        (error 'sql-runtime-error :code "42601"
               :message (format nil "invalid events ~S for trigger ~A" eff-events name))))))

(defun exec-create-trigger (db stmt)
  (let* ((name (stmt-create-trigger-name stmt))
         (temp (stmt-create-trigger-temp stmt))
         (table (stmt-create-trigger-table stmt))
         (timing (stmt-create-trigger-timing stmt))
         (event (stmt-create-trigger-event stmt))
         (body-stmts (stmt-create-trigger-body-stmts stmt))
         (pg-desc (%extract-pg-trigger-descriptor body-stmts))
         (or-replace (and pg-desc (%pg-trigger-get pg-desc :or-replace)))
         (text (stmt-create-trigger-body-text stmt))
         (ifne (stmt-create-trigger-if-not-exists stmt))
         (th (if temp (db-temp-triggers db) (db-main-triggers db)))
         (existing (gethash name th))
         (exists-p (nth-value 1 (gethash name th))))
    ;; namespace: triggers share table/view/index namespace per schema
    (cond
      (exists-p
       (cond
         (or-replace nil)
         (ifne
          (return-from exec-create-trigger
            (make-exec-result :command-p t :tag "CREATE TRIGGER")))
         (t
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "trigger ~A already exists" name)))))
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
    ;; Validate PG descriptor before mutating/replacing any existing trigger.
    (when pg-desc
      (%validate-pg-trigger-descriptor pg-desc timing event name))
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
      (let ((target-name (if (eq kind :table)
                             (asql-table-name obj)
                             (%trigger-target-view-key obj))))
        (when (and exists-p or-replace
                   (not (string= (asql-trigger-table existing) target-name)))
          (error 'sql-runtime-error :code "42710"
                 :message (format nil "trigger \"~A\" for relation \"~A\" already exists"
                                  name (asql-trigger-table existing))))
        ;; SQLite 3.53.1 defers NEW/OLD column validation until a triggering
        ;; DML statement is prepared/executed rather than rejecting CREATE TRIGGER.
        (let ((seq (incf (asql-db-trigger-seq db))))
          (setf (gethash name th)
                (make-asql-trigger :name name
                                   :table target-name
                                   :timing timing
                                   :event (or event
                                              (and pg-desc
                                                   (car (%pg-trigger-get pg-desc :events))))
                                   :of-columns (stmt-create-trigger-of-columns stmt)
                                   :when (stmt-create-trigger-when stmt)
                                   :body-stmts body-stmts
                                   :body-text text
                                   :temp temp
                                   :seq seq
                                   :pg-meta pg-desc))))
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
  (let* ((orig-text (asql-trigger-body-text tr))
         (new-text (if orig-text (sql-rewrite-identifiers orig-text mapping) orig-text)))
    (if (or (null orig-text) (string= new-text orig-text))
        tr
        (let ((stmts (handler-case (asql.sql:parse-sql-all new-text)
                       (error () nil))))
          (if (and stmts (null (cdr stmts)) (stmt-create-trigger-p (first stmts)))
              (let* ((st (first stmts))
                     (p (assoc (asql-trigger-table tr) mapping :test #'string=))
                     (pg-desc (or (%extract-pg-trigger-descriptor
                                   (stmt-create-trigger-body-stmts st))
                                  (asql-trigger-pg-meta tr))))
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
                 :seq (asql-trigger-seq tr)
                 :pg-meta pg-desc))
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
                                 :seq (asql-trigger-seq v)
                                 :pg-meta (asql-trigger-pg-meta v)))))
                      ht))))
    (fix (%main-trigger-hash db))
    (fix (asql-db-temp-triggers db)))
  (values))

(defun triggers-rename-column (db tname old new)
  (triggers-rewrite
   db (list (cons old new))
   (lambda (tr)
     (or (string= (asql-trigger-table tr) tname)
         (and (asql-trigger-body-text tr)
              (search tname (asql-trigger-body-text tr)) t))))
  (values))

(defun trigger-references-column-p (tr col)
  (or (member col (asql-trigger-of-columns tr) :test #'string=)
      (let ((hit nil))
        (flet ((chk (x)
                 (when (and (col-expr-p x) (string= (col-expr-name x) col))
                   (setq hit t))))
          (when (asql-trigger-when tr)
            (trigger-scan-expr #'chk (asql-trigger-when tr)))
          (unless (pg-trigger-descriptor tr)
            (dolist (s (asql-trigger-body-stmts tr))
              (trigger-scan-query #'chk s))))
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
             (before-trs (collect-triggers db tkey :insert :before nil :row))
             (after-trs (collect-triggers db tkey :insert :after nil :row))
             (before-stmt-p (collect-triggers db tkey :insert :before nil :statement))
             (after-stmt-p (collect-triggers db tkey :insert :after nil :statement))
             (cnamev (table-col-name-vec tbl))
             (new-rows (insert-candidate-rows db stmt tbl idxs params))
             (inserted nil)
             (count 0))
       (when (and before-stmt-p
                  (eq (fire-statement-triggers db tkey :before :insert
                                               :params params :cnames cnamev)
                      :ignore))
         (return-from exec-insert-triggered
           (if returning
               (let ((plan (returning-plan returning name cnamev)))
                 (make-exec-result :columns (mapcar #'cdr plan)
                                   :rows nil :command-p t :tag "INSERT 0 0"))
               (make-exec-result :command-p t :tag "INSERT 0 0"))))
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
         (when after-stmt-p
           (fire-statement-triggers db tkey :after :insert
                                    :params params :new-rows inserted
                                    :cnames cnamev))
         (if returning
             (let* ((plan (returning-plan returning name cnamev)))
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
            (changed-old nil)
            (ret-rows nil))
       (validate-active-triggers db tbl :update setcols)
       (let ((*validated-trigger-key* (list tkey :update (or setcols t)))
             (before-trs (collect-triggers db tkey :update :before setcols :row))
             (after-trs (collect-triggers db tkey :update :after setcols :row))
             (before-stmt-p (collect-triggers db tkey :update :before setcols :statement))
             (after-stmt-p (collect-triggers db tkey :update :after setcols :statement)))
       (when before-stmt-p
         (when (eq (fire-statement-triggers db tkey :before :update
                                            :set-cols setcols :params params
                                            :cnames cnamev)
                   :ignore)
           (return-from exec-update-triggered
             (if rplan
                 (make-exec-result :columns (mapcar #'cdr rplan)
                                   :rows nil :command-p t :tag "UPDATE 0")
                 (make-exec-result :command-p t :tag "UPDATE 0"))))
         (setq orig (copy-list (asql-table-rows tbl))))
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
               (when after-stmt-p
                 (push r changed-old))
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
             (changed-old (nreverse changed-old))
             (ret-rows (nreverse ret-rows)))
         (when after-stmt-p
           (fire-statement-triggers db tkey :after :update
                                    :set-cols setcols :params params
                                    :old-rows changed-old :new-rows changed
                                    :cnames cnamev))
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
             (before-trs (collect-triggers db tkey :delete :before nil :row))
             (after-trs (collect-triggers db tkey :delete :after nil :row))
             (before-stmt-p (collect-triggers db tkey :delete :before nil :statement))
             (after-stmt-p (collect-triggers db tkey :delete :after nil :statement)))
       (when before-stmt-p
         (when (eq (fire-statement-triggers db tkey :before :delete
                                            :params params :cnames cnamev)
                   :ignore)
           (return-from exec-delete-triggered
             (if rplan
                 (make-exec-result :columns (mapcar #'cdr rplan)
                                   :rows nil :command-p t :tag "DELETE 0")
                 (make-exec-result :command-p t :tag "DELETE 0"))))
         (setq orig (copy-list (asql-table-rows tbl))))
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
         (when after-stmt-p
           (fire-statement-triggers db tkey :after :delete
                                    :params params :old-rows gone
                                    :cnames cnamev))
         (if rplan
             (make-exec-result :columns (mapcar #'cdr rplan)
                               :rows (mapcar (lambda (r)
                                               (returning-eval rplan alias cnamev r
                                                               db params))
                                             gone)
                               :command-p t :tag (format nil "DELETE ~D" count))
             (make-exec-result :command-p t :tag (format nil "DELETE ~D" count)))))))))
