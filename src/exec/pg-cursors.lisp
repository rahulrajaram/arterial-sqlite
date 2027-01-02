(in-package #:asql.exec)

;;;; ===========================================================================
;;;; Wave 57 S274: PostgreSQL Cursor Execution (FETCH / MOVE / CLOSE)
;;;; ===========================================================================
;;;; Reads `*db-pg-cursors*' (populated by DECLARE CURSOR in engine-ddl-core)
;;;; and maintains DECLARE-time materialized snapshots, monotonic cursor IDs,
;;;; generation counters, and cursor position in `*db-pg-cursor-states*' so
;;;; `pg-cursor-def' remains untouched.
;;;; Matches PostgreSQL 17.12 cursor positioning, tags, NO SCROLL rules, and
;;;; SQLSTATEs.
;;;;
;;;; Exported lifecycle hooks for `engine-ddl-core.lisp`:
;;;;   - (pg-cursor-on-declare db raw-name options query params)
;;;;     (validates duplicate 42P03, materializes snapshot, then atomically
;;;;      registers both PG-CURSOR-DEF in *DB-PG-CURSORS* and PG-CURSOR-STATE
;;;;      in *DB-PG-CURSOR-STATES*; callers must NOT pre-insert into *DB-PG-CURSORS*)
;;;;   - (pg-cursor-on-tx-commit db)            ; call after %pg-ddl-side-tx-commit
;;;;   - (pg-cursor-on-tx-rollback db)          ; call after %pg-ddl-side-tx-rollback
;;;;   - (pg-cursor-on-savepoint db name)       ; call after %pg-ddl-side-tx-savepoint
;;;;   - (pg-cursor-on-savepoint-rollback db name) ; call after %pg-ddl-side-tx-rollback-to
;;;;   - (pg-cursor-on-release-savepoint db name)  ; call after %pg-ddl-side-tx-release

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(exec-fetch
            exec-move
            exec-close
            pg-close-all-cursors
            pg-cursor-on-declare
            pg-cursor-on-tx-commit
            pg-cursor-on-tx-rollback
            pg-cursor-on-savepoint
            pg-cursor-on-savepoint-rollback
            pg-cursor-on-release-savepoint)
          :asql.exec))

(defvar *db-pg-cursor-states* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(canon-cursor-name -> PG-CURSOR-STATE).")

(defvar *db-pg-cursor-savepoints* (%make-weak-db-table)
  "Weak map ASQL-DB -> list of (savepoint-name . alist-of-(canon-name . id)).")

(defvar *pg-cursor-next-id* 0
  "Monotonic cursor-instance identifier incremented under WITH-TYPE-CATALOG-LOCK.")

(defparameter *pg-cursor-max-cas-retries* 16
  "Maximum optimistic retry attempts on concurrent cursor generation changes.")

(defstruct pg-cursor-state
  (id 0 :type integer)
  (generation 0 :type integer)
  (def nil)
  (hold-p nil)
  (declared-in-tx-p nil)
  (options nil)
  (query nil)
  (columns nil)
  (rows #() :type vector)
  (pos -1 :type integer))

(defun %pg-cursor-alloc-id-locked ()
  "Allocate a fresh monotonic cursor ID. Caller must hold WITH-TYPE-CATALOG-LOCK."
  (incf *pg-cursor-next-id*))

(defun %pg-cursor-canon-name (raw-name)
  "Trim and lowercase RAW-NAME, or signal 42601 when empty/non-string.
Note: S273/lexer currently lowercases :qident so exec-declare-cursor keys
*db-pg-cursors* by trimmed downcased string; preserving quoted mixed-case
cursor names requires lexer preservation in a future slice."
  (unless (and (stringp raw-name) (> (length (pg-trim-ws raw-name)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "cursor name must be a non-empty string"))
  (string-downcase (pg-trim-ws raw-name)))

(defun %pg-cursor-missing-error (name)
  (error 'sql-runtime-error :code "34000"
         :message (format nil "cursor \"~A\" does not exist" name)))

(defun %pg-cursor-deep-copy-value (val &optional seen)
  "Deep-copy lists, strings, and vectors in VAL while preserving specialized
vector element types (e.g., (unsigned-byte 8) BLOBs). Cycle-safe via SEEN."
  (cond
    ((stringp val) (copy-seq val))
    ((consp val)
     (let ((hit (and seen (assoc val seen :test #'eq))))
       (if hit
           (cdr hit)
           (let* ((cell (cons nil nil))
                  (next-seen (cons (cons val cell) seen)))
             (setf (car cell) (%pg-cursor-deep-copy-value (car val) next-seen)
                   (cdr cell) (%pg-cursor-deep-copy-value (cdr val) next-seen))
             cell))))
    ((vectorp val)
     (let ((hit (and seen (assoc val seen :test #'eq))))
       (if hit
           (cdr hit)
           (let* ((len (length val))
                  (etype (array-element-type val))
                  (copy (make-array len :element-type etype))
                  (next-seen (cons (cons val copy) seen)))
             (dotimes (i len copy)
               (setf (aref copy i)
                     (if (eq etype t)
                         (%pg-cursor-deep-copy-value (aref val i) next-seen)
                         (aref val i))))))))
    (t val)))

(defun %pg-cursor-copy-states-ht (ht)
  (when (and ht (> (hash-table-count ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (k v)
                 (setf (gethash (if (stringp k) (copy-seq k) k) copy)
                       (copy-pg-cursor-state v)))
               ht)
      copy)))

(defun %pg-cursor-prune-stale-states-locked (db cur-ht)
  "Remove cursor states whose cursor no longer exists in CUR-HT.
Caller must hold WITH-TYPE-CATALOG-LOCK."
  (let ((st-ht (gethash db *db-pg-cursor-states*)))
    (when st-ht
      (cond
        ((or (null cur-ht) (= (hash-table-count cur-ht) 0))
         (remhash db *db-pg-cursor-states*))
        (t
         (let ((has-stale nil))
           (maphash (lambda (k v)
                      (declare (ignore v))
                      (unless (nth-value 1 (gethash k cur-ht))
                        (setq has-stale t)))
                    st-ht)
           (when has-stale
             (let ((kept nil))
               (maphash (lambda (k v)
                          (when (nth-value 1 (gethash k cur-ht))
                            (unless kept
                              (setq kept (make-hash-table :test 'equal)))
                            (setf (gethash (if (stringp k) (copy-seq k) k) kept)
                                  (copy-pg-cursor-state v))))
                        st-ht)
               (if kept
                   (setf (gethash db *db-pg-cursor-states*) kept)
                   (remhash db *db-pg-cursor-states*))))))))))

(defun %pg-cursor-state-matches-p (st cur-def &optional expected-id)
  "Return T when cached state ST strictly matches live cursor definition CUR-DEF
(and EXPECTED-ID when supplied). Never treats DEF = NIL as a wildcard match."
  (and st
       cur-def
       (if expected-id
           (= (pg-cursor-state-id st) expected-id)
           t)
       (eq (pg-cursor-state-def st) cur-def)))

(defun %pg-cursor-resolve-op (dir count)
  "Normalize (DIR COUNT) to (OP . ARG) matching PostgreSQL 17.12 FETCH/MOVE."
  (let ((d (or dir :next)))
    (case d
      (:next (cons :step-forward 1))
      (:prior (cons :step-backward 1))
      (:first (cons :first nil))
      (:last (cons :last nil))
      ((:all :forward-all) (cons :step-forward :all))
      (:backward-all (cons :step-backward :all))
      (:absolute
       (unless (integerp count)
         (error 'sql-runtime-error :code "42601"
                :message "FETCH/MOVE ABSOLUTE requires an integer count"))
       (cons :absolute count))
      (:relative
       (unless (integerp count)
         (error 'sql-runtime-error :code "42601"
                :message "FETCH/MOVE RELATIVE requires an integer count"))
       (if (= count 0)
           (cons :current nil)
           (cons :relative count)))
      (:forward
       (cond
         ((eq count :all) (cons :step-forward :all))
         ((null count) (cons :step-forward 1))
         ((integerp count)
          (cond
            ((= count 0) (cons :current nil))
            ((> count 0) (cons :step-forward count))
            (t (cons :step-backward (- count)))))
         (t (error 'sql-runtime-error :code "42601"
                   :message "FETCH/MOVE FORWARD requires an integer count or ALL"))))
      (:backward
       (cond
         ((eq count :all) (cons :step-backward :all))
         ((null count) (cons :step-backward 1))
         ((integerp count)
          (cond
            ((= count 0) (cons :current nil))
            ((> count 0) (cons :step-backward count))
            (t (cons :step-forward (- count)))))
         (t (error 'sql-runtime-error :code "42601"
                   :message "FETCH/MOVE BACKWARD requires an integer count or ALL"))))
      (otherwise
       (error 'sql-runtime-error :code "42601"
              :message (format nil "unsupported cursor direction ~S" d))))))

(defun %pg-cursor-check-scroll (cur-def pos op arg n collect-p)
  "Validate OP/ARG against NO SCROLL cursor rules (position-aware, PG 17.12).
- :prior, :first, :last, :step-backward, :relative with arg < 0 -> 55000.
- :absolute -> allow only when arg > 0 and (1- arg) > pos; otherwise 55000.
- :current (FORWARD 0 / BACKWARD 0 / RELATIVE 0) on a valid row (0 <= pos < n):
  FETCH (COLLECT-P T) -> 55000; MOVE (COLLECT-P NIL) -> allowed."
  (let ((opts (pg-cursor-def-options cur-def)))
    (when (and (getf opts :no-scroll)
               (not (getf opts :scroll)))
      (cond
        ((member op '(:prior :first :last :step-backward))
         (error 'sql-runtime-error :code "55000"
                :message "cursor can only scan forward"))
        ((and (eq op :relative) (< arg 0))
         (error 'sql-runtime-error :code "55000"
                :message "cursor can only scan forward"))
        ((eq op :absolute)
         (when (or (<= arg 0) (<= (1- arg) pos))
           (error 'sql-runtime-error :code "55000"
                  :message "cursor can only scan forward")))
        ((and (eq op :current)
              collect-p
              (>= pos 0)
              (< pos n))
         (error 'sql-runtime-error :code "55000"
                :message "cursor can only scan forward"))))))

(defun %pg-cursor-step (rows pos op arg collect-p)
  "Apply normalized cursor operation (OP . ARG) starting from POS over ROWS.
Returns (VALUES new-pos count fetched-rows).  When COLLECT-P is NIL,
FETCHED-ROWS is NIL and no row list is allocated."
  (let ((n (length rows)))
    (case op
      (:current
       (if (and (>= pos 0) (< pos n))
           (values pos 1 (when collect-p (list (svref rows pos))))
           (values pos 0 nil)))
      (:first
       (if (> n 0)
           (values 0 1 (when collect-p (list (svref rows 0))))
           (values -1 0 nil)))
      (:last
       (if (> n 0)
           (let ((last (1- n)))
             (values last 1 (when collect-p (list (svref rows last)))))
           (values 0 0 nil)))
      (:absolute
       (cond
         ((= arg 0) (values -1 0 nil))
         ((> arg 0)
          (let ((target (1- arg)))
            (if (< target n)
                (values target 1 (when collect-p (list (svref rows target))))
                (values n 0 nil))))
         (t
          (let ((target (+ n arg)))
            (if (>= target 0)
                (values target 1 (when collect-p (list (svref rows target))))
                (values -1 0 nil))))))
      (:relative
       (let ((target (+ pos arg)))
         (cond
           ((< target 0) (values -1 0 nil))
           ((>= target n) (values n 0 nil))
           (t (values target 1 (when collect-p (list (svref rows target))))))))
      (:step-forward
       (let ((cur pos)
             (rem arg)
             (cnt 0)
             (acc nil))
         (loop while (and (< cur n) (or (eq rem :all) (> rem 0))) do
           (incf cur)
           (when (< cur n)
             (incf cnt)
             (when collect-p (push (svref rows cur) acc))
             (unless (eq rem :all) (decf rem))))
         (values cur cnt (when collect-p (nreverse acc)))))
      (:step-backward
       (let ((cur pos)
             (rem arg)
             (cnt 0)
             (acc nil))
         (loop while (and (> cur -1) (or (eq rem :all) (> rem 0))) do
           (decf cur)
           (when (>= cur 0)
             (incf cnt)
             (when collect-p (push (svref rows cur) acc))
             (unless (eq rem :all) (decf rem))))
         (values cur cnt (when collect-p (nreverse acc))))))))

(defun %pg-cursor-materialize-snapshot (db options query params &key def declared-in-tx-p)
  "Execute QUERY with PARAMS outside WITH-TYPE-CATALOG-LOCK and return an
isolated PG-CURSOR-STATE snapshot positioned at -1 (id assigned on publish)."
  (let* ((opts-copy (%pg-cursor-deep-copy-value options))
         (query-copy (%pg-cursor-deep-copy-value query))
         (res (exec-statement-1 db query-copy params))
         (cols (mapcar #'%pg-cursor-deep-copy-value (exec-result-columns res)))
         (row-list (exec-result-rows res))
         (nrows (length row-list))
         (rows-vec (make-array nrows)))
    (loop for r in row-list
          for i from 0
          do (setf (svref rows-vec i) (%pg-cursor-deep-copy-value r)))
    (make-pg-cursor-state
     :id 0
     :generation 0
     :def def
     :hold-p (%pg-w56-cursor-hold-p opts-copy)
     :declared-in-tx-p declared-in-tx-p
     :options opts-copy
     :query query-copy
     :columns cols
     :rows rows-vec
     :pos -1)))

(defun %pg-cursor-publish-step-locked (db key cur-def base-state new-state published-p)
  "Attempt to publish NEW-STATE for KEY under WITH-TYPE-CATALOG-LOCK.
Returns one of:
  :published  - NEW-STATE stored atomically
  :retry      - a competing state update happened; second value is its copy
  :missing    - cursor or previously published state disappeared."
  (let ((cur-ht (gethash db *db-pg-cursors*)))
    (%pg-cursor-prune-stale-states-locked db cur-ht)
    (let ((live-def (and cur-ht (gethash key cur-ht))))
      (unless (and live-def (eq live-def cur-def))
        (return-from %pg-cursor-publish-step-locked (values :missing nil)))
      (let* ((existing-ht (gethash db *db-pg-cursor-states*))
             (live-st (and existing-ht (gethash key existing-ht))))
        (cond
          (published-p
           (let ((expected-id (pg-cursor-state-id base-state)))
             (cond
               ((or (null live-st)
                    (not (= (pg-cursor-state-id live-st) expected-id))
                    (not (eq (pg-cursor-state-def live-st) live-def)))
                (values :missing nil))
               ((= (pg-cursor-state-generation live-st)
                   (pg-cursor-state-generation base-state))
                (let ((new-ht (or (%pg-cursor-copy-states-ht existing-ht)
                                  (make-hash-table :test 'equal))))
                  (setf (gethash (copy-seq key) new-ht) new-state
                        (gethash db *db-pg-cursor-states*) new-ht))
                (values :published nil))
               (t
                (values :retry (copy-pg-cursor-state live-st))))))
          (t
           (cond
             ((and live-st (%pg-cursor-state-matches-p live-st live-def))
              (values :retry (copy-pg-cursor-state live-st)))
             (t
              (setf (pg-cursor-state-id new-state) (%pg-cursor-alloc-id-locked))
              (let ((new-ht (or (%pg-cursor-copy-states-ht existing-ht)
                                (make-hash-table :test 'equal))))
                (setf (gethash (copy-seq key) new-ht) new-state
                      (gethash db *db-pg-cursor-states*) new-ht))
              (values :published nil)))))))))

(defun %pg-cursor-exec-move-or-fetch (db stmt params collect-p)
  (let* ((op-tag (if collect-p "FETCH" "MOVE"))
         (expected-head (if collect-p :fetch :move)))
    (unless (postgres-dialect-p)
      (error 'sql-unsupported-error
             :message (format nil "~A is only supported in PostgreSQL dialect" op-tag)))
    (unless (and (consp stmt)
                 (eq (first stmt) expected-head)
                 (= (length stmt) 4))
      (error 'sql-runtime-error :code "42601"
             :message (format nil "malformed ~A statement" op-tag)))
    (let* ((dir (second stmt))
           (count (third stmt))
           (key (%pg-cursor-canon-name (fourth stmt)))
           (resolved (%pg-cursor-resolve-op dir count))
           (op (car resolved))
           (arg (cdr resolved))
           (cur-def nil)
           (base-state nil)
           (published-p nil))
      (with-type-catalog-lock
        (let ((cur-ht (gethash db *db-pg-cursors*)))
          (%pg-cursor-prune-stale-states-locked db cur-ht)
          (setq cur-def (and cur-ht (gethash key cur-ht)))
          (unless cur-def
            (%pg-cursor-missing-error key))
          (let* ((st-ht (gethash db *db-pg-cursor-states*))
                 (st (and st-ht (gethash key st-ht))))
            (when (%pg-cursor-state-matches-p st cur-def)
              (setq base-state (copy-pg-cursor-state st)
                    published-p t)))))
      ;; Fallback for unhooked callers that inserted into *db-pg-cursors* without
      ;; invoking pg-cursor-on-declare. Executes outside WITH-TYPE-CATALOG-LOCK.
      (unless base-state
        (setq base-state
              (%pg-cursor-materialize-snapshot
               db
               (pg-cursor-def-options cur-def)
               (pg-cursor-def-query cur-def)
               params
               :def cur-def
               :declared-in-tx-p (and (asql-db-tx-active db) t))))
      (loop for attempt from 0 below *pg-cursor-max-cas-retries* do
        (let ((rows (pg-cursor-state-rows base-state))
              (pos (pg-cursor-state-pos base-state)))
          (%pg-cursor-check-scroll cur-def pos op arg (length rows) collect-p)
          (multiple-value-bind (new-pos moved-count fetched-rows)
              (%pg-cursor-step rows pos op arg collect-p)
            (let ((new-state (copy-pg-cursor-state base-state)))
              (setf (pg-cursor-state-def new-state) cur-def
                    (pg-cursor-state-pos new-state) new-pos
                    (pg-cursor-state-generation new-state)
                    (1+ (pg-cursor-state-generation base-state)))
              (multiple-value-bind (status retry-state)
                  (with-type-catalog-lock
                    (%pg-cursor-publish-step-locked
                     db key cur-def base-state new-state published-p))
                (case status
                  (:published
                   (return
                     (if collect-p
                         (make-exec-result
                          :columns (mapcar #'%pg-cursor-deep-copy-value
                                           (pg-cursor-state-columns base-state))
                          :rows (mapcar #'%pg-cursor-deep-copy-value fetched-rows)
                          :command-p t
                          :tag (format nil "FETCH ~D" moved-count))
                         (make-exec-result
                          :command-p t
                          :tag (format nil "MOVE ~D" moved-count)))))
                  (:retry
                   (setq base-state retry-state
                         published-p t))
                  (:missing
                   (%pg-cursor-missing-error key)))))))
        finally
          (error 'sql-runtime-error :code "40001"
                 :message (format nil "cursor \"~A\" modified concurrently" key))))))

(defun exec-fetch (db stmt params)
  "Execute (:fetch dir count cursor-name) against *DB-PG-CURSORS*."
  (%pg-cursor-exec-move-or-fetch db stmt params t))

(defun exec-move (db stmt params)
  "Execute (:move dir count cursor-name) against *DB-PG-CURSORS*."
  (%pg-cursor-exec-move-or-fetch db stmt params nil))

(defun %pg-cursor-duplicate-error (name)
  (error 'sql-runtime-error :code "42P03"
         :message (format nil "cursor \"~A\" already exists" name)))

(defun %pg-cursor-sync-cur-ht-locked (db kept-states)
  "Mirror KEPT-STATES onto *DB-PG-CURSORS* under WITH-TYPE-CATALOG-LOCK.
For each surviving cursor state, reuses a copy of the existing PG-CURSOR-DEF
when present or rebuilds one from the state's options/query when missing, and
binds PG-CURSOR-STATE-DEF to that exact object."
  (let ((cur-ht (gethash db *db-pg-cursors*))
        (kept-cur nil))
    (when kept-states
      (maphash (lambda (k st)
                 (let* ((existing (and cur-ht (gethash k cur-ht)))
                        (def (if existing
                                 (%copy-cursor-def existing)
                                 (make-pg-cursor-def
                                  :name (copy-seq k)
                                  :options (%pg-cursor-deep-copy-value
                                            (pg-cursor-state-options st))
                                  :query (%pg-cursor-deep-copy-value
                                          (pg-cursor-state-query st))))))
                   (setf (pg-cursor-state-def st) def)
                   (unless kept-cur
                     (setq kept-cur (make-hash-table :test 'equal)))
                   (setf (gethash (if (stringp k) (copy-seq k) k) kept-cur) def)))
               kept-states))
    (if kept-cur
        (setf (gethash db *db-pg-cursors*) kept-cur)
        (remhash db *db-pg-cursors*))))

(defun pg-cursor-on-declare (db raw-name options query params)
  "Atomically declare cursor RAW-NAME on DB:
1. Fail fast with 42P03 if RAW-NAME already exists in *DB-PG-CURSORS*.
2. Materialize snapshot with DECLARE-time PARAMS outside WITH-TYPE-CATALOG-LOCK
   (if materialization fails, neither *DB-PG-CURSORS* nor *DB-PG-CURSOR-STATES*
    is modified).
3. Re-check duplicate under lock and publish both PG-CURSOR-DEF and
   PG-CURSOR-STATE together.
Callers (exec-declare-cursor) must NOT pre-insert into *DB-PG-CURSORS*.
Returns the assigned monotonic cursor ID."
  (when db
    (let* ((key (%pg-cursor-canon-name raw-name))
           (in-tx-p (and (asql-db-tx-active db) t)))
      (with-type-catalog-lock
        (let ((cur-ht (gethash db *db-pg-cursors*)))
          (when (and cur-ht (nth-value 1 (gethash key cur-ht)))
            (%pg-cursor-duplicate-error key))))
      ;; Materialize outside WITH-TYPE-CATALOG-LOCK so query execution cannot deadlock.
      (let ((state (%pg-cursor-materialize-snapshot
                    db options query params
                    :def nil
                    :declared-in-tx-p in-tx-p)))
        (with-type-catalog-lock
          (let ((cur-ht (gethash db *db-pg-cursors*)))
            (when (and cur-ht (nth-value 1 (gethash key cur-ht)))
              (%pg-cursor-duplicate-error key))
            (let* ((id (%pg-cursor-alloc-id-locked))
                   (def (make-pg-cursor-def
                         :name (copy-seq key)
                         :options (%pg-cursor-deep-copy-value options)
                         :query (%pg-cursor-deep-copy-value query)))
                   (new-cur (or (%copy-cursors-ht cur-ht)
                                (make-hash-table :test 'equal)))
                   (new-st (or (%pg-cursor-copy-states-ht
                                (gethash db *db-pg-cursor-states*))
                               (make-hash-table :test 'equal))))
              (setf (pg-cursor-state-id state) id
                    (pg-cursor-state-def state) def
                    (gethash (copy-seq key) new-cur) def
                    (gethash (copy-seq key) new-st) state)
              ;; %copy-cursors-ht deep-copies existing pg-cursor-def entries;
              ;; rebind every surviving state's def slot so eq identity holds.
              (maphash (lambda (k v)
                         (let ((d (gethash k new-cur)))
                           (when d (setf (pg-cursor-state-def v) d))))
                       new-st)
              (setf (gethash db *db-pg-cursors*) new-cur
                    (gethash db *db-pg-cursor-states*) new-st)
              id)))))))

(defun pg-cursor-on-tx-commit (db)
  "Keep only WITH HOLD cursor states on COMMIT (preserving position, id, and
generation), bind their defs cleanly via *DB-PG-CURSORS*, drop all non-HOLD
states, and clear savepoints for DB."
  (when db
    (with-type-catalog-lock
      (let ((st-ht (gethash db *db-pg-cursor-states*))
            (kept nil))
        (when st-ht
          (maphash (lambda (k v)
                     (when (pg-cursor-state-hold-p v)
                       (let ((c (copy-pg-cursor-state v)))
                         (setf (pg-cursor-state-declared-in-tx-p c) nil)
                         (unless kept
                           (setq kept (make-hash-table :test 'equal)))
                         (setf (gethash (if (stringp k) (copy-seq k) k) kept) c))))
                   st-ht))
        (%pg-cursor-sync-cur-ht-locked db kept)
        (if kept
            (setf (gethash db *db-pg-cursor-states*) kept)
            (remhash db *db-pg-cursor-states*))
        (remhash db *db-pg-cursor-savepoints*))))
  nil)

(defun pg-cursor-on-tx-rollback (db)
  "Drop all non-HOLD cursor states and any WITH HOLD cursor states declared
inside the aborted transaction; keep pre-TX WITH HOLD cursor states at their
current position. Rebuild any missing surviving PG-CURSOR-DEF entries onto
*DB-PG-CURSORS* and clear savepoints for DB."
  (when db
    (with-type-catalog-lock
      (let ((st-ht (gethash db *db-pg-cursor-states*))
            (kept nil))
        (when st-ht
          (maphash (lambda (k v)
                     (when (and (pg-cursor-state-hold-p v)
                                (not (pg-cursor-state-declared-in-tx-p v)))
                       (let ((c (copy-pg-cursor-state v)))
                         (unless kept
                           (setq kept (make-hash-table :test 'equal)))
                         (setf (gethash (if (stringp k) (copy-seq k) k) kept) c))))
                   st-ht))
        (%pg-cursor-sync-cur-ht-locked db kept)
        (if kept
            (setf (gethash db *db-pg-cursor-states*) kept)
            (remhash db *db-pg-cursor-states*))
        (remhash db *db-pg-cursor-savepoints*))))
  nil)

(defun pg-cursor-on-savepoint (db name)
  "Record currently open (canon-name . id) cursor pairs for savepoint NAME."
  (when (and db name)
    (with-type-catalog-lock
      (let ((snap nil)
            (st-ht (gethash db *db-pg-cursor-states*)))
        (when st-ht
          (maphash (lambda (k v)
                     (push (cons (if (stringp k) (copy-seq k) k)
                                 (pg-cursor-state-id v))
                           snap))
                   st-ht))
        (push (cons (copy-seq (string name)) snap)
              (gethash db *db-pg-cursor-savepoints*)))))
  nil)

(defun pg-cursor-on-savepoint-rollback (db name)
  "Drop cursor states whose (canon-name . id) was not open at savepoint NAME.
Does not resurrect explicitly closed cursors; rebuilds any missing surviving
PG-CURSOR-DEF entries onto *DB-PG-CURSORS*; surviving cursors keep their
current position and generation."
  (when (and db name)
    (with-type-catalog-lock
      (let* ((stack (gethash db *db-pg-cursor-savepoints*))
             (tail (member name stack :key #'car :test #'string=)))
        (when tail
          (let ((allowed (cdar tail))
                (st-ht (gethash db *db-pg-cursor-states*))
                (kept nil))
            (when st-ht
              (maphash (lambda (k v)
                         (let ((entry (assoc k allowed :test #'string=)))
                           (when (and entry (= (cdr entry) (pg-cursor-state-id v)))
                             (let ((c (copy-pg-cursor-state v)))
                               (unless kept
                                 (setq kept (make-hash-table :test 'equal)))
                               (setf (gethash (if (stringp k) (copy-seq k) k) kept) c)))))
                       st-ht))
            (%pg-cursor-sync-cur-ht-locked db kept)
            (if kept
                (setf (gethash db *db-pg-cursor-states*) kept)
                (remhash db *db-pg-cursor-states*))
            (setf (gethash db *db-pg-cursor-savepoints*) tail))))))
  nil)

(defun pg-cursor-on-release-savepoint (db name)
  "Pop savepoint NAME (and any inner savepoints) from DB's cursor savepoint stack."
  (when (and db name)
    (with-type-catalog-lock
      (let* ((stack (gethash db *db-pg-cursor-savepoints*))
             (tail (member name stack :key #'car :test #'string=)))
        (when tail
          (let ((rest (cdr tail)))
            (if rest
                (setf (gethash db *db-pg-cursor-savepoints*) rest)
                (remhash db *db-pg-cursor-savepoints*)))))))
  nil)

(defun pg-close-all-cursors (db)
  "Close all open PostgreSQL cursors and clear cursor states and savepoints for DB."
  (when db
    (with-type-catalog-lock
      (remhash db *db-pg-cursors*)
      (remhash db *db-pg-cursor-states*)
      (remhash db *db-pg-cursor-savepoints*)))
  nil)

(defun exec-close (db stmt)
  "Execute (:close cursor-name-or-all) against *DB-PG-CURSORS*."
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message "CLOSE is only supported in PostgreSQL dialect"))
  (unless (and (consp stmt)
               (eq (first stmt) :close)
               (= (length stmt) 2))
    (error 'sql-runtime-error :code "42601"
           :message "malformed CLOSE statement"))
  (let ((target (second stmt)))
    (cond
      ((eq target :all)
       ;; SQL CLOSE ALL clears open cursors and states, preserving active
       ;; savepoint bookkeeping (unlike pg-close-all-cursors session teardown).
       (with-type-catalog-lock
         (remhash db *db-pg-cursors*)
         (remhash db *db-pg-cursor-states*))
       (make-exec-result :command-p t :tag "CLOSE CURSOR"))
      (t
       (let ((key (%pg-cursor-canon-name target)))
         (with-type-catalog-lock
           (let ((cur-ht (gethash db *db-pg-cursors*)))
             (%pg-cursor-prune-stale-states-locked db cur-ht)
             (unless (and cur-ht (nth-value 1 (gethash key cur-ht)))
               (%pg-cursor-missing-error key))
             (let ((new-cur (%copy-cursors-ht cur-ht)))
               (remhash key new-cur)
               (if (> (hash-table-count new-cur) 0)
                   (setf (gethash db *db-pg-cursors*) new-cur)
                   (remhash db *db-pg-cursors*)))
             (let ((st-ht (gethash db *db-pg-cursor-states*)))
               (when st-ht
                 (let ((new-st (%pg-cursor-copy-states-ht st-ht)))
                   (when new-st
                     (remhash key new-st)
                     ;; Rebind surviving states to copied defs in new-cur.
                     (let ((cur-after (gethash db *db-pg-cursors*)))
                       (when cur-after
                         (maphash (lambda (k v)
                                    (let ((d (gethash k cur-after)))
                                      (when d (setf (pg-cursor-state-def v) d))))
                                  new-st)))
                     (if (> (hash-table-count new-st) 0)
                         (setf (gethash db *db-pg-cursor-states*) new-st)
                         (remhash db *db-pg-cursor-states*))))))))
         (make-exec-result :command-p t :tag "CLOSE CURSOR"))))))
