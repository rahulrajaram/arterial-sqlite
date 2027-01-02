(in-package #:asql.exec)

;;;; ===========================================================================
;;;; Wave 57 S274: PostgreSQL Cursor Execution (FETCH / MOVE / CLOSE)
;;;; ===========================================================================
;;;; Reads `*db-pg-cursors*' (populated by DECLARE CURSOR in engine-ddl-core)
;;;; and maintains lazy materialized rows + cursor position in a separate weak
;;;; map `*db-pg-cursor-states*' so `pg-cursor-def' remains untouched.
;;;; Matches PostgreSQL 17.12 cursor positioning, tags, and SQLSTATEs.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(exec-fetch exec-move exec-close pg-close-all-cursors) :asql.exec))

(defvar *db-pg-cursor-states* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(canon-cursor-name -> PG-CURSOR-STATE).")

(defstruct pg-cursor-state
  (def nil)
  (hold-p nil)
  (options nil)
  (query nil)
  (tx-active-p nil)
  (columns nil)
  (rows #() :type vector)
  (pos -1 :type integer))

(defun %pg-cursor-canon-name (raw-name)
  "Trim and lowercase RAW-NAME, or signal 42601 when empty/non-string."
  (unless (and (stringp raw-name) (> (length (pg-trim-ws raw-name)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "cursor name must be a non-empty string"))
  (string-downcase (pg-trim-ws raw-name)))

(defun %pg-cursor-missing-error (name)
  (error 'sql-runtime-error :code "34000"
         :message (format nil "cursor \"~A\" does not exist" name)))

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

(defun %pg-cursor-state-matches-p (db st cur-def)
  "Return T when cached state ST belongs to live cursor definition CUR-DEF.
Non-HOLD cursors require exact EQ identity on PG-CURSOR-DEF (so CLOSE,
COMMIT, or ROLLBACK + re-DECLARE invalidates stale state).  WITH HOLD cursors
are copied by %pg-ddl-side-tx-commit when COMMIT ends the transaction, so we
rebind them when hold-p, transition tx-active T -> NIL, and query/options
all match."
  (and st
       (or (eq (pg-cursor-state-def st) cur-def)
           (and (pg-cursor-state-hold-p st)
                (%pg-w56-cursor-hold-p (pg-cursor-def-options cur-def))
                (pg-cursor-state-tx-active-p st)
                (not (asql-db-tx-active db))
                (equalp (pg-cursor-state-options st) (pg-cursor-def-options cur-def))
                (equalp (pg-cursor-state-query st) (pg-cursor-def-query cur-def))))))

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

(defun %pg-cursor-check-scroll (cur-def op arg)
  "Reject backward/random positioning when cursor was declared NO SCROLL."
  (let ((opts (pg-cursor-def-options cur-def)))
    (when (and (getf opts :no-scroll)
               (not (getf opts :scroll))
               (or (member op '(:first :last :absolute :step-backward))
                   (and (eq op :relative) (< arg 0))))
      (error 'sql-runtime-error :code "55000"
             :message "cursor can only scan forward"))))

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

(defun %pg-cursor-materialize (db cur-def params)
  "Execute CUR-DEF's query and return a fresh PG-CURSOR-STATE positioned at -1."
  (let* ((query (pg-cursor-def-query cur-def))
         (res (exec-statement-1 db query params))
         (cols (copy-list (exec-result-columns res)))
         (row-list (exec-result-rows res))
         (nrows (length row-list))
         (rows-vec (make-array nrows)))
    (loop for r in row-list
          for i from 0
          do (setf (svref rows-vec i) r))
    (make-pg-cursor-state
     :def cur-def
     :hold-p (%pg-w56-cursor-hold-p (pg-cursor-def-options cur-def))
     :options (%pg-w55-deep-copy-value (pg-cursor-def-options cur-def))
     :query (%pg-w55-deep-copy-value query)
     :tx-active-p (and (asql-db-tx-active db) t)
     :columns cols
     :rows rows-vec
     :pos -1)))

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
           (existing-state nil))
      (with-type-catalog-lock
        (let ((cur-ht (gethash db *db-pg-cursors*)))
          (%pg-cursor-prune-stale-states-locked db cur-ht)
          (setq cur-def (and cur-ht (gethash key cur-ht)))
          (unless cur-def
            (%pg-cursor-missing-error key))
          (let* ((st-ht (gethash db *db-pg-cursor-states*))
                 (st (and st-ht (gethash key st-ht))))
            (when (%pg-cursor-state-matches-p db st cur-def)
              (setq existing-state (copy-pg-cursor-state st))))))
      (%pg-cursor-check-scroll cur-def op arg)
      ;; Materialize outside WITH-TYPE-CATALOG-LOCK so query execution cannot deadlock.
      (let ((base-state (or existing-state
                            (%pg-cursor-materialize db cur-def params))))
        (multiple-value-bind (new-pos moved-count fetched-rows)
            (%pg-cursor-step (pg-cursor-state-rows base-state)
                             (pg-cursor-state-pos base-state)
                             op arg collect-p)
          (let ((new-state (copy-pg-cursor-state base-state)))
            (setf (pg-cursor-state-def new-state) cur-def
                  (pg-cursor-state-tx-active-p new-state) (and (asql-db-tx-active db) t)
                  (pg-cursor-state-pos new-state) new-pos)
            (with-type-catalog-lock
              (let ((cur-ht (gethash db *db-pg-cursors*)))
                (%pg-cursor-prune-stale-states-locked db cur-ht)
                (let ((live-def (and cur-ht (gethash key cur-ht))))
                  (unless (and live-def (eq live-def cur-def))
                    (%pg-cursor-missing-error key))
                  (let ((st-ht (or (%pg-cursor-copy-states-ht
                                    (gethash db *db-pg-cursor-states*))
                                   (make-hash-table :test 'equal))))
                    (setf (gethash (copy-seq key) st-ht) new-state
                          (gethash db *db-pg-cursor-states*) st-ht))))))
          (if collect-p
              (make-exec-result :columns (copy-list (pg-cursor-state-columns base-state))
                                :rows fetched-rows
                                :command-p t
                                :tag (format nil "FETCH ~D" moved-count))
              (make-exec-result :command-p t
                                :tag (format nil "MOVE ~D" moved-count))))))))

(defun exec-fetch (db stmt params)
  "Execute (:fetch dir count cursor-name) against *DB-PG-CURSORS*."
  (%pg-cursor-exec-move-or-fetch db stmt params t))

(defun exec-move (db stmt params)
  "Execute (:move dir count cursor-name) against *DB-PG-CURSORS*."
  (%pg-cursor-exec-move-or-fetch db stmt params nil))

(defun pg-close-all-cursors (db)
  "Close all open PostgreSQL cursors and clear cursor states for DB."
  (when db
    (with-type-catalog-lock
      (remhash db *db-pg-cursors*)
      (remhash db *db-pg-cursor-states*)))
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
       (pg-close-all-cursors db)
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
               (when (and st-ht (nth-value 1 (gethash key st-ht)))
                 (let ((new-st (%pg-cursor-copy-states-ht st-ht)))
                   (remhash key new-st)
                   (if (> (hash-table-count new-st) 0)
                       (setf (gethash db *db-pg-cursor-states*) new-st)
                       (remhash db *db-pg-cursor-states*)))))))
         (make-exec-result :command-p t :tag "CLOSE CURSOR"))))))
