(in-package #:asql.wal)
;;; Transaction manager, savepoints, and redo/undo coordination (M3).
;;;
;;; The manager owns the WAL transaction id, the page undo log and the savepoint
;;; marks of one database.  A commit performs the full write-ahead sequence:
;;;
;;;   BEGIN(tx) -> PAGE_AFTER per staged page -> COMMIT(tx)
;;;   -> fdatasync WAL  (durability: the COMMIT is acknowledged here)
;;;   -> checkpoint the data file (wal-checkpoint) -> fsync data file
;;;
;;; Because the pager stages every write until after the WAL is synced, the data
;;; file is untouched for an uncommitted transaction, so recovery only needs to
;;; redo committed PAGE_AFTER frames (and still honors any PAGE_BEFORE frames if
;;; written externally).  CL conditions/restarts integrate as ABORT-TRANSACTION
;;; (a rollback) and ROLLBACK-TO-SAVEPOINT.

(define-condition tx-error (asql-error) ()
  (:default-initargs :code "25000"))

(define-condition tx-not-active-error (tx-error) ()
  (:default-initargs :code "25P01"))

(define-condition savepoint-error (tx-error) ()
  (:default-initargs :code "3B001"))

(defstruct (tx-manager (:constructor make-tx-manager))
  wal                                   ; WAL handle (NIL = log nothing)
  pager                                 ; asql.storage pager (NIL = memory only)
  (next-tx-id 1)
  (current nil)                         ; tx id of the open transaction
  (active nil)
  (undo-entries nil)                    ; (page-id . before-image), newest first
  (undo-count 0)                        ; number of undo entries
  (savepoints nil))                     ; list of (name . undo-mark)

(defun current-tx-id (tm)
  "The open transaction's id, or NIL."
  (and tm (tx-manager-active tm) (tx-manager-current tm)))

(defun tx-allocate-id (tm)
  (let ((id (tx-manager-next-tx-id tm)))
    (setf (tx-manager-next-tx-id tm) (1+ id))
    id))

;;;; ---------------------------------------------------------------------------
;;;; Undo log
;;;; ---------------------------------------------------------------------------

(defun tx-log-undo (tm page-id before-image)
  "Remember the pre-image of PAGE-ID so the transaction can be undone."
  (when (and tm before-image)
    (let ((entry (cons page-id before-image)))
      (push entry (tx-manager-undo-entries tm))
      (incf (tx-manager-undo-count tm))))
  (values))

(defun undo-to-mark (tm mark)
  "Restore before-images logged after MARK, newest first."
  (let ((entries (tx-manager-undo-entries tm)))
    (loop while (> (tx-manager-undo-count tm) mark)
          do (let ((e (pop entries)))
               (decf (tx-manager-undo-count tm))
               (when (and e (tx-manager-pager tm))
                 (asql.storage::pager-write-disk-image
                  (tx-manager-pager tm) (car e) (cdr e)))))
    (setf (tx-manager-undo-entries tm) entries))
  (when (and tm (tx-manager-pager tm) (tx-manager-undo-count tm))
    (ignore-errors (asql.storage::pager-fsync-file (tx-manager-pager tm))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; BEGIN / COMMIT / ROLLBACK
;;;; ---------------------------------------------------------------------------

(defun begin-tx (tm)
  "Open a transaction; returns its id."
  (when (null tm)
    (return-from begin-tx nil))
  (when (tx-manager-active tm)
    (error 'tx-error :message "cannot start a transaction within a transaction"))
  (let ((id (tx-allocate-id tm)))
    (setf (tx-manager-current tm) id
          (tx-manager-active tm) t
          (tx-manager-undo-entries tm) nil
          (tx-manager-undo-count tm) 0
          (tx-manager-savepoints tm) nil)
    id))

(defun tx-commit-pages (tm)
  "Log and durably checkpoint PAGER's staged page images.  Uses the open
transaction when there is one, otherwise an implicit single-statement tx.
Returns the transaction id that was committed.

Only pages whose bytes actually changed are framed into the log: every staged
image that still matches the data file is dropped first (see
ASQL.STORAGE::PAGER-CHANGED-AFTER-IMAGES), so a commit that changed nothing appends no
record, fsyncs nothing and writes no page."
  (let* ((wal (tx-manager-wal tm))
         (pager (tx-manager-pager tm))
         (txid (or (current-tx-id tm) (tx-allocate-id tm)))
         (changed (and pager (asql.storage::pager-changed-after-images pager))))
    (when changed
      (when wal
        ;; 1. write-ahead: frame the whole transaction in one coalesced pwrite.
        ;;    Only :page-after images are needed: staging keeps the data file
        ;;    untouched until after wal-sync, so any torn batch lacking :commit
        ;;    is ignored on recovery without undo frames.
        (let ((batch (list (list :begin txid 0 nil))))
          (dolist (c changed)
            (push (list :page-after txid (car c) (cdr c)) batch))
          (push (list :commit txid 0 nil) batch)
          (wal-append-batch wal (nreverse batch)))
        ;; 2. durability point: fsync the log, then the commit is acknowledged
        (wal-sync wal)))
    ;; 3. deterministic fault hook: log durable, data pages still untouched
    (crash-point "mid-flush")
    ;; 4. defer checkpointing the data file behind the durable fsynced WAL until
    ;;    threshold, explicit checkpoint, close-db, or mid-checkpoint fault hook.
    (cond ((and wal (not (wal-should-checkpoint-p wal)))
           (when changed
             (asql.storage::pager-commit-staging pager)))
          (wal (wal-checkpoint wal pager))
          (changed (pager-sync pager)))
    txid))

(defun commit-tx (tm)
  "Commit TM: durably publish the staged pages and close the transaction."
  (when (null tm)
    (return-from commit-tx nil))
  (let ((txid (tx-commit-pages tm)))
    (setf (tx-manager-current tm) nil
          (tx-manager-active tm) nil
          (tx-manager-undo-entries tm) nil
          (tx-manager-undo-count tm) 0
          (tx-manager-savepoints tm) nil)
    txid))

(defun rollback-tx (tm)
  "Abort the open transaction: undo its page pre-images, log ABORT."
  (when (null tm)
    (return-from rollback-tx nil))
  (let ((txid (current-tx-id tm)))
    (undo-to-mark tm 0)
    (when (and (tx-manager-wal tm) txid)
      (wal-append (tx-manager-wal tm) :abort txid)
      (wal-sync (tx-manager-wal tm)))
    (setf (tx-manager-current tm) nil
          (tx-manager-active tm) nil
          (tx-manager-undo-entries tm) nil
          (tx-manager-undo-count tm) 0
          (tx-manager-savepoints tm) nil)
    txid))

;;;; ---------------------------------------------------------------------------
;;;; Savepoints
;;;; ---------------------------------------------------------------------------

(defun find-tx-savepoint (tm name)
  (dolist (sp (tx-manager-savepoints tm))
    (when (string= (car sp) name)
      (return sp))))

(defun savepoint-tx (tm name)
  "Record an undo mark NAME inside the open transaction."
  (when (null tm)
    (return-from savepoint-tx nil))
  (unless (tx-manager-active tm)
    (begin-tx tm))
  (push (cons name (tx-manager-undo-count tm)) (tx-manager-savepoints tm))
  name)

(defun release-savepoint-tx (tm name)
  "Forget NAME and every savepoint created after it."
  (when (null tm)
    (return-from release-savepoint-tx nil))
  (unless (find-tx-savepoint tm name)
    (error 'savepoint-error :message (format nil "no such savepoint: ~A" name)))
  (setf (tx-manager-savepoints tm)
        (cdr (member name (tx-manager-savepoints tm) :key #'car :test #'string=)))
  name)

(defun rollback-to-savepoint-tx (tm name)
  "Undo everything written since NAME, keeping NAME itself."
  (when (null tm)
    (return-from rollback-to-savepoint-tx nil))
  (let ((sp (find-tx-savepoint tm name)))
    (unless sp
      (error 'savepoint-error :message (format nil "no such savepoint: ~A" name)))
    (undo-to-mark tm (cdr sp))
    (setf (tx-manager-savepoints tm)
          (member name (tx-manager-savepoints tm) :key #'car :test #'string=)))
  name)

;;;; ---------------------------------------------------------------------------
;;;; CL condition / restart integration
;;;; ---------------------------------------------------------------------------

(defmacro with-tx-restarts (tm &body body)
  "Run BODY with the standard transaction restarts available: ABORT-TRANSACTION
rolls back TM, ROLLBACK-TO-SAVEPOINT unwinds to a named mark, and CONTINUE
retries the body once."
  `(block nil
     (tagbody
       retry
        (restart-case
            (return (progn ,@body))
          (abort-transaction ()
            :report "Roll back the transaction"
            (rollback-tx ,tm)
            (return nil))
          (rollback-to-savepoint (name)
            :report "Roll back to a savepoint"
            (rollback-to-savepoint-tx ,tm name)
            (go retry))
          (continue ()
            :report "Retry the operation"
            (go retry))))))

(defun call-with-tx (tm fn)
  "Call FN inside WITH-TX-RESTARTS; a failing body leaves the transaction
rolled back rather than half-applied."
  (with-tx-restarts tm
    (handler-case (funcall fn)
      (tx-abort-error (e)
        (rollback-tx tm)
        (error e)))))
