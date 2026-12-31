(in-package #:asql.exec)
;;; POSIX flock(2) transaction lock state machine (Tier B: tierb-locking-tx)
;;;
;;; Provides SQLite-style DEFERRED / IMMEDIATE / EXCLUSIVE transaction locking
;;; on top of POSIX flock(2), reusing ASQL.STORAGE's OS-FLOCK helpers and
;;; ENGINE.LISP's lock-stamp generation tracking.
;;;
;;; Two-file lock protocol (preserving full compatibility with ENGINE.LISP's
;;; existing `<db>.lock` file and external `flock(2)` lockers on `<db>.lock`):
;;;
;;;   Lock file `<db>.lock` (owned by ASQL-DB-LOCK-FILE):
;;;     - Shared  (+LOCK-SH+): held by active readers and IMMEDIATE writers.
;;;     - Exclusive (+LOCK-EX+): held by active writers upgrading to commit
;;;       and by EXCLUSIVE transactions.
;;;
;;;   Writer sidecar `<db>.wlock` (opened/closed by this module per tx):
;;;     - Exclusive (+LOCK-EX+): held by IMMEDIATE writers, EXCLUSIVE
;;;       transactions, and any tx that has passed TX-LOCK-ON-WRITE.
;;;
;;; Matrix of lock levels across concurrent processes:
;;;   Mode         | Acquired at BEGIN          | Readers | Other writers
;;;   -------------+----------------------------+---------+--------------
;;;   :deferred    | :none (no OS lock)         | allowed | allowed
;;;   :immediate   | :reserved (.wlock EX,      | allowed | BLOCKED (55P03)
;;;                |            .lock SH)       |         |
;;;   :exclusive   | :exclusive (.wlock EX,     | BLOCKED | BLOCKED (55P03)
;;;                |             .lock EX)      | (55P03) |
;;;
;;; Lock acquisition order is `.wlock` BEFORE `.lock` for :immediate, :exclusive,
;;; and :none -> :exclusive transitions (avoiding cycles between IMMEDIATE and
;;; EXCLUSIVE transactions).  Those waits share a single deadline derived from
;;; `(asql-db-busy-timeout db)` (ms) and signal SQL-RUNTIME-ERROR with SQLSTATE
;;; "55P03" on timeout.
;;;
;;; Upgrade deadlock rule (:shared -> :exclusive):
;;;   A DEFERRED transaction that already holds `.lock` SH attempts `.wlock` EX
;;;   non-blocking once and fails fast with SQLSTATE "55P03" on contention
;;;   (matching SQLite's SQLITE_BUSY upgrade-deadlock rule), avoiding full
;;;   busy_timeout ABBA stalls against IMMEDIATE, EXCLUSIVE, or another
;;;   upgrading DEFERRED transaction.  Once `.wlock` EX is acquired, upgrading
;;;   `.lock` SH -> EX waits up to the busy_timeout deadline for active readers.
;;;
;;; Optimistic staleness guard on TX-LOCK-ON-WRITE:
;;;   After acquiring `.lock` EXCLUSIVELY, the lock stamp generation is
;;;   compared against the expected generation (frozen when this tx first
;;;   locked an up-to-date snapshot, or `(asql-db-lock-gen db)` if the snapshot
;;;   was already stale at lock time).  Any mismatch releases the held tx locks
;;;   and signals SQL-RUNTIME-ERROR with SQLSTATE "40001".
;;;
;;; Exported API (Wave 3 wiring):
;;;   (tx-lock-begin db &optional mode) -> (values level stale-p)
;;;   (tx-lock-on-read db)              -> (values level stale-p)
;;;   (tx-lock-on-write db)             -> (values level stale-p)
;;;   (tx-lock-end db)                  -> (values)
;;;   (tx-lock-mode db)                 -> :deferred | :immediate | :exclusive | nil
;;;   (tx-lock-level db)                -> :none | :shared | :reserved | :exclusive | nil
;;;   (tx-lock-observed-gen db)         -> integer | nil
;;;   (tx-lock-wlock-path db-path)      -> string

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(tx-lock-begin
            tx-lock-on-read
            tx-lock-on-write
            tx-lock-end
            tx-lock-mode
            tx-lock-level
            tx-lock-observed-gen
            tx-lock-wlock-path
            tx-lock-release-cached-wlock
            tx-lock-acquire-fast-ex
            tx-lock-release-fast-ex)
          '#:asql.exec))

(defstruct tx-lock-state
  (mode :deferred)          ; :deferred | :immediate | :exclusive
  (level :none)             ; :none | :shared | :reserved | :exclusive
  (wlock-file nil)          ; os-file for <db>.wlock when held
  (wlock-cached nil)        ; T when wlock-file is owned by *tx-wlock-fds*
  (observed-gen nil))       ; frozen lock-gen once verified fresh, or NIL

;; Keyed by ASQL-DB identity; cleared unconditionally by TX-LOCK-END.
;; Avoids adding slots to ASQL-DB (keeps engine.lisp untouched in Wave 2).
(defvar *tx-lock-states* (make-hash-table :test #'eq))

;; Cached open `<db>.wlock` os-file handles keyed by ASQL-DB identity.
;; Avoids open(2)/close(2) on every autocommit write in NORMAL mode while
;; keeping full POSIX flock(2) LOCK_EX/LOCK_UN semantics on the open fd.
;; Closed and removed by TX-LOCK-RELEASE-CACHED-WLOCK (called from CLOSE-DB).
(defvar *tx-wlock-fds* (make-hash-table :test #'eq))

(defun %tx-flock (file op)
  "Fast POSIX flock(2) wrapper calling libc directly on Arterial :fd handles."
  #+arterial
  (let ((sym asql.storage::*libc-sym-flock*))
    (when (and sym (eq (asql.storage::os-file-backend file) :fd))
      (let ((fd (asql.storage::os-file-fd file)))
        (when (>= fd 0)
          (return-from %tx-flock
            (= 0 (arterial:foreign-call sym :int :int fd :int op)))))))
  (asql.storage::os-flock file op))

(defun tx-lock-release-cached-wlock (db)
  "Unlock, close, and evict DB's cached `<db>.wlock` fd handle, if any."
  (when db
    (let ((wf (gethash db *tx-wlock-fds*)))
      (when wf
        (remhash db *tx-wlock-fds*)
        (ignore-errors (%tx-flock wf asql.storage::+lock-un+))
        (ignore-errors (asql.storage::os-close wf)))))
  (values))

(defun tx-lock-wlock-path (db-path)
  "Path of the writer-reservation sidecar lock file for DB-PATH."
  (concatenate 'string db-path ".wlock"))

(defun %tx-lock-file-backed-p (db)
  "T when DB uses a real POSIX file-backed lock."
  (and db
       (stringp (asql-db-path db))
       (null (asql-db-shared db))
       (asql-db-lock-file db)
       t))

(defun %tx-lock-deadline (db)
  "Compute the internal-real-time deadline for DB's current busy_timeout."
  (let ((timeout-ms (max 0 (or (asql-db-busy-timeout db) 0))))
    (+ (get-internal-real-time)
       (floor (* timeout-ms internal-time-units-per-second) 1000))))

(defun %tx-lock-flock-wait (file lock-op deadline)
  "Acquire non-blocking flock LOCK-OP on FILE, retrying until DEADLINE.
Signals SQL-RUNTIME-ERROR 55P03 on timeout."
  (let ((op (logior lock-op asql.storage::+lock-nb+))
        (delay 0.0005))
    (loop
      (when (%tx-flock file op)
        (return t))
      (when (>= (get-internal-real-time) deadline)
        (error 'sql-runtime-error :code "55P03" :message "database is locked"))
      (sleep delay)
      (setq delay (min 0.005 (* delay 2.0))))))

(defun %tx-lock-flock-wait-db (db file lock-op)
  "Try non-blocking flock LOCK-OP once before computing busy_timeout deadline."
  (let ((op (logior lock-op asql.storage::+lock-nb+)))
    (if (%tx-flock file op)
        t
        (%tx-lock-flock-wait file lock-op (%tx-lock-deadline db)))))

(defun %tx-lock-open-wlock (db)
  "Return the cached `<db>.wlock` POSIX fd handle for DB, opening it once."
  (let ((cached (gethash db *tx-wlock-fds*)))
    (when (and cached
               (asql.storage::os-fd-p cached)
               (>= (asql.storage::os-file-fd cached) 0))
      (return-from %tx-lock-open-wlock cached)))
  (let* ((path (tx-lock-wlock-path (asql-db-path db)))
         (wf (asql.storage::os-open path)))
    (unless (and wf (asql.storage::os-fd-p wf))
      (when wf (ignore-errors (asql.storage::os-close wf)))
      (error 'io-error :message (format nil "cannot open writer lock file ~A" path)))
    (setf (gethash db *tx-wlock-fds*) wf)
    wf))

(defun %tx-lock-close-wlock (st)
  "Unlock ST's writer sidecar lock file if held.
Keeps cached `<db>.wlock` fds open across transactions (they are closed on CLOSE-DB)."
  (let ((wf (tx-lock-state-wlock-file st)))
    (when wf
      #+arterial
      (let ((sym asql.storage::*libc-sym-flock*))
        (if (and sym (eq (asql.storage::os-file-backend wf) :fd))
            (let ((fd (asql.storage::os-file-fd wf)))
              (when (>= fd 0)
                (arterial:foreign-call sym :int :int fd :int asql.storage::+lock-un+)))
            (ignore-errors (%tx-flock wf asql.storage::+lock-un+))))
      #-arterial
      (ignore-errors (%tx-flock wf asql.storage::+lock-un+))
      (unless (tx-lock-state-wlock-cached st)
        (ignore-errors (asql.storage::os-close wf)))
      (setf (tx-lock-state-wlock-file st) nil
            (tx-lock-state-wlock-cached st) nil)))
  (values))

(defun %tx-lock-unlock-main (db)
  "Release any flock held on DB's main `<db>.lock` file."
  (let ((lf (and db (asql-db-lock-file db))))
    (when lf
      #+arterial
      (let ((sym asql.storage::*libc-sym-flock*))
        (if (and sym (eq (asql.storage::os-file-backend lf) :fd))
            (let ((fd (asql.storage::os-file-fd lf)))
              (when (>= fd 0)
                (arterial:foreign-call sym :int :int fd :int asql.storage::+lock-un+)))
            (ignore-errors (%tx-flock lf asql.storage::+lock-un+))))
      #-arterial
      (ignore-errors (%tx-flock lf asql.storage::+lock-un+))))
  (values))

#+arterial
(defparameter *tx-lock-ex-nb-op* (logior asql.storage::+lock-ex+ asql.storage::+lock-nb+))

(defun tx-lock-acquire-fast-ex (db lf)
  "Fast autocommit exclusive lock acquire (.wlock EX then .lock EX) without
allocating a TX-LOCK-STATE struct or inserting into *TX-LOCK-STATES*.
Caller must guarantee DB is file-backed and has no active *TX-LOCK-STATES* entry.
Returns (values wf stale-p) where WF is the cached `<db>.wlock` os-file handle."
  (let ((wf (%tx-lock-open-wlock db)))
    #+arterial
    (let ((sym asql.storage::*libc-sym-flock*)
          (ex-nb *tx-lock-ex-nb-op*)
          (un-op asql.storage::+lock-un+))
      (when (and sym
                 (eq (asql.storage::os-file-backend wf) :fd)
                 (eq (asql.storage::os-file-backend lf) :fd))
        (let ((wfd (asql.storage::os-file-fd wf))
              (lfd (asql.storage::os-file-fd lf)))
          (when (and (>= wfd 0) (>= lfd 0))
            (unless (= 0 (arterial:foreign-call sym :int :int wfd :int ex-nb))
              (%tx-lock-flock-wait wf asql.storage::+lock-ex+ (%tx-lock-deadline db)))
            (let ((got-lf nil))
              (unwind-protect
                   (progn
                     (unless (= 0 (arterial:foreign-call sym :int :int lfd :int ex-nb))
                       (%tx-lock-flock-wait lf asql.storage::+lock-ex+ (%tx-lock-deadline db)))
                     (setq got-lf t))
                (unless got-lf
                  (arterial:foreign-call sym :int :int wfd :int un-op))))
            (let ((g (%db-read-lock-gen-fast db lf))
                  (cur (or (asql-db-lock-gen db) 0)))
              (return-from tx-lock-acquire-fast-ex (values wf (/= g cur))))))))
    (%tx-lock-flock-wait-db db wf asql.storage::+lock-ex+)
    (let ((got-lf nil))
      (unwind-protect
           (progn
             (%tx-lock-flock-wait-db db lf asql.storage::+lock-ex+)
             (setq got-lf t))
        (unless got-lf
          (ignore-errors (%tx-flock wf asql.storage::+lock-un+)))))
    (let ((g (%db-read-lock-gen-fast db lf))
          (cur (or (asql-db-lock-gen db) 0)))
      (values wf (/= g cur)))))

(defun tx-lock-release-fast-ex (lf wf)
  "Release locks acquired by TX-LOCK-ACQUIRE-FAST-EX (.lock then .wlock)."
  #+arterial
  (let ((sym asql.storage::*libc-sym-flock*)
        (un-op asql.storage::+lock-un+))
    (when (and sym
               lf (eq (asql.storage::os-file-backend lf) :fd)
               wf (eq (asql.storage::os-file-backend wf) :fd))
      (let ((lfd (asql.storage::os-file-fd lf))
            (wfd (asql.storage::os-file-fd wf)))
        (when (and (>= lfd 0) (>= wfd 0))
          (arterial:foreign-call sym :int :int lfd :int un-op)
          (arterial:foreign-call sym :int :int wfd :int un-op)
          (return-from tx-lock-release-fast-ex (values))))))
  (when lf
    (ignore-errors (%tx-flock lf asql.storage::+lock-un+)))
  (when wf
    (ignore-errors (%tx-flock wf asql.storage::+lock-un+)))
  (values))

(defun %tx-lock-validate-mode (mode)
  (unless (member mode '(:deferred :immediate :exclusive) :test #'eq)
    (error 'sql-runtime-error :code "22023"
           :message (format nil "invalid transaction mode: ~S" mode)))
  mode)

(defun %tx-lock-check-stamp (db st)
  "Read disk lock-gen and update ST-OBSERVED-GEN if DB matches disk.
Returns T when disk generation differs from `(asql-db-lock-gen db)`."
  (let ((g (%db-read-lock-gen-fast db (asql-db-lock-file db)))
        (cur (or (asql-db-lock-gen db) 0)))
    (if (= g cur)
        (progn
          (setf (tx-lock-state-observed-gen st) cur)
          nil)
        t)))

(defun %tx-lock-try-restore-sh (lf)
  "Best-effort re-acquisition of LOCK_SH after a failed Linux flock conversion."
  (ignore-errors
    (asql.storage::os-flock lf (logior asql.storage::+lock-sh+
                                       asql.storage::+lock-nb+))))

(defun tx-lock-mode (db)
  "Return the active transaction lock mode for DB, or NIL if none."
  (let ((st (and db (gethash db *tx-lock-states*))))
    (and st (tx-lock-state-mode st))))

(defun tx-lock-level (db)
  "Return the currently held lock level for DB, or NIL if no tx lock state."
  (let ((st (and db (gethash db *tx-lock-states*))))
    (and st (tx-lock-state-level st))))

(defun tx-lock-observed-gen (db)
  "Return the verified lock-gen observed by DB's active transaction, or NIL."
  (let ((st (and db (gethash db *tx-lock-states*))))
    (and st (tx-lock-state-observed-gen st))))

(defun tx-lock-end (db)
  "Idempotently release all POSIX flock(2) transaction locks held by DB."
  (when db
    (let ((st (gethash db *tx-lock-states*)))
      (when st
        (let ((lvl (tx-lock-state-level st)))
          (when (not (eq lvl :none))
            (%tx-lock-unlock-main db)))
        (%tx-lock-close-wlock st)
        (remhash db *tx-lock-states*))))
  (values))

(defun tx-lock-begin (db &optional (mode :deferred))
  "Begin a transaction lock scope on DB with MODE (:deferred/:immediate/:exclusive).
Returns (values level stale-p).  Safe no-op returning (values :none nil) on
:memory: databases or isolated session views."
  (%tx-lock-validate-mode mode)
  (unless (%tx-lock-file-backed-p db)
    (return-from tx-lock-begin (values :none nil)))
  (when (gethash db *tx-lock-states*)
    (error 'sql-runtime-error :code "25001"
           :message "cannot start a transaction within a transaction"))
  (let ((st (make-tx-lock-state :mode mode :level :none)))
    (setf (gethash db *tx-lock-states*) st)
    (cond
      ((eq mode :deferred)
       (values :none nil))
      ((eq mode :immediate)
       (let ((lf (asql-db-lock-file db))
             (ok nil))
         (unwind-protect
              (progn
                (let ((wf (%tx-lock-open-wlock db)))
                  (setf (tx-lock-state-wlock-file st) wf
                        (tx-lock-state-wlock-cached st) t)
                  (%tx-lock-flock-wait-db db wf asql.storage::+lock-ex+))
                (%tx-lock-flock-wait-db db lf asql.storage::+lock-sh+)
                (setf (tx-lock-state-level st) :reserved)
                (setq ok t))
           (unless ok
             (tx-lock-end db)))
         (values :reserved (%tx-lock-check-stamp db st))))
      ((eq mode :exclusive)
       (let ((lf (asql-db-lock-file db))
             (ok nil))
         (unwind-protect
              (progn
                (let ((wf (%tx-lock-open-wlock db)))
                  (setf (tx-lock-state-wlock-file st) wf
                        (tx-lock-state-wlock-cached st) t)
                  (%tx-lock-flock-wait-db db wf asql.storage::+lock-ex+))
                (%tx-lock-flock-wait-db db lf asql.storage::+lock-ex+)
                (setf (tx-lock-state-level st) :exclusive)
                (setq ok t))
           (unless ok
             (tx-lock-end db)))
         (values :exclusive (%tx-lock-check-stamp db st)))))))

(defun tx-lock-on-read (db)
  "Ensure DB holds at least a shared read lock for the current transaction.
DEFERRED transactions acquire LOCK_SH on first read.  Returns (values level stale-p)."
  (unless (%tx-lock-file-backed-p db)
    (return-from tx-lock-on-read (values :none nil)))
  (let ((st (gethash db *tx-lock-states*))
        (created nil))
    (unless st
      (setq st (make-tx-lock-state :mode :deferred :level :none)
            created t)
      (setf (gethash db *tx-lock-states*) st))
    (let ((lvl (tx-lock-state-level st)))
      (unless (eq lvl :none)
        (return-from tx-lock-on-read (values lvl nil)))
      (let ((lf (asql-db-lock-file db))
            (ok nil))
        (unwind-protect
             (progn
               (%tx-lock-flock-wait-db db lf asql.storage::+lock-sh+)
               (setf (tx-lock-state-level st) :shared)
               (setq ok t))
          (when (and (not ok) created)
            (remhash db *tx-lock-states*)))
        (values :shared (%tx-lock-check-stamp db st))))))

(defun tx-lock-on-write (db)
  "Upgrade DB to a full exclusive write lock and verify lock-gen freshness.
Honors busy_timeout (55P03 on timeout).  If another writer committed a newer
lock-gen, releases held tx locks and signals SQL-RUNTIME-ERROR 40001.
Returns (values :exclusive nil) on success (or (values :none nil) on :memory:)."
  (unless (%tx-lock-file-backed-p db)
    (return-from tx-lock-on-write (values :none nil)))
  (let ((st (gethash db *tx-lock-states*))
        (created nil))
    (unless st
      (setq st (make-tx-lock-state :mode :deferred :level :none)
            created t)
      (setf (gethash db *tx-lock-states*) st))
    (let ((lvl (tx-lock-state-level st))
          (lf (asql-db-lock-file db)))
      (cond
        ((eq lvl :none)
         (let ((ok nil))
           (unwind-protect
                (progn
                  (let ((wf (%tx-lock-open-wlock db)))
                    (setf (tx-lock-state-wlock-file st) wf
                          (tx-lock-state-wlock-cached st) t)
                    (%tx-lock-flock-wait-db db wf asql.storage::+lock-ex+))
                  (%tx-lock-flock-wait-db db lf asql.storage::+lock-ex+)
                  (setf (tx-lock-state-level st) :exclusive)
                  (setq ok t))
             (unless ok
               (%tx-lock-close-wlock st)
               (when created
                 (remhash db *tx-lock-states*))))))
        ((eq lvl :shared)
         (let ((wf (tx-lock-state-wlock-file st))
               (got-wlock nil)
               (attempted-lf-upgrade nil)
               (ok nil))
           (unwind-protect
                (progn
                  (unless wf
                    (setq wf (%tx-lock-open-wlock db))
                    (setf (tx-lock-state-wlock-file st) wf
                          (tx-lock-state-wlock-cached st) t
                          got-wlock t))
                  ;; Fail fast on .wlock contention to match SQLite's SQLITE_BUSY
                  ;; upgrade-deadlock rule instead of stalling for busy_timeout.
                  (when got-wlock
                    (unless (%tx-flock
                             wf
                             (logior asql.storage::+lock-ex+ asql.storage::+lock-nb+))
                      (error 'sql-runtime-error :code "55P03" :message "database is locked")))
                  (setq attempted-lf-upgrade t)
                  (%tx-lock-flock-wait-db db lf asql.storage::+lock-ex+)
                  (setf (tx-lock-state-level st) :exclusive)
                  (setq ok t))
             (unless ok
               (when got-wlock
                 (%tx-lock-close-wlock st))
               (when attempted-lf-upgrade
                 (unless (%tx-lock-try-restore-sh lf)
                   (%tx-lock-close-wlock st)
                   (setf (tx-lock-state-level st) :none)))))))
        ((eq lvl :reserved)
         (let ((ok nil))
           (unwind-protect
                (progn
                  (%tx-lock-flock-wait-db db lf asql.storage::+lock-ex+)
                  (setf (tx-lock-state-level st) :exclusive)
                  (setq ok t))
             (unless ok
               ;; Keep .wlock (this tx is still IMMEDIATE); restore .lock SH if
               ;; a failed Linux flock conversion dropped it.  If restoring SH
               ;; fails, release .wlock too so level=:none never leaks .wlock.
               (unless (%tx-lock-try-restore-sh lf)
                 (%tx-lock-close-wlock st)
                 (setf (tx-lock-state-level st) :none))))))
        ((eq lvl :exclusive)
         nil))
      ;; Verify lock-gen freshness under the exclusive lock.
      (let ((g (%db-read-lock-gen-fast db lf))
            (expected (or (tx-lock-state-observed-gen st)
                          (asql-db-lock-gen db)
                          0)))
        (when (/= g expected)
          (tx-lock-end db)
          (error 'sql-runtime-error :code "40001"
                 :message "database changed by another process during transaction"))
        (setf (tx-lock-state-observed-gen st) g))
      (values :exclusive nil))))
