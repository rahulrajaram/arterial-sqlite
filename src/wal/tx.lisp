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

#+arterial
(defun %wal-append-single-page-tx (w txid pid payload &optional dst-copy)
  "Zero-cons fast path for the 3-record autocommit WAL batch:
  (:begin txid 0 nil) (:page-after txid pid payload) (:commit txid 0 nil).
When DST-COPY is a 4 KiB octet vector, reads PAYLOAD back out of the foreign
staging buffer right after copying it in, avoiding a second foreign-write-bytes.
Returns the new LSN, or NIL if the precondition is not met."
  (let ((f (wal-file w)))
    (when (and f (asql.storage::os-fd-p f) payload)
      (let ((plen (length payload)))
        (when (and (> plen 0) (<= plen +wal-max-payload+))
          (when (and dst-copy (not (= (length dst-copy) plen)))
            (return-from %wal-append-single-page-tx nil))
          (let* ((total-bytes (+ (* 2 +wal-min-record-size+)
                                 +wal-header-size+ plen +wal-crc-size+))
                 (use-zlib (if (eq *wal-zlib-crc32-state* :ok)
                               t
                               (%wal-probe-zlib-crc32)))
                 (zsym *wal-zlib-crc32-sym*)
                 (ptr (asql.storage::%arterial-stage f total-bytes))
                 (base (arterial:foreign-address ptr))
                 (bh *wal-begin-hdr-buf*)
                 (cc *wal-crc-commit-buf*)
                 (lsn (wal-lsn w))
                 (pos (wal-pos w))
                 (need-end (+ pos total-bytes)))
            ;; Pack :begin (34B) + :page-after header (30B) -> 1 FFI copy (64B).
            (u64le-set bh +wal-off-lsn+ lsn)
            (u64le-set bh +wal-off-txid+ txid)
            (u32le-set bh +wal-off-page+ 0)
            (u32le-set bh +wal-header-size+ (%wal-crc32-s8-hdr-tail bh 0))
            (u64le-set bh (+ +wal-min-record-size+ +wal-off-lsn+) (1+ lsn))
            (u64le-set bh (+ +wal-min-record-size+ +wal-off-txid+) txid)
            (u32le-set bh (+ +wal-min-record-size+ +wal-off-page+) pid)
            (u32le-set bh (+ +wal-min-record-size+ +wal-off-len+) plen)
            (arterial:foreign-write-bytes ptr bh 0
                                          (+ +wal-min-record-size+ +wal-header-size+))
            ;; Copy payload once into foreign staging buffer at offset 64.
            (let ((pptr (arterial:make-foreign-pointer
                         (+ base +wal-min-record-size+ +wal-header-size+))))
              (arterial:foreign-write-bytes pptr payload 0 plen)
              (when (and dst-copy (= (length dst-copy) plen))
                (arterial:foreign-read-bytes pptr dst-copy 0 plen)))
            ;; CRC32 over :page-after header+payload starting at offset 34.
            (let* ((dptr (arterial:make-foreign-pointer (+ base +wal-min-record-size+)))
                   (crc-val (if use-zlib
                                (logand (arterial:foreign-call
                                         zsym :ulong
                                         :ulong 0
                                         :pointer dptr
                                         :uint (+ +wal-header-size+ plen))
                                        #xffffffff)
                                (let ((c (%wal-crc32-s8 #xffffffff bh +wal-min-record-size+ +wal-header-size+)))
                                  (setq c (%wal-crc32-s8 c payload 0 plen))
                                  (logand (logxor c #xffffffff) #xffffffff)))))
              ;; Pack :page-after CRC (4B) + :commit (34B) -> 1 FFI copy (38B).
              (u32le-set cc 0 crc-val)
              (u64le-set cc (+ +wal-crc-size+ +wal-off-lsn+) (+ lsn 2))
              (u64le-set cc (+ +wal-crc-size+ +wal-off-txid+) txid)
              (u32le-set cc (+ +wal-crc-size+ +wal-off-page+) 0)
              (u32le-set cc (+ +wal-crc-size+ +wal-header-size+)
                         (%wal-crc32-s8-hdr-tail cc +wal-crc-size+))
              (arterial:foreign-write-bytes
               (arterial:make-foreign-pointer
                (+ base +wal-min-record-size+ +wal-header-size+ plen))
               cc 0 (+ +wal-crc-size+ +wal-min-record-size+)))
            (when (> need-end (wal-size w))
              (%wal-ensure-prealloc w need-end))
            (%wal-pwrite-foreign-all (asql.storage::os-file-fd f) ptr pos total-bytes)
            (setf (wal-pos w) need-end)
            (when (> need-end (wal-size w))
              (setf (wal-size w) need-end))
            (incf (wal-unsynced w) total-bytes)
            (let ((new-lsn (+ lsn 3)))
              (setf (wal-lsn w) new-lsn)
              new-lsn)))))))

#+arterial
(defconstant +wal-row-patch-max-len+ 512)
#+arterial
(defvar *wal-row-patch-buf*
  (let ((b (make-octet-vec (+ (* 2 +wal-min-record-size+)
                              +wal-header-size+ 4 +wal-row-patch-max-len+
                              +wal-crc-size+))))
    (setf (aref b 0) (char-code #\A)
          (aref b 1) (char-code #\W)
          (aref b 2) (char-code #\A)
          (aref b 3) (char-code #\L)
          (aref b 4) +wal-version+
          (aref b +wal-off-type+) +rec-begin+
          (aref b +wal-min-record-size+) (char-code #\A)
          (aref b (+ +wal-min-record-size+ 1)) (char-code #\W)
          (aref b (+ +wal-min-record-size+ 2)) (char-code #\A)
          (aref b (+ +wal-min-record-size+ 3)) (char-code #\L)
          (aref b (+ +wal-min-record-size+ 4)) +wal-version+
          (aref b (+ +wal-min-record-size+ +wal-off-type+)) +rec-row-patch+)
    b))

#+arterial
(defun %wal-append-single-row-patch-tx (w txid pid buf patch-off patch-len)
  "Zero-cons compact WAL commit for same-size in-place row updates:
  (:begin txid 0 nil) (:row-patch txid pid [u16le off, u16le len, bytes]) (:commit txid 0 nil).
Returns the new LSN, or NIL if any precondition is not met."
  (let ((f (wal-file w)))
    (when (and f (asql.storage::os-fd-p f) buf patch-off patch-len
               (>= patch-off 0)
               (> patch-len 0)
               (<= patch-len +wal-row-patch-max-len+)
               (<= (+ patch-off patch-len) (length buf))
               (<= (+ patch-off patch-len) +page-size+))
      (let* ((plen (+ 4 patch-len))
             (patch-hdr-off +wal-min-record-size+)
             (patch-pl-off (+ patch-hdr-off +wal-header-size+))
             (patch-crc-off (+ patch-pl-off plen))
             (commit-off (+ patch-crc-off +wal-crc-size+))
             (total-bytes (+ commit-off +wal-min-record-size+))
             (rb *wal-row-patch-buf*)
             (lsn (wal-lsn w))
             (pos (wal-pos w))
             (need-end (+ pos total-bytes)))
        ;; :begin (34B) at offset 0 (magic/version/type pre-initialized).
        (u64le-set rb +wal-off-lsn+ lsn)
        (u64le-set rb +wal-off-txid+ txid)
        (u32le-set rb +wal-off-page+ 0)
        (u32le-set rb +wal-header-size+ (%wal-crc32-s8-hdr-tail rb 0))
        ;; :row-patch (30B header + 4B off/len + patch-len bytes + 4B CRC) at offset 34.
        (u64le-set rb (+ patch-hdr-off +wal-off-lsn+) (1+ lsn))
        (u64le-set rb (+ patch-hdr-off +wal-off-txid+) txid)
        (u32le-set rb (+ patch-hdr-off +wal-off-page+) pid)
        (u32le-set rb (+ patch-hdr-off +wal-off-len+) plen)
        (u16le-set rb patch-pl-off patch-off)
        (u16le-set rb (+ patch-pl-off 2) patch-len)
        (asql.storage::%copy-octets rb (+ patch-pl-off 4) buf patch-off patch-len)
        (let ((c (%wal-crc32-s8 #xffffffff rb patch-hdr-off (+ +wal-header-size+ plen))))
          (u32le-set rb patch-crc-off (logand (logxor c #xffffffff) #xffffffff)))
        ;; :commit (34B) at commit-off.
        (%wal-write-header-into rb commit-off (+ lsn 2) txid :commit 0 0)
        (u32le-set rb (+ commit-off +wal-header-size+) (%wal-crc32-s8-hdr-tail rb commit-off))
        ;; One foreign write + one pwrite.
        (let ((ptr (asql.storage::%arterial-stage f total-bytes)))
          (arterial:foreign-write-bytes ptr rb 0 total-bytes)
          (when (> need-end (wal-size w))
            (%wal-ensure-prealloc w need-end))
          (%wal-pwrite-foreign-all (asql.storage::os-file-fd f) ptr pos total-bytes))
        (setf (wal-pos w) need-end)
        (when (> need-end (wal-size w))
          (setf (wal-size w) need-end))
        (incf (wal-unsynced w) total-bytes)
        (let ((new-lsn (+ lsn 3)))
          (setf (wal-lsn w) new-lsn)
          new-lsn)))))

#+arterial
(defvar *wal-multi-patch-buf* (make-octet-vec 8192))

#+arterial
(defun %wal-append-row-patches-tx (w txid patches)
  "Compact WAL commit for multi-row same-size in-place updates:
  (:begin txid 0 nil) (:row-patch txid pid [u16le off, u16le len, bytes])* (:commit txid 0 nil).
PATCHES is a list of (pid patch-off patch-len buf).
Returns the new LSN, or NIL if any precondition is not met."
  (let ((f (wal-file w)))
    (when (and f (asql.storage::os-fd-p f) (consp patches))
      (let ((total-bytes (* 2 +wal-min-record-size+)))
        (dolist (p patches)
          (let ((patch-off (cadr p))
                (patch-len (caddr p))
                (buf (cadddr p)))
            (unless (and buf patch-off patch-len
                         (>= patch-off 0)
                         (> patch-len 0)
                         (<= patch-len +wal-row-patch-max-len+)
                         (<= (+ patch-off patch-len) (length buf))
                         (<= (+ patch-off patch-len) +page-size+))
              (return-from %wal-append-row-patches-tx nil))
            (incf total-bytes (+ +wal-min-record-size+ 4 patch-len))))
        (let* ((rb (if (<= total-bytes (length *wal-multi-patch-buf*))
                       *wal-multi-patch-buf*
                       (make-octet-vec total-bytes)))
               (lsn (wal-lsn w))
               (rec-lsn (1+ lsn))
               (off +wal-min-record-size+)
               (pos (wal-pos w))
               (need-end (+ pos total-bytes)))
          ;; :begin (34B) at offset 0.
          (%wal-write-header-into rb 0 lsn txid :begin 0 0)
          (u32le-set rb +wal-header-size+ (%wal-crc32-s8-hdr-tail rb 0))
          ;; :row-patch records.
          (dolist (p patches)
            (let* ((pid (car p))
                   (patch-off (cadr p))
                   (patch-len (caddr p))
                   (buf (cadddr p))
                   (plen (+ 4 patch-len))
                   (pl-off (+ off +wal-header-size+))
                   (crc-off (+ pl-off plen)))
              (%wal-write-header-into rb off rec-lsn txid :row-patch pid plen)
              (u16le-set rb pl-off patch-off)
              (u16le-set rb (+ pl-off 2) patch-len)
              (asql.storage::%copy-octets rb (+ pl-off 4) buf patch-off patch-len)
              (let ((c (%wal-crc32-s8 #xffffffff rb off (+ +wal-header-size+ plen))))
                (u32le-set rb crc-off (logand (logxor c #xffffffff) #xffffffff)))
              (incf off (+ +wal-header-size+ plen +wal-crc-size+))
              (incf rec-lsn)))
          ;; :commit (34B) at off.
          (%wal-write-header-into rb off rec-lsn txid :commit 0 0)
          (u32le-set rb (+ off +wal-header-size+) (%wal-crc32-s8-hdr-tail rb off))
          ;; One foreign write + one pwrite.
          (let ((ptr (asql.storage::%arterial-stage f total-bytes)))
            (arterial:foreign-write-bytes ptr rb 0 total-bytes)
            (when (> need-end (wal-size w))
              (%wal-ensure-prealloc w need-end))
            (%wal-pwrite-foreign-all (asql.storage::os-file-fd f) ptr pos total-bytes))
          (setf (wal-pos w) need-end)
          (when (> need-end (wal-size w))
            (setf (wal-size w) need-end))
          (incf (wal-unsynced w) total-bytes)
          (let ((new-lsn (1+ rec-lsn)))
            (setf (wal-lsn w) new-lsn)
            new-lsn))))))

#+arterial
(defun tx-commit-row-patches (tm touched-pages patches)
  "Compact multi-row WAL commit for same-size in-place updates.
TOUCHED-PAGES is an alist of unique (pid . buf) entries (where buf is a pinned
4 KiB page vector containing all applied patches).  PATCHES is a list of
(pid patch-off patch-len buf).
Returns TXID on success, or NIL if any precondition fails (no WAL/state mutated)."
  (when (null tm)
    (return-from tx-commit-row-patches nil))
  (let* ((wal (tx-manager-wal tm))
         (pager (tx-manager-pager tm))
         (tab (and pager (asql.storage::pg-staging pager)))
         (ctab (and pager (asql.storage::pg-committed-staging pager))))
    (when (or (null wal) (null pager) (null tab) (null ctab)
              (not (zerop (hash-table-count tab)))
              (asql.storage::pg-meta-dirty pager)
              (null patches)
              (null touched-pages))
      (return-from tx-commit-row-patches nil))
    (let ((txid (or (current-tx-id tm) (tx-allocate-id tm))))
      (unless (%wal-append-row-patches-tx wal txid patches)
        (return-from tx-commit-row-patches nil))
      (wal-sync wal)
      (crash-point "mid-flush")
      (cond
        ((not (wal-should-checkpoint-p wal))
         (dolist (tp touched-pages)
           (let ((pid (car tp))
                 (buf (cdr tp)))
             (unless (gethash pid ctab)
               (let ((copy (make-octet-vec asql.storage::+page-size+)))
                 (asql.storage::%copy-octets copy 0 buf 0 asql.storage::+page-size+)
                 (setf (gethash pid ctab) copy)))))
         (dolist (p patches)
           (let* ((pid (car p))
                  (patch-off (cadr p))
                  (patch-len (caddr p))
                  (buf (cadddr p))
                  (existing (gethash pid ctab)))
             (when existing
               (asql.storage::%copy-octets existing patch-off buf patch-off patch-len)))))
        (t
         (dolist (tp touched-pages)
           (let* ((pid (car tp))
                  (buf (cdr tp))
                  (copy (make-octet-vec asql.storage::+page-size+)))
             (asql.storage::%copy-octets copy 0 buf 0 asql.storage::+page-size+)
             (setf (gethash pid tab) copy)))
         (wal-checkpoint wal pager)))
      (setf (tx-manager-current tm) nil
            (tx-manager-active tm) nil
            (tx-manager-undo-entries tm) nil
            (tx-manager-undo-count tm) 0
            (tx-manager-savepoints tm) nil)
      txid)))

(defun tx-commit-single-frame (tm pid data dst &optional patch-off patch-len)
  "Zero-cons single-page WAL commit for autocommit in-place updates.
Caller guarantees: TM has non-nil WAL and PAGER, PAGER's pg-staging is empty,
pg-committed-staging exists, pg-meta-dirty is NIL, and DST is a fresh/recycled
4 KiB octet vector (or NIL when PATCH-OFF/PATCH-LEN are supplied, checkpoint is
not due, and PID is already present in pg-committed-staging).
Returns (values TXID OLD-CTAB) where OLD-CTAB may be recycled by the caller."
  (let* ((wal (tx-manager-wal tm))
         (pager (tx-manager-pager tm))
         (tab (asql.storage::pg-staging pager))
         (ctab (asql.storage::pg-committed-staging pager))
         (txid (or (current-tx-id tm) (tx-allocate-id tm)))
         (patched nil)
         (copied nil))
    #+arterial
    (when (and patch-off patch-len (> patch-len 0) (<= patch-len +wal-row-patch-max-len+))
      (when (%wal-append-single-row-patch-tx wal txid pid data patch-off patch-len)
        (setq patched t)))
    (unless patched
      (when (null dst)
        (setq dst (make-octet-vec asql.storage::+page-size+)))
      #+arterial
      (when (%wal-append-single-page-tx wal txid pid data dst)
        (setq copied t))
      (unless copied
        (asql.storage::%copy-octets dst 0 data 0 asql.storage::+page-size+)
        (wal-append-batch wal (list (list :begin txid 0 nil)
                                    (list :page-after txid pid dst)
                                    (list :commit txid 0 nil)))))
    (wal-sync wal)
    (crash-point "mid-flush")
    (let ((old-ctab nil))
      (cond
        ((not (wal-should-checkpoint-p wal))
         (if patched
             (let ((existing (gethash pid ctab)))
               (if existing
                   (progn
                     (asql.storage::%copy-octets existing patch-off data patch-off patch-len)
                     (setq old-ctab dst))
                   (progn
                     (when (null dst)
                       (setq dst (make-octet-vec asql.storage::+page-size+)))
                     (asql.storage::%copy-octets dst 0 data 0 asql.storage::+page-size+)
                     (setf (gethash pid ctab) dst))))
             (progn
               (setq old-ctab (gethash pid ctab))
               (setf (gethash pid ctab) dst))))
        (t
         (when patched
           (when (null dst)
             (setq dst (make-octet-vec asql.storage::+page-size+)))
           (asql.storage::%copy-octets dst 0 data 0 asql.storage::+page-size+))
         (setf (gethash pid tab) dst)
         (wal-checkpoint wal pager)
         (setq old-ctab dst)))
      (setf (tx-manager-current tm) nil
            (tx-manager-active tm) nil
            (tx-manager-undo-entries tm) nil
            (tx-manager-undo-count tm) 0
            (tx-manager-savepoints tm) nil)
      (values txid old-ctab))))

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
