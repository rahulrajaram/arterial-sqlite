(in-package #:asql.wal)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(wal-max-txid
            wal-acquire-read-mark
            wal-release-read-mark
            wal-min-read-mark)))
;;; CRC32-protected Write-Ahead Log (M3) -- see SPEC.md section 3.
;;;
;;; A separate <db>.wal file holds a sequence of self-describing frames.  Every
;;; integer is little-endian:
;;;
;;;   0..3    magic "AWAL"
;;;   4       version (u8) = 1
;;;   5..12   LSN (u64)
;;;   13..20  tx_id (u64)
;;;   21      record type (u8): BEGIN/PAGE_BEFORE/PAGE_AFTER/COMMIT/ABORT/CHECKPOINT/ROW_PATCH
;;;   22..25  page_id (u32)
;;;   26..29  payload_len (u32)
;;;   30..    payload bytes
;;;   +0..+3  CRC32 (u32) over header+payload
;;;
;;; Scanning rules (wal-recover):
;;;   * a partial frame at EOF (crash mid-write) is ignored -- the bytes are
;;;     below the minimum frame size or the declared payload does not fit;
;;;   * a checksum mismatch, a bad magic, a bad version or an absurd payload
;;;     length inside a complete frame signals ASQL.UTIL:WAL-CORRUPT-ERROR
;;;     loudly: the log must never be silently misread.

;;;; ---------------------------------------------------------------------------
;;;; Fault injection (ASQL_CRASH_POINT)
;;;; ---------------------------------------------------------------------------

(defvar *crash-point-reached* nil)
(defvar *crash-point-name* :unknown)

(defun crash-point-configured ()
  "The ASQL_CRASH_POINT fault hook name, or NIL."
  (when (eq *crash-point-name* :unknown)
    (setq *crash-point-name*
          (let ((v (get-env "ASQL_CRASH_POINT")))
            (when (and v (> (length (string-trim-ws v)) 0))
              (string-trim-ws v)))))
  *crash-point-name*)

(defun crash-point (name)
  "Deterministic fault hook for the SIGKILL crash tests.  When NAME matches
ASQL_CRASH_POINT, announce CRASH_READY on stdout and park the process until the
parent delivers SIGKILL.  Never returns."
  (when (and (not *crash-point-reached*)
             (let ((cp (crash-point-configured)))
               (and cp (string= cp name))))
    (setq *crash-point-reached* t)
    (ignore-errors
     (format *standard-output* "CRASH_READY ~A~%" name)
     (finish-output *standard-output*))
    ;; Park forever; sweep up any CL error so nothing unwinds and SIGSEGVs.
    (loop (handler-case (sleep 1) (error () nil)))))

;;;; ---------------------------------------------------------------------------
;;;; Frame layout
;;;; ---------------------------------------------------------------------------

(defconstant +wal-off-magic+ 0)
(defconstant +wal-off-version+ 4)
(defconstant +wal-off-lsn+ 5)
(defconstant +wal-off-txid+ 13)
(defconstant +wal-off-type+ 21)
(defconstant +wal-off-page+ 22)
(defconstant +wal-off-len+ 26)
(defconstant +wal-header-size+ 30)
(defconstant +wal-crc-size+ 4)
(defconstant +wal-min-record-size+ (+ +wal-header-size+ +wal-crc-size+))
(defconstant +wal-max-payload+ 65536)
(defconstant +wal-version+ 1)

(defconstant +rec-begin+ 1)
(defconstant +rec-page-before+ 2)
(defconstant +rec-page-after+ 3)
(defconstant +rec-commit+ 4)
(defconstant +rec-abort+ 5)
(defconstant +rec-checkpoint+ 6)
(defconstant +rec-row-patch+ 7)

;;; Checkpoint the data file automatically once the WAL reaches this size.
;;; Smaller commits stay durable in the fsynced WAL (1 fsync per COMMIT) and
;;; are checkpointed lazily on threshold, explicit checkpoint, or close-db.
(defparameter *wal-checkpoint-bytes* (* 1 1024 1024))

;;; Retire the log (truncate it back to zero) once it grows past this size and
;;; the data file has been checkpointed.
(defparameter *wal-retire-bytes* (* 4 1024 1024))

;;; Dynamic per-DB overrides bound by PERSIST-DB when Tier-B PRAGMAs are loaded.
;;; *WAL-CHECKPOINT-BYTES-OVERRIDE*:
;;;   NIL -> fall back to *WAL-CHECKPOINT-BYTES*
;;;   0   -> disable automatic checkpointing
;;;   >0  -> checkpoint once WAL-POS >= value (bytes)
;;; *WAL-RETIRE-BYTES-OVERRIDE*:
;;;   NIL -> fall back to *WAL-RETIRE-BYTES*
;;;   >=0 -> retire/truncate WAL once checkpointed and WAL-POS > value (bytes)
(defvar *wal-checkpoint-bytes-override* nil)
(defvar *wal-retire-bytes-override* nil)

(defun wal-should-checkpoint-p (w)
  "T when a commit must checkpoint immediately rather than deferring to threshold/close."
  (or (null w)
      (let ((cp (crash-point-configured)))
        (and cp (string= cp "mid-checkpoint")))
      (let ((lim (if *wal-checkpoint-bytes-override*
                     *wal-checkpoint-bytes-override*
                     *wal-checkpoint-bytes*)))
        (and (integerp lim) (> lim 0)
             (let* ((pos (max 0 (wal-pos w)))
                    (lcp (wal-last-checkpoint-pos w)))
               (when (or (< lcp 0) (> lcp pos))
                 (setf lcp 0
                       (wal-last-checkpoint-pos w) 0))
               (>= (- pos lcp) lim))))))

;;;; ---------------------------------------------------------------------------
;;;; POSIX primitives (borrowed from the storage layer's OS wrapper)
;;;; ---------------------------------------------------------------------------

(defun wal-open-file (path) (asql.storage::os-open path))
(defun wal-read-file (f buf off n) (asql.storage::os-pread f buf off n))
(defun wal-write-file (f buf off n) (asql.storage::os-pwrite f buf off n))
(defun wal-fsync-file (f) (asql.storage::os-fsync f))
(defun wal-fdatasync-file (f) (asql.storage::os-fdatasync f))
(defun wal-truncate-file (f len) (asql.storage::os-ftruncate f len))
(defun wal-close-file (f) (asql.storage::os-close f))

(defun wal-type-code (type)
  (case type
    (:begin +rec-begin+)
    (:page-before +rec-page-before+)
    (:page-after +rec-page-after+)
    (:commit +rec-commit+)
    (:abort +rec-abort+)
    (:checkpoint +rec-checkpoint+)
    (:row-patch +rec-row-patch+)
    (t (error 'sql-unsupported-error
              :message (format nil "unknown WAL record type ~S" type)))))

(defun wal-type-from-code (code offset)
  (cond ((= code +rec-begin+) :begin)
        ((= code +rec-page-before+) :page-before)
        ((= code +rec-page-after+) :page-after)
        ((= code +rec-commit+) :commit)
        ((= code +rec-abort+) :abort)
        ((= code +rec-checkpoint+) :checkpoint)
        ((= code +rec-row-patch+) :row-patch)
        (t (wal-corrupt "unknown WAL record type ~D at offset ~D" code offset))))

(defun wal-corrupt (control &rest args)
  (error 'wal-corrupt-error :message (apply #'format nil control args)))

(defun octets-equal-p (a b &optional (n (length a)))
  "T when the first N octets of A and B agree."
  (and (= (length a) (length b))
       (dotimes (i n t)
         (unless (= (aref a i) (aref b i))
           (return-from octets-equal-p nil)))))

(defparameter *wal-crc32-t0* asql.util::*crc32-table*)

(defun %build-wal-crc32-slice-table (prev)
  (let ((tab (make-array 256)))
    (dotimes (i 256 tab)
      (let ((c (svref prev i)))
        (setf (svref tab i)
              (logxor (ash c -8)
                      (svref *wal-crc32-t0* (logand c #xff))))))))

(defparameter *wal-crc32-t1* (%build-wal-crc32-slice-table *wal-crc32-t0*))
(defparameter *wal-crc32-t2* (%build-wal-crc32-slice-table *wal-crc32-t1*))
(defparameter *wal-crc32-t3* (%build-wal-crc32-slice-table *wal-crc32-t2*))
(defparameter *wal-crc32-t4* (%build-wal-crc32-slice-table *wal-crc32-t3*))
(defparameter *wal-crc32-t5* (%build-wal-crc32-slice-table *wal-crc32-t4*))
(defparameter *wal-crc32-t6* (%build-wal-crc32-slice-table *wal-crc32-t5*))
(defparameter *wal-crc32-t7* (%build-wal-crc32-slice-table *wal-crc32-t6*))

(defun %wal-crc32-s8 (crc src sstart n)
  "Fold N octets from SRC[SSTART..SSTART+N) into running CRC32 state CRC using slicing-by-8."
  (let ((c (logand crc #xffffffff))
        (t0 *wal-crc32-t0*)
        (t1 *wal-crc32-t1*)
        (t2 *wal-crc32-t2*)
        (t3 *wal-crc32-t3*)
        (t4 *wal-crc32-t4*)
        (t5 *wal-crc32-t5*)
        (t6 *wal-crc32-t6*)
        (t7 *wal-crc32-t7*)
        (s sstart)
        (end (+ sstart n)))
    (loop while (<= (+ s 8) end) do
      (let* ((x0 (logxor (svref t7 (logand (logxor c (aref src s)) #xff))
                         (svref t6 (logand (logxor (ash c -8) (aref src (+ s 1))) #xff))))
             (x1 (logxor (svref t5 (logand (logxor (ash c -16) (aref src (+ s 2))) #xff))
                         (svref t4 (logand (logxor (ash c -24) (aref src (+ s 3))) #xff))))
             (x2 (logxor (svref t3 (aref src (+ s 4)))
                         (svref t2 (aref src (+ s 5)))))
             (x3 (logxor (svref t1 (aref src (+ s 6)))
                         (svref t0 (aref src (+ s 7))))))
        (setq c (logxor (logxor x0 x1) (logxor x2 x3))))
      (incf s 8))
    (loop while (< s end) do
      (let ((b (aref src s)))
        (setq c (logxor (svref t0 (logand (logxor c b) #xff)) (ash c -8))))
      (incf s))
    c))

(defvar *wal-hdr-buf* (let ((b (make-octet-vec +wal-header-size+)))
                        (setf (aref b 0) (char-code #\A)
                              (aref b 1) (char-code #\W)
                              (aref b 2) (char-code #\A)
                              (aref b 3) (char-code #\L)
                              (aref b 4) +wal-version+)
                        b))
(defvar *wal-ctrl-buf* (let ((b (make-octet-vec +wal-min-record-size+)))
                         (setf (aref b 0) (char-code #\A)
                               (aref b 1) (char-code #\W)
                               (aref b 2) (char-code #\A)
                               (aref b 3) (char-code #\L)
                               (aref b 4) +wal-version+)
                         b))
(defvar *wal-crc-buf* (make-octet-vec +wal-crc-size+))
;;; Pre-initialized staging slices for the 3-record autocommit fast path:
;;;   *wal-begin-hdr-buf*  (64B): :begin header+CRC (0..34) + :page-after header (34..64)
;;;   *wal-crc-commit-buf* (38B): :page-after CRC (0..4)    + :commit header+CRC (4..38)
(defvar *wal-begin-hdr-buf*
  (let ((b (make-octet-vec (+ +wal-min-record-size+ +wal-header-size+))))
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
          (aref b (+ +wal-min-record-size+ +wal-off-type+)) +rec-page-after+)
    b))
(defvar *wal-crc-commit-buf*
  (let ((b (make-octet-vec (+ +wal-crc-size+ +wal-min-record-size+))))
    (setf (aref b +wal-crc-size+) (char-code #\A)
          (aref b (+ +wal-crc-size+ 1)) (char-code #\W)
          (aref b (+ +wal-crc-size+ 2)) (char-code #\A)
          (aref b (+ +wal-crc-size+ 3)) (char-code #\L)
          (aref b (+ +wal-crc-size+ 4)) +wal-version+
          (aref b (+ +wal-crc-size+ +wal-off-type+)) +rec-commit+)
    b))
(defparameter *wal-magic-crc32*
  (%wal-crc32-s8 #xffffffff *wal-hdr-buf* 0 5))

(defun %wal-crc32-s8-hdr-tail (buf off)
  "Compute finalized IEEE 802.3 CRC32 of a 30-byte WAL header at BUF[OFF..OFF+30)
whose bytes 0..4 are the constant \"AWAL\\x01\" prefix.
Uses 4-table slicing-by-4 with binary LOGXOR (measured ~14% faster than 8-table
unrolled slicing-by-8 on Arterial c56 for the fixed 25-byte tail)."
  (let ((c *wal-magic-crc32*)
        (t0 *wal-crc32-t0*)
        (t1 *wal-crc32-t1*)
        (t2 *wal-crc32-t2*)
        (t3 *wal-crc32-t3*)
        (s (+ off 5)))
    ;; Bytes 5..28 (6 x 4B: LSN u64, tx_id u64, rtype u8, page_id u32, payload_len bytes 0..2)
    (dotimes (i 6)
      (let* ((x0 (logxor (svref t3 (logand (logxor c (aref buf s)) #xff))
                         (svref t2 (logand (logxor (ash c -8) (aref buf (+ s 1))) #xff))))
             (x1 (logxor (svref t1 (logand (logxor (ash c -16) (aref buf (+ s 2))) #xff))
                         (svref t0 (logand (logxor (ash c -24) (aref buf (+ s 3))) #xff)))))
        (setq c (logxor x0 x1)))
      (incf s 4))
    ;; Byte 29 (payload_len msb)
    (let ((b (aref buf s)))
      (setq c (logxor (svref t0 (logand (logxor c b) #xff)) (ash c -8))))
    (logxor c #xffffffff)))

(defun %wal-write-header-body (buf off lsn tx-id type-code page-id plen)
  "Write mutable WAL header fields at BUF[OFF+5..OFF+30).
Caller ensures BUF[OFF..OFF+5) already holds \"AWAL\\x01\"."
  (u64le-set buf (+ off +wal-off-lsn+) lsn)
  (u64le-set buf (+ off +wal-off-txid+) tx-id)
  (setf (aref buf (+ off +wal-off-type+)) type-code)
  (u32le-set buf (+ off +wal-off-page+) page-id)
  (u32le-set buf (+ off +wal-off-len+) plen))

#+arterial
(defconstant +wal-prealloc-chunk+ (* 256 1024))
#+arterial
(defvar *wal-zero-ptr* nil)

#+arterial
(defun %wal-zero-ptr ()
  (or *wal-zero-ptr*
      (let* ((ptr (arterial:foreign-alloc +wal-prealloc-chunk+))
             (z (make-octet-vec +wal-prealloc-chunk+)))
        (arterial:foreign-write-bytes ptr z 0 +wal-prealloc-chunk+)
        (setq *wal-zero-ptr* ptr))))

#+arterial
(defun %wal-ensure-prealloc (w need-end)
  "Extend W's WAL file with zero-written blocks in +WAL-PREALLOC-CHUNK+ steps
so subsequent WAL-APPEND-BATCH pwrites overwrite allocated blocks instead of
extending past EOF on every commit.  Trailing zeros are treated as a retired
tail by WAL-SCAN-BYTES on crash recovery and trimmed on CLOSE-WAL."
  (let ((cur-size (wal-size w)))
    (when (> need-end cur-size)
      (let* ((f (wal-file w))
             (fd (asql.storage::os-file-fd f))
             (target (max need-end (+ cur-size +wal-prealloc-chunk+)))
             (zptr (%wal-zero-ptr))
             (off cur-size))
        (loop while (< off target) do
          (let ((n (min +wal-prealloc-chunk+ (- target off))))
            (%wal-pwrite-foreign-all fd zptr off n)
            (incf off n)))
        (setf (wal-size w) target)))))

(defun %wal-write-header-into (buf off lsn tx-id rtype page-id plen)
  (setf (aref buf (+ off +wal-off-magic+ 0)) (char-code #\A)
        (aref buf (+ off +wal-off-magic+ 1)) (char-code #\W)
        (aref buf (+ off +wal-off-magic+ 2)) (char-code #\A)
        (aref buf (+ off +wal-off-magic+ 3)) (char-code #\L)
        (aref buf (+ off +wal-off-version+)) +wal-version+)
  (u64le-set buf (+ off +wal-off-lsn+) lsn)
  (u64le-set buf (+ off +wal-off-txid+) tx-id)
  (setf (aref buf (+ off +wal-off-type+)) (wal-type-code rtype))
  (u32le-set buf (+ off +wal-off-page+) page-id)
  (u32le-set buf (+ off +wal-off-len+) plen))

#+arterial
(defvar *wal-zlib-crc32-state* :unknown) ; :unknown | :ok | :disabled
#+arterial
(defvar *wal-zlib-crc32-sym* nil)

#+arterial
(defun %wal-probe-zlib-crc32 ()
  "Verify once per process that foreign symbol \"crc32\" implements IEEE 802.3
CRC-32 (matching ASQL.UTIL:CRC32 on \"123456789\" -> #xCBF43926)."
  (when (eq *wal-zlib-crc32-state* :unknown)
    (setq *wal-zlib-crc32-state*
          (handler-case
              (let* ((h (or asql.storage::*libc-handle*
                            (setq asql.storage::*libc-handle* (arterial:foreign-open))))
                     (sym (and h (arterial:foreign-symbol "crc32" h))))
                (if (null sym)
                    :disabled
                    (let ((ptr (arterial:foreign-alloc 16))
                          (vec (asql.util:string-to-utf8 "123456789")))
                      (unwind-protect
                           (progn
                             (arterial:foreign-write-bytes ptr vec 0 9)
                             (let ((got (logand (arterial:foreign-call
                                                 sym :ulong
                                                 :ulong 0
                                                 :pointer ptr
                                                 :uint 9)
                                                #xffffffff)))
                               (if (= got #xcbf43926)
                                   (progn (setq *wal-zlib-crc32-sym* sym) :ok)
                                   :disabled)))
                        (ignore-errors (arterial:foreign-free ptr))))))
            (error () :disabled))))
  (eq *wal-zlib-crc32-state* :ok))

#+arterial
(defvar *wal-pwrite-sym* nil)

#+arterial
(defun %wal-pwrite-foreign-all (fd ptr off total-bytes)
  "Write all TOTAL-BYTES from foreign PTR to FD starting at OFF, retrying short writes."
  (let* ((sym (or *wal-pwrite-sym*
                  (setq *wal-pwrite-sym* (asql.storage::%libc-symbol "pwrite"))))
         (r (arterial:foreign-call sym :long
                                   :int fd
                                   :pointer ptr
                                   :long total-bytes
                                   :long off)))
    (when (= r total-bytes)
      (return-from %wal-pwrite-foreign-all total-bytes))
    (let ((base (arterial:foreign-address ptr))
          (written 0))
      (cond
        ((< r 0)
         (let ((err (arterial:foreign-errno)))
           (unless (= err 4) ;; EINTR
             (error 'io-error :message (format nil "pwrite failed (errno ~A)" err)))))
        ((= r 0)
         (error 'io-error
                :message (format nil "pwrite returned 0 (short write at 0/~D bytes)"
                                 total-bytes)))
        (t (setq written r)))
      (loop while (< written total-bytes) do
        (let* ((cur-ptr (if (zerop written)
                            ptr
                            (arterial:make-foreign-pointer (+ base written))))
               (nr (arterial:foreign-call sym :long
                                          :int fd
                                          :pointer cur-ptr
                                          :long (- total-bytes written)
                                          :long (+ off written))))
          (cond
            ((< nr 0)
             (let ((err (arterial:foreign-errno)))
               (unless (= err 4) ;; EINTR
                 (error 'io-error :message (format nil "pwrite failed (errno ~A)" err)))))
            ((= nr 0)
             (error 'io-error
                    :message (format nil "pwrite returned 0 (short write at ~D/~D bytes)"
                                     written total-bytes)))
            (t
             (incf written nr)))))
      written)))

(defun %wal-copy-and-crc32 (crc dst dstart src sstart n)
  "Copy N octets from SRC[SSTART..SSTART+N) into distinct DST[DSTART..DSTART+N)
while folding them into the running CRC32 state CRC (slicing-by-4).
Returns the updated CRC."
  (let ((c (logand crc #xffffffff))
        (t0 *wal-crc32-t0*)
        (t1 *wal-crc32-t1*)
        (t2 *wal-crc32-t2*)
        (t3 *wal-crc32-t3*)
        (d dstart)
        (s sstart)
        (end (+ sstart n)))
    (loop while (<= (+ s 4) end) do
      (let ((b0 (aref src s))
            (b1 (aref src (+ s 1)))
            (b2 (aref src (+ s 2)))
            (b3 (aref src (+ s 3))))
        (setf (aref dst d) b0
              (aref dst (+ d 1)) b1
              (aref dst (+ d 2)) b2
              (aref dst (+ d 3)) b3)
        (let* ((x0 (logxor (svref t3 (logand (logxor c b0) #xff))
                           (svref t2 (logand (logxor (ash c -8) b1) #xff))))
               (x1 (logxor (svref t1 (logand (logxor (ash c -16) b2) #xff))
                           (svref t0 (logand (logxor (ash c -24) b3) #xff)))))
          (setq c (logxor x0 x1))))
      (incf d 4)
      (incf s 4))
    (loop while (< s end) do
      (let ((b (aref src s)))
        (setf (aref dst d) b)
        (setq c (logxor (svref t0 (logand (logxor c b) #xff)) (ash c -8))))
      (incf d)
      (incf s))
    c))

(defun wal-zero-magic-p (buf off)
  (and (zerop (aref buf off)) (zerop (aref buf (+ off 1)))
       (zerop (aref buf (+ off 2))) (zerop (aref buf (+ off 3)))))

(defun all-zero-p (buf start end)
  (do ((i start (1+ i))) ((>= i end) t)
    (unless (zerop (aref buf i)) (return nil))))

(defun wal-zero-region (f from to)
  "Overwrite the octets [FROM, TO) of F with zeros.  A portable stand-in for a
real truncate: the stream backend cannot shorten a file, so a retired log
region is blanked instead of removed and reads as the end of the log."
  (when (> to from)
    (let ((z (make-octet-vec (min 65536 (- to from)))))
      (do ((off from (+ off (length z)))) ((>= off to))
        (wal-write-file f z off (min (length z) (- to off))))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; WAL handle
;;;; ---------------------------------------------------------------------------

(defstruct walrec
  lsn
  txid
  rtype
  page-id
  payload)

(defstruct (wal (:constructor %make-wal))
  path
  file                                  ; os-file handle
  (lsn 0)                               ; next LSN to hand out
  (pos 0)                               ; append offset (end of the valid log)
  (last-checkpoint-pos 0)               ; WAL-POS at the most recent completed checkpoint
  (size 0)                              ; physical length of the log file
  (unsynced 0)                          ; octets appended since the last fsync
  (sync-mode 2)                         ; 2 = FULL (default), 1 = NORMAL (skip per-commit fdatasync)
  (max-txid 0)                          ; highest txid observed via append/scan/recover
  (read-marks nil)                      ; active reader pins as ((lsn . :read-mark) ...)
  records)                              ; frames found by the open-time scan

(defun %wal-record-txid (w tx-id &optional rtype)
  "Advance W's high-water txid mark when TX-ID is higher (ignoring :checkpoint,
whose txid header slot carries an LSN rather than a transaction id)."
  (when (and w
             (not (eq rtype :checkpoint))
             (integerp tx-id)
             (> tx-id (wal-max-txid w)))
    (setf (wal-max-txid w) tx-id))
  tx-id)

(defun wal-acquire-read-mark (w lsn)
  "Register an active snapshot reader pinning LSN in W and return its mark token.
While any read-mark is held, WAL-CHECKPOINT defers WAL-RESET/truncation."
  (when w
    (let ((mark (cons lsn :read-mark)))
      (push mark (wal-read-marks w))
      mark)))

(defun wal-release-read-mark (w mark)
  "Release a read-mark token previously returned by WAL-ACQUIRE-READ-MARK.
Returns T when the mark was active and removed, NIL otherwise."
  (when (and w mark)
    (let ((found (member mark (wal-read-marks w) :test #'eq)))
      (when found
        (setf (wal-read-marks w) (delete mark (wal-read-marks w) :test #'eq))
        t))))

(defun wal-min-read-mark (w)
  "Return the minimum LSN pinned by active read-marks on W, or NIL if none."
  (let ((marks (and w (wal-read-marks w))))
    (when marks
      (let ((min-lsn (caar marks)))
        (dolist (m (cdr marks) min-lsn)
          (when (< (car m) min-lsn)
            (setq min-lsn (car m))))))))

(defun wal-magic-ok-p (buf off)
  (and (= (aref buf off) (char-code #\A))
       (= (aref buf (+ off 1)) (char-code #\W))
       (= (aref buf (+ off 2)) (char-code #\A))
       (= (aref buf (+ off 3)) (char-code #\L))))

(defun wal-read-all-bytes (f)
  "The whole content of F as one octet vector (read in 64 KiB chunks)."
  (let ((chunk-size 65536)
        (chunks nil)
        (total 0)
        (off 0))
    (loop
      (let* ((buf (make-octet-vec chunk-size))
             (n (wal-read-file f buf off chunk-size)))
        (when (or (null n) (<= n 0))
          (return))
        (let ((piece (make-octet-vec n)))
          (asql.storage::%copy-octets piece 0 buf 0 n)
          (push piece chunks)
          (incf total n)
          (incf off n))
        (when (< n chunk-size)
          (return))))
    (let ((out (make-octet-vec total))
          (pos 0))
      (dolist (c (nreverse chunks) out)
        (let ((clen (length c)))
          (when (> clen 0)
            (asql.storage::%copy-octets out pos c 0 clen))
          (incf pos clen))))))

(defun wal-scan-bytes (bytes)
  "Parse BYTES into WALREC frames.  Returns (values RECORDS VALID-END) where
VALID-END is the offset just past the last complete frame: a partial frame at
EOF is left out.  Signals WAL-CORRUPT-ERROR when a complete frame is damaged."
  (let ((len (length bytes))
        (off 0)
        (recs nil))
    (loop
      (when (>= off len)
        (return))
      ;; anything shorter than a minimal frame can only be a torn tail
      (when (< (- len off) +wal-min-record-size+)
        (return))
      (when (wal-zero-magic-p bytes off)
        ;; the retired tail of the log: zeros all the way out, or damage
        (unless (all-zero-p bytes off len)
          (wal-corrupt "damaged WAL record at offset ~D" off))
        (return))
      (unless (wal-magic-ok-p bytes off)
        (wal-corrupt "bad WAL record magic at offset ~D" off))
      (let ((ver (aref bytes (+ off +wal-off-version+))))
        (unless (= ver +wal-version+)
          (wal-corrupt "unsupported WAL record version ~D at offset ~D" ver off)))
      (let ((plen (u32le-ref bytes (+ off +wal-off-len+))))
        (when (> plen +wal-max-payload+)
          (wal-corrupt "WAL payload length ~D exceeds the ~D byte maximum at offset ~D"
                       plen +wal-max-payload+ off))
        (let ((total (+ +wal-header-size+ plen +wal-crc-size+)))
          (when (> total (- len off))
            ;; torn tail: the frame body never reached the disk
            (return))
          (let* ((crc-off (+ off +wal-header-size+ plen))
                 (stored (u32le-ref bytes crc-off))
                 (computed (crc32 bytes off crc-off)))
            (unless (= stored computed)
              (wal-corrupt "WAL checksum mismatch at offset ~D (stored ~8,'0X, computed ~8,'0X)"
                           off stored computed))
            (let ((payload (make-octet-vec plen)))
              (when (> plen 0)
                (asql.storage::%copy-octets payload 0 bytes (+ off +wal-header-size+) plen))
              (push (make-walrec
                     :lsn (u64le-ref bytes (+ off +wal-off-lsn+))
                     :txid (u64le-ref bytes (+ off +wal-off-txid+))
                     :rtype (wal-type-from-code (aref bytes (+ off +wal-off-type+)) off)
                     :page-id (u32le-ref bytes (+ off +wal-off-page+))
                     :payload payload)
                    recs))
            (incf off total)))))
    (values (nreverse recs) off)))

(defun open-wal (path)
  "Open (creating when absent) the WAL file at PATH and scan it."
  (let ((w (%make-wal :path path :file (wal-open-file path))))
    (let ((bytes (wal-read-all-bytes (wal-file w))))
      (multiple-value-bind (recs valid-end) (wal-scan-bytes bytes)
        (setf (wal-records w) recs
              (wal-pos w) valid-end
              (wal-last-checkpoint-pos w) 0
              (wal-size w) (length bytes))
        ;; a torn tail is dead space: blank it so it can never be misread;
        ;; skip the redundant zero-write + fsync for an already-zero prealloc tail
        (when (and (< valid-end (length bytes))
                   (not (all-zero-p bytes valid-end (length bytes))))
          (wal-zero-region (wal-file w) valid-end (length bytes))
          (ignore-errors (wal-fsync-file (wal-file w))))
        ;; continue after the highest LSN already present and track max txid
        (let ((hi 0))
          (dolist (r recs)
            (when (>= (walrec-lsn r) hi)
              (setq hi (1+ (walrec-lsn r))))
            (%wal-record-txid w (walrec-txid r) (walrec-rtype r)))
          (setf (wal-lsn w) hi))))
    w))

(defun wal-reset (w)
  "Retire every record: truncate the log file to zero bytes on fd backends,
falling back to zeroing when shrinking is unavailable. Defers when any MVCC
read-mark is active so pinned snapshot frames are never destroyed."
  (when (wal-min-read-mark w)
    (return-from wal-reset nil))
  (when (and w (wal-file w))
    (if (and (asql.storage::os-fd-p (wal-file w))
             (ignore-errors (wal-truncate-file (wal-file w) 0)))
        (setf (wal-size w) 0)
        (wal-zero-region (wal-file w) 0 (wal-size w)))
    (ignore-errors (wal-fsync-file (wal-file w)))
    (setf (wal-pos w) 0
          (wal-last-checkpoint-pos w) 0
          (wal-lsn w) 0
          (wal-unsynced w) 0
          (wal-records w) nil))
  w)

(defun close-wal (w)
  (when w
    (when (wal-file w)
      ;; Trim any unused pre-allocated zero tail on clean close so the file
      ;; ends at the exact last valid frame.
      (when (and (asql.storage::os-fd-p (wal-file w))
                 (> (wal-size w) (wal-pos w)))
        (when (ignore-errors (wal-truncate-file (wal-file w) (wal-pos w)) t)
          (setf (wal-size w) (wal-pos w))))
      (ignore-errors (wal-fsync-file (wal-file w)))
      (ignore-errors (wal-close-file (wal-file w)))
      (setf (wal-file w) nil)))
  (values))

(defun discard-and-close-wal (w)
  "Close W without fsyncing (used when discarding a stale handle on reload)."
  (when (and w (wal-file w))
    (ignore-errors (wal-close-file (wal-file w)))
    (setf (wal-file w) nil))
  (values))

(defun wal-append (w rtype tx-id &key (page-id 0) payload)
  "Frame one record and append it to the log; returns its LSN."
  (let* ((plen (if payload (length payload) 0))
         (lsn (wal-lsn w)))
    (when (> plen +wal-max-payload+)
      (error 'sql-unsupported-error
             :message (format nil "WAL payload of ~D octets exceeds the frame limit" plen)))
    (let* ((total (+ +wal-header-size+ plen +wal-crc-size+))
           (buf (make-octet-vec total)))
      (setf (aref buf (+ +wal-off-magic+ 0)) (char-code #\A)
            (aref buf (+ +wal-off-magic+ 1)) (char-code #\W)
            (aref buf (+ +wal-off-magic+ 2)) (char-code #\A)
            (aref buf (+ +wal-off-magic+ 3)) (char-code #\L)
            (aref buf +wal-off-version+) +wal-version+)
      (u64le-set buf +wal-off-lsn+ lsn)
      (u64le-set buf +wal-off-txid+ tx-id)
      (setf (aref buf +wal-off-type+) (wal-type-code rtype))
      (u32le-set buf +wal-off-page+ (or page-id 0))
      (u32le-set buf +wal-off-len+ plen)
      (let ((c (crc32-update #xffffffff buf 0 +wal-header-size+)))
        (when (> plen 0)
          ;; BUF is freshly allocated, so it never overlaps PAYLOAD
          (setq c (%wal-copy-and-crc32 c buf +wal-header-size+ payload 0 plen)))
        (u32le-set buf (+ +wal-header-size+ plen)
                   (logand (logxor c #xffffffff) #xffffffff)))
      (wal-write-file (wal-file w) buf (wal-pos w) total)
      (incf (wal-pos w) total)
      (setf (wal-size w) (max (wal-size w) (wal-pos w)))
      (incf (wal-unsynced w) total)
      (%wal-record-txid w tx-id rtype)
      (setf (wal-lsn w) (1+ lsn))
      lsn)))

(defun wal-sync (w &key force)
  "The durability barrier: fdatasync everything appended so far (POSIX guarantees
file-size metadata required to read written data is flushed, matching SQLite WAL).
When W's sync-mode is 1 (NORMAL) and FORCE is NIL, per-commit fdatasync is skipped
and WAL-UNSYNCED remains non-zero so the next checkpoint fdatasyncs the WAL first."
  (when (and w (wal-file w))
    (when (or force (not (eql (wal-sync-mode w) 1)))
      (wal-fdatasync-file (wal-file w))
      (setf (wal-unsynced w) 0)))
  t)

(defun wal-append-batch (w specs)
  "Frame a list of (RTYPE TX-ID PAGE-ID PAYLOAD) records into one contiguous
buffer and emit a single pwrite, advancing LSN/pos/size/unsynced identically to
calling WAL-APPEND for each record."
  (when (null specs) (return-from wal-append-batch nil))
  (let ((f (wal-file w)))
    #+arterial
    (when (asql.storage::os-fd-p f)
      ;; Fast path for the dominant 3-record autocommit shape:
      ;;   (:begin tx 0 nil) (:page-after tx pid payload) (:commit tx 0 nil)
      ;; Coalesces adjacent small FFI writes (5 -> 3 foreign-write-bytes calls,
      ;; 5 -> 3 make-foreign-pointer calls) and uses the unrolled header-tail CRC.
      (let ((s0 (car specs))
            (r1 (cdr specs)))
        (when (and r1 (eq (car s0) :begin) (null (cadddr s0)))
          (let ((s1 (car r1))
                (r2 (cdr r1)))
            (when (and r2 (null (cdr r2)) (eq (car s1) :page-after))
              (let ((s2 (car r2)))
                (when (and (eq (car s2) :commit) (null (cadddr s2)))
                  (let* ((payload (cadddr s1))
                         (plen (if payload (length payload) 0)))
                    (when (and (> plen 0) (<= plen +wal-max-payload+))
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
                        ;; Magic, version, and record type bytes are pre-initialized once.
                        (u64le-set bh +wal-off-lsn+ lsn)
                        (u64le-set bh +wal-off-txid+ (cadr s0))
                        (u32le-set bh +wal-off-page+ (or (caddr s0) 0))
                        (u32le-set bh +wal-header-size+ (%wal-crc32-s8-hdr-tail bh 0))
                        (u64le-set bh (+ +wal-min-record-size+ +wal-off-lsn+) (1+ lsn))
                        (u64le-set bh (+ +wal-min-record-size+ +wal-off-txid+) (cadr s1))
                        (u32le-set bh (+ +wal-min-record-size+ +wal-off-page+) (or (caddr s1) 0))
                        (u32le-set bh (+ +wal-min-record-size+ +wal-off-len+) plen)
                        (arterial:foreign-write-bytes ptr bh 0
                                                      (+ +wal-min-record-size+ +wal-header-size+))
                        ;; Copy payload at offset 64
                        (arterial:foreign-write-bytes
                         (arterial:make-foreign-pointer (+ base +wal-min-record-size+ +wal-header-size+))
                         payload 0 plen)
                        ;; CRC32 over :page-after header+payload starting at offset 34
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
                          ;; Pack :page-after CRC (4B) + :commit (34B) -> 1 FFI copy (38B)
                          (u32le-set cc 0 crc-val)
                          (u64le-set cc (+ +wal-crc-size+ +wal-off-lsn+) (+ lsn 2))
                          (u64le-set cc (+ +wal-crc-size+ +wal-off-txid+) (cadr s2))
                          (u32le-set cc (+ +wal-crc-size+ +wal-off-page+) (or (caddr s2) 0))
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
                        (%wal-record-txid w (cadr s0))
                        (%wal-record-txid w (cadr s1))
                        (%wal-record-txid w (cadr s2))
                        (let ((new-lsn (+ lsn 3)))
                          (setf (wal-lsn w) new-lsn)
                          (return-from wal-append-batch new-lsn))))))))))))
    (let ((total-bytes 0))
      (dolist (sp specs)
        (let* ((payload (cadddr sp))
               (plen (if payload (length payload) 0)))
          (when (> plen +wal-max-payload+)
            (error 'sql-unsupported-error
                   :message (format nil "WAL payload of ~D octets exceeds the frame limit" plen)))
          (incf total-bytes (+ +wal-header-size+ plen +wal-crc-size+))))
      #+arterial
      (when (asql.storage::os-fd-p f)
        ;; General fast path: frame directly into F's reusable foreign staging buffer
        ;; (eliminating the Lisp octet-vec allocation & byte-by-byte copy),
        ;; computing IEEE 802.3 CRC32 via verified foreign crc32 when available
        ;; (falling back to slicing-by-8), then emit one pwrite.
        (let* ((use-zlib (if (eq *wal-zlib-crc32-state* :ok)
                             t
                             (%wal-probe-zlib-crc32)))
               (zsym *wal-zlib-crc32-sym*)
               (ptr (asql.storage::%arterial-stage f total-bytes))
               (base (arterial:foreign-address ptr))
               (hdr *wal-hdr-buf*)
               (ctrl *wal-ctrl-buf*)
               (crcb *wal-crc-buf*)
               (off 0)
               (lsn (wal-lsn w))
               (pos (wal-pos w))
               (need-end (+ pos total-bytes)))
          (dolist (sp specs)
            (let* ((rtype (car sp))
                   (tx-id (cadr sp))
                   (page-id (or (caddr sp) 0))
                   (payload (cadddr sp))
                   (plen (if payload (length payload) 0))
                   (hptr (if (zerop off)
                             ptr
                             (arterial:make-foreign-pointer (+ base off)))))
              (if (zerop plen)
                  (progn
                    ;; Zero-payload control frame (:begin/:commit/:abort/:checkpoint):
                    ;; pack header + CRC32 into one 34-byte buffer -> 1 FFI copy.
                    (%wal-write-header-body ctrl 0 lsn tx-id (wal-type-code rtype) page-id 0)
                    (u32le-set ctrl +wal-header-size+ (%wal-crc32-s8-hdr-tail ctrl 0))
                    (arterial:foreign-write-bytes hptr ctrl 0 +wal-min-record-size+)
                    (incf off +wal-min-record-size+))
                  (progn
                    (%wal-write-header-body hdr 0 lsn tx-id (wal-type-code rtype) page-id plen)
                    (arterial:foreign-write-bytes hptr hdr 0 +wal-header-size+)
                    (arterial:foreign-write-bytes
                     (arterial:make-foreign-pointer (+ base off +wal-header-size+))
                     payload 0 plen)
                    (let ((crc-val (if use-zlib
                                       (logand (arterial:foreign-call
                                                zsym :ulong
                                                :ulong 0
                                                :pointer hptr
                                                :uint (+ +wal-header-size+ plen))
                                               #xffffffff)
                                       (let ((c (%wal-crc32-s8 #xffffffff hdr 0 +wal-header-size+)))
                                         (setq c (%wal-crc32-s8 c payload 0 plen))
                                         (logand (logxor c #xffffffff) #xffffffff)))))
                      (u32le-set crcb 0 crc-val)
                      (arterial:foreign-write-bytes
                       (arterial:make-foreign-pointer (+ base off +wal-header-size+ plen))
                       crcb 0 +wal-crc-size+))
                    (incf off (+ +wal-header-size+ plen +wal-crc-size+))))
              (incf lsn)
              (%wal-record-txid w tx-id rtype)))
          (when (> need-end (wal-size w))
            (%wal-ensure-prealloc w need-end))
          (%wal-pwrite-foreign-all (asql.storage::os-file-fd f) ptr pos total-bytes)
          (setf (wal-pos w) need-end)
          (when (> need-end (wal-size w))
            (setf (wal-size w) need-end))
          (incf (wal-unsynced w) total-bytes)
          (setf (wal-lsn w) lsn)
          (return-from wal-append-batch lsn)))
      (let ((buf (make-octet-vec total-bytes))
            (off 0)
            (lsn (wal-lsn w)))
        (dolist (sp specs)
          (let* ((rtype (car sp))
                 (tx-id (cadr sp))
                 (page-id (or (caddr sp) 0))
                 (payload (cadddr sp))
                 (plen (if payload (length payload) 0))
                 (crc-off (+ off +wal-header-size+ plen)))
            (%wal-write-header-into buf off lsn tx-id rtype page-id plen)
            (let ((c (%wal-crc32-s8 #xffffffff buf off +wal-header-size+)))
              (when (> plen 0)
                ;; BUF is freshly allocated, so it never overlaps PAYLOAD
                (setq c (%wal-copy-and-crc32 c buf (+ off +wal-header-size+) payload 0 plen)))
              (u32le-set buf crc-off (logand (logxor c #xffffffff) #xffffffff)))
            (incf off (+ +wal-header-size+ plen +wal-crc-size+))
            (incf lsn)
            (%wal-record-txid w tx-id rtype)))
        (wal-write-file f buf (wal-pos w) total-bytes)
        (incf (wal-pos w) total-bytes)
        (setf (wal-size w) (max (wal-size w) (wal-pos w)))
        (incf (wal-unsynced w) total-bytes)
        (setf (wal-lsn w) lsn)
        lsn))))

;;;; ---------------------------------------------------------------------------
;;;; Checkpoint + recovery
;;;; ---------------------------------------------------------------------------

(defun wal-checkpoint (w pager)
  "Write the staged and committed-uncheckpointed page images of PAGER to the
data file (meta page last), make the file durable, then note the completed
checkpoint in the log and retire the log when it has grown large.  Under
NORMAL synchronous mode the WAL may still have unsynced frames, so fdatasync
it before writing any page into the data file."
  (when (and w (wal-file w) (> (wal-unsynced w) 0))
    (wal-sync w :force t))
  (let ((pages (asql.storage::pager-all-pending-pages pager))
        (n-pages (pager-page-count pager))
        (lsn (if w (wal-lsn w) 0))
        (wrote 0))
    (dolist (pg pages)
      (when (and (> (car pg) 0) (< (car pg) n-pages))
        (asql.storage::pager-write-disk-image pager (car pg) (cdr pg))
        (incf wrote)))
    ;; deterministic fault hook: the crash lands between data pages and meta
    (crash-point "mid-checkpoint")
    (dolist (pg pages)
      (when (= (car pg) 0)
        (asql.storage::pager-write-disk-image pager 0 (cdr pg))
        (incf wrote)))
    (when (> wrote 0)
      (asql.storage::pager-truncate-file pager (* n-pages +page-size+))
      (asql.storage::pager-fsync-file pager)
      (when w
        ;; everything before this record is durable in the data file
        (wal-append w :checkpoint lsn)
        (setf (wal-last-checkpoint-pos w) (wal-pos w))
        (let ((retire (if *wal-retire-bytes-override*
                          *wal-retire-bytes-override*
                          *wal-retire-bytes*)))
          (when (and (integerp retire) (>= retire 0)
                     (> (wal-pos w) retire)
                     (null (wal-min-read-mark w)))
            (wal-reset w)))))
    (asql.storage::pager-clear-all-pending pager))
  (values))

(defun wal-records-after-checkpoint (records)
  "The records a recovery pass has to consider: everything after the last
completed CHECKPOINT record (earlier frames are already durable)."
  (let ((start 0))
    (loop for r in records
          for i from 0
          do (when (eq (walrec-rtype r) :checkpoint)
               (setq start (1+ i))))
    (nthcdr start records)))

(defun wal-recover (w pager)
  "Run crash recovery against PAGER's data file: redo PAGE_AFTER and ROW_PATCH
records of committed transactions in LSN order, then undo PAGE_BEFORE images of
uncommitted transactions in reverse LSN order.  Returns the number of
committed transactions replayed."
  (when w
    (dolist (r (wal-records w))
      (%wal-record-txid w (walrec-txid r) (walrec-rtype r))))
  (let* ((recs (wal-records-after-checkpoint (and w (wal-records w))))
         (committed (make-hash-table :test 'eql))
         (images (make-hash-table :test 'eql))
         (owned (make-hash-table :test 'eql))
         (n-tx 0))
    ;; which transactions reached their COMMIT record?
    (dolist (r recs)
      (when (and (eq (walrec-rtype r) :commit)
                 (not (gethash (walrec-txid r) committed)))
        (setf (gethash (walrec-txid r) committed) t)
        (incf n-tx)))
    ;; 1. redo PAGE_AFTER and ROW_PATCH records of committed transactions (LSN order)
    (dolist (r recs)
      (when (gethash (walrec-txid r) committed)
        (let ((rt (walrec-rtype r))
              (pid (walrec-page-id r)))
          (cond
            ((eq rt :page-after)
             (setf (gethash pid images) (walrec-payload r))
             (remhash pid owned))
            ((eq rt :row-patch)
             (let ((pl (walrec-payload r)))
               (unless (and pl (>= (length pl) 4))
                 (wal-corrupt "truncated ROW_PATCH record for page ~D (lsn ~D)"
                              pid (walrec-lsn r)))
               (let ((patch-off (u16le-ref pl 0))
                     (patch-len (u16le-ref pl 2)))
                 (unless (and (> patch-len 0)
                              (= (length pl) (+ 4 patch-len))
                              (<= (+ patch-off patch-len) +page-size+))
                   (wal-corrupt "invalid ROW_PATCH bounds off=~D len=~D payload=~D for page ~D (lsn ~D)"
                                patch-off patch-len (length pl) pid (walrec-lsn r)))
                 (let ((img (gethash pid images)))
                   (cond
                     (img
                      (unless (gethash pid owned)
                        (let ((copy (make-octet-vec +page-size+)))
                          (asql.storage::%copy-octets copy 0 img 0
                                                      (min (length img) +page-size+))
                          (setq img copy)
                          (setf (gethash pid images) img
                                (gethash pid owned) t))))
                     (t
                      (let ((base (asql.storage::pager-disk-image pager pid)))
                        (when (or (null base) (< (length base) +page-size+))
                          (wal-corrupt "missing base page ~D for ROW_PATCH (lsn ~D)"
                                       pid (walrec-lsn r)))
                        (let ((copy (make-octet-vec +page-size+)))
                          (asql.storage::%copy-octets copy 0 base 0 +page-size+)
                          (setq img copy)
                          (setf (gethash pid images) img
                                (gethash pid owned) t)))))
                   (asql.storage::%copy-octets img patch-off pl 4 patch-len)))))))))
    ;; 2. undo the PAGE_BEFORE images of every uncommitted transaction,
    ;;    newest first so the oldest image of a page wins
    (dolist (r (reverse recs))
      (when (and (eq (walrec-rtype r) :page-before)
                 (not (gethash (walrec-txid r) committed)))
        (setf (gethash (walrec-page-id r) images) (walrec-payload r))))
    ;; 3. publish the recovered images: data pages first, the meta page last
    (let ((pids nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k pids)) images)
      (dolist (pid (sort pids #'<))
        (when (> pid 0)
          (asql.storage::pager-write-disk-image pager pid (gethash pid images))))
      (let ((meta (gethash 0 images)))
        (when meta
          (asql.storage::pager-write-disk-image pager 0 meta))))
    (when (> (hash-table-count images) 0)
      (asql.storage::pager-fsync-file pager))
    (asql.storage::pager-reload-meta pager)
    (asql.storage::pager-truncate-file pager
                                       (* (pager-page-count pager) +page-size+))
    (wal-reset w)
    n-tx))
