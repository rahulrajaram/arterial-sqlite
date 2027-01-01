(in-package #:asql.server)
;;;; P2-3: direct io_uring enter (IORING_ENTER_EXT_ARG timeout) event loop
;;;; for the pgwire server.
;;;;
;;;; Verified runtime contract (arterial c55 io_uring)
;;;; ------------------------------------------------
;;;; * (uring-open :entries 256 :max-slots 128 :buf-size 16384) -> ring handle.
;;;; * Each ring slot holds 16384 octets: bytes 0..8191 are the recv buffer,
;;;;   bytes 8192..16383 the send buffer (responses larger than 8 KiB are
;;;;   chunked across sequential sends).
;;;; * uring-exec-batch takes 6-tuples [op slot fd offset len tag] with
;;;;   op 1=accept (offset 1 = multishot, 0 = single shot), 2=recv, 3=send,
;;;;   4=close, and fills cqe-vec with [res tag] pairs.  Its 8-argument form
;;;;   (arterial:uring-exec-batch ring ops op-count cqe-vec max-cqes
;;;;   min-complete flags-vec timeout-ms) submits every queued SQE and then
;;;;   waits up to timeout-ms (IORING_ENTER_EXT_ARG) for at least min-complete
;;;;   completions, returning the number of CQEs harvested.  An ETIME timeout
;;;;   is reported cleanly as 0 -- never as an error.
;;;; * Direct io_uring_enter wakes in ~0.040 ms as soon as ANY accept, recv or
;;;;   send CQE completes, so no wake operation and no epoll wait is needed:
;;;;   the batch itself blocks (up to 250 ms) instead of spinning.  No SQE is
;;;;   spent on a dummy zero-length recv and no listener fd is needed for
;;;;   waking.  epoll-ctl must never be called on the ring fd itself (Linux
;;;;   6.12 defers task_work and delays the wakeup to ~25 ms).
;;;; * A SIG_BLOCK'ed signalfd never wakes io_uring_enter, so the signalfd is
;;;;   polled non-blockingly (timeout 0) after every batch.
;;;; * An accepted descriptor comes back with O_NONBLOCK set, and pending
;;;;   recv/send SQEs on a non-blocking fd are dropped with -EAGAIN.  The
;;;;   descriptor is therefore switched back to blocking (+ TCP_NODELAY) right
;;;;   after accept, which makes io_uring arm its poll handler instead.
;;;; * Multishot accept reports IORING_CQE_F_MORE (bit 2) when it keeps
;;;;   running; the flag has also been seen cleared on a terminated accept, so
;;;;   the accept is re-armed whenever bit 2 is missing.
;;;;
;;;; Fds are plain (non-fixed) POSIX descriptors closed with close(2); no
;;;; close SQE is ever left un-reaped.  Tags are (+ (* fd 4) kind) with
;;;; 0=accept, 1=recv, 2=send.  Per-slot pending flags guarantee we never
;;;; double-submit a recv or a send, and a slot is released only once nothing
;;;; is in flight on it.

#+arterial
(progn

  ;;;; -------------------------------------------------------------------------
  ;;;; Constants
  ;;;; -------------------------------------------------------------------------

  (defconstant +ul-slots+ 128)
  (defconstant +ul-ring-entries+ 256)
  (defconstant +ul-ring-buf-size+ 16384)
  (defconstant +ul-recv-cap+ 8192)      ; bytes 0..8191 of a ring slot
  (defconstant +ul-send-off+ 8192)      ; bytes 8192..16383 of a ring slot
  (defconstant +ul-send-cap+ 8192)
  (defconstant +ul-max-batch+ 128)      ; SQEs submitted per iteration
  (defconstant +ul-max-cqes+ 256)
  (defconstant +ul-out-high+ 262144)    ; stop reading above this much queued output
  (defconstant +ul-ring-timeout-ms+ 250) ; io_uring_enter EXT_ARG wait budget

  (defconstant +ul-op-accept+ 1)
  (defconstant +ul-op-recv+ 2)
  (defconstant +ul-op-send+ 3)

  (defconstant +ul-kind-accept+ 0)
  (defconstant +ul-kind-recv+ 1)
  (defconstant +ul-kind-send+ 2)

  (defconstant +ul-cqe-more+ 2)         ; IORING_CQE_F_MORE
  (defconstant +ul-eagain+ -11)

  (defconstant +ul-o-nonblock+ #x800)
  (defconstant +ul-f-getfl+ 3)
  (defconstant +ul-f-setfl+ 4)
  (defconstant +ul-ipproto-tcp+ 6)
  (defconstant +ul-tcp-nodelay+ 1)

  ;;;; -------------------------------------------------------------------------
  ;;;; Per-slot bookkeeping
  ;;;; -------------------------------------------------------------------------

  (defstruct (uslot (:constructor %make-uslot (index)))
    index                    ; ring slot index 0..127
    conn                     ; asql.server::conn (session + buffers)
    fd                       ; client descriptor
    (state :free)            ; :free | :open
    (pending-recv nil)
    (pending-send nil)
    (eof nil))

  (defstruct (uloop (:constructor %make-uloop))
    ring
    sige                     ; private epoll fd watching only the signalfd
    listeners
    listener-map
    conns
    shared-db
    sfd
    sigbuf
    slots                    ; vector of uslot / NIL
    fdmap                    ; fd -> uslot
    armed                    ; listener fd -> T while an accept SQE is armed
    optbuf                   ; 4-byte foreign block holding TCP_NODELAY=1
    stack                    ; free slot index stack
    (sp 0)
    ops                      ; fixnum simple-vector of 6-tuples
    cqes                     ; [res tag] pairs
    flags                    ; CQE flags
    eev                      ; epoll event scratch
    (opcount 0)
    (cursor 0)
    (eagain 0)
    (shutdown nil))

  ;;;; -------------------------------------------------------------------------
  ;;;; Submission helpers
  ;;;; -------------------------------------------------------------------------

  (defun ul-submit (ls op slot fd off len tag)
    "Append one SQE tuple to the batch.  Returns T when accepted."
    (when (< (uloop-opcount ls) +ul-max-batch+)
      (let* ((i (uloop-opcount ls))
             (b (* 6 i))
             (ops (uloop-ops ls)))
        (setf (aref ops b) op
              (aref ops (+ b 1)) slot
              (aref ops (+ b 2)) fd
              (aref ops (+ b 3)) off
              (aref ops (+ b 4)) len
              (aref ops (+ b 5)) tag)
        (setf (uloop-opcount ls) (1+ i))
        t)))

  (defun ul-queue-accepts (ls)
    "Arm a multishot accept on every listener that has none outstanding."
    (let ((armed (uloop-armed ls)))
      (maphash (lambda (lfd lst)
                 (declare (ignore lst))
                 (unless (gethash lfd armed)
                   (when (ul-submit ls +ul-op-accept+ 0 lfd 1 0 (* lfd 4))
                     (setf (gethash lfd armed) t))))
               (uloop-listener-map ls)))
    (values))

  (defun ul-tune-fd (ls fd)
    "Make an accepted descriptor blocking (+ TCP_NODELAY).

An io_uring accept hands back an O_NONBLOCK socket; pending recv/send SQEs on
such a descriptor fail with -EAGAIN instead of completing asynchronously, so
the flag must go.  Best effort: a failure here only costs latency."
    (ignore-errors
      (let ((fl (arterial:foreign-call (%libc-symbol "fcntl") :int :int fd
                                       :int +ul-f-getfl+ :int 0)))
        (when (and (integerp fl) (>= fl 0) (/= 0 (logand fl +ul-o-nonblock+)))
          (arterial:foreign-call (%libc-symbol "fcntl") :int :int fd
                                 :int +ul-f-setfl+
                                 :int (logand fl (lognot +ul-o-nonblock+))))))
    (let ((opt (uloop-optbuf ls)))
      (when opt
        (ignore-errors
          (arterial:foreign-call (%libc-symbol "setsockopt") :int :int fd
                                 :int +ul-ipproto-tcp+ :int +ul-tcp-nodelay+
                                 :pointer opt :int 4))))
    t)

  ;;;; -------------------------------------------------------------------------
  ;;;; Slot lifecycle
  ;;;; -------------------------------------------------------------------------

  (defun ul-release (ls st)
    "Close ST's client fd, drop its session and return the slot to the pool."
    (let ((c (uslot-conn st))
          (fd (uslot-fd st)))
      (when c
        (when (conn-sess c)
          (ignore-errors (asql.pgwire::pg-unregister-session (conn-sess c))))
        (handler-case (finish-session-db c) (error () nil)))
      (when (integerp fd)
        (ignore-errors (remhash fd (uloop-conns ls)))
        (ignore-errors (remhash fd (uloop-fdmap ls)))
        ;; plain descriptor: close(2) cannot signal, and nothing is in flight
        (ignore-errors (%libc-close fd)))
      (setf (uslot-conn st) nil
            (uslot-fd st) nil
            (uslot-state st) :free
            (uslot-pending-recv st) nil
            (uslot-pending-send st) nil
            (uslot-eof st) nil)
      (let ((i (uslot-index st)))
        (when (< i +ul-slots+)
          (setf (aref (uloop-slots ls) i) nil))
        (when (< (uloop-sp ls) +ul-slots+)
          (setf (aref (uloop-stack ls) (uloop-sp ls)) i)
          (setf (uloop-sp ls) (1+ (uloop-sp ls))))))
    t)

  (defun ul-alloc (ls fd c)
    "Bind FD (already accepted) and connection C to a free slot, or NIL."
    (when (<= (uloop-sp ls) 0)
      (return-from ul-alloc nil))
    (setf (uloop-sp ls) (1- (uloop-sp ls)))
    (let* ((i (aref (uloop-stack ls) (uloop-sp ls)))
           (st (%make-uslot i)))
      (setf (uslot-conn st) c
            (uslot-fd st) fd
            (uslot-state st) :open
            (aref (uloop-slots ls) i) st
            (gethash fd (uloop-fdmap ls)) st)
      st))

  ;;;; -------------------------------------------------------------------------
  ;;;; Completion handlers
  ;;;; -------------------------------------------------------------------------

  (defun ul-on-accept (ls lfd res fl)
    ;; IORING_CQE_F_MORE means the multishot accept keeps running; without it
    ;; a fresh accept SQE has to be armed or no further connection is taken.
    (if (/= 0 (logand fl +ul-cqe-more+))
        (setf (gethash lfd (uloop-armed ls)) t)
        (remhash lfd (uloop-armed ls)))
    (when (and (integerp res) (>= res 0))
      (cond
        ((or (uloop-shutdown ls) (null (gethash lfd (uloop-listener-map ls))))
         (ignore-errors (%libc-close res)))
        (t
         (handler-case
             (let* ((sdb (make-session-db (uloop-shared-db ls)))
                    (sess (make-pg-session sdb))
                    (c (%make-conn :sock nil :fd res :sess sess :sdb sdb))
                    (st (ul-alloc ls res c)))
               (if st
                   (progn
                     (ul-tune-fd ls res)
                     (setf (gethash res (uloop-conns ls)) c))
                   ;; every slot is busy: refuse this client cleanly
                   (progn
                     (ignore-errors (finish-session-db c))
                     (ignore-errors (%libc-close res)))))
           (error () (ignore-errors (%libc-close res)))))))
    ;; a failing accept must never turn the re-arm into a hot spin
    (when (and (integerp res) (< res 0))
      (incf (uloop-eagain ls)))
    t)

  (defun ul-on-recv (ls st res)
    (setf (uslot-pending-recv st) nil)
    (let ((c (uslot-conn st)))
      (when c
        (cond
          ((and (integerp res) (> res 0))
           (let ((chunk (make-octet-vec res)))
             (handler-case
                 (progn
                   (arterial:uring-buf-get (uloop-ring ls) (uslot-index st) 0
                                           chunk 0 res)
                   (pg-handle-bytes (conn-sess c) chunk))
               (error () (setf (uslot-eof st) t)))
             (handler-case (conn-drain-session-output c) (error () nil))))
          ((eql res +ul-eagain+) (incf (uloop-eagain ls)))
          (t (setf (uslot-eof st) t)))))   ; 0 = peer closed, <0 = error
    t)

  (defun ul-on-send (ls st res)
    (setf (uslot-pending-send st) nil)
    (let ((c (uslot-conn st)))
      (when c
        (cond
          ((and (integerp res) (> res 0))
           (let ((ns (+ (conn-outstart c) res)))
             (if (>= ns (conn-outend c))
                 (setf (conn-outstart c) 0
                       (conn-outend c) 0)
                 (setf (conn-outstart c) ns))))
          ((eql res +ul-eagain+) (incf (uloop-eagain ls)))
          (t
           ;; peer gone or write error: drop the queue so the slot can retire
           (setf (uslot-eof st) t
                 (conn-outstart c) 0
                 (conn-outend c) 0)))))
    t)

  (defun ul-handle-cqe (ls i)
    (let* ((cqes (uloop-cqes ls))
           (b (* 2 i))
           (res (aref cqes b))
           (tag (aref cqes (1+ b)))
           (kind (mod tag 4))
           (fd (floor tag 4)))
      (cond
        ((= kind +ul-kind-accept+)
         (ul-on-accept ls fd res (aref (uloop-flags ls) i)))
        ((= kind +ul-kind-recv+)
         (let ((st (gethash fd (uloop-fdmap ls))))
           (when (and st (eql (uslot-fd st) fd))
             (ul-on-recv ls st res))))
        ((= kind +ul-kind-send+)
         (let ((st (gethash fd (uloop-fdmap ls))))
           (when (and st (eql (uslot-fd st) fd))
             (ul-on-send ls st res))))
        ;; unknown tag kind: ignore, never crash the worker
        (t nil)))
    t)

  ;;;; -------------------------------------------------------------------------
  ;;;; Per-slot servicing
  ;;;; -------------------------------------------------------------------------

  (defun ul-service-slot (ls st)
    "Submit the next send and/or recv for ST."
    (let* ((c (uslot-conn st))
           (fd (uslot-fd st))
           (i (uslot-index st)))
      (when (and c (integerp fd) (eq (uslot-state st) :open))
        (let ((sess (conn-sess c)))
          (handler-case (conn-drain-session-output c) (error () nil))
          (let ((queued (- (conn-outend c) (conn-outstart c))))
            ;; one chunk of pending response bytes (never while one is in flight)
            (when (and (> queued 0) (not (uslot-pending-send st)))
              (let ((n (min +ul-send-cap+ queued)))
                (when (handler-case
                          (progn
                            (arterial:uring-buf-put (uloop-ring ls) i +ul-send-off+
                                                    (conn-outbuf c)
                                                    (conn-outstart c)
                                                    (+ (conn-outstart c) n))
                            t)
                        (error () nil))
                  (when (ul-submit ls +ul-op-send+ i fd +ul-send-off+ n
                                   (+ (* fd 4) +ul-kind-send+))
                    (setf (uslot-pending-send st) t)))))
            ;; the next read, with backpressure while a big response drains
            (when (and (not (uslot-pending-recv st))
                       (not (uslot-eof st))
                       (not (pg-closed-p sess))
                       (<= queued +ul-out-high+))
              (when (ul-submit ls +ul-op-recv+ i fd 0 +ul-recv-cap+
                               (+ (* fd 4) +ul-kind-recv+))
                (setf (uslot-pending-recv st) t)))))))
    (values))

  (defun ul-maybe-close (ls st)
    "Release a finished slot once its output is flushed and no op is in flight."
    (when (eq (uslot-state st) :open)
      (let* ((c (uslot-conn st))
             (sess (and c (conn-sess c))))
        (when (and c
                   (or (uslot-eof st) (and sess (pg-closed-p sess)))
                   (not (uslot-pending-recv st))
                   (not (uslot-pending-send st))
                   (>= (conn-outstart c) (conn-outend c)))
          (ul-release ls st))))
    (values))

  ;;;; -------------------------------------------------------------------------
  ;;;; Signal polling and main loop
  ;;;; -------------------------------------------------------------------------

  (defun ul-signal-ready (ls timeout-ms)
    "Poll the private epoll fd for the signalfd; NIL means nothing pending.
TIMEOUT-MS 0 makes the poll non-blocking, which is how the loop checks for a
shutdown signal right after every io_uring batch (a SIG_BLOCK'ed signalfd never
wakes io_uring_enter)."
    (let* ((ev (uloop-eev ls))
           (r (handler-case
                  (progn
                    (fill ev 0)
                    (arterial:epoll-wait (uloop-sige ls) ev 4 timeout-ms))
                (error () 0))))
      (cond
        ((integerp r) (> r 0))
        ((vectorp r)
         (let* ((src (if (eq r ev) ev r))
                (n (floor (length src) 2))
                (hit nil))
           (dotimes (i n hit)
             (unless (and (zerop (aref src (* 2 i)))
                          (zerop (aref src (1+ (* 2 i)))))
               (setq hit t)))))
        ((consp r) t)
        (t nil))))

  (defun ul-local-work-p (ls)
    "T when the loop still has work it can submit without waiting for the ring.

True when the batch limit cut off further SQEs, or when an open slot holds
queued response bytes that no in-flight send covers (a response larger than one
send chunk).  In that case the batch is issued with min-complete=0 so queued
output drains immediately instead of sleeping in io_uring_enter."
    (when (>= (uloop-opcount ls) +ul-max-batch+)
      (return-from ul-local-work-p t))
    (let ((slots (uloop-slots ls)))
      (dotimes (i +ul-slots+ nil)
        (let ((st (aref slots i)))
          (when (and st
                     (eq (uslot-state st) :open)
                     (not (uslot-pending-send st))
                     (not (uslot-eof st)))
            (let ((c (uslot-conn st)))
              (when (and c (> (conn-outend c) (conn-outstart c)))
                (return-from ul-local-work-p t))))))))

  (defun ul-loop (ls)
    "Serve pgwire sessions until a shutdown signal arrives.

Each iteration queues the accept SQEs plus one send/recv per open slot and
submits the whole batch through a single direct io_uring_enter carrying an
EXT_ARG timeout of +ul-ring-timeout-ms+ ms.  The call submits every queued SQE
and then sleeps until ANY accept/recv/send CQE completes (waking in ~0.040 ms),
returning 0 on ETIME; with local work pending it asks for min-complete=0 so
queued output is submitted without waiting at all."
    (let ((slots (uloop-slots ls)))
      (loop while (not (uloop-shutdown ls))
            do (handler-case
                   (progn
                     (setf (uloop-opcount ls) 0
                           (uloop-eagain ls) 0)
                     (ul-queue-accepts ls)
                     (let ((n +ul-slots+)
                           (cur (uloop-cursor ls)))
                       (dotimes (k n)
                         (let ((st (aref slots (mod (+ cur k) n))))
                           (when (and st (eq (uslot-state st) :open))
                             (handler-case (ul-service-slot ls st)
                               (error () (setf (uslot-eof st) t))))))
                       (setf (uloop-cursor ls) (mod (1+ cur) n)))
                     (let* ((ops (uloop-opcount ls))
                            (wait (if (ul-local-work-p ls) 0 1))
                            (nc (progn
                                  (fill (uloop-flags ls) 0)
                                  (handler-case
                                      (arterial:uring-exec-batch
                                       (uloop-ring ls) (uloop-ops ls) ops
                                       (uloop-cqes ls) +ul-max-cqes+
                                       wait (uloop-flags ls)
                                       +ul-ring-timeout-ms+)
                                    (error () 0))))
                            (nc (max 0 (min (if (integerp nc) nc 0)
                                            +ul-max-cqes+))))
                       (dotimes (i nc)
                         (handler-case (ul-handle-cqe ls i) (error () nil)))
                       (dotimes (i +ul-slots+)
                         (let ((st (aref slots i)))
                           (when st
                             (handler-case (ul-maybe-close ls st)
                               (error () nil)))))
                       ;; The signalfd is checked non-blockingly after every
                       ;; batch: zero polling sleep, zero epoll wait on the
                       ;; ring fd.
                       (when (ul-signal-ready ls 0)
                         (%drain-signalfd (uloop-sfd ls) (uloop-sigbuf ls))
                         (setf (uloop-shutdown ls) t))))
                 (error ()
                   (%drain-signalfd (uloop-sfd ls) (uloop-sigbuf ls))
                   (setf (uloop-shutdown ls) t))))
      ;; teardown: close every client fd, the ring and the private epoll fd
      (dotimes (i +ul-slots+)
        (let ((st (aref slots i)))
          (when st (handler-case (ul-release ls st) (error () nil)))))
      (when (uloop-ring ls)
        (ignore-errors (arterial:uring-close (uloop-ring ls)))
        (setf (uloop-ring ls) nil))
      (when (uloop-sige ls)
        (ignore-errors (%libc-close (uloop-sige ls)))
        (setf (uloop-sige ls) nil))
      t))

  ;;;; -------------------------------------------------------------------------
  ;;;; Entry point
  ;;;; -------------------------------------------------------------------------

  (defun uring-event-loop (listeners listener-map conns shared-db sfd sigbuf)
    "Serve pgwire sessions from an io_uring event loop.

Returns T when the loop ran and shut down (the caller skips epoll and proceeds
straight to teardown), or NIL when io_uring could not be initialised (the
caller falls back to the epoll server-event-loop)."
    (let ((ring (handler-case
                    (arterial:uring-open :entries +ul-ring-entries+
                                         :max-slots +ul-slots+
                                         :buf-size +ul-ring-buf-size+)
                  (error () nil)))
          (sige nil))
      (when ring
        ;; private epoll fd watching ONLY the signalfd: the ring fd itself is
        ;; never added to an epoll set (Linux 6.12 defers task_work there and
        ;; delays the wakeup to ~25 ms).
        (setq sige (handler-case (arterial:epoll-create) (error () nil)))
        (when (and sige (integerp sfd) (>= sfd 0))
          (handler-case (arterial:epoll-ctl sige +epoll-add+ sfd +epoll-in+ sfd)
            (error () nil))))
      (cond
        ((or (null ring) (null sige))
         (when sige (ignore-errors (%libc-close sige)))
         (when ring (ignore-errors (arterial:uring-close ring)))
         nil)
        (t
         (let ((ls (%make-uloop
                    :ring ring
                    :sige sige
                    :listeners listeners
                    :listener-map listener-map
                    :conns conns
                    :shared-db shared-db
                    :sfd sfd
                    :sigbuf sigbuf
                    :optbuf (handler-case
                                (let ((p (arterial:foreign-alloc 4)))
                                  (arterial:foreign-write-bytes
                                   p (make-octet-vec 4 1) 0 1)
                                  p)
                              (error () nil))
                    :slots (make-array +ul-slots+ :initial-element nil)
                    :fdmap (make-hash-table :test 'eql)
                    :armed (make-hash-table :test 'eql)
                    :stack (let ((v (make-array +ul-slots+ :initial-element 0)))
                             (dotimes (i +ul-slots+ v) (setf (aref v i) i)))
                    :sp +ul-slots+
                    :ops (make-array (* 6 +ul-max-batch+) :initial-element 0)
                    :cqes (make-array (* 2 +ul-max-cqes+) :initial-element 0)
                    :flags (make-array +ul-max-cqes+ :initial-element 0)
                    :eev (make-array 8 :initial-element 0))))
           (handler-case
               (ul-loop ls)
             (error ()
               (dotimes (i +ul-slots+)
                 (let ((st (aref (uloop-slots ls) i)))
                   (when st (ignore-errors (ul-release ls st)))))
               (when (uloop-ring ls)
                 (ignore-errors (arterial:uring-close (uloop-ring ls)))
                 (setf (uloop-ring ls) nil))
               (when (uloop-sige ls)
                 (ignore-errors (%libc-close (uloop-sige ls)))
                 (setf (uloop-sige ls) nil))
               t)))))))
  ; end #+arterial
  )
