(in-package #:asql.server)
;;; Multi-worker SO_REUSEPORT TCP server hosting PostgreSQL v3 wire sessions (M4b)
;;;
;;; Design
;;; ------
;;; One single-threaded event loop owns every connection:
;;;
;;;   * ASQL_WORKERS listeners are bound on the same address with SO_REUSEPORT
;;;     so the kernel load-balances incoming connections between them.
;;;   * epoll drives readiness (EPOLLIN/EPOLLOUT) for listeners, clients and a
;;;     signalfd; every socket is non-blocking, so a slow reader or a 1-byte
;;;     drip reader never stalls the loop.
;;;   * Each accepted connection owns an isolated pgwire session (input buffer,
;;;     prepared statements, portals, transaction state) whose DB handle shares
;;;     the catalog/storage structures with the other sessions.  Transaction
;;;     flags (BEGIN/COMMIT/ROLLBACK) are per connection.
;;;   * SIGINT/SIGTERM/SIGPIPE are blocked and read through a signalfd so that
;;;     shutdown is a clean loop exit: every client fd, listener, signalfd and
;;;     the epoll fd are closed, the database is closed and the process exits 0.
;;;
;;; Every connection/frame handler is wrapped in handler-case: a malformed
;;; packet, a broken socket or a failing statement must never take the server
;;; down (unhandled errors in deep frames can crash Arterial).

#+arterial
(progn

  ;;;; -------------------------------------------------------------------------
  ;;;; Constants
  ;;;; -------------------------------------------------------------------------

  (defconstant +epoll-in+ 1)
  (defconstant +epoll-out+ 4)
  (defconstant +epoll-err+ 8)
  (defconstant +epoll-hup+ 16)
  (defconstant +epoll-add+ 1)
  (defconstant +epoll-del+ 2)
  (defconstant +epoll-mod+ 3)

  (defconstant +sig-block+ 0)
  (defconstant +sigint+ 2)
  (defconstant +sigpipe+ 13)
  (defconstant +sigterm+ 15)
  (defconstant +sfd-nonblock+ #x800)
  (defconstant +sfd-cloexec+ #x80000)

  (defconstant +read-chunk+ 65536)
  (defconstant +max-events+ 256)
  (defconstant +epoll-timeout-ms+ 250)

  ;;;; -------------------------------------------------------------------------
  ;;;; Minimal libc FFI (signalfd plumbing and raw fd close only; all sockets
  ;;;; go through Arterial's built-in networking API)
  ;;;; -------------------------------------------------------------------------

  (defvar *libc-handle* nil)
  (defvar *libc-symbols* nil)

  (defun %libc-symbol (name)
    (unless *libc-handle*
      (setq *libc-handle* (arterial:foreign-open)))
    (let ((hit (assoc name *libc-symbols* :test #'string=)))
      (if hit
          (cdr hit)
          (let ((sym (arterial:foreign-symbol name *libc-handle*)))
            (push (cons name sym) *libc-symbols*)
            sym))))

  (defun %libc-close (fd)
    (when (and (integerp fd) (>= fd 0))
      (ignore-errors
        (arterial:foreign-call (%libc-symbol "close") :int :int fd)))
    t)

  (defun %setup-signalfd ()
    "Block SIGINT/SIGTERM/SIGPIPE and return a non-blocking signalfd, or NIL.
SIGPIPE is blocked so a write to a vanished peer yields EPIPE instead of
killing the process."
    (handler-case
        (let ((set (arterial:foreign-alloc 128))
              (old (arterial:foreign-alloc 128)))
          (arterial:foreign-call (%libc-symbol "sigemptyset") :int :pointer set)
          (arterial:foreign-call (%libc-symbol "sigaddset") :int :pointer set
                                 :int +sigint+)
          (arterial:foreign-call (%libc-symbol "sigaddset") :int :pointer set
                                 :int +sigterm+)
          (arterial:foreign-call (%libc-symbol "sigaddset") :int :pointer set
                                 :int +sigpipe+)
          (arterial:foreign-call (%libc-symbol "sigprocmask") :int
                                 :int +sig-block+ :pointer set :pointer old)
          (let ((sfd (arterial:foreign-call
                      (%libc-symbol "signalfd") :int :int -1 :pointer set
                      :int (logior +sfd-nonblock+ +sfd-cloexec+))))
            (and (integerp sfd) (>= sfd 0) sfd)))
      (error () nil)))

  (defun %drain-signalfd (sfd buf)
    (when (and (integerp sfd) buf)
      (ignore-errors
        (arterial:foreign-call (%libc-symbol "read") :long
                               :int sfd :pointer buf :long 128)))
    t)

  ;;;; -------------------------------------------------------------------------
  ;;;; Socket normalization helpers
  ;;;;
  ;;;; Arterial's tcp-accept-nb may hand back either a socket object or a raw
  ;;;; descriptor; the helpers below accept both shapes.
  ;;;; -------------------------------------------------------------------------

  (defun sock-fd-of (s)
    (cond ((null s) nil)
          ((integerp s) s)
          (t (handler-case (arterial:socket-fd s) (error () nil)))))

  (defun sock-prepare (s)
    "Best-effort non-blocking + TCP_NODELAY on an accepted socket."
    (handler-case (arterial:socket-set-nonblock s t) (error () nil))
    (handler-case (arterial:socket-set-nodelay s t) (error () nil))
    t)

  (defun sock-close-safe (s fd)
    "Close S (socket object or raw fd) without ever signaling."
    (cond
      ((null s) nil)
      ((integerp s)
       (handler-case (arterial:socket-close s)
         (error () (%libc-close (or fd s)))))
      (t
       (let ((done nil))
         (handler-case (progn (arterial:socket-close s) (setq done t))
           (error () nil))
         (when (and (not done) (integerp fd) (>= fd 0))
           (%libc-close fd)))))
    t)

  ;;;; -------------------------------------------------------------------------
  ;;;; Connection structure
  ;;;; -------------------------------------------------------------------------

  (defstruct (conn (:constructor %make-conn))
    sock                       ; value returned by tcp-accept-nb
    fd                         ; integer descriptor
    sess                       ; pgwire session (asql.pgwire)
    sdb                        ; per-connection DB view (tx state isolated)
    (io-mode :unknown)         ; :object | :fd (probed lazily)
    (inbuf (make-octet-vec +read-chunk+))
    (outbuf (make-octet-vec 0))
    (outstart 0)
    (outend 0)
    (interest +epoll-in+)
    (eof nil))

  ;; Arterial's socket-read-nb / socket-write-nb take the raw integer fd
  ;; (tcp-accept-nb hands back exactly that).  NIL means EAGAIN.
  (defun conn-read-nb (c buf)
    (arterial:socket-read-nb (conn-fd c) buf :start 0 :end (length buf)))

  (defun conn-write-nb (c buf start end)
    (arterial:socket-write-nb (conn-fd c) buf :start start :end end))

  ;;;; -------------------------------------------------------------------------
  ;;;; Per-connection database view
  ;;;; -------------------------------------------------------------------------
  ;;;
  ;;; The committed catalog/storage is shared between connections.  Each
  ;;; connection additionally owns its transaction state (tx-active, undo
  ;;; snapshot, savepoints, replay log); while it is inside BEGIN ... COMMIT it
  ;;; works on a private copy of the rows so uncommitted writes never leak to
  ;;; another connection, and COMMIT merges its changes into the latest
  ;;; committed catalog (see ASQL.EXEC::EXEC-COMMIT).

  (defvar *session-tx-seq* 0)

  (defun make-session-tx-manager (shared-txm)
    "A private transaction manager for one connection.
It shares the WAL and pager with SHARED-TXM (so commit durability is the same)
but owns its ACTIVE flag, undo log and savepoints so concurrent connections can
each sit inside their own BEGIN ... COMMIT.  Its transaction ids come from a
per-session range to keep them distinct in the write-ahead log."
    (when shared-txm
      (let ((tm (asql.wal::make-tx-manager
                 :wal (asql.wal::tx-manager-wal shared-txm)
                 :pager (asql.wal::tx-manager-pager shared-txm))))
        (setf (asql.wal::tx-manager-next-tx-id tm)
              (ash (incf *session-tx-seq*) 20))
        tm)))

  (defun make-session-db (shared)
    "A per-connection view of SHARED.

Outside a transaction the view shares SHARED's committed catalog directly, so
autocommit statements are published at once.  BEGIN detaches the view onto a
private copy of the rows (see ASQL.EXEC::DETACH-DB-VIEW) so the transaction's
writes stay invisible to every other connection, ROLLBACK drops the copy, and
COMMIT replays the recorded changes onto SHARED's latest committed catalog
(see ASQL.EXEC::EXEC-COMMIT) before persisting once through SHARED."
    (let ((db (asql.exec::%make-asql-db
               :tables (asql.exec::asql-db-tables shared)
               :indexes (asql.exec::asql-db-indexes shared)
               :dirty-tables (make-hash-table :test 'equal)
               :dirty-indexes (make-hash-table :test 'equal)
               :layout (make-hash-table :test 'equal)
               :btree-roots (make-hash-table :test 'equal)
               :path (asql.exec::asql-db-path shared))))
      (setf (asql.exec::asql-db-pager db) (asql.exec::asql-db-pager shared)
            (asql.exec::asql-db-wal db) (asql.exec::asql-db-wal shared)
            (asql.exec::asql-db-shared db) shared
            (asql.exec::asql-db-txm db)
            (make-session-tx-manager (asql.exec::asql-db-txm shared)))
      db))

  (defun finish-session-db (c)
    "Drop a connection's transaction state without touching shared data."
    (let ((sdb (conn-sdb c)))
      (when sdb
        (ignore-errors
          (setf (asql.exec::asql-db-tx-active sdb) nil
                (asql.exec::asql-db-tx-snapshot sdb) nil
                (asql.exec::asql-db-txlog sdb) nil
                (asql.exec::asql-db-savepoints sdb) nil)))))

  ;;;; -------------------------------------------------------------------------
  ;;;; Output buffering
  ;;;; -------------------------------------------------------------------------

  (defun conn-append-output (c vec)
    (when (and vec (vectorp vec) (> (length vec) 0))
      (let ((start (conn-outstart c))
            (end (conn-outend c)))
        ;; compact consumed prefix so the free space stays at the tail
        (when (> start 0)
          (when (> end start)
            (replace (conn-outbuf c) (conn-outbuf c)
                     :start1 0 :start2 start :end2 end))
          (setq end (- end start) start 0)
          (setf (conn-outstart c) 0
                (conn-outend c) end))
        (let* ((vlen (length vec))
               (need (+ end vlen))
               (cap (length (conn-outbuf c))))
          (when (< cap need)
            (let ((nb (make-octet-vec (max need (* 2 (max cap 4096))))))
              (when (> end 0)
                (replace nb (conn-outbuf c) :end2 end))
              (setf (conn-outbuf c) nb)))
          (replace (conn-outbuf c) vec :start1 end)
          (setf (conn-outend c) need)))))
    (values))

  (defun conn-drain-session-output (c)
    (let ((out (pg-take-output (conn-sess c))))
      (when out (conn-append-output c out)))
    (values))

  (defun conn-flush (c)
    "Try to write pending output.  Returns T when the queue is empty."
    (loop
      (when (>= (conn-outstart c) (conn-outend c))
        (setf (conn-outstart c) 0
              (conn-outend c) 0)
        (return t))
      (let ((k (handler-case
                   (conn-write-nb c (conn-outbuf c)
                                  (conn-outstart c) (conn-outend c))
                 (error () (setf (conn-eof c) t) -1))))
        (cond ((null k) (return nil))                  ; EAGAIN
              ((eql k 0) (return nil))                 ; spurious, retry later
              ((or (not (integerp k)) (< k 0))
               (setf (conn-eof c) t)
               (return nil))
              (t (incf (conn-outstart c) k))))))

  (defun conn-want-events (c)
    (logior +epoll-in+
            (if (< (conn-outstart c) (conn-outend c)) +epoll-out+ 0)))

  (defun conn-update-epoll (c epfd)
    (let ((want (conn-want-events c)))
      (when (/= want (conn-interest c))
        (handler-case
            (progn
              (arterial:epoll-ctl epfd +epoll-mod+ (conn-fd c) want (conn-fd c))
              (setf (conn-interest c) want))
          (error () nil))))
    (values))

  ;;;; -------------------------------------------------------------------------
  ;;;; Connection lifecycle
  ;;;; -------------------------------------------------------------------------

  (defun conn-read-loop (c)
    "Read whatever is available and feed it to the pgwire session."
    (loop repeat 16
          while (and (not (conn-eof c))
                     (not (pg-closed-p (conn-sess c))))
          do (let ((n (handler-case
                          (conn-read-nb c (conn-inbuf c))
                        (error () (setf (conn-eof c) t) -1))))
               (cond ((null n) (return))               ; EAGAIN
                     ((or (not (integerp n)) (< n 0))
                      (setf (conn-eof c) t)
                      (return))
                     ((zerop n)                        ; peer closed
                      (setf (conn-eof c) t)
                      (return))
                     (t
                      (let ((chunk (make-octet-vec n)))
                        (replace chunk (conn-inbuf c) :end2 n)
                        (handler-case
                            (pg-handle-bytes (conn-sess c) chunk)
                          (error () (setf (conn-eof c) t))))))))
    (values))

  (defun close-conn (c epfd conns)
    (let ((fd (conn-fd c)))
      (when (integerp fd)
        (when epfd
          (ignore-errors (arterial:epoll-ctl epfd +epoll-del+ fd 0 fd)))
        (when conns
          (ignore-errors (remhash fd conns))))
      (when (conn-sess c)
        (ignore-errors (asql.pgwire::pg-unregister-session (conn-sess c))))
      (finish-session-db c)
      (sock-close-safe (conn-sock c) fd)
      (setf (conn-sock c) nil
            (conn-eof c) t))
    (values))

  (defun conn-out-pending-p (c)
    (let ((sess (conn-sess c)))
      (or (< (conn-outstart c) (conn-outend c))
          (and sess (> (asql.pgwire::pg-session-outtotal sess) 0)))))

  (defun flush-pending-conns (conns epfd)
    "Drain and flush pending outbound bytes for any open connection (e.g. async NOTIFY)."
    (let ((to-close nil))
      (maphash (lambda (fd c)
                 (declare (ignore fd))
                 (when (and c (not (conn-eof c)) (conn-out-pending-p c))
                   (handler-case
                       (progn
                         (when (conn-sess c)
                           (conn-drain-session-output c))
                         (conn-flush c)
                         (conn-update-epoll c epfd)
                         (when (or (conn-eof c)
                                   (and (conn-sess c) (pg-closed-p (conn-sess c))))
                           (ignore-errors (conn-flush c))
                           (push c to-close)))
                     (error ()
                       (push c to-close)))))
               conns)
      (dolist (c to-close)
        (ignore-errors (close-conn c epfd conns))))
    (values))

  (defun service-conn (c epfd ev conns shared-db)
    (when (or (/= 0 (logand ev +epoll-in+))
              (/= 0 (logand ev (logior +epoll-err+ +epoll-hup+))))
      (conn-read-loop c))
    (conn-drain-session-output c)
    (conn-flush c)
    (conn-update-epoll c epfd)
    (when (or (conn-eof c) (pg-closed-p (conn-sess c)))
      ;; one last write attempt for a queued error frame, then close
      (ignore-errors (conn-flush c))
      (close-conn c epfd conns))
    (values))

  (defun accept-loop (listener epfd conns shared-db)
    (loop repeat 64
          do (let ((s (handler-case
                          (arterial:tcp-accept-nb listener :nodelay t)
                        (error () nil))))
               (unless s (return))
               (let ((fd (sock-fd-of s)))
                 (if (null fd)
                     (sock-close-safe s nil)
                     (handler-case
                         (let* ((sdb (make-session-db shared-db))
                                (sess (make-pg-session sdb))
                                (c (%make-conn :sock s :fd fd :sess sess :sdb sdb)))
                           (sock-prepare s)
                           (setf (gethash fd conns) c)
                           (arterial:epoll-ctl epfd +epoll-add+ fd +epoll-in+ fd))
                       (error ()
                         (sock-close-safe s fd)
                         (remhash fd conns)))))))
    (values))

  ;;;; -------------------------------------------------------------------------
  ;;;; Event loop
  ;;;; -------------------------------------------------------------------------

  (defun decode-epoll-events (r events)
    "Normalize an epoll-wait result into a list of (EVENTS . DATA) pairs."
    (cond
      ((integerp r)
       (let ((n (max 0 (min r (floor (length events) 2))))
             (out nil))
         (dotimes (i n (nreverse out))
           (push (cons (aref events (* 2 i)) (aref events (1+ (* 2 i)))) out))))
      ((vectorp r)
       (let ((src (if (eq r events) events r))
             (n (floor (length (if (eq r events) events r)) 2))
             (out nil))
         (dotimes (i n (nreverse out))
           (push (cons (aref src (* 2 i)) (aref src (1+ (* 2 i)))) out))))
      ((listp r)
       (let ((out nil))
         (dolist (p r (nreverse out))
           (push (if (consp p) (cons (car p) (cdr p)) (cons 0 0)) out))))
      (t nil)))

  (defun server-event-loop (epfd listeners conns shared-db sfd sigbuf)
    (let ((events (make-array (* 2 +max-events+) :initial-element 0))
          (shutdown nil))
      (loop while (not shutdown)
            do (let* ((r (handler-case
                             (arterial:epoll-wait epfd events +max-events+
                                                  +epoll-timeout-ms+)
                           (error () 0)))
                      (pairs (decode-epoll-events r events)))
                 (dolist (pair pairs)
                   (unless shutdown
                     (let ((ev (car pair))
                           (data (cdr pair)))
                       (handler-case
                           (cond
                             ((and (integerp sfd) (= data sfd))
                              (%drain-signalfd sfd sigbuf)
                              (setq shutdown t))
                             (t
                              (let ((lst (gethash data listeners))
                                    (c (gethash data conns)))
                                (cond
                                  (lst (accept-loop lst epfd conns shared-db))
                                  (c (service-conn c epfd ev conns shared-db)
                                     (flush-pending-conns conns epfd))))))
                         (error ()
                           (let ((c (gethash data conns)))
                             (when c
                               (ignore-errors (close-conn c epfd conns)))))))))))
      :shutdown))

  ;;;; -------------------------------------------------------------------------
  ;;;; Server entry point
  ;;;; -------------------------------------------------------------------------

  (defun env-int (name default)
    (let ((v (get-env name)))
      (if (and v (> (length (string-trim-ws v)) 0))
          (handler-case (parse-integer (string-trim-ws v))
            (error () default))
          default)))

  (defun bind-listener (host port)
    (handler-case
        (let ((l (arterial:tcp-listen port :host host :backlog 128 :reuseport t)))
          ;; tcp-accept-nb refuses a blocking listener; make it non-blocking
          (handler-case (arterial:socket-set-nonblock l t) (error () nil))
          l)
      (error (e)
        (error 'io-error
               :message (format nil "cannot listen on ~A:~D: ~A" host port e)))))

  (defun run-pgwire-server (&key host port workers db-path)
    "Serve pgwire v3 on HOST:PORT until SIGTERM/SIGINT, then exit cleanly.
Defaults come from ASQL_HOST / ASQL_PORT / ASQL_WORKERS / ASQL_DB."
    (let* ((host (or host
                     (let ((h (get-env "ASQL_HOST")))
                       (if (and h (> (length (string-trim-ws h)) 0))
                           (string-trim-ws h)
                           "127.0.0.1"))))
           (port (or port (env-int "ASQL_PORT" 0)))
           (workers (max 1 (min 64 (or workers (env-int "ASQL_WORKERS" 2)))))
           (db-path (or db-path (get-env "ASQL_DB") ":memory:"))
           (shared-db (open-db db-path))
           (listeners nil)
           (conns (make-hash-table :test 'eql))
           (listener-map (make-hash-table :test 'eql))
           (epfd nil)
           (sfd nil)
           (sigbuf nil))
      (unwind-protect
           (progn
             ;; 1. shutdown signal plumbing before any socket exists
             (setq sfd (%setup-signalfd)
                   sigbuf (arterial:foreign-alloc 128))
             ;; 2. worker 0 establishes the effective port, then READY is flushed
             (let* ((l0 (bind-listener host port))
                    (actual (handler-case
                                (arterial:socket-local-port l0)
                              (error () port))))
               (push l0 listeners)
               (let ((lfd (sock-fd-of l0)))
                 (when lfd (setf (gethash lfd listener-map) l0)))
               (format *standard-output* "READY ~D~%" actual)
               (finish-output *standard-output*)
               ;; 3. extra SO_REUSEPORT workers share the same port
               (loop for i from 1 below workers
                     do (let ((li (handler-case (bind-listener host actual)
                                    (error () nil))))
                          (when li
                            (push li listeners)
                            (let ((lfd (sock-fd-of li)))
                              (when lfd
                                (setf (gethash lfd listener-map) li))))))
               ;; 3b. io_uring loop (P2-2); it tears everything down itself
               (unless (equal (get-env "ASQL_USE_URING") "0")
                 (when (uring-event-loop listeners listener-map conns shared-db sfd sigbuf)
                   (return-from run-pgwire-server (values))))
               ;; 4. epoll set: listeners + signalfd
               (setq epfd (arterial:epoll-create))
               (when epfd
                 (dolist (l listeners)
                   (let ((lfd (sock-fd-of l)))
                     (when lfd
                       (arterial:epoll-ctl epfd +epoll-add+ lfd +epoll-in+ lfd))))
                 (when sfd
                   (arterial:epoll-ctl epfd +epoll-add+ sfd +epoll-in+ sfd)))
               ;; 5. serve until a shutdown signal arrives
               (if epfd
                   (server-event-loop epfd listener-map conns shared-db sfd sigbuf)
                   (progn
                     (format *error-output* "ERROR: epoll-create failed~%")
                     (finish-output *error-output*)))))
        ;; teardown: close every client, listener, signalfd, epoll fd and the DB
        (maphash (lambda (fd c)
                   (declare (ignore fd))
                   (when epfd
                     (ignore-errors
                       (arterial:epoll-ctl epfd +epoll-del+ (conn-fd c)
                                           0 (conn-fd c))))
                   (when (conn-sess c)
        (ignore-errors (asql.pgwire::pg-unregister-session (conn-sess c))))
      (finish-session-db c)
                   (sock-close-safe (conn-sock c) (conn-fd c)))
                 conns)
        (clrhash conns)
        (dolist (l listeners)
          (sock-close-safe l (sock-fd-of l)))
        (when sfd (%libc-close sfd))
        (when epfd (%libc-close epfd))
        (ignore-errors (close-db shared-db))
        (ignore-errors (finish-output *standard-output*)))
      (values)))
  ; end #+arterial

#-arterial
(defun run-pgwire-server (&rest args)
  (declare (ignore args))
  (error 'sql-unsupported-error
         :message "the pgwire TCP server requires the Arterial networking runtime"))


