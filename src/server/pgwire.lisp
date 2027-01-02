(in-package #:asql.pgwire)
;;; PostgreSQL v3 wire protocol codec & state machine (M4)
;;;
;;; Pure in-memory: the caller feeds raw bytes in (PG-HANDLE-BYTES) and drains
;;; pending wire output (PG-TAKE-OUTPUT).  No sockets, epoll, io_uring or threads
;;; live here -- the server layer (src/server/uring-server.lisp) does that.
;;;
;;; Supported: SSLRequest, StartupMessage (trust auth), Simple query ('Q'),
;;; Extended query ('P' 'B' 'D' 'E' 'C' 'H' 'S'), Terminate ('X'), partial
;;; (1-byte drip) reads, pipelining, error recovery on Sync.

;;;; ---------------------------------------------------------------------------
;;;; Protocol constants
;;;; ---------------------------------------------------------------------------

(defparameter +pg-protocol-v3+ #x00030000)      ; 196608 = 3.0
(defparameter +pg-cancel-request+ #x04d2162e)   ; 80877102
(defparameter +pg-ssl-request+ #x04d2162f)      ; 80877103
(defparameter +pg-gssenc-request+ #x04d21630)   ; 80877104
(defparameter +pg-max-frame+ (* 16 1024 1024))  ; 16 MiB hard cap

;; Message type bytes (ASCII codes, listed as literals for portability).
(defparameter +tag-parse+ 80)        ; 'P'
(defparameter +tag-bind+ 66)         ; 'B'
(defparameter +tag-describe+ 68)     ; 'D'
(defparameter +tag-execute+ 69)      ; 'E'
(defparameter +tag-close+ 67)        ; 'C'
(defparameter +tag-sync+ 83)         ; 'S'
(defparameter +tag-flush+ 72)        ; 'H'
(defparameter +tag-terminate+ 88)    ; 'X'
(defparameter +tag-query+ 81)        ; 'Q'
(defparameter +tag-copy-data+ 100)   ; 'd'
(defparameter +tag-copy-done+ 99)    ; 'c'
(defparameter +tag-copy-fail+ 102)   ; 'f'

(defparameter +r-auth-ok+ 82)                ; 'R'
(defparameter +r-parameter-status+ 83)       ; 'S'
(defparameter +r-backend-key-data+ 75)       ; 'K'
(defparameter +r-ready-for-query+ 90)        ; 'Z'
(defparameter +r-row-description+ 84)        ; 'T'
(defparameter +r-data-row+ 68)               ; 'D'
(defparameter +r-command-complete+ 67)       ; 'C'
(defparameter +r-empty-query+ 73)            ; 'I'
(defparameter +r-error+ 69)                  ; 'E'
(defparameter +r-parse-complete+ 49)         ; '1'
(defparameter +r-bind-complete+ 50)          ; '2'
(defparameter +r-close-complete+ 51)         ; '3'
(defparameter +r-notification-response+ 65)  ; 'A'
(defparameter +r-copy-in-response+ 71)       ; 'G'
(defparameter +r-copy-out-response+ 72)      ; 'H'
(defparameter +r-copy-data+ 100)             ; 'd'
(defparameter +r-copy-done+ 99)              ; 'c'
(defparameter +r-parameter-description+ 116) ; 't'
(defparameter +r-no-data+ 110)               ; 'n'
(defparameter +r-portal-suspended+ 115)      ; 's'

(defparameter +oid-bool+ 16)
(defparameter +oid-bytea+ 17)
(defparameter +oid-int8+ 20)
(defparameter +oid-int2+ 21)
(defparameter +oid-int4+ 23)
(defparameter +oid-text+ 25)
(defparameter +oid-float4+ 700)
(defparameter +oid-float8+ 701)
(defparameter +oid-time+ 1083)
(defparameter +oid-timestamp+ 1114)
(defparameter +oid-timestamptz+ 1184)
(defparameter +oid-timetz+ 1266)
(defparameter +oid-jsonb+ 3802)

;;;; ---------------------------------------------------------------------------
;;;; Session state
;;;; ---------------------------------------------------------------------------

(defstruct pg-stmt
  name
  sql
  (param-count 0)
  (param-oids nil))

(defstruct pg-portal
  name
  stmt
  (params #())
  (result-formats nil)
  (col-oids nil)
  (col-scales nil)
  (col-fmts nil)
  (result nil)
  (row-offset 0)
  (executed-p nil)
  (described-p nil))

(defstruct (pg-session (:constructor %make-pg-session))
  db
  ;; input accumulation buffer: simple octet vector + used length
  (inbuf (make-octet-vec 0))
  (inlen 0)
  ;; output accumulation: reusable simple octet vector + used byte count
  (outbuf (make-octet-vec 4096))
  (outtotal 0)
  ;; :startup until StartupMessage arrives, then :ready
  (state :startup)
  (closed-p nil)
  (statements nil)
  (portals nil)
  ;; startup parameters
  (user "postgres")
  (database "arterial")
  (application-name "")
  (options "")
  ;; session/transaction TimeZone tracking
  (session-tz "UTC")
  (local-tz nil)
  (tx-entry-tz "UTC")
  (tz-savepoints nil)
  ;; session/transaction standard_conforming_strings tracking (default T = "on")
  (session-scs t)
  (local-scs :unset)
  (tx-entry-scs t)
  (scs-savepoints nil)
  ;; queued (name . value) ParameterStatus frames to emit after ErrorResponse
  (pending-param-status nil)
  ;; extended-protocol error recovery: ignore everything until Sync
  (ignore-until-sync nil)
  ;; active COPY ... FROM STDIN state plist (or NIL)
  (copy-in nil)
  ;; transaction error state (ReadyForQuery 'E')
  (failed-tx nil)
  (cancel-requested nil)
  (pid 0)
  (secret 0))

(defvar *pg-session-counter* 0)
(defvar *pg-session-registry* (make-hash-table :test 'equal))
(defvar *pg-listen-channels* (make-hash-table :test 'equal))

(defun pg-unlisten-all (sess)
  "Remove SESS from every channel subscription in *PG-LISTEN-CHANNELS*."
  (let ((empty nil))
    (maphash (lambda (chan subs)
               (let ((remaining (delete sess subs :test #'eq)))
                 (if remaining
                     (setf (gethash chan *pg-listen-channels*) remaining)
                     (push chan empty))))
             *pg-listen-channels*)
    (dolist (chan empty)
      (remhash chan *pg-listen-channels*)))
  (values))

(defun pg-register-session (sess)
  (setf (gethash (cons (pg-session-pid sess) (pg-session-secret sess))
                 *pg-session-registry*)
        sess)
  sess)

(defun pg-unregister-session (sess)
  (pg-unlisten-all sess)
  (remhash (cons (pg-session-pid sess) (pg-session-secret sess))
           *pg-session-registry*)
  (values))

(defun make-pg-session (db)
  "Create a fresh pgwire session bound to the embedded DB handle DB."
  (let ((pid (incf *pg-session-counter*)))
    (%make-pg-session
     :db db
     :state :startup
     :closed-p nil
     :statements (make-hash-table :test 'equal)
     :portals (make-hash-table :test 'equal)
     :pid (+ 1000 pid)
     :secret (logand (+ (* pid 2654435761) #x5f3759df) #x7fffffff))))

(defun pg-closed-p (sess)
  "True once the session has been terminated or fatally closed."
  (and sess (pg-session-closed-p sess) t))

;;;; ---------------------------------------------------------------------------
;;;; Octet helpers
;;;; ---------------------------------------------------------------------------

(defun pg-sub-octets (buf start end)
  (let* ((n (max 0 (- end start)))
         (out (make-octet-vec n)))
    (when (> n 0)
      (replace out buf :start1 0 :start2 start :end2 end))
    out))

(defun pg-session-append-input (sess bytes)
  (let* ((len (pg-session-inlen sess))
         (need (+ len (length bytes)))
         (buf (pg-session-inbuf sess)))
    (when (> need (length buf))
      (let ((nb (make-octet-vec (max need (max 64 (* 2 (length buf)))))))
        (when (> len 0) (replace nb buf :end2 len))
        (setf (pg-session-inbuf sess) nb
              buf nb)))
    (when (> (length bytes) 0)
      (replace buf bytes :start1 len))
    (setf (pg-session-inlen sess) need)
    (values)))

(defun pg-session-consume-input (sess n)
  (let* ((len (pg-session-inlen sess))
         (buf (pg-session-inbuf sess))
         (rem (- len n)))
    (when (< rem 0) (setq rem 0))
    (when (and (> rem 0) (> n 0))
      (replace buf buf :start1 0 :start2 n :end2 len))
    (setf (pg-session-inlen sess) rem)
    (values)))

(defun pg-session-discard-input (sess)
  (setf (pg-session-inlen sess) 0)
  (values))

;;;; Growable byte sink used to build message payloads ------------------------

(defun pg-new-buf ()
  (make-array 64 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))

(defun pg-buf-u8 (b v) (vector-push-extend (logand v #xff) b))

(defun pg-buf-u16 (b v)
  (let ((u (logand v #xffff)))
    (pg-buf-u8 b (ash u -8))
    (pg-buf-u8 b u)))

(defun pg-buf-u32 (b v)
  (let ((u (logand v #xffffffff)))
    (pg-buf-u8 b (ash u -24))
    (pg-buf-u8 b (ash u -16))
    (pg-buf-u8 b (ash u -8))
    (pg-buf-u8 b u)))

(defun pg-buf-bytes (b vec &optional (start 0) end)
  (let ((stop (or end (length vec))))
    (do ((i start (1+ i)))
        ((>= i stop))
      (vector-push-extend (aref vec i) b))))

(defun pg-buf-cstr (b str)
  (let ((u (string-to-utf8 (if (stringp str) str (format nil "~A" str)))))
    (pg-buf-bytes b u)
    (pg-buf-u8 b 0)))

(defun pg-buf->octets (b)
  (let* ((n (length b))
         (out (make-octet-vec n)))
    (when (> n 0) (replace out b))
    out))

;;;; ---------------------------------------------------------------------------
;;;; Output emission (single reusable simple octet buffer per session)
;;;; ---------------------------------------------------------------------------

(defun pg-copy-bytes (dst ds src ss cnt)
  "Copy CNT bytes from SRC[SS..] into DST[DS..]; faster than REPLACE in Arterial."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum ds ss cnt))
  (dotimes (i cnt)
    (declare (type fixnum i))
    (setf (aref dst (the fixnum (+ ds i)))
          (aref src (the fixnum (+ ss i))))))

(defun pg-out-grow-buf (sess buf pos extra)
  "Grow SESS output buffer so POS + EXTRA bytes fit; return the new buffer."
  (declare (type fixnum pos extra))
  (let* ((need (+ pos extra))
         (cap (length buf))
         (new-cap (max need (max 4096 (* 2 cap))))
         (nb (make-octet-vec new-cap)))
    (when (> pos 0)
      (pg-copy-bytes nb 0 buf 0 pos))
    (setf (pg-session-outbuf sess) nb)
    nb))

(defun pg-out-ensure (sess buf pos extra)
  "Ensure BUF has space for EXTRA bytes at POS; returns (possibly new) BUF."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos extra))
  (if (<= (the fixnum (+ pos extra)) (length buf))
      buf
      (pg-out-grow-buf sess buf pos extra)))

(defun pg-out-bytes (sess vec)
  (let ((n (length vec)))
    (when (> n 0)
      (let* ((pos (pg-session-outtotal sess))
             (buf (pg-out-ensure sess (pg-session-outbuf sess) pos n)))
        (replace buf vec :start1 pos)
        (setf (pg-session-outtotal sess) (+ pos n)))))
  (values))

(defun pg-out-frame (sess tag payload)
  (let* ((plen (length payload))
         (pos (pg-session-outtotal sess))
         (buf (pg-out-ensure sess (pg-session-outbuf sess) pos (+ 5 plen))))
    (setf (aref buf pos) tag)
    (u32be-set buf (+ pos 1) (+ 4 plen))
    (when (> plen 0) (replace buf payload :start1 (+ pos 5)))
    (setf (pg-session-outtotal sess) (+ pos 5 plen)))
  (values))

(defun pg-out-empty-frame (sess tag)
  (let* ((pos (pg-session-outtotal sess))
         (buf (pg-out-ensure sess (pg-session-outbuf sess) pos 5)))
    (setf (aref buf pos) tag
          (aref buf (+ pos 1)) 0
          (aref buf (+ pos 2)) 0
          (aref buf (+ pos 3)) 0
          (aref buf (+ pos 4)) 4)
    (setf (pg-session-outtotal sess) (+ pos 5)))
  (values))

(defun pg-out-u8-frame (sess tag byte)
  (let* ((pos (pg-session-outtotal sess))
         (buf (pg-out-ensure sess (pg-session-outbuf sess) pos 6)))
    (setf (aref buf pos) tag
          (aref buf (+ pos 1)) 0
          (aref buf (+ pos 2)) 0
          (aref buf (+ pos 3)) 0
          (aref buf (+ pos 4)) 5
          (aref buf (+ pos 5)) byte)
    (setf (pg-session-outtotal sess) (+ pos 6)))
  (values))

(defun pg-take-output (sess)
  "Return (and clear) all pending outbound wire bytes, or NIL when idle."
  (let ((total (pg-session-outtotal sess)))
    (when (> total 0)
      (let* ((buf (pg-session-outbuf sess))
             (out (make-octet-vec total)))
        (pg-copy-bytes out 0 buf 0 total)
        (setf (pg-session-outtotal sess) 0)
        ;; Release oversized scratch buffers after huge queries.
        (when (> (length buf) 2097152)
          (setf (pg-session-outbuf sess) (make-octet-vec 65536)))
        out))))

;;;; ---------------------------------------------------------------------------
;;;; Session / transaction status
;;;; ---------------------------------------------------------------------------

(defun pg-db-tx-active-p (sess)
  (let ((db (pg-session-db sess)))
    (and db (asql.exec::asql-db-tx-active db) t)))

(defun pg-tx-status-char (sess)
  "ReadyForQuery status: #\\I idle, #\\T in transaction, #\\E failed transaction."
  (cond ((not (pg-db-tx-active-p sess))
         (setf (pg-session-failed-tx sess) nil)
         #\I)
        ((pg-session-failed-tx sess) #\E)
        (t #\T)))

(defun pg-out-ready (sess)
  (pg-out-u8-frame sess +r-ready-for-query+ (char-code (pg-tx-status-char sess))))

(defun pg-note-error (sess)
  "Remember that the open transaction saw an error (ReadyForQuery 'E')."
  (when (pg-db-tx-active-p sess)
    (setf (pg-session-failed-tx sess) t))
  (values))

(defun pg-flush-pending-param-status (sess)
  "Emit queued ParameterStatus frames in FIFO order (after ErrorResponse)."
  (let ((queued (pg-session-pending-param-status sess)))
    (when queued
      (setf (pg-session-pending-param-status sess) nil)
      (dolist (pair (nreverse queued))
        (pg-out-parameter-status sess (car pair) (cdr pair)))))
  (values))

(defun pg-out-error (sess code msg)
  (let ((b (pg-new-buf))
        (text (if (stringp msg) msg (format nil "~A" msg))))
    (pg-buf-u8 b 83) (pg-buf-cstr b "ERROR")     ; 'S' severity
    (pg-buf-u8 b 86) (pg-buf-cstr b "ERROR")     ; 'V' non-localized severity
    (pg-buf-u8 b 67) (pg-buf-cstr b (or code "XX000")) ; 'C' SQLSTATE
    (pg-buf-u8 b 77) (pg-buf-cstr b text)        ; 'M' message
    (pg-buf-u8 b 0)
    (pg-out-frame sess +r-error+ (pg-buf->octets b)))
  (pg-note-error sess)
  (pg-flush-pending-param-status sess)
  (values))

(defun pg-raise (code msg)
  (error 'asql-error :code code :message msg))

;;;; ---------------------------------------------------------------------------
;;;; Result rendering
;;;; ---------------------------------------------------------------------------

(defun pg-i16be-ref (buf off)
  (let ((u (u16be-ref buf off)))
    (if (>= u #x8000) (- u #x10000) u)))

(defun pg-i32be-ref (buf off)
  (let ((u (u32be-ref buf off)))
    (if (>= u #x80000000) (- u #x100000000) u)))

(defun pg-u64be-ref (buf off)
  (let ((hi (u32be-ref buf off))
        (lo (u32be-ref buf (+ off 4))))
    (if (zerop hi)
        lo
        (+ lo (* hi 4294967296)))))

(defun pg-i64be-ref (buf off)
  (let ((hi (u32be-ref buf off))
        (lo (u32be-ref buf (+ off 4))))
    (cond ((zerop hi) lo)
          ((< hi #x80000000) (+ lo (* hi 4294967296)))
          (t (+ lo (* (- hi 4294967296) 4294967296))))))

(defun pg-u32-bits-to-double (bits)
  "Convert IEEE-754 binary32 bit pattern BITS to a CL double-float."
  (let* ((u (logand bits #xffffffff))
         (sign (ash u -31))
         (exp (logand (ash u -23) #xff))
         (frac (logand u #x7fffff)))
    (cond
      ((and (zerop exp) (zerop frac))
       (u64-bits-to-double (ash sign 63)))
      ((zerop exp)
       (let ((f frac)
             (e -126))
         (loop while (zerop (logand f #x800000))
               do (setq f (ash f 1))
                  (decf e))
         (let ((dexp (+ e 1023))
               (dfrac (ash (logand f #x7fffff) 29)))
           (u64-bits-to-double (logior (ash sign 63) (ash dexp 52) dfrac)))))
      ((= exp #xff)
       (if (zerop frac)
           (u64-bits-to-double (logior (ash sign 63) (ash #x7ff 52)))
           (u64-bits-to-double (logior (ash sign 63) (ash #x7ff 52) (ash frac 29)))))
      (t
       (let ((dexp (+ exp 896))
             (dfrac (ash frac 29)))
         (u64-bits-to-double (logior (ash sign 63) (ash dexp 52) dfrac)))))))

(defun pg-double-to-u32-bits (x)
  "Convert CL float/number X to an IEEE-754 binary32 bit pattern."
  (let* ((dbits (double-to-u64-bits (float x 1.0d0)))
         (sign (logand (ash dbits -63) 1))
         (dexp (logand (ash dbits -52) #x7ff))
         (dfrac (logand dbits #xfffffffffffff)))
    (cond
      ((and (zerop dexp) (zerop dfrac))
       (ash sign 31))
      ((= dexp #x7ff)
       (if (zerop dfrac)
           (logior (ash sign 31) (ash #xff 23))
           (logior (ash sign 31) (ash #xff 23) (logior (ash dfrac -29) 1))))
      (t
       (let ((sexp (- dexp 896)))
         (cond
           ((>= sexp 255)
            (logior (ash sign 31) (ash #xff 23)))
           ((<= sexp 0)
            (let ((shift (+ 29 (- 1 sexp))))
              (if (> shift 53)
                  (ash sign 31)
                  (let* ((sig (logior #x10000000000000 dfrac))
                         (frac (ash sig (- shift))))
                    (logior (ash sign 31) (logand frac #x7fffff))))))
           (t
            (let* ((rem (logand dfrac #x1fffffff))
                   (frac (ash dfrac -29)))
              (when (or (> rem #x10000000)
                        (and (= rem #x10000000) (oddp frac)))
                (incf frac))
              (when (>= frac #x800000)
                (setq frac 0)
                (incf sexp))
              (if (>= sexp 255)
                  (logior (ash sign 31) (ash #xff 23))
                  (logior (ash sign 31) (ash sexp 23) frac))))))))))

(defun pg-oid-typlen (oid)
  (cond ((eql oid +oid-bool+) 1)
        ((eql oid +oid-int2+) 2)
        ((eql oid +oid-int4+) 4)
        ((eql oid +oid-int8+) 8)
        ((eql oid +oid-float4+) 4)
        ((eql oid +oid-float8+) 8)
        (t -1)))

(defun pg-infer-value-oid (v)
  (cond ((sql-null-p v) nil)
        ((integerp v) +oid-int8+)
        ((typep v 'single-float) +oid-float4+)
        ((floatp v) +oid-float8+)
        ((sql-blob-p v) +oid-bytea+)
        ((stringp v) +oid-text+)
        (t +oid-text+)))

(defun pg-infer-column-oids (cols rows &optional hint-oids)
  "Infer per-column PostgreSQL type OIDs from explicit hints and runtime values."
  (let ((out nil)
        (ncols (length cols)))
    (dotimes (i ncols (nreverse out))
      (let ((hint (and hint-oids (nth i hint-oids))))
        (if (and (integerp hint) (> hint 0))
            (push hint out)
            (let ((found nil))
              (dolist (r rows)
                (let ((v (nth i r)))
                  (when (and v (not (sql-null-p v)))
                    (let ((oid (pg-infer-value-oid v)))
                      (when oid
                        (setq found oid)
                        (return))))))
              (push (or found +oid-text+) out)))))))

(defun pg-session-bytea-escape-p (sess)
  "Return T when SESS has PostgreSQL bytea_output set to 'escape'."
  (let ((db (and sess (pg-session-db sess))))
    (and db
         (string-equal (or (asql.exec::setting-get db "bytea_output") "hex")
                       "escape"))))

(defun %pg-bytea-escape-length (vec)
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (let ((n (length vec))
        (total 0))
    (declare (type fixnum n total))
    (dotimes (i n total)
      (let ((byte (aref vec i)))
        (declare (type fixnum byte))
        (incf total (cond ((= byte 92) 2)
                          ((and (>= byte 32) (<= byte 126)) 1)
                          (t 4)))))))

(defun %pg-write-bytea-escape-into (vec buf pos)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos))
  (let ((n (length vec))
        (p pos))
    (declare (type fixnum n p))
    (dotimes (i n p)
      (let ((byte (aref vec i)))
        (declare (type fixnum byte))
        (cond
          ((= byte 92)
           (setf (aref buf p) 92
                 (aref buf (the fixnum (1+ p))) 92)
           (incf p 2))
          ((and (>= byte 32) (<= byte 126))
           (setf (aref buf p) byte)
           (incf p))
          (t
           (setf (aref buf p) 92
                 (aref buf (the fixnum (1+ p))) (+ 48 (ash byte -6))
                 (aref buf (the fixnum (+ p 2))) (+ 48 (logand (ash byte -3) 7))
                 (aref buf (the fixnum (+ p 3))) (+ 48 (logand byte 7)))
           (incf p 4)))))))

(defun pg-bytes-to-escape-octets (vec)
  "Encode octet vector VEC in PostgreSQL bytea_output='escape' format."
  (let* ((need (%pg-bytea-escape-length vec))
         (out (make-octet-vec need)))
    (%pg-write-bytea-escape-into vec out 0)
    out))

(defun pg-session-extra-float-digits (sess)
  "Return clamped PostgreSQL extra_float_digits integer for SESS (default 1)."
  (let* ((db (and sess (pg-session-db sess)))
         (raw (and db (asql.exec::setting-get db "extra_float_digits"))))
    (if (stringp raw)
        (let ((parsed (handler-case (parse-integer (asql.exec::pg-trim-ws raw))
                        (error () nil))))
          (if (integerp parsed) (max -15 (min 3 parsed)) 1))
        1)))

(defun pg-format-float-text (v pg-p &optional oid sess)
  "Render float V as PostgreSQL text (or SQLite text when PG-P is NIL)."
  (if pg-p
      (asql.exec::pg-format-float v (eql oid +oid-float4+)
                                  (pg-session-extra-float-digits sess))
      (format-sql-float v)))

(defun pg-format-dynamic-stats-numeric (v mode)
  "Format PG integer/numeric VAR_* or STDDEV_* value V matching PG 17.12 numeric scale."
  (if (and (floatp v) (or (/= v v) (/= (- v v) 0.0d0)))
      (format-sql-float v)
      (if (zerop v)
          "0"
          (let* ((av (float (abs v) 1.0d0))
                 (metric (if (eq mode :pg-stddev-numeric) (* av av) av))
                 (w (cond ((< metric 10000.0d0) 0)
                          ((< metric 100000000.0d0) 1)
                          ((< metric 1000000000000.0d0) 2)
                          (t 3)))
                 (target-scale (max 4 (- 16 (* 4 w)))))
            (multiple-value-bind (m s) (asql.exec::pg-number-decimal-parts v)
              (if m
                  (asql.exec::pg-decimal-format-rounded m s target-scale)
                  (format-sql-float v)))))))

(defun pg-canonicalize-jsonb-text (v)
  "Canonicalize JSONB text V for PostgreSQL wire output; return V unchanged on non-string/error."
  (if (stringp v)
      (handler-case (asql.exec::%pg-jsonb-render (asql.exec::%pg-jsonb-parse v "jsonb"))
        (error () v))
      v))

(defun pg-value-octets (v &optional oid scale sess)
  "Text-format encoding of one SQL value, guided by optional OID and NUMERIC SCALE."
  (let ((pg-p (postgres-dialect-p)))
    (cond ((and (eql oid +oid-bool+) (or (integerp v) (floatp v)))
           (string-to-utf8 (if (zerop v) "f" "t")))
          ((and pg-p (eql oid +oid-jsonb+) (stringp v))
           (string-to-utf8 (pg-canonicalize-jsonb-text v)))
          ((and pg-p
                (or (eq scale :pg-var-numeric) (eq scale :pg-stddev-numeric))
                (or (integerp v) (floatp v)))
           (string-to-utf8 (pg-format-dynamic-stats-numeric v scale)))
          ((and pg-p
                (integerp scale)
                (> scale 0)
                (or (integerp v) (floatp v)))
           (multiple-value-bind (m s) (asql.exec::pg-number-decimal-parts v)
             (if m
                 (string-to-utf8 (asql.exec::pg-decimal-format-parts m s scale))
                 (if (integerp v)
                     (string-to-utf8 (format nil "~D" v))
                     (string-to-utf8 (pg-format-float-text v pg-p oid sess))))))
          ((stringp v) (string-to-utf8 v))
          ((integerp v)
           (if (and pg-p (eql oid +oid-float4+))
               (string-to-utf8 (pg-format-float-text (float v 1.0f0) t oid sess))
               (string-to-utf8 (format nil "~D" v))))
          ((floatp v) (string-to-utf8 (pg-format-float-text v pg-p oid sess)))
          ((sql-blob-p v)
           (if (and pg-p (pg-session-bytea-escape-p sess))
               (pg-bytes-to-escape-octets v)
               (string-to-utf8 (concatenate 'string "\\x" (bytes-to-hex v)))))
          (t (string-to-utf8 (format nil "~A" v))))))

(defun pg-value-binary-octets (v &optional oid)
  "Binary-format encoding of one SQL value, guided by optional OID."
  (cond
    ((eql oid +oid-bool+)
     (make-octet-vec 1 (cond ((sql-blob-p v)
                              (if (and (> (length v) 0) (not (zerop (aref v 0)))) 1 0))
                             ((integerp v) (if (zerop v) 0 1))
                             ((floatp v) (if (zerop v) 0 1))
                             ((stringp v) (if (and (> (length v) 0)
                                                   (or (string= v "t")
                                                       (string= v "true")
                                                       (string= v "1")))
                                              1 0))
                             (v 1)
                             (t 0))))
    ((eql oid +oid-int2+)
     (let ((b (make-octet-vec 2)))
       (u16be-set b 0 (if (integerp v) v (truncate v)))
       b))
    ((eql oid +oid-int4+)
     (let ((b (make-octet-vec 4)))
       (u32be-set b 0 (if (integerp v) v (truncate v)))
       b))
    ((eql oid +oid-int8+)
     (let ((b (make-octet-vec 8))
           (iv (if (integerp v) v (truncate v))))
       (u32be-set b 0 (logand (ash iv -32) #xffffffff))
       (u32be-set b 4 (logand iv #xffffffff))
       b))
    ((eql oid +oid-float4+)
     (let ((b (make-octet-vec 4))
           (sk (asql.exec::pg-special-float-kind v)))
       (u32be-set b 0 (case sk
                        (:nan #x7fc00000)
                        (:pos-inf #x7f800000)
                        (:neg-inf #xff800000)
                        (t (pg-double-to-u32-bits (float v 1.0d0)))))
       b))
    ((eql oid +oid-float8+)
     (let* ((b (make-octet-vec 8))
            (sk (asql.exec::pg-special-float-kind v))
            (bits (case sk
                    (:nan #x7ff8000000000000)
                    (:pos-inf #x7ff0000000000000)
                    (:neg-inf #xfff0000000000000)
                    (t (double-to-u64-bits (float v 1.0d0))))))
       (u32be-set b 0 (logand (ash bits -32) #xffffffff))
       (u32be-set b 4 (logand bits #xffffffff))
       b))
    ((eql oid +oid-bytea+)
     (cond ((sql-blob-p v) v)
           ((stringp v) (string-to-utf8 v))
           (t (pg-value-octets v))))
    ((eql oid +oid-text+)
     (if (stringp v)
         (string-to-utf8 v)
         (pg-value-octets v)))
    ((sql-blob-p v) v)
    ((stringp v) (string-to-utf8 v))
    ((integerp v)
     (let ((b (make-octet-vec 8)))
       (u32be-set b 0 (logand (ash v -32) #xffffffff))
       (u32be-set b 4 (logand v #xffffffff))
       b))
    ((floatp v)
     (let ((b (make-octet-vec 8))
           (bits (double-to-u64-bits (float v 1.0d0))))
       (u32be-set b 0 (logand (ash bits -32) #xffffffff))
       (u32be-set b 4 (logand bits #xffffffff))
       b))
    (t (pg-value-octets v))))

;;;; Direct-to-buffer fast encoding tables & writers ---------------------------

(defparameter +pg-digits-hi+
  (let ((v (make-octet-vec 100)))
    (dotimes (i 100 v)
      (setf (aref v i) (+ 48 (truncate i 10))))))

(defparameter +pg-digits-lo+
  (let ((v (make-octet-vec 100)))
    (dotimes (i 100 v)
      (setf (aref v i) (+ 48 (rem i 10))))))

(defparameter +pg-hex-digits+
  (string-to-utf8 "0123456789abcdef"))

(defparameter +pg-pow10-int+
  (vector 1 10 100 1000 10000 100000 1000000 10000000 100000000 1000000000))

(defparameter +pg-pow10-double+
  (vector 1.0d0 10.0d0 100.0d0 1000.0d0 10000.0d0 100000.0d0
          1000000.0d0 10000000.0d0 100000000.0d0 1000000000.0d0))

(defparameter +pg-pow10-max-safe+
  (vector 2251799813685247.0d0 225179981368524.0d0 22517998136852.0d0
          2251799813685.0d0 225179981368.0d0 22517998136.0d0
          2251799813.0d0 225179981.0d0 22517998.0d0 2251799.0d0))

(defparameter +pg-ieee-round-magic+ 6755399441055744.0d0) ; 1.5 * 2^52
(defparameter +pg-ieee-round-mask+  #x7ffffffffffff)       ; 2^51 - 1

(defun pg-list->simple-vec (lst)
  (when lst
    (if (vectorp lst)
        lst
        (coerce lst 'simple-vector))))

(defun pg-write-ascii-str-to-buf (sess buf pos str)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos))
  (let* ((n (length str))
         (b (pg-out-ensure sess buf pos n)))
    (declare (type fixnum n))
    (do ((i 0 (1+ i)))
        ((>= i n) (values b (the fixnum (+ pos n))))
      (declare (type fixnum i))
      (setf (aref b (the fixnum (+ pos i))) (char-code (char str i))))))

(defun pg-write-utf8-to-buf (sess buf pos str)
  "Encode STR as UTF-8 directly into BUF at POS; returns (values buf new-pos)."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos))
  (let* ((len (length str))
         (b (pg-out-ensure sess buf pos len))
         (p pos))
    (declare (type fixnum len p))
    (do ((i 0 (1+ i)))
        ((>= i len) (values b p))
      (declare (type fixnum i))
      (let ((code (char-code (char str i))))
        (declare (type fixnum code))
        (cond
          ((< code #x80)
           (setf (aref b p) code)
           (incf p))
          (t
           ;; Non-ASCII hit: worst-case 4 bytes per remaining char.
           (let ((rem (the fixnum (- len i))))
             (setq b (pg-out-ensure sess b p (the fixnum (* rem 4)))))
           (do ((j i (1+ j)))
               ((>= j len) (return-from pg-write-utf8-to-buf (values b p)))
             (declare (type fixnum j))
             (let ((c (char-code (char str j))))
               (declare (type fixnum c))
               (cond
                 ((< c #x80)
                  (setf (aref b p) c)
                  (incf p))
                 ((< c #x800)
                  (setf (aref b p) (logior #xc0 (ash c -6))
                        (aref b (the fixnum (1+ p))) (logior #x80 (logand c #x3f)))
                  (incf p 2))
                 ((< c #x10000)
                  (setf (aref b p) (logior #xe0 (ash c -12))
                        (aref b (the fixnum (+ p 1))) (logior #x80 (logand (ash c -6) #x3f))
                        (aref b (the fixnum (+ p 2))) (logior #x80 (logand c #x3f)))
                  (incf p 3))
                 (t
                  (setf (aref b p) (logior #xf0 (ash c -18))
                        (aref b (the fixnum (+ p 1))) (logior #x80 (logand (ash c -12) #x3f))
                        (aref b (the fixnum (+ p 2))) (logior #x80 (logand (ash c -6) #x3f))
                        (aref b (the fixnum (+ p 3))) (logior #x80 (logand c #x3f)))
                  (incf p 4)))))))))))

(defun pg-write-cstr-to-buf (sess buf pos str)
  (multiple-value-bind (b p) (pg-write-utf8-to-buf sess buf pos str)
    (let ((b2 (pg-out-ensure sess b p 1)))
      (setf (aref b2 p) 0)
      (values b2 (1+ p)))))

(defun pg-write-int-to-buf (sess buf pos v)
  "Write decimal integer V directly into BUF at POS; returns (values buf new-pos)."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos))
  (cond
    ((and (>= v 0) (< v 10))
     (let ((b (pg-out-ensure sess buf pos 1)))
       (setf (aref b pos) (the fixnum (+ 48 (the fixnum v))))
       (values b (the fixnum (1+ pos)))))
    ((and (>= v 0) (< v 100))
     (let ((b (pg-out-ensure sess buf pos 2))
           (iv (the fixnum v)))
       (declare (type fixnum iv))
       (setf (aref b pos) (aref +pg-digits-hi+ iv)
             (aref b (the fixnum (1+ pos))) (aref +pg-digits-lo+ iv))
       (values b (the fixnum (+ pos 2)))))
    ((and (> v -4611686018427387904) (<= v 4611686018427387903))
     (let* ((b (pg-out-ensure sess buf pos 24))
            (dh +pg-digits-hi+)
            (dl +pg-digits-lo+)
            (u (the fixnum (if (< v 0) (- (the fixnum v)) (the fixnum v))))
            (p pos))
       (declare (type fixnum u p))
       (when (< v 0)
         (setf (aref b p) 45)
         (incf p))
       (let ((start p))
         (declare (type fixnum start))
         (loop while (>= u 100)
               do (let* ((q (the fixnum (truncate u 100)))
                         (r (the fixnum (- u (the fixnum (* q 100))))))
                    (declare (type fixnum q r))
                    (setf (aref b p) (aref dl r)
                          (aref b (the fixnum (1+ p))) (aref dh r)
                          u q
                          p (the fixnum (+ p 2)))))
         (if (>= u 10)
             (setf (aref b p) (aref dl u)
                   (aref b (the fixnum (1+ p))) (aref dh u)
                   p (the fixnum (+ p 2)))
             (setf (aref b p) (the fixnum (+ 48 u))
                   p (the fixnum (1+ p))))
         (let ((lo start) (hi (the fixnum (1- p))))
           (declare (type fixnum lo hi))
           (loop while (< lo hi)
                 do (let ((tmp (aref b lo)))
                      (setf (aref b lo) (aref b hi)
                            (aref b hi) tmp))
                    (incf lo)
                    (decf hi)))
         (values b p))))
    (t
     (pg-write-ascii-str-to-buf sess buf pos (format nil "~D" v)))))

(defun pg-write-scaled-frac (buf pos frac scale)
  "Write FRAC zero-padded to SCALE ASCII digits at BUF[POS..POS+SCALE)."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos frac scale))
  (let ((dh +pg-digits-hi+)
        (dl +pg-digits-lo+))
    (if (= scale 2)
        (progn
          (setf (aref buf pos) (aref dh frac)
                (aref buf (the fixnum (1+ pos))) (aref dl frac))
          (the fixnum (+ pos 2)))
        (let ((u frac)
              (hi (the fixnum (1- (the fixnum (+ pos scale))))))
          (declare (type fixnum u hi))
          (loop while (> hi pos)
                do (let* ((q (the fixnum (truncate u 100)))
                          (r (the fixnum (- u (the fixnum (* q 100))))))
                     (declare (type fixnum q r))
                     (setf (aref buf hi) (aref dl r)
                           (aref buf (the fixnum (1- hi))) (aref dh r)
                           u q
                           hi (the fixnum (- hi 2)))))
          (when (= hi pos)
            (setf (aref buf pos) (the fixnum (+ 48 (the fixnum (rem u 10))))))
          (the fixnum (+ pos scale))))))

(defun pg-write-numeric-scaled-to-buf (sess buf pos v scale)
  "Write V in PG NUMERIC text format with minimum fractional width SCALE (> 0)."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos scale))
  (cond
    ((integerp v)
     (multiple-value-bind (b p) (pg-write-int-to-buf sess buf pos v)
       (let ((b2 (pg-out-ensure sess b p (the fixnum (1+ scale)))))
         (setf (aref b2 p) 46)
         (let ((start (the fixnum (1+ p))))
           (declare (type fixnum start))
           (dotimes (i scale (values b2 (the fixnum (+ start scale))))
             (declare (type fixnum i))
             (setf (aref b2 (the fixnum (+ start i))) 48))))))
    ((and (floatp v) (= v v) (= (- v v) 0.0d0) (<= scale 9))
     (let* ((neg (< v 0.0d0))
            (av (if neg (- v) v)))
       (if (< av (the double-float (aref +pg-pow10-max-safe+ scale)))
           (let* ((p10 (the fixnum (aref +pg-pow10-int+ scale)))
                  (p10d (the double-float (aref +pg-pow10-double+ scale)))
                  (magic +pg-ieee-round-magic+)
                  (rd (+ (* av p10d) magic))
                  (rounded (- rd magic)))
             (if (= av (/ rounded p10d))
                 (let* ((u (the fixnum (logand (double-to-u64-bits rd) +pg-ieee-round-mask+)))
                        (int-part (the fixnum (truncate u p10)))
                        (frac-part (the fixnum (- u (the fixnum (* int-part p10)))))
                        (b buf)
                        (p pos))
                   (declare (type fixnum u int-part frac-part p))
                   (when (and neg (not (zerop u)))
                     (setq b (pg-out-ensure sess b p 1))
                     (setf (aref b p) 45)
                     (incf p))
                   (multiple-value-bind (b2 p2) (pg-write-int-to-buf sess b p int-part)
                     (let ((b3 (pg-out-ensure sess b2 p2 (the fixnum (1+ scale)))))
                       (setf (aref b3 p2) 46)
                       (values b3 (pg-write-scaled-frac b3 (the fixnum (1+ p2)) frac-part scale)))))
                 (multiple-value-bind (m s) (asql.exec::pg-number-decimal-parts v)
                   (pg-write-ascii-str-to-buf
                    sess buf pos
                    (if m
                        (asql.exec::pg-decimal-format-parts m s scale)
                        (format-sql-float v))))))
           (multiple-value-bind (m s) (asql.exec::pg-number-decimal-parts v)
             (pg-write-ascii-str-to-buf
              sess buf pos
              (if m
                  (asql.exec::pg-decimal-format-parts m s scale)
                  (format-sql-float v)))))))
    (t
     (multiple-value-bind (m s) (asql.exec::pg-number-decimal-parts v)
       (pg-write-ascii-str-to-buf
        sess buf pos
        (if m
            (asql.exec::pg-decimal-format-parts m s scale)
            (if (integerp v)
                (format nil "~D" v)
                (format-sql-float v))))))))

(defun pg-write-float-to-buf (sess buf pos v &optional pg-p oid)
  "Write unscaled float V directly into BUF at POS (PG mode honors extra_float_digits & float4/float8)."
  (if pg-p
      (let ((efd (pg-session-extra-float-digits sess)))
        (if (and (not (eql oid +oid-float4+))
                 (not (typep v 'single-float))
                 (asql.exec::%pg-float-finite-p v))
            (let* ((bits (double-to-u64-bits v))
                   (int-limit (if (> efd 0)
                                  1000000000000000.0d0
                                  (float (asql.exec::%pg-fast-pow10 (max 1 (+ 15 efd))) 1.0d0))))
              (cond
                ((= bits 0)
                 (let ((b (pg-out-ensure sess buf pos 1)))
                   (setf (aref b pos) 48)
                   (values b (1+ pos))))
                ((= bits #x8000000000000000)
                 (let ((b (pg-out-ensure sess buf pos 2)))
                   (setf (aref b pos) 45 (aref b (+ pos 1)) 48)
                   (values b (+ pos 2))))
                ((and (< (abs v) int-limit)
                      (= v (float (truncate v) 1.0d0)))
                 (pg-write-int-to-buf sess buf pos (truncate v)))
                (t
                 (pg-write-ascii-str-to-buf sess buf pos
                                            (asql.exec::pg-format-float v nil efd)))))
            (pg-write-ascii-str-to-buf sess buf pos
                                       (asql.exec::pg-format-float v (eql oid +oid-float4+) efd))))
      (if (and (= v v) (= (- v v) 0.0d0))
          (let ((bits (double-to-u64-bits v)))
            (cond
              ((= bits 0)
               (let ((b (pg-out-ensure sess buf pos 3)))
                 (setf (aref b pos) 48 (aref b (+ pos 1)) 46 (aref b (+ pos 2)) 48)
                 (values b (+ pos 3))))
              ((= bits #x8000000000000000)
               (let ((b (pg-out-ensure sess buf pos 4)))
                 (setf (aref b pos) 45 (aref b (+ pos 1)) 48
                       (aref b (+ pos 2)) 46 (aref b (+ pos 3)) 48)
                 (values b (+ pos 4))))
              ((and (< (abs v) 4611686018427387903.0d0)
                    (= v (float (truncate v) 1.0d0)))
               (multiple-value-bind (b p) (pg-write-int-to-buf sess buf pos (truncate v))
                 (let ((b2 (pg-out-ensure sess b p 2)))
                   (setf (aref b2 p) 46 (aref b2 (+ p 1)) 48)
                   (values b2 (+ p 2)))))
              (t
               (pg-write-ascii-str-to-buf sess buf pos (format-sql-float v)))))
          (pg-write-ascii-str-to-buf sess buf pos (format-sql-float v)))))

(defun pg-write-blob-hex-to-buf (sess buf pos vec)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum pos))
  (let* ((n (length vec))
         (need (the fixnum (+ 2 (the fixnum (* n 2)))))
         (b (pg-out-ensure sess buf pos need))
         (hex +pg-hex-digits+))
    (declare (type fixnum n need))
    (setf (aref b pos) 92
          (aref b (the fixnum (1+ pos))) 120)
    (let ((p (the fixnum (+ pos 2))))
      (declare (type fixnum p))
      (dotimes (i n (values b p))
        (declare (type fixnum i))
        (let ((byte (aref vec i)))
          (declare (type fixnum byte))
          (setf (aref b p) (aref hex (ash byte -4))
                (aref b (the fixnum (1+ p))) (aref hex (logand byte #x0f)))
          (incf p 2))))))

(defun pg-write-blob-escape-to-buf (sess buf pos vec)
  "Encode octet vector VEC in PostgreSQL bytea_output='escape' format into BUF."
  (let* ((need (%pg-bytea-escape-length vec))
         (b (pg-out-ensure sess buf pos need))
         (end (%pg-write-bytea-escape-into vec b pos)))
    (values b end)))

(defun pg-write-text-value-to-buf (sess buf pos v oid scale pg-p)
  "Encode non-NULL SQL value V in PG text format directly into BUF at POS."
  (cond
    ((and (eql oid +oid-bool+) (or (integerp v) (floatp v)))
     (let ((b (pg-out-ensure sess buf pos 1)))
       (setf (aref b pos) (if (zerop v) 102 116))
       (values b (1+ pos))))
    ((and pg-p (eql oid +oid-jsonb+) (stringp v))
     (pg-write-utf8-to-buf sess buf pos (pg-canonicalize-jsonb-text v)))
    ((and pg-p (or (eq scale :pg-var-numeric) (eq scale :pg-stddev-numeric))
          (or (integerp v) (floatp v)))
     (pg-write-ascii-str-to-buf sess buf pos (pg-format-dynamic-stats-numeric v scale)))
    ((and pg-p (integerp scale) (> scale 0) (or (integerp v) (floatp v)))
     (pg-write-numeric-scaled-to-buf sess buf pos v scale))
    ((stringp v) (pg-write-utf8-to-buf sess buf pos v))
    ((integerp v)
     (if (and pg-p (eql oid +oid-float4+))
         (pg-write-float-to-buf sess buf pos (float v 1.0f0) t oid)
         (pg-write-int-to-buf sess buf pos v)))
    ((floatp v) (pg-write-float-to-buf sess buf pos v pg-p oid))
    ((sql-blob-p v)
     (if (and pg-p (pg-session-bytea-escape-p sess))
         (pg-write-blob-escape-to-buf sess buf pos v)
         (pg-write-blob-hex-to-buf sess buf pos v)))
    (t (pg-write-utf8-to-buf sess buf pos (format nil "~A" v)))))

(defun pg-write-binary-value-to-buf (sess buf pos v oid)
  "Encode non-NULL SQL value V in PG binary format directly into BUF at POS."
  (cond
    ((eql oid +oid-bool+)
     (let ((b (pg-out-ensure sess buf pos 1)))
       (setf (aref b pos)
             (cond ((sql-blob-p v)
                    (if (and (> (length v) 0) (not (zerop (aref v 0)))) 1 0))
                   ((integerp v) (if (zerop v) 0 1))
                   ((floatp v) (if (zerop v) 0 1))
                   ((stringp v) (if (and (> (length v) 0)
                                         (or (string= v "t")
                                             (string= v "true")
                                             (string= v "1")))
                                    1 0))
                   (v 1)
                   (t 0)))
       (values b (1+ pos))))
    ((eql oid +oid-int2+)
     (let ((b (pg-out-ensure sess buf pos 2)))
       (u16be-set b pos (if (integerp v) v (truncate v)))
       (values b (+ pos 2))))
    ((eql oid +oid-int4+)
     (let ((b (pg-out-ensure sess buf pos 4)))
       (u32be-set b pos (if (integerp v) v (truncate v)))
       (values b (+ pos 4))))
    ((eql oid +oid-int8+)
     (let ((b (pg-out-ensure sess buf pos 8))
           (iv (if (integerp v) v (truncate v))))
       (u32be-set b pos (logand (ash iv -32) #xffffffff))
       (u32be-set b (+ pos 4) (logand iv #xffffffff))
       (values b (+ pos 8))))
    ((eql oid +oid-float4+)
     (let ((b (pg-out-ensure sess buf pos 4))
           (sk (asql.exec::pg-special-float-kind v)))
       (u32be-set b pos (case sk
                          (:nan #x7fc00000)
                          (:pos-inf #x7f800000)
                          (:neg-inf #xff800000)
                          (t (pg-double-to-u32-bits (float v 1.0d0)))))
       (values b (+ pos 4))))
    ((eql oid +oid-float8+)
     (let* ((b (pg-out-ensure sess buf pos 8))
            (sk (asql.exec::pg-special-float-kind v))
            (bits (case sk
                    (:nan #x7ff8000000000000)
                    (:pos-inf #x7ff0000000000000)
                    (:neg-inf #xfff0000000000000)
                    (t (double-to-u64-bits (float v 1.0d0))))))
       (u32be-set b pos (logand (ash bits -32) #xffffffff))
       (u32be-set b (+ pos 4) (logand bits #xffffffff))
       (values b (+ pos 8))))
    ((eql oid +oid-bytea+)
     (cond ((sql-blob-p v)
            (let* ((n (length v))
                   (b (pg-out-ensure sess buf pos n)))
              (when (> n 0) (replace b v :start1 pos))
              (values b (+ pos n))))
           ((stringp v) (pg-write-utf8-to-buf sess buf pos v))
           (t (pg-write-text-value-to-buf sess buf pos v nil nil nil))))
    ((eql oid +oid-text+)
     (if (stringp v)
         (pg-write-utf8-to-buf sess buf pos v)
         (pg-write-text-value-to-buf sess buf pos v nil nil nil)))
    ((sql-blob-p v)
     (let* ((n (length v))
            (b (pg-out-ensure sess buf pos n)))
       (when (> n 0) (replace b v :start1 pos))
       (values b (+ pos n))))
    ((stringp v) (pg-write-utf8-to-buf sess buf pos v))
    ((integerp v)
     (let ((b (pg-out-ensure sess buf pos 8)))
       (u32be-set b pos (logand (ash v -32) #xffffffff))
       (u32be-set b (+ pos 4) (logand v #xffffffff))
       (values b (+ pos 8))))
    ((floatp v)
     (let ((b (pg-out-ensure sess buf pos 8))
           (bits (double-to-u64-bits (float v 1.0d0))))
       (u32be-set b pos (logand (ash bits -32) #xffffffff))
       (u32be-set b (+ pos 4) (logand bits #xffffffff))
       (values b (+ pos 8))))
    (t (pg-write-text-value-to-buf sess buf pos v nil nil nil))))

(defun pg-out-row-description (sess cols &optional col-oids result-formats)
  (let* ((frame-start (pg-session-outtotal sess))
         (buf (pg-out-ensure sess (pg-session-outbuf sess) frame-start 64))
         (pos (+ frame-start 5))
         (oids-vec (pg-list->simple-vec col-oids))
         (oids-len (if oids-vec (length oids-vec) 0))
         (fmts-vec (pg-list->simple-vec result-formats))
         (fmts-len (if fmts-vec (length fmts-vec) 0))
         (single-fmt (if (= fmts-len 1) (aref fmts-vec 0) nil))
         (i 0))
    (setf (aref buf frame-start) +r-row-description+)
    (u16be-set buf pos (length cols))
    (incf pos 2)
    (dolist (c cols)
      (let* ((oid (or (and (< i oids-len) (aref oids-vec i)) +oid-text+))
             (typlen (pg-oid-typlen oid))
             (fmt (cond (single-fmt single-fmt)
                        ((< i fmts-len) (aref fmts-vec i))
                        (t 0))))
        (multiple-value-bind (b2 p2)
            (pg-write-cstr-to-buf sess buf pos (if (stringp c) c (format nil "~A" c)))
          (let ((b3 (pg-out-ensure sess b2 p2 18)))
            (u32be-set b3 p2 0)                  ; table oid
            (u16be-set b3 (+ p2 4) 0)            ; column attnum
            (u32be-set b3 (+ p2 6) oid)          ; type oid
            (u16be-set b3 (+ p2 10) typlen)      ; type size
            (u32be-set b3 (+ p2 12) -1)          ; type modifier
            (u16be-set b3 (+ p2 16) fmt)         ; format code: 0=text, 1=binary
            (setq buf b3
                  pos (+ p2 18)))))
      (incf i))
    (u32be-set buf (+ frame-start 1) (- pos (+ frame-start 1)))
    (setf (pg-session-outtotal sess) pos))
  (values))

(defun pg-out-data-row-fast (sess row ncols oids-vec oids-len scales-vec scales-len
                             fmts-vec fmts-len single-fmt pg-p)
  "Encode one DataRow directly into SESS output buffer with zero per-cell allocations."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type fixnum ncols oids-len scales-len fmts-len))
  (let* ((frame-start (pg-session-outtotal sess))
         (buf (pg-out-ensure sess (pg-session-outbuf sess) frame-start
                             (the fixnum (+ 16 (the fixnum (* ncols 12))))))
         (pos (the fixnum (+ frame-start 7)))
         (i 0))
    (declare (type fixnum frame-start pos i))
    (setf (aref buf frame-start) +r-data-row+)
    (u16be-set buf (the fixnum (+ frame-start 5)) ncols)
    (dolist (v row)
      (if (sql-null-p v)
          (let ((b (pg-out-ensure sess buf pos 4)))
            (setf (aref b pos) 255
                  (aref b (the fixnum (+ pos 1))) 255
                  (aref b (the fixnum (+ pos 2))) 255
                  (aref b (the fixnum (+ pos 3))) 255)
            (setq buf b
                  pos (the fixnum (+ pos 4))))
          (let* ((b (pg-out-ensure sess buf pos 4))
                 (len-pos pos)
                 (cell-start (the fixnum (+ pos 4)))
                 (fmt (cond (single-fmt single-fmt)
                            ((< i fmts-len) (aref fmts-vec i))
                            (t 0)))
                 (oid (if (< i oids-len) (aref oids-vec i) nil))
                 (scale (if (< i scales-len) (aref scales-vec i) nil)))
            (declare (type fixnum len-pos cell-start fmt))
            (multiple-value-bind (b2 p2)
                (if (= fmt 1)
                    (pg-write-binary-value-to-buf sess b cell-start v oid)
                    (pg-write-text-value-to-buf sess b cell-start v oid scale pg-p))
              (u32be-set b2 len-pos (the fixnum (- (the fixnum p2) cell-start)))
              (setq buf b2
                    pos p2))))
      (incf i))
    (u32be-set buf (the fixnum (1+ frame-start))
               (the fixnum (- pos (the fixnum (1+ frame-start)))))
    (setf (pg-session-outtotal sess) pos))
  (values))

(defun pg-out-data-row (sess row &optional col-oids result-formats col-scales)
  (let* ((oids-vec (pg-list->simple-vec col-oids))
         (scales-vec (pg-list->simple-vec col-scales))
         (fmts-vec (pg-list->simple-vec result-formats))
         (fmts-len (if fmts-vec (length fmts-vec) 0)))
    (pg-out-data-row-fast sess row (length row)
                          oids-vec (if oids-vec (length oids-vec) 0)
                          scales-vec (if scales-vec (length scales-vec) 0)
                          fmts-vec fmts-len
                          (if (= fmts-len 1) (aref fmts-vec 0) nil)
                          (postgres-dialect-p))))

(defun pg-out-command-complete (sess tag)
  (let* ((frame-start (pg-session-outtotal sess))
         (str (if (and (stringp tag) (> (length tag) 0)) tag "OK"))
         (buf (pg-out-ensure sess (pg-session-outbuf sess) frame-start (+ 6 (length str)))))
    (setf (aref buf frame-start) +r-command-complete+)
    (multiple-value-bind (b2 p2) (pg-write-cstr-to-buf sess buf (+ frame-start 5) str)
      (u32be-set b2 (+ frame-start 1) (- p2 (+ frame-start 1)))
      (setf (pg-session-outtotal sess) p2)))
  (values))

(defun pg-out-empty-query (sess)
  (pg-out-empty-frame sess +r-empty-query+))

(defun pg-out-no-data (sess)
  (pg-out-empty-frame sess +r-no-data+))

(defun pg-out-portal-suspended (sess)
  (pg-out-empty-frame sess +r-portal-suspended+))

(defun pg-out-parse-complete (sess)
  (pg-out-empty-frame sess +r-parse-complete+))

(defun pg-out-bind-complete (sess)
  (pg-out-empty-frame sess +r-bind-complete+))

(defun pg-out-close-complete (sess)
  (pg-out-empty-frame sess +r-close-complete+))

(defun pg-out-parameter-description (sess nparams &optional oids)
  (let ((b (pg-new-buf)))
    (pg-buf-u16 b nparams)
    (dotimes (i nparams)
      (pg-buf-u32 b (or (and oids (nth i oids)) 0)))
    (pg-out-frame sess +r-parameter-description+ (pg-buf->octets b))))

(defun pg-out-notification (sess pid channel payload)
  (let ((b (pg-new-buf)))
    (pg-buf-u32 b pid)
    (pg-buf-cstr b channel)
    (pg-buf-cstr b (or payload ""))
    (pg-out-frame sess +r-notification-response+ (pg-buf->octets b))))

(defun pg-out-copy-response (sess tag ncols)
  (let ((b (pg-new-buf)))
    (pg-buf-u8 b 0)            ; overall format: 0=text
    (pg-buf-u16 b ncols)
    (dotimes (i ncols)
      (pg-buf-u16 b 0))        ; column format: 0=text
    (pg-out-frame sess tag (pg-buf->octets b))))

(defun pg-out-copy-data (sess str)
  (pg-out-frame sess +r-copy-data+ (string-to-utf8 str)))

(defun pg-out-copy-done (sess)
  (pg-out-empty-frame sess +r-copy-done+))

(defun pg-result-tag-for (res)
  (let ((tag (and res (result-tag res))))
    (cond ((and (stringp tag) (> (length tag) 0)) tag)
          ((and res (result-columns res)) "SELECT")
          ((and res (postgres-dialect-p) (not (result-command-p res)))
           (format nil "SELECT ~D" (length (result-rows res))))
          (t "OK"))))

(defun pg-emit-result (sess res &optional hint-oids col-scales)
  "Emit RowDescription/DataRow/CommandComplete for one execution result."
  (when res
    (let* ((cols (result-columns res))
           (rows (result-rows res))
           (pg-p (postgres-dialect-p))
           (zero-col-query-p (and pg-p (null cols) (not (result-command-p res)))))
      (when (or cols zero-col-query-p)
        (let* ((col-oids (and cols (pg-infer-column-oids cols rows hint-oids)))
               (ncols (if cols (length cols) 0))
               (oids-vec (pg-list->simple-vec col-oids))
               (oids-len (if oids-vec (length oids-vec) 0))
               (scales-vec (pg-list->simple-vec col-scales))
               (scales-len (if scales-vec (length scales-vec) 0)))
          (pg-out-row-description sess cols col-oids)
          (dolist (r rows)
            (pg-out-data-row-fast sess r ncols oids-vec oids-len
                                  scales-vec scales-len nil 0 nil pg-p))))
      (pg-out-command-complete sess (pg-result-tag-for res))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; SQL text splitting (simple-protocol multi-statement support)
;;;; ---------------------------------------------------------------------------

(defun pg-ws-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)
      (char= ch #\Newline) (char= ch #\Return) (char= ch #\Page)))

(defun pg-skip-quoted (sql i n quote &optional escape-p)
  "Return the index just past the quoted run starting at I.
When ESCAPE-P is true, backslash escapes the following character."
  (let ((j (1+ i)))
    (block done
      (loop while (< j n)
            do (let ((ch (char sql j)))
                 (cond
                   ((and escape-p (char= ch #\\))
                    (incf j 2))
                   ((char= ch quote)
                    (if (and (< (1+ j) n) (char= (char sql (1+ j)) quote))
                        (incf j 2)
                        (progn (incf j) (return-from done j))))
                   (t (incf j)))))
      n)))

(defun pg-skip-line-comment (sql i n)
  (let ((j (+ i 2)))
    (loop while (and (< j n) (not (char= (char sql j) #\Newline))) do (incf j))
    j))

(defun pg-skip-block-comment (sql i n)
  (let ((j (+ i 2)))
    (block done
      (loop while (< (1+ j) n)
            do (if (and (char= (char sql j) #\*) (char= (char sql (1+ j)) #\/))
                   (return-from done (+ j 2))
                   (incf j)))
      n)))

(defun pg-skip-ws-and-comments (sql i n)
  (loop while (< i n) do
    (let ((ch (char sql i)))
      (cond ((pg-ws-p ch) (incf i))
            ((and (char= ch #\-) (< (1+ i) n) (char= (char sql (1+ i)) #\-))
             (setq i (pg-skip-line-comment sql i n)))
            ((and (char= ch #\/) (< (1+ i) n) (char= (char sql (1+ i)) #\*))
             (setq i (pg-skip-block-comment sql i n)))
            (t (return)))))
  i)

(defun pg-sql-has-code-p (sql)
  "True when SQL contains anything other than whitespace and comments."
  (let ((n (length sql))
        (i 0)
        (found nil))
    (block scan
      (loop while (< i n)
            do (let ((ch (char sql i)))
                 (cond ((pg-ws-p ch) (incf i))
                       ((and (char= ch #\-) (< (1+ i) n) (char= (char sql (1+ i)) #\-))
                        (setq i (pg-skip-line-comment sql i n)))
                       ((and (char= ch #\/) (< (1+ i) n) (char= (char sql (1+ i)) #\*))
                        (setq i (pg-skip-block-comment sql i n)))
                       (t (setq found t) (return-from scan t))))))
    found))

(defun pg-dollar-tag-start-p (ch)
  "True when CH can start a PostgreSQL dollar-quote tag ([A-Za-z_\\x80-\\xff])."
  (let ((code (char-code ch)))
    (or (and (>= code 65) (<= code 90))
        (and (>= code 97) (<= code 122))
        (= code 95)
        (>= code 128))))

(defun pg-dollar-tag-cont-p (ch)
  "True when CH can continue a PostgreSQL dollar-quote tag ([A-Za-z0-9_\\x80-\\xff])."
  (let ((code (char-code ch)))
    (or (and (>= code 65) (<= code 90))
        (and (>= code 97) (<= code 122))
        (and (>= code 48) (<= code 57))
        (= code 95)
        (>= code 128))))

(defun pg-dollar-ident-char-p (ch)
  "True when CH is a PostgreSQL unquoted identifier character ([A-Za-z0-9_$\\x80-\\xff])."
  (or (char= ch #\$) (pg-dollar-tag-cont-p ch)))

(defun pg-match-dollar-tag-end (sql start n)
  "If SQL[START..] begins a PostgreSQL dollar-quote delimiter ($$ or $tag$),
return the index of its closing '$'; otherwise NIL.
A dollar-quote cannot start immediately after an identifier character."
  (when (and (or (zerop start)
                 (not (pg-dollar-ident-char-p (char sql (1- start)))))
             (< (1+ start) n))
    (let* ((j (1+ start))
           (c1 (char sql j)))
      (cond
        ((char= c1 #\$) j)
        ((pg-dollar-tag-start-p c1)
         (incf j)
         (loop while (and (< j n) (pg-dollar-tag-cont-p (char sql j)))
               do (incf j))
         (when (and (< j n) (char= (char sql j) #\$))
           j))
        (t nil)))))

(defun pg-skip-dollar-quoted (sql start delim-end n)
  "Return the index just past the closing delimiter matching SQL[START..DELIM-END],
or N if unterminated."
  (let* ((tag-start (1+ start))
         (tag-len (- delim-end tag-start))
         (close-len (+ tag-len 2))
         (j (1+ delim-end)))
    (block done
      (loop while (<= (+ j close-len) n)
            do (when (and (char= (char sql j) #\$)
                          (char= (char sql (+ j 1 tag-len)) #\$)
                          (or (zerop tag-len)
                              (string= sql sql :start1 (1+ j) :end1 (+ j 1 tag-len)
                                       :start2 tag-start :end2 delim-end)))
                 (return-from done (+ j close-len)))
               (incf j))
      n)))

(defun pg-split-sql (sql)
  "Split SQL text into non-empty statement strings, honoring quotes/comments."
  (let ((n (length sql))
        (i 0)
        (start 0)
        (stmts nil))
    (labels ((emit (end)
               (let ((chunk (subseq sql start end)))
                 (when (pg-sql-has-code-p chunk)
                   (push chunk stmts)))))
      (loop while (< i n)
            do (let ((ch (char sql i)))
                 (cond ((char= ch #\')
                        (setq i (pg-skip-quoted sql i n #\'
                                                (and (asql.util:postgres-dialect-p)
                                                     (not asql.sql::*pg-standard-conforming-strings*)))))
                       ((char= ch #\") (setq i (pg-skip-quoted sql i n #\")))
                       ((char= ch #\$)
                        (let ((dend (pg-match-dollar-tag-end sql i n)))
                          (if dend
                              (setq i (pg-skip-dollar-quoted sql i dend n))
                              (incf i))))
                       ((and (char= ch #\-) (< (1+ i) n) (char= (char sql (1+ i)) #\-))
                        (setq i (pg-skip-line-comment sql i n)))
                       ((and (char= ch #\/) (< (1+ i) n) (char= (char sql (1+ i)) #\*))
                        (setq i (pg-skip-block-comment sql i n)))
                       ((char= ch #\;)
                        (emit i)
                        (incf i)
                        (setq start i))
                       (t (incf i)))))
      (when (< start n) (emit n))
      (nreverse stmts))))

;;;; ---------------------------------------------------------------------------
;;;; Payload readers / parameter decoding
;;;; ---------------------------------------------------------------------------

(defun pg-read-cstr (payload start)
  "Read a NUL-terminated UTF-8 string at START.  Returns (values string next)."
  (let* ((len (length payload))
         (s0 (min start len))
         (end (or (position 0 payload :start s0) len))
         (s (utf8-to-string payload s0 end)))
    (values s (min len (1+ end)))))

(defun pg-count-params (sql)
  "Highest $N placeholder index outside quotes/comments (0 when none)."
  (let ((n (length sql))
        (i 0)
        (maxidx 0))
    (loop while (< i n)
          do (let ((ch (char sql i)))
               (cond ((char= ch #\')
                      (setq i (pg-skip-quoted sql i n #\'
                                              (and (asql.util:postgres-dialect-p)
                                                   (not asql.sql::*pg-standard-conforming-strings*)))))
                     ((char= ch #\") (setq i (pg-skip-quoted sql i n #\")))
                     ((and (char= ch #\-) (< (1+ i) n) (char= (char sql (1+ i)) #\-))
                      (setq i (pg-skip-line-comment sql i n)))
                     ((and (char= ch #\/) (< (1+ i) n) (char= (char sql (1+ i)) #\*))
                      (setq i (pg-skip-block-comment sql i n)))
                     ((char= ch #\$)
                      (let ((dend (pg-match-dollar-tag-end sql i n)))
                        (if dend
                            (setq i (pg-skip-dollar-quoted sql i dend n))
                            (let ((j (1+ i))
                                  (val 0)
                                  (digits 0))
                              (loop while (and (< j n) (digit-char-p (char sql j)))
                                    do (setq val (+ (* val 10) (digit-char-p (char sql j))))
                                       (incf digits)
                                       (incf j))
                              (when (and (> digits 0) (> val maxidx) (<= val 65535))
                                (setq maxidx val))
                              (setq i (if (> digits 0) j (1+ i)))))))
                     (t (incf i)))))
    maxidx))

(defun pg-integer-text-p (s)
  (let ((n (length s))
        (i 0))
    (when (= n 0) (return-from pg-integer-text-p nil))
    (when (or (char= (char s 0) #\+) (char= (char s 0) #\-)) (setq i 1))
    (when (>= i n) (return-from pg-integer-text-p nil))
    (block scan
      (loop while (< i n)
            do (if (digit-char-p (char s i))
                   (incf i)
                   (return-from pg-integer-text-p nil))))
    t))

(defun pg-float-text-p (s)
  (let ((n (length s))
        (i 0)
        (digits 0)
        (dotp nil)
        (expp nil))
    (when (= n 0) (return-from pg-float-text-p nil))
    (when (or (char= (char s 0) #\+) (char= (char s 0) #\-)) (setq i 1))
    (block scan
      (loop while (< i n)
            do (let ((ch (char s i)))
                 (cond ((digit-char-p ch) (incf digits) (incf i))
                       ((and (char= ch #\.) (not dotp) (not expp))
                        (setq dotp t) (incf i))
                       ((and (or (char= ch #\e) (char= ch #\E)) (> digits 0) (not expp))
                        (setq expp t) (incf i)
                        (when (and (< i n) (or (char= (char s i) #\+) (char= (char s i) #\-)))
                          (incf i))
                        (when (>= i n) (return-from pg-float-text-p nil)))
                       (t (return-from pg-float-text-p nil))))))
    (and (> digits 0) (or dotp expp))))

(defun pg-text-param->value (s &optional oid)
  "Coerce a text-format parameter into a typed SQL value.
When the client explicitly declared OID 25 (text), preserve S as a string.
When a numeric or boolean OID is declared, validate strictly (raising 22P02).
Otherwise integer/float looking values become numbers so `col = $1' compares
numerically; everything else stays TEXT."
  (cond ((eql oid +oid-text+) s)
        ((or (eql oid +oid-int2+) (eql oid +oid-int4+) (eql oid +oid-int8+))
         (let ((ty-name (cond ((eql oid +oid-int2+) "smallint")
                              ((eql oid +oid-int4+) "integer")
                              (t "bigint")))
               (lo (cond ((eql oid +oid-int2+) -32768)
                         ((eql oid +oid-int4+) -2147483648)
                         (t -9223372036854775808)))
               (hi (cond ((eql oid +oid-int2+) 32767)
                         ((eql oid +oid-int4+) 2147483647)
                         (t 9223372036854775807))))
           (if (pg-integer-text-p s)
               (let ((val (handler-case (parse-integer s)
                            (error () (pg-raise "22P02" (format nil "invalid input syntax for type ~A: \"~A\"" ty-name s))))))
                 (when (or (< val lo) (> val hi))
                   (pg-raise "22003" (format nil "value \"~A\" is out of range for type ~A" s ty-name)))
                 val)
               (pg-raise "22P02" (format nil "invalid input syntax for type ~A: \"~A\"" ty-name s)))))
        ((eql oid +oid-float4+)
         (handler-case
             (asql.exec::pg-coerce-float4 (asql.exec::pg-parse-float s "real") s)
           (sql-runtime-error (e)
             (pg-raise (or (asql-error-code e) "22P02") (asql-error-message e)))))
        ((eql oid +oid-float8+)
         (handler-case
             (asql.exec::pg-parse-float s)
           (sql-runtime-error (e)
             (pg-raise (or (asql-error-code e) "22P02") (asql-error-message e)))))
        ((pg-integer-text-p s)
         (handler-case (parse-integer s) (error () s)))
        ((pg-float-text-p s)
         (let ((*read-default-float-format* 'double-float))
           (handler-case (float (read-from-string s) 1.0d0) (error () s))))
        (t s)))

(defun pg-decode-binary-param (raw oid)
  "Decode a binary-format (format=1) parameter according to OID."
  (let ((n (length raw)))
    (cond
      ((eql oid +oid-bool+)
       (if (= n 1)
           (if (zerop (aref raw 0)) 0 1)
           (pg-raise "22P02" (format nil "invalid binary bool length ~D" n))))
      ((eql oid +oid-int2+)
       (if (= n 2)
           (pg-i16be-ref raw 0)
           (pg-raise "22P02" (format nil "invalid binary int2 length ~D" n))))
      ((eql oid +oid-int4+)
       (if (= n 4)
           (pg-i32be-ref raw 0)
           (pg-raise "22P02" (format nil "invalid binary int4 length ~D" n))))
      ((eql oid +oid-int8+)
       (if (= n 8)
           (pg-i64be-ref raw 0)
           (pg-raise "22P02" (format nil "invalid binary int8 length ~D" n))))
      ((eql oid +oid-float4+)
       (if (= n 4)
           (let* ((u (u32be-ref raw 0))
                  (exp (logand (ash u -23) #xff))
                  (frac (logand u #x7fffff))
                  (sign (ash u -31)))
             (if (= exp #xff)
                 (cond ((not (zerop frac)) "NaN")
                       ((zerop sign) "Infinity")
                       (t "-Infinity"))
                 (pg-u32-bits-to-double u)))
           (pg-raise "22P02" (format nil "invalid binary float4 length ~D" n))))
      ((eql oid +oid-float8+)
       (if (= n 8)
           (let* ((u (pg-u64be-ref raw 0))
                  (exp (logand (ash u -52) #x7ff))
                  (frac (logand u #xfffffffffffff))
                  (sign (ash u -63)))
             (if (= exp #x7ff)
                 (cond ((not (zerop frac)) "NaN")
                       ((zerop sign) "Infinity")
                       (t "-Infinity"))
                 (u64-bits-to-double u)))
           (pg-raise "22P02" (format nil "invalid binary float8 length ~D" n))))
      ((eql oid +oid-bytea+)
       (pg-sub-octets raw 0 n))
      ((eql oid +oid-text+)
       (utf8-to-string raw 0 n))
      ((or (null oid) (zerop oid))
       (pg-sub-octets raw 0 n))
      (t
       (error 'sql-unsupported-error
              :message (format nil "unsupported binary parameter OID ~D" oid))))))

(defun pg-decode-param (raw fmt &optional oid)
  (cond ((or (null fmt) (zerop fmt))
         (pg-text-param->value (utf8-to-string raw) oid))
        ((= fmt 1)
         (pg-decode-binary-param raw oid))
        (t (error 'sql-unsupported-error
                  :message (format nil "unsupported parameter format ~D" fmt)))))

(defun pg-format-for (fmts index)
  (cond ((null fmts) 0)
        ((= (length fmts) 1) (first fmts))
        ((< index (length fmts)) (nth index fmts))
        (t 0)))

;;;; ---------------------------------------------------------------------------
;;;; Startup handling
;;;; ---------------------------------------------------------------------------

(defun pg-parse-startup-params (sess payload)
  "Parse NUL-separated key/value pairs from StartupMessage body (after version)."
  (let ((pos 0)
        (limit (length payload)))
    (loop while (< pos limit)
          do (when (zerop (aref payload pos)) (return))
             (multiple-value-bind (key p1) (pg-read-cstr payload pos)
               (setq pos p1)
               (when (>= pos limit) (return))
               (multiple-value-bind (val p2) (pg-read-cstr payload pos)
                 (setq pos p2)
                 (cond ((string= key "user")
                        (when (> (length val) 0)
                          (setf (pg-session-user sess) val)))
                       ((string= key "database")
                        (when (> (length val) 0)
                          (setf (pg-session-database sess) val)))
                       ((string= key "application_name")
                        (setf (pg-session-application-name sess) val))
                       ((string= key "options")
                        (setf (pg-session-options sess) val)))))))
  (values))

(defun pg-out-parameter-status (sess key val)
  "Emit a ParameterStatus ('S') message for KEY = VAL."
  (let ((b (pg-new-buf)))
    (pg-buf-cstr b key)
    (pg-buf-cstr b val)
    (pg-out-frame sess +r-parameter-status+ (pg-buf->octets b))))

(defun pg-session-effective-tz (sess)
  "Return the active TimeZone string for SESS (local override if inside TX, else session)."
  (or (and sess (or (pg-session-local-tz sess) (pg-session-session-tz sess)))
      "UTC"))

(defun pg-session-effective-scs (sess)
  "Return the active standard_conforming_strings boolean for SESS (default T)."
  (if (null sess)
      t
      (let ((loc (pg-session-local-scs sess)))
        (if (eq loc :unset)
            (pg-session-session-scs sess)
            loc))))

(defun pg-scs-param-str (val)
  (if val "on" "off"))

(defun pg-out-startup-params (sess)
  (flet ((status (k v)
           (pg-out-parameter-status sess k v)))
    (status "server_version" "15.0")
    (status "server_encoding" "UTF8")
    (status "client_encoding" "UTF8")
    (status "DateStyle" "ISO, MDY")
    (status "TimeZone" (pg-session-effective-tz sess))
    (status "integer_datetimes" "on")
    (status "standard_conforming_strings" (pg-scs-param-str (pg-session-effective-scs sess)))
    (status "is_superuser" "on")
    (status "session_authorization" (or (pg-session-user sess) "postgres"))
    (status "intervalstyle" "postgres")
    (status "default_transaction_read_only" "off")
    (status "application_name" (or (pg-session-application-name sess) "")))
  (values))

(defun pg-out-startup-response (sess)
  ;; AuthenticationOk: 'R' len=8 code=0
  (let ((b (pg-new-buf)))
    (pg-buf-u32 b 0)
    (pg-out-frame sess +r-auth-ok+ (pg-buf->octets b)))
  (pg-out-startup-params sess)
  ;; BackendKeyData: 'K' pid + secret
  (let ((b (pg-new-buf)))
    (pg-buf-u32 b (pg-session-pid sess))
    (pg-buf-u32 b (pg-session-secret sess))
    (pg-out-frame sess +r-backend-key-data+ (pg-buf->octets b)))
  (pg-register-session sess)
  (setf (pg-session-state sess) :ready)
  (pg-out-ready sess)
  (values))

(defun pg-try-startup (sess)
  "Consume one startup-phase packet.  Returns T when a packet was consumed."
  (let* ((len (pg-session-inlen sess))
         (buf (pg-session-inbuf sess)))
    (when (< len 4) (return-from pg-try-startup nil))
    (let ((plen (u32be-ref buf 0)))
      (cond
        ((or (< plen 8) (> plen +pg-max-frame+))
         ;; fatal framing error: refuse loudly, then close the session
         (pg-out-error sess "08P01"
                       (format nil "invalid startup packet length ~D" plen))
         (pg-session-discard-input sess)
         (pg-unregister-session sess)
         (setf (pg-session-closed-p sess) t)
         nil)
        ((< len plen) nil)
        (t
         (let ((code (u32be-ref buf 4)))
           (cond
             ((= code +pg-cancel-request+)
              (when (>= plen 16)
                (let* ((target-pid (u32be-ref buf 8))
                       (target-secret (u32be-ref buf 12))
                       (target (gethash (cons target-pid target-secret)
                                        *pg-session-registry*)))
                  (when target
                    (setf (pg-session-cancel-requested target) t))))
              (pg-session-consume-input sess plen)
              (setf (pg-session-closed-p sess) t)
              nil)
             ((or (= code +pg-ssl-request+)
                  (= code +pg-gssenc-request+))
              (pg-out-bytes sess (make-octet-vec 1 78))   ; single byte 'N'
              (pg-session-consume-input sess plen)
              t)
             ((= code +pg-protocol-v3+)
              (pg-parse-startup-params sess (pg-sub-octets buf 8 plen))
              (pg-out-startup-response sess)
              (pg-session-consume-input sess plen)
              t)
             (t
              (pg-out-error sess "0A000"
                            (format nil "unsupported protocol version ~D" code))
              (pg-session-discard-input sess)
              (pg-unregister-session sess)
              (setf (pg-session-closed-p sess) t)
              nil))))))))

;;;; ---------------------------------------------------------------------------
;;;; LISTEN / UNLISTEN / NOTIFY and COPY ... FROM STDIN / TO STDOUT (text mode)
;;;; ---------------------------------------------------------------------------

(defun pg-skip-ws (s i)
  (let ((n (length s)))
    (loop while (and (< i n) (pg-ws-p (char s i))) do (incf i))
    i))

(defun pg-ident-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_) (char= ch #\$)))

(defun pg-read-ident (s i)
  "Read an unquoted or double-quoted SQL identifier at I.
Returns (values lowercased-name next-index) or (values NIL I)."
  (let ((i (pg-skip-ws s i))
        (n (length s)))
    (cond
      ((>= i n) (values nil i))
      ((char= (char s i) #\")
       (let ((j (1+ i))
             (out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)))
         (loop while (< j n)
               do (let ((ch (char s j)))
                    (cond ((char= ch #\")
                           (if (and (< (1+ j) n) (char= (char s (1+ j)) #\"))
                               (progn (vector-push-extend #\" out) (incf j 2))
                               (return-from pg-read-ident
                                 (values (string-downcase (coerce out 'string)) (1+ j)))))
                          (t (vector-push-extend ch out) (incf j)))))
         (pg-raise "42601" "unterminated quoted identifier")))
      ((pg-ident-char-p (char s i))
       (let ((j i))
         (loop while (and (< j n) (pg-ident-char-p (char s j))) do (incf j))
         (values (string-downcase (subseq s i j)) j)))
      (t (values nil i)))))

(defun pg-read-word (s i)
  "Read an ASCII keyword word at I. Returns (values lowercased-word next-index) or (values NIL I)."
  (let ((i (pg-skip-ws s i))
        (n (length s)))
    (if (and (< i n) (alpha-char-p (char s i)))
        (let ((j i))
          (loop while (and (< j n) (or (alpha-char-p (char s j)) (char= (char s j) #\_)))
                do (incf j))
          (values (string-downcase (subseq s i j)) j))
        (values nil i))))

(defun pg-read-sql-string (s i)
  "Read a single-quoted SQL string literal at I, honoring '' escapes."
  (let ((i (pg-skip-ws s i))
        (n (length s)))
    (unless (and (< i n) (char= (char s i) #\'))
      (pg-raise "42601" "expected single-quoted string literal"))
    (let ((j (1+ i))
          (out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)))
      (loop while (< j n)
            do (let ((ch (char s j)))
                 (cond ((char= ch #\')
                        (if (and (< (1+ j) n) (char= (char s (1+ j)) #\'))
                            (progn (vector-push-extend #\' out) (incf j 2))
                            (return-from pg-read-sql-string
                              (values (coerce out 'string) (1+ j)))))
                       (t (vector-push-extend ch out) (incf j)))))
      (pg-raise "42601" "unterminated string literal"))))

(defun pg-quote-ident (name)
  (with-output-to-string (s)
    (write-char #\" s)
    (loop for ch across name
          do (when (char= ch #\") (write-char #\" s))
             (write-char ch s))
    (write-char #\" s)))

(defun pg-ensure-at-end (s i context)
  (let ((j (pg-skip-ws s i)))
    (when (< j (length s))
      (pg-raise "42601" (format nil "unexpected trailing text in ~A" context)))))

(defun pg-handle-listen (sess s i)
  (multiple-value-bind (chan j) (pg-read-ident s i)
    (unless chan
      (pg-raise "42601" "LISTEN requires a channel name"))
    (pg-ensure-at-end s j "LISTEN")
    (let ((subs (gethash chan *pg-listen-channels*)))
      (unless (member sess subs :test #'eq)
        (setf (gethash chan *pg-listen-channels*) (cons sess subs))))
    (pg-out-command-complete sess "LISTEN")))

(defun pg-handle-unlisten (sess s i)
  (let ((j (pg-skip-ws s i))
        (n (length s)))
    (cond
      ((and (< j n) (char= (char s j) #\*))
       (pg-ensure-at-end s (1+ j) "UNLISTEN")
       (pg-unlisten-all sess))
      (t
       (multiple-value-bind (chan k) (pg-read-ident s j)
         (unless chan
           (pg-raise "42601" "UNLISTEN requires a channel name or *"))
         (pg-ensure-at-end s k "UNLISTEN")
         (let ((remaining (delete sess (gethash chan *pg-listen-channels*) :test #'eq)))
           (if remaining
               (setf (gethash chan *pg-listen-channels*) remaining)
               (remhash chan *pg-listen-channels*))))))
    (pg-out-command-complete sess "UNLISTEN")))

(defun pg-handle-notify (sess s i)
  (multiple-value-bind (chan j) (pg-read-ident s i)
    (unless chan
      (pg-raise "42601" "NOTIFY requires a channel name"))
    (let* ((j (pg-skip-ws s j))
           (payload "")
           (end j))
      (when (and (< j (length s)) (char= (char s j) #\,))
        (multiple-value-bind (val k) (pg-read-sql-string s (1+ j))
          (setq payload val
                end k)))
      (pg-ensure-at-end s end "NOTIFY")
      (pg-out-command-complete sess "NOTIFY")
      (let ((pid (pg-session-pid sess)))
        (dolist (sub (gethash chan *pg-listen-channels*))
          (unless (pg-closed-p sub)
            (pg-out-notification sub pid chan payload)))))))

(defun pg-copy-escape-text (str)
  (with-output-to-string (out)
    (loop for ch across str
          do (cond ((char= ch #\\) (write-string "\\\\" out))
                   ((char= ch #\Tab) (write-string "\\t" out))
                   ((char= ch #\Newline) (write-string "\\n" out))
                   ((char= ch #\Return) (write-string "\\r" out))
                   (t (write-char ch out))))))

(defun pg-copy-format-field (v &optional sess)
  (cond ((sql-null-p v) "\\N")
        ((stringp v) (pg-copy-escape-text v))
        ((integerp v) (format nil "~D" v))
        ((floatp v)
         (if (postgres-dialect-p)
             (pg-format-float-text v t nil sess)
             (format-sql-float v)))
        ((sql-blob-p v)
         (pg-copy-escape-text
          (if (and (postgres-dialect-p) (pg-session-bytea-escape-p sess))
              (utf8-to-string (pg-bytes-to-escape-octets v))
              (concatenate 'string "\\x" (bytes-to-hex v)))))
        (t (pg-copy-escape-text (format nil "~A" v)))))

(defun pg-copy-unescape-field (str)
  (if (not (find #\\ str))
      str
      (let ((n (length str))
            (i 0)
            (out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)))
        (loop while (< i n)
              do (let ((ch (char str i)))
                   (if (and (char= ch #\\) (< (1+ i) n))
                       (let ((next (char str (1+ i))))
                         (vector-push-extend
                          (cond ((char= next #\\) #\\)
                                ((char= next #\t) #\Tab)
                                ((char= next #\n) #\Newline)
                                ((char= next #\r) #\Return)
                                ((char= next #\b) #\Backspace)
                                ((char= next #\f) #\Page)
                                ((char= next #\v) (code-char 11))
                                (t next))
                          out)
                         (incf i 2))
                       (progn
                         (vector-push-extend ch out)
                         (incf i)))))
        (coerce out 'string))))

(defun pg-parse-copy-cols (s i)
  (let ((i (pg-skip-ws s i))
        (n (length s)))
    (unless (and (< i n) (char= (char s i) #\())
      (return-from pg-parse-copy-cols (values nil i)))
    (incf i)
    (let ((cols nil))
      (loop
        (multiple-value-bind (col j) (pg-read-ident s i)
          (unless col
            (pg-raise "42601" "expected column name in COPY column list"))
          (push col cols)
          (let ((k (pg-skip-ws s j)))
            (cond ((and (< k n) (char= (char s k) #\,))
                   (setq i (1+ k)))
                  ((and (< k n) (char= (char s k) #\)))
                   (return-from pg-parse-copy-cols (values (nreverse cols) (1+ k))))
                  (t (pg-raise "42601" "expected ',' or ')' in COPY column list")))))))))

(defun pg-handle-copy (sess s i)
  "Handle COPY <table> [(<cols>)] FROM STDIN | TO STDOUT (text mode).
Returns :COPY-IN when entering copy-in mode, NIL otherwise."
  (multiple-value-bind (table p1) (pg-read-ident s i)
    (unless table
      (pg-raise "42601" "COPY requires a table name"))
    (multiple-value-bind (cols p2) (pg-parse-copy-cols s p1)
      (multiple-value-bind (dir p3) (pg-read-word s p2)
        (unless (or (equal dir "from") (equal dir "to"))
          (pg-raise "42601" "COPY requires FROM or TO"))
        (multiple-value-bind (target p4) (pg-read-word s p3)
          (let ((tail (string-downcase (string-trim-ws (subseq s (min p4 (length s)))))))
            (unless (or (string= tail "")
                        (string= tail "text")
                        (string= tail "with (format text)")
                        (string= tail "with (format 'text')"))
              (pg-raise "0A000" (format nil "unsupported COPY option: ~A" tail))))
          (cond
            ((and (equal dir "from") (equal target "stdin"))
             (pg-handle-copy-in-start sess table cols)
             :copy-in)
            ((and (equal dir "to") (equal target "stdout"))
             (pg-handle-copy-out sess table cols)
             nil)
            (t
             (pg-raise "0A000" "COPY only supports FROM STDIN and TO STDOUT"))))))))

(defun pg-copy-col-list-sql (cols)
  (format nil "~{~A~^, ~}" (mapcar #'pg-quote-ident cols)))

(defun pg-handle-copy-out (sess table cols)
  (let* ((db (pg-session-db sess))
         (sel-list (if cols (pg-copy-col-list-sql cols) "*"))
         (sql (format nil "SELECT ~A FROM ~A" sel-list (pg-quote-ident table)))
         (res (execute-sql db sql nil))
         (ncols (length (result-columns res)))
         (rows (result-rows res)))
    (pg-out-copy-response sess +r-copy-out-response+ ncols)
    (dolist (row rows)
      (let ((line (with-output-to-string (out)
                    (let ((first t))
                      (dolist (v row)
                        (if first (setq first nil) (write-char #\Tab out))
                        (write-string (pg-copy-format-field v sess) out)))
                    (write-char #\Newline out))))
        (pg-out-copy-data sess line)))
    (pg-out-copy-done sess)
    (pg-out-command-complete sess (format nil "COPY ~D" (length rows)))))

(defun pg-handle-copy-in-start (sess table cols)
  (let* ((db (pg-session-db sess))
         (ncols (if cols
                    (length cols)
                    (let ((res (execute-sql db
                                            (format nil "SELECT * FROM ~A LIMIT 0"
                                                    (pg-quote-ident table))
                                            nil)))
                      (length (result-columns res))))))
    (setf (pg-session-copy-in sess)
          (list :table table :cols cols :ncols ncols :chunks nil))
    (pg-out-copy-response sess +r-copy-in-response+ ncols)))

(defun pg-copy-split-lines (data)
  (let ((lines nil)
        (start 0)
        (n (length data)))
    (loop for i from 0 below n
          do (when (char= (char data i) #\Newline)
               (let ((end (if (and (> i start) (char= (char data (1- i)) #\Return))
                              (1- i)
                              i)))
                 (push (subseq data start end) lines))
               (setq start (1+ i))))
    (when (< start n)
      (let ((end (if (and (> n start) (char= (char data (1- n)) #\Return))
                     (1- n)
                     n)))
        (push (subseq data start end) lines)))
    (nreverse lines)))

(defconstant +pg-copy-max-bytes+ (* 64 1024 1024))

(defun pg-handle-copy-in-data (sess payload)
  (let* ((state (pg-session-copy-in sess))
         (new-bytes (+ (or (getf state :bytes) 0) (length payload))))
    (when (> new-bytes +pg-copy-max-bytes+)
      (setf (pg-session-copy-in sess) nil)
      (pg-raise "54000" "COPY input exceeds 64 MiB limit"))
    (let ((chunk (utf8-to-string payload)))
      (setf (getf state :bytes) new-bytes
            (getf state :chunks) (cons chunk (getf state :chunks)))))
  (values))

(defun pg-handle-copy-in-done (sess)
  (let ((state (pg-session-copy-in sess)))
    (setf (pg-session-copy-in sess) nil)
    (let* ((db (pg-session-db sess))
           (table (getf state :table))
           (cols (getf state :cols))
           (ncols (getf state :ncols))
           (chunks (nreverse (getf state :chunks)))
           (data (apply #'concatenate 'string chunks))
           (lines (pg-copy-split-lines data))
           (placeholders (format nil "~{$~D~^, ~}"
                                 (loop for k from 1 to ncols collect k)))
           (insert-sql (if cols
                           (format nil "INSERT INTO ~A (~A) VALUES (~A)"
                                   (pg-quote-ident table)
                                   (pg-copy-col-list-sql cols)
                                   placeholders)
                           (format nil "INSERT INTO ~A VALUES (~A)"
                                   (pg-quote-ident table)
                                   placeholders)))
           (count 0))
      (dolist (line lines)
        (unless (or (string= line "") (string= line "\\."))
          (let ((fields (split-string-char line #\Tab)))
            (when (/= (length fields) ncols)
              (pg-raise "22P04"
                        (format nil "COPY expected ~D columns, got ~D"
                                ncols (length fields))))
            (let ((vals (make-array ncols)))
              (loop for f in fields
                    for idx from 0
                    do (setf (aref vals idx)
                             (if (string= f "\\N")
                                 +sql-null+
                                 (pg-text-param->value (pg-copy-unescape-field f)))))
              (execute-sql-params db insert-sql vals)
              (incf count)))))
      (pg-out-command-complete sess (format nil "COPY ~D" count))
      (pg-out-ready sess)))
  (values))

(defun pg-handle-copy-in-fail (sess payload)
  (setf (pg-session-copy-in sess) nil)
  (let* ((msg (if (> (length payload) 0)
                  (pg-read-cstr payload 0)
                  "COPY canceled by client"))
         (text (if (and (stringp msg) (> (length msg) 0))
                   msg
                   "COPY canceled by client")))
    (pg-out-error sess "57014" text)
    (pg-out-ready sess))
  (values))

(defun pg-dispatch-special-stmt (sess stmt-sql)
  "Intercept LISTEN/UNLISTEN/NOTIFY/COPY statements before SQL parser.
Returns (values handled-p mode) where MODE is :COPY-IN or NIL."
  (multiple-value-bind (kw next) (pg-read-word stmt-sql 0)
    (cond
      ((equal kw "listen")
       (pg-handle-listen sess stmt-sql next)
       (values t nil))
      ((equal kw "unlisten")
       (pg-handle-unlisten sess stmt-sql next)
       (values t nil))
      ((equal kw "notify")
       (pg-handle-notify sess stmt-sql next)
       (values t nil))
      ((equal kw "copy")
       (values t (pg-handle-copy sess stmt-sql next)))
      (t (values nil nil)))))

;;;; ---------------------------------------------------------------------------
;;;; Simple query ('Q')
;;;; ---------------------------------------------------------------------------

(defun pg-classify-tx-control-stmt (stmt-sql)
  "Classify validated single-statement STMT-SQL for failed-transaction handling.
Returns :ROLLBACK-TO for a single `ROLLBACK [TRANSACTION] TO [SAVEPOINT] <name>',
:ROLLBACK for a single `ROLLBACK [TRANSACTION]' or `ABORT [WORK|TRANSACTION]',
:COMMIT for a single `COMMIT [TRANSACTION]', or NIL for anything else
\(including multi-statement strings, non-TX statements, or unparsed SQL)."
  (let ((parts (pg-split-sql stmt-sql)))
    (when (and parts (null (cdr parts)))
      (handler-case
          (let ((stmts (asql.sql:parse-sql-all (first parts))))
            (when (and stmts (null (cdr stmts)))
              (let ((st (first stmts)))
                (cond ((asql.sql:stmt-rollback-to-p st) :rollback-to)
                      ((or (asql.sql:stmt-rollback-p st)
                           (and (consp st) (eq (car st) :rollback-chain)))
                       :rollback)
                      ((or (asql.sql:stmt-commit-p st)
                           (and (consp st) (eq (car st) :commit-chain)))
                       (if (and (consp st) (eq (car st) :commit-chain))
                           :commit-chain
                           :commit))
                      (t nil)))))
        (error () nil)))))

(defun pg-tx-end-stmt-p (stmt-sql)
  "True when STMT-SQL is a valid single TX-control statement allowed in a failed transaction."
  (not (null (pg-classify-tx-control-stmt stmt-sql))))

(defun pg-leading-words (sql count)
  "Extract up to COUNT lowercased SQL keywords/words from the start of SQL,
skipping whitespace and comments."
  (let* ((n (length sql))
         (i (pg-skip-ws-and-comments sql 0 n))
         (out nil))
    (dotimes (_ count (nreverse out))
      (multiple-value-bind (w next) (pg-read-word sql i)
        (unless w (return (nreverse out)))
        (push w out)
        (setq i (pg-skip-ws-and-comments sql next n))))))

(defparameter *pg-tz-cache* (make-hash-table :test 'equal)
  "Cache mapping trimmed TimeZone specification strings to resolved
(cons canonical-name rule-or-fixed-offset).")

(defstruct pg-tz-rule
  (transitions #())
  (offsets #())
  (default-offset 0)
  (posix-rule nil))

(defstruct pg-posix-tz
  (std-off 0)
  (dst-off 0)
  (has-dst nil)
  (start-rule nil)
  (end-rule nil))

(defun pg-parse-tz-offset-hms (s &optional negate-posix)
  "Parse [+-]hh[:mm[:ss]] offset string into signed seconds east of UTC.
When NEGATE-POSIX is T, invert sign (POSIX convention: +5 means 5h west of UTC)."
  (let ((n (length s)))
    (when (= n 0) (return-from pg-parse-tz-offset-hms nil))
    (let* ((i 0)
           (sign 1))
      (cond ((char= (char s 0) #\+) (incf i))
            ((char= (char s 0) #\-) (setq sign -1) (incf i)))
      (when (>= i n) (return-from pg-parse-tz-offset-hms nil))
      (let* ((rest (subseq s i))
             (c1 (position #\: rest))
             (c2 (and c1 (position #\: rest :start (1+ c1))))
             (hs (if c1 (subseq rest 0 c1) rest))
             (ms (when c1 (subseq rest (1+ c1) (or c2 (length rest)))))
             (ss (when c2 (subseq rest (1+ c2)))))
        (when (and (> (length hs) 0) (every #'digit-char-p hs)
                   (or (null ms) (and (> (length ms) 0) (every #'digit-char-p ms)))
                   (or (null ss) (and (> (length ss) 0) (every #'digit-char-p ss))))
          (let ((hh (parse-integer hs))
                (mm (if ms (parse-integer ms) 0))
                (sec (if ss (parse-integer ss) 0)))
            (when (and (<= hh 167) (< mm 60) (< sec 60))
              (let ((tot (* sign (+ (* hh 3600) (* mm 60) sec))))
                (if negate-posix (- tot) tot)))))))))

(defun pg-skip-posix-tz-abbr (s i n)
  "Advance past a POSIX TZ abbreviation (alpha or <...>) starting at I; return next index or NIL."
  (cond
    ((>= i n) nil)
    ((char= (char s i) #\<)
     (let ((close (position #\> s :start (1+ i))))
       (when (and close (> close (1+ i))) (1+ close))))
    (t
     (let ((j i))
       (loop while (and (< j n) (alpha-char-p (char s j))) do (incf j))
       (when (>= (- j i) 3) j)))))

(defun pg-parse-posix-dst-rule (s)
  "Parse POSIX M-rule 'Mm.w.d[/[+-]hh[:mm[:ss]]]' into (list m w d time-sec), or NIL."
  (let ((n (length s)))
    (when (and (> n 0) (char-equal (char s 0) #\M))
      (let* ((slash (position #\/ s))
             (date-part (subseq s 1 (or slash n)))
             (time-part (when slash (subseq s (1+ slash))))
             (d1 (position #\. date-part))
             (d2 (and d1 (position #\. date-part :start (1+ d1)))))
        (when (and d1 d2)
          (let ((ms (subseq date-part 0 d1))
                (ws (subseq date-part (1+ d1) d2))
                (ds (subseq date-part (1+ d2))))
            (when (and (> (length ms) 0) (every #'digit-char-p ms)
                       (> (length ws) 0) (every #'digit-char-p ws)
                       (> (length ds) 0) (every #'digit-char-p ds))
              (let ((m (parse-integer ms))
                    (w (parse-integer ws))
                    (d (parse-integer ds))
                    (tsec (if time-part (pg-parse-tz-offset-hms time-part nil) 7200)))
                (when (and (<= 1 m 12) (<= 1 w 5) (<= 0 d 6) tsec)
                  (list m w d tsec))))))))))

(defun pg-parse-posix-tz (str)
  "Parse POSIX TZ string (e.g. 'EST5EDT,M3.2.0,M11.1.0' or '<-08>+08') into PG-POSIX-TZ, or NIL."
  (let* ((s (string-trim-ws str))
         (n (length s)))
    (when (= n 0) (return-from pg-parse-posix-tz nil))
    (let ((p1 (pg-skip-posix-tz-abbr s 0 n)))
      (unless (and p1 (< p1 n)) (return-from pg-parse-posix-tz nil))
      (let* ((comma (position #\, s :start p1))
             (head (subseq s p1 (or comma n)))
             (hlen (length head))
             ;; Split STD offset from optional DST name+offset
             (dst-start (position-if (lambda (c) (or (alpha-char-p c) (char= c #\<))) head)))
        (let* ((std-off-str (subseq head 0 (or dst-start hlen)))
               (std-off (pg-parse-tz-offset-hms std-off-str t)))
          (unless std-off (return-from pg-parse-posix-tz nil))
          (if (null dst-start)
              (when (null comma)
                (make-pg-posix-tz :std-off std-off :dst-off std-off :has-dst nil))
              (let ((p2 (pg-skip-posix-tz-abbr head dst-start hlen)))
                (when p2
                  (let* ((dst-off-str (subseq head p2))
                         (dst-off (if (= (length dst-off-str) 0)
                                      (+ std-off 3600)
                                      (pg-parse-tz-offset-hms dst-off-str t))))
                    (when (and dst-off comma)
                      (let ((c2 (position #\, s :start (1+ comma))))
                        (when c2
                          (let ((r1 (pg-parse-posix-dst-rule (subseq s (1+ comma) c2)))
                                (r2 (pg-parse-posix-dst-rule (subseq s (1+ c2)))))
                            (when (and r1 r2)
                              (make-pg-posix-tz :std-off std-off :dst-off dst-off
                                                :has-dst t :start-rule r1 :end-rule r2)))))))))))))))

(defun pg-posix-rule-utc-sec (year rule local-offset-sec)
  "Convert POSIX M-rule (m w d time-sec) in YEAR at LOCAL-OFFSET-SEC to UTC unix seconds."
  (let* ((m (first rule))
         (w (second rule))
         (d (third rule))
         (tsec (fourth rule))
         (day1 (asql.exec::dt-days-from-civil year m 1))
         (dow1 (mod (+ day1 4) 7))
         (delta (mod (- d dow1) 7))
         (nth-day (+ day1 delta (* (1- w) 7))))
    (when (= w 5)
      (let* ((nm (if (= m 12) 1 (1+ m)))
             (ny (if (= m 12) (1+ year) year))
             (next-m1 (asql.exec::dt-days-from-civil ny nm 1)))
        (loop while (>= nth-day next-m1) do (decf nth-day 7))))
    (- (+ (* nth-day 86400) tsec) local-offset-sec)))

(defun pg-posix-tz-offset-at (posix utc-sec)
  "Evaluate PG-POSIX-TZ offset in seconds east of UTC at UTC-SEC."
  (if (not (pg-posix-tz-has-dst posix))
      (pg-posix-tz-std-off posix)
      (let* ((approx-day (floor (+ utc-sec (pg-posix-tz-std-off posix)) 86400))
             (year (nth-value 0 (asql.exec::dt-civil-from-days approx-day)))
             (t-start (pg-posix-rule-utc-sec year (pg-posix-tz-start-rule posix)
                                             (pg-posix-tz-std-off posix)))
             (t-end (pg-posix-rule-utc-sec year (pg-posix-tz-end-rule posix)
                                           (pg-posix-tz-dst-off posix)))
             (dst-p (if (< t-start t-end)
                        (and (>= utc-sec t-start) (< utc-sec t-end))
                        (or (>= utc-sec t-start) (< utc-sec t-end)))))
        (if dst-p (pg-posix-tz-dst-off posix) (pg-posix-tz-std-off posix)))))

(defun pg-parse-tzif-bytes (buf)
  "Parse Linux TZif v1/v2/v3 binary bytes BUF into a PG-TZ-RULE, or NIL."
  (let ((n (length buf)))
    (when (< n 44) (return-from pg-parse-tzif-bytes nil))
    (unless (and (= (aref buf 0) 84) (= (aref buf 1) 90)
                 (= (aref buf 2) 105) (= (aref buf 3) 102))
      (return-from pg-parse-tzif-bytes nil))
    (let* ((ver (aref buf 4))
           (isut1 (u32be-ref buf 20))
           (isstd1 (u32be-ref buf 24))
           (leap1 (u32be-ref buf 28))
           (time1 (u32be-ref buf 32))
           (type1 (u32be-ref buf 36))
           (char1 (u32be-ref buf 40))
           (use-v2 (and (member ver '(50 51 52)) t))
           (off2 (+ 44 (* time1 4) time1 (* type1 6) char1 (* leap1 8) isstd1 isut1)))
      (when (and use-v2 (<= (+ off2 44) n)
                 (= (aref buf off2) 84) (= (aref buf (+ off2 1)) 90)
                 (= (aref buf (+ off2 2)) 105) (= (aref buf (+ off2 3)) 102))
        (let* ((isut2 (u32be-ref buf (+ off2 20)))
               (isstd2 (u32be-ref buf (+ off2 24)))
               (leap2 (u32be-ref buf (+ off2 28)))
               (time2 (u32be-ref buf (+ off2 32)))
               (type2 (u32be-ref buf (+ off2 36)))
               (char2 (u32be-ref buf (+ off2 40)))
               (t-off (+ off2 44))
               (idx-off (+ t-off (* time2 8)))
               (tt-off (+ idx-off time2))
               (footer-start (+ tt-off (* type2 6) char2 (* leap2 12) isstd2 isut2)))
          (when (and (<= footer-start n) (> type2 0))
            (let ((transitions (make-array time2))
                  (offsets (make-array time2))
                  (tt-offs (make-array type2))
                  (default-off nil))
              (dotimes (k type2)
                (let ((gmtoff (pg-i32be-ref buf (+ tt-off (* k 6))))
                      (isdst (aref buf (+ tt-off (* k 6) 4))))
                  (setf (aref tt-offs k) gmtoff)
                  (when (and (null default-off) (= isdst 0))
                    (setq default-off gmtoff))))
              (unless default-off (setq default-off (aref tt-offs 0)))
              (dotimes (k time2)
                (setf (aref transitions k) (pg-i64be-ref buf (+ t-off (* k 8)))
                      (aref offsets k) (aref tt-offs (aref buf (+ idx-off k)))))
              (let* ((footer-raw (when (< footer-start n)
                                   (string-trim '(#\Newline #\Return #\Space #\Tab)
                                                (utf8-to-string buf footer-start n))))
                     (posix (when (and footer-raw (> (length footer-raw) 0))
                              (pg-parse-posix-tz footer-raw))))
                (return-from pg-parse-tzif-bytes
                  (make-pg-tz-rule :transitions transitions
                                   :offsets offsets
                                   :default-offset default-off
                                   :posix-rule posix)))))))
      ;; Fallback to TZif v1 (32-bit)
      (when (and (<= (+ 44 (* time1 5) (* type1 6)) n) (> type1 0))
        (let ((t-off 44)
              (idx-off (+ 44 (* time1 4)))
              (tt-off (+ 44 (* time1 5)))
              (transitions (make-array time1))
              (offsets (make-array time1))
              (tt-offs (make-array type1))
              (default-off nil))
          (dotimes (k type1)
            (let ((gmtoff (pg-i32be-ref buf (+ tt-off (* k 6))))
                  (isdst (aref buf (+ tt-off (* k 6) 4))))
              (setf (aref tt-offs k) gmtoff)
              (when (and (null default-off) (= isdst 0))
                (setq default-off gmtoff))))
          (unless default-off (setq default-off (aref tt-offs 0)))
          (dotimes (k time1)
            (setf (aref transitions k) (pg-i32be-ref buf (+ t-off (* k 4)))
                  (aref offsets k) (aref tt-offs (aref buf (+ idx-off k)))))
          (make-pg-tz-rule :transitions transitions
                           :offsets offsets
                           :default-offset default-off
                           :posix-rule nil))))))

(defun pg-safe-zoneinfo-name-p (name)
  (and (stringp name)
       (> (length name) 0)
       (not (char= (char name 0) #\/))
       (not (search ".." name))
       (not (find (code-char 0) name))))

(defun pg-load-tzif (tz-name)
  "Load and parse /usr/share/zoneinfo/TZ-NAME, or NIL."
  (when (pg-safe-zoneinfo-name-p tz-name)
    (let ((path (concatenate 'string "/usr/share/zoneinfo/" tz-name)))
      (handler-case
          (with-open-file (s path :element-type '(unsigned-byte 8) :if-does-not-exist nil)
            (when s
              (let ((len (file-length s)))
                (when (and (integerp len) (>= len 44) (<= len 1048576))
                  (let ((buf (make-octet-vec len)))
                    (when (= (read-sequence buf s) len)
                      (pg-parse-tzif-bytes buf)))))))
        (error () nil)))))

(defun pg-parse-numeric-tz-hours (s)
  "Parse SQL numeric timezone offset like '-8', '10.5', or CL float-formatted '10.5d0'.
Returns (values offset-sec canonical-name) or (values NIL NIL)."
  (let* ((trimmed (string-trim-ws s))
         (n (length trimmed)))
    (when (= n 0) (return-from pg-parse-numeric-tz-hours (values nil nil)))
    (let ((i 0) (sign 1) (saw-digit nil) (saw-dot nil) (saw-exp nil) (saw-exp-digit nil))
      (cond ((char= (char trimmed 0) #\-) (setq sign -1 i 1))
            ((char= (char trimmed 0) #\+) (incf i)))
      (loop while (< i n) do
        (let ((ch (char trimmed i)))
          (cond ((digit-char-p ch)
                 (if saw-exp (setq saw-exp-digit t) (setq saw-digit t))
                 (incf i))
                ((and (char= ch #\.) (not saw-dot) (not saw-exp))
                 (setq saw-dot t)
                 (incf i))
                ((and (not saw-exp) saw-digit
                      (member ch '(#\d #\D #\e #\E) :test #'char=))
                 (setq saw-exp t)
                 (incf i)
                 (when (and (< i n)
                            (or (char= (char trimmed i) #\+)
                                (char= (char trimmed i) #\-)))
                   (incf i)))
                (t (return-from pg-parse-numeric-tz-hours (values nil nil))))))
      (unless (and saw-digit (or (not saw-exp) saw-exp-digit))
        (return-from pg-parse-numeric-tz-hours (values nil nil)))
      (let* ((*read-default-float-format* 'double-float)
             (hours (handler-case (float (read-from-string trimmed) 1.0d0)
                      (error () nil))))
        (when (and hours (<= (abs hours) 16.0d0))
          (let ((sec (round (* hours 3600.0d0))))
            (when (< (abs sec) 57600)
              (let* ((as (abs sec))
                     (hh (truncate as 3600))
                     (mm (truncate (rem as 3600) 60))
                     (ss (rem as 60))
                     (sgn (if (< sec 0) "-" "+"))
                     (inv (if (< sec 0) "+" "-"))
                     (off-fmt (cond ((and (= mm 0) (= ss 0)) (format nil "~2,'0D" hh))
                                    ((= ss 0) (format nil "~2,'0D:~2,'0D" hh mm))
                                    (t (format nil "~2,'0D:~2,'0D:~2,'0D" hh mm ss)))))
                (declare (ignore sign))
                (values sec (format nil "<~A~A>~A~A" sgn off-fmt inv off-fmt))))))))))

(defun pg-resolve-timezone-spec (tz-str)
  "Resolve TimeZone parameter string TZ-STR into (values canonical-name rule-or-offset),
or (values NIL NIL) when invalid."
  (when (stringp tz-str)
    (let* ((trimmed (string-trim-ws tz-str))
           (cached (gethash trimmed *pg-tz-cache*)))
      (when cached
        (return-from pg-resolve-timezone-spec (values (car cached) (cdr cached))))
      (flet ((cache-and-return (cname rule)
               (setf (gethash trimmed *pg-tz-cache*) (cons cname rule))
               (return-from pg-resolve-timezone-spec (values cname rule))))
        (when (member (string-upcase trimmed) '("UTC" "GMT" "ETC/UTC" "ETC/GMT" "Z")
                      :test #'string=)
          (cache-and-return trimmed 0))
        (multiple-value-bind (sec cn) (pg-parse-numeric-tz-hours trimmed)
          (when sec (cache-and-return cn sec)))
        (when (and (> (length trimmed) 0)
                   (or (char= (char trimmed 0) #\+) (char= (char trimmed 0) #\-)))
          (let ((sec (asql.exec::%window-parse-tz-offset-sec trimmed)))
            (when sec (cache-and-return trimmed sec))))
        (let ((tzif (pg-load-tzif trimmed)))
          (when tzif (cache-and-return trimmed tzif)))
        (let ((abbr (asql.exec::%window-parse-tz-offset-sec trimmed)))
          (when abbr (cache-and-return trimmed abbr)))
        (let ((posix (pg-parse-posix-tz trimmed)))
          (when posix (cache-and-return trimmed posix)))
        (values nil nil)))))

(defun pg-tz-offset-at (tz-spec utc-sec)
  "Return signed seconds east of UTC for TZ-SPEC at integer UTC-SEC."
  (multiple-value-bind (_ rule) (pg-resolve-timezone-spec tz-spec)
    (declare (ignore _))
    (cond
      ((integerp rule) rule)
      ((pg-posix-tz-p rule) (pg-posix-tz-offset-at rule utc-sec))
      ((pg-tz-rule-p rule)
       (let* ((trans (pg-tz-rule-transitions rule))
              (offs (pg-tz-rule-offsets rule))
              (n (length trans)))
         (cond
           ((= n 0)
            (if (pg-tz-rule-posix-rule rule)
                (pg-posix-tz-offset-at (pg-tz-rule-posix-rule rule) utc-sec)
                (pg-tz-rule-default-offset rule)))
           ((< utc-sec (aref trans 0))
            (pg-tz-rule-default-offset rule))
           ((>= utc-sec (aref trans (1- n)))
            (if (pg-tz-rule-posix-rule rule)
                (pg-posix-tz-offset-at (pg-tz-rule-posix-rule rule) utc-sec)
                (aref offs (1- n))))
           (t
            (let ((lo 0) (hi (1- n)))
              (loop while (< lo hi) do
                (let ((mid (ash (+ lo hi 1) -1)))
                  (if (<= (aref trans mid) utc-sec)
                      (setq lo mid)
                      (setq hi (1- mid)))))
              (aref offs lo))))))
      (t 0))))

(defun pg-sync-session-tz-to-db (sess)
  "Synchronize SESS's active TimeZone into its embedded DB settings."
  (let ((db (pg-session-db sess)))
    (when db
      (asql.exec::setting-set db "timezone" (pg-session-effective-tz sess)))))

(defun pg-sync-session-scs-to-db (sess)
  "Synchronize SESS's active standard_conforming_strings into its embedded DB settings."
  (let ((db (pg-session-db sess)))
    (when db
      (asql.exec::setting-set db "standard_conforming_strings"
                              (pg-scs-param-str (pg-session-effective-scs sess))))))

(defun pg-parse-scs-bool (raw-val)
  "Parse a PostgreSQL boolean GUC value for standard_conforming_strings.
Returns (values bool valid-p)."
  (if (null raw-val)
      (values t t)
      (handler-case
          (values (not (zerop (asql.exec::pg-parse-boolean raw-val))) t)
        (error () (values nil nil)))))

(defun pg-reset-tx-gucs-on-rollback (sess old-effective-tz old-effective-scs)
  "Revert transaction-scoped session GUC state after a rolled-back transaction
and queue ParameterStatus updates to emit after ErrorResponse (before ReadyForQuery)."
  (setf (pg-session-session-tz sess) (pg-session-tx-entry-tz sess)
        (pg-session-local-tz sess) nil
        (pg-session-tz-savepoints sess) nil
        (pg-session-session-scs sess) (pg-session-tx-entry-scs sess)
        (pg-session-local-scs sess) :unset
        (pg-session-scs-savepoints sess) nil
        (pg-session-failed-tx sess) nil)
  (pg-sync-session-tz-to-db sess)
  (pg-sync-session-scs-to-db sess)
  (let ((new-effective-tz (pg-session-effective-tz sess))
        (new-effective-scs (pg-session-effective-scs sess)))
    (unless (string= old-effective-tz new-effective-tz)
      (push (cons "TimeZone" new-effective-tz)
            (pg-session-pending-param-status sess)))
    (unless (eq old-effective-scs new-effective-scs)
      (push (cons "standard_conforming_strings"
                  (pg-scs-param-str new-effective-scs))
            (pg-session-pending-param-status sess)))))

(defun pg-exec-sql-for-session (sess sql &optional params)
  "Execute SQL (with optional PARAMS) for SESS, preserving PG failed-TX semantics
and tracking session/local TimeZone and standard_conforming_strings across SET,
SAVEPOINT, COMMIT, and ROLLBACK."
  (let* ((db (pg-session-db sess))
         (in-failed-tx (and (pg-db-tx-active-p sess)
                            (pg-session-failed-tx sess)))
         (tx-kind (when in-failed-tx
                    (pg-classify-tx-control-stmt sql))))
    (when (and in-failed-tx (null tx-kind))
      (pg-raise "25P02"
                "current transaction is aborted, commands ignored until end of transaction block"))
    (let* ((exec-sql-text
             (cond
               ((and in-failed-tx (eq tx-kind :commit-chain)) "ROLLBACK AND CHAIN")
               ((and in-failed-tx (eq tx-kind :commit)) "ROLLBACK")
               (t sql)))
           (was-tx (pg-db-tx-active-p sess))
           (old-effective-tz (pg-session-effective-tz sess))
           (old-effective-scs (pg-session-effective-scs sess))
           (asql.sql::*pg-standard-conforming-strings* old-effective-scs)
           (parsed-stmt (let ((parts (pg-split-sql exec-sql-text)))
                          (when (and parts (null (cdr parts)))
                            (handler-case
                                (let ((stmts (asql.sql:parse-sql-all (first parts))))
                                  (when (and stmts (null (cdr stmts)))
                                    (first stmts)))
                              (error () nil)))))
           (set-stmt-p (and parsed-stmt (asql.sql::stmt-set-p parsed-stmt)))
           (set-name (when set-stmt-p (asql.sql::stmt-set-name parsed-stmt)))
           (set-tz-p (and set-stmt-p (string-equal set-name "timezone")))
           (set-scs-p (and set-stmt-p (string-equal set-name "standard_conforming_strings")))
           (set-local-p (and (or set-tz-p set-scs-p)
                             (equal (second (pg-leading-words exec-sql-text 2)) "local")))
           (norm-tz nil)
           (norm-scs t))
      (when (and (not was-tx) parsed-stmt)
        (cond
          ((asql.sql:stmt-savepoint-p parsed-stmt)
           (pg-raise "25P01" "SAVEPOINT can only be used in transaction blocks"))
          ((asql.sql:stmt-rollback-to-p parsed-stmt)
           (pg-raise "25P01" "ROLLBACK TO SAVEPOINT can only be used in transaction blocks"))
          ((asql.sql:stmt-release-p parsed-stmt)
           (pg-raise "25P01" "RELEASE SAVEPOINT can only be used in transaction blocks"))))
      (when set-tz-p
        (let* ((raw-val (or (asql.sql::stmt-set-value parsed-stmt) "UTC")))
          (multiple-value-bind (cn rule) (pg-resolve-timezone-spec raw-val)
            (declare (ignore rule))
            (unless cn
              (pg-raise "22023"
                        (format nil "invalid value for parameter \"TimeZone\": \"~A\"" raw-val)))
            (setq norm-tz cn))))
      (when set-scs-p
        (multiple-value-bind (val valid-p)
            (pg-parse-scs-bool (asql.sql::stmt-set-value parsed-stmt))
          (unless valid-p
            (pg-raise "22023"
                      "parameter \"standard_conforming_strings\" requires a Boolean value"))
          (setq norm-scs val)))
      (let ((res (handler-case
                     (if params
                         (execute-sql-params db exec-sql-text params)
                         (execute-sql db exec-sql-text nil))
                   (error (e)
                     ;; When PostgreSQL auto-rolls back a failed COMMIT (e.g.
                     ;; class-23 deferred constraint error), tx-active drops
                     ;; from T to NIL on error: revert TX-scoped GUCs and clear
                     ;; failed-tx so ReadyForQuery reports 'I'.
                     (when (and was-tx (not (pg-db-tx-active-p sess)))
                       (pg-reset-tx-gucs-on-rollback
                        sess old-effective-tz old-effective-scs))
                     (error e)))))
        (when (or (eq tx-kind :rollback-to)
                  (and in-failed-tx (eq tx-kind :commit-chain)))
          (setf (pg-session-failed-tx sess) nil))
        (when (and in-failed-tx (eq tx-kind :commit-chain))
          (setf (pg-session-session-tz sess) (pg-session-tx-entry-tz sess)
                (pg-session-session-scs sess) (pg-session-tx-entry-scs sess)
                (pg-session-local-tz sess) nil
                (pg-session-tz-savepoints sess) nil
                (pg-session-local-scs sess) :unset
                (pg-session-scs-savepoints sess) nil)
          (pg-sync-session-tz-to-db sess)
          (pg-sync-session-scs-to-db sess))
        (let ((now-tx (pg-db-tx-active-p sess)))
          (cond
            ((and (not was-tx) now-tx)
             (setf (pg-session-tx-entry-tz sess) (pg-session-session-tz sess)
                   (pg-session-local-tz sess) nil
                   (pg-session-tz-savepoints sess) nil
                   (pg-session-tx-entry-scs sess) (pg-session-session-scs sess)
                   (pg-session-local-scs sess) :unset
                   (pg-session-scs-savepoints sess) nil))
            ((and was-tx (not now-tx))
             (when (or (eq tx-kind :rollback)
                       (eq tx-kind :commit)
                       (and parsed-stmt
                            (or (asql.sql:stmt-rollback-p parsed-stmt)
                                (and (consp parsed-stmt) (eq (car parsed-stmt) :rollback-chain)))))
               (setf (pg-session-session-tz sess) (pg-session-tx-entry-tz sess)
                     (pg-session-session-scs sess) (pg-session-tx-entry-scs sess)))
             (setf (pg-session-local-tz sess) nil
                   (pg-session-tz-savepoints sess) nil
                   (pg-session-local-scs sess) :unset
                   (pg-session-scs-savepoints sess) nil)
             (pg-sync-session-tz-to-db sess)
             (pg-sync-session-scs-to-db sess))
            (set-tz-p
             (if set-local-p
                 (when now-tx
                   (setf (pg-session-local-tz sess) norm-tz))
                 (setf (pg-session-session-tz sess) norm-tz
                       (pg-session-local-tz sess) nil))
             (pg-sync-session-tz-to-db sess))
            (set-scs-p
             (if set-local-p
                 (when now-tx
                   (setf (pg-session-local-scs sess) norm-scs))
                 (setf (pg-session-session-scs sess) norm-scs
                       (pg-session-local-scs sess) :unset))
             (pg-sync-session-scs-to-db sess))
            ((and parsed-stmt (asql.sql::stmt-reset-p parsed-stmt))
             (let ((rname (asql.sql::stmt-reset-name parsed-stmt)))
               (cond
                 ((string-equal rname "all")
                  (setf (pg-session-session-tz sess) "UTC"
                        (pg-session-local-tz sess) nil
                        (pg-session-tx-entry-tz sess) "UTC"
                        (pg-session-tz-savepoints sess) nil
                        (pg-session-session-scs sess) t
                        (pg-session-local-scs sess) :unset
                        (pg-session-tx-entry-scs sess) t
                        (pg-session-scs-savepoints sess) nil)
                  (pg-sync-session-tz-to-db sess)
                  (pg-sync-session-scs-to-db sess))
                 ((string-equal rname "timezone")
                  (setf (pg-session-session-tz sess) "UTC"
                        (pg-session-local-tz sess) nil)
                  (pg-sync-session-tz-to-db sess))
                 ((string-equal rname "standard_conforming_strings")
                  (setf (pg-session-session-scs sess) t
                        (pg-session-local-scs sess) :unset)
                  (pg-sync-session-scs-to-db sess)))))
            ((and parsed-stmt (asql.sql:stmt-savepoint-p parsed-stmt))
             (let ((sp-name (string-downcase (asql.sql:stmt-savepoint-name parsed-stmt))))
               (push (list sp-name
                           (pg-session-session-tz sess)
                           (pg-session-local-tz sess))
                     (pg-session-tz-savepoints sess))
               (push (list sp-name
                           (pg-session-session-scs sess)
                           (pg-session-local-scs sess))
                     (pg-session-scs-savepoints sess))))
            ((and parsed-stmt (asql.sql:stmt-rollback-to-p parsed-stmt))
             (let* ((sp-name (string-downcase (asql.sql:stmt-rollback-to-name parsed-stmt)))
                    (tail (member sp-name (pg-session-tz-savepoints sess)
                                  :key #'first :test #'string=))
                    (scs-tail (member sp-name (pg-session-scs-savepoints sess)
                                      :key #'first :test #'string=)))
               (when tail
                 (setf (pg-session-session-tz sess) (second (car tail))
                       (pg-session-local-tz sess) (third (car tail))
                       (pg-session-tz-savepoints sess) tail)
                 (pg-sync-session-tz-to-db sess))
               (when scs-tail
                 (setf (pg-session-session-scs sess) (second (car scs-tail))
                       (pg-session-local-scs sess) (third (car scs-tail))
                       (pg-session-scs-savepoints sess) scs-tail)
                 (pg-sync-session-scs-to-db sess))))
            ((and parsed-stmt (asql.sql:stmt-release-p parsed-stmt))
             (let* ((sp-name (string-downcase (asql.sql:stmt-release-name parsed-stmt)))
                    (tail (member sp-name (pg-session-tz-savepoints sess)
                                  :key #'first :test #'string=))
                    (scs-tail (member sp-name (pg-session-scs-savepoints sess)
                                      :key #'first :test #'string=)))
               (when tail
                 (setf (pg-session-tz-savepoints sess) (cdr tail)))
               (when scs-tail
                 (setf (pg-session-scs-savepoints sess) (cdr scs-tail)))))))
        (let ((new-effective-tz (pg-session-effective-tz sess))
              (new-effective-scs (pg-session-effective-scs sess)))
          (unless (string= old-effective-tz new-effective-tz)
            (pg-out-parameter-status sess "TimeZone" new-effective-tz))
          (unless (eq old-effective-scs new-effective-scs)
            (pg-out-parameter-status sess "standard_conforming_strings"
                                     (pg-scs-param-str new-effective-scs))))
        res))))

(defun pg-handle-query (sess payload)
  (setf (pg-session-ignore-until-sync sess) nil)
  (let* ((asql.sql::*pg-standard-conforming-strings* (pg-session-effective-scs sess))
         (stop (or (position 0 payload) (length payload)))
         (sql (utf8-to-string payload 0 stop))
         (stmts (pg-split-sql sql)))
    (if (null stmts)
        (progn
          (pg-out-empty-query sess)
          (pg-out-ready sess))
        (let ((db (pg-session-db sess))
              (aborted nil)
              (copy-in nil))
          (dolist (stmt-sql stmts)
            (unless (or aborted copy-in)
              (cond
                ((and (pg-db-tx-active-p sess)
                      (pg-session-failed-tx sess)
                      (not (pg-tx-end-stmt-p stmt-sql)))
                 (pg-out-error sess "25P02"
                               "current transaction is aborted, commands ignored until end of transaction block")
                 (setq aborted t))
                (t
                 (handler-case
                     (multiple-value-bind (handled mode)
                         (pg-dispatch-special-stmt sess stmt-sql)
                       (if handled
                           (when (eq mode :copy-in)
                             (setq copy-in t))
                           (let ((res (pg-exec-sql-for-session sess stmt-sql nil)))
                             (when res
                               (if (result-columns res)
                                   (multiple-value-bind (hint-oids col-scales col-fmts)
                                       (pg-sql-column-metadata stmt-sql nil db)
                                     (setq res (pg-apply-result-col-fmts sess res col-fmts))
                                     (pg-emit-result sess res hint-oids col-scales))
                                   (pg-emit-result sess res nil nil))))))
                   (asql-error (e)
                     (pg-out-error sess (asql-error-code e) (asql-error-message e))
                     (setq aborted t))
                   (error (e)
                     (pg-out-error sess "XX000"
                                   (format nil "internal error: ~A" e))
                     (setq aborted t)))))))
          (unless copy-in
            (pg-out-ready sess)))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Extended query: Parse / Bind / Describe / Execute / Close / Sync
;;;; ---------------------------------------------------------------------------

(defun pg-handle-parse (sess payload)
  (let ((plen (length payload)))
    (multiple-value-bind (name pos) (pg-read-cstr payload 0)
      (multiple-value-bind (sql pos2) (pg-read-cstr payload pos)
        (when (and (pg-db-tx-active-p sess)
                   (pg-session-failed-tx sess)
                   (pg-sql-has-code-p sql)
                   (not (pg-tx-end-stmt-p sql)))
          (pg-raise "25P02"
                    "current transaction is aborted, commands ignored until end of transaction block"))
        (let ((oids nil)
              (p pos2))
          (when (< plen (+ p 2))
            (pg-raise "08P01" "truncated Parse message (missing parameter OID count)"))
          (let ((noids (u16be-ref payload p)))
            (incf p 2)
            (when (< plen (+ p (* noids 4)))
              (pg-raise "08P01" "truncated Parse message (missing parameter OIDs)"))
            (dotimes (i noids)
              (push (u32be-ref payload p) oids)
              (incf p 4))
            (setq oids (nreverse oids)))
          (let ((stmt (let ((asql.sql::*pg-standard-conforming-strings*
                               (pg-session-effective-scs sess)))
                        (make-pg-stmt :name name
                                      :sql sql
                                      :param-count (max (pg-count-params sql) (length oids))
                                      :param-oids oids))))
            (setf (gethash name (pg-session-statements sess)) stmt)
            (pg-out-parse-complete sess))))))
  (values))

(defun pg-unknown-result-format-p (fmts)
  (dolist (f fmts nil)
    (when (and (integerp f) (/= f 0) (/= f 1)) (return t))))

(defun pg-handle-bind (sess payload)
  (let ((plen (length payload)))
    (multiple-value-bind (portal-name p1) (pg-read-cstr payload 0)
      (multiple-value-bind (stmt-name p2) (pg-read-cstr payload p1)
        (let ((pos p2)
              (stmt nil))
          (setq stmt (gethash stmt-name (pg-session-statements sess)))
          (unless stmt
            (pg-raise "26000"
                      (format nil "prepared statement \"~A\" does not exist" stmt-name)))
          (when (> (+ pos 2) plen)
            (pg-raise "08P01" "truncated Bind message"))
          (let* ((nfmt (u16be-ref payload pos))
                 (fmts nil))
            (incf pos 2)
            (when (> (+ pos (* 2 nfmt)) plen)
              (pg-raise "08P01" "truncated Bind parameter formats"))
            (dotimes (i nfmt)
              (push (u16be-ref payload pos) fmts)
              (incf pos 2))
            (setq fmts (nreverse fmts))
            (when (> (+ pos 2) plen)
              (pg-raise "08P01" "truncated Bind message"))
            (let ((nparams (u16be-ref payload pos)))
              (incf pos 2)
              (when (and (> nfmt 1) (/= nfmt nparams))
                (pg-raise "08P01" "parameter format count does not match parameter count"))
              (let ((vals nil))
                (dotimes (i nparams)
                  (when (> (+ pos 4) plen)
                    (pg-raise "08P01" "truncated Bind parameter"))
                  (let ((vlen (u32be-ref payload pos)))
                    (incf pos 4)
                    (cond
                      ((= vlen #xffffffff)
                       (push +sql-null+ vals))
                      ((> (+ pos vlen) plen)
                       (pg-raise "08P01" "truncated Bind parameter value"))
                      (t
                       (let ((raw (pg-sub-octets payload pos (+ pos vlen)))
                             (oid (nth i (pg-stmt-param-oids stmt))))
                         (incf pos vlen)
                         (push (pg-decode-param raw (pg-format-for fmts i) oid) vals))))))
                (let* ((params (coerce (nreverse vals) 'vector))
                       (result-formats nil)
                       (portal nil))
                  ;; remaining: int16 nresult-formats + formats (0=text, 1=binary)
                  (when (< plen (+ pos 2))
                    (pg-raise "08P01" "truncated Bind message (missing result format count)"))
                  (let* ((nrf (u16be-ref payload pos))
                         (rf nil))
                    (incf pos 2)
                    (when (< plen (+ pos (* nrf 2)))
                      (pg-raise "08P01" "truncated Bind message (missing result format codes)"))
                    (dotimes (i nrf)
                      (push (u16be-ref payload pos) rf)
                      (incf pos 2))
                    (setq result-formats (nreverse rf))
                    (when (pg-unknown-result-format-p result-formats)
                      (error 'sql-unsupported-error
                             :message "unsupported result format code")))
                  (setq portal (make-pg-portal :name portal-name
                                               :stmt stmt
                                               :params params
                                               :result-formats result-formats))
                  (setf (gethash portal-name (pg-session-portals sess)) portal)
                  (pg-out-bind-complete sess)))))))))
  (values))

(defun pg-query-column-names (q &optional db cte-env)
  "Best-effort (values names query-p) for a PostgreSQL query AST node Q.
Always returns query-p = T for SELECT/SETOP/WITH/VALUES so Describe ('S')
emits RowDescription (including 0-column SELECT) rather than NoData."
  (cond
    ((asql.sql:stmt-with-p q)
     (let ((env (pg-cte-col-oids (asql.sql:stmt-with-ctes q) db cte-env)))
       (pg-query-column-names (asql.sql:stmt-with-query q) db env)))
    ((asql.sql:stmt-setop-p q)
     (pg-query-column-names (asql.sql:stmt-setop-left q) db cte-env))
    ((asql.sql:stmt-values-p q)
     (let ((rows (asql.sql:stmt-values-rows q)))
       (values (and rows (pg-values-col-names (length (first rows)))) t)))
    ((asql.sql:stmt-select-p q)
     (let ((items (asql.sql:stmt-select-columns q)))
       (if (null items)
           (values nil t)
           (let ((from-sources (nreverse (pg-collect-from-sources
                                          (asql.sql:stmt-select-from q) nil)))
                 (names nil)
                 (resolved-p t))
             (dolist (it items)
               (let ((alias (asql.sql:select-item-alias it))
                     (e (asql.sql:select-item-expr it)))
                 (cond (alias (push alias names))
                       ((asql.sql:col-expr-p e) (push (asql.sql:col-expr-name e) names))
                       ((asql.sql:func-expr-p e) (push (asql.sql:func-expr-name e) names))
                       ((asql.sql:cast-expr-p e)
                        (push (asql.exec::pg-cast-outname (asql.sql:cast-expr-type e)
                                                          (asql.sql:cast-expr-arg e))
                              names))
                       ((asql.sql:star-expr-p e)
                        (let ((expanded (pg-expand-star-named-oids e from-sources db cte-env)))
                          (if (eq expanded :bail)
                              (setq resolved-p nil)
                              (dolist (p expanded)
                                (push (or (car p) "?column?") names)))))
                       (t (push "?column?" names)))))
             (if resolved-p
                 (values (nreverse names) t)
                 (values nil t))))))
    (t (values nil nil))))

(defun pg-stmt-column-names (stmt &optional db)
  "Best-effort column names for a prepared statement (SELECT/SETOP/WITH/VALUES)."
  (handler-case
      (let ((stmts (asql.sql:parse-sql-all (pg-stmt-sql stmt))))
        (when (and stmts (null (cdr stmts)))
          (if (postgres-dialect-p)
              (pg-query-column-names (first stmts) db nil)
              (when (asql.sql:stmt-select-p (first stmts))
                (let ((names nil)
                      (ok t))
                  (dolist (it (asql.sql:stmt-select-columns (first stmts)))
                    (let ((alias (asql.sql:select-item-alias it))
                          (e (asql.sql:select-item-expr it)))
                      (cond (alias (push alias names))
                            ((asql.sql:col-expr-p e) (push (asql.sql:col-expr-name e) names))
                            ((asql.sql:func-expr-p e) (push (asql.sql:func-expr-name e) names))
                            ((asql.sql:cast-expr-p e) (push "?column?" names))
                            ((or (asql.sql:lit-expr-p e)
                                 (asql.sql:param-expr-p e))
                             (push "?column?" names))
                            (t (setq ok nil)))))
                  (when (and ok (= (length names) (length (asql.sql:stmt-select-columns (first stmts)))))
                    (values (nreverse names) t)))))))
    (error () nil)))

(defun pg-bool-type-name-p (ty)
  "True when CAST target type name TY denotes PostgreSQL boolean."
  (and (stringp ty)
       (let ((s (string-downcase (string-trim-ws ty))))
         (or (string= s "boolean") (string= s "bool")))))

(defun pg-jsonb-type-name-p (ty)
  "True when type name TY denotes PostgreSQL JSONB."
  (and (stringp ty)
       (string= (string-downcase (string-trim-ws ty)) "jsonb")))

(defun pg-float4-type-name-p (ty)
  "True when type name TY denotes PostgreSQL float4/real."
  (and (stringp ty)
       (let ((s (string-downcase (string-trim-ws ty))))
         (or (string= s "real") (string= s "float4")))))

(defun pg-collapse-ascii-ws (s)
  (asql.exec::%pg-collapse-ascii-ws s))

(defun pg-parse-temporal-type-precision (ty base-names tz-suffix &optional require-tz-suffix)
  "Parse a temporal type string TY matching BASE-NAMES with optional (p) and TZ-SUFFIX.
When REQUIRE-TZ-SUFFIX is T, TZ-SUFFIX must be present.
Returns (values T prec-or-nil) or NIL."
  (when (stringp ty)
    (let* ((u (pg-collapse-ascii-ws (string-upcase ty)))
           (paren (position #\( u)))
      (if (null paren)
          (when (or (and (not require-tz-suffix)
                         (member u base-names :test #'string=))
                    (and tz-suffix
                         (string= u (concatenate 'string (first base-names) " " tz-suffix))))
            (values t nil))
          (let ((close (position #\) u :start (1+ paren))))
            (when close
              (let* ((before (pg-collapse-ascii-ws (subseq u 0 paren)))
                     (inner (string-trim-ws (subseq u (1+ paren) close)))
                     (after (pg-collapse-ascii-ws (subseq u (1+ close)))))
                (when (and (or (and (not require-tz-suffix)
                                    (member before base-names :test #'string=)
                                    (= (length after) 0))
                               (and tz-suffix
                                    (string= before (first base-names))
                                    (string= after tz-suffix)))
                           (> (length inner) 0)
                           (every #'digit-char-p inner))
                  (values t (max 0 (min 6 (parse-integer inner))))))))))))

(defun pg-time-type-precision (ty)
  "If TY denotes TIME[(p)] [WITHOUT TIME ZONE], return (values T prec-or-nil)."
  (pg-parse-temporal-type-precision ty '("TIME") "WITHOUT TIME ZONE" nil))

(defun pg-timetz-type-precision (ty)
  "If TY denotes TIMETZ[(p)] / TIME[(p)] WITH TIME ZONE, return (values T prec-or-nil)."
  (asql.exec::%pg-timetz-type-precision ty))

(defun pg-timestamptz-type-precision (ty)
  "If TY denotes TIMESTAMPTZ[(p)] / TIMESTAMP[(p)] WITH TIME ZONE, return (values T prec-or-nil)."
  (or (pg-parse-temporal-type-precision ty '("TIMESTAMPTZ") nil nil)
      (pg-parse-temporal-type-precision ty '("TIMESTAMP") "WITH TIME ZONE" t)))

(defun pg-text-cast-type-p (ty)
  "True when TY denotes TEXT / VARCHAR / CHAR / BPCHAR (with optional length)."
  (when (stringp ty)
    (let* ((s (string-trim-ws ty))
           (paren (position #\( s))
           (base (pg-collapse-ascii-ws (string-upcase (if paren (subseq s 0 paren) s)))))
      (and (member base '("TEXT" "VARCHAR" "CHAR" "CHARACTER"
                          "CHARACTER VARYING" "BPCHAR")
                   :test #'string=)
           t))))

(defun pg-int-or-numeric-type-name-p (ty)
  "True when type name TY denotes PG integer or numeric/decimal (not float4/float8)."
  (when (stringp ty)
    (let* ((s (string-trim-ws ty))
           (paren (position #\( s))
           (base (string-upcase (string-trim-ws (if paren (subseq s 0 paren) s)))))
      (and (member base '("SMALLINT" "INT2" "INT" "INT4" "INTEGER"
                          "BIGINT" "INT8" "SMALLSERIAL" "SERIAL" "BIGSERIAL"
                          "NUMERIC" "DECIMAL")
                   :test #'string=)
           t))))

(defun pg-find-db-table (db name &optional schema)
  "Look up table NAME in DB honoring SCHEMA (TEMP tables when unqualified, 'temp', or 'pg_temp')."
  (when db
    (let* ((s (and schema (string-downcase schema)))
           (allow-temp (or (null s) (string= s "") (string= s "temp") (string= s "pg_temp")))
           (allow-main (or (null s) (string= s "") (string= s "main") (string= s "public")))
           (tt (and allow-temp (asql.exec::asql-db-temp-tables db)))
           (tbl (and tt (gethash name tt))))
      (or tbl
          (and allow-main (asql.exec::find-table db name))
          (and s (not allow-temp) (not allow-main)
               (asql.exec::find-table db (concatenate 'string s "." name)))))))

(defun pg-colinfo-oid-hint (type-str)
  "Return explicit OID hint for table column declared type TYPE-STR, or NIL."
  (cond ((pg-bool-type-name-p type-str) +oid-bool+)
        ((pg-jsonb-type-name-p type-str) +oid-jsonb+)
        ((pg-float4-type-name-p type-str) +oid-float4+)
        ((pg-time-type-precision type-str) +oid-time+)
        ((pg-timetz-type-precision type-str) +oid-timetz+)
        ((pg-timestamptz-type-precision type-str) +oid-timestamptz+)
        (t nil)))

(defparameter *pg-bool-catalog-cols*
  '("rolsuper" "rolinherit" "rolcreaterole" "rolcreatedb" "rolcanlogin"
    "rolreplication" "rolbypassrls" "indisunique" "indisprimary" "indisvalid"
    "indisclustered" "indisreplident" "indnullsnotdistinct"
    "attnotnull" "attisdropped" "atthasdef" "relhasindex" "relhasrules"
    "relhastriggers" "relrowsecurity" "relforcerowsecurity" "relispartition"))

(defun pg-collect-from-tables (from-node acc)
  "Collect (alias-or-name table-name schema) entries from FROM AST nodes."
  (cond
    ((null from-node) acc)
    ((consp from-node)
     (dolist (item from-node acc)
       (setq acc (pg-collect-from-tables item acc))))
    ((asql.sql:table-ref-p from-node)
     (let* ((tname (string-downcase (asql.sql:table-ref-name from-node)))
            (schema (and (asql.sql::table-ref-schema from-node)
                         (string-downcase (asql.sql::table-ref-schema from-node))))
            (alias (and (asql.sql:table-ref-alias from-node)
                        (string-downcase (asql.sql:table-ref-alias from-node)))))
       (cons (list (or alias tname) tname schema) acc)))
    ((asql.sql:join-ref-p from-node)
     (pg-collect-from-tables
      (asql.sql:join-ref-right from-node)
      (pg-collect-from-tables (asql.sql:join-ref-left from-node) acc)))
    (t acc)))

(defun pg-bool-table-col-p (col-expr from-tables db)
  "True when COL-EXPR refers to a BOOLEAN/BOOL column in DB."
  (when (and db from-tables (asql.sql:col-expr-p col-expr))
    (let* ((cname (string-downcase (asql.sql:col-expr-name col-expr)))
           (qualifier (and (asql.sql:col-expr-table col-expr)
                           (string-downcase (asql.sql:col-expr-table col-expr)))))
      (dolist (entry from-tables nil)
        (when (or (null qualifier) (string= qualifier (first entry)))
          (let ((tbl (pg-find-db-table db (second entry) (third entry))))
            (when tbl
              (let ((cols (asql.exec::asql-table-columns tbl)))
                (dotimes (i (length cols))
                  (let ((ci (aref cols i)))
                    (when (and (string-equal (asql.exec::colinfo-name ci) cname)
                               (pg-bool-type-name-p (asql.exec::colinfo-type ci)))
                      (return-from pg-bool-table-col-p t))))))))))))

(defun pg-bool-expr-p (e)
  "True when SQL AST expression E is provably boolean-valued."
  (or (asql.sql:like-expr-p e)
      (asql.sql:is-null-expr-p e)
      (asql.sql:is-distinct-expr-p e)
      (asql.sql:between-expr-p e)
      (asql.sql:in-expr-p e)
      (asql.sql:exists-expr-p e)
      (asql.sql:quantified-expr-p e)
      (and (asql.sql:lit-expr-p e)
           (asql.sql:lit-expr-bool-p e))
      (and (asql.sql:col-expr-p e)
           (member (string-downcase (asql.sql:col-expr-name e))
                   *pg-bool-catalog-cols* :test #'string=))
      (and (asql.sql:binary-expr-p e)
           (member (asql.sql:binary-expr-op e)
                   '(:eq :ne :lt :le :gt :ge :and :or
                     :jsonpath-match :jsonpath-exists)))
      (and (asql.sql:unary-expr-p e)
           (eq (asql.sql:unary-expr-op e) :not))
      (and (asql.sql:cast-expr-p e)
           (pg-bool-type-name-p (asql.sql:cast-expr-type e)))
      (and (asql.sql:func-expr-p e)
           (member (string-downcase (asql.sql:func-expr-name e))
                   '("bool_and" "every" "bool_or"
                     "jsonb_exists" "jsonb_exists_any" "jsonb_exists_all")
                   :test #'string=))))

(defun pg-extract-select-items-sql (sql)
  "Extract raw comma-separated top-level SELECT-list item strings from SQL.
Returns NIL when SQL does not start with a single SELECT statement."
  (let* ((n (length sql))
         (i (pg-skip-ws-and-comments sql 0 n)))
    (multiple-value-bind (kw j) (pg-read-word sql i)
      (unless (equal kw "select")
        (return-from pg-extract-select-items-sql nil))
      (setq i (pg-skip-ws-and-comments sql j n))
      ;; Skip DISTINCT [ON (...)] / ALL
      (multiple-value-bind (opt k) (pg-read-word sql i)
        (cond ((equal opt "all")
               (setq i (pg-skip-ws-and-comments sql k n)))
              ((equal opt "distinct")
               (setq i (pg-skip-ws-and-comments sql k n))
               (multiple-value-bind (onw m) (pg-read-word sql i)
                 (when (equal onw "on")
                   (setq i (pg-skip-ws-and-comments sql m n))
                   (when (and (< i n) (char= (char sql i) #\())
                     (let ((depth 1))
                       (incf i)
                       (loop while (and (< i n) (> depth 0)) do
                         (let ((ch (char sql i)))
                           (cond ((char= ch #\') (setq i (pg-skip-quoted sql i n #\')))
                                 ((char= ch #\") (setq i (pg-skip-quoted sql i n #\")))
                                 ((char= ch #\() (incf depth) (incf i))
                                 ((char= ch #\)) (decf depth) (incf i))
                                 (t (incf i))))))
                     (setq i (pg-skip-ws-and-comments sql i n))))))))
      (let ((items nil)
            (start i)
            (depth 0)
            (stop-kws '("from" "where" "group" "having" "order" "limit"
                        "offset" "union" "intersect" "except" "window" "fetch")))
        (loop while (< i n) do
          (let ((ch (char sql i)))
            (cond ((char= ch #\') (setq i (pg-skip-quoted sql i n #\')))
                  ((char= ch #\") (setq i (pg-skip-quoted sql i n #\")))
                  ((and (char= ch #\-) (< (1+ i) n) (char= (char sql (1+ i)) #\-))
                   (setq i (pg-skip-line-comment sql i n)))
                  ((and (char= ch #\/) (< (1+ i) n) (char= (char sql (1+ i)) #\*))
                   (setq i (pg-skip-block-comment sql i n)))
                  ((char= ch #\() (incf depth) (incf i))
                  ((char= ch #\))
                   (when (> depth 0) (decf depth))
                   (incf i))
                  ((and (= depth 0) (char= ch #\,))
                   (push (subseq sql start i) items)
                   (incf i)
                   (setq start i))
                  ((and (= depth 0) (char= ch #\;))
                   (return))
                  ((and (= depth 0) (alpha-char-p ch)
                        (or (= i start)
                            (let ((prev (char sql (1- i))))
                              (not (pg-ident-char-p prev)))))
                   (let ((m i))
                     (loop while (and (< m n) (pg-ident-char-p (char sql m))) do (incf m))
                     (let ((w (string-downcase (subseq sql i m))))
                       (if (member w stop-kws :test #'string=)
                           (return)
                           (setq i m)))))
                  (t (incf i)))))
        (when (> i start)
          (push (subseq sql start i) items))
        (nreverse items)))))

(defun pg-bool-literal-item-p (item)
  "True when raw SELECT item text ITEM is a bare TRUE or FALSE literal
(optionally parenthesized and/or followed by an alias or AS alias)."
  (let* ((s (string-trim-ws item))
         (n (length s))
         (i (pg-skip-ws-and-comments s 0 n))
         (end n))
    (when (and (< i end) (char= (char s i) #\())
      (let ((depth 0)
            (j i)
            (close-pos nil))
        (loop while (< j end) do
          (let ((ch (char s j)))
            (cond ((char= ch #\') (setq j (pg-skip-quoted s j end #\')))
                  ((char= ch #\") (setq j (pg-skip-quoted s j end #\")))
                  ((char= ch #\() (incf depth) (incf j))
                  ((char= ch #\))
                   (decf depth)
                   (when (= depth 0)
                     (setq close-pos j)
                     (return))
                   (incf j))
                  (t (incf j)))))
        (when close-pos
          (let ((inner (subseq s (1+ i) close-pos))
                (rest (subseq s (1+ close-pos) end)))
            (return-from pg-bool-literal-item-p
              (and (pg-bool-literal-item-p inner)
                   (let ((r (string-trim-ws rest)))
                     (or (= (length r) 0)
                         (let ((p (pg-skip-ws-and-comments r 0 (length r))))
                           (and (< p (length r))
                                (or (alpha-char-p (char r p))
                                    (char= (char r p) #\_)
                                    (char= (char r p) #\"))))))))))))
    (when (or (>= i end) (not (alpha-char-p (char s i))))
      (return-from pg-bool-literal-item-p nil))
    (let ((j i))
      (loop while (and (< j end) (pg-ident-char-p (char s j))) do (incf j))
      (let ((word (string-downcase (subseq s i j))))
        (unless (or (string= word "true") (string= word "false"))
          (return-from pg-bool-literal-item-p nil))
        (let ((k (pg-skip-ws-and-comments s j end)))
          (cond
            ((>= k end) t)
            ((char= (char s k) #\")
             (let ((after (pg-skip-quoted s k end #\")))
               (= (pg-skip-ws-and-comments s after end) end)))
            ((alpha-char-p (char s k))
             (multiple-value-bind (kw m) (pg-read-word s k)
               (cond
                 ((equal kw "as") t)
                 (t
                  (let ((m2 k))
                    (loop while (and (< m2 end) (pg-ident-char-p (char s m2))) do (incf m2))
                    (and (= (pg-skip-ws-and-comments s m2 end) end)
                         (not (member (string-downcase (subseq s k m2))
                                      '("and" "or" "is" "in" "not" "like" "ilike"
                                        "between" "collate" "escape")
                                      :test #'string=))))))))
            (t nil)))))))

(defun pg-values-col-names (ncols)
  (let ((out nil))
    (dotimes (i ncols (nreverse out))
      (push (format nil "column~D" (1+ i)) out))))

(defun pg-cte-col-oids (ctes db &optional base-env)
  "Build an alist ((cte-name . ((col-name . oid) ...)) ...) for CTES.
Always registers every CTE name in the returned alist so shadowed base tables
never leak column OID hints."
  (let ((env base-env))
    (dolist (cte ctes env)
      (let* ((name (string-downcase (asql.sql:cte-def-name cte)))
             (query (asql.sql:cte-def-query cte))
             (oids (pg-query-col-oids query db env))
             (explicit-cols (asql.sql:cte-def-columns cte))
             (col-names (cond (explicit-cols
                               (mapcar #'string-downcase explicit-cols))
                              ((asql.sql:stmt-select-p query)
                               (mapcar #'pg-select-item-output-name
                                       (asql.sql:stmt-select-columns query)))
                              ((and (asql.sql:stmt-setop-p query)
                                    (asql.sql:stmt-select-p (asql.sql:stmt-setop-left query)))
                               (mapcar #'pg-select-item-output-name
                                       (asql.sql:stmt-select-columns
                                        (asql.sql:stmt-setop-left query))))
                              ((and (asql.sql:stmt-values-p query)
                                    (asql.sql:stmt-values-rows query))
                               (pg-values-col-names
                                (length (first (asql.sql:stmt-values-rows query)))))
                              (t nil)))
             (pairs nil))
        (when (and oids col-names (= (length oids) (length col-names)))
          (mapc (lambda (cn oid)
                  (when cn
                    (push (cons cn oid) pairs)))
                col-names oids)
          (setq pairs (nreverse pairs)))
        (setq env (cons (cons name pairs) env))))))

(defun pg-tvf-col-named-oids (tvf db)
  "Return (col-name . oid-or-nil) pairs for TVF-REF, or :BAIL when unknown."
  (let* ((fname (string-downcase (asql.sql:tvf-ref-name tvf)))
         (col-aliases (asql.sql:tvf-ref-col-aliases tvf))
         (col-types (asql.sql:tvf-ref-col-types tvf))
         (ord (asql.sql:tvf-ref-ordinality tvf)))
    (flet ((maybe-add-ord (pairs)
             (if ord (append pairs (list (cons "ordinality" nil))) pairs)))
      (cond
        ((and col-aliases col-types (= (length col-aliases) (length col-types)))
         (maybe-add-ord
          (mapcar (lambda (cn ty)
                    (cons (string-downcase cn) (pg-colinfo-oid-hint ty)))
                  col-aliases col-types)))
        ((and db
              (member fname '("json_populate_record" "json_populate_recordset"
                              "jsonb_populate_record" "jsonb_populate_recordset")
                      :test #'string=)
              (asql.sql:tvf-ref-args tvf))
         (let ((base-arg (first (asql.sql:tvf-ref-args tvf))))
           (if (asql.sql:cast-expr-p base-arg)
               (let* ((raw-ty (string-trim-ws (asql.sql:cast-expr-type base-arg)))
                      (dot (position #\. raw-ty :from-end t))
                      (schema (and dot (string-downcase
                                        (string-trim '(#\Space #\Tab #\Newline #\Return #\")
                                                     (subseq raw-ty 0 dot)))))
                      (tname (string-downcase
                              (string-trim '(#\Space #\Tab #\Newline #\Return #\")
                                           (if dot (subseq raw-ty (1+ dot)) raw-ty))))
                      (tbl (pg-find-db-table db tname schema)))
                 (cond
                   (tbl
                    (let* ((cols (asql.exec::asql-table-columns tbl))
                           (n (length cols))
                           (out nil))
                      (dotimes (i n (maybe-add-ord (nreverse out)))
                        (let ((ci (aref cols i)))
                          (push (cons (string-downcase (asql.exec::colinfo-name ci))
                                      (pg-colinfo-oid-hint (asql.exec::colinfo-type ci)))
                                out)))))
                   ((fboundp 'asql.exec::resolve-composite-type-fields)
                    (let ((resolved (funcall 'asql.exec::resolve-composite-type-fields
                                             db
                                             (if schema
                                                 (concatenate 'string schema "." tname)
                                                 tname))))
                      (if (and (consp resolved) (eq (car resolved) :composite))
                          (maybe-add-ord
                           (mapcar (lambda (field)
                                     (cons (string-downcase (car field))
                                           (pg-colinfo-oid-hint (cdr field))))
                                   (second resolved)))
                          :bail)))
                   (t :bail)))
               :bail)))
        (t :bail)))))

(defun pg-source-col-named-oids (entry db cte-oid-env)
  "Return list of (col-name . oid-or-nil) pairs for FROM source ENTRY, or :BAIL."
  (let ((src (second entry))
        (schema (third entry)))
    (cond
      ((stringp src)
       (let ((cte-entry (and (or (null schema) (string= schema ""))
                             (assoc src cte-oid-env :test #'string=))))
         (if cte-entry
             (or (cdr cte-entry) :bail)
             (let ((tbl (pg-find-db-table db src schema)))
               (if tbl
                   (let* ((cols (asql.exec::asql-table-columns tbl))
                          (n (length cols))
                          (out nil))
                     (dotimes (i n (nreverse out))
                       (let ((ci (aref cols i)))
                         (push (cons (string-downcase (asql.exec::colinfo-name ci))
                                     (pg-colinfo-oid-hint (asql.exec::colinfo-type ci)))
                               out))))
                   :bail)))))
      ((asql.sql:tvf-ref-p src)
       (pg-tvf-col-named-oids src db))
      ((asql.sql:subquery-ref-p src)
       (let* ((sq (asql.sql:subquery-ref-query src))
              (oids (pg-query-col-oids sq db cte-oid-env))
              (sub-cte-env (if (asql.sql:stmt-with-p sq)
                               (pg-cte-col-oids (asql.sql:stmt-with-ctes sq) db cte-oid-env)
                               cte-oid-env))
              (inner (if (asql.sql:stmt-with-p sq) (asql.sql:stmt-with-query sq) sq))
              (sel (cond ((asql.sql:stmt-select-p inner) inner)
                         ((and (asql.sql:stmt-setop-p inner)
                               (asql.sql:stmt-select-p (asql.sql:stmt-setop-left inner)))
                          (asql.sql:stmt-setop-left inner))
                         (t nil))))
         (cond
           ((and sel oids)
            (let ((sub-sources (nreverse (pg-collect-from-sources (asql.sql:stmt-select-from sel) nil)))
                  (out nil)
                  (idx 0))
              (dolist (it (asql.sql:stmt-select-columns sel) (nreverse out))
                (let ((ie (asql.sql:select-item-expr it)))
                  (if (asql.sql:star-expr-p ie)
                      (let ((named (pg-expand-star-named-oids ie sub-sources db sub-cte-env)))
                        (when (eq named :bail)
                          (return-from pg-source-col-named-oids :bail))
                        (dolist (p named)
                          (push p out)
                          (incf idx)))
                      (progn
                        (push (cons (pg-select-item-output-name it) (nth idx oids)) out)
                        (incf idx)))))))
           ((and (asql.sql:stmt-values-p inner) oids)
            (mapcar #'cons (pg-values-col-names (length oids)) oids))
           (t :bail))))
      (t :bail))))

(defun pg-expand-star-named-oids (star-expr from-sources db cte-oid-env)
  "Expand STAR-EXPR into a list of (col-name . oid-or-nil) pairs, or :BAIL."
  (let ((tbl-qual (and (asql.sql:star-expr-table star-expr)
                       (string-downcase (asql.sql:star-expr-table star-expr))))
        (out nil)
        (matched nil))
    (dolist (entry from-sources)
      (when (or (null tbl-qual)
                (and (first entry) (string= tbl-qual (first entry))))
        (setq matched t)
        (let ((named (pg-source-col-named-oids entry db cte-oid-env)))
          (when (eq named :bail)
            (return-from pg-expand-star-named-oids :bail))
          (dolist (p named) (push p out)))))
    (if matched (nreverse out) :bail)))

(defun pg-lookup-col-oid (col-expr from-sources db cte-oid-env)
  "Return explicit OID hint (+oid-bool+, +oid-jsonb+, +oid-float4+, etc.) for COL-EXPR, or NIL."
  (when (and from-sources (asql.sql:col-expr-p col-expr))
    (let* ((cname (string-downcase (asql.sql:col-expr-name col-expr)))
           (qualifier (and (asql.sql:col-expr-table col-expr)
                           (string-downcase (asql.sql:col-expr-table col-expr)))))
      (dolist (entry from-sources nil)
        (when (or (null qualifier)
                  (and (first entry) (string= qualifier (first entry))))
          (let ((src (second entry))
                (schema (third entry)))
            (cond
              ((stringp src)
               (let ((cte-entry (and (or (null schema) (string= schema ""))
                                     (assoc src cte-oid-env :test #'string=))))
                 (if cte-entry
                     (let ((hit (assoc cname (cdr cte-entry) :test #'string=)))
                       (when hit (return-from pg-lookup-col-oid (cdr hit))))
                     (let ((tbl (pg-find-db-table db src schema)))
                       (when tbl
                         (let ((cols (asql.exec::asql-table-columns tbl)))
                           (dotimes (i (length cols))
                             (let ((ci (aref cols i)))
                               (when (string-equal (asql.exec::colinfo-name ci) cname)
                                 (let ((oid (pg-colinfo-oid-hint (asql.exec::colinfo-type ci))))
                                   (when oid (return-from pg-lookup-col-oid oid))
                                   (return)))))))))))
              ((asql.sql:tvf-ref-p src)
               (let ((named (pg-tvf-col-named-oids src db)))
                 (unless (eq named :bail)
                   (let ((hit (assoc cname named :test #'string=)))
                     (when (and hit (cdr hit))
                       (return-from pg-lookup-col-oid (cdr hit)))))))
              ((asql.sql:subquery-ref-p src)
               (let* ((sq (asql.sql:subquery-ref-query src))
                      (oids (pg-query-col-oids sq db cte-oid-env))
                      (sub-cte-env (if (asql.sql:stmt-with-p sq)
                                       (pg-cte-col-oids (asql.sql:stmt-with-ctes sq) db cte-oid-env)
                                       cte-oid-env))
                      (inner (if (asql.sql:stmt-with-p sq) (asql.sql:stmt-with-query sq) sq))
                      (sel (cond ((asql.sql:stmt-select-p inner) inner)
                                 ((and (asql.sql:stmt-setop-p inner)
                                       (asql.sql:stmt-select-p (asql.sql:stmt-setop-left inner)))
                                  (asql.sql:stmt-setop-left inner))
                                 (t nil))))
                 (cond
                   ((and sel oids)
                    (let ((sub-sources (nreverse (pg-collect-from-sources
                                                  (asql.sql:stmt-select-from sel) nil)))
                          (idx 0))
                      (dolist (it (asql.sql:stmt-select-columns sel))
                        (let ((ie (asql.sql:select-item-expr it)))
                          (if (asql.sql:star-expr-p ie)
                              (let ((named (pg-expand-star-named-oids ie sub-sources db sub-cte-env)))
                                (when (eq named :bail)
                                  (return))
                                (dolist (p named)
                                  (when (and (equal (car p) cname) (cdr p))
                                    (return-from pg-lookup-col-oid (cdr p)))
                                  (incf idx)))
                              (progn
                                (when (and (equal (pg-select-item-output-name it) cname)
                                           (nth idx oids))
                                  (return-from pg-lookup-col-oid (nth idx oids)))
                                (incf idx)))))))
                   ((and (asql.sql:stmt-values-p inner) oids)
                    (let ((idx 0))
                      (dolist (cn (pg-values-col-names (length oids)))
                        (when (and (string= cn cname) (nth idx oids))
                          (return-from pg-lookup-col-oid (nth idx oids)))
                        (incf idx))))))))))))))

(defun pg-expr-oid-hint (e from-sources db cte-oid-env &optional raw param-oids)
  "Infer explicit PostgreSQL OID hint for expression E in PG mode, or NIL."
  (cond
    ((asql.sql:param-expr-p e)
     (let* ((pidx (asql.sql:param-expr-index e))
            (oid (and (integerp pidx) (> pidx 0) param-oids
                      (nth (1- pidx) param-oids))))
       (when (and (integerp oid) (> oid 0)) oid)))
    ((pg-bool-expr-p e) +oid-bool+)
    ((and (asql.sql:lit-expr-p e) raw (pg-bool-literal-item-p raw)) +oid-bool+)
    ((asql.sql:col-expr-p e)
     (pg-lookup-col-oid e from-sources db cte-oid-env))
    ((asql.sql:cast-expr-p e)
     (let ((ty (asql.sql:cast-expr-type e)))
       (cond ((pg-bool-type-name-p ty) +oid-bool+)
             ((pg-jsonb-type-name-p ty) +oid-jsonb+)
             ((pg-float4-type-name-p ty) +oid-float4+)
             ((pg-time-type-precision ty) +oid-time+)
             ((pg-timetz-type-precision ty) +oid-timetz+)
             ((pg-timestamptz-type-precision ty) +oid-timestamptz+)
             (t nil))))
    ((and (asql.sql:unary-expr-p e)
          (member (asql.sql:unary-expr-op e) '(:neg :pos :plus)))
     (pg-expr-oid-hint (asql.sql:unary-expr-arg e) from-sources db cte-oid-env nil param-oids))
    ((asql.sql:func-expr-p e)
     (let ((fn (string-downcase (asql.sql:func-expr-name e)))
           (args (asql.sql:func-expr-args e)))
       (cond ((member fn '("jsonb" "to_jsonb" "jsonb_build_array" "jsonb_build_object"
                           "jsonb_object" "jsonb_set" "jsonb_set_lax" "jsonb_insert"
                           "jsonb_delete" "jsonb_delete_path" "jsonb_strip_nulls" "jsonb_concat")
                      :test #'string=)
              +oid-jsonb+)
             ((member fn '("now" "current_timestamp" "transaction_timestamp"
                           "statement_timestamp" "clock_timestamp")
                      :test #'string=)
              +oid-timestamptz+)
             ((member fn '("first_value" "last_value" "nth_value" "lag" "lead"
                           "nullif" "min" "max")
                      :test #'string=)
              (when args
                (pg-expr-oid-hint (first args) from-sources db cte-oid-env nil param-oids)))
             ((member fn '("coalesce" "ifnull") :test #'string=)
              (dolist (a args nil)
                (let ((h (pg-expr-oid-hint a from-sources db cte-oid-env nil param-oids)))
                  (when h (return h)))))
             (t nil))))
    ((asql.sql:case-expr-p e)
     (dolist (w (asql.sql:case-expr-whens e)
                (when (asql.sql:case-expr-else e)
                  (pg-expr-oid-hint (asql.sql:case-expr-else e) from-sources db cte-oid-env nil param-oids)))
       (let ((h (pg-expr-oid-hint (cdr w) from-sources db cte-oid-env nil param-oids)))
         (when h (return h)))))
    ((asql.sql:subquery-expr-p e)
     (let ((oids (pg-query-col-oids (asql.sql:subquery-expr-query e) db cte-oid-env)))
       (when (and oids (null (cdr oids)))
         (first oids))))
    ((asql.sql:lit-expr-p e)
     (pg-infer-value-oid (asql.sql:lit-expr-value e)))
    (t nil)))

(defun pg-source-col-oids (entry db cte-oid-env)
  "Return list of OIDs (or NILs) for every column of FROM source ENTRY, or :BAIL."
  (let ((src (second entry))
        (schema (third entry)))
    (cond
      ((stringp src)
       (let ((cte-entry (and (or (null schema) (string= schema ""))
                             (assoc src cte-oid-env :test #'string=))))
         (if cte-entry
             (if (cdr cte-entry)
                 (mapcar #'cdr (cdr cte-entry))
                 :bail)
             (let ((tbl (pg-find-db-table db src schema)))
               (if tbl
                   (let* ((cols (asql.exec::asql-table-columns tbl))
                          (n (length cols))
                          (out nil))
                     (dotimes (i n (nreverse out))
                       (push (pg-colinfo-oid-hint (asql.exec::colinfo-type (aref cols i))) out)))
                   :bail)))))
      ((asql.sql:tvf-ref-p src)
       (let ((named (pg-tvf-col-named-oids src db)))
         (if (eq named :bail) :bail (mapcar #'cdr named))))
      ((asql.sql:subquery-ref-p src)
       (or (pg-query-col-oids (asql.sql:subquery-ref-query src) db cte-oid-env)
           :bail))
      (t :bail))))

(defun pg-expand-star-oids (star-expr from-sources db cte-oid-env)
  "Expand STAR-EXPR into a list of column OIDs, or :BAIL."
  (let ((tbl-qual (and (asql.sql:star-expr-table star-expr)
                       (string-downcase (asql.sql:star-expr-table star-expr))))
        (out nil)
        (matched nil))
    (dolist (entry from-sources)
      (when (or (null tbl-qual)
                (and (first entry) (string= tbl-qual (first entry))))
        (setq matched t)
        (let ((soids (pg-source-col-oids entry db cte-oid-env)))
          (when (eq soids :bail)
            (return-from pg-expand-star-oids :bail))
          (dolist (o soids) (push o out)))))
    (if matched (nreverse out) :bail)))

(defun pg-query-col-oids (stmt db &optional cte-oid-env raw-items param-oids)
  "Return list of per-column PostgreSQL OID hints (or NILs) for STMT, or NIL."
  (cond
    ((asql.sql:stmt-with-p stmt)
     (let ((env (pg-cte-col-oids (asql.sql:stmt-with-ctes stmt) db cte-oid-env)))
       (pg-query-col-oids (asql.sql:stmt-with-query stmt) db env raw-items param-oids)))
    ((asql.sql:stmt-values-p stmt)
     (let ((rows (asql.sql:stmt-values-rows stmt)))
       (when rows
         (let* ((ncols (length (first rows)))
                (oids (make-array ncols :initial-element :unset)))
           (dolist (r rows)
             (when (= (length r) ncols)
               (let ((i 0))
                 (dolist (e r)
                   (unless (and (asql.sql:lit-expr-p e)
                                (or (eq (asql.sql:lit-expr-value e) :null)
                                    (eq (asql.sql:lit-expr-value e) :sql-null)
                                    (null (asql.sql:lit-expr-value e))))
                     (let ((h (pg-expr-oid-hint e nil db cte-oid-env nil param-oids))
                           (cur (aref oids i)))
                       (cond
                         ((eq cur :unset) (setf (aref oids i) h))
                         ((eql cur h) nil)
                         (t (setf (aref oids i) nil)))))
                   (incf i)))))
           (let ((out nil))
             (dotimes (i ncols (nreverse out))
               (let ((v (aref oids i)))
                 (push (if (eq v :unset) nil v) out))))))))
    ((asql.sql:stmt-select-p stmt)
     (let ((from-sources (nreverse (pg-collect-from-sources (asql.sql:stmt-select-from stmt) nil)))
           (oids nil)
           (idx 0))
       (dolist (it (asql.sql:stmt-select-columns stmt) (nreverse oids))
         (let ((e (asql.sql:select-item-expr it))
               (raw (and raw-items (nth idx raw-items))))
           (if (asql.sql:star-expr-p e)
               (let ((expanded (pg-expand-star-oids e from-sources db cte-oid-env)))
                 (when (eq expanded :bail)
                   (return-from pg-query-col-oids nil))
                 (dolist (o expanded) (push o oids)))
               (push (pg-expr-oid-hint e from-sources db cte-oid-env raw param-oids) oids)))
         (incf idx))))
    ((asql.sql:stmt-setop-p stmt)
     (pg-query-col-oids (asql.sql:stmt-setop-left stmt) db cte-oid-env nil param-oids))
    (t nil)))

(defun pg-sql-column-oids-from-stmt (stmt raw-items pg &optional param-oids db)
  (if pg
      (pg-query-col-oids stmt db nil raw-items param-oids)
      (when (asql.sql:stmt-select-p stmt)
        (let ((oids nil))
          (dolist (it (asql.sql:stmt-select-columns stmt) (nreverse oids))
            (let ((e (asql.sql:select-item-expr it)))
              (when (asql.sql:star-expr-p e)
                (return-from pg-sql-column-oids-from-stmt nil))
              (cond ((asql.sql:param-expr-p e)
                     (let* ((pidx (asql.sql:param-expr-index e))
                            (oid (and (integerp pidx) (> pidx 0) param-oids
                                      (nth (1- pidx) param-oids))))
                       (push (if (and (integerp oid) (> oid 0)) oid nil) oids)))
                    ((asql.sql:lit-expr-p e)
                     (push (pg-infer-value-oid (asql.sql:lit-expr-value e)) oids))
                    (t (push nil oids)))))))))

(defun pg-sql-column-oids (sql &optional param-oids db)
  "Best-effort column type OID hints for SQL text (single SELECT/VALUES/WITH)."
  (handler-case
      (let ((stmts (asql.sql:parse-sql-all sql)))
        (when (and stmts (null (cdr stmts)))
          (let* ((pg (postgres-dialect-p))
                 (raw-items (and pg (pg-extract-select-items-sql sql))))
            (pg-sql-column-oids-from-stmt (first stmts) raw-items pg param-oids db))))
    (error () nil)))

(defun pg-sql-column-oids-and-scales (sql &optional param-oids db)
  "Single-parse helper returning (values hint-oids col-scales) for SQL."
  (multiple-value-bind (oids scales _fmts) (pg-sql-column-metadata sql param-oids db)
    (declare (ignore _fmts))
    (values oids scales)))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL NUMERIC(p, s) scale inference (PG mode only)
;;;; ---------------------------------------------------------------------------

(defun pg-numeric-base-type-p (type-str)
  "True when TYPE-STR denotes NUMERIC or DECIMAL (with or without precision/scale)."
  (when (stringp type-str)
    (let* ((s (string-trim-ws type-str))
           (paren (position #\( s))
           (base (string-upcase (string-trim-ws (if paren (subseq s 0 paren) s)))))
      (or (string= base "NUMERIC") (string= base "DECIMAL")))))

(defun pg-parse-numeric-precision-scale (type-str)
  "Extract (values T precision scale) from NUMERIC(p, s) or NUMERIC(p) (scale 0).
Returns (values NIL NIL NIL) when no explicit typmod is present."
  (when (and (stringp type-str) (pg-numeric-base-type-p type-str))
    (let* ((lp (position #\( type-str))
           (rp (and lp (position #\) type-str :start lp))))
      (when rp
        (let ((comma (position #\, type-str :start lp :end rp)))
          (if comma
              (let ((ps (string-trim-ws (subseq type-str (1+ lp) comma)))
                    (ss (string-trim-ws (subseq type-str (1+ comma) rp))))
                (when (and (> (length ps) 0) (every #'digit-char-p ps)
                           (> (length ss) 0) (every #'digit-char-p ss))
                  (values t (parse-integer ps) (parse-integer ss))))
              (let ((ps (string-trim-ws (subseq type-str (1+ lp) rp))))
                (when (and (> (length ps) 0) (every #'digit-char-p ps))
                  (values t (parse-integer ps) 0)))))))))

(defun pg-parse-numeric-scale (type-str)
  "Extract non-negative scale S from a declared type like NUMERIC(12, 2), DECIMAL(10,4), or NUMERIC(5).
Returns NIL when no explicit scale is declared."
  (multiple-value-bind (ok _p s) (pg-parse-numeric-precision-scale type-str)
    (declare (ignore _p))
    (when (and ok (or (null s) (<= s 1000))) s)))

(defun pg-string-decimal-scale (s)
  "Return explicit fractional digit count of plain decimal string S, or NIL."
  (when (stringp s)
    (let* ((tstr (string-trim-ws s))
           (n (length tstr))
           (i 0)
           (digits 0)
           (saw-dot nil)
           (scale 0))
      (when (zerop n) (return-from pg-string-decimal-scale nil))
      (when (or (char= (char tstr i) #\+) (char= (char tstr i) #\-))
        (incf i))
      (do () ((>= i n))
        (let ((ch (char tstr i)))
          (cond ((digit-char-p ch)
                 (incf digits)
                 (when saw-dot (incf scale)))
                ((and (char= ch #\.) (not saw-dot))
                 (setq saw-dot t))
                (t (return-from pg-string-decimal-scale nil))))
        (incf i))
      (when (and (> digits 0) saw-dot (> scale 0))
        scale))))

(defun pg-combine-numeric-scales (scales)
  "Return maximum non-NIL numeric scale in SCALES, or NIL."
  (let ((best nil))
    (dolist (sc scales best)
      (when (and (integerp sc) (or (null best) (> sc best)))
        (setq best sc)))))

(defun pg-collect-from-sources (from-node acc)
  "Collect (alias-or-nil source schema-or-nil) entries from FROM AST nodes.
SOURCE is a lowercased table/CTE name string or a SUBQUERY-REF AST node."
  (cond
    ((null from-node) acc)
    ((consp from-node)
     (dolist (item from-node acc)
       (setq acc (pg-collect-from-sources item acc))))
    ((asql.sql:table-ref-p from-node)
     (let* ((tname (string-downcase (asql.sql:table-ref-name from-node)))
            (schema (and (asql.sql::table-ref-schema from-node)
                         (string-downcase (asql.sql::table-ref-schema from-node))))
            (alias (and (asql.sql:table-ref-alias from-node)
                        (string-downcase (asql.sql:table-ref-alias from-node)))))
       (cons (list (or alias tname) tname schema) acc)))
    ((asql.sql:tvf-ref-p from-node)
     (let ((alias (and (asql.sql:tvf-ref-alias from-node)
                       (string-downcase (asql.sql:tvf-ref-alias from-node)))))
       (cons (list (or alias (string-downcase (asql.sql:tvf-ref-name from-node)))
                   from-node nil)
             acc)))
    ((asql.sql:subquery-ref-p from-node)
     (let ((alias (and (asql.sql:subquery-ref-alias from-node)
                       (string-downcase (asql.sql:subquery-ref-alias from-node)))))
       (cons (list alias from-node nil) acc)))
    ((asql.sql:join-ref-p from-node)
     (pg-collect-from-sources
      (asql.sql:join-ref-right from-node)
      (pg-collect-from-sources (asql.sql:join-ref-left from-node) acc)))
    (t acc)))

(defun pg-select-item-output-name (item)
  "Best-effort lowercased output column name for SELECT-ITEM ITEM."
  (let ((alias (asql.sql:select-item-alias item))
        (e (asql.sql:select-item-expr item)))
    (cond (alias (string-downcase alias))
          ((asql.sql:col-expr-p e) (string-downcase (asql.sql:col-expr-name e)))
          ((asql.sql:func-expr-p e) (string-downcase (asql.sql:func-expr-name e)))
          (t nil))))

(defun pg-query-col-int-or-numeric-p (stmt db &optional cte-env)
  "Return list of T/NIL per output column indicating integer/numeric (non-float) type."
  (cond
    ((asql.sql:stmt-with-p stmt)
     (let ((env (pg-cte-col-scales (asql.sql:stmt-with-ctes stmt) db cte-env)))
       (pg-query-col-int-or-numeric-p (asql.sql:stmt-with-query stmt) db env)))
    ((asql.sql:stmt-select-p stmt)
     (let ((items (asql.sql:stmt-select-columns stmt)))
       (unless (some (lambda (it) (asql.sql:star-expr-p (asql.sql:select-item-expr it))) items)
         (let ((sources (pg-collect-from-sources (asql.sql:stmt-select-from stmt) nil)))
           (mapcar (lambda (it)
                     (pg-expr-int-or-numeric-p (asql.sql:select-item-expr it)
                                               sources db cte-env))
                   items)))))
    ((asql.sql:stmt-values-p stmt)
     (let ((rows (asql.sql:stmt-values-rows stmt)))
       (when rows
         (let* ((ncols (length (first rows)))
                (out nil))
           (dotimes (idx ncols (nreverse out))
             (push (every (lambda (r)
                            (and (= (length r) ncols)
                                 (let ((cell (nth idx r)))
                                   (or (and (asql.sql:lit-expr-p cell)
                                            (or (eq (asql.sql:lit-expr-value cell) :null)
                                                (eq (asql.sql:lit-expr-value cell) :sql-null)
                                                (null (asql.sql:lit-expr-value cell))))
                                       (pg-expr-int-or-numeric-p cell nil db cte-env)))))
                          rows)
                   out))))))
    ((asql.sql:stmt-setop-p stmt)
     (let ((ls (pg-query-col-int-or-numeric-p (asql.sql:stmt-setop-left stmt) db cte-env))
           (rs (pg-query-col-int-or-numeric-p (asql.sql:stmt-setop-right stmt) db cte-env)))
       (when (and ls rs (= (length ls) (length rs)))
         (mapcar (lambda (a b) (and a b t)) ls rs))))
    (t nil)))

(defun pg-query-output-col-names (stmt)
  "Best-effort list of lowercased output column names for STMT, or NIL."
  (let ((cur stmt))
    (loop
      (cond ((asql.sql:stmt-with-p cur)
             (setq cur (asql.sql:stmt-with-query cur)))
            ((asql.sql:stmt-setop-p cur)
             (setq cur (asql.sql:stmt-setop-left cur)))
            ((asql.sql:stmt-select-p cur)
             (return (mapcar #'pg-select-item-output-name
                             (asql.sql:stmt-select-columns cur))))
            ((and (asql.sql:stmt-values-p cur)
                  (asql.sql:stmt-values-rows cur))
             (return (pg-values-col-names
                      (length (first (asql.sql:stmt-values-rows cur))))))
            (t (return nil))))))

(defun pg-cte-col-scales (ctes db &optional base-env)
  "Build an alist ((cte-name . ((col-name . scale-or-marker) ...)) ...) for CTES.
Always registers every CTE name in the returned alist so shadowed base tables
never leak numeric scales or integer/numeric types."
  (let ((env base-env))
    (dolist (cte ctes env)
      (let* ((name (string-downcase (asql.sql:cte-def-name cte)))
             (query (asql.sql:cte-def-query cte))
             (scales (pg-query-col-scales query db env))
             (int-nums (pg-query-col-int-or-numeric-p query db env))
             (explicit-cols (asql.sql:cte-def-columns cte))
             (col-names (if explicit-cols
                            (mapcar #'string-downcase explicit-cols)
                            (pg-query-output-col-names query)))
             (pairs nil))
        (when col-names
          (let ((ncols (length col-names))
                (has-scales (and scales (= (length scales) (length col-names))))
                (has-ints (and int-nums (= (length int-nums) (length col-names)))))
            (when (or has-scales has-ints)
              (dotimes (idx ncols)
                (let ((cn (nth idx col-names))
                      (sc (and has-scales (nth idx scales)))
                      (in-p (and has-ints (nth idx int-nums))))
                  (when cn
                    (cond (sc (push (cons cn sc) pairs))
                          (in-p (push (cons cn :int-or-numeric) pairs))))))
              (setq pairs (nreverse pairs)))))
        (setq env (cons (cons name pairs) env))))))

(defun pg-lookup-col-scale (col-expr from-sources db cte-env)
  "Return declared NUMERIC(p, s) scale for COL-EXPR, or NIL."
  (when (and from-sources (asql.sql:col-expr-p col-expr))
    (let* ((cname (string-downcase (asql.sql:col-expr-name col-expr)))
           (qualifier (and (asql.sql:col-expr-table col-expr)
                           (string-downcase (asql.sql:col-expr-table col-expr)))))
      (dolist (entry from-sources nil)
        (when (or (null qualifier)
                  (and (first entry) (string= qualifier (first entry))))
          (let ((src (second entry))
                (schema (third entry)))
            (cond
              ((stringp src)
               (let ((cte-entry (and (or (null schema) (string= schema ""))
                                     (assoc src cte-env :test #'string=))))
                 (if cte-entry
                     (let ((hit (assoc cname (cdr cte-entry) :test #'string=)))
                       (when (and hit (not (eq (cdr hit) :int-or-numeric)))
                         (return-from pg-lookup-col-scale (cdr hit))))
                     (let ((tbl (pg-find-db-table db src schema)))
                       (when tbl
                         (let ((cols (asql.exec::asql-table-columns tbl)))
                           (dotimes (i (length cols))
                             (let ((ci (aref cols i)))
                               (when (string-equal (asql.exec::colinfo-name ci) cname)
                                 (let ((sc (pg-parse-numeric-scale
                                            (asql.exec::colinfo-type ci))))
                                   (when sc (return-from pg-lookup-col-scale sc))
                                   (return)))))))))))
              ((asql.sql:subquery-ref-p src)
               (let* ((sq (asql.sql:subquery-ref-query src))
                      (scales (pg-query-col-scales sq db cte-env))
                      (inner (if (asql.sql:stmt-with-p sq) (asql.sql:stmt-with-query sq) sq))
                      (sel (cond ((asql.sql:stmt-select-p inner) inner)
                                 ((and (asql.sql:stmt-setop-p inner)
                                       (asql.sql:stmt-select-p (asql.sql:stmt-setop-left inner)))
                                  (asql.sql:stmt-setop-left inner))
                                 (t nil))))
                 (when (and sel scales)
                   (let ((idx 0))
                     (dolist (it (asql.sql:stmt-select-columns sel))
                       (when (and (equal (pg-select-item-output-name it) cname)
                                  (nth idx scales))
                         (return-from pg-lookup-col-scale (nth idx scales)))
                       (incf idx)))))))))))))

(defun pg-lit-decimal-scale (e)
  "Decimal scale for a float literal AST node (e.g. 2.0 -> 1), or NIL."
  (when (and (asql.sql:lit-expr-p e) (floatp (asql.sql:lit-expr-value e)))
    (multiple-value-bind (m s) (asql.exec::pg-float-decimal-parts (asql.sql:lit-expr-value e))
      (when (and m (> s 0)) s))))

(defun pg-col-int-or-numeric-p (col-expr from-sources db cte-env)
  "True when COL-EXPR refers to a declared integer/numeric (non-float) column."
  (when (and from-sources (asql.sql:col-expr-p col-expr))
    (let* ((cname (string-downcase (asql.sql:col-expr-name col-expr)))
           (qualifier (and (asql.sql:col-expr-table col-expr)
                           (string-downcase (asql.sql:col-expr-table col-expr)))))
      (dolist (entry from-sources nil)
        (when (or (null qualifier)
                  (and (first entry) (string= qualifier (first entry))))
          (let ((src (second entry))
                (schema (third entry)))
            (cond
              ((stringp src)
               (let ((cte-entry (and (or (null schema) (string= schema ""))
                                     (assoc src cte-env :test #'string=))))
                 (if cte-entry
                     (when (assoc cname (cdr cte-entry) :test #'string=)
                       (return-from pg-col-int-or-numeric-p t))
                     (let ((tbl (pg-find-db-table db src schema)))
                       (when tbl
                         (let ((cols (asql.exec::asql-table-columns tbl)))
                           (dotimes (i (length cols))
                             (let ((ci (aref cols i)))
                               (when (string-equal (asql.exec::colinfo-name ci) cname)
                                 (return-from pg-col-int-or-numeric-p
                                   (pg-int-or-numeric-type-name-p (asql.exec::colinfo-type ci))))))))))))
              ((asql.sql:subquery-ref-p src)
               (let* ((sq (asql.sql:subquery-ref-query src))
                      (col-names (pg-query-output-col-names sq))
                      (idx (and col-names (position cname col-names :test #'string=)))
                      (flags (and idx (pg-query-col-int-or-numeric-p sq db cte-env))))
                 (when (and flags (< idx (length flags)))
                   (return-from pg-col-int-or-numeric-p (nth idx flags))))))))))))

(defun pg-expr-int-or-numeric-p (e from-sources db cte-env)
  "True when SQL AST expression E has an integer or numeric (non-float4/float8) type."
  (cond
    ((asql.sql:cast-expr-p e)
     (pg-int-or-numeric-type-name-p (asql.sql:cast-expr-type e)))
    ((asql.sql:lit-expr-p e)
     (and (not (asql.sql:lit-expr-bool-p e))
          (or (integerp (asql.sql:lit-expr-value e))
              (floatp (asql.sql:lit-expr-value e)))))
    ((asql.sql:col-expr-p e)
     (pg-col-int-or-numeric-p e from-sources db cte-env))
    ((asql.sql:unary-expr-p e)
     (and (member (asql.sql:unary-expr-op e) '(:neg :pos :plus))
          (pg-expr-int-or-numeric-p (asql.sql:unary-expr-arg e) from-sources db cte-env)))
    ((asql.sql:binary-expr-p e)
     (and (member (asql.sql:binary-expr-op e) '(:add :sub :mul :div :mod))
          (pg-expr-int-or-numeric-p (asql.sql:binary-expr-left e) from-sources db cte-env)
          (pg-expr-int-or-numeric-p (asql.sql:binary-expr-right e) from-sources db cte-env)))
    ((asql.sql:func-expr-p e)
     (let ((fn (string-downcase (asql.sql:func-expr-name e)))
           (args (asql.sql:func-expr-args e)))
       (cond ((member fn '("sum" "abs" "round" "trunc" "nullif"
                           "min" "max" "first_value" "last_value" "nth_value" "lag" "lead")
                      :test #'string=)
              (and args (pg-expr-int-or-numeric-p (first args) from-sources db cte-env)))
             ((member fn '("coalesce" "ifnull") :test #'string=)
              (and args (every (lambda (a) (pg-expr-int-or-numeric-p a from-sources db cte-env)) args)))
             (t nil))))
    (t nil)))

(defun pg-expr-numeric-scale (e from-sources db cte-env)
  "Infer display NUMERIC scale for SQL AST expression E, or NIL."
  (cond
    ((asql.sql:col-expr-p e)
     (pg-lookup-col-scale e from-sources db cte-env))
    ((asql.sql:cast-expr-p e)
     (let ((ty (asql.sql:cast-expr-type e)))
       (cond ((pg-parse-numeric-scale ty))
             ((pg-numeric-base-type-p ty)
              (let ((arg (asql.sql:cast-expr-arg e)))
                (if (and (asql.sql:lit-expr-p arg)
                         (stringp (asql.sql:lit-expr-value arg)))
                    (pg-string-decimal-scale (asql.sql:lit-expr-value arg))
                    (pg-expr-numeric-scale arg from-sources db cte-env))))
             (t nil))))
    ((asql.sql:func-expr-p e)
     (let ((fn (string-downcase (asql.sql:func-expr-name e)))
           (args (asql.sql:func-expr-args e)))
       (cond ((string= fn "avg")
              (when (and args (pg-expr-int-or-numeric-p (first args) from-sources db cte-env))
                16))
             ((member fn '("var_pop" "var_samp" "variance") :test #'string=)
              (when (and args (pg-expr-int-or-numeric-p (first args) from-sources db cte-env))
                :pg-var-numeric))
             ((member fn '("stddev_pop" "stddev_samp" "stddev") :test #'string=)
              (when (and args (pg-expr-int-or-numeric-p (first args) from-sources db cte-env))
                :pg-stddev-numeric))
             ((member fn '("sum" "total" "min" "max" "abs" "nullif"
                           "first_value" "last_value" "nth_value" "lag" "lead")
                      :test #'string=)
              (when args
                (pg-expr-numeric-scale (first args) from-sources db cte-env)))
             ((member fn '("coalesce" "ifnull") :test #'string=)
              (pg-combine-numeric-scales
               (mapcar (lambda (a) (pg-expr-numeric-scale a from-sources db cte-env)) args)))
             (t nil))))
    ((asql.sql:case-expr-p e)
     (let ((scales (mapcar (lambda (w)
                             (pg-expr-numeric-scale (cdr w) from-sources db cte-env))
                           (asql.sql:case-expr-whens e))))
       (when (asql.sql:case-expr-else e)
         (push (pg-expr-numeric-scale (asql.sql:case-expr-else e) from-sources db cte-env)
               scales))
       (pg-combine-numeric-scales scales)))
    ((asql.sql:binary-expr-p e)
     (let ((op (asql.sql:binary-expr-op e))
           (le (asql.sql:binary-expr-left e))
           (re (asql.sql:binary-expr-right e)))
       (cond ((member op '(:add :sub))
              (pg-combine-numeric-scales
               (list (pg-expr-numeric-scale le from-sources db cte-env)
                     (pg-expr-numeric-scale re from-sources db cte-env))))
             ((eq op :mul)
              (let ((sl (pg-expr-numeric-scale le from-sources db cte-env))
                    (sr (pg-expr-numeric-scale re from-sources db cte-env)))
                (cond ((and (integerp sl) (integerp sr)) (+ sl sr))
                      ((integerp sl) sl)
                      ((integerp sr) sr)
                      (t nil))))
             ((eq op :mod)
              (when (and (pg-expr-int-or-numeric-p le from-sources db cte-env)
                         (pg-expr-int-or-numeric-p re from-sources db cte-env))
                (pg-combine-numeric-scales
                 (list (or (pg-expr-numeric-scale le from-sources db cte-env)
                           (pg-lit-decimal-scale le))
                       (or (pg-expr-numeric-scale re from-sources db cte-env)
                           (pg-lit-decimal-scale re))))))
             (t nil))))
    ((asql.sql:unary-expr-p e)
     (when (member (asql.sql:unary-expr-op e) '(:neg :pos :plus))
       (pg-expr-numeric-scale (asql.sql:unary-expr-arg e) from-sources db cte-env)))
    ((asql.sql:subquery-expr-p e)
     (let ((scales (pg-query-col-scales (asql.sql:subquery-expr-query e) db cte-env)))
       (when (and scales (null (cdr scales)))
         (first scales))))
    (t nil)))

(defun pg-returning-col-scales (table alias returning ctes db)
  "Infer NUMERIC(p, s) scales for a DML RETURNING clause."
  (when returning
    (let* ((cte-env (and ctes (pg-cte-col-scales ctes db)))
           (tname (string-downcase table))
           (aname (if alias (string-downcase alias) tname))
           (sources (list (list aname tname nil))))
      (when (some (lambda (it) (asql.sql:star-expr-p (asql.sql:select-item-expr it)))
                  returning)
        (return-from pg-returning-col-scales nil))
      (mapcar (lambda (it)
                (pg-expr-numeric-scale (asql.sql:select-item-expr it) sources db cte-env))
              returning))))

(defun pg-raw-skip-ident-or-kw (s i n)
  (let ((j i))
    (loop while (and (< j n) (pg-ident-char-p (char s j))) do (incf j))
    j))

(defun pg-raw-read-type-spec (s i n)
  "Read a SQL type specification (e.g. 'NUMERIC(5,2)' or 'TIME(3) WITH TIME ZONE')
from S starting at I.  Returns (values trimmed-type-str next-idx) or (values NIL I)."
  (let ((start (pg-skip-ws-and-comments s i n)))
    (when (or (>= start n) (not (alpha-char-p (char s start))))
      (return-from pg-raw-read-type-spec (values nil i)))
    (let ((p (pg-raw-skip-ident-or-kw s start n)))
      (let ((w1 (string-downcase (subseq s start p)))
            (q (pg-skip-ws-and-comments s p n)))
        ;; Schema-qualified type (e.g. pg_catalog.numeric)
        (when (and (< q n) (char= (char s q) #\.))
          (let ((s2 (pg-skip-ws-and-comments s (1+ q) n)))
            (when (and (< s2 n) (alpha-char-p (char s s2)))
              (setq p (pg-raw-skip-ident-or-kw s s2 n)
                    w1 (string-downcase (subseq s s2 p))
                    q (pg-skip-ws-and-comments s p n)))))
        ;; Multi-word base names: double precision, character varying
        (when (and (< q n) (alpha-char-p (char s q)))
          (let* ((p2 (pg-raw-skip-ident-or-kw s q n))
                 (w2 (string-downcase (subseq s q p2))))
            (when (or (and (string= w1 "double") (string= w2 "precision"))
                      (and (string= w1 "character") (string= w2 "varying")))
              (setq p p2
                    q (pg-skip-ws-and-comments s p n)))))
        ;; Optional (p[, s]) typmod
        (when (and (< q n) (char= (char s q) #\())
          (let ((depth 1) (k (1+ q)))
            (loop while (and (< k n) (> depth 0)) do
              (let ((ch (char s k)))
                (cond ((char= ch #\() (incf depth))
                      ((char= ch #\)) (decf depth))))
              (incf k))
            (when (= depth 0)
              (setq p k
                    q (pg-skip-ws-and-comments s p n)))))
        ;; Optional WITH/WITHOUT TIME ZONE
        (when (and (< q n) (alpha-char-p (char s q))
                   (or (string= w1 "time") (string= w1 "timestamp")))
          (let* ((p2 (pg-raw-skip-ident-or-kw s q n))
                 (w2 (string-downcase (subseq s q p2))))
            (when (or (string= w2 "with") (string= w2 "without"))
              (let ((q2 (pg-skip-ws-and-comments s p2 n)))
                (when (and (< q2 n) (alpha-char-p (char s q2)))
                  (let* ((p3 (pg-raw-skip-ident-or-kw s q2 n))
                         (w3 (string-downcase (subseq s q2 p3))))
                    (when (string= w3 "time")
                      (let ((q3 (pg-skip-ws-and-comments s p3 n)))
                        (when (and (< q3 n) (alpha-char-p (char s q3)))
                          (let* ((p4 (pg-raw-skip-ident-or-kw s q3 n))
                                 (w4 (string-downcase (subseq s q3 p4))))
                            (when (string= w4 "zone")
                              (setq p p4
                                    q (pg-skip-ws-and-comments s p n)))))))))))))
        ;; Optional [] array suffixes
        (loop while (and (< (+ q 1) n)
                         (char= (char s q) #\[)) do
          (let ((rb (position #\] s :start q)))
            (unless rb (return))
            (setq p (1+ rb)
                  q (pg-skip-ws-and-comments s p n))))
        (values (string-trim-ws (subseq s start p)) p)))))

(defun pg-raw-outer-cast-type (raw)
  "Extract the outermost CAST target type string (including any (p,s) / (p) typmod)
from raw SELECT item text RAW, or NIL."
  (when (stringp raw)
    (let* ((s (string-trim-ws raw))
           (n (length s))
           (i (pg-skip-ws-and-comments s 0 n)))
      ;; Unwrap outer balanced (...) if it wraps the whole expression (before optional alias).
      (loop while (and (< i n) (char= (char s i) #\()) do
        (let ((depth 1) (j (1+ i)) (close nil))
          (loop while (and (< j n) (> depth 0)) do
            (let ((ch (char s j)))
              (cond ((char= ch #\') (setq j (pg-skip-quoted s j n #\')))
                    ((char= ch #\") (setq j (pg-skip-quoted s j n #\")))
                    ((char= ch #\() (incf depth) (incf j))
                    ((char= ch #\)) (decf depth) (when (= depth 0) (setq close j)) (incf j))
                    (t (incf j)))))
          (unless close (return))
          (let ((tail (pg-skip-ws-and-comments s (1+ close) n)))
            ;; Only unwrap if tail is empty or looks like an alias (starts with alpha/quote, not :: or op)
            (if (or (>= tail n)
                    (alpha-char-p (char s tail))
                    (char= (char s tail) #\")
                    (char= (char s tail) #\_))
                (setq s (string-trim-ws (subseq s (1+ i) close))
                      n (length s)
                      i (pg-skip-ws-and-comments s 0 n))
                (return)))))
      ;; 1. Find the LAST top-level `::' at depth 0
      (let ((depth 0) (k i) (last-cast-pos nil))
        (loop while (< k n) do
          (let ((ch (char s k)))
            (cond ((char= ch #\') (setq k (pg-skip-quoted s k n #\')))
                  ((char= ch #\") (setq k (pg-skip-quoted s k n #\")))
                  ((and (char= ch #\-) (< (1+ k) n) (char= (char s (1+ k)) #\-))
                   (setq k (pg-skip-line-comment s k n)))
                  ((and (char= ch #\/) (< (1+ k) n) (char= (char s (1+ k)) #\*))
                   (setq k (pg-skip-block-comment s k n)))
                  ((char= ch #\() (incf depth) (incf k))
                  ((char= ch #\)) (when (> depth 0) (decf depth)) (incf k))
                  ((and (= depth 0) (char= ch #\:) (< (1+ k) n) (char= (char s (1+ k)) #\:))
                   (setq last-cast-pos (+ k 2)
                         k (+ k 2)))
                  (t (incf k)))))
        (when last-cast-pos
          (multiple-value-bind (ty _next) (pg-raw-read-type-spec s last-cast-pos n)
            (declare (ignore _next))
            (when ty (return-from pg-raw-outer-cast-type ty)))))
      ;; 2. Check for outer CAST(<expr> AS <type>)
      (when (< i n)
        (multiple-value-bind (kw j) (pg-read-word s i)
          (when (equal kw "cast")
            (let ((lp (pg-skip-ws-and-comments s j n)))
              (when (and (< lp n) (char= (char s lp) #\())
                (let ((depth 1) (k (1+ lp)) (as-pos nil) (close nil))
                  (loop while (and (< k n) (> depth 0)) do
                    (let ((ch (char s k)))
                      (cond ((char= ch #\') (setq k (pg-skip-quoted s k n #\')))
                            ((char= ch #\") (setq k (pg-skip-quoted s k n #\")))
                            ((and (char= ch #\-) (< (1+ k) n) (char= (char s (1+ k)) #\-))
                             (setq k (pg-skip-line-comment s k n)))
                            ((and (char= ch #\/) (< (1+ k) n) (char= (char s (1+ k)) #\*))
                             (setq k (pg-skip-block-comment s k n)))
                            ((char= ch #\() (incf depth) (incf k))
                            ((char= ch #\))
                             (decf depth)
                             (when (= depth 0) (setq close k))
                             (incf k))
                            ((and (= depth 1) (alpha-char-p ch)
                                  (or (= k (1+ lp))
                                      (not (pg-ident-char-p (char s (1- k))))))
                             (let ((m (pg-raw-skip-ident-or-kw s k n)))
                               (when (string-equal (subseq s k m) "as")
                                 (setq as-pos m))
                               (setq k m)))
                            (t (incf k)))))
                  (when (and as-pos close)
                    (return-from pg-raw-outer-cast-type
                      (string-trim-ws (subseq s as-pos close))))))))))
      ;; 3. Check for typed literal: TYPE(mods) [WITH/WITHOUT TIME ZONE] '...'
      (multiple-value-bind (ty next) (pg-raw-read-type-spec s i n)
        (when ty
          (let ((q (pg-skip-ws-and-comments s next n)))
            (when (and (< q n) (char= (char s q) #\'))
              ty)))))))

(defun pg-raw-cast-numeric-scale (raw)
  "Extract explicit scale S from an outer CAST(... AS NUMERIC(p, s)) or ::NUMERIC(p, s)
in raw SELECT item text RAW (since the AST parser strips typmod from CAST-EXPR-TYPE)."
  (let ((outer (pg-raw-outer-cast-type raw)))
    (when outer
      (pg-parse-numeric-scale outer))))

(defun pg-query-col-scales (stmt db &optional cte-env raw-items)
  "Return list of per-column NUMERIC scales (or NILs) for STMT, or NIL if none."
  (cond
    ((asql.sql:stmt-with-p stmt)
     (let ((env (pg-cte-col-scales (asql.sql:stmt-with-ctes stmt) db cte-env)))
       (pg-query-col-scales (asql.sql:stmt-with-query stmt) db env)))
    ((asql.sql:stmt-select-p stmt)
     (let ((items (asql.sql:stmt-select-columns stmt)))
       (when (some (lambda (it) (asql.sql:star-expr-p (asql.sql:select-item-expr it)))
                   items)
         (return-from pg-query-col-scales nil))
       (let ((sources (pg-collect-from-sources (asql.sql:stmt-select-from stmt) nil))
             (out nil)
             (idx 0))
         (dolist (it items (nreverse out))
           (let* ((e (asql.sql:select-item-expr it))
                  (raw (and raw-items (nth idx raw-items)))
                  (raw-ty (when (and raw
                                     (asql.sql:cast-expr-p e)
                                     (pg-numeric-base-type-p (asql.sql:cast-expr-type e))
                                     (null (pg-parse-numeric-scale (asql.sql:cast-expr-type e))))
                            (pg-raw-outer-cast-type raw)))
                  (raw-sc (and raw-ty (pg-parse-numeric-scale raw-ty)))
                  (sc (or raw-sc
                          (pg-expr-numeric-scale e sources db cte-env))))
             (push sc out))
           (incf idx)))))
    ((asql.sql:stmt-setop-p stmt)
     (let ((ls (pg-query-col-scales (asql.sql:stmt-setop-left stmt) db cte-env))
           (rs (pg-query-col-scales (asql.sql:stmt-setop-right stmt) db cte-env)))
       (cond ((and ls rs (= (length ls) (length rs)))
              (mapcar (lambda (a b) (pg-combine-numeric-scales (list a b))) ls rs))
             (ls ls)
             (t nil))))
    ((asql.sql:stmt-insert-p stmt)
     (pg-returning-col-scales (asql.sql:stmt-insert-table stmt) nil
                              (asql.sql:stmt-insert-returning stmt)
                              (asql.sql:stmt-insert-ctes stmt) db))
    ((asql.sql:stmt-update-p stmt)
     (pg-returning-col-scales (asql.sql:stmt-update-table stmt)
                              (asql.sql:stmt-update-alias stmt)
                              (asql.sql:stmt-update-returning stmt)
                              (asql.sql:stmt-update-ctes stmt) db))
    ((asql.sql:stmt-delete-p stmt)
     (pg-returning-col-scales (asql.sql:stmt-delete-table stmt)
                              (asql.sql:stmt-delete-alias stmt)
                              (asql.sql:stmt-delete-returning stmt)
                              (asql.sql:stmt-delete-ctes stmt) db))
    (t nil)))

;;;; ---------------------------------------------------------------------------
;;;; PostgreSQL temporal & typmod column display formatting (PG mode only)
;;;; ---------------------------------------------------------------------------

(defun pg-type-to-col-fmt (type-str)
  "Map a declared column or cast type string TYPE-STR to a wire formatting spec, or NIL."
  (when (stringp type-str)
    (multiple-value-bind (num-ok p s) (pg-parse-numeric-precision-scale type-str)
      (when num-ok
        (return-from pg-type-to-col-fmt (list :numeric-cast p s))))
    (multiple-value-bind (tz-ok prec) (pg-timetz-type-precision type-str)
      (when tz-ok
        (return-from pg-type-to-col-fmt (list :timetz prec))))
    (multiple-value-bind (t-ok prec) (pg-time-type-precision type-str)
      (when t-ok
        (return-from pg-type-to-col-fmt (list :time prec))))
    (multiple-value-bind (tstz-ok prec) (pg-timestamptz-type-precision type-str)
      (when tstz-ok
        (return-from pg-type-to-col-fmt (list :timestamptz prec))))
    nil))

(defun pg-temporal-fmt-p (fmt)
  (and (consp fmt) (member (first fmt) '(:time :timetz :timestamptz))))

(defun pg-cte-col-fmts (ctes db &optional base-oid-env base-fmt-env)
  "Build (values oid-env fmt-env) for CTES."
  (let ((oid-env base-oid-env)
        (fmt-env base-fmt-env))
    (dolist (cte ctes (values oid-env fmt-env))
      (let* ((name (string-downcase (asql.sql:cte-def-name cte)))
             (query (asql.sql:cte-def-query cte))
             (oids (pg-query-col-oids query db oid-env))
             (fmts (pg-query-col-fmts query db oid-env fmt-env))
             (explicit-cols (asql.sql:cte-def-columns cte))
             (col-names (if explicit-cols
                            (mapcar #'string-downcase explicit-cols)
                            (pg-query-output-col-names query)))
             (opairs nil)
             (fpairs nil))
        (when col-names
          (let ((ncols (length col-names)))
            (when (and oids (= (length oids) ncols))
              (dotimes (idx ncols)
                (let ((cn (nth idx col-names)))
                  (when cn (push (cons cn (nth idx oids)) opairs))))
              (setq opairs (nreverse opairs)))
            (when (and fmts (= (length fmts) ncols))
              (dotimes (idx ncols)
                (let ((cn (nth idx col-names))
                      (fm (nth idx fmts)))
                  (when (and cn (pg-temporal-fmt-p fm))
                    (push (cons cn fm) fpairs))))
              (setq fpairs (nreverse fpairs)))))
        (setq oid-env (cons (cons name opairs) oid-env)
              fmt-env (cons (cons name fpairs) fmt-env))))))

(defun pg-lookup-col-fmt (col-expr from-sources db cte-oid-env cte-fmt-env)
  "Return wire formatting spec for table/CTE/subquery column COL-EXPR, or NIL."
  (when (and from-sources (asql.sql:col-expr-p col-expr))
    (let* ((cname (string-downcase (asql.sql:col-expr-name col-expr)))
           (qualifier (and (asql.sql:col-expr-table col-expr)
                           (string-downcase (asql.sql:col-expr-table col-expr)))))
      (dolist (entry from-sources nil)
        (when (or (null qualifier)
                  (and (first entry) (string= qualifier (first entry))))
          (let ((src (second entry))
                (schema (third entry)))
            (cond
              ((stringp src)
               (let ((cte-entry (and (or (null schema) (string= schema ""))
                                     (assoc src cte-fmt-env :test #'string=))))
                 (if cte-entry
                     (let ((hit (assoc cname (cdr cte-entry) :test #'string=)))
                       (when hit (return-from pg-lookup-col-fmt (cdr hit))))
                     (let ((tbl (pg-find-db-table db src schema)))
                       (when tbl
                         (let ((cols (asql.exec::asql-table-columns tbl)))
                           (dotimes (i (length cols))
                             (let ((ci (aref cols i)))
                               (when (string-equal (asql.exec::colinfo-name ci) cname)
                                 (let ((fm (pg-type-to-col-fmt (asql.exec::colinfo-type ci))))
                                   ;; Only propagate temporal display formatting (not table numeric precision)
                                   (when (pg-temporal-fmt-p fm)
                                     (return-from pg-lookup-col-fmt fm))
                                   (return)))))))))))
              ((asql.sql:subquery-ref-p src)
               (let* ((sq (asql.sql:subquery-ref-query src))
                      (fmts (pg-query-col-fmts sq db cte-oid-env cte-fmt-env))
                      (inner (if (asql.sql:stmt-with-p sq) (asql.sql:stmt-with-query sq) sq))
                      (sel (cond ((asql.sql:stmt-select-p inner) inner)
                                 ((and (asql.sql:stmt-setop-p inner)
                                       (asql.sql:stmt-select-p (asql.sql:stmt-setop-left inner)))
                                  (asql.sql:stmt-setop-left inner))
                                 (t nil))))
                 (when (and sel fmts)
                   (let ((idx 0))
                     (dolist (it (asql.sql:stmt-select-columns sel))
                       (when (and (equal (pg-select-item-output-name it) cname)
                                  (pg-temporal-fmt-p (nth idx fmts)))
                         (return-from pg-lookup-col-fmt (nth idx fmts)))
                       (incf idx)))))))))))))

(defun pg-source-col-fmts (entry db cte-oid-env cte-fmt-env)
  "Return list of temporal wire fmt specs (or NILs) for FROM source ENTRY, or :BAIL."
  (let ((src (second entry))
        (schema (third entry)))
    (cond
      ((stringp src)
       (let ((cte-entry (and (or (null schema) (string= schema ""))
                             (assoc src cte-fmt-env :test #'string=))))
         (if cte-entry
             (let ((oid-entry (assoc src cte-oid-env :test #'string=)))
               (if oid-entry
                   (mapcar (lambda (p)
                             (let ((hit (assoc (car p) (cdr cte-entry) :test #'string=)))
                               (and hit (cdr hit))))
                           (cdr oid-entry))
                   :bail))
             (let ((tbl (pg-find-db-table db src schema)))
               (if tbl
                   (let* ((cols (asql.exec::asql-table-columns tbl))
                          (n (length cols))
                          (out nil))
                     (dotimes (i n (nreverse out))
                       (let ((fm (pg-type-to-col-fmt (asql.exec::colinfo-type (aref cols i)))))
                         (push (and (pg-temporal-fmt-p fm) fm) out))))
                   :bail)))))
      ((asql.sql:subquery-ref-p src)
       (or (mapcar (lambda (fm) (and (pg-temporal-fmt-p fm) fm))
                   (pg-query-col-fmts (asql.sql:subquery-ref-query src) db cte-oid-env cte-fmt-env))
           :bail))
      (t :bail))))

(defun pg-expand-star-fmts (star-expr from-sources db cte-oid-env cte-fmt-env)
  "Expand STAR-EXPR into a list of column format specs, or :BAIL."
  (let ((tbl-qual (and (asql.sql:star-expr-table star-expr)
                       (string-downcase (asql.sql:star-expr-table star-expr))))
        (out nil)
        (matched nil))
    (dolist (entry from-sources)
      (when (or (null tbl-qual)
                (and (first entry) (string= tbl-qual (first entry))))
        (setq matched t)
        (let ((sfmts (pg-source-col-fmts entry db cte-oid-env cte-fmt-env)))
          (when (eq sfmts :bail)
            (return-from pg-expand-star-fmts :bail))
          (dolist (f sfmts) (push f out)))))
    (if matched (nreverse out) :bail)))

(defun pg-expr-col-fmt (e from-sources db cte-oid-env cte-fmt-env &optional raw param-oids)
  "Infer wire display formatting spec for AST expression E, or NIL."
  (cond
    ((asql.sql:col-expr-p e)
     (pg-lookup-col-fmt e from-sources db cte-oid-env cte-fmt-env))
    ((asql.sql:cast-expr-p e)
     (let* ((ty (asql.sql:cast-expr-type e))
            (fm (pg-type-to-col-fmt ty)))
       (cond
         ;; Explicit typmod present directly on cast-expr-type (e.g. NUMERIC(5,2), TIME(3) WITH TIME ZONE)
         ((and fm (or (not (eq (first fm) :timetz)) (second fm)))
          fm)
         ;; If parser stripped typmod, check outer cast in raw SELECT item text
         (raw
          (let* ((outer (pg-raw-outer-cast-type raw))
                 (rfm (and outer (pg-type-to-col-fmt outer))))
            (or rfm
                fm
                (when (pg-text-cast-type-p ty)
                  (let ((inner-fm (pg-expr-col-fmt (asql.sql:cast-expr-arg e)
                                                   from-sources db cte-oid-env cte-fmt-env nil param-oids)))
                    (when (pg-temporal-fmt-p inner-fm) inner-fm))))))
         (fm fm)
         ((pg-text-cast-type-p ty)
          (let ((inner-fm (pg-expr-col-fmt (asql.sql:cast-expr-arg e)
                                           from-sources db cte-oid-env cte-fmt-env nil param-oids)))
            (when (pg-temporal-fmt-p inner-fm) inner-fm)))
         (t nil))))
    ((asql.sql:func-expr-p e)
     (let ((fn (string-downcase (asql.sql:func-expr-name e)))
           (args (asql.sql:func-expr-args e)))
       (cond
         ((and (null (asql.sql:func-expr-over e))
               (member fn '("to_json" "to_jsonb") :test #'string=)
               (= (length args) 1))
          (let* ((arg (first args))
                 (arg-oid (pg-expr-oid-hint arg from-sources db cte-oid-env nil param-oids))
                 (arg-fm (pg-expr-col-fmt arg from-sources db cte-oid-env cte-fmt-env nil param-oids)))
            (when (or (eql arg-oid +oid-timestamptz+)
                      (and (consp arg-fm) (eq (first arg-fm) :timestamptz)))
              (list :json-timestamptz))))
         ((member fn '("now" "current_timestamp" "transaction_timestamp"
                       "statement_timestamp" "clock_timestamp")
                  :test #'string=)
          (list :timestamptz nil))
         ((member fn '("first_value" "last_value" "nth_value" "lag" "lead"
                       "nullif" "min" "max")
                  :test #'string=)
          (when args
            (let ((fm (pg-expr-col-fmt (first args) from-sources db cte-oid-env cte-fmt-env nil param-oids)))
              (when (pg-temporal-fmt-p fm) fm))))
         ((member fn '("coalesce" "ifnull") :test #'string=)
          (dolist (a args nil)
            (let ((fm (pg-expr-col-fmt a from-sources db cte-oid-env cte-fmt-env nil param-oids)))
              (when (pg-temporal-fmt-p fm) (return fm)))))
         (t nil))))
    ((asql.sql:case-expr-p e)
     (dolist (w (asql.sql:case-expr-whens e)
                (when (asql.sql:case-expr-else e)
                  (let ((fm (pg-expr-col-fmt (asql.sql:case-expr-else e)
                                            from-sources db cte-oid-env cte-fmt-env nil param-oids)))
                    (when (pg-temporal-fmt-p fm) fm))))
       (let ((fm (pg-expr-col-fmt (cdr w) from-sources db cte-oid-env cte-fmt-env nil param-oids)))
         (when (pg-temporal-fmt-p fm) (return fm)))))
    ((asql.sql:subquery-expr-p e)
     (let ((fmts (pg-query-col-fmts (asql.sql:subquery-expr-query e) db cte-oid-env cte-fmt-env nil param-oids)))
       (when (and fmts (null (cdr fmts)) (pg-temporal-fmt-p (first fmts)))
         (first fmts))))
    (t nil)))

(defun pg-query-col-fmts (stmt db &optional cte-oid-env cte-fmt-env raw-items param-oids)
  "Return list of per-column wire display formatting specs (or NILs) for STMT."
  (cond
    ((asql.sql:stmt-with-p stmt)
     (multiple-value-bind (oenv fenv)
         (pg-cte-col-fmts (asql.sql:stmt-with-ctes stmt) db cte-oid-env cte-fmt-env)
       (pg-query-col-fmts (asql.sql:stmt-with-query stmt) db oenv fenv raw-items param-oids)))
    ((asql.sql:stmt-select-p stmt)
     (let ((from-sources (nreverse (pg-collect-from-sources (asql.sql:stmt-select-from stmt) nil)))
           (fmts nil)
           (idx 0))
       (dolist (it (asql.sql:stmt-select-columns stmt) (nreverse fmts))
         (let ((e (asql.sql:select-item-expr it))
               (raw (and raw-items (nth idx raw-items))))
           (if (asql.sql:star-expr-p e)
               (let ((expanded (pg-expand-star-fmts e from-sources db cte-oid-env cte-fmt-env)))
                 (when (eq expanded :bail)
                   (return-from pg-query-col-fmts nil))
                 (dolist (f expanded) (push f fmts)))
               (push (pg-expr-col-fmt e from-sources db cte-oid-env cte-fmt-env raw param-oids) fmts)))
         (incf idx))))
    ((asql.sql:stmt-setop-p stmt)
     (pg-query-col-fmts (asql.sql:stmt-setop-left stmt) db cte-oid-env cte-fmt-env nil param-oids))
    (t nil)))

(defun pg-sql-column-metadata (sql &optional param-oids db)
  "Single-parse helper returning (values hint-oids col-scales col-fmts) for SQL."
  (handler-case
      (let ((stmts (asql.sql:parse-sql-all sql)))
        (when (and stmts (null (cdr stmts)))
          (let* ((stmt (first stmts))
                 (pg (postgres-dialect-p))
                 (raw-items (and pg (pg-extract-select-items-sql sql)))
                 (oids (pg-sql-column-oids-from-stmt stmt raw-items pg param-oids db))
                 (scales (and pg
                              (let ((sc (pg-query-col-scales stmt db nil raw-items)))
                                (when (some #'identity sc) sc))))
                 (fmts (and pg
                            (let ((fm (pg-query-col-fmts stmt db nil nil raw-items param-oids)))
                              (when (some #'identity fm) fm)))))
            (values oids scales fmts))))
    (error () (values nil nil nil))))

(defun pg-parse-hms-frac (time-part)
  "Parse HH:MM[:SS[.frac]], HHMM[SS[.frac]], or 'allballs'.
Returns (values hh mm ss frac-us) or (values NIL NIL NIL NIL)."
  (let* ((trimmed (string-trim-ws time-part))
         (tlen (length trimmed)))
    (when (= tlen 0) (return-from pg-parse-hms-frac (values nil nil nil nil)))
    (when (string-equal trimmed "allballs")
      (return-from pg-parse-hms-frac (values 0 0 0 0)))
    (let ((c1 (position #\: trimmed))
          (hh 0) (mm 0) (ss 0) (frac-str nil))
      (if c1
          (let* ((c2 (position #\: trimmed :start (1+ c1)))
                 (hs (subseq trimmed 0 c1))
                 (ms (subseq trimmed (1+ c1) (or c2 tlen)))
                 (sraw (when c2 (subseq trimmed (1+ c2))))
                 (dot (when sraw (position #\. sraw)))
                 (ss-part (if dot (subseq sraw 0 dot) sraw))
                 (frac (when dot (subseq sraw (1+ dot)))))
            (unless (and (<= 1 (length hs) 2) (every #'digit-char-p hs)
                         (= (length ms) 2) (every #'digit-char-p ms)
                         (or (null ss-part) (and (= (length ss-part) 2) (every #'digit-char-p ss-part)))
                         (or (null frac) (and (> (length frac) 0) (every #'digit-char-p frac))))
              (return-from pg-parse-hms-frac (values nil nil nil nil)))
            (setq hh (parse-integer hs)
                  mm (parse-integer ms)
                  ss (if ss-part (parse-integer ss-part) 0)
                  frac-str frac))
          (let* ((dot (position #\. trimmed))
                 (core (if dot (subseq trimmed 0 dot) trimmed))
                 (frac (when dot (subseq trimmed (1+ dot))))
                 (clen (length core)))
            (unless (and (every #'digit-char-p core)
                         (or (= clen 4) (= clen 6))
                         (or (null frac) (and (> (length frac) 0) (every #'digit-char-p frac))))
              (return-from pg-parse-hms-frac (values nil nil nil nil)))
            (setq hh (parse-integer core :end 2)
                  mm (parse-integer core :start 2 :end 4)
                  ss (if (= clen 6) (parse-integer core :start 4 :end 6) 0)
                  frac-str frac)))
      (let ((has-frac-nz (and frac-str (position-if (lambda (c) (char/= c #\0)) frac-str))))
        (when (or (> hh 24) (> mm 59) (> ss 59)
                  (and (= hh 24) (or (/= mm 0) (/= ss 0) has-frac-nz)))
          (return-from pg-parse-hms-frac (values nil nil nil nil))))
      (let ((frac-us 0))
        (when frac-str
          (let ((flen (length frac-str)))
            (cond
              ((<= flen 6)
               (setq frac-us (* (parse-integer frac-str) (expt 10 (- 6 flen)))))
              (t
               (setq frac-us (parse-integer frac-str :end 6))
               (when (char>= (char frac-str 6) #\5)
                 (incf frac-us))))))
        (let ((total-us (+ (* (+ (* hh 3600) (* mm 60) ss) 1000000) frac-us)))
          (when (> total-us 86400000000)
            (setq total-us 86400000000))
          (let* ((tot-s (truncate total-us 1000000))
                 (fus (rem total-us 1000000)))
            (values (truncate tot-s 3600)
                    (truncate (rem tot-s 3600) 60)
                    (rem tot-s 60)
                    fus)))))))

(defun pg-split-time-and-tz-display (s)
  "Split trimmed time/timetz string S into (values time-part tz-offset-sec tz-found-p)."
  (let ((n (length s)))
    (when (= n 0)
      (return-from pg-split-time-and-tz-display (values "" 0 nil)))
    (when (char-equal (char s (1- n)) #\Z)
      (return-from pg-split-time-and-tz-display
        (values (string-trim-ws (subseq s 0 (1- n))) 0 t)))
    (let ((sp (position #\Space s :from-end t)))
      (when (and sp (> sp 0) (< (1+ sp) n)
                 (loop for k from (1+ sp) below n always (alpha-char-p (char s k))))
        (let ((sec (asql.exec::%window-parse-tz-offset-sec (subseq s (1+ sp)))))
          (when sec
            (return-from pg-split-time-and-tz-display
              (values (string-trim-ws (subseq s 0 sp)) sec t))))))
    (let ((tp (position-if (lambda (c) (or (char= c #\+) (char= c #\-))) s :start 1)))
      (when tp
        (let ((sec (asql.exec::%window-parse-tz-offset-sec (subseq s tp))))
          (when sec
            (return-from pg-split-time-and-tz-display
              (values (string-trim-ws (subseq s 0 tp)) sec t))))))
    (values s 0 nil)))

(defun pg-format-time-value (v &optional prec)
  "Format TIME[(prec)] value V as PostgreSQL ISO 'HH:MM:SS[.fff]'."
  (if (not (stringp v))
      v
      (multiple-value-bind (hh mm ss fus) (pg-parse-hms-frac v)
        (if (null hh)
            v
            (multiple-value-bind (rh rm rs rfus)
                (asql.exec::%pg-round-timetz-us hh mm ss fus prec)
              (let ((base (format nil "~2,'0D:~2,'0D:~2,'0D" rh rm rs)))
                (if (= rfus 0)
                    base
                    (concatenate 'string base "."
                                 (string-right-trim '(#\0) (format nil "~6,'0D" rfus))))))))))

(defun pg-format-timetz-value (v &optional prec)
  "Format TIMETZ / TIME[(prec)] WITH TIME ZONE value V as PostgreSQL ISO 'HH:MM:SS[.fff]+HH[:MM[:SS]]'."
  (if (not (stringp v))
      v
      (let ((trimmed (string-trim-ws v)))
        (multiple-value-bind (tpart tz-sec found-p) (pg-split-time-and-tz-display trimmed)
          (declare (ignore found-p))
          (multiple-value-bind (hh mm ss fus) (pg-parse-hms-frac tpart)
            (if (null hh)
                v
                (multiple-value-bind (rh rm rs rfus)
                    (asql.exec::%pg-round-timetz-us hh mm ss fus prec)
                  (let* ((tz-sign (if (< tz-sec 0) -1 1))
                         (az (abs tz-sec))
                         (th (truncate az 3600))
                         (tm (truncate (rem az 3600) 60))
                         (ts (rem az 60)))
                    (asql.exec::%pg-format-timetz-canon rh rm rs rfus tz-sign th tm ts)))))))))

(defun pg-parse-ymd-prefix (s)
  "Parse YYYY-MM-DD into civil day relative to 1970-01-01, or NIL."
  (let* ((p1 (position #\- s))
         (p2 (and p1 (position #\- s :start (1+ p1)))))
    (when (and p1 p2 (> p1 0) (> p2 (1+ p1)) (< (1+ p2) (length s)))
      (let ((ys (subseq s 0 p1))
            (ms (subseq s (1+ p1) p2))
            (ds (subseq s (1+ p2))))
        (when (and (every #'digit-char-p ys)
                   (every #'digit-char-p ms)
                   (every #'digit-char-p ds))
          (let ((y (parse-integer ys))
                (m (parse-integer ms))
                (d (parse-integer ds)))
            (when (and (<= 1 m 12) (<= 1 d (asql.exec::dt-days-in-month y m)))
              (asql.exec::dt-days-from-civil y m d))))))))

(defun pg-format-timestamptz-value (v tz-spec &optional prec iso-p)
  "Format TIMESTAMPTZ value V in session TimeZone TZ-SPEC (with optional precision PREC and ISO-P 'T')."
  (if (not (stringp v))
      v
      (let* ((trimmed (string-trim-ws v))
             (low (string-downcase trimmed)))
        (cond
          ((or (string= low "infinity") (string= low "+infinity")) "infinity")
          ((string= low "-infinity") "-infinity")
          (t
           (let* ((sep (position-if (lambda (c) (or (char= c #\Space) (char= c #\T) (char= c #\t)))
                                    trimmed))
                  (dpart (if sep (subseq trimmed 0 sep) trimmed))
                  (day (pg-parse-ymd-prefix dpart)))
             (unless day (return-from pg-format-timestamptz-value v))
             (let ((hh 0) (mm 0) (ss 0) (fus 0) (in-off 0))
               (when sep
                 (let ((rest (string-trim-ws (subseq trimmed (1+ sep)))))
                   (multiple-value-bind (tpart tz-sec found-p) (pg-split-time-and-tz-display rest)
                     (multiple-value-bind (ph pm ps pf) (pg-parse-hms-frac tpart)
                       (unless ph (return-from pg-format-timestamptz-value v))
                       (setq hh ph mm pm ss ps fus pf)
                       (setq in-off (if found-p tz-sec 0))))))
               (let ((utc-sec (- (+ (* day 86400) (* hh 3600) (* mm 60) ss) in-off)))
                 (when (and (integerp prec) (< prec 6))
                   (let* ((step (expt 10 (- 6 (max 0 prec))))
                          (q (truncate fus step))
                          (r (rem fus step))
                          (nfus (* (if (>= r (truncate step 2)) (1+ q) q) step)))
                     (if (>= nfus 1000000)
                         (progn (incf utc-sec) (setq fus 0))
                         (setq fus nfus))))
                 (let* ((out-off (pg-tz-offset-at tz-spec utc-sec))
                        (out-local (+ utc-sec out-off)))
                   (multiple-value-bind (oday rem-s) (floor out-local 86400)
                     (multiple-value-bind (oy om od) (asql.exec::dt-civil-from-days oday)
                       (let* ((oh (truncate rem-s 3600))
                              (omin (truncate (rem rem-s 3600) 60))
                              (osec (rem rem-s 60))
                              (frac-str (if (= fus 0)
                                            ""
                                            (concatenate 'string "."
                                                         (string-right-trim '(#\0)
                                                                            (format nil "~6,'0D" fus)))))
                              (tz-sgn (if (< out-off 0) "-" "+"))
                              (az (abs out-off))
                              (th (truncate az 3600))
                              (tm (truncate (rem az 3600) 60))
                              (ts (rem az 60))
                              (tz-str (cond
                                        (iso-p
                                         (if (= ts 0)
                                             (format nil "~A~2,'0D:~2,'0D" tz-sgn th tm)
                                             (format nil "~A~2,'0D:~2,'0D:~2,'0D" tz-sgn th tm ts)))
                                        ((and (= tm 0) (= ts 0))
                                         (format nil "~A~2,'0D" tz-sgn th))
                                        ((= ts 0)
                                         (format nil "~A~2,'0D:~2,'0D" tz-sgn th tm))
                                        (t
                                         (format nil "~A~2,'0D:~2,'0D:~2,'0D" tz-sgn th tm ts)))))
                         (format nil "~4,'0D-~2,'0D-~2,'0D~C~2,'0D:~2,'0D:~2,'0D~A~A"
                                 oy om od (if iso-p #\T #\Space) oh omin osec frac-str tz-str)))))))))))))

(defun pg-format-json-timestamptz-value (v tz-spec)
  "Reformat JSON-quoted timestamptz string V in active TZ-SPEC using PG ISO-8601 format."
  (if (not (stringp v))
      v
      (handler-case
          (let* ((node (asql.exec::%pg-jsonb-parse v "to_json"))
                 (inner (and (eq (asql.exec::jnode-kind node) :string)
                             (asql.exec::jnode-val node))))
            (if (stringp inner)
                (with-output-to-string (out)
                  (asql.exec::%json-write-string
                   (pg-format-timestamptz-value inner tz-spec nil t)
                   out))
                v))
        (error () v))))

(defun pg-apply-result-col-fmts (sess res col-fmts)
  "Apply per-column PG wire formatting/typmod specs COL-FMTS to RES rows before RowDescription."
  (if (or (null res)
          (null col-fmts)
          (not (postgres-dialect-p))
          (not (some #'identity col-fmts)))
      res
      (let* ((tz-spec (pg-session-effective-tz sess))
             (new-rows
               (mapcar
                (lambda (row)
                  (let ((fmts col-fmts)
                        (out nil))
                    (dolist (cell row (nreverse out))
                      (let ((fm (pop fmts)))
                        (push (if (or (sql-null-p cell) (null fm))
                                  cell
                                  (case (first fm)
                                    (:numeric-cast
                                     (asql.exec::%pg-cast-numeric cell t (second fm) (third fm)))
                                    (:time
                                     (pg-format-time-value cell (second fm)))
                                    (:timetz
                                     (pg-format-timetz-value cell (second fm)))
                                    (:timestamptz
                                     (pg-format-timestamptz-value cell tz-spec (second fm) nil))
                                    (:json-timestamptz
                                     (pg-format-json-timestamptz-value cell tz-spec))
                                    (t cell)))
                              out)))))
                (result-rows res))))
        (asql.exec::make-exec-result
         :columns (result-columns res)
         :rows new-rows
         :tag (result-tag res)
         :command-p (result-command-p res)))))

(defun pg-sql-column-scales (sql db)
  "Best-effort per-column NUMERIC(p, s) scales for SQL in PG mode (NIL otherwise)."
  (when (postgres-dialect-p)
    (handler-case
        (let ((stmts (asql.sql:parse-sql-all sql)))
          (when (and stmts (null (cdr stmts)))
            (let* ((raw-items (pg-extract-select-items-sql sql))
                   (scales (pg-query-col-scales (first stmts) db nil raw-items)))
              (when (some #'identity scales)
                scales))))
      (error () nil))))

(defun pg-portal-ensure-col-scales (portal db)
  (or (pg-portal-col-scales portal)
      (and (postgres-dialect-p)
           (let ((scales (pg-sql-column-scales (pg-stmt-sql (pg-portal-stmt portal)) db)))
             (when scales
               (setf (pg-portal-col-scales portal) scales))
             scales))))

(defun pg-stmt-column-oids (stmt &optional db)
  "Best-effort column type OID hints for a prepared statement (SELECT only)."
  (pg-sql-column-oids (pg-stmt-sql stmt) (pg-stmt-param-oids stmt) db))

(defun pg-portal-ensure-col-oids (portal cols rows &optional db)
  (or (pg-portal-col-oids portal)
      (let ((oids (pg-infer-column-oids cols rows
                                        (pg-stmt-column-oids (pg-portal-stmt portal) db))))
        (setf (pg-portal-col-oids portal) oids)
        oids)))

(defun pg-execute-portal (sess portal)
  "Execute a portal once, caching its result for Describe/Execute."
  (let* ((stmt (pg-portal-stmt portal))
         (sql (pg-stmt-sql stmt)))
    (when (and (pg-db-tx-active-p sess)
               (pg-session-failed-tx sess)
               (not (pg-tx-end-stmt-p sql)))
      (pg-raise "25P02"
                "current transaction is aborted, commands ignored until end of transaction block"))
    (unless (pg-portal-executed-p portal)
      (let* ((asql.sql::*pg-standard-conforming-strings* (pg-session-effective-scs sess))
             (res (if (pg-sql-has-code-p sql)
                      (pg-exec-sql-for-session sess sql (pg-portal-params portal))
                      :empty-query)))
        (when (and res (not (eq res :empty-query)) (result-columns res))
          (multiple-value-bind (hint-oids col-scales col-fmts)
              (pg-sql-column-metadata sql (pg-stmt-param-oids stmt) (pg-session-db sess))
            (when hint-oids
              (setf (pg-portal-col-oids portal)
                    (pg-infer-column-oids (result-columns res) (result-rows res) hint-oids)))
            (when col-scales
              (setf (pg-portal-col-scales portal) col-scales))
            (when col-fmts
              (setq res (pg-apply-result-col-fmts sess res col-fmts)))))
        (setf (pg-portal-result portal) res
              (pg-portal-executed-p portal) t))))
  portal)

(defun pg-handle-describe (sess payload)
  (when (< (length payload) 1)
    (pg-raise "08P01" "empty Describe message"))
  (let ((kind (aref payload 0))
        (asql.sql::*pg-standard-conforming-strings* (pg-session-effective-scs sess)))
    (multiple-value-bind (name pos) (pg-read-cstr payload 1)
      (declare (ignore pos))
      (cond
        ((= kind 83)                    ; 'S' prepared statement
         (let ((stmt (gethash name (pg-session-statements sess))))
           (unless stmt
             (pg-raise "26000"
                       (format nil "prepared statement \"~A\" does not exist" name)))
           (pg-out-parameter-description sess (pg-stmt-param-count stmt)
                                         (pg-stmt-param-oids stmt))
           (multiple-value-bind (cols query-p) (pg-stmt-column-names stmt (pg-session-db sess))
             (if (or cols (and (postgres-dialect-p) query-p))
                 (pg-out-row-description sess cols
                                         (and cols (pg-stmt-column-oids stmt (pg-session-db sess))))
                 (pg-out-no-data sess)))))
        ((= kind 80)                    ; 'P' portal
         (let ((portal (gethash name (pg-session-portals sess))))
           (unless portal
             (pg-raise "34000" (format nil "portal \"~A\" does not exist" name)))
           (pg-execute-portal sess portal)
           (let* ((res (pg-portal-result portal))
                  (cols (and (not (eq res :empty-query)) res (result-columns res)))
                  (rows (and (not (eq res :empty-query)) res (result-rows res)))
                  (zero-col-query-p (and (postgres-dialect-p)
                                         (not (eq res :empty-query))
                                         res
                                         (null cols)
                                         (not (result-command-p res)))))
             (if (or cols zero-col-query-p)
                 (let ((col-oids (and cols (pg-portal-ensure-col-oids portal cols rows (pg-session-db sess)))))
                   (pg-out-row-description sess cols col-oids
                                           (pg-portal-result-formats portal))
                   (setf (pg-portal-described-p portal) t))
                 (pg-out-no-data sess)))))
        (t (pg-raise "08P01" "invalid Describe target")))))
  (values))

(defun pg-handle-execute (sess payload)
  (multiple-value-bind (name pos) (pg-read-cstr payload 0)
    (let* ((max-rows (if (<= (+ pos 4) (length payload))
                         (let ((raw (u32be-ref payload pos)))
                           (if (>= raw #x80000000) 0 raw))
                         0))
           (portal (gethash name (pg-session-portals sess))))
      (unless portal
        (pg-raise "34000" (format nil "portal \"~A\" does not exist" name)))
      (pg-execute-portal sess portal)
      (let* ((res (pg-portal-result portal))
             (cols (and (not (eq res :empty-query)) res (result-columns res)))
             (rows (and (not (eq res :empty-query)) res (result-rows res)))
             (offset (pg-portal-row-offset portal)))
        (cond
          ((eq res :empty-query)
           (pg-out-empty-query sess))
          (t
           (let* ((col-oids (and cols (pg-portal-ensure-col-oids portal cols rows (pg-session-db sess))))
                  (col-scales (and cols (pg-portal-ensure-col-scales portal (pg-session-db sess))))
                  (rfmts (pg-portal-result-formats portal)))
             (when (and cols (not (pg-portal-described-p portal)))
               (pg-out-row-description sess cols col-oids rfmts)
               (setf (pg-portal-described-p portal) t))
             (let* ((ncols (if cols (length cols) 0))
                    (oids-vec (pg-list->simple-vec col-oids))
                    (oids-len (if oids-vec (length oids-vec) 0))
                    (scales-vec (pg-list->simple-vec col-scales))
                    (scales-len (if scales-vec (length scales-vec) 0))
                    (fmts-vec (pg-list->simple-vec rfmts))
                    (fmts-len (if fmts-vec (length fmts-vec) 0))
                    (single-fmt (if (= fmts-len 1) (aref fmts-vec 0) nil))
                    (pg-p (postgres-dialect-p))
                    (remaining (if (and rows (> offset 0))
                                   (nthcdr offset rows)
                                   rows))
                    (emitted 0)
                    (suspended nil))
               (if (> max-rows 0)
                   (loop for r in remaining
                         do (when (>= emitted max-rows)
                              (setq suspended t)
                              (return))
                            (pg-out-data-row-fast sess r ncols oids-vec oids-len
                                                  scales-vec scales-len fmts-vec fmts-len
                                                  single-fmt pg-p)
                            (incf emitted))
                   (dolist (r remaining)
                     (pg-out-data-row-fast sess r ncols oids-vec oids-len
                                           scales-vec scales-len fmts-vec fmts-len
                                           single-fmt pg-p)
                     (incf emitted)))
               (setf (pg-portal-row-offset portal) (+ offset emitted))
               (if suspended
                   (pg-out-portal-suspended sess)
                   (pg-out-command-complete sess (pg-result-tag-for res))))))))))
  (values))

(defun pg-handle-close (sess payload)
  (when (< (length payload) 1)
    (pg-raise "08P01" "empty Close message"))
  (let ((kind (aref payload 0))
        (asql.sql::*pg-standard-conforming-strings* (pg-session-effective-scs sess)))
    (multiple-value-bind (name pos) (pg-read-cstr payload 1)
      (declare (ignore pos))
      (cond ((= kind 83) (remhash name (pg-session-statements sess)))
            ((= kind 80) (remhash name (pg-session-portals sess)))
            (t nil))
      (pg-out-close-complete sess)))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Message dispatch
;;;; ---------------------------------------------------------------------------

(defun pg-extended-tag-p (tag)
  (or (= tag +tag-parse+) (= tag +tag-bind+) (= tag +tag-describe+)
      (= tag +tag-execute+) (= tag +tag-close+)))

(defun pg-dispatch-1 (sess tag payload)
  (cond
    ((pg-session-copy-in sess)
     (cond ((= tag +tag-copy-data+) (pg-handle-copy-in-data sess payload))
           ((= tag +tag-copy-done+) (pg-handle-copy-in-done sess))
           ((= tag +tag-copy-fail+) (pg-handle-copy-in-fail sess payload))
           ((= tag +tag-flush+) nil)
           ((= tag +tag-terminate+)
            (setf (pg-session-copy-in sess) nil)
            (pg-unregister-session sess)
            (setf (pg-session-closed-p sess) t))
           (t
            (setf (pg-session-copy-in sess) nil)
            (pg-out-error sess "08P01"
                          (format nil "unexpected message type byte ~D during COPY" tag))
            (pg-out-ready sess))))
    ((pg-session-ignore-until-sync sess)
     ;; after an error in the extended protocol only Sync/Terminate matter
     (cond ((= tag +tag-sync+)
            (setf (pg-session-ignore-until-sync sess) nil)
            (pg-out-ready sess))
           ((= tag +tag-terminate+)
            (pg-unregister-session sess)
            (setf (pg-session-closed-p sess) t))
           (t nil)))
    (t
     (cond
       ((= tag +tag-query+) (pg-handle-query sess payload))
       ((= tag +tag-parse+) (pg-handle-parse sess payload))
       ((= tag +tag-bind+) (pg-handle-bind sess payload))
       ((= tag +tag-describe+) (pg-handle-describe sess payload))
       ((= tag +tag-execute+) (pg-handle-execute sess payload))
       ((= tag +tag-close+) (pg-handle-close sess payload))
       ((= tag +tag-sync+) (pg-out-ready sess))
       ((= tag +tag-flush+) nil)
       ((= tag +tag-terminate+)
        (pg-unregister-session sess)
        (setf (pg-session-closed-p sess) t))
       (t
        (pg-out-error sess "08P01"
                      (format nil "unsupported message type byte ~D" tag))
        (pg-out-ready sess)))))
  (values))

(defun pg-dispatch-error (sess tag code msg)
  (pg-out-error sess code msg)
  (if (pg-extended-tag-p tag)
      (setf (pg-session-ignore-until-sync sess) t)
      (pg-out-ready sess))
  (values))

(defun pg-dispatch (sess tag payload)
  (handler-case (pg-dispatch-1 sess tag payload)
    (asql-error (e)
      (pg-dispatch-error sess tag (asql-error-code e) (asql-error-message e)))
    (error (e)
      (pg-dispatch-error sess tag "XX000" (format nil "internal error: ~A" e))))
  (values))

(defun pg-try-message (sess)
  "Consume one ready-phase message frame.  Returns T when a frame was consumed."
  (let* ((len (pg-session-inlen sess))
         (buf (pg-session-inbuf sess)))
    (when (< len 5) (return-from pg-try-message nil))
    (let ((mlen (u32be-ref buf 1)))
      (cond
        ((or (< mlen 4) (> mlen +pg-max-frame+))
         ;; fatal framing error: report, then close the connection cleanly
         (pg-out-error sess "08P01" (format nil "invalid message length ~D" mlen))
         (pg-out-ready sess)
         (pg-session-discard-input sess)
         (pg-unregister-session sess)
         (setf (pg-session-closed-p sess) t)
         nil)
        ((< len (+ 1 mlen)) nil)
        (t
         (let ((tag (aref buf 0))
               (payload (pg-sub-octets buf 5 (+ 1 mlen))))
           (pg-session-consume-input sess (+ 1 mlen))
           (pg-dispatch sess tag payload)
           t))))))

(defun pg-process-input (sess)
  "Drain every complete frame currently buffered in SESS."
  (block drain
    (loop
      (when (pg-session-closed-p sess) (return-from drain nil))
      (let ((progress (if (eq (pg-session-state sess) :startup)
                          (pg-try-startup sess)
                          (pg-try-message sess))))
        (unless progress (return-from drain nil)))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Public entry points
;;;; ---------------------------------------------------------------------------

(defun pg-handle-bytes (sess bytes)
  "Feed raw octets from the connection into SESS.  Never signals."
  (when (and sess (not (pg-session-closed-p sess)))
    (handler-case
        (progn
          (when (and bytes (> (length bytes) 0))
            (pg-session-append-input sess bytes))
          (pg-process-input sess))
      (error (e)
        ;; last-resort safety net: report the error, keep the session alive
        (ignore-errors
          (pg-out-error sess "XX000" (format nil "internal error: ~A" e))
          (unless (pg-session-closed-p sess)
            (setf (pg-session-ignore-until-sync sess) nil)
            (pg-out-ready sess))))))
  (values))
