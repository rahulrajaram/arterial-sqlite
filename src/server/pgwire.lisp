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
(defparameter +pg-ssl-request+ #x04d2162f)       ; 80877103
(defparameter +pg-gssenc-request+ #x04d21630)    ; 80877104
(defparameter +pg-max-frame+ (* 16 1024 1024))   ; 16 MiB hard cap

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
(defparameter +r-parameter-description+ 116) ; 't'
(defparameter +r-no-data+ 110)               ; 'n'
(defparameter +r-portal-suspended+ 115)      ; 's'

(defparameter +oid-text+ 25)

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
  (result nil)
  (row-offset 0)
  (executed-p nil)
  (described-p nil))

(defstruct (pg-session (:constructor %make-pg-session))
  db
  ;; input accumulation buffer: simple octet vector + used length
  (inbuf (make-octet-vec 0))
  (inlen 0)
  ;; output accumulation: chunks (reverse order) + total byte count
  (outchunks nil)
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
  ;; extended-protocol error recovery: ignore everything until Sync
  (ignore-until-sync nil)
  ;; transaction error state (ReadyForQuery 'E')
  (failed-tx nil)
  (pid 0)
  (secret 0))

(defvar *pg-session-counter* 0)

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
;;;; Output emission
;;;; ---------------------------------------------------------------------------

(defun pg-out-bytes (sess vec)
  (when (> (length vec) 0)
    (push vec (pg-session-outchunks sess))
    (incf (pg-session-outtotal sess) (length vec)))
  (values))

(defun pg-out-frame (sess tag payload)
  (let* ((plen (length payload))
         (buf (make-octet-vec (+ 5 plen))))
    (setf (aref buf 0) tag)
    (u32be-set buf 1 (+ 4 plen))
    (when (> plen 0) (replace buf payload :start1 5))
    (pg-out-bytes sess buf)))

(defun pg-take-output (sess)
  "Return (and clear) all pending outbound wire bytes, or NIL when idle."
  (let ((chunks (pg-session-outchunks sess))
        (total (pg-session-outtotal sess)))
    (setf (pg-session-outchunks sess) nil
          (pg-session-outtotal sess) 0)
    (when (and chunks (> total 0))
      (let ((out (make-octet-vec total))
            (pos 0))
        (dolist (c (nreverse chunks) out)
          (replace out c :start1 pos)
          (incf pos (length c)))))))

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
  (pg-out-frame sess +r-ready-for-query+
                (make-octet-vec 1 (char-code (pg-tx-status-char sess)))))

(defun pg-note-error (sess)
  "Remember that the open transaction saw an error (ReadyForQuery 'E')."
  (when (pg-db-tx-active-p sess)
    (setf (pg-session-failed-tx sess) t))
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
  (values))

(defun pg-raise (code msg)
  (error 'asql-error :code code :message msg))

;;;; ---------------------------------------------------------------------------
;;;; Result rendering
;;;; ---------------------------------------------------------------------------

(defun pg-value-octets (v)
  "Text-format encoding of one SQL value."
  (cond ((stringp v) (string-to-utf8 v))
        ((integerp v) (string-to-utf8 (format nil "~D" v)))
        ((floatp v) (string-to-utf8 (format-sql-float v)))
        ((sql-blob-p v) (string-to-utf8 (concatenate 'string "\\x" (bytes-to-hex v))))
        (t (string-to-utf8 (format nil "~A" v)))))

(defun pg-out-row-description (sess cols)
  (let ((b (pg-new-buf)))
    (pg-buf-u16 b (length cols))
    (dolist (c cols)
      (pg-buf-cstr b (if (stringp c) c (format nil "~A" c)))
      (pg-buf-u32 b 0)            ; table oid
      (pg-buf-u16 b 0)            ; column attnum
      (pg-buf-u32 b +oid-text+)   ; type oid
      (pg-buf-u16 b -1)           ; type size (variable)
      (pg-buf-u32 b -1)           ; type modifier
      (pg-buf-u16 b 0))           ; format code: text
    (pg-out-frame sess +r-row-description+ (pg-buf->octets b))))

(defun pg-out-data-row (sess row)
  (let ((b (pg-new-buf)))
    (pg-buf-u16 b (length row))
    (dolist (v row)
      (if (sql-null-p v)
          (pg-buf-u32 b #xffffffff)              ; -1 length == NULL
          (let ((bytes (pg-value-octets v)))
            (pg-buf-u32 b (length bytes))
            (pg-buf-bytes b bytes))))
    (pg-out-frame sess +r-data-row+ (pg-buf->octets b))))

(defun pg-out-command-complete (sess tag)
  (let ((b (pg-new-buf)))
    (pg-buf-cstr b (if (and (stringp tag) (> (length tag) 0)) tag "OK"))
    (pg-out-frame sess +r-command-complete+ (pg-buf->octets b))))

(defun pg-out-empty-query (sess)
  (pg-out-frame sess +r-empty-query+ (make-octet-vec 0)))

(defun pg-out-no-data (sess)
  (pg-out-frame sess +r-no-data+ (make-octet-vec 0)))

(defun pg-out-portal-suspended (sess)
  (pg-out-frame sess +r-portal-suspended+ (make-octet-vec 0)))

(defun pg-out-parse-complete (sess)
  (pg-out-frame sess +r-parse-complete+ (make-octet-vec 0)))

(defun pg-out-bind-complete (sess)
  (pg-out-frame sess +r-bind-complete+ (make-octet-vec 0)))

(defun pg-out-close-complete (sess)
  (pg-out-frame sess +r-close-complete+ (make-octet-vec 0)))

(defun pg-out-parameter-description (sess nparams &optional oids)
  (let ((b (pg-new-buf)))
    (pg-buf-u16 b nparams)
    (dotimes (i nparams)
      (pg-buf-u32 b (or (and oids (nth i oids)) 0)))
    (pg-out-frame sess +r-parameter-description+ (pg-buf->octets b))))

(defun pg-result-tag-for (res)
  (let ((tag (and res (result-tag res))))
    (cond ((and (stringp tag) (> (length tag) 0)) tag)
          ((and res (result-columns res)) "SELECT")
          (t "OK"))))

(defun pg-emit-result (sess res)
  "Emit RowDescription/DataRow/CommandComplete for one execution result."
  (when res
    (let ((cols (result-columns res))
          (rows (result-rows res)))
      (when cols
        (pg-out-row-description sess cols)
        (dolist (r rows) (pg-out-data-row sess r)))
      (pg-out-command-complete sess (pg-result-tag-for res))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; SQL text splitting (simple-protocol multi-statement support)
;;;; ---------------------------------------------------------------------------

(defun pg-ws-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)
      (char= ch #\Newline) (char= ch #\Return) (char= ch #\Page)))

(defun pg-skip-quoted (sql i n quote)
  "Return the index just past the quoted run starting at I."
  (let ((j (1+ i)))
    (block done
      (loop while (< j n)
            do (if (char= (char sql j) quote)
                   (if (and (< (1+ j) n) (char= (char sql (1+ j)) quote))
                       (incf j 2)
                       (progn (incf j) (return-from done j)))
                   (incf j)))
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
                 (cond ((char= ch #\') (setq i (pg-skip-quoted sql i n #\')))
                       ((char= ch #\") (setq i (pg-skip-quoted sql i n #\")))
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
               (cond ((char= ch #\') (setq i (pg-skip-quoted sql i n #\')))
                     ((char= ch #\") (setq i (pg-skip-quoted sql i n #\")))
                     ((and (char= ch #\-) (< (1+ i) n) (char= (char sql (1+ i)) #\-))
                      (setq i (pg-skip-line-comment sql i n)))
                     ((and (char= ch #\/) (< (1+ i) n) (char= (char sql (1+ i)) #\*))
                      (setq i (pg-skip-block-comment sql i n)))
                     ((char= ch #\$)
                      (let ((j (1+ i))
                            (val 0)
                            (digits 0))
                        (loop while (and (< j n) (digit-char-p (char sql j)))
                              do (setq val (+ (* val 10) (digit-char-p (char sql j))))
                                 (incf digits)
                                 (incf j))
                        (when (and (> digits 0) (> val maxidx) (<= val 65535))
                          (setq maxidx val))
                        (setq i (if (> digits 0) j (1+ i)))))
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
Otherwise integer/float looking values become numbers so `col = $1' compares
numerically; everything else stays TEXT."
  (cond ((eql oid +oid-text+) s)
        ((pg-integer-text-p s)
         (handler-case (parse-integer s) (error () s)))
        ((pg-float-text-p s)
         (let ((*read-default-float-format* 'double-float))
           (handler-case (float (read-from-string s) 1.0d0) (error () s))))
        (t s)))

(defun pg-decode-param (raw fmt &optional oid)
  (cond ((or (null fmt) (zerop fmt))
         (pg-text-param->value (utf8-to-string raw) oid))
        (t (error 'sql-unsupported-error
                  :message "binary parameter format is not supported"))))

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

(defun pg-out-startup-params (sess)
  (flet ((status (k v)
           (let ((b (pg-new-buf)))
             (pg-buf-cstr b k)
             (pg-buf-cstr b v)
             (pg-out-frame sess +r-parameter-status+ (pg-buf->octets b)))))
    (status "server_version" "15.0")
    (status "server_encoding" "UTF8")
    (status "client_encoding" "UTF8")
    (status "DateStyle" "ISO, MDY")
    (status "TimeZone" "UTC")
    (status "integer_datetimes" "on")
    (status "standard_conforming_strings" "on")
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
         (setf (pg-session-closed-p sess) t)
         nil)
        ((< len plen) nil)
        (t
         (let ((code (u32be-ref buf 4)))
           (cond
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
              (setf (pg-session-closed-p sess) t)
              nil))))))))

;;;; ---------------------------------------------------------------------------
;;;; Simple query ('Q')
;;;; ---------------------------------------------------------------------------

(defun pg-handle-query (sess payload)
  (setf (pg-session-ignore-until-sync sess) nil)
  (let* ((stop (or (position 0 payload) (length payload)))
         (sql (utf8-to-string payload 0 stop))
         (stmts (pg-split-sql sql)))
    (if (null stmts)
        (progn
          (pg-out-empty-query sess)
          (pg-out-ready sess))
        (let ((db (pg-session-db sess))
              (aborted nil))
          (dolist (stmt-sql stmts)
            (unless aborted
              (let ((res (handler-case (execute-sql db stmt-sql nil)
                           (asql-error (e)
                             (pg-out-error sess (asql-error-code e) (asql-error-message e))
                             (setq aborted t)
                             nil)
                           (error (e)
                             (pg-out-error sess "XX000"
                                           (format nil "internal error: ~A" e))
                             (setq aborted t)
                             nil))))
                (when res (pg-emit-result sess res)))))
          (pg-out-ready sess))))
  (values))

;;;; ---------------------------------------------------------------------------
;;;; Extended query: Parse / Bind / Describe / Execute / Close / Sync
;;;; ---------------------------------------------------------------------------

(defun pg-handle-parse (sess payload)
  (let ((plen (length payload)))
    (multiple-value-bind (name pos) (pg-read-cstr payload 0)
      (multiple-value-bind (sql pos2) (pg-read-cstr payload pos)
        (let ((oids nil)
              (p pos2))
          (when (<= (+ p 2) plen)
            (let ((noids (u16be-ref payload p)))
              (incf p 2)
              (dotimes (i noids)
                (when (<= (+ p 4) plen)
                  (push (u32be-ref payload p) oids)
                  (incf p 4)))
              (setq oids (nreverse oids))))
          (let ((stmt (make-pg-stmt :name name
                                    :sql sql
                                    :param-count (max (pg-count-params sql) (length oids))
                                    :param-oids oids)))
            (setf (gethash name (pg-session-statements sess)) stmt)
            (pg-out-parse-complete sess))))))
  (values))

(defun pg-unknown-result-format-p (fmts)
  (dolist (f fmts nil)
    (when (and (integerp f) (/= f 0)) (return t))))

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
                       (portal nil))
                  ;; remaining: int16 nresult-formats + formats (validated)
                  (when (<= (+ pos 2) plen)
                    (let* ((nrf (u16be-ref payload pos))
                           (rf nil))
                      (incf pos 2)
                      (dotimes (i nrf)
                        (when (<= (+ pos 2) plen)
                          (push (u16be-ref payload pos) rf)
                          (incf pos 2)))
                      (when (pg-unknown-result-format-p (nreverse rf))
                        (error 'sql-unsupported-error
                               :message "binary result format is not supported"))))
                  (setq portal (make-pg-portal :name portal-name
                                               :stmt stmt
                                               :params params))
                  (setf (gethash portal-name (pg-session-portals sess)) portal)
                  (pg-out-bind-complete sess)))))))))
  (values))

(defun pg-stmt-column-names (stmt)
  "Best-effort column names for a prepared statement (SELECT only)."
  (handler-case
      (let ((stmts (asql.sql:parse-sql-all (pg-stmt-sql stmt))))
        (when (and stmts (null (cdr stmts)) (asql.sql:stmt-select-p (first stmts)))
          (let ((names nil)
                (ok t))
            (dolist (it (asql.sql:stmt-select-columns (first stmts)))
              (let ((alias (asql.sql:select-item-alias it))
                    (e (asql.sql:select-item-expr it)))
                (cond (alias (push alias names))
                      ((asql.sql:col-expr-p e) (push (asql.sql:col-expr-name e) names))
                      ((asql.sql:func-expr-p e) (push (asql.sql:func-expr-name e) names))
                      ((or (asql.sql:lit-expr-p e)
                           (asql.sql:cast-expr-p e)
                           (asql.sql:param-expr-p e))
                       (push "?column?" names))
                      (t (setq ok nil)))))
            (when (and ok (= (length names) (length (asql.sql:stmt-select-columns (first stmts)))))
              (nreverse names)))))
    (error () nil)))

(defun pg-execute-portal (sess portal)
  "Execute a portal once, caching its result for Describe/Execute."
  (unless (pg-portal-executed-p portal)
    (let* ((stmt (pg-portal-stmt portal))
           (sql (pg-stmt-sql stmt))
           (res (if (pg-sql-has-code-p sql)
                    (execute-sql-params (pg-session-db sess) sql (pg-portal-params portal))
                    :empty-query)))
      (setf (pg-portal-result portal) res
            (pg-portal-executed-p portal) t)))
  portal)

(defun pg-handle-describe (sess payload)
  (when (< (length payload) 1)
    (pg-raise "08P01" "empty Describe message"))
  (let ((kind (aref payload 0)))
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
           (let ((cols (pg-stmt-column-names stmt)))
             (if cols
                 (pg-out-row-description sess cols)
                 (pg-out-no-data sess)))))
        ((= kind 80)                    ; 'P' portal
         (let ((portal (gethash name (pg-session-portals sess))))
           (unless portal
             (pg-raise "34000" (format nil "portal \"~A\" does not exist" name)))
           (pg-execute-portal sess portal)
           (let* ((res (pg-portal-result portal))
                  (cols (and (not (eq res :empty-query)) res (result-columns res))))
             (if cols
                 (progn
                   (pg-out-row-description sess cols)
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
           (when (and cols (not (pg-portal-described-p portal)))
             (pg-out-row-description sess cols)
             (setf (pg-portal-described-p portal) t))
           (let* ((remaining (if (and rows (> offset 0))
                                 (nthcdr offset rows)
                                 rows))
                  (emitted 0)
                  (suspended nil))
             (if (> max-rows 0)
                 (loop for r in remaining
                       do (when (>= emitted max-rows)
                            (setq suspended t)
                            (return))
                          (pg-out-data-row sess r)
                          (incf emitted))
                 (dolist (r remaining)
                   (pg-out-data-row sess r)
                   (incf emitted)))
             (setf (pg-portal-row-offset portal) (+ offset emitted))
             (if suspended
                 (pg-out-portal-suspended sess)
                 (pg-out-command-complete sess (pg-result-tag-for res)))))))))
  (values))

(defun pg-handle-close (sess payload)
  (when (< (length payload) 1)
    (pg-raise "08P01" "empty Close message"))
  (let ((kind (aref payload 0)))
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
    ((pg-session-ignore-until-sync sess)
     ;; after an error in the extended protocol only Sync/Terminate matter
     (cond ((= tag +tag-sync+)
            (setf (pg-session-ignore-until-sync sess) nil)
            (pg-out-ready sess))
           ((= tag +tag-terminate+)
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
       ((= tag +tag-terminate+) (setf (pg-session-closed-p sess) t))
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
