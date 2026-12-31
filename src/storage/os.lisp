(in-package #:asql.storage)
;;; Low-level POSIX/libc file I/O wrapper (M2)
;;;
;;; The pager needs exactly six primitives: OPEN, PREAD, PWRITE, FSYNC,
;;; FDATASYNC, FTRUNCATE and CLOSE.  Two interchangeable backends provide them:
;;;
;;;   :FD      - libc through the implementation's FFI
;;;              (arterial:foreign-open/foreign-symbol/foreign-call on Arterial,
;;;               sb-alien on SBCL).  Before it is used the conventions (string
;;;               and octet-vector argument passing) are verified by a harmless
;;;               read/write round trip on the target file; any mismatch or
;;;               error permanently disables the backend.
;;;   :STREAM  - portable ANSI CL binary file streams (always available).
;;;
;;; Callers only ever see OS-FILE handles and the OS-* functions.

(defconstant +page-size+ 4096)

(defconstant +o-rdwr+ 2)
(defconstant +o-creat+ 64)
(defconstant +o-cloexec+ #o2000000)
(defconstant +file-mode+ #o600)

(defconstant +lock-sh+ 1)
(defconstant +lock-ex+ 2)
(defconstant +lock-nb+ 4)
(defconstant +lock-un+ 8)

(defstruct (os-file (:constructor %make-os-file))
  path
  (backend :stream)
  stream
  (fd -1)
  (stage nil)                             ; reusable foreign I/O staging buffer
  (stage-len 0))

;;;; ---------------------------------------------------------------------------
;;;; Octet buffer helpers
;;;; ---------------------------------------------------------------------------

(defun octet-vec-equal (a b &optional (n 0))
  "NIL unless the N leading octets of A and B are identical."
  (dotimes (i n t)
    (unless (= (aref a i) (aref b i))
      (return-from octet-vec-equal nil))))

(defun fill-pattern (buf seed)
  "Fill BUF with a deterministic non-trivial byte pattern derived from SEED."
  (dotimes (i (length buf) buf)
    (setf (aref buf i) (logand (+ (* i 31) seed 7) #xff)))
  buf)

;;;; ---------------------------------------------------------------------------
;;;; FFI backend: dispatchers (per-implementation pieces come below)
;;;; ---------------------------------------------------------------------------

(defvar *ffi-state* :unknown)          ; :unknown | :ok | :disabled
(defvar *ffi-error* nil)

(defun %ffi-usable-p ()
  "T iff the FFI backend is compiled in and was verified on this process."
  (eq *ffi-state* :ok))

(defun %ffi-selftest (path)
  "Verify FFI argument conventions on PATH without damaging its contents.
Writes a 4 KiB pattern past EOF, reads it back, restores the file length, and
(when the file already holds a page) cross-checks page 0 against a stream read."
  (handler-case
      (let ((fd (%ffi-open path)))
        (unless (and (integerp fd) (>= fd 0))
          (return-from %ffi-selftest nil))
        (unwind-protect
             (let ((len (with-open-file (s path :direction :input
                                              :element-type '(unsigned-byte 8)
                                              :if-does-not-exist :create)
                          (or (file-length s) 0)))
                   (pat (fill-pattern (make-octet-vec +page-size+) 23))
                   (back (make-octet-vec +page-size+)))
               ;; write past EOF, read back through the same fd
               (unless (= (%ffi-pwrite fd pat len +page-size+) +page-size+)
                 (return-from %ffi-selftest nil))
               (unless (= (%ffi-pread fd back len +page-size+) +page-size+)
                 (return-from %ffi-selftest nil))
               (unless (octet-vec-equal pat back +page-size+)
                 (return-from %ffi-selftest nil))
               (unless (%ffi-ftruncate fd len)
                 (return-from %ffi-selftest nil))
               ;; cross-check against a portable stream read when data exists
               (when (>= len +page-size+)
                 (let ((sref (make-octet-vec +page-size+))
                       (fref (make-octet-vec +page-size+)))
                   (with-open-file (s path :direction :input :element-type '(unsigned-byte 8))
                     (unless (= (read-sequence sref s) +page-size+)
                       (return-from %ffi-selftest nil)))
                   (unless (= (%ffi-pread fd fref 0 +page-size+) +page-size+)
                     (return-from %ffi-selftest nil))
                   (unless (octet-vec-equal sref fref +page-size+)
                     (return-from %ffi-selftest nil))))
               t)
          (ignore-errors (%ffi-close fd))))
    (error (e) (setq *ffi-error* (format nil "~A" e)) nil)))

(defun %ffi-probe (path)
  "Enable the FFI backend when it passes its self test on PATH."
  (cond ((eq *ffi-state* :ok) t)
        ((eq *ffi-state* :disabled) nil)
        (t (if (%ffi-selftest path)
               (progn (setq *ffi-state* :ok) t)
               (progn (setq *ffi-state* :disabled) nil)))))

;;;; ---------------------------------------------------------------------------
;;;; Stream backend
;;;; ---------------------------------------------------------------------------

(defun %stream-open-file (path)
  (handler-case
      (%make-os-file :path path :backend :stream
                     :stream (open path :direction :io
                                        :element-type '(unsigned-byte 8)
                                        :if-exists :overwrite
                                        :if-does-not-exist :create))
    (error (e)
      (error 'io-error :message (format nil "cannot open ~A: ~A" path e)))))

(defun %stream-pread (f buf off n)
  (let ((s (os-file-stream f)))
    (file-position s off)
    (read-sequence buf s :start 0 :end n)))

(defun %stream-pwrite (f buf off n)
  (let ((s (os-file-stream f)))
    (file-position s off)
    (write-sequence buf s :start 0 :end n)
    (finish-output s)
    n))

(defun %stream-fsync (f)
  (finish-output (os-file-stream f))
  t)

(defun %stream-ftruncate (f len)
  "Portable truncation: zeros are appended when the file is too short.
Shrinking is a no-op (the pager's page count governs visible pages)."
  (let ((s (os-file-stream f)))
    (finish-output s)
    (let ((cur (or (file-length s) 0)))
      (when (> len cur)
        (file-position s cur)
        (let ((z (make-octet-vec (min +page-size+ (- len cur)))))
          (loop while (< cur len)
                do (let ((chunk (min (length z) (- len cur))))
                     (write-sequence z s :start 0 :end chunk)
                     (incf cur chunk))))
        (finish-output s)))
    t))

(defun %stream-close (f)
  (let ((s (os-file-stream f)))
    (when s
      (ignore-errors (finish-output s))
      (ignore-errors (close s))
      (setf (os-file-stream f) nil)))
  t)

;;;; ---------------------------------------------------------------------------
;;;; FFI backend: SBCL (sb-alien) and Arterial (arterial:foreign-call)
;;;; ---------------------------------------------------------------------------

#+sbcl
(progn
  (defun %ffi-open (path)
    (let ((fd (sb-alien:alien-funcall
               (sb-alien:extern-alien
                "open" (function sb-alien:int sb-alien:c-string sb-alien:int sb-alien:int))
               path (logior +o-rdwr+ +o-creat+ +o-cloexec+) +file-mode+)))
      (if (>= fd 0) fd nil)))

  (defun %ffi-pread (fd buf off n &optional f)
    (declare (ignore f))
    (sb-sys:with-pinned-objects (buf)
      (let ((r (sb-alien:alien-funcall
                (sb-alien:extern-alien
                 "pread" (function sb-alien:long sb-alien:int sb-alien:system-area-pointer
                                   sb-alien:long sb-alien:long))
                fd (sb-sys:vector-sap buf) n off)))
        (if (< r 0) (error 'io-error :message (format nil "pread failed (errno ~A)" r)) r))))

  (defun %ffi-pwrite (fd buf off n &optional f)
    (declare (ignore f))
    (sb-sys:with-pinned-objects (buf)
      (let ((r (sb-alien:alien-funcall
                (sb-alien:extern-alien
                 "pwrite" (function sb-alien:long sb-alien:int sb-alien:system-area-pointer
                                    sb-alien:long sb-alien:long))
                fd (sb-sys:vector-sap buf) n off)))
        (if (< r 0) (error 'io-error :message (format nil "pwrite failed (errno ~A)" r)) r))))

  (defun %ffi-fsync (fd)
    (zerop (sb-alien:alien-funcall
            (sb-alien:extern-alien "fsync" (function sb-alien:int sb-alien:int)) fd)))

  (defun %ffi-fdatasync (fd)
    (zerop (sb-alien:alien-funcall
            (sb-alien:extern-alien "fdatasync" (function sb-alien:int sb-alien:int)) fd)))

  (defun %ffi-ftruncate (fd len)
    (zerop (sb-alien:alien-funcall
            (sb-alien:extern-alien "ftruncate" (function sb-alien:int sb-alien:int sb-alien:long))
            fd len)))

  (defun %ffi-close (fd)
    (zerop (sb-alien:alien-funcall
            (sb-alien:extern-alien "close" (function sb-alien:int sb-alien:int)) fd)))

  (defun %ffi-flock (fd op)
    (zerop (sb-alien:alien-funcall
            (sb-alien:extern-alien "flock" (function sb-alien:int sb-alien:int sb-alien:int))
            fd op)))

  (defun %ffi-getpid ()
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "getpid" (function sb-alien:int)))))

#+arterial
(progn
  (defvar *libc-handle* nil)
  (defvar *libc-symbols* nil)            ; alist name -> foreign symbol
  (defvar *libc-sym-open* nil)
  (defvar *libc-sym-pread* nil)
  (defvar *libc-sym-pwrite* nil)
  (defvar *libc-sym-fsync* nil)
  (defvar *libc-sym-fdatasync* nil)
  (defvar *libc-sym-ftruncate* nil)
  (defvar *libc-sym-close* nil)
  (defvar *libc-sym-flock* nil)
  (defvar *libc-sym-getpid* nil)

  (defun %libc-symbol (name)
    (unless *libc-handle*
      (setq *libc-handle* (arterial:foreign-open)))
    (let ((hit (assoc name *libc-symbols* :test #'string=)))
      (if hit
          (cdr hit)
          (let ((sym (arterial:foreign-symbol name *libc-handle*)))
            (push (cons name sym) *libc-symbols*)
            sym))))

  (defun %ffi-open (path)
    (let ((sym (or *libc-sym-open* (setq *libc-sym-open* (%libc-symbol "open")))))
      (let ((fd (arterial:foreign-call sym :int
                                       :string path
                                       :int (logior +o-rdwr+ +o-creat+ +o-cloexec+)
                                       :int +file-mode+)))
        (if (and (integerp fd) (>= fd 0)) fd nil))))

  (defun %arterial-stage (f n)
    "A foreign buffer of at least N octets: F's reusable staging buffer when F
is an OS-FILE (grown as needed), otherwise a fresh allocation the caller frees."
    (if (null f)
        (arterial:foreign-alloc (max n 1))
        (if (>= (os-file-stage-len f) n)
            (os-file-stage f)
            (let ((newlen (max n +page-size+)))
              (when (os-file-stage f)
                (ignore-errors (arterial:foreign-free (os-file-stage f)))
                (setf (os-file-stage f) nil (os-file-stage-len f) 0))
              (let ((ptr (arterial:foreign-alloc newlen)))
                (setf (os-file-stage f) ptr
                      (os-file-stage-len f) newlen)
                ptr)))))

  (defun %arterial-unstage (f ptr)
    "Release PTR: only foreign when it was a temporary allocation (F is NIL)."
    (when (null f) (ignore-errors (arterial:foreign-free ptr))))

  (defun %ffi-pread (fd buf off n &optional f)
    (if (= n 0)
        0
        (let ((sym (or *libc-sym-pread* (setq *libc-sym-pread* (%libc-symbol "pread")))))
          (if f
              (let* ((ptr (if (>= (os-file-stage-len f) n)
                              (os-file-stage f)
                              (%arterial-stage f n)))
                     (r (arterial:foreign-call sym :long
                                               :int fd :pointer ptr :long n :long off)))
                (when (< r 0)
                  (error 'io-error :message (format nil "pread failed (errno ~A)" r)))
                (when (> r 0)
                  (arterial:foreign-read-bytes ptr buf 0 r))
                r)
              (let ((ptr (arterial:foreign-alloc (max n 1))))
                (unwind-protect
                     (let ((r (arterial:foreign-call sym :long
                                                     :int fd :pointer ptr :long n :long off)))
                       (when (< r 0)
                         (error 'io-error :message (format nil "pread failed (errno ~A)" r)))
                       (when (> r 0)
                         (arterial:foreign-read-bytes ptr buf 0 r))
                       r)
                  (ignore-errors (arterial:foreign-free ptr))))))))

  (defun %ffi-pwrite (fd buf off n &optional f)
    (if (= n 0)
        0
        (let ((sym (or *libc-sym-pwrite* (setq *libc-sym-pwrite* (%libc-symbol "pwrite")))))
          (if f
              (let ((ptr (if (>= (os-file-stage-len f) n)
                             (os-file-stage f)
                             (%arterial-stage f n))))
                (arterial:foreign-write-bytes ptr buf 0 n)
                (let ((r (arterial:foreign-call sym :long
                                                :int fd :pointer ptr :long n :long off)))
                  (when (< r 0)
                    (error 'io-error :message (format nil "pwrite failed (errno ~A)" r)))
                  r))
              (let ((ptr (arterial:foreign-alloc (max n 1))))
                (unwind-protect
                     (progn
                       (arterial:foreign-write-bytes ptr buf 0 n)
                       (let ((r (arterial:foreign-call sym :long
                                                       :int fd :pointer ptr :long n :long off)))
                         (when (< r 0)
                           (error 'io-error :message (format nil "pwrite failed (errno ~A)" r)))
                         r))
                  (ignore-errors (arterial:foreign-free ptr))))))))

  (defun %ffi-fsync (fd)
    (= 0 (arterial:foreign-call
          (or *libc-sym-fsync* (setq *libc-sym-fsync* (%libc-symbol "fsync")))
          :int :int fd)))

  (defun %ffi-fdatasync (fd)
    (= 0 (arterial:foreign-call
          (or *libc-sym-fdatasync* (setq *libc-sym-fdatasync* (%libc-symbol "fdatasync")))
          :int :int fd)))

  (defun %ffi-ftruncate (fd len)
    (= 0 (arterial:foreign-call
          (or *libc-sym-ftruncate* (setq *libc-sym-ftruncate* (%libc-symbol "ftruncate")))
          :int :int fd :long len)))

  (defun %ffi-close (fd)
    (= 0 (arterial:foreign-call
          (or *libc-sym-close* (setq *libc-sym-close* (%libc-symbol "close")))
          :int :int fd)))

  (defun %ffi-flock (fd op)
    (= 0 (arterial:foreign-call
          (or *libc-sym-flock* (setq *libc-sym-flock* (%libc-symbol "flock")))
          :int :int fd :int op)))

  (defun %ffi-getpid ()
    (arterial:foreign-call
     (or *libc-sym-getpid* (setq *libc-sym-getpid* (%libc-symbol "getpid")))
     :int)))

#-(or sbcl arterial)
(progn
  (defun %ffi-open (path) (declare (ignore path)) nil)
  (defun %ffi-pread (fd buf off n &optional f)
    (declare (ignore fd buf off n f)) (error "no ffi"))
  (defun %ffi-pwrite (fd buf off n &optional f)
    (declare (ignore fd buf off n f)) (error "no ffi"))
  (defun %ffi-fsync (fd) (declare (ignore fd)) nil)
  (defun %ffi-fdatasync (fd) (declare (ignore fd)) nil)
  (defun %ffi-ftruncate (fd len) (declare (ignore fd len)) nil)
  (defun %ffi-close (fd) (declare (ignore fd)) nil)
  (defun %ffi-flock (fd op) (declare (ignore fd op)) t)
  (defun %ffi-getpid () 0))

(defun %stage-release (f)
  "Drop F's reusable staging buffer, if the FFI backend kept one."
  #+arterial (let ((ptr (os-file-stage f)))
               (when ptr
                 (ignore-errors (arterial:foreign-free ptr)))
               (setf (os-file-stage f) nil
                     (os-file-stage-len f) 0)
               t)
  #-arterial (progn f nil))

;;;; ---------------------------------------------------------------------------
;;;; Public primitives
;;;; ---------------------------------------------------------------------------

(defun os-open (path)
  "Open (creating when absent) PATH for paged binary I/O."
  (let ((fd (when (%ffi-probe path)
              (handler-case (%ffi-open path) (error () nil)))))
    (if (and (integerp fd) (>= fd 0))
        (%make-os-file :path path :backend :fd :fd fd)
        (%stream-open-file path))))

(defun os-fd-p (f) (eq (os-file-backend f) :fd))

(defun os-pread (f buf off n)
  "Read up to N octets at OFF into BUF; return the number of octets read."
  (if (os-fd-p f)
      (%ffi-pread (os-file-fd f) buf off n f)
      (%stream-pread f buf off n)))

(defun os-pwrite (f buf off n)
  "Write the first N octets of BUF at OFF."
  (if (os-fd-p f)
      (%ffi-pwrite (os-file-fd f) buf off n f)
      (%stream-pwrite f buf off n)))

(defun os-fsync (f)
  (cond ((os-fd-p f) (%ffi-fsync (os-file-fd f)))
        (t (%stream-fsync f))))

(defun os-fdatasync (f)
  (cond ((os-fd-p f) (%ffi-fdatasync (os-file-fd f)))
        (t (%stream-fsync f))))

(defun os-ftruncate (f len)
  (cond ((os-fd-p f) (%ffi-ftruncate (os-file-fd f) len))
        (t (%stream-ftruncate f len))))

(defun os-flock (f op)
  "Apply POSIX flock(2) OP to F. Returns T on success, NIL on contention/error."
  (if (and f (eq (os-file-backend f) :fd))
      (let ((fd (os-file-fd f)))
        (if (>= fd 0)
            #+arterial
            (let ((sym *libc-sym-flock*))
              (if sym
                  (= 0 (arterial:foreign-call sym :int :int fd :int op))
                  (handler-case (%ffi-flock fd op) (error () nil))))
            #-arterial
            (handler-case (%ffi-flock fd op) (error () nil))
            nil))
      nil))

(defun os-getpid ()
  (handler-case (%ffi-getpid) (error () 0)))

(defun os-close (f)
  (when f
    (unwind-protect
         (if (os-fd-p f)
             (progn (ignore-errors (%ffi-close (os-file-fd f)))
                    (setf (os-file-fd f) -1)
                    t)
             (%stream-close f))
      (setf (os-file-fd f) -1)
      (setf (os-file-stream f) nil)
      (%stage-release f)))
  t)
