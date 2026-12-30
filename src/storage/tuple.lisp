(in-package #:asql.storage)
;;; Typed binary tuple codec (M2)
;;;
;;; A tuple is a sequence of typed values.  Every value is encoded as a one byte
;;; type tag followed by its payload:
;;;
;;;   0  NULL                 (no payload)
;;;   1  INTEGER              signed 64-bit little-endian
;;;   2  REAL                 IEEE-754 double bits, little-endian
;;;   3  TEXT                 u32le byte length + UTF-8 octets
;;;   4  BLOB                 u32le byte length + raw octets
;;;
;;; The NULL marker in memory is the keyword :SQL-NULL (the same marker the
;;; execution engine uses); NIL is accepted as NULL on input.

(defconstant +tv-null+ 0)
(defconstant +tv-int+ 1)
(defconstant +tv-real+ 2)
(defconstant +tv-text+ 3)
(defconstant +tv-blob+ 4)

(defun storage-null-p (v) (or (null v) (eq v :sql-null)))

;;; The encoder writes straight into an exact-size octet vector (no adjustable
;;; fill-pointer staging buffer): a first pass measures the serialized length,
;;; the second pass fills the vector in place.

(defun %utf8-length (str)
  "Octets STR occupies when encoded as UTF-8 (matches %PUT-UTF8 exactly)."
  (let ((n (length str))
        (total 0))
    (dotimes (i n total)
      (let ((code (char-code (char str i))))
        (incf total (cond ((< code #x80) 1)
                          ((< code #x800) 2)
                          ((< code #x10000) 3)
                          (t 4)))))))

(defun %value-encoded-length (v)
  "Octets V occupies in a tuple: 1 tag byte plus its payload."
  (cond
    ((storage-null-p v) 1)
    ((integerp v) 9)
    ((floatp v) 9)
    ((stringp v) (+ 5 (%utf8-length v)))
    ((and (arrayp v) (not (stringp v))) (+ 5 (length v)))
    (t (error 'sql-runtime-error
              :message (format nil "cannot encode value ~S in a tuple" v)))))

(defun %put-u32 (out pos val)
  "Store VAL little-endian at OUT[POS..POS+4); returns the next free offset."
  (setf (aref out pos) (logand val #xff)
        (aref out (+ pos 1)) (logand (ash val -8) #xff)
        (aref out (+ pos 2)) (logand (ash val -16) #xff)
        (aref out (+ pos 3)) (logand (ash val -24) #xff))
  (+ pos 4))

(defun %put-u64 (out pos val)
  "Store VAL as 8 little-endian octets; returns the next free offset."
  (%put-u32 out pos (logand val #xffffffff))
  (%put-u32 out (+ pos 4) (logand (ash val -32) #xffffffff))
  (+ pos 8))

(defun %put-utf8 (out pos str)
  "Write STR as UTF-8 at OUT[POS..]; returns the next free offset."
  (let ((n (length str)))
    (dotimes (i n)
      (let ((code (char-code (char str i))))
        (cond
          ((< code #x80)
           (setf (aref out pos) code)
           (incf pos))
          ((< code #x800)
           (setf (aref out pos) (logior #xc0 (ash code -6))
                 (aref out (1+ pos)) (logior #x80 (logand code #x3f)))
           (incf pos 2))
          ((< code #x10000)
           (setf (aref out pos) (logior #xe0 (ash code -12))
                 (aref out (+ pos 1)) (logior #x80 (logand (ash code -6) #x3f))
                 (aref out (+ pos 2)) (logior #x80 (logand code #x3f)))
           (incf pos 3))
          (t
           (setf (aref out pos) (logior #xf0 (ash code -18))
                 (aref out (+ pos 1)) (logior #x80 (logand (ash code -12) #x3f))
                 (aref out (+ pos 2)) (logior #x80 (logand (ash code -6) #x3f))
                 (aref out (+ pos 3)) (logior #x80 (logand code #x3f)))
           (incf pos 4)))))
    pos))

(defun %put-value (out pos v)
  "Write V's tag and payload at OUT[POS..]; returns the next free offset."
  (cond
    ((storage-null-p v)
     (setf (aref out pos) +tv-null+)
     (1+ pos))
    ((integerp v)
     (setf (aref out pos) +tv-int+)
     (%put-u64 out (1+ pos) (logand v #xffffffffffffffff)))
    ((floatp v)
     (setf (aref out pos) +tv-real+)
     (%put-u64 out (1+ pos) (double-to-u64-bits (float v 1.0d0))))
    ((stringp v)
     ;; payload first, then backfill the u32 byte length: no second length scan
     (setf (aref out pos) +tv-text+)
     (let* ((data (+ pos 5))
            (end (%put-utf8 out data v)))
       (%put-u32 out (1+ pos) (- end data))
       end))
    ((and (arrayp v) (not (stringp v)))
     (setf (aref out pos) +tv-blob+)
     (let* ((n (length v))
            (data (%put-u32 out (1+ pos) n)))
       (dotimes (i n (+ data n))
         (setf (aref out (+ data i)) (aref v i)))))
    (t (error 'sql-runtime-error
              :message (format nil "cannot encode value ~S in a tuple" v)))))

(defun encode-tuple (values)
  "Serialize a vector or list of typed VALUES into a fresh octet vector."
  (if (vectorp values)
      (let* ((n (length values))
             (total 0)
             (out nil)
             (pos 0))
        (dotimes (i n)
          (incf total (%value-encoded-length (aref values i))))
        (setq out (make-octet-vec total))
        (dotimes (i n out)
          (setq pos (%put-value out pos (aref values i)))))
      (let ((total 0) (out nil) (pos 0))
        (dolist (v values)
          (incf total (%value-encoded-length v)))
        (setq out (make-octet-vec total))
        (dolist (v values out)
          (setq pos (%put-value out pos v))))))

(defun %read-u32 (buf off end)
  (when (> (+ off 4) end)
    (error 'io-error :message "truncated tuple: u32 out of bounds"))
  (u32le-ref buf off))

(defun decode-tuple (buf &optional (start 0) end)
  "Decode the tuple in BUF between START and END into a simple-vector.
Values are collected on a list in one pass and then written, back to front,
into an exact-size simple-vector: no adjustable fill-pointer staging buffer."
  (let ((stop (or end (length buf)))
        (pos start)
        (acc nil)
        (n 0))
    (loop while (< pos stop)
          do (let ((tag (aref buf pos)))
               (incf pos)
               (cond
                 ((= tag +tv-null+)
                  (push :sql-null acc)
                  (incf n))
                 ((= tag +tv-int+)
                  (when (> (+ pos 8) stop)
                    (error 'io-error :message "truncated tuple: i64 out of bounds"))
                  (push (i64le-ref buf pos) acc)
                  (incf n)
                  (incf pos 8))
                 ((= tag +tv-real+)
                  (when (> (+ pos 8) stop)
                    (error 'io-error :message "truncated tuple: f64 out of bounds"))
                  (push (u64-bits-to-double (u64le-ref buf pos)) acc)
                  (incf n)
                  (incf pos 8))
                 ((= tag +tv-text+)
                  (let* ((len (%read-u32 buf pos stop))
                         (s (+ pos 4)))
                    (when (> (+ s len) stop)
                      (error 'io-error :message "truncated tuple: text out of bounds"))
                    (push (utf8-to-string buf s (+ s len)) acc)
                    (incf n)
                    (setq pos (+ s len))))
                 ((= tag +tv-blob+)
                  (let* ((len (%read-u32 buf pos stop))
                         (s (+ pos 4)))
                    (when (> (+ s len) stop)
                      (error 'io-error :message "truncated tuple: blob out of bounds"))
                    (let ((blob (make-octet-vec len)))
                      (replace blob buf :start1 0 :start2 s :end2 (+ s len))
                      (push blob acc)
                      (incf n))
                    (setq pos (+ s len))))
                 (t (error 'io-error
                           :message (format nil "unknown tuple value tag ~D" tag))))))
    (let ((v (make-array n))
          (i (1- n)))
      (dolist (x acc v)
        (setf (aref v i) x)
        (decf i)))))

;;;; ---------------------------------------------------------------------------
;;;; Total ordering of stored values (NULL < numeric < TEXT < BLOB)
;;;; ---------------------------------------------------------------------------

(defun %storage-value-rank (v)
  (cond ((storage-null-p v) 0)
        ((numberp v) 1)
        ((stringp v) 2)
        ((arrayp v) 3)
        (t 4)))

(defun %octet-compare (a b)
  (let ((la (length a))
        (lb (length b))
        (n (min (length a) (length b))))
    (dotimes (i n (cond ((< la lb) -1) ((> la lb) 1) (t 0)))
      (cond ((< (aref a i) (aref b i)) (return-from %octet-compare -1))
            ((> (aref a i) (aref b i)) (return-from %octet-compare 1))))))

(defun storage-value-compare (a b)
  "Total order over stored values: -1, 0 or 1."
  (let ((ra (%storage-value-rank a))
        (rb (%storage-value-rank b)))
    (cond ((< ra rb) -1)
          ((> ra rb) 1)
          ((= ra 0) 0)
          ((= ra 1) (cond ((< a b) -1) ((> a b) 1) (t 0)))
          ((= ra 2) (cond ((string< a b) -1) ((string> a b) 1) (t 0)))
          ((= ra 3) (%octet-compare a b))
          (t 0))))

(defun key-compare (a b)
  "Lexicographic comparison of two key value vectors (NULL sorts lowest)."
  (let* ((na (length a))
         (nb (length b))
         (n (min na nb)))
    (dotimes (i n 0)
      (let ((c (storage-value-compare (aref a i) (aref b i))))
        (unless (zerop c)
          (return-from key-compare c))))))
