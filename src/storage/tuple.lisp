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

(defun %emit-u8 (out b) (vector-push-extend (logand b #xff) out))
(defun %emit-u32 (out v)
  (vector-push-extend (logand v #xff) out)
  (vector-push-extend (logand (ash v -8) #xff) out)
  (vector-push-extend (logand (ash v -16) #xff) out)
  (vector-push-extend (logand (ash v -24) #xff) out))

(defun %emit-bytes (out buf start end)
  (do ((i start (1+ i)))
      ((>= i end))
    (vector-push-extend (aref buf i) out)))

(defun %emit-value (out v)
  (cond
    ((storage-null-p v) (%emit-u8 out +tv-null+))
    ((integerp v)
     (%emit-u8 out +tv-int+)
     (%emit-u32 out (logand v #xffffffff))
     (%emit-u32 out (logand (ash v -32) #xffffffff)))
    ((floatp v)
     (%emit-u8 out +tv-real+)
     (let ((bits (double-to-u64-bits (float v 1.0d0))))
       (%emit-u32 out (logand bits #xffffffff))
       (%emit-u32 out (logand (ash bits -32) #xffffffff))))
    ((stringp v)
     (let ((octets (string-to-utf8 v)))
       (%emit-u8 out +tv-text+)
       (%emit-u32 out (length octets))
       (%emit-bytes out octets 0 (length octets))))
    ((and (arrayp v) (not (stringp v)))
     (%emit-u8 out +tv-blob+)
     (%emit-u32 out (length v))
     (%emit-bytes out v 0 (length v)))
    (t (error 'sql-runtime-error
              :message (format nil "cannot encode value ~S in a tuple" v)))))

(defun encode-tuple (values)
  "Serialize a vector or list of typed VALUES into a fresh octet vector."
  (let ((out (make-array 64 :element-type '(unsigned-byte 8)
                            :fill-pointer 0 :adjustable t)))
    (if (vectorp values)
        (dotimes (i (length values))
          (%emit-value out (aref values i)))
        (dolist (v values)
          (%emit-value out v)))
    (let ((res (make-octet-vec (length out))))
      (dotimes (i (length out) res)
        (setf (aref res i) (aref out i))))))

(defun %read-u32 (buf off end)
  (when (> (+ off 4) end)
    (error 'io-error :message "truncated tuple: u32 out of bounds"))
  (u32le-ref buf off))

(defun decode-tuple (buf &optional (start 0) end)
  "Decode the tuple in BUF between START and END into a simple-vector."
  (let* ((stop (or end (length buf)))
         (pos start)
         (out (make-array 8 :fill-pointer 0 :adjustable t)))
    (loop while (< pos stop)
          do (let ((tag (aref buf pos)))
               (incf pos)
               (cond
                 ((= tag +tv-null+) (vector-push-extend :sql-null out))
                 ((= tag +tv-int+)
                  (when (> (+ pos 8) stop)
                    (error 'io-error :message "truncated tuple: i64 out of bounds"))
                  (vector-push-extend (i64le-ref buf pos) out)
                  (incf pos 8))
                 ((= tag +tv-real+)
                  (when (> (+ pos 8) stop)
                    (error 'io-error :message "truncated tuple: f64 out of bounds"))
                  (vector-push-extend (u64-bits-to-double (u64le-ref buf pos)) out)
                  (incf pos 8))
                 ((= tag +tv-text+)
                  (let* ((len (%read-u32 buf pos stop))
                         (s (+ pos 4)))
                    (when (> (+ s len) stop)
                      (error 'io-error :message "truncated tuple: text out of bounds"))
                    (vector-push-extend (utf8-to-string buf s (+ s len)) out)
                    (setq pos (+ s len))))
                 ((= tag +tv-blob+)
                  (let* ((len (%read-u32 buf pos stop))
                         (s (+ pos 4))
                         (blob (make-octet-vec len)))
                    (when (> (+ s len) stop)
                      (error 'io-error :message "truncated tuple: blob out of bounds"))
                    (replace blob buf :start1 0 :start2 s :end2 (+ s len))
                    (vector-push-extend blob out)
                    (setq pos (+ s len))))
                 (t (error 'io-error
                           :message (format nil "unknown tuple value tag ~D" tag))))))
    (let ((v (make-array (length out))))
      (dotimes (i (length out) v)
        (setf (aref v i) (aref out i))))))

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
