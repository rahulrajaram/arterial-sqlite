(in-package #:asql.storage)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(pager-read-page-copy
            pager-set-snapshot-frames
            pager-read-snapshot-page)))
;;; 4 KiB page file & buffer pool (M2)
;;;
;;; Page 0 is the meta header:
;;;   0..7  magic "ASQLDB01"   8..11  format version
;;;  12..15 page count        16..19  catalog root page
;;;  20..23 free-list head    24..27  CRC32 over octets 0..23
;;;
;;; Every other page starts with a 16 byte header shared by heap, B+tree and
;;; catalog pages:
;;;   0  type (u8)    1  flags (u8)   2  slot count (u16le)
;;;   4  next page (u32le)            8  free-start (u16le)
;;;  10  free-end (u16le)            12  extra (u32le)
;;; Slots live at offset 16 (4 octets each: offset u16le, length u16le) and grow
;;; upward; cell payloads grow downward from the end of the page.

(defconstant +pt-heap+ 1)
(defconstant +pt-btree-leaf+ 2)
(defconstant +pt-btree-internal+ 3)
(defconstant +pt-catalog+ 4)
(defconstant +pt-free+ 5)

(defconstant +meta-magic+ "ASQLDB01")
(defconstant +format-version+ 1)

(defconstant +page-header-size+ 16)
(defconstant +slot-size+ 4)

;;;; ---------------------------------------------------------------------------
;;;; Page header & slotted-page primitives
;;;; ---------------------------------------------------------------------------

(defun page-type (buf) (aref buf 0))
(defun page-set-type (buf v) (setf (aref buf 0) v))

(defun page-nslots (buf) (+ (aref buf 2) (* (aref buf 3) 256)))
(defun page-set-nslots (buf v) (u16le-set buf 2 v))
(defun page-next (buf) (u32le-ref buf 4))
(defun page-set-next (buf v) (u32le-set buf 4 v))
(defun page-free-start (buf) (+ (aref buf 8) (* (aref buf 9) 256)))
(defun page-set-free-start (buf v) (u16le-set buf 8 v))
(defun page-free-end (buf) (+ (aref buf 10) (* (aref buf 11) 256)))
(defun page-set-free-end (buf v) (u16le-set buf 10 v))
(defun page-extra (buf) (u32le-ref buf 12))
(defun page-set-extra (buf v) (u32le-set buf 12 v))

#+arterial
(defvar *pager-copy-buf* nil)
#+arterial
(defvar *pager-cmp-buf-a* nil)
#+arterial
(defvar *pager-cmp-buf-b* nil)
#+arterial
(defvar *libc-sym-memcmp* nil)

#+arterial
(defun %pager-copy-buf ()
  (or *pager-copy-buf*
      (setq *pager-copy-buf* (arterial:foreign-alloc +page-size+))))

#+arterial
(defun %pager-cmp-buf-a ()
  (or *pager-cmp-buf-a*
      (setq *pager-cmp-buf-a* (arterial:foreign-alloc +page-size+))))

#+arterial
(defun %pager-cmp-buf-b ()
  (or *pager-cmp-buf-b*
      (setq *pager-cmp-buf-b* (arterial:foreign-alloc +page-size+))))

#+arterial
(defun %pager-memcmp-sym ()
  (or *libc-sym-memcmp*
      (setq *libc-sym-memcmp* (%libc-symbol "memcmp"))))

(defun %copy-octets (dst s1 src s2 n)
  "Copy N octets from SRC[S2..S2+N) into distinct DST[S1..S1+N)."
  #+arterial
  (when (>= n 64)
    (let ((buf (%pager-copy-buf)))
      (if (<= n +page-size+)
          (progn
            (arterial:foreign-write-bytes buf src s2 (+ s2 n))
            (arterial:foreign-read-bytes buf dst s1 (+ s1 n)))
          (let ((off 0))
            (loop while (< off n) do
              (let ((chunk (min (- n off) +page-size+)))
                (arterial:foreign-write-bytes buf src (+ s2 off) (+ s2 off chunk))
                (arterial:foreign-read-bytes buf dst (+ s1 off) (+ s1 off chunk))
                (incf off chunk)))))
      (return-from %copy-octets dst)))
  (let ((i 0)
        (lim (- n 3)))
    (do () ((>= i lim))
      (let ((d (+ s1 i))
            (s (+ s2 i)))
        (setf (aref dst d) (aref src s)
              (aref dst (+ d 1)) (aref src (+ s 1))
              (aref dst (+ d 2)) (aref src (+ s 2))
              (aref dst (+ d 3)) (aref src (+ s 3))))
      (incf i 4))
    (do () ((>= i n) dst)
      (setf (aref dst (+ s1 i)) (aref src (+ s2 i)))
      (incf i))))

(defun page-init (buf ptype)
  "Wipe BUF and lay down an empty slotted page of PTYPE."
  (fill buf 0)
  (page-set-type buf ptype)
  (page-set-nslots buf 0)
  (page-set-next buf 0)
  (page-set-free-start buf +page-header-size+)
  (page-set-free-end buf +page-size+)
  (page-set-extra buf 0)
  buf)

(defun page-slot-offset (buf i)
  (let ((off (+ +page-header-size+ (* i 4))))
    (+ (aref buf off) (* (aref buf (1+ off)) 256))))
(defun page-slot-length (buf i)
  (let ((off (+ +page-header-size+ (* i 4) 2)))
    (+ (aref buf off) (* (aref buf (1+ off)) 256))))

(defun page-set-slot (buf i off len)
  (u16le-set buf (+ +page-header-size+ (* +slot-size+ i)) off)
  (u16le-set buf (+ +page-header-size+ (* +slot-size+ i) 2) len)
  (values))

(defun page-live-slot-p (buf i)
  (> (page-slot-length buf i) 0))

(defun page-cell-bytes (buf i)
  "A fresh octet vector holding slot I's payload, or NIL for a dead slot."
  (let ((len (page-slot-length buf i)))
    (when (> len 0)
      (let ((out (make-octet-vec len))
            (off (page-slot-offset buf i)))
        (%copy-octets out 0 buf off len)))))

(defun page-free-bytes (buf)
  (- (page-free-end buf) (page-free-start buf)))

(defun page-compact (buf)
  "Reclaim holes left by deleted or relocated cells, preserving slot indices."
  (let* ((n (page-nslots buf))
         (tmp (make-octet-vec +page-size+))
         (pos 0)
         (locs (make-array n :initial-element nil)))
    (dotimes (i n)
      (let ((len (page-slot-length buf i)))
        (when (> len 0)
          (let ((off (page-slot-offset buf i)))
            (%copy-octets tmp pos buf off len)
            (setf (aref locs i) (cons pos len))
            (incf pos len)))))
    (let ((end +page-size+))
      (dotimes (i n)
        (let ((loc (aref locs i)))
          (if (null loc)
              (page-set-slot buf i 0 0)
              (let ((off (car loc))
                    (len (cdr loc)))
                (decf end len)
                (%copy-octets buf end tmp off len)
                (page-set-slot buf i end len)))))
      (page-set-free-end buf end)
      (page-set-free-start buf (+ +page-header-size+ (* +slot-size+ n)))))
  buf)

(defun page-insert-cell (buf data len)
  "Append a new slot pointing at LEN octets of DATA; NIL when the page is full."
  (let ((n (page-nslots buf))
        (need (+ +slot-size+ len)))
    (when (> need (page-free-bytes buf))
      ;; Avoid allocating a compaction scratch buffer if even reclaiming every
      ;; hole cannot fit the new slot + payload.
      (let ((live 0))
        (dotimes (i n)
          (incf live (page-slot-length buf i)))
        (when (< (- +page-size+ (+ +page-header-size+ (* +slot-size+ n) live)) need)
          (return-from page-insert-cell nil)))
      (page-compact buf))
    (when (< (page-free-bytes buf) need)
      (return-from page-insert-cell nil))
    (let ((end (- (page-free-end buf) len)))
      (%copy-octets buf end data 0 len)
      (page-set-slot buf n end len)
      (page-set-nslots buf (1+ n))
      (page-set-free-end buf end)
      (page-set-free-start buf (+ +page-header-size+ (* +slot-size+ (1+ n))))
      n)))

(defun page-delete-cell (buf i)
  "Mark slot I dead (its bytes are reclaimed by the next compaction)."
  (page-set-slot buf i 0 0)
  t)

(defun page-replace-cell (buf i data len)
  "Overwrite slot I's payload; NIL when the new payload does not fit that slot."
  (let ((old (page-slot-length buf i)))
    (when (zerop old)
      (return-from page-replace-cell nil))
    (if (<= len old)
        (let ((off (page-slot-offset buf i)))
          (%copy-octets buf off data 0 len)
          (page-set-slot buf i off len)
          t)
        nil)))

;;;; ---------------------------------------------------------------------------
;;;; Buffer pool
;;;; ---------------------------------------------------------------------------

(defstruct bframe
  (page-id nil)
  (data nil)
  (dirty nil)
  (pin 0)
  (ref 0))

(defstruct (pager (:conc-name pg-) (:constructor %make-pager))
  file                                  ; os-file handle (NIL = memory only)
  (capacity 256)
  (n-pages 1)
  (catalog-root 0)
  (free-head 0)
  frames                                ; simple-vector of frames (or NIL)
  table                                 ; page-id -> frame
  (clock 0)
  (meta-dirty nil)
  staging                               ; NIL = write-through; hash = current-tx WAL staging
  committed-staging                     ; hash = committed-but-uncheckpointed WAL images
  (snapshot-frames nil)                 ; optional hash: page-id -> pinned 4 KiB snapshot image
  (disk-n-pages 0)                      ; high-water mark of pages known to exist on disk
  cmp-buf                               ; reusable 4 KiB scratch buffer for disk comparisons
  (dirty-since-commit-pid nil)          ; NIL, single integer pid, or :MANY
  (dirty-since-commit nil)              ; hash-table of pids flushed since last commit (when :MANY)
  (staging-last-pid nil)                ; single-entry cache for pg-staging (NIL if unset/stale)
  (staging-last-img nil))               ; image corresponding to staging-last-pid

(defun %pager-mark-dirty-since-commit (p pid)
  (let ((dp (pg-dirty-since-commit-pid p)))
    (cond
      ((null dp)
       (setf (pg-dirty-since-commit-pid p) pid))
      ((eql dp pid) nil)
      ((eq dp :many)
       (setf (gethash pid (pg-dirty-since-commit p)) t))
      (t
       (let ((ht (or (pg-dirty-since-commit p)
                     (setf (pg-dirty-since-commit p) (make-hash-table :test 'eql)))))
         (setf (gethash dp ht) t
               (gethash pid ht) t
               (pg-dirty-since-commit-pid p) :many))))))

(defun %pager-dirty-since-commit-p (p pid)
  (let ((dp (pg-dirty-since-commit-pid p)))
    (cond
      ((null dp) nil)
      ((eq dp :many)
       (let ((ht (pg-dirty-since-commit p)))
         (and ht (gethash pid ht) t)))
      (t (eql dp pid)))))

(defun %pager-clear-dirty-since-commit (p)
  (let ((dp (pg-dirty-since-commit-pid p)))
    (when (eq dp :many)
      (let ((ht (pg-dirty-since-commit p)))
        (when ht (clrhash ht))))
    (setf (pg-dirty-since-commit-pid p) nil
          (pg-staging-last-pid p) nil
          (pg-staging-last-img p) nil)))

(defun %magic-ok-p (buf)
  (dotimes (i 8 t)
    (unless (= (aref buf i) (char-code (char +meta-magic+ i)))
      (return-from %magic-ok-p nil))))

(defun %meta-image (p)
  "The 4 KiB meta page (page 0) describing P."
  (let ((buf (make-octet-vec +page-size+)))
    (dotimes (i 8) (setf (aref buf i) (char-code (char +meta-magic+ i))))
    (u32le-set buf 8 +format-version+)
    (u32le-set buf 12 (pg-n-pages p))
    (u32le-set buf 16 (pg-catalog-root p))
    (u32le-set buf 20 (pg-free-head p))
    (u32le-set buf 24 (crc32 buf 0 24))
    buf))

(defun %pager-write-meta (p)
  (when (pg-file p)
    (let ((buf (%meta-image p))
          (tab (pg-staging p)))
      (if tab
          ;; BUF is freshly allocated by %META-IMAGE and unshared, so stage it
          ;; directly without allocating and copying a second 4 KiB vector.
          (progn
            (setf (gethash 0 tab) buf)
            (setf (pg-staging-last-pid p) nil
                  (pg-staging-last-img p) nil))
          (progn
            (os-pwrite (pg-file p) buf 0 +page-size+)
            (when (zerop (pg-disk-n-pages p))
              (setf (pg-disk-n-pages p) 1)))))
    (setf (pg-meta-dirty p) nil))
  t)

(defun %pager-load-meta (p)
  (let ((buf (make-octet-vec +page-size+))
        (f (pg-file p))
        (got 0))
    (setq got (os-pread f buf 0 +page-size+))
    (cond
      ((or (< got 28) (not (%magic-ok-p buf)))
       ;; Fresh (or still unused) database file: lay down an empty meta page.
       (setf (pg-n-pages p) 1
             (pg-catalog-root p) 0
             (pg-free-head p) 0)
       (%pager-write-meta p))
      (t
       (let ((ver (u32le-ref buf 8))
             (crc (u32le-ref buf 24))
             (want (crc32 buf 0 24)))
         (unless (= ver +format-version+)
           (error 'io-error
                  :message (format nil "unsupported database format version ~D" ver)))
         (unless (= crc want)
           (error 'io-error
                  :message (format nil "meta page CRC32 mismatch (stored ~8,'0X, computed ~8,'0X)"
                                   crc want)))
         (setf (pg-n-pages p) (max 1 (u32le-ref buf 12))
               (pg-catalog-root p) (u32le-ref buf 16)
               (pg-free-head p) (u32le-ref buf 20)
               (pg-disk-n-pages p) (pg-n-pages p))))))
  p)

(defun open-pager (path &key (buffer-pages 256))
  "Open the paged database file at PATH (created when absent)."
  (let* ((cap (max 4 buffer-pages))
         (p (%make-pager :capacity cap
                         :frames (make-array cap :initial-element nil)
                         :table (make-hash-table :test 'eql))))
    (setf (pg-file p) (os-open path))
    (%pager-load-meta p)
    p))

(defun %pager-flush-frame (p f)
  (let ((pid (bframe-page-id f)))
    (when (and pid (bframe-dirty f) (< pid (pg-n-pages p)))
      (when (pg-file p)
        (if (pg-staging p)
            (pager-stage-page p pid (bframe-data f))
            (progn
              (os-pwrite (pg-file p) (bframe-data f) (* pid +page-size+) +page-size+)
              (when (>= pid (pg-disk-n-pages p))
                (setf (pg-disk-n-pages p) (1+ pid))))))
      (setf (bframe-dirty f) nil)))
  (values))

(defun %pager-load-frame (p f)
  (let* ((data (bframe-data f))
         (pid (bframe-page-id f))
         (staged (or (and (pg-staging p) (gethash pid (pg-staging p)))
                     (and (pg-committed-staging p) (gethash pid (pg-committed-staging p)))))
         (n 0))
    (if staged
        (%copy-octets data 0 staged 0 +page-size+)
        (progn
          (when (pg-file p)
            (setq n (os-pread (pg-file p) data (* pid +page-size+) +page-size+)))
          (when (< n +page-size+)
            (fill data 0 :start (max 0 n) :end +page-size+)))))
  (values))

(defun %pager-take-frame (p)
  "Find a slot for a new page: a free slot, or a clock eviction victim."
  (let* ((frames (pg-frames p))
         (cap (length frames)))
    (dotimes (i cap)
      (when (null (aref frames i))
        (let ((f (make-bframe :data (make-octet-vec +page-size+))))
          (setf (aref frames i) f)
          (return-from %pager-take-frame f))))
    (dotimes (sweep (* 4 cap))
      (let* ((i (pg-clock p))
             (f (aref frames i)))
        (setf (pg-clock p) (mod (1+ i) cap))
        (cond
          ((> (bframe-pin f) 0) nil)
          ((> (bframe-ref f) 0) (setf (bframe-ref f) 0))
          (t
           (%pager-flush-frame p f)
           (when (bframe-page-id f)
             (remhash (bframe-page-id f) (pg-table p)))
           (setf (bframe-page-id f) nil (bframe-dirty f) nil
                 (bframe-pin f) 0 (bframe-ref f) 0)
           (return-from %pager-take-frame f)))))
    (error 'sql-runtime-error
           :message (format nil "buffer pool exhausted (~D frames all pinned)" cap))))

(defun pager-pin-frame (p pid)
  "Pin and return the buffer frame holding page PID."
  (let ((f (gethash pid (pg-table p))))
    (when f
      (setf (bframe-pin f) (1+ (bframe-pin f))
            (bframe-ref f) 1)
      (return-from pager-pin-frame f))
    (let ((nf (%pager-take-frame p))
          (ok nil))
      (unwind-protect
           (progn
             (setf (bframe-page-id nf) pid
                   (bframe-dirty nf) nil
                   (bframe-pin nf) 1
                   (bframe-ref nf) 1)
             (setf (gethash pid (pg-table p)) nf)
             (%pager-load-frame p nf)
             (setq ok t))
        (unless ok
          (remhash pid (pg-table p))
          (setf (bframe-page-id nf) nil (bframe-dirty nf) nil
                (bframe-pin nf) 0 (bframe-ref nf) 0)))
      nf)))

(defun pager-unpin-frame (p f)
  (when (and f (> (bframe-pin f) 0))
    (decf (bframe-pin f)))
  (values))

(defun pager-page-data (p pid)
  "Pinned, writable page buffer for PID (call PAGER-UNPIN-FRAME when done)."
  (when (or (null pid) (not (integerp pid)) (<= pid 0))
    (error 'sql-runtime-error :message (format nil "invalid page id ~S" pid)))
  (bframe-data (pager-pin-frame p pid)))

(defun pager-mark-dirty (f) (setf (bframe-dirty f) t) f)

;;;; ---------------------------------------------------------------------------
;;;; Write-ahead staging (M3)
;;;; ---------------------------------------------------------------------------
;;;
;;; When a WAL is attached the pager stops writing pages straight to the data
;;; file: flushed frames are copied into a staging table instead, so the
;;; transaction layer can log them (PAGE_BEFORE/PAGE_AFTER + COMMIT, fsynced)
;;; before any of them reaches the file.  Frame reads consult the staging table
;;; first, so buffer-pool eviction stays correct while writes are deferred.

(defun pager-enable-wal (p)
  "Route every page write through the write-back staging table."
  (unless (pg-staging p)
    (setf (pg-staging p) (make-hash-table :test 'eql)))
  (unless (pg-committed-staging p)
    (setf (pg-committed-staging p) (make-hash-table :test 'eql)))
  p)

(defun pager-wal-active-p (p) (and (pg-staging p) t))

(defun pager-wal-off (p)
  "Back to write-through (used once the last commit has been checkpointed)."
  (setf (pg-staging p) nil
        (pg-committed-staging p) nil)
  (%pager-clear-dirty-since-commit p)
  p)

(defun pager-stage-page (p pid data)
  "Remember DATA as the pending new image of page PID."
  (let ((tab (pg-staging p)))
    (when tab
      (let* ((n (min (length data) +page-size+))
             (copy (gethash pid tab)))
        (cond (copy
               (%copy-octets copy 0 data 0 n)
               (when (< n +page-size+)
                 (fill copy 0 :start n :end +page-size+)))
              (t
               (setq copy (make-octet-vec +page-size+))
               (%copy-octets copy 0 data 0 n)
               (setf (gethash pid tab) copy)))
        (%pager-mark-dirty-since-commit p pid)
        (if (eql (hash-table-count tab) 1)
            (setf (pg-staging-last-pid p) pid
                  (pg-staging-last-img p) copy)
            (setf (pg-staging-last-pid p) nil
                  (pg-staging-last-img p) nil)))))
  pid)

(defun pager-clear-pending (p)
  "Forget every uncommitted staged page image."
  (when (pg-staging p)
    (clrhash (pg-staging p)))
  (%pager-clear-dirty-since-commit p)
  p)

(defun pager-clear-all-pending (p)
  "Forget every staged and committed-uncheckpointed page image (all are durable in the data file)."
  (when (pg-staging p)
    (clrhash (pg-staging p)))
  (when (pg-committed-staging p)
    (clrhash (pg-committed-staging p)))
  (%pager-clear-dirty-since-commit p)
  p)

(defun pager-commit-staging (p)
  "Promote current-tx staged images into committed-staging (durable in WAL, not yet checkpointed)."
  (let ((tab (pg-staging p))
        (ctab (pg-committed-staging p)))
    (when (and tab ctab (> (hash-table-count tab) 0))
      (let ((lpid (pg-staging-last-pid p)))
        (if (and lpid (eql (hash-table-count tab) 1))
            (setf (gethash lpid ctab) (pg-staging-last-img p))
            (maphash (lambda (pid img)
                       (setf (gethash pid ctab) img))
                     tab)))
      (clrhash tab)))
  (%pager-clear-dirty-since-commit p)
  p)

(defun pager-has-pending-p (p)
  "T when any staged or committed-uncheckpointed page image awaits checkpoint."
  (or (and (pg-staging p) (> (hash-table-count (pg-staging p)) 0))
      (and (pg-committed-staging p) (> (hash-table-count (pg-committed-staging p)) 0))))

(defun pager-pending-pages (p)
  "The current-tx staged page images as an ascending list of (page-id . octets)."
  (let ((tab (pg-staging p))
        (ids nil))
    (when tab
      (maphash (lambda (k v) (declare (ignore v)) (push k ids)) tab)
      (mapcar (lambda (id) (cons id (gethash id tab))) (sort ids #'<)))))

(defun pager-all-pending-pages (p)
  "All committed-uncheckpointed plus current-tx staged pages, ascending by page-id."
  (let ((tab (pg-staging p))
        (ctab (pg-committed-staging p))
        (merged (make-hash-table :test 'eql))
        (ids nil))
    (when ctab
      (maphash (lambda (k v) (setf (gethash k merged) v)) ctab))
    (when tab
      (maphash (lambda (k v) (setf (gethash k merged) v)) tab))
    (maphash (lambda (k v) (declare (ignore v)) (push k ids)) merged)
    (mapcar (lambda (id) (cons id (gethash id merged))) (sort ids #'<))))

(defun pager-disk-image (p pid)
  "A fresh copy of page PID as it currently sits in the data file."
  (let ((buf (make-octet-vec +page-size+)))
    (when (pg-file p)
      (os-pread (pg-file p) buf (* pid +page-size+) +page-size+))
    buf))

(defun pager-write-disk-image (p pid data)
  "Write DATA at page PID straight to the data file, bypassing the pool."
  (when (pg-file p)
    (os-pwrite (pg-file p) data (* pid +page-size+) +page-size+)
    (when (>= pid (pg-disk-n-pages p))
      (setf (pg-disk-n-pages p) (1+ pid))))
  pid)

;;;; ---------------------------------------------------------------------------
;;;; Dirty-page filtering (M3 commit optimisation)
;;;; ---------------------------------------------------------------------------
;;;
;;; A staged image only matters when it differs from the byte image already in
;;; the data file.  PAGER-CHANGED-PAGES compares the two and forgets every
;;; identical staging entry, so a commit logs (and CRC32s, and rewrites) only
;;; the pages that really changed.  A page past the end of the file reads back
;;; as zeros, so allocating a fresh page that ends up all zeros is a change
;;; only when its content is non-zero.

(defun page-image-equal-p (a b)
  "T when the page images A and B hold identical octets."
  (cond
    ((eq a b) (and a t))
    ((or (null a) (null b)) nil)
    (t (let ((len (length a)))
         (unless (= len (length b))
           (return-from page-image-equal-p nil))
         #+arterial
         (when (and (>= len 64) (<= len +page-size+))
           (let ((pa (%pager-cmp-buf-a))
                 (pb (%pager-cmp-buf-b))
                 (msym (%pager-memcmp-sym)))
             (when msym
               (arterial:foreign-write-bytes pa a 0 len)
               (arterial:foreign-write-bytes pb b 0 len)
               (return-from page-image-equal-p
                 (= 0 (arterial:foreign-call msym :int
                                             :pointer pa
                                             :pointer pb
                                             :long len))))))
         (let ((i 0)
               (lim (- len 3)))
           (do () ((>= i lim))
             (unless (and (= (aref a i) (aref b i))
                          (= (aref a (+ i 1)) (aref b (+ i 1)))
                          (= (aref a (+ i 2)) (aref b (+ i 2)))
                          (= (aref a (+ i 3)) (aref b (+ i 3))))
               (return-from page-image-equal-p nil))
             (incf i 4))
           (do () ((>= i len) t)
             (unless (= (aref a i) (aref b i))
               (return-from page-image-equal-p nil))
             (incf i)))))))

(defun pager-image-durable-p (p pid image)
  "T when IMAGE is already exactly what page PID holds in the data file."
  (page-image-equal-p (pager-disk-image p pid) image))

(defun pager-unstage-page (p pid)
  "Forget the staged image of page PID: it adds nothing to the data file."
  (let ((tab (pg-staging p)))
    (when tab (remhash pid tab)))
  (when (eql (pg-staging-last-pid p) pid)
    (setf (pg-staging-last-pid p) nil
          (pg-staging-last-img p) nil))
  (let ((dp (pg-dirty-since-commit-pid p)))
    (cond ((eql dp pid)
           (setf (pg-dirty-since-commit-pid p) nil))
          ((eq dp :many)
           (let ((ht (pg-dirty-since-commit p)))
             (when ht (remhash pid ht))))))
  pid)

(defun pager-changed-pages (p)
  "The current-tx staged page images that really differ from the committed
baseline (committed-staging when uncheckpointed, otherwise the data file),
ascending by page id, as (page-id before-image after-image).  Staged images
identical to the baseline are dropped from staging so an unchanged page is
never logged, never CRC32'd and never rewritten to disk."
  (let ((tab (pg-staging p)))
    (when (or (null tab) (zerop (hash-table-count tab)))
      (return-from pager-changed-pages nil))
    (let ((ctab (pg-committed-staging p))
          (ids nil)
          (out nil))
      (maphash (lambda (k v) (declare (ignore v)) (push k ids)) tab)
      (dolist (pid (sort ids #'<) (nreverse out))
        (let* ((new (gethash pid tab))
               (old (or (and ctab (gethash pid ctab))
                        (pager-disk-image p pid))))
          (if (page-image-equal-p old new)
              (remhash pid tab)
              (push (list pid old new) out)))))))

(defun %page-all-zero-p (buf)
  "T when every octet of BUF is zero."
  (let* ((len (length buf))
         (i 0)
         (lim (- len 3)))
    (do () ((>= i lim))
      (unless (and (zerop (aref buf i))
                   (zerop (aref buf (+ i 1)))
                   (zerop (aref buf (+ i 2)))
                   (zerop (aref buf (+ i 3))))
        (return-from %page-all-zero-p nil))
      (incf i 4))
    (do () ((>= i len) t)
      (unless (zerop (aref buf i))
        (return-from %page-all-zero-p nil))
      (incf i))))

(defun %pager-cmp-disk-equal-p (p pid new)
  "T when page PID on disk holds identical octets to NEW, reusing P's single
4 KiB scratch buffer so no per-page before-image vector is allocated."
  #+arterial
  (let ((f (pg-file p)))
    (when (and f (os-fd-p f) (= (length new) +page-size+))
      (let* ((msym (%pager-memcmp-sym))
             (psym (or *libc-sym-pread* (setq *libc-sym-pread* (%libc-symbol "pread")))))
        (when (and msym psym)
          (let* ((pa (%pager-cmp-buf-a))
                 (pb (%pager-cmp-buf-b))
                 (r (arterial:foreign-call psym :long
                                           :int (os-file-fd f)
                                           :pointer pa
                                           :long +page-size+
                                           :long (* pid +page-size+))))
            (when (< r 0)
              (error 'io-error :message (format nil "pread failed (errno ~A)" r)))
            (when (= r +page-size+)
              (arterial:foreign-write-bytes pb new 0 +page-size+)
              (return-from %pager-cmp-disk-equal-p
                (= 0 (arterial:foreign-call msym :int
                                            :pointer pa
                                            :pointer pb
                                            :long +page-size+)))))))))
  (let ((buf (pg-cmp-buf p)))
    (unless buf
      (setq buf (make-octet-vec +page-size+))
      (setf (pg-cmp-buf p) buf))
    (let ((n (if (pg-file p)
                 (os-pread (pg-file p) buf (* pid +page-size+) +page-size+)
                 0)))
      (when (< n +page-size+)
        (fill buf 0 :start (max 0 n) :end +page-size+)))
    (page-image-equal-p buf new)))

(defun pager-changed-after-images (p)
  "Like PAGER-CHANGED-PAGES, but returns (page-id . after-image) pairs without
allocating per-page before-image vectors.  Uses a single reusable 4 KiB scratch
buffer for disk comparisons and skips disk reads for pages past the on-disk
high-water mark (PG-DISK-N-PAGES)."
  (let ((tab (pg-staging p)))
    (when (or (null tab) (zerop (hash-table-count tab)))
      (return-from pager-changed-after-images nil))
    (let ((ctab (pg-committed-staging p))
          (disk-n (pg-disk-n-pages p)))
      (when (= (hash-table-count tab) 1)
        (let ((only-pid (pg-staging-last-pid p))
              (only-new (pg-staging-last-img p)))
          (unless only-pid
            (maphash (lambda (k v) (setq only-pid k only-new v)) tab))
          ;; Fast path: frames flushed via %pager-flush-frame/pager-stage-page
          ;; since the last commit are known dirty — skip the 4 KiB memcmp/pread.
          (when (%pager-dirty-since-commit-p p only-pid)
            (return-from pager-changed-after-images (list (cons only-pid only-new))))
          (let* ((cimg (and ctab (gethash only-pid ctab)))
                 (same (cond
                         (cimg (page-image-equal-p cimg only-new))
                         ((>= only-pid disk-n) (%page-all-zero-p only-new))
                         (t (%pager-cmp-disk-equal-p p only-pid only-new)))))
            (if same
                (progn (remhash only-pid tab)
                       (when (eql (pg-staging-last-pid p) only-pid)
                         (setf (pg-staging-last-pid p) nil
                               (pg-staging-last-img p) nil))
                       (return-from pager-changed-after-images nil))
                (return-from pager-changed-after-images (list (cons only-pid only-new)))))))
      (let ((ids nil)
            (out nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k ids)) tab)
        (dolist (pid (sort ids #'<) (nreverse out))
          (let* ((new (gethash pid tab))
                 (same (if (%pager-dirty-since-commit-p p pid)
                           nil
                           (let ((cimg (and ctab (gethash pid ctab))))
                             (cond
                               (cimg (page-image-equal-p cimg new))
                               ((>= pid disk-n) (%page-all-zero-p new))
                               (t (%pager-cmp-disk-equal-p p pid new)))))))
            (if same
                (remhash pid tab)
                (push (cons pid new) out))))))))

(defun pager-truncate-file (p len)
  (when (pg-file p)
    (when (ignore-errors (os-ftruncate (pg-file p) len) t)
      (setf (pg-disk-n-pages p) (ceiling len +page-size+))))
  (values))

(defun pager-fsync-file (p)
  (when (pg-file p)
    (os-fsync (pg-file p)))
  (values))

(defun pager-drop-cache (p)
  "Forget every cached page but keep the file metadata."
  (let ((frames (pg-frames p)))
    (when frames
      (dotimes (i (length frames))
        (setf (aref frames i) nil))))
  (clrhash (pg-table p))
  (setf (pg-clock p) 0)
  p)

(defun pager-reload-meta (p)
  "Re-read the meta page after recovery rewrote the data file."
  (pager-drop-cache p)
  (%pager-load-meta p)
  p)

;;;; ---------------------------------------------------------------------------
;;;; Public page-level API
;;;; ---------------------------------------------------------------------------

(defun pager-page-count (p) (pg-n-pages p))

(defun pager-read-page (p pid)
  "A fresh copy of page PID's octets."
  (let* ((f (pager-pin-frame p pid))
         (copy (make-octet-vec +page-size+)))
    (%copy-octets copy 0 (bframe-data f) 0 +page-size+)
    (pager-unpin-frame p f)
    copy))

(defun pager-read-page-copy (p pid)
  "Return an isolated 4 KiB copy of page PID's bytes.
Never exposes a live mutable BFRAME-DATA buffer that a writer could mutate mid-read."
  (let* ((f (pager-pin-frame p pid))
         (copy (make-octet-vec +page-size+)))
    (unwind-protect
         (%copy-octets copy 0 (bframe-data f) 0 +page-size+)
      (pager-unpin-frame p f))
    copy))

(defun pager-set-snapshot-frames (p frames)
  "Install (or clear with NIL) a hash-table mapping page-id -> pinned 4 KiB image.
While set, PAGER-READ-SNAPSHOT-PAGE reads pinned images without seeing uncommitted
PG-STAGING writes."
  (setf (pg-snapshot-frames p) frames)
  p)

(defun pager-read-snapshot-page (p pid)
  "Read an isolated 4 KiB copy of page PID for a snapshot reader.
Consults PG-SNAPSHOT-FRAMES first, then PG-COMMITTED-STAGING, then the data file,
intentionally bypassing uncommitted PG-STAGING writes."
  (let* ((snap (pg-snapshot-frames p))
         (img (or (and snap (gethash pid snap))
                  (and (pg-committed-staging p) (gethash pid (pg-committed-staging p))))))
    (cond
      (img
       (let ((copy (make-octet-vec +page-size+)))
         (%copy-octets copy 0 img 0 (min (length img) +page-size+))
         copy))
      (t
       (let ((copy (make-octet-vec +page-size+)))
         (when (pg-file p)
           (let ((n (os-pread (pg-file p) copy (* pid +page-size+) +page-size+)))
             (when (< n +page-size+)
               (fill copy 0 :start (max 0 n) :end +page-size+))))
         copy)))))

(defun pager-write-page (p pid data)
  "Copy DATA into page PID and mark it dirty."
  (let ((f (pager-pin-frame p pid)))
    (unless (eq (bframe-data f) data)
      (%copy-octets (bframe-data f) 0 data 0 (min (length data) +page-size+)))
    (setf (bframe-dirty f) t)
    (pager-unpin-frame p f))
  pid)

(defun %pager-alloc-and-pin (p &optional (ptype +pt-free+))
  "Allocate a page, initialize it once with PTYPE, mark dirty, and return
\(values FRAME PID) with the frame still pinned (caller must unpin).
Skips os-pread and redundant zero-fills for brand-new pages past EOF."
  (if (> (pg-free-head p) 0)
      (let* ((pid (pg-free-head p))
             (f (pager-pin-frame p pid))
             (ok nil))
        (unwind-protect
             (let ((buf (bframe-data f)))
               (setf (pg-free-head p) (u32le-ref buf 0))
               (page-init buf ptype)
               (setf (bframe-dirty f) t
                     ok t)
               (values f pid))
          (unless ok
            (pager-unpin-frame p f))))
      (let* ((pid (pg-n-pages p))
             (existing (gethash pid (pg-table p))))
        (if existing
            (let ((ok nil))
              (setf (bframe-pin existing) (1+ (bframe-pin existing))
                    (bframe-ref existing) 1)
              (unwind-protect
                   (progn
                     (setf (pg-n-pages p) (1+ pid))
                     (page-init (bframe-data existing) ptype)
                     (setf (bframe-dirty existing) t
                           ok t)
                     (values existing pid))
                (unless ok
                  (setf (pg-n-pages p) pid)
                  (pager-unpin-frame p existing))))
            (let ((nf (%pager-take-frame p))
                  (ok nil))
              (unwind-protect
                   (progn
                     (setf (bframe-page-id nf) pid
                           (bframe-dirty nf) t
                           (bframe-pin nf) 1
                           (bframe-ref nf) 1)
                     (setf (gethash pid (pg-table p)) nf)
                     (setf (pg-n-pages p) (1+ pid))
                     (page-init (bframe-data nf) ptype)
                     (setq ok t)
                     (values nf pid))
                (unless ok
                  (remhash pid (pg-table p))
                  (setf (pg-n-pages p) pid)
                  (setf (bframe-page-id nf) nil (bframe-dirty nf) nil
                        (bframe-pin nf) 0 (bframe-ref nf) 0))))))))

(defun pager-allocate-page (p)
  "Allocate a zeroed page, reusing the free list when possible."
  (multiple-value-bind (f pid) (%pager-alloc-and-pin p +pt-free+)
    (unwind-protect
         pid
      (pager-unpin-frame p f))))

(defun pager-free-page (p pid)
  "Push PID onto the free list."
  (when (and pid (> pid 0))
    (let ((f (pager-pin-frame p pid)))
      (page-init (bframe-data f) +pt-free+)
      (u32le-set (bframe-data f) 0 (pg-free-head p))
      (setf (pg-free-head p) pid
            (bframe-dirty f) t)
      (pager-unpin-frame p f)))
  pid)

(defun pager-reset (p)
  "Discard every cached page and restart the file layout at page 1.
Used by whole-database snapshot persistence."
  (let ((frames (pg-frames p)))
    (dotimes (i (length frames))
      (setf (aref frames i) nil)))
  (clrhash (pg-table p))
  (pager-clear-pending p)
  (setf (pg-n-pages p) 1
        (pg-catalog-root p) 0
        (pg-free-head p) 0
        (pg-clock p) 0
        (pg-meta-dirty p) t)
  p)

(defun pager-flush-all (p)
  "Write every dirty page (and the meta page) without forcing an fsync."
  (let ((frames (pg-frames p)))
    (dotimes (i (length frames))
      (let ((f (aref frames i)))
        (when (and f (bframe-page-id f) (bframe-dirty f))
          (%pager-flush-frame p f)))))
  (%pager-write-meta p)
  ;; Never truncate the live data file while WAL staging is active: prior durable
  ;; tail pages must stay intact until wal-sync + wal-checkpoint finishes.
  (when (and (pg-file p) (null (pg-staging p)))
    (when (ignore-errors
           (os-ftruncate (pg-file p) (* (pg-n-pages p) +page-size+))
           t)
      (setf (pg-disk-n-pages p) (pg-n-pages p))))
  (values))

(defun pager-sync (p)
  "Flush and fsync: the durability barrier."
  (pager-flush-all p)
  (when (pg-file p)
    (os-fsync (pg-file p)))
  (values))

(defun close-pager (p)
  (when p
    (unwind-protect
         (progn (pager-flush-all p)
                (when (pg-file p) (os-fsync (pg-file p))))
      (when (pg-file p)
        (os-close (pg-file p))
        (setf (pg-file p) nil))
      (setf (pg-frames p) nil)))
  (values))

(defun discard-and-close-pager (p)
  "Close P without flushing dirty pages, rewriting meta page 0, or truncating.
Used when reloading a database after another process committed."
  (when p
    (setf (pg-staging p) nil
          (pg-committed-staging p) nil)
    (%pager-clear-dirty-since-commit p)
    (when (pg-file p)
      (ignore-errors (os-close (pg-file p)))
      (setf (pg-file p) nil))
    (setf (pg-frames p) nil))
  (values))
