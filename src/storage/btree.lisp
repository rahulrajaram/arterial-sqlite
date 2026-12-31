(in-package #:asql.storage)
;;; Persistent B+tree indexes (M2)
;;;
;;; Leaf pages (+PT-BTREE-LEAF+) hold entries sorted by (key, rowid):
;;;   cell = [u16le key-length][key octets][u64le rowid]
;;; They are chained left to right through the page header's NEXT pointer.
;;;
;;; Internal pages (+PT-BTREE-INTERNAL+) hold one cell per child except the
;;; leftmost one, which lives in the header's EXTRA field:
;;;   cell = [u16le key-length][key octets][u32le child]
;;; The separator of a child is the smallest key stored in that child's subtree,
;;; so "all keys left of a separator <= separator <= all keys right of it".
;;;
;;; Keys are encoded tuples (see tuple.lisp) and compared with KEY-COMPARE, so
;;; NULL keys sort first and duplicates are kept in rowid order.

(defun %leaf-cell (keybytes rowid)
  (let* ((kl (length keybytes))
         (cell (make-octet-vec (+ 2 kl 8))))
    (u16le-set cell 0 kl)
    (%copy-octets cell 2 keybytes 0 kl)
    (u64le-set cell (+ 2 kl) rowid)
    cell))

(defun %internal-cell (keybytes child)
  (let* ((kl (length keybytes))
         (cell (make-octet-vec (+ 2 kl 4))))
    (u16le-set cell 0 kl)
    (%copy-octets cell 2 keybytes 0 kl)
    (u32le-set cell (+ 2 kl) child)
    cell))

(defun %cell-keylen (cell) (u16le-ref cell 0))
(defun %cell-keybytes (cell)
  (let* ((kl (%cell-keylen cell))
         (out (make-octet-vec kl)))
    (%copy-octets out 0 cell 2 kl)))
(defun %cell-key (cell)
  (let ((kl (%cell-keylen cell)))
    (decode-tuple cell 2 (+ 2 kl))))
(defun %cell-rowid (cell)
  (u64le-ref cell (+ 2 (%cell-keylen cell))))
(defun %cell-child (cell)
  (u32le-ref cell (+ 2 (%cell-keylen cell))))

(defun %page-cells (buf)
  "Fresh copies of every live cell of BUF, in slot order."
  (let ((n (page-nslots buf))
        (out nil))
    (dotimes (i n)
      (let ((c (page-cell-bytes buf i)))
        (when c (push c out))))
    (nreverse out)))

(defun %cells-byte-size (cells)
  (let ((total 0))
    (dolist (c cells total)
      (incf total (+ +slot-size+ (length c))))))

(defun %page-rewrite-cells (buf cells)
  "Replace BUF's slot array with CELLS, preserving its type/next/extra header."
  (let ((ptype (page-type buf))
        (next (page-next buf))
        (extra (page-extra buf)))
    (page-init buf ptype)
    (page-set-next buf next)
    (page-set-extra buf extra)
    (dolist (c cells)
      (unless (page-insert-cell buf c (length c))
        (error 'io-error :message "B+tree page overflow during rewrite"))))
  buf)

(defun %leaf-entry-compare (key rowid cell)
  "Compare (KEY, ROWID) against the entry stored in CELL."
  (let* ((kl (%cell-keylen cell))
         (c (key-compare key (decode-tuple cell 2 (+ 2 kl)))))
    (if (/= c 0)
        c
        (let ((cr (%cell-rowid cell)))
          (cond ((< rowid cr) -1) ((> rowid cr) 1) (t 0))))))

(defun btree-create (pager)
  "Allocate an empty B+tree; returns its root page id."
  (multiple-value-bind (f pid) (%pager-alloc-and-pin pager +pt-btree-leaf+)
    (unwind-protect
         pid
      (pager-unpin-frame pager f))))

;;;; ---------------------------------------------------------------------------
;;;; Zero-allocation key comparison & slot helpers
;;;; ---------------------------------------------------------------------------

(defun %tag-rank (tag)
  (cond ((= tag +tv-null+) 0)
        ((or (= tag +tv-int+) (= tag +tv-real+)) 1)
        ((= tag +tv-text+) 2)
        ((= tag +tv-blob+) 3)
        (t (error 'io-error :message (format nil "unknown tuple value tag ~D" tag)))))

(defun %ascii-str-buf-compare (s buf off len)
  "Compare CL string S against UTF-8 octets BUF[OFF..OFF+LEN).
Zero-alloc byte comparison for ASCII; falls back to UTF-8 decode for non-ASCII."
  (let* ((slen (length s))
         (n (min slen len)))
    (dotimes (i n)
      (let ((cc (char-code (char s i)))
            (bb (aref buf (+ off i))))
        (when (or (>= cc #x80) (>= bb #x80))
          (let ((bs (utf8-to-string buf off (+ off len))))
            (return-from %ascii-str-buf-compare
              (cond ((string< s bs) -1) ((string> s bs) 1) (t 0)))))
        (when (< cc bb) (return-from %ascii-str-buf-compare -1))
        (when (> cc bb) (return-from %ascii-str-buf-compare 1))))
    (cond ((< slen len) -1)
          ((> slen len) 1)
          (t 0))))

(defun %blob-buf-compare (a buf off len)
  (let* ((la (length a))
         (n (min la len)))
    (dotimes (i n (cond ((< la len) -1) ((> la len) 1) (t 0)))
      (let ((ab (aref a i))
            (bb (aref buf (+ off i))))
        (when (< ab bb) (return-from %blob-buf-compare -1))
        (when (> ab bb) (return-from %blob-buf-compare 1))))))

(defun %decode-btree-key (buf start end)
  "Decode tuple BUF[START..END) with a zero-list fast path for 1-column INTEGER keys."
  (if (and (= (- end start) 9) (= (aref buf start) +tv-int+))
      (vector (i64le-ref buf (1+ start)))
      (decode-tuple buf start end)))

(defun %key-compare-buf (key buf start end)
  "Compare decoded key vector KEY against encoded tuple BUF[START..END) without allocating.
Returns -1, 0, or 1 matching (KEY-COMPARE KEY (DECODE-TUPLE BUF START END))."
  (let ((na (length key)))
    (when (and (= na 1) (= (- end start) 9) (= (aref buf start) +tv-int+))
      (let ((ka (aref key 0)))
        (when (integerp ka)
          (let ((bv (i64le-ref buf (1+ start))))
            (return-from %key-compare-buf
              (cond ((< ka bv) -1) ((> ka bv) 1) (t 0)))))))
    (let ((i 0)
          (pos start))
      (loop while (and (< i na) (< pos end))
            do (let* ((tag (aref buf pos))
                      (ka (aref key i))
                      (ra (%storage-value-rank ka))
                      (rb (%tag-rank tag)))
                 (incf pos)
                 (when (< ra rb) (return-from %key-compare-buf -1))
                 (when (> ra rb) (return-from %key-compare-buf 1))
                 (cond
                   ((= tag +tv-null+) nil)
                   ((= tag +tv-int+)
                    (when (> (+ pos 8) end)
                      (error 'io-error :message "truncated tuple: i64 out of bounds"))
                    (let ((bv (i64le-ref buf pos)))
                      (incf pos 8)
                      (cond ((< ka bv) (return-from %key-compare-buf -1))
                            ((> ka bv) (return-from %key-compare-buf 1)))))
                   ((= tag +tv-real+)
                    (when (> (+ pos 8) end)
                      (error 'io-error :message "truncated tuple: f64 out of bounds"))
                    (let ((bv (u64-bits-to-double (u64le-ref buf pos))))
                      (incf pos 8)
                      (cond ((< ka bv) (return-from %key-compare-buf -1))
                            ((> ka bv) (return-from %key-compare-buf 1)))))
                   ((= tag +tv-text+)
                    (let* ((len (%read-u32 buf pos end))
                           (s (+ pos 4)))
                      (when (> (+ s len) end)
                        (error 'io-error :message "truncated tuple: text out of bounds"))
                      (let ((c (%ascii-str-buf-compare ka buf s len)))
                        (unless (zerop c) (return-from %key-compare-buf c)))
                      (setq pos (+ s len))))
                   ((= tag +tv-blob+)
                    (let* ((len (%read-u32 buf pos end))
                           (s (+ pos 4)))
                      (when (> (+ s len) end)
                        (error 'io-error :message "truncated tuple: blob out of bounds"))
                      (let ((c (%blob-buf-compare ka buf s len)))
                        (unless (zerop c) (return-from %key-compare-buf c)))
                      (setq pos (+ s len))))
                   (t (error 'io-error :message (format nil "unknown tuple value tag ~D" tag))))
                 (incf i)))
      0)))

(defun %slot-key (buf i)
  "Decode the tuple key of slot I in BUF without copying the cell."
  (let* ((off (page-slot-offset buf i))
         (kl (u16le-ref buf off)))
    (decode-tuple buf (+ off 2) (+ off 2 kl))))

(defun %slot-key-compare (buf i key)
  "Compare slot I's key against KEY: returns -1/0/1 matching (KEY-COMPARE slot-key KEY)."
  (let* ((off (page-slot-offset buf i))
         (kl (u16le-ref buf off))
         (start (+ off 2)))
    (- (%key-compare-buf key buf start (+ start kl)))))

(defun %slot-rowid (buf i)
  "Rowid stored in leaf slot I of BUF."
  (let* ((off (page-slot-offset buf i))
         (kl (u16le-ref buf off)))
    (u64le-ref buf (+ off 2 kl))))

(defun %slot-child (buf i)
  "Child page id stored in internal slot I of BUF."
  (let* ((off (page-slot-offset buf i))
         (kl (u16le-ref buf off)))
    (u32le-ref buf (+ off 2 kl))))

(defun %slot-leaf-compare (buf i key rowid)
  "Compare (KEY, ROWID) against leaf slot I in BUF without allocating."
  (let* ((off (page-slot-offset buf i))
         (kl (u16le-ref buf off))
         (start (+ off 2))
         (kend (+ start kl))
         (c (%key-compare-buf key buf start kend)))
    (if (/= c 0)
        c
        (let ((cr (u64le-ref buf kend)))
          (cond ((< rowid cr) -1) ((> rowid cr) 1) (t 0))))))

(defun %page-insert-cell-at (buf pos data len)
  "Insert DATA[0..LEN) into sorted B+tree page BUF at slot POS in place.
Returns T on success, NIL when the page lacks enough free space."
  (let ((n (page-nslots buf))
        (need (+ +slot-size+ len)))
    (when (< (page-free-bytes buf) need)
      ;; Reclaim dead holes left by in-place deletes before forcing a split.
      (let ((live 0))
        (dotimes (i n)
          (incf live (page-slot-length buf i)))
        (when (< (- +page-size+ (+ +page-header-size+ (* +slot-size+ n) live)) need)
          (return-from %page-insert-cell-at nil)))
      (page-compact buf)
      (when (< (page-free-bytes buf) need)
        (return-from %page-insert-cell-at nil)))
    (let ((end (- (page-free-end buf) len)))
      (%copy-octets buf end data 0 len)
      (do ((i n (1- i)))
          ((<= i pos))
        (let* ((src (+ +page-header-size+ (* +slot-size+ (1- i))))
               (dst (+ src +slot-size+)))
          (setf (aref buf dst) (aref buf src)
                (aref buf (+ dst 1)) (aref buf (+ src 1))
                (aref buf (+ dst 2)) (aref buf (+ src 2))
                (aref buf (+ dst 3)) (aref buf (+ src 3)))))
      (page-set-slot buf pos end len)
      (page-set-nslots buf (1+ n))
      (page-set-free-end buf end)
      (page-set-free-start buf (+ +page-header-size+ (* +slot-size+ (1+ n))))
      t)))

(defun %internal-child-for-buf (buf key)
  "Rightmost child to descend into for KEY (zero-alloc binary search)."
  (let ((lo 0)
        (hi (1- (page-nslots buf)))
        (found -1))
    (loop while (<= lo hi)
          do (let* ((mid (ash (+ lo hi) -1))
                    (off (page-slot-offset buf mid))
                    (kl (u16le-ref buf off))
                    (start (+ off 2)))
               (if (>= (%key-compare-buf key buf start (+ start kl)) 0)
                   (setq found mid lo (1+ mid))
                   (setq hi (1- mid)))))
    (if (>= found 0)
        (%slot-child buf found)
        (page-extra buf))))

(defun %internal-find-leaf-child-buf (buf lo-key)
  "Leftmost child of internal page BUF that can hold keys >= LO-KEY (zero-alloc)."
  (let* ((n (page-nslots buf))
         (lo 0)
         (hi (1- n))
         (first n))
    (loop while (<= lo hi)
          do (let* ((mid (ash (+ lo hi) -1))
                    (off (page-slot-offset buf mid))
                    (kl (u16le-ref buf off))
                    (start (+ off 2)))
               (if (<= (%key-compare-buf lo-key buf start (+ start kl)) 0)
                   (setq first mid hi (1- mid))
                   (setq lo (1+ mid)))))
    (if (= first 0)
        (page-extra buf)
        (%slot-child buf (1- first)))))

(defun %leaf-insert-pos (buf key rowid)
  "First slot index where (KEY, ROWID) < entry, or NSLOTS."
  (let* ((n (page-nslots buf))
         (lo 0)
         (hi (1- n))
         (ans n))
    (loop while (<= lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (< (%slot-leaf-compare buf mid key rowid) 0)
                   (setq ans mid hi (1- mid))
                   (setq lo (1+ mid)))))
    ans))

(defun %internal-insert-pos (buf sep-key)
  "First slot index where SEP-KEY < separator, or NSLOTS."
  (let* ((n (page-nslots buf))
         (lo 0)
         (hi (1- n))
         (ans n))
    (loop while (<= lo hi)
          do (let* ((mid (ash (+ lo hi) -1))
                    (off (page-slot-offset buf mid))
                    (kl (u16le-ref buf off))
                    (start (+ off 2)))
               (if (< (%key-compare-buf sep-key buf start (+ start kl)) 0)
                   (setq ans mid hi (1- mid))
                   (setq lo (1+ mid)))))
    ans))

(defun %leaf-lower-bound (buf lo-key)
  "First slot index in leaf BUF with key >= LO-KEY, or NSLOTS (zero-alloc)."
  (let* ((n (page-nslots buf))
         (lo 0)
         (hi (1- n))
         (ans n))
    (loop while (<= lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (>= (%slot-key-compare buf mid lo-key) 0)
                   (setq ans mid hi (1- mid))
                   (setq lo (1+ mid)))))
    ans))

(defun %internal-child-for (cells leftmost key)
  "Child to descend into when inserting KEY."
  (let ((child leftmost))
    (dolist (c cells child)
      (let ((ck (%cell-key c)))
        (when (>= (key-compare key ck) 0)
          (setq child (%cell-child c)))))))

(defun %leaf-insert-into-buf (pager f buf keybytes key rowid)
  "Insert into already-pinned leaf frame F (caller owns F's unwind-protect/unpin).
Returns (values split-key-octets new-right-page)."
  (let* ((pos (%leaf-insert-pos buf key rowid))
         (newcell (%leaf-cell keybytes rowid)))
    (when (%page-insert-cell-at buf pos newcell (length newcell))
      (setf (bframe-dirty f) t)
      (return-from %leaf-insert-into-buf (values nil nil)))
    ;; Split path: copy existing cells and split by byte budget into a right sibling.
    (let* ((cells (%page-cells buf))
           (all (append (subseq cells 0 pos) (list newcell) (subseq cells pos)))
           (half (/ (%cells-byte-size all) 2))
           (acc 0)
           (m 1))
      (loop while (< m (length all))
            do (incf acc (+ +slot-size+ (length (nth m all))))
               (if (>= acc half) (return) (incf m)))
      (when (>= m (length all)) (setq m (1- (length all))))
      (when (< m 1) (setq m 1))
      (let* ((left (subseq all 0 m))
             (right (subseq all m))
             (sep-cell (car right))
             (sep-key (%cell-keybytes sep-cell))
             (old-next (page-next buf)))
        (multiple-value-bind (nf npid) (%pager-alloc-and-pin pager +pt-btree-leaf+)
          (unwind-protect
               (let ((nbuf (bframe-data nf)))
                 (%page-rewrite-cells buf left)
                 (page-set-next buf npid)
                 (setf (bframe-dirty f) t)
                 (page-set-next nbuf old-next)
                 (%page-rewrite-cells nbuf right)
                 (setf (bframe-dirty nf) t))
            (pager-unpin-frame pager nf))
          (values sep-key npid))))))

(defun %leaf-insert-into (pager pid keybytes key rowid)
  "Insert into leaf PID.  Returns (values split-key-octets new-right-page)."
  (let ((f (pager-pin-frame pager pid)))
    (unwind-protect
         (%leaf-insert-into-buf pager f (bframe-data f) keybytes key rowid)
      (pager-unpin-frame pager f))))

(defun %internal-insert-into (pager pid sep-key new-right)
  "Insert a separator into internal page PID.  Returns (values split-key new-right)."
  (let ((f (pager-pin-frame pager pid)))
    (unwind-protect
         (let* ((buf (bframe-data f))
                (sep-decoded (decode-tuple sep-key 0 (length sep-key)))
                (pos (%internal-insert-pos buf sep-decoded))
                (newcell (%internal-cell sep-key new-right)))
           (if (%page-insert-cell-at buf pos newcell (length newcell))
               (progn
                 (setf (bframe-dirty f) t)
                 (values nil nil))
               (let* ((cells (%page-cells buf))
                      (all (append (subseq cells 0 pos) (list newcell) (subseq cells pos)))
                      (half (/ (%cells-byte-size all) 2))
                      (acc 0)
                      (m 1))
                 (loop while (< m (length all))
                       do (incf acc (+ +slot-size+ (length (nth m all))))
                          (if (>= acc half) (return) (incf m)))
                 (when (>= m (length all)) (setq m (1- (length all))))
                 (when (< m 1) (setq m 1))
                 (let* ((first-right (nth m all))
                        (sep-key2 (%cell-keybytes first-right))
                        (right-leftmost (%cell-child first-right))
                        (left (subseq all 0 m))
                        (right (subseq all (1+ m))))
                   (multiple-value-bind (nf npid) (%pager-alloc-and-pin pager +pt-btree-internal+)
                     (unwind-protect
                          (let ((nbuf (bframe-data nf)))
                            (%page-rewrite-cells buf left)
                            (setf (bframe-dirty f) t)
                            (page-set-extra nbuf right-leftmost)
                            (%page-rewrite-cells nbuf right)
                            (setf (bframe-dirty nf) t))
                       (pager-unpin-frame pager nf))
                     (values sep-key2 npid))))))
      (pager-unpin-frame pager f))))

(defun %bt-insert (pager pid keybytes key rowid)
  "Insert into the subtree rooted at PID; returns (values split-key new-right)."
  (let ((f (pager-pin-frame pager pid))
        (child nil))
    (unwind-protect
         (let* ((buf (bframe-data f))
                (ptype (page-type buf)))
           (when (= ptype +pt-btree-leaf+)
             (return-from %bt-insert
               (%leaf-insert-into-buf pager f buf keybytes key rowid)))
           (setq child (%internal-child-for-buf buf key)))
      (pager-unpin-frame pager f))
    (multiple-value-bind (sep newright) (%bt-insert pager child keybytes key rowid)
      (if sep
          (%internal-insert-into pager pid sep newright)
          (values nil nil)))))

(defun btree-insert (pager root key rowid)
  "Insert (KEY, ROWID) into the tree; returns the (possibly new) root page id."
  (let ((keybytes (encode-tuple key)))
    (multiple-value-bind (sep newright) (%bt-insert pager root keybytes key rowid)
      (if (null sep)
          root
          (multiple-value-bind (f npid) (%pager-alloc-and-pin pager +pt-btree-internal+)
            (unwind-protect
                 (let ((buf (bframe-data f))
                       (cell (%internal-cell sep newright)))
                   (page-set-extra buf root)
                   (page-insert-cell buf cell (length cell))
                   (setf (bframe-dirty f) t))
              (pager-unpin-frame pager f))
            npid)))))

;;;; ---------------------------------------------------------------------------
;;;; Delete
;;;; ---------------------------------------------------------------------------

(defun %leaf-delete-from-buf (buf key rowid)
  "Delete (KEY, ROWID) from leaf BUF in place if present. Returns T if deleted."
  (let* ((n (page-nslots buf))
         (pos (%leaf-insert-pos buf key rowid))
         ;; If present, (key, rowid) sits immediately before the first strictly greater entry.
         (hit (and (> pos 0)
                   (= 0 (%slot-leaf-compare buf (1- pos) key rowid))
                   (1- pos))))
    (unless hit
      (return-from %leaf-delete-from-buf nil))
    (do ((i hit (1+ i)))
        ((>= i (1- n)))
      (let* ((dst (+ +page-header-size+ (* +slot-size+ i)))
             (src (+ dst +slot-size+)))
        (setf (aref buf dst) (aref buf src)
              (aref buf (+ dst 1)) (aref buf (+ src 1))
              (aref buf (+ dst 2)) (aref buf (+ src 2))
              (aref buf (+ dst 3)) (aref buf (+ src 3)))))
    (let ((new-n (1- n)))
      (page-set-nslots buf new-n)
      (page-set-free-start buf (+ +page-header-size+ (* +slot-size+ new-n)))
      (when (zerop new-n)
        (page-set-free-end buf +page-size+)))
    t))

(defun %bt-delete (pager root key rowid)
  "Walk from the leftmost leaf that can hold KEY rightward across sibling leaves
so duplicate keys split across multiple leaf pages are always found."
  (let ((pid (%bt-find-leaf pager root key))
        (guard 0))
    (loop while (and pid (> pid 0) (< guard 1000000))
          do (incf guard)
             (let ((f (pager-pin-frame pager pid))
                   (deleted nil)
                   (stop nil)
                   (next 0))
               (unwind-protect
                    (let* ((buf (bframe-data f))
                           (n (page-nslots buf)))
                      (setq next (page-next buf))
                      (if (%leaf-delete-from-buf buf key rowid)
                          (progn
                            (setf (bframe-dirty f) t)
                            (setq deleted t))
                          (when (or (zerop next)
                                    (and (> n 0)
                                         (> (%slot-key-compare buf (1- n) key) 0)))
                            (setq stop t))))
                 (pager-unpin-frame pager f))
               (when deleted (return-from %bt-delete t))
               (when stop (return-from %bt-delete nil))
               (setq pid next)))
    nil))

(defun btree-delete (pager root key rowid)
  "Remove (KEY, ROWID) when present.  Empty pages are left in place."
  (when (and root (> root 0))
    (%bt-delete pager root key rowid))
  root)

;;;; ---------------------------------------------------------------------------
;;;; Lookup & range scan
;;;; ---------------------------------------------------------------------------

(defun %bt-find-leaf (pager pid lo)
  "Leftmost leaf page that can hold keys >= LO."
  (let ((guard 0))
    (loop
      (incf guard)
      (when (> guard 64)
        (error 'io-error :message "B+tree depth limit exceeded (corrupt index?)"))
      (let ((f (pager-pin-frame pager pid))
            (next nil)
            (is-leaf nil))
        (unwind-protect
             (let ((buf (bframe-data f)))
               (if (= (page-type buf) +pt-btree-leaf+)
                   (setq is-leaf t)
                   (setq next (%internal-find-leaf-child-buf buf lo))))
          (pager-unpin-frame pager f))
        (when is-leaf
          (return-from %bt-find-leaf pid))
        (setq pid next)))))

(defun %bt-leftmost-leaf (pager pid)
  (let ((guard 0))
    (loop
      (incf guard)
      (when (> guard 64)
        (error 'io-error :message "B+tree depth limit exceeded (corrupt index?)"))
      (let ((f (pager-pin-frame pager pid))
            (next 0)
            (is-leaf nil))
        (unwind-protect
             (let ((buf (bframe-data f)))
               (if (= (page-type buf) +pt-btree-leaf+)
                   (setq is-leaf t)
                   (setq next (page-extra buf))))
          (pager-unpin-frame pager f))
        (when is-leaf
          (return-from %bt-leftmost-leaf pid))
        (setq pid next)))))

(defun btree-range-scan (pager root lo hi fn)
  "Call (FN key-values rowid) for every entry with LO <= key <= HI
(LO/HI NIL mean unbounded), in (key, rowid) order.  Returns the entry count."
  (when (or (null root) (<= root 0))
    (return-from btree-range-scan 0))
  (let ((pid (if (null lo)
                 (%bt-leftmost-leaf pager root)
                 (%bt-find-leaf pager root lo)))
        (first-page t)
        (count 0)
        (guard 0))
    (loop while (and pid (> pid 0) (< guard 1000000))
          do (incf guard)
             (let ((f (pager-pin-frame pager pid))
                   (next 0)
                   (stop nil)
                   (hits nil))
               (unwind-protect
                    (let* ((buf (bframe-data f))
                           (n (page-nslots buf))
                           (start (if (and first-page lo)
                                      (%leaf-lower-bound buf lo)
                                      0))
                           (soff (+ +page-header-size+ (* +slot-size+ start))))
                      (setq next (page-next buf)
                            first-page nil)
                      (do ((i start (1+ i)))
                          ((>= i n))
                        (let* ((off (u16le-ref buf soff))
                               (kl (u16le-ref buf off))
                               (kstart (+ off 2))
                               (kend (+ kstart kl)))
                          (when (and hi (< (%key-compare-buf hi buf kstart kend) 0))
                            (setq stop t)
                            (return))
                          (push (cons (%decode-btree-key buf kstart kend)
                                      (u64le-ref buf kend))
                                hits))
                        (incf soff +slot-size+)))
                 (pager-unpin-frame pager f))
               (dolist (h (nreverse hits))
                 (incf count)
                 (funcall fn (car h) (cdr h)))
               (if stop (return) (setq pid next))))
    count))

(defun btree-lookup (pager root key)
  "Every row id stored under KEY, in rowid order."
  (when (or (null root) (<= root 0))
    (return-from btree-lookup nil))
  (let ((pid (%bt-find-leaf pager root key))
        (first-page t)
        (out nil)
        (guard 0))
    (loop while (and pid (> pid 0) (< guard 1000000))
          do (incf guard)
             (let ((f (pager-pin-frame pager pid))
                   (next 0)
                   (stop nil))
               (unwind-protect
                    (let* ((buf (bframe-data f))
                           (n (page-nslots buf))
                           (start (if first-page
                                      (%leaf-lower-bound buf key)
                                      0))
                           (soff (+ +page-header-size+ (* +slot-size+ start))))
                      (setq next (page-next buf)
                            first-page nil)
                      (do ((i start (1+ i)))
                          ((>= i n))
                        (let* ((off (u16le-ref buf soff))
                               (kl (u16le-ref buf off))
                               (kstart (+ off 2))
                               (kend (+ kstart kl))
                               (cmp (- (%key-compare-buf key buf kstart kend))))
                          (when (> cmp 0)
                            (setq stop t)
                            (return))
                          (when (= cmp 0)
                            (push (u64le-ref buf kend) out)))
                        (incf soff +slot-size+)))
                 (pager-unpin-frame pager f))
               (if stop (return) (setq pid next))))
    (nreverse out)))

;;;; ---------------------------------------------------------------------------
;;;; Bulk build
;;;; ---------------------------------------------------------------------------

;;; The bulk loader builds the tree strictly bottom-up: it fills leaf pages in
;;; key order directly inside pinned page buffers, chaining siblings as each new
;;; leaf is allocated, then packs each level's children into internal pages until
;;; one root page remains.  Costs O(N) page writes, O(1) simultaneous pins, and
;;; avoids per-entry cell vectors and repeated encode-tuple calls for equal keys.

(defun %bulk-write-page (pager ptype cells extra next)
  "Allocate a fresh page of PTYPE holding CELLS in slot order, EXTRA in the
header's extra field and NEXT in its next pointer; returns its page id."
  (multiple-value-bind (f pid) (%pager-alloc-and-pin pager ptype)
    (unwind-protect
         (let ((buf (bframe-data f)))
           (page-set-extra buf extra)
           (page-set-next buf next)
           (dolist (c cells)
             (unless (page-insert-cell buf c (length c))
               (error 'io-error :message "B+tree page overflow during bulk build")))
           (setf (bframe-dirty f) t))
      (pager-unpin-frame pager f))
    pid))

(defun %bulk-link-chain (pager pids)
  "Point each page of PIDS at its successor; the last page keeps NEXT = 0."
  (do ((c pids (cdr c)))
      ((null (cdr c)) pids)
    (let ((f (pager-pin-frame pager (car c))))
      (unwind-protect
           (progn
             (page-set-next (bframe-data f) (cadr c))
             (setf (bframe-dirty f) t))
        (pager-unpin-frame pager f)))))

(defun %bulk-leaf-pages (pager sorted)
  "Pack SORTED entries directly into fresh chained leaf pages, left to right.
Returns a list of (FIRST-KEY-BYTES . PAGE-ID)."
  (let ((budget (- +page-size+ +page-header-size+))
        (nodes nil)
        (cur sorted))
    (multiple-value-bind (f pid) (%pager-alloc-and-pin pager +pt-btree-leaf+)
      (let ((buf (bframe-data f))
            (nslots 0)
            (free-start +page-header-size+)
            (free-end +page-size+)
            (used 0)
            (first-key nil))
        (unwind-protect
             (loop while cur
                   do (let* ((e0 (car cur))
                             (k (car e0))
                             (kb (encode-tuple k))
                             (kl (length kb))
                             (cell-len (+ 2 kl 8))
                             (need (+ +slot-size+ cell-len))
                             (run-end (cdr cur))
                             (run-count 1))
                        (when (> need budget)
                          (error 'io-error
                                 :message "B+tree key too large to fit in a page"))
                        ;; Scan ahead to measure the equal-key run without allocating.
                        (let ((k-int1 (when (and (= (length k) 1) (integerp (aref k 0)))
                                        (aref k 0))))
                          (if k-int1
                              (loop while (and run-end
                                               (let ((rk (caar run-end)))
                                                 (and (= (length rk) 1)
                                                      (integerp (aref rk 0))
                                                      (= (aref rk 0) k-int1))))
                                    do (incf run-count)
                                       (setq run-end (cdr run-end)))
                              (loop while (and run-end (= 0 (key-compare (caar run-end) k)))
                                    do (incf run-count)
                                       (setq run-end (cdr run-end)))))
                        (let ((rbytes (* run-count need)))
                          ;; Keep equal-key runs together on one leaf when they fit.
                          (when (and (> nslots 0) (<= rbytes budget) (> (+ used rbytes) budget))
                            (page-set-nslots buf nslots)
                            (page-set-free-start buf free-start)
                            (page-set-free-end buf free-end)
                            (push (cons first-key pid) nodes)
                            (multiple-value-bind (nf npid) (%pager-alloc-and-pin pager +pt-btree-leaf+)
                              (page-set-next buf npid)
                              (setf (bframe-dirty f) t)
                              (pager-unpin-frame pager f)
                              (setq f nf pid npid buf (bframe-data nf)
                                    nslots 0 free-start +page-header-size+
                                    free-end +page-size+ used 0 first-key nil)))
                          ;; Write every entry in the run straight into BUF.
                          (do ((p cur (cdr p)))
                              ((eq p run-end))
                            (when (and (> nslots 0) (> (+ used need) budget))
                              (page-set-nslots buf nslots)
                              (page-set-free-start buf free-start)
                              (page-set-free-end buf free-end)
                              (push (cons first-key pid) nodes)
                              (multiple-value-bind (nf npid) (%pager-alloc-and-pin pager +pt-btree-leaf+)
                                (page-set-next buf npid)
                                (setf (bframe-dirty f) t)
                                (pager-unpin-frame pager f)
                                (setq f nf pid npid buf (bframe-data nf)
                                      nslots 0 free-start +page-header-size+
                                      free-end +page-size+ used 0 first-key nil)))
                            (when (zerop nslots)
                              (setq first-key kb))
                            (let ((end (- free-end cell-len)))
                              (u16le-set buf end kl)
                              (%copy-octets buf (+ end 2) kb 0 kl)
                              (u64le-set buf (+ end 2 kl) (cdar p))
                              (page-set-slot buf nslots end cell-len)
                              (incf nslots)
                              (setq free-end end)
                              (incf free-start +slot-size+)
                              (incf used need))))
                        (setq cur run-end)))
          (when f
            (page-set-nslots buf nslots)
            (page-set-free-start buf free-start)
            (page-set-free-end buf free-end)
            (setf (bframe-dirty f) t)
            (pager-unpin-frame pager f)))
        (when (> nslots 0)
          (push (cons first-key pid) nodes))))
    (nreverse nodes)))

(defun %bulk-internal-pages (pager nodes)
  "Pack NODES, a left-to-right list of (SEP-KEY-BYTES . CHILD-PID), directly into
fresh internal pages.  Returns the level above as (FIRST-KEY-BYTES . PAGE-ID) nodes."
  (when (null nodes)
    (return-from %bulk-internal-pages nil))
  (let ((budget (- +page-size+ +page-header-size+))
        (out nil)
        (first-node (car nodes)))
    (multiple-value-bind (f pid) (%pager-alloc-and-pin pager +pt-btree-internal+)
      (let ((buf (bframe-data f))
            (nslots 0)
            (free-start +page-header-size+)
            (free-end +page-size+)
            (used 0)
            (first-key (car first-node)))
        (page-set-extra buf (cdr first-node))
        (unwind-protect
             (dolist (n (cdr nodes))
               (let* ((kb (car n))
                      (child (cdr n))
                      (kl (length kb))
                      (cell-len (+ 2 kl 4))
                      (need (+ +slot-size+ cell-len)))
                 (when (> need budget)
                   (error 'io-error :message "B+tree key too large to fit in a page"))
                 (if (<= (+ used need) budget)
                     (let ((end (- free-end cell-len)))
                       (u16le-set buf end kl)
                       (%copy-octets buf (+ end 2) kb 0 kl)
                       (u32le-set buf (+ end 2 kl) child)
                       (page-set-slot buf nslots end cell-len)
                       (incf nslots)
                       (setq free-end end)
                       (incf free-start +slot-size+)
                       (incf used need))
                     (progn
                       (page-set-nslots buf nslots)
                       (page-set-free-start buf free-start)
                       (page-set-free-end buf free-end)
                       (push (cons first-key pid) out)
                       (multiple-value-bind (nf npid) (%pager-alloc-and-pin pager +pt-btree-internal+)
                         (setf (bframe-dirty f) t)
                         (pager-unpin-frame pager f)
                         (setq f nf pid npid buf (bframe-data nf)
                               nslots 0 free-start +page-header-size+
                               free-end +page-size+ used 0 first-key kb)
                         (page-set-extra buf child))))))
          (when f
            (page-set-nslots buf nslots)
            (page-set-free-start buf free-start)
            (page-set-free-end buf free-end)
            (setf (bframe-dirty f) t)
            (pager-unpin-frame pager f)))
        (push (cons first-key pid) out)))
    (nreverse out)))

(defun %btree-bulk-load (pager sorted)
  "Lay out the tree over SORTED entries bottom-up; returns the root page id."
  (let ((level (%bulk-leaf-pages pager sorted)))
    (loop
      (when (= (length level) 1)
        (return (cdar level)))
      (let ((up (%bulk-internal-pages pager level)))
        (when (>= (length up) (length level))
          (error 'io-error
                 :message "B+tree bulk build cannot shrink a level (keys too large)"))
        (setq level up)))))

(defun %entry-less-p (a b)
  (let* ((ka (car a))
         (kb (car b)))
    (if (and (= (length ka) 1) (= (length kb) 1))
        (let ((xa (aref ka 0))
              (xb (aref kb 0)))
          (if (and (integerp xa) (integerp xb))
              (cond ((< xa xb) t)
                    ((> xa xb) nil)
                    (t (< (cdr a) (cdr b))))
              (let ((c (key-compare ka kb)))
                (if (/= c 0) (< c 0) (< (cdr a) (cdr b))))))
        (let ((c (key-compare ka kb)))
          (if (/= c 0) (< c 0) (< (cdr a) (cdr b)))))))

(defun btree-build (pager entries)
  "Build a B+tree from ENTRIES, a list of (key-values . rowid); returns the root."
  (when (null entries)
    (return-from btree-build (btree-create pager)))
  (let ((sorted (sort (copy-list entries) #'%entry-less-p)))
    (when (null sorted)
      (return-from btree-build (btree-create pager)))
    (%btree-bulk-load pager sorted)))

(defun btree-collect-pages (pager root)
  "Every page id owned by the B+tree rooted at ROOT, without duplicates."
  (when (or (null root) (not (integerp root)) (<= root 0))
    (return-from btree-collect-pages nil))
  (let ((out nil)
        (stack (list root))
        (seen (make-hash-table :test 'eql))
        (guard 0))
    (loop while (and stack (< guard 1000000))
          do (incf guard)
             (let ((pid (pop stack)))
               (when (and (integerp pid) (> pid 0) (< pid (pg-n-pages pager))
                          (not (gethash pid seen)))
                 (setf (gethash pid seen) t)
                 (push pid out)
                 (let ((f (pager-pin-frame pager pid))
                       (ptype 0)
                       (extra 0)
                       (next 0)
                       (children nil))
                   (unwind-protect
                        (let ((buf (bframe-data f)))
                          (setq ptype (page-type buf)
                                extra (page-extra buf)
                                next (page-next buf))
                          (unless (= ptype +pt-btree-leaf+)
                            (let ((n (page-nslots buf)))
                              (dotimes (i n)
                                (push (%slot-child buf i) children)))))
                     (pager-unpin-frame pager f))
                   (if (= ptype +pt-btree-leaf+)
                       (push next stack)
                       (progn (push extra stack)
                              (dolist (ch children) (push ch stack))))))))
    out))

(defun btree-free-tree (pager root)
  "Recycle every page of the B+tree rooted at ROOT onto PAGER's free list."
  (let ((pages (btree-collect-pages pager root)))
    (dolist (pid pages)
      (pager-free-page pager pid))
    (length pages)))
