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
  (let* ((pid (pager-allocate-page pager))
         (f (pager-pin-frame pager pid)))
    (page-init (bframe-data f) +pt-btree-leaf+)
    (setf (bframe-dirty f) t)
    (pager-unpin-frame pager f)
    pid))

;;;; ---------------------------------------------------------------------------
;;;; Insert
;;;; ---------------------------------------------------------------------------

(defun %slot-key (buf i)
  "Decode the tuple key of slot I in BUF without copying the cell."
  (let* ((off (page-slot-offset buf i))
         (kl (u16le-ref buf off)))
    (decode-tuple buf (+ off 2) (+ off 2 kl))))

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
  "Compare (KEY, ROWID) against leaf slot I in BUF without copying the cell."
  (let* ((off (page-slot-offset buf i))
         (kl (u16le-ref buf off))
         (c (key-compare key (decode-tuple buf (+ off 2) (+ off 2 kl)))))
    (if (/= c 0)
        c
        (let ((cr (u64le-ref buf (+ off 2 kl))))
          (cond ((< rowid cr) -1) ((> rowid cr) 1) (t 0))))))

(defun %page-insert-cell-at (buf pos data len)
  "Insert DATA[0..LEN) into sorted B+tree page BUF at slot POS in place.
Returns T on success, NIL when the page lacks contiguous free space."
  (let ((n (page-nslots buf)))
    (when (< (page-free-bytes buf) (+ +slot-size+ len))
      (return-from %page-insert-cell-at nil))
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
  "Rightmost child to descend into for KEY (zero-copy binary search)."
  (let ((lo 0)
        (hi (1- (page-nslots buf)))
        (found -1))
    (loop while (<= lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (>= (key-compare key (%slot-key buf mid)) 0)
                   (setq found mid lo (1+ mid))
                   (setq hi (1- mid)))))
    (if (>= found 0)
        (%slot-child buf found)
        (page-extra buf))))

(defun %internal-find-leaf-child-buf (buf lo-key)
  "Leftmost child of internal page BUF that can hold keys >= LO-KEY."
  (let* ((n (page-nslots buf))
         (lo 0)
         (hi (1- n))
         (first n))
    (loop while (<= lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (<= (key-compare lo-key (%slot-key buf mid)) 0)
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
          do (let ((mid (ash (+ lo hi) -1)))
               (if (< (key-compare sep-key (%slot-key buf mid)) 0)
                   (setq ans mid hi (1- mid))
                   (setq lo (1+ mid)))))
    ans))

(defun %leaf-lower-bound (buf lo-key)
  "First slot index in leaf BUF with key >= LO-KEY, or NSLOTS."
  (let* ((n (page-nslots buf))
         (lo 0)
         (hi (1- n))
         (ans n))
    (loop while (<= lo hi)
          do (let ((mid (ash (+ lo hi) -1)))
               (if (>= (key-compare (%slot-key buf mid) lo-key) 0)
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

(defun %leaf-insert-into-frame (pager f buf keybytes key rowid)
  "Insert into already-pinned leaf frame F (unpins F on return).
Returns (values split-key-octets new-right-page)."
  (let* ((pos (%leaf-insert-pos buf key rowid))
         (newcell (%leaf-cell keybytes rowid)))
    (when (%page-insert-cell-at buf pos newcell (length newcell))
      (setf (bframe-dirty f) t)
      (pager-unpin-frame pager f)
      (return-from %leaf-insert-into-frame (values nil nil)))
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
             (old-next (page-next buf))
             (npid (pager-allocate-page pager))
             (nf (pager-pin-frame pager npid))
             (nbuf (bframe-data nf)))
        (%page-rewrite-cells buf left)
        (page-set-next buf npid)
        (setf (bframe-dirty f) t)
        (page-init nbuf +pt-btree-leaf+)
        (page-set-next nbuf old-next)
        (%page-rewrite-cells nbuf right)
        (setf (bframe-dirty nf) t)
        (pager-unpin-frame pager nf)
        (pager-unpin-frame pager f)
        (values sep-key npid)))))

(defun %leaf-insert-into (pager pid keybytes key rowid)
  "Insert into leaf PID.  Returns (values split-key-octets new-right-page)."
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f)))
    (%leaf-insert-into-frame pager f buf keybytes key rowid)))

(defun %internal-insert-into (pager pid sep-key new-right)
  "Insert a separator into internal page PID.  Returns (values split-key new-right)."
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (sep-decoded (decode-tuple sep-key 0 (length sep-key)))
         (pos (%internal-insert-pos buf sep-decoded))
         (newcell (%internal-cell sep-key new-right)))
    (when (%page-insert-cell-at buf pos newcell (length newcell))
      (setf (bframe-dirty f) t)
      (pager-unpin-frame pager f)
      (return-from %internal-insert-into (values nil nil)))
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
             (right (subseq all (1+ m)))
             (npid (pager-allocate-page pager))
             (nf (pager-pin-frame pager npid))
             (nbuf (bframe-data nf)))
        (%page-rewrite-cells buf left)
        (setf (bframe-dirty f) t)
        (page-init nbuf +pt-btree-internal+)
        (page-set-extra nbuf right-leftmost)
        (%page-rewrite-cells nbuf right)
        (setf (bframe-dirty nf) t)
        (pager-unpin-frame pager nf)
        (pager-unpin-frame pager f)
        (values sep-key2 npid)))))

(defun %bt-insert (pager pid keybytes key rowid)
  "Insert into the subtree rooted at PID; returns (values split-key new-right)."
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (ptype (page-type buf)))
    (if (= ptype +pt-btree-leaf+)
        (%leaf-insert-into-frame pager f buf keybytes key rowid)
        (let ((child (%internal-child-for-buf buf key)))
          (pager-unpin-frame pager f)
          (multiple-value-bind (sep newright) (%bt-insert pager child keybytes key rowid)
            (if sep
                (%internal-insert-into pager pid sep newright)
                (values nil nil)))))))

(defun btree-insert (pager root key rowid)
  "Insert (KEY, ROWID) into the tree; returns the (possibly new) root page id."
  (let ((keybytes (encode-tuple key)))
    (multiple-value-bind (sep newright) (%bt-insert pager root keybytes key rowid)
      (if (null sep)
          root
          (let* ((npid (pager-allocate-page pager))
                 (f (pager-pin-frame pager npid))
                 (buf (bframe-data f))
                 (cell (%internal-cell sep newright)))
            (page-init buf +pt-btree-internal+)
            (page-set-extra buf root)
            (page-insert-cell buf cell (length cell))
            (setf (bframe-dirty f) t)
            (pager-unpin-frame pager f)
            npid)))))

;;;; ---------------------------------------------------------------------------
;;;; Delete
;;;; ---------------------------------------------------------------------------

(defun %leaf-delete-from-frame (pager f buf key rowid)
  (let* ((pos (%leaf-insert-pos buf key rowid))
         ;; If present, (key, rowid) sits immediately before the first strictly greater entry.
         (hit (and (> pos 0)
                   (= 0 (%slot-leaf-compare buf (1- pos) key rowid))
                   (1- pos))))
    (unless hit
      (pager-unpin-frame pager f)
      (return-from %leaf-delete-from-frame nil))
    (let ((cells (%page-cells buf))
          (keep nil)
          (i 0))
      (dolist (c cells)
        (unless (= i hit) (push c keep))
        (incf i))
      (%page-rewrite-cells buf (nreverse keep))
      (setf (bframe-dirty f) t)
      (pager-unpin-frame pager f)
      t)))

(defun %leaf-delete-from (pager pid key rowid)
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f)))
    (%leaf-delete-from-frame pager f buf key rowid)))

(defun %bt-delete (pager pid key rowid)
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (ptype (page-type buf)))
    (if (= ptype +pt-btree-leaf+)
        (%leaf-delete-from-frame pager f buf key rowid)
        (let ((child (%internal-child-for-buf buf key)))
          (pager-unpin-frame pager f)
          (%bt-delete pager child key rowid)))))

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
      (let* ((f (pager-pin-frame pager pid))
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
      (let* ((f (pager-pin-frame pager pid))
             (buf (bframe-data f)))
        (when (= (page-type buf) +pt-btree-leaf+)
          (pager-unpin-frame pager f)
          (return-from %bt-leftmost-leaf pid))
        (let ((next (page-extra buf)))
          (pager-unpin-frame pager f)
          (setq pid next))))))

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
                                      0)))
                      (setq next (page-next buf)
                            first-page nil)
                      (do ((i start (1+ i)))
                          ((>= i n))
                        (let ((k (%slot-key buf i)))
                          (when (and hi (> (key-compare k hi) 0))
                            (setq stop t)
                            (return))
                          (push (cons k (%slot-rowid buf i)) hits))))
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
                                      0)))
                      (setq next (page-next buf)
                            first-page nil)
                      (do ((i start (1+ i)))
                          ((>= i n))
                        (let ((cmp (key-compare (%slot-key buf i) key)))
                          (when (> cmp 0)
                            (setq stop t)
                            (return))
                          (when (= cmp 0)
                            (push (%slot-rowid buf i) out)))))
                 (pager-unpin-frame pager f))
               (if stop (return) (setq pid next))))
    (nreverse out)))

;;;; ---------------------------------------------------------------------------
;;;; Bulk build
;;;; ---------------------------------------------------------------------------

;;; The bulk loader builds the tree strictly bottom-up: it fills leaf pages in
;;; key order, chains them through the NEXT pointer, then packs each level's
;;; children into internal pages until one root page remains.  Every page is
;;; pinned, filled, marked dirty and unpinned in turn, so the whole build costs
;;; O(N) page writes and O(1) simultaneous pins regardless of pool capacity.

(defun %bulk-write-page (pager ptype cells extra next)
  "Allocate a fresh page of PTYPE holding CELLS in slot order, EXTRA in the
header's extra field and NEXT in its next pointer; returns its page id."
  (let* ((pid (pager-allocate-page pager))
         (f (pager-pin-frame pager pid))
         (buf (bframe-data f)))
    (page-init buf ptype)
    (page-set-extra buf extra)
    (page-set-next buf next)
    (dolist (c cells)
      (unless (page-insert-cell buf c (length c))
        (error 'io-error :message "B+tree page overflow during bulk build")))
    (setf (bframe-dirty f) t)
    (pager-unpin-frame pager f)
    pid))

(defun %bulk-link-chain (pager pids)
  "Point each page of PIDS at its successor; the last page keeps NEXT = 0."
  (do ((c pids (cdr c)))
      ((null (cdr c)) pids)
    (let ((f (pager-pin-frame pager (car c))))
      (page-set-next (bframe-data f) (cadr c))
      (setf (bframe-dirty f) t)
      (pager-unpin-frame pager f))))

(defun %bulk-key-runs (sorted)
  "Group SORTED entries into runs of equal key.  Returns a list of
\(KEY-BYTES CELLS BYTES): the encoded key shared by the run, its leaf cells in
\(key, rowid) order, and their total slot+payload size on a page."
  (let ((runs nil)
        (cur-key nil)
        (cur-kb nil)
        (cur-cells nil)
        (cur-bytes 0))
    (dolist (e sorted)
      (let* ((kb (encode-tuple (car e)))
             (fresh (or (null cur-cells) (/= 0 (key-compare (car e) cur-key)))))
        (when fresh
          (when cur-cells
            (push (list cur-kb (nreverse cur-cells) cur-bytes) runs))
          (setq cur-key (car e) cur-kb kb cur-cells nil cur-bytes 0))
        (let ((cell (%leaf-cell kb (cdr e))))
          (push cell cur-cells)
          (incf cur-bytes (+ +slot-size+ (length cell))))))
    (when cur-cells
      (push (list cur-kb (nreverse cur-cells) cur-bytes) runs))
    (nreverse runs)))

(defun %bulk-leaf-pages (pager sorted)
  "Pack SORTED entries into fresh leaf pages, left to right.  Returns a list of
\(FIRST-KEY-BYTES . PAGE-ID) where FIRST-KEY-BYTES is the encoded key of the
page's smallest entry (the separator the level above stores for that child)."
  (let ((budget (- +page-size+ +page-header-size+))
        (nodes nil)
        (cells nil)
        (used 0)
        (first-key nil))
    (dolist (run (%bulk-key-runs sorted))
      (let ((kb (first run))
            (rcells (second run))
            (rbytes (third run)))
        (if (<= rbytes budget)
            ;; an equal-key run is never split across pages when it fits in one
            (progn
              (when (and cells (> (+ used rbytes) budget))
                (push (cons first-key
                            (%bulk-write-page pager +pt-btree-leaf+
                                              (nreverse cells) 0 0))
                      nodes)
                (setq cells nil used 0 first-key nil))
              (unless cells (setq first-key kb))
              (dolist (c rcells) (push c cells))
              (incf used rbytes))
            ;; a run larger than a whole page: fill page by page
            (dolist (c rcells)
              (let ((need (+ +slot-size+ (length c))))
                (when (> need budget)
                  (error 'io-error
                         :message "B+tree key too large to fit in a page"))
                (when (and cells (> (+ used need) budget))
                  (push (cons first-key
                              (%bulk-write-page pager +pt-btree-leaf+
                                                (nreverse cells) 0 0))
                        nodes)
                  (setq cells nil used 0 first-key nil))
                (unless cells (setq first-key kb))
                (push c cells)
                (incf used need))))))
    (when cells
      (push (cons first-key
                  (%bulk-write-page pager +pt-btree-leaf+ (nreverse cells) 0 0))
            nodes))
    (nreverse nodes)))

(defun %bulk-internal-pages (pager nodes)
  "Pack NODES, a left-to-right list of (SEP-KEY-BYTES . CHILD-PID), into fresh
internal pages.  Returns the level above as (FIRST-KEY-BYTES . PAGE-ID) nodes."
  (let ((budget (- +page-size+ +page-header-size+))
        (out nil)
        (cells nil)
        (used 0)
        (leftmost nil)
        (first-key nil))
    (dolist (n nodes)
      (let ((kb (car n))
            (child (cdr n)))
        (if (null leftmost)
            ;; the first child of a page lives in the header's extra field
            (setq leftmost child first-key kb)
            (let* ((cell (%internal-cell kb child))
                   (need (+ +slot-size+ (length cell))))
              (when (> need budget)
                (error 'io-error :message "B+tree key too large to fit in a page"))
              (if (<= (+ used need) budget)
                  (progn (push cell cells) (incf used need))
                  (progn
                    (push (cons first-key
                                (%bulk-write-page pager +pt-btree-internal+
                                                  (nreverse cells) leftmost 0))
                          out)
                    (setq cells nil used 0 leftmost child first-key kb)))))))
    (when leftmost
      (push (cons first-key
                  (%bulk-write-page pager +pt-btree-internal+
                                    (nreverse cells) leftmost 0))
            out))
    (nreverse out)))

(defun %btree-bulk-load (pager sorted)
  "Lay out the tree over SORTED entries bottom-up; returns the root page id."
  (let ((level (%bulk-leaf-pages pager sorted)))
    (%bulk-link-chain pager (mapcar #'cdr level))
    (loop
      (when (= (length level) 1)
        (return (cdar level)))
      (let ((up (%bulk-internal-pages pager level)))
        (when (>= (length up) (length level))
          (error 'io-error
                 :message "B+tree bulk build cannot shrink a level (keys too large)"))
        (setq level up)))))

(defun btree-build (pager entries)
  "Build a B+tree from ENTRIES, a list of (key-values . rowid); returns the root."
  (when (null entries)
    (return-from btree-build (btree-create pager)))
  (let ((sorted (sort (copy-list entries)
                      (lambda (a b)
                        (let ((c (key-compare (car a) (car b))))
                          (if (/= c 0) (< c 0) (< (cdr a) (cdr b))))))))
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
