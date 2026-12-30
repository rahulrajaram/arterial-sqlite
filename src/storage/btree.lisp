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
    (replace cell keybytes :start1 2)
    (u64le-set cell (+ 2 kl) rowid)
    cell))

(defun %internal-cell (keybytes child)
  (let* ((kl (length keybytes))
         (cell (make-octet-vec (+ 2 kl 4))))
    (u16le-set cell 0 kl)
    (replace cell keybytes :start1 2)
    (u32le-set cell (+ 2 kl) child)
    cell))

(defun %cell-keylen (cell) (u16le-ref cell 0))
(defun %cell-keybytes (cell)
  (let ((kl (%cell-keylen cell)))
    (let ((out (make-octet-vec kl)))
      (replace out cell :start1 0 :start2 2 :end2 (+ 2 kl))
      out)))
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

(defun %internal-child-for (cells leftmost key)
  "Child to descend into when inserting KEY."
  (let ((child leftmost))
    (dolist (c cells child)
      (let ((ck (%cell-key c)))
        (when (>= (key-compare key ck) 0)
          (setq child (%cell-child c)))))))

(defun %leaf-insert-into (pager pid keybytes key rowid)
  "Insert into leaf PID.  Returns (values split-key-octets new-right-page)."
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (cells (%page-cells buf))
         (pos nil)
         (i 0))
    (dolist (c cells)
      (unless pos
        (when (< (%leaf-entry-compare key rowid c) 0)
          (setq pos i)))
      (incf i))
    (unless pos (setq pos (length cells)))
    (let* ((newcell (%leaf-cell keybytes rowid))
           (all (append (subseq cells 0 pos) (list newcell) (subseq cells pos))))
      (if (<= (%cells-byte-size all) (- +page-size+ +page-header-size+))
          (progn
            (%page-rewrite-cells buf all)
            (setf (bframe-dirty f) t)
            (pager-unpin-frame pager f)
            (values nil nil))
          ;; split: move the tail (by byte budget) into a fresh right sibling
          (let* ((half (/ (%cells-byte-size all) 2))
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
              (values sep-key npid)))))))

(defun %internal-insert-into (pager pid sep-key new-right)
  "Insert a separator into internal page PID.  Returns (values split-key new-right)."
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (cells (%page-cells buf))
         (newcell (%internal-cell sep-key new-right))
         (pos nil)
         (i 0))
    (dolist (c cells)
      (unless pos
        (when (< (key-compare (decode-tuple sep-key 0 (length sep-key)) (%cell-key c)) 0)
          (setq pos i)))
      (incf i))
    (unless pos (setq pos (length cells)))
    (let* ((all (append (subseq cells 0 pos) (list newcell) (subseq cells pos))))
      (if (<= (%cells-byte-size all) (- +page-size+ +page-header-size+))
          (progn
            (%page-rewrite-cells buf all)
            (setf (bframe-dirty f) t)
            (pager-unpin-frame pager f)
            (values nil nil))
          (let* ((half (/ (%cells-byte-size all) 2))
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
              (values sep-key2 npid)))))))

(defun %bt-insert (pager pid keybytes key rowid)
  "Insert into the subtree rooted at PID; returns (values split-key new-right)."
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (ptype (page-type buf)))
    (if (= ptype +pt-btree-leaf+)
        (progn
          (pager-unpin-frame pager f)
          (%leaf-insert-into pager pid keybytes key rowid))
        (let* ((cells (%page-cells buf))
               (child (%internal-child-for cells (page-extra buf) key)))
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

(defun %leaf-delete-from (pager pid key rowid)
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (cells (%page-cells buf))
         (keep nil)
         (removed nil))
    (dolist (c cells)
      (if (and (not removed)
               (= 0 (%leaf-entry-compare key rowid c)))
          (setq removed t)
          (push c keep)))
    (when removed
      (%page-rewrite-cells buf (nreverse keep))
      (setf (bframe-dirty f) t))
    (pager-unpin-frame pager f)
    removed))

(defun %bt-delete (pager pid key rowid)
  (let* ((f (pager-pin-frame pager pid))
         (buf (bframe-data f))
         (ptype (page-type buf))
         (child nil))
    (if (= ptype +pt-btree-leaf+)
        (progn (pager-unpin-frame pager f)
               (%leaf-delete-from pager pid key rowid))
        (progn
          (setq child (%internal-child-for (%page-cells buf) (page-extra buf) key))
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
             (buf (bframe-data f)))
        (when (= (page-type buf) +pt-btree-leaf+)
          (pager-unpin-frame pager f)
          (return-from %bt-find-leaf pid))
        (let ((prev (page-extra buf))
              (answer nil))
          (dolist (c (%page-cells buf))
            (unless answer
              (if (<= (key-compare lo (%cell-key c)) 0)
                  (setq answer prev)
                  (setq prev (%cell-child c)))))
          (unless answer (setq answer prev))
          (pager-unpin-frame pager f)
          (setq pid answer))))))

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
        (count 0)
        (guard 0))
    (loop while (and pid (> pid 0) (< guard 1000000))
          do (incf guard)
             (let* ((f (pager-pin-frame pager pid))
                    (buf (bframe-data f))
                    (cells (%page-cells buf))
                    (next (page-next buf))
                    (stop nil)
                    (hits nil))
               (pager-unpin-frame pager f)
               (dolist (c cells)
                 (unless stop
                   (let ((k (%cell-key c))
                         (rowid (%cell-rowid c)))
                     (cond ((and lo (< (key-compare k lo) 0)) nil)
                           ((and hi (> (key-compare k hi) 0)) (setq stop t))
                           (t (push (cons k rowid) hits))))))
               (dolist (h (nreverse hits))
                 (incf count)
                 (funcall fn (car h) (cdr h)))
               (if stop (return) (setq pid next))))
    count))

(defun btree-lookup (pager root key)
  "Every row id stored under KEY, in rowid order."
  (let ((out nil))
    (btree-range-scan pager root key key
                      (lambda (k rowid)
                        (declare (ignore k))
                        (push rowid out)))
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
                 (let* ((f (pager-pin-frame pager pid))
                        (buf (bframe-data f))
                        (ptype (page-type buf))
                        (extra (page-extra buf))
                        (next (page-next buf))
                        (cells (if (= ptype +pt-btree-leaf+) nil (%page-cells buf))))
                   (pager-unpin-frame pager f)
                   (if (= ptype +pt-btree-leaf+)
                       (push next stack)
                       (progn (push extra stack)
                              (dolist (c cells) (push (%cell-child c) stack))))))))
    out))

(defun btree-free-tree (pager root)
  "Recycle every page of the B+tree rooted at ROOT onto PAGER's free list."
  (let ((pages (btree-collect-pages pager root)))
    (dolist (pid pages)
      (pager-free-page pager pid))
    (length pages)))
