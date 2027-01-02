(in-package #:asql.storage)
;;; Slotted-page heap & catalog storage (M2)
;;;
;;; A heap is a doubly linked chain of slotted pages (page type +PT-HEAP+).
;;; Rows are encoded tuples; a row id is (PAGE-ID << 16) | SLOT.  Slots are never
;;; reused across pages, so row ids stay stable until a page is rewritten.
;;;
;;; The catalog is a chain of +PT-CATALOG+ pages holding one encoded blob that
;;; describes every table (name, columns, constraints, defaults, heap pages) and
;;; every index (name, table, columns, uniqueness, B+tree root page).

(defconstant +pt-overflow+ 6)
(defconstant +heap-overflow-tag+ #xff)
(defconstant +heap-overflow-magic-1+ #x4f) ; #\O
(defconstant +heap-overflow-magic-2+ #x56) ; #\V
(defconstant +heap-overflow-version+ #x01)
(defconstant +heap-overflow-cell-size+ 12)
(defconstant +overflow-chunk-size+ (- +page-size+ +page-header-size+))
(defconstant +heap-max-inline-len+ (- +page-size+ +page-header-size+ +slot-size+))

(defstruct heap
  pager
  first-page
  last-page)

(defun make-rowid (pid slot) (+ (ash pid 16) slot))
(defun rowid-page (rowid) (ash rowid -16))
(defun rowid-slot (rowid) (logand rowid #xffff))

(defun %overflow-cell-p (buf off len)
  "True when BUF[OFF..OFF+LEN) is an overflow row head cell."
  (and (= len +heap-overflow-cell-size+)
       (>= off 0)
       (<= (+ off +heap-overflow-cell-size+) (length buf))
       (= (aref buf off) +heap-overflow-tag+)
       (= (aref buf (+ off 1)) +heap-overflow-magic-1+)
       (= (aref buf (+ off 2)) +heap-overflow-magic-2+)
       (= (aref buf (+ off 3)) +heap-overflow-version+)))

(defun %encode-overflow-cell (dst off total-len ov-pid)
  "Write a 12-byte overflow head cell at DST[OFF..OFF+12)."
  (setf (aref dst off) +heap-overflow-tag+
        (aref dst (+ off 1)) +heap-overflow-magic-1+
        (aref dst (+ off 2)) +heap-overflow-magic-2+
        (aref dst (+ off 3)) +heap-overflow-version+)
  (u32le-set dst (+ off 4) total-len)
  (u32le-set dst (+ off 8) ov-pid)
  (+ off +heap-overflow-cell-size+))

(defun %overflow-owner (buf)
  "Owner (head overflow page id) stored at bytes 8..11 of a +PT-OVERFLOW+ page.
Blocks interior cross-row splices without enlarging the 12-byte head cell;
full head-pointer bitflip protection requires a future page CRC/checksum."
  (u32le-ref buf 8))

(defun %overflow-set-owner (buf owner-pid)
  "Record OWNER-PID (head overflow page id) at bytes 8..11 of a +PT-OVERFLOW+ page."
  (u32le-set buf 8 owner-pid)
  owner-pid)

(defun %overflow-collect-chain-pids (pager first-ov-pid visited)
  "Collect page ids belonging to the +PT-OVERFLOW+ chain rooted at FIRST-OV-PID.
Validates page type, owner-pid == FIRST-OV-PID, sequential page index, chunk
length, bounds, and cycle freedom using VISITED.  Stops immediately on any
mismatch so corrupt pointers never free unrelated pages."
  (let ((n-pages (pg-n-pages pager))
        (owner (if (and first-ov-pid (integerp first-ov-pid) (> first-ov-pid 0))
                   first-ov-pid
                   0))
        (pid 0)
        (seq 0)
        (pids nil))
    (setq pid owner)
    (loop while (and pid (> pid 0) (< pid n-pages) (< seq n-pages)
                     (not (gethash pid visited)))
          do (let ((f (pager-pin-frame pager pid))
                   (valid nil)
                   (next 0))
               (unwind-protect
                    (let* ((buf (bframe-data f))
                           (chunk (page-nslots buf)))
                      (when (and (= (page-type buf) +pt-overflow+)
                                 (= (%overflow-owner buf) owner)
                                 (= (page-extra buf) seq)
                                 (> chunk 0)
                                 (<= chunk +overflow-chunk-size+))
                        (setq valid t
                              next (page-next buf))))
                 (pager-unpin-frame pager f))
               (unless valid
                 (return))
               (setf (gethash pid visited) t)
               (push pid pids)
               (incf seq)
               (setq pid next)))
    pids))

(defun %overflow-free-chain (pager first-ov-pid &optional visited)
  "Recycle a linked chain of +PT-OVERFLOW+ pages onto PAGER's free list.
Guards against cycles, out-of-range page ids, cross-row splices, and non-overflow pages."
  (let* ((seen (or visited (make-hash-table :test 'eql)))
         (pids (%overflow-collect-chain-pids pager first-ov-pid seen)))
    (dolist (p pids)
      (pager-free-page pager p))
    (length pids)))

(defun %overflow-write-chain (pager bytes len)
  "Write LEN octets of BYTES into a linked chain of +PT-OVERFLOW+ pages.
Holds at most 1 pinned frame at a time and frees any allocated pages on failure."
  (when (or (not (integerp len)) (<= len 0) (> len #xffffffff))
    (error 'sql-runtime-error
           :message (format nil "row of ~D bytes exceeds maximum overflow row size" len)))
  (let ((first-pid nil)
        (prev-pid nil)
        (allocated nil)
        (pending-pid nil)
        (pos 0)
        (seq 0)
        (ok nil))
    (unwind-protect
         (progn
           (loop while (< pos len)
                 do (let ((chunk (min +overflow-chunk-size+ (- len pos)))
                          (cur-frame nil)
                          (cur-pid nil))
                      (unwind-protect
                           (progn
                             (multiple-value-setq (cur-frame cur-pid)
                               (%pager-alloc-and-pin pager +pt-overflow+))
                             (setq pending-pid cur-pid)
                             (push cur-pid allocated)
                             (setq pending-pid nil)
                             (unless first-pid
                               (setq first-pid cur-pid))
                             (let ((buf (bframe-data cur-frame)))
                               (page-set-nslots buf chunk)
                               (page-set-next buf 0)
                               (%overflow-set-owner buf first-pid)
                               (page-set-extra buf seq)
                               (%copy-octets buf +page-header-size+ bytes pos chunk)
                               (setf (bframe-dirty cur-frame) t)))
                        (when cur-frame
                          (pager-unpin-frame pager cur-frame)
                          (setq cur-frame nil)))
                      (when prev-pid
                        (let ((pf (pager-pin-frame pager prev-pid)))
                          (unwind-protect
                               (progn
                                 (page-set-next (bframe-data pf) cur-pid)
                                 (setf (bframe-dirty pf) t))
                            (pager-unpin-frame pager pf))))
                      (setq prev-pid cur-pid)
                      (incf pos chunk)
                      (incf seq)))
           (setq ok t)
           first-pid)
      (unless ok
        (when pending-pid
          (ignore-errors (pager-free-page pager pending-pid)))
        (dolist (p allocated)
          (ignore-errors (pager-free-page pager p)))))))

(defun %overflow-read-chain (pager first-ov-pid total-len)
  "Reassemble TOTAL-LEN octets from the +PT-OVERFLOW+ chain at FIRST-OV-PID.
Validates the entire chain (type, owner-pid, seq, chunk-len, bounds, cycle freedom,
and exact final byte count) BEFORE allocating the final TOTAL-LEN output vector."
  (let ((n-pages (pg-n-pages pager)))
    (when (or (not (integerp total-len)) (<= total-len 0))
      (error 'io-error
             :message (format nil "corrupt overflow cell: invalid total length ~S" total-len)))
    (when (or (not (integerp first-ov-pid)) (<= first-ov-pid 0) (>= first-ov-pid n-pages))
      (error 'io-error
             :message (format nil "corrupt overflow cell: invalid overflow page id ~S" first-ov-pid)))
    (when (> total-len (* n-pages +overflow-chunk-size+))
      (error 'io-error
             :message (format nil "corrupt overflow cell: total length ~D exceeds database capacity"
                              total-len)))
    (let ((visited (make-hash-table :test 'eql))
          (chunks nil)
          (pid first-ov-pid)
          (pos 0)
          (seq 0))
      (loop while (not (zerop pid))
            do (when (or (< pid 0) (>= pid n-pages))
                 (error 'io-error
                        :message (format nil "corrupt overflow chain: invalid page id ~D" pid)))
               (when (or (gethash pid visited) (>= seq n-pages))
                 (error 'io-error
                        :message (format nil "corrupt overflow chain: cycle detected at page ~D" pid)))
               (setf (gethash pid visited) t)
               (let ((f (pager-pin-frame pager pid))
                     (next 0))
                 (unwind-protect
                      (let* ((buf (bframe-data f))
                             (ptype (page-type buf))
                             (owner (%overflow-owner buf))
                             (pseq (page-extra buf))
                             (chunk (page-nslots buf)))
                        (unless (= ptype +pt-overflow+)
                          (error 'io-error
                                 :message (format nil "corrupt overflow chain: page ~D has type ~D, expected ~D"
                                                  pid ptype +pt-overflow+)))
                        (unless (= owner first-ov-pid)
                          (error 'io-error
                                 :message (format nil "corrupt overflow chain: page ~D owner mismatch (got ~D, expected ~D)"
                                                  pid owner first-ov-pid)))
                        (unless (= pseq seq)
                          (error 'io-error
                                 :message (format nil "corrupt overflow chain: page ~D sequence mismatch (got ~D, expected ~D)"
                                                  pid pseq seq)))
                        (when (or (<= chunk 0) (> chunk +overflow-chunk-size+))
                          (error 'io-error
                                 :message (format nil "corrupt overflow chain: invalid chunk length ~D on page ~D"
                                                  chunk pid)))
                        (when (> (+ pos chunk) total-len)
                          (error 'io-error
                                 :message (format nil "corrupt overflow chain: payload exceeds declared length ~D"
                                                  total-len)))
                        (let ((copy (make-octet-vec chunk)))
                          (%copy-octets copy 0 buf +page-header-size+ chunk)
                          (push copy chunks))
                        (incf pos chunk)
                        (setq next (page-next buf)))
                   (pager-unpin-frame pager f))
                 (incf seq)
                 (setq pid next)))
      (unless (= pos total-len)
        (error 'io-error
               :message (format nil "corrupt overflow chain: truncated payload (got ~D of ~D bytes)"
                                pos total-len)))
      (let ((out (make-octet-vec total-len))
            (off 0))
        (dolist (c (nreverse chunks) out)
          (let ((clen (length c)))
            (%copy-octets out off c 0 clen)
            (incf off clen)))))))

(defun %heap-init-page (pager pid prev)
  (let ((f (pager-pin-frame pager pid)))
    (unwind-protect
         (let ((buf (bframe-data f)))
           (page-init buf +pt-heap+)
           (page-set-extra buf prev)
           (setf (bframe-dirty f) t))
      (pager-unpin-frame pager f)))
  pid)

(defun heap-create (pager)
  "Allocate a brand new (empty) heap."
  (multiple-value-bind (f pid) (%pager-alloc-and-pin pager +pt-heap+)
    (unwind-protect
         (page-set-extra (bframe-data f) 0)
      (pager-unpin-frame pager f))
    (make-heap :pager pager :first-page pid :last-page pid)))

(defun heap-open (pager first-page last-page)
  "Re-attach to an existing heap chain stored in the catalog."
  (make-heap :pager pager
             :first-page (if (and first-page (> first-page 0)) first-page 0)
             :last-page (if (and last-page (> last-page 0)) last-page 0)))

(defun %heap-append-page (heap last-pid)
  (let ((pager (heap-pager heap)))
    (multiple-value-bind (nf new) (%pager-alloc-and-pin pager +pt-heap+)
      (unwind-protect
           (progn
             (page-set-extra (bframe-data nf) last-pid)
             (let ((f (pager-pin-frame pager last-pid)))
               (unwind-protect
                    (progn
                      (page-set-next (bframe-data f) new)
                      (setf (bframe-dirty f) t))
                 (pager-unpin-frame pager f))))
        (pager-unpin-frame pager nf))
      (setf (heap-last-page heap) new)
      new)))

(defun %heap-insert-raw-cell (heap cell-bytes cell-len)
  "Insert CELL-BYTES[0..CELL-LEN) into HEAP and return its row id."
  (let ((pager (heap-pager heap)))
    (when (or (= (heap-last-page heap) 0) (< (heap-last-page heap) 0))
      (let ((h (heap-create pager)))
        (setf (heap-first-page heap) (heap-first-page h)
              (heap-last-page heap) (heap-last-page h))))
    (let ((pid (heap-last-page heap)))
      (loop
        (let* ((f (pager-pin-frame pager pid))
               (slot nil))
          (unwind-protect
               (let ((buf (bframe-data f)))
                 (setq slot (page-insert-cell buf cell-bytes cell-len))
                 (when slot
                   (setf (bframe-dirty f) t)))
            (pager-unpin-frame pager f))
          (if slot
              (return-from %heap-insert-raw-cell (make-rowid pid slot))
              (setq pid (%heap-append-page heap pid))))))))

(defun heap-insert (heap values)
  "Append VALUES to HEAP and return its row id."
  (let* ((bytes (encode-tuple values))
         (len (length bytes))
         (pager (heap-pager heap)))
    (if (<= len +heap-max-inline-len+)
        (%heap-insert-raw-cell heap bytes len)
        (let ((ov-cell (make-octet-vec +heap-overflow-cell-size+))
              (ov-pid nil)
              (installed nil))
          (unwind-protect
               (progn
                 (setq ov-pid (%overflow-write-chain pager bytes len))
                 (%encode-overflow-cell ov-cell 0 len ov-pid)
                 (let ((rid (%heap-insert-raw-cell heap ov-cell +heap-overflow-cell-size+)))
                   (setq installed t)
                   rid))
            (when (and ov-pid (not installed))
              (ignore-errors (%overflow-free-chain pager ov-pid))))))))

(defun heap-get (heap rowid)
  "The value vector stored at ROWID, or NIL when the slot is dead."
  (let ((pid (rowid-page rowid))
        (slot (rowid-slot rowid))
        (pager (heap-pager heap)))
    (when (or (<= pid 0) (< pid (heap-first-page heap)) (>= pid (pg-n-pages pager)))
      (return-from heap-get nil))
    (let ((is-ov nil)
          (ov-total 0)
          (ov-pid 0)
          (val nil))
      (let ((f (pager-pin-frame pager pid)))
        (unwind-protect
             (let* ((buf (bframe-data f))
                    (nslots (page-nslots buf)))
               (when (and (>= slot 0) (< slot nslots))
                 (let ((len (page-slot-length buf slot)))
                   (when (> len 0)
                     (let ((off (page-slot-offset buf slot)))
                       (if (%overflow-cell-p buf off len)
                           (setq is-ov t
                                 ov-total (u32le-ref buf (+ off 4))
                                 ov-pid (u32le-ref buf (+ off 8)))
                           (setq val (decode-tuple buf off (+ off len)))))))))
          (pager-unpin-frame pager f)))
      (if is-ov
          (let ((ov-bytes (%overflow-read-chain pager ov-pid ov-total)))
            (decode-tuple ov-bytes 0 ov-total))
          val))))

(defun heap-update (heap rowid values)
  "Overwrite ROWID with VALUES; returns the (possibly relocated) row id."
  (let* ((bytes (encode-tuple values))
         (len (length bytes))
         (pager (heap-pager heap))
         (pid (rowid-page rowid))
         (slot (rowid-slot rowid)))
    (if (<= len +heap-max-inline-len+)
        (let ((ok nil)
              (old-ov-pid nil))
          (when (and (> pid 0) (< pid (pg-n-pages pager)))
            (let ((f (pager-pin-frame pager pid)))
              (unwind-protect
                   (let* ((buf (bframe-data f))
                          (old-len (if (and (>= slot 0) (< slot (page-nslots buf)))
                                       (page-slot-length buf slot)
                                       0)))
                     (when (> old-len 0)
                       (let ((off (page-slot-offset buf slot)))
                         (when (%overflow-cell-p buf off old-len)
                           (setq old-ov-pid (u32le-ref buf (+ off 8))))
                         (when (page-replace-cell buf slot bytes len)
                           (setf (bframe-dirty f) t
                                 ok t)))))
                (pager-unpin-frame pager f))))
          (if ok
              (progn
                (when old-ov-pid
                  (%overflow-free-chain pager old-ov-pid))
                rowid)
              (let ((new-rid (%heap-insert-raw-cell heap bytes len)))
                (heap-delete heap rowid)
                new-rid)))
        (let ((ov-cell (make-octet-vec +heap-overflow-cell-size+))
              (ov-pid nil)
              (ok nil)
              (installed nil)
              (old-ov-pid nil))
          (unwind-protect
               (progn
                 (setq ov-pid (%overflow-write-chain pager bytes len))
                 (%encode-overflow-cell ov-cell 0 len ov-pid)
                 (when (and (> pid 0) (< pid (pg-n-pages pager)))
                   (let ((f (pager-pin-frame pager pid)))
                     (unwind-protect
                          (let* ((buf (bframe-data f))
                                 (old-len (if (and (>= slot 0) (< slot (page-nslots buf)))
                                              (page-slot-length buf slot)
                                              0)))
                            (when (> old-len 0)
                              (let ((off (page-slot-offset buf slot)))
                                (when (%overflow-cell-p buf off old-len)
                                  (setq old-ov-pid (u32le-ref buf (+ off 8))))
                                (when (page-replace-cell buf slot ov-cell +heap-overflow-cell-size+)
                                  (setf (bframe-dirty f) t
                                        ok t
                                        installed t)))))
                       (pager-unpin-frame pager f))))
                 (if ok
                     (progn
                       (when old-ov-pid
                         (%overflow-free-chain pager old-ov-pid))
                       rowid)
                     (let ((new-rid (%heap-insert-raw-cell heap ov-cell +heap-overflow-cell-size+)))
                       (setq installed t)
                       (heap-delete heap rowid)
                       new-rid)))
            (when (and ov-pid (not installed))
              (ignore-errors (%overflow-free-chain pager ov-pid))))))))

(defun heap-delete (heap rowid)
  "Mark ROWID's slot dead and free its overflow chain, if any."
  (let* ((pager (heap-pager heap))
         (pid (rowid-page rowid))
         (slot (rowid-slot rowid))
         (old-ov-pid nil))
    (unless (or (<= pid 0) (>= pid (pg-n-pages pager)))
      (let ((f (pager-pin-frame pager pid)))
        (unwind-protect
             (let* ((buf (bframe-data f))
                    (old-len (if (and (>= slot 0) (< slot (page-nslots buf)))
                                 (page-slot-length buf slot)
                                 0)))
               (when (> old-len 0)
                 (let ((off (page-slot-offset buf slot)))
                   (when (%overflow-cell-p buf off old-len)
                     (setq old-ov-pid (u32le-ref buf (+ off 8))))))
               (page-delete-cell buf slot)
               (setf (bframe-dirty f) t))
          (pager-unpin-frame pager f)))
      (when old-ov-pid
        (%overflow-free-chain pager old-ov-pid)))
    t))

(defun heap-scan-with-rowids (heap)
  "Every live row of HEAP as (ROWID . VALUE-VECTOR), in page-chain order."
  (let ((pager (heap-pager heap))
        (pid (heap-first-page heap))
        (guard 0)
        (out nil))
    (loop while (and pid (> pid 0) (< guard 1000000))
          do (incf guard)
             (let ((f (pager-pin-frame pager pid))
                   (next 0)
                   (ov-pending nil))
               (unwind-protect
                    (let* ((buf (bframe-data f))
                           (n (page-nslots buf))
                           (pid-base (* pid 65536))
                           (soff +page-header-size+))
                      (setq next (page-next buf))
                      (dotimes (i n)
                        (let ((len (+ (aref buf (+ soff 2))
                                      (* (aref buf (+ soff 3)) 256))))
                          (when (> len 0)
                            (let ((off (+ (aref buf soff)
                                          (* (aref buf (+ soff 1)) 256))))
                              (if (%overflow-cell-p buf off len)
                                  (let ((cell (cons (+ pid-base i) nil)))
                                    (push cell out)
                                    (push (list cell
                                                (u32le-ref buf (+ off 4))
                                                (u32le-ref buf (+ off 8)))
                                          ov-pending))
                                  (push (cons (+ pid-base i)
                                              (decode-tuple buf off (+ off len)))
                                        out)))))
                        (incf soff +slot-size+)))
                 (pager-unpin-frame pager f))
               (dolist (ov ov-pending)
                 (let* ((cell (first ov))
                        (tlen (second ov))
                        (opid (third ov))
                        (ov-bytes (%overflow-read-chain pager opid tlen)))
                   (setf (cdr cell) (decode-tuple ov-bytes 0 tlen))))
               (setq pid next)))
    (nreverse out)))

(defun heap-scan (heap)
  "Every live row of HEAP, in page-chain order, as a list of value vectors."
  (let ((out nil))
    (dolist (e (heap-scan-with-rowids heap) (nreverse out))
      (push (cdr e) out))))

(defun %row-encoded-length (row)
  "Exact encoded tuple byte length for vector or list ROW."
  (let ((total 0))
    (if (vectorp row)
        (dotimes (i (length row) total)
          (incf total (%value-encoded-length (aref row i))))
        (dolist (v row total)
          (incf total (%value-encoded-length v))))))

(defun %encode-row-into (buf pos row)
  "Encode vector or list ROW directly into BUF at POS; returns end offset."
  (if (vectorp row)
      (dotimes (i (length row) pos)
        (setq pos (%put-value buf pos (aref row i))))
      (dolist (v row pos)
        (setq pos (%put-value buf pos v)))))

(defun heap-build (pager rows)
  "Build a fresh heap holding ROWS; returns (values heap row-ids).
Encodes tuples straight into pinned page buffers without per-row scratch vectors
or per-row header updates."
  (multiple-value-bind (f pid) (%pager-alloc-and-pin pager +pt-heap+)
    (let* ((h (make-heap :pager pager :first-page pid :last-page pid))
           (ids nil)
           (max-cell (- +page-size+ +page-header-size+)))
      (when (null rows)
        (pager-unpin-frame pager f)
        (return-from heap-build (values h nil)))
      (let ((buf (bframe-data f))
            (pid-base (* pid 65536))
            (nslots 0)
            (free-start +page-header-size+)
            (free-end +page-size+)
            (built-heap-pids (list pid))
            (built-ov-pids nil)
            (build-ok nil))
        (unwind-protect
             (progn
               (dolist (r rows)
                 (let* ((len (%row-encoded-length r))
                        (overflow-p (> (+ +slot-size+ len) max-cell))
                        (cell-len (if overflow-p +heap-overflow-cell-size+ len))
                        (need (+ +slot-size+ cell-len)))
                   (when (and overflow-p (> len #xffffffff))
                     (error 'sql-runtime-error
                            :message (format nil "row of ~D bytes exceeds maximum overflow row size"
                                             len)))
                   (when (> need (- free-end free-start))
                     ;; Flush & unpin current page before allocating/linking the next
                     ;; so at most 1 frame is pinned at any instant.
                     (let ((prev-pid pid)
                           (npid nil))
                       (page-set-nslots buf nslots)
                       (page-set-free-start buf free-start)
                       (page-set-free-end buf free-end)
                       (setf (bframe-dirty f) t)
                       (pager-unpin-frame pager f)
                       (setq f nil buf nil)
                       (multiple-value-bind (nf new-pid) (%pager-alloc-and-pin pager +pt-heap+)
                         (unwind-protect
                              (progn
                                (setq npid new-pid)
                                (push npid built-heap-pids)
                                (page-set-extra (bframe-data nf) prev-pid)
                                (setf (bframe-dirty nf) t))
                           (pager-unpin-frame pager nf)))
                       (let ((pf (pager-pin-frame pager prev-pid)))
                         (unwind-protect
                              (progn
                                (page-set-next (bframe-data pf) npid)
                                (setf (bframe-dirty pf) t))
                           (pager-unpin-frame pager pf)))
                       (setf (heap-last-page h) npid)
                       (setq f (pager-pin-frame pager npid)
                             pid npid
                             buf (bframe-data f)
                             pid-base (* npid 65536)
                             nslots 0
                             free-start +page-header-size+
                             free-end +page-size+)))
                   (let ((end (- free-end cell-len)))
                     (if overflow-p
                         (let* ((bytes (make-octet-vec len))
                                (end-pos (%encode-row-into bytes 0 r))
                                (ov-pid nil))
                           (unless (= end-pos len)
                             (error 'io-error
                                    :message (format nil "overflow row encoding length mismatch (~D vs ~D)"
                                                     end-pos len)))
                           ;; Flush & unpin the heap page around %overflow-write-chain
                           ;; so at most 1 frame is pinned at any instant.
                           (page-set-nslots buf nslots)
                           (page-set-free-start buf free-start)
                           (page-set-free-end buf free-end)
                           (setf (bframe-dirty f) t)
                           (pager-unpin-frame pager f)
                           (setq f nil buf nil)
                           (setq ov-pid (%overflow-write-chain pager bytes len))
                           (push ov-pid built-ov-pids)
                           (setq f (pager-pin-frame pager pid)
                                 buf (bframe-data f))
                           (%encode-overflow-cell buf end len ov-pid)
                           (setf (aref buf free-start) (logand end #xff)
                                 (aref buf (+ free-start 1)) (logand (ash end -8) #xff)
                                 (aref buf (+ free-start 2)) (logand cell-len #xff)
                                 (aref buf (+ free-start 3)) (logand (ash cell-len -8) #xff))
                           (setf (bframe-dirty f) t))
                         (progn
                           (%encode-row-into buf end r)
                           (setf (aref buf free-start) (logand end #xff)
                                 (aref buf (+ free-start 1)) (logand (ash end -8) #xff)
                                 (aref buf (+ free-start 2)) (logand cell-len #xff)
                                 (aref buf (+ free-start 3)) (logand (ash cell-len -8) #xff))))
                     (push (+ pid-base nslots) ids)
                     (incf nslots)
                     (setq free-end end)
                     (incf free-start +slot-size+))))
               (setq build-ok t))
          (when f
            (page-set-nslots buf nslots)
            (page-set-free-start buf free-start)
            (page-set-free-end buf free-end)
            (setf (bframe-dirty f) t)
            (pager-unpin-frame pager f)
            (setq f nil))
          (unless build-ok
            (dolist (ov built-ov-pids)
              (ignore-errors (%overflow-free-chain pager ov)))
            ;; Free heap pages directly (not heap-free-chain) to avoid double-freeing
            ;; overflow chains already tracked in BUILT-OV-PIDS.
            (dolist (hp built-heap-pids)
              (ignore-errors (pager-free-page pager hp))))))
      (values h (nreverse ids)))))

(defun heap-free-chain (pager first-page)
  "Recycle every page of the chain that starts at FIRST-PAGE (heap or catalog)
onto PAGER's free list, including overflow chains referenced by live heap slots.
Returns the number of pages released."
  (let ((pid (if (and first-page (integerp first-page) (> first-page 0)) first-page 0))
        (n-pages (pg-n-pages pager))
        (guard 0)
        (visited (make-hash-table :test 'eql))
        (pids nil)
        (ov-heads nil))
    (loop while (and pid (> pid 0) (< pid n-pages) (< guard n-pages)
                     (not (gethash pid visited)))
          do (incf guard)
             (setf (gethash pid visited) t)
             (let ((f (pager-pin-frame pager pid))
                   (next 0))
               (unwind-protect
                    (let ((buf (bframe-data f)))
                      (setq next (page-next buf))
                      (when (= (page-type buf) +pt-heap+)
                        (let ((n (page-nslots buf))
                              (soff +page-header-size+))
                          (dotimes (i n)
                            (when (> (+ soff +slot-size+) +page-size+)
                              (return))
                            (let ((len (+ (aref buf (+ soff 2))
                                          (* (aref buf (+ soff 3)) 256))))
                              (when (= len +heap-overflow-cell-size+)
                                (let ((off (+ (aref buf soff)
                                              (* (aref buf (+ soff 1)) 256))))
                                  (when (%overflow-cell-p buf off len)
                                    (push (u32le-ref buf (+ off 8)) ov-heads)))))
                            (incf soff +slot-size+)))))
                 (pager-unpin-frame pager f))
               (push pid pids)
               (setq pid next)))
    ;; Collect all reachable overflow pages via the shared validator so cycles,
    ;; cross-row splices, or corrupt pointers never double-free or touch live rows.
    (dolist (ov ov-heads)
      (dolist (opid (%overflow-collect-chain-pids pager ov visited))
        (push opid pids)))
    ;; collect the whole chain before releasing anything: freeing a page
    ;; overwrites its NEXT pointer with the free-list link
    (dolist (p pids)
      (pager-free-page pager p))
    (length pids)))

;;;; ---------------------------------------------------------------------------
;;;; Catalog encoding
;;;; ---------------------------------------------------------------------------

(defun %cat-u8 (out v) (vector-push-extend (logand v #xff) out))
(defun %cat-u32 (out v)
  (vector-push-extend (logand v #xff) out)
  (vector-push-extend (logand (ash v -8) #xff) out)
  (vector-push-extend (logand (ash v -16) #xff) out)
  (vector-push-extend (logand (ash v -24) #xff) out))

(defun %cat-str (out s)
  (if (null s)
      (%cat-u32 out #xffffffff)
      (let ((b (string-to-utf8 s)))
        (%cat-u32 out (length b))
        (dotimes (i (length b)) (vector-push-extend (aref b i) out)))))

(defstruct cat-rdr buf (pos 0) end)

(defun %rd-u8 (r)
  (when (>= (cat-rdr-pos r) (cat-rdr-end r))
    (error 'io-error :message "truncated catalog: u8 past end"))
  (let ((v (aref (cat-rdr-buf r) (cat-rdr-pos r))))
    (incf (cat-rdr-pos r))
    v))

(defun %rd-u32 (r)
  (when (> (+ (cat-rdr-pos r) 4) (cat-rdr-end r))
    (error 'io-error :message "truncated catalog: u32 past end"))
  (let ((v (u32le-ref (cat-rdr-buf r) (cat-rdr-pos r))))
    (incf (cat-rdr-pos r) 4)
    v))

(defun %rd-str (r)
  (let ((len (%rd-u32 r)))
    (when (= len #xffffffff)
      (return-from %rd-str nil))
    (let ((start (cat-rdr-pos r)))
      (when (> (+ start len) (cat-rdr-end r))
        (error 'io-error :message "truncated catalog: string past end"))
      (incf (cat-rdr-pos r) len)
      (utf8-to-string (cat-rdr-buf r) start (+ start len)))))

(defun catalog-encode (catalog)
  "Encode CATALOG (a plist of :TABLES and :INDEXES plists) into an octet vector."
  (let ((out (make-array 512 :element-type '(unsigned-byte 8)
                             :fill-pointer 0 :adjustable t))
        (tables (getf catalog :tables))
        (indexes (getf catalog :indexes)))
    (%cat-u32 out (length tables))
    (dolist (tbl tables)
      (%cat-str out (getf tbl :name))
      (%cat-u32 out (or (getf tbl :heap-first) 0))
      (%cat-u32 out (or (getf tbl :heap-last) 0))
      (let ((cols (getf tbl :columns)))
        (%cat-u32 out (length cols))
        (dolist (c cols)
          (%cat-str out (getf c :name))
          (%cat-str out (getf c :type))
          (%cat-u8 out (if (getf c :not-null) 1 0))
          (%cat-u8 out (if (getf c :primary-key) 1 0))
          (%cat-u8 out (if (getf c :unique) 1 0))
          (%cat-str out (getf c :default))
          ;; column CHECK constraint expressions
          (let ((checks (getf c :checks)))
            (%cat-u32 out (length checks))
            (dolist (s checks) (%cat-str out s)))
          ;; COLUMN FOREIGN KEY specs: (parent-table parent-columns action ...)
          (let ((fks (getf c :fks)))
            (%cat-u32 out (length fks))
            (dolist (fk fks)
              (%cat-str out (first fk))
              (let ((pcols (second fk)))
                (%cat-u32 out (length pcols))
                (dolist (p pcols) (%cat-str out p)))
              (%cat-str out (let ((a (third fk)))
                              (and a (string-downcase (symbol-name a)))))
              (%cat-u8 out (if (fourth fk) 1 0))
              (%cat-u8 out (if (fifth fk) 1 0))))
          ;; column COLLATE
          (%cat-str out (or (getf c :collation) "BINARY"))
          ;; generated column expression text and storage class
          (%cat-str out (getf c :generated))
          (%cat-u8 out (if (getf c :generated-stored) 1 0)))
        ;; table-level CHECK constraint expressions
        (let ((checks (getf tbl :checks)))
          (%cat-u32 out (length checks))
          (dolist (s checks) (%cat-str out s)))
        ;; table options
        (%cat-u8 out (if (getf tbl :strict) 1 0))
        (%cat-u8 out (if (getf tbl :without-rowid) 1 0))))
    (%cat-u32 out (length indexes))
    (dolist (ix indexes)
      (%cat-str out (getf ix :name))
      (%cat-str out (getf ix :table))
      (%cat-u8 out (if (getf ix :unique) 1 0))
      (%cat-u32 out (or (getf ix :btree-root) 0))
      (let ((cols (getf ix :columns)))
        (%cat-u32 out (length cols))
        (dolist (c cols) (%cat-str out c)))
      ;; expression index keys (empty for a plain column index)
      (let ((keys (getf ix :key-exprs)))
        (%cat-u32 out (length keys))
        (dolist (s keys) (%cat-str out s))))
    (let* ((n (length out))
           (res (make-octet-vec n)))
      (%copy-octets res 0 out 0 n))))

(defun catalog-decode (bytes)
  "Decode an octet vector produced by CATALOG-ENCODE back into a plist."
  (let* ((r (make-cat-rdr :buf bytes :pos 0 :end (length bytes)))
         (ntables (%rd-u32 r))
         (tables nil)
         (indexes nil))
    (dotimes (i ntables)
      (let* ((name (%rd-str r))
             (heap-first (%rd-u32 r))
             (heap-last (%rd-u32 r))
             (ncols (%rd-u32 r))
             (cols nil)
             (tchecks nil)
             (tstrict nil)
             (twithout nil))
        (dotimes (j ncols)
          (let* ((cn (%rd-str r))
                 (ct (%rd-str r))
                 (not-null (= 1 (%rd-u8 r)))
                 (pk (= 1 (%rd-u8 r)))
                 (uniq (= 1 (%rd-u8 r)))
                 (def (%rd-str r))
                 (nchk (%rd-u32 r))
                 (checks nil)
                 (fks nil))
            (dotimes (k nchk) (push (%rd-str r) checks))
            (let ((nfk (%rd-u32 r)))
              (dotimes (k nfk)
                (let* ((ptable (%rd-str r))
                       (np (%rd-u32 r))
                       (pcols nil))
                  (dotimes (m np) (push (%rd-str r) pcols))
                  (let ((act (%rd-str r))
                        (deferrable (= 1 (%rd-u8 r)))
                        (init-def (= 1 (%rd-u8 r))))
                    (push (list ptable (nreverse pcols)
                                (if act (intern (string-upcase act) :keyword) :no-action)
                                deferrable init-def)
                          fks)))))
            (let ((coll (%rd-str r))
                  (gen (%rd-str r))
                  (genstored (= 1 (%rd-u8 r))))
              (push (list :name cn :type ct :not-null not-null
                          :primary-key pk :unique uniq :default def
                          :checks (nreverse checks) :fks (nreverse fks)
                          :collation coll :generated gen
                          :generated-stored genstored)
                    cols))))
        (let ((ntchk (%rd-u32 r))
              (tc nil))
          (dotimes (k ntchk) (push (%rd-str r) tc))
          (setq tchecks (nreverse tc)))
        (setq tstrict (= 1 (%rd-u8 r))
              twithout (= 1 (%rd-u8 r)))
        (push (list :name name :columns (nreverse cols)
                    :checks tchecks
                    :heap-first heap-first :heap-last heap-last
                    :strict tstrict :without-rowid twithout)
              tables)))
    (let ((nidx (%rd-u32 r)))
      (dotimes (i nidx)
        (let* ((name (%rd-str r))
               (table (%rd-str r))
               (uniq (= 1 (%rd-u8 r)))
               (root (%rd-u32 r))
               (ncols (%rd-u32 r))
               (cols nil))
          (dotimes (j ncols) (push (%rd-str r) cols))
          (let ((nkeys (%rd-u32 r))
                (keys nil))
            (dotimes (k nkeys) (push (%rd-str r) keys))
            (push (list :name name :table table :unique uniq
                        :btree-root root :columns (nreverse cols)
                        :key-exprs (nreverse keys))
                  indexes)))))
    (list :tables (nreverse tables) :indexes (nreverse indexes))))

(defconstant +catalog-chunk+ (- +page-size+ +page-header-size+))

(defun catalog-write (pager catalog)
  "Store CATALOG in a fresh chain of catalog pages; returns the first page id."
  (let* ((bytes (catalog-encode catalog))
         (len (length bytes))
         (nchunks (max 1 (ceiling len +catalog-chunk+)))
         (pids nil)
         (pos 0))
    (dotimes (i nchunks)
      (multiple-value-bind (f pid) (%pager-alloc-and-pin pager +pt-catalog+)
        (unwind-protect
             (let ((buf (bframe-data f))
                   (chunk (max 0 (min +catalog-chunk+ (- len pos)))))
               (when (> chunk 0)
                 (%copy-octets buf +page-header-size+ bytes pos chunk))
               (incf pos chunk))
          (pager-unpin-frame pager f))
        (push pid pids)))
    (let ((chain (nreverse pids)))
      (do ((c chain (cdr c)))
          ((null c))
        (let ((pid (car c))
              (next (if (cdr c) (cadr c) 0)))
          (let ((f (pager-pin-frame pager pid)))
            (unwind-protect
                 (progn
                   (page-set-next (bframe-data f) next)
                   (setf (bframe-dirty f) t))
              (pager-unpin-frame pager f)))))
      (setf (pg-catalog-root pager) (car chain))
      (car chain))))

(defun catalog-read (pager root)
  "Read the catalog chain starting at ROOT; NIL when the database is empty."
  (when (or (null root) (not (integerp root)) (<= root 0))
    (return-from catalog-read nil))
  (let ((chunks nil)
        (pid root)
        (guard 0))
    (loop while (and pid (> pid 0) (< guard 100000))
          do (incf guard)
             (let ((f (pager-pin-frame pager pid))
                   (next 0)
                   (copy (make-octet-vec +catalog-chunk+)))
               (unwind-protect
                    (let ((buf (bframe-data f)))
                      (setq next (page-next buf))
                      (%copy-octets copy 0 buf +page-header-size+ +catalog-chunk+))
                 (pager-unpin-frame pager f))
               (push copy chunks)
               (setq pid next)))
    (let* ((list (nreverse chunks))
           (all (make-octet-vec (* (length list) +catalog-chunk+)))
           (off 0))
      (dolist (c list)
        (%copy-octets all off c 0 (length c))
        (incf off (length c)))
      (catalog-decode all))))
