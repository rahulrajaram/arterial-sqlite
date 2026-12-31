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

(defstruct heap
  pager
  first-page
  last-page)

(defun make-rowid (pid slot) (+ (ash pid 16) slot))
(defun rowid-page (rowid) (ash rowid -16))
(defun rowid-slot (rowid) (logand rowid #xffff))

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

(defun heap-insert (heap values)
  "Append VALUES to HEAP and return its row id."
  (let* ((bytes (encode-tuple values))
         (len (length bytes))
         (pager (heap-pager heap)))
    (when (> (+ len +slot-size+) (- +page-size+ +page-header-size+))
      (error 'sql-runtime-error
             :message (format nil "row of ~D bytes does not fit a ~D byte page"
                              len +page-size+)))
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
                 (setq slot (page-insert-cell buf bytes len))
                 (when slot
                   (setf (bframe-dirty f) t)))
            (pager-unpin-frame pager f))
          (if slot
              (return-from heap-insert (make-rowid pid slot))
              (setq pid (%heap-append-page heap pid))))))))

(defun heap-get (heap rowid)
  "The value vector stored at ROWID, or NIL when the slot is dead."
  (let ((pid (rowid-page rowid))
        (slot (rowid-slot rowid)))
    (when (or (<= pid 0) (< pid (heap-first-page heap)))
      (return-from heap-get nil))
    (let* ((pager (heap-pager heap))
           (f (pager-pin-frame pager pid)))
      (unwind-protect
           (let* ((buf (bframe-data f))
                  (len (page-slot-length buf slot)))
             (when (> len 0)
               (let ((off (page-slot-offset buf slot)))
                 (decode-tuple buf off (+ off len)))))
        (pager-unpin-frame pager f)))))

(defun heap-update (heap rowid values)
  "Overwrite ROWID with VALUES; returns the (possibly relocated) row id."
  (let* ((bytes (encode-tuple values))
         (len (length bytes))
         (pager (heap-pager heap))
         (pid (rowid-page rowid))
         (slot (rowid-slot rowid)))
    (when (> (+ len +slot-size+) (- +page-size+ +page-header-size+))
      (error 'sql-runtime-error
             :message (format nil "row of ~D bytes does not fit a ~D byte page"
                              len +page-size+)))
    (let ((f (pager-pin-frame pager pid))
          (ok nil))
      (unwind-protect
           (progn
             (setq ok (page-replace-cell (bframe-data f) slot bytes len))
             (when ok (setf (bframe-dirty f) t)))
        (pager-unpin-frame pager f))
      (if ok
          rowid
          (progn (heap-delete heap rowid)
                 (heap-insert heap values))))))

(defun heap-delete (heap rowid)
  "Mark ROWID's slot dead."
  (let* ((pager (heap-pager heap))
         (pid (rowid-page rowid))
         (slot (rowid-slot rowid)))
    (unless (or (<= pid 0) (>= pid (pg-n-pages pager)))
      (let ((f (pager-pin-frame pager pid)))
        (unwind-protect
             (progn
               (page-delete-cell (bframe-data f) slot)
               (setf (bframe-dirty f) t))
          (pager-unpin-frame pager f))))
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
                   (next 0))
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
                              (push (cons (+ pid-base i)
                                          (decode-tuple buf off (+ off len)))
                                    out))))
                        (incf soff +slot-size+)))
                 (pager-unpin-frame pager f))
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
            (free-end +page-size+))
        (unwind-protect
             (dolist (r rows)
               (let* ((len (%row-encoded-length r))
                      (need (+ +slot-size+ len)))
                 (when (> need max-cell)
                   (error 'sql-runtime-error
                          :message (format nil "row of ~D bytes does not fit a ~D byte page"
                                           len +page-size+)))
                 (when (> need (- free-end free-start))
                   ;; Flush current page header, allocate & link next page, switch in place.
                   (page-set-nslots buf nslots)
                   (page-set-free-start buf free-start)
                   (page-set-free-end buf free-end)
                   (multiple-value-bind (nf npid) (%pager-alloc-and-pin pager +pt-heap+)
                     (let ((nbuf (bframe-data nf)))
                       (page-set-next buf npid)
                       (page-set-extra nbuf pid)
                       (setf (bframe-dirty f) t)
                       (pager-unpin-frame pager f)
                       (setf (heap-last-page h) npid)
                       (setq f nf pid npid buf nbuf
                             pid-base (* npid 65536)
                             nslots 0
                             free-start +page-header-size+
                             free-end +page-size+))))
                 (let ((end (- free-end len)))
                   (%encode-row-into buf end r)
                   (setf (aref buf free-start) (logand end #xff)
                         (aref buf (+ free-start 1)) (logand (ash end -8) #xff)
                         (aref buf (+ free-start 2)) (logand len #xff)
                         (aref buf (+ free-start 3)) (logand (ash len -8) #xff))
                   (push (+ pid-base nslots) ids)
                   (incf nslots)
                   (setq free-end end)
                   (incf free-start +slot-size+))))
          (when f
            (page-set-nslots buf nslots)
            (page-set-free-start buf free-start)
            (page-set-free-end buf free-end)
            (setf (bframe-dirty f) t)
            (pager-unpin-frame pager f))))
      (values h (nreverse ids)))))

(defun heap-free-chain (pager first-page)
  "Recycle every page of the chain that starts at FIRST-PAGE (heap or catalog)
onto PAGER's free list.  Returns the number of pages released."
  (let ((pid (if (and first-page (integerp first-page) (> first-page 0)) first-page 0))
        (guard 0)
        (pids nil))
    (loop while (and pid (> pid 0) (< pid (pg-n-pages pager)) (< guard 1000000))
          do (incf guard)
             (let ((f (pager-pin-frame pager pid))
                   (next 0))
               (unwind-protect
                    (setq next (page-next (bframe-data f)))
                 (pager-unpin-frame pager f))
               (push pid pids)
               (setq pid next)))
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
