(in-package #:asql.exec)

;;;; ===========================================================================
;;;; dbstat virtual-table data provider (SQLite 3.53.1 compatible schema)
;;;; ===========================================================================
;;;
;;; Provides read-only page-level storage statistics matching SQLite 3.53.1's
;;; 10-column `dbstat' virtual table schema:
;;;   (name, path, pageno, pagetype, ncell, payload, unused, mx_payload,
;;;    pgoffset, pgsize)
;;;
;;; When DB is file-backed (pager attached and populated), rows are derived
;;; directly from the real on-disk catalog chain, table heap chains
;;; (ASQL-DB-LAYOUT), and index B+trees (ASQL-DB-BTREE-ROOTS) at +PAGE-SIZE+
;;; (4096 bytes).  When DB is :memory: (or contains tables/indexes not yet
;;; flushed to the pager), sensible logical rows are computed from in-memory
;;; row vectors and encoded tuple byte lengths without crashing.
;;;
;;; Exported API (Wave 3 wiring):
;;;   (dbstat-module-p mod)                  -> T when MOD matches "dbstat" (CI)
;;;   (dbstat-column-names)                  -> fresh list of 10 column names
;;;   (dbstat-rows db &optional aggregate-p) -> list of 10-element row lists
;;;                                             using +SQL-NULL+ for SQL NULL

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dbstat-module-p dbstat-column-names dbstat-rows) '#:asql.exec))

(defconstant +dbstat-max-pages-per-object+ 1000000)
(defconstant +dbstat-max-btree-depth+ 64)

(defun dbstat-module-p (mod)
  "True when MOD names the dbstat virtual-table module (case-insensitive)."
  (and (stringp mod)
       (string-equal mod "dbstat")))

(defun dbstat-column-names ()
  "Return a fresh list of SQLite 3.53.1's exact 10 dbstat column names."
  (list "name" "path" "pageno" "pagetype" "ncell"
        "payload" "unused" "mx_payload" "pgoffset" "pgsize"))

;;;; ---------------------------------------------------------------------------
;;;; Internal helpers
;;;; ---------------------------------------------------------------------------

(defun dbstat-sorted-keys (ht)
  "Return all keys of hash table HT sorted in ascending string order."
  (let ((keys nil))
    (when ht
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (push k keys))
               ht))
    (sort keys #'string<)))

(defun dbstat-page-size ()
  "Page size in bytes used by the storage engine."
  asql.storage:+page-size+)

(defun dbstat-valid-pid-p (pid page-count)
  "True when PID is a valid non-meta page id strictly below PAGE-COUNT."
  (and (integerp pid)
       (> pid 0)
       (integerp page-count)
       (< pid page-count)))

(defun dbstat-make-row (name path pageno pagetype ncell payload unused mx-payload pgoffset pgsize)
  "Build one 10-element dbstat row list."
  (list name path pageno pagetype ncell payload unused mx-payload pgoffset pgsize))

(defun dbstat-child-path (parent-path idx)
  "Format a SQLite dbstat child path (e.g. \"/\" + 0 -> \"/000/\")."
  (let ((digits (format nil "~D" idx)))
    (cond ((= (length digits) 1)
           (concatenate 'string parent-path "00" digits "/"))
          ((= (length digits) 2)
           (concatenate 'string parent-path "0" digits "/"))
          (t
           (concatenate 'string parent-path digits "/")))))

(defun dbstat-clamped-nslots (buf bound)
  "Return BUF's slot count clamped to the maximum slot array fitting in BOUND."
  (let ((hdr asql.storage::+page-header-size+)
        (slot-sz asql.storage::+slot-size+))
    (if (< bound (+ hdr slot-sz))
        0
        (min (asql.storage::page-nslots buf)
             (floor (- bound hdr) slot-sz)))))

(defun dbstat-slotted-page-stats (buf)
  "Return (values NCELL PAYLOAD UNUSED MX-PAYLOAD) for slotted page BUF."
  (let* ((pgsize (dbstat-page-size))
         (bound (min pgsize (length buf)))
         (hdr asql.storage::+page-header-size+)
         (slot-sz asql.storage::+slot-size+)
         (nslots (dbstat-clamped-nslots buf bound))
         (ncell 0)
         (payload 0)
         (mx-payload 0))
    (dotimes (i nslots)
      (let ((off (asql.storage::page-slot-offset buf i))
            (len (asql.storage::page-slot-length buf i)))
        (when (and (> len 0) (>= off 0) (<= (+ off len) bound))
          (incf ncell)
          (incf payload len)
          (when (> len mx-payload)
            (setq mx-payload len)))))
    (let ((unused (max 0 (- bound hdr (* nslots slot-sz) payload))))
      (values ncell payload unused mx-payload))))

(defun dbstat-catalog-payload-len (buf has-next-p)
  "Estimate occupied payload bytes in catalog page BUF."
  (let ((hdr asql.storage::+page-header-size+)
        (pgsize (dbstat-page-size)))
    (if has-next-p
        (- pgsize hdr)
        (let ((end (1- pgsize)))
          (do ()
              ((or (< end hdr) (/= (aref buf end) 0)))
            (decf end))
          (if (< end hdr)
              0
              (1+ (- end hdr)))))))

(defun dbstat-tuple-byte-length (row)
  "Serialized byte length of row vector/list ROW without allocating a buffer."
  (let ((total 0))
    (cond
      ((vectorp row)
       (dotimes (i (length row) total)
         (incf total (handler-case
                         (asql.storage::%value-encoded-length (aref row i))
                       (error () 1)))))
      ((listp row)
       (dolist (v row total)
         (incf total (handler-case
                         (asql.storage::%value-encoded-length v)
                       (error () 1)))))
      (t 0))))

(defun dbstat-object-count (db)
  "Total count of tables and indexes currently present in DB's main catalog."
  (+ (if (asql-db-tables db) (hash-table-count (asql-db-tables db)) 0)
     (if (asql-db-indexes db) (hash-table-count (asql-db-indexes db)) 0)))

;;;; ---------------------------------------------------------------------------
;;;; On-disk pager traversal
;;;; ---------------------------------------------------------------------------

(defun dbstat-catalog-rows (pager db)
  "Collect dbstat rows for `sqlite_schema' from PAGER's catalog chain."
  (let* ((pgsize (dbstat-page-size))
         (page-count (asql.storage::pager-page-count pager))
         (root (asql.storage::pg-catalog-root pager))
         (nobj (dbstat-object-count db))
         (hdr asql.storage::+page-header-size+)
         (visited (make-hash-table :test 'eql))
         (rows nil)
         (pid root)
         (idx 0))
    (do ()
        ((or (not (dbstat-valid-pid-p pid page-count))
             (gethash pid visited)
             (>= idx +dbstat-max-pages-per-object+))
         (nreverse rows))
      (setf (gethash pid visited) t)
      (let* ((buf (asql.storage::pager-read-page pager pid))
             (next (asql.storage::page-next buf))
             (has-next (dbstat-valid-pid-p next page-count))
             (payload (dbstat-catalog-payload-len buf has-next))
             (unused (max 0 (- pgsize hdr payload)))
             (ncell (if (= idx 0) nobj 0))
             (mx (if (and (> ncell 0) (> payload 0))
                     (min payload (ceiling payload ncell))
                     0))
             (path (if (= idx 0) "/" (dbstat-child-path "/" idx)))
             (ptype (if (= idx 0) "leaf" "overflow")))
        (push (dbstat-make-row "sqlite_schema" path pid ptype
                               ncell payload unused mx
                               (* pid pgsize) pgsize)
              rows)
        (incf idx)
        (setq pid (if has-next next 0))))))

(defun dbstat-heap-rows (pager name first-pid)
  "Collect dbstat rows for table NAME by walking its heap chain from FIRST-PID."
  (let* ((pgsize (dbstat-page-size))
         (page-count (asql.storage::pager-page-count pager))
         (visited (make-hash-table :test 'eql))
         (rows nil)
         (pid first-pid)
         (idx 0))
    (do ()
        ((or (not (dbstat-valid-pid-p pid page-count))
             (gethash pid visited)
             (>= idx +dbstat-max-pages-per-object+))
         (nreverse rows))
      (setf (gethash pid visited) t)
      (let* ((buf (asql.storage::pager-read-page pager pid))
             (next (asql.storage::page-next buf))
             (path (if (= idx 0) "/" (dbstat-child-path "/" idx))))
        (multiple-value-bind (ncell payload unused mx)
            (dbstat-slotted-page-stats buf)
          (push (dbstat-make-row name path pid "leaf"
                                 ncell payload unused mx
                                 (* pid pgsize) pgsize)
                rows))
        (incf idx)
        (setq pid (if (dbstat-valid-pid-p next page-count) next 0))))))

(defun dbstat-btree-internal-children (buf page-count)
  "Extract child page ids from internal B+tree page BUF in left-to-right order."
  (let* ((pgsize (dbstat-page-size))
         (bound (min pgsize (length buf)))
         (hdr asql.storage::+page-header-size+)
         (children nil)
         (leftmost (if (>= bound hdr) (asql.storage::page-extra buf) 0))
         (nslots (dbstat-clamped-nslots buf bound)))
    (when (dbstat-valid-pid-p leftmost page-count)
      (push leftmost children))
    (dotimes (i nslots)
      (let ((len (asql.storage::page-slot-length buf i))
            (off (asql.storage::page-slot-offset buf i)))
        ;; Internal cell layout: [u16le key-len][key octets][u32le child]
        (when (and (>= len 6) (>= off 0) (<= (+ off len) bound))
          (let ((kl (u16le-ref buf off)))
            (when (<= (+ 2 kl 4) len)
              (let ((child (u32le-ref buf (+ off 2 kl))))
                (when (dbstat-valid-pid-p child page-count)
                  (push child children))))))))
    (nreverse children)))

(defun dbstat-btree-walk (pager name pid path depth visited page-count acc)
  "Pre-order walk of B+tree rooted at PID, consing dbstat rows onto ACC."
  (when (or (not (dbstat-valid-pid-p pid page-count))
            (gethash pid visited)
            (> depth +dbstat-max-btree-depth+)
            (>= (hash-table-count visited) +dbstat-max-pages-per-object+))
    (return-from dbstat-btree-walk acc))
  (setf (gethash pid visited) t)
  (let* ((pgsize (dbstat-page-size))
         (buf (asql.storage::pager-read-page pager pid))
         (ptype-code (asql.storage::page-type buf))
         (internal-p (= ptype-code asql.storage::+pt-btree-internal+))
         (ptype (if internal-p "internal" "leaf")))
    (multiple-value-bind (ncell payload unused mx)
        (dbstat-slotted-page-stats buf)
      (push (dbstat-make-row name path pid ptype
                             ncell payload unused mx
                             (* pid pgsize) pgsize)
            acc))
    (when internal-p
      (let ((children (dbstat-btree-internal-children buf page-count))
            (ci 0))
        (dolist (child children)
          (setq acc (dbstat-btree-walk pager name child
                                       (dbstat-child-path path ci)
                                       (1+ depth) visited page-count acc))
          (incf ci))))
    acc))

(defun dbstat-btree-rows (pager name root-pid)
  "Collect dbstat rows for index NAME by traversing its B+tree from ROOT-PID."
  (let ((visited (make-hash-table :test 'eql))
        (page-count (asql.storage::pager-page-count pager)))
    (nreverse (dbstat-btree-walk pager name root-pid "/" 0 visited page-count nil))))

;;;; ---------------------------------------------------------------------------
;;;; Logical fallback (:memory: or unflushed in-memory objects)
;;;; ---------------------------------------------------------------------------

(defun dbstat-logical-pack-rows (name row-lengths next-pid-fn &optional file-backed-p)
  "Pack a sequence of encoded cell lengths ROW-LENGTHS into logical 4 KiB pages.
Calls NEXT-PID-FN to allocate each sequential logical page number."
  (let* ((pgsize (dbstat-page-size))
         (hdr asql.storage::+page-header-size+)
         (slot-sz asql.storage::+slot-size+)
         (usable (- pgsize hdr))
         (rows nil)
         (page-idx 0)
         (ncell 0)
         (payload 0)
         (used 0)
         (mx 0))
    (flet ((flush-page ()
             (let* ((pid (funcall next-pid-fn))
                    (path (if (= page-idx 0) "/" (dbstat-child-path "/" page-idx)))
                    (unused (max 0 (- pgsize hdr used)))
                    (pgoff (if file-backed-p (* pid pgsize) (* (1- pid) pgsize))))
               (push (dbstat-make-row name path pid "leaf"
                                      ncell payload unused mx
                                      pgoff pgsize)
                     rows)
               (incf page-idx)
               (setq ncell 0 payload 0 used 0 mx 0))))
      (if (null row-lengths)
          (flush-page)
          (dolist (rlen row-lengths)
            (let* ((safe-len (max 0 rlen))
                   (need (+ slot-sz safe-len)))
              (when (and (> ncell 0) (> (+ used need) usable))
                (flush-page))
              (incf ncell)
              (incf payload safe-len)
              (incf used need)
              (when (> safe-len mx)
                (setq mx safe-len)))))
      (when (> ncell 0)
        (flush-page)))
    (nreverse rows)))

(defun dbstat-logical-table-rows (name tbl next-pid-fn &optional file-backed-p)
  "Compute logical dbstat rows for in-memory table TBL."
  (let ((lens nil))
    (when tbl
      (dolist (r (asql-table-rows tbl))
        (push (dbstat-tuple-byte-length r) lens)))
    (dbstat-logical-pack-rows name (nreverse lens) next-pid-fn file-backed-p)))

(defun dbstat-index-col-positions (ix tbl)
  "Return column indices in TBL corresponding to (asql-index-columns ix)."
  (let ((cols (asql-table-columns tbl))
        (pos nil))
    (dolist (cname (asql-index-columns ix) (nreverse pos))
      (let ((found nil))
        (dotimes (i (length cols))
          (when (and (null found)
                     (string-equal cname (colinfo-name (aref cols i))))
            (setq found i)))
        (when found
          (push found pos))))))

(defun dbstat-logical-index-rows (name ix next-pid-fn &optional file-backed-p db)
  "Compute logical dbstat rows for in-memory index IX."
  (let ((lens nil))
    (when ix
      (cond
        ((asql-index-entries ix)
         (dolist (e (asql-index-entries ix))
           ;; Leaf B+tree cell layout: [u16le key-len][key bytes][u64le rowid]
           (let ((key (if (consp e) (car e) e)))
             (push (+ 10 (dbstat-tuple-byte-length key)) lens))))
        (db
         (let* ((tables (asql-db-tables db))
                (tname (asql-index-table ix))
                (tbl (and tables tname (gethash tname tables))))
           (when tbl
             (let ((positions (dbstat-index-col-positions ix tbl))
                   (pred (asql-index-predicate ix))
                   (has-pred-fn (and (asql-index-predicate ix)
                                     (fboundp 'index-predicate-matches-p))))
               (dolist (r (asql-table-rows tbl))
                 (when (or (null pred)
                           (not has-pred-fn)
                           (handler-case
                               (funcall #'index-predicate-matches-p ix tbl r db nil)
                             (error () t)))
                   (let ((klen 10))
                     (dolist (p positions)
                       (when (and (vectorp r) (< p (length r)))
                         (incf klen (handler-case
                                        (asql.storage::%value-encoded-length (aref r p))
                                      (error () 1)))))
                     (push klen lens))))))))))
    (dbstat-logical-pack-rows name (nreverse lens) next-pid-fn file-backed-p)))

(defun dbstat-logical-schema-row (db next-pid-fn &optional file-backed-p)
  "Compute one logical `sqlite_schema' dbstat row for an in-memory DB."
  (let* ((pgsize (dbstat-page-size))
         (hdr asql.storage::+page-header-size+)
         (slot-sz asql.storage::+slot-size+)
         (tables (asql-db-tables db))
         (indexes (asql-db-indexes db))
         (ncell 0)
         (payload 0)
         (mx 0))
    (when tables
      (maphash (lambda (k v)
                 (let ((sz (+ 20 (length k)
                              (* 16 (if (asql-table-columns v)
                                        (length (asql-table-columns v))
                                        0)))))
                   (incf ncell)
                   (incf payload sz)
                   (when (> sz mx) (setq mx sz))))
               tables))
    (when indexes
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (let ((sz (+ 20 (length k))))
                   (incf ncell)
                   (incf payload sz)
                   (when (> sz mx) (setq mx sz))))
               indexes))
    (let* ((pid (funcall next-pid-fn))
           (unused (max 0 (- pgsize hdr (* ncell slot-sz) payload))))
      (dbstat-make-row "sqlite_schema" "/" pid "leaf"
                       ncell payload unused mx
                       (if file-backed-p (* pid pgsize) (* (1- pid) pgsize))
                       pgsize))))

;;;; ---------------------------------------------------------------------------
;;;; Aggregate mode (dbstat(schema, TRUE))
;;;; ---------------------------------------------------------------------------

(defun dbstat-aggregate-rows (rows)
  "Collapse per-page dbstat ROWS into one summary row per object name,
matching SQLite 3.53.1's `dbstat(schema, TRUE)' output:
  (name, NULL, page_count, NULL, sum_ncell, sum_payload, sum_unused,
   max_mx_payload, NULL, sum_pgsize)."
  (let ((order nil)
        (acc (make-hash-table :test 'equal)))
    (dolist (r rows)
      (let* ((name (first r))
             (ncell (fifth r))
             (payload (sixth r))
             (unused (seventh r))
             (mx (eighth r))
             (pgsize (tenth r))
             (cur (gethash name acc)))
        (if (null cur)
            (progn
              (push name order)
              (setf (gethash name acc)
                    (list 1 ncell payload unused mx pgsize)))
            (setf (first cur) (1+ (first cur))
                  (second cur) (+ (second cur) ncell)
                  (third cur) (+ (third cur) payload)
                  (fourth cur) (+ (fourth cur) unused)
                  (fifth cur) (max (fifth cur) mx)
                  (sixth cur) (+ (sixth cur) pgsize)))))
    (let ((out nil))
      (dolist (name (nreverse order) (nreverse out))
        (let ((s (gethash name acc)))
          (push (dbstat-make-row name +sql-null+
                                 (first s) +sql-null+
                                 (second s) (third s) (fourth s) (fifth s)
                                 +sql-null+ (sixth s))
                out))))))

;;;; ---------------------------------------------------------------------------
;;;; Public entry point
;;;; ---------------------------------------------------------------------------

(defun dbstat-rows (db &optional aggregate-p)
  "Return dbstat rows for DB as a list of 10-element row lists matching
(dbstat-column-names).  When AGGREGATE-P is true, return one aggregated row
per object matching SQLite 3.53.1's `dbstat(schema, TRUE)'."
  (when (null db)
    (return-from dbstat-rows nil))
  (let* ((tables (asql-db-tables db))
         (indexes (asql-db-indexes db))
         (nobj (dbstat-object-count db)))
    (when (zerop nobj)
      (return-from dbstat-rows nil))
    (let* ((pager (asql-db-pager db))
           (page-count (if pager (asql.storage::pager-page-count pager) 0))
           (file-backed-p (and pager (> page-count 1)))
           (layout (asql-db-layout db))
           (roots (asql-db-btree-roots db))
           (next-logical-pid (if file-backed-p page-count 1))
           (rows-rev nil))
      (flet ((alloc-logical-pid ()
               (let ((p next-logical-pid))
                 (incf next-logical-pid)
                 p))
             (push-rows (batch)
               (dolist (r batch) (push r rows-rev))))
        ;; 1. sqlite_schema
        (if (and file-backed-p
                 (dbstat-valid-pid-p (asql.storage::pg-catalog-root pager) page-count))
            (push-rows (dbstat-catalog-rows pager db))
            (push (dbstat-logical-schema-row db #'alloc-logical-pid file-backed-p) rows-rev))
        ;; 2. tables (ascending name order)
        (dolist (tname (dbstat-sorted-keys tables))
          (let* ((tbl (gethash tname tables))
                 (entry (and file-backed-p layout (gethash tname layout)))
                 (first-pid (and (consp entry) (car entry))))
            (if (and file-backed-p (dbstat-valid-pid-p first-pid page-count))
                (push-rows (dbstat-heap-rows pager tname first-pid))
                (push-rows (dbstat-logical-table-rows tname tbl #'alloc-logical-pid file-backed-p)))))
        ;; 3. indexes (ascending name order)
        (dolist (iname (dbstat-sorted-keys indexes))
          (let* ((ix (gethash iname indexes))
                 (root-pid (and file-backed-p roots (gethash iname roots))))
            (if (and file-backed-p (dbstat-valid-pid-p root-pid page-count))
                (push-rows (dbstat-btree-rows pager iname root-pid))
                (push-rows (dbstat-logical-index-rows iname ix #'alloc-logical-pid file-backed-p db)))))
        (let ((rows (nreverse rows-rev)))
          (if aggregate-p
              (dbstat-aggregate-rows rows)
              rows))))))
