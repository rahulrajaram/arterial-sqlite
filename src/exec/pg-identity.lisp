(in-package #:asql.exec)

;;;; ===========================================================================
;;;; Wave 58 S278: PostgreSQL GENERATED AS IDENTITY Catalog & Runtime
;;;; ===========================================================================
;;;; Sequence-backed catalog and runtime helpers for PostgreSQL 17.12
;;;; `GENERATED { ALWAYS | BY DEFAULT } AS IDENTITY [ ( seq_opts ) ]` columns.
;;;;
;;;; Catalog structure:
;;;;   *db-pg-identities*: weak map ASQL-DB ->
;;;;     hash-table(canon-table-key -> hash-table(canon-col-name -> PG-IDENTITY-DEF))
;;;;
;;;; Transactional semantics (matching PostgreSQL 17.12):
;;;;   - Identity column registration / drop / rename participate in TX and
;;;;     SAVEPOINT rollback via copy-on-write catalog snapshots.
;;;;   - Backing sequence counter advancements NEVER roll back on TX abort or
;;;;     ROLLBACK TO SAVEPOINT: each column owns a shared PG-IDENTITY-COUNTER
;;;;     whose object identity is preserved across catalog snapshot copies.
;;;;
;;;; Exported hooks for `engine-ddl-core.lisp` / `engine.lisp`:
;;;;   - (pg-identity-register-column db table-name col-name mode &optional seq-opts)
;;;;   - (pg-identity-drop-table db table-name)
;;;;   - (pg-identity-rename-table db old-name new-name)
;;;;   - (pg-identity-drop-column db table-name col-name)
;;;;   - (pg-identity-lookup db table-name col-name)
;;;;   - (pg-identity-next-value db table-name col-name)
;;;;   - (pg-identity-check-insert db table-name explicit-cols overriding-mode &optional values)
;;;;   - (pg-identity-apply-defaults db table-name col-names row overriding-mode)
;;;;   - (pg-identity-on-tx-begin db)
;;;;   - (pg-identity-on-tx-commit db)
;;;;   - (pg-identity-on-tx-rollback db)
;;;;   - (pg-identity-on-savepoint db name)
;;;;   - (pg-identity-on-savepoint-rollback db name)
;;;;   - (pg-identity-on-release-savepoint db name)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(pg-identity-def
            pg-identity-def-p
            pg-identity-def-mode
            pg-identity-def-seq-name
            pg-identity-def-start
            pg-identity-def-increment
            pg-identity-def-minvalue
            pg-identity-def-maxvalue
            pg-identity-def-cache
            pg-identity-def-cycle-p
            pg-identity-def-next-value
            *db-pg-identities*
            pg-identity-register-column
            pg-identity-drop-table
            pg-identity-rename-table
            pg-identity-drop-column
            pg-identity-lookup
            pg-identity-next-value
            pg-identity-check-insert
            pg-identity-apply-defaults
            pg-identity-on-tx-begin
            pg-identity-on-tx-commit
            pg-identity-on-tx-rollback
            pg-identity-on-savepoint
            pg-identity-on-savepoint-rollback
            pg-identity-on-release-savepoint)
          :asql.exec))

(defstruct pg-identity-counter
  "Shared non-transactional monotonic sequence counter for an identity column.
Object identity is preserved across catalog snapshots so sequence advancements
never roll back on TX abort or ROLLBACK TO SAVEPOINT."
  (last-value nil)
  (called-p nil)
  (exhausted-p nil)
  (next-value 0))

(defstruct pg-identity-def
  "Metadata for a PostgreSQL GENERATED { ALWAYS | BY DEFAULT } AS IDENTITY column."
  (mode :always)
  (seq-name nil)
  (start 1)
  (increment 1)
  (minvalue 1)
  (maxvalue +pg-seq-int8-max+)
  (cache 1)
  (cycle-p nil)
  (next-value 1)
  (counter nil))

(defstruct pg-identity-tx-state
  "Per-DB transactional catalog snapshots (never rolling back sequence counters)."
  (snapshot nil)
  (savepoints nil))

(defvar *db-pg-identities* (%make-weak-db-table)
  "Weak map ASQL-DB -> hash-table(canon-table-key -> hash-table(canon-col-name -> PG-IDENTITY-DEF)).")

(defvar *db-pg-identity-tx-state* (%make-weak-db-table)
  "Weak map ASQL-DB -> PG-IDENTITY-TX-STATE holding catalog snapshots.")

(defun %pg-identity-require-pg (op-name)
  (unless (postgres-dialect-p)
    (error 'sql-unsupported-error
           :message (format nil "~A is only supported in PostgreSQL dialect" op-name))))

(defun %pg-identity-canon-table-key (raw-table)
  (unless (and (stringp raw-table) (> (length (pg-trim-ws raw-table)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "table name must be a non-empty string"))
  (or (%pg-w54-norm-ident-key raw-table)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "invalid table name: ~S" raw-table))))

(defun %pg-identity-canon-col-name (raw-col)
  (unless (and (stringp raw-col) (> (length (pg-trim-ws raw-col)) 0))
    (error 'sql-runtime-error :code "42601"
           :message "column name must be a non-empty string"))
  (string-downcase (pg-trim-ws raw-col)))

(defun %pg-identity-schema-prefix (canon-tkey)
  (let ((dot (position #\. canon-tkey :from-end t)))
    (if dot
        (subseq canon-tkey 0 dot)
        "public")))

(defun %pg-identity-base-table-name (canon-tkey)
  (let ((dot (position #\. canon-tkey :from-end t)))
    (if dot
        (subseq canon-tkey (1+ dot))
        canon-tkey)))

(defun %pg-identity-default-seq-name (canon-tkey canon-col)
  (concatenate 'string
               (%pg-identity-base-table-name canon-tkey)
               "_"
               canon-col
               "_seq"))

(defun %pg-identity-alloc-seq-name-locked (db canon-tkey canon-col)
  "Return a collision-free backing sequence name in CANON-TKEY's schema.
Uses `<table>_<col>_seq' when unused, else appends `1', `2', ... matching PG 17.12.
Caller must hold WITH-TYPE-CATALOG-LOCK."
  (let ((base (%pg-identity-default-seq-name canon-tkey canon-col))
        (schema (%pg-identity-schema-prefix canon-tkey))
        (cat-ht (gethash db *db-pg-identities*))
        (used (make-hash-table :test 'equal)))
    (when cat-ht
      (maphash (lambda (other-tkey col-ht)
                 (when (string= (%pg-identity-schema-prefix other-tkey) schema)
                   ;; Reserve the table relation name itself (PG shares relation namespace).
                   (let* ((dot (position #\. other-tkey))
                          (bare-rel (if dot (subseq other-tkey (1+ dot)) other-tkey)))
                     (setf (gethash bare-rel used) t))
                   (maphash (lambda (col def)
                              (declare (ignore col))
                              (let ((sn (pg-identity-def-seq-name def)))
                                (when sn (setf (gethash sn used) t))))
                            col-ht)))
               cat-ht))
    (if (not (gethash base used))
        base
        (loop for n from 1
              for cand = (format nil "~A~D" base n)
              unless (gethash cand used)
                return cand))))

(defun %pg-identity-validate-mode (mode)
  (unless (or (eq mode :always) (eq mode :by-default))
    (error 'sql-runtime-error :code "22023"
           :message (format nil "identity mode must be :ALWAYS or :BY-DEFAULT, got ~S" mode)))
  mode)

(defun %pg-identity-validate-overriding (overriding-mode)
  (unless (member overriding-mode '(nil :system :user) :test #'eq)
    (error 'sql-runtime-error :code "22023"
           :message (format nil "OVERRIDING mode must be NIL, :SYSTEM, or :USER, got ~S"
                            overriding-mode)))
  overriding-mode)

(defun %pg-identity-normalize-seq-opts (seq-opts)
  "Accept NIL, an alist from `parser.lisp' (%parse-pg-seq-option-pairs), or a
plist, returning a plist suitable for `%parse-pg-sequence-options'."
  (cond
    ((null seq-opts) nil)
    ((and (consp seq-opts)
          (every (lambda (item) (and (consp item) (keywordp (car item)))) seq-opts))
     (loop for (k . v) in seq-opts nconc (list k v)))
    (t seq-opts)))

(defun %pg-identity-public-copy (def)
  "Return a detached copy of DEF with live NEXT-VALUE snapshot and NIL COUNTER."
  (let* ((ctr (pg-identity-def-counter def))
         (next (if ctr
                   (if (pg-identity-counter-exhausted-p ctr)
                       nil
                       (pg-identity-counter-next-value ctr))
                   (pg-identity-def-next-value def)))
         (copy (copy-pg-identity-def def)))
    (setf (pg-identity-def-seq-name copy)
          (and (pg-identity-def-seq-name def)
               (copy-seq (pg-identity-def-seq-name def)))
          (pg-identity-def-next-value copy) next
          (pg-identity-def-counter copy) nil)
    copy))

(defun %pg-identity-copy-col-ht (col-ht)
  "Shallow copy a table's column identity hash-table, copying PG-IDENTITY-DEF
structs while preserving shared PG-IDENTITY-COUNTER object identity."
  (when (and col-ht (> (hash-table-count col-ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (col def)
                 (let ((dcopy (copy-pg-identity-def def)))
                   (setf (pg-identity-def-seq-name dcopy)
                         (and (pg-identity-def-seq-name def)
                              (copy-seq (pg-identity-def-seq-name def))))
                   (setf (gethash (copy-seq col) copy) dcopy)))
               col-ht)
      copy)))

(defun %pg-identity-copy-catalog-ht (cat-ht)
  "Copy a DB's identity catalog hash-table (copy-on-write on maps and defs,
preserving PG-IDENTITY-COUNTER object identity)."
  (when (and cat-ht (> (hash-table-count cat-ht) 0))
    (let ((copy (make-hash-table :test 'equal)))
      (maphash (lambda (tkey col-ht)
                 (let ((ccopy (%pg-identity-copy-col-ht col-ht)))
                   (when ccopy
                     (setf (gethash (copy-seq tkey) copy) ccopy))))
               cat-ht)
      (when (> (hash-table-count copy) 0)
        copy))))

(defun %pg-identity-compute-next-after (val inc minv maxv cycle-p)
  "Given just-issued VAL, return (values next-val exhausted-p)."
  (let ((cand (+ val inc)))
    (if (> inc 0)
        (cond
          ((<= cand maxv) (values cand nil))
          (cycle-p (values minv nil))
          (t (values nil t)))
        (cond
          ((>= cand minv) (values cand nil))
          (cycle-p (values maxv nil))
          (t (values nil t))))))

(defun %pg-identity-next-value-locked (def)
  "Advance DEF's backing sequence counter and return the next integer value.
Caller must hold WITH-TYPE-CATALOG-LOCK. Signals 2200H when exhausted (NO CYCLE)."
  (let ((ctr (pg-identity-def-counter def))
        (inc (pg-identity-def-increment def))
        (minv (pg-identity-def-minvalue def))
        (maxv (pg-identity-def-maxvalue def))
        (cycle-p (pg-identity-def-cycle-p def))
        (seq-name (pg-identity-def-seq-name def)))
    (when (pg-identity-counter-exhausted-p ctr)
      (if (> inc 0)
          (error 'sql-runtime-error :code "2200H"
                 :message (format nil "nextval: reached maximum value of sequence \"~A\" (~D)"
                                  seq-name maxv))
          (error 'sql-runtime-error :code "2200H"
                 :message (format nil "nextval: reached minimum value of sequence \"~A\" (~D)"
                                  seq-name minv))))
    (let ((val (if (pg-identity-counter-called-p ctr)
                   (pg-identity-counter-next-value ctr)
                   (pg-identity-def-start def))))
      (multiple-value-bind (next-after exhausted-p)
          (%pg-identity-compute-next-after val inc minv maxv cycle-p)
        (setf (pg-identity-counter-called-p ctr) t
              (pg-identity-counter-last-value ctr) val
              (pg-identity-counter-next-value ctr) next-after
              (pg-identity-counter-exhausted-p ctr) exhausted-p
              (pg-identity-def-next-value def) next-after))
      val)))

(defun %pg-identity-lookup-locked (db canon-tkey canon-col)
  (let* ((cat-ht (gethash db *db-pg-identities*))
         (col-ht (and cat-ht (gethash canon-tkey cat-ht))))
    (and col-ht (gethash canon-col col-ht))))

(defun %pg-identity-restore-locked (db snap)
  (if snap
      (let ((copy (%pg-identity-copy-catalog-ht snap)))
        (if copy
            (setf (gethash db *db-pg-identities*) copy)
            (remhash db *db-pg-identities*)))
      (remhash db *db-pg-identities*)))

(defun pg-identity-register-column (db table-name col-name mode &optional seq-opts)
  "Register a PostgreSQL identity column on DB.
MODE is :ALWAYS or :BY-DEFAULT. SEQ-OPTS is NIL, an alist from parser.lisp, or
a plist validated by `%parse-pg-sequence-options'.
Returns a detached copy of the registered PG-IDENTITY-DEF."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (unless db
    (error 'sql-runtime-error :code "XX000"
           :message "database handle is required"))
  (let ((tkey (%pg-identity-canon-table-key table-name))
        (ckey (%pg-identity-canon-col-name col-name))
        (eff-mode (%pg-identity-validate-mode mode))
        (plist (%pg-identity-normalize-seq-opts seq-opts)))
    (multiple-value-bind (start inc minv maxv cycle cache owned-by)
        (%parse-pg-sequence-options plist)
      (declare (ignore owned-by))
      (with-type-catalog-lock
        (let* ((existing-cat (gethash db *db-pg-identities*))
               (existing-cols (and existing-cat (gethash tkey existing-cat))))
          (when (and existing-cols (nth-value 1 (gethash ckey existing-cols)))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "column \"~A\" of relation \"~A\" already has an identity definition"
                                    ckey (%pg-identity-base-table-name tkey))))
          (let* ((seq-name (%pg-identity-alloc-seq-name-locked db tkey ckey))
                 (ctr (make-pg-identity-counter :last-value nil
                                                :called-p nil
                                                :exhausted-p nil
                                                :next-value start))
                 (def (make-pg-identity-def :mode eff-mode
                                            :seq-name seq-name
                                            :start start
                                            :increment inc
                                            :minvalue minv
                                            :maxvalue maxv
                                            :cache cache
                                            :cycle-p (and cycle t)
                                            :next-value start
                                            :counter ctr))
                 (new-cat (or (%pg-identity-copy-catalog-ht existing-cat)
                              (make-hash-table :test 'equal)))
                 (new-cols (or (%pg-identity-copy-col-ht existing-cols)
                               (make-hash-table :test 'equal))))
            (setf (gethash ckey new-cols) def
                  (gethash tkey new-cat) new-cols
                  (gethash db *db-pg-identities*) new-cat)
            (%pg-identity-public-copy def)))))))

(defun pg-identity-drop-table (db table-name)
  "Remove all identity column definitions for TABLE-NAME on DB. Returns T if removed."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (when db
    (let ((tkey (%pg-identity-canon-table-key table-name)))
      (with-type-catalog-lock
        (let ((cat-ht (gethash db *db-pg-identities*)))
          (when (and cat-ht (nth-value 1 (gethash tkey cat-ht)))
            (let ((new-cat (%pg-identity-copy-catalog-ht cat-ht)))
              (remhash tkey new-cat)
              (if (> (hash-table-count new-cat) 0)
                  (setf (gethash db *db-pg-identities*) new-cat)
                  (remhash db *db-pg-identities*)))
            t))))))

(defun pg-identity-rename-table (db old-name new-name)
  "Move identity column definitions from OLD-NAME to NEW-NAME on DB, preserving
each column's backing sequence name and counter (matching PG 17.12). Returns T if moved."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (when db
    (let ((old-key (%pg-identity-canon-table-key old-name))
          (new-key (%pg-identity-canon-table-key new-name)))
      (when (string= old-key new-key)
        (return-from pg-identity-rename-table nil))
      (with-type-catalog-lock
        (let ((cat-ht (gethash db *db-pg-identities*)))
          (when (and cat-ht (nth-value 1 (gethash old-key cat-ht)))
            (when (nth-value 1 (gethash new-key cat-ht))
              (error 'sql-runtime-error :code "42P07"
                     :message (format nil "relation \"~A\" already exists"
                                      (%pg-identity-base-table-name new-key))))
            (let* ((new-cat (%pg-identity-copy-catalog-ht cat-ht))
                   (col-ht (gethash old-key new-cat)))
              (remhash old-key new-cat)
              (setf (gethash new-key new-cat) col-ht
                    (gethash db *db-pg-identities*) new-cat))
            t))))))

(defun pg-identity-drop-column (db table-name col-name)
  "Remove identity metadata for COL-NAME on TABLE-NAME in DB. Returns T if removed."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (when db
    (let ((tkey (%pg-identity-canon-table-key table-name))
          (ckey (%pg-identity-canon-col-name col-name)))
      (with-type-catalog-lock
        (let* ((cat-ht (gethash db *db-pg-identities*))
               (col-ht (and cat-ht (gethash tkey cat-ht))))
          (when (and col-ht (nth-value 1 (gethash ckey col-ht)))
            (let ((new-cat (%pg-identity-copy-catalog-ht cat-ht)))
              (let ((new-cols (gethash tkey new-cat)))
                (remhash ckey new-cols)
                (when (= (hash-table-count new-cols) 0)
                  (remhash tkey new-cat)))
              (if (> (hash-table-count new-cat) 0)
                  (setf (gethash db *db-pg-identities*) new-cat)
                  (remhash db *db-pg-identities*)))
            t))))))

(defun pg-identity-lookup (db table-name col-name)
  "Return a detached copy of PG-IDENTITY-DEF for (TABLE-NAME, COL-NAME) on DB, or NIL."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (when db
    (let ((tkey (%pg-identity-canon-table-key table-name))
          (ckey (%pg-identity-canon-col-name col-name)))
      (with-type-catalog-lock
        (let ((def (%pg-identity-lookup-locked db tkey ckey)))
          (when def
            (%pg-identity-public-copy def)))))))

(defun pg-identity-next-value (db table-name col-name)
  "Advance and return the next integer value for identity column (TABLE-NAME, COL-NAME).
Signals 2200H when exhausted (NO CYCLE), or 42703 if not registered."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (unless db
    (error 'sql-runtime-error :code "XX000"
           :message "database handle is required"))
  (let ((tkey (%pg-identity-canon-table-key table-name))
        (ckey (%pg-identity-canon-col-name col-name)))
    (with-type-catalog-lock
      (let ((def (%pg-identity-lookup-locked db tkey ckey)))
        (unless def
          (error 'sql-runtime-error :code "42703"
                 :message (format nil "column \"~A\" of relation \"~A\" is not an identity column"
                                  ckey (%pg-identity-base-table-name tkey))))
        (%pg-identity-next-value-locked def)))))

(defun pg-identity-check-insert (db table-name explicit-cols overriding-mode
                                 &optional (values nil values-supplied-p))
  "Validate INSERT EXPLICIT-COLS against identity columns of TABLE-NAME under
OVERRIDING-MODE (NIL, :SYSTEM, or :USER), matching PostgreSQL 17.12:
  - When VALUES is supplied, it must match EXPLICIT-COLS in length, and entries
    equal to :DEFAULT are allowed for GENERATED ALWAYS AS IDENTITY without
    OVERRIDING SYSTEM VALUE.
  - When VALUES is omitted, callers must exclude DEFAULT-only columns first:
    every column in EXPLICIT-COLS is treated as receiving a non-DEFAULT value.
  - Explicit non-DEFAULT value into GENERATED ALWAYS without OVERRIDING -> 428C9.
  - OVERRIDING SYSTEM VALUE allows explicit values into GENERATED ALWAYS.
  - OVERRIDING USER VALUE is accepted on ALWAYS, BY DEFAULT, and non-identity tables
    (values are replaced by sequence values in PG-IDENTITY-APPLY-DEFAULTS).
  - GENERATED BY DEFAULT accepts explicit values under all overriding modes.
Returns T when valid."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (%pg-identity-validate-overriding overriding-mode)
  (let* ((cols (if (vectorp explicit-cols) (coerce explicit-cols 'list) explicit-cols))
         (vals (when values-supplied-p
                 (if (vectorp values) (coerce values 'list) values))))
    (when (and values-supplied-p (/= (length cols) (length vals)))
      (error 'sql-runtime-error :code "22023"
             :message (format nil "column count (~D) does not match value count (~D)"
                              (length cols) (length vals))))
    (when (and db cols)
      (let ((tkey (%pg-identity-canon-table-key table-name)))
        (with-type-catalog-lock
          (let* ((cat-ht (gethash db *db-pg-identities*))
                 (col-ht (and cat-ht (gethash tkey cat-ht))))
            (when col-ht
              (if values-supplied-p
                  (loop for raw-col in cols
                        for val in vals
                        do (unless (eq val :default)
                             (let* ((ckey (%pg-identity-canon-col-name raw-col))
                                    (def (gethash ckey col-ht)))
                               (when (and def
                                          (eq (pg-identity-def-mode def) :always)
                                          (null overriding-mode))
                                 (error 'sql-runtime-error :code "428C9"
                                        :message (format nil "cannot insert a non-DEFAULT value into column \"~A\""
                                                         ckey))))))
                  (dolist (raw-col cols)
                    (let* ((ckey (%pg-identity-canon-col-name raw-col))
                           (def (gethash ckey col-ht)))
                      (when (and def
                                 (eq (pg-identity-def-mode def) :always)
                                 (null overriding-mode))
                        (error 'sql-runtime-error :code "428C9"
                               :message (format nil "cannot insert a non-DEFAULT value into column \"~A\""
                                                ckey))))))))))))
  t)

(defun pg-identity-apply-defaults (db table-name col-names row overriding-mode)
  "Return a fresh copy of ROW (list or vector, preserving sequence type) with
identity columns populated for TABLE-NAME according to OVERRIDING-MODE
(NIL, :SYSTEM, or :USER), matching PostgreSQL 17.12:
  - :DEFAULT sentinel or OVERRIDING USER VALUE -> next sequence value.
  - Explicit non-:DEFAULT value on :ALWAYS with NIL overriding -> 428C9
    (checked before advancing any counter).
  - Explicit value on :ALWAYS with :SYSTEM, or on :BY-DEFAULT with NIL/:SYSTEM
    -> preserved verbatim without advancing the sequence."
  (%pg-identity-require-pg "GENERATED AS IDENTITY")
  (%pg-identity-validate-overriding overriding-mode)
  (let* ((vec-p (vectorp row))
         (cols (if (vectorp col-names) (coerce col-names 'list) col-names))
         (vals (if vec-p (coerce row 'list) (copy-list row))))
    (unless (= (length cols) (length vals))
      (error 'sql-runtime-error :code "22023"
             :message (format nil "column count (~D) does not match value count (~D)"
                              (length cols) (length vals))))
    (when (and db cols)
      (let ((tkey (%pg-identity-canon-table-key table-name)))
        (with-type-catalog-lock
          (let* ((cat-ht (gethash db *db-pg-identities*))
                 (col-ht (and cat-ht (gethash tkey cat-ht))))
            (when col-ht
              (let ((pairs nil))
                ;; Pass 1: validate all columns before advancing any counter.
                (loop for raw-col in cols
                      for val in vals
                      do (let* ((ckey (%pg-identity-canon-col-name raw-col))
                                (def (gethash ckey col-ht)))
                           (when (and def
                                      (not (eq val :default))
                                      (not (eq overriding-mode :user))
                                      (eq (pg-identity-def-mode def) :always)
                                      (null overriding-mode))
                             (error 'sql-runtime-error :code "428C9"
                                    :message (format nil "cannot insert a non-DEFAULT value into column \"~A\""
                                                     ckey)))
                           (push (cons def val) pairs)))
                ;; Pass 2: materialize values in column order.
                (setq vals
                      (loop for (def . val) in (nreverse pairs)
                            collect (if (and def
                                             (or (eq val :default)
                                                 (eq overriding-mode :user)))
                                        (%pg-identity-next-value-locked def)
                                        val)))))))))
    (if vec-p
        (coerce vals 'vector)
        vals)))

(defun pg-identity-on-tx-begin (db)
  "Snapshot DB's identity catalog at transaction start (counters stay shared).
No-op outside PostgreSQL dialect."
  (when (and db (postgres-dialect-p))
    (with-type-catalog-lock
      (setf (gethash db *db-pg-identity-tx-state*)
            (make-pg-identity-tx-state
             :snapshot (%pg-identity-copy-catalog-ht (gethash db *db-pg-identities*))
             :savepoints nil))))
  nil)

(defun pg-identity-on-tx-commit (db)
  "Discard DB's identity transaction snapshots on COMMIT.
No-op outside PostgreSQL dialect."
  (when (and db (postgres-dialect-p))
    (with-type-catalog-lock
      (remhash db *db-pg-identity-tx-state*)))
  nil)

(defun pg-identity-on-tx-rollback (db)
  "Restore DB's identity catalog to transaction start, preserving all sequence
counter advancements made inside the aborted transaction.
No-op outside PostgreSQL dialect."
  (when (and db (postgres-dialect-p))
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-identity-tx-state*)))
        (when st
          (%pg-identity-restore-locked db (pg-identity-tx-state-snapshot st)))
        (remhash db *db-pg-identity-tx-state*))))
  nil)

(defun pg-identity-on-savepoint (db name)
  "Push a catalog snapshot onto DB's identity savepoint stack.
No-op outside PostgreSQL dialect."
  (when (and db name (postgres-dialect-p))
    (with-type-catalog-lock
      (let ((st (or (gethash db *db-pg-identity-tx-state*)
                    (setf (gethash db *db-pg-identity-tx-state*)
                          (make-pg-identity-tx-state
                           :snapshot (%pg-identity-copy-catalog-ht
                                      (gethash db *db-pg-identities*))
                           :savepoints nil)))))
        (push (cons (copy-seq (string name))
                    (%pg-identity-copy-catalog-ht (gethash db *db-pg-identities*)))
              (pg-identity-tx-state-savepoints st)))))
  nil)

(defun pg-identity-on-savepoint-rollback (db name)
  "Restore DB's identity catalog to savepoint NAME, preserving all sequence
counter advancements and keeping NAME on the savepoint stack.
No-op outside PostgreSQL dialect."
  (when (and db name (postgres-dialect-p))
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-identity-tx-state*)))
        (when st
          (let ((tail (member name (pg-identity-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (setf (pg-identity-tx-state-savepoints st) tail)
              (%pg-identity-restore-locked db (cdar tail))))))))
  nil)

(defun pg-identity-on-release-savepoint (db name)
  "Pop savepoint NAME (and any inner savepoints) from DB's identity savepoint stack.
No-op outside PostgreSQL dialect."
  (when (and db name (postgres-dialect-p))
    (with-type-catalog-lock
      (let ((st (gethash db *db-pg-identity-tx-state*)))
        (when st
          (let ((tail (member name (pg-identity-tx-state-savepoints st)
                              :key #'car :test #'string=)))
            (when tail
              (setf (pg-identity-tx-state-savepoints st) (cdr tail))))))))
  nil)
