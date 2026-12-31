(in-package #:asql.exec)

;;;; ---------------------------------------------------------------------------
;;;; DDL
;;;; ---------------------------------------------------------------------------

(defun exec-create-table (db stmt)
  (let* ((name (stmt-create-table-name stmt))
         (temp (stmt-create-table-temp stmt))
         (key (if temp name (db-catalog-key db name)))
         (strict (asql.sql::stmt-create-table-strict stmt))
         (without-rowid (asql.sql::stmt-create-table-without-rowid stmt))
         (existing (if temp
                       (or (gethash key (db-temp-tables db))
                           (gethash key (db-temp-views db)))
                       (or (gethash key (db-tables-for db name))
                           (gethash key (db-main-views db))))))
    (when existing
      (if (stmt-create-table-if-not-exists stmt)
          (return-from exec-create-table
            (make-exec-result :command-p t :tag "CREATE TABLE"))
          (error 'sql-runtime-error :code "42P07"
                 :message (format nil "table ~A already exists" name))))
    (let ((defs (stmt-create-table-columns stmt))
          (infos nil)
          (seen (make-hash-table :test 'equal)))
      ;; WITHOUT ROWID requires an explicit PRIMARY KEY and forbids AUTOINCREMENT
      (when (and without-rowid
                 (not (some (lambda (cd) (col-def-primary-key cd)) defs)))
        (error 'sql-runtime-error :code "42000"
               :message (format nil "PRIMARY KEY missing on table ~A" name)))
      (when (and without-rowid
                 (some (lambda (cd) (asql.sql::col-def-autoincrement cd)) defs))
        (error 'sql-runtime-error :code "42000"
               :message "AUTOINCREMENT not allowed on WITHOUT ROWID tables"))
      (dolist (cd defs)
        (let ((cn (col-def-name cd)))
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          ;; STRICT: every column must declare one of the six legal datatypes
          (when strict
            (let ((raw (if (asql.sql::col-def-type-given cd) (col-def-type cd) "")))
              (unless (member (string-upcase raw) *strict-types* :test #'string=)
                (error 'sql-runtime-error :code "42000"
                       :message (format nil "unknown datatype for ~A.~A: ~S"
                                        name cn raw)))))
          (push (make-colinfo :name cn
                              :type (col-def-type cd)
                              :not-null (col-def-not-null cd)
                              :primary-key (col-def-primary-key cd)
                              :pk-ordinal (or (asql.sql::col-def-pk-ordinal cd)
                                              (if (col-def-primary-key cd) 1 0))
                              :autoincrement (asql.sql::col-def-autoincrement cd)
                              :unique (col-def-unique cd)
                              :default (col-def-default cd)
                              :default-text (asql.sql::col-def-default-text cd)
                              :not-null-declared (asql.sql::col-def-not-null-declared cd)
                              :type-given (asql.sql::col-def-type-given cd)
                              :collation (string-upcase
                                          (or (asql.sql::col-def-collation cd) "BINARY"))
                              :generated-expr (asql.sql::col-def-generated-expr cd)
                              :generated-text (asql.sql::col-def-generated-text cd)
                              :generated-stored-p (asql.sql::col-def-generated-stored-p cd)
                              :checks (col-def-checks cd)
                              :fks (col-def-references cd))
                infos)))
      (setq infos (nreverse infos))
      (validate-generated-columns name infos)
      (setf (gethash key (if temp (db-temp-tables db) (db-tables-for db name)))
            (make-asql-table :name key
                             :columns (coerce infos 'vector)
                             :rows nil
                             :uniques (stmt-create-table-uniques stmt)
                             :checks (stmt-create-table-checks stmt)
                             :strict strict
                             :without-rowid without-rowid))
      (unless temp (db-mark-schema-dirty db))
      (make-exec-result :command-p t :tag "CREATE TABLE"))))

(defun ctas-column-type (rows colidx)
  "Inferred column type for column COLIDX of a CREATE TABLE ... AS SELECT.
SQLite leaves the declared type empty; we record the type of the first
non-NULL value so the catalog stays informative, defaulting to BLOB."
  (dolist (r rows "BLOB")
    (let ((v (aref r colidx)))
      (unless (sql-null-p v)
        (return-from ctas-column-type
          (cond ((integerp v) "INTEGER")
                ((floatp v) "REAL")
                ((stringp v) "TEXT")
                ((sql-blob-p v) "BLOB")
                (t "BLOB")))))))


(defun %sql-skip-ws-and-comments (seg)
  "Index in SEG after leading whitespace and SQL comments (-- ... / /* ... */)."
  (let ((len (length seg))
        (i 0))
    (loop while (< i len) do
      (let ((ch (char seg i)))
        (cond
          ((or (char= ch #\Space) (char= ch #\Tab)
               (char= ch #\Newline) (char= ch #\Return))
           (incf i))
          ((and (char= ch #\-) (< (1+ i) len) (char= (char seg (1+ i)) #\-))
           (incf i 2)
           (loop while (and (< i len) (char/= (char seg i) #\Newline)) do (incf i)))
          ((and (char= ch #\/) (< (1+ i) len) (char= (char seg (1+ i)) #\*))
           (incf i 2)
           (loop while (and (< (1+ i) len)
                            (not (and (char= (char seg i) #\*)
                                      (char= (char seg (1+ i)) #\/))))
                 do (incf i))
           (when (< (1+ i) len) (incf i 2)))
          (t (return i)))))
    i))

(defun %rewrite-view-table-refs (sql old new)
  "Rewrite table references and qualifier references to OLD in view query SQL
to NEW, leaving string literals, comments, column names, and aliases intact."
  (handler-case
      (let* ((toks (coerce (tokenize sql) 'simple-vector))
             (n (length toks))
             (old-l (string-downcase old))
             (has-table-ref nil)
             (aliased-other nil))
        ;; First pass: verify OLD is referenced as a table (not solely as an alias
        ;; of another table).
        (let ((depth 0)
              (from-depths nil))
          (dotimes (i n)
            (let ((tok (aref toks i)))
              (when (eq (token-kind tok) :eof) (return))
              (cond
                ((punct-p tok "(") (incf depth))
                ((punct-p tok ")")
                 (when (and from-depths (>= (car from-depths) depth))
                   (pop from-depths))
                 (when (> depth 0) (decf depth)))
                ((and (eq (token-kind tok) :ident)
                      (string= (token-val tok) "from"))
                 (push depth from-depths))
                ((and from-depths (= (car from-depths) depth)
                      (eq (token-kind tok) :ident)
                      (member (token-val tok)
                              '("where" "group" "having" "order" "limit" "offset"
                                "union" "intersect" "except")
                              :test #'string=))
                 (pop from-depths))
                ((and (or (eq (token-kind tok) :ident) (eq (token-kind tok) :qident))
                      (string= (token-val tok) old-l))
                 (let ((prev (and (> i 0) (aref toks (1- i))))
                       (prev2 (and (> i 1) (aref toks (- i 2)))))
                   (cond
                     ((and prev (punct-p prev "."))
                      (when (and prev2 (eq (token-kind prev2) :ident)
                                 (member (token-val prev2) '("main" "public") :test #'string=))
                        (setq has-table-ref t)))
                     ((and prev (eq (token-kind prev) :ident)
                           (member (token-val prev) '("from" "join") :test #'string=))
                      (setq has-table-ref t))
                     ((and prev (punct-p prev ",")
                           from-depths (= (car from-depths) depth))
                      (setq has-table-ref t))
                     ((and prev (eq (token-kind prev) :ident)
                           (string= (token-val prev) "as")
                           from-depths (= (car from-depths) depth))
                      (setq aliased-other t)))))))))
        (unless has-table-ref (return-from %rewrite-view-table-refs sql))
        ;; Second pass: rewrite table slots and (unless aliased to another table)
        ;; qualifier slots `OLD.col'.
        (let ((out (make-array (length sql) :element-type 'character
                                            :fill-pointer 0 :adjustable t))
              (prev-pos 0)
              (changed nil)
              (depth 0)
              (from-depths nil))
          (dotimes (i n)
            (let* ((tok (aref toks i))
                   (end (token-pos tok)))
              (when (eq (token-kind tok) :eof) (return))
              (let* ((prev (and (> i 0) (aref toks (1- i))))
                     (prev2 (and (> i 1) (aref toks (- i 2))))
                     (next (and (< (1+ i) n) (aref toks (1+ i))))
                     (in-from (and from-depths (= (car from-depths) depth)))
                     (replace-p
                       (and (or (eq (token-kind tok) :ident) (eq (token-kind tok) :qident))
                            (string= (token-val tok) old-l)
                            (cond
                              ;; main.old / public.old
                              ((and prev (punct-p prev "."))
                               (and prev2 (eq (token-kind prev2) :ident)
                                    (member (token-val prev2) '("main" "public") :test #'string=)))
                              ;; FROM old / JOIN old
                              ((and prev (eq (token-kind prev) :ident)
                                    (member (token-val prev) '("from" "join") :test #'string=))
                               t)
                              ;; FROM a, old
                              ((and prev (punct-p prev ",") in-from)
                               t)
                              ;; old.col (qualifier)
                              ((and (not aliased-other) next (punct-p next "."))
                               t)
                              (t nil)))))
                ;; Track FROM-clause depth after inspecting prev/in-from
                (cond
                  ((punct-p tok "(") (incf depth))
                  ((punct-p tok ")")
                   (when (and from-depths (>= (car from-depths) depth))
                     (pop from-depths))
                   (when (> depth 0) (decf depth)))
                  ((and (eq (token-kind tok) :ident)
                        (string= (token-val tok) "from"))
                   (push depth from-depths))
                  ((and in-from
                        (eq (token-kind tok) :ident)
                        (member (token-val tok)
                                '("where" "group" "having" "order" "limit" "offset"
                                  "union" "intersect" "except")
                                :test #'string=))
                   (pop from-depths)))
                (let ((seg (subseq sql prev-pos end)))
                  (if replace-p
                      (let ((lead (%sql-skip-ws-and-comments seg)))
                        (setq changed t)
                        (dotimes (k lead) (vector-push-extend (char seg k) out))
                        (dotimes (k (length new)) (vector-push-extend (char new k) out)))
                      (dotimes (k (length seg)) (vector-push-extend (char seg k) out))))
                (setq prev-pos end))))
          (if (not changed)
              sql
              (let ((tail (subseq sql prev-pos)))
                (dotimes (k (length tail)) (vector-push-extend (char tail k) out))
                (coerce out 'string)))))
    (error () sql)))

(defun %views-rename-table (db old new)
  "Rewrite view query text in main and temp view catalogs when table OLD is
renamed to NEW."
  (dolist (ht (list (db-main-views db) (db-temp-views db)))
    (when ht
      (let ((updates nil))
        (maphash (lambda (k v)
                   (let* ((qtxt (asql-view-query-text v))
                          (ntxt (%rewrite-view-table-refs qtxt old new)))
                     (unless (string= ntxt qtxt)
                       (let ((qs (handler-case (asql.sql:parse-sql-all ntxt)
                                   (error () nil))))
                         (when (and qs (null (cdr qs)))
                           (push (cons k (make-asql-view :name (asql-view-name v)
                                                         :query-text ntxt
                                                         :temp (asql-view-temp v)))
                                 updates))))))
                 ht)
        (dolist (u updates) (setf (gethash (car u) ht) (cdr u)))))))

(defun exec-alter-rename-table (db stmt)
  "ALTER TABLE tbl RENAME TO new-name: rename the table in the catalog and
repoint every index, trigger, and view built over it."
  (let ((old (stmt-alter-rename-table-table stmt))
        (new (stmt-alter-rename-table-new-name stmt)))
    (let ((tbl (require-table db old)))
      (when (or (find-table db new)
                (nth-value 1 (gethash new (asql-db-indexes db))))
        (error 'sql-runtime-error :code "42P07"
               :message (format nil "there is already another table or index with this name: ~A"
                                new)))
      (remhash old (asql-db-tables db))
      (setf (asql-table-name tbl) new)
      (setf (gethash new (asql-db-tables db)) tbl)
      (let ((inames nil))
        (maphash (lambda (k v)
                   (when (string= (asql-index-table v) old) (push k inames)))
                 (asql-db-indexes db))
        (dolist (k inames)
          (let ((ix (gethash k (asql-db-indexes db))))
            ;; a fresh struct: transaction snapshots share the old one
            (setf (gethash k (asql-db-indexes db))
                  (make-asql-index :name (asql-index-name ix)
                                   :table new
                                   :columns (asql-index-columns ix)
                                   :unique (asql-index-unique ix)
                                   :predicate (asql-index-predicate ix)
                                   :predicate-text (asql-index-predicate-text ix)
                                   :entries (asql-index-entries ix)
                                   :seq (asql-index-seq ix)
                                   :key-exprs (asql-index-key-exprs ix)
                                   :key-texts (asql-index-key-texts ix))))))
      (%views-rename-table db old new)
      (triggers-rename-table db old new)
      (db-mark-schema-dirty db))
    (make-exec-result :command-p t :tag "ALTER TABLE")))

(defun rename-col-in-expr (e old new tname)
  "A copy of expression E with references to column OLD of table TNAME renamed
to NEW.  The original AST is left untouched because transaction snapshots share
it."
  (cond
    ((col-expr-p e)
     (if (and (string= (col-expr-name e) old)
              (or (null (col-expr-table e))
                  (string= (col-expr-table e) tname)))
         (make-col-expr :table (col-expr-table e) :name new)
         e))
    ((unary-expr-p e)
     (make-unary-expr :op (unary-expr-op e)
                      :arg (rename-col-in-expr (unary-expr-arg e) old new tname)))
    ((binary-expr-p e)
     (make-binary-expr :op (binary-expr-op e)
                       :left (rename-col-in-expr (binary-expr-left e) old new tname)
                       :right (rename-col-in-expr (binary-expr-right e) old new tname)))
    ((func-expr-p e)
     (make-func-expr :name (func-expr-name e)
                     :args (mapcar (lambda (a) (rename-col-in-expr a old new tname))
                                   (func-expr-args e))
                     :distinct (func-expr-distinct e)
                     :star (func-expr-star e)
                     :filter (let ((f (func-expr-filter e)))
                               (and f (rename-col-in-expr f old new tname)))
                     :over (let ((w (func-expr-over e)))
                             (when w
                               (make-window-spec
                                :partition (mapcar
                                            (lambda (x)
                                              (rename-col-in-expr x old new tname))
                                            (window-spec-partition w))
                                :order-by (mapcar
                                           (lambda (oi)
                                             (make-order-item
                                              :expr (rename-col-in-expr
                                                     (order-item-expr oi) old new tname)
                                              :dir (order-item-dir oi)
                                              :nulls (order-item-nulls oi)))
                                           (window-spec-order-by w))
                                :frame-kind (window-spec-frame-kind w)
                                :start (window-spec-start w)
                                :end (window-spec-end w))))))
    ((case-expr-p e)
     (let ((operand (case-expr-operand e))
           (els (case-expr-else e)))
       (make-case-expr
        :operand (and operand (rename-col-in-expr operand old new tname))
        :whens (mapcar (lambda (p)
                         (cons (rename-col-in-expr (car p) old new tname)
                               (rename-col-in-expr (cdr p) old new tname)))
                       (case-expr-whens e))
        :else (and els (rename-col-in-expr els old new tname)))))
    ((cast-expr-p e)
     (make-cast-expr :arg (rename-col-in-expr (cast-expr-arg e) old new tname)
                     :type (cast-expr-type e)))
    ((between-expr-p e)
     (make-between-expr :arg (rename-col-in-expr (between-expr-arg e) old new tname)
                        :low (rename-col-in-expr (between-expr-low e) old new tname)
                        :high (rename-col-in-expr (between-expr-high e) old new tname)
                        :not-p (between-expr-not-p e)))
    ((in-expr-p e)
     (make-in-expr :arg (rename-col-in-expr (in-expr-arg e) old new tname)
                   :items (mapcar (lambda (x) (rename-col-in-expr x old new tname))
                                  (in-expr-items e))
                   :query (in-expr-query e)
                   :not-p (in-expr-not-p e)))
    ((like-expr-p e)
     (let ((esc (like-expr-escape e)))
       (make-like-expr :arg (rename-col-in-expr (like-expr-arg e) old new tname)
                       :pattern (rename-col-in-expr (like-expr-pattern e) old new tname)
                       :escape (and esc (rename-col-in-expr esc old new tname))
                       :not-p (like-expr-not-p e)
                       :glob-p (like-expr-glob-p e))))
    ((is-null-expr-p e)
     (make-is-null-expr :arg (rename-col-in-expr (is-null-expr-arg e) old new tname)
                        :not-p (is-null-expr-not-p e)))
    ((is-distinct-expr-p e)
     (make-is-distinct-expr
      :left (rename-col-in-expr (is-distinct-expr-left e) old new tname)
      :right (rename-col-in-expr (is-distinct-expr-right e) old new tname)
      :not-p (is-distinct-expr-not-p e)))
    ((collate-expr-p e)
     (make-collate-expr :arg (rename-col-in-expr (collate-expr-arg e) old new tname)
                        :collation (collate-expr-collation e)))
    ((match-expr-p e)
     (make-match-expr :left (rename-col-in-expr (match-expr-left e) old new tname)
                      :right (rename-col-in-expr (match-expr-right e) old new tname)))
    (t e)))

(defun rename-parent-col-in-fks (fks old new tname)
  "Copy FOREIGN KEY specs FKS, renaming parent column OLD to NEW in every spec
whose parent table is TNAME."
  (mapcar (lambda (fk)
            (if (string= (fk-def-parent fk) tname)
                (make-fk-def :parent (fk-def-parent fk)
                             :cols (mapcar (lambda (cn) (if (string= cn old) new cn))
                                           (fk-def-cols fk))
                             :on-delete (fk-def-on-delete fk)
                             :deferrable (fk-def-deferrable fk)
                             :initially-deferred (fk-def-initially-deferred fk))
                fk))
          fks))

(defun table-references-parent-col-p (tbl ptable pcol)
  "T when one of TBL's FOREIGN KEYs explicitly references PTABLE(PCOL)."
  (let* ((cols (asql-table-columns tbl))
         (n (length cols)))
    (dotimes (i n nil)
      (dolist (fk (colinfo-fks (aref cols i)))
        (when (and (string= (fk-def-parent fk) ptable)
                   (member pcol (fk-def-cols fk) :test #'string=))
          (return-from table-references-parent-col-p t))))))

(defun exec-alter-rename-column (db stmt)
  "ALTER TABLE tbl RENAME COLUMN old TO new: rename the column in the catalog,
in every CHECK constraint and FOREIGN KEY that names it, and in every index
whose column list names it."
  (let* ((tname (stmt-alter-rename-column-table stmt))
         (old (stmt-alter-rename-column-old-name stmt))
         (new (stmt-alter-rename-column-new-name stmt))
         (tbl (require-table db tname))
         (cols (asql-table-columns tbl))
         (n (length cols))
         (pos nil))
    (dotimes (i n)
      (when (string= (colinfo-name (aref cols i)) old) (setq pos i)))
    (unless pos
      (error 'sql-runtime-error :code "42703"
             :message (format nil "no such column: ~A" old)))
    (dotimes (i n)
      (when (string= (colinfo-name (aref cols i)) new)
        (error 'sql-runtime-error :code "42701"
               :message (format nil "duplicate column name: ~A" new))))
    ;; install a fresh column vector with fresh COLINFOs: transaction snapshots
    ;; share the old structs and must still see the old names / constraints.
    ;; CHECK expressions are rewritten to follow the new name.
    (let ((newcols (make-array n)))
      (dotimes (i n)
        (let ((c (aref cols i)))
          (setf (aref newcols i)
                (make-colinfo
                 :name (if (= i pos) new (colinfo-name c))
                 :type (colinfo-type c)
                 :not-null (colinfo-not-null c)
                 :primary-key (colinfo-primary-key c)
                 :unique (colinfo-unique c)
                 :default (colinfo-default c)
                 :checks (mapcar (lambda (e)
                                   (rename-col-in-expr e old new tname))
                                 (colinfo-checks c))
                 :fks (rename-parent-col-in-fks (colinfo-fks c) old new tname)))))
      (setf (asql-table-columns tbl) newcols
            (asql-table-col-names-cache tbl) nil))
    (triggers-rename-column db tname old new)
    ;; table-level CHECK expressions mentioning OLD follow the new name too
    (let ((tchecks (asql-table-checks tbl)))
      (when tchecks
        (setf (asql-table-checks tbl)
              (mapcar (lambda (e) (rename-col-in-expr e old new tname)) tchecks))))
    ;; every table whose FOREIGN KEY points at TNAME(OLD) now points at TNAME(NEW)
    (let ((others nil))
      (maphash (lambda (k v)
                 (unless (string= k tname)
                   (when (table-references-parent-col-p v tname old)
                     (push v others))))
               (asql-db-tables db))
      (dolist (otbl others)
        (let* ((ocols (asql-table-columns otbl))
               (on (length ocols))
               (newocols (make-array on)))
          (dotimes (i on)
            (let ((c (aref ocols i)))
              (setf (aref newocols i)
                    (if (some (lambda (fk)
                                (and (string= (fk-def-parent fk) tname)
                                     (member old (fk-def-cols fk) :test #'string=)))
                              (colinfo-fks c))
                        (make-colinfo
                         :name (colinfo-name c)
                         :type (colinfo-type c)
                         :not-null (colinfo-not-null c)
                         :primary-key (colinfo-primary-key c)
                         :unique (colinfo-unique c)
                         :default (colinfo-default c)
                         :collation (colinfo-collation c)
                         :generated-expr (colinfo-generated-expr c)
                         :generated-text (colinfo-generated-text c)
                         :generated-stored-p (colinfo-generated-stored-p c)
                         :checks (colinfo-checks c)
                         :fks (rename-parent-col-in-fks (colinfo-fks c)
                                                         old new tname))
                        c))))
          (setf (asql-table-columns otbl) newocols
                (asql-table-col-names-cache otbl) nil))))
    ;; repoint every index over TBL that names OLD (fresh structs again)
    (let ((inames nil))
      (maphash (lambda (k v)
                 (when (and (string= (asql-index-table v) tname)
                            (member old (asql-index-columns v) :test #'string=))
                   (push k inames)))
               (asql-db-indexes db))
      (dolist (k inames)
        (let ((ix (gethash k (asql-db-indexes db))))
          (setf (gethash k (asql-db-indexes db))
                (make-asql-index :name (asql-index-name ix)
                                 :table (asql-index-table ix)
                                 :columns (substitute new old (asql-index-columns ix)
                                                      :test #'string=)
                                 :unique (asql-index-unique ix)
                                 :predicate (asql-index-predicate ix)
                                 :predicate-text (asql-index-predicate-text ix)
                                 :entries (asql-index-entries ix)
                                 :seq (asql-index-seq ix)
                                 :key-exprs (asql-index-key-exprs ix)
                                 :key-texts (asql-index-key-texts ix))))))
    (db-mark-schema-dirty db)
    (make-exec-result :command-p t :tag "ALTER TABLE")))




(defun index-location (db name)
  "Resolve a possibly schema-qualified index NAME to (values INDEX-HASH KEY)."
  (multiple-value-bind (schema base) (db-schema-qualifier name)
    (let ((ns (db-normal-schema-name schema)))
      (if ns
          (let ((sc (attached-schema db ns)))
            (if sc (values (attached-schema-indexes sc) base)
                (error 'sql-runtime-error :code "HY000"
                       :message (format nil "unknown database ~A" schema))))
          (values (asql-db-indexes db) base)))))


(defun exec-drop-index (db stmt)
  (multiple-value-bind (ih key) (validate-drop-index-target db stmt)
    (when ih
      (remhash key ih)
      (unless (eq ih (asql-db-temp-indexes db))
        (db-mark-schema-dirty db)))
    (make-exec-result :command-p t :tag "DROP INDEX")))

