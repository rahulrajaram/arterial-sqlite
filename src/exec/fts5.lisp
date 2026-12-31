(in-package #:asql.exec)

;;;; ===========================================================================
;;;; FTS5 virtual tables (P1-FTS5-A)
;;;; ===========================================================================
;;;
;;; `CREATE VIRTUAL TABLE x USING fts5(a, b, ...)' installs an ordinary table
;;; (its rows live in the normal table catalog, so INSERT/UPDATE/DELETE,
;;; transaction snapshots and file persistence all reuse the engine) plus an
;;; FTS5 record in (DB-FTS-TABLES DB) holding the module metadata and a
;;; token -> rowid inverted index that is kept in sync with the rows.
;;;
;;; `WHERE tbl MATCH expr' and `WHERE col MATCH expr' are evaluated by
;;; FTS5-EVAL-MATCH, which tokenizes the row's own column values (unicode61
;;; style: lower-cased alphanumeric runs) and evaluates the parsed FTS5 query
;;; - single terms, implicit AND, OR, NOT, "quoted phrases", prefixes and
;;; col: filter column filters - against them.  Evaluating against the current
;;; row values means a query can never disagree with the stored rows; the
;;; inverted index is synchronised alongside every DML statement and on load.

(defstruct fts-table
  name                                  ; catalog key of the virtual table
  (module "fts5")
  columns                               ; vector of lower-case column names
  (index nil)                           ; hash: token -> hash rowid -> T
  (row-tokens nil)                      ; hash rowid -> vector of token lists
  (sync-head nil)                       ; (asql-table-rows tbl) at last sync
  (sync-len 0))                         ; length of that row list at last sync

;;;; ---------------------------------------------------------------------------
;;;; Tokenizer
;;;; ---------------------------------------------------------------------------

(defun fts5-word-char-p (ch)
  "True when CH belongs to a unicode61-style word token: letters, digits and
non-ASCII characters; punctuation and whitespace separate tokens."
  (or (alphanumericp ch)
      (>= (char-code ch) 128)))

(defun fts5-tokenize (text)
  "Split TEXT into a list of lower-cased word tokens."
  (when (stringp text)
    (let ((tokens nil)
          (n (length text))
          (i 0))
      (do ()
          ((>= i n) (nreverse tokens))
        (if (fts5-word-char-p (char text i))
            (let ((start i))
              (incf i)
              (do () ((or (>= i n) (not (fts5-word-char-p (char text i)))))
                (incf i))
              (push (string-downcase (subseq text start i)) tokens))
            (incf i))))))

(defun fts5-tokenize-value (v)
  "The tokens of one SQL value: NULL and blobs hold no tokens."
  (cond ((sql-null-p v) nil)
        ((stringp v) (fts5-tokenize v))
        ((and (vectorp v) (not (stringp v))) nil)
        (t (fts5-tokenize (sql-to-text v)))))

;;;; ---------------------------------------------------------------------------
;;;; Virtual table registry and inverted index maintenance
;;;; ---------------------------------------------------------------------------

(defun fts5-register-table (db name module columns)
  "Install the FTS5 metadata record for virtual table NAME and build its index."
  (let ((ft (make-fts-table :name name
                            :module (string-downcase (or module "fts5"))
                            :columns (coerce (mapcar #'string-downcase columns)
                                             'vector))))
    (setf (gethash name (db-fts-tables db)) ft)
    (fts5-sync db ft)
    ft))

(defun fts5-drop-table (db name)
  "Forget the FTS5 metadata record of a dropped virtual table."
  (let ((ht (db-fts-tables db)))
    (when ht (remhash name ht)))
  (values))

(defun fts5-sync (db ft)
  "Rebuild the inverted index and the per-row token vectors of FT from its
virtual table's current rows."
  (let* ((tbl (find-table db (fts-table-name ft)))
         (rows (and tbl (asql-table-rows tbl)))
         (ncols (length (fts-table-columns ft)))
         (idx (make-hash-table :test 'equal))
         (rt (make-hash-table :test 'eql))
         (rid 0))
    (dolist (row rows)
      (incf rid)
      (let ((coltok (make-array ncols)))
        (dotimes (i ncols)
          (let ((toks (fts5-tokenize-value
                       (if (< i (length row)) (aref row i) :null))))
            (setf (aref coltok i) toks)
            (dolist (tk toks)
              (let ((slot (gethash tk idx)))
                (unless slot
                  (setq slot (make-hash-table :test 'eql))
                  (setf (gethash tk idx) slot))
                (setf (gethash rid slot) t)))))
        (setf (gethash rid rt) coltok)))
    (setf (fts-table-index ft) idx
          (fts-table-row-tokens ft) rt
          (fts-table-sync-head ft) rows
          (fts-table-sync-len ft) (length rows))
    ft))

(defun fts5-ensure-synced (db ft)
  "Resynchronise FT when its table's row list changed behind our back (a
ROLLBACK restoring a snapshot, a cascaded delete, an INSERT OR REPLACE path)."
  (let* ((tbl (find-table db (fts-table-name ft)))
         (rows (and tbl (asql-table-rows tbl))))
    (unless (and tbl
                 (eq rows (fts-table-sync-head ft))
                 (eql (length rows) (fts-table-sync-len ft)))
      (when tbl (fts5-sync db ft))))
  ft)

(defun fts5-sync-statement (db stmt)
  "Keep the inverted index of a virtual table in sync after INSERT / UPDATE /
DELETE has changed its rows."
  (let* ((name (cond ((stmt-insert-p stmt) (stmt-insert-table stmt))
                     ((stmt-update-p stmt) (stmt-update-table stmt))
                     ((stmt-delete-p stmt) (stmt-delete-table stmt))
                     (t nil)))
         (key (and name (db-catalog-key db name)))
         (ht (db-fts-tables db))
         (ft (and key ht (gethash key ht))))
    (when ft (fts5-sync db ft)))
  (values))

(defun fts5-catalog-entries (db)
  "Catalog description of every virtual table of DB, ordered by name."
  (let ((ht (db-fts-tables db))
        (out nil))
    (when ht
      (let ((names nil))
        (maphash (lambda (k v) (declare (ignore v)) (push k names)) ht)
        (dolist (n (sort names #'string<))
          (let ((ft (gethash n ht)))
            (push (list :name n
                        :module (fts-table-module ft)
                        :columns (coerce (fts-table-columns ft) 'list))
                  out)))))
    (nreverse out)))

;;;; ---------------------------------------------------------------------------
;;;; CREATE VIRTUAL TABLE ... USING fts5(...)
;;;; ---------------------------------------------------------------------------

(defun fts5-trimmed (s)
  (string-trim '(#\Space #\Tab #\Newline #\Return) (or s "")))

(defun fts5-check-option (key value)
  "Validate one module argument option of CREATE VIRTUAL TABLE ... USING fts5."
  (let ((k (string-downcase (fts5-trimmed key)))
        (v (string-downcase (fts5-trimmed value))))
    (cond
      ((string= k "tokenize")
       (cond ((or (string= v "unicode61") (string= v "ascii")) t)
             (t (error 'sql-unsupported-error
                       :message (format nil "fts5 tokenizer ~S is not supported" value)))))
      ((string= k "columnsize")
       (when (and (> (length v) 0)
                  (not (member v '("0" "1") :test #'string=)))
         (error 'sql-unsupported-error
                :message (format nil "fts5 option columnsize=~A is not supported" value)))
       t)
      (t (error 'sql-unsupported-error
                :message (format nil "fts5 option ~A is not supported" k))))))

(defun exec-create-virtual-table (db stmt)
  "Execute CREATE VIRTUAL TABLE [IF NOT EXISTS] name USING module(...).
Only the fts5 module is supported; any other module is refused loudly."
  (let ((name (stmt-create-virtual-table-name stmt))
        (module (string-downcase (stmt-create-virtual-table-module stmt)))
        (cols (stmt-create-virtual-table-columns stmt))
        (opts (stmt-create-virtual-table-options stmt))
        (ine (stmt-create-virtual-table-if-not-exists stmt)))
    (unless (string= module "fts5")
      (error 'sql-unsupported-error
             :message (format nil "no such module: ~A" module)))
    (when (stmt-create-virtual-table-temp stmt)
      (error 'sql-unsupported-error
             :message "CREATE TEMP VIRTUAL TABLE is not supported"))
    (when (position #\. name)
      (error 'sql-unsupported-error
             :message "schema-qualified virtual table names are not supported"))
    (let ((existing (or (find-table db name)
                        (gethash name (db-temp-tables db))
                        (gethash name (db-main-views db))
                        (gethash name (db-temp-views db)))))
      (when existing
        (if ine
            (return-from exec-create-virtual-table
              (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))
            (error 'sql-runtime-error :code "42P07"
                   :message (format nil "table ~A already exists" name)))))
    (dolist (o opts) (fts5-check-option (car o) (cdr o)))
    (when (null cols)
      (error 'sql-runtime-error :code "42601"
             :message (format nil "fts5 virtual table ~A needs at least one column"
                              name)))
    (let ((seen (make-hash-table :test 'equal))
          (infos nil)
          (names nil)
          (key (db-catalog-key db name)))
      (dolist (c cols)
        (let ((cn (string-downcase c)))
          (when (nth-value 1 (gethash cn seen))
            (error 'sql-runtime-error :code "42701"
                   :message (format nil "duplicate column name: ~A" cn)))
          (setf (gethash cn seen) t)
          (push cn names)
          (push (make-colinfo :name cn :type "" :not-null nil :primary-key nil
                              :unique nil :default nil :type-given nil
                              :not-null-declared nil)
                infos)))
      (setq infos (nreverse infos)
            names (nreverse names))
      (setf (gethash key (asql-db-tables db))
            (make-asql-table :name key
                             :columns (coerce infos 'vector)
                             :rows nil))
      (fts5-register-table db key module names)
      (db-mark-schema-dirty db)
      (make-exec-result :command-p t :tag "CREATE VIRTUAL TABLE"))))

;;;; ---------------------------------------------------------------------------
;;;; MATCH query scanner / parser
;;;; ---------------------------------------------------------------------------
;;;
;;; The scanned tokens are:
;;;   (:bare "text")  an unquoted run of characters (split into words later)
;;;   (:phrase "text") a "double quoted" phrase
;;;   (:star) (:colon) (:lparen) (:rparen)

(defun fts5-special-query-char-p (ch)
  (or (member ch '(#\Space #\Tab #\Newline #\Return #\( #\) #\" #\* #\:))))

(defun fts5-scan-query (q)
  "Scan the FTS5 query string Q into a list of lexical query tokens."
  (let ((out nil)
        (i 0)
        (n (length q)))
    (do ()
        ((>= i n))
      (let ((ch (char q i)))
        (cond
          ((member ch '(#\Space #\Tab #\Return #\Newline)) (incf i))
          ((char= ch #\() (push (list :lparen) out) (incf i))
          ((char= ch #\)) (push (list :rparen) out) (incf i))
          ((char= ch #\*) (push (list :star) out) (incf i))
          ((char= ch #\:) (push (list :colon) out) (incf i))
          ((char= ch #\")
           (let ((chars nil) (j (1+ i)) (done nil))
             (do ()
                 ((or done (>= j n)))
               (if (char= (char q j) #\")
                   (if (and (< (1+ j) n) (char= (char q (1+ j)) #\"))
                       (progn (push #\" chars) (incf j 2))
                       (progn (setq done t) (incf j)))
                   (progn (push (char q j) chars) (incf j))))
             (unless done
               (error 'sql-runtime-error :code "22023"
                      :message "unterminated string in fts5 query"))
             (push (list :phrase (coerce (nreverse chars) 'string)) out)
             (setq i j)))
          (t
           (let ((chars nil) (j i))
             (do ()
                 ((or (>= j n) (fts5-special-query-char-p (char q j))))
               (push (char q j) chars)
               (incf j))
             (when chars
               (push (list :bare (coerce (nreverse chars) 'string)) out))
             (setq i (if (> j i) j (1+ i))))))))
    (nreverse out)))

(defun fts5-query-parse (q)
  "Parse the FTS5 query string Q into a query node, or :EMPTY.
Node forms: (:term token prefix-p) (:phrase token-list prefix-p)
(:col colname subnode) (:and a b) (:or a b) (:not a b)."
  (let* ((toks (coerce (fts5-scan-query q) 'vector))
         (ntoks (length toks))
         (pos 0))
    (labels
        ((pk (&optional (k 0))
           (if (< (+ pos k) ntoks) (aref toks (+ pos k)) (list :eof)))
         (adv ()
           (let ((tk (pk)))
             (when (< pos ntoks) (incf pos))
             tk))
         (op-word-p (tok word)
           (and tok (eq (car tok) :bare) (string-equal (second tok) word)))
         (starts-operand-p (tok)
           (and tok
                (not (eq (car tok) :eof))
                (not (eq (car tok) :rparen))
                (not (eq (car tok) :star))
                (not (eq (car tok) :colon))
                (not (op-word-p tok "or"))))
         (parse-primary ()
           (let ((tok (pk)))
             (cond
               ((eq (car tok) :lparen)
                (adv)
                (let ((e (parse-or)))
                  (when (eq (car (pk)) :rparen) (adv))
                  e))
               ((eq (car tok) :phrase)
                (adv)
                (let ((tokens (fts5-tokenize (second tok)))
                      (prefix nil))
                  (when (eq (car (pk)) :star) (adv) (setq prefix t))
                  (if (null tokens)
                      :empty
                      (list :phrase tokens prefix))))
               ((eq (car tok) :bare)
                (let ((word (second tok)))
                  (if (eq (car (pk 1)) :colon)
                      (progn
                        (adv) (adv)
                        (list :col (string-downcase word) (parse-primary)))
                      (progn
                        (adv)
                        (let ((tokens (fts5-tokenize word))
                              (prefix nil))
                          (when (eq (car (pk)) :star) (adv) (setq prefix t))
                          (cond ((null tokens) :empty)
                                ((null (cdr tokens))
                                 (list :term (car tokens) prefix))
                                (t (list :phrase tokens prefix))))))))
               (t :empty))))
         (parse-not ()
           (let ((left (parse-primary)))
             (if (op-word-p (pk) "not")
                 (progn (adv) (list :not left (parse-not)))
                 left)))
         (parse-and ()
           (let ((left (parse-not)))
             (do ()
                 ((not (starts-operand-p (pk))) left)
               (when (op-word-p (pk) "and") (adv))
               (setq left (list :and left (parse-not))))))
         (parse-or ()
           (let ((left (parse-and)))
             (do ()
                 ((not (op-word-p (pk) "or")) left)
               (adv)
               (setq left (list :or left (parse-and)))))))
      (parse-or))))

;;;; ---------------------------------------------------------------------------
;;;; MATCH query evaluation against one row
;;;; ---------------------------------------------------------------------------

(defun fts5-token-region-eq (token want)
  "True when TOKEN starts with WANT (the prefix term case)."
  (and (>= (length token) (length want))
       (string= want (subseq token 0 (length want)))))

(defun fts5-col-has-token-p (coltok ci token prefix)
  (let ((toks (aref coltok ci)))
    (when toks
      (if prefix
          (some (lambda (tk) (fts5-token-region-eq tk token)) toks)
          (member token toks :test #'string=)))))

(defun fts5-col-has-phrase-p (coltok ci seq prefix)
  "True when the token list of column CI holds the consecutive tokens SEQ."
  (let ((toks (aref coltok ci))
        (n (length seq)))
    (when (and toks (>= (length toks) n))
      (let ((limit (1+ (- (length toks) n)))
            (found nil)
            (start 0))
        (do ()
            ((or found (>= start limit)) found)
          (let ((ok t))
            (dotimes (k n)
              (when ok
                (let ((tk (nth (+ start k) toks))
                      (want (nth k seq)))
                  (cond
                    ((and prefix (= k (1- n)))
                     (unless (fts5-token-region-eq tk want) (setq ok nil)))
                    (t (unless (string= tk want) (setq ok nil)))))))
            (if ok
                (setq found t)
                (incf start))))))))

(defun fts5-eval-query-node (node coltok cnames cidx)
  "Evaluate query NODE against the tokenized row COLTOK; CIDX restricts the
match to one column (a column-filtered MATCH)."
  (cond
    ((or (null node) (eq node :empty)) nil)
    ((eq (car node) :term)
     (let ((tk (second node))
           (prefix (third node)))
       (if cidx
           (fts5-col-has-token-p coltok cidx tk prefix)
           (let ((n (length coltok))
                 (found nil)
                 (i 0))
             (do ()
                 ((or found (>= i n)) found)
               (when (fts5-col-has-token-p coltok i tk prefix) (setq found t))
               (incf i))))))
    ((eq (car node) :phrase)
     (let ((seq (second node))
           (prefix (third node)))
       (if cidx
           (fts5-col-has-phrase-p coltok cidx seq prefix)
           (let ((n (length coltok))
                 (found nil)
                 (i 0))
             (do ()
                 ((or found (>= i n)) found)
               (when (fts5-col-has-phrase-p coltok i seq prefix) (setq found t))
               (incf i))))))
    ((eq (car node) :col)
     (let ((ci (position (second node) cnames :test #'string=)))
       (unless ci
         (error 'sql-runtime-error :code "42703"
                :message (format nil "no such column: ~A" (second node))))
       (fts5-eval-query-node (third node) coltok cnames ci)))
    ((eq (car node) :and)
     (and (fts5-eval-query-node (second node) coltok cnames cidx)
          (fts5-eval-query-node (third node) coltok cnames cidx)))
    ((eq (car node) :or)
     (or (fts5-eval-query-node (second node) coltok cnames cidx)
         (fts5-eval-query-node (third node) coltok cnames cidx)))
    ((eq (car node) :not)
     (and (fts5-eval-query-node (second node) coltok cnames cidx)
          (not (fts5-eval-query-node (third node) coltok cnames cidx))))
    (t nil)))

(defun fts5-frame-group-by-alias (frame alias)
  "The colgroup of FRAME whose alias is ALIAS, or NIL."
  (dolist (g (rowframe-groups frame) nil)
    (when (and (colgroup-alias g)
               (stringp (colgroup-alias g))
               (string= (colgroup-alias g) alias))
      (return g))))

(defun fts5-group-fts-table (db group)
  "The FTS5 metadata record describing colgroup GROUP, or NIL."
  (let ((ht (db-fts-tables db)))
    (when ht
      (let ((alias (colgroup-alias group))
            (names (colgroup-names group)))
        (or (and alias (stringp alias) (gethash alias ht))
            (let ((found nil))
              (maphash (lambda (k v)
                         (declare (ignore k))
                         (when (and (null found)
                                    (equalp (fts-table-columns v) names))
                           (setq found v)))
                       ht)
              found))))))

(defun fts5-eval-match (e ec)
  "Evaluate `LEFT MATCH RIGHT': LEFT names either an FTS5 virtual table (match
any column) or one of its columns (column match); RIGHT is the query text.
NULL on the right yields NULL (so the row is not selected); a query that
matches nothing yields 0."
  (let* ((left (match-expr-left e))
         (qval (eval-expr (match-expr-right e) ec)))
    (when (sql-null-p qval)
      (error 'sql-runtime-error :code "22023"
             :message "fts5: syntax error near \"\""))
    (unless (col-expr-p left)
      (error 'sql-runtime-error :code "22023"
             :message "unable to use function MATCH in the requested context"))
    (let* ((lname (col-expr-name left))
           (ltable (col-expr-table left))
           (qstr (if (stringp qval) qval (sql-to-text qval)))
           (db (ectx-db ec))
           (frame (ectx-frame ec))
           (cgroup nil)
           (cidx nil)
           (ft nil))
      (cond
        (ltable
         (let ((g (fts5-frame-group-by-alias frame ltable)))
           (when g
             (let ((hit (frame-lookup frame ltable lname)))
               (when hit
                 (setq cgroup (car hit)
                       cidx (cdr hit)
                       ft (fts5-group-fts-table db cgroup)))))))
        (t
         (let ((g (fts5-frame-group-by-alias frame lname)))
           (when (and g (fts5-group-fts-table db g))
             (setq cgroup g
                   cidx nil
                   ft (fts5-group-fts-table db g))))
         (unless cgroup
           (let ((hit (frame-lookup frame nil lname)))
             (when hit
               (setq cgroup (car hit)
                     cidx (cdr hit)
                     ft (fts5-group-fts-table db cgroup)))))))
      (unless (and ft cgroup)
        (error 'sql-runtime-error :code "42703"
               :message (format nil "unable to use function MATCH in the requested context: ~A"
                                lname)))
      (when (or (null qstr) (zerop (length qstr)))
        (return-from fts5-eval-match 0))
      (fts5-ensure-synced db ft)
      (let* ((node (fts5-query-parse qstr))
             (cnames (colgroup-names cgroup))
             (vals (colgroup-values cgroup))
             (n (length cnames))
             (coltok (make-array n)))
        (dotimes (i n)
          (setf (aref coltok i)
                (fts5-tokenize-value (if (< i (length vals))
                                         (aref vals i)
                                         :null))))
        (if (fts5-eval-query-node node coltok cnames cidx) 1 0)))))
