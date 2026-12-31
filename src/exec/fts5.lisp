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
                       (if (< i (length row)) (aref row i) +sql-null+))))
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
    (when (and ft
               (let ((mod (fts-table-module ft)))
                 (or (rtree-module-p mod)
                     (and (fboundp 'fts34-readonly-module-p)
                          (funcall 'fts34-readonly-module-p mod))
                     (and (fboundp 'geopoly-module-p)
                          (funcall 'geopoly-module-p mod))
                     (and (fboundp 'dbstat-module-p)
                          (funcall 'dbstat-module-p mod)))))
      (return-from fts5-sync-statement (values)))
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
    (when (stmt-create-virtual-table-temp stmt)
      (error 'sql-unsupported-error
             :message "CREATE TEMP VIRTUAL TABLE is not supported"))
    (when (rtree-module-p module)
      (return-from exec-create-virtual-table
        (exec-create-rtree-table db name module cols ine)))
    (when (and (fboundp 'geopoly-module-p)
               (fboundp 'exec-create-geopoly-table)
               (funcall 'geopoly-module-p module))
      (return-from exec-create-virtual-table
        (funcall 'exec-create-geopoly-table db name module cols ine)))
    (when (and (fboundp 'fts34-module-p)
               (fboundp 'exec-create-fts34-table)
               (funcall 'fts34-module-p module))
      (return-from exec-create-virtual-table
        (funcall 'exec-create-fts34-table db name module cols ine opts)))
    (unless (string= module "fts5")
      (error 'sql-unsupported-error
             :message (format nil "no such module: ~A" module)))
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

(defun fts5-text-module-p (module)
  "True when MODULE is fts5 or (when fts34 is loaded) fts3/fts4."
  (or (string-equal module "fts5")
      (and (fboundp 'fts34-text-module-p)
           (funcall 'fts34-text-module-p module))))

(defun fts5-group-fts-table (db group)
  "The FTS5/FTS3/FTS4 metadata record describing colgroup GROUP, or NIL
(excludes R-Tree, vocab, tokenizer, geopoly, and dbstat virtual tables)."
  (let ((ht (db-fts-tables db)))
    (when ht
      (let* ((alias (colgroup-alias group))
             (names (colgroup-names group))
             (direct (and alias (stringp alias) (gethash alias ht))))
        (if (and direct (fts5-text-module-p (fts-table-module direct)))
            direct
            (let ((found nil))
              (maphash (lambda (k v)
                         (declare (ignore k))
                         (when (and (null found)
                                    (fts5-text-module-p (fts-table-module v))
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
                                         +sql-null+))))
        ;; make the query visible to bm25()/rank/highlight()/snippet()
        (fts5-note-match ft node cidx cnames db)
        (if (fts5-eval-query-node node coltok cnames cidx) 1 0)))))

;;;; ---------------------------------------------------------------------------
;;;; Auxiliary functions: bm25(), the hidden rank column, highlight(), snippet()
;;;; (P1-FTS5-B)
;;;; ---------------------------------------------------------------------------
;;;
;;; The auxiliary functions read the MATCH query that is active for the SELECT
;;; currently being evaluated from *FTS5-MATCH-CONTEXT*.  EXEC-SELECT-SIMPLE
;;; binds that variable to NIL for the whole statement (so a sub-select never
;;; inherits the outer query) and FTS5-EVAL-MATCH records every MATCH it
;;; evaluates in it, which makes the query visible to the WHERE filter that
;;; contains the MATCH, to the projection and to ORDER BY.  Outside a MATCH
;;; context bm25() returns 0.0 and highlight() returns the column text
;;; unchanged - both exactly as SQLite 3.53.1 does.

(defvar *fts5-match-context* nil
  "The FTS5 MATCH query active for the SELECT being evaluated, or NIL.")

(defvar *fts5-match-ctx-cache* nil
  "Per-SELECT hash table mapping (FT CIDX NODE) -> FTS5-QUERY-CTX, or NIL
outside SELECT evaluation.  When NIL, FTS5-NOTE-MATCH does not mutate global
state, preventing MATCH in UPDATE/DELETE/triggers from leaking into later queries.")

(defparameter *fts5-bm25-k1* 1.2d0
  "BM25 term-frequency saturation parameter (SQLite's default).")
(defparameter *fts5-bm25-b* 0.75d0
  "BM25 document-length normalisation parameter (SQLite's default).")

(defstruct fts5-query-ctx
  ft                                    ; the fts-table record the MATCH applies to
  node                                  ; the parsed MATCH query node
  cidx                                  ; column the MATCH was restricted to, or NIL
  cnames                                ; vector of the table's column names
  db                                    ; database the query runs against
  (stats-valid nil)                     ; true once STATS has been computed
  (stats nil))                          ; (NROWS AVGDL DOCHITS LEAVES)

(defun fts5-note-match (ft node cidx cnames db)
  "Record the MATCH query (FT NODE CIDX) as the one active for the SELECT being
evaluated.  Only mutates state when *FTS5-MATCH-CTX-CACHE* is bound by SELECT,
and caches one context per query node so multiple MATCH clauses never thrash."
  (let ((cache *fts5-match-ctx-cache*))
    (if (null cache)
        nil
        (let* ((ht (if (eq cache :lazy)
                       (setf *fts5-match-ctx-cache* (make-hash-table :test 'equal))
                       cache))
               (key (list (fts-table-name ft) cidx node))
               (existing (gethash key ht)))
          (if existing
              (setf *fts5-match-context* existing)
              (setf *fts5-match-context*
                    (setf (gethash key ht)
                          (make-fts5-query-ctx :ft ft :node node :cidx cidx
                                               :cnames cnames :db db))))))))

;;;; --- query leaves, row tokenization, hit counting ------------------------

(defun fts5-query-leaves (node cnames default-ci)
  "The phrase leaves of query NODE as a list of (COLIDX TOKENS PREFIX).
COLIDX is the 0-based column the phrase is restricted to, or NIL for any."
  (let ((out nil))
    (labels ((rec (nd ci)
               (cond
                 ((or (null nd) (eq nd :empty)) nil)
                 ((eq (car nd) :term)
                  (push (list ci (list (second nd)) (third nd)) out))
                 ((eq (car nd) :phrase)
                  (push (list ci (second nd) (third nd)) out))
                 ((eq (car nd) :col)
                  (rec (third nd)
                       (or (position (second nd) cnames :test #'string=) ci)))
                 ((member (car nd) '(:and :or :not))
                  (rec (second nd) ci)
                  (rec (third nd) ci))
                 (t nil))))
      (rec node default-ci)
      (nreverse out))))

(defun fts5-row-tokens (rowvals cnames)
  "Vector of per-column token lists for the row values ROWVALS."
  (let* ((n (length cnames))
         (coltok (make-array n)))
    (dotimes (i n)
      (setf (aref coltok i)
            (fts5-tokenize-value (if (and rowvals (< i (length rowvals)))
                                     (aref rowvals i)
                                     +sql-null+))))
    coltok))

(defun fts5-token-row-size (coltok)
  "The total number of tokens of a tokenized row."
  (let ((n 0))
    (dotimes (i (length coltok) n)
      (incf n (length (aref coltok i))))))

(defun fts5-seq-hits (toks seq prefix)
  "Number of times the token sequence SEQ occurs in the token list TOKS."
  (let* ((tv (if (vectorp toks) toks (coerce toks 'vector)))
         (sv (if (vectorp seq) seq (coerce seq 'vector)))
         (m (length sv))
         (n (length tv))
         (hits 0))
    (if (and (> n 0) (>= n m) (> m 0))
        (dotimes (start (1+ (- n m)) hits)
          (let ((ok t))
            (dotimes (k m)
              (when ok
                (let ((tk (aref tv (+ start k)))
                      (want (aref sv k)))
                  (if (and prefix (= k (1- m)))
                      (unless (fts5-token-region-eq tk want) (setq ok nil))
                      (unless (string= tk want) (setq ok nil))))))
            (when ok (incf hits))))
        0)))

(defun fts5-leaf-hits (coltok ci seq prefix)
  "Hits of the phrase SEQ in the tokenized row COLTOK, in column CI or, when CI
is NIL, summed over every column."
  (let ((ncols (length coltok))
        (total 0))
    (cond
      ((and ci (>= ci 0) (< ci ncols))
       (fts5-seq-hits (aref coltok ci) seq prefix))
      (ci 0)
      (t (dotimes (i ncols total)
           (incf total (fts5-seq-hits (aref coltok i) seq prefix)))))))

;;;; --- BM25 -----------------------------------------------------------------

(defun fts5-ctx-stats (c)
  "Per-query statistics of the match context C: (NROWS AVGDL DOCHITS LEAVES).
NROWS/AVGDL describe the whole virtual table; DOCHITS holds, for every leaf,
the number of rows containing that phrase."
  (if (fts5-query-ctx-stats-valid c)
      (fts5-query-ctx-stats c)
      (let* ((ft (fts5-query-ctx-ft c))
             (db (fts5-query-ctx-db c))
             (tbl (and db (find-table db (fts-table-name ft))))
             (rows (and tbl (asql-table-rows tbl)))
             (cnames (fts5-query-ctx-cnames c))
             (leaves (fts5-query-leaves (fts5-query-ctx-node c) cnames
                                        (fts5-query-ctx-cidx c)))
             (n (length rows))
             (total 0)
             (dochits (make-array (length leaves) :initial-element 0)))
        (dolist (row rows)
          (let ((coltok (fts5-row-tokens row cnames)))
            (incf total (fts5-token-row-size coltok))
            (let ((li 0))
              (dolist (lf leaves)
                (when (> (fts5-leaf-hits coltok (first lf) (second lf) (third lf)) 0)
                  (incf (aref dochits li)))
                (incf li)))))
        (setf (fts5-query-ctx-stats c)
              (list n
                    (if (> n 0) (/ (float total 0.0d0) n) 0.0d0)
                    dochits
                    leaves)
              (fts5-query-ctx-stats-valid c) t)
        (fts5-query-ctx-stats c))))

(defun fts5-bm25-score (c rowvals k1 b)
  "The BM25 score of the row ROWVALS under the match context C.  Lower (more
negative) is a better match; the score is never positive."
  (let* ((stats (fts5-ctx-stats c))
         (n (first stats))
         (avgdl (second stats))
         (dochits (third stats))
         (leaves (fourth stats))
         (coltok (fts5-row-tokens rowvals (fts5-query-ctx-cnames c)))
         (D (float (fts5-token-row-size coltok) 0.0d0))
         (k1 (float k1 0.0d0))
         (b (float b 0.0d0))
         (score 0.0d0)
         (li 0))
    (if (or (<= n 0) (null leaves))
        0.0d0
        (progn
          (dolist (lf leaves)
            (let ((hits (fts5-leaf-hits coltok (first lf) (second lf) (third lf))))
              (when (> hits 0)
                (let* ((nq (aref dochits li))
                       (idf (log (/ (+ (- n nq) 0.5d0) (+ nq 0.5d0))))
                       (f (float hits 0.0d0))
                       (norm (if (> avgdl 0.0d0) (/ D avgdl) 1.0d0))
                       (tf (/ (* f (+ k1 1.0d0))
                              (+ f (* k1 (+ (- 1.0d0 b) (* b norm)))))))
                  ;; SQLite clamps a non-positive idf so bm25 stays <= 0
                  (when (<= idf 0.0d0) (setq idf 1.0d-6))
                  (setq score (- score (* idf tf))))))
            (incf li))
          score))))

;;;; --- locating the FTS5 table of the current row ---------------------------

(defun fts5-row-group (ec table-name)
  "The colgroup visible from EC that belongs to the FTS5 table called
TABLE-NAME, or NIL.  TABLE-NAME NIL accepts any FTS5 table.  A colgroup that
carries a table alias always wins over the fallback that recognises an FTS5
colgroup by its column names, so the projected output group built for ORDER BY
can never shadow the scanned table (an unqualified `rank' in ORDER BY is then
scored from the row itself, not from the projected values)."
  (let ((db (ectx-db ec)))
    (dolist (aliased '(t nil) nil)
      (dolist (f (cons (ectx-frame ec) (ectx-outers ec)))
        (dolist (g (rowframe-groups f))
          (let ((alias (colgroup-alias g)))
            (when (and (or (null table-name)
                           (and (stringp alias) (string-equal alias table-name)))
                       (not (and (stringp alias)
                                 (string= alias *using-group-alias*)))
                       (if aliased (stringp alias) t)
                       (fts5-group-fts-table db g))
              (return-from fts5-row-group g))))))))

(defun fts5-match-group (ec table-name)
  "The colgroup and the match context of the active MATCH query on TABLE-NAME
visible from EC, or (values NIL NIL) when no such MATCH is active."
  (let* ((c *fts5-match-context*)
         (group (and c (fts5-row-group ec table-name)))
         (ft (and group (fts5-group-fts-table (ectx-db ec) group))))
    (if (and c group ft (eq ft (fts5-query-ctx-ft c)))
        (values group c)
        (values nil nil))))

(defun fts5-bm25-value (ec table-name k1 b)
  "The bm25 score of the current row of the FTS5 table TABLE-NAME; 0.0 when no
MATCH query is active for that table."
  (multiple-value-bind (group c) (fts5-match-group ec table-name)
    (if group
        (fts5-bm25-score c (colgroup-values group) k1 b)
        0.0d0)))

(defun fts5-hidden-column-value (e ec)
  "The hidden `rank' column of an FTS5 virtual table: its value for a row is
bm25(TABLE), exactly as in SQLite.  Returns (values VALUE T) when E references
the hidden column and (values NIL NIL) otherwise; a real column called `rank'
always wins."
  (when (col-expr-p e)
    (let ((name (col-expr-name e)))
      (when (and (= (length name) 4)
                 (let ((c0 (char name 0)))
                   (or (char= c0 #\r) (char= c0 #\R)))
                 (string-equal name "rank"))
        (let ((table (col-expr-table e)))
          (unless (or (frame-lookup (ectx-frame ec) table name)
                      (some (lambda (f) (frame-lookup f table name))
                            (ectx-outers ec)))
            (when (fts5-row-group ec table)
              (values (fts5-bm25-value ec table *fts5-bm25-k1* *fts5-bm25-b*) t))))))))

;;;; --- highlighting ---------------------------------------------------------

(defun fts5-aux-text (v)
  "The text of a string argument of an FTS5 auxiliary function."
  (if (or (null v) (sql-null-p v)) "" (sql-to-text v)))

(defun fts5-aux-table-name (arg ec)
  "The table name an FTS5 auxiliary function call refers to: the identifier
argument as written, or the text of a string expression."
  (if (col-expr-p arg)
      (col-expr-name arg)
      (let ((v (eval-expr arg ec)))
        (and (stringp v) (string-downcase v)))))

(defun fts5-raw-column-value (group ci)
  "Column CI of GROUP, or +SQL-NULL+ when CI is out of range."
  (let ((vals (colgroup-values group)))
    (if (and (integerp ci) (>= ci 0) (< ci (length vals)))
        (aref vals ci)
        +sql-null+)))

(defun fts5-column-text (v)
  "The TEXT content of the SQL value V, or NIL for NULL."
  (cond ((sql-null-p v) nil)
        ((stringp v) v)
        (t (sql-to-text v))))

(defun fts5-token-spans (text)
  "The word tokens of TEXT as a list of (START END LOWER-TOKEN)."
  (when (stringp text)
    (let ((out nil)
          (n (length text))
          (i 0))
      (do ()
          ((>= i n) (nreverse out))
        (if (fts5-word-char-p (char text i))
            (let ((start i))
              (incf i)
              (do () ((or (>= i n) (not (fts5-word-char-p (char text i)))))
                (incf i))
              (push (list start i (string-downcase (subseq text start i))) out))
            (incf i))))))

(defun fts5-column-marks (spans leaves ci)
  "Boolean vector marking the tokens of SPANS that are part of a query phrase
applicable to column CI."
  (let* ((n (length spans))
         (marks (make-array n :initial-element nil))
         (toks (coerce (mapcar #'third spans) 'vector)))
    (dolist (lf leaves marks)
      (let ((lci (first lf))
            (seq (coerce (second lf) 'vector))
            (prefix (third lf)))
        (when (or (null lci) (eql lci ci))
          (let ((m (length seq)))
            (when (and (>= n m) (> m 0))
              (dotimes (start (1+ (- n m)))
                (let ((ok t))
                  (dotimes (k m)
                    (when ok
                      (let ((tk (aref toks (+ start k)))
                            (want (aref seq k)))
                        (if (and prefix (= k (1- m)))
                            (unless (fts5-token-region-eq tk want) (setq ok nil))
                            (unless (string= tk want) (setq ok nil))))))
                  (when ok
                    (dotimes (k m) (setf (aref marks (+ start k)) t))))))))))))

(defun fts5-render-span-range (text spans marks open close i-from i-to
                               keep-prefix keep-suffix)
  "TEXT from token I-FROM through token I-TO with every marked token wrapped in
OPEN ... CLOSE; runs of adjacent marked tokens share one OPEN/CLOSE pair,
exactly like SQLite's highlight().  KEEP-PREFIX keeps the column text that
precedes token I-FROM and KEEP-SUFFIX the text that follows token I-TO, so
punctuation and whitespace at the edges of the column are only dropped when
the caller replaces them with an ellipsis."
  (let* ((spv (coerce spans 'vector))
         (parts nil)
         (pos (if keep-prefix 0 (first (aref spv i-from))))
         (in-run nil))
    (do ((i i-from (1+ i)))
        ((> i i-to))
      (let* ((sp (aref spv i))
             (start (first sp))
             (end (second sp))
             (marked (aref marks i)))
        (when (and in-run (not marked))
          (push close parts)
          (setq in-run nil))
        (when (> start pos) (push (subseq text pos start) parts))
        (when marked
          (unless in-run (push open parts) (setq in-run t)))
        (push (subseq text start end) parts)
        (setq pos end)))
    (when in-run (push close parts))
    (when (and keep-suffix (< pos (length text)))
      (push (subseq text pos) parts))
    (with-output-to-string (s)
      (dolist (p (nreverse parts)) (write-string p s)))))

(defun fts5-highlight-text (text spans marks open close)
  "TEXT with every marked token wrapped in OPEN ... CLOSE.  The rest of the
column - leading and trailing punctuation and whitespace included - is copied
unmodified, exactly as SQLite's highlight() does."
  (if (zerop (length spans))
      text
      (fts5-render-span-range text spans marks open close
                              0 (1- (length spans)) t t)))

;;;; --- snippets -------------------------------------------------------------

(defun fts5-snippet-window (marks w)
  "The token range (values START END) of at most W tokens that holds the most
marked tokens, centred on the best matching token."
  (let* ((n (length marks))
         (m (max 1 (min w n)))
         (best 0)
         (best-count -1))
    (if (<= n m)
        (values 0 (1- n))
        (let ((starts (list 0)))
          (dotimes (i n)
            (when (aref marks i)
              (push (max 0 (min (- i (floor (1- m) 2)) (- n m))) starts)))
          (dolist (s (nreverse starts))
            (let ((cnt 0))
              (dotimes (k m) (when (aref marks (+ s k)) (incf cnt)))
              (when (> cnt best-count)
                (setq best-count cnt best s))))
          (values best (+ best m -1))))))

(defun fts5-snippet-build (text leaves ci open close ellipsis maxtok)
  "A snippet of TEXT: at most MAXTOK tokens around the best match, highlighted
with OPEN/CLOSE and marked as truncated with ELLIPSIS.  A side of the window
that reaches the edge of the column keeps the column text there (and gets no
ellipsis); a truncated side drops the text beyond the window boundary and is
marked with ELLIPSIS instead."
  (let ((spans (fts5-token-spans text)))
    (if (zerop (length spans))
        text
        (let* ((ntok (length spans))
               (marks (fts5-column-marks spans leaves ci)))
          (multiple-value-bind (s e) (fts5-snippet-window marks maxtok)
            (let ((out nil))
              (when (> s 0) (push ellipsis out))
              (push (fts5-render-span-range text spans marks open close s e
                                            (zerop s) (= e (1- ntok)))
                    out)
              (when (< e (1- ntok)) (push ellipsis out))
              (with-output-to-string (s)
                (dolist (p (nreverse out)) (write-string p s)))))))))

(defun fts5-best-snippet-column (group leaves)
  "The index of the column of GROUP holding the most query phrase hits."
  (let ((vals (colgroup-values group))
        (n (length (colgroup-values group)))
        (best 0)
        (best-count -1))
    (dotimes (i n best)
      (let* ((text (fts5-column-text (aref vals i)))
             (count (if text
                        (count-if #'identity
                                  (fts5-column-marks (fts5-token-spans text)
                                                     leaves i))
                        0)))
        (when (> count best-count)
          (setq best-count count best i))))))

;;;; --- the auxiliary functions themselves ------------------------------------

(defun fts5-eval-bm25 (e ec)
  "bm25(TABLE): the BM25 score of the current row using SQLite defaults (k1=1.2, b=0.75)."
  (let* ((args (func-expr-args e))
         (nargs (length args)))
    (unless (= nargs 1)
      (error 'sql-unsupported-error
             :message (if (< nargs 1)
                          "wrong number of arguments to function bm25()"
                          "bm25() per-column weights are not supported")))
    (let* ((tname (fts5-aux-table-name (first args) ec))
           (group (and tname (fts5-row-group ec tname))))
      (unless group
        (error 'sql-runtime-error :code "42703"
               :message (format nil "unable to use function bm25 in the requested context: ~A"
                                (or tname ""))))
      (let ((c *fts5-match-context*)
            (ft (fts5-group-fts-table (ectx-db ec) group)))
        (if (and c ft (eq ft (fts5-query-ctx-ft c)))
            (fts5-bm25-score c (colgroup-values group) *fts5-bm25-k1* *fts5-bm25-b*)
            0.0d0)))))

(defun fts5-eval-highlight (e ec)
  "highlight(TABLE, COLIDX, OPEN, CLOSE): the column text with every matching
token wrapped in OPEN ... CLOSE, original casing and punctuation preserved."
  (let* ((args (func-expr-args e))
         (nargs (length args)))
    (unless (= nargs 4)
      (error 'sql-runtime-error :code "42725"
             :message "wrong number of arguments to function highlight()"))
    (let* ((tname (fts5-aux-table-name (first args) ec))
           (ci (truncate (sql-to-number (eval-expr (second args) ec))))
           (open (fts5-aux-text (eval-expr (third args) ec)))
           (close (fts5-aux-text (eval-expr (fourth args) ec)))
           (group (and tname (fts5-row-group ec tname))))
      (unless group
        (error 'sql-runtime-error :code "42703"
               :message (format nil "unable to use function highlight in the requested context: ~A"
                                (or tname ""))))
      (let ((text (fts5-column-text (fts5-raw-column-value group ci))))
        (if (null text)
            +sql-null+
            (multiple-value-bind (mgroup c) (fts5-match-group ec tname)
              (declare (ignore mgroup))
              (if (null c)
                  text                  ; no MATCH context: text unchanged
                  (let* ((leaves (fts5-query-leaves (fts5-query-ctx-node c)
                                                    (fts5-query-ctx-cnames c)
                                                    (fts5-query-ctx-cidx c)))
                         (spans (fts5-token-spans text))
                         (marks (fts5-column-marks spans leaves ci)))
                    (fts5-highlight-text text spans marks open close)))))))))

(defun fts5-eval-snippet (e ec)
  "snippet(TABLE, COLIDX, OPEN, CLOSE [, ELLIPSIS [, MAXTOKENS]]): a window of
at most MAXTOKENS tokens around the best match, highlighted and ellipsized.
COLIDX -1 selects the column with the most matches."
  (let* ((args (func-expr-args e))
         (nargs (length args)))
    (unless (and (>= nargs 3) (<= nargs 6))
      (error 'sql-runtime-error :code "42725"
             :message "wrong number of arguments to function snippet()"))
    (let* ((tname (fts5-aux-table-name (first args) ec))
           (ci (truncate (sql-to-number (eval-expr (second args) ec))))
           (open (fts5-aux-text (eval-expr (third args) ec)))
           (close (if (>= nargs 4) (fts5-aux-text (eval-expr (fourth args) ec)) ""))
           (ellipsis (if (>= nargs 5)
                         (fts5-aux-text (eval-expr (fifth args) ec))
                         "..."))
           (maxtok (if (>= nargs 6)
                       (truncate (sql-to-number (eval-expr (sixth args) ec)))
                       64))
           (group (and tname (fts5-row-group ec tname))))
      (unless group
        (error 'sql-runtime-error :code "42703"
               :message (format nil "unable to use function snippet in the requested context: ~A"
                                (or tname ""))))
      (multiple-value-bind (mgroup c) (fts5-match-group ec tname)
        (declare (ignore mgroup))
        (let* ((leaves (when c
                         (fts5-query-leaves (fts5-query-ctx-node c)
                                            (fts5-query-ctx-cnames c)
                                            (fts5-query-ctx-cidx c))))
               (ci (if (< ci 0) (fts5-best-snippet-column group leaves) ci))
               (text (fts5-column-text (fts5-raw-column-value group ci))))
          (if (null text)
              +sql-null+
              (fts5-snippet-build text leaves ci open close ellipsis maxtok)))))))

(defparameter *fts5-source-id*
  "fts5: arterial-sql (sqlite 3.53.1 compat)"
  "Source identifier returned by fts5_source_id(), mirroring sqlite_source_id().")

(defvar *fts5-locale-magic* nil
  "Per-process 16-byte magic header prefixed to fts5_locale() tagged blobs,
matching SQLite 3.53.1's connection-scoped locale blob tag.")

(defun fts5-locale-magic ()
  "Return the 16-byte magic header for fts5_locale() blobs, initializing once."
  (or *fts5-locale-magic*
      (let ((m (make-octet-vec 16)))
        (dotimes (i 16)
          (setf (aref m i) (random 256)))
        (setq *fts5-locale-magic* m))))

(defun fts5-value-bytes (v)
  "Raw UTF-8/binary byte vector for an fts5_locale() argument: NULL is empty,
BLOB stays raw bytes, everything else is converted via SQL-TO-TEXT to UTF-8."
  (cond ((sql-null-p v) (make-octet-vec 0))
        ((sql-blob-p v) v)
        (t (string-to-utf8 (sql-to-text v)))))

(defun fts5-parse-strict-int (v)
  "Parse V as a strict SQLite integer argument for fts5_get_locale(): accepts
integers and integer-only strings with optional surrounding ASCII whitespace,
and rejects NULL, floats, blobs, empty strings, and trailing junk."
  (cond
    ((integerp v) v)
    ((stringp v)
     (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) v))
            (n (length s))
            (i 0))
       (when (zerop n) (return-from fts5-parse-strict-int nil))
       (when (or (char= (char s 0) #\+) (char= (char s 0) #\-))
         (setq i 1))
       (when (>= i n) (return-from fts5-parse-strict-int nil))
       (do ((j i (1+ j)))
           ((>= j n) (parse-integer s))
         (unless (digit-char-p (char s j))
           (return-from fts5-parse-strict-int nil)))))
    (t nil)))

(defun fts5-eval-source-id (e)
  "fts5_source_id(): version/source identifier string."
  (unless (null (func-expr-args e))
    (error 'sql-runtime-error :code "42725"
           :message "wrong number of arguments to function fts5_source_id()"))
  *fts5-source-id*)

(defun fts5-eval-fts5-ctor (e ec)
  "fts5(X): SQLite 3.53.1 takes 1 argument and returns NULL to SQL callers
(the pointer-binding overload is C-API only)."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 1)
      (error 'sql-runtime-error :code "42725"
             :message "wrong number of arguments to function fts5()"))
    (eval-expr (first args) ec)
    +sql-null+))

(defun fts5-eval-locale (e ec)
  "fts5_locale(LOCALE, VALUE): matches SQLite 3.53.1.
When LOCALE is NULL or empty, returns VALUE as TEXT (or NULL if VALUE is NULL).
Otherwise returns a BLOB: [16-byte tag][utf8(LOCALE)][0x00][bytes(VALUE)].
Note: FTS5 virtual-table option locale=1 remains refused with 0A000."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 2)
      (error 'sql-runtime-error :code "42725"
             :message "wrong number of arguments to function fts5_locale()"))
    (let* ((loc-val (eval-expr (first args) ec))
           (txt-val (eval-expr (second args) ec))
           (loc-bytes (fts5-value-bytes loc-val))
           (loc-len (length loc-bytes)))
      (if (zerop loc-len)
          (if (sql-null-p txt-val)
              +sql-null+
              (sql-to-text txt-val))
          (let* ((magic (fts5-locale-magic))
                 (val-bytes (fts5-value-bytes txt-val))
                 (val-len (length val-bytes))
                 (out (make-octet-vec (+ 16 loc-len 1 val-len))))
            (dotimes (i 16)
              (setf (aref out i) (aref magic i)))
            (dotimes (i loc-len)
              (setf (aref out (+ 16 i)) (aref loc-bytes i)))
            (setf (aref out (+ 16 loc-len)) 0)
            (dotimes (i val-len)
              (setf (aref out (+ 17 loc-len i)) (aref val-bytes i)))
            out)))))

(defun fts5-eval-get-locale (e ec)
  "fts5_get_locale(TABLE, COLIDX): matches SQLite 3.53.1 on non-locale FTS5
tables. Validates FTS5 table context, strict integer COLIDX, and column bounds,
and returns NULL (since locale=1 is refused with 0A000 on CREATE VIRTUAL TABLE)."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 2)
      (error 'sql-runtime-error :code "42725"
             :message "wrong number of arguments to function fts5_get_locale()"))
    (let* ((targ (first args))
           (tname (and (col-expr-p targ)
                       (null (col-expr-table targ))
                       (col-expr-name targ)))
           (group (and tname (fts5-row-group ec tname))))
      (unless group
        (error 'sql-runtime-error :code "42703"
               :message "unable to use function fts5_get_locale in the requested context"))
      (let* ((civ (eval-expr (second args) ec))
             (ci (fts5-parse-strict-int civ)))
        (unless ci
          (error 'sql-runtime-error :code "22P02"
                 :message "non-integer argument passed to function fts5_get_locale()"))
        (let ((ncols (length (colgroup-values group))))
          (when (or (< ci 0) (>= ci ncols))
            (error 'sql-runtime-error :code "22003"
                   :message "column index out of range")))
        +sql-null+))))

(defun fts5-eval-insttoken (e ec)
  "fts5_insttoken(X): SQLite 3.53.1 takes 1 argument and returns it unchanged
at the SQL level (the insttoken cursor flag is C-API extension only)."
  (let ((args (func-expr-args e)))
    (unless (= (length args) 1)
      (error 'sql-runtime-error :code "42725"
             :message "wrong number of arguments to function fts5_insttoken()"))
    (eval-expr (first args) ec)))

(defun fts5-scalar-function (name e ec)
  "Evaluate FTS5 scalar/auxiliary function calls and refuse legacy FTS3/FTS4
functions with SQLSTATE 0A000.  Returns (values VALUE T) when handled and
(values NIL NIL) otherwise, so EVAL-FUNC falls through to ordinary scalar
functions for every other name."
  (let ((nm (string-downcase (string name))))
    (cond
      ((string= nm "bm25") (values (fts5-eval-bm25 e ec) t))
      ((string= nm "highlight") (values (fts5-eval-highlight e ec) t))
      ((string= nm "snippet") (values (fts5-eval-snippet e ec) t))
      ((string= nm "fts5_source_id") (values (fts5-eval-source-id e) t))
      ((string= nm "fts5") (values (fts5-eval-fts5-ctor e ec) t))
      ((string= nm "fts5_locale") (values (fts5-eval-locale e ec) t))
      ((string= nm "fts5_get_locale") (values (fts5-eval-get-locale e ec) t))
      ((string= nm "fts5_insttoken") (values (fts5-eval-insttoken e ec) t))
      ((string= nm "offsets")
       (error 'sql-unsupported-error
              :message "offsets() is an FTS3/FTS4 function and is not supported; use FTS5 highlight() or snippet()"))
      ((string= nm "matchinfo")
       (error 'sql-unsupported-error
              :message "matchinfo() is an FTS3/FTS4 function and is not supported; use FTS5 bm25()"))
      ((string= nm "fts3_tokenizer")
       (error 'sql-unsupported-error
              :message "fts3_tokenizer() is an FTS3/FTS4 function and is not supported"))
      ((string= nm "optimize")
       (error 'sql-unsupported-error
              :message "optimize() is an FTS3/FTS4 function and is not supported"))
      (t (values nil nil)))))
