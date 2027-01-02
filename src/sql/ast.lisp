(in-package #:asql.sql)
;;; SQL AST definitions (M1)
;;;
;;; All names (table, column, alias, function) are lower-case strings, matching
;;; the lexer.  Literal expression values are Lisp values:
;;;   :null | integer | double-float | string | (unsigned-byte 8) vector

;;;; ---------------------------------------------------------------------------
;;;; Expressions
;;;; ---------------------------------------------------------------------------

(defstruct lit-expr value (bool-p nil))
(defstruct col-expr table name)
(defstruct star-expr table)
(defstruct unary-expr op arg)
(defstruct binary-expr op left right)
;; FILTER holds the optional `FILTER (WHERE expr)' predicate of an aggregate
;; call: only rows for which it is SQL-truthy take part in the accumulation.
;; OVER holds the WINDOW-SPEC of a window function call (NIL for a plain
;; scalar/aggregate call).
;; ORDER-BY holds optional in-aggregate `ORDER BY ...' order-item list (PG mode).
;; WITHIN-GROUP holds optional ordered-set aggregate `WITHIN GROUP (ORDER BY ...)'
;; metadata (NIL when absent).
(defstruct func-expr name args distinct star filter over
  (order-by nil)
  (within-group nil))

;; One bound of a window frame.  KIND is one of :unbounded-preceding,
;; :preceding, :current-row, :following or :unbounded-following; EXPR is the
;; offset expression of an `N PRECEDING' / `N FOLLOWING' bound (NIL otherwise).
(defstruct window-bound kind expr)

;; The `OVER (...)' specification of a window function call.
;;   PARTITION     - list of PARTITION BY expressions
;;   ORDER-BY      - list of ORDER-ITEM nodes (ASC/DESC/NULLS FIRST/LAST reuse)
;;   FRAME-KIND    - NIL (no explicit frame clause), :rows, :range or :groups
;;   START/END     - WINDOW-BOUND descriptors of an explicit frame
;;   FRAME-EXCLUDE - NIL (or :no-others), :current-row, :group or :ties
;;   BASE-NAME     - optional named window reference (cleared once resolved)
;;   PAREN-P       - T for OVER (w ...) / WINDOW w2 AS (w1 ...), NIL for OVER w
(defstruct window-spec partition order-by frame-kind start end
  (frame-exclude nil)
  (base-name nil)
  (paren-p nil))
(defstruct case-expr operand whens else)
(defstruct cast-expr arg type)
(defstruct between-expr arg low high not-p)
(defstruct in-expr arg items query not-p)
(defstruct like-expr arg pattern escape not-p glob-p (ilike-p nil))
;; `left MATCH right': the FTS5 full-text match operator.  LEFT names a virtual
;; table or one of its columns, RIGHT is the FTS5 query text expression.
(defstruct match-expr left right)
(defstruct is-null-expr arg not-p)
(defstruct is-distinct-expr left right not-p)
(defstruct exists-expr query not-p)
;; `left <op> ALL|ANY|SOME (query)': PostgreSQL quantified subquery comparison.
;; OP is :eq/:ne/:lt/:le/:gt/:ge; QUANTIFIER is :all or :any.
(defstruct quantified-expr op quantifier left query)
(defstruct subquery-expr query)
(defstruct param-expr index)
;; `(e1, e2, ...)': row-value (tuple) expression with 2 or more elements.
(defstruct row-expr items)
;; `expr COLLATE <name>': the postfix collation operator.  COLLATION is an
;; upper-case collation name ("BINARY", "NOCASE").
(defstruct collate-expr arg collation)

;; RAISE(IGNORE) / RAISE(ROLLBACK|ABORT|FAIL, expr): the trigger-only raise
;; statement expression.  KIND is :ignore, :rollback, :abort or :fail;
;; MESSAGE-EXPR is the optional error-message expression (NIL for IGNORE).
(defstruct raise-expr kind message-expr)

;;;; ---------------------------------------------------------------------------
;;;; Query clauses
;;;; ---------------------------------------------------------------------------

(defstruct select-item expr alias)
(defstruct order-item expr dir nulls)          ; dir: :asc :desc | nulls: :first :last nil
;; SCHEMA is NIL for an unqualified table reference, or the lower-case schema
;; name of a "schema.table" reference (e.g. "pg_catalog").
;; ONLY-P is T when `ONLY tbl' is written (PostgreSQL inheritance).
(defstruct table-ref name alias schema (only-p nil))
(defstruct subquery-ref query alias (lateral nil))
;; Table-valued function reference in FROM:
;;   [LATERAL] [schema.]name(args...) [WITH ORDINALITY] [AS] [alias [(col1 [type1], ...)]]
(defstruct tvf-ref name args schema alias col-aliases
  (col-types nil)
  (ordinality nil)
  (lateral nil))
;; TYPE is :inner, :left, :right, :full or :cross.  A join carries either an ON
;; expression (ON) or, for `JOIN ... USING (c1, c2)', the list of USING column
;; names (USING); the two are mutually exclusive.  NATURAL marks a
;; `NATURAL [INNER | LEFT | RIGHT | FULL] JOIN': the USING column list is
;; derived at run time from the two input schemas (never from the parse).
;; USING-ALIAS holds the optional alias from `JOIN ... USING (...) AS alias'
;; (NIL when absent).
(defstruct join-ref type left right on using natural (using-alias nil))
;; A column definition.  CHECKS holds the column's CHECK constraint expressions
;; (each must not evaluate to FALSE for any stored row) and REFERENCES holds the
;; column's FOREIGN KEY specs as (parent-table . parent-column-names) pairs
;; (PARENT-COLUMN-NAMES is NIL when the parent's PRIMARY KEY is meant).
;;
;; NOT-NULL is the effective NOT NULL flag the engine enforces (a PRIMARY KEY
;; column is implicitly NOT NULL here); NOT-NULL-DECLARED records whether NOT
;; NULL was written in the DDL, which is what PRAGMA table_info reports.
;; DEFAULT-TEXT is the declared DEFAULT's own source text, which SQLite echoes
;; verbatim from PRAGMA table_info.
;; A FOREIGN KEY reference: PARENT is the referenced table, COLS the referenced
;; column list (NIL = the parent's PRIMARY KEY).  ON-DELETE is :no-action,
;; :cascade or :set-null; DEFERRABLE / INITIALLY-DEFERRED record the SQLite
;; DEFERRABLE clause (a deferred FK is checked at COMMIT, not per statement).
(defstruct fk-def parent cols (on-delete :no-action) (on-update :no-action)
  deferrable initially-deferred (match-type :simple))

(defstruct col-def name type not-null primary-key unique default checks references
  (default-text nil)
  (not-null-declared nil)
  (type-given nil)
  ;; COLLATE clause of the column: "BINARY" (the default) or "NOCASE".
  (collation "BINARY")
  ;; generated column: GENERATED-EXPR is the value expression (NIL = ordinary
  ;; column), GENERATED-TEXT its source text, GENERATED-STORED-P the storage
  ;; class (T = STORED, NIL = VIRTUAL, the default).
  (generated-expr nil)
  (generated-text nil)
  (generated-stored-p nil)
  ;; 1-based position of this column inside the table's PRIMARY KEY, or NIL
  ;; when the column is not part of it (PRAGMA table_info's `pk' column).
  (pk-ordinal nil)
  ;; T when the column's PRIMARY KEY sort direction was declared DESC.
  (pk-desc nil)
  (autoincrement nil))

;;;; ---------------------------------------------------------------------------
;;;; Statements
;;;; ---------------------------------------------------------------------------

(defstruct stmt-select
  distinct columns from where group-by having order-by limit offset
  (windows nil)
  (distinct-on nil))

;; A compound SELECT: OP is :union, :union-all, :intersect or :except; LEFT and
;; RIGHT are SELECT statements (simple or compound).  ORDER-BY / LIMIT / OFFSET
;; belong to the compound as a whole, exactly like SQLite.
(defstruct stmt-setop op left right order-by limit offset)

;; ALTER TABLE tbl ADD [COLUMN] <col-def>
(defstruct stmt-alter-add table col)

;; ALTER TABLE [ONLY] tbl ADD [CONSTRAINT cname] (PRIMARY KEY | UNIQUE | CHECK | FOREIGN KEY) ...
;; KIND is :primary-key, :unique, :check, or :foreign-key.
(defstruct stmt-alter-add-constraint
  table cname kind columns fk-def check-expr
  (not-valid nil)
  (deferrable nil)
  (initially-deferred nil)
  (nulls-not-distinct nil))

;; INSERT INTO tbl [(cols)] VALUES (...) | SELECT ...
;;
;; OR-CLAUSE is the statement level conflict resolution algorithm:
;;   NIL (the default ABORT), :ignore, :replace, :abort, :fail or :rollback.
;; UPSERT-ACTION is NIL (no ON CONFLICT clause), :nothing (DO NOTHING) or
;; :update (DO UPDATE SET ...); UPSERT-TARGET is :any when the conflict target
;; was omitted, else the list of target column names.  UPSERT-SETS holds the
;; DO UPDATE assignments as (column . expression) pairs and UPSERT-WHERE the
;; optional WHERE of the DO UPDATE.  RETURNING holds the select-items of a
;; trailing RETURNING clause (NIL when absent).
(defstruct stmt-insert table columns rows query
  (or-clause nil)
  (upsert-target nil)
  (upsert-action nil)
  (upsert-sets nil)
  (upsert-where nil)
  ;; Additional chained ON CONFLICT clauses beyond the first, each stored as
  ;; (target action sets where).
  (extra-conflicts nil)
  (default-values nil)
  (ctes nil)
  (returning nil)
  ;; Optional target table alias: INSERT INTO tbl AS alias ...
  (alias nil))

;; UPDATE tbl [alias] SET col = expr [, ...] [FROM from-clause] [WHERE expr]
(defstruct stmt-update table alias sets where
  (from nil)
  (ctes nil)
  (returning nil))

(defstruct stmt-delete table alias where
  (ctes nil)
  (using nil)
  (returning nil))

;; A standalone VALUES (e1, e2), (e3, e4) query: ROWS is a list of expression
;; lists, exposed as columns column1, column2, ...
(defstruct stmt-values rows)

(defstruct stmt-create-table name columns if-not-exists
  ;; table-level CHECK constraint expressions
  (checks nil)
  ;; table-level composite FOREIGN KEY (cols) REFERENCES parent(pcols) specs,
  ;; each (child-column-names fk-def)
  (foreign-keys nil)
  ;; T for CREATE TEMP / TEMPORARY TABLE (per-connection, never persisted)
  (temp nil)
  ;; table-level composite UNIQUE constraints: list of column-name lists
  (uniques nil)
  ;; table options written after the column list
  (strict nil)
  (without-rowid nil)
  ;; PostgreSQL declarative partitioning:
  ;;   PARTITION-BY: plist (:strategy :list|:range|:hash :keys key-list) or NIL
  ;;   PARTITION-OF: parent table name string or NIL
  ;;   PARTITION-BOUND: plist (:kind :default|:in|:from-to|:modulus-remainder
  ;;                           :values ... :from ... :to ...
  ;;                           :modulus ... :remainder ...) or NIL
  (partition-by nil)
  (partition-of nil)
  (partition-bound nil)
  ;; PostgreSQL table inheritance: list of parent table name strings (NIL when absent)
  (inherits nil))

;; CREATE SCHEMA [IF NOT EXISTS] name [AUTHORIZATION role] [schema_element ...]
;; ELEMENTS holds optional child DDL statements (NIL when absent).
(defstruct stmt-create-schema name
  (if-not-exists nil)
  (authorization nil)
  (elements nil))

;; DROP SCHEMA [IF EXISTS] name [, ...] [CASCADE | RESTRICT]
;; NAMES is a list of schema name strings.
(defstruct stmt-drop-schema names if-exists cascade)

;; CREATE TABLE [IF NOT EXISTS] name AS SELECT ... : the column definitions come
;; from the query's output columns and every returned row is inserted.
(defstruct stmt-create-table-as name if-not-exists query (temp nil))

;; CREATE [OR REPLACE] [TEMP|TEMPORARY] VIEW [IF NOT EXISTS] name [(cols)] AS <select>
;; QUERY-TEXT holds the verbatim SELECT source, which is what the catalog
;; persists and re-parses on demand.
(defstruct stmt-create-view name query-text (temp nil) (if-not-exists nil)
  (columns nil)
  (or-replace nil))

;; DROP VIEW [IF EXISTS] name
(defstruct stmt-drop-view name if-exists)

;; CREATE [TEMP|TEMPORARY] TRIGGER [IF NOT EXISTS] name [BEFORE|AFTER]
;;   (INSERT | DELETE | UPDATE [OF col, ...]) ON tbl [FOR EACH ROW]
;;   [WHEN expr] BEGIN stmt; ... END
;; TIMING is :before or :after; EVENT is :insert, :update or :delete;
;; OF-COLUMNS is the optional UPDATE OF column list (NIL otherwise);
;; BODY-TEXT holds the verbatim CREATE TRIGGER source text, which is what the
;; catalog persists and re-parses on load.
(defstruct stmt-create-trigger name table timing event of-columns when
  body-stmts body-text (temp nil) (if-not-exists nil))

;; DROP TRIGGER [IF EXISTS] name
(defstruct stmt-drop-trigger name if-exists)

;; ALTER TABLE tbl RENAME TO new-name
(defstruct stmt-alter-rename-table table new-name)

;; ALTER TABLE tbl RENAME COLUMN old-name TO new-name
(defstruct stmt-alter-rename-column table old-name new-name)

;; ALTER TABLE tbl DROP COLUMN col
(defstruct stmt-alter-drop-column table col)

;; ALTER TABLE parent ATTACH PARTITION child (FOR VALUES ... | DEFAULT)
;; BOUND holds a partition-bound plist (:kind :default|:in|:from-to|:modulus-remainder ...).
(defstruct stmt-attach-partition parent child (bound nil))

;; ALTER TABLE parent DETACH PARTITION child [CONCURRENTLY | FINALIZE]
(defstruct stmt-detach-partition parent child (concurrently nil) (finalize nil))

;; CREATE [OR REPLACE] [TEMP|TEMPORARY] FUNCTION name([args])
;;   RETURNS return-type LANGUAGE lang AS $$body$$ [VOLATILITY] [STRICT]
(defstruct stmt-create-function name args return-type language body
  (volatility nil)
  (strict-p nil)
  (or-replace-p nil)
  (temp-p nil))

;; DROP FUNCTION [IF EXISTS] name[(arg-types)] [CASCADE | RESTRICT]
(defstruct stmt-drop-function name
  (arg-types nil)
  (arg-types-p nil)
  (if-exists nil)
  (cascade nil))

;; CREATE VIRTUAL TABLE [IF NOT EXISTS] name USING module[(args)]
;; MODULE is the lower-case module name ("fts5").  COLUMNS lists the declared
;; column names and OPTIONS the `key=value' module arguments as (key . value).
(defstruct stmt-create-virtual-table name module columns options
  if-not-exists (temp nil))

;; PRAGMA name = value / PRAGMA name(value) / PRAGMA name
;; VALUE is the setting's text, or NIL when the pragma is a query.
(defstruct stmt-pragma name value)

;; One common table expression of a WITH clause:
;;   name [(col, ...)] AS (query)
;; RECURSIVE is T when the CTE belongs to a `WITH RECURSIVE' clause, which is
;; what permits the query to reference the CTE itself.
(defstruct cte-def name columns query recursive
  ;; Optional PostgreSQL CTE SEARCH / CYCLE clauses (NIL when absent)
  (search-clause nil)
  (cycle-clause nil))

;; WITH name1 AS (...), name2 AS (...) <query>
(defstruct stmt-with ctes query)

(defstruct stmt-drop-table name if-exists (extra-names nil) (cascade nil))

(defstruct stmt-create-index name table columns unique if-not-exists
  ;; partial index predicate: AST and verbatim source text (persisted)
  (predicate nil) (predicate-text nil)
  ;; expression indexes: KEY-EXPRS holds one expression AST per key (NIL for a
  ;; plain column index, where COLUMNS names the indexed columns), KEY-COLLS the
  ;; per-key collation name (or NIL), KEY-OPCLASSES the per-key operator class
  ;; name (or NIL), KEY-TEXTS the source text of each key so the catalog can
  ;; persist and re-parse it.
  (key-exprs nil)
  (key-colls nil)
  (key-opclasses nil)
  (key-texts nil))

(defstruct stmt-drop-index name if-exists)

;; CREATE [TEMP|TEMPORARY] TYPE [IF NOT EXISTS] [schema.]name AS (col type [, ...])
;; FIELDS is a list of (col-name . declared-type-str) cons pairs.
(defstruct stmt-create-type name fields temp if-not-exists (kind :composite))

;; DROP TYPE [IF EXISTS] [schema.]name [, ...] [CASCADE | RESTRICT]
;; NAMES is a list of type name strings (preserving schema prefix if given).
(defstruct stmt-drop-type names if-exists cascade)

;; CREATE [TEMP|TEMPORARY] DOMAIN [schema.]name [AS] base_type
;;   [DEFAULT expr] [NOT NULL | NULL | [CONSTRAINT cname] CHECK (expr)]*
;; CHECKS is a list of AST check expressions (or NIL).
(defstruct stmt-create-domain name base-type temp not-null default default-text checks)

;; DROP DOMAIN [IF EXISTS] [schema.]name [, ...] [CASCADE | RESTRICT]
;; NAMES is a list of domain name strings (preserving schema prefix if given).
(defstruct stmt-drop-domain names if-exists cascade)

;; CREATE [TEMP|TEMPORARY] SEQUENCE [IF NOT EXISTS] [schema.]name [options ...]
;; OPTIONS holds parsed sequence option entries (NIL when absent).
(defstruct stmt-create-sequence name temp if-not-exists options)

(defstruct stmt-begin (mode :deferred))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(stmt-begin-mode
            window-spec-frame-exclude
            window-spec-base-name
            window-spec-paren-p
            stmt-select-windows
            stmt-select-distinct-on
            like-expr-ilike-p
            row-expr make-row-expr row-expr-p row-expr-items
            fk-def-on-update
            fk-def-match-type
            col-def-pk-desc
            stmt-insert-extra-conflicts
            stmt-insert-default-values
            stmt-insert-ctes
            stmt-update-ctes
            stmt-delete-ctes
            stmt-delete-using
            stmt-create-view-columns
            stmt-create-view-or-replace
            stmt-truncate make-stmt-truncate stmt-truncate-p
            stmt-truncate-tables stmt-truncate-restart-identity
            stmt-truncate-cascade
            lit-expr-bool-p
            func-expr-order-by
            quantified-expr make-quantified-expr quantified-expr-p
            quantified-expr-op quantified-expr-quantifier
            quantified-expr-left quantified-expr-query
            stmt-analyze make-stmt-analyze stmt-analyze-p
            stmt-analyze-schema stmt-analyze-name
            subquery-ref-lateral
            tvf-ref make-tvf-ref tvf-ref-p
            tvf-ref-name tvf-ref-args tvf-ref-schema tvf-ref-alias
            tvf-ref-col-aliases tvf-ref-col-types
            tvf-ref-ordinality tvf-ref-lateral
            stmt-alter-add-constraint make-stmt-alter-add-constraint
            stmt-alter-add-constraint-p
            stmt-alter-add-constraint-table stmt-alter-add-constraint-cname
            stmt-alter-add-constraint-kind stmt-alter-add-constraint-columns
            stmt-alter-add-constraint-fk-def stmt-alter-add-constraint-check-expr
            stmt-alter-add-constraint-not-valid stmt-alter-add-constraint-deferrable
            stmt-alter-add-constraint-initially-deferred
            stmt-alter-add-constraint-nulls-not-distinct
            stmt-drop-table-extra-names stmt-drop-table-cascade
            stmt-create-type make-stmt-create-type stmt-create-type-p
            stmt-create-type-name stmt-create-type-fields
            stmt-create-type-temp stmt-create-type-if-not-exists
            stmt-create-type-kind
            stmt-drop-type make-stmt-drop-type stmt-drop-type-p
            stmt-drop-type-names stmt-drop-type-if-exists
            stmt-drop-type-cascade
            stmt-create-domain make-stmt-create-domain stmt-create-domain-p
            stmt-create-domain-name stmt-create-domain-base-type
            stmt-create-domain-temp stmt-create-domain-not-null
            stmt-create-domain-default stmt-create-domain-default-text
            stmt-create-domain-checks
            stmt-drop-domain make-stmt-drop-domain stmt-drop-domain-p
            stmt-drop-domain-names stmt-drop-domain-if-exists
            stmt-drop-domain-cascade
            stmt-create-table-partition-by stmt-create-table-partition-of
            stmt-create-table-partition-bound
            stmt-attach-partition make-stmt-attach-partition
            stmt-attach-partition-p stmt-attach-partition-parent
            stmt-attach-partition-child stmt-attach-partition-bound
            stmt-detach-partition make-stmt-detach-partition
            stmt-detach-partition-p stmt-detach-partition-parent
            stmt-detach-partition-child stmt-detach-partition-concurrently
            stmt-detach-partition-finalize
            stmt-create-function make-stmt-create-function
            stmt-create-function-p stmt-create-function-name
            stmt-create-function-args stmt-create-function-return-type
            stmt-create-function-language stmt-create-function-body
            stmt-create-function-volatility stmt-create-function-strict-p
            stmt-create-function-or-replace-p stmt-create-function-temp-p
            stmt-drop-function make-stmt-drop-function
            stmt-drop-function-p stmt-drop-function-name
            stmt-drop-function-arg-types stmt-drop-function-arg-types-p
            stmt-drop-function-if-exists stmt-drop-function-cascade
            cte-def-search-clause cte-def-cycle-clause
            stmt-insert-alias
            stmt-create-table-inherits
            table-ref-only-p
            stmt-create-schema make-stmt-create-schema stmt-create-schema-p
            stmt-create-schema-name stmt-create-schema-if-not-exists
            stmt-create-schema-authorization stmt-create-schema-elements
            stmt-drop-schema make-stmt-drop-schema stmt-drop-schema-p
            stmt-drop-schema-names stmt-drop-schema-if-exists
            stmt-drop-schema-cascade
            func-expr-within-group
            join-ref-using-alias
            stmt-set-constraints make-stmt-set-constraints
            stmt-set-constraints-p stmt-set-constraints-names
            stmt-set-constraints-all-p stmt-set-constraints-deferred-p
            stmt-create-sequence make-stmt-create-sequence
            stmt-create-sequence-p stmt-create-sequence-name
            stmt-create-sequence-temp stmt-create-sequence-if-not-exists
            stmt-create-sequence-options
            stmt-create-index-key-colls stmt-create-index-key-opclasses
            stmt-create-role make-stmt-create-role stmt-create-role-p
            stmt-create-role-name stmt-create-role-options
            stmt-drop-role make-stmt-drop-role stmt-drop-role-p
            stmt-drop-role-names stmt-drop-role-if-exists
            stmt-set-role make-stmt-set-role stmt-set-role-p
            stmt-set-role-name stmt-set-role-kind stmt-set-role-reset-p
            stmt-grant make-stmt-grant stmt-grant-p
            stmt-grant-privileges stmt-grant-obj-kind stmt-grant-objects
            stmt-grant-grantees stmt-grant-with-grant-option
            stmt-revoke make-stmt-revoke stmt-revoke-p
            stmt-revoke-privileges stmt-revoke-obj-kind stmt-revoke-objects
            stmt-revoke-grantees stmt-revoke-grant-option-for
            stmt-revoke-cascade-p
            stmt-create-aggregate make-stmt-create-aggregate
            stmt-create-aggregate-p stmt-create-aggregate-name
            stmt-create-aggregate-args stmt-create-aggregate-options
            stmt-create-aggregate-or-replace
            stmt-create-rule make-stmt-create-rule stmt-create-rule-p
            stmt-create-rule-name stmt-create-rule-table
            stmt-create-rule-event stmt-create-rule-where-expr
            stmt-create-rule-instead-p stmt-create-rule-actions
            stmt-create-rule-or-replace
            stmt-drop-rule make-stmt-drop-rule stmt-drop-rule-p
            stmt-drop-rule-name stmt-drop-rule-table
            stmt-drop-rule-if-exists stmt-drop-rule-cascade-p
            stmt-create-cast make-stmt-create-cast stmt-create-cast-p
            stmt-create-cast-src-type stmt-create-cast-dst-type
            stmt-create-cast-func stmt-create-cast-context
            stmt-create-cast-inout-p
            stmt-create-enum make-stmt-create-enum stmt-create-enum-p
            stmt-create-enum-name stmt-create-enum-labels
            stmt-create-operator make-stmt-create-operator stmt-create-operator-p
            stmt-create-operator-name stmt-create-operator-options
            stmt-declare-cursor make-stmt-declare-cursor stmt-declare-cursor-p
            stmt-declare-cursor-name stmt-declare-cursor-options
            stmt-declare-cursor-query
            stmt-merge make-stmt-merge stmt-merge-p
            stmt-merge-target stmt-merge-alias stmt-merge-source
            stmt-merge-on-expr stmt-merge-clauses
            stmt-alter-index make-stmt-alter-index stmt-alter-index-p
            stmt-alter-index-name stmt-alter-index-action
            stmt-alter-index-args stmt-alter-index-if-exists)
          '#:asql.sql))
(defstruct stmt-commit)
(defstruct stmt-rollback)
(defstruct stmt-rollback-to name)
(defstruct stmt-savepoint name)
(defstruct stmt-release name)

;; Session configuration (PostgreSQL compatibility):
;;   SET name = value / SET name TO value / SET name TO DEFAULT (VALUE = NIL)
;;   SHOW name
;;   RESET name / RESET ALL
(defstruct stmt-set name value)
(defstruct stmt-show name)
(defstruct stmt-reset name)

;; SET CONSTRAINTS { ALL | name [, ...] } { DEFERRED | IMMEDIATE }
;; NAMES is a list of constraint name strings (NIL when ALL-P is true).
(defstruct stmt-set-constraints names all-p deferred-p)

;; CREATE ROLE / CREATE USER name [option ...]
;; OPTIONS holds parsed role option entries (NIL when absent).
(defstruct stmt-create-role name options)

;; DROP ROLE / DROP USER [IF EXISTS] name [, ...]
;; NAMES is a list of role name strings.
(defstruct stmt-drop-role names if-exists)

;; SET [SESSION | LOCAL] ROLE role_name | NONE
;; SET [SESSION | LOCAL] SESSION AUTHORIZATION role_name | DEFAULT
;; RESET ROLE | RESET SESSION AUTHORIZATION
;; KIND is :role or :session-authorization; RESET-P is T for RESET forms.
(defstruct stmt-set-role name kind reset-p)

;; GRANT privileges ON [obj-kind] objects TO grantees [WITH GRANT OPTION]
;; REVOKE [GRANT OPTION FOR] privileges ON [obj-kind] objects FROM grantees [CASCADE | RESTRICT]
;; PRIVILEGES / OBJECTS / GRANTEES are lists (NIL when absent); OBJ-KIND is a
;; keyword such as :table, :schema, :sequence, :function, :role, etc.
(defstruct stmt-grant privileges obj-kind objects grantees with-grant-option)
(defstruct stmt-revoke privileges obj-kind objects grantees grant-option-for cascade-p)

;; CREATE [OR REPLACE] AGGREGATE name (args) (option = value, ...)
;; OPTIONS is an alist of aggregate parameter entries (e.g. :sfunc, :stype,
;; :finalfunc, :initcond), matching stmt-create-role.
(defstruct stmt-create-aggregate name args options or-replace)

;; CREATE [OR REPLACE] RULE name AS ON event TO table [WHERE expr]
;;   DO [ALSO | INSTEAD] { NOTHING | command | (command; ...) }
;; EVENT is a keyword (:select, :insert, :update, :delete); ACTIONS is a list
;; of parsed statement ASTs (NIL for DO NOTHING).
(defstruct stmt-create-rule name table event where-expr instead-p actions or-replace)

;; DROP RULE [IF EXISTS] name ON table [CASCADE | RESTRICT]
(defstruct stmt-drop-rule name table if-exists cascade-p)

;; CREATE CAST (src-type AS dst-type) { WITH FUNCTION func | WITHOUT FUNCTION | WITH INOUT }
;;   [AS ASSIGNMENT | AS IMPLICIT]
;; CONTEXT is :explicit, :assignment, or :implicit.
(defstruct stmt-create-cast src-type dst-type func context inout-p)

;; CREATE TYPE [schema.]name AS ENUM ('label' [, ...])
;; LABELS is a list of enum label strings (NIL when absent).
(defstruct stmt-create-enum name labels)

;; CREATE OPERATOR [schema.]name (option = value [, ...])
;; OPTIONS is an alist of operator parameter entries (NIL when absent).
(defstruct stmt-create-operator name options)

;; DECLARE name [BINARY | INSENSITIVE | [NO] SCROLL] CURSOR
;;   [WITH HOLD | WITHOUT HOLD] FOR query
;; OPTIONS is a list/plist of cursor options; QUERY is the cursor query AST.
(defstruct stmt-declare-cursor name options query)

;; MERGE INTO [ONLY] target [[AS] alias] USING source ON on-expr
;;   WHEN [NOT] MATCHED ...
;; CLAUSES is a list of WHEN clause descriptors (NIL when absent).
(defstruct stmt-merge target alias source on-expr clauses)

;; ALTER INDEX [IF EXISTS] name action [args ...]
(defstruct stmt-alter-index name action args if-exists)

;; SQLite compatibility: EXPLAIN [QUERY PLAN] <statement>.
;; PostgreSQL compatibility: EXPLAIN (opt [val], ...) <statement>, where
;; OPTIONS is a list of (NAME . VALUE) pairs (NIL when absent).
;; The inner statement is a real parsed AST (never a re-split string) and is
;; never executed unless ANALYZE is requested.
(defstruct stmt-explain inner query-plan options)

;; VACUUM [schema] [INTO expr]
(defstruct stmt-vacuum schema into)

;; REINDEX [[schema.]name]: NAME is NIL for a whole-database reindex.
(defstruct stmt-reindex schema name)

;; ANALYZE [[schema.]name]: NAME is NIL for a whole-database analyze.
(defstruct stmt-analyze schema name)

;; ATTACH [DATABASE] expr AS name / DETACH [DATABASE] name
(defstruct stmt-attach target name)
(defstruct stmt-detach name)

;; TRUNCATE [TABLE] tbl [, ...] [RESTART IDENTITY | CONTINUE IDENTITY] [CASCADE | RESTRICT]
(defstruct stmt-truncate tables (restart-identity nil) (cascade nil))

;;;; ---------------------------------------------------------------------------
;;;; Helpers
;;;; ---------------------------------------------------------------------------

(defun expr-node-p (x)
  "True when X is any expression AST node."
  (or (lit-expr-p x) (col-expr-p x) (star-expr-p x) (unary-expr-p x)
      (binary-expr-p x) (func-expr-p x) (case-expr-p x) (cast-expr-p x)
      (between-expr-p x) (in-expr-p x) (like-expr-p x) (is-null-expr-p x)
      (is-distinct-expr-p x) (exists-expr-p x) (quantified-expr-p x)
      (subquery-expr-p x)
      (param-expr-p x) (collate-expr-p x) (raise-expr-p x)
      (match-expr-p x) (row-expr-p x)))

(defun stmt-node-p (x)
  "True when X is any statement AST node."
  (or (stmt-select-p x) (stmt-setop-p x) (stmt-with-p x) (stmt-alter-add-p x)
      (stmt-alter-add-constraint-p x)
      (stmt-alter-drop-column-p x) (stmt-pragma-p x) (stmt-values-p x)
      (stmt-insert-p x) (stmt-update-p x) (stmt-delete-p x)
      (stmt-create-table-p x) (stmt-create-table-as-p x)
      (stmt-create-schema-p x) (stmt-drop-schema-p x)
      (stmt-alter-rename-table-p x) (stmt-alter-rename-column-p x)
      (stmt-drop-table-p x) (stmt-create-index-p x)
      (stmt-create-type-p x) (stmt-drop-type-p x)
      (stmt-create-domain-p x) (stmt-drop-domain-p x)
      (stmt-create-sequence-p x)
      (stmt-attach-partition-p x) (stmt-detach-partition-p x)
      (stmt-create-function-p x) (stmt-drop-function-p x)
      (stmt-drop-index-p x) (stmt-create-view-p x) (stmt-drop-view-p x)
      (stmt-create-trigger-p x) (stmt-drop-trigger-p x)
      (stmt-create-virtual-table-p x)
      (stmt-begin-p x) (stmt-commit-p x)
      (stmt-rollback-p x) (stmt-rollback-to-p x) (stmt-savepoint-p x)
      (stmt-release-p x) (stmt-set-p x) (stmt-set-constraints-p x)
      (stmt-create-role-p x) (stmt-drop-role-p x) (stmt-set-role-p x)
      (stmt-grant-p x) (stmt-revoke-p x)
      (stmt-create-aggregate-p x)
      (stmt-create-rule-p x) (stmt-drop-rule-p x)
      (stmt-create-cast-p x)
      (stmt-create-enum-p x)
      (stmt-create-operator-p x)
      (stmt-declare-cursor-p x)
      (stmt-merge-p x)
      (stmt-alter-index-p x)
      (stmt-show-p x) (stmt-reset-p x)
      (stmt-explain-p x) (stmt-vacuum-p x) (stmt-reindex-p x)
      (stmt-analyze-p x) (stmt-attach-p x) (stmt-detach-p x)
      (stmt-truncate-p x)))

(defun window-spec-subexprs (w)
  "The expressions reachable from the window specification W: every PARTITION
BY term and every window ORDER BY term (frame offsets are kept as bounds)."
  (append (window-spec-partition w)
          (mapcar #'order-item-expr (window-spec-order-by w))))

(defun expr-subexprs (e)
  "Direct sub-expressions of expression node E (never follows subquery bodies)."
  (cond
    ((unary-expr-p e) (list (unary-expr-arg e)))
    ((binary-expr-p e) (list (binary-expr-left e) (binary-expr-right e)))
    ((func-expr-p e)
     (let ((f (func-expr-filter e))
           (w (func-expr-over e))
           (ob (func-expr-order-by e)))
       (append (func-expr-args e)
               (if f (list f) nil)
               (if w (window-spec-subexprs w) nil)
               (if ob (mapcar #'order-item-expr ob) nil))))
    ((quantified-expr-p e) (list (quantified-expr-left e)))
    ((case-expr-p e)
     (let ((out (if (case-expr-operand e) (list (case-expr-operand e)) nil)))
       (dolist (p (case-expr-whens e))
         (setq out (nconc out (list (car p) (cdr p)))))
       (if (case-expr-else e) (nconc out (list (case-expr-else e))) out)))
    ((cast-expr-p e) (list (cast-expr-arg e)))
    ((between-expr-p e) (list (between-expr-arg e) (between-expr-low e)
                             (between-expr-high e)))
    ((in-expr-p e) (cons (in-expr-arg e) (in-expr-items e)))
    ((like-expr-p e) (remove nil (list (like-expr-arg e) (like-expr-pattern e)
                                       (like-expr-escape e))))
    ((is-null-expr-p e) (list (is-null-expr-arg e)))
    ((is-distinct-expr-p e) (list (is-distinct-expr-left e)
                                  (is-distinct-expr-right e)))
    ((collate-expr-p e) (list (collate-expr-arg e)))
    ((match-expr-p e) (list (match-expr-left e) (match-expr-right e)))
    ((row-expr-p e) (row-expr-items e))
    ((raise-expr-p e) (if (raise-expr-message-expr e)
                          (list (raise-expr-message-expr e))
                          nil))
    (t nil)))

(defun walk-expr (fn e)
  "Call FN on E and every sub-expression reachable without entering subqueries."
  (funcall fn e)
  (dolist (c (expr-subexprs e)) (walk-expr fn c))
  e)

(defun make-and-expr (a b)
  (if (null a) b
      (if (null b) a
          (make-binary-expr :op :and :left a :right b))))

(defun conjuncts (e)
  "Split an expression into its top-level AND conjuncts."
  (if (and (binary-expr-p e) (eq (binary-expr-op e) :and))
      (append (conjuncts (binary-expr-left e)) (conjuncts (binary-expr-right e)))
      (list e)))

(defun make-and-list (exprs)
  (let ((acc nil))
    (dolist (e exprs acc) (setq acc (make-and-expr acc e)))))
