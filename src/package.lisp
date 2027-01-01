(in-package #:cl-user)

(defpackage #:asql.util
  (:use #:cl)
  (:export
   #:asql-error
   #:asql-error-code
   #:asql-error-message
   #:sql-syntax-error
   #:sql-runtime-error
   #:sql-unsupported-error
   #:tx-abort-error
   #:wal-corrupt-error
   #:io-error
   #:crc32
   #:crc32-update
   #:double-to-u64-bits
   #:u64-bits-to-double
   #:make-octet-vec
   #:u16be-ref #:u16be-set
   #:u32be-ref #:u32be-set
   #:u16le-ref #:u16le-set
   #:u32le-ref #:u32le-set
   #:u64le-ref #:u64le-set
   #:i64le-ref #:i64le-set
   #:string-to-utf8
   #:utf8-to-string
   #:bytes-to-hex
   #:hex-to-bytes
   #:get-env
   #:exit-process
   #:split-string-char
   #:string-trim-ws
   #:string-ci-equal
   #:string-starts-with-p
   #:*sql-dialect*
   #:postgres-dialect-p
   #:parse-dialect-name))

(defpackage #:asql.sql
  (:use #:cl #:asql.util)
  (:export
   ;; entry points
   #:tokenize #:parse-sql #:parse-sql-all #:parse-expr-string
   ;; tokens
   #:token #:make-token #:token-p #:token-kind #:token-val #:token-pos
   #:kw-p #:punct-p #:eof-p #:keyword-p #:ident-token-p #:name-token-p
   ;; expression nodes
   #:lit-expr #:make-lit-expr #:lit-expr-p #:lit-expr-value
   #:col-expr #:make-col-expr #:col-expr-p #:col-expr-table #:col-expr-name
   #:star-expr #:make-star-expr #:star-expr-p #:star-expr-table
   #:unary-expr #:make-unary-expr #:unary-expr-p #:unary-expr-op #:unary-expr-arg
   #:binary-expr #:make-binary-expr #:binary-expr-p
   #:binary-expr-op #:binary-expr-left #:binary-expr-right
   #:func-expr #:make-func-expr #:func-expr-p
   #:func-expr-name #:func-expr-args #:func-expr-distinct #:func-expr-star
   #:func-expr-filter #:func-expr-over
   ;; window specifications (OVER (...))
   #:window-spec #:make-window-spec #:window-spec-p
   #:window-spec-partition #:window-spec-order-by
   #:window-spec-frame-kind #:window-spec-start #:window-spec-end
   #:window-spec-subexprs
   #:window-bound #:make-window-bound #:window-bound-p
   #:window-bound-kind #:window-bound-expr
   #:case-expr #:make-case-expr #:case-expr-p
   #:case-expr-operand #:case-expr-whens #:case-expr-else
   #:cast-expr #:make-cast-expr #:cast-expr-p #:cast-expr-arg #:cast-expr-type
   #:between-expr #:make-between-expr #:between-expr-p
   #:between-expr-arg #:between-expr-low #:between-expr-high #:between-expr-not-p
   #:in-expr #:make-in-expr #:in-expr-p
   #:in-expr-arg #:in-expr-items #:in-expr-query #:in-expr-not-p
   #:like-expr #:make-like-expr #:like-expr-p
   #:like-expr-arg #:like-expr-pattern #:like-expr-escape #:like-expr-not-p
   #:like-expr-glob-p
   #:match-expr #:make-match-expr #:match-expr-p
   #:match-expr-left #:match-expr-right
   #:is-null-expr #:make-is-null-expr #:is-null-expr-p
   #:is-null-expr-arg #:is-null-expr-not-p
   #:is-distinct-expr #:make-is-distinct-expr #:is-distinct-expr-p
   #:is-distinct-expr-left #:is-distinct-expr-right #:is-distinct-expr-not-p
   #:exists-expr #:make-exists-expr #:exists-expr-p
   #:exists-expr-query #:exists-expr-not-p
   #:subquery-expr #:make-subquery-expr #:subquery-expr-p #:subquery-expr-query
   #:param-expr #:make-param-expr #:param-expr-p #:param-expr-index
   #:collate-expr #:make-collate-expr #:collate-expr-p
   #:collate-expr-arg #:collate-expr-collation
   #:expr-node-p #:expr-subexprs #:walk-expr
   #:make-and-expr #:make-and-list #:conjuncts
   ;; clauses / refs
   #:select-item #:make-select-item #:select-item-p
   #:select-item-expr #:select-item-alias
   #:order-item #:make-order-item #:order-item-p
   #:order-item-expr #:order-item-dir #:order-item-nulls
   #:table-ref #:make-table-ref #:table-ref-p
   #:table-ref-name #:table-ref-alias
   #:subquery-ref #:make-subquery-ref #:subquery-ref-p
   #:subquery-ref-query #:subquery-ref-alias
   #:join-ref #:make-join-ref #:join-ref-p
   #:join-ref-type #:join-ref-left #:join-ref-right #:join-ref-on #:join-ref-using
   #:join-ref-natural
   #:col-def #:make-col-def #:col-def-p
   #:col-def-name #:col-def-type #:col-def-not-null
   #:col-def-primary-key #:col-def-unique #:col-def-default
   #:col-def-checks #:col-def-references
   #:fk-def #:make-fk-def #:fk-def-p #:fk-def-parent #:fk-def-cols
   #:fk-def-on-delete #:fk-def-deferrable #:fk-def-initially-deferred
   ;; statements
   #:stmt-node-p
   #:stmt-select #:make-stmt-select #:stmt-select-p
   #:stmt-select-distinct #:stmt-select-columns #:stmt-select-from
   #:stmt-select-where #:stmt-select-group-by #:stmt-select-having
   #:stmt-select-order-by #:stmt-select-limit #:stmt-select-offset
   #:stmt-setop #:make-stmt-setop #:stmt-setop-p
   #:stmt-setop-op #:stmt-setop-left #:stmt-setop-right
   #:stmt-setop-order-by #:stmt-setop-limit #:stmt-setop-offset
   #:stmt-alter-add #:make-stmt-alter-add #:stmt-alter-add-p
   #:stmt-alter-add-table #:stmt-alter-add-col
   #:stmt-insert #:make-stmt-insert #:stmt-insert-p
   #:stmt-insert-table #:stmt-insert-columns #:stmt-insert-rows #:stmt-insert-query
   #:stmt-insert-or-clause #:stmt-insert-upsert-target
   #:stmt-insert-upsert-action #:stmt-insert-upsert-sets
   #:stmt-insert-upsert-where #:stmt-insert-returning
   #:stmt-update #:make-stmt-update #:stmt-update-p
   #:stmt-update-table #:stmt-update-alias #:stmt-update-sets #:stmt-update-where
   #:stmt-update-from #:stmt-update-returning
   #:stmt-delete #:make-stmt-delete #:stmt-delete-p
   #:stmt-delete-table #:stmt-delete-alias #:stmt-delete-where
   #:stmt-delete-returning
   #:stmt-values #:make-stmt-values #:stmt-values-p #:stmt-values-rows
   #:stmt-create-table #:make-stmt-create-table #:stmt-create-table-p
   #:stmt-create-table-name #:stmt-create-table-columns #:stmt-create-table-if-not-exists
   #:stmt-create-table-checks #:stmt-create-table-foreign-keys
   #:stmt-create-table-as #:make-stmt-create-table-as #:stmt-create-table-as-p
   #:stmt-create-table-as-name #:stmt-create-table-as-if-not-exists
   #:stmt-create-table-as-query
   #:stmt-alter-rename-table #:make-stmt-alter-rename-table
   #:stmt-alter-rename-table-p #:stmt-alter-rename-table-table
   #:stmt-alter-rename-table-new-name
   #:stmt-alter-rename-column #:make-stmt-alter-rename-column
   #:stmt-alter-rename-column-p #:stmt-alter-rename-column-table
   #:stmt-alter-rename-column-old-name #:stmt-alter-rename-column-new-name
   #:stmt-drop-table #:make-stmt-drop-table #:stmt-drop-table-p
   #:stmt-drop-table-name #:stmt-drop-table-if-exists
   #:stmt-create-index #:make-stmt-create-index #:stmt-create-index-p
   #:stmt-create-index-name #:stmt-create-index-table #:stmt-create-index-columns
   #:stmt-create-index-unique #:stmt-create-index-if-not-exists
   #:stmt-create-index-predicate #:stmt-create-index-predicate-text
   #:stmt-create-index-key-exprs #:stmt-create-index-key-colls
   #:stmt-create-index-key-texts
   #:stmt-drop-index #:make-stmt-drop-index #:stmt-drop-index-p
   #:stmt-drop-index-name #:stmt-drop-index-if-exists
   #:stmt-create-view #:make-stmt-create-view #:stmt-create-view-p
   #:stmt-create-view-name #:stmt-create-view-query-text
   #:stmt-create-view-temp #:stmt-create-view-if-not-exists
   #:stmt-drop-view #:make-stmt-drop-view #:stmt-drop-view-p
   #:stmt-drop-view-name #:stmt-drop-view-if-exists
   #:stmt-create-trigger #:make-stmt-create-trigger #:stmt-create-trigger-p
   #:stmt-create-trigger-name #:stmt-create-trigger-table
   #:stmt-create-trigger-timing #:stmt-create-trigger-event
   #:stmt-create-trigger-of-columns #:stmt-create-trigger-when
   #:stmt-create-trigger-body-stmts #:stmt-create-trigger-body-text
   #:stmt-create-trigger-temp #:stmt-create-trigger-if-not-exists
   #:stmt-drop-trigger #:make-stmt-drop-trigger #:stmt-drop-trigger-p
   #:stmt-drop-trigger-name #:stmt-drop-trigger-if-exists
   #:raise-expr #:make-raise-expr #:raise-expr-p
   #:raise-expr-kind #:raise-expr-message-expr
   #:stmt-create-table-temp #:stmt-create-table-uniques
   #:stmt-create-table-as-temp
   #:col-def-autoincrement
   #:stmt-begin #:make-stmt-begin #:stmt-begin-p
   #:stmt-commit #:make-stmt-commit #:stmt-commit-p
   #:stmt-rollback #:make-stmt-rollback #:stmt-rollback-p
   #:stmt-rollback-to #:make-stmt-rollback-to #:stmt-rollback-to-p #:stmt-rollback-to-name
   #:stmt-savepoint #:make-stmt-savepoint #:stmt-savepoint-p #:stmt-savepoint-name
   #:stmt-release #:make-stmt-release #:stmt-release-p #:stmt-release-name
   #:stmt-alter-drop-column #:make-stmt-alter-drop-column
   #:stmt-alter-drop-column-p #:stmt-alter-drop-column-table
   #:stmt-alter-drop-column-col
   #:stmt-create-virtual-table #:make-stmt-create-virtual-table
   #:stmt-create-virtual-table-p #:stmt-create-virtual-table-name
   #:stmt-create-virtual-table-module #:stmt-create-virtual-table-columns
   #:stmt-create-virtual-table-options #:stmt-create-virtual-table-if-not-exists
   #:stmt-create-virtual-table-temp
   #:stmt-pragma #:make-stmt-pragma #:stmt-pragma-p
   #:stmt-pragma-name #:stmt-pragma-value
   #:cte-def #:make-cte-def #:cte-def-p
   #:cte-def-name #:cte-def-columns #:cte-def-query #:cte-def-recursive
   #:stmt-with #:make-stmt-with #:stmt-with-p
   #:stmt-with-ctes #:stmt-with-query))

(defpackage #:asql.plan
  (:use #:cl #:asql.util #:asql.sql)
  (:export
   #:build-logical-plan #:optimize-plan
   #:plan-node #:make-plan-node #:plan-node-p
   #:plan-node-kind #:plan-node-name #:plan-node-alias
   #:plan-node-inputs #:plan-node-info
   #:plan-kind #:plan-children #:plan-info #:set-plan-info #:pnode
   #:aggregate-name-p #:collect-aggregates #:expr-has-aggregate-p
   #:plan-table-set #:pushable-tables #:sargable-columns #:fold-expr))

(defpackage #:asql.storage
  (:use #:cl #:asql.util)
  (:export
   #:+page-size+
   #:open-pager #:close-pager #:pager-page-count #:pager-allocate-page
   #:pager-read-page #:pager-write-page #:pager-flush-all #:pager-sync
   #:encode-tuple #:decode-tuple
   #:heap-create #:heap-insert #:heap-get #:heap-update #:heap-delete #:heap-scan
   #:btree-create #:btree-insert #:btree-delete #:btree-lookup #:btree-range-scan))

(defpackage #:asql.wal
  (:use #:cl #:asql.util #:asql.storage)
  (:export
   #:open-wal #:close-wal #:wal-append #:wal-sync #:wal-checkpoint #:wal-recover
   #:begin-tx #:commit-tx #:rollback-tx #:savepoint-tx #:release-savepoint-tx #:rollback-to-savepoint-tx))

(defpackage #:asql.exec
  (:use #:cl #:asql.util #:asql.sql #:asql.plan #:asql.storage #:asql.wal)
  (:export
   #:+sql-null+ #:sql-null-p #:sql-blob-p #:sql-text-p #:sql-number-p
   #:sql-truthy-p #:sql-null-equal-p #:sql-value-key #:sql-to-text
   #:open-db #:close-db #:execute-sql #:execute-sql-multi #:execute-sql-params
   #:result-columns #:result-rows #:result-tag #:result-command-p
   #:format-sql-value #:format-sql-float #:sql-value-compare))

(defpackage #:asql.pgwire
  (:use #:cl #:asql.util #:asql.exec)
  (:export #:make-pg-session #:pg-handle-bytes #:pg-take-output #:pg-closed-p))

(defpackage #:asql.server
  (:use #:cl #:asql.util #:asql.exec #:asql.pgwire)
  (:export #:run-pgwire-server))

(defpackage #:asql
  (:use #:cl #:asql.util #:asql.exec #:asql.server)
  (:export #:open-db #:close-db #:execute-sql #:execute-sql-multi #:execute-sql-params
           #:run-pgwire-server #:main))
