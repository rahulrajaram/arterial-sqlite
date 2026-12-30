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
   #:string-starts-with-p))

(defpackage #:asql.sql
  (:use #:cl #:asql.util)
  (:export #:tokenize #:parse-sql #:parse-sql-all #:parse-expr-string))

(defpackage #:asql.plan
  (:use #:cl #:asql.util #:asql.sql)
  (:export #:build-logical-plan #:optimize-plan))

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
   #:+sql-null+ #:sql-null-p
   #:open-db #:close-db #:execute-sql #:execute-sql-multi #:execute-sql-params
   #:result-columns #:result-rows #:result-tag #:result-command-p
   #:format-sql-value #:sql-value-compare))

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
