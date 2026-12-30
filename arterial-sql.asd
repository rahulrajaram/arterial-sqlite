(defsystem "arterial-sql"
  :description "Standalone relational SQL database engine speaking PostgreSQL v3 wire protocol"
  :version "0.1.0"
  :serial t
  :components
  ((:file "src/package")
   (:file "src/util")
   (:file "src/sql/lexer")
   (:file "src/sql/ast")
   (:file "src/sql/parser")
   (:file "src/plan/logical")
   (:file "src/plan/optimizer")
   (:file "src/storage/os")
   (:file "src/storage/pager")
   (:file "src/storage/tuple")
   (:file "src/storage/heap")
   (:file "src/storage/btree")
   (:file "src/wal/wal")
   (:file "src/wal/tx")
   (:file "src/exec/value")
   (:file "src/exec/operators")
   (:file "src/exec/engine")
   (:file "src/server/pgwire")
   (:file "src/server/uring-server")
   (:file "src/main")))
