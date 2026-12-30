(in-package #:cl-user)

(defparameter *asql-root*
  (let ((env (or #+arterial (arterial:getenv "ASQL_ROOT")
                 #+sbcl (sb-ext:posix-getenv "ASQL_ROOT"))))
    (if (and env (> (length env) 0))
        (if (char= (char env (1- (length env))) #\/)
            env
            (concatenate 'string env "/"))
        (or (and *load-truename* (namestring (make-pathname :directory (pathname-directory *load-truename*))))
            "./"))))

(defparameter *asql-files*
  '("src/package.lisp"
    "src/util.lisp"
    "src/sql/lexer.lisp"
    "src/sql/ast.lisp"
    "src/sql/parser.lisp"
    "src/plan/logical.lisp"
    "src/plan/optimizer.lisp"
    "src/storage/os.lisp"
    "src/storage/pager.lisp"
    "src/storage/tuple.lisp"
    "src/storage/heap.lisp"
    "src/storage/btree.lisp"
    "src/wal/wal.lisp"
    "src/wal/tx.lisp"
    "src/exec/value.lisp"
    "src/exec/operators.lisp"
    "src/exec/engine.lisp"
    "src/server/pgwire.lisp"
    #+arterial "src/server/uring-server.lisp"
    #+arterial "src/server/uring-loop.lisp"
    "src/main.lisp"))

(dolist (rel *asql-files*)
  (load (concatenate 'string *asql-root* rel)))
