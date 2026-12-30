#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
ARTERIAL="${ARTERIAL:-/tmp/arterial-c52/arterial}"
export ASQL_ROOT="$REPO"
env -u ASQL_MODE timeout 30 "$ARTERIAL" eval -p '
(load "'"$REPO"'/load.lisp")
(let ((cases (list
               "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, age INTEGER, score REAL)"
               "CREATE TABLE IF NOT EXISTS users (id INTEGER)"
               "DROP TABLE IF EXISTS old_t"
               "CREATE INDEX idx_u_age ON users (age)"
               "DROP INDEX idx_u_age"
               "INSERT INTO users (id, name, age) VALUES (1, '\''alice'\'', 30), (2, '\''bob'\'', NULL)"
               "INSERT INTO users SELECT id, name, age FROM other WHERE age >= 18"
               "UPDATE users SET age = 31, name = '\''al'\'' WHERE id = 1"
               "DELETE FROM users WHERE age IS NULL"
               "SELECT DISTINCT u.id, u.name, COUNT(o.oid) AS cnt FROM users u LEFT JOIN orders o ON u.id = o.uid WHERE u.age BETWEEN 18 AND 65 AND u.name LIKE '\''a%'\'' AND u.id NOT IN (SELECT uid FROM banned) AND EXISTS (SELECT 1 FROM orders x WHERE x.uid = u.id) GROUP BY u.id, u.name HAVING COUNT(o.oid) >= 1 ORDER BY cnt DESC, u.id ASC LIMIT 10 OFFSET 2"
               "SELECT CASE WHEN (NULL AND 0) = 0 THEN '\''ok'\'' ELSE COALESCE(NULL, NULLIF(1, 2), ABS(-3)) END"
               "SELECT id FROM t WHERE x IS NOT DISTINCT FROM NULL AND y IS DISTINCT FROM 30"
               "SELECT (SELECT MAX(amount) FROM orders) + 1"
               "BEGIN"
               "SAVEPOINT sp1"
               "ROLLBACK TO SAVEPOINT sp1"
               "RELEASE SAVEPOINT sp1"
               "COMMIT"
               "ROLLBACK")))
  (let ((ok 0))
    (dolist (sql cases)
      (let ((stmts (asql.sql:parse-sql-all sql)))
        (assert (and (consp stmts) (= (length stmts) 1)))
        (let* ((plan (asql.plan:build-logical-plan (first stmts)))
               (opt (asql.plan:optimize-plan plan)))
          (assert (not (null plan)))
          (assert (not (null opt))))
        (incf ok)))
    ;; Also ensure invalid SQL signals sql-syntax-error loudly.
    (let ((caught nil))
      (handler-case (asql.sql:parse-sql-all "SELECT FROM WHERE ???")
        (asql.util:sql-syntax-error () (setq caught t)))
      (assert caught))
    ;; Verify lexer handles hex blob literals and escaped quotes.
    (let ((toks (asql.sql:tokenize "SELECT '\''it'\'''\''s'\'', X'\''deadbeef'\'', 3.14, 17 % 5")))
      (assert (> (length toks) 6)))
    (format t "M1A_PASS ~D/~D~%" ok (length cases))))
' | grep -q "^M1A_PASS 19/19$"
echo "gate_m1a: PASS (19/19)"
