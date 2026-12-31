#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
ARTERIAL="${ARTERIAL:-/tmp/arterial-c55/arterial}"
export ASQL_ROOT="$REPO"
timeout 60 python3 - "$REPO" "$ARTERIAL" << 'EOF'
import os, subprocess, sys, time
repo, arterial = sys.argv[1], sys.argv[2]
sys.path.insert(0, os.path.join(repo, "tests"))
from sqllogictest import SltClient

# 1. Micro-benchmarks in-process: string-to-utf8 (2000x), join (500x500), exec-only point200, :FD check
code = f'''
(load "{repo}/load.lisp")
(let ((f (asql.storage::os-open "/tmp/asql-m7-probe.db")))
  (let ((b (asql.storage::os-file-backend f)))
    (asql.storage::os-close f)
    (assert (eq b :fd))))
(flet ((ms (fn)
         (let ((t0 (get-internal-real-time)))
           (funcall fn)
           (float (* 1000.0 (/ (- (get-internal-real-time) t0) internal-time-units-per-second))))))
  (let ((utf8-ms (ms (lambda () (dotimes (i 2000) (asql.util:string-to-utf8 "123456")))))
        (db (asql.exec:open-db ":memory:")))
    (asql.exec:execute-sql db "CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)")
    (asql.exec:execute-sql db "CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER, w INTEGER)")
    (asql.exec:execute-sql db "CREATE INDEX idx_a_k ON a (k)")
    (dotimes (i 500)
      (let ((id (1+ i)))
        (asql.exec:execute-sql db (format nil "INSERT INTO a VALUES (~D, ~D, ~D)" id (mod id 100) (* id 3)))
        (asql.exec:execute-sql db (format nil "INSERT INTO b VALUES (~D, ~D, ~D)" id (mod (* id 7) 100) (* id 5)))))
    (let* ((sql "SELECT id, v FROM a WHERE k = 42")
           (stmt (car (asql.exec::parse-sql-text sql)))
           (pt-ms (ms (lambda () (dotimes (i 200) (asql.exec::exec-statement db stmt nil)))))
           (join-res nil)
           (join-ms (ms (lambda () (setq join-res (asql.exec:execute-sql db "SELECT COUNT(*), SUM(a.v + b.w) FROM a INNER JOIN b ON a.k = b.k"))))))
      (assert (= (first (first (asql.exec:result-rows join-res))) 2500))
      (asql.exec:close-db db)
      (format t "M7_INPROC utf8=~,2F pt200=~,2F join1=~,2F~%" utf8-ms pt-ms join-ms))))
'''
env = os.environ.copy()
env.pop("ASQL_MODE", None)
utf8_samples, pt_samples, join_samples = [], [], []
for _ in range(3):
    r = subprocess.run([arterial, "eval", "-p", code], env=env, capture_output=True, text=True, timeout=45)
    if os.path.exists("/tmp/asql-m7-probe.db"):
        os.remove("/tmp/asql-m7-probe.db")
    assert r.returncode == 0, f"inproc failed rc={r.returncode}\nstdout={r.stdout}\nstderr={r.stderr}"
    line = next((l for l in r.stdout.splitlines() if l.startswith("M7_INPROC ")), None)
    assert line, f"missing M7_INPROC line:\n{r.stdout}"
    parts = dict(kv.split("=") for kv in line.split()[1:])
    utf8_samples.append(float(parts["utf8"]))
    pt_samples.append(float(parts["pt200"]))
    join_samples.append(float(parts["join1"]))
utf8_ms = sorted(utf8_samples)[1]
pt_inproc_ms = sorted(pt_samples)[1]
join_ms = sorted(join_samples)[1]

# 2. In-memory SLT pipe benchmark (tests buffered SLT reader/writer + index lookup)
c = SltClient(cl="arterial", repo=repo, db_path=":memory:", buf_pages=256)
try:
    assert c.execute("CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)")[0]
    assert c.execute("CREATE INDEX idx_a_k ON a (k)")[0]
    assert c.execute("BEGIN")[0]
    for i in range(1, 501):
        assert c.execute(f"INSERT INTO a (id, k, v) VALUES ({i}, {i % 100}, {i * 3})")[0]
    assert c.execute("COMMIT")[0]
    t0 = time.monotonic()
    for i in range(1, 201):
        ok, rows = c.query(f"SELECT id, v FROM a WHERE k = {i % 100}")
        assert ok and len(rows) == 5
    pt_slt_ms = (time.monotonic() - t0) * 1000.0
finally:
    c.close()

print(f"M7_PERF arterial: utf8={utf8_ms:.2f}ms (<=0.90) pt_inproc={pt_inproc_ms:.2f}ms (<=35.0) join={join_ms:.2f}ms (<=60.0) pt_slt={pt_slt_ms:.2f}ms (<=80.0)")
fails = []
if utf8_ms > 0.90:
    fails.append(f"utf8={utf8_ms:.2f}ms > 0.90ms (baseline 2.92ms)")
if pt_inproc_ms > 35.0:
    fails.append(f"pt_inproc={pt_inproc_ms:.2f}ms > 35.0ms (baseline 85.90ms)")
if join_ms > 60.0:
    fails.append(f"join={join_ms:.2f}ms > 60.0ms (baseline 413.39ms)")
if pt_slt_ms > 80.0:
    fails.append(f"pt_slt={pt_slt_ms:.2f}ms > 80.0ms (baseline 206.45ms)")
assert not fails, "M7_PERF_BELOW_TARGET: " + "; ".join(fails)
print("gate_m7_perf: PASS")
EOF
