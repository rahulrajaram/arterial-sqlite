#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
ulimit -n 65536 || true
timeout 90 python3 - "$REPO" << 'EOF'
import os, shutil, signal, struct, sys, tempfile
repo = sys.argv[1]
sys.path.insert(0, os.path.join(repo, "tests"))
from test_pgwire_m4 import PgConn, _parse_rows, start_server

tmp = tempfile.mkdtemp(prefix="asql_p1pg_", dir=os.environ.get("TMPDIR", "/tmp"))
proc = None
try:
    proc, port = start_server(repo, os.path.join(tmp, "p1pg.db"), workers=2)
    c = PgConn("127.0.0.1", port)
    try:
        # 1. SET / SHOW / RESET (psql/psycopg startup compatibility)
        _, _, tags, err = _parse_rows(c.simple_query("SET application_name = 'asql-test'"))
        assert err is None and any(t.startswith("SET") for t in tags), (tags, err)
        _, rows, _, err = _parse_rows(c.simple_query("SHOW client_encoding"))
        assert err is None and len(rows) == 1 and rows[0][0].upper() in ("UTF8", "UTF-8"), (rows, err)
        _, _, _, err = _parse_rows(c.simple_query("RESET application_name"))
        assert err is None, err

        # 2. Introspection functions & minimal pg_catalog
        _, rows, _, err = _parse_rows(c.simple_query("SELECT version()"))
        assert err is None and len(rows) == 1 and "arterial-sql" in rows[0][0].lower(), (rows, err)
        _, rows, _, err = _parse_rows(c.simple_query("SELECT current_schema()"))
        assert err is None and rows == [["public"]], (rows, err)
        _, rows, _, err = _parse_rows(c.simple_query("SELECT oid, typname FROM pg_catalog.pg_type LIMIT 3"))
        assert err is None and len(rows) >= 1, (rows, err)
        _, _, _, err = _parse_rows(c.simple_query("CREATE TABLE items (id INTEGER PRIMARY KEY, label TEXT)"))
        assert err is None, err
        _, rows, _, err = _parse_rows(c.simple_query("SELECT relname FROM pg_catalog.pg_class WHERE relname = 'items'"))
        assert err is None and rows == [["items"]], (rows, err)

        # 3. DESCRIBE STATEMENT (D / 'S') returning ParameterDescription ('t') + RowDescription ('T')
        parse_p = b"ps_desc\x00SELECT id, label FROM items WHERE id = $1\x00" + struct.pack("!H", 0)
        c.send_msg(b"P", parse_p)
        c.send_msg(b"D", b"Sps_desc\x00")
        c.send_msg(b"S", b"")
        msgs = c._read_until_ready()
        mtags = [t for t, _ in msgs]
        assert b"1" in mtags, f"missing ParseComplete: {mtags}"
        assert b"t" in mtags, f"missing ParameterDescription: {mtags}"
        assert b"T" in mtags, f"missing RowDescription: {mtags}"
        cols, _, _, err = _parse_rows(msgs)
        assert err is None and cols == ["id", "label"], (cols, err)

        # 4. Also verify Describe Statement on DML returns NoData ('n')
        parse_ins = b"ps_ins\x00INSERT INTO items (id, label) VALUES ($1, $2)\x00" + struct.pack("!H", 0)
        c.send_msg(b"P", parse_ins)
        c.send_msg(b"D", b"Sps_ins\x00")
        c.send_msg(b"S", b"")
        msgs2 = c._read_until_ready()
        mtags2 = [t for t, _ in msgs2]
        assert b"t" in mtags2 and b"n" in mtags2, f"expected t+n for DML describe: {mtags2}"
    finally:
        c.close()
    proc.send_signal(signal.SIGTERM)
    rc = proc.wait(timeout=15)
    assert rc == 0, f"expected clean exit 0, got {rc}"
    print("gate_p1_pgwire: PASS (4/4)")
finally:
    if proc is not None and proc.poll() is None:
        proc.kill()
        proc.wait(timeout=5)
    shutil.rmtree(tmp, ignore_errors=True)
EOF
