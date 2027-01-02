#!/usr/bin/env python3
"""Wave 52 S258 tests: TOAST / chained overflow pages for oversized heap rows.

Verifies both `src/storage/heap.lisp` and `src/exec/persistence.lisp` support
the same chained overflow page format with zero overhead on normal inline rows.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(body: str, dialect: str = "pg", buffer_pages: int | None = 8) -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    if buffer_pages is not None:
        env["ASQL_BUFFER_PAGES"] = str(buffer_pages)
    else:
        env.pop("ASQL_BUFFER_PAGES", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'  (labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'           (ex (db sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'           (q (db sql) (exec-result-rows (exec-statement-1 db (p1 sql) nil)))\n'
        f'           (assert-true (cond msg)\n'
        f'             (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'           (assert-eq (a b msg)\n'
        f'             (unless (equalp a b)\n'
        f'               (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
        f'           (assert-io-err (fn msg)\n'
        f'             (handler-case\n'
        f'                 (progn (funcall fn)\n'
        f'                        (error "ASSERT-IO-ERR failed (~A): no error raised" msg))\n'
        f'               (asql.util:io-error () t)\n'
        f'               (error (e)\n'
        f'                 (error "ASSERT-IO-ERR failed (~A): expected io-error, got ~S (~A)"\n'
        f'                        msg (type-of e) e))))\n'
        f'           (make-str (n ch) (make-string n :initial-element ch))\n'
        f'           (make-blob (n seed)\n'
        f'             (let ((v (asql.storage::make-octet-vec n)))\n'
        f'               (dotimes (i n v)\n'
        f'                 (setf (aref v i) (logand (+ (* i 31) seed) #xff)))))\n'
        f'           (count-free-pages (pager)\n'
        f'             (let ((n 0)\n'
        f'                   (pid (asql.storage::pg-free-head pager))\n'
        f'                   (seen (make-hash-table :test \'eql)))\n'
        f'               (loop while (and pid (> pid 0) (< pid (asql.storage::pg-n-pages pager))\n'
        f'                                (not (gethash pid seen)))\n'
        f'                     do (setf (gethash pid seen) t)\n'
        f'                        (incf n)\n'
        f'                        (let ((f (asql.storage::pager-pin-frame pager pid)))\n'
        f'                          (unwind-protect\n'
        f'                               (setq pid (asql.storage::u32le-ref (asql.storage::bframe-data f) 0))\n'
        f'                            (asql.storage::pager-unpin-frame pager f))))\n'
        f'               n))\n'
        f'           (total-pinned (pager)\n'
        f'             (let ((sum 0)\n'
        f'                   (frames (asql.storage::pg-frames pager)))\n'
        f'               (dotimes (i (length frames) sum)\n'
        f'                 (let ((f (aref frames i)))\n'
        f'                   (when f (incf sum (asql.storage::bframe-pin f))))))))\n'
        f'    (declare (ignorable #\'p1 #\'ex #\'q #\'assert-true #\'assert-eq\n'
        f'                        #\'assert-io-err #\'make-str #\'make-blob\n'
        f'                        #\'count-free-pages #\'total-pinned))\n'
        f'{body}\n'
        f'    (format t "OK~%")))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=110,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


class TestPgW52S258Toast(unittest.TestCase):
    def test_sql_large_text_and_bytea_crud_and_reopen(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "toast_crud.db")
            out = _run_lisp(f'''
(let ((path "{db_path}"))
  (let ((db (open-db path)))
    (unwind-protect
         (progn
           (ex db "CREATE TABLE docs (id INTEGER PRIMARY KEY, t TEXT, b BYTEA)")
           (ex db "INSERT INTO docs (id, t, b) VALUES (1, 'small', NULL)")
           (ex db "INSERT INTO docs (id, t, b) VALUES (2, repeat('A', 10000), NULL)")
           (ex db "INSERT INTO docs (id, t, b) VALUES (3, repeat('B', 100000), NULL)")
           (ex db "INSERT INTO docs (id, t, b) VALUES (4, repeat('C', 250000), NULL)")
           (ex db "INSERT INTO docs (id, t, b) VALUES (5, 'tail', NULL)")
           ;; Also insert a 100KB & 250KB raw bytea via table row / exec directly
           (let ((tbl (find-table db "docs"))
                 (b10 (make-blob 10240 7))
                 (b100 (make-blob 102400 13))
                 (b250 (make-blob 256000 29)))
             (setf (asql-table-rows tbl)
                   (append (asql-table-rows tbl)
                           (list (vector 6 "b10" b10)
                                 (vector 7 "b100" b100)
                                 (vector 8 "b250" b250))))
             (db-mark-table-dirty db "docs")
             (persist-db db))
           ;; Update small row coexisting with overflow rows
           (ex db "UPDATE docs SET t = 'sm2' WHERE id = 1")
           ;; Update 10KB row -> 150KB row
           (ex db "UPDATE docs SET t = repeat('U', 150000) WHERE id = 2")
           ;; Delete 100KB row
           (ex db "DELETE FROM docs WHERE id = 3")
           (assert-eq (total-pinned (asql-db-pager db)) 0 "zero leaked pins after writes"))
      (close-db db)))
  ;; Reopen from disk in a fresh db handle with tiny buffer pool (8 pages)
  (let ((db2 (open-db path)))
    (unwind-protect
         (progn
           (let ((rows (q db2 "SELECT id, length(t), substr(t, 1, 3), substr(t, length(t) - 2, 3) FROM docs ORDER BY id")))
             (assert-eq (length rows) 7 "row count after reopen")
             (assert-eq (elt rows 0) (list 1 3 "sm2" "sm2") "id=1 small updated")
             (assert-eq (elt rows 1) (list 2 150000 "UUU" "UUU") "id=2 updated to 150KB")
             (assert-eq (elt rows 2) (list 4 250000 "CCC" "CCC") "id=4 250KB text")
             (assert-eq (elt rows 3) (list 5 4 "tai" "ail") "id=5 tail small")
             (assert-eq (elt rows 4) (list 6 3 "b10" "b10") "id=6 10KB bytea marker")
             (assert-eq (elt rows 5) (list 7 4 "b10" "100") "id=7 100KB bytea marker")
             (assert-eq (elt rows 6) (list 8 4 "b25" "250") "id=8 250KB bytea marker"))
           ;; Verify exact byte-for-byte BYTEA payloads after reopen
           (let ((tbl2 (find-table db2 "docs")))
             (dolist (spec (list (list 6 10240 7)
                                 (list 7 102400 13)
                                 (list 8 256000 29)))
               (let* ((want-id (first spec))
                      (want-len (second spec))
                      (want-seed (third spec))
                      (row (find want-id (asql-table-rows tbl2) :key (lambda (r) (aref r 0))))
                      (got (and row (aref row 2)))
                      (exp (make-blob want-len want-seed)))
                 (assert-true (and (arrayp got) (= (length got) want-len))
                              (format nil "bytea id=~D length ~D" want-id want-len))
                 (assert-eq got exp (format nil "bytea id=~D exact bytes" want-id)))))
           (assert-eq (total-pinned (asql-db-pager db2)) 0 "zero leaked pins after reopen"))
      (close-db db2))))
''')
            self.assertIn("OK", out)

    def test_exact_max_cell_boundary_and_format(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "boundary.db")
            out = _run_lisp(f'''
(let* ((max-in asql.storage::+heap-max-inline-len+)
       (chunk-sz asql.storage::+overflow-chunk-size+)
       (path "{db_path}"))
  (assert-eq max-in 4076 "max inline payload is 4076 bytes")
  (assert-eq chunk-sz 4080 "overflow chunk size is 4080 bytes")
  ;; Test exact boundary lengths: total tuple = 1 (text tag) + 4 (u32 len) + N bytes = 5 + N
  ;; So N = max-in - 6 (inline), max-in - 5 (inline), max-in - 4 (1 ov page),
  ;;    chunk-sz - 5 (1 full ov page), chunk-sz - 4 (2 ov pages).
  (let ((sizes (list (- max-in 6)
                     (- max-in 5)
                     (- max-in 4)
                     (- chunk-sz 5)
                     (- chunk-sz 4))))
    (let ((db (open-db path)))
      (unwind-protect
           (let ((pager (asql-db-pager db)))
             (let* ((h (asql.storage::heap-create pager))
                    (rids nil))
               (dolist (sz sizes)
                 (push (cons sz (asql.storage::heap-insert h (vector (make-str sz #\\Z)))) rids))
               (setq rids (nreverse rids))
               ;; Inspect raw slot lengths on disk/buffer pool:
               ;; inline rows have slot-len == 5 + sz; overflow rows have slot-len == 12
               (dolist (pair rids)
                 (let* ((sz (car pair))
                        (rid (cdr pair))
                        (pid (asql.storage::rowid-page rid))
                        (slot (asql.storage::rowid-slot rid))
                        (f (asql.storage::pager-pin-frame pager pid))
                        (slen 0)
                        (is-ov nil))
                   (unwind-protect
                        (let ((buf (asql.storage::bframe-data f)))
                          (setq slen (asql.storage::page-slot-length buf slot))
                          (setq is-ov (asql.storage::%overflow-cell-p
                                       buf (asql.storage::page-slot-offset buf slot) slen)))
                     (asql.storage::pager-unpin-frame pager f))
                   (if (<= (+ 5 sz) max-in)
                       (progn
                         (assert-true (not is-ov) (format nil "sz=~D should be inline" sz))
                         (assert-eq slen (+ 5 sz) (format nil "sz=~D inline slot len" sz)))
                       (progn
                         (assert-true is-ov (format nil "sz=~D should be overflow" sz))
                         (assert-eq slen 12 (format nil "sz=~D overflow head cell len" sz))))))
               ;; Also test 12-byte inline row is NOT misclassified as overflow
               (let ((r12 (asql.storage::heap-insert h (vector "1234567"))))
                 (assert-eq (asql.storage::heap-get h r12) #("1234567") "12-byte inline tuple intact"))
               ;; Verify heap-get and heap-scan match exactly
               (dolist (pair rids)
                 (let* ((sz (car pair))
                        (rid (cdr pair))
                        (got (asql.storage::heap-get h rid)))
                   (assert-eq (length (aref got 0)) sz (format nil "heap-get sz=~D" sz))
                   (assert-eq (aref got 0) (make-str sz #\\Z) (format nil "heap-get content sz=~D" sz))))
               ;; Test %fast-heap-build produces identical round-trip via SQL persistence
               (ex db "CREATE TABLE bnd (id INTEGER PRIMARY KEY, s TEXT)")
               (let ((i 1))
                 (dolist (sz sizes)
                   (ex db (format nil "INSERT INTO bnd (id, s) VALUES (~D, repeat('M', ~D))" i sz))
                   (incf i)))
               (assert-eq (total-pinned pager) 0 "zero leaked pins after boundary test")))
        (close-db db)))
    ;; Reopen and verify every boundary row persisted cleanly through %fast-heap-build
    (let ((db2 (open-db path)))
      (unwind-protect
           (let ((rows (q db2 "SELECT id, length(s) FROM bnd ORDER BY id"))
                 (i 1))
             (assert-eq (length rows) (length sizes) "boundary row count after reopen")
             (dolist (sz sizes)
               (assert-eq (elt rows (1- i)) (list i sz) (format nil "reopen boundary id=~D" i))
               (incf i)))
        (close-db db2)))))
''')
            self.assertIn("OK", out)

    def test_heap_update_transitions_and_reclaim(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "update_reclaim.db")
            out = _run_lisp(f'''
(let ((db (open-db "{db_path}")))
  (unwind-protect
       (let* ((pager (asql-db-pager db))
              (h (asql.storage::heap-create pager))
              (s-small "hi")                    ; 7 bytes (< 12)
              (s-med "0123456789abcdef")        ; 21 bytes (>= 12, inline)
              (s-ov1 (make-str 12000 #\\a))     ; 3 overflow pages
              (s-ov2 (make-str 25000 #\\b)))    ; 7 overflow pages
         ;; 1. small inline (<12) -> overflow (relocates)
         (let* ((r1 (asql.storage::heap-insert h (vector s-small)))
                (r1b (asql.storage::heap-update h r1 (vector s-ov1))))
           (assert-true (not (eql r1 r1b)) "small->ov relocates")
           (assert-eq (asql.storage::heap-get h r1) nil "old small slot dead")
           (assert-eq (asql.storage::heap-get h r1b) (vector s-ov1) "small->ov value")
           ;; 2. overflow -> overflow (in-place head cell, frees old 3 ov pages)
           (let ((free-before (count-free-pages pager))
                 (r1c (asql.storage::heap-update h r1b (vector s-ov2))))
             (assert-eq r1c r1b "ov->ov keeps rowid")
             (assert-eq (asql.storage::heap-get h r1c) (vector s-ov2) "ov->ov value")
             (assert-true (> (count-free-pages pager) free-before) "ov->ov freed old chain")
             ;; 3. overflow -> inline (<= 12B, in-place overwrite, frees old 7 ov pages)
             (let ((free-before2 (count-free-pages pager))
                   (r1d (asql.storage::heap-update h r1c (vector s-small))))
               (assert-eq r1d r1c "ov->tiny keeps rowid")
               (assert-eq (asql.storage::heap-get h r1d) (vector s-small) "ov->tiny value")
               (assert-true (>= (count-free-pages pager) (+ free-before2 7)) "ov->tiny freed 7 ov pages"))))
         ;; 4. med inline (>=12) -> overflow (in-place head cell) -> med inline (relocates & frees)
         (let* ((r2 (asql.storage::heap-insert h (vector s-med)))
                (r2b (asql.storage::heap-update h r2 (vector s-ov1))))
           (assert-eq r2b r2 "med->ov keeps rowid")
           (assert-eq (asql.storage::heap-get h r2b) (vector s-ov1) "med->ov value")
           (let ((free-before3 (count-free-pages pager))
                 (r2c (asql.storage::heap-update h r2b (vector s-med))))
             (assert-true (not (eql r2c r2b)) "ov->med relocates")
             (assert-eq (asql.storage::heap-get h r2b) nil "old ov slot dead")
             (assert-eq (asql.storage::heap-get h r2c) (vector s-med) "ov->med value")
             (assert-true (>= (count-free-pages pager) (+ free-before3 3)) "ov->med freed 3 ov pages")))
         ;; 5. heap-free-chain releases BOTH heap pages AND overflow pages
         (let ((h2 (asql.storage::heap-create pager)))
           (asql.storage::heap-insert h2 (vector (make-str 20000 #\\q)))
           (asql.storage::heap-insert h2 (vector "inline"))
           (let ((freed (asql.storage::heap-free-chain pager (asql.storage::heap-first-page h2))))
             (assert-eq freed 6 "heap-free-chain freed 1 heap + 5 overflow pages")))
         ;; 6. Repeated SQL insert+delete of 100KB rows reuses space (no unbounded growth)
         (ex db "CREATE TABLE churn (id INTEGER PRIMARY KEY, p TEXT)")
         (ex db "INSERT INTO churn (id, p) VALUES (1, repeat('x', 100000))")
         (let ((np-after-first (asql.storage::pg-n-pages pager)))
           (dotimes (k 4)
             (ex db "DELETE FROM churn WHERE id = 1")
             (ex db "INSERT INTO churn (id, p) VALUES (1, repeat('y', 100000))"))
           (let ((np-after-churn (asql.storage::pg-n-pages pager)))
             (assert-true (<= np-after-churn (+ np-after-first 10))
                          (format nil "overflow pages reused (~D -> ~D)"
                                  np-after-first np-after-churn))))
         (assert-eq (total-pinned pager) 0 "zero leaked pins"))
    (close-db db)))
''')
            self.assertIn("OK", out)

    def test_corrupt_and_cyclic_overflow_chains_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "corrupt.db")
            out = _run_lisp(f'''
(let ((db (open-db "{db_path}")))
  (unwind-protect
       (let* ((pager (asql-db-pager db))
              (h (asql.storage::heap-create pager))
              (payload (make-str 10000 #\\K))
              (rid (asql.storage::heap-insert h (vector payload)))
              (hpid (asql.storage::rowid-page rid))
              (hslot (asql.storage::rowid-slot rid))
              (ov0 0)
              (ov1 0)
              (tlen 0))
         ;; Read ov0, ov1, and tlen
         (let ((f (asql.storage::pager-pin-frame pager hpid)))
           (unwind-protect
                (let* ((buf (asql.storage::bframe-data f))
                       (off (asql.storage::page-slot-offset buf hslot)))
                  (setq tlen (asql.storage::u32le-ref buf (+ off 4))
                        ov0 (asql.storage::u32le-ref buf (+ off 8))))
             (asql.storage::pager-unpin-frame pager f)))
         (let ((f (asql.storage::pager-pin-frame pager ov0)))
           (unwind-protect
                (setq ov1 (asql.storage::page-next (asql.storage::bframe-data f)))
             (asql.storage::pager-unpin-frame pager f)))
         (assert-true (and (> ov0 0) (> ov1 0)) "2+ overflow pages exist")

         ;; 1. Self-loop cycle: ov0 -> ov0
         (let ((f (asql.storage::pager-pin-frame pager ov0)))
           (unwind-protect
                (asql.storage::page-set-next (asql.storage::bframe-data f) ov0)
             (asql.storage::pager-unpin-frame pager f)))
         (assert-io-err (lambda () (asql.storage::heap-get h rid)) "self-loop heap-get")
         (assert-io-err (lambda () (asql.storage::heap-scan h)) "self-loop heap-scan")

         ;; 2. 2-page cycle: ov0 -> ov1 -> ov0
         (let ((orig-ov1-next 0))
           (let ((f (asql.storage::pager-pin-frame pager ov0)))
             (unwind-protect (asql.storage::page-set-next (asql.storage::bframe-data f) ov1)
               (asql.storage::pager-unpin-frame pager f)))
           (let ((f (asql.storage::pager-pin-frame pager ov1)))
             (unwind-protect
                  (progn
                    (setq orig-ov1-next (asql.storage::page-next (asql.storage::bframe-data f)))
                    (asql.storage::page-set-next (asql.storage::bframe-data f) ov0))
               (asql.storage::pager-unpin-frame pager f)))
           (assert-io-err (lambda () (asql.storage::heap-get h rid)) "2-cycle heap-get")
           ;; Restore ov1.next
           (let ((f (asql.storage::pager-pin-frame pager ov1)))
             (unwind-protect (asql.storage::page-set-next (asql.storage::bframe-data f) orig-ov1-next)
               (asql.storage::pager-unpin-frame pager f))))

         ;; 3. Truncated chain: ov0.next = 0
         (let ((f (asql.storage::pager-pin-frame pager ov0)))
           (unwind-protect (asql.storage::page-set-next (asql.storage::bframe-data f) 0)
             (asql.storage::pager-unpin-frame pager f)))
         (assert-io-err (lambda () (asql.storage::heap-get h rid)) "truncated chain")
         (let ((f (asql.storage::pager-pin-frame pager ov0)))
           (unwind-protect (asql.storage::page-set-next (asql.storage::bframe-data f) ov1)
             (asql.storage::pager-unpin-frame pager f)))

         ;; 4. Sequence mismatch (spliced chain): ov1.extra = 99
         (let ((f (asql.storage::pager-pin-frame pager ov1)))
           (unwind-protect (asql.storage::page-set-extra (asql.storage::bframe-data f) 99)
             (asql.storage::pager-unpin-frame pager f)))
         (assert-io-err (lambda () (asql.storage::heap-get h rid)) "sequence mismatch")
         (let ((f (asql.storage::pager-pin-frame pager ov1)))
           (unwind-protect (asql.storage::page-set-extra (asql.storage::bframe-data f) 1)
             (asql.storage::pager-unpin-frame pager f)))

         ;; 5. Wrong chunk length (0 and 4081)
         (let ((orig-chunk 0))
           (let ((f (asql.storage::pager-pin-frame pager ov0)))
             (unwind-protect
                  (progn
                    (setq orig-chunk (asql.storage::page-nslots (asql.storage::bframe-data f)))
                    (asql.storage::page-set-nslots (asql.storage::bframe-data f) 0))
               (asql.storage::pager-unpin-frame pager f)))
           (assert-io-err (lambda () (asql.storage::heap-get h rid)) "zero chunk length")
           (let ((f (asql.storage::pager-pin-frame pager ov0)))
             (unwind-protect (asql.storage::page-set-nslots (asql.storage::bframe-data f) 4081)
               (asql.storage::pager-unpin-frame pager f)))
           (assert-io-err (lambda () (asql.storage::heap-get h rid)) "oversized chunk length")
           (let ((f (asql.storage::pager-pin-frame pager ov0)))
             (unwind-protect (asql.storage::page-set-nslots (asql.storage::bframe-data f) orig-chunk)
               (asql.storage::pager-unpin-frame pager f))))

         ;; 6. Wrong page type
         (let ((f (asql.storage::pager-pin-frame pager ov0)))
           (unwind-protect (asql.storage::page-set-type (asql.storage::bframe-data f) asql.storage::+pt-heap+)
             (asql.storage::pager-unpin-frame pager f)))
         (assert-io-err (lambda () (asql.storage::heap-get h rid)) "wrong page type")
         (let ((f (asql.storage::pager-pin-frame pager ov0)))
           (unwind-protect (asql.storage::page-set-type (asql.storage::bframe-data f) asql.storage::+pt-overflow+)
             (asql.storage::pager-unpin-frame pager f)))

         ;; 7. Bogus total-len (#xffffffff) must fail immediately without OOM
         (assert-io-err (lambda () (asql.storage::%overflow-read-chain pager ov0 #xffffffff))
                        "huge total-len guard")
         ;; 8. Invalid first-ov-pid (0 and out-of-bounds)
         (assert-io-err (lambda () (asql.storage::%overflow-read-chain pager 0 tlen))
                        "zero ov pid guard")
         (assert-io-err (lambda () (asql.storage::%overflow-read-chain pager 999999 tlen))
                        "oob ov pid guard")

         ;; 9. Healthy again once restored!
         (assert-eq (asql.storage::heap-get h rid) (vector payload) "restored healthy read")

         ;; 10. heap-free-chain on a cyclic overflow chain terminates cleanly without hanging
         (let ((f (asql.storage::pager-pin-frame pager ov1)))
           (unwind-protect (asql.storage::page-set-next (asql.storage::bframe-data f) ov0)
             (asql.storage::pager-unpin-frame pager f)))
         (let ((freed (asql.storage::heap-free-chain pager hpid)))
           (assert-true (>= freed 3) "cyclic heap-free-chain terminated and freed pages"))

         ;; 11. Cross-row splice (owner-pid mismatch with matching seq=1):
         ;;     read must fail closed, and free/delete must NOT touch row B's pages!
         (let* ((ha (asql.storage::heap-create pager))
                (hb (asql.storage::heap-create pager))
                (pay-a (make-str 10000 #\\A))
                (pay-b (make-str 10000 #\\B))
                (rid-a (asql.storage::heap-insert ha (vector pay-a)))
                (rid-b (asql.storage::heap-insert hb (vector pay-b)))
                (a0 0) (b0 0) (b1 0))
           (let ((f (asql.storage::pager-pin-frame pager (asql.storage::rowid-page rid-a))))
             (unwind-protect
                  (let* ((buf (asql.storage::bframe-data f))
                         (off (asql.storage::page-slot-offset buf (asql.storage::rowid-slot rid-a))))
                    (setq a0 (asql.storage::u32le-ref buf (+ off 8))))
               (asql.storage::pager-unpin-frame pager f)))
           (let ((f (asql.storage::pager-pin-frame pager (asql.storage::rowid-page rid-b))))
             (unwind-protect
                  (let* ((buf (asql.storage::bframe-data f))
                         (off (asql.storage::page-slot-offset buf (asql.storage::rowid-slot rid-b))))
                    (setq b0 (asql.storage::u32le-ref buf (+ off 8))))
               (asql.storage::pager-unpin-frame pager f)))
           (let ((f (asql.storage::pager-pin-frame pager b0)))
             (unwind-protect
                  (let ((buf (asql.storage::bframe-data f)))
                    (assert-eq (asql.storage::%overflow-owner buf) b0 "b0 owner-pid == b0")
                    (setq b1 (asql.storage::page-next buf)))
               (asql.storage::pager-unpin-frame pager f)))
           ;; Check b1 actually has owner-pid == b0 and seq == 1
           (let ((f (asql.storage::pager-pin-frame pager b1)))
             (unwind-protect
                  (let ((buf (asql.storage::bframe-data f)))
                    (assert-eq (asql.storage::%overflow-owner buf) b0 "b1 owner-pid == b0")
                    (assert-eq (asql.storage::page-extra buf) 1 "b1 seq == 1"))
               (asql.storage::pager-unpin-frame pager f)))
           ;; Splice a0.next -> b1 (same seq=1, different owner!)
           (let ((f (asql.storage::pager-pin-frame pager a0)))
             (unwind-protect
                  (asql.storage::page-set-next (asql.storage::bframe-data f) b1)
               (asql.storage::pager-unpin-frame pager f)))
           (assert-io-err (lambda () (asql.storage::heap-get ha rid-a))
                          "cross-row spliced chain rejected on read")
           ;; Freeing heap A must free ONLY a0 and leave row B completely intact!
           (let ((freed-a (asql.storage::heap-free-chain pager (asql.storage::heap-first-page ha))))
             (assert-eq freed-a 2 "freed only ha heap page + a0, not row B's b1+"))
           (assert-eq (asql.storage::heap-get hb rid-b) (vector pay-b)
                      "row B intact after freeing spliced chain A")

           ;; 12. Inflated total-len (below DB capacity cap, above actual chain) fails closed
           (assert-io-err
            (lambda ()
              (asql.storage::%overflow-read-chain
               pager b0 (* (asql.storage::pg-n-pages pager) asql.storage::+overflow-chunk-size+)))
            "inflated total-len within cap still rejected without full allocation")

           ;; 13. Non-destructive failed heap-update leaves original overflow row intact
           (handler-case
               (progn
                 (asql.storage::heap-update hb rid-b (vector :not-encodable))
                 (error "expected encode error"))
             (asql.util:sql-runtime-error () t))
           (assert-eq (asql.storage::heap-get hb rid-b) (vector pay-b)
                      "original overflow row preserved after failed update")

           ;; 14. Failed heap-build reclaims overflow chains written for earlier rows
           (let ((free-before (count-free-pages pager))
                 (np-before (asql.storage::pg-n-pages pager)))
             (handler-case
                 (progn
                   (asql.storage::heap-build
                    pager
                    (list (vector (make-str 12000 #\\Z))
                          (vector :not-encodable)))
                   (error "expected heap-build error"))
               (asql.util:sql-runtime-error () t))
             (let* ((new-pages (- (asql.storage::pg-n-pages pager) np-before))
                    (free-after (count-free-pages pager))
                    (expected-min (1- (+ free-before new-pages))))
               ;; All 3 overflow pages allocated for row 0 must have been freed back
               ;; (only the 1 heap page remains allocated).
               (assert-true (>= free-after expected-min)
                            (format nil "heap-build reclaimed overflow pages (before=~D new=~D after=~D)"
                                    free-before new-pages free-after))))

           ;; Clean up hb
           (asql.storage::heap-free-chain pager (asql.storage::heap-first-page hb)))
         (assert-eq (total-pinned pager) 0 "zero leaked pins after corruption tests"))
    (close-db db)))
''')
            self.assertIn("OK", out)

    def test_pg_regress_toast_delete_update_upsert_scenarios(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "regress_toast.db")
            out = _run_lisp(f'''
(let ((path "{db_path}"))
  (let ((db (open-db path)))
    (unwind-protect
         (progn
           ;; strings.sql toasttest scenario (100KB)
           (ex db "CREATE TABLE toasttest (f1 text)")
           (ex db "INSERT INTO toasttest VALUES (repeat('1234567890', 10000))")
           (ex db "INSERT INTO toasttest VALUES (repeat('1234567890', 10000))")
           (assert-eq (q db "SELECT substr(f1, 99995, 10) FROM toasttest")
                      (list (list "567890") (list "567890"))
                      "toasttest substr tail")
           ;; delete.sql delete_test scenario (10KB)
           (ex db "CREATE TABLE delete_test (a INT, b TEXT)")
           (ex db "INSERT INTO delete_test (a, b) VALUES (50, repeat('x', 10000))")
           (ex db "INSERT INTO delete_test (a) VALUES (100)")
           (ex db "DELETE FROM delete_test AS dt WHERE dt.a > 75")
           (assert-eq (q db "SELECT a, length(b) FROM delete_test")
                      (list (list 50 10000))
                      "delete_test surviving 10KB row")
           ;; update.sql update_test + upsert_test cascade scenario
           (ex db "CREATE TABLE update_test (a INT, b INT, c TEXT)")
           (ex db "INSERT INTO update_test VALUES (5, 10, 'car')")
           (ex db "UPDATE update_test SET c = repeat('x', 10000) WHERE c = 'car'")
           (ex db "CREATE TABLE upsert_test (a INT PRIMARY KEY, b TEXT)")
           (ex db "INSERT INTO upsert_test VALUES (1, 'Boo'), (3, 'Zoo')")
           (assert-eq (q db "SELECT a, length(c) FROM update_test")
                      (list (list 5 10000))
                      "update_test 10KB row")
           (assert-eq (q db "SELECT a, b FROM upsert_test ORDER BY a")
                      (list (list 1 "Boo") (list 3 "Zoo"))
                      "upsert_test unblocked"))
      (close-db db)))
  ;; Reopen and verify everything survived persistence
  (let ((db2 (open-db path)))
    (unwind-protect
         (progn
           (assert-eq (q db2 "SELECT length(f1) FROM toasttest")
                      (list (list 100000) (list 100000))
                      "toasttest persisted")
           (assert-eq (q db2 "SELECT a, length(b) FROM delete_test")
                      (list (list 50 10000))
                      "delete_test persisted")
           (assert-eq (q db2 "SELECT a, length(c) FROM update_test")
                      (list (list 5 10000))
                      "update_test persisted")
           (assert-eq (q db2 "SELECT a, b FROM upsert_test ORDER BY a")
                      (list (list 1 "Boo") (list 3 "Zoo"))
                      "upsert_test persisted"))
      (close-db db2))))
''')
            self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
