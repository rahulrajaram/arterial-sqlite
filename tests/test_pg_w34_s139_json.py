#!/usr/bin/env python3
"""Wave 34 S139 tests: JSON PR #36 composite[] serialization & row_to_json pretty-print.

Covers src/exec/builtins-json.lisp:
1. %pg-json-array->json-text / %pg-json-array-tree->jnode with effective or
   explicit composite resolver: registered my_comp[] elements serialize as JSON
   objects for both to_json(my_comp[]) and to_jsonb(my_comp[]), preserving NULL
   array elements, NULL composite fields, quoted/escaped strings, empty arrays,
   nested composites, and unregistered-type fallback.
2. %pg-json-build-render: matches PostgreSQL 17.12 row_to_json(q, true)
   formatting (compact ":" and nested values, ",\\n " between top-level members).
3. %fn-json-build-object-pg / %fn-json-build-array-pg: preserve PG " : " and
   ", " spacing.
4. SQLite dialect parity: non-PG mode does not use the PG composite catalog
   resolver automatically.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'{expr}\n'
        f')\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        res = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestWave34S139JsonPr36(unittest.TestCase):
    def test_composite_array_to_json_and_to_jsonb_via_catalog(self) -> None:
        out = _run_lisp(
            """
(let ((db (open-db ":memory:")))
  (exec-create-type-composite db "my_comp" '(("a" . "text") ("b" . "int")))
  (let ((*current-exec-db* db))
    (format t "SINGLE=~A~%"
            (%pg-to-json-typed "(A,1)" "my_comp"))
    (format t "ARR=~A~%"
            (%pg-to-json-typed "{\\"(A,1)\\",\\"(B,2)\\"}" "my_comp[]"))
    (format t "ARR_NULL=~A~%"
            (%pg-to-json-typed "{\\"(A,1)\\",NULL,\\"(,3)\\"}" "my_comp[]"))
    (format t "ARR_QUOTED=~A~%"
            (%pg-to-json-typed "{\\"(\\\\\\"x,y\\\\\\",4)\\"}" "my_comp[]"))
    (format t "ARR_EMPTY=~A~%"
            (%pg-to-json-typed "{}" "my_comp[]"))
    (format t "ARR_UNREG=~A~%"
            (%pg-to-json-typed "{\\"(A,1)\\"}" "unregistered_comp[]"))
    (format t "ARR_JSONB=~A~%"
            (%pg-to-jsonb-typed "{\\"(A,1)\\",NULL}" "my_comp[]"))
    (format t "ARR_PRETTY=~S~%"
            (%pg-json-array->json-text "{\\"(A,1)\\",\\"(B,2)\\"}" "my_comp" t))))
"""
        )
        self.assertIn('SINGLE={"a":"A","b":1}', out)
        self.assertIn('ARR=[{"a":"A","b":1},{"a":"B","b":2}]', out)
        self.assertIn('ARR_NULL=[{"a":"A","b":1},null,{"a":null,"b":3}]', out)
        self.assertIn('ARR_QUOTED=[{"a":"x,y","b":4}]', out)
        self.assertIn("ARR_EMPTY=[]", out)
        self.assertIn('ARR_UNREG=["(A,1)"]', out)
        self.assertIn('ARR_JSONB=[{"a": "A", "b": 1}, null]', out)
        self.assertIn('ARR_PRETTY="[{\\"a\\":\\"A\\",\\"b\\":1},\n {\\"a\\":\\"B\\",\\"b\\":2}]"', out)

    def test_explicit_resolver_and_nested_composite_array(self) -> None:
        out = _run_lisp(
            """
(let* ((resolver (lambda (ty)
                   (cond
                     ((string-equal ty "inner_c")
                      '(:composite (("k" . "text") ("v" . "int"))))
                     ((string-equal ty "outer_c")
                      '(:composite (("name" . "text") ("item" . "inner_c"))))
                     (t nil)))))
  (format t "FLAT=~A~%"
          (%pg-json-array->json-text "{\\"(foo,7)\\",NULL}" "inner_c" nil resolver))
  (format t "NESTED_DB=~A~%"
          (let ((db (open-db ":memory:")))
            (exec-create-type-composite db "inner_c" '(("k" . "text") ("v" . "int")))
            (exec-create-type-composite db "outer_c" '(("name" . "text") ("item" . "inner_c")))
            (let ((*current-exec-db* db))
              (%pg-to-json-typed "{\\"(p,\\\\\\"(q,9)\\\\\\")\\",NULL}" "outer_c[]")))))
"""
        )
        self.assertIn('FLAT=[{"k":"foo","v":7},null]', out)
        self.assertIn('NESTED_DB=[{"name":"p","item":{"k":"q","v":9}},null]', out)

    def test_build_render_row_to_json_pretty_and_json_build_spacing(self) -> None:
        out = _run_lisp(
            """
(let* ((obj (make-jnode :kind :object
                        :items (list (cons "x" (make-jnode :kind :int :val 1))
                                     (cons "y" (make-jnode :kind :string :val "txt1")))))
       (nested (make-jnode :kind :object
                           :items (list (cons "a" (make-jnode :kind :int :val 1))
                                        (cons "b" (make-jnode :kind :object
                                                              :items (list (cons "c" (make-jnode :kind :int :val 2))
                                                                           (cons "d" (make-jnode :kind :int :val 3))))))))
       (empty (make-jnode :kind :object :items nil))
       (single (make-jnode :kind :object
                           :items (list (cons "x" (make-jnode :kind :int :val 1))))))
  (format t "ROW_PRETTY=~S~%" (%pg-json-build-render obj))
  (format t "ROW_NESTED=~S~%" (%pg-json-build-render nested))
  (format t "ROW_EMPTY=~S~%" (%pg-json-build-render empty))
  (format t "ROW_SINGLE=~S~%" (%pg-json-build-render single))
  (format t "BUILD_OBJ=~A~%" (%fn-json-build-object-pg '("a" 1 "b" "two")))
  (format t "BUILD_ARR=~A~%" (%fn-json-build-array-pg '(1 "two" 3))))
"""
        )
        self.assertIn('ROW_PRETTY="{\\"x\\":1,\n \\"y\\":\\"txt1\\"}"', out)
        self.assertIn('ROW_NESTED="{\\"a\\":1,\n \\"b\\":{\\"c\\":2,\\"d\\":3}}"', out)
        self.assertIn('ROW_EMPTY="{}"', out)
        self.assertIn('ROW_SINGLE="{\\"x\\":1}"', out)
        self.assertIn('BUILD_OBJ={"a" : 1, "b" : "two"}', out)
        self.assertIn('BUILD_ARR=[1, "two", 3]', out)

    def test_sqlite_dialect_skips_pg_composite_resolver(self) -> None:
        out = _run_lisp(
            """
(let ((db (open-db ":memory:")))
  (let ((*current-exec-db* db))
    (format t "RESOLVER=~A~%" (%pg-json-effective-resolve-type nil))
    (format t "ARR=~A~%" (%pg-json-array->json-text "{\\"(A,1)\\"}" "my_comp"))))
""",
            dialect="sqlite",
        )
        self.assertIn("RESOLVER=NIL", out)
        self.assertIn('ARR=["(A,1)"]', out)


if __name__ == "__main__":
    unittest.main()
