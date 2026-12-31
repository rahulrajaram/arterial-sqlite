#!/usr/bin/env python3
"""Zero-dependency static site builder for Arterial's GitHub Pages documentation.

Reads canonical Markdown pages under docs/, renders static HTML with a
crimson + slate-teal theme into _site/, copies raw Markdown
and OFL fonts, emits search-index.json and llms.txt, and validates every
internal link and fragment anchor.
"""

from __future__ import annotations

import argparse
import html
import json
import pathlib
import re
import shutil
import sys
import textwrap
from dataclasses import dataclass

ROOT = pathlib.Path(__file__).resolve().parent.parent
DOCS = ROOT / "docs"
ASSETS = DOCS / "_assets"
GITHUB_REPO = "https://github.com/rahulrajaram/arterial-sqlite"
CANONICAL_HOST = "https://rahulrajaram.github.io"


@dataclass(frozen=True)
class Page:
    src: pathlib.Path
    out_rel: str           # e.g. "index.html" or "guides/benchmarks/index.html"
    md_rel: str            # e.g. "guides/benchmarks.md"
    url_path: str          # e.g. "/" or "/guides/benchmarks/"
    title: str
    description: str
    group: str
    keywords: str
    nav_section: str       # top-bar highlight: "guides" | "benchmarks" | "cli" | "reference" | ""
    is_home: bool = False
    is_reference: bool = False
    is_benchmarks: bool = False


PAGES: list[Page] = [
    Page(DOCS / "index.md", "index.html", "index.md", "/",
         "arterial-sqlite — SQL database engine in Arterial Common Lisp",
         "Standalone relational SQL database engine written in Arterial Common Lisp speaking the PostgreSQL v3 wire protocol (pgwire), with SQLite 3.53.1 compatibility and CRC32 WAL crash recovery.",
         "Start", "home overview sql database pgwire sqlite wal common lisp arterial", "", is_home=True),
    Page(DOCS / "getting-started.md", "getting-started/index.html", "getting-started.md", "/getting-started/",
         "Getting started",
         "Prerequisites, running SQL queries, embedding arterial-sqlite from Common Lisp, and verifying your local checkout.",
         "Get started", "install quickstart eval open-db verify tests", "guides"),
    Page(DOCS / "guides" / "pgwire.md", "guides/pgwire/index.html", "guides/pgwire.md", "/guides/pgwire/",
         "PostgreSQL wire server",
         "Launch the multi-worker SO_REUSEPORT io_uring TCP server speaking PostgreSQL v3 wire protocol.",
         "Guides", "pgwire server tcp io_uring so_reuseport psql psycopg", "guides"),
    Page(DOCS / "guides" / "wal-and-recovery.md", "guides/wal-and-recovery/index.html", "guides/wal-and-recovery.md", "/guides/wal-and-recovery/",
         "WAL and crash recovery",
         "CRC32-protected AWAL frame format, compact row-patch logging, pre-allocated chunks, durability modes, and SIGKILL recovery.",
         "Guides", "wal awal crc32 row-patch checkpoint fdatasync recovery sigkill", "guides"),
    Page(DOCS / "guides" / "benchmarks.md", "guides/benchmarks/index.html", "guides/benchmarks.md", "/guides/benchmarks/",
         "Benchmarks vs SQLite 3.53.1 and SBCL 2.7.0",
         "Honest latency comparison tables, system-parameter explanations, ext4/KVM caveats, and methodology.",
         "Guides", "benchmarks performance sqlite 3.53.1 sbcl 2.7.0 wal normal full ext4 kvm", "benchmarks", is_benchmarks=True),
    Page(DOCS / "guides" / "agents.md", "guides/agents/index.html", "guides/agents.md", "/guides/agents/",
         "Automation and diagnostics",
         "Deterministic exit codes, environment-driven execution modes, and fault-injection hooks for CI and scripts.",
         "Guides", "automation agents exit codes crash point ci scripts", "guides"),
    Page(DOCS / "reference" / "cli.md", "reference/cli/index.html", "reference/cli.md", "/reference/cli/",
         "CLI & environment reference",
         "Environment variables, execution modes, exit codes, and test runner commands.",
         "Reference", "cli env variables asql_mode asql_db exit codes", "cli", is_reference=True),
    Page(DOCS / "reference" / "compatibility.md", "reference/compatibility/index.html", "reference/compatibility.md", "/reference/compatibility/",
         "Compatibility & limits",
         "SQLite 3.53.1 parity results across 621 sqllogictest files, DDL/semantics, PRAGMAs, modules, and links to LIMITS.md.",
         "Reference", "sqlite parity compatibility limits known differences pragmas fts5 rtree", "reference", is_reference=True),
    Page(DOCS / "reference" / "architecture.md", "reference/architecture/index.html", "reference/architecture.md", "/reference/architecture/",
         "Architecture & source map",
         "Layered package layout, planner, slotted-page heap, B+trees, AWAL log, and commit path.",
         "Reference", "architecture source map packages planner storage heap btree wal", "reference", is_reference=True),
]

NAV_GROUPS: list[tuple[str, list[str]]] = [
    ("Get started", ["/getting-started/"]),
    ("Guides", [
        "/guides/pgwire/",
        "/guides/wal-and-recovery/",
        "/guides/benchmarks/",
        "/guides/agents/",
    ]),
    ("Reference", [
        "/reference/cli/",
        "/reference/compatibility/",
        "/reference/architecture/",
    ]),
]

CHARTS: dict[str, tuple[str, list[tuple[str, str, float, float, str]]]] = {}

ROOT_COPY_FILES = [
    "LICENSE",
    "LIMITS.md",
    "KNOWN-DIFFERENCES.md",
    "CONTRIBUTING.md",
    "SECURITY.md",
    "THIRD-PARTY-NOTICES.md",
]


def slugify(text: str) -> str:
    plain = re.sub(r"`([^`]+)`", r"\1", text)
    plain = re.sub(r"\[([^\]]+)\]\([^)]+\)", r"\1", plain)
    plain = re.sub(r"<[^>]+>", "", plain)
    slug = re.sub(r"[^a-z0-9]+", "-", plain.lower()).strip("-")
    return slug or "section"


def ratio_badge(ratio: float) -> str:
    if ratio <= 1.0:
        return f'<span class="badge badge-fast">{ratio:.2f}x</span>'
    if ratio <= 1.5:
        return f'<span class="badge badge-near">{ratio:.2f}x</span>'
    return f'<span class="badge badge-gap">{ratio:.2f}x</span>'


def fmt_ms(v: float) -> str:
    if v < 1.0:
        return f"{v:.3f} ms"
    if v < 10.0:
        return f"{v:.2f} ms"
    return f"{v:.1f} ms"


def render_chart(chart_id: str) -> str:
    title, rows = CHARTS[chart_id]
    is_ratio_mode = chart_id == "scalar_runtime"
    parts = [
        '<div class="bench-panel">',
        '  <div class="bench-panel-head">',
        f'    <h3>{html.escape(title)}</h3>',
        '    <div class="bench-legend">'
        '<span><i class="lg-fast"></i>Arterial &le; SBCL</span>'
        '<span><i class="lg-art"></i>Arterial &gt; SBCL</span>'
        '<span><i class="lg-sbcl"></i>SBCL 2.7.0</span>'
        '</div>',
        '  </div>',
    ]
    max_ratio = max(a / s for _, _, a, s, _ in rows) if is_ratio_mode else 1.0
    for name, sub, art, sbcl, _unit in rows:
        ratio = art / sbcl
        if is_ratio_mode:
            a_pct = min(100.0, (ratio / max_ratio) * 100.0)
            s_pct = min(100.0, (1.0 / max_ratio) * 100.0)
        else:
            row_max = max(art, sbcl)
            a_pct = (art / row_max) * 100.0
            s_pct = (sbcl / row_max) * 100.0
        cls = "is-fast" if art <= sbcl else "is-art"
        parts.append(
            f'<div class="bench-row">'
            f'  <div class="bench-name">{html.escape(name)}<span class="bench-sub">{html.escape(sub)}</span></div>'
            f'  <div class="bench-bars">'
            f'    <div class="bench-bar-line"><div class="bench-track"><div class="bench-fill {cls}" style="width:{a_pct:.1f}%"></div></div><span class="bench-val">{fmt_ms(art)}</span></div>'
            f'    <div class="bench-bar-line"><div class="bench-track"><div class="bench-fill is-sbcl" style="width:{s_pct:.1f}%"></div></div><span class="bench-val">{fmt_ms(sbcl)}</span></div>'
            f'  </div>'
            f'  <div class="bench-ratio">{ratio_badge(ratio)}</div>'
            f'</div>'
        )
    parts.append("</div>")
    return "\n".join(parts)


_SHELL_TOKEN_RE = re.compile(
    r"(?P<squote>'[^']*')"
    r'|(?P<dquote>"(?:\\.|[^"\\])*")'
    r"|(?P<url>https?://[^\s'\"]+)"
    r"|(?P<env>(?<![A-Za-z0-9_])(?:[A-Z][A-Z0-9_]{2,}(?==)|\$(?:\?|[A-Za-z_][A-Za-z0-9_]*|\{[A-Za-z_][A-Za-z0-9_]*\})))"
    r"|(?P<sep>\|\||&&|\||(?<=\s)--(?=\s|$))"
    r"|(?P<flag>(?<=\s)--?[A-Za-z][\w-]*)"
    r"|(?P<num>(?<=\s)\d+(?=\s|$))"
)

_LISP_SPECIAL_FORMS = frozenset({
    "block", "catch", "cond", "defclass", "defconstant", "defgeneric", "define-condition",
    "defmacro", "defmethod", "defpackage", "defparameter", "defstruct", "defun", "defvar",
    "do", "do*", "dolist", "dotimes", "ecase", "etypecase", "eval-when", "flet", "go",
    "handler-bind", "handler-case", "if", "in-package", "labels", "lambda", "let", "let*",
    "locally", "loop", "multiple-value-bind", "multiple-value-call", "prog1", "progn",
    "progv", "quote", "restart-bind", "restart-case", "return", "return-from", "setf",
    "setq", "tagbody", "the", "throw", "typecase", "unless", "unwind-protect", "when",
})

_LISP_TOKEN_RE = re.compile(
    r"(?P<comment>;[^\n]*)"
    r'|(?P<string>"(?:\\.|[^"\\])*")'
    r"|(?P<paren>[()])"
    r"|(?P<kw>:[A-Za-z0-9*+?!<>=/_-]+)"
    r"|(?P<num>(?<![A-Za-z0-9*+?!<>=/_:-])-?\d+(?:\.\d+)?(?![A-Za-z0-9*+?!<>=/_:-]))"
    r"|(?P<sym>[A-Za-z0-9*+?!<>=/_-]+(?:::[A-Za-z0-9*+?!<>=/_-]+|:[A-Za-z0-9*+?!<>=/_-]+)?)"
)

_JSON_TOKEN_RE = re.compile(
    r'(?P<key>"(?:\\.|[^"\\])*")(?=\s*:)'
    r'|(?P<str>"(?:\\.|[^"\\])*")'
    r"|(?P<bool>\b(?:true|false|null)\b)"
    r"|(?P<num>-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)"
    r"|(?P<punct>[{}\[\]:,])"
)

_USAGE_TOKEN_RE = re.compile(
    r"(?P<flag>(?<=[\s\[])--?[A-Za-z][\w-]*)"
    r"|(?P<placeholder>\b(?:FILE|OUT|EXPR|CODE|N)\b)"
    r"|(?P<punct>[\[\]|])"
)


def _highlight_dquote_shell(tok: str) -> str:
    parts = re.split(r"(\$(?:\?|[A-Za-z_][A-Za-z0-9_]*|\{[A-Za-z_][A-Za-z0-9_]*\}))", tok)
    out = []
    for p in parts:
        if p.startswith("$"):
            out.append(f'<span class="tok-env">{html.escape(p)}</span>')
        elif p:
            out.append(f'<span class="tok-str">{html.escape(p)}</span>')
    return "".join(out)


def _highlight_shell_line(line: str) -> str:
    if not line.strip():
        return '<span class="sh-line"></span>'
    if line.lstrip().startswith("#"):
        parts = re.split(r"(ARTERIAL_[A-Z0-9_]+|\$[A-Za-z_][A-Za-z0-9_]*)", line)
        out = []
        for p in parts:
            if re.fullmatch(r"ARTERIAL_[A-Z0-9_]+|\$[A-Za-z_][A-Za-z0-9_]*", p):
                out.append(f'<span class="tok-env">{html.escape(p)}</span>')
            elif p:
                out.append(f'<span class="tok-comment">{html.escape(p)}</span>')
        return f'<span class="sh-line is-comment">{"".join(out)}</span>'

    out: list[str] = []
    pos = 0
    expect_cmd = True

    def emit_plain(seg: str) -> None:
        nonlocal expect_cmd
        if not seg:
            return
        if expect_cmd:
            m = re.match(r"^(\s*)([A-Za-z0-9_./-]+)(.*)$", seg)
            if m:
                lead, word, rest = m.group(1), m.group(2), m.group(3)
                if lead:
                    out.append(html.escape(lead))
                out.append(f'<span class="tok-cmd">{html.escape(word)}</span>')
                if rest:
                    out.append(html.escape(rest))
                expect_cmd = False
                return
        out.append(html.escape(seg))

    for m in _SHELL_TOKEN_RE.finditer(line):
        emit_plain(line[pos:m.start()])
        kind = m.lastgroup
        tok = m.group(0)
        if kind == "squote":
            out.append(f'<span class="tok-str">{html.escape(tok)}</span>')
            expect_cmd = False
        elif kind == "dquote":
            out.append(_highlight_dquote_shell(tok))
            expect_cmd = False
        elif kind == "url":
            out.append(f'<span class="tok-url">{html.escape(tok)}</span>')
            expect_cmd = False
        elif kind == "env":
            out.append(f'<span class="tok-env">{html.escape(tok)}</span>')
        elif kind == "sep":
            out.append(f'<span class="tok-sep">{html.escape(tok)}</span>')
            expect_cmd = tok in ("|", "&&", "||")
        elif kind == "flag":
            out.append(f'<span class="tok-flag">{html.escape(tok)}</span>')
            expect_cmd = False
        elif kind == "num":
            out.append(f'<span class="tok-env">{html.escape(tok)}</span>')
            expect_cmd = False
        pos = m.end()
    emit_plain(line[pos:])
    return f'<span class="sh-line is-cmd">{"".join(out)}</span>'


def highlight_shell(code: str) -> str:
    return "\n".join(_highlight_shell_line(line) for line in code.splitlines())


def highlight_usage(code: str) -> str:
    lines_out: list[str] = []
    for line in code.splitlines():
        out: list[str] = []
        pos = 0
        # Highlight leading `arterial <subcommand>` cleanly
        head = re.match(r"^(\s*)(arterial)(\s+)([a-z-]+)(.*)$", line)
        if head:
            lead, prog, sp, sub, rest = head.groups()
            out.append(html.escape(lead))
            out.append(f'<span class="tok-cmd">{html.escape(prog)}</span>')
            out.append(html.escape(sp))
            out.append(f'<span class="tok-sep">{html.escape(sub)}</span>')
            seg = rest
        else:
            seg = line
        for m in _USAGE_TOKEN_RE.finditer(seg):
            if m.start() > pos:
                out.append(html.escape(seg[pos:m.start()]))
            kind = m.lastgroup
            tok = m.group(0)
            if kind == "flag":
                out.append(f'<span class="tok-flag">{html.escape(tok)}</span>')
            elif kind == "placeholder":
                out.append(f'<span class="tok-env">{html.escape(tok)}</span>')
            elif kind == "punct":
                out.append(f'<span class="tok-paren">{html.escape(tok)}</span>')
            pos = m.end()
        if pos < len(seg):
            out.append(html.escape(seg[pos:]))
        lines_out.append("".join(out))
    return "\n".join(lines_out)


def highlight_lisp(code: str) -> str:
    out: list[str] = []
    pos = 0
    after_open = False
    for m in _LISP_TOKEN_RE.finditer(code):
        if m.start() > pos:
            gap = code[pos:m.start()]
            out.append(html.escape(gap))
            if gap.strip():
                after_open = False
        kind = m.lastgroup
        tok = m.group(0)
        if kind == "comment":
            out.append(f'<span class="tok-comment">{html.escape(tok)}</span>')
            after_open = False
        elif kind == "string":
            out.append(f'<span class="tok-str">{html.escape(tok)}</span>')
            after_open = False
        elif kind == "paren":
            out.append(f'<span class="tok-paren">{html.escape(tok)}</span>')
            after_open = tok == "("
        elif kind == "kw":
            out.append(f'<span class="tok-flag">{html.escape(tok)}</span>')
            after_open = False
        elif kind == "num":
            out.append(f'<span class="tok-env">{html.escape(tok)}</span>')
            after_open = False
        elif kind == "sym":
            low = tok.lower()
            if after_open and low in _LISP_SPECIAL_FORMS:
                out.append(f'<span class="tok-kw">{html.escape(tok)}</span>')
            elif after_open:
                out.append(f'<span class="tok-cmd">{html.escape(tok)}</span>')
            elif low in ("t", "nil"):
                out.append(f'<span class="tok-sep">{html.escape(tok)}</span>')
            else:
                out.append(html.escape(tok))
            after_open = False
        pos = m.end()
    if pos < len(code):
        out.append(html.escape(code[pos:]))
    return "".join(out)


def highlight_json(code: str) -> str:
    out: list[str] = []
    pos = 0
    for m in _JSON_TOKEN_RE.finditer(code):
        if m.start() > pos:
            out.append(html.escape(code[pos:m.start()]))
        kind = m.lastgroup
        tok = m.group(0)
        if kind == "key":
            out.append(f'<span class="tok-url">{html.escape(tok)}</span>')
        elif kind == "str":
            out.append(f'<span class="tok-str">{html.escape(tok)}</span>')
        elif kind == "bool":
            out.append(f'<span class="tok-flag">{html.escape(tok)}</span>')
        elif kind == "num":
            out.append(f'<span class="tok-env">{html.escape(tok)}</span>')
        elif kind == "punct":
            out.append(f'<span class="tok-paren">{html.escape(tok)}</span>')
        pos = m.end()
    if pos < len(code):
        out.append(html.escape(code[pos:]))
    return "".join(out)


SQL_TOKEN_RE = re.compile(
    r"(?P<comment>--[^\n]*)"
    r"|(?P<string>'(?:''|[^'])*')"
    r"|(?P<number>\b\d+(?:\.\d+)?\b)"
    r"|(?P<kw>\b(?:SELECT|FROM|WHERE|INSERT|INTO|VALUES|UPDATE|SET|DELETE|CREATE|TABLE|INDEX|DROP|ALTER|PRIMARY|KEY|INTEGER|TEXT|REAL|BLOB|NULL|NOT|AND|OR|AS|JOIN|LEFT|RIGHT|INNER|OUTER|ON|GROUP|BY|ORDER|ASC|DESC|LIMIT|OFFSET|BEGIN|COMMIT|ROLLBACK|SAVEPOINT|PRAGMA|WITH|RECURSIVE|OVER|PARTITION|ROW_NUMBER|RANK|DENSE_RANK|UNION|ALL|DISTINCT|EXISTS|CASE|WHEN|THEN|ELSE|END|IS|IN|LIKE)\b)",
    re.IGNORECASE,
)


def highlight_sql(code: str) -> str:
    out: list[str] = []
    pos = 0
    for m in SQL_TOKEN_RE.finditer(code):
        if m.start() > pos:
            out.append(html.escape(code[pos:m.start()]))
        tok = html.escape(m.group(0))
        if m.group("comment"):
            out.append(f'<span class="tok-cm">{tok}</span>')
        elif m.group("string"):
            out.append(f'<span class="tok-str">{tok}</span>')
        elif m.group("number"):
            out.append(f'<span class="tok-num">{tok}</span>')
        elif m.group("kw"):
            out.append(f'<span class="tok-kw">{tok}</span>')
        pos = m.end()
    if pos < len(code):
        out.append(html.escape(code[pos:]))
    return "".join(out)


def highlight_output(code: str) -> str:
    lines_out: list[str] = []
    for line in code.splitlines():
        esc = html.escape(line)
        esc = re.sub(r"(error\[[^\]]+\]:)", r'<span class="tok-out-err">\1</span>', esc)
        esc = re.sub(r"^(\s*)(note:)", r'\1<span class="tok-out-note">\2</span>', esc)
        esc = re.sub(r"(\|\s+)(\^+)$", r'\1<span class="tok-out-err">\2</span>', esc)
        lines_out.append(esc)
    return "\n".join(lines_out)


def inline_md(text: str, page: Page, base: str, link_map: dict[str, str]) -> str:
    tokens: list[str] = []

    def stash(s: str) -> str:
        tokens.append(s)
        return f"\x00T{len(tokens) - 1}\x00"

    # Inline code first so brackets/asterisks inside stay literal.
    def repl_code(m: re.Match[str]) -> str:
        inner = m.group(1)
        cls = ' class="is-short"' if len(inner) <= 28 else ""
        return stash(f"<code{cls}>{html.escape(inner)}</code>")

    text = re.sub(r"`([^`]+)`", repl_code, text)

    # Links [label](target)
    def repl_link(m: re.Match[str]) -> str:
        label, target = m.group(1), m.group(2)
        href = resolve_href(target, page, base, link_map)
        return stash(f'<a href="{html.escape(href, quote=True)}">{inline_md(label, page, base, link_map)}</a>')

    text = re.sub(r"\[([^\]]+)\]\(([^)]+)\)", repl_link, text)
    text = html.escape(text)
    text = re.sub(r"\*\*([^*]+)\*\*", r"<strong>\1</strong>", text)
    text = re.sub(r"\*([^*]+)\*", r"<em>\1</em>", text)

    def unstash(m: re.Match[str]) -> str:
        return tokens[int(m.group(1))]

    return re.sub(r"\x00T(\d+)\x00", unstash, text)


def resolve_href(target: str, page: Page, base: str, link_map: dict[str, str]) -> str:
    if target.startswith(("http://", "https://", "mailto:")):
        return target
    if target.startswith("#"):
        return target
    path_part, frag = (target.split("#", 1) + [""])[:2]
    frag_s = f"#{frag}" if frag else ""
    if path_part.startswith("/"):
        return f"{base}{path_part}{frag_s}"
    resolved = (page.src.parent / path_part).resolve()
    try:
        rel_repo = resolved.relative_to(ROOT).as_posix()
    except ValueError:
        return target
    if rel_repo in link_map:
        return f"{base}{link_map[rel_repo]}{frag_s}"
    if rel_repo.startswith("docs/_assets/"):
        rel_assets = rel_repo[len("docs/_assets/"):]
        return f"{base}/assets/{rel_assets}{frag_s}"
    if rel_repo.startswith("docs/"):
        rel_docs = rel_repo[len("docs/"):]
        return f"{base}/{rel_docs}{frag_s}"
    if rel_repo in ROOT_COPY_FILES or rel_repo == "spec/reports.md":
        return f"{base}/{pathlib.Path(rel_repo).name}{frag_s}"
    return f"{GITHUB_REPO}/blob/main/{rel_repo}{frag_s}"


def parse_md(md: str, page: Page, base: str, link_map: dict[str, str]) -> tuple[str, str, list[tuple[int, str, str]]]:
    """Return (page_h1, body_html, toc_headings)."""
    lines = md.splitlines()
    out: list[str] = []
    toc: list[tuple[int, str, str]] = []
    used_ids: set[str] = set()
    page_h1 = page.title
    i = 0

    def unique_id(raw: str, explicit: str = "") -> str:
        cand = explicit or slugify(raw)
        if cand not in used_ids:
            used_ids.add(cand)
            return cand
        k = 2
        while f"{cand}-{k}" in used_ids:
            k += 1
        final = f"{cand}-{k}"
        used_ids.add(final)
        return final

    while i < len(lines):
        line = lines[i]
        stripped = line.strip()

        # Blank line
        if not stripped:
            i += 1
            continue

        # Custom chart / raw HTML marker comments
        cm = re.fullmatch(r"<!--\s*CHART:([a-z_]+)\s*-->", stripped)
        if cm:
            out.append(render_chart(cm.group(1)))
            i += 1
            continue

        # Pass-through HTML blocks starting with <div / <ul / <section / <p
        if stripped.startswith(("<div", "<ul class=", "<section")):
            buf = [line]
            i += 1
            while i < len(lines) and lines[i].strip() != "":
                buf.append(lines[i])
                i += 1
            out.append("\n".join(buf))
            continue

        # Horizontal rule
        if stripped in ("---", "***"):
            out.append("<hr>")
            i += 1
            continue

        # Fenced code block
        fm = re.match(r"^```(\w+)?(?:\s+(.*))?$", stripped)
        if fm:
            lang = (fm.group(1) or "").lower()
            meta = fm.group(2) or ""
            is_output = lang in ("output", "text") or "output" in meta
            is_cmd = lang in ("sh", "bash", "shell", "console") and not is_output
            cap_m = re.search(r'caption="([^"]+)"', meta)
            caption = cap_m.group(1) if cap_m else (
                "Expected output" if is_output else (
                    "Terminal" if is_cmd else (lang.upper() if lang else "Example")
                )
            )
            buf = []
            i += 1
            while i < len(lines) and not lines[i].strip().startswith("```"):
                buf.append(lines[i])
                i += 1
            if i < len(lines):
                i += 1
            code_txt = textwrap.dedent("\n".join(buf))
            if is_output:
                rendered = highlight_output(code_txt)
            elif is_cmd:
                rendered = highlight_shell(code_txt)
            elif lang in ("usage", "synopsis"):
                rendered = highlight_usage(code_txt)
            elif lang in ("lisp", "cl", "common-lisp"):
                rendered = highlight_lisp(code_txt)
            elif lang in ("json", "jsonl"):
                rendered = highlight_json(code_txt)
            elif lang == "sql":
                rendered = highlight_sql(code_txt)
            else:
                rendered = html.escape(code_txt)
            cls = "ar-code"
            if is_output:
                cls += " is-output"
            out.append(
                f'<div class="{cls}">'
                f'<div class="ar-code-bar"><span>{html.escape(caption)}</span></div>'
                f'<pre><code>{rendered}</code></pre>'
                f'</div>'
            )
            continue

        # Headings
        hm = re.match(r"^(#{1,4})\s+(.*?)(?:\s+\{#([a-z0-9-]+)\})?$", line)
        if hm:
            lvl = len(hm.group(1))
            text = hm.group(2).strip()
            exp_id = hm.group(3) or ""
            if lvl == 1 and not out and not toc:
                page_h1 = text
                i += 1
                continue
            hid = unique_id(text, exp_id)
            if lvl in (2, 3):
                label_plain = re.sub(r"`([^`]+)`", r"\1", text)
                toc.append((lvl, hid, label_plain))
            anchor = f' <a class="ar-anchor" href="#{hid}" aria-label="Link to section">#</a>' if lvl in (2, 3) else ""
            out.append(f'<h{lvl} id="{hid}">{inline_md(text, page, base, link_map)}{anchor}</h{lvl}>')
            i += 1
            continue

        # Blockquote / callout
        if stripped.startswith(">"):
            qbuf = []
            while i < len(lines) and lines[i].strip().startswith(">"):
                qbuf.append(re.sub(r"^>\s?", "", lines[i].strip()))
                i += 1
            kind = ""
            label = ""
            if qbuf and (cm2 := re.match(r"^\[!(NOTE|TIP|IMPORTANT|WARNING|CAUTION)\]\s*(.*)$", qbuf[0])):
                tag = cm2.group(1)
                kind = " is-warn" if tag in ("WARNING", "CAUTION") else (" is-tip" if tag == "TIP" else "")
                label = tag.title()
                first_rest = cm2.group(2).strip()
                qbuf = ([first_rest] if first_rest else []) + qbuf[1:]
                body = " ".join(qbuf)
                out.append(
                    f'<aside class="ar-callout{kind}">'
                    f'<p class="ar-label">{label}</p>'
                    f'<p>{inline_md(body, page, base, link_map)}</p>'
                    f'</aside>'
                )
            else:
                out.append(f'<blockquote><p>{inline_md(" ".join(qbuf), page, base, link_map)}</p></blockquote>')
            continue

        # Markdown table
        if "|" in line and i + 1 < len(lines) and re.match(r"^\s*\|?[\s:-]+\|[\s|:-]+\|?\s*$", lines[i + 1]):
            def split_row(r: str) -> list[str]:
                r = r.strip().strip("|")
                return [c.strip() for c in r.split("|")]

            headers = split_row(line)
            aligns = split_row(lines[i + 1])
            num_cols = [a.strip().endswith(":") and not a.strip().startswith(":") for a in aligns]
            i += 2
            rows_html = []
            while i < len(lines) and "|" in lines[i] and lines[i].strip() != "":
                cells = split_row(lines[i])
                tds = []
                for ci, cell in enumerate(cells):
                    cls = ' class="num"' if ci < len(num_cols) and num_cols[ci] else ""
                    tds.append(f"<td{cls}>{inline_md(cell, page, base, link_map)}</td>")
                rows_html.append(f"<tr>{''.join(tds)}</tr>")
                i += 1
            ths = []
            for ci, h in enumerate(headers):
                cls = ' class="num"' if ci < len(num_cols) and num_cols[ci] else ""
                ths.append(f"<th{cls}>{inline_md(h, page, base, link_map)}</th>")
            out.append(
                f"<table><thead><tr>{''.join(ths)}</tr></thead>"
                f"<tbody>{''.join(rows_html)}</tbody></table>"
            )
            continue

        # Unordered or ordered list
        if re.match(r"^[-*]\s+", stripped) or re.match(r"^\d+\.\s+", stripped):
            ordered = bool(re.match(r"^\d+\.\s+", stripped))
            tag = "ol" if ordered else "ul"
            items = []
            while i < len(lines):
                s = lines[i].strip()
                m = re.match(r"^\d+\.\s+(.*)$", s) if ordered else re.match(r"^[-*]\s+(.*)$", s)
                if not m:
                    break
                item_txt = m.group(1)
                i += 1
                while i < len(lines) and lines[i].startswith(("  ", "\t")) and not re.match(r"^\s*([-*]|\d+\.)\s+", lines[i]):
                    item_txt += " " + lines[i].strip()
                    i += 1
                items.append(f"<li>{inline_md(item_txt, page, base, link_map)}</li>")
            out.append(f"<{tag}>{''.join(items)}</{tag}>")
            continue

        # Paragraph
        pbuf = [stripped]
        i += 1
        while i < len(lines):
            ns = lines[i].strip()
            if not ns or ns.startswith(("#", ">", "```", "<!--", "|")) or re.match(r"^[-*]\s+", ns) or re.match(r"^\d+\.\s+", ns) or ns in ("---", "***") or ns.startswith(("<div", "<ul class=", "<section")):
                break
            pbuf.append(ns)
            i += 1
        out.append(f'<p>{inline_md(" ".join(pbuf), page, base, link_map)}</p>')

    return page_h1, "\n".join(out), toc


def render_brand_svg(base: str) -> str:
    return (
        f'<span class="ar-brand-mark" aria-hidden="true">'
        f'<img src="{base}/assets/arterial-sql-logo.svg" width="24" height="24" alt="">'
        f'</span>'
    )


def render_sidenav(base: str, current_url: str, page_by_url: dict[str, Page], prefix: str) -> str:
    blocks = []
    for gi, (gtitle, urls) in enumerate(NAV_GROUPS, 1):
        lis = []
        for u in urls:
            p = page_by_url[u]
            cur = ' aria-current="page"' if u == current_url else ""
            lis.append(f'<li><a href="{base}{u}"{cur}>{html.escape(p.title)}</a></li>')
        blocks.append(
            f'<section class="ar-nav-group" aria-labelledby="nav-{prefix}-{gi}">'
            f'<h2 id="nav-{prefix}-{gi}">{html.escape(gtitle)}</h2>'
            f'<ul>{"".join(lis)}</ul></section>'
        )
    return f'<nav class="ar-sidenav" aria-label="Documentation menu">{"".join(blocks)}</nav>'


def render_topbar(base: str, page: Page, page_by_url: dict[str, Page]) -> str:
    nav_items = [
        ("guides", "Guides", "/getting-started/"),
        ("benchmarks", "Benchmarks", "/guides/benchmarks/"),
        ("cli", "CLI", "/reference/cli/"),
        ("reference", "Compatibility", "/reference/compatibility/"),
    ]
    nav_html = "".join(
        f'<a href="{base}{u}"{" aria-current=\"true\"" if page.nav_section == sec else ""}>{label}</a>'
        for sec, label, u in nav_items
    )
    drawer_nav = render_sidenav(base, page.url_path, page_by_url, "drawer")
    return f'''<header class="ar-topbar">
  <div class="ar-topbar-inner">
    <a class="ar-brand" href="{base}/" aria-label="arterial-sqlite documentation home">
      {render_brand_svg(base)}
      <span>arterial-sqlite</span>
    </a>
    <nav class="ar-topnav" aria-label="Primary">{nav_html}</nav>
    <div class="ar-topbar-actions">
      <form class="ar-search" role="search" data-search-form>
        <label class="sr-only" for="top-search">Search documentation</label>
        <svg width="14" height="14" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2"><circle cx="11" cy="11" r="7"></circle><path d="M20 20l-4-4"></path></svg>
        <input id="top-search" type="search" role="combobox" aria-autocomplete="list" placeholder="Search docs" autocomplete="off" aria-controls="top-search-results" aria-expanded="false" data-search-input data-index-url="{base}/search-index.json">
        <kbd aria-hidden="true">/</kbd>
        <div class="ar-search-results" id="top-search-results" hidden>
          <p class="ar-search-status" aria-live="polite" data-search-status></p>
          <ul data-search-list></ul>
        </div>
      </form>
      <a class="ar-github" href="{GITHUB_REPO}">GitHub</a>
      <button type="button" class="ar-icon-btn ar-search-toggle" data-search-toggle hidden>
        <span class="sr-only">Search documentation</span>
        <svg width="18" height="18" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2"><circle cx="11" cy="11" r="7"></circle><path d="M20 20l-4-4"></path></svg>
      </button>
      <details class="ar-menu" data-menu>
        <summary data-menu-button>
          <span class="sr-only">Menu</span>
          <svg class="ar-menu-open" width="20" height="20" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M4 7h16M4 12h16M4 17h16"></path></svg>
          <svg class="ar-menu-close" width="20" height="20" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M6 6l12 12M18 6L6 18"></path></svg>
        </summary>
        <div class="ar-drawer" id="ar-drawer">
          <form class="ar-search" role="search" data-search-form>
            <label class="sr-only" for="drawer-search">Search documentation</label>
            <svg width="14" height="14" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2"><circle cx="11" cy="11" r="7"></circle><path d="M20 20l-4-4"></path></svg>
            <input id="drawer-search" type="search" role="combobox" aria-autocomplete="list" placeholder="Search docs" autocomplete="off" aria-controls="drawer-search-results" aria-expanded="false" data-search-input data-index-url="{base}/search-index.json">
            <div class="ar-search-results" id="drawer-search-results" hidden>
              <p class="ar-search-status" aria-live="polite" data-search-status></p>
              <ul data-search-list></ul>
            </div>
          </form>
          {drawer_nav}
          <p class="ar-drawer-foot"><a href="{GITHUB_REPO}">GitHub</a></p>
        </div>
      </details>
    </div>
  </div>
</header>'''


def render_home(base: str, page: Page, body_html: str, page_by_url: dict[str, Page]) -> str:
    # Normalize relative card hrefs inside body_html so links work from both / and /arterial/.
    body_html = re.sub(
        r'href="(?!https?://|mailto:|#|/)([^"]+)"',
        lambda m: f'href="{base}/{m.group(1)}"',
        body_html,
    )
    install_cmd = (
        "# Run an SQL query against an in-memory database\n"
        "ASQL_MODE=eval ASQL_DB=:memory: ASQL_SQL=\"SELECT 1 + 2 AS answer;\" arterial load.lisp\n"
        "\n"
        "# Verify SQLite 3.53.1 parity & SIGKILL WAL crash recovery\n"
        "python3 tests/test_wal_crash_m3.py --cl arterial --repo ."
    )
    install_html = highlight_shell(install_cmd)
    return f'''<main id="main">
  <div class="hero-band">
    <div class="hero">
      <section class="hero-copy" aria-labelledby="hero-title">
        <div class="hero-heading">
          <img class="hero-logo" src="{base}/assets/arterial-sql-logo.svg" width="155" height="155" alt="">
          <h1 id="hero-title">arterial-sqlite</h1>
        </div>
        <p class="hero-lede">A standalone SQL database engine in Arterial Common Lisp speaking the PostgreSQL v3 wire protocol.</p>
        <div class="hero-install">
          <div class="ar-code is-terminal">
            <div class="ar-code-bar"><span class="hero-term-title"><span class="hero-term-dots" aria-hidden="true"><i></i><i></i><i></i></span>Quick start</span></div>
            <pre><code>{install_html}</code></pre>
            <div class="hero-term-out" aria-hidden="true">
              <div class="hero-term-result">3</div>
              <div class="hero-term-prompt"><span class="hero-cursor"></span></div>
            </div>
          </div>
        </div>
        <div class="hero-actions">
          <a class="ar-button" href="{base}/getting-started/">Get started <span aria-hidden="true">&rarr;</span></a>
          <a class="ar-button is-secondary" href="{base}/guides/benchmarks/">Benchmarks</a>
          <a class="ar-button is-secondary" href="{base}/reference/compatibility/">Compatibility</a>
        </div>
      </section>
    </div>
  </div>

  <div class="quick-links">
    <div class="quick-links-inner">
      <span>Jump to:</span>
      <a href="{base}/getting-started/">Getting started</a>
      <a href="{base}/guides/pgwire/">pgwire server</a>
      <a href="{base}/guides/wal-and-recovery/">WAL &amp; recovery</a>
      <a href="{base}/guides/benchmarks/">Benchmarks</a>
      <a href="{base}/reference/compatibility/">Compatibility</a>
      <a href="{base}/reference/cli/">CLI reference</a>
    </div>
  </div>

  <section class="home-section">
    <div class="home-inner ar-prose">
      {body_html}
    </div>
  </section>
</main>'''


def render_doc_page(base: str, page: Page, page_h1: str, body_html: str, toc: list[tuple[int, str, str]], page_by_url: dict[str, Page], idx: int) -> str:
    sidebar = render_sidenav(base, page.url_path, page_by_url, "side")
    toc_items: list[tuple[str, str, list[tuple[str, str]]]] = []
    for lvl, hid, label in toc:
        if lvl == 2 or not toc_items:
            toc_items.append((hid, label, []))
        else:
            toc_items[-1][2].append((hid, label))
    parts = []
    for hid, label, children in toc_items:
        sub = ""
        if children:
            sub_lis = "".join(f'<li><a href="#{ch}">{html.escape(cl)}</a></li>' for ch, cl in children)
            sub = f"<ol>{sub_lis}</ol>"
        parts.append(f'<li><a href="#{hid}">{html.escape(label)}</a>{sub}</li>')
    toc_inner = f'<nav class="ar-toc" aria-label="On this page"><p class="ar-toc-title">On this page</p><ol>{"".join(parts)}</ol></nav>' if toc else ""
    toc_inline = f'<details class="ar-toc-inline"><summary>On this page</summary>{toc_inner}</details>' if toc else ""
    toc_rail = f'<aside class="ar-toc-rail">{toc_inner}</aside>' if toc else ""

    prev_link = f'<a href="{base}{PAGES[idx - 1].url_path}">&larr; {html.escape(PAGES[idx - 1].title)}</a>' if idx > 0 else "<span></span>"
    next_link = f'<a href="{base}{PAGES[idx + 1].url_path}">{html.escape(PAGES[idx + 1].title)} &rarr;</a>' if idx + 1 < len(PAGES) else "<span></span>"
    edit_url = f"{GITHUB_REPO}/blob/main/docs/{page.md_rel}"
    raw_url = f"{base}/{page.md_rel}"
    grid_cls = "ar-docs is-reference" if page.is_reference else ("ar-docs is-benchmarks" if page.is_benchmarks else "ar-docs")
    return f'''<div class="{grid_cls}">
  <aside class="ar-sidebar">{sidebar}</aside>
  <main id="main" class="ar-article">
    <p class="ar-crumbs"><a href="{base}/">Home</a> <span aria-hidden="true">/</span> <span>{html.escape(page.group)}</span> <span aria-hidden="true">/</span> <span aria-current="page">{html.escape(page.title)}</span></p>
    <h1 id="page-title">{html.escape(page_h1)}</h1>
    <p class="ar-lede">{html.escape(page.description)}</p>
    {toc_inline}
    <div class="ar-prose">{body_html}</div>
    <nav class="ar-page-foot" aria-label="Page navigation">
      <div>{prev_link}</div>
      <div><a href="{raw_url}">Raw Markdown</a> &middot; <a href="{edit_url}">Edit on GitHub</a></div>
      <div>{next_link}</div>
    </nav>
  </main>
  {toc_rail}
</div>'''


def render_shell(base: str, page: Page, content_html: str, page_by_url: dict[str, Page]) -> str:
    canonical = f"{CANONICAL_HOST}{base}{page.url_path}"
    body_cls = ' class="ar-home"' if page.is_home else ""
    jsonld = ""
    if page.is_home:
        jsonld = (
            '<script type="application/ld+json">'
            + json.dumps({
                "@context": "https://schema.org",
                "@type": "SoftwareApplication",
                "name": "arterial-sqlite",
                "applicationCategory": "DeveloperApplication",
                "operatingSystem": "Linux x86-64",
                "description": page.description,
                "url": canonical,
                "license": "https://opensource.org/licenses/MIT",
            })
            + "</script>"
        )
    return f'''<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <meta name="description" content="{html.escape(page.description, quote=True)}">
  <meta name="theme-color" content="#8A0D0D">
  <link rel="icon" type="image/svg+xml" href="{base}/assets/arterial-sql-logo.svg">
  <link rel="canonical" href="{canonical}">
  <title>{html.escape(page.title)} | arterial-sqlite</title>
  <meta property="og:type" content="{'website' if page.is_home else 'article'}">
  <meta property="og:site_name" content="arterial-sqlite">
  <meta property="og:title" content="{html.escape(page.title, quote=True)} | arterial-sqlite">
  <meta property="og:description" content="{html.escape(page.description, quote=True)}">
  <meta property="og:url" content="{canonical}">
  <link rel="preload" href="{base}/assets/fonts/roboto-latin.woff2" as="font" type="font/woff2" crossorigin>
  <link rel="preload" href="{base}/assets/fonts/roboto-mono-latin.woff2" as="font" type="font/woff2" crossorigin>
  <link rel="stylesheet" href="{base}/assets/tokens.css">
  <link rel="stylesheet" href="{base}/assets/site.css">
  <script>document.documentElement.classList.add('js');</script>
  <script defer src="{base}/assets/site.js"></script>
  {jsonld}
</head>
<body{body_cls}>
  <a class="ar-skip" href="#main">Skip to content</a>
  {render_topbar(base, page, page_by_url)}
  {content_html}
  <footer class="ar-footer">
    <div class="ar-footer-inner">
      <p>arterial-sqlite &middot; MIT License &middot; Built in <a href="https://rahulrajaram.github.io/arterial/">Arterial Common Lisp</a></p>
      <p><a href="{GITHUB_REPO}">GitHub</a> &middot; <a href="{base}/LICENSE">MIT License</a> &middot; <a href="{base}/SECURITY.md">Security</a> &middot; <a href="{base}/THIRD-PARTY-NOTICES.md">Notices</a> &middot; <a href="{base}/llms.txt">llms.txt</a></p>
    </div>
  </footer>
</body>
</html>
'''


def validate_links(out_dir: pathlib.Path, base: str) -> list[str]:
    errors: list[str] = []
    id_cache: dict[pathlib.Path, set[str]] = {}

    def ids_of(html_path: pathlib.Path) -> set[str]:
        if html_path not in id_cache:
            txt = html_path.read_text(encoding="utf-8")
            id_cache[html_path] = set(re.findall(r'\bid="([^"]+)"', txt))
        return id_cache[html_path]

    for hp in sorted(out_dir.rglob("*.html")):
        txt = hp.read_text(encoding="utf-8")
        ids_here = ids_of(hp)
        for m in re.finditer(r'href="([^"]+)"', txt):
            href = m.group(1)
            if href.startswith(("http://", "https://", "mailto:", "data:")):
                continue
            if href.startswith("#"):
                frag = href[1:]
                if frag and frag not in ids_here:
                    errors.append(f"{hp.relative_to(out_dir)}: broken anchor #{frag}")
                continue
            path_part, frag = (href.split("#", 1) + [""])[:2]
            if base and path_part.startswith(base):
                rel = path_part[len(base):].lstrip("/")
            elif path_part.startswith("/"):
                rel = path_part.lstrip("/")
            else:
                rel = (hp.parent / path_part).resolve().relative_to(out_dir.resolve()).as_posix()
            target = out_dir / rel
            if target.is_dir():
                target = target / "index.html"
            if not target.exists():
                errors.append(f"{hp.relative_to(out_dir)}: broken link {href} -> {target}")
            elif frag and target.suffix == ".html" and frag not in ids_of(target):
                errors.append(f"{hp.relative_to(out_dir)}: broken fragment {href}")
    for mp in sorted(out_dir.rglob("*.md")):
        txt = mp.read_text(encoding="utf-8")
        for m in re.finditer(r'\[[^\]]+\]\(([^)]+)\)', txt):
            href = m.group(1)
            if href.startswith(("http://", "https://", "mailto:", "data:", "#")):
                continue
            path_part, _frag = (href.split("#", 1) + [""])[:2]
            if base and path_part.startswith(base):
                rel = path_part[len(base):].lstrip("/")
            elif path_part.startswith("/"):
                rel = path_part.lstrip("/")
            else:
                rel = (mp.parent / path_part).resolve().relative_to(out_dir.resolve()).as_posix()
            target = out_dir / rel
            if target.is_dir():
                target = target / "index.html"
            if not target.exists():
                errors.append(f"{mp.relative_to(out_dir)}: broken md link {href} -> {target}")
    return errors


def rewrite_raw_md_links(md: str, page: Page, base: str, link_map: dict[str, str]) -> str:
    """Rewrite repo-relative Markdown links in published raw .md copies so they resolve on GitHub Pages."""
    def repl(m: re.Match[str]) -> str:
        label, target = m.group(1), m.group(2)
        if target.startswith(("http://", "https://", "mailto:", "#")):
            return m.group(0)
        href = resolve_href(target, page, base, link_map)
        return f"[{label}]({href})"
    return re.sub(r"\[([^\]]+)\]\(([^)]+)\)", repl, md)


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--base-url", default="", help="URL prefix for GitHub Pages (e.g. /arterial-sqlite)")
    ap.add_argument("--out", default="_site", help="Output directory")
    args = ap.parse_args()
    base = args.base_url.rstrip("/")
    out_dir = (ROOT / args.out).resolve()
    marker = out_dir / ".arterial-sql-docs-site"
    if out_dir == ROOT or not out_dir.is_relative_to(ROOT):
        print(f"ERROR: refusing to write outside repository root: {out_dir}", file=sys.stderr)
        return 2
    if out_dir.exists():
        if any(out_dir.iterdir()) and not marker.exists():
            print(f"ERROR: refusing to overwrite non-empty directory without {marker.name}: {out_dir}", file=sys.stderr)
            return 2
        shutil.rmtree(out_dir)
    out_dir.mkdir(parents=True)
    marker.write_text("generated by scripts/build_docs.py\n", encoding="utf-8")

    # Copy assets
    shutil.copytree(ASSETS, out_dir / "assets")
    page_by_url = {p.url_path: p for p in PAGES}
    link_map = {p.src.relative_to(ROOT).as_posix(): p.url_path for p in PAGES}

    # Copy root OSS files & spec/reports.md (rewrite relative links in .md copies)
    for name in ROOT_COPY_FILES:
        src = ROOT / name
        if not src.exists():
            continue
        if src.suffix == ".md":
            dummy = Page(src, name, name, f"/{name}", name, "", "", "", "")
            (out_dir / name).write_text(rewrite_raw_md_links(src.read_text(encoding="utf-8"), dummy, base, link_map), encoding="utf-8")
        else:
            shutil.copy2(src, out_dir / name)
    if (ROOT / "spec" / "reports.md").exists():
        src = ROOT / "spec" / "reports.md"
        dummy = Page(src, "reports.md", "reports.md", "/reports.md", "reports.md", "", "", "", "")
        (out_dir / "reports.md").write_text(rewrite_raw_md_links(src.read_text(encoding="utf-8"), dummy, base, link_map), encoding="utf-8")

    search_items = []

    for idx, page in enumerate(PAGES):
        md = page.src.read_text(encoding="utf-8")
        # Copy raw Markdown alongside HTML for agents with resolved site/GitHub links
        raw_dest = out_dir / page.md_rel
        raw_dest.parent.mkdir(parents=True, exist_ok=True)
        raw_dest.write_text(rewrite_raw_md_links(md, page, base, link_map), encoding="utf-8")

        page_h1, body_html, toc = parse_md(md, page, base, link_map)
        if page.is_home:
            main_html = render_home(base, page, body_html, page_by_url)
        else:
            main_html = render_doc_page(base, page, page_h1, body_html, toc, page_by_url, idx)
        full_html = render_shell(base, page, main_html, page_by_url)
        dest = out_dir / page.out_rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_text(full_html, encoding="utf-8")
        search_items.append({
            "title": page.title,
            "description": page.description,
            "group": page.group,
            "keywords": page.keywords,
            "url": f"{base}{page.url_path}",
        })

    (out_dir / "search-index.json").write_text(json.dumps(search_items, indent=2), encoding="utf-8")
    # Write llms.txt rendered with configured base URL
    llms_src = (DOCS / "llms.txt").read_text(encoding="utf-8")
    (out_dir / "llms.txt").write_text(llms_src.replace("{{BASE_URL}}", f"{CANONICAL_HOST}{base}"), encoding="utf-8")

    # Ensure GitHub Pages serves dotfiles / raw markdown cleanly
    (out_dir / ".nojekyll").write_text("", encoding="utf-8")

    errors = validate_links(out_dir, base)
    if errors:
        for e in errors:
            print(f"ERROR: {e}", file=sys.stderr)
        print(f"build_docs: FAILED ({len(errors)} broken link(s))", file=sys.stderr)
        return 1
    print(f"build_docs: ok ({len(PAGES)} pages -> {out_dir}, 0 broken links)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
