"""Check documentation links, stale references, client
neutrality, release tags, installed stub sizes, Win32 .DEF
export counts, and the 65 column limit of all text files.
"""
from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parent.parent.parent
DOCS = ROOT / "docs"
BIN = ROOT / "bin"
WIN32 = ROOT / "win32"

SKIP_DOCS = {"DPMI09.HTM", "DPMI10.TXT", "DPMI10.MD", "VCPI.TXT"}

DELETED_DOCS = (
    "HISTORY.MD",
    "CLEANRM.MD",
    "MSVCRT.MD",
    "PEABI.MD",
    "NATPE.MD",
    "PEPLAN.MD",
    "SWAPDES.MD",
    "MEMTEST.MD",
    "D09COV.MD",
    "D09WORK.MD",
    "D09R6.MD",
    "D09SIZE.MD",
    "TOOLS.JSN",
    "zrdxans.txt",
)

# Source trees scanned for deleted-doc names. The optional EVID
# archive readers may still name TOOLS.JSN.
SOURCE_DIRS = ("src", "win32", "sdk", "tests")
ARCHIVE_READERS = {
    "tests/dpmi/REPORT.PY": ("TOOLS.JSN",),
    "tests/dpmi/REPORTUT.PY": ("TOOLS.JSN",),
}

CLIENT_TOKENS = (
    "pu" + "nk",
    "tp" + "2c",
    "trid" + "ent",
    "pl" + "com",
    "zrdx" + "bug",
    "zrdx" + "more",
)

RELEASE_FILES = (
    "file_id.diz",
    "src/realinit.asm",
    "src/zconf.c",
    "src/aligner/aligner.c",
    "src/binder/zbind.c",
)

WIDTH = 65
# Exempt from the width check (upper case, root relative).
WIDE_ROOT = {"README.MD", "CLAUDE.MD", "LICENSE", "HISTORY.TXT",
             "DOCS/HISTORY.TXT", "DOCS/VCPI.TXT"}

STUB_SIZES = (
    ("stub-le.exe", 14848),
    ("stub-pe.exe", 14848),
    ("stub-rdf.exe", 14848),
    ("stub-pmx.exe", 19456),
)

LINK_RE = re.compile(r"\[(?:[^\[\]]|\[[^\]]*\])*\]\(([^)]+)\)")
DELETED_RE = re.compile(
    r"(?<![A-Za-z0-9_])("
    + "|".join(re.escape(name) for name in DELETED_DOCS)
    + r")(?![A-Za-z0-9_])",
    re.IGNORECASE,
)
CLIENT_RE = re.compile(
    r"\b(" + "|".join(CLIENT_TOKENS) + r")\b",
    re.IGNORECASE,
)


def relpath(path):
    return path.relative_to(ROOT).as_posix()


def iter_md_files():
    files = []
    readme = ROOT / "README.MD"
    if readme.is_file():
        files.append(readme)
    if DOCS.is_dir():
        for path in sorted(DOCS.iterdir()):
            if (path.is_file()
                    and path.suffix.upper() == ".MD"
                    and path.name.upper() not in SKIP_DOCS):
                files.append(path)
    return files


def check_links(md_files, bad):
    for path in md_files:
        in_fence = False
        text = path.read_text(encoding="utf-8", errors="replace")
        for lineno, line in enumerate(text.splitlines(), 1):
            stripped = line.lstrip()
            if stripped.startswith(("```", "~~~")):
                in_fence = not in_fence
                continue
            if in_fence:
                continue
            for match in LINK_RE.finditer(line):
                raw = match.group(1).strip()
                if not raw:
                    continue
                if raw.startswith("<") and ">" in raw:
                    target = raw[1:raw.index(">")].strip()
                else:
                    target = raw.split()[0]
                if target.startswith(("http://", "https://",
                                      "mailto:", "#")):
                    continue
                target = target.split("#", 1)[0].split("?", 1)[0]
                if not target:
                    continue
                resolved = (path.parent / target).resolve()
                if not resolved.exists():
                    bad.append(
                        "%s:%d: broken link %s"
                        % (relpath(path), lineno, target)
                    )


def check_deleted_mentions(md_files, bad):
    for path in md_files:
        text = path.read_text(encoding="utf-8", errors="replace")
        for lineno, line in enumerate(text.splitlines(), 1):
            for match in DELETED_RE.finditer(line):
                bad.append(
                    "%s:%d: deleted doc reference %s"
                    % (relpath(path), lineno, match.group(1))
                )


def iter_source_files():
    me = Path(__file__).resolve()
    for name in SOURCE_DIRS:
        base = ROOT / name
        if not base.is_dir():
            continue
        for path in sorted(base.rglob("*")):
            if (path.is_file() and path.resolve() != me
                    and "__pycache__" not in path.parts):
                yield path


def check_source_mentions(bad):
    for path in iter_source_files():
        raw = path.read_bytes()
        if b"\0" in raw:
            continue
        allowed = ARCHIVE_READERS.get(relpath(path), ())
        text = raw.decode("utf-8", errors="replace")
        for lineno, line in enumerate(text.splitlines(), 1):
            for match in DELETED_RE.finditer(line):
                if match.group(1).upper() in allowed:
                    continue
                bad.append(
                    "%s:%d: deleted doc reference %s"
                    % (relpath(path), lineno, match.group(1))
                )


def check_client_neutrality(md_files, bad):
    targets = list(md_files)
    for extra in (
        ROOT / "history.txt",
        DOCS / "BACKLOG.TXT",
        DOCS / "HISTORY.TXT",
    ):
        if extra.is_file():
            targets.append(extra)
    for path in targets:
        text = path.read_text(encoding="utf-8", errors="replace")
        for lineno, line in enumerate(text.splitlines(), 1):
            for match in CLIENT_RE.finditer(line):
                bad.append(
                    "%s:%d: non-neutral token %s"
                    % (relpath(path), lineno, match.group(1))
                )


def extract_release(readme_path):
    if not readme_path.is_file():
        return None
    text = readme_path.read_text(encoding="utf-8",
                                 errors="replace")
    for pattern in (
        r"release-(\d+\.\d+OSE)",
        r"Current release \*\*(\d+\.\d+OSE)\*\*",
        r"version (\d+\.\d+OSE)",
    ):
        match = re.search(pattern, text)
        if match:
            return match.group(1)
    return None


def check_release_hygiene(docs_md, bad):
    readme = ROOT / "README.MD"
    release = extract_release(readme)
    if not release:
        bad.append("README.MD: unable to determine "
                   "current release string")
        return
    rel_re = re.compile(re.escape(release), re.IGNORECASE)
    for path in docs_md:
        text = path.read_text(encoding="utf-8", errors="replace")
        for lineno, line in enumerate(text.splitlines(), 1):
            if rel_re.search(line):
                bad.append(
                    "%s:%d: release string %s must not appear "
                    "in docs/*.MD"
                    % (relpath(path), lineno, release)
                )
    for rel in RELEASE_FILES:
        path = ROOT / rel
        if not path.is_file():
            bad.append("%s: missing release file" % rel)
            continue
        text = path.read_text(encoding="utf-8", errors="replace")
        if release not in text:
            bad.append("%s: missing release string %s"
                       % (rel, release))


def count_def_exports(path):
    """Number of exports in a .DEF file (one per line)."""
    lines = path.read_text(encoding="ascii").splitlines()
    return len([l for l in lines if l.strip()
                and l.strip().upper() != "EXPORTS"])


def documented_dll_counts(win32_md_text, dll):
    counts = []
    pat_exp = re.compile(
        r"\b%s(?:\.DLL)?\b[^|\n"
        r"]*?\b(?:has\s+)?(\d+)\s+exports?\b"
        % re.escape(dll),
        re.IGNORECASE,
    )
    pat_near = re.compile(
        r"\b%s(?:\.DLL)?\b\s+(?:has\s+)?(\d+)\b"
        % re.escape(dll),
        re.IGNORECASE,
    )
    pat_cell0 = re.compile(r"^%s(?:\.DLL)?$" % re.escape(dll),
                           re.IGNORECASE)
    pat_lead = re.compile(r"^- \*\*`?%s(?:\.DLL)?`?\*\*:$"
                          % re.escape(dll), re.IGNORECASE)
    pat_item = re.compile(r"^- \*Exports\*: (\d+)$")
    lead = False
    for line in win32_md_text.splitlines():
        stripped = line.strip()
        if line.startswith("- "):
            lead = bool(pat_lead.match(stripped))
        elif lead:
            em = pat_item.match(stripped)
            if em:
                counts.append(int(em.group(1)))
        if stripped.startswith("|") and stripped.endswith("|"):
            cells = [c.strip().strip("`")
                     for c in stripped.strip("|").split("|")]
            if len(cells) >= 2 and pat_cell0.match(cells[0]):
                for cell in cells[1:]:
                    cm = re.match(r"^(\d+)(?:\s+exports?)?$",
                                  cell, re.IGNORECASE)
                    if cm:
                        counts.append(int(cm.group(1)))
                continue
        found_on_line = False
        for m in pat_exp.finditer(line):
            counts.append(int(m.group(1)))
            found_on_line = True
        if not found_on_line and re.search(r"\bexports?\b", line,
                                           re.IGNORECASE):
            for m in pat_near.finditer(line):
                counts.append(int(m.group(1)))
    return counts


def check_ascii_docs(docs_md, bad):
    targets = list(docs_md)
    for extra in (
        ROOT / "history.txt",
        DOCS / "BACKLOG.TXT",
        DOCS / "HISTORY.TXT",
    ):
        if extra.is_file():
            targets.append(extra)
    for path in targets:
        raw = path.read_bytes()
        for lineno, line in enumerate(raw.splitlines(), 1):
            try:
                line.decode("ascii")
            except UnicodeDecodeError as exc:
                bad.append(
                    "%s:%d: non-ASCII byte at col %d"
                    % (relpath(path), lineno, exc.start + 1)
                )


def check_width(bad):
    for path in sorted(ROOT.rglob("*")):
        rel = relpath(path) if path.is_file() else ""
        up = rel.upper()
        if (not rel or rel.startswith(".") or "/." in rel
                or up.startswith("BIN/") or up in WIDE_ROOT
                or up.startswith("DOCS/DPMI")
                or up.endswith(".TSV")):
            continue
        raw = path.read_bytes()
        if b"\0" in raw:
            continue
        text = raw.decode("utf-8", errors="replace")
        for lineno, line in enumerate(text.split("\n"), 1):
            if len(line.rstrip("\r")) > WIDTH:
                bad.append("%s:%d: line over %d columns"
                           % (rel, lineno, WIDTH))


def check_stubs_and_exports(bad):
    if BIN.is_dir():
        for name, want_size in STUB_SIZES:
            stub = BIN / name
            if not stub.is_file():
                bad.append("bin/%s: missing stub" % name)
                continue
            actual = stub.stat().st_size
            if actual != want_size:
                bad.append(
                    "bin/%s: size %d != %d" % (name, actual,
                                               want_size)
                )

    if not WIN32.is_dir():
        bad.append("win32/: missing directory")
        return
    expected = {}
    for deff in sorted(WIN32.glob("*.DEF")):
        expected[deff.stem.upper()] = count_def_exports(deff)
    # MSVCRT.DLL exports CRTCOM.DEF, UCRTBASE.DLL adds its own
    crt = expected.pop("CRTCOM", 0)
    expected["MSVCRT"] = crt
    expected["UCRTBASE"] = expected.get("UCRTBASE", 0) + crt
    if "KERNEL32" in expected:
        expected["KERNELBA"] = expected["KERNEL32"]

    for doc_path in (DOCS / "WIN32.MD", ROOT / "README.MD"):
        if not doc_path.is_file():
            bad.append("%s: missing file" % relpath(doc_path))
            continue
        doc_text = doc_path.read_text(encoding="utf-8",
                                      errors="replace")
        for dll, actual in sorted(expected.items()):
            doc_counts = documented_dll_counts(doc_text, dll)
            if not doc_counts:
                bad.append(
                    "%s: missing export count for %s.DLL "
                    "(expected %d)"
                    % (relpath(doc_path), dll, actual)
                )
            elif max(doc_counts) != actual:
                bad.append(
                    "%s: %s.DLL documented %d exports != %d"
                    % (relpath(doc_path), dll, max(doc_counts),
                       actual)
                )


def main():
    md_files = iter_md_files()
    docs_md = [p for p in md_files if p.parent == DOCS]
    bad = []
    check_links(md_files, bad)
    check_deleted_mentions(md_files, bad)
    check_source_mentions(bad)
    check_client_neutrality(md_files, bad)
    check_release_hygiene(docs_md, bad)
    check_ascii_docs(docs_md, bad)
    check_width(bad)
    check_stubs_and_exports(bad)
    for line in bad:
        print(line)
    print("doc check: %d markdown files, %d problems"
          % (len(md_files), len(bad)))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
