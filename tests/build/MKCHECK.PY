"""Check makefile object dependencies against %include lines."""
from pathlib import Path
import re
import sys

SRC = Path(__file__).resolve().parent.parent.parent / "src"
OPTIONAL = {"debugger.asm"}


def rules(text):
    text = re.sub(r"&\s*\n\s*", " ", text)
    for line in text.splitlines():
        m = re.match(r"^(\S+\.obj):\s*(.+)$", line)
        if m:
            yield m.group(1), m.group(2).split()


def c_includes(name, found=None):
    found = set() if found is None else found
    path = (SRC / name.replace("\\", "/")).resolve()
    if not path.exists():
        return found
    for inc in re.findall(r'(?m)^\s*#\s*include\s+"([^"]+)"',
                          path.read_text()):
        cand = (path.parent / inc).resolve()
        if not cand.exists():
            cand = (SRC / inc).resolve()
        if cand.exists():
            rel = cand.relative_to(SRC).as_posix().replace("/",
                                                           "\\")
            if rel not in found:
                found.add(rel)
                c_includes(rel, found)
    return found


def includes(name, found=None, defs=None):
    if name.lower().endswith((".c", ".h")):
        return c_includes(name, found)
    found = set() if found is None else found
    defs = set() if defs is None else defs
    path = SRC / name
    if not path.exists():
        return found
    active = [True]
    for raw in path.read_text().splitlines():
        line = raw.strip()
        m_def = re.match(r"^%define\s+(\w+)", line)
        if m_def and all(active):
            defs.add(m_def.group(1))
            continue
        m_if = re.match(r"^%ifdef\s+(\w+)", line)
        if m_if:
            sym = m_if.group(1)
            active.append(True if sym in ("SWAP", "EDebug")
                          else sym in defs)
            continue
        m_ifn = re.match(r"^%ifndef\s+(\w+)", line)
        if m_ifn:
            active.append(m_ifn.group(1) not in defs)
            continue
        if line.startswith("%else"):
            if len(active) > 1:
                active[-1] = not active[-1]
            continue
        if line.startswith("%endif"):
            if len(active) > 1:
                active.pop()
            continue
        if not all(active):
            continue
        m_inc = re.match(r'^%include\s+"([^"]+)"', line)
        if m_inc:
            inc = m_inc.group(1)
            if inc not in found:
                found.add(inc)
                includes(inc, found, defs)
    return found


def main():
    text = (SRC / "makefile").read_text().replace("\r\n", "\n")
    bad = []
    seen = 0
    for obj, deps in rules(text):
        top = deps[0]
        want = includes(top) - OPTIONAL
        have = set(deps[1:])
        seen += 1
        for name in sorted(want - have):
            bad.append("%s lacks %s" % (obj, name))
        for name in sorted(have - want):
            bad.append("%s has unused %s" % (obj, name))
    if "zrdxdpmi.obj" not in dict(rules(text)):
        bad.append("no zrdxdpmi.obj rule")
    for line in bad:
        print(line)
    print("makefile deps: %d rules, %d problems"
          % (seen, len(bad)))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
