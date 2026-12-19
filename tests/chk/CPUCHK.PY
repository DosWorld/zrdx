"""Check that code runs on a 386: disassemble the executable
sections of the given PE files (default: bin/*.DL) with
i686-w64-mingw32-objdump and report every instruction newer
than the 386: 486 (bswap, xadd, cmpxchg, invd, wbinvd, invlpg),
586 (cpuid, rdtsc, rdmsr, wrmsr, rdpmc, rsm, cmpxchg8b), 686
(cmov, fcmov, fcomi, ud2, sysenter) and every MMX, SSE and AVX
instruction (it has an %mm, %xmm or %ymm operand).

How false results are avoided: only sections with the code flag
are decoded (no .rdata, no tables) and any "(bad)" is a
failure, so a data block that fools the linear sweep cannot
pass silently. The new instructions of K32EXA.ASM run only
after the CPUID and OSXSAVE tests: WHITE lists them by file
and mnemonic with the exact number allowed (an added one
fails). Stripped files have no symbols: the report gives the
address and the function name only if there is one.
Usage: CPUCHK.PY [file ...]
"""
import os
from pathlib import Path
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent.parent
OBJDUMP = (os.environ.get("MINGW_PREFIX", "i686-w64-mingw32-")
           + "objdump")
NEWER = re.compile(
    r"^(bswap|xadd|cmpxchg\w*|cpuid|rdtsc\w*|rdmsr|wrmsr|rdpmc"
    r"|rsm|invd|wbinvd|invlpg|ud\d|sysenter|sysexit|syscall"
    r"|sysret|emms|femms|fcomi\w*|fucomi\w*|fcmov\w*|cmov\w*"
    r"|stmxcsr|ldmxcsr|fxsave\w*|fxrstor\w*|xsave\w*"
    r"|xrstor\w*|xgetbv|xsetbv|vzero\w+|movnti|prefetch\w*"
    r"|[slm]fence|clflush\w*|rdrand|rdseed|popcnt|lzcnt"
    r"|tzcnt|\(bad\))$")
VECTOR = re.compile(r"%(mm[0-7]|[xyz]mm\d+|k[0-7]|cr4)\b")
PREFIX = ("lock", "rep", "repz", "repnz", "repe", "repne",
          "data16", "addr16", "cs", "ds", "es", "fs", "gs", "ss")
# file name -> {mnemonic: number allowed}: K32EXA.ASM (the
# extended state of an exception, saved only if CPUID says so)
WHITE = {"KERNEL32.DL": {"cpuid": 1, "stmxcsr": 1, "xgetbv": 1,
                         "fxsave": 1, "fxrstor": 1,
                         "xsave": 1, "xrstor": 1}}
LINE = re.compile(r"^\s*([0-9a-f]+):\t(\S+)\s*(.*)$")
SYMBOL = re.compile(r"^[0-9a-f]+ <(.*)>:$")


def scan(path):
    """List of (address, function, mnemonic) beyond the 386."""
    text = subprocess.run([OBJDUMP, "-d", "--no-show-raw-insn",
                           str(path)], capture_output=True,
                          text=True, check=True).stdout
    found, func = [], ""
    for line in text.splitlines():
        sym = SYMBOL.match(line)
        if sym:
            func = sym.group(1).split(".")[0]
            continue
        m = LINE.match(line)
        if not m:
            continue
        mnem, rest = m.group(2), m.group(3)
        while mnem in PREFIX and rest:
            mnem, _, rest = rest.partition(" ")
            rest = rest.strip()
        if NEWER.match(mnem) or VECTOR.search(rest):
            found.append((m.group(1), func, mnem))
    return found


def check(path):
    """Print the findings of one file; return their number."""
    path = Path(path)
    allow = dict(WHITE.get(path.name.upper(), {}))
    bad = 0
    for addr, func, mnem in scan(path):
        if allow.get(mnem, 0) > 0:
            allow[mnem] -= 1
            continue
        print("%s: %s %s %s" % (path.name, addr, func, mnem),
              file=sys.stderr)
        bad += 1
    return bad


def main():
    files = sys.argv[1:] or sorted((ROOT / "bin").glob("*.DL"))
    bad = sum(check(f) for f in files)
    print("CPUCHK: %d files, %s" % (len(files),
          "%d instructions newer than a 386" % bad if bad
          else "ok"))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
