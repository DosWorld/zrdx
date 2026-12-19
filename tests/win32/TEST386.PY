"""Tools and Interlocked* on a 386 (tasks 134-136): DOSBox-X
with cputype 386 (the lowest CPU) and pentium run

  - TI386.EXE (TI386.C: Interlocked* values and the interrupt
    flag; MinGW, -march=i386, src/crt386.c) direct, bound,
    bound with -pmx and with the stub replaced by zbind -r;
  - zbind (bound, unpacked, UPX-packed): the three bound files
    must be identical; zconf: print and change; the aligner
    in the three forms: the three results must be identical.

Options:

  --bin DIR   binaries (default: bin/ of ZRDX_TREE or of this
              tree): zrdxdpmi, zbind, zconf, stubs, DLLs
  --src DIR   the tool forms (default: src/ of ZRDX_TREE):
              ZBIND0.EXE, ZCONF0.EXE, ALIGN0.EXE, binder/
              zbindp.exe, zconfp.exe, alignp.exe, aligner.exe
              (a CHECK.PY work folder has them)
  --cpus L    cputype list (default 386,pentium)
  --work DIR  work folder (default: new one in ZRDX_SCRATCH)

Needs ZRDX_DOSCONF (see tests/CHECK.PY) and MinGW. Exit
status 0 = all passed.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
TESTS = HERE.parent
ROOT = TESTS.parent
TREE = runpy.run_path(str(TESTS / "TREE.PY"))["tree_root"]
CHECK = runpy.run_path(str(TESTS / "CHECK.PY"))
MKTOOLS = runpy.run_path(str(ROOT / "src" / "MKTOOLS.PY"))
BINS = ("zrdxdpmi.exe", "zbind.exe", "zconf.exe",
        "stub-pmx.exe", "stub-pe.exe", "stub-le.exe",
        "stub-rdf.exe", "KERNEL32.DL", "MSVCRT.DL")
# DOS name -> file of the --src folder
FORMS = {"ZBIND0.EXE": "ZBIND0.EXE", "ZCONF0.EXE": "ZCONF0.EXE",
         "ALIGN0.EXE": "ALIGN0.EXE",
         "ZBINDP.EXE": "binder/zbindp.exe",
         "ZCONFP.EXE": "zconfp.exe", "ALIGNP.EXE": "alignp.exe",
         "ALIGNER.EXE": "aligner.exe"}
SIZE = 15360
SET = "/X2000 /T200 /M1 /B0"
CHANGED = ("is 2000", "is 200", "vcpi/dpmi", "message is no")
# name, DOS command; the output goes to NAME.LOG, the exit code
# to RC.LOG
STEPS = (
    ("D1", "ZRDXDPMI TI386.EXE"),
    ("B1", "ZBIND -c -y TI386.EXE BB.EXE"),
    ("R1", "BB.EXE"),
    ("B2", "ZBIND -c -y -pmx TI386.EXE BF.EXE"),
    ("R2", "BF.EXE"),
    ("C3", "COPY TI386.EXE BR.EXE"),
    ("B3", "ZBIND -r -y -n -pmx BR.EXE"),
    ("R3", "BR.EXE"),
    ("B4", "ZRDXDPMI ZBIND0.EXE -c -y TI386.EXE BU.EXE"),
    ("B5", "ZRDXDPMI ZBINDP.EXE -c -y TI386.EXE BP.EXE"),
    ("Z1", "ZCONF BB.EXE"),
    ("Z2", "ZCONF " + SET + " BB.EXE"),
    ("Z3", "ZCONF BB.EXE"),
    ("R4", "BB.EXE"),
    ("Z4", "ZRDXDPMI ZCONF0.EXE " + SET + " BU.EXE"),
    ("Z5", "ZRDXDPMI ZCONFP.EXE " + SET + " BP.EXE"),
    ("Z6", "ZRDXDPMI ZCONFP.EXE BP.EXE"),
    ("C7", "COPY STUB-PE.EXE A1.EXE"),
    ("C8", "COPY STUB-PE.EXE A2.EXE"),
    ("C9", "COPY STUB-PE.EXE A3.EXE"),
    ("A1", "ZRDXDPMI ALIGN0.EXE A1.EXE %d" % SIZE),
    ("A2", "ZRDXDPMI ALIGNP.EXE A2.EXE %d" % SIZE),
    ("A3", "ALIGNER.EXE A3.EXE %d" % SIZE),
)


def build_prog(work):
    """TI386.EXE: the flags of the tools, their startup."""
    exe = work / "TI386.EXE"
    cmd = [MKTOOLS["CC"], "-x", "c", "-std=gnu89", "-Wall"]
    cmd += MKTOOLS["FLAGS"] + ["-o", str(exe),
                               str(HERE / "TI386.C"),
                               str(ROOT / "src" / "crt386.c")]
    subprocess.run(cmd, check=True)
    return exe


def stage(w, bindir, srcdir, prog):
    """Copy the files of the DOS volume into w."""
    w.mkdir(parents=True)
    for name in BINS:
        shutil.copy2(bindir / name, w / name)
    for dos, rel in FORMS.items():
        src = srcdir / rel
        if not src.is_file():
            raise FileNotFoundError("missing tool form: "
                                    + str(src))
        shutil.copy2(src, w / dos)
    shutil.copy2(prog, w / "TI386.EXE")


def run_cpu(cpu, bindir, srcdir, prog, root):
    """Run STEPS on one cputype; the files of the folder."""
    w = root / ("d_" + cpu)
    shutil.rmtree(w, ignore_errors=True)
    stage(w, bindir, srcdir, prog)
    CHECK["config"](w, "xms", False, cputype=cpu)
    lines = []
    for name, cmd in STEPS:
        lines += [cmd + " > " + name + ".LOG",
                  "if errorlevel 1 echo %s 1>> RC.LOG" % name,
                  "if not errorlevel 1 echo %s 0>> RC.LOG"
                  % name]
    CHECK["dos"](w, "\n".join(lines + ["echo OK> STATUS.LOG"])
                 + "\n", 300)
    return w


def text(w, name):
    p = w / name
    return p.read_text(errors="replace") if p.is_file() else ""


def judge(w):
    """List of mismatches of one run folder."""
    bad = []
    rc = dict(x.split() for x in text(w, "RC.LOG").split("\n")
              if x.strip())
    for name, cmd in STEPS:
        # COPY leaves the exit code of the step before
        if not cmd.startswith("COPY") and rc.get(name) != "0":
            bad.append("%s: exit code %s" % (name, rc.get(name)))
    for name in ("D1", "R1", "R2", "R3", "R4"):
        if "TI386: ok" not in text(w, name + ".LOG"):
            bad.append(name + ": no 'TI386: ok'")
    if "Current configuration" not in text(w, "Z1.LOG"):
        bad.append("Z1: no configuration")
    for name in ("Z3", "Z6"):
        for want in CHANGED:
            if want not in text(w, name + ".LOG"):
                bad.append("%s: %r missing" % (name, want))
    for group in (("BB", "BU", "BP"), ("A1", "A2", "A3")):
        files = [w / (n + ".EXE") for n in group]
        if not all(f.is_file() for f in files):
            bad.append("missing " + " ".join(group))
        elif len({f.read_bytes() for f in files}) != 1:
            bad.append("%s differ" % "/".join(group))
    if (w / "A1.EXE").is_file() and \
            (w / "A1.EXE").stat().st_size != SIZE:
        bad.append("aligned size")
    return bad


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--bin", type=Path)
    ap.add_argument("--src", type=Path)
    ap.add_argument("--cpus", default="386,pentium")
    ap.add_argument("--work", type=Path)
    a = ap.parse_args()
    root = a.work or Path(tempfile.mkdtemp(
        prefix="t386_", dir=os.environ.get("ZRDX_SCRATCH")))
    root.mkdir(parents=True, exist_ok=True)
    tree = TREE(BINS)
    bindir = a.bin or tree / "bin"
    srcdir = a.src or tree / "src"
    prog = build_prog(root)
    cpus = a.cpus.split(",")
    with ThreadPoolExecutor(len(cpus)) as pool:
        folders = list(pool.map(
            lambda c: run_cpu(c, bindir, srcdir, prog, root),
            cpus))
    fails = 0
    for cpu, w in zip(cpus, folders):
        bad = judge(w)
        print("%-8s %s" % (cpu, "FAIL" if bad else "ok"))
        for b in bad:
            print("    " + b)
        fails += bool(bad)
    print("%d of %d CPUs failed" % (fails, len(cpus)))
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
