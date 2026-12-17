"""SSE/AVX test (tasks 129-131): TSIMD.C on QEMU CPUs and
DOSBox-X, run directly under zrdxdpmi.exe and bound with
stub-pmx.exe (zbind runs in the same DOS session).

For every CPU and backend the expected CPUID feature set is
fixed, CPUID must match, every reported feature must execute
with the right result and the vector state must survive DOS
calls and exceptions (see TSIMD.C). Options:

  --bin DIR   test the binaries of DIR (default: bin/ of
              ZRDX_TREE or of this tree)
  --qemu EXE  QEMU binary (default: MacPorts qemu-system-i386)
  --only X    "qemu" or "dosbox"
  --refuse    forced refusal: a scratch copy of the tree is
              patched so that the CR4.OSFXSR write raises #GP (a
              bad segment load takes its place: QEMU 11 TCG hangs
              on a reserved CR4 bit); the program must still
              start on Haswell and report that SSE does not run
              (slow: builds the tree)
  --work DIR  work folder (default: new one in ZRDX_SCRATCH)

Needs ZRDX_DISK (boot floppy) for QEMU and the ZRDX_DOSCONF set
of tests/CHECK.PY for DOSBox-X. Exit status 0 = all passed.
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
TREE = runpy.run_path(str(TESTS / "TREE.PY"))["tree_root"]
CHECK = runpy.run_path(str(TESTS / "CHECK.PY"))
QDISK = runpy.run_path(str(TESTS / "dpmi" / "QDISK.PY"))
DLS = ("KERNEL32.DL", "KERNELBA.DL", "MSVCRT.DL", "UCRTBASE.DL",
       "USER32.DL", "NTDLL.DL", "ADVAPI32.DL", "SHELL32.DL")
BINS = ("zrdxdpmi.exe", "zbind.exe", "stub-pmx.exe",
        "stub-pe.exe", "stub-le.exe", "stub-rdf.exe") + DLS
CFLAGS = ["-x", "c", "-std=gnu89", "-O2", "-march=i586", "-Wall",
          "-D__USE_MINGW_ANSI_STDIO=0", "-mcrtdll=msvcrt-os",
          "-static-libgcc", "-Wl,-s"]
QEMU = "/opt/local/bin/qemu-system-i386"
ALL = ("mmx", "sse", "sse2", "avx", "avx2", "3dnow")
VEC = ("sse", "avx")
BASE_T = ("caps", "avx_xcr0", "ctxflags", "x87_de", "x87_gp")
VEC_T = ("dos", "de", "gp", "mod")
# batch of one run: the program directly, then bound
RUNS = (("direct", "ZRDXDPMI TSIMD.EXE"),
        ("bound", "TSIMDB.EXE"))
OPTS = "NOEMS X=TEST NOVME NOINVLPG"

# QEMU -cpu name -> (CPUID present, reported features,
#                    backends)
QEMU_CPUS = {
    "486": (1, (), ("raw", "xms", "vcpi")),
    "pentium": (1, ("mmx",), ("raw",)),
    "pentium3": (1, ("mmx", "sse"), ("raw", "xms", "vcpi")),
    "athlon": (1, ("mmx", "sse", "sse2", "3dnow"), ("raw",)),
    "Haswell-noTSX": (1, ("mmx", "sse", "sse2", "avx", "avx2"),
                      ("raw", "xms", "vcpi")),
    "EPYC": (1, ("mmx", "sse", "sse2", "avx", "avx2"),
             ("xms",)),
}
# DOSBox-X (cputype, core, resident HDPMI32 as the foreign DPMI
# host) -> (CPUID present, features)
DOSBOX_CPUS = {
    ("auto", "auto", 0): (1, ()),
    ("pentium_iii", "auto", 0): (1, ("mmx", "sse")),
    ("pentium_iii", "normal", 0): (1, ("mmx", "sse")),
    ("pentium_iii", "auto", 1): (1, ("mmx", "sse")),
}


def expected_tests(feats, refuse):
    """Test name -> result the log must show."""
    names = {n: "ok" for n in BASE_T}
    if refuse:
        names["caps"] = "FAIL"
        return names
    for kind, name in (("sse", "xmm"), ("avx", "ymm")):
        if kind in feats:
            names.update({name + "_" + v: "ok" for v in VEC_T})
    return names


def parse(text):
    """Lines of a TSIMD log: caps, runs, tests, flags, done."""
    got = {"caps": {}, "runs": {}, "tests": {}, "flags": None,
           "done": None}
    for line in text.replace("\r", "").splitlines():
        w = line.split()
        if not w:
            continue
        if w[0] == "CAPS":
            got["caps"] = dict(x.split("=") for x in w[1:])
        elif w[0] == "RUN":
            got["runs"] = dict(x.split("=") for x in w[1:])
        elif w[0] == "T" and len(w) == 3:
            got["tests"][w[1]] = w[2]
        elif w[0] == "CTXFLAGS":
            got["flags"] = w[1]
        elif w[0] == "DONE":
            got["done"] = w[1]
    return got


def judge(text, cpuid, feats, refuse=False):
    """List of mismatches between a log and the expectation.
    Reported features must run; SSE and AVX (they need the
    enabling by the kernel) must run only then; unreported
    others may run (the emulators do not check CPUID).
    refuse: SSE and AVX are reported but must not run.
    """
    got, bad = parse(text), []
    if got["done"] is None:
        return ["no DONE line (program did not finish)"]
    seen = [f for f in ALL if got["caps"].get(f) == "1"]
    if got["caps"].get("cpuid") != str(cpuid):
        bad.append("cpuid=" + str(got["caps"].get("cpuid")))
    if seen != list(feats):
        bad.append("CPUID reports %s, expected %s"
                   % (seen, feats))
    ran = [f for f in ALL if got["runs"].get(f) == "ok"]
    want = [f for f in feats if not (refuse and f != "mmx")]
    if not set(want) <= set(ran):
        bad.append("runs %s, expected %s" % (ran, want))
    if [f for f in ran if f in VEC] != [f for f in want
                                        if f in VEC]:
        bad.append("vector runs " + str(ran))
    names = expected_tests(want, refuse)
    for n, v in names.items():
        if got["tests"].get(n) != v:
            bad.append("test %s: %s" % (n, got["tests"].get(n)))
    extra = sorted(set(got["tests"]) - set(names))
    if extra:
        bad.append("unexpected tests " + str(extra))
    flags = "1002F" if "sse" in want else "1000F"
    if got["flags"] != flags:
        bad.append("CTXFLAGS " + str(got["flags"]))
    done = "fails=1" if refuse else "fails=0"
    if got["done"] != done:
        bad.append("DONE " + got["done"])
    return bad


def build_prog(work, tree, name="TSIMD"):
    """NAME.EXE with MinGW (.C is C++ for it, hence -x c)."""
    exe = work / (name + ".EXE")
    subprocess.run(["i686-w64-mingw32-gcc"] + CFLAGS
                   + ["-o", str(exe), str(HERE / (name + ".C"))],
                   check=True)
    return exe


def stage(work, bindir, prog, extra=()):
    """Copy the files of the DOS test volume into work."""
    work.mkdir(parents=True, exist_ok=True)
    for name in BINS:
        shutil.copy2(bindir / name, work / name)
    shutil.copy2(prog, work / prog.name)
    for f in extra:
        shutil.copy2(f, work / f.name)


def dos_batch(runs=RUNS):
    lines = []
    for name, cmd in runs:
        if name == "bound":
            lines.append("ZBIND -c -y TSIMD.EXE TSIMDB.EXE "
                         "> BIND.LOG")
        lines.append(cmd + " > " + name.upper() + ".LOG")
    return lines


def run_dosbox(tag, cpu, core, hdpmi, bindir, prog, root,
               runs=RUNS, extra=()):
    w = root / ("d_" + tag)
    shutil.rmtree(w, ignore_errors=True)
    stage(w, bindir, prog, extra)
    CHECK["config"](w, "xms", False, core=core, hdpmi=hdpmi,
                    cputype=cpu)
    lines = dos_batch(runs) + ["echo OK> STATUS.LOG"]
    CHECK["dos"](w, "\n".join(lines) + "\n", 120)
    return {n: (w / (n.upper() + ".LOG")).read_text(
        errors="replace") for n, _ in runs}


def run_qemu(tag, cpu, prof, qemu, bindir, prog, root,
             runs=RUNS, extra=(), timeout=180):
    q = root / ("q_" + tag)
    shutil.rmtree(q, ignore_errors=True)
    q.mkdir(parents=True)
    vol, _, drives = QDISK["prepare"](
        Path(os.environ["ZRDX_DISK"]), q, prof,
        ["DOS=LOW", "FILES=40", "BUFFERS=20"])
    files = [bindir / n for n in BINS] + [prog] + list(extra)
    for f in files:
        vol.put_root(f.name.upper(), f.read_bytes())
    subprocess.run(["nasm", "-f", "bin",
                    str(TESTS / "dpmi" / "QEXIT.ASM"), "-o",
                    str(q / "QEXIT.COM")], check=True)
    vol.put_root("QEXIT.COM", (q / "QEXIT.COM").read_bytes())
    bat = ["@echo off", "C:", "cd \\"] + dos_batch(runs)
    bat.append("QEXIT.COM")
    vol.put_root("FDAUTO.BAT",
                 ("\r\n".join(bat) + "\r\n").encode("ascii"))
    vol.file.close()
    cmd = [str(qemu), "-machine", "pc", "-accel", "tcg", "-cpu",
           cpu, "-m", "32", "-display", "none",
           "-serial", "none", "-monitor", "none"] + drives + [
           "-no-reboot", "-device",
           "isa-debug-exit,iobase=0xf4,iosize=0x04"]
    with (q / "QEMU.LOG").open("w") as log:
        proc = subprocess.Popen(cmd, stdout=log,
                                stderr=subprocess.STDOUT)
        try:
            proc.wait(timeout)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait()
    disk = QDISK["Fat16"](q / "TEST.IMG")
    out = {}
    for n, _ in runs:
        try:
            out[n] = bytes(disk.get(n.upper() + ".LOG")).decode(
                "latin1")
        except Exception:
            out[n] = ""
    return out


def refuse_bindir(root):
    """bin/ of a tree where the CR4 write raises #GP."""
    src = TESTS.parent
    copy = root / "refuse_tree"
    shutil.rmtree(copy, ignore_errors=True)
    shutil.copytree(src, copy,
                    ignore=shutil.ignore_patterns(".git"))
    p = copy / "src" / "protinit.asm"
    t = p.read_bytes().decode("latin1")
    old = "or ah, 2\r\n        mov cr4, eax"
    assert t.count(old) == 1
    new = "or ah, 2\r\n        mov es, ax"
    p.write_bytes(t.replace(old, new).encode("latin1"))
    work = root / "refuse_chk"
    check = copy / "tests" / "CHECK.PY"
    subprocess.run([sys.executable, str(check),
                    "--work", str(work), "--build-only"],
                   check=True, stdout=subprocess.DEVNULL)
    return work / "bin"


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--bin", type=Path)
    ap.add_argument("--qemu", type=Path,
                    default=Path(QEMU))
    ap.add_argument("--only", choices=("qemu", "dosbox"))
    ap.add_argument("--refuse", action="store_true")
    ap.add_argument("--work", type=Path)
    a = ap.parse_args()
    scratch = os.environ.get("ZRDX_SCRATCH")
    root = a.work or Path(tempfile.mkdtemp(prefix="tsim_",
                                           dir=scratch))
    root.mkdir(parents=True, exist_ok=True)
    bindir = a.bin or TREE(BINS) / "bin"
    prog = build_prog(root, TESTS.parent)
    jobs, fails = [], 0
    if a.refuse:
        bindir = a.bin or refuse_bindir(root)
        feats = QEMU_CPUS["Haswell-noTSX"][1]
        jobs.append(("refuse", "Haswell-noTSX", "xms", 1, feats,
                     True))
    elif a.only != "dosbox":
        for cpu, (cid, feats, profs) in QEMU_CPUS.items():
            for p in profs:
                jobs.append(("%s_%s" % (cpu, p), cpu, p, cid,
                             feats, False))
    if not a.refuse and a.only != "qemu":
        for (cpu, core, hx), (cid, feats) in DOSBOX_CPUS.items():
            tag = "/".join((cpu, core, str(hx)))
            jobs.append(("dosbox", tag, "", cid, feats, False))

    def one(job):
        tag, cpu, prof, cid, feats, refuse = job
        if tag == "dosbox":
            c, core, hx = cpu.split("/")
            logs = run_dosbox("_".join((c, core, hx)), c, core,
                              hx == "1", bindir, prog, root)
        else:
            logs = run_qemu(tag, cpu, prof, a.qemu, bindir, prog,
                            root)
        return job, {n: judge(t, cid, feats, refuse)
                     for n, t in logs.items()}, logs

    with ThreadPoolExecutor(4) as pool:
        for job, res, logs in pool.map(one, jobs):
            for mode, bad in res.items():
                got = parse(logs[mode])
                name = job[1] if job[0] == "dosbox" else job[0]
                print("%-26s %-7s %-6s %s" % (
                    name, mode, "ok" if not bad else "FAIL",
                    " ".join(k for k in ALL
                             if got["runs"].get(k) == "ok")
                    or "-"))
                for b in bad:
                    print("    " + b)
                fails += bool(bad)
    print("%d of %d runs failed"
          % (fails, len(jobs) * len(RUNS)))
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
