"""CR, HLT, PAE, IsProcessorFeaturePresent and x87 error test
(tasks 138-140): TFPU.C on QEMU CPUs (RAW, XMS, VCPI), with
HDPMI32 as the host and on DOSBox-X (which raises no x87
errors). The runner code is that of TESTSIM.PY. Options:

  --bin DIR   binaries to test (default: bin/ of ZRDX_TREE or
              of this tree); --expect-fail: old binaries must
              fail (exit 0 when something fails)
  --qemu EXE  QEMU binary
  --only X    "qemu" or "dosbox"
  --hdpmi32 F HDPMI32.EXE (default: the HX folder of this
              machine; the test is skipped without it)
  --work DIR  work folder (default: new one in ZRDX_SCRATCH)

Exit status 0 = all passed.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import runpy
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
SIM = runpy.run_path(str(HERE / "TESTSIM.PY"))
HDPMI = str(Path(os.environ.get(
    "ZRDX_DRIVE_C", "/Users/admin/dosbox-x/C"))
    / "HX/BIN/HDPMI32.EXE")
X87 = ("ie", "de", "ze", "oe", "ue", "pe")
# QEMU -cpu, backends, SSE state, CR4 to set before the start
QEMU_CPUS = (
    ("486", ("raw", "xms", "vcpi"), 0, ""),
    ("pentium", ("raw",), 0, ""),
    ("pentium3", ("raw", "xms", "vcpi"), 1, ""),
    ("Haswell-noTSX", ("raw", "xms", "vcpi"), 1, "P"),
    ("max", ("raw", "xms"), 1, "S"),
)
DOSBOX = (("486", 0), ("pentium", 0), ("pentium_iii", 1))


def runs_for(mode, pae, hd=False, only=None):
    """(log name, command) list of one machine."""
    def r(name, arg):
        return (name, "ZRDXDPMI TFPU.EXE %s %s" % (arg, mode))
    out = [("hd", "HDPMI32.EXE -r")] if hd else []
    if only:
        return tuple(out) + tuple(r(n, n) for n in only)
    if pae:
        out.append(("pset", "TCRP.COM " + pae))
    out += [r("cr", "cr"), r("pae", "pae")]
    if pae:
        out += [("pset2", "TCRP.COM " + pae), r("pae2", "pae")]
    # sig and ts load an error back into the FPU and QEMU then
    # ignores later errors until it is reset (the busy latch):
    # last. cont does the same: a machine of its own.
    seq = ["pf", "x87", "die", "exit"]
    if not hd:
        seq.append("kill")
    seq += ["ok", "nest"]
    out += [r(n, n) for n in seq]
    # bound with stub-pmx.exe: the host is the one in the stub
    out += [("bind", "ZBIND -c -y TFPU.EXE TFPUB.EXE"),
            ("bcr", "TFPUB.EXE cr " + mode),
            ("bx87", "TFPUB.EXE x3 " + mode)]
    out += [r(n, n) for n in ("sig", "ts", "res")]
    return tuple(out)


def tests(text):
    got = {}
    for line in text.replace("\r", "").splitlines():
        w = line.split()
        if len(w) >= 3 and w[0] == "T":
            got[w[1]] = w[2]
    return got, "DONE fails=0" in text


def expect(name, mode, sse, hd):
    """test -> result of one run."""
    err = mode[1] == "e"
    one = {"cr": ("crn", "cr3", "cr3w", "hlt", "gp_edge"),
           "bcr": ("crn", "cr3", "cr3w", "hlt", "gp_edge"),
           "pae": ("pae",), "pae2": ("pae",),
           "pf": ("pf", "pitif", "sysinfo"), "ts": ("x87_ts",),
           "res": ("x87_res",), "sig": ("x87_sig",),
           "cont": ("x87_cont",), "ok": ("x87_ok",)}
    if name in one:
        return {t: "ok" for t in one[name]
                if not (hd and t in ("cr3w", "gp_edge"))}
    if name == "x87":
        d = {"x87_" + t: "ok" for t in X87}
        d["x87_xmm"] = "ok" if sse else "skip"
        d["x87_sf"] = "ok|skip"
        return d
    if name == "bx87":
        return {"x87_ze": "ok"}
    if name == "nest":
        return {"x87_ze": "ok", "x87_nest": "ok"}
    return {}


def judge(name, text, mode, sse, cpu, hd):
    got, done = tests(text)
    bad = []
    if name == "die":
        want = "T x87_die ok" if mode[1] == "n" else \
            "Unhandled exception C000008E"
        return [] if want in text else ["die: " + want]
    if name == "exit":
        return [] if "T x87_exit start" in text else ["exit"]
    if name == "kill":
        return [] if "T x87_kill start" in text else ["kill"]
    want = expect(name, mode, sse, hd)
    if name in ("pae", "pae2") and cpu == "486":
        return []
    for t, v in want.items():
        if got.get(t) not in v.split("|"):
            bad.append("%s: %s" % (t, got.get(t)))
    if want and not done:
        bad.append("no DONE fails=0")
    return bad


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--bin", type=Path)
    ap.add_argument("--expect-fail", action="store_true")
    ap.add_argument("--qemu", type=Path,
                    default=Path(SIM["QEMU"]))
    ap.add_argument("--only", choices=("qemu", "dosbox"))
    ap.add_argument("--hdpmi32", type=Path, default=Path(HDPMI))
    ap.add_argument("--only-tag", help="machines with this text")
    ap.add_argument("--timeout", type=int, default=400)
    ap.add_argument("--work", type=Path)
    a = ap.parse_args()
    root = a.work or Path(tempfile.mkdtemp(
        prefix="tfpu_", dir=os.environ.get("ZRDX_SCRATCH")))
    root.mkdir(parents=True, exist_ok=True)
    bindir = a.bin or SIM["TREE"](SIM["BINS"]) / "bin"
    prog = SIM["build_prog"](root, HERE.parent.parent, "TFPU")
    crp = root / "TCRP.COM"
    subprocess.run(["nasm", "-f", "bin", str(HERE / "TCRP.ASM"),
                    "-o", str(crp)], check=True)
    jobs, cont = [], ("pentium3_raw", "Haswell-noTSX_xms")
    if a.only != "dosbox":
        for cpu, profs, sse, pae in QEMU_CPUS:
            for p in profs:
                jobs.append(("%s_%s" % (cpu, p), cpu, p, sse,
                             pae if p != "vcpi" else "", False))
                if jobs[-1][0] in cont:
                    jobs.append(("cont_" + jobs[-1][0], cpu, p,
                                 sse, "", False))
        if a.hdpmi32.exists():
            jobs.append(("hdpmi", "Haswell-noTSX", "xms", 1, "",
                         True))
    if a.only != "qemu":
        for cpu, sse in DOSBOX:
            jobs.append(("dosbox_" + cpu, cpu, "", sse, "None",
                         False))

    if a.only_tag:
        jobs = [j for j in jobs if a.only_tag in j[0]]

    def one(job):
        tag, cpu, prof, sse, pae, hd = job
        extra = [crp] + ([a.hdpmi32] if hd else [])
        if pae == "None":
            mode = "zn"
            runs = runs_for(mode, "")
            logs = SIM["run_dosbox"](tag, cpu, "auto", False,
                                     bindir, prog, root, runs,
                                     extra)
        else:
            mode = ("h" if hd else "z") + "e"
            runs = runs_for(mode, pae, hd,
                            ("cont",) if tag[:5] == "cont_"
                            else None)
            logs = SIM["run_qemu"](tag, cpu, prof, a.qemu,
                                   bindir, prog, root, runs,
                                   extra, a.timeout)
        skip = ("hd", "pset", "pset2", "bind")
        res = {n: judge(n, logs.get(n, ""), mode, sse, cpu, hd)
               for n, _ in runs if n not in skip}
        return job, res

    fails = 0
    with ThreadPoolExecutor(3) as pool:
        for job, res in pool.map(one, jobs):
            bad = {n: b for n, b in res.items() if b}
            print("%-24s %s" % (job[0], "ok" if not bad
                                else "FAIL"))
            for n, b in bad.items():
                print("    %s: %s" % (n, "; ".join(b)))
            fails += bool(bad)
    print("%d of %d machines failed" % (fails, len(jobs)))
    if a.expect_fail:
        return 0 if fails else 1
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
