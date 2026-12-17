"""Hidden DOSBox-X test of MoveFileExW, GetTempPathW,
GetTempFileNameW, _wopen/_O_TEMPORARY and the fopen hints D, S,
T. It also runs ZRDXDPMI on PEs under the CauseWay-extended wmake
(direct and through "command /c") and under resident HDPMI32:
the exit code passes through, no register dump appears, a
non-PE program on a foreign DPMI host gets the clear error.
Faulting clients (a PE with CLTS, a native COM with UD2) end with
an error level; the root survives, no hang. A hook that
clears the EXEC stack guard word of the root (OVFHOOK.COM)
must give the "EXEC stack overflow" text and level 1.

Builds the win32/ *.DL from the sources (not bin/) on the host
(win32/BUILD.PY), builds TTMP.EXE inside DOSBox-X and runs it
under ZRDXDPMI. With
ZRDX_SCRATCH set the work directory is ZRDX_SCRATCH/ttmp and the
rebuilt libraries stay there.
"""
import importlib.machinery
import importlib.util
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile


HERE = Path(__file__).resolve().parent
_spec = importlib.util.spec_from_loader(
    "testwfs", importlib.machinery.SourceFileLoader(
        "testwfs", str(HERE / "TESTWFS.PY")))
wfs = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(wfs)
ROOT, dump_logs = wfs.ROOT, wfs.dump_logs
run_dosbox, write_crlf = wfs.run_dosbox, wfs.write_crlf
WIN32 = ROOT / "win32"
LOGS = ("BUILD.LOG", "HBUILD.LOG", "RUN1.LOG", "HRUN.LOG")
WLOGS = ("WRES.LOG", "W0.LOG", "W1.LOG", "W2.LOG", "H1.LOG",
         "H2.LOG", "H3.LOG", "F0.LOG", "F1.LOG", "F2.LOG",
         "F3.LOG", "G1.LOG")
DUMP = re.compile(r"[0-9A-F]{8} [0-9A-F]{8} [0-9A-F]{8}")
HDPMI = r"C:\HX\BIN\HDPMI32.EXE"
WMAKE = r"D:\WATCOM\BINW\WMAKE.EXE -h "
ZR = r"R:\bin\zrdxdpmi.exe "
MAKEFILE = (
    "w0: .SYMBOLIC\n\t" + ZR + "TTMP.EXE\n"
    "w1: .SYMBOLIC\n\tcommand /c " + ZR + "TTMP.EXE\n"
    "w2: .SYMBOLIC\n\t" + ZR + "T1.EXE\n"
    "w3: .SYMBOLIC\n\t" + ZR + "FCH32.COM\n"
    "w4: .SYMBOLIC\n\tcommand /c " + ZR + "FCH32.COM\n")
# (name, command, expected errorlevel: -1 = any nonzero)
WMAKE_RUNS = (
    ("W0", WMAKE + "w0", 0),
    ("W1", WMAKE + "w1", 0),
    ("W2", WMAKE + "w2", -1),
    ("F2", WMAKE + "w3", -1),
    ("F3", WMAKE + "w4", None))
HDPMI_RUNS = (
    ("H1", ZR + "T1.EXE", 5),
    ("H2", ZR + "TTMP.EXE", 0),
    ("H3", ZR + "NOTPE.COM", 255))
# OVFHOOK.COM smashes the EXEC stack guard of the root (B33)
GUARD_RUNS = (
    ("G1", ZR + "OVF.EXE", 1),)
FAULT_RUNS = (
    ("F0", ZR + "TFLT.EXE", -1),
    ("F1", ZR + "FCH32.COM", 255))


def check_level(name, cmd, level):
    """Batch lines: run cmd to NAME.LOG, log NAME OK on level."""
    if level is None:
        return [f"{cmd} > T:\\{name}.LOG"]
    if level == 0:
        cond = "if not errorlevel 1"
    elif level < 0:
        cond = "if errorlevel 1"
    elif level == 255:
        cond = "if errorlevel 255"
    else:
        cond = (f"if errorlevel {level} "
                f"if not errorlevel {level + 1}")
    return [f"{cmd} > T:\\{name}.LOG",
            f"{cond} echo {name} OK >> T:\\WRES.LOG"]


def env_path(name, default):
    p = Path(os.environ.get(name, default))
    if not p.exists():
        raise RuntimeError(name + " not found: " + str(p))
    return p


def build_dlls(tmp, args):
    shutil.copytree(WIN32, tmp / "win32")
    subprocess.run([sys.executable, "-I",
                    str(WIN32 / "BUILD.PY"),
                    "-o", str(tmp / "win32")], check=True)
    shutil.copytree(ROOT / "sdk", tmp / "sdk")
    shutil.copy2(HERE / "TTMP.C", tmp / "win32" / "TTMP.C")
    shutil.copy2(HERE / "TTMP.LNK", tmp / "win32" / "TTMP.LNK")
    for h in ("TCHECK.H", "DOSPRINT.H"):
        shutil.copy2(HERE / h, tmp / "win32" / h)
    shutil.copy2(HERE / "T1.C", tmp / "win32" / "T1.C")
    shutil.copy2(HERE / "TFLT.C", tmp / "win32" / "TFLT.C")
    bat = [
        "@echo off",
        "T:",
        "cd T:\\win32",
        "wcc386 -zq -s -ecc -bt=nt TTMP.C > T:\\BUILD.LOG",
        "wlink option quiet @TTMP.LNK >> T:\\BUILD.LOG",
        "wcc386 -zq -s -ecc -bt=nt T1.C >> T:\\BUILD.LOG",
        "wlink system nt name T1.EXE file T1.OBJ option "
        "start=_mainCRTStartup option nodefaultlibs >> "
        "T:\\BUILD.LOG",
        "wcc386 -zq -s -ecc -bt=nt TFLT.C >> T:\\BUILD.LOG",
        "wlink system nt name TFLT.EXE file TFLT.OBJ option "
        "start=_mainCRTStartup option nodefaultlibs >> "
        "T:\\BUILD.LOG",
        "echo OK > T:\\BSTATUS.TXT",
    ]
    write_crlf(tmp / "BUILD.BAT", "\n".join(bat) + "\n")
    run_dosbox(*args, "BUILD.BAT", "HBUILD.LOG")
    w = tmp / "win32"
    need = ("KERNEL32.DL", "MSVCRT.DL", "UCRTBASE.DL",
            "TTMP.EXE",
            "T1.EXE", "TFLT.EXE")
    log = (tmp / "BUILD.LOG").read_text(errors="replace")
    ok = (tmp / "BSTATUS.TXT").exists() and all(
        (w / n).is_file() for n in need) and "Error" not in log
    if not ok:
        dump_logs(tmp, LOGS)
        raise RuntimeError("build failed")


def test_tmp(tmp):
    args = (
        env_path("ZRDX_DOSBOX", shutil.which("dosbox-x") or ""),
        env_path("ZRDX_DOSCONF", r"C:\DOSBox-X\dosbox-x.conf"),
        env_path("ZRDX_DRIVE_C", r"C:\dos\c"),
        env_path("ZRDX_DRIVE_D", r"C:\dos\c\TOOLS"),
        tmp,
    )
    build_dlls(tmp, args)
    rt = tmp / "RT"
    rt.mkdir()
    (tmp / "U").mkdir()
    write_crlf(rt / "MAKEFILE", MAKEFILE)
    subprocess.run([shutil.which("nasm"), "-DFATAL=1",
                    "-DCLIENT32=1", "-f", "bin",
                    str(HERE / "../dpmi/OWNCHLD.ASM"), "-o",
                    str(rt / "FCH32.COM")], check=True)
    subprocess.run([shutil.which("nasm"), "-f", "bin",
                    str(HERE / "OVFHOOK.ASM"), "-o",
                    str(rt / "OVFHOOK.COM")], check=True)
    (rt / "NOTPE.COM").write_bytes(b"\xb8\x00\x4c\xcd\x21")
    for f in (tmp / "win32").glob("*"):
        if f.suffix.upper() in (".DL", ".EXE"):
            shutil.copy2(f, rt / f.name)
    shutil.copy2(rt / "T1.EXE", rt / "OVF.EXE")
    run = [
        "@echo off",
        "T:",
        f"mount -q U {tmp / 'U'}",
        "cd T:\\RT",
        "R:\\bin\\zrdxdpmi.exe TTMP.EXE > T:\\RUN1.LOG",
        "if errorlevel 1 echo TTMP FAIL > T:\\RESULT.LOG",
        "if not errorlevel 1 echo TTMP OK > T:\\RESULT.LOG",
    ]
    for item in WMAKE_RUNS:
        run += check_level(*item)
    for item in FAULT_RUNS:
        run += check_level(*item)
    run.append("OVFHOOK.COM")
    for item in GUARD_RUNS:
        run += check_level(*item)
    run.append(HDPMI + " -r")
    for item in HDPMI_RUNS:
        run += check_level(*item)
    run += ["cd T:\\", "echo OK > T:\\RSTATUS.TXT"]
    write_crlf(tmp / "RUN.BAT", "\n".join(run) + "\n")
    run_dosbox(*args, "RUN.BAT", "HRUN.LOG")
    res = (tmp / "RESULT.LOG").read_text(errors="replace")
    out = (tmp / "RUN1.LOG").read_text(errors="replace")
    if "TTMP OK" not in res or "TMP: ok" not in out:
        dump_logs(tmp, LOGS + ("RESULT.LOG",))
    assert "TTMP OK" in res, res
    assert "TMP: ok" in out and "TMP: fail" not in out, out
    print(out.strip())
    check_hosts(tmp)


def check_hosts(tmp):
    """Results of the wmake and HDPMI32 runs (task 86)."""
    names = [n for n, _, _ in WMAKE_RUNS + HDPMI_RUNS]
    names += [n for n, _, _ in FAULT_RUNS + GUARD_RUNS]
    res = (tmp / "WRES.LOG").read_text(errors="replace") \
        if (tmp / "WRES.LOG").exists() else ""
    logs = {n: (tmp / (n + ".LOG")).read_text(errors="replace")
            for n in names if (tmp / (n + ".LOG")).exists()}
    bad = [n for n in names
           if n + " OK" not in res and n != "F3"]
    bad += [n for n, text in logs.items() if DUMP.search(text)]
    bad += [n + " text" for n in ("F0",)
            if "Unhandled exception" not in logs.get(n, "")]
    bad += [n for n in ("W0", "W1", "H2")
            if "TMP: ok" not in logs.get(n, "")]
    if "EXEC stack overflow" not in logs.get("G1", ""):
        bad.append("G1 message")
    if "only a PE" not in logs.get("H3", ""):
        bad.append("H3 message")
    if bad:
        dump_logs(tmp, WLOGS)
    assert not bad, "host runs failed: " + " ".join(bad)
    print("wmake and HDPMI32 runs OK: " + " ".join(names))


def main():
    scratch = os.environ.get("ZRDX_SCRATCH")
    if scratch:
        work = Path(scratch) / "ttmp"
        shutil.rmtree(work, ignore_errors=True)
        work.mkdir(parents=True)
        test_tmp(work)
    else:
        with tempfile.TemporaryDirectory(prefix="zrdxtmp_") as t:
            test_tmp(Path(t))
    print("tmp OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
