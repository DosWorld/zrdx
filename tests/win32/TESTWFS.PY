"""Hidden DOSBox-X integration test for ZRDX Win32/CRT
filesystem, time,
attribute, directory search, disk space, and environment/shell
exports.

Covers CreateFileW, GetFileInformationByHandle,
GetModuleFileNameA/W, FileTimeToLocalFileTime,
FileTimeToDosDateTime, GetFileAttributesW, SetFileAttributesW,
FindFirstFileW, FindNextFileW, GetDiskFreeSpaceExA, _chsize,
_wmkdir/_wrmdir/_wchdir/_wgetcwd/_wgetdcwd/_wfullpath/_wremove,
_wrename/_wstat/_wutime, _wgetenv, and system/_wsystem.

Builds TWFS.EXE with Open Watcom inside DOSBox-X, binds a
long-filename copy with the dual zbind.exe/zconf.exe (inside
DOSBox-X), deploys co-located
*.DL runtime libraries in T:\\LongApp_Folder\\, and runs both
unbound and bound images.
"""
import os
from pathlib import Path
import re
import runpy
import shutil
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
DL_LIBS = (
    "KERNEL32.DL",
    "KERNELBA.DL",
    "MSVCRT.DL",
    "UCRTBASE.DL",
    "USER32.DL",
    "NTDLL.DL",
    "ADVAPI32.DL",
    "SHELL32.DL",
)
ROOT = runpy.run_path(str(HERE.parent / "TREE.PY"))["tree_root"](
    ("zbind.exe", "zconf.exe", "zrdxdpmi.exe", "stub-pmx.exe")
    + DL_LIBS)
BIN = ROOT / "bin"


def write_crlf(path, text):
    data = text.replace("\r\n", "\n").replace("\n", "\r\n")
    path.write_bytes(data.encode("ascii"))


def hidden_startup():
    if sys.platform != "win32":
        return {}, 0
    si = subprocess.STARTUPINFO()
    si.dwFlags |= subprocess.STARTF_USESHOWWINDOW
    si.wShowWindow = 0  # SW_HIDE
    return {"startupinfo": si}, getattr(subprocess,
                                        "CREATE_NO_WINDOW", 0)


def run_host(exe, cwd, *args):
    r = subprocess.run(
        [str(exe)] + [str(a) for a in args],
        cwd=cwd,
        capture_output=True,
        text=True,
    )
    return r.returncode, r.stdout + r.stderr


def run_dosbox(dosbox, dosconf, drive_c, drive_d, tmp, bat_name,
               log_name):
    orig = dosconf.read_text(errors="replace")
    base = re.split(r"(?m)^\[autoexec\]\s*$", orig)[0]
    for k, v in (
        ("core", "auto"),
        ("cycles", "max"),
        ("lfn", "true"),
        ("lastdrive", "z"),
    ):
        base = re.sub(
            r"(?m)^" + re.escape(k) + r"\s*=.*$",
            k + " = " + v,
            base,
        )
    auto = (
        "[autoexec]\n"
        "@echo off\n"
        f"mount -q C {drive_c}\n"
        f"mount -q D {drive_d}\n"
        f"mount -q R {ROOT}\n"
        f"mount -q T {tmp}\n"
        "set WATCOM=D:\\WATCOM\n"
        "set INCLUDE=D:\\WATCOM\\H;D:\\WATCOM\\H\\NT\n"
        "set LIB=D:\\WATCOM\\LIB386\\NT;D:\\WATCOM\\LIB386\n"
        "set EDPATH=D:\\WATCOM\\EDDAT\n"
        "set PATH=C:\\TOOLS;C:\\BIN;D:\\;D:\\WATCOM\\BINW;"
        "Z:\\;Z:\\SYSTEM;Z:\\BIN;Z:\\DOS\n"
        f"call T:\\{bat_name}\n"
        "exit\n"
    )
    conf = tmp / "DOSBOX.CON"
    conf.write_bytes(
        (base.replace("\r\n", "\n") + auto)
        .replace("\n", "\r\n")
        .encode("ascii", errors="ignore")
    )

    env = dict(os.environ, SDL_VIDEODRIVER="dummy",
               SDL_AUDIODRIVER="dummy")
    kw, flags = hidden_startup()
    with (tmp / log_name).open("w") as hlog:
        subprocess.run(
            [str(dosbox), "-conf", str(conf), "-nogui",
             "-nomenu"],
            stdout=hlog,
            stderr=subprocess.STDOUT,
            env=env,
            creationflags=flags,
            timeout=300,
            check=True,
            **kw,
        )


def dump_logs(tmp, names):
    for name in names:
        p = tmp / name
        if p.exists():
            sys.stderr.write(
                f"=== {name} ===\n"
                + p.read_text(errors="replace")
                + "\n"
            )


def test_wfs(tmp):
    dosconf = Path(os.environ.get("ZRDX_DOSCONF",
                                  r"C:\DOSBox-X\dosbox-x.conf"))
    dosbox = (
        os.environ.get("ZRDX_DOSBOX")
        or shutil.which("dosbox-x")
        or r"C:\DOSBox-X\dosbox-x.exe"
    )
    drive_c = Path(os.environ.get("ZRDX_DRIVE_C", r"C:\dos\c"))
    drive_d = Path(os.environ.get("ZRDX_DRIVE_D",
                                  r"C:\dos\c\TOOLS"))

    for label, p in (
        ("DOSBox-X config", dosconf),
        ("DOSBox-X", Path(dosbox)),
        ("Drive C", drive_c),
        ("Drive D", drive_d),
    ):
        if not p.exists():
            raise RuntimeError(label + " not found: " + str(p))

    shutil.copy2(HERE / "TWFS.C", tmp / "TWFS.C")
    shutil.copy2(HERE / "TWFS.LNK", tmp / "TWFS.LNK")
    shutil.copy2(HERE / "TOPT.C", tmp / "TOPT.C")
    shutil.copy2(HERE / "TOPT.LNK", tmp / "TOPT.LNK")
    for h in ("TCHECK.H", "DOSPRINT.H"):
        shutil.copy2(HERE / h, tmp / h)

    build_bat = [
        "@echo off",
        "T:",
        "cd T:\\",
        "wcc386 -zq -s -ecc -bt=nt TWFS.C > T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wlink option quiet @TWFS.LNK >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wcc386 -zq -ox -s -ecc -fpi87 -bt=nt -fr=T:\\TOPT.ERR "
        "TOPT.C >> T:\\BUILD.LOG",
        "if exist T:\\TOPT.ERR type T:\\TOPT.ERR >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wlink @TOPT.LNK >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "echo OK > T:\\BSTATUS.TXT",
        "goto end",
        ":bad",
        "echo FAIL > T:\\BSTATUS.TXT",
        ":end",
    ]
    write_crlf(tmp / "BUILD.BAT", "\n".join(build_bat) + "\n")
    run_dosbox(dosbox, dosconf, drive_c, drive_d, tmp,
               "BUILD.BAT", "HBUILD.LOG")

    bstatus = tmp / "BSTATUS.TXT"
    if (
        not bstatus.exists()
        or bstatus.read_text(errors="replace").strip() != "OK"
        or not (tmp / "TWFS.EXE").is_file()
        or not (tmp / "TOPT.EXE").is_file()
    ):
        dump_logs(tmp, ("BUILD.LOG", "HBUILD.LOG"))
        raise RuntimeError("DOSBox-X BUILD.BAT failed")

    appdir = tmp / "LongApp_Folder"
    appdir.mkdir()
    shutil.copy2(tmp / "TWFS.EXE", appdir / "TWFS.EXE")
    shutil.copy2(tmp / "TOPT.EXE", appdir / "TOPT.EXE")
    for name in DL_LIBS:
        shutil.copy2(BIN / name, appdir / name)

    run_bat = [
        "@echo off",
        "T:",
        "cd T:\\LongApp_Folder",
        "R:\\bin\\zbind.exe -c -y TWFS.EXE TWFSBND.EXE > "
        "T:\\BIND.LOG",
        "R:\\bin\\zconf.exe /B0 TWFSBND.EXE >> T:\\BIND.LOG",
        "R:\\bin\\zbind.exe -c -y TOPT.EXE TOPTBND.EXE >> "
        "T:\\BIND.LOG",
        "R:\\bin\\zconf.exe /B0 TOPTBND.EXE >> T:\\BIND.LOG",
        "R:\\bin\\zrdxdpmi.exe TWFS.EXE > T:\\RUN1.LOG",
        "if errorlevel 1 echo NAT FAIL > T:\\RESULT.LOG",
        "if not errorlevel 1 echo NAT OK > T:\\RESULT.LOG",
        "TWFSBND.EXE > T:\\RUN2.LOG",
        "if errorlevel 1 echo PMX FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo PMX OK >> T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe TOPT.EXE > T:\\OPT1.LOG",
        "if errorlevel 1 echo OPT_NAT FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo OPT_NAT OK >> T:\\RESULT.LOG",
        "TOPTBND.EXE > T:\\OPT2.LOG",
        "if errorlevel 1 echo OPT_PMX FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo OPT_PMX OK >> T:\\RESULT.LOG",
        "cd T:\\",
        "echo OK > T:\\RSTATUS.TXT",
    ]
    write_crlf(tmp / "RUN.BAT", "\n".join(run_bat) + "\n")
    run_dosbox(dosbox, dosconf, drive_c, drive_d, tmp, "RUN.BAT",
               "HRUN.LOG")

    for bnd in ("TWFSBND.EXE", "TOPTBND.EXE"):
        if not (appdir / bnd).is_file():
            dump_logs(tmp, ("BIND.LOG", "HRUN.LOG"))
            raise RuntimeError("zbind did not make " + bnd)

    rstatus = tmp / "RSTATUS.TXT"
    if (not rstatus.exists()
            or rstatus.read_text(errors="replace").strip()
            != "OK"):
        dump_logs(tmp, ("RESULT.LOG", "RUN1.LOG", "RUN2.LOG",
                        "OPT1.LOG", "OPT2.LOG", "HRUN.LOG"))
        raise RuntimeError("DOSBox-X RUN.BAT failed")

    res = (tmp / "RESULT.LOG").read_text(errors="replace")
    if "FAIL" in res:
        dump_logs(tmp, ("RESULT.LOG", "RUN1.LOG", "RUN2.LOG",
                        "OPT1.LOG", "OPT2.LOG", "HRUN.LOG"))
    assert "FAIL" not in res, res
    for tag in ("NAT OK", "PMX OK", "OPT_NAT OK", "OPT_PMX OK"):
        assert tag in res, (tag, res)

    run1 = (tmp / "RUN1.LOG").read_text(errors="replace")
    run2 = (tmp / "RUN2.LOG").read_text(errors="replace")
    for name, text in (("RUN1.LOG", run1), ("RUN2.LOG", run2)):
        if "WFS: ok" not in text or "WFS: fail" in text:
            dump_logs(tmp,
                      ("RESULT.LOG", "RUN1.LOG", "RUN2.LOG",
                       "HRUN.LOG"))
        assert "WFS: ok" in text, (name, text)
        assert "WFS: fail" not in text, (name, text)

    opt1 = (tmp / "OPT1.LOG").read_text(errors="replace")
    opt2 = (tmp / "OPT2.LOG").read_text(errors="replace")
    for name, text in (("OPT1.LOG", opt1), ("OPT2.LOG", opt2)):
        if ("OPT: ok" not in text or "OPT: fail" in text
                or "UCRT_IOB_OK" not in text):
            dump_logs(tmp,
                      ("RESULT.LOG", "OPT1.LOG", "OPT2.LOG",
                       "HRUN.LOG"))
        assert "OPT: ok" in text, (name, text)
        assert "OPT: fail" not in text, (name, text)
        assert "UCRT_IOB_OK" in text, (name, text)
        for line in text.splitlines():
            if line.startswith("BENCH("):
                print(f"[{name}] {line.strip()}")

    assert "longapp_folder\\twfs.exe" in run1.lower(), run1
    assert "longapp_folder\\twfsbnd.exe" in run2.lower(), run2


def main():
    for name in ("TWFS.C", "TWFS.LNK", "TOPT.C", "TOPT.LNK"):
        if not (HERE / name).is_file():
            raise RuntimeError(
                "missing test file: " + str(HERE / name))

    with tempfile.TemporaryDirectory(prefix="zrdxwfs_") as tmp:
        test_wfs(Path(tmp))
    print("wfs OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
