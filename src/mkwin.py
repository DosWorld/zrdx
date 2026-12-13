"""Windows host build driver for ZRDX (invoked by src/build.bat).

Assembles OMF objects with host NASM, runs DOS Open Watcom wmake inside a
hidden DOSBox-X session using a private copy of dosbox-x.conf, packs DOS
executables and stubs with host UPX, aligns stubs, and installs into ../bin.
"""
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

SRC = Path(__file__).resolve().parent
ROOT = SRC.parent
BIN = ROOT / "bin"

PSTUBSZ = 14336
PMXSZ = 19456


def run_host(args, cwd=SRC):
    res = subprocess.run(args, cwd=cwd, capture_output=True, text=True)
    if res.stdout:
        print(res.stdout, end="")
    if res.stderr:
        print(res.stderr, end="", file=sys.stderr)
    if res.returncode != 0:
        raise RuntimeError("Command failed: " + " ".join(map(str, args)))


def hidden_startup():
    if sys.platform != "win32":
        return {}, 0
    si = subprocess.STARTUPINFO()
    si.dwFlags |= subprocess.STARTF_USESHOWWINDOW
    si.wShowWindow = 0  # SW_HIDE
    return {"startupinfo": si}, getattr(subprocess, "CREATE_NO_WINDOW", 0)


def read_pmxsz():
    text = (SRC / "makefile").read_text(encoding="ascii")
    m = re.search(r"(?m)^PMXSZ\s*=\s*(\d+)", text)
    return int(m.group(1)) if m else PMXSZ


def main():
    dosconf = Path(os.environ.get("ZRDX_DOSCONF", r"C:\DOSBox-X\dosbox-x.conf"))
    dosbox = os.environ.get("ZRDX_DOSBOX") or shutil.which("dosbox-x") or r"C:\DOSBox-X\dosbox-x.exe"
    drive_c = Path(os.environ.get("ZRDX_DRIVE_C", r"C:\dos\c"))
    drive_d = Path(os.environ.get("ZRDX_DRIVE_D", r"C:\dos\c\TOOLS"))
    nasm = shutil.which("nasm") or r"C:\NASM\nasm.exe"
    upx = shutil.which("upx") or r"C:\BIN\upx.exe"

    for label, p in (("DOSBox-X config", dosconf), ("DOSBox-X", Path(dosbox)),
                     ("Drive C", drive_c), ("Drive D", drive_d),
                     ("NASM", Path(nasm)), ("UPX", Path(upx))):
        if not p.exists():
            raise RuntimeError(label + " not found: " + str(p))

    asm_mtime = max(p.stat().st_mtime for p in SRC.glob("*.asm"))
    inc_mtime = max(p.stat().st_mtime for p in SRC.glob("*.inc"))
    src_mtime = max(asm_mtime, inc_mtime)
    for stem in ("zrdx", "zrdxpe", "zrdxpm", "zrdxrdf", "zrdxnp"):
        obj = SRC / (stem + ".obj")
        if not obj.exists() or obj.stat().st_mtime < src_mtime:
            run_host([nasm, "-O9", "-f", "obj", stem + ".asm", "-o", str(obj)])
            obj.touch()

    with tempfile.TemporaryDirectory(prefix="zrdxbld_") as tmp:
        tmp = Path(tmp)
        orig = dosconf.read_text(errors="replace")
        base = re.split(r"(?m)^\[autoexec\]\s*$", orig)[0]
        for k, v in (("core", "auto"), ("cycles", "max"), ("lfn", "true"),
                     ("lastdrive", "z")):
            base = re.sub(r"(?m)^" + re.escape(k) + r"\s*=.*$", k + " = " + v, base)
        bat = tmp / "DOBUILD.BAT"
        status = tmp / "STATUS.TXT"
        log = tmp / "BUILD.LOG"
        bat.write_bytes((
            "@echo off\r\n"
            "R:\r\n"
            "if not exist D:\\WATCOM\\BINW\\WMAKE.EXE echo NO_WMAKE > T:\\BUILD.LOG\r\n"
            "D:\\WATCOM\\BINW\\WMAKE.EXE unpacked >> T:\\BUILD.LOG\r\n"
            "if errorlevel 1 goto bad\r\n"
            "echo OK > T:\\STATUS.TXT\r\n"
            "goto end\r\n"
            ":bad\r\n"
            "echo FAIL > T:\\STATUS.TXT\r\n"
            ":end\r\n"
        ).encode("ascii"))
        auto = (
            "[autoexec]\n"
            "@echo off\n"
            f"mount -q C {drive_c}\n"
            f"mount -q D {drive_d}\n"
            f"mount -q R {SRC}\n"
            f"mount -q T {tmp}\n"
            "set WATCOM=D:\\WATCOM\n"
            "set INCLUDE=D:\\WATCOM\\H\n"
            "set EDPATH=D:\\WATCOM\\EDDAT\n"
            "set PATH=C:\\TOOLS;D:\\;D:\\WATCOM\\BINW;Z:\\;Z:\\SYSTEM;Z:\\BIN;Z:\\DOS\n"
            "call T:\\DOBUILD.BAT\n"
            "exit\n"
        )
        conf = tmp / "DOSBOX.CON"
        conf.write_bytes((base.replace("\r\n", "\n") + auto).replace("\n", "\r\n").encode("ascii", errors="ignore"))

        env = dict(os.environ, SDL_VIDEODRIVER="dummy", SDL_AUDIODRIVER="dummy")
        kw, flags = hidden_startup()
        with (tmp / "HOST.LOG").open("w") as hlog:
            subprocess.run(
                [str(dosbox), "-defaultconf", "-conf", str(conf),
                 "-nogui", "-nomenu"],
                stdout=hlog, stderr=subprocess.STDOUT, env=env,
                creationflags=flags, timeout=300, check=True, **kw
            )
        if log.exists():
            sys.stderr.write("=== BUILD.LOG ===\n" + log.read_text(errors="replace") + "\n")
        if (tmp / "ERR.LOG").exists():
            sys.stderr.write("=== ERR.LOG ===\n" + (tmp / "ERR.LOG").read_text(errors="replace") + "\n")
        sys.stderr.flush()
        if not status.exists() or status.read_text().strip() != "OK":
            for errf in sorted(SRC.glob("*.err")):
                sys.stderr.write(f"=== {errf.name} ===\n" + errf.read_text(errors="replace"))
            sys.stderr.flush()
            raise RuntimeError("DOS wmake unpacked failed")

    upx_flags = ["--8086", "--ultra-brute", "--no-lzma", "--overlay=strip"]
    pmxsz = read_pmxsz()
    align32 = SRC / "align32w.exe"
    for raw, packed, limit, dst in (
        ("zrdx0.exe", "zrdxu.exe", PSTUBSZ, "binder/stub-le.exe"),
        ("zrdxpe0.exe", "zrdxpu.exe", PSTUBSZ, "binder/stub-pe.exe"),
        ("zrdxpm0.exe", "zrdxpmu.exe", pmxsz, "binder/stub-pmx.exe"),
        ("zrdxrdf0.exe", "zrdxru.exe", PSTUBSZ, "binder/stub-rdf.exe"),
    ):
        p_out = SRC / packed
        p_out.unlink(missing_ok=True)
        run_host([upx, *upx_flags, "-o", str(p_out), str(SRC / raw)])
        run_host([str(align32), str(p_out), str(limit)])
        shutil.copy2(p_out, SRC / dst)

    for tool in (SRC / "binder/zbind.exe", SRC / "zconf.exe"):
        if b"UPX!" not in tool.read_bytes():
            run_host([upx, *upx_flags, str(tool)])

    align32.unlink(missing_ok=True)

    if "noinstall" not in sys.argv[1:]:
        BIN.mkdir(exist_ok=True)
        for src_rel, dst_name in (
            ("binder/zbind.exe", "zbind.exe"),
            ("binder/zbind32w.exe", "zbind32w.exe"),
            ("binder/stub-le.exe", "stub-le.exe"),
            ("binder/stub-pe.exe", "stub-pe.exe"),
            ("binder/stub-pmx.exe", "stub-pmx.exe"),
            ("binder/stub-rdf.exe", "stub-rdf.exe"),
            ("zconf.exe", "zconf.exe"),
            ("zconf32w.exe", "zconf32w.exe"),
            ("zrdxdpmi.exe", "zrdxdpmi.exe"),
        ):
            shutil.copy2(SRC / src_rel, BIN / dst_name)
        if "keep" not in sys.argv[1:]:
            for pat in ("*.obj", "*.err", "*.map", "*.exe", "binder/*.exe"):
                for p in SRC.glob(pat):
                    p.unlink(missing_ok=True)
    print("Build and install OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
