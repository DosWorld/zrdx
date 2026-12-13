"""Build the bootable 1.44 MB FreeDOS FAT12 floppy seed
(assets/FD14.IMG) from the big FreeDOS hard disk seed.

The blank floppy is formatted and made bootable by FreeDOS
itself (FORMAT, SYS) inside QEMU, then the XMS/VCPI drivers
and DOSLFN (with its Unicode table) are copied to its root.
"""
import argparse
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[2]
CFG = runpy.run_path(str(ROOT / "tests/dpmi/ZRCFG.PY"))
Fat16 = runpy.run_path(str(ROOT
                           / "tests/dpmi/FAT16.PY"))["Fat16"]
BIN = "C:" + chr(92) + "FREEDOS" + chr(92) + "BIN" + chr(92)
FILES = ("HIMEMX.EXE", "JEMMEX.EXE", "DOSLFN.COM",
         "CP437UNI.TBL")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--qemu", required=True, type=Path)
    parser.add_argument("--image", type=Path,
                        default=os.environ.get("ZRDX_DISK"),
                        help="big FreeDOS hard disk seed "
                             "(default $ZRDX_DISK)")
    parser.add_argument("--work", required=True, type=Path)
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("--timeout", type=int, default=180)
    args = parser.parse_args()
    if args.image is None:
        raise ValueError("give --image or set ZRDX_DISK")
    work = args.work.resolve()
    CFG["check_scratch"](work)
    work.mkdir(parents=True, exist_ok=True)
    disk, floppy = work / "SEED.IMG", work / "FD14.IMG"
    shutil.copyfile(args.image, disk)
    floppy.write_bytes(bytes(1474560))
    subprocess.run([shutil.which("nasm"), "-f", "bin",
                    str(ROOT / "tests/dpmi/QEXIT.ASM"),
                    "-o", str(work / "QEXIT.COM")], check=True)
    volume = Fat16(disk, writable=True)
    volume.put_root("QEXIT.COM",
                    (work / "QEXIT.COM").read_bytes())
    config = ["DOS=LOW", "FILES=40", "BUFFERS=20",
              "SHELL=C:" + chr(92) + "COMMAND.COM C:" + chr(92)
              + " /E:1024 /P=C:" + chr(92) + "FDAUTO.BAT"]
    batch = ["@echo off", "C:", "cd " + chr(92),
             "echo.|" + BIN + "FORMAT.EXE A: /F:1440 /U /Q "
             "/V:ZRDXBOOT > FMT.LOG",
             BIN + "SYS.COM C: A: > SYS.LOG"]
    batch += ["copy " + BIN + name + " A:" + chr(92) + " > CP"
              + str(n) + ".LOG" for n, name in enumerate(FILES)]
    batch += ["dir A: > DIR.LOG", "echo OK > QDONE.LOG",
              "QEXIT.COM"]
    for name, lines in (("FDCONFIG.SYS", config),
                        ("FDAUTO.BAT", batch)):
        volume.put_root(name, ("\r\n".join(lines)
                               + "\r\n").encode("ascii"))
    volume.file.close()
    command = [str(args.qemu), "-machine", "pc", "-accel",
               "tcg", "-cpu", "pentium", "-m", "32",
               "-display", "none",
               "-serial", "none", "-monitor", "none",
               "-drive", "file=" + str(disk) + ",format=raw,"
               "if=ide", "-drive", "file=" + str(floppy)
               + ",format=raw,if=floppy", "-boot", "c",
               "-no-reboot", "-device",
               "isa-debug-exit,iobase=0xf4,iosize=0x04"]
    status = subprocess.run(command, timeout=args.timeout,
                            stdin=subprocess.DEVNULL).returncode
    volume = Fat16(disk)
    for name in ("FMT", "SYS", "CP0", "CP1", "CP2", "CP3",
                 "DIR"):
        try:
            text = volume.get(name + ".LOG").decode("ascii",
                errors="replace")
        except FileNotFoundError:
            text = "missing"
        (work / (name + ".TXT")).write_text(text)
    if status != 1 or volume.get("QDONE.LOG").strip() != b"OK":
        raise RuntimeError("floppy build did not complete; see "
                           + str(work))
    args.out.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(floppy, args.out)
    print("wrote", args.out)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, RuntimeError,
            subprocess.SubprocessError) as exc:
        print("ERROR:", exc, file=sys.stderr)
        sys.exit(1)
