"""Disk setup shared by the QEMU runners: boot floppy copy
(drivers, shell, FDCONFIG.SYS) plus a fresh blank FAT16 test
disk that receives fixtures and FDAUTO.BAT.
"""
import hashlib
from pathlib import Path
import runpy
import shutil

HERE = Path(__file__).resolve().parent
Fat16 = runpy.run_path(str(HERE / "FAT16.PY"))["Fat16"]
DISK_MB = 200
SHELL = ("SHELL=A:" + chr(92) + "COMMAND.COM A:" + chr(92)
         + " /E:1024 /P=C:" + chr(92) + "FDAUTO.BAT")
DRIVERS = {"raw": None, "xms": ("HIMEMX.EXE", ""),
           "vcpi": ("JEMMEX.EXE",
                    " NOEMS X=TEST NOVME NOINVLPG")}


def prepare(seed, work, profile, head):
    """Copy the boot floppy seed, write its FDCONFIG.SYS and
    create the blank test disk.  Returns (test volume, inputs,
    QEMU drive arguments).
    """
    boot, disk = work / "BOOT.IMG", work / "TEST.IMG"
    if boot.resolve() == Path(seed).resolve():
        raise ValueError("cannot overwrite source image")
    shutil.copyfile(seed, boot)
    floppy = Fat16(boot, writable=True)
    config = list(head)
    inputs = {}
    if DRIVERS[profile]:
        name, options = DRIVERS[profile]
        config += ["DEVICE=A:" + chr(92) + name + options]
        inputs[name] = hashlib.sha256(
            floppy.get(name)).hexdigest()
    config += [SHELL]
    floppy.put_root("FDCONFIG.SYS",
                    ("\r\n".join(config)
                     + "\r\n").encode("ascii"))
    for name in ("KERNEL.SYS", "COMMAND.COM"):
        inputs[name] = hashlib.sha256(
            floppy.get(name)).hexdigest()
    floppy.file.close()
    drives = ["-drive", "file=" + str(boot)
              + ",format=raw,if=floppy", "-drive",
              "file=" + str(disk) + ",format=raw,if=ide",
              "-boot", "a"]
    return Fat16.create(disk, DISK_MB), inputs, drives
