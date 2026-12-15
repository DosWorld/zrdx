"""Host build of the dual (Win32 + DOS) tools with MinGW-w64.

Builds the unbound PE32 images ZBIND0.EXE, ZCONF0.EXE and
ALIGN0.EXE in this directory (flags: docs/DL.MD, Pattern 1).
They import only KERNEL32 and MSVCRT.  The makefile binds them
with stub-pmx.exe into zbind.exe, zconf.exe and aligner.exe.
"""
import os
from pathlib import Path
import shutil
import subprocess
import sys

SRC = Path(__file__).resolve().parent
CC = os.environ.get("ZRDX_MINGW", "i686-w64-mingw32-gcc")
FLAGS = ["-O2", "-march=i586", "-fno-math-errno",
         "-D__USE_MINGW_ANSI_STDIO=0", "-mcrtdll=msvcrt-os",
         "-static-libgcc", "-Wl,--dynamicbase", "-Wl,-s",
         "-Wl,--no-insert-timestamp"]
TOOLS = (
    ("ZBIND0.EXE", ("binder/zbind.c", "zcfg.c")),
    ("ZCONF0.EXE", ("zconf.c", "zcfg.c")),
    ("ALIGN0.EXE", ("aligner/aligner.c",)),
)


def main():
    if shutil.which(CC) is None:
        print("MinGW-w64 compiler not found: " + CC,
              file=sys.stderr)
        return 1
    for out, srcs in TOOLS:
        cmd = [CC] + FLAGS + ["-o", out] + list(srcs)
        if subprocess.run(cmd, cwd=SRC).returncode != 0:
            return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
