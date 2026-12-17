"""Builds the Win32 DLLs of the ZRDX PE service on the host.

Usage: python3 BUILD.PY [-o OUTDIR] [--trace]

Needs MinGW-w64 (i686-w64-mingw32-gcc, set MINGW_PREFIX for
another prefix) and nasm on PATH. OUTDIR (default: this
directory) receives the 8 libraries as *.DL; --trace compiles
the W32T tracing in. The export lists are the .DEF files;
MSVCRT exports CRTCOM.DEF, UCRTBASE adds UCRTBASE.DEF to it.
They are linked as *.DLL in a temporary folder, because ld
takes the internal DLL name from the output name and later
libraries import KERNEL32.DLL; the copies get the name .DL.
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
CC = os.environ.get("MINGW_PREFIX", "i686-w64-mingw32-") + "gcc"

CFLAGS = ["-std=gnu89", "-O2", "-march=i386", "-mtune=i586",
          "-ffreestanding", "-Wall", "-Wno-array-bounds",
          "-fno-stack-protector", "-mno-stack-arg-probe",
          "-fno-strict-aliasing",
          "-fno-asynchronous-unwind-tables",
          "-fno-ident", "-fno-delete-null-pointer-checks",
          "-I" + str(HERE.parent / "sdk")]
LDFLAGS = ["-shared", "-nostdlib", "-Wl,-s", "-Wl,--dynamicbase",
           "-Wl,--enable-stdcall-fixup",
           "-Wl,--no-insert-timestamp",
           "-Wl,--disable-auto-image-base"]

K32 = "KERNEL32 K32FILE K32MEM K32OBJ K32STR K32ENV K32TIME " \
      "K32PROC K32HEAP K32TLS K32TEB K32EXC K32FS " \
      "K32FIND K32CP " \
      "K32TXT K32CON"
CRT = "CRTMAIN CRTMEM CRTIO CRTFILE CRTFLT CRTFMT CRTCONV " \
      "CRTSCAN CRTSTR CRTCTYP CRTLIB CRTTIME CRTSIG CRTWCS " \
      "CRTWFMT CRTWSCN CRTMATH CRTWFS"

# name, C sources, ASM sources, .DEF files, entry point
DLLS = (
    ("KERNEL32", K32, "K32EXA MEMSTR", "KERNEL32",
     "_W32Main@12"),
    ("USER32", "USER32 U32FMT U32MISC", "", "USER32", None),
    ("NTDLL", "NTDLL", "MEMSTR", "NTDLL", None),
    ("ADVAPI32", "ADVAPI32", "", "ADVAPI32", None),
    ("SHELL32", "SHELL32", "", "SHELL32", None),
    ("MSVCRT", CRT, "CRTM CRTJMP MEMSTR", "CRTCOM",
     "_CrtMain@12"),
    ("UCRTBASE", CRT + " CRTUCRT", "CRTM CRTJMP MEMSTR",
     "CRTCOM UCRTBASE", "_CrtMain@12"),
)


def run(args):
    r = subprocess.run(args, capture_output=True, text=True)
    sys.stderr.write(r.stdout + r.stderr)
    if r.returncode:
        raise SystemExit("failed: " + " ".join(map(str, args)))


def compile_one(job):
    src, obj, flags = job
    if src.suffix.upper() == ".ASM":
        run(["nasm", "-f", "win32", str(src), "-o", str(obj)])
    else:
        run([CC, "-c"] + CFLAGS + flags
            + ["-x", "c", str(src), "-o", str(obj)])


def merged_def(names, path):
    """EXPORTS of all the named .DEF files in one file."""
    lines = ["EXPORTS"]
    for n in names.split():
        text = (HERE / (n + ".DEF")).read_text().replace("\r",
                                                         "")
        lines += text.split("\n")[1:]
    path.write_text("\n".join(lines))
    return path


def build(out, trace):
    flags = ["-DW32TRACE"] if trace else []
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        jobs = {}
        for _, csrc, asrc, _, _ in DLLS:
            for stem in csrc.split():
                jobs[stem] = HERE / (stem + ".C")
            for stem in asrc.split():
                jobs[stem] = HERE / (stem + ".ASM")
        with ThreadPoolExecutor() as pool:
            list(pool.map(compile_one, [
                (s, tmp / (n + ".o"),
                 flags) for n, s in jobs.items()]))
        for name, csrc, asrc, defs, entry in DLLS:
            objs = [str(tmp / (s + ".o"))
                    for s in (csrc + " " + asrc).split()]
            dll = tmp / (name + ".DLL")
            # no entry point: the DLL has no initialisation
            entry = "-Wl,--entry," + (entry or "0")
            imp = ([] if name == "KERNEL32"
                   else [str(tmp / "KERNEL32.DLL")])
            run([CC] + LDFLAGS + [entry, "-o", str(dll),
                                  str(merged_def(defs,
                                                 tmp / "x.def"))]
                + objs + imp + ["-lgcc"])
            shutil.copyfile(dll, out / (name + ".DL"))
    runpy.run_path(str(HERE / "GENFWD.PY"))["build"](
        HERE / "KERNEL32.DEF", out / "KERNELBA.DL",
        "KERNELBASE.DLL")


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("-o", "--out", type=Path, default=HERE)
    ap.add_argument("--trace", action="store_true")
    args = ap.parse_args()
    build(args.out.resolve(), args.trace)
    return 0


if __name__ == "__main__":
    sys.exit(main())
