"""Host test of zbind.c: LE page size must be 1000h."""
from pathlib import Path
import shutil
import struct
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parent.parent.parent
SRC = ROOT / "src"
BAD = "Bad or unsupported header"


def build(tmp):
    exe = tmp / "zbind"
    cmd = ["cc", "-std=gnu89", "-o", str(exe)]
    cmd += [str(SRC / "binder" / "zbind.c"), str(SRC / "zcfg.c")]
    subprocess.run(cmd, check=True)
    shutil.copy(ROOT / "bin" / "stub-le.exe",
                tmp / "stub-le.exe")
    return exe


def le_input(page):
    mz = bytearray(512)
    struct.pack_into("<5H", mz, 0, 0x5a4d, 0, 1, 0, 2)
    struct.pack_into("<H", mz, 24, 28)
    le = bytearray(4096)
    le[0:2] = b"LE"
    struct.pack_into("<I", le, 0x14, 1)
    struct.pack_into("<I", le, 0x28, page)
    return bytes(mz + le)


def run(exe, tmp, name, page):
    src = tmp / (name + ".EXE")
    src.write_bytes(le_input(page))
    dst = tmp / (name + "O.EXE")
    cmd = ["./zbind", "-y", src.name, dst.name]
    res = subprocess.run(cmd, capture_output=True, text=True,
                         cwd=str(tmp))
    return res.returncode, res.stdout, dst


def main():
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        exe = build(tmp)
        code, out, dst = run(exe, tmp, "P200", 0x200)
        assert code == 1 and BAD in out, "page 200h: " + out
        assert not dst.exists(), "page 200h output left"
        code, out, dst = run(exe, tmp, "P1000", 0x1000)
        assert code == 0 and dst.exists(), "page 1000h: " + out
    print("lepage OK")


if __name__ == "__main__":
    sys.exit(main())
