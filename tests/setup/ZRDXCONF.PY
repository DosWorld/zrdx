"""Host test of zconf (zconf.c + zcfg.c / zconf.exe) on the
14-byte
"ZRDX" trailer: long names, view/change modes, and range checks.
"""
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parent.parent.parent
SRC = ROOT / "src" / "zconf.c"
CFG_SRC = ROOT / "src" / "zcfg.c"


def run(exe, cwd, *args):
    r = subprocess.run([str(exe)] + [str(a) for a in args],
                       capture_output=True, text=True, cwd=cwd)
    return r.returncode, r.stdout


def test_exe(exe, work):
    trailer = b"ZRDX" + bytes(10)
    # Keep total path length safely under Windows MAX_PATH if
    # needed,
    # while still exercising long names (> 8.3).
    long_dir = "d" * (30 if sys.platform == "win32" else 60)
    long_file = "f" * (120 if sys.platform == "win32" else 200)
    long = work / long_dir / long_file
    long.parent.mkdir(parents=True, exist_ok=True)
    rel = long.relative_to(work)
    long.write_bytes(b"MZ" + bytes(100) + trailer)
    code, out = run(exe, work, rel)
    assert code == 0 and str(rel) in out, (code, out)
    code, out = run(exe, work, "/X10", "/M1", rel)
    assert code == 0 and "New configuration" in out, "change"
    data = long.read_bytes()
    assert data[-14:-10] == b"ZRDX", "signature kept"
    assert data[-6:-2] == (0x10).to_bytes(4, "little"), "xms"
    assert data[-10] & 2, "mode flag"
    code, out = run(exe, work, "/S20", rel)
    assert code == 0 and "swap file size" in out, "swap"
    data = long.read_bytes()
    assert data[-9] == 0x20 and data[-10] & 2, "swap byte"
    code, out = run(exe, work, "/S81", rel)
    assert code == 1 and "out of range" in out, "swap range"
    code, out = run(exe, work, "/T10", rel)
    assert code == 1 and "out of range" in out, "range check"
    dflt = (b"ZRDX" + bytes([0, 0, 0, 4]) +
            b"\xff\xff\xff\xff" + b"\x00\xf0")
    for arg in ("/X-1", "/X1FFFFFFFF", "/X 10", "/X+1"):
        code, out = run(exe, work, arg, rel)
        assert code == 1 and "syntax" in out, arg
    bad = work / "BAD.EXE"
    for body in (bytes(40), b"MZ\x01"):
        bad.write_bytes(body)
        code, out = run(exe, work, "/M1", bad.name)
        assert code == 0 and "creating" in out, "create msg"
        data = bad.read_bytes()
        assert len(data) == len(body) + 14, "grown by 14"
        assert data[:len(body)] == body, "body kept"
        want = bytearray(dflt)
        want[4] = 2
        assert data[len(body):] == want, "defaults"
        code, out = run(exe, work, bad.name)
        assert code == 0 and "creating" not in out, "reread"
        assert bad.read_bytes() == data, "view keeps file"
    bad.write_bytes(bytes(40))
    code, out = run(exe, work, bad.name)
    assert code == 0, "view"
    assert bad.read_bytes()[40:] == dflt, "view data"
    bad.write_bytes(bytes(40))
    code, out = run(exe, work, "/S81", bad.name)
    assert code == 1, "bad opt"
    assert bad.read_bytes() == bytes(40), "bad opt kept"

    before = bad.read_bytes()
    code, out = run(exe, work, "-dll", "MYDLLS", bad.name)
    assert code == 1, (code, out)
    assert bad.read_bytes() == before, "removed -dll kept file"


def main():
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        targets = []
        cc = shutil.which("cc")
        if cc:
            exe = tmp / ("zconf.exe" if sys.platform == "win32"
                         else "zconf")
            subprocess.run([cc, "-std=c89", "-Wall", "-Werror",
                            "-I" + str(ROOT / "src"),
                            "-o", str(exe), str(SRC),
                            str(CFG_SRC)],
                           check=True)
            targets.append(exe)
        win32_exe = ROOT / "bin" / "zconf.exe"
        if sys.platform == "win32" and win32_exe.is_file():
            targets.append(win32_exe)
        if not targets:
            raise RuntimeError(
                "neither cc nor bin/zconf.exe available")
        for idx, exe in enumerate(targets):
            sub = tmp / ("run_%d" % idx)
            sub.mkdir()
            test_exe(exe, sub)
    print("zconf OK")


if __name__ == "__main__":
    sys.exit(main())
