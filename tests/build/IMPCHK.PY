"""Check that every import of the dual tools (default
bin/zbind.exe
and bin/zconf.exe) is exported by bin/KERNEL32.DL or MSVCRT.DL.
Usage: IMPCHK.PY [tool.exe ...]
"""
from pathlib import Path
import struct
import sys

ROOT = Path(__file__).resolve().parent.parent.parent
BIN = ROOT / "bin"


class PE:
    """Minimal PE32 reader: export and import names."""

    def __init__(self, path):
        d = self.d = Path(path).read_bytes()
        lfa, = struct.unpack_from("<I", d, 0x3C)
        if d[lfa:lfa + 4] != b"PE\0\0":
            raise ValueError("%s: not a PE image" % path)
        nsec, = struct.unpack_from("<H", d, lfa + 6)
        osz, = struct.unpack_from("<H", d, lfa + 20)
        opt = lfa + 24
        if struct.unpack_from("<H", d, opt)[0] != 0x10B:
            raise ValueError("%s: not PE32" % path)
        self.exp, self.imp = (
            struct.unpack_from("<I", d, opt + 96 + 8 * i)[0]
            for i in (0, 1))
        sec = opt + osz
        self.secs = [struct.unpack_from("<II", d,
                                        sec + 40 * i + 12)
                     + struct.unpack_from("<I", d,
                                          sec + 40 * i + 20)
                     for i in range(nsec)]

    def off(self, rva):
        va, _, raw = max(s for s in self.secs if s[0] <= rva)
        return raw + rva - va

    def cstr(self, rva):
        o = self.off(rva)
        return self.d[o:self.d.index(b"\0", o)].decode("ascii")

    def exports(self):
        if not self.exp:
            return set()
        o = self.off(self.exp)
        nn, _, names = struct.unpack_from("<III", self.d, o + 24)
        return {self.cstr(struct.unpack_from("<I", self.d,
                self.off(names) + 4 * i)[0]) for i in range(nn)}

    def imports(self):
        """Return {DLL name: [function names or '#ord']}."""
        res = {}
        o = self.off(self.imp) if self.imp else 0
        while self.imp:
            ilt, _, _, name, iat = struct.unpack_from("<IIIII",
                                                      self.d, o)
            if not name:
                break
            t = self.off(ilt or iat)
            lst = res.setdefault(self.cstr(name).upper(), [])
            while True:
                v, = struct.unpack_from("<I", self.d, t)
                if not v:
                    break
                lst.append("#%d" % (v & 0xFFFF) if v >> 31
                           else self.cstr((v & 0x7FFFFFFF) + 2))
                t += 4
            o += 20
        return res


def main():
    tools = sys.argv[1:] or [BIN / "zbind.exe",
                             BIN / "zconf.exe"]
    known = {n + ".DLL": PE(BIN / (n + ".DL")).exports()
             for n in ("KERNEL32", "MSVCRT")}
    bad = 0
    for tool in tools:
        for dll, funcs in PE(tool).imports().items():
            if dll not in known:
                print("%s: imports %s" % (tool, dll))
                bad += 1
                continue
            for f in funcs:
                if f not in known[dll]:
                    print("%s: %s!%s not exported" % (tool, dll,
                                                      f))
                    bad += 1
    print("IMPCHK: " + ("FAILED" if bad else "ok"))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
