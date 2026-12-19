"""Check that RLINK.EXE is vendored and staged first in PATH."""
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parent.parent.parent


def main():
    bad = []
    rl = ROOT / "assets" / "RLINK.EXE"
    if not rl.is_file() or rl.stat().st_size != 94224:
        bad.append("assets/RLINK.EXE missing or wrong size")
    text = (ROOT / "tests" / "CHECK.PY").read_text()
    if "set PATH=R:\\TOOLS;" not in text:
        bad.append("CHECK.PY PATH must start with R:\\TOOLS")
    for line in bad:
        print(line)
    print("rlink check: %d problems" % len(bad))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
