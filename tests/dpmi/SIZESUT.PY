"""Host test for SIZES.PY output location (work dir, not
docs)."""
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
CFG = runpy.run_path(str(ROOT / "tests/dpmi/ZRCFG.PY"))
DOCS_TSV = ROOT / "docs/D09SIZE.TSV"


@unittest.skipUnless(shutil.which("nasm"), "nasm not on PATH")
class SizesLocation(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(
            dir=str(CFG["scratch"]())))
        self.addCleanup(shutil.rmtree, str(self.tmp), True)
        (self.tmp / "nat").mkdir()
        (self.tmp / "load").mkdir()

    def test_tsv_written_to_work(self):
        if DOCS_TSV.exists():
            self.fail(str(DOCS_TSV) + " exists before test")
        work = self.tmp / "work"
        subprocess.run([sys.executable,
                        str(ROOT / "tests/dpmi/SIZES.PY"),
                        "--work", str(work),
                        "--native", str(self.tmp / "nat"),
                        "--ordinary", str(self.tmp / "load")],
                       check=True)
        lines = (work / "D09SIZE.TSV").read_text().splitlines()
        self.assertEqual(lines[0],
                         "profile\titem\tused\tbudget\tnote")
        firsts = [ln.split("\t")[0] for ln in lines]
        for name in ("native", "le", "pe", "rdf"):
            self.assertIn(name, firsts)
        self.assertTrue(lines[-1].startswith("source\tsha256"))
        self.assertFalse(DOCS_TSV.exists())


if __name__ == "__main__":
    unittest.main()
