"""Host unit tests of FAT16.PY: blank FAT16 disk creation and
the FAT12 boot floppy seed (assets/FD14.IMG); no QEMU.
"""
import os
from pathlib import Path
import runpy
import shutil
import unittest

HERE = Path(__file__).resolve().parent
CFG = runpy.run_path(str(HERE / "ZRCFG.PY"))
Fat16 = runpy.run_path(str(HERE / "FAT16.PY"))["Fat16"]
SEED = HERE.parents[1] / "assets/FD14.IMG"
BIG = bytes(range(256)) * 70


class FatTest(unittest.TestCase):
    def setUp(self):
        self.work = CFG["scratch"]() / "FATUT"
        CFG["check_scratch"](self.work)
        shutil.rmtree(self.work, ignore_errors=True)
        self.work.mkdir(parents=True)
        self.addCleanup(shutil.rmtree, self.work,
                        ignore_errors=True)

    def roundtrip(self, volume):
        volume.put_root("SMALL.TXT", b"hello")
        volume.put_root("BIG.BIN", BIG)
        self.assertEqual(volume.get("SMALL.TXT"), b"hello")
        self.assertEqual(volume.get("BIG.BIN"), BIG)
        volume.put_root("BIG.BIN", b"short")
        volume.put_root("OTHER.BIN", BIG[::-1])
        volume.file.close()
        volume = Fat16(volume.path)
        self.assertEqual(volume.get("BIG.BIN"), b"short")
        self.assertEqual(volume.get("OTHER.BIN"), BIG[::-1])
        self.assertEqual(volume.get("SMALL.TXT"), b"hello")
        volume.file.close()

    def test_blank_fat16(self):
        volume = Fat16.create(self.work / "T.IMG", 200)
        self.assertFalse(volume.fat12)
        self.assertGreater(volume.start, 0)
        self.assertEqual(os.path.getsize(volume.path),
                         200 * 1048576 // 516096 * 516096)
        self.roundtrip(volume)

    def test_floppy_fat12(self):
        path = self.work / "F.IMG"
        shutil.copyfile(SEED, path)
        volume = Fat16(path, writable=True)
        self.assertTrue(volume.fat12)
        self.assertEqual(volume.start, 0)
        self.assertEqual(len(volume.get("KERNEL.SYS")), 46256)
        for name in ("KERNEL.SYS", "COMMAND.COM", "HIMEMX.EXE",
                     "JEMMEX.EXE", "DOSLFN.COM"):
            self.assertGreater(len(volume.get(name)), 1000)
        self.roundtrip(volume)

    def test_scratch_guard(self):
        with self.assertRaises(ValueError):
            Fat16.create(Path("/nonexistent/T.IMG"), 10)


if __name__ == "__main__":
    unittest.main()
