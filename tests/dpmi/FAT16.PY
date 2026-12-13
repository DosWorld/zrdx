"""Read FAT12/FAT16 images (partitioned or bare) and put test
files into an owned scratch image copy; create blank FAT16
disks.
"""
import argparse
from pathlib import Path
import runpy
import struct


class Fat16:
    def __init__(self, path, writable=False):
        self.path = Path(path)
        self.file = self.path.open("r+b" if writable else "rb")
        mbr = self.read(0, 512)
        bare = (mbr[0] in (0xeb, 0xe9) and mbr[11:13]
                == b"\x00\x02" and mbr[16] in (1, 2))
        self.start = 0 if bare else struct.unpack_from(
            "<I", mbr, 454)[0] * 512
        boot = mbr if bare else self.read(self.start, 512)
        self.sector = struct.unpack_from("<H", boot, 11)[0]
        self.cluster = boot[13] * self.sector
        self.reserved = struct.unpack_from("<H", boot, 14)[0]
        self.copies = boot[16]
        self.entries = struct.unpack_from("<H", boot, 17)[0]
        self.fatbytes = struct.unpack_from("<H", boot,
            22)[0] * self.sector
        self.fatpos = self.start + self.reserved * self.sector
        self.rootpos = self.fatpos + self.copies * self.fatbytes
        rootbytes = ((self.entries * 32 + self.sector
                      - 1) // self.sector) * self.sector
        self.datapos = self.rootpos + rootbytes
        total = (struct.unpack_from("<H", boot, 19)[0]
                 or struct.unpack_from("<I", boot, 32)[0])
        self.count = (total * self.sector
                      - (self.datapos
                         - self.start)) // self.cluster
        if (mbr[510:512] != b"\x55\xaa"
                or boot[510:512] != b"\x55\xaa"
                or not 0 < self.count < 65525):
            raise ValueError("not a FAT12/FAT16 image")
        self.fat12 = self.count < 4085
        self.eoc = 0xff8 if self.fat12 else 0xfff8
        self.fat = bytearray(self.read(self.fatpos,
                                       self.fatbytes))

    @classmethod
    def create(cls, path, megabytes):
        """Create a sparse blank partitioned FAT16 disk."""
        path = Path(path)
        runpy.run_path(
            str(Path(__file__).with_name("ZRCFG.PY")))[
                "check_scratch"](path)
        heads, spt, hidden, spc = 16, 63, 63, 8
        cyls = megabytes * 1048576 // (heads * spt * 512)
        total = cyls * heads * spt - hidden
        fatsec = ((total // spc + 2) * 2 + 511) // 512

        def chs(lba):
            return struct.pack("<BBB", min(lba // (heads * spt),
                1023) & 255, (lba // spt % heads),
                (lba % spt + 1) | (min(lba // (heads * spt),
                1023) >> 2 & 0xc0))
        boot = bytearray(512)
        boot[:3] = b"\xeb\x3c\x90"
        boot[3:11] = b"ZRDXTEST"
        struct.pack_into("<HBHBHHBHHHII", boot, 11, 512, spc, 1,
                         2, 512, 0, 0xf8, fatsec, spt, heads,
                         hidden, total)
        boot[36:43] = b"\x80\x00\x29ZRDX"
        boot[43:62] = b"TEST       FAT16   "
        boot[510:512] = b"\x55\xaa"
        mbr = bytearray(512)
        mbr[446:462] = (b"\x80" + chs(hidden) + b"\x06"
                        + chs(hidden + total - 1)
                        + struct.pack("<II", hidden, total))
        mbr[510:512] = b"\x55\xaa"
        fat = b"\xf8\xff\xff\xff"
        with path.open("wb") as out:
            out.truncate((total + hidden) * 512)
            out.write(mbr)
            out.seek(hidden * 512)
            out.write(boot)
            for copy in range(2):
                out.seek((hidden + 1 + copy * fatsec) * 512)
                out.write(fat)
        return cls(path, writable=True)

    def read(self, offset, size):
        self.file.seek(offset)
        data = self.file.read(size)
        if len(data) != size:
            raise ValueError("short image read")
        return data

    def write(self, offset, data):
        self.file.seek(offset)
        if self.file.write(data) != len(data):
            raise ValueError("short image write")

    def getfat(self, cluster):
        if not self.fat12:
            return struct.unpack_from("<H", self.fat,
                                      cluster * 2)[0]
        word = struct.unpack_from("<H", self.fat,
                                  cluster * 3 // 2)[0]
        return word >> 4 if cluster & 1 else word & 0xfff

    def setfat(self, cluster, value):
        if not self.fat12:
            struct.pack_into("<H", self.fat, cluster * 2, value)
            return
        pos = cluster * 3 // 2
        word = struct.unpack_from("<H", self.fat, pos)[0]
        word = ((word & 0xf) | value << 4 if cluster & 1 else
                (word & 0xf000) | value)
        struct.pack_into("<H", self.fat, pos, word)

    def chain(self, cluster):
        seen = set()
        while cluster < self.eoc:
            if (
                not 2 <= cluster < self.count + 2
                or cluster in seen):
                raise ValueError("invalid/cyclic FAT chain")
            seen.add(cluster)
            yield cluster
            cluster = self.getfat(cluster)

    def position(self, cluster):
        return self.datapos + (cluster - 2) * self.cluster

    @staticmethod
    def name83(name):
        parts = name.upper().split(".")
        if len(parts) > 2 or not 1 <= len(parts[0]) <= 8 or (
            len(parts) == 2 and not 1 <= len(parts[1]) <= 3):
            raise ValueError("name must use DOS 8.3")
        return (parts[0].ljust(8)
                + (parts[1] if len(parts)
                   == 2 else "").ljust(3)).encode("ascii")

    def directory(self, cluster=0):
        chunks = [(self.rootpos,
                   self.entries
                   * 32)] if not cluster else [
                       (self.position(c),
                        self.cluster) for c in self.chain(
                            cluster)]
        for base, size in chunks:
            data = self.read(base, size)
            for offset in range(0, size, 32):
                yield base + offset, data[offset:offset + 32]

    def find(self, path):
        cluster = 0
        parts = path.replace("\\", "/").strip("/").split("/")
        for index, name in enumerate(parts):
            target = self.name83(name)
            for offset, entry in self.directory(cluster):
                if entry[0] not in (0,
                                    0xe5) and entry[
                                        11] != 15 and entry[
                                            :11] == target:
                    break
            else:
                raise FileNotFoundError(path)
            if index != len(parts) - 1 and not entry[11] & 16:
                raise ValueError(
                    "path component is not a directory")
            cluster = struct.unpack_from("<H", entry, 26)[0]
        return offset, entry

    def get(self, path):
        _, entry = self.find(path)
        size = struct.unpack_from("<I", entry, 28)[0]
        cluster = struct.unpack_from("<H", entry, 26)[0]
        data = b"" if not size else b"".join(
            self.read(self.position(c),
                      self.cluster) for c in self.chain(cluster))
        if len(data) < size:
            raise ValueError("truncated file chain")
        return data[:size]

    def put_root(self, name, data):
        # Mutations are restricted to the scratch root; never
        # modify the user's disk.
        runpy.run_path(
            str(Path(__file__).with_name("ZRCFG.PY")))[
                "check_scratch"](self.path)
        target = self.name83(name)
        try:
            offset, old = self.find(name)
            if old[11] & (8 | 16):
                raise ValueError(
                    "cannot replace directory or volume label")
        except FileNotFoundError:
            offset = next(pos for pos,
                          entry in self.directory() if entry[
                              0] in (0, 0xe5))
            old = bytes(32)
        needed = (len(data) + self.cluster - 1) // self.cluster
        free = [c for c in range(2, self.count + 2)
                if self.getfat(c) == 0][:needed]
        if len(free) != needed:
            raise ValueError(
                "image has insufficient free clusters")
        oldcluster = struct.unpack_from("<H", old, 26)[0]
        oldchain = list(
            self.chain(oldcluster)) if oldcluster else []
        for index, cluster in enumerate(free):
            chunk = data[index * self.cluster:(index + 1)
                         * self.cluster]
            self.write(self.position(cluster),
                       chunk.ljust(self.cluster, b"\0"))
            self.setfat(cluster, free[index + 1] if index + 1
                        < len(free) else self.eoc | 7)
        for cluster in oldchain:
            self.setfat(cluster, 0)
        for copy in range(self.copies):
            self.write(self.fatpos + copy * self.fatbytes,
                       self.fat)
        entry = bytearray(32)
        entry[:11] = target
        entry[11] = 32
        struct.pack_into("<H", entry, 26, free[0] if free else 0)
        struct.pack_into("<I", entry, 28, len(data))
        self.write(offset, entry)
        self.file.flush()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("image", type=Path)
    parser.add_argument("path", nargs="?")
    args = parser.parse_args()
    volume = Fat16(args.image)
    if args.path:
        import sys
        sys.stdout.buffer.write(volume.get(args.path))
    else:
        for _, entry in volume.directory():
            if entry[0] not in (0, 0xe5) and entry[11] != 15:
                print(entry[:11].decode("ascii",
                                        errors="replace"))
