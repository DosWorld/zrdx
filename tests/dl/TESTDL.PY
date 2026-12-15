"""Host and DOSBox-X integration tests for ZRDX binder/config
tools and .DL -> .DLL lookup priority (with forwarders and
LoadLibrary); a .ZLL file is not a library.
"""
import os
from pathlib import Path
import re
import runpy
import shutil
import struct
import subprocess
import sys
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = runpy.run_path(str(HERE.parent / "TREE.PY"))["tree_root"](
    ("zbind.exe", "zconf.exe", "zrdxdpmi.exe", "stub-le.exe",
     "stub-pe.exe", "stub-pmx.exe", "stub-rdf.exe"))
BIN = ROOT / "bin"
PE_HDR = 0x80
RELOC_FLAGS = 0x42000040
DEFAULT_TRAILER = (
    b"ZRDX" + bytes([0, 0, 0,
                     4]) + b"\xff\xff\xff\xff" + b"\x00\xf0"
)


def roundup(n, align):
    return (n + align - 1) // align * align


def write_crlf(path, text):
    data = text.replace("\r\n", "\n").replace("\n", "\r\n")
    path.write_bytes(data.encode("ascii"))


def make_pe(secs, base=0x400000, chars=0x102, entry=0x1000,
            imp_dir=None, exp_dir=None, pe_hdr=PE_HDR,
            sec_align=0x1000):
    """Build a minimal valid PE32 image (sections: (name, rva,
    data, flags))."""
    image = bytearray(0x200)

    def w(off, val):
        struct.pack_into("<H", image, off, val)

    def d(off, val):
        struct.pack_into("<I", image, off, val)

    image[:2] = b"MZ"
    w(2, 0x80)
    w(4, 1)
    w(8, 4)
    w(24, 0x40)
    d(0x3C, pe_hdr)
    image[pe_hdr:pe_hdr + 4] = b"PE\0\0"
    w(pe_hdr + 4, 0x14C)
    w(pe_hdr + 6, len(secs))
    w(pe_hdr + 20, 224)
    w(pe_hdr + 22, chars)
    w(pe_hdr + 24, 0x10B)
    d(pe_hdr + 40, entry)
    d(pe_hdr + 52, base)
    d(pe_hdr + 56, sec_align)
    d(pe_hdr + 60, 0x200)
    d(pe_hdr + 80,
      max(r + roundup(len(x), sec_align) for _, r, x, _ in secs))
    d(pe_hdr + 84, 0x200)
    d(pe_hdr + 96, 0x10000)
    d(pe_hdr + 116, 16)
    if exp_dir:
        d(pe_hdr + 120, exp_dir[0])
        d(pe_hdr + 124, exp_dir[1])
    if imp_dir:
        d(pe_hdr + 128, imp_dir[0])
        d(pe_hdr + 132, imp_dir[1])
    for idx, (name, rva, data, flags) in enumerate(secs):
        off = pe_hdr + 248 + 40 * idx
        raw = roundup(len(data), 0x200)
        image[off:off + len(name)] = name
        d(off + 8, len(data))
        d(off + 12, rva)
        d(off + 16, raw)
        d(off + 20, len(image))
        d(off + 36, flags)
        if name == b".reloc":
            d(pe_hdr + 160, rva)
            d(pe_hdr + 164, len(data))
        image += data.ljust(raw, b"\0")
    return bytes(image)


def build_fwd_dll():
    """Tiny valid PE32 DLL forwarding _FwdVal ->
    TGTDLL._TgtVal."""
    # mov eax, 1; ret 12
    code = b"\xB8\x01\x00\x00\x00\xC2\x0C\x00"
    exp_rva = 0x2000
    mod_name = b"FWDDLL.DLL\0"
    sym_name = b"_FwdVal\0"
    fwd_name = b"TGTDLL._TgtVal\0"
    # 40-byte export dir + 4-byte func + 4-byte name + 2-byte
    # ord + 2 pad = 52
    str_base = 52
    mod_rva = exp_rva + str_base
    sym_rva = mod_rva + len(mod_name)
    fwd_rva = sym_rva + len(sym_name)
    exp = struct.pack(
        "<IIHHIIIIIII",
        0, 0, 0, 0,
        mod_rva,
        1, 1, 1,
        exp_rva + 40,
        exp_rva + 44,
        exp_rva + 48,
    )
    exp += struct.pack("<IIH", fwd_rva, sym_rva, 0) + b"\x00\x00"
    exp += mod_name + sym_name + fwd_name
    reloc = struct.pack("<IIHH", 0x1000, 12, 0, 0)
    return make_pe(
        [
            (b".text", 0x1000, code, 0x60000020),
            (b".rdata", exp_rva, exp, 0x40000040),
            (b".reloc", 0x3000, reloc, RELOC_FLAGS),
        ],
        base=0x400000,
        chars=0x2102,
        entry=0x1000,
        exp_dir=(exp_rva, len(exp)),
    )


def build_unr_import_pe(sym_name=None, ordinal=None,
                        mod_name=b"IMPDLL.DLL"):
    """Tiny PE32 importing one missing symbol or ordinal from
    mod_name."""
    imp_rva = 0x2000
    ilt_rva = imp_rva + 40
    iat_rva = imp_rva + 48
    mod_rva = imp_rva + 56
    mod_bytes = mod_name + b"\0"
    if len(mod_bytes) & 1:
        mod_bytes += b"\0"
    if ordinal is not None:
        entry = 0x80000000 | ordinal
        tail = b""
    else:
        entry = mod_rva + len(mod_bytes)
        tail = struct.pack("<H", 0) + sym_name + b"\0"
    rdata = (
        struct.pack("<IIIII", ilt_rva, 0, 0, mod_rva, iat_rva)
        + bytes(20)
        + struct.pack("<IIII", entry, 0, entry, 0)
        + mod_bytes
        + tail
    )
    reloc = struct.pack("<IIHH", 0x1000, 12, 0x3001, 0)
    return make_pe(
        [
            (b".text", 0x1000, b"\xC3", 0x60000020),
            (b".rdata", imp_rva, rdata, 0x40000040),
            (b".reloc", 0x3000, reloc, RELOC_FLAGS),
        ],
        imp_dir=(imp_rva, 40),
    )


def run_host(exe, cwd, *args):
    """Run a tool natively (Windows host) or in DOSBox-X."""
    if sys.platform != "win32":
        return run_dos_tool(exe, cwd, args)
    r = subprocess.run(
        [str(exe)] + [str(a) for a in args],
        cwd=cwd,
        capture_output=True,
        text=True,
    )
    return r.returncode, r.stdout + r.stderr


def run_dos_tool(exe, cwd, args):
    """One tool call in DOSBox-X (cwd is T:); returns (0|1,
    output)."""
    for n in ("TOOL.OUT", "TOOL.RC"):
        (cwd / n).unlink(missing_ok=True)
    rel = Path(exe).resolve().relative_to(ROOT)
    cmd = "R:\\" + str(rel).replace("/", "\\")
    write_crlf(cwd / "TOOL.BAT", "\n".join([
        "@echo off",
        "T:",
        cmd + " " + " ".join(map(str, args)) + " > T:\\TOOL.OUT",
        "if errorlevel 1 goto bad",
        "echo 0 > T:\\TOOL.RC",
        "goto end",
        ":bad",
        "echo 1 > T:\\TOOL.RC",
        ":end",
    ]) + "\n")
    run_dosbox(cwd, "TOOL.BAT", 120)
    out = cwd / "TOOL.OUT"
    return (int((cwd / "TOOL.RC").read_text().strip()),
            out.read_text(errors="replace")
            if out.exists() else "")


def find_ci(folder, name):
    target = name.lower()
    for p in folder.iterdir():
        if p.name.lower() == target:
            return p
    return None


def check_split_pe(data, stub, trailer):
    """Verify single-hop split PE layout with embedded stub
    body."""
    assert data[:2] == b"MZ"
    e_lfanew = struct.unpack_from("<I", data, 0x3C)[0]
    assert 0x40 <= e_lfanew < 0x1000, hex(e_lfanew)
    assert data[e_lfanew:e_lfanew + 4] == b"PE\0\0"
    sz_hdr = struct.unpack_from("<I", data, e_lfanew + 84)[0]
    assert struct.unpack_from("<H", data, 8)[0] * 16 == sz_hdr
    assert data[sz_hdr:sz_hdr + len(stub) - 0x50] == stub[0x50:]
    assert data[-14:] == trailer


def prepare_dual_apps(tmp, run_native=True):
    """Bind zconf.exe (and UPX-packed copy if available) for
    dual tests."""
    zbind = BIN / "zbind.exe"
    zconf = BIN / "zconf.exe"
    stub_pmx = (BIN / "stub-pmx.exe").read_bytes()
    b0_trailer = b"ZRDX" + struct.pack("<BBHIH", 1, 0, 0x400,
                                       0xFFFFFFFF, 0xF000)

    shutil.copy2(zconf, tmp / "DUALAPP.EXE")
    code, out = run_host(zbind, tmp, "-r", "-n", "DUALAPP.EXE")
    assert code == 0, (code, out)
    code, out = run_host(zconf, tmp, "/B0", "DUALAPP.EXE")
    assert code == 0, (code, out)
    check_split_pe((tmp / "DUALAPP.EXE").read_bytes(), stub_pmx,
                   b0_trailer)

    if run_native:
        code, out = run_host(tmp / "DUALAPP.EXE", tmp, "/?")
        assert code == 0, (code, out)
        assert "Zurenava DOS extender setup utility" in out, out
        objdump = (shutil.which("objdump")
                   or r"C:\w64devkit\32\bin\objdump.exe")
        if Path(objdump).is_file():
            code, out = run_host(objdump, tmp, "-p",
                                 "DUALAPP.EXE")
            assert code == 0, (code, out)

    upx = shutil.which("upx")
    if upx:
        shutil.copy2(zconf, tmp / "DUALUPX.EXE")
        code, out = run_host(
            upx, tmp, "-q", "-9", "--strip-relocs=0",
            "DUALUPX.EXE"
        )
        assert code == 0, (code, out)
        code, out = run_host(zbind, tmp, "-r", "-n",
                             "DUALUPX.EXE")
        assert code == 0, (code, out)
        code, out = run_host(zconf, tmp, "/B0", "DUALUPX.EXE")
        assert code == 0, (code, out)
        check_split_pe((tmp / "DUALUPX.EXE").read_bytes(),
                       stub_pmx, b0_trailer)
        if run_native:
            code, out = run_host(tmp / "DUALUPX.EXE", tmp, "/?")
            assert code == 0, (code, out)
            assert ("Zurenava DOS extender setup utility"
                    in out), out


def test_host_tools(tmp):
    """Test the dual zbind.exe/zconf.exe (native on Windows,
    else DOSBox-X)."""
    zbind = BIN / "zbind.exe"
    zconf = BIN / "zconf.exe"
    stub_le = (BIN / "stub-le.exe").read_bytes()
    stub_pe = (BIN / "stub-pe.exe").read_bytes()
    stub_pmx = (BIN / "stub-pmx.exe").read_bytes()
    stub_rdf = (BIN / "stub-rdf.exe").read_bytes()

    reloc = struct.pack("<IIHH", 0x1000, 12, 0x3001, 0)
    plain_pe = make_pe(
        [(b".text", 0x1000, b"\xC3", 0x60000020),
         (b".reloc", 0x2000, reloc, RELOC_FLAGS)],
    )
    imp_pe = make_pe(
        [(b".text", 0x1000, b"\xC3", 0x60000020),
         (b".rdata", 0x2000, bytes(40), 0x40000040),
         (b".reloc", 0x3000, reloc, RELOC_FLAGS)],
        imp_dir=(0x2000, 40),
    )
    # zbind checks count >= 0x0E (14) and "RDOFF2" magic
    mini_rdf = b"RDOFF2" + struct.pack("<II", 8, 0) + bytes(4)
    bad_mz = b"MZ" + bytes(30)

    (tmp / "PLAIN.PE").write_bytes(plain_pe)
    (tmp / "IMP.PE").write_bytes(imp_pe)
    (tmp / "MINI.RDF").write_bytes(mini_rdf)
    (tmp / "BADMZ.EXE").write_bytes(bad_mz)

    code, out = run_host(zbind, tmp, "-w", "OUTLE.EXE")
    assert code == 0, (code, out)
    assert (tmp / "OUTLE.EXE").read_bytes() == stub_le

    for args, stub, out_name in (
        (("-c", "PLAIN.PE", "OUTPE.EXE"), stub_pe, "OUTPE.EXE"),
        (("-c", "-pmx", "PLAIN.PE", "OUTPMX.EXE"), stub_pmx,
         "OUTPMX.EXE"),
        (("-c", "IMP.PE", "OUTIMP.EXE"), stub_pmx, "OUTIMP.EXE"),
    ):
        code, out = run_host(zbind, tmp, *args)
        assert code == 0, (args, code, out)
        data = (tmp / out_name).read_bytes()
        check_split_pe(data, stub, DEFAULT_TRAILER)

    code, out = run_host(zbind, tmp, "-c", "MINI.RDF",
                         "OUTRDF.EXE")
    assert code == 0, (code, out)
    data = (tmp / "OUTRDF.EXE").read_bytes()
    assert (data == stub_rdf + mini_rdf
            + DEFAULT_TRAILER), "OUTRDF.EXE"

    # Legacy two-hop PE upgrades to single-hop split PE on
    # re-bind
    legacy = stub_pmx + imp_pe + DEFAULT_TRAILER
    (tmp / "LEGACY.EXE").write_bytes(legacy)
    code, out = run_host(zbind, tmp, "-r", "-n", "LEGACY.EXE")
    assert code == 0, (code, out)
    upgraded = (tmp / "LEGACY.EXE").read_bytes()
    check_split_pe(upgraded, stub_pmx, DEFAULT_TRAILER)
    assert upgraded == (tmp / "OUTIMP.EXE").read_bytes()

    # -r creates .bak (case-insensitive); -r -n does not
    orig_pe = (tmp / "OUTPE.EXE").read_bytes()
    (tmp / "REBIND1.EXE").write_bytes(orig_pe)
    code, out = run_host(zbind, tmp, "-r", "REBIND1.EXE")
    assert code == 0, (code, out)
    bak1 = find_ci(tmp, "REBIND1.BAK")
    assert bak1 is not None and bak1.read_bytes() == orig_pe

    (tmp / "REBIND2.EXE").write_bytes(orig_pe)
    code, out = run_host(zbind, tmp, "-r", "-n", "REBIND2.EXE")
    assert code == 0, (code, out)
    assert find_ci(tmp, "REBIND2.BAK") is None

    # Customize OUTPMX.EXE trailer via zconf, then re-bind in
    # place
    code, out = run_host(
        zconf, tmp, "/B0", "/M1", "/T800", "/X2000", "OUTPMX.EXE"
    )
    assert code == 0, (code, out)
    custom_trailer = b"ZRDX" + struct.pack("<BBHIH", 3, 0, 0x800,
                                           0x2000, 0xF000)
    before_rebind = (tmp / "OUTPMX.EXE").read_bytes()
    assert before_rebind[-14:] == custom_trailer
    code, out = run_host(zbind, tmp, "-r", "-n", "-pmx",
                         "OUTPMX.EXE")
    assert code == 0, (code, out)
    after_rebind = (tmp / "OUTPMX.EXE").read_bytes()
    assert after_rebind == before_rebind
    # Switching stub-pmx -> stub-pe shrinks delta and keeps
    # custom_trailer
    code, out = run_host(zbind, tmp, "-r", "-n", "-pe",
                         "OUTPMX.EXE")
    assert code == 0, (code, out)
    switched = (tmp / "OUTPMX.EXE").read_bytes()
    check_split_pe(switched, stub_pe, custom_trailer)
    assert (switched == (tmp / "OUTPE.EXE").read_bytes()[:-14]
            + custom_trailer)

    if sys.platform == "win32":
        prepare_dual_apps(tmp, run_native=True)

    # Z2: stale COFF PointerToSymbolTable / NumberOfSymbols
    # cleared on bind
    stale_cases = [(plain_pe, "STALEPE.EXE", stub_pe)]
    if sys.platform == "win32":
        stale_cases.append((zconf.read_bytes(), "STALESYM.EXE",
                            stub_pmx))
    for raw_pe, name, stub in stale_cases:
        ba = bytearray(raw_pe)
        lfanew = struct.unpack_from("<I", ba, 0x3C)[0]
        struct.pack_into("<II", ba, lfanew + 12, 0x00103000, 500)
        (tmp / name).write_bytes(bytes(ba))
        code, out = run_host(zbind, tmp, "-r", "-n", name)
        assert code == 0, (name, code, out)
        bound = (tmp / name).read_bytes()
        check_split_pe(bound, stub, DEFAULT_TRAILER)
        new_lfanew = struct.unpack_from("<I", bound, 0x3C)[0]
        sym_ptr, sym_cnt = struct.unpack_from("<II", bound,
                                              new_lfanew + 12)
        assert sym_ptr == 0 and sym_cnt == 0, (name, sym_ptr,
                                               sym_cnt)
    if sys.platform == "win32":
        code, out = run_host(tmp / "STALESYM.EXE", tmp, "/?")
        assert code == 0, (code, out)
        assert "Zurenava DOS extender setup utility" in out, out

    # T38: virtual-only section (SizeOfRawData == 0) with dummy
    # non-zero
    # PointerToRawData (< SizeOfHeaders, inside raw range, or
    # past EOF)
    # must split-bind cleanly without distorting old_raw_base or
    # falling back
    bss_pe = bytearray(
        make_pe(
            [
                (b".text", 0x1000, b"\xC3", 0x60000020),
                (b".bss", 0x2000, b"", 0xC0000080),
                (b".reloc", 0x3000, reloc, RELOC_FLAGS),
            ]
        )
    )
    bss_sec_off = PE_HDR + 248 + 40 * 1
    struct.pack_into("<I", bss_pe, bss_sec_off + 8,
                     0x1000)  # VirtualSize
    struct.pack_into("<I", bss_pe, PE_HDR + 80,
                     0x4000)      # SizeOfImage
    for tag, dummy_rptr, expect_shifted in (
        ("VBSS_LO.EXE", 0x80, False),
        ("VBSS_IN.EXE", 0x200, True),
        ("VBSS_HI.EXE", 0x999000, False),
    ):
        case_pe = bytearray(bss_pe)
        struct.pack_into("<II", case_pe, bss_sec_off + 16, 0,
                         dummy_rptr)
        (tmp / tag).write_bytes(bytes(case_pe))
        code, out = run_host(zbind, tmp, "-r", "-n", tag)
        assert code == 0, (tag, code, out)
        bound = (tmp / tag).read_bytes()
        check_split_pe(bound, stub_pe, DEFAULT_TRAILER)
        new_lf = struct.unpack_from("<I", bound, 0x3C)[0]
        new_bss_rptr = struct.unpack_from(
            "<I", bound, new_lf + 248 + 40 * 1 + 20
        )[0]
        if expect_shifted:
            assert new_bss_rptr > 0x200, (tag, hex(new_bss_rptr))
        else:
            assert new_bss_rptr == 0, (tag, hex(new_bss_rptr))

    # Z2: refuse silent fallback when split headers exceed
    # FirstSection.VirtualAddress
    tight_reloc = struct.pack("<IIHH", 0x200, 12, 0x3001, 0)
    tight_pe = make_pe(
        [
            (b".text", 0x200, b"\xC3", 0x60000020),
            (b".s1", 0x400, b"\x00", 0x40000040),
            (b".s2", 0x600, b"\x00", 0x40000040),
            (b".s3", 0x800, b"\x00", 0x40000040),
            (b".reloc", 0xA00, tight_reloc, RELOC_FLAGS),
        ],
        entry=0x200,
        pe_hdr=0x40,
        sec_align=0x200,
    )
    (tmp / "TIGHTVA.PE").write_bytes(tight_pe)
    code, out = run_host(zbind, tmp, "-c", "TIGHTVA.PE",
                         "TIGHTVA.EXE")
    assert code == 1, (code, out)
    assert "Can't build dual Win32/DOS PE header" in out, out
    assert not (tmp / "TIGHTVA.EXE").exists()

    # Error cases must exit 1, create no output, and leave
    # inputs untouched
    err_cases = (
        (("-c", "-pe", "IMP.PE", "ERR1.EXE"), "IMP.PE", imp_pe,
         "ERR1.EXE"),
        (("-c", "-pe", "-pmx", "PLAIN.PE", "ERR2.EXE"),
         "PLAIN.PE", plain_pe, "ERR2.EXE"),
        (("-c", "-pe", "MINI.RDF", "ERR3.EXE"),
         "MINI.RDF", mini_rdf, "ERR3.EXE"),
        (("-c", "-pmx", "MINI.RDF", "ERR4.EXE"),
         "MINI.RDF", mini_rdf, "ERR4.EXE"),
        (("-c", "-dll", "MYDLLS", "PLAIN.PE", "ERR5.EXE"),
         "PLAIN.PE", plain_pe, "ERR5.EXE"),
        (("-c", "BADMZ.EXE", "ERR6.EXE"), "BADMZ.EXE", bad_mz,
         "ERR6.EXE"),
    )
    for args, inp_name, inp_bytes, out_name in err_cases:
        code, out = run_host(zbind, tmp, *args)
        assert code == 1, (args, code, out)
        assert not (tmp / out_name).exists(), out_name
        assert ((tmp / inp_name).read_bytes()
                == inp_bytes), inp_name


def hidden_startup():
    if sys.platform != "win32":
        return {}, 0
    si = subprocess.STARTUPINFO()
    si.dwFlags |= subprocess.STARTF_USESHOWWINDOW
    si.wShowWindow = 0  # SW_HIDE
    return {"startupinfo": si}, getattr(subprocess,
                                        "CREATE_NO_WINDOW", 0)


def write_dos_fixtures(tmp):
    write_crlf(tmp / "LEAPP.C",
               "int main(void)\n{\n    return 37;\n}\n")

    dll_specs = (
        ("IMPGD", "ImpVal", 10),
        ("IMPBD", "ImpVal", 99),
        ("TGTGD", "TgtVal", 20),
        ("TGTBD", "TgtVal", 88),
        ("PLGGD", "PlugVal", 12),
        ("PLGBD", "PlugVal", 77),
        ("SUBGD", "SubVal", 5),
        ("SUBBD", "SubVal", 66),
    )
    for stem, sym, val in dll_specs:
        write_crlf(
            tmp / (stem + ".C"),
            f"static int v = {val};\n"
            "static int * volatile pv = &v;\n"
            f"int {sym}(void)\n{{\n    return *pv;\n}}\n",
        )
        write_crlf(
            tmp / (stem + ".LNK"),
            "format windows nt dll\n"
            f"name {stem}.DLL\n"
            f"file {stem}.OBJ\n"
            f"export _{sym}\n"
            "option nodefaultlibs\n",
        )

    write_crlf(
        tmp / "APP.C",
        '#include "zrdxapi.h"\n\n'
        "extern int ImpVal(void);\n"
        "extern int FwdVal(void);\n\n"
        "extern void dos_print(const char *text);\n"
        "#pragma aux dos_print = \\\n"
        '    "mov ah, 9" \\\n'
        '    "int 21h" \\\n'
        "    parm [edx] \\\n"
        "    modify [eax];\n\n"
        "extern void dos_exit(unsigned code);\n"
        "#pragma aux dos_exit = \\\n"
        '    "mov ah, 4Ch" \\\n'
        '    "int 21h" \\\n'
        "    parm [eax];\n\n"
        "void mainCRTStartup(void)\n"
        "{\n"
        "    unsigned long h1, h2;\n"
        "    int (*fn1)(void);\n"
        "    int (*fn2)(void);\n\n"
        "    if (ZrdxInit())\n"
        "        dos_exit(10);\n"
        '    if (!GetModuleHandle("IMPDLL.DLL") || '
        '!GetModuleHandle("IMPDLL"))\n'
        "        dos_exit(11);\n"
        "    if (ImpVal() != 10)\n"
        "        dos_exit(12);\n"
        "    if (FwdVal() != 20)\n"
        "        dos_exit(13);\n"
        '    h1 = LoadLibrary("PLUGDLL.DLL");\n'
        "    if (!h1)\n"
        "        dos_exit(14);\n"
        '    fn1 = (int (*)(void))GetProcAddress(h1, '
        '"_PlugVal");\n'
        "    if (!fn1 || fn1() != 12 || FreeLibrary(h1))\n"
        "        dos_exit(14);\n"
        '    h2 = LoadLibrary("SUB\\\\SUBPLUG.DLL");\n'
        "    if (!h2)\n"
        "        dos_exit(15);\n"
        '    fn2 = (int (*)(void))GetProcAddress(h2, '
        '"_SubVal");\n'
        "    if (!fn2 || fn2() != 5 || FreeLibrary(h2))\n"
        "        dos_exit(15);\n"
        '    dos_print("DL_OK\\r\\n$");\n'
        "    dos_exit(0);\n"
        "}\n",
    )
    write_crlf(
        tmp / "APP.LNK",
        "format windows nt\n"
        "name APP.PE\n"
        "file APP.OBJ\n"
        "import _ImpVal IMPDLL._ImpVal\n"
        "import _FwdVal FWDDLL._FwdVal\n"
        "option nodefaultlibs\n"
        "option start=_mainCRTStartup\n",
    )

    write_crlf(
        tmp / "APPMIN.C",
        "extern int ImpVal(void);\n\n"
        "extern void dos_print(const char *text);\n"
        "#pragma aux dos_print = \\\n"
        '    "mov ah, 9" \\\n'
        '    "int 21h" \\\n'
        "    parm [edx] \\\n"
        "    modify [eax];\n\n"
        "extern void dos_exit(unsigned code);\n"
        "#pragma aux dos_exit = \\\n"
        '    "mov ah, 4Ch" \\\n'
        '    "int 21h" \\\n'
        "    parm [eax];\n\n"
        "void mainCRTStartup(void)\n"
        "{\n"
        '    static char ok[] = "MIN_OK\\r\\n$";\n'
        "    static char * volatile pok = ok;\n"
        "    if (ImpVal() != 10)\n"
        "        dos_exit(12);\n"
        "    dos_print(pok);\n"
        "    dos_exit(0);\n"
        "}\n",
    )
    write_crlf(
        tmp / "APPMIN.LNK",
        "format windows nt\n"
        "name APPMIN.PE\n"
        "file APPMIN.OBJ\n"
        "import _ImpVal IMPDLL._ImpVal\n"
        "option nodefaultlibs\n"
        "option start=_mainCRTStartup\n",
    )

    long_sym = (b"VeryLongUnresolvedImportSymbolName"
                b"_Exceeding64Bytes_0123456789")
    (tmp / "FWD.BIN").write_bytes(build_fwd_dll())
    (tmp / "UNRSYM.PE").write_bytes(
        build_unr_import_pe(sym_name=b"MissingSym"))
    (tmp / "UNRLNG.PE").write_bytes(
        build_unr_import_pe(
            sym_name=long_sym,
            mod_name=b"IMPDLL_LONGNAME_TEST.DLL"
        )
    )
    (tmp / "UNRORD.PE").write_bytes(
        build_unr_import_pe(ordinal=77))

    write_crlf(
        tmp / "DETDL.C",
        "static void *w32_anchor = &w32_anchor;\n\n"
        "extern void dos_print(const char *text);\n"
        "#pragma aux dos_print = \\\n"
        '    "mov ah, 9" \\\n'
        '    "int 21h" \\\n'
        "    parm [edx] \\\n"
        "    modify [eax];\n\n"
        "int __stdcall DetTouch(void)\n"
        "{\n"
        "    return w32_anchor != 0;\n"
        "}\n\n"
        "int __stdcall DetMain(unsigned long hinst, unsigned "
        "long reason,\n"
        "                      void *reserved)\n"
        "{\n"
        "    (void)hinst;\n"
        "    (void)reserved;\n"
        "    if (reason == 0UL)\n"
        '        dos_print("DETACH_RAN\\r\\n$");\n'
        "    return 1;\n"
        "}\n",
    )
    write_crlf(
        tmp / "DETDL.LNK",
        "format windows nt dll\n"
        "name DETDLL.DL\n"
        "file DETDL.OBJ\n"
        "export DetTouch='_DetTouch@0'\n"
        "option nodefaultlibs\n"
        "option start='_DetMain@12'\n",
    )

    write_crlf(
        tmp / "DIVZ.C",
        "extern void dos_print(const char *text);\n"
        "#pragma aux dos_print = \\\n"
        '    "mov ah, 9" \\\n'
        '    "int 21h" \\\n'
        "    parm [edx] \\\n"
        "    modify [eax];\n\n"
        "extern void do_idiv0(void);\n"
        "#pragma aux do_idiv0 = \\\n"
        '    "xor ecx, ecx" \\\n'
        '    "mov eax, 100" \\\n'
        '    "cdq" \\\n'
        '    "idiv ecx" \\\n'
        "    modify [eax ecx edx];\n\n"
        "typedef long (__stdcall *divz_filter_t)(void *ep);\n"
        "extern char * __stdcall GetCommandLineA(void);\n"
        "extern divz_filter_t __stdcall "
        "SetUnhandledExceptionFilter(\n"
        "    divz_filter_t filter);\n"
        "extern void __stdcall ExitProcess(unsigned long "
        "code);\n"
        "extern int __stdcall DetTouch(void);\n\n"
        "static int has_flag_f(const char *cmd)\n"
        "{\n"
        "    if (!cmd)\n"
        "        return 0;\n"
        "    if (*cmd == '\"') {\n"
        "        cmd++;\n"
        "        while (*cmd && *cmd != '\"')\n"
        "            cmd++;\n"
        "        if (*cmd == '\"')\n"
        "            cmd++;\n"
        "    } else {\n"
        "        while (*cmd && *cmd != ' ' && *cmd != '\\t')\n"
        "            cmd++;\n"
        "    }\n"
        "    while (*cmd) {\n"
        "        if (*cmd == 'F')\n"
        "            return 1;\n"
        "        cmd++;\n"
        "    }\n"
        "    return 0;\n"
        "}\n\n"
        "static long __stdcall divz_filter(void *ep)\n"
        "{\n"
        "    (void)ep;\n"
        '    dos_print("FILTER_RAN\\r\\n$");\n'
        "    return 1L;\n"
        "}\n\n"
        "void mainCRTStartup(void)\n"
        "{\n"
        "    DetTouch();\n"
        "    if (has_flag_f(GetCommandLineA()))\n"
        "        SetUnhandledExceptionFilter(divz_filter);\n"
        "    do_idiv0();\n"
        "    ExitProcess(1UL);\n"
        "}\n",
    )
    write_crlf(
        tmp / "DIVZ.LNK",
        "format windows nt\n"
        "name DIVZ.PE\n"
        "file DIVZ.OBJ\n"
        "import '_GetCommandLineA@0' KERNEL32.GetCommandLineA\n"
        "import '_SetUnhandledExceptionFilter@4' "
        "KERNEL32.SetUnhandledExceptionFilter\n"
        "import '_ExitProcess@4' KERNEL32.ExitProcess\n"
        "import '_DetTouch@0' DETDLL.DetTouch\n"
        "option nodefaultlibs\n"
        "option start=_mainCRTStartup\n",
    )

    write_crlf(
        tmp / "CMDQ.C",
        "extern char * __stdcall GetCommandLineA(void);\n"
        "extern unsigned short * __stdcall "
        "GetCommandLineW(void);\n"
        "extern unsigned long __stdcall GetStdHandle(unsigned "
        "long std_handle);\n"
        "extern int __stdcall WriteFile(unsigned long file, "
        "const void *buf,\n"
        "                               unsigned long count, "
        "unsigned long *written,\n"
        "                               void *overlapped);\n"
        "extern void __stdcall ExitProcess(unsigned long "
        "code);\n"
        "extern int __getmainargs(int *argc, char ***argv, char "
        "***envp,\n"
        "                         int dowildcard, void "
        "*startinfo);\n\n"
        "static int str_eq(const char *a, const char *b)\n"
        "{\n"
        "    while (*a && *a == *b) {\n"
        "        a++;\n"
        "        b++;\n"
        "    }\n"
        "    return *a == *b;\n"
        "}\n\n"
        "static int str_contains(const char *hay, const char "
        "*needle)\n"
        "{\n"
        "    const char *h;\n"
        "    const char *n;\n"
        "    for (; *hay; hay++) {\n"
        "        h = hay;\n"
        "        n = needle;\n"
        "        while (*n && *h == *n) {\n"
        "            h++;\n"
        "            n++;\n"
        "        }\n"
        "        if (!*n)\n"
        "            return 1;\n"
        "    }\n"
        "    return 0;\n"
        "}\n\n"
        "void mainCRTStartup(void)\n"
        "{\n"
        "    char *cmdA;\n"
        "    unsigned short *cmdW;\n"
        "    int argc = 0;\n"
        "    char **argv = (char **)0;\n"
        "    char **envp = (char **)0;\n"
        "    int start_info = 0;\n"
        "    unsigned long written = 0;\n"
        "    unsigned long h;\n\n"
        "    cmdA = GetCommandLineA();\n"
        "    cmdW = GetCommandLineW();\n"
        "    __getmainargs(&argc, &argv, &envp, 0, "
        "&start_info);\n"
        "    if (!cmdA || cmdA[0] != '\"' || !cmdW || cmdW[0] "
        "!= (unsigned short)'\"')\n"
        "        ExitProcess(1UL);\n"
        "    if (argc != 2 || !argv || !argv[0] || !argv[1])\n"
        "        ExitProcess(1UL);\n"
        '    if (!str_eq(argv[1], "ok") || '
        '!str_contains(argv[0], "Long Folder Name"))\n'
        "        ExitProcess(1UL);\n"
        "    h = GetStdHandle(0xFFFFFFF5UL);\n"
        '    WriteFile(h, "CMDQ_OK\\r\\n", 9UL, &written, (void '
        '*)0);\n'
        "    ExitProcess(0UL);\n"
        "}\n",
    )
    write_crlf(
        tmp / "CMDQ.LNK",
        "format windows nt\n"
        "name CMDQ.PE\n"
        "file CMDQ.OBJ\n"
        "import '_GetCommandLineA@0' KERNEL32.GetCommandLineA\n"
        "import '_GetCommandLineW@0' KERNEL32.GetCommandLineW\n"
        "import '_GetStdHandle@4' KERNEL32.GetStdHandle\n"
        "import '_WriteFile@20' KERNEL32.WriteFile\n"
        "import '_ExitProcess@4' KERNEL32.ExitProcess\n"
        "import ___getmainargs MSVCRT.__getmainargs\n"
        "option nodefaultlibs\n"
        "option start=_mainCRTStartup\n",
    )

    shutil.copy2(BIN / "KERNEL32.DL", tmp / "KERNEL32.DL")
    shutil.copy2(BIN / "USER32.DL", tmp / "USER32.DL")
    shutil.copy2(BIN / "MSVCRT.DL", tmp / "MSVCRT.DL")
    lfn_dir = tmp / "Long Folder Name"
    lfn_dir.mkdir(exist_ok=True)
    shutil.copy2(BIN / "KERNEL32.DL", lfn_dir / "KERNEL32.DL")
    shutil.copy2(BIN / "MSVCRT.DL", lfn_dir / "MSVCRT.DL")

    bat = [
        "@echo off",
        "T:",
        "cd T:\\",
        "wcl386 -zq -l=dos4g -bt=dos LEAPP.C > T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
    ]
    for stem, _, _ in dll_specs:
        bat += [
            f"wcc386 -zq -s -ecc -bt=nt {stem}.C >> "
            f"T:\\BUILD.LOG",
            "if errorlevel 1 goto bad",
            f"wlink option quiet @{stem}.LNK >> T:\\BUILD.LOG",
            "if errorlevel 1 goto bad",
        ]
    bat += [
        "wcc386 -zq -s -ecc -bt=nt -i=R:\\sdk APP.C >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wlink option quiet @APP.LNK >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wcc386 -zq -s -ecc -bt=nt APPMIN.C >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wlink option quiet @APPMIN.LNK >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wcc386 -zq -s -ecc -bt=nt DETDL.C >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wlink option quiet @DETDL.LNK >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wcc386 -zq -s -ecc -bt=nt DIVZ.C >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wlink option quiet @DIVZ.LNK >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wcc386 -zq -s -ecc -bt=nt CMDQ.C >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "wlink option quiet @CMDQ.LNK >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zbind.exe -c LEAPP.EXE LEBND.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 LEBND.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "T:\\LEBND.EXE > T:\\LE.LOG",
        "if errorlevel 38 goto le_bad",
        "if not errorlevel 37 goto le_bad",
        "echo LEBND OK > T:\\RESULT.LOG",
        "goto le_done",
        ":le_bad",
        "echo LEBND FAIL > T:\\RESULT.LOG",
        ":le_done",
        "R:\\bin\\zbind.exe -c APP.PE APPBND.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 APPBND.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zbind.exe -c APPMIN.PE MINBND.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 MINBND.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zbind.exe -c DIVZ.PE DIVZBND.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 DIVZBND.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zbind.exe -c CMDQ.PE CMDQBND.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 CMDQBND.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zbind.exe -c UNRSYM.PE UNRSYM.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 UNRSYM.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zbind.exe -c UNRLNG.PE UNRLNG.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 UNRLNG.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zbind.exe -c UNRORD.PE UNRORD.EXE >> "
        "T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        "R:\\bin\\zconf.exe /B0 UNRORD.EXE >> T:\\BUILD.LOG",
        "if errorlevel 1 goto bad",
        # Scenario 1: .DL priority over co-located .DLL (next
        # to EXE + SUB\)
        "mkdir T:\\S1 > NUL",
        "mkdir T:\\S1\\SUB > NUL",
        "copy T:\\APPBND.EXE T:\\S1\\APPBND.EXE > NUL",
        "copy T:\\APP.PE T:\\S1\\APP.PE > NUL",
        "copy T:\\IMPGD.DLL T:\\S1\\IMPDLL.DL > NUL",
        "copy T:\\TGTGD.DLL T:\\S1\\TGTDLL.DL > NUL",
        "copy T:\\PLGGD.DLL T:\\S1\\PLUGDLL.DL > NUL",
        "copy T:\\SUBGD.DLL T:\\S1\\SUB\\SUBPLUG.DL > NUL",
        "copy T:\\FWD.BIN T:\\S1\\FWDDLL.DL > NUL",
        "copy T:\\IMPBD.DLL T:\\S1\\IMPDLL.DLL > NUL",
        "copy T:\\TGTBD.DLL T:\\S1\\TGTDLL.DLL > NUL",
        "copy T:\\PLGBD.DLL T:\\S1\\PLUGDLL.DLL > NUL",
        "copy T:\\SUBBD.DLL T:\\S1\\SUB\\SUBPLUG.DLL > NUL",
        "copy T:\\FWD.BIN T:\\S1\\FWDDLL.DLL > NUL",
        "cd T:\\S1",
        "T:\\S1\\APPBND.EXE > T:\\S1_PMX.LOG",
        "if errorlevel 1 echo S1_PMX FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo S1_PMX OK >> T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe T:\\S1\\APP.PE > T:\\S1_NAT.LOG",
        "if errorlevel 1 echo S1_NAT FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo S1_NAT OK >> T:\\RESULT.LOG",
        # Scenario 2: .DLL fallback when .DL is absent (next to
        # EXE + SUB\)
        "mkdir T:\\S2 > NUL",
        "mkdir T:\\S2\\SUB > NUL",
        "copy T:\\APPBND.EXE T:\\S2\\APPBND.EXE > NUL",
        "copy T:\\APP.PE T:\\S2\\APP.PE > NUL",
        "copy T:\\IMPGD.DLL T:\\S2\\IMPDLL.DLL > NUL",
        "copy T:\\TGTGD.DLL T:\\S2\\TGTDLL.DLL > NUL",
        "copy T:\\PLGGD.DLL T:\\S2\\PLUGDLL.DLL > NUL",
        "copy T:\\SUBGD.DLL T:\\S2\\SUB\\SUBPLUG.DLL > NUL",
        "copy T:\\FWD.BIN T:\\S2\\FWDDLL.DLL > NUL",
        "cd T:\\S2",
        "T:\\S2\\APPBND.EXE > T:\\S2_PMX.LOG",
        "if errorlevel 1 echo S2_PMX FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo S2_PMX OK >> T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe T:\\S2\\APP.PE > T:\\S2_NAT.LOG",
        "if errorlevel 1 echo S2_NAT FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo S2_NAT OK >> T:\\RESULT.LOG",
        # Scenario 3: Pass 1 CWD .DL beats <exe_dir>\IMPDLL.DLL
        "mkdir T:\\S3 > NUL",
        "mkdir T:\\S3\\BIN > NUL",
        "copy T:\\MINBND.EXE T:\\S3\\BIN\\MINBND.EXE > NUL",
        "copy T:\\APPMIN.PE T:\\S3\\BIN\\APPMIN.PE > NUL",
        "copy T:\\IMPBD.DLL T:\\S3\\BIN\\IMPDLL.DLL > NUL",
        "copy T:\\IMPGD.DLL T:\\S3\\IMPDLL.DL > NUL",
        "cd T:\\S3",
        "BIN\\MINBND.EXE > T:\\S3_PMX.LOG",
        "if errorlevel 1 echo S3_PMX FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo S3_PMX OK >> T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe BIN\\APPMIN.PE > T:\\S3_NAT.LOG",
        "if errorlevel 1 echo S3_NAT FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo S3_NAT OK >> T:\\RESULT.LOG",
        # Scenario 4: missing both .DL and .DLL
        "mkdir T:\\S4 > NUL",
        "cd T:\\S4",
        "T:\\MINBND.EXE > T:\\S4_PMX.LOG",
        "if errorlevel 255 echo S4_PMX OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo S4_PMX FAIL >> "
        "T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe T:\\APPMIN.PE > T:\\S4_NAT.LOG",
        "if errorlevel 255 echo S4_NAT OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo S4_NAT FAIL >> "
        "T:\\RESULT.LOG",
        "cd T:\\",
        # Scenario 5: a .ZLL file is not searched
        "mkdir T:\\S5 > NUL",
        "copy T:\\MINBND.EXE T:\\S5\\MINBND.EXE > NUL",
        "copy T:\\APPMIN.PE T:\\S5\\APPMIN.PE > NUL",
        "copy T:\\IMPGD.DLL T:\\S5\\IMPDLL.ZLL > NUL",
        "cd T:\\S5",
        "MINBND.EXE > T:\\S5_PMX.LOG",
        "if errorlevel 255 echo S5_PMX OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo S5_PMX FAIL >> "
        "T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe APPMIN.PE > T:\\S5_NAT.LOG",
        "if errorlevel 255 echo S5_NAT OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo S5_NAT FAIL >> "
        "T:\\RESULT.LOG",
        "cd T:\\",
        # Z1: integer divide-by-zero + DLL_PROCESS_DETACH +
        # UnhandledExceptionFilter
        "T:\\DIVZBND.EXE > T:\\Z1_DEF.LOG",
        "if errorlevel 149 goto z1_def_bad",
        "if not errorlevel 148 goto z1_def_bad",
        "echo Z1_DEF OK >> T:\\RESULT.LOG",
        "goto z1_def_done",
        ":z1_def_bad",
        "echo Z1_DEF FAIL >> T:\\RESULT.LOG",
        ":z1_def_done",
        "T:\\DIVZBND.EXE F > T:\\Z1_FLT.LOG",
        "if errorlevel 149 goto z1_flt_bad",
        "if not errorlevel 148 goto z1_flt_bad",
        "echo Z1_FLT OK >> T:\\RESULT.LOG",
        "goto z1_flt_done",
        ":z1_flt_bad",
        "echo Z1_FLT FAIL >> T:\\RESULT.LOG",
        ":z1_flt_done",
        # Z3: GetCommandLineA/W + __getmainargs from a folder
        # with spaces
        'copy T:\\CMDQBND.EXE "T:\\Long Folder '
        'Name\\CMDQBND.EXE" > NUL',
        'cd "T:\\Long Folder Name"',
        "CMDQBND.EXE ok > T:\\Z3_CMD.LOG",
        "if errorlevel 1 echo Z3_CMD FAIL >> T:\\RESULT.LOG",
        "if not errorlevel 1 echo Z3_CMD OK >> T:\\RESULT.LOG",
        "cd T:\\",
        # Z4: unresolved PE import by symbol and by ordinal
        "copy T:\\IMPGD.DLL T:\\S1\\IMPDLL_LONGNAME_TEST.DL > "
        "NUL",
        "copy T:\\UNRSYM.EXE T:\\S1\\UNRSYM.EXE > NUL",
        "copy T:\\UNRSYM.PE T:\\S1\\UNRSYM.PE > NUL",
        "copy T:\\UNRLNG.EXE T:\\S1\\UNRLNG.EXE > NUL",
        "copy T:\\UNRLNG.PE T:\\S1\\UNRLNG.PE > NUL",
        "copy T:\\UNRORD.EXE T:\\S1\\UNRORD.EXE > NUL",
        "copy T:\\UNRORD.PE T:\\S1\\UNRORD.PE > NUL",
        "cd T:\\S1",
        "T:\\S1\\UNRSYM.EXE > T:\\Z4_SYM.LOG",
        "if errorlevel 255 echo Z4_SYM_PMX OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo Z4_SYM_PMX FAIL >> "
        "T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe T:\\S1\\UNRSYM.PE > "
        "T:\\Z4_SYMN.LOG",
        "if errorlevel 255 echo Z4_SYM_NAT OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo Z4_SYM_NAT FAIL >> "
        "T:\\RESULT.LOG",
        "T:\\S1\\UNRLNG.EXE > T:\\Z4_LNG.LOG",
        "if errorlevel 255 echo Z4_LNG_PMX OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo Z4_LNG_PMX FAIL >> "
        "T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe T:\\S1\\UNRLNG.PE > "
        "T:\\Z4_LNGN.LOG",
        "if errorlevel 255 echo Z4_LNG_NAT OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo Z4_LNG_NAT FAIL >> "
        "T:\\RESULT.LOG",
        "T:\\S1\\UNRORD.EXE > T:\\Z4_ORD.LOG",
        "if errorlevel 255 echo Z4_ORD_PMX OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo Z4_ORD_PMX FAIL >> "
        "T:\\RESULT.LOG",
        "R:\\bin\\zrdxdpmi.exe T:\\S1\\UNRORD.PE > "
        "T:\\Z4_ORDN.LOG",
        "if errorlevel 255 echo Z4_ORD_NAT OK >> T:\\RESULT.LOG",
        "if not errorlevel 255 echo Z4_ORD_NAT FAIL >> "
        "T:\\RESULT.LOG",
        "cd T:\\",
    ]
    if sys.platform == "win32":
        prepare_dual_apps(tmp, run_native=False)
        bat += [
            "T:\\DUALAPP.EXE /? > T:\\DUAL1.LOG",
            "if errorlevel 1 goto bad",
        ]
        if (tmp / "DUALUPX.EXE").exists():
            bat += [
                "T:\\DUALUPX.EXE /? > T:\\DUAL2.LOG",
                "if errorlevel 1 goto bad",
            ]
    bat += [
        "echo OK > T:\\STATUS.TXT",
        "goto end",
        ":bad",
        "cd T:\\",
        "echo FAIL > T:\\STATUS.TXT",
        ":end",
    ]
    write_crlf(tmp / "RUN.BAT", "\n".join(bat) + "\n")


def run_dosbox(tmp, bat, timeout=300):
    """Run a batch file of tmp (T:) in hidden DOSBox-X; ROOT is
    R:."""
    dosconf = Path(os.environ.get("ZRDX_DOSCONF",
                                  r"C:\DOSBox-X\dosbox-x.conf"))
    dosbox = (
        os.environ.get("ZRDX_DOSBOX")
        or shutil.which("dosbox-x")
        or r"C:\DOSBox-X\dosbox-x.exe"
    )
    drive_c = Path(os.environ.get("ZRDX_DRIVE_C", r"C:\dos\c"))
    drive_d = Path(os.environ.get("ZRDX_DRIVE_D",
                                  r"C:\dos\c\TOOLS"))

    for label, p in (
        ("DOSBox-X config", dosconf),
        ("DOSBox-X", Path(dosbox)),
        ("Drive C", drive_c),
        ("Drive D", drive_d),
    ):
        if not p.exists():
            raise RuntimeError(label + " not found: " + str(p))

    orig = dosconf.read_text(errors="replace")
    base = re.split(r"(?m)^\[autoexec\]\s*$", orig)[0]
    for k, v in (
        ("core", "auto"),
        ("cycles", "max"),
        ("lfn", "true"),
        ("lastdrive", "z"),
    ):
        base = re.sub(r"(?m)^" + re.escape(k) + r"\s*=.*$",
                      k + " = " + v, base)
    auto = (
        "[autoexec]\n"
        "@echo off\n"
        f"mount -q C {drive_c}\n"
        f"mount -q D {drive_d}\n"
        f"mount -q R {ROOT}\n"
        f"mount -q T {tmp}\n"
        "set WATCOM=D:\\WATCOM\n"
        "set INCLUDE=D:\\WATCOM\\H\n"
        "set EDPATH=D:\\WATCOM\\EDDAT\n"
        "set PATH=C:\\TOOLS;C:\\BIN;D:\\;D:\\WATCOM\\BINW;"
        "Z:\\;Z:\\SYSTEM;Z:\\BIN;Z:\\DOS\n"
        f"call T:\\{bat}\n"
        "exit\n"
    )
    conf = tmp / "DOSBOX.CON"
    conf.write_bytes(
        (base.replace("\r\n", "\n") + auto)
        .replace("\n", "\r\n")
        .encode("ascii", errors="ignore")
    )

    env = dict(os.environ, SDL_VIDEODRIVER="dummy",
               SDL_AUDIODRIVER="dummy")
    kw, flags = hidden_startup()
    with (tmp / "HOST.LOG").open("w") as hlog:
        subprocess.run(
            [str(dosbox), "-conf", str(conf), "-nogui",
             "-nomenu"],
            stdout=hlog,
            stderr=subprocess.STDOUT,
            env=env,
            creationflags=flags,
            timeout=timeout,
            check=True,
            **kw,
        )


def test_dos_dl(tmp):
    """Build fixtures and run all .DL/.DLL scenarios in hidden
    DOSBox-X."""
    write_dos_fixtures(tmp)
    run_dosbox(tmp, "RUN.BAT")

    status = tmp / "STATUS.TXT"
    if (not status.exists()
            or status.read_text(errors="replace").strip()
            != "OK"):
        for name in ("BUILD.LOG", "RESULT.LOG", "HOST.LOG"):
            p = tmp / name
            if p.exists():
                sys.stderr.write(
                    f"=== {name} ===\n"
                    + p.read_text(errors="replace") + "\n")
        raise RuntimeError("DOSBox-X RUN.BAT failed")

    res = (tmp / "RESULT.LOG").read_text(errors="replace")
    if "FAIL" in res:
        for p in sorted(tmp.glob("*.LOG")):
            sys.stderr.write(
                f"=== {p.name} ===\n"
                + p.read_text(errors="replace") + "\n")
    assert "FAIL" not in res, res
    for tag in (
        "LEBND OK",
        "S1_PMX OK",
        "S1_NAT OK",
        "S2_PMX OK",
        "S2_NAT OK",
        "S3_PMX OK",
        "S3_NAT OK",
        "S4_PMX OK",
        "S4_NAT OK",
        "S5_PMX OK",
        "S5_NAT OK",
        "Z1_DEF OK",
        "Z1_FLT OK",
        "Z3_CMD OK",
        "Z4_SYM_PMX OK",
        "Z4_SYM_NAT OK",
        "Z4_LNG_PMX OK",
        "Z4_LNG_NAT OK",
        "Z4_ORD_PMX OK",
        "Z4_ORD_NAT OK",
    ):
        assert tag in res, (tag, res)

    for name in ("S1_PMX.LOG", "S1_NAT.LOG", "S2_PMX.LOG",
                 "S2_NAT.LOG"):
        text = (tmp / name).read_text(errors="replace")
        assert "DL_OK" in text, (name, text)

    for name in ("S3_PMX.LOG", "S3_NAT.LOG"):
        text = (tmp / name).read_text(errors="replace")
        assert "MIN_OK" in text, (name, text)

    for name in ("S4_PMX.LOG", "S4_NAT.LOG", "S5_PMX.LOG",
                 "S5_NAT.LOG"):
        text = (tmp / name).read_text(errors="replace")
        assert "can't open PE DLL: IMPDLL.DLL" in text, (name,
                                                         text)

    z1_def = (tmp / "Z1_DEF.LOG").read_text(errors="replace")
    assert "Unhandled exception C0000094 at " in z1_def, z1_def
    assert "DETACH_RAN" in z1_def, z1_def

    z1_flt = (tmp / "Z1_FLT.LOG").read_text(errors="replace")
    assert "FILTER_RAN" in z1_flt, z1_flt
    assert "Unhandled exception C0000094 at " in z1_flt, z1_flt
    assert "DETACH_RAN" in z1_flt, z1_flt

    z3_cmd = (tmp / "Z3_CMD.LOG").read_text(errors="replace")
    assert "CMDQ_OK" in z3_cmd, z3_cmd

    for name in ("Z4_SYM.LOG", "Z4_SYMN.LOG"):
        text = (tmp / name).read_text(errors="replace")
        assert ("unresolved PE import: IMPDLL.DLL!MissingSym"
                in text), (name, text)

    want_lng = (
        "unresolved PE import: IMPDLL_LONGNAME_TEST.DLL!"
        "VeryLongUnresolvedImportSymbolName_Exceeding64Bytes_"
    )
    for name in ("Z4_LNG.LOG", "Z4_LNGN.LOG"):
        text = (tmp / name).read_text(errors="replace")
        assert want_lng in text, (name, text)

    for name in ("Z4_ORD.LOG", "Z4_ORDN.LOG"):
        text = (tmp / name).read_text(errors="replace")
        assert ("unresolved PE import: IMPDLL.DLL!#77"
                in text), (name, text)

    if sys.platform == "win32":
        dual1 = (tmp / "DUAL1.LOG").read_text(errors="replace")
        assert ("Zurenava DOS extender setup utility"
                in dual1), dual1
        if (tmp / "DUALUPX.EXE").exists():
            dual2 = (tmp / "DUAL2.LOG").read_text(
                errors="replace")
            assert ("Zurenava DOS extender setup utility"
                    in dual2), dual2


def main():
    with tempfile.TemporaryDirectory(prefix="zrdxdl_h_") as tmp:
        test_host_tools(Path(tmp))
    with tempfile.TemporaryDirectory(prefix="zrdxdl_d_") as tmp:
        test_dos_dl(Path(tmp))
    print("dl OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
