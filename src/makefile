# ZRDX OSE build file for Open Watcom wmake
#
# Tools (must be in PATH):
#   NASM 0.98.39 (other versions may produce different OMF
#   objects),
#   Open Watcom 1.9 or later: wmake, wlink, wcc, wcc386, wcl,
#   wcl386. Set the WATCOM environment variable.
#   UPX (packs the stubs and the tools).
#   The dual tools (zbind, zconf, aligner) are built first by the
#   host script MKTOOLS.PY (MinGW-w64 i686): ZBIND0.EXE,
#   ZCONF0.EXE and ALIGN0.EXE. They run here under zrdxdpmi.exe,
#   which needs KERNEL32.DL and MSVCRT.DL: the makefile copies
#   them from ..\bin into this directory.
#
# Usage:
#   python MKTOOLS.PY          build ZBIND0/ZCONF0/ALIGN0.EXE
#   wmake                      build binder\zbind.exe, zconf.exe,
#                              aligner.exe (dual Win32 + DOS,
#                              stub-pmx bound), zrdxdpmi.exe
#                              (host + PE loader) and the stubs
#                              (stub-le.exe, stub-pe.exe,
#                              stub-pmx.exe, stub-rdf.exe) in
#                              binder\. On Windows, run
#                              build.bat.
#   Stubs are packed to 14.5 KB, stub-pmx to 19 KB; see
#   docs/BUILD.MD.
#   wmake install              copy binder\ tools/stubs,
#                              zconf.exe and zrdxdpmi.exe
#                              to ..\bin
#   wmake clean                remove intermediate files and
#                              built programs
#
# zbind.exe reads the stubs (stub-le.exe, stub-pe.exe,
# stub-pmx.exe, stub-rdf.exe) from the directory where zbind
# itself lives, so they must be copied together.
#
# Settings of a bound program (zconf) are stored in the last
# 14 bytes of the program (signature "ZRDX", written by zbind),
# so the stub may be packed.

NASMOPT = -O9
NASM    = nasm $(NASMOPT) -f obj
WLINK   = wlink option quiet
UPX     = upx --8086 --ultra-brute --no-lzma --overlay=strip
UPXPE   = upx -9 --strip-relocs=0
# User-approved 14.5 KB packed-file ceiling; runtime limits are
# unchanged.
PSTUBSZ = 14848
# Approved 2026-11-05: stub-pmx (PE DLL service) only, 36 pages;
# 37 pages (18944) approved 2026-11-11 for TLS callbacks and
# DLLs; 38 pages (19456) for .DL -> .DLL lookup.
PMXSZ   = 19456

# A failed command must not make wmake ask "Should this file be
# deleted [Yes/No]" (a batch hangs on it): erase the target.
.ERASE

# The stubs are padded and the tools are bound by zrdxdpmi.exe
# (it runs the PE tools ALIGN0.EXE and ZCONF0.EXE).
ALIGN = zrdxdpmi.exe align0.exe
BIND  = binder\zbind.exe -c -y -pmx
SELF  = zrdxdpmi.exe binder\zbindp.exe -c -y -pmx
B0    = zrdxdpmi.exe zconf0.exe /B0

all: zrdxdpmi.exe binder\stub-le.exe binder\stub-pe.exe &
	binder\stub-pmx.exe binder\stub-rdf.exe binder\zbind.exe &
	zconf.exe aligner.exe kernel32.dl msvcrt.dl .SYMBOLIC

# Targets built before UPX packing (build.bat on a Windows host
# packs, aligns and binds natively, see mkwin.py).
unpacked: zrdxdpmi.exe zrdx0.exe zrdxpe0.exe zrdxpm0.exe &
	zrdxrdf0.exe kernel32.dl msvcrt.dl .SYMBOLIC

kernel32.dl: ..\bin\kernel32.dl
	copy ..\bin\kernel32.dl kernel32.dl

msvcrt.dl: ..\bin\msvcrt.dl
	copy ..\bin\msvcrt.dl msvcrt.dl

# Padded stubs: the packed stub, aligned to its size limit.
binder\stub-le.exe: zrdxu.exe zrdxdpmi.exe align0.exe &
		kernel32.dl msvcrt.dl
	copy zrdxu.exe binder\stub-le.exe
	$(ALIGN) binder\stub-le.exe $(PSTUBSZ)

binder\stub-pe.exe: zrdxpu.exe zrdxdpmi.exe align0.exe &
		kernel32.dl msvcrt.dl
	copy zrdxpu.exe binder\stub-pe.exe
	$(ALIGN) binder\stub-pe.exe $(PSTUBSZ)

binder\stub-pmx.exe: zrdxpmu.exe zrdxdpmi.exe align0.exe &
		kernel32.dl msvcrt.dl
	copy zrdxpmu.exe binder\stub-pmx.exe
	$(ALIGN) binder\stub-pmx.exe $(PMXSZ)

binder\stub-rdf.exe: zrdxru.exe zrdxdpmi.exe align0.exe &
		kernel32.dl msvcrt.dl
	copy zrdxru.exe binder\stub-rdf.exe
	$(ALIGN) binder\stub-rdf.exe $(PSTUBSZ)

# The dual tools: the packed PE tool bound with stub-pmx (zbind
# binds itself; the stubs are next to binder\zbind.exe).
binder\zbind.exe: binder\zbindp.exe binder\stub-le.exe &
		binder\stub-pe.exe binder\stub-pmx.exe &
		binder\stub-rdf.exe zconf0.exe &
		kernel32.dl msvcrt.dl
	$(SELF) binder\zbindp.exe binder\zbind.exe
	$(B0) binder\zbind.exe

zconf.exe: zconfp.exe binder\zbind.exe zconf0.exe
	$(BIND) zconfp.exe zconf.exe
	$(B0) zconf.exe

aligner.exe: alignp.exe binder\zbind.exe zconf0.exe
	$(BIND) alignp.exe aligner.exe
	$(B0) aligner.exe

# UPX-packed PE copies of the tools (packed before binding).
binder\zbindp.exe: zbind0.exe
	-del binder\zbindp.exe
	$(UPXPE) -o binder\zbindp.exe zbind0.exe

zconfp.exe: zconf0.exe
	-del zconfp.exe
	$(UPXPE) -o zconfp.exe zconf0.exe

alignp.exe: align0.exe
	-del alignp.exe
	$(UPXPE) -o alignp.exe align0.exe

zrdxu.exe: zrdx0.exe
	-del zrdxu.exe
	$(UPX) -o zrdxu.exe zrdx0.exe

zrdxpu.exe: zrdxpe0.exe
	-del zrdxpu.exe
	-del zrdxpm0.exe
	-del zrdxpmu.exe
	$(UPX) -o zrdxpu.exe zrdxpe0.exe

zrdxpmu.exe: zrdxpm0.exe
	-del zrdxpmu.exe
	$(UPX) -o zrdxpmu.exe zrdxpm0.exe

zrdxpm0.exe: zrdxpm.obj
	$(WLINK) name zrdxpm0.exe format dos file zrdxpm.obj

zrdxpe0.exe: zrdxpe.obj
	$(WLINK) name zrdxpe0.exe format dos file zrdxpe.obj

zrdxru.exe: zrdxrdf0.exe
	-del zrdxru.exe
	$(UPX) -o zrdxru.exe zrdxrdf0.exe

# Product: host + PE loader + DLL service in one image
zrdxdpmi.exe: zrdxnp.obj
	$(WLINK) name zrdxdpmi.exe format dos file zrdxnp.obj

zrdxrdf0.exe: zrdxrdf.obj
	$(WLINK) name zrdxrdf0.exe format dos file zrdxrdf.obj

zrdx0.exe: zrdx.obj
	$(WLINK) name zrdx0.exe format dos file zrdx.obj

zrdx.obj: zrdx.asm prot.inc segdefs.asm layout.inc traps.inc &
	autolbl.inc &
	protdata.asm closerec.asm prothand.asm prothan2.asm &
	realhand.asm gmacros.asm &
	dpmifunc.asm dpmifun2.asm vcpiemu.asm mem.asm protinit.asm &
	realinit.asm realini2.asm &
	leldr.asm extender.asm extende2.asm vendor.asm smm.asm &
	swapmm.asm segend.asm
	$(NASM) zrdx.asm -o zrdx.obj

zrdxpe.obj: zrdxpe.asm prot.inc segdefs.asm layout.inc &
	traps.inc autolbl.inc &
	protdata.asm closerec.asm prothand.asm prothan2.asm &
	realhand.asm gmacros.asm &
	dpmifunc.asm dpmifun2.asm vcpiemu.asm mem.asm protinit.asm &
	realinit.asm realini2.asm &
	peldr.asm peload.asm extender.asm extende2.asm vendor.asm &
	smm.asm swapmm.asm segend.asm
	$(NASM) zrdxpe.asm -o zrdxpe.obj

zrdxpm.obj: zrdxpm.asm zrdxpe.asm prot.inc segdefs.asm &
	layout.inc &
	traps.inc autolbl.inc protdata.asm closerec.asm prothand.asm &
	prothan2.asm &
	realhand.asm gmacros.asm dpmifunc.asm dpmifun2.asm &
	vcpiemu.asm mem.asm &
	protinit.asm realinit.asm realini2.asm peldr.asm peload.asm &
	pereg.asm &
	peexp.asm peimp.asm extender.asm extende2.asm vendor.asm &
	smm.asm swapmm.asm segend.asm
	$(NASM) zrdxpm.asm -o zrdxpm.obj

zrdxnp.obj: zrdxnp.asm prot.inc segdefs.asm &
	layout.inc &
	traps.inc autolbl.inc protdata.asm closerec.asm prothand.asm &
	prothan2.asm &
	realhand.asm gmacros.asm dpmifunc.asm dpmifun2.asm &
	vcpiemu.asm mem.asm &
	protinit.asm realinit.asm realini2.asm nathost.asm &
	nathost2.asm peldr.asm peload.asm &
	pereg.asm peexp.asm peimp.asm extender.asm extende2.asm &
	vendor.asm smm.asm &
	swapmm.asm segend.asm
	$(NASM) zrdxnp.asm -o zrdxnp.obj

zrdxdpmi.obj: zrdxdpmi.asm prot.inc segdefs.asm layout.inc &
	traps.inc autolbl.inc protdata.asm closerec.asm &
	prothand.asm prothan2.asm realhand.asm gmacros.asm &
	dpmifunc.asm dpmifun2.asm &
	vcpiemu.asm mem.asm protinit.asm realinit.asm realini2.asm &
	nathost.asm nathost2.asm smm.asm swapmm.asm segend.asm
	$(NASM) zrdxdpmi.asm -o zrdxdpmi.obj

zrdxrdf.obj: zrdxrdf.asm prot.inc segdefs.asm layout.inc &
	traps.inc autolbl.inc &
	protdata.asm closerec.asm prothand.asm prothan2.asm &
	realhand.asm gmacros.asm &
	dpmifunc.asm dpmifun2.asm vcpiemu.asm mem.asm protinit.asm &
	realinit.asm realini2.asm &
	rdfldr.asm extender.asm extende2.asm vendor.asm smm.asm &
	swapmm.asm segend.asm
	$(NASM) zrdxrdf.asm -o zrdxrdf.obj

install: .SYMBOLIC
	copy binder\zbind.exe ..\bin\zbind.exe
	copy binder\stub-le.exe ..\bin\stub-le.exe
	copy binder\stub-pe.exe ..\bin\stub-pe.exe
	copy binder\stub-pmx.exe ..\bin\stub-pmx.exe
	copy binder\stub-rdf.exe ..\bin\stub-rdf.exe
	copy zconf.exe ..\bin\zconf.exe
	copy zrdxdpmi.exe ..\bin\zrdxdpmi.exe

clean: .SYMBOLIC
	-del *.obj
	-del *.err
	-del *.map
	-del *.o
	-del zrdx0.exe
	-del zrdxu.exe
	-del zrdxpe.exe
	-del zrdxrdf.exe
	-del zrdxpe0.exe
	-del zrdxpu.exe
	-del zrdxpm0.exe
	-del zrdxpmu.exe
	-del zrdxrdf0.exe
	-del zrdxru.exe
	-del aligner.exe
	-del alignp.exe
	-del zconf.exe
	-del zconfp.exe
	-del *0.exe
	-del kernel32.dl
	-del msvcrt.dl
	-del zrdxdpmi.exe
	-del binder\zbind.exe
	-del binder\zbindp.exe
	-del binder\stub-le.exe
	-del binder\stub-pe.exe
	-del binder\stub-pmx.exe
	-del binder\stub-rdf.exe
