# ZRDX OSE build file for Open Watcom wmake
#
# Tools (must be in PATH):
#   NASM 0.98.39 (other versions may produce different OMF
#   objects),
#   Open Watcom 1.9 or later: wmake, wlink, wcc, wcc386, wcl,
#   wcl386. Set the WATCOM environment variable.
#   UPX (packs the stubs, zconf.exe and zbind.exe).
#
# Usage:
#   wmake                      build binder\zbind.exe,
#                              binder\zbind32w.exe, zconf.exe,
#                              zconf32w.exe, zrdxdpmi.exe (host +
#                              PE loader) and the stubs
#                              (stub-le.exe, stub-pe.exe,
#                              stub-pmx.exe, stub-rdf.exe) in
#                              binder\. On Windows, run build.bat
#                              or pass HOSTCC="wcl386 -zq -ox -bt=nt -l=nt".
#   Stubs are packed to 14 KB, stub-pmx to 18 KB; see
#   docs/D09WORK.MD and docs/BUILD.MD.
#   wmake install              copy binder\ tools/stubs, zconf.exe,
#                              zconf32w.exe and zrdxdpmi.exe to
#                              ..\bin
#   wmake clean                remove intermediate files and
#                              built programs
#
# zbind.exe and zbind32w.exe read the stubs (stub-le.exe,
# stub-pe.exe, stub-pmx.exe, stub-rdf.exe) from the directory
# where zbind itself lives, so they must be copied together.
#
# Settings of a bound program (zconf) are stored in the last
# 14 bytes of the program (signature "ZRDX", written by zbind),
# so the stub may be packed.

NASMOPT = -O9
NASM    = nasm $(NASMOPT) -f obj
WLINK   = wlink option quiet
WCC     = wcc -zq -fr -ox -ml -bt=dos
WCC386  = wcc386 -zq -fr -ox -bt=nt
WCL     = wcl -zq -ox
WCL386  = wcl386 -zq -ox -bt=nt -l=nt
HOSTCC  = $(WCL) -ml
UPX     = upx --8086 --ultra-brute --no-lzma --overlay=strip
STUB    = zrdxu.exe
PESTUB  = zrdxpu.exe
PMXSTUB = zrdxpmu.exe
RDFSTUB = zrdxru.exe
# Binder requires whole 512-byte pages; round the old 29384
# ceiling down.
STUBSZ  = 29184
# User-approved 14 KB packed-file ceiling; runtime limits are
# unchanged.
PSTUBSZ = 14336
# Approved 2026-11-05: stub-pmx (PE DLL service) only, 36 pages;
# 37 pages (18944) approved 2026-11-11 for TLS callbacks and
# DLLs; 38 pages (19456) for .ZLL -> .DLL lookup.
PMXSZ   = 19456

# A failed command must not make wmake ask "Should this file be
# deleted [Yes/No]" (a batch hangs on it): erase the target.
.ERASE

all: binder\zbind.exe binder\zbind32w.exe zconf.exe zconf32w.exe &
	zrdxdpmi.exe binder\stub-le.exe binder\stub-pe.exe &
	binder\stub-pmx.exe binder\stub-rdf.exe .SYMBOLIC

# Targets compiled/linked by Open Watcom before UPX packing
# (used by build.bat when UPX runs on the host).
unpacked: binder\zbind.exe binder\zbind32w.exe zconf.exe &
	zconf32w.exe zrdxdpmi.exe aligner.exe align32w.exe &
	zrdx0.exe zrdxpe0.exe zrdxpm0.exe zrdxrdf0.exe .SYMBOLIC

align32w.exe: aligner\aligner.c
	$(WCL386) -fe=align32w.exe aligner\aligner.c

zcfg16.obj: zcfg.c zcfg.h
	$(WCC) -fo=zcfg16.obj zcfg.c

zcfg32.obj: zcfg.c zcfg.h
	$(WCC386) -fo=zcfg32.obj zcfg.c

zbind16.obj: binder\zbind.c zcfg.h
	$(WCC) -fo=zbind16.obj binder\zbind.c

zbind32.obj: binder\zbind.c zcfg.h
	$(WCC386) -fo=zbind32.obj binder\zbind.c

zconf16.obj: zconf.c zcfg.h
	$(WCC) -fo=zconf16.obj zconf.c

zconf32.obj: zconf.c zcfg.h
	$(WCC386) -fo=zconf32.obj zconf.c

binder\zbind.exe: zbind16.obj zcfg16.obj
	$(WCL) -ml -bt=dos -fe=binder\zbind.exe zbind16.obj zcfg16.obj
	-$(UPX) binder\zbind.exe

binder\zbind32w.exe: zbind32.obj zcfg32.obj
	$(WCL386) -fe=binder\zbind32w.exe zbind32.obj zcfg32.obj

binder\stub-le.exe: $(STUB)
	copy $(STUB) binder\stub-le.exe

binder\stub-pe.exe: $(PESTUB)
	copy $(PESTUB) binder\stub-pe.exe

binder\stub-pmx.exe: $(PMXSTUB)
	copy $(PMXSTUB) binder\stub-pmx.exe

binder\stub-rdf.exe: $(RDFSTUB)
	copy $(RDFSTUB) binder\stub-rdf.exe

zconf.exe: zconf16.obj zcfg16.obj
	$(WCL) -ml -bt=dos -fe=zconf.exe zconf16.obj zcfg16.obj
	-$(UPX) zconf.exe

zconf32w.exe: zconf32.obj zcfg32.obj
	$(WCL386) -fe=zconf32w.exe zconf32.obj zcfg32.obj

aligner.exe: aligner\aligner.c
	$(HOSTCC) -fe=aligner.exe aligner\aligner.c

zrdx.exe: zrdx0.exe aligner.exe makefile
	copy zrdx0.exe zrdx.exe
	aligner.exe zrdx.exe $(STUBSZ)

zrdxu.exe: zrdx0.exe aligner.exe makefile
	-del zrdxu.exe
	$(UPX) -o zrdxu.exe zrdx0.exe
	aligner.exe zrdxu.exe $(PSTUBSZ)

zrdxpe.exe: zrdxpe0.exe aligner.exe makefile
	copy zrdxpe0.exe zrdxpe.exe
	aligner.exe zrdxpe.exe $(STUBSZ)

zrdxrdf.exe: zrdxrdf0.exe aligner.exe makefile
	copy zrdxrdf0.exe zrdxrdf.exe
	aligner.exe zrdxrdf.exe $(STUBSZ)

zrdxpu.exe: zrdxpe0.exe aligner.exe makefile
	-del zrdxpu.exe
	-del zrdxpm0.exe
	-del zrdxpmu.exe
	$(UPX) -o zrdxpu.exe zrdxpe0.exe
	aligner.exe zrdxpu.exe $(PSTUBSZ)

zrdxpmu.exe: zrdxpm0.exe aligner.exe makefile
	-del zrdxpmu.exe
	$(UPX) -o zrdxpmu.exe zrdxpm0.exe
	aligner.exe zrdxpmu.exe $(PMXSZ)

zrdxpm0.exe: zrdxpm.obj
	$(WLINK) name zrdxpm0.exe format dos file zrdxpm.obj

zrdxpe0.exe: zrdxpe.obj
	$(WLINK) name zrdxpe0.exe format dos file zrdxpe.obj

zrdxru.exe: zrdxrdf0.exe aligner.exe makefile
	-del zrdxru.exe
	$(UPX) -o zrdxru.exe zrdxrdf0.exe
	aligner.exe zrdxru.exe $(PSTUBSZ)

# Product: host + PE loader + DLL service in one image
# (NATPE.MD).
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

install: binder\zbind.exe binder\zbind32w.exe zconf.exe zconf32w.exe &
	zrdxdpmi.exe binder\stub-le.exe binder\stub-pe.exe &
	binder\stub-pmx.exe binder\stub-rdf.exe .SYMBOLIC
	copy binder\zbind.exe ..\bin\zbind.exe
	copy binder\zbind32w.exe ..\bin\zbind32w.exe
	copy binder\stub-le.exe ..\bin\stub-le.exe
	copy binder\stub-pe.exe ..\bin\stub-pe.exe
	copy binder\stub-pmx.exe ..\bin\stub-pmx.exe
	copy binder\stub-rdf.exe ..\bin\stub-rdf.exe
	copy zconf.exe ..\bin\zconf.exe
	copy zconf32w.exe ..\bin\zconf32w.exe
	copy zrdxdpmi.exe ..\bin\zrdxdpmi.exe

clean: .SYMBOLIC
	-del *.obj
	-del zbind*.obj
	-del zconf*.obj
	-del zcfg*.obj
	-del *.err
	-del *.map
	-del *.o
	-del zrdx0.exe
	-del zrdx.exe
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
	-del align32w.exe
	-del zconf.exe
	-del zconf32w.exe
	-del zrdxdpmi.exe
	-del binder\zbind.exe
	-del binder\zbind32w.exe
	-del binder\stub-le.exe
	-del binder\stub-pe.exe
	-del binder\stub-pmx.exe
	-del binder\stub-rdf.exe
