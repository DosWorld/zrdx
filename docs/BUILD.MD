# Build, run and install ZRDX

Toolchain recorded on 2026-10-17; current release verified on
2026-10-18. ZRDX uses NASM assembly and DOS Open Watcom C/link
tools. TP7, FPC and emu2 do not build this project.

## Dependencies and environment

- Host: NASM 3.01 and Python 3.9+ (tests/CHECK.PY and the other
  runners), and 32-bit MinGW-w64 GCC (`i686-w64-mingw32-gcc`) for
  the Win32 DLLs (win32/BUILD.PY) and the dual tools.
- DOSBox-X (tested with 2024.03.01) for the DOS build and
  fixtures.
- A DOS tool tree (drive C:) with BIN\NASM.EXE (0.98.39), UPX.EXE
  (5.1.0), and, for the HDPMI comparison, HX\BIN\HDPMI16/32.EXE.
  RLINK.EXE is vendored in assets/ and staged by tests/CHECK.PY
  as R:\TOOLS.
- Open Watcom (drive D:): WATCOM\BINW with WMAKE, WLINK,
  WCL/WCL386 (tested with version 2.0 beta dated 2025-03-21); the
  directory is WATCOM, not WATCOME.
- Optional: QEMU (tested with 10.1.2 and 11.1.1); the FreeDOS
  boot floppy seed ships as assets/FD14.IMG.

The runners read the host settings from environment variables;
nothing is hard-coded. Missing required settings stop the run
with a message.

- **ZRDX_DOSCONF**:
  - *Meaning*: dosbox-x.conf copied as the private template
  - *Default*: required
- **ZRDX_DRIVE_C**:
  - *Meaning*: folder mounted as C: (DOS tools)
  - *Default*: required
- **ZRDX_DRIVE_D**:
  - *Meaning*: folder mounted as D: (Open Watcom)
  - *Default*: required
- **ZRDX_DOSBOX**:
  - *Meaning*: dosbox-x executable
  - *Default*: dosbox-x from PATH
- **ZRDX_SCRATCH**:
  - *Meaning*: root of all scratch trees; --work must be inside
  - *Default*: /tmp
- **ZRDX_DISK**:
  - *Meaning*: FreeDOS boot floppy seed for QEMU (QCHECK.PY
    --image); assets/FD14.IMG
  - *Default*: none
- **ZRDX_CCDIR**:
  - *Meaning*: folder with CC32W.EXE, LINK32W.EXE, LIB32W.EXE,
    include\, lib\ (task 184)
  - *Default*: cases skipped
- **ZRDX_TREE**:
  - *Meaning*: tree whose bin/ (and sdk/, win32/ read through
    R:) TESTTMP.PY, TESTWFS.PY and TESTDL.PY use; bin/ must
    hold the tools, stubs and DLLs they bind and run
  - *Default*: project root

```sh
export ZRDX_DOSCONF=$HOME/dosbox-x/dosbox.conf
export ZRDX_DRIVE_C=$HOME/dosbox-x/C
export ZRDX_DRIVE_D=$HOME/dosbox-x/D
```

A recursive search of C: found one NASM.EXE on the reference
machine. Host NASM produces OMF objects accepted by the installed
DOS WLINK. The build has no NASM warnings; a new one is a
regression.

## Reproducible build and checks

From the checkout on the host:

```sh
python3 tests/CHECK.PY --work /tmp/ZRDXWORK
```

With `--qemu PATH` and the ZRDX_DISK variable set, CHECK.PY
also runs tests/pe/LACK.PY (hosts lacking a DPMI function) on
QEMU and fails if it fails. Without either one it prints
"LACK skipped" and continues.

The runner copies src/, bin/, sdk/, win32/ and tests/ into
scratch and builds the Win32 libraries there (win32/BUILD.PY). It
preserves the user config as USER.CON and writes DOSBOX.CON with
a private R: mount. It assembles the five OMF objects with host
NASM -O9, runs MKTOOLS.PY (MinGW), DOS wmake all and
wmake install inside scratch. The user's configuration and C:/D:
files are unchanged. MKTOOLS.PY links with --no-insert-timestamp
(PE TimeDateStamp 0, stable checksum), so the bound tools are
byte-identical between builds of the same sources.

DOS startup sets WATCOM=D:\WATCOM, INCLUDE=D:\WATCOM\H,
EDPATH=D:\WATCOM\EDDAT and
PATH=C:\BIN;D:\WATCOM\BINW;Z:\;Z:\SYSTEM;Z:\BIN. It replaces the
actual [autoexec] section, avoiding C:\AUTOEXEC.BAT, which starts
interactive tools/HX and deletes temporary files.

Expected result on the macOS host (2026-12-13, DOSBox-X
2024.03.01): CHECK.PY passes. The RLINK-linked RDF cases T06/T24
are not run: every RLINK copy miscomputes their .data -> code
relocations; T06R/T24R (direct .rdo bind) cover the loader. Two
DOSBox-X host quirks are handled in code/tests: INT 21h 7160h
returns "X:\\" for "X:\" (GetFullPathNameA collapses it, see
WIN32.MD), and on a non-Windows host SetFileAttributes stores
attributes in a .DBLOCALFILE_ATR_<name> sidecar whose size
DOSBox-X then reports for <name> (TWFS.C sets attributes on a
separate file). SDL dummy video/audio permit unattended use;
core=auto, cycles=max, lfn=true and the copied 32 MB memory
setting are used. --core selects auto/normal/dynamic/full; --lfn
selects true/false/auto in the private configuration. The
original config uses lfn=auto with no explicit DOS version; its
comments enable LFN automatically only with DOS >= 7.0. Earlier
campaigns skipped T40 twice. Those runs do not qualify LFN. The
default true setting requires both T40 formats to report success;
a skip now fails acceptance. ZRPACKREG and ZRPACKFIN both pass
the full 99-result campaign with two T40 successes and no LFN
skip. DOS clipboard integration is disabled; tests/clip/MOCK.ASM
supplies deterministic binary storage.

The runner checks targeted DPMI/PE/MZ/binder fixtures first, then
builds and runs the existing RDF/LE regression campaign. A
per-phase watchdog (default 900 seconds), a 4 MB fault-log limit
and STOP.TXT in scratch stop hung emulation. STATUS.LOG and
RESULT.JSN propagate failures to Python's exit status. A failed
or incomplete run is not a passing result. Source fingerprint
BUILD.ID prevents --skip-build after source changes. The runner
leaves build products and logs in scratch for inspection.

```sh
python3 tests/CHECK.PY --work /tmp/ZRDXWORK \
  --skip-build --bugs-only
python3 tests/CHECK.PY --work /tmp/ZRDXRAW \
  --profile raw --bugs-only
python3 tests/CHECK.PY --work /tmp/ZRDXVCPI \
  --profile vcpi --bugs-only
```

--bugs-only omits the long legacy campaign. XMS disables EMS; RAW
also disables XMS; VCPI enables EMS emm386 and active startup.
HOST.LOG records 1687h, DE00h and 4300h discovery rather than
inferring a provider from a setting alone. HDPMI16/32 native
comparisons and HDPMI32 bound LE/PE/RDF qualification are
supported by `tests/dpmi/REFRUN.PY` and `tests/dpmi/REPORT.PY`;
this does not substitute for built-in tests. DOSBox-X 2024.03.01
fails the VCPI profile (PROBE, UNSUP, CBACK, PHYSMAP, MAPEXIT,
CBEXIT) with old and new tools alike; the same cases pass under
QEMU with JEMMEX (QCHECK.PY --profile vcpi), so use QEMU for
VCPI. --supplied diagnoses existing bin artifacts without
rebuilding; it is not evidence that current sources build.
--real-clip uses the DOSBox clipboard and has different
format/text semantics; see HISTORY.TXT and ../history.txt.

## Explicit native DPMI candidate

The native host is outside ordinary wmake all/install. Build and
test it in a private copy with the same NASM and DOS WLINK
dependencies:

```sh
python3 tests/dpmi/NATIVE.PY --work /tmp/ZRDXNAT --build-only
```

NATIVE.PY defaults to DOSBox core=normal; --core auto/dynamic
selects a separate qualification profile (task 068). It copies
the user's config and records the actual core. --build-only
creates ZRDXDPMI.EXE and COM fixtures without claiming a test
pass. Invoke ZRDXDPMI PROGRAM.COM in DOS to run a native client;
the host owns discovery only for that command. When another DPMI
host is already present (HDPMI32, a DOS extender that keeps its
host), ZRDXDPMI runs a PE program as a client of that host (the
first command-line token names a PE, the tail becomes "/#R
<tail>"); any other program stops with "DPMI host or V86 present,
only a PE can run on it". tests/win32/TESTTMP.PY checks the exit
code and the absence of a register dump under wmake and under
resident HDPMI32. The host runs its client through a DOS EXEC
call on its own 256-byte stack (NativeStack in BSS16,
nathost.asm), apart from the exit stack (reused by the PM-to-RM
switch frames while the call is outstanding) and from RStackStart
(mode switch frames and the exit text). Sharing the exit stack
made the INT 21h hook of CauseWay (wmake) lose the return of the
client's termination (register dump at exit; inferred, not
traced). NativeRootExec writes the guard word 0A55Ah at the
bottom of that stack before the EXEC and compares it after the
client returns; a mismatch prints "EXEC stack overflow" and ends
the root with exit code 1 (an overflow of a failed EXEC is not
checked). Measured high-water mark: 30 of 256 bytes (direct,
under wmake and via command /c). The guard test G1 of TESTTMP.PY
clears the word from a resident INT 21h hook (OVFHOOK.ASM). A
faulting client ends with an error level and the root survives:
tests/win32/TESTTMP.PY runs one under wmake and directly. The
first successful client fixes VM bitness. Do not mix 16/32-bit
clients within one host invocation. A new invocation is a new VM.

--profile raw/xms/vcpi selects backend setup. With --qemu,
QCHECK.PY boots a private copy of the FreeDOS boot floppy (A:),
with HIMEMX for XMS and JEMMEX for VCPI, and runs the fixtures on
a fresh blank 200 MB FAT16 test disk (C:, sparse, created in
--work by tests/dpmi/QDISK.PY; QPE.PY too). The QEMU executable
is an explicit dependency, not shipped by the repo. Current
evidence uses source-built QEMU 10.1.2, -cpu pentium and 32 MB.
The floppy seed is $ZRDX_DISK (or --image); it is copied, not
modified, and the runner writes FDCONFIG.SYS onto the copy. The
repo ships it: assets/FD14.IMG (1.44 MB FAT12, FreeDOS 1.4
KERNEL.SYS, COMMAND.COM, HIMEMX.EXE, JEMMEX.EXE, DOSLFN.COM,
CP437UNI.TBL in the root), e.g. ZRDX_DISK=assets/FD14.IMG or
--image assets/FD14.IMG. It was built by tests/dpmi/MKFDD.PY
(FORMAT and SYS run in QEMU from a FreeDOS 1.4 HDD image);
tests/dpmi/FATUT.PY tests the FAT12/FAT16 helper.
NATIVE.JSN/RESULT.JSN record source/input hashes, provider and
failures.

The native suite now has 55 cases, including IRQ16/32
suspended-kernel EXEC, register sentinels, raw/state transitions
and private-stack checks. The default DOSBox selection has 51
cases (NMX and KST are skipped without --qemu). QEMU adds
NMX16/32 actual-#NM cases. Explicit --case NMX16/--case NMX32 is
available on DOSBox but the observed emulator profile does not
deliver the TS trap; this is a recorded failed qualification
there, not a claimed pass. The observed DOSBox profile also does
not trap private-stack reads in KST16/32; QEMU supplies these
CPU-fault checks. The earlier host passed NEST16/32 on normal,
auto and dynamic. Current tasks 106-110 qualification uses QEMU
for all 55 cases on RAW/XMS/VCPI, plus 17 bound cases per backend
and the 99-result DOSBox packed-loader suite. See D09ABI.MD and
the qualification runners in tests/dpmi/. The earlier 39-case
DOSBox subset is historical, not a current full-suite
qualification. Current required CPU-fault evidence comes from
QEMU. See D09ABI.MD and tests/dpmi/MATRIX.PY for exact
qualification criteria. No native artifact is installed by
NATIVE.PY itself. The qualified release now includes
bin/zrdxdpmi.exe; see the installation section.

## DOS-only build

MinGW-w64 i686 (`i686-w64-mingw32-gcc`, tested with 15.2) is a
required host dependency: zbind, zconf and aligner are one dual
Win32 + DOS PE32 program each (386 or better). Bootstrap order:

1. `python src/MKTOOLS.PY` builds unbound `ZBIND0.EXE`,
   `ZCONF0.EXE` and `ALIGN0.EXE` with `-march=i386` and the own
   startup file `src/crt386.c` (the MinGW startup code has
   `LOCK CMPXCHG`, a 486 instruction). Imports: KERNEL32 and
   MSVCRT only, checked by `tests/build/IMPCHK.PY`; no
   instruction newer than a 386, checked by
   `tests/build/CPUCHK.PY`.
2. `wmake all` (DOS, in `src`) builds `zrdxdpmi.exe`, the
   UPX-packed stubs and the UPX-packed tool copies, and copies
   `KERNEL32.DL` and `MSVCRT.DL` from `..\bin` into `src`
   (zrdxdpmi finds them there). It then runs
   `zrdxdpmi.exe ALIGN0.EXE` to pad the stubs into `binder\`,
   binds the packed zbind with `stub-pmx` into
   `binder\zbind.exe`, uses it to bind `zconf.exe` and
   `aligner.exe`, and sets `/B0` on all three (zrdxdpmi runs
   under wmake: the CauseWay-extended wmake keeps no DPMI host
   for its children).
   The aligner reports to stdout (exit 2 when the stub exceeds
   PSTUBSZ), so the message lands in BUILD.LOG.
3. `wmake install` copies the results to `..\bin`.

```bat
python MKTOOLS.PY
cd src
wmake all
wmake install
```

On a Windows host, run `src\build.bat` (which drives
`src\mkwin.py`: host NASM, `MKTOOLS.PY`, `win32\BUILD.PY` into
`bin\`, DOS Open Watcom `wmake unpacked` inside a hidden DOSBox-X
session using a private copy of `dosbox-x.conf`, then host UPX
and the native `ALIGN0.EXE`/`ZBIND0.EXE`/`ZCONF0.EXE`) to build
and install `zbind.exe`, `zconf.exe`, `zrdxdpmi.exe`, and
`stub-*.exe`.

The makefile now defaults to numeric -O9, accepted by DOS NASM
0.98.39. The former -Ox failed before assembly. Host NASM is the
verified full build route; the installed DOS NASM also builds the
regression fixtures. A separate DOS-NASM full-root timing probe
was stopped before completion; a complete DOS-only rebuild is not
claimed by this stage. No assertion of byte-identical output
between assembler versions is made.

Assembly roots zrdx.asm, zrdxpe.asm and zrdxrdf.asm include the
shared runtime and select LE, PE and RDF loaders. NASM -> OMF ->
DOS WLINK -> UPX -9 --8086 -> ALIGN0.EXE (run by zrdxdpmi) yields
the default 14848-byte packed stubs. MinGW-w64 (MKTOOLS.PY)
builds zbind, zconf and aligner from binder\zbind.c, zconf.c,
aligner\aligner.c and the shared zcfg.c/zcfg.h module; UPX packs
them and the makefile binds stub-pmx.exe onto them. The user
explicitly approved increasing PSTUBSZ from 13312 to 14336 on
2026-10-18 (HISTORY.TXT task 094) and to 14848 on 2026-12-16
(SSE and AVX, T129). stub-pmx.exe alone uses PMXSZ
= 19456 (18432 approved 2026-11-05, 18944 on 2026-11-11, 19456
for .DL -> .DLL lookup). Runtime resource capacities are
unchanged.

The unpacked 29184-byte stub variants (STUB= selection) were
removed with the aligner rewrite; the stub padding runs in the
makefile. Do not mix format stubs from different builds. The
installed bin/ set uses the qualified packed forms; D09ABI.MD and
CHECK.PY (RESULT.JSN) identify sizes, tests and retained
CPU-profile limits.

Source files over 1300 lines are split into two parts that
assemble as one text: nathost.asm, extender.asm, prothand.asm,
realinit.asm and dpmifunc.asm %include nathost2.asm,
extende2.asm, prothan2.asm, realini2.asm and dpmifun2.asm at
their end (task 150). Docs name the first part; the objects are
byte-identical to the unsplit ones.

## Full test set

Run all of this before closing a task that changes the code. Set
the environment variables above, ZRDX_DISK included, and use new
work folders inside ZRDX_SCRATCH. All emulators run hidden.

```sh
Q=/opt/local/bin/qemu-system-i386
W=$ZRDX_SCRATCH/full
python3 tests/CHECK.PY --work $W/chk --qemu $Q
python3 tests/dpmi/MATRIX.PY --qemu $Q \
  --image $ZRDX_DISK --work $W/mx
python3 tests/swap/SWAPRUN.PY --qemu $Q \
  --image $ZRDX_DISK --work $W/sw
python3 tests/swap/SWAPRUN.PY --fail --qemu $Q \
  --image $ZRDX_DISK --work $W/sf
export ZRDX_TREE=$W/chk
python3 tests/win32/TESTTMP.PY
python3 tests/win32/TESTWFS.PY
python3 tests/win32/TESTSIM.PY
python3 tests/win32/TEST386.PY
python3 tests/win32/TESTFPU.PY
python3 tests/dl/TESTDL.PY
unset ZRDX_TREE
python3 tests/mz/ALIGN.PY
python3 tests/build/DOCCHECK.PY
python3 tests/build/MKCHECK.PY
```

Every command must exit with status 0. ZRDX_TREE makes the five
runners test the fresh build instead of bin/. TESTSIM.PY (task
131) runs TSIMD.C on QEMU 486, pentium, pentium3, athlon,
Haswell-noTSX and EPYC (RAW, XMS, VCPI), DOSBox-X (cputype
auto and pentium_iii, cores auto and normal, HDPMI32), direct and
bound with stub-pmx.exe; --refuse builds a tree whose CR4 write
raises #GP; --bin DIR tests other binaries. TEST386.PY (task 136)
runs on DOSBox-X cputype 386 and pentium: Interlocked* and the
interrupt flag (TI386.C), zbind (bound, unpacked, packed; bind,
-pmx, replace), zconf (print, change) and the aligner; it needs
the tool forms of a CHECK.PY work folder (ZRDX_TREE/src; --src
DIR names another folder). CHECK.PY also runs CPUCHK.PY on the
built tools and DLLs. The set took 53
minutes on the reference machine (2026-12-15).
TESTFPU.PY (tasks 138-140) runs TFPU.C on QEMU 486, pentium,
pentium3, Haswell and max (RAW, XMS, VCPI; PAE, SMEP and SMAP
set before the start by TCRP.ASM on RAW and XMS, also for a
second start), once with HDPMI32 and on DOSBox-X 486, pentium
and pentium_iii (no x87 errors there). Runs that reload an
error (sig, ts, cont) come last or alone: QEMU then ignores
errors until reset. It takes about 20 minutes; --bin with
--expect-fail shows that older binaries fail.

## Release number

The owner sets the release number in the root README.MD (the
release badge, "Current release" in the History section and the
sample banner). That file is the only source; never choose or
change the number yourself. When it changes, copy it to these
places only, and never add the number anywhere else (other
documents point to the root README.MD):

- src/realinit.asm (stub banner, all four stubs),
- src/zconf.c (zconf banner),
- src/aligner/aligner.c (aligned MZ header text),
- src/binder/zbind.c (zbind banner),
- file_id.diz.

Then rebuild, run CHECK.PY and MATRIX.PY and install the tools
whose bytes changed (see "Installation and use"). Check that no
other place has it: `grep -rn "OSE" .` or
`python3 tests/build/DOCCHECK.PY` (the older 0.51OSE in
history.txt and README.MD is history).

## Installation and use

wmake install copies matching files into ../bin: zbind.exe,
zconf.exe, zrdxdpmi.exe, stub-le.exe, stub-pe.exe, stub-pmx.exe
and stub-rdf.exe. Keep them together: the binder loads its stubs
relative to its own executable. Back up the previous set before
replacing it. Install only after source build and regression
checks pass. wmake also builds the product zrdxdpmi.exe from
src/zrdxnp.asm (host + PE loader); NATIVE.PY --build-only builds
the host-only zrdxdpmi.asm, and --image zrdxnp the product, for
the fixtures. Back up the previous bin/ set before replacing it;
there is no remote upload/deployment target.

```sh
python3 tests/le/LECHK.PY --self
python3 tests/le/LECHK.PY --work /tmp/ZRDXLE
```

The LE check builds BADOBJ.ASM into an LE with a selector fixup,
clears the flags of the fixup target in a copy and expects exit
code 255 (not a hang) while the original exits with 42. --self
runs only the host part; the DOS part needs the ZRDX_* variables.

```bat
wcl386 -l=dos4g -bt=dos HELLO.C
R:\BIN\zbind -c HELLO.EXE HELLZ.EXE
HELLZ.EXE
R:\BIN\zconf HELLZ.EXE
```

-c creates a bound copy; -r replaces a stub in-place; -n
suppresses the backup; -y never asks before an overwrite.
For a PE the binder picks stub-pmx.exe for imports or a DLL,
else stub-pe.exe. -pe or -pmx forces the stub: a PE without
imports that calls LoadLibrary needs -pmx. A switch on an LE or
RDF image, -pe on a PE with imports, both switches, or a switch
with -w is an error (exit code 1, no output file):

```bat
R:\BIN\zbind -c -pmx HOST.EXE HOSTZ.EXE
```

PE support (stub-pmx.exe and zrdxdpmi.exe): DLLs, imports by name
and 16-bit ordinal, forwarders, TLS, SEH, and `MODULE.DLL!symbol`
unresolved-import diagnostics; delay imports are rejected. Every
library load tries `.DL` first and falls back to `.DLL` (see
DL.MD, WIN32.MD, SDK.MD). For PE32 images, `zbind` writes a
single-hop split `MZ` + `PE32` dual Win32/DOS layout (clearing
stale out-of-range COFF `PointerToSymbolTable` values on
`upx -9 --strip-relocs=0` images and refusing silent two-hop
fallback).

## Test input, converter and output relationships

- tests/rdf/*.ASM plus T.INC -> BUILD/ONE/ONER/ONELE/ONEN.BAT
  using DOS NASM, RLINK (assets/RLINK.EXE, first in PATH)/WLINK
  and zbind -> EXE/COM -> RUN.BAT -> RUN.LOG. Expected
  success/error statuses are in CHK/CHKN and the fixture code.
- tests/dpmi/*.ASM -> PROBE.BAT and ../rdf/ONE.BAT -> EXE/COM ->
  PROBE, UNSUP, CBACK, PHYSMAP, MAPEXIT, CBEXIT and HOST .LOG
  files. MAPEXIT/CBEXIT reuse the parameterized real-mode T59X
  launcher.
- tests/clip/MOCK.ASM -> DOS NASM -f bin -> MOCK.COM. It retains
  raw clipboard bytes for translation tests and chains unrelated
  INT 2Fh.
- tests/pe/HELLO.ASM, RELOC.ASM (linked at three bases) -> host
  NASM -> .BIN; GEN.PY -> 24 .PE inputs (3 valid, 21 invalid) and
  RUN.BAT -> zbind -> EXE -> RESULT.LOG.
- tests/mz/GEN.PY -> six EXE inputs and RUN.BAT -> aligner ->
  RESULT.LOG; verify() checks exact payload preservation and
  unchanged rejected files.
- tests/bind/GEN.PY -> six BAD inputs (MZ, LE, RDF headers), two
  PE copies from tests/pe and RUN.BAT -> binder -> RESULT.LOG;
  verify() checks the stub of each output (stub switches).
- tests/CHECK.PY orchestrates these steps, verifies outputs and
  generates RESULT.JSN with provider identification and all five
  tool SHA256 values.
- tests/mem/MEM.C -> BUILD.BAT with Watcom -> MEMD/MEMC/MEMZ.EXE
  -> RUN.BAT. Its old stored numbers are not new qualification
  evidence.
- tests/dl/TESTDL.PY -- builds Watcom `.DL` + `.DLL` pairs and
  split `MZ`+`PE32` executables (including UPX
  `--strip-relocs=0`), verifying `.DL` priority on DOSBox-X,
  native execution on Windows, `stub-pmx` CPU exception SEH +
  `.DL` detach, `GetCommandLine` path quoting with spaces, and
  `MODULE.DLL!symbol` diagnostics.
- tests/win32/TESTWFS.PY -- builds `TWFS.C` and `TOPT.C` against
  the Win32 system DLLs, verifying wide-path (`*W`)
  filesystem/CRT exports, LFN `GetModuleFileNameA`,
  `FileTimeToDosDateTime`, `GetDiskFreeSpaceExA`, `_wgetenv`,
  `%COMSPEC% /C` `system`/`_wsystem`, 8254 PIT
  `QueryPerformanceCounter`/`GetTickCount` resolution and
  monotonicity, 32-bit assembly memory/string primitives
  (`MEMSTR.ASM`), large binary I/O, heap coalescing, `UCRTBASE`
  stdio, and throughput benchmarks under both `zrdxdpmi.exe` and
  `stub-pmx.exe`.
- tests/setup/ZRDXCONF.PY -- tests zconf.c (host cc) and, on
  Windows, bin/zconf.exe: configuration trailer creation and
  option updates.
- tests/build/IMPCHK.PY -- every import of bin/zbind.exe and
  zconf.exe (or the given files) is exported by bin/KERNEL32.DL
  / MSVCRT.DL.
- tests/build/CPUCHK.PY -- no instruction newer than a 386 in
  the given PE files (CHECK.PY: ZBIND0, ZCONF0, ALIGN0 and all
  DLLs); i686-w64-mingw32-objdump decodes the code sections and
  a "(bad)" fails; the CPUID-guarded code of K32EXA.ASM is
  listed with exact counts. Old bin/KERNEL32.DL fails it.
- tests/win32/TEST386.PY -- see "Full test set".
- tests/build/MKCHECK.PY and tests/build/DOCCHECK.PY -- host-only
  checks for `src/makefile` `%include` dependencies and
  documentation/link/export consistency; DOCCHECK also finds
  lines over 65 columns in all text files.

Generated fixtures/binaries stay in scratch. Saved qualification
criteria and provenance are described in D09ABI.MD and the
qualification-record section below. Text changes use ASCII/CRLF
and DOS 8.3 names; modified C was formatted with astyle. wmake
clean removes build outputs only in the selected source
directory.

The native example above only builds. Use the complete matrix
below to qualify all 55 native fixtures, including the
per-backend auxiliary cases. A plain DOSBox default run still
includes KST16/32 and fails their required private-page fault
assertions on the observed CPU profiles; it is not a full release
qualification command.

To reproduce independent-provider comparisons, build native
fixtures, assemble PORTABLE=1 LIM16/32 for valid-input
comparison, then run REFRUN.PY --work /tmp/ZRDXREF --fixtures
/tmp/PORTABLE --bound /tmp/ZRDXWORK. The --bound argument names a
qualified CHECK work tree; LE/RDF status 42 and quiet PE/PROBE
output are checked under HDPMI32. RUNS.TSV and REPORT.PY check
input hashes and gate completeness; SIZES.PY writes D09SIZE.TSV
into its --work directory and PERF.PY generates latency records,
both in scratch. No generated fixture is an input source.

## Qualification records

CATALOG.PY is the shared native/bound/auxiliary expectation
source. The checked-in `RUNS.TSV`, `ASSERT.TSV`, `COVER.TSV`, and
`ENVCOV.TSV` inputs live under `tests/dpmi/` and describe the
release gates, clause assertions, and 49-call coverage using
relative paths and SHA256 hashes (never scratch directories).
When an archived `docs/EVID` campaign manifest tree is present,
`REPORTUT.PY`, `REPORT.PY`, and `LEDGER.PY` validate gate
completeness, anchors, and fixture evidence;
`PERF.PY --before DIR1 --after DIR2` compares matched QEMU
`icount` runs. Without the archive, `REPORT.PY` and `PERF.PY`
(default input) print "skipped: docs/EVID archive not present"
and exit 0, and `REPORTUT.PY` skips its archive test.
MANUAL-CONTRACTS labels are reviewed links, not an automated
proof of full conformance. ASSERT.TSV distinguishes standard,
host-policy and cpu-contract entries; there are 28 current
assertions.

## Hardening and matched timing (tasks 106-110)

D09ABI.MD distinguishes normative clauses from host policies and
records the bounded exhaustion/rollback/nested-event tests. Use
--timeout 600 for the expanded native QEMU campaign on a busy
host; this is a runner watchdog, not a change to DOS memory,
callback or stack limits. For matched timings:

```sh
python3 tests/dpmi/QCHECK.PY \
  --qemu /tmp/QEMU09/BUILD/qemu-system-i386 \
  --fixtures /tmp/ZRDXNAT \
  --native-host /path/to/previous/ZRDXDPMI.EXE \
  --work /tmp/ZRTPRE --profile raw --case LATENC --icount
python3 tests/dpmi/QCHECK.PY \
  --qemu /tmp/QEMU09/BUILD/qemu-system-i386 \
  --fixtures /tmp/ZRDXNAT \
  --native-host /tmp/ZRDXNAT/ZRDXDPMI.EXE \
  --work /tmp/ZRTPOST --profile raw --case LATENC --icount
python3 tests/dpmi/PERF.PY --before /tmp/ZRTPRE \
  --after /tmp/ZRTPOST
```

Save the previous installed host before replacement. Use the same
freshly built LATENC.COM for both runs.
`python3 tests/dpmi/PERF.PY` compares matched timing runs without
disk images. Do not interpret icount virtual ticks as hardware
cycles. Old nine-sample timing inputs do not match the new
five-path schema. CHECK.PY records the source ID captured for its
build, not a new ID read from potentially edited sources after a
long run.

## Complete current release matrix

One command (task 202):
`python3 tests/dpmi/MATRIX.PY --qemu PATH --image SEED.IMG
--work DIR`
runs everything below with its own work dirs; the commands that
follow are the same steps by hand.

Run from the checkout with fresh private work directories. Build
the native host once with --build-only before invoking QCHECK.PY:
this makes its build manifest available for source identity
checks. Merely selecting --native-host in QCHECK.PY does not
select the native case catalog; pass every case below. VERIFY.PY
must build CONTROL for the matching real/VCPI profile. The
commands use the existing recorded environment, not an
independent host.

```sh
python3 tests/CHECK.PY --work /tmp/ZRLOAD
python3 tests/dpmi/NATIVE.PY --work /tmp/ZRNAT --build-only
python3 - <<'PYRUN'
from pathlib import Path
import runpy
import subprocess
import sys

qemu = '/tmp/QEMU09/BUILD/qemu-system-i386'
native = Path('/tmp/ZRNAT')
cases = runpy.run_path('tests/dpmi/CATALOG.PY')['NATIVE']
for profile in ('raw', 'xms', 'vcpi'):
    command = [sys.executable, 'tests/dpmi/QCHECK.PY',
               '--qemu', qemu, '--fixtures', str(native),
               '--native-host', str(native / 'ZRDXDPMI.EXE'),
               '--work', '/tmp/ZRN' + profile.upper(),
               '--profile', profile, '--timeout', '600']
    extra = [] if profile == 'vcpi' else ['DRSAVE',
        'A20R' if profile == 'raw' else 'A20X']
    for name in list(cases) + extra:
        command += ['--case', name]
    subprocess.run(command, check=True)
    bound = Path('/tmp/ZRB' + profile.upper())
    subprocess.run([sys.executable, 'tests/dpmi/VERIFY.PY',
                    '--work', str(bound),
                    '--tools', '/tmp/ZRLOAD/bin',
                    '--profile', profile, '--build-only',
                    '--timeout', '600'], check=True)
    subprocess.run([sys.executable, 'tests/dpmi/QCHECK.PY',
                    '--qemu', qemu,
                    '--fixtures', str(bound / 'tests/dpmi'),
                    '--work', str(bound / 'QEMU'),
                    '--profile', profile,
                    '--timeout', '600'], check=True)
PYRUN
python3 tests/dpmi/SIZES.PY --work /tmp/ZRSIZE \
  --native /tmp/ZRNAT --ordinary /tmp/ZRLOAD
```

QCHECK counts include HOST: native RAW/XMS have 58 cases (55 plus
discovery and two auxiliaries); native VCPI has 56. Each bound
campaign has 18 (17 plus discovery). The ordinary campaign has 99
successful results, including two LFN passes. Build-only results
never count as passing gates. See the qualification-record
section above before recording a new release. Do not replace
current qualification records merely because a build completed.

## Workspace hygiene

Keep generated COM/EXE/OBJ files, logs, traces and emulator
images in the private working copies. bin/ is the installed
release, not disposable build scratch. tests/mem retains sources
and batch scripts; its three EXEs (`MEMD.EXE`, `MEMC.EXE`,
`MEMZ.EXE`) must be rebuilt from `tests/mem/MEM.C` using
`tests/mem/BUILD.BAT`. Closed task and release notes are recorded
in HISTORY.TXT and ../history.txt. Generator scripts and test
inputs under tests/ are retained because verification and
historical comparisons use them.

## VENDOR test (experimental)

The vendor entry (task 149) is built only with %assign VENDOR 1
in src/segdefs.asm. To test it on QEMU (RAW, XMS, VCPI):

    python3 tests/dpmi/VENDRUN.PY --qemu <qemu-system-i386>
        --image assets/FD14.IMG --work <dir in ZRDX_SCRATCH>

It copies the tree, enables VENDOR, runs CHECK.PY and then the
VENDOR fixture on each profile. The native host is not built
with the entry.

## SWAP test (experimental)

SWAP builds are not part of the ordinary build. To check the
demand-paging code on QEMU (RAW and XMS, 8 MB guest):

    python3 tests/swap/SWAPRUN.PY --qemu <qemu-system-i386>
        --image assets/FD14.IMG --work <dir in ZRDX_SCRATCH>

It copies the tree, enables SWAP, runs CHECK.PY, builds the
SWAPT fixture with the SWAP stub and runs it with QCHECK.PY
(--mem sets guest RAM). The same fixture fails on ordinary
stubs and under VCPI, which is the control.

SWAPRUN.PY runs SWAPT (demand paging, locks), SWAPF (store
full: allocation fails, stack stays locked), SWAPC (crash:
the swap file must not be left) and SWAPK (long TEMP path
with an LFN driver) on RAW and XMS, for bound programs and
for the native host. A full cycle takes over ten minutes.
The swap file lives in the directory named by TEMP (else
TMP, else the current one); long names need an LFN driver.
SWAP-only ceilings: Text 10459 (native 18160), Text16 928
(native 1280), IText16 2176 (native 1520), Data 400, packed
stubs 16384. A SWAP build does not change ordinary builds.
The SWAP PE host IText16 budget (2800) is a hard limit: 2810 or
more hangs the first aligner run (cause not found).

SWAPRUN.PY --fail builds a tree with SWAPFAIL as well and runs
SWAPW (write error) and SWAPR (read error) on RAW
(`tests/swap/SWAPRUN.PY` and `src/swapmm.asm`). A swap read error
ends the client like a crash (nonzero exit status, swap file
deleted, frame freed). SwapPL1 executes ud2; on the native host
FatalExc1 composes the register dump, then NativeFatalClient ends
the client with status FFh and the root prints the dump at its
exit (SWAPR checks it). A fault while that client's exit runs
(NC_Dying in its context, set by NativeClientExit) takes the
legacy 4CFFh path; later or nested clients are not affected.

The swap size of the native host is in its command line:

    zrdxdpmi /S20 PROG.EXE

The swap size of bound programs is set with zconf:

    zconf /S20 PROG.EXE

/S takes hex megabytes (0-80, 0 = off, the default). The
fixtures use /S10 (16 MB).

If the file has no ZRDX block, zconf appends one with the
defaults (flags 0, swap 0, transfer buffer 400h, XMS FFFFFFFFh,
low memory F000h), then applies the options. A rejected
option leaves the file unchanged.

## Win32 DLLs (tasks 178, 179, 210-214)

- `python win32\BUILD.PY [-o OUTDIR] [--trace]`
  (`win32\BUILD.BAT` calls it) builds the 8 DLLs on the host with
  MinGW-w64 (`i686-w64-mingw32-gcc`:
  `-std=gnu89 -O2 -march=i586 -ffreestanding`,
  `-shared -nostdlib -Wl,--dynamicbase`, `-lgcc`) and NASM
  `-f win32`, into OUTDIR (default `win32\`) as `*.DL`:
  `KERNEL32.DLL` (173 exports), `MSVCRT.DLL` (372 exports),
  `UCRTBASE.DLL` (397 exports, sharing `CRTCOM.DEF` +
  `UCRTBASE.DEF`), `USER32.DLL` (37 exports), `NTDLL.DLL`
  (11 exports), `ADVAPI32.DLL` (10 exports), and
  `SHELL32.DLL` (6 exports). Shared 32-bit memory/string
  primitives (`MEMSTR.ASM`), exception stubs (`K32EXA.ASM`), and
  CRT math/setjmp modules (`CRTM.ASM`, `CRTJMP.ASM`) are
  assembled with NASM. Open Watcom is not used for the DLLs; it
  remains for the DOS parts and the test programs in
  `tests/win32` (an ABI cross-check).
- `GENFWD.PY` (called by `BUILD.PY` with `KERNEL32.DEF`)
  generates the 8th DLL, `KERNELBA.DL` (173 forwarder-only
  exports to `KERNEL32.<Name>`). The DLLs are linked as `*.DLL`
  in a temporary folder (ld takes the internal name from the
  output name; the others import `KERNEL32.DLL`) and OUTDIR gets
  the copies `*.DL`; `KERNELBA.DL` has the internal name
  `KERNELBASE.DLL`.
- `CHECK.PY`, `TESTTMP.PY` and `src\mkwin.py` run `BUILD.PY`
  first. Copy all 8 `.DL` files into `bin\` for release
  (`python win32\BUILD.PY -o bin`; `DL.MD` and `WIN32.MD`
  describe `.DL` -> `.DLL` lookup order).
