# Dual Win32 / DOS Executables and `.DL` Libraries

## Overview

ZRDX allows a **single 32-bit PE (`PE32` i386) `.EXE` file** to
run natively on both **Windows (Win32 / Win64 WOW64)** and **DOS
/ DPMI** (`stub-pmx.exe` or `zrdxdpmi.exe`) from the same
directory, without recompiling or maintaining separate builds.

Three pieces make this work together:

1. A bound PE32 `.EXE` carries `stub-pmx.exe` as its MZ DOS stub,
   the PE32 image at `e_lfanew`, and the 14-byte `"ZRDX"`
   settings trailer at `EOF` outside all PE sections.
2. The ZRDX PE DLL loader (`src/peimp.asm`, `PEMAX`) looks up
   every requested library with the **`.DL`** extension first,
   and falls back to **`.DLL`** (or the original requested
   extension) when no `.DL` file is found.
3. The binder and configuration utility (`zbind` / `zconf`) are
   portable C89 tools: one dual Win32 + DOS PE32 program each in
   `bin/` (386 or better; on DOS `KERNEL32.DL` and `MSVCRT.DL`
   must be next to the tool or in the current directory).

## What Is a `.DL` File?

A **`.DL`** (*DOS Link Library*) is a standard 32-bit PE
(`PE32` i386) dynamic-link library intended specifically for the
DOS / DPMI environment under ZRDX (`stub-pmx.exe` or
`zrdxdpmi.exe`).

- **Identical binary format to `.DLL`**: A `.DL` has standard PE
  headers, export table, import table, optional TLS directory,
  and `DllMain`. It can be linked directly with a `.DL` filename
  or linked as a normal `.DLL` and copied to `.DL`. Linkers store
  the output name as the internal DLL name: link as `.DLL` (as
  `win32/BUILD.PY` does) when it must stay `.DLL`.
- **Never loaded by Windows**: `*.DL` is not a library name for
  the Windows loader, so one folder can hold the DOS and the
  Win32 libraries.
- **Relocation table required**: Like any ZRDX PE DLL, a `.DL`
  must include a `.reloc` base-relocation directory so ZRDX can
  relocate it to any free DPMI linear address when its preferred
  `ImageBase` is busy. (With Open Watcom `wlink`, ensure at least
  one fixup exists if needed so the linker does not strip
  `.reloc`; MinGW `ld -shared` always emits it.)

## How One `.EXE` Runs Natively on Both Win32 and DOS / DPMI

### 1. Dual entry structure of a bound PE32 `.EXE`

Every PE32 executable begins with a DOS `MZ` header whose
`e_lfanew` field at file offset `0x3C` points to the `"PE\0\0"`
signature. Because `stub-pmx.exe` is 19,456 bytes (> 4 KB) while
standard PE32 executables link their first section at
`VirtualAddress = 0x1000` (and both Windows and ZRDX require
`e_lfanew + sizeof(PE headers) <= SizeOfHeaders
<= FirstSection.VirtualAddress`),
the full DOS extender body cannot simply sit ahead of `"PE\0\0"`
in an already-linked PE32 image. Instead, `zbind` (`zbind.exe` or
`zbind.exe`) writes a single-hop **split MZ / PE32 layout**:

```
+-- 0x00 --------------------------------------------------+
| stub-pmx.exe MZ header + DOS relocation table            |
|   e_lfanew (0x3C) -> PE headers (e.g. 0x80)              |
|   hSize (0x08)    = SizeOfHeaders / 16                   |
+-- e_lfanew ----------------------------------------------+
| "PE\0\0" + COFF / Optional headers + section table       |
|   (each section's PointerToRawData shifted past stub)    |
+-- SizeOfHeaders -----------------------------------------+
| stub-pmx.exe 16-bit DOS load image                       |
|   (padded up to FileAlignment)                           |
+-- FirstSection.PointerToRawData -------------------------+
| PE32 raw section data                                    |
|   (32-bit code, data, imports, relocs)                   |
+-- EOF - 14 ----------------------------------------------+
| 14-byte "ZRDX" settings trailer (outside PE sections)    |
+-- EOF ---------------------------------------------------+
```

- **On Windows (Win32 / Win64 WOW64)**: The Windows loader reads
  `e_lfanew` -> `"PE\0\0"`, maps `[0 .. SizeOfHeaders)` to
  `ImageBase`, skips the DOS stub body between `SizeOfHeaders`
  and `FirstSection.PointerToRawData`, maps each PE section from
  its shifted `PointerToRawData`, ignores the 14-byte `"ZRDX"`
  trailer, and runs the PE32 image as a native Win32 process.
- **On DOS / DPMI**: DOS `INT 21h/4Bh` skips `hSize * 16`
  (`SizeOfHeaders`) header bytes--jumping right over the PE
  headers--and loads the 16-bit ZRDX stub image into conventional
  memory (or invoke `zrdxdpmi.exe APP.EXE` on an unbound PE32
  `.EXE`). ZRDX switches the CPU to 32-bit protected mode (DPMI /
  VCPI / XMS / RAW), follows `e_lfanew` to `"PE\0\0"`, and loads
  the exact same PE32 sections, resolving imports, running
  `DllMain` / TLS callbacks, and entering the program.
- **Re-binding, COFF cleanup, and layout validation**: `zbind -r`
  re-binds split PE32 executables idempotently and upgrades older
  two-hop (`MZ -> MZ -> PE`) bound files in place. `zbind`
  automatically clears stale out-of-range COFF
  `PointerToSymbolTable` and `NumberOfSymbols` fields (such as
  those preserved by `upx -9 --strip-relocs=0` from unstripped
  `gcc -Wl,-S` images) and refuses to fall back silently to a
  DOS-only two-hop `MZ -> MZ -> PE` layout on any valid Win32
  PE32 `.EXE`, exiting with status `1` and a diagnostic if the
  split `MZ` + `PE32` layout cannot fit before the first
  section's `PointerToRawData`. When packing with UPX, always run
  `zbind` (and optionally `zconf`) **after**
  `upx -9 --strip-relocs=0`.

### 2. Why `.DLL` alone collides in a shared folder

The PE import table (and calls such as
`LoadLibrary("ENGINE.DLL")`) hardcodes `.DLL` filenames. On
Windows, the directory containing the `.EXE` is searched
**before** `System32` for non-KnownDLLs and for application
libraries:

- Shipping ZRDX's clean-room DOS `MSVCRT.DLL`, `UCRTBASE.DLL`,
  `KERNEL32.DLL`, or `KERNELBA.DLL` as `*.DLL` next to the `.EXE`
  would cause Windows to load ZRDX's DOS-only DLLs instead of
  real Windows system DLLs and crash (and DOS `KERNEL32.DLL` /
  `USER32.DLL` are useless on Windows).
- Shipping a hardware-specific DOS `ENGINE.DLL` (calling DPMI /
  VGA / Sound Blaster ports) in the same folder as the `.EXE`
  leaves nowhere to put the Win32 `ENGINE.DLL` (DirectX / WinMM /
  Win32 API), forcing separate directories or separate builds.

### 3. How `.DL` -> `.DLL` avoids the collision

- **Windows ignores `*.DL` files**: Windows has no special
  meaning for `.DL` and never loads `FOO.DL` when resolving
  `FOO.DLL`. It loads real Windows system DLLs from `System32`
  and Win32 `*.DLL` files from the application directory.
- **ZRDX tries `.DL` first under DOS**: Both `stub-pmx.exe` and
  `zrdxdpmi.exe` look for `FOO.DL` before `FOO.DLL` and register
  the loaded `.DL` module under the requested `FOO.DLL` name
  (`RecName1`). Static imports, export forwarders,
  `GetModuleHandle`, and `LoadLibrary` all resolve to the `.DL`
  transparently, and fall back to `.DLL` if no `.DL` exists.
- **Older stubs**: a program bound with a stub that predates
  `.DL` does not search `*.DL`. Re-bind it with `zbind -r`, or
  keep the libraries under their `*.DLL` names.

## Two Practical Dual-Platform Patterns

### Pattern 1: Console Win32 program in one folder

Build a standard Win32 console program once with Open Watcom,
bind `stub-pmx.exe`, and copy ZRDX's DOS runtime libraries
`bin\*.DL` next to it:

```bat
:: 1. Build once as a standard 32-bit Win32 console
:: PE32 executable
wcl386 -zq -bt=nt -l=nt app.c

:: 2. Bind stub-pmx.exe onto app.exe (in place, no backup)
zbind -r -n app.exe
```

Folder layout:

```
APPDIR\
  APP.EXE          (bound PE32 executable: runs on
                    Win32 and DOS/DPMI)
  KERNEL32.DL      (copied from ZRDX bin\KERNEL32.DL)
  KERNELBA.DL      (copied from ZRDX bin\KERNELBA.DL,
                    if KERNELBASE is imported)
  USER32.DL        (copied from ZRDX bin\USER32.DL,
                    if USER32 is imported)
  MSVCRT.DL        (copied from ZRDX bin\MSVCRT.DL,
                    if MSVCRT is imported)
  UCRTBASE.DL      (copied from ZRDX bin\UCRTBASE.DL,
                    if UCRT is imported)
```

- **When `APP.EXE` runs on Windows**: Windows ignores all `*.DL`
  files and loads native `System32\kernel32.dll`, `user32.dll`,
  `msvcrt.dll`, etc.
- **When `APP.EXE` runs on DOS**: `stub-pmx.exe` (or
  `zrdxdpmi app.exe` on an unbound `APP.EXE`) finds and loads
  `KERNEL32.DL`, `USER32.DL`, `MSVCRT.DL`, etc. from
  `APPDIR\`.

### Pattern 2: App with platform backends (`.DLL` + `.DL`)

Keep platform-independent logic in `GAME.EXE`, and put
OS/hardware backends behind a common C ABI in `BACKEND.DLL` (for
example `VideoInit`, `AudioTick`, `ReadInput`), or load plugins
dynamically via `LoadLibrary("RENDER.DLL")`:

The `^` in the batch samples of this file is the cmd.exe line
continuation; in a DOS batch write the command on one line.

```bat
:: 1. Build the Win32 backend as BACKEND.DLL + import
:: library backend.lib
wcl386 -zq -bd -bt=nt -l=nt_dll ^
  -"option implib=backend.lib" -fe=BACKEND.DLL ^
  backend_win32.c

:: 2. Build the DOS backend as BACKEND.DL (same
:: exported C ABI; DPMI / VGA / VESA / SB)
wcl386 -zq -bd -bt=nt -l=nt_dll -fe=BACKEND.DL backend_dos.c

:: 3. Build the shared executable once against
:: backend.lib and bind stub-pmx.exe
wcl386 -zq -bt=nt -l=nt game.c backend.lib
zbind -r -n game.exe
```

(`BACKEND.DL` can also be built freestanding without a C runtime
using `wcc386 -s -ecc -bt=nt` and
`wlink system nt_dll ... option nodefaultlibs`; see `docs/SDK.MD`
and `tests/dl/TESTDL.PY`.)

Folder layout:

```
GAMEDIR\
  GAME.EXE         (single bound PE32 executable)
  BACKEND.DLL      (Win32 backend; loaded by Windows)
  BACKEND.DL       (DOS/DPMI backend; loaded by ZRDX
                    before BACKEND.DLL)
  KERNEL32.DL      (from ZRDX bin\KERNEL32.DL, if
                    BACKEND.DL/GAME.EXE uses Win32 API)
  MSVCRT.DL        (from ZRDX bin\MSVCRT.DL, if
                    GAME.EXE or BACKEND.DL imports
                    MSVCRT)
```

- **On Windows**: `GAME.EXE` loads `GAMEDIR\BACKEND.DLL` and real
  Windows system DLLs (`System32\kernel32.dll`, etc.);
  `BACKEND.DL` and `*.DL` are ignored.
- **On DOS / DPMI**: `GAME.EXE` (via `stub-pmx.exe` or
  `zrdxdpmi.exe`) resolves imports of `BACKEND.DLL` to
  `GAMEDIR\BACKEND.DL` first, and resolves `KERNEL32.DLL` /
  `MSVCRT.DLL` imports to `KERNEL32.DL` / `MSVCRT.DL`. If a
  shared pure-logic DLL (such as `DATA.DLL`) needs no
  DOS-specific variant, ship only `DATA.DLL` and ZRDX falls back
  to it.

## Detecting DOS / DPMI at Run Time

A dual program can ask which system it runs on, for example to
choose a backend by hand. `GetModuleHandleA("DPMI?")` returns
`(HANDLE)1` under ZRDX and `NULL` on Windows (`?` cannot occur in
a file name). The name is exact and case-sensitive. The value is
a flag, not a module handle (`docs/WIN32.MD`).

```c
if (GetModuleHandleA("DPMI?") != NULL) {
    /* DOS / DPMI (ZRDX) */
} else {
    /* Windows */
}
```

## Building with 32-bit MinGW-w64 GCC + UPX

### Main `.EXE` Build Recipe

Recommended 32-bit `i686-w64-mingw32-gcc` flags for a
dual-platform Win32/DOS executable:

```bat
i686-w64-mingw32-gcc -O2 -march=i586 -fno-math-errno ^
  -D__USE_MINGW_ANSI_STDIO=0 -Wl,--dynamicbase -Wl,-s ^
  -o APP.EXE app.c backend.lib
upx -9 --strip-relocs=0 APP.EXE
zbind -r -n APP.EXE
```

- **`-march=i586`** (or `-mno-sse -mno-sse2`): Mandatory for the
  `.DL` targets; recommended for `.EXE` (it needs a 486 or
  better; for a 386 see "Targeting a 386" below). 32-bit
  `w64devkit` / MinGW-w64 toolchains default to
  `-march=pentium4` and emit SSE2 instructions. ZRDX enables SSE
  (`CR4.OSFXSR`) and AVX (`OSXSAVE`, `XCR0`) on RAW, XMS, VCPI
  and `zrdxdpmi.exe`; a foreign DPMI host decides, and on a CPU
  without SSE the code faults with `C000001D` (illegal
  instruction). A program that uses them must check CPUID (and
  OSXSAVE for AVX). 3DNow! needs no enabling. The DOSBox-X
  dynamic core runs SSE2 integer instructions as MMX (wrong
  results).
- **`-fno-math-errno`**: Recommended alongside `-march=i586`.
  Prebuilt `libmingwex` math routines can emit P6
  `FCOMI`/`FUCOMI` instructions, which DOSBox-X
  `core=dynamic_x86` mis-evaluates;
  `-march=i586   -fno-math-errno` emits 387 `FSQRT` and standard
  FPU comparisons in user code (alternatively, run DOSBox-X with
  `core=normal`).
- **`-Wl,--dynamicbase`**: Mandatory on the `.EXE` so GNU `ld`
  generates a `.reloc` directory rather than setting
  `IMAGE_FILE_RELOCS_STRIPPED`. ZRDX allocates PE images via DPMI
  `0501h` (rarely at `0x00400000`) and aborts with
  `ZRDX loader error: can't relocate PE image` if `.reloc` is
  absent.
- **`-Wl,-s` or `-Wl,-S`**: Strips DWARF `.debug_*` sections so
  the section count stays well within ZRDX's 32-section limit and
  1536-byte header buffer (`zbind` clears stale COFF symbol table
  pointers either way).
- **MinGW startup and runtime behavior**:
  - TLS callbacks (`tlssup`) execute in both `.EXE` and
    `.DL`/`.DLL` modules with `DLL_PROCESS_ATTACH` before entry
    and `DLL_PROCESS_DETACH` on exit (`FS:[2Ch]`).
  - `__set_app_type`, `_setmode` on `stdout`, `atexit`/`_onexit`/
    `__dllonexit`, and `signal()` + Win32 SEH
    (`SetUnhandledExceptionFilter`) are supported.
  - `SizeOfStackReserve` (e.g. `-Wl,--stack,524288`) is honoured
    and clamped to `[64 KB .. 4 MB]` (`TEB` stack bounds at
    `FS:[04h]` and `FS:[08h]`).
  - `GetModuleFileNameA`/`W` returns the canonical full path
    (expanding LFNs via `INT 21h AX=7160h CL=2` with `CL=0` and
    `AH=60h` fallback).

### Targeting a 386

The stock MinGW startup code has `LOCK CMPXCHG`, a 486
instruction, so even `-march=i386` programs die with
`C000001D` on a 386. `src/crt386.c` is a C-only replacement
(`__set_app_type`, `_fpreset`, `__getmainargs`, `main`, `exit`;
no C++ constructors, no wildcard arguments). The tools zbind,
zconf and aligner are built this way (`src/MKTOOLS.PY`):

```bat
i686-w64-mingw32-gcc -O2 -march=i386 -fno-math-errno ^
  -D__USE_MINGW_ANSI_STDIO=0 -mcrtdll=msvcrt-os ^
  -static-libgcc -nostartfiles -Wl,-e,_start386 ^
  -Wl,--dynamicbase -Wl,-s -o APP.EXE app.c crt386.c
```

The program must not use other 486 or newer instructions:
the MinGW headers expand `InterlockedIncrement` and the like
to `LOCK XADD` (call the KERNEL32 function through
`GetProcAddress`, as `tests/win32/TI386.C` does), and prebuilt
libraries may have them. A `.DL` module linked with the MinGW
`DllMainCRTStartup` has the same `LOCK CMPXCHG`: link it
freestanding (see the `.DL` recipe). Check the result with
`python tests/build/CPUCHK.PY APP.EXE`.

### `.DL` Backend Library Build Recipe

Recommended 32-bit MinGW GCC flags for a `.DL` backend module:

```bat
i686-w64-mingw32-gcc -shared -O2 -march=i586 -Wl,-s ^
  -o BACKEND.DL backend.c
```

- MinGW `ld -shared` automatically emits `.reloc`, sets
  `IMAGE_FILE_DLL` (`2000h`), and links MinGW's CRT
  `DllMainCRTStartup` before calling
  `DllMain(hinstDLL, fdwReason, lpvReserved)`, where `hinstDLL`
  is the loaded module base address in flat 32-bit space.
- Returning `0` (`FALSE`) from `DllMain` on `DLL_PROCESS_ATTACH`
  (`1`) aborts module loading with
  `ZRDX loader error: PE DLL initialization failed:
  <MODULE>.DLL`.
- For freestanding `.DL` modules without C runtime startup, link
  with `-nostdlib -Wl,-e,_DllMain@12` (adding `-lgcc` if compiler
  helpers are needed; imported data symbols in `-nostdlib` builds
  must be declared `__declspec(dllimport)`).
- Export names are case-sensitive; use `__declspec(dllexport)` or
  a `.def` file (unprefixed C names under `EXPORTS` for GNU `ld`)
  so `BACKEND.DL` matches `BACKEND.DLL` 1:1. Delay-load imports
  and `.NET`/COM directories are not supported.

## Packing Bound PE32 Executables and `.DL` Libraries with UPX

`stub-pmx.exe` and `zrdxdpmi.exe` run UPX-packed PE32 `.EXE`
files (including images with TLS callbacks) provided UPX keeps
base relocations:

1. Pack the linked PE32 `.EXE` with `--strip-relocs=0`:
   ```bat
   upx -9 --strip-relocs=0 APP.EXE
   ```
   Plain `upx -9 APP.EXE` strips `.reloc` and sets
   `IMAGE_FILE_RELOCS_STRIPPED` (`0x0001`), causing
   `ZRDX loader error: can't relocate PE image` under DOS. With
   `--strip-relocs=0`, UPX keeps its outer relocation table
   (`UPX0` virtual-only section, `UPX1` compressed payload,
   `UPX2` imports/relocs/TLS).
2. Bind `stub-pmx.exe` **after** UPX:
   ```bat
   zbind -r -n APP.EXE
   ```
   `zbind` automatically clears stale out-of-range COFF
   `PointerToSymbolTable` and `NumberOfSymbols` fields (which
   `upx -9 --strip-relocs=0` preserves from unstripped
   `gcc -Wl,-S` images) and refuses to fall back silently to a
   DOS-only two-hop `MZ -> MZ -> PE` layout on any valid Win32
   PE32 `.EXE`, exiting with status `1` and a diagnostic if the
   split `MZ` + `PE32` layout cannot fit before the first
   section's `PointerToRawData`.
3. Optionally configure ZRDX stub settings after binding (for
   example, silencing the startup banner):
   ```bat
   zconf /B0 APP.EXE
   ```
   Under Git Bash / MSYS, use
   `MSYS_NO_PATHCONV=1 zconf /B0 APP.EXE`, pass `//B0`, or run
   from `cmd.exe` so `/B0` is not rewritten as a filesystem path.

- **Never run UPX after `zbind`**: UPX would pack the DOS stub or
  strip the 14-byte `"ZRDX"` trailer at `EOF`.
- **Never UPX-pack `.DL` libraries**: Keep `.DL` modules
  unpacked with their `.reloc` directory intact.
- **Unresolved import diagnostics**: Static import resolution
  failures abort with
  `ZRDX loader error: unresolved PE import: MODULE.DLL!symbol` or
  `MODULE.DLL!#ordinal`. Because UPX-packed PE32 executables
  resolve the original program's imports at runtime through UPX's
  own stub via `LoadLibraryA` and `GetProcAddress` (alongside
  `VirtualProtect` and `ExitProcess`), verifying imported symbols
  against ZRDX's DLL export lists on the unpacked binary before
  running UPX is recommended.

## Hardware, DPMI and Interrupt Access from `.DL`

### Execution Privilege and Memory Model

`.DL` code runs in the same flat 32-bit protected-mode
environment as the main executable (`CS`/`DS`/`ES`/`SS` base `0`,
limit `4 GB`) with `IOPL = 3` (under `stub-pmx.exe` /
`zrdxdpmi.exe` raw, XMS, and VCPI modes, or DPMI host port
permissions):

- Direct `in`/`out` port I/O (e.g., VGA DAC `3C8h`/`3C9h`, OPL
  `388h`-`38Bh`, PIT `40h`-`43h`, keyboard `60h`/`64h`, PIC
  `20h`/`A0h`) and `cli`/`sti` work directly without I/O
  permission traps.
- Flat 0-based pointers access conventional memory and VGA memory
  directly without selector manipulation (for example,
  `(uint8_t *)0xA0000` for Mode 13h / banked VGA, or
  `(uint8_t *)(seg * 16 + off)` for real-mode segments).

### Direct `INT 31h` DPMI Services

All standard DPMI 0.9 services (see `docs/D09ABI.MD`) are
callable via `INT 31h` inside `.DL` code:

- **`0100h` / `0101h`**: Allocate / free DOS conventional memory
  below 1 MB (VBE info blocks, DMA buffers, real-mode I/O
  buffers).
- **`0200h` / `0201h`**: Get / set real-mode interrupt vectors.
- **`0204h` / `0205h`**: Get / set protected-mode interrupt
  vectors (e.g., `IRQ0` timer `INT 08h`, `IRQ1` keyboard
  `INT 09h`, Sound Blaster IRQ). Save/reload `DS` and `ES` from a
  `CS:`-addressed variable inside asynchronous ISRs, terminate
  with `iretd`, chain or acknowledge PIC port `20h` cleanly, and
  restore all hooked vectors in
  `DllMain(..., DLL_PROCESS_DETACH, ...)`. ZRDX invokes
  `DLL_PROCESS_DETACH` on normal `ExitProcess`, unhandled
  Win32/CPU exceptions, and `FreeLibrary`.
- **`0300h` / `0301h` / `0302h`**: Simulate real-mode interrupt /
  far call with a 50-byte `DPMI_RMI` struct. Always zero `SS` and
  `SP` so the host supplies a real-mode stack (required for VBE
  `4F00h`/`4F01h` where `ES:DI` points to a `0100h`
  conventional-memory buffer).
- **`0303h` / `0304h`**: Allocate / free real-mode callbacks (up
  to 16 active callbacks).
- **`0501h` / `0502h`, `0600h`**: Allocate / free linear memory
  blocks and lock linear regions (`0600h` succeeds with `CF=0`
  for ISR code and data).
- **`0800h` / `0801h`**: Map / unmap physical memory above 1 MB
  (e.g., VESA 2.0+ Linear Frame Buffer). Addresses below
  `100000h` are rejected per DPMI 0.9 and are accessed directly
  as flat pointers instead.

### Protected-Mode Interrupt Translation vs. `DPMI 0300h`

- **`INT 10h`**:
  - *Direct `int` (Translated by ZRDX in Protected Mode)*:
    Register-only calls (`AH=00h`, `4F02h` mode set,
    `4F05h`-`4F07h`), palette calls (`1012h`/`1017h`, `4F09h` PM
    pointer translation), `1130h`, `4F0Ah`.
  - *Requires `DPMI 0100h` + `DPMI 0300h`*: Pointer-based VBE
    queries storing real-mode `seg:off` far pointers inside
    structs (`4F00h`, `4F01h`) and untranslated buffer calls
    (e.g., `AH=13h`, `4F04h`).
- **`INT 21h`**:
  - *Direct `int` (Translated by ZRDX in Protected Mode)*:
    Standard file, directory, memory, exec, and LFN (`AX=71xxh`)
    calls using flat `DS:EDX` / `ES:EDI` pointers via ZRDX's
    internal transfer buffer (`3Fh`/`40h` auto-chunked).
  - *Requires `DPMI 0100h` + `DPMI 0300h`*: Legacy FCB calls,
    network/redirector `5Dh`-`5Fh` calls, or unchunked IOCTL
    buffers exceeding the transfer buffer (`16 KB` default).
- **`INT 33h`**:
  - *Direct `int` (Translated by ZRDX in Protected Mode)*:
    Register-only mouse calls (`0000h`, `0003h`, `0004h`,
    `0007h`, `0008h`, etc.) plus translated pointer/callback
    functions (`0009h` cursor block, `000Ch` event callback
    wrapper, `0016h`/`0017h` state save/restore).
  - *Requires `DPMI 0100h` + `DPMI 0300h`*: Custom real-mode
    driver extensions outside standard `INT 33h` functions.

## `.DL` -> `.DLL` Resolution Rules (`src/peimp.asm`)

Applies to both `stub-pmx.exe` and `zrdxdpmi.exe`
(`%ifdef PEMAX`), for static imports, export forwarders
(`MODULE.Symbol`), and runtime `LoadLibrary` calls:

1. **Module normalization**:
   - `PENormName` / `PEFwdModName` normalizes the requested
     module name into `[ebp + FNames]` as an uppercase basename
     (adding `.DLL` when no extension was given, and mapping
     `api-ms-win-crt-*` to `UCRTBASE.DLL`).
2. **Pass 1 - `.DL` lookup**:
   - Build the `.DL` candidate name by replacing the extension
     of the basename (from its last `.`, or appending `.DL` if
     no `.` is present in a raw `FUser` path) with `.DL`:
     1. If `FUser` is set (`LoadLibrary` explicit argument), try
        `FUser` with its basename extension replaced by `.DL`.
     2. Try `<FDir><basename_with_.DL>` (next to the `.exe`).
     3. Try `<basename_with_.DL>` (in the current working
        directory).
3. **Pass 2 - `.DLL` (original) fallback**:
   - If Pass 1 did not find a `.DL` file, try the original name:
     1. If `FUser` is set, try `FUser` as given.
     2. Try `<FDir><FNames>` (next to the `.exe`).
     3. Try `<FNames>` (in the current working directory).
4. **Registration and diagnostics**:
   - `[ebp + FNames]` remains `<BASE>.DLL` (or the requested
     normalized name). Therefore:
     - `PERegFill` registers `RecName1 = <BASE>.DLL` and
       `RecName2 = PEExpName` (from the image's export directory,
       e.g. `<BASE>.DL` or `<BASE>.DLL`). Subsequent imports of
       `<BASE>.DLL`, forwarders `<BASE>.Func`,
       `GetModuleHandle("<BASE>")`,
       `GetModuleHandle("<BASE>.DLL")`, and
       `LoadLibrary("<BASE>.DLL")` all resolve to the
       already-loaded `.DL` module.
     - On No-LFN DOS (e.g. DOS 6.22), long names such as
       `KERNELBASE.DL` truncate in plain DOS open to 8.3
       `KERNELBA.DL`, the shipped name of `KERNELBASE.DLL`.
     - If neither `.DL` nor `.DLL` exists, the loader reports
       the requested module name (`ZRDX loader error: can't open
       PE DLL:
       <FNames>`).

## C Tooling (`zbind`, `zconf`, `aligner`)

`src/zcfg.h` and `src/zcfg.c` provide the shared 14-byte `"ZRDX"`
trailer pack/unpack/read/write logic and Win32 / POSIX file
operations (on DOS the Win32 build runs on ZRDX's `KERNEL32.DLL`,
which provides LFN).

- **`bin/zbind.exe`**:
  - *Target*: dual Win32 + DOS PE32
  - *Build*: `src/MKTOOLS.PY` (MinGW, Pattern 1 flags with
    `-march=i386` and `src/crt386.c`, see "Targeting a 386"),
    UPX, `stub-pmx` bound
- **`bin/zconf.exe`**:
  - *Target*: dual Win32 + DOS PE32
  - *Build*: same
- **`src/aligner.exe`**:
  - *Target*: dual Win32 + DOS PE32 (build only)
  - *Build*: same

The tools import only `KERNEL32` and `MSVCRT` functions exported
by ZRDX's DLLs (`tests/build/IMPCHK.PY`). `zbind.exe` reads the
stubs from its own directory. See `docs/BUILD.MD` for the
bootstrap order.

## Testing and Verification

`.DL` resolution, split `MZ` + `PE32` dual Win32/DOS execution,
`upx -9 --strip-relocs=0` + `zbind` integration, `stub-pmx` CPU
exception SEH + `.DL` detach, `GetCommandLine` path quoting, and
`MODULE.DLL!symbol` import diagnostics are verified by:

```bat
python tests/dl/TESTDL.PY
```
