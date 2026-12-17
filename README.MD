<div align="center">

```
 ______ ____  ______  __
|___  /|  _ \|  _ \ \/ /
   / / | |_) | | | \  /
  / /__|  _ <| |_| /  \
 /_____|_| \_\____/_/\_\
```

# 🔥 ZRDX — Zurenava DOS Extender 🔥

**A DOS4G/W-compatible 32-bit DOS extender — rebuilt with free tools, and still tiny.**

[![License: CC0](https://img.shields.io/badge/license-CC0%201.0-brightgreen?style=for-the-badge)](LICENSE)
[![Platform](https://img.shields.io/badge/platform-MS--DOS-blue?style=for-the-badge&logo=windowsterminal&logoColor=white)](#-quick-start)
[![Release](https://img.shields.io/badge/release-0.54OSE-orange?style=for-the-badge)](history.txt)
[![DPMI](https://img.shields.io/badge/DPMI-0.9%20%E2%80%94%2049%2F49-red?style=for-the-badge)](docs/D09ABI.MD)
[![Assembler](https://img.shields.io/badge/core-NASM%20assembly-purple?style=for-the-badge)](#-building-from-source)

**⚡ stub 14.5 KB ⚡ DPMI 0.9: 49 of 49 ⚡ VCPI / XMS / RAW ⚡ up to 4 GB ⚡ LE · PE + DLL · RDOFF2 ⚡ Win32 console layer ⚡**

*Original author: Sergey Belyakov (1998-1999)
Open source edition: DosWorld (2026)*

</div>

---

## 🚀 What is it?

ZRDX is a **DOS extender**: a tiny stub that is *bound* to the start of your 32-bit
executable. The program starts, the stub switches the PC to protected mode, loads
the main module and hands it a flat 32-bit world — exactly what DOS/4G(W) does,
but small, free and hackable. No `DOS4GW.EXE` next to your program. 🎉

It is also a **standalone DPMI 0.9 host** (`zrdxdpmi.exe`) for 16-bit and 32-bit clients.
The same host runs **console Win32 programs** (PE32 with imports and DLLs): ZRDX ships
clean-room `KERNEL32.DLL`, `MSVCRT.DLL`, `UCRTBASE.DLL` and friends, so a program built
with Open Watcom (`-bt=nt`) or 32-bit MinGW-w64 runs in plain DOS.

| | |
|---|---|
| 🎯 **Targets** | programs built for **DOS4G/W**, **PMODE/W**, **DOS32A**, **WDOSX** with Watcom C/C++, TMT Pascal, LadSoft C, … |
| 📦 **Formats** | **LE** (DOS4G/W style), **PE32** EXE and DLL (imports, forwarders, `LoadLibrary`, TLS, SEH, relocations), **RDOFF2** (`.rdf`, NASM + RLINK) |
| 🧠 **Memory** | all physical memory (up to **4 GB**); in a test with 3000 MB RAM one `malloc` returned a 2995 MB block (DOS/4GW: 62 MB) |
| 🔌 **DPMI** | **DPMI 0.9, all 49 specified INT 31h functions** — 42 full, 6 paging no-ops (memory is nonpageable), vendor lookup 0A00h (only the `ZRDX` PE service of `stub-pmx.exe`). [Native DPMI 0.9 ABI](docs/D09ABI.MD) |
| 🖥️ **Hosts** | runs under **DPMI**, **VCPI**, **XMS** and **RAW**; it picks what is available |
| 🔁 **DOS calls** | translates everything PMODE/W translates (except identification) and almost all of DOS4G/W |
| 📁 **Long names** | **LFN API** (int 21h, AX=71xxh) with buffer translation |
| 📋 **Clipboard** | **Windows clipboard API** (int 2Fh, AX=17xxh), text and bitmaps translated both ways |
| 📏 **Size** | every packed stub is **14 848 bytes**; `stub-pmx.exe` (PE with imports or DLLs) is **19 456 bytes** |
| 🪟 **Win32** | console layer: `KERNEL32`, `KERNELBASE`, `USER32`, `NTDLL`, `ADVAPI32`, `SHELL32`, `MSVCRT`, `UCRTBASE` (also the `api-ms-win-crt-*` names). See [`docs/WIN32.MD`](docs/WIN32.MD) |
| 🛠️ **Tools** | built with **NASM + Open Watcom + MinGW-w64 + UPX** — no proprietary compilers |

> 💡 The list of all translated DOS functions is in [`src/extender.asm`](src/extender.asm).

---

## ⚡ Quick start

Everything you need is in [`bin/`](bin):

| File | What it is |
|---|---|
| `zbind.exe` | binds a ZRDX stub to your program (one dual Win32 + DOS tool, 386 or better) |
| `stub-le.exe` | the stub for **LE** programs (DOS4G/W style) |
| `stub-pe.exe` | the stub for **PE** programs without imports |
| `stub-pmx.exe` | the stub for **PE** programs with imports or DLLs (chosen by `zbind`, or forced with `-pmx`); tries `.DL` first and falls back to `.DLL` (see [`docs/DL.MD`](docs/DL.MD)) |
| `stub-rdf.exe` | the stub for **RDOFF2** (`.rdf`) programs |
| `zconf.exe` | changes the settings of a bound program (one dual Win32 + DOS tool, 386 or better) |
| `zrdxdpmi.exe` | standalone **DPMI 0.9 host** (RAW / XMS / VCPI) with the PE loader: `zrdxdpmi PROGRAM.COM`, `zrdxdpmi PROGRAM.EXE` (PE + `.DL` / `.DLL`) |
| `*.DL` | the Win32 layer (8 libraries, see below), named `.DL` so that Windows ignores them; put the ones your program uses next to the `.exe` or in the current directory (DOS builds of your own libraries can be `*.DL` alongside Win32 `*.DLL`; see [`docs/DL.MD`](docs/DL.MD)). `KERNELBA.DL` is the DLL `KERNELBASE.DLL`: DOS finds it under the 8.3 name, LFN is not needed. |

> ⚠️ `zbind.exe` takes the stubs **only from its own directory**
> — keep `zbind.exe` and the `stub-*.exe` files together. `zbind.exe` and `zconf.exe`
> are PE32 programs bound to `stub-pmx.exe`: they run on Windows and on DOS (386+;
> on DOS keep `KERNEL32.DL` and `MSVCRT.DL` next to them or in the current directory).
> The stub is chosen by the format of the input file; you do not pick it.

```bat
:: 1. build a 32-bit DOS4G/W-style program (Watcom example)
wcl386 -l=dos4g -bt=dos hello.c

:: 2. bind ZRDX to it
zbind -c hello.exe hellz.exe

:: 3. run it - no DOS4GW.EXE needed
hellz.exe
```

```
Zurenava DOS extender, version 0.54OSE. Copyright(C) 1998-1999, Sergey Belyakov
Copyright(C) 2026, Viacheslav Komenda
hello from 32-bit
```

Want a DPMI host for a separate DPMI client instead of binding? Run it through the host:

```bat
zrdxdpmi myclient.com      :: the host owns discovery (1687h) for this command only
```

The first client fixes the bitness of the VM — do not mix 16-bit and 32-bit clients in one run.
If a DPMI host is already resident (HDPMI32, for example), `zrdxdpmi` runs a PE program as a client
of that host; any other program stops with a message.

---

## 🔗 Binding: `zbind` (`zbind.exe`)

The stub is **bound to the start of the executable**. `zbind` looks at the
input file and picks the stub: `LE` → `stub-le.exe`, `PE` → `stub-pe.exe`,
`PE` with imports or a DLL → `stub-pmx.exe`, `RDOFF2` → `stub-rdf.exe`. To put it on an already linked program use `-r` or `-c`.
For a PE the stub can be forced with `-pe` or `-pmx`:

| Command | What it does |
|---|---|
| `zbind -r prog.exe` | **r**eplaces the old stub with ZRDX and makes a backup copy |
| `zbind -r -n prog.exe` | the same, **n**o backup copy |
| `zbind -c prog.exe out.exe` | **c**opies the program to a new file and binds ZRDX to it; the original stays untouched |
| `zbind -w zrdx.exe` | **w**rites the **LE** stub itself to a file (a copy of `stub-le.exe`) |
| `zbind -c -pmx host.exe hostz.exe` | binds `stub-pmx.exe` to a PE **without imports** that loads DLLs at run time (`LoadLibrary`, see [`docs/SDK.MD`](docs/SDK.MD)) |
| `zbind -c -pe prog.exe progz.exe` | binds `stub-pe.exe` (the default for a plain PE) |
| `-y` | assume **y**es: never ask before an overwrite |

A wrong switch is an error (exit code 1, nothing is written):
`-pe`/`-pmx` on an `LE` or `RDOFF2` program, `-pe` on a PE with
imports or a DLL, both switches together, or a switch with `-w`.

```bat
zbind -r -n doom.exe              :: bind to doom.exe, no backup
zbind -c doom.exe doomz.exe       :: doomz.exe = doom.exe + ZRDX
```

### 📚 The formats

| Format | What the loader does | Limits |
|---|---|---|
| **LE** | loads objects, applies fixups, creates selectors (16/32-bit, flat) | as in DOS4G/W |
| **PE** | allocates the image at any free address, loads sections, applies **base relocations** when the address differs from `ImageBase`, resolves imports **by name and by 16-bit ordinal** (also export forwarders and `api-ms-win-crt-*`), runs `DllMain`, `.tls` static TLS + callbacks, and SEH handlers, gives flat 4 GB code/data selectors, starts at the entry point | PE32/i386 only, up to 32 sections; **no delay imports**, no threads; a `.reloc` directory is required unless the image lands on its `ImageBase`; stack = `SizeOfStackReserve` (64 KB … 4 MB) |
| **RDOFF2** | loads `code`/`data`/`bss`, applies relocations, starts at the exported symbol `start` (or at the code start); a return stub is on the stack, so `RET` ends the program | single module: no `import`, `library`, `segrelo`, `farimport`; `EAX`/`EBX` = linear address of the code, `EDX` = linear address of the PSP |

For standard Win32 PE32 `.EXE` files, `zbind` writes a **single-hop split `MZ` + `PE32` layout**: `e_lfanew` points directly to `"PE\0\0"` inside the first 4 KB (`SizeOfHeaders`), while the DOS extender stub body sits between the PE headers and the first section (`FirstSection.PointerToRawData`). A single bound `.EXE` — including images packed with `upx -9 --strip-relocs=0` — therefore runs natively on both Windows (Win32/WOW64) and DOS/DPMI. Stale out-of-range COFF `PointerToSymbolTable` fields left by UPX are cleared automatically, and `zbind` refuses silent fallback to a DOS-only two-hop layout for valid PE32 executables.

```bat
nasm -f rdf hello.asm -o hello.o        :: 32-bit code, global start
rlink rdf /o=hello.rdf hello.o          :: see the RTools project
zbind -c hello.rdf hello.exe            :: stub-rdf.exe is used
```

Want ZRDX bound at **link time**? Extract the stub and give it to `wlink`:

```bat
zbind -w zrdx.exe
wlink ... option stub=zrdx.exe
```

---

## 🪟 Win32 console programs

`zrdxdpmi.exe` (or a program bound to `stub-pmx.exe`) loads a console PE32 program and the
DLLs it imports. For every static import, export forwarder and `LoadLibrary` call, the PE
loader tries `.DL` first and falls back to `.DLL` ([`docs/DL.MD`](docs/DL.MD)), so a single PE32 `.exe` can run
under Win32 (using `.DLL`) and under DOS / ZRDX (using `.DL`) from the same folder.
The shipped Win32 DLLs are written from public API documentation only (clean room, [`docs/WIN32.MD`](docs/WIN32.MD)); every export has a test.

| DLL | Exports | What it gives |
|---|---|---|
| `KERNEL32.DLL` | 173 | files, wide-character (`*W`) LFN file/directory APIs, console, memory and heap, environment, code pages, TEB/PEB behind `FS`, full SEH + `SetUnhandledExceptionFilter` + `RtlUnwind`, static and dynamic TLS, `LoadLibrary`, quoted executable path in `GetCommandLineA` / `GetCommandLineW`, monotonic 1,193,182 Hz 8254 PIT Read-Back `QueryPerformanceCounter` with 1-ms `GetTickCount` / `Sleep` |
| `KERNELBA.DLL` | 173 | forwarders to `KERNEL32` (`KERNELBASE.DLL` under DOS 8.3) |
| `MSVCRT.DLL` | 372 | C runtime: stdio, strings, ctype, stdlib, time, math with x87 state, wide characters and `*w*` filesystem APIs, `setjmp`, `signal`, console keys `_getch` / `_getche` / `_kbhit`, temporary files, `%COMSPEC% /C` `system` / `_wsystem` |
| `UCRTBASE.DLL` | 397 | Universal CRT runtime plus `api-ms-win-crt-*.dll` loader redirection |
| `USER32.DLL` | 37 | console subset: `wsprintf` / `wvsprintf`, `MessageBox` (text), `GetKeyState` / `GetAsyncKeyState` for Shift, Ctrl, Alt and the lock keys (other keys give 0), system metrics, OEM/ANSI conversion |
| `NTDLL.DLL` | 11 | `RtlUnwind` and runtime helpers |
| `ADVAPI32.DLL` | 10 | registry stubs without keys and user/system helpers |
| `SHELL32.DLL` | 6 | `CommandLineToArgvW` and shell helpers |

Key runtime highlights: wide-character (`*W`) LFN file and directory APIs, `%COMSPEC% /C` `system` / `_wsystem`, automatic quoting of the executable path in `GetCommandLineA` / `GetCommandLineW` when it contains spaces or tabs, full SEH + `SetUnhandledExceptionFilter` + `DLL_PROCESS_DETACH` cleanup on CPU faults (both unbound under `zrdxdpmi.exe` and bound with `stub-pmx.exe`), and monotonic 1,193,182 Hz 8254 PIT Read-Back `QueryPerformanceCounter` with 1-ms `GetTickCount` / `Sleep`.

Build them on the host with MinGW-w64 and NASM: `python win32/BUILD.PY -o bin` (builds all 8 libraries as `*.DL`, including the generated `KERNELBA.DL`).
Programs for ZRDX itself can load plug-in DLLs through the `ZRDX` service
([`docs/SDK.MD`](docs/SDK.MD), headers in [`sdk/`](sdk)). Details, limits, and export lists:
[`docs/WIN32.MD`](docs/WIN32.MD), [`docs/DL.MD`](docs/DL.MD), [`docs/SDK.MD`](docs/SDK.MD), and
[`docs/BUILD.MD`](docs/BUILD.MD).

---

## 🔀 One .EXE for Win32 and DOS / DPMI (.DL)

A **`.DL`** (*DOS Link Library*) is a standard 32-bit PE (`PE32` i386) DLL named
`.DL` instead of `.DLL`. Because Windows ignores `*.DL` files while ZRDX (`stub-pmx.exe`
and `zrdxdpmi.exe`) searches **`.DL` before `.DLL`** for every import, forwarder, and
`LoadLibrary` call, a **single `zbind`-bound PE32 `.EXE`** runs natively on both Windows
and DOS / DPMI from the exact same folder:

- **Windows (Win32 / WOW64)** follows `e_lfanew` (`0x3C`) straight to the `"PE\0\0"` header,
  skips `stub-pmx.exe`, and ignores the 14-byte `"ZRDX"` trailer at `EOF`.
- **DOS / DPMI** executes `stub-pmx.exe` at offset 0 (or `zrdxdpmi.exe APP.EXE` for an
  unbound PE), enters 32-bit protected mode, and loads the exact same PE32 image.

| Platform | Entry & Loader | System / Runtime Libraries | App Backend (`ENGINE.DLL` import) |
|---|---|---|---|
| **Windows (Win32 / WOW64)** | Windows PE loader jumps via `e_lfanew` | Loads native `System32` DLLs (`kernel32.dll`, `msvcrt.dll`, ...) | Loads Win32 `ENGINE.DLL` next to the `.EXE` |
| **DOS / DPMI (`stub-pmx` or `zrdxdpmi`)** | `stub-pmx.exe` (or `zrdxdpmi.exe`) maps the same PE32 image | Loads `KERNEL32.DL`, `MSVCRT.DL`, ... next to the `.EXE` | Loads DOS `ENGINE.DL` first (falls back to `ENGINE.DLL` if no `.DL`) |

```bat
:: Build once with Open Watcom and bind stub-pmx.exe
wcl386 -zq -bt=nt -l=nt app.c
zbind -r -n app.exe
```

```text
APPDIR\
  APP.EXE          :: runs natively on both Windows and DOS / DPMI
  KERNEL32.DL      :: ZRDX bin\KERNEL32.DL, copied (ignored by Windows)
  MSVCRT.DL        :: ZRDX bin\MSVCRT.DL, copied (ignored by Windows)
  ENGINE.DLL       :: optional Win32 backend (used on Windows)
  ENGINE.DL        :: optional DOS/DPMI backend (used on DOS before ENGINE.DLL)
```

A program built with the stock MinGW startup code needs a 486 or better: that code has `LOCK CMPXCHG`, a 486 instruction, even with `-march=i386`. To run on a 386, use the startup file `src/crt386.c` (C only; it replaces the MinGW startup code, and `zbind`, `zconf` and `aligner` use it) and keep the rest of the program to 386 instructions (`python tests/build/CPUCHK.PY APP.EXE` checks it):

```bat
i686-w64-mingw32-gcc -O2 -march=i386 -fno-math-errno ^
  -D__USE_MINGW_ANSI_STDIO=0 -mcrtdll=msvcrt-os -static-libgcc ^
  -nostartfiles -Wl,-e,_start386 -Wl,--dynamicbase -Wl,-s ^
  -o APP.EXE app.c crt386.c
```

A program bound with a stub older than this release does not search `*.DL`: re-bind it with `zbind -r`, or use the libraries under their `*.DLL` names.

A program can tell the two systems apart: `GetModuleHandleA("DPMI?")` returns `(HANDLE)1` under ZRDX and `NULL` on Windows (the name cannot be a file name; the value is a flag, not a module handle).

```c
if (GetModuleHandleA("DPMI?") != NULL) {
    /* DOS / DPMI (ZRDX) */
} else {
    /* Windows */
}
```

Full rules, resolution order, and patterns: [`docs/DL.MD`](docs/DL.MD).

---

## 🔌 DPMI 0.9 coverage

The built-in host was checked against the DPMI 0.9 specification (in [`docs/`](docs)):

| Class | Calls | Notes |
|---|---|---|
| ✅ Full | **42** | descriptors, DOS memory, interrupts and exceptions, real-mode translation, callbacks, memory, physical mapping, virtual IF, **debug watchpoints 0B00h-0B03h** |
| 🟡 No-op | **6** | 0600h-0603h, 0702h, 0703h: page lock / demand paging succeed, because memory is nonpageable |
| 🔎 Lookup | **1** | 0A00h: optional vendor API lookup; the only vendor is `ZRDX` (the PE service of the `stub-pmx.exe` kernel, 32-bit clients); the native host and foreign hosts answer CF=1 |

**49 of 49** functions are in the dispatch table, for 16-bit and 32-bit clients. Current
qualification: **55 native cases** and **17 bound API cases** on each of RAW, XMS and VCPI,
95 loader results and 11 tooling tests. Details, limits and evidence: [`docs/D09ABI.MD`](docs/D09ABI.MD)
and [`docs/BUILD.MD`](docs/BUILD.MD).

> Honest note: memory is **not swapped to disk** in release builds.
> An experimental SWAP build (off by default, QEMU RAW/XMS only) pages client memory to a file; its size is set per program with `zconf /S<hex MB>` (0 = off): [`docs/BUILD.MD`](docs/BUILD.MD).

---

## 🎛️ Settings: `zconf` (`zconf.exe`)

```bat
zconf [options] <filename>
```

`<filename>` is a program bound with `zbind`. Without switches `zconf`
prints the current configuration; with switches it prints what changes and
writes the new values.

| Switch | Meaning | Default |
|---|---|---|
| `/X<hex>` | max. XMS/RAW memory to allocate, in **KB** | `FFFFFFFF` |
| `/L<hex>` | conventional memory to **leave free**, in paragraphs | `F000` |
| `/T<hex>` | size of the DOS **transfer buffer**, in paragraphs (max `1000`) | `400` |
| `/M<0/1>` | detection order: `0` = DPMI → VCPI, `1` = VCPI → DPMI | `0` |
| `/B<0/1>` | startup copyright banner: `0` = off, `1` = on | `1` |
| `/S<hex>` | max. swap file size in MB (`0..80`, `0` = off) | `0` |
| `/H`, `/?` | help | |

<details>
<summary><b>📖 What do these switches really do?</b> (click)</summary>

**`/X`** — RAW/XMS can't change the amount of memory on the fly, so the extender
takes *all* free memory at start. If your program then runs another one
(`exec`), the child gets no extended memory. If you plan to use `exec`, estimate
what your program needs and set this value. In VCPI and DPMI modes there is no
such problem: they allocate smartly.

**`/L`** — when the DPMI server is initialised, all DOS memory minus this value
joins the DPMI memory pool. Lowering it gives the client more memory. If you are
going to `exec`, keep the default (`0F000h`). Close to `0` lets you run small
programs even without extended memory.

**`/T`** — DOS works only with low memory, but extended-mode parameters can be
anywhere, so there is a buffer to carry data between the two worlds. A big read
is split into chunks of this size. A bigger buffer means fewer calls and faster
I/O, but less free low memory.

**`/M`** — order of probing protected-mode interfaces.
`0` = dpmi / vcpi / xms / raw (default), `1` = vcpi / dpmi / xms / raw. The first one that
works wins. The standard recommends DPMI first, but some DPMI servers are buggy
or provide VMM when it is not needed and only slow things down — that is why
most extenders (DOS4G/W included) prefer VCPI when it is present.

**`/B`** — no comment. *Banners must die!* 😄

</details>

### 💾 Where the settings live

The settings are the **last 14 bytes of the bound program**:

```
 offset  size  field
 ------  ----  -----------------------------------------------
  -14      4   signature "ZRDX"
  -10      1   flags: bit 0 = banner off, bit 1 = VCPI before DPMI
   -9      1   max. swap file size (MB, 0..80h)
   -8      2   transfer buffer size (paragraphs)
   -6      4   max. XMS/RAW memory (KB)
   -2      2   low memory to leave free (paragraphs)
```

`zbind` writes the default block; the stub reads it at start (it opens its own
file anyway). Because it does not depend on the stub code, **the stub can be
UPX-packed** and still be configured. Programs bound by an older binder with
no such block get a default one appended when `zconf` updates them (also for any other file).

### 🧩 Why so few switches?

You may notice there are far fewer settings than in PMODE/W or DOS32A. The ZRDX
kernel configures itself dynamically:

- **Page tables** (and low memory) are allocated in VCPI mode on demand, always
  from the top of memory — the addressable space stays up to 4 GB.
- **Physical-to-linear mappings** are allocated on demand, also up to 4 GB.
- **LDT** starts with one page (511 selectors) and grows up to 8191.
- **Stacks** are managed by an exclusive system and need no tuning. The only
  thing you may want to touch is the common DOS stack (you need just one); the
  default 512 bytes is plenty.
- **Real-mode callbacks**: more than 20 will not work under DPMI, because most
  DPMI servers limit them to 20.

---

## 🛠️ Building from source

Only **free tools**. No Borland C, no TASM, no TLINK, no MS link.

| Tool | Version | Used for |
|---|---|---|
| [**NASM**](https://nasm.us/) | 3.01 on the host, 0.98.39 in DOS | the stubs, the DPMI host, assembly parts of the Win32 DLLs |
| [**Open Watcom**](https://github.com/open-watcom/open-watcom-v2) | `wmake`, `wlink` | linking the stubs (DOS side), building the test programs |
| [**MinGW-w64**](https://www.mingw-w64.org/) | `i686-w64-mingw32-gcc` (tested with 15.2) | the dual C tools `zbind`, `zconf`, `aligner` and the Win32 DLLs (required) |
| [**UPX**](https://upx.github.io/) | 5.x (tested with 5.1.0 and 5.3.1) | packing the stubs and the tools |

The C tools are built first by `python src\MKTOOLS.PY` (MinGW, flags of [`docs/DL.MD`](docs/DL.MD)); they import only `KERNEL32` and `MSVCRT`. On Windows, running `build.bat` in `src\` invokes `src\mkwin.py`, which assembles OMF objects with host NASM, builds the tools with MKTOOLS.PY, runs Open Watcom `wmake unpacked` inside a hidden DOSBox-X session using a private config copy, packs and aligns the stubs on the host (`14 848` bytes for `stub-le` / `stub-pe` / `stub-rdf`, `19 456` bytes for `stub-pmx`), packs the tools with UPX and binds them with `stub-pmx` (`zbind.exe`, `zconf.exe`, `aligner.exe`), and installs the binaries into `bin\`. On other hosts the same steps run inside DOSBox-X (`wmake all`, `wmake install`, see [`docs/BUILD.MD`](docs/BUILD.MD)). The 8 Win32 DLLs are built on the host (MinGW-w64 and NASM) by `python win32\BUILD.PY`; `src\mkwin.py` builds them into `bin\` first.

```bat
python MKTOOLS.PY     :: MinGW build of the dual tools (first)
build.bat             :: Windows host build (tools, zrdxdpmi, stubs) and install
wmake all             :: DOS build: zrdxdpmi.exe, padded stubs, bound tools
wmake install         :: copy zbind, zconf, zrdxdpmi.exe and the stubs to ..\bin
wmake clean
```

`makefile` assembles with `NASMOPT = -O9` (accepted by NASM 0.98.39 and 3.x). The full
reproducible build and check, which runs everything under DOSBox-X, is one command:

```sh
python3 tests/CHECK.PY --work /tmp/ZRDXWORK
```

The whole release matrix (CHECK.PY, the native host, RAW / XMS / VCPI on QEMU, native and
bound) is one more command, `tests/dpmi/MATRIX.PY`. The list of all
commands to run before a release is "Full test set" in [`docs/BUILD.MD`](docs/BUILD.MD).

The runner needs `ZRDX_DOSCONF` (a dosbox-x config), `ZRDX_DRIVE_C` (DOS tools) and
`ZRDX_DRIVE_D` (Open Watcom); the scratch root `ZRDX_SCRATCH` defaults to `/tmp`.
All variables, the native host, QEMU qualification, installation and reports:
[`docs/BUILD.MD`](docs/BUILD.MD). Do not mix stubs from different builds.

### 🧪 Tests

| Where | What |
|---|---|
| `tests/CHECK.PY` | the full runner: builds in scratch, runs all suites, writes `RESULT.JSN` |
| `tests/rdf/` | about 50 self-checking programs for the RDF and LE loaders (each prints `ok` or `FAIL`) |
| `tests/dpmi/` | native DPMI host fixtures, 55 cases, RAW / XMS / VCPI, QEMU for CPU-fault checks |
| `tests/pe/`, `tests/mz/`, `tests/bind/` | generated PE (with DLLs, TLS, forwarders), MZ-aligner and binder inputs, valid and damaged |
| `tests/win32/` | the Win32 layer: console programs built by Open Watcom for KERNEL32, USER32, MSVCRT, UCRTBASE and the others |
| `tests/win32/TESTWFS.PY` | Wide-path (`*W`) filesystem/CRT APIs, LFN `GetModuleFileNameA`, `FileTimeToDosDateTime`, `GetDiskFreeSpaceExA`, `_wgetenv`, `system`/`_wsystem`, and PIT `QueryPerformanceCounter`/`GetTickCount` resolution and monotonicity |
| `tests/win32/TESTTMP.PY` | temporary files, `zrdxdpmi` under `wmake` and under a resident HDPMI32, faulting clients, the EXEC stack guard |
| `tests/win32/TEST386.PY` | the tools and `Interlocked*` on DOSBox-X `cputype=386` and pentium; `tests/build/CPUCHK.PY` finds instructions newer than a 386 in the tools and DLLs |
| `tests/win32/TESTSIM.PY` | SSE and AVX: CPUID against what really runs, XMM / YMM / x87 state across DOS calls and exceptions, on QEMU CPUs from 486 to EPYC and on DOSBox-X |
| `tests/win32/TESTFPU.PY` | CRn and HLT in a client, PAE before the start, `IsProcessorFeaturePresent` against CPUID, x87 errors as SEH exceptions and `SIGFPE`, on QEMU CPUs, HDPMI32 and DOSBox-X |
| `tests/pe/LACK.PY` | PE programs on hosts that lack a DPMI function (QEMU; `CHECK.PY --qemu PATH` runs it) |
| `tests/dl/TESTDL.PY` | `.DL` -> `.DLL` lookup priority, split `MZ`+`PE32` dual Win32/DOS executables, UPX `--strip-relocs=0`, `stub-pmx` CPU exception SEH + `.DL` detach, `GetCommandLine` path quoting, and `MODULE.DLL!symbol` import diagnostics |
| `tests/setup/ZRDXCONF.PY` | `zconf` settings trailer creation, option round-trips, and error handling |
| `tests/build/IMPCHK.PY`, `CPUCHK.PY` | imports of the tools; no instruction newer than a 386 in the tools and DLLs |
| `tests/build/MKCHECK.PY`, `DOCCHECK.PY` | Makefile `%include` dependency audit; documentation links, export counts and the 65-column line limit |
| `tests/swap/` | the SWAP build, RAW and XMS on QEMU (`SWAPRUN.PY`) |
| `tests/clip/` | clipboard mock |
| `tests/mem/` | `malloc` size comparison with DOS/4GW and CauseWay |

Covered: DPMI selectors, memory stress (random allocate/resize/free with patterns), out-of-memory,
exception handlers, relocations, `start` lookup, PSP and registers at entry, 1 MB BSS, deep recursion,
DOS file I/O larger than the transfer buffer, LFN and clipboard translation.

### 📏 Memory available to `malloc`

`tests/mem` has a small Watcom C program (it prints the largest block one `malloc` can return) and batch files that build `memd.exe` (DOS/4GW), `memc.exe` (CauseWay) and `memz.exe` (ZRDX); see [`docs/BUILD.MD`](docs/BUILD.MD). In DOSBox-X with 3000 MB of RAM ZRDX gave one block of 2995 MB, DOS/4GW only 62 MB; CauseWay gave about 1 GB through its swap file (historical measurement noted in [`docs/BUILD.MD`](docs/BUILD.MD)).

### 🔬 Experimental: SWAP

The old dormant `vmm.asm` was removed (task 132). Paging to a file
now lives in `src/swapmm.asm`, built only with `%assign SWAP 1`;
see [`docs/BUILD.MD`](docs/BUILD.MD). `tests/swap/SWAPRUN.PY --regress`
runs the whole regression on the SWAP build (RAW and XMS on QEMU).

---

## 🗂️ Repository

```
bin/        prebuilt: zbind.exe, zconf.exe,
            stub-le.exe, stub-pe.exe, stub-pmx.exe, stub-rdf.exe,
            zrdxdpmi.exe (standalone DPMI host with the PE loader)
            and the Win32 DLLs (*.DL)
assets/     FD14.IMG (FreeDOS floppy for QEMU), RLINK.EXE
src/        the sources (NASM and C), makefile, and build.bat
  zrdx.asm      main file, includes everything (builds stub-le.exe)
  zrdxpe.asm    PE stub root     zrdxrdf.asm  RDOFF2 stub root
  zrdxdpmi.asm   host-only root; zrdxnp.asm = product zrdxdpmi.exe
  gmacros.asm   macros of virtual segments and labels
  segdefs.asm   segment layout and sizes
  extender.asm  DOS/BIOS call translation tables and handlers
  dpmifunc.asm  DPMI functions (int 31h; the second half is dpmifun2.asm)
  realinit.asm, protinit.asm  backend detection, entering PM
  prothand.asm, realhand.asm  interrupts and mode switches
  mem.asm, smm.asm            memory services (smm = active backend)
  leldr.asm / peldr.asm / rdfldr.asm   LE, PE32, RDOFF2 loaders
  peload.asm, pereg.asm, peexp.asm, peimp.asm   PE images, modules,
                exports, imports (DLL service); vendor.asm = ZRDX API
  nathost.asm   native host (zrdxdpmi.exe)
  binder/       zbind.exe source (zbind.c)
  aligner/      stub aligner
  zcfg.c, zcfg.h  shared 14-byte "ZRDX" trailer and file I/O module
  zconf.c       the settings utility (zconf.exe)
  swapmm.asm    experimental paging to a file (SWAP builds)
  MKTOOLS.PY    MinGW build of zbind, zconf and aligner
  crt386.c      their startup code (no 486 instruction)
  build.bat     Windows build (runs mkwin.py)
win32/      the Win32 DLLs (C and NASM, built with BUILD.PY) and their
            export lists (.DEF)
sdk/        ZRDXAPI.H / ZRDXAPI.INC: the ZRDX service for PE programs
tests/      CHECK.PY and the suites above
docs/       README.MD, BUILD.MD, WIN32.MD, DL.MD, SDK.MD, D09ABI.MD, BACKLOG.TXT, HISTORY.TXT, specs
history.txt changes by version
LICENSE     CC0 1.0
```

Documentation index and guides:

- [`docs/README.MD`](docs/README.MD) — documentation index
- [`docs/BUILD.MD`](docs/BUILD.MD) — building, testing, packaging, swap & qualification runners
- [`docs/WIN32.MD`](docs/WIN32.MD) — Win32 console subsystem, 8 clean-room DLLs, host notes
- [`docs/DL.MD`](docs/DL.MD) — `.DL` dual Win32/DOS PE32 libraries and split `MZ`+`PE32` binding
- [`docs/SDK.MD`](docs/SDK.MD) — ring-3 `INT 2Fh 168Ah` `"ZRDX"` vendor API & `sdk/` wrappers
- [`docs/D09ABI.MD`](docs/D09ABI.MD) — native DPMI 0.9 host ABI, frames, locked stacks, budgets

---

## 📜 History

Current release: 0.54OSE.

Version **0.51OSE** moved the project to NASM + Open Watcom + UPX, stored the settings trailer
at the end of the bound file, rewrote the configurator and binder, and added the PE and RDOFF2
loaders. Current release **0.54OSE** and subsequent updates cover DPMI 0.9 hardening, the native
`zrdxdpmi.exe` host with the PE loader and DLL service, portable C89 `zbind` and
`zconf` (one dual Win32 + DOS build, 386+), `14 848`-byte packed stubs, the `19 456`-byte `stub-pmx.exe`, single-hop
split `MZ`+`PE32` dual Win32/DOS binding, `.DL` -> `.DLL` library lookup, the 8 clean-room
Win32 DLLs (`KERNEL32`, `KERNELBA`, `USER32`, `NTDLL`, `ADVAPI32`, `SHELL32`, `MSVCRT`,
`UCRTBASE`, built with MinGW-w64), TEB/SEH/TLS, PIT-backed high-resolution timers, DOS detection with
`GetModuleHandleA("DPMI?")`, and the state of the Shift, Ctrl, Alt and lock keys. See
[`history.txt`](history.txt), the task log in [`docs/HISTORY.TXT`](docs/HISTORY.TXT), and the
plans in [`docs/BACKLOG.TXT`](docs/BACKLOG.TXT).

---

## ⚠️ Notes and limitations

- **Memory is not swapped to disk** in release builds. Swap-file paging exists only as an experimental build (`%assign SWAP 1`, tested on QEMU RAW/XMS, not on VCPI); see [`docs/BUILD.MD`](docs/BUILD.MD). DPMI 0600h/0601h count page locks there and are no-ops otherwise.
- **DPMI:** 0.9 only; DPMI 1.0 is not implemented and not planned. The only vendor extension is `ZRDX` (0A00h on `stub-pmx.exe`); everywhere else 0A00h answers `CF=1`.
- **PE / Win32:** console programs only, PE32 i386, no delay imports, no threads, no GUI (`MessageBox` writes text). SSE and AVX are enabled on RAW, XMS, VCPI and `zrdxdpmi.exe` (a foreign DPMI host decides); programs must check CPUID (and OSXSAVE for AVX), 3DNow! needs no enabling, and the DOSBox-X dynamic core runs SSE2 integer code as MMX with wrong results. XMM, YMM and x87 state survive exceptions (`CONTEXT.ExtendedRegisters`). Only the functions listed in [`docs/WIN32.MD`](docs/WIN32.MD) exist; a missing DLL or import stops the load with a message (`"can't open PE DLL"`, `"unresolved PE import: MODULE.DLL!symbol"` or `"MODULE.DLL!#ordinal"`).
- **How it was verified:** the release matrix (55 native and 17 bound cases on each of RAW, XMS and VCPI,
  95 loader results, the Win32 suites) passed on the reference machine on 2026-12-16 with DOSBox-X 2024.03.01
  and QEMU 11.1.1 (`tests/dpmi/MATRIX.PY`). CPU-fault checks and the VCPI debug-watch checks need QEMU with a
  FreeDOS boot floppy, shipped as `assets/FD14.IMG`. DOSBox-X alone cannot run them, and its VCPI
  mode faults on Win32 programs, so VCPI is tested on QEMU only. Real hardware was not tested.
- **Test setup is local:** the runners take DOSBox-X, the DOS tool tree, Open Watcom and the disk image from
  environment variables (see above); only the disk image is shipped.
- **Specifications in `docs/`** (`DPMI09.HTM`, `DPMI10.TXT`, `DPMI10.md`, `VCPI.TXT`) are third-party documents kept for
  reference. Their copyright stays with the original owners; the CC0 license applies to the ZRDX sources only.

---

## ⚖️ License

[CC0 1.0](LICENSE). ZRDX was distributed by its author as **freeware**: it can be
freely copied and used for any purpose, commercial or not, and there are no
restrictions on software built by modifying or extending the ZRDX sources or
binaries. ZRDX is distributed **"AS IS"** — the author does not guarantee fitness
for any particular purpose and is not responsible for any consequences of using
or not using this product.

## 🙏 Credits

- **Sergey Belyakov** — author of ZRDX (1998-1999), homepage `http://www.zrdx.da.ru`
- **DosWorld** — open source edition (2026)

<div align="center">

**Made with 🔥 for the DOS people.** · Banners must die! · Long live protected mode!

</div>
