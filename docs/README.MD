# ZRDX Documentation

This directory contains the technical guides, engineering task
logs, and third-party DPMI/VCPI specifications for **ZRDX**.

For the project overview, quick start, binder/configurator usage,
and current release information, see
[`../README.MD`](../README.MD).

## Project Guides

- [`BUILD.MD`](BUILD.MD) -- Building ZRDX from source (host NASM,
  DOS Open Watcom `wmake`, Windows `src/build.bat`, UPX packing,
  `win32/BUILD.PY` (MinGW-w64) + `win32/GENFWD.PY`), test and
  qualification runners (`tests/CHECK.PY`, `MATRIX.PY`,
  `QCHECK.PY`, `SWAPRUN.PY`, and suite scripts), and installation
  into `bin/`.
- [`WIN32.MD`](WIN32.MD) -- Clean-room Win32 console subsystem
  (`KERNEL32`, `KERNELBA`, `USER32`, `NTDLL`, `ADVAPI32`,
  `SHELL32`, `MSVCRT`, `UCRTBASE`), exported functions,
  TEB/PEB/SEH/TLS architecture, PIT-backed timers, and
  host-tooling notes.
- [`DL.MD`](DL.MD) -- `.DL` (*DOS Link Library*)
  dual-platform Win32/DOS PE32 libraries, single-hop split `MZ` +
  `PE32` executable binding, `.DL` -> `.DLL` lookup priority,
  Watcom and MinGW GCC + UPX build recipes, and direct
  DPMI/port/IRQ rules.
- [`SDK.MD`](SDK.MD) -- Ring-3 `INT 2Fh AX=168Ah` `"ZRDX"` vendor
  service and the `sdk/ZRDXAPI.H` / `sdk/ZRDXAPI.INC` wrappers
  for runtime DLL loading, program info, and clean exit from NASM
  or Open Watcom C.
- [`D09ABI.MD`](D09ABI.MD) -- Native DPMI 0.9 host
  (`zrdxdpmi.exe`) ABI: shared LDT/IDT tables, private 128-byte
  LIFO call and bridge frames, locked stacks, callback handling,
  and qualification budgets.

## Release History & Engineering Logs

- [`../history.txt`](../history.txt) -- User-facing release notes
  and version changelog.
- [`HISTORY.TXT`](HISTORY.TXT) -- Chronological engineering log
  of completed tasks.
- [`BACKLOG.TXT`](BACKLOG.TXT) -- Active engineering task backlog
  and follow-up items.

## Reference Specifications

Third-party specifications kept for reference (original
copyrights remain with their respective owners):

- [`DPMI09.HTM`](DPMI09.HTM) -- DOS Protected Mode Interface
  (DPMI) Specification, Version 0.9.
- [`DPMI10.md`](DPMI10.md) / [`DPMI10.TXT`](DPMI10.TXT) -- DOS
  Protected Mode Interface (DPMI) Specification, Version 1.0
  (Markdown and extracted plain text).
- [`VCPI.TXT`](VCPI.TXT) -- Virtual Control Program Interface
  (VCPI) Specification, Version 1.0.

## Project Rules Scope

The rules in the parent `/Users/admin/dosbox-x/CLAUDE.md` (line
width, static arrays and the like) do not apply to zrdx; only
its voice notification via `~/bin/say.cmd` is used (decision
2026-12-13). zrdx follows its own `CLAUDE.md`.

Line width: zrdx sources and docs are kept within 65 columns
(user decisions 2026-12-14: Python sources, docs/*.MD). The
root `README.MD` is an external-facing document and is exempt
from this formatting. `tests/build/DOCCHECK.PY` checks all text
files; it also skips `CLAUDE.md`, `LICENSE`, both history
files, the DPMI and VCPI specifications and `*.TSV` tables.
