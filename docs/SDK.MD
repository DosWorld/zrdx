# ZRDX PE SDK

Programs that run on stub-pmx.exe (a PE with imports or DLLs,
chosen by zbind) may load DLLs at run time. A program
without imports must be bound with `zbind -pmx`. The API is the
vendor entry "ZRDX" (INT 2Fh AX=168Ah); sdk/ZRDXAPI.INC wraps it.

There is one dual Win32 + DOS zbind.exe and zconf.exe in bin/ (a
386 is required; on DOS KERNEL32.DL and MSVCRT.DL next to
them).

## Use from NASM

```
        jmp start
%include "ZRDXAPI.INC"      ; nasm -I sdk/
start:  call ZrdxInit       ; once, before any other call
```

The include file holds cdecl functions at fixed offsets from the
start of the code section: LoadLibrary 20h, GetModuleHandle 40h,
GetProcAddress 60h, FreeLibrary 80h, GetLastError A0h, ZrdxInit
C0h. Export the first five from the EXE (export RVA = section RVA
plus the offset) and DLLs import them from the running EXE by its
file name. tests/pe/RT.ASM, PLUGX.ASM and GEN.PY show a complete
example including the export and import tables.

## Use from Open Watcom C

```c
#include "zrdxapi.h"        /* wcc386 -s -ecc -bt=nt -i=sdk */
if (ZrdxInit()) fail();     /* 0 = the service answers */
lib = LoadLibrary("PLUGC.DLL");
fn = (int (*)(void))GetProcAddress(lib, "_PlugVal");
```

ZRDXAPI.H holds the same wrappers as macros over `#pragma aux`
far calls. Build without a C runtime: `-s` (no stack check call)
and `-ecc` (cdecl) for the compiler, `option nodefaultlibs` and
`option start=_mainCRTStartup` for wlink. A C name has an
underscore prefix in the export table (`_PlugVal`). wlink cuts a
module name at the first dot, so a DLL that imports from the EXE
is linked against a 9 character placeholder that the converter
patches to the EXE name (tests/pe/c/BUILD.BAT, GEN.PY). Example:
tests/pe/c/HOSTC.C and PLUGC.C.

## Functions

Vendor calls enter through the far pointer returned by
`INT 2Fh AX=168Ah` (`"ZRDX"`) with the function number in `EAX`
(or via the wrappers in `sdk/ZRDXAPI.H` and `sdk/ZRDXAPI.INC`).
On error, the raw vendor entry sets `CF = 1` and returns an error
code in `EAX`.

- **`0`**:
  - *Name*: `GetVersion`
  - *Inputs*: -
  - *Result (`CF = 0`)*: `EAX` = service version (`1`)
- **`1`**:
  - *Name*: `LoadLibrary`
  - *Inputs*: `DS:EDX` path (tries `.DL` before `.DLL`)
  - *Result (`CF = 0`)*: `EAX` = module handle (`0` in C/ASM
    wrapper on error)
- **`2`**:
  - *Name*: `GetModuleHandle`
  - *Inputs*: `DS:EDX` base name
  - *Result (`CF = 0`)*: `EAX` = module handle (`0` in C/ASM
    wrapper on error)
- **`3`**:
  - *Name*: `GetProcAddress`
  - *Inputs*: `EBX` handle, `EDX < 10000h` ordinal or `DS:EDX`
    symbol name (follows forwarders up to 8 hops)
  - *Result (`CF = 0`)*: `EAX` = flat symbol address (`0` in
    C/ASM wrapper on error)
- **`4`**:
  - *Name*: `FreeLibrary`
  - *Inputs*: `EBX` handle
  - *Result (`CF = 0`)*: `EAX = 0` on success, or `CF = 1` and
    error in `EAX` (unloads unreachable modules)
- **`5`**:
  - *Name*: `GetLastError`
  - *Inputs*: -
  - *Result (`CF = 0`)*: `EAX` = error code of last failed call
    (`0` initially)
- **`6`**:
  - *Name*: `ProgramInfo`
  - *Inputs*: `DS:EDX` 128-byte buffer (receives main `.EXE`
    path)
  - *Result (`CF = 0`)*: `EAX` = main `.EXE` image base, `EBX` =
    main `.EXE` module handle (`zrdx_pinfo` in `sdk/ZRDXAPI.H`)
- **`7`**:
  - *Name*: `Exit`
  - *Inputs*: `EDX` = exit status code
  - *Result (`CF = 0`)*: Detaches all loaded DLLs
    (`DLL_PROCESS_DETACH`, `lpvReserved = 1`), frees TLS blocks,
    and terminates via `INT 21h AH=4Ch` (`ZrdxDetach` in
    `sdk/ZRDXAPI.H` passes `EDX = 0`)
- **`8`**:
  - *Name*: `SetEntryFS`
  - *Inputs*: `EDX` = selector
  - *Result (`CF = 0`)*: Sets the `FS` selector passed to the
    main PE entry point and `DllMain` calls (used by
    `KERNEL32.DLL` for the Win32 TEB; `ZrdxSetFS` in
    `sdk/ZRDXAPI.H`)
- **`9`**:
  - *Name*: `TlsTable`
  - *Inputs*: -
  - *Result (`CF = 0`)*: Allocates (on first call) and returns in
    `EAX` the flat address of the 1024-entry `FS:[2Ch]` static
    TLS pointer array (`ZrdxTlsTable` in `sdk/ZRDXAPI.H`)

Names compare without case for modules and with case for symbols.
Errors: `1` bad function, `2` file not found, `3` bad image, `4`
no memory, `5` module not found / bad handle, `6` symbol not
found, `8` main module, `9` name conflict, `10` forwarder loop
(chain > 8 steps) or bad TLS directory, `11` loader busy
(recursive call inside `DllMain` or another load/unload), `12`
unresolved import, `13` `DllMain` refused, `14` the DPMI host
lacks a function (it answered `8001h` to an allocation).

ZrdxInit returns 0 if the service answers INT 2Fh 168Ah
"ZRDX"; any other value (the INT 2Fh code, 8Ah if no handler)
means the program does not run on stub-pmx.exe or zrdxdpmi.exe:
check it and print a message before calling the other wrappers.
Host requirements: DPMI 0.9 with 0501h and 0502h (memory) for
the DLL service, and DOS calls through protected mode.

## Limits

LoadLibrary needs about 2 KB of stack. It fails with 11 while
another load or unload runs, also when called from DllMain.
FreeLibrary unloads every module that is no longer reachable
from the main module or an explicit handle; a DLL must not free
itself from its own code. Return from the entry point (not
INT 21h/4Ch) detaches the remaining DLLs.

Both `stub-pmx.exe` and `zrdxdpmi.exe` resolve dynamic libraries
(static imports, export forwarders, and `LoadLibrary`) by trying
the `.DL` extension first (explicit `LoadLibrary` path with
`.DL`, next to the `.exe`, then the current directory) and
falling back to `.DLL` / the original name when no `.DL` file is
found; see [`docs/DL.MD`](DL.MD). A `.DL` file is an ordinary
PE32 DLL (with a `.reloc` section so ZRDX can relocate it) that
Windows ignores, enabling a single bound `.exe` to load a DOS
`.DL` plugin or backend under ZRDX and a Win32 `.DLL` plugin or
backend on Windows from the same directory.

## Vendor Entry Calling Convention

`INT 2Fh AX=168Ah` (`DS:ESI` = `"ZRDX"`) returns the 48-bit far
entry pointer in `ES:EDI` (`AL = 0` on success). Because `ES`
holds the vendor code selector on return, callers that require
`ES = DS` afterwards must save and restore `ES`
(`sdk/ZRDXAPI.INC` and `sdk/ZRDXAPI.H` handle this
automatically).

## Related Documentation

- [`docs/WIN32.MD`](WIN32.MD) -- Clean-room Win32 console DLL
  layer built over the vendor API.
- [`docs/DL.MD`](DL.MD) -- Dual-platform `.DL` libraries and
  `.DL` -> `.DLL` loader resolution.
- [`docs/BUILD.MD`](BUILD.MD) -- Build recipes and test suites.
