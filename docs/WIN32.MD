# Win32 Console Layer for ZRDX

## 1. Overview and Architecture

ZRDX executes standard 32-bit Win32 console PE32 executables
(`IMAGE_SUBSYSTEM_WINDOWS_CUI`) on DOS/DPMI under both
`stub-pmx.exe` (bound executables, single-hop split `MZ` stub +
`PE32` image) and `zrdxdpmi.exe` (unbound executables).

The Win32 runtime consists of clean-room PE32 DLLs in `win32/*.C`
and `win32/*.ASM`, built on the host by `win32/BUILD.PY` with
32-bit MinGW-w64 GCC
(`-std=gnu89 -O2 -march=i386 -mtune=i586 -ffreestanding`, no
SSE; the DLLs run on a 386) and NASM
(`nasm -f win32`), linked with `-shared -nostdlib` without any C
runtime. Shared 32-bit dword-aligned memory and string primitives
(`memcpy`, `memmove`, `memset`, `memcmp`, `memchr`, `str*`,
`wcs*`, `Rtl*Memory`, `lstr*`) reside in `win32/MEMSTR.ASM`.
Exported API functions use `__stdcall` (`WINAPI` in
`win32/W32.H`) and are exported under undecorated Win32 names by
the `win32/*.DEF` files (`--enable-stdcall-fixup` maps
`ExitProcess` to `_ExitProcess@4`; data exports such as `_iob`
are `DATA` entries). DOS, DPMI and x87 operations are GCC inline
assembly. The linker emits a `.reloc` section for base relocation
(`-Wl,--dynamicbase`).

Beneath the Win32 ABI, the DLLs call the ring-3 `ZRDX` vendor
service ([`docs/SDK.MD`](SDK.MD)) via `INT 2Fh AX=168Ah`, DPMI
services (`INT 31h`), and protected-mode DOS services
(`INT 21h`). For static imports, export forwarders, and
`LoadLibrary` calls, the ZRDX PE loader searches `.DL` before
`.DLL` ([`docs/DL.MD`](DL.MD)), allowing ZRDX runtime libraries
(`KERNEL32.DL`, `KERNELBA.DL`, `MSVCRT.DL`, `UCRTBASE.DL`,
`USER32.DL`, `NTDLL.DL`, `ADVAPI32.DL`, `SHELL32.DL`) to sit
alongside a dual-platform `.EXE` without shadowing Windows
`System32` DLLs.

## 2. Clean-Room Implementation Policy

All headers, structures, constants, and implementations in
`win32/` are authored from scratch against publicly documented
Win32 ABI contracts (calling conventions, structure layouts,
error codes, and black-box behavior tested on Windows) without
copying code, headers, or tables from Microsoft SDKs, MinGW-w64,
Wine, or ReactOS sources, and without linking third-party CRT
libraries.

## 3. Shipped Win32 System DLLs

The files in `bin/` are named `*.DL` (see
[`docs/DL.MD`](DL.MD)); the names below are the DLL names that
programs import.

- **`KERNEL32.DLL`**:
  - *Exports*: 173
  - *Export List*: `win32/KERNEL32.DEF`
  - *Scope*: Process, modules, command line, environment,
    memory/heaps, file/directory/LFN/volume I/O, console,
    codepages/UTF-8/UTF-16, TEB/TLS, SEH/`RtlUnwind`, and PIT
    high-resolution timing.
- **`KERNELBA.DLL`**:
  - *Exports*: 173
  - *Export List*: Generated (`win32/GENFWD.PY`)
  - *Scope*: Code-less PE forwarder DLL (internal DLL name
    `KERNELBASE.DLL`); every export forwards to
    `KERNEL32.<Name>`. Uses 8.3 filename `KERNELBA.DL` so
    non-LFN DOS opens succeed.
- **`MSVCRT.DLL`**:
  - *Exports*: 372
  - *Export List*: `win32/CRTCOM.DEF`
  - *Scope*: C89/C99/Win32 CRT: memory, buffered stdio, formatted
    I/O (`printf`/`scanf` and wide `wprintf`/`wscanf`),
    string/wchar/ctype, 387 FPU math (`CRTM.ASM` + `CRTMATH.C`),
    `setjmp`/`longjmp` (`CRTJMP.ASM`), software signals, narrow
    and wide filesystem helpers (`CRTWFS.C`), environment, time,
    and `%COMSPEC% /C` `system`/`_wsystem`, console keys
    `_getch`/`_getche`/`_kbhit` (`CRTIO.C`, INT 21h AH=07h/0Bh:
    no echo for `_getch`, no Ctrl-C check; an extended key
    arrives as 0 then its scan code on the next call, as in DOS;
    with stdin redirected from a file DOS keeps reporting a key
    after the end of the file, so `_kbhit` stays 1 there).
- **`UCRTBASE.DLL`**:
  - *Exports*: 397
  - *Export List*: `win32/CRTCOM.DEF` + `win32/UCRTBASE.DEF`
  - *Scope*: All 372 `CRTCOM.DEF` exports plus 25 Universal CRT
    exports (`__stdio_common_*`, `__acrt_iob_func`,
    `_configure_narrow_argv`, `_initialize_narrow_environment`,
    `_get_initial_narrow_environment`, `_crt_atexit`,
    `*_onexit_table`, `_seh_filter_exe`, `_set_app_type`,
    `_set_fmode`/`_get_fmode`, `_set_new_mode`,
    `_get_narrow_winmain_command_line`, `__p__acmdln`,
    `_controlfp_s`, `_invalid_parameter_*`, `terminate`). Imports
    from `api-ms-win-crt-*.dll` are redirected to `UCRTBASE.DLL`
    by the ZRDX PE loader (`src/pereg.asm`).
- **`USER32.DLL`**:
  - *Exports*: 37
  - *Export List*: `win32/USER32.DEF`
  - *Scope*:
    `CharUpper*`/`CharLower*`/`IsChar*`/`CharNextA`/`CharPrevA`
    (backed by `KERNEL32`), `wsprintfA/W` and `wvsprintfA/W`
    (1024-char limit), console `MessageBoxA/W` and
    `MessageBoxExA/W`, `GetKeyState`/`GetAsyncKeyState`,
    `GetSystemMetrics`, and `CharToOem*`/`OemToChar*`.
- **`NTDLL.DLL`**:
  - *Exports*: 11
  - *Export List*: `win32/NTDLL.DEF`
  - *Scope*: `RtlUnwind`, `RtlGetLastWin32Error`,
    `RtlSetLastWin32Error`, `RtlFillMemory`, `RtlZeroMemory`,
    `RtlMoveMemory`, `RtlAllocateHeap`, `RtlFreeHeap`,
    `RtlReAllocateHeap`, `RtlGetVersion`, `NtTerminateProcess`.
- **`ADVAPI32.DLL`**:
  - *Exports*: 10
  - *Export List*: `win32/ADVAPI32.DEF`
  - *Scope*: `GetUserNameA`, `GetUserNameW`, `RegOpenKeyExA`,
    `RegOpenKeyExW`, `RegQueryValueExA`, `RegQueryValueExW`,
    `RegCloseKey`, `OpenProcessToken`, `GetTokenInformation`,
    `SystemFunction036` (`RtlGenRandom`).
- **`SHELL32.DLL`**:
  - *Exports*: 6
  - *Export List*: `win32/SHELL32.DEF`
  - *Scope*: `CommandLineToArgvW`, `SHGetFolderPathA`,
    `SHGetFolderPathW`, `SHGetSpecialFolderPathA`,
    `ShellExecuteA`, `ShellExecuteW`.

Implementation notes for the auxiliary DLLs:
- `NTDLL.DLL` (`win32/NTDLL.C`): `RtlGetVersion` reports
  `10.0.10240` for both `OSVERSIONINFOW` (276 bytes) and
  `OSVERSIONINFOEXW` (284 bytes); `NtTerminateProcess` terminates
  only the current process (`NULL` or `-1`).
- `ADVAPI32.DLL` (`win32/ADVAPI32.C`): `GetUserNameA/W` returns
  `%USERNAME%` or `"user"`; registry calls return
  `ERROR_FILE_NOT_FOUND` (`2`) cleanly (`RegCloseKey` returns
  `ERROR_SUCCESS`); token calls fail with `ERROR_ACCESS_DENIED`
  (`5`); `SystemFunction036` uses a xorshift PRNG seeded from
  `GetTickCount()`.
- `SHELL32.DLL` (`win32/SHELL32.C`): `CommandLineToArgvW`
  implements standard quote/backslash rules (falling back to
  `GetModuleFileNameW` on an empty command line) in one
  `LocalAlloc` block; folder calls map recognized CSIDLs to
  `GetCurrentDirectoryA` and return `E_INVALIDARG` otherwise;
  `ShellExecuteA/W` returns `SE_ERR_FNF` (`2`).

## 4. Module Loading, Forwarders, Module Name, Command Line

- **Module handles**: `GetModuleHandleA(NULL)` returns the main
  `.EXE` image base (`zrdx_pinfo`, vendor function 6). Named
  modules resolve to their ZRDX module handles (mapped to the
  main image base when querying the main `.EXE`). `LoadLibraryA`,
  `GetModuleHandleA`, `GetProcAddress` (by symbol name or 16-bit
  ordinal `< 10000h`, resolving export forwarder chains up to 8
  hops in `src/peexp.asm`), and `FreeLibrary` delegate to the
  `ZRDX` vendor API. Module names without an extension default to
  `.DLL` (with `.DL` searched first).
- **`GetModuleHandleA("DPMI?")`**: returns `(HANDLE)1` (exact,
  case-sensitive name, checked before the loader). The name is
  reserved: `?` cannot occur in a file name, so Windows returns
  `NULL` and a program can detect DOS / DPMI. The value is a
  flag, not a module: `GetProcAddress` and `FreeLibrary` fail
  with it like with any other bad handle.

  ```c
  if (GetModuleHandleA("DPMI?") != NULL) {
      /* DOS / DPMI (ZRDX) */
  } else {
      /* Windows */
  }
  ```
- **`GetModuleFileNameA/W`** (`win32/KERNEL32.C`): queries the
  main `.EXE` path via vendor function 6 and expands it to
  canonical long filename form via `INT 21h AX=7160h CL=2` when
  an LFN provider is active, falling back to `7160h`/`6000h`
  `CL=0` and then the raw DOS environment path.
- **`GetCommandLineA/W`** (`win32/KERNEL32.C`): `buildcmd()`
  combines the executable path with the PSP command tail
  (`PSP:80h`/`81h`), **enclosing the executable path in double
  quotes (`"..."`) whenever it contains spaces or tabs**,
  matching Win32 `CommandLineToArgvW` and MinGW CRT `argv[0]`
  parsing.

## 5. Memory, `VirtualAlloc`, and Process Heaps

- **`VirtualAlloc` / `VirtualFree` / `VirtualQuery` /
  `VirtualProtect`** (`win32/K32MEM.C`): backed by zero-filled
  DPMI `0501h`/`0502h` allocations tracked in 8 KB record chunks
  (`680` records per chunk) and released on `DLL_PROCESS_DETACH`.
  Addresses outside tracked blocks are reported by `VirtualQuery`
  as committed `PAGE_READWRITE` (`4`) memory. `VirtualProtect`
  reports old protection `4` and fails with
  `ERROR_INVALID_PARAMETER` (`87`) if `lpflOldProtect` is `NULL`.
- **Heaps and `Global*` / `Local*`** (`win32/K32HEAP.C`):
  `HeapCreate`, `HeapDestroy`, `HeapAlloc`, `HeapFree`,
  `HeapReAlloc`, `HeapSize`, `GetProcessHeap`, `HeapValidate`,
  `HeapCompact`, `HeapLock`, `HeapUnlock`, and
  `HeapSetInformation` manage DPMI segments (minimum 64 KB)
  divided into 16-byte-header blocks with an `O(1)` doubly-linked
  free list, two-way physical neighbor coalescing, and in-place
  `HeapReAlloc`. `Global*` and `Local*` allocate fixed blocks
  from the process heap (`GMEM_MOVEABLE` returns a fixed block
  whose handle is its address). All heap segments are freed at
  detach.
- **System/process info** (`win32/K32PROC.C`):
  `GetCurrentProcess` returns `-1`, `GetCurrentProcessId` returns
  the PSP selector (`INT 21h AH=62h`), `GetCurrentThreadId`
  returns `1`, and `GlobalMemoryStatus` populates all fields from
  DPMI `0500h` largest free block.

## 6. TEB (`FS`), Static `.tls` Directory, and Dynamic `TlsAlloc`

- **TEB and PEB** (`win32/K32TEB.C`): allocates an 8 KB DPMI
  block (TEB at `+0`, PEB at `+1000h`) and creates a data
  descriptor via DPMI `0000h`/`0007h`/`0008h`/`0009h`. `W32Main`
  passes this selector to vendor function 8 (`ZrdxSetFS`) so `FS`
  selects the TEB on entry to `DllMain` and the main PE entry
  point.
  - TEB layout: SEH chain (`+00h`, initialized to `-1`), stack
    base (`+04h`, page-aligned stack top), stack limit (`+08h`,
    from `SizeOfStackReserve` or 1 MB default), Self (`+18h`),
    PID (`+20h`), TID (`+24h` = 1), static TLS array (`+2Ch`),
    PEB pointer (`+30h`), `LastErrorValue` (`+34h`), inline TLS
    slots `0..63` (`+E10h`), and expansion pointer (`+F94h`).
  - PEB layout: `ImageBaseAddress` (`+08h`), `ProcessHeap`
    (`+18h`), OS version `10.0.10240` (`+A4h`..`+ACh`).
- **Static `.tls` directory**: for every module (`EXE` or `DLL`)
  with a TLS directory, the ZRDX loader allocates a
  zeroed/raw-initialized DPMI block, records it in the 1024-entry
  table returned by vendor function 9 (`ZrdxTlsTable`, stored in
  `FS:[2Ch]`), writes `AddressOfIndex`, and invokes TLS callbacks
  before the main entry point and at exit.
- **Dynamic TLS** (`win32/K32TLS.C`): `TlsAlloc`, `TlsFree`,
  `TlsGetValue`, and `TlsSetValue` provide `1088` slots (`0..63`
  in TEB, `64..1087` in a DPMI expansion block).

## 7. Structured Exception Handling (SEH) and CPU Faults

- **DPMI fault hooks** (`win32/K32EXC.C`, `win32/K32EXA.ASM`):
  `w32_excinit()` records existing handlers via DPMI `0202h` and
  installs stubs via `0203h` (restored on detach) for vectors
  `00h` (`#DE` -> `0xC0000094`), `04h` (`#OF` -> `0xC0000095`),
  `05h` (`#BR` -> `0xC000008C`), `06h` (`#UD` -> `0xC000001D`),
  `0Ch` (`#SS` -> `0xC00000FD`), `0Dh` (`#GP` -> `0xC0000005`),
  `0Eh` (`#PF` -> `0xC0000005`), `10h` (`#MF`) and `11h`
  (`#AC` -> `0x80000002`). Under ZRDX, `CR0.NE` stays 0 and
  vectors 10h-1Fh are interrupts, so x87 errors use exception
  `07h` (below); under hosts that allow `CR0.NE` (such as
  HDPMI32), `#MF` arrives directly on vector `10h`.
- **x87 errors** (`K32EXA.ASM`, `K32EXC.C`): when `EXC_MF`
  (vector `10h`) is hooked, `x87_hook` first probes `CR0.NE`
  under a temporary #GP handler (FPU present, `CR0.EM`/`TS`
  clear). If `CR0.NE` is already set or sticks when set (e.g.
  under HDPMI32, which clears `CR0.TS` on mode switches), x87
  errors arrive directly as `#MF` (exception `10h`), and
  `x87_unhook` clears `CR0.NE` on exit if KERNEL32 set it.
  Otherwise `CR0.NE` is 0 and an unmasked x87 error arrives as
  IRQ 13 (slave PIC base from `0400h` plus 5, hooked with
  `0205h`, restored at exit). That handler runs on the host
  stack and does not know the client address: it writes 0 to
  port `F0h`, sends EOI to `A0h` and `20h`, sets `CR0.MP` and
  `TS` (the earlier values are kept) and returns; the x87
  status is not cleared. The next x87 instruction gives exception
  7 at the right address. Slot 7 of the stubs looks at the flag
  set by the IRQ handler: not set, the old exception 7 handler
  gets it unchanged; set, `excom` first clears MP/TS (every stub
  does, so `FXSAVE`, `FNSAVE`, `XSAVE` and SSE in it cannot fault
  with TS, and an unrelated exception between the IRQ and the x87
  instruction does not lose the error: the status stays in
  `FloatSave`, `w32_resume` loads it and the error comes again)
  and builds the `CONTEXT` (`FNSAVE` only, the FPU stays
  initialized). `w32_dispatch` takes the code from unmasked
  status bits (`~CW & SW & 3Fh`), priority invalid (`0xC0000090`,
  with SF `0xC0000092` stack check), denormal `0xC000008D`, zero
  divide `0xC000008E`, overflow `0xC0000091`, underflow
  `0xC0000093`, inexact `0xC000008F`; the address is the `FIP` of
  the instruction that failed, `Eip` is the reporting one.
  Nothing unmasked: execution continues. A filter that returns -1
  without clearing `FloatSave.StatusWord` gets the error again,
  as on Windows; with a cleared word the program goes on (not
  seen on QEMU TCG: after port `F0h` it ignores a restored error
  and all later ones until reset; real hardware untested). The
  default control word of the CRT masks all errors: ordinary
  programs see no change. MinGW startup maps these codes to
  `SIGFPE` through `signal`. Not hooked: no FPU, or the DPMI host
  refuses `MOV CR0` (probed at start under a temporary #GP
  handler; ZRDX and HDPMI32 allow it; older ZRDX only with EAX,
  which the code uses). At exit an armed MP/TS is cleared and the
  error flags are cleared with `FNSAVE`/`FRSTOR` (registers kept;
  this also releases the busy latch of QEMU), so the next program
  does not see the error. Limits: while armed, any SSE or x87
  instruction of the program (and of its interrupt handlers) gets
  the error; under a foreign DPMI host a killed program may leave
  TS set (ZRDX clears CR0.TS on client exit); a child started by
  `system()` while armed shares the FPU. SSE errors
  (`CR4.OSXMMEXCPT` 0) still end as `0xC000001D`.
- **`IsProcessorFeaturePresent`** (`K32PROC.C`): CPUID based
  (`w32_cpuid`, FALSE without CPUID and for unknown numbers):
  `PF_COMPARE_EXCHANGE_DOUBLE` 2, MMX 3, SSE 6, 3DNow! 7, RDTSC
  8, SSE2 10, SSE3 13, XSAVE 17, SSSE3 36, SSE4.1 37, SSE4.2 38,
  AVX 39, AVX2 40 (`PF_COMPARE_EXCHANGE128` 14 returns FALSE in
  32-bit mode). SSE bits also need `w32_exmode` bit 0 (the host
  enabled `OSFXSR`), AVX, AVX2 and XSAVE bit 1 (AVX state
  enabled). `GetSystemInfo` reports the CPU level, type
  (`386`/`486`/`586`) and revision from CPUID (or `EFLAGS.AC`
  without CPUID).
- **`stub-pmx.exe` vs `zrdxdpmi.exe` exception stack frame**:
  whereas `zrdxdpmi.exe` delivers CPU exceptions on a separate
  locked stack, `stub-pmx.exe` pushes the 32-byte DPMI exception
  frame onto the faulting client stack (`ss == [ebp + 64]`).
  `excom` (`win32/K32EXA.ASM`) checks `ss == [ebp + 64]` with
  `esp < [ebp + 60]` and places the synthetic Win32 `CONTEXT`
  (`0x2CC` bytes, including `FNSAVE` x87 state) and
  `EXCEPTION_RECORD` below active `esp`, then points the
  exception return frame at `w32_dispatch` on the faulting stack.
- **SSE and AVX state**: the kernel (`PMInit`, RAW, XMS, VCPI and
  `zrdxdpmi.exe`) sets `CR4.OSFXSR` when CPUID reports SSE,
  and for AVX `CR4.OSXSAVE` and `XCR0 |= 7`; a refused write
  (#GP) continues the start without it. `CR4.OSXMMEXCPT` stays
  0. Under a foreign DPMI host that host decides. 3DNow! needs
  no enabling. `w32_excinit` calls `w32_cpumode`: CPUID needs
  `EFLAGS.ID`, FXSAVE is used when CPUID shows FXSR and SSE
  and a trial STMXCSR (under a temporary #UD handler; it faults
  when the host left `CR4.OSFXSR` clear) works,
  XSAVE of the YMM halves when OSXSAVE, AVX and
  `XGETBV & 6 == 6`. A 386/486 uses neither. `excom` puts on
  the faulting stack (downwards): 16 bytes scratch of
  `w32_resume`, the 64-byte aligned XSAVE area (832 bytes,
  mask 4), the `CONTEXT` at 4 mod 16 and a dword with the XSAVE
  area address (0 without). FXSAVE fills
  `ExtendedRegisters` (+`0xCC`, XMM0 at +160, MXCSR at +24)
  and sets `ContextFlags |= 0x20` (`0x1002F`), FNSAVE
  `FloatSave` as before. `w32_resume` restores XRSTOR first,
  then FXRSTOR (reserved MXCSR bits cleared with MXCSR_MASK,
  `0xFFBF` if 0; the upper YMM halves stay), then FRSTOR (x87
  from `FloatSave` wins). A handler may change XMM values in
  the `CONTEXT`. The DOSBox-X dynamic core runs SSE2 integer
  instructions as MMX (wrong results): do not trust it for
  SSE2 code.
- **Dispatch, `RtlUnwind`, and termination**: `w32_dispatch` and
  `RaiseException` walk the `FS:[0]` SEH chain. A handler
  returning `0` (`ExceptionContinueExecution`) resumes via
  `w32_resume` (`XRSTOR`, `FXRSTOR`, `FRSTOR` + register
  restore, see "SSE and AVX state" above). If no frame handles
  the exception, `UnhandledExceptionFilter` invokes any
  registered user filter (`SetUnhandledExceptionFilter`); any
  result other than `-1` prints
  `Unhandled exception XXXXXXXX at XXXXXXXX` and exits via
  `ExitProcess(code)` (running `DLL_PROCESS_DETACH` on all loaded
  modules). `RtlUnwind` invokes handlers below `TargetFrame` (all
  frames for `NULL`) with `EH_UNWINDING` (`0x2`, plus
  `EH_EXIT_UNWIND` `0x4` for `NULL`) and unlinks them from
  `FS:[0]`. `MSVCRT`/`UCRTBASE` software `signal`/`raise`
  (`win32/CRTSIG.C`) handles `SIGINT`, `SIGILL`, `SIGFPE`,
  `SIGSEGV`, `SIGTERM`, `SIGBREAK`, and `SIGABRT`.
- **Limits**: `CR2` fault addresses are not exposed in DPMI
  exception frames (`ExceptionInformation` parameters remain
  `0`), stubs assume flat `DS`/`ES`, `INT 1`/`INT 3` remain with
  the debugger, and stack overflows (`#SS`) cannot be recovered
  on an exhausted stack.

## 8. Files, Long Filenames (LFN), Directories, and Volumes

- **Handles and 32-bit file I/O** (`win32/K32FILE.C`): DOS file
  handles map to `4 * (dos_handle + 1)` (standard handles `0/1/2`
  are `4`, `8`, `12`); kernel event handles start at `0x10000`.
  `ReadFile` and `WriteFile` pass 32-bit transfer sizes directly
  to ZRDX's protected-mode `INT 21h AH=3Fh`/`40h` translator
  (`ReadWriteFile` in `src/extende2.asm`). `CreateFileA` maps
  `CONIN$` and `CONOUT$` to `CON`.
- **LFN-first with automatic 8.3 fallback** (`win32/K32FILE.C`,
  `win32/K32FS.C`, `win32/K32FIND.C`): every path, directory,
  attribute, and search call tries `INT 21h 71xxh` (`716Ch`,
  `7139h`, `713Ah`, `713Bh`, `7141h`, `7143h`, `7147h`,
  `714Eh`/`714Fh`, `7156h`, `7160h`) and falls back automatically
  to classic 8.3 DOS functions (`6C00h`, `39h`, `3Ah`, `3Bh`,
  `41h`, `43h`, `47h`, `4Eh`/`4Fh`, `56h`, `6000h`) when the LFN
  API returns `AX=7100h` (`w32_dos2`). Wide Win32 calls
  (`CreateFileW`, `GetFileAttributesW`, `SetFileAttributesW`,
  `FindFirstFileW`, `FindNextFileW`) and CRT wide filesystem
  functions (`_wchdir`, `_wgetcwd`, `_wgetdcwd`, `_wfullpath`,
  `_wmkdir`, `_wrmdir`, `_wremove`/`_wunlink`, `_wrename`,
  `_wstat`/`_stat`, `_wutime`/`_utime` in `win32/CRTWFS.C`)
  convert UTF-16 paths via `WideCharToMultiByte` /
  `MultiByteToWideChar`.
- **`GetFullPathNameA` normalization** (`win32/K32FS.C`): runs of
  `\` in the `7160h` result are collapsed to one (a leading UNC
  `\\` is kept), because DOSBox-X returns `T:\\` for `T:\`;
  `_stat`/`_wstat` rely on this to recognize a drive root.
- **Handle info, timestamps, sizes, and volumes**:
  - `GetFileInformationByHandle` uses `INT 21h AX=71A6h` with
    `5700h` + `GetFileSize` fallback and rejects character
    devices.
  - `FileTimeToLocalFileTime` performs an identity copy
    (single-timezone DOS); `FileTimeToDosDateTime` enforces the
    1980-2107 range with 2-second FAT ceiling rounding matching
    Win32.
  - `GetDiskFreeSpaceExA` uses FAT32 `INT 21h AX=7303h` via DPMI
    `0100h`/`0300h` with `INT 21h AH=36h` fallback.
  - `MSVCRT`/`UCRTBASE` `_chsize` truncates via `SetEndOfFile`
    and zero-extends via `WriteFile`.
- **Moving files** (`win32/K32FS.C`): `MoveFileExA/W` is the
  core, `MoveFileA` calls it with flags `0`. Flags:
  `MOVEFILE_REPLACE_EXISTING` (`1`); `MOVEFILE_WRITE_THROUGH`
  (`8`) is ignored; any other bit gives
  `ERROR_INVALID_PARAMETER`. A missing source is reported first
  (`ERROR_FILE_NOT_FOUND`), a directory target gives
  `ERROR_ACCESS_DENIED`, an existing target without flag `1`
  gives `ERROR_ALREADY_EXISTS`. Replacing renames the target to a
  free backup name (`ZRnnnn.$$$`) in its directory, renames the
  source, then deletes the backup; on failure the backup is
  renamed back and the source is untouched.
- **Narrow path helper** (`w32_narrow` in `win32/K32STR.C`):
  every `*W` path wrapper (`CreateFileW`,
  `Get/SetFileAttributesW`, `FindFirstFileW`, `MoveFileExW`,
  `GetTempFileNameW`) converts its UTF-16 argument with it (NULL
  gives `ERROR_INVALID_PARAMETER`, buffer 270 bytes).
- **Temporary files** (`win32/K32FS.C`): `GetTempPathA/W` uses
  `TMP`, then `TEMP`, then the current directory, expands the
  value with `GetFullPathNameA` and ends it with `\`; returns the
  length without the terminator, or the size including it when
  the buffer is too small (`size == 0` queries the size); `W`
  counts in WCHARs.
  `GetTempFileNameA/W(dir, prefix, unique, name)` builds
  `dir\<3 prefix chars><4 hex digits>.TMP` (longer than
  `MAX_PATH` gives `ERROR_BUFFER_OVERFLOW`); `unique != 0` only
  builds the name and returns `unique & 0xFFFF`; `unique == 0`
  starts at `GetTickCount() & 0xFFFF` and creates the file
  (`CREATE_NEW`) with the first free number, giving up after
  65535 tries (`ERROR_FILE_EXISTS`).
- **`_O_TEMPORARY` and `_wopen`** (`win32/CRTIO.C`,
  `win32/CRTWFS.C`): `_open`/`_wopen` accept `_O_TEMPORARY`
  (`0x40`): the descriptor keeps a copy of the path and `_close`
  (so `fclose`, also of an `_fdopen` stream) deletes the file
  after closing it; `crt_io_free` frees the names of descriptors
  still open. `FdRec` is 16 bytes, `FD_PER` is 255, so `FdChunk`
  is 4084 bytes. `fopen`/`_wfopen`/`_fdopen` mode letters
  (`win32/CRTFILE.C`): `D` = `_O_TEMPORARY` (ignored by
  `_fdopen`, the descriptor keeps its flags); `T`, `S`, `R`, `N`,
  `c`, `n` are accepted and ignored.

## 9. Console, Text Codepages, and `USER32` Helpers

- **Console** (`win32/K32CON.C`): identifies console handles via
  `INT 21h AX=4400h` (character device bit `0x80`); redirected
  file handles fail `GetConsoleMode` with `ERROR_INVALID_HANDLE`
  (`6`). `GetConsoleScreenBufferInfo` reads dimensions and cursor
  position from the BIOS Data Area (`0040:004A`, `0050`, `0084`);
  `SetConsoleCursorPosition` invokes `INT 10h AH=02h`. Console
  modes, attributes, and codepages are stored per
  handle/direction; `WriteConsoleW` and `ReadConsoleW` convert
  through `GetConsoleOutputCP()` and `GetConsoleCP()`.
- **Codepages and text mapping** (`win32/K32CP.C`,
  `win32/K32TXT.C`): `K32CP.C` provides upper-half Unicode tables
  for 14 single-byte codepages (`437`, `850`, `852`, `858`,
  `866`, `1250`-`1258`) alongside Latin-1 (`28591`) and UTF-8
  (`65001`). `GetACP()` returns `1252`, and `GetOEMCP()` queries
  the active DOS codepage. `K32TXT.C` implements code-point case
  folding and `CT_CTYPE1` character classification for ASCII,
  Latin-1, Latin Extended-A, Greek, and Cyrillic
  (`GetStringTypeA/W`, `LCMapStringA/W`, `CompareStringA/W`,
  `lstr*`).
- **`USER32` helpers** (`win32/USER32.C`, `win32/U32FMT.C`,
  `win32/U32MISC.C`): `CharUpper*`/`CharLower*`/`IsChar*` import
  `KERNEL32` text mapping; `wsprintfA/W` and `wvsprintfA/W`
  format up to 1024 characters; `MessageBoxA/W` and
  `MessageBoxExA/W` write `[caption] text` to `STD_OUTPUT_HANDLE`
  and return the default button ID; `GetSystemMetrics` returns
  `640` (`SM_CXSCREEN`) and `400` (`SM_CYSCREEN`).
- **Key state** (`win32/U32MISC.C`): `GetKeyState` and
  `GetAsyncKeyState` read the keyboard flags of the BIOS Data
  Area (`0040:0017`, `0018`, `0096`). The high bit (`0x8000`,
  a negative result) means that the key is down; bit 0 of
  `GetKeyState` means that a lock key is on.
  - *Keys*: `VK_SHIFT`, `VK_CONTROL`, `VK_MENU`, their left and
    right forms (`VK_LSHIFT` ... `VK_RMENU`), `VK_CAPITAL`,
    `VK_NUMLOCK`, `VK_SCROLL`. All others (letters, digits,
    arrows, mouse buttons) give `0`.
  - *Time*: the state is that of the moment of the call, not of
    the moment when the key waiting in the buffer was pressed.
    On Windows `GetKeyState` follows the messages of the
    thread.
  - *Bit 0 of `GetAsyncKeyState`* ("pressed since the last
    call") is always `0`: the BIOS does not keep it.

## 10. Environment and Child Commands (`system`, `_wsystem`)

- **Environment block** (`win32/K32ENV.C`): copies the DOS PSP
  environment block (`PSP:2Ch`) at first access into an
  expandable `"A=B\0C=D\0\0"` table, rebuilding on
  `SetEnvironmentVariableA/W` and returning `VirtualAlloc` copies
  from `GetEnvironmentStringsA/W`. `MSVCRT`/`UCRTBASE`
  (`win32/CRTLIB.C`) provide `getenv`, `_wgetenv`, and `_putenv`.
- **Child commands** (`win32/CRTLIB.C`): `system(NULL)` and
  `_wsystem(NULL)` probe `%COMSPEC%` via `GetFileAttributesA`
  (falling back to `C:\COMMAND.COM`). `system(cmd)` and
  `_wsystem(wcmd)` flush CRT streams, serialize the current Win32
  environment into a low-memory DOS paragraph block
  (`DPMI 0100h`), execute `%COMSPEC% /C <cmd>` via `DPMI 0300h`
  `INT 21h AX=4B00h`, and return the child DOS exit code from
  `INT 21h AH=4Dh`.

## 11. Timers and High-Resolution Performance Counter

Implemented in `win32/K32TIME.C`:
- **`QueryPerformanceFrequency`** reports the 8254 PIT oscillator
  rate (`1,193,182` Hz).
- **`QueryPerformanceCounter`** reads the BDA tick counter
  (`0040:006Ch`, with midnight rollover tracking) alongside an
  atomic 8254 Read-Back command (`0xC2` on `port 43h`, reading
  status and 16-bit counter on `port 40h` with virtual interrupts
  disabled via DPMI `0900h`, preserving IF under IOPL-0 hosts),
  supporting both Mode 3 square wave (`OUT` bit 7 distinguishes
  first vs second
  half-cycle) and Mode 2 rate generator. Rollover skew between
  BDA and PIT reads is reconciled and clamped to a static
  monotonic 64-bit floor so readings never step backward across
  `IRQ0` boundaries.
- **`GetTickCount` and `Sleep`** derive 1-ms resolution from the
  `1,193,182` Hz monotonic counter (`qpc * 1000 / 1,193,182`,
  computed with `#DE`-safe 32-bit x86 `mul`/`div`), and `Sleep`
  yields timeslices via `INT 2Fh AX=1680h`.
- **Wall-clock time**: `GetSystemTime`, `GetLocalTime`, and
  `GetSystemTimeAsFileTime` read DOS date/time
  (`INT 21h AH=2Ah`/`2Ch`) with no time-zone offset.

## 12. Single-Threaded Synchronization Objects

- **Events** (`win32/K32OBJ.C`): `CreateEventA`, `SetEvent`,
  `ResetEvent`, and `WaitForSingleObject` allocate event records
  in `0x10000+` handle space. Waiting on an unsignaled event
  returns `WAIT_TIMEOUT` (`0x102`) after `Sleep(ms)`, or fails
  immediately with `WAIT_FAILED` (`0xFFFFFFFF`, error `1359`)
  when `dwMilliseconds == INFINITE` instead of deadlocking.
- **Critical sections and interlocked ops** (`win32/K32TLS.C`):
  single-thread implementations of `InitializeCriticalSection`,
  `InitializeCriticalSectionAndSpinCount`,
  `EnterCriticalSection`, `TryEnterCriticalSection`,
  `LeaveCriticalSection`, `DeleteCriticalSection`,
  `InterlockedIncrement`, `InterlockedDecrement`,
  `InterlockedExchange`, `InterlockedExchangeAdd`, and
  `InterlockedCompareExchange`. They use 386 instructions only:
  `XCHG` locks by itself; the others (`XADD` and `CMPXCHG` are
  486 instructions) change the value with interrupts disabled,
  which is enough for one thread (only an interrupt handler can
  interfere). The interrupt flag is read and set back
  with DPMI `INT 31h AX=0900h` (returns the previous state in
  `AL`; `AX=0900h+state` sets it): `POPF` of a DPMI client may
  not change IF, because the host keeps a virtual flag. The
  return values are the exact old or new value; the test is
  `tests/win32/TI386.C`, run by `TEST386.PY`.

## 13. Building and Testing

- **Building the DLLs**: run
  `python win32/BUILD.PY [-o OUTDIR] [--trace]` (or
  `win32\BUILD.BAT`) on the host; it compiles all `win32/*.C` and
  `win32/*.ASM` modules with `i686-w64-mingw32-gcc`
  (`MINGW_PREFIX` selects another prefix) and `nasm`, links the 7
  code DLLs against the export lists `win32/*.DEF`, and writes
  `KERNELBA.DL` with `win32/GENFWD.PY` from `KERNEL32.DEF`, all
  into OUTDIR (default `win32/`) as `*.DL`. `--trace` defines
  `W32TRACE` to print exported call traces. Only `KERNEL32.DLL`
  is imported (by every other DLL); the DLLs themselves use no
  SSE and no MinGW runtime. See
  [`docs/BUILD.MD`](BUILD.MD) for overall build details.
- **Test suites**:
  - `tests/CHECK.PY`: host builds and DOSBox-X Win32 regression
    suite (`tests/win32/*.C`).
  - `tests/win32/TESTWFS.PY`: integration tests for wide
    filesystem, time, volume, and shell exports (`TWFS.C`) plus
    32-bit assembly memory/string primitives, hot-path
    CRT/UCRT/heap/I/O regressions, and throughput
    micro-benchmarks (`TOPT.C`) in unbound and co-located
    `.DL`-bound modes.
  - `tests/win32/TESTSIM.PY`: `TSIMD.C` (CPUID against
    executed SSE/AVX with checked results, XMM/YMM/x87 state
    across DOS calls and exceptions) on QEMU CPUs (486 to
    EPYC; RAW, XMS, VCPI), DOSBox-X and HDPMI32, direct and
    bound; `--refuse` proves the start after a refused CR4
    write.
  - `tests/win32/TESTFPU.PY` (`TFPU.C`, `TCRP.ASM`): CRn with
    several registers, CR3 refusal, HLT, PAE/SMEP/SMAP set before
    the start (RAW, XMS, also after a previous program),
    `IsProcessorFeaturePresent` against CPUID, every x87 error
    code, continue, SIGFPE, an unrelated exception, XMM state,
    exit with a pending error, a nested program; QEMU 486 to
    max, HDPMI32 and DOSBox-X (no x87 errors there).
  - `tests/dl/TESTDL.PY`: binder/config tools (`zbind`/`zconf`)
    and `.DL` -> `.DLL` search priority tests.

## 14. Known Limits and Host-Tooling Notes

- **Single-process, single-threaded DOS model**: `CreateThread`,
  anonymous/named pipes, sockets, overlapped async I/O, and
  general `CreateProcess` beyond `%COMSPEC% /C`
  `system()`/`_wsystem()` are out of scope.
- **Compiler toolchains**: Open Watcom (`wcl386 -bt=nt`), Visual
  C++, and 32-bit MinGW-w64 GCC are supported.
  SSE/AVX are usable only where the host enabled them (see "SSE
  and AVX state"), a program must check CPUID first (and
  OSXSAVE plus `XGETBV & 6 == 6` for AVX); an unavailable
  instruction faults with `0xC000001D`
  (`STATUS_ILLEGAL_INSTRUCTION`). The tools are built with
  `-march=i386 -fno-math-errno -D__USE_MINGW_ANSI_STDIO=0
  -Wl,--dynamicbase` and `src/crt386.c` as the startup code (the
  stock MinGW startup has `LOCK CMPXCHG`, a 486 instruction, and
  programs built with it need a 486). `tests/chk/CPUCHK.PY`
  finds every instruction newer than a 386 in the tools and the
  DLLs; only the `K32EXA.ASM` code behind the CPUID test is
  allowed.
- **One dual `zbind.exe` / `zconf.exe`**: the tools in `bin/` are
  PE32 programs bound to `stub-pmx.exe`; they run on Windows and
  on DOS (386 or better, `KERNEL32.DL` and `MSVCRT.DL` next to
  them or in the current directory).
- **MSYS / Git Bash path conversion with `zconf`**: MSYS and Git
  Bash rewrite leading-slash switches such as `/B0` to Windows
  paths; invoke `zconf` from `cmd.exe` or PowerShell, set
  `MSYS_NO_PATHCONV=1`, or double the slash (`//B0`).
- **DOSBox-X `dynamic` / `dynamic_x86` CPU core (`FCOMI` /
  `FUCOMI`)**: DOSBox-X's dynamic x86 recompiler mis-evaluates P6
  `FCOMI` and `FUCOMI` instructions present in prebuilt MinGW
  `libmingwex` math routines (such as `exp()` and `sqrt()`),
  whereas `core=normal` evaluates them accurately. Compiling user
  code with `-march=i586 -fno-math-errno` (so `sqrt()` emits 387
  `FSQRT`) or linking against `MSVCRT.DLL` math exports avoids P6
  `FCOMI`/`FUCOMI` instructions.
- **Custom PIT channel 0 rates**: applications that reprogram PIT
  channel 0 to a non-standard reload value should restore `65536`
  (`0`) or maintain their own timing counter while reprogrammed.
