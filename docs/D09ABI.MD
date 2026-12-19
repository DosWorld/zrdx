# Native DPMI 0.9 ABI

Review update 2026-10-18: tasks 106-110 are qualified and
installed. This specification and the qualification runners in
tests/dpmi/ record normative expectations, bounded
failure/nesting stress, the stable build-identity repair, and 29
bytes of native Text saved. Current qualification gates pass 55
native and 17 bound API cases on each RAW/XMS/VCPI backend, plus
95 legacy results and 11 tooling tests. Matched five-path QEMU
icount timing medians are unchanged. This package adds no
independent-environment or external-provider qualification.

Baseline: previously qualified runtime, installed with the
matching bound loaders. BUILD.MD and the qualification runners in
tests/dpmi/ (MATRIX.PY, QCHECK.PY, VERIFY.PY) define the passing
gates. Packed-file task 094 is complete with the explicitly
approved 14 KB ceiling.

## Shared tables and entry

The VM freezes its first successful client bitness. NativeMode is
not set by rejected entry attempts. 0.9 clients share one
LDT/IDT; this does not implement the separate contexts of DPMI
1.0. Native ownership bitmaps preserve ancestors' resources
during nested DOS EXEC and child cleanup. NATMODE/NATM32 cover
opposite-mode rejection and subsequent same-mode entry with a
real-mode parent. NEST16/NEST32 cover four leaking children.

Native 16-bit software vectors use a private read-only LDT code
selector and 16-bit IDT trap gates. CALL32 instructions in the
table overlap at a four-byte stride, like the original Trap3
scheme: the following slot contains the current call's selector
inside its ignored offset. There are 257 slots, including the
last instruction's operand bytes. INT 31h uses the DPMI gate;
others use the default-reflection gate. The separate state stub
ends with a word FAR return. Public software-vector changes
retain 16-bit gate width; CPU/kernel gates stay 32-bit.

Use an operand-size prefix for the 32-bit call gates. A word CALL
to the same gate works on QEMU but DOSBox normal truncates the
kernel target to 16 bits. The explicit CALL32 is valid on 386 and
both emulators. The thunk selector is immutable and lives for the
VM, not the first child. Restoring its default vector also
removes the corresponding RM passup hook. No LDT capacity or
image-size ceiling is increased.

ENTRY now tests PUSHF/CALL FAR through the saved INT 31h vector,
with word/dword frames according to client mode. Both variants
also pass on the independent HDPMI16/HDPMI32 hosts. Pointer width
follows client mode; stack offset width follows SS.B. A word
stack's high ESP is undefined, so tests using 32-bit local
addressing normalize it after API returns.

## Private frames and saved state

NC_Frames is the already reserved private 4 KB page.
NativeAllocFrame uses 128-byte LIFO records shared by public-call
and bridge frames. NativeFrameNext is mirrored beside
RMStack/PMStack in permanent RM data. Native 0305h advertises 16
bytes; both RM and PM state routines copy that size. Entry
snapshots preserve the parent's pointer; cleanup restores it with
the parent's stack descriptor before freeing the child context.

Public 16-bit calls use a canonical 12-byte IRET at record
offset 80. The header retains the original SS/SP and six-byte
input frame length. 030xh workspace fits below the canonical
IRET.
CFrSS=Data1 identifies a private shadow; CFrCS stays RPL 3 for
ownership accounting. Private host calls keep their ring-1 frame.
NativeFinishIret restores the original SS/SP and releases the
record for DPMI, RM reflection and bridge returns. Copied 030xh
parameters come from the original stack above its word IRET
frame, rather than from the private canonical record. Active-SS
validation also reads the original stack identity.

Each client context is 45056 bytes (11 pages): ownership
metadata, existing alignment padding, one 4096-byte locked user
stack and one 4096-byte private frame pool. The padding holds the
parent's suspended 512-byte CPL1 stack during nested DOS EXEC.
Save it before the child reuses kernel stacks; restore it from
the separate real-mode exit stack. IRQ16/32 specifically
interrupt an active allocator before executing a child;
sequential NEST alone does not prove this continuation.

The permanent CPL0/CPL1 stacks share one supervisor-only page. A
4096-byte owned root IRQ anchor permits interrupts between native
clients without exposing that kernel page. Context metadata/frame
pages are supervisor- only while active; publication/free pair
the U/S transitions because the physical free pool retains PTE
flags. Unpublished entry failures skip that paired restoration.
Ordinary allocation loops gain no extra walk.

Bridge records retain the prior PMStack and, for 16-bit clients,
the previous real-stack alias base. These records survive
recursive callback entry; return restores both values. RAW16/32
exercise both raw-switch directions, FS/GS clearing, wrapping
word stack offsets, state save/restore, flags and a size canary.
Explicit state switching between different callback aliases is
covered by NATL16: save outer/inner states, restore each without
an intervening host allocation, check distinct real-stack markers
and restore the inner continuation. NATLOCK/NATL16 also check the
16-byte state size and output canary.

## Locked events and callbacks

The existing LockedStack GDT slot maps the current NC_Stack page,
limit 4095, DPL 3 and B according to client mode. Configure it
before setup can admit IRQs and restore the parent before the
child's private free. NativePickLockedStack recognizes locked
aliases, flat stack addresses and original stacks behind
canonical frames. Nested events continue below the current SP.
The final locked offset is truncated for a word stack because
high ESP is undefined after word IRET. With no active client,
IRQs use the host's original 32-bit default path, not the exited
client's word vector table.

Exception frames occupy 32 bytes for 32-bit clients and 28 bytes
for 16-bit clients. The latter include the documented word frame
plus high EIP/EFLAGS/ESP carriers. The return gate copies 24
parameter bytes; NativeExceptionReturn16 reconstructs the
hardware IRET while preserving handler registers. IRQs use
12/6-byte IRET trampolines before the same context. Ring-1 IRQs
retain the asynchronous kernel continuation and receive a
mode-correct trampoline. Exception entry clears IF/TF/DF/NT; the
saved client flags are restored on return. CPU defaults first use
a hooked protected interrupt vector; otherwise nonfatal defaults
reflect through real mode and unhandled fatal exceptions
terminate the client. Software INT still uses the original client
stack. A separate native IRET return gate propagates
interrupt-handler flag edits; RETF exception handlers edit their
documented frame. Capture flags before disabling IRQs and
updating the canonical return frame. Return CS/SS are forced to
RPL3 and NT/VM are cleared. Internal copy/TLB/LLDT/VCPI gates
have DPL1; the #GP decoder (Exception0DHandler) skips HLT (wakes
up at once; a real HLT needs IRQs in ring 0) and emulates MOV
from/to CRn with any register but ESP: CR0, CR2 and CR4 can
be read; CR0 writes change MP/EM/TS only (OffPMCR0 follows); CR4
writes are accepted without effect (the host owns OSFXSR and
OSXSAVE); CR3, and CR4 on a CPU whose CPUID bits
(CPUFlags) show none of its features, end in #GP. It requires a
zero #GP error code, checks EIP against the CS limit and decodes
opcode bytes [esi] and [esi+1] before reading [esi+2] (avoiding
ring-0 #PF at an unmapped page boundary), restores
OffException0DFlag on nested #GP, keeps all registers and flags,
and does not know prefixes (66h before MOV CRn is #GP).
NativeClientExit clears CR0.TS in OffPMCR0 so a killed client
cannot leave TS set. Every RAW and XMS switch to protected
mode clears CR4.PAE, SMEP and SMAP first (RawSwitcherToPM in
realhand.asm, if CPUID shows PAE; VCPI: the server owns CR4).

Callbacks and real-mode passups use the locked stack and preserve
their prior PM bridge. A per-client immutable 64 KB data alias
supplies real SS:SP as DS:SI for 16-bit callbacks. Nested entry
saves/restores its base. 32-bit callbacks continue to receive
flat DS:ESI. ES:(E)DI supplies the register packet; FS/GS are
zero. Packet pointers on 16-bit return ignore high EDI.
NATLOCK/NATL16 exercise actual timer IRQs, exceptions, nested
exceptions, recursive callbacks and INT 31h inside
handlers/callbacks.

## Descriptor, memory and real-mode policy

0002h aliases and DOS allocation descriptors use separate
immutable-class bitmaps. An alias always spans 64 KB and survives
DOS-block release. Native DOS blocks use adjacent descriptor
arrays. On this 32-bit host, both word-client and dword-client
heads span the complete block; only followers are capped at 64
KB, with a partial final descriptor. DOS MCB size supplies the
full allocation extent for resize/free. Bound 32-bit clients
retain a single full-block descriptor with class checks and
failed-resize rollback. Neither path accepts a segment alias as a
DOS block. 000Ah also accepts data selectors per the supplied
correction to DPMI 0.9; absent descriptors retain the specified
relaxed type checks.

0500h returns the exact supported largest allocation and marks
unavailable nonpageable statistics FFFFFFFFh. It walks allocation
gaps and crossed page directories, charging only missing page
tables and a needed MCB page. It does not allocate probe blocks.
Memory and physical mappings share an existing boundary page
table without replacing normal pages.

0300h-0302h preserve packet CS/IP/SS/SP and copy the documented
registers. BH bit 0 requests normal real-mode A20 on RAW/XMS;
unflagged calls add no A20 I/O. A single owned XMS local-enable
reference is released/reacquired across flagged calls, callbacks
and termination. RAW retains its working port-92/KBC method and
leaves an already-enabled line alone; VCPI ignores the flag. The
prior policy fits an unused high byte of the saved CS slot. A20X
independently proxies the XMS entry to check paired calls and an
upstream reference; RAW A20R and XMS A20X pass final
qualification.

## SSE and AVX

PMInit (protinit.asm), after CR0 is set and when CPUType >= 6:
CPUID.1 SSE -> CR4.OSFXSR (bit 9); AVX -> CR4.OSXSAVE (bit 18),
read back, then XCR0 |= 7. A temporary #GP gate (vector 13)
skips the rest when a write is refused (SSE stays when the AVX
step fails). CR4.OSXMMEXCPT stays 0, nothing is restored at
exit, all registers are kept. A foreign DPMI host decides for
itself; 3DNow! needs no enabling. The Win32 layer saves the
state in exceptions (docs/WIN32.MD).

## Qualification and budgets

Size budgets are verified by tests/dpmi/SIZES.PY from measured
listings and MZ artifacts. All fixed resource limits are
unchanged. The native host budgets keep headroom: Text 15712,
Text16 1200, IText16 1392 (SWAP 18192/1280/1520; PE host IText16
2688, SWAP 2864); ordinary Text is 8016, Text16 880. The native
MZ file is 19376 bytes. Default packed bound stubs
(`stub-le.exe`, `stub-pe.exe`, `stub-rdf.exe`) are 14848 bytes,
`stub-pmx.exe` (PE + DLL service) is 19456 bytes, and unpacked
forms remain 29184 bytes.

BUILD.MD and tests/dpmi/MATRIX.PY, QCHECK.PY, and REFRUN.PY
distinguish current QEMU campaigns from historical DOSBox
native-core, HDPMI comparison and timing runs. Current QEMU
campaigns cover actual #NM/private-stack #PF, A20 ownership,
callback-state aliases, nested/fatal cleanup and successful-call
sentinels. tests/dpmi/PERF.PY compares three common calls and two
software-INT paths with identical clients under QEMU icount. All
medians are unchanged after the 29-byte compaction; these virtual
ticks are not hardware timings. No emulator-specific production
path was added.

Software INT frame stores now preflight complete segment bounds
and user-write access on every touched page. A failing second
page cannot leave the first page partially written. #SS/#PF is
reflected through the existing locked exception stack, with the
original instruction pointer. See tests/dpmi/STKEDGE.ASM and
tests/dpmi/CATALOG.PY for exact positive/negative coverage.
