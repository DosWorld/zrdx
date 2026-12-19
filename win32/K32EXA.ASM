; This file is part of the ZRDX OSE project
; (C) 2026, Viacheslav Komenda
;
; KERNEL32.DLL: DPMI exception stubs and context resume (task
; 205). A stub runs on the host stack: it builds a CONTEXT and
; the arguments of w32_dispatch on the faulting stack, changes
; the exception frame to enter w32_dispatch there and returns,
; like KiUserExceptionDispatcher. w32_cpumode tells at start
; whether FXSAVE (SSE state in CONTEXT.ExtendedRegisters) and
; XSAVE (upper YMM halves) may be used. The x87 error path
; (IRQ 13, exception 7) is at the end of the file.

bits 32

CTXSZ equ 2CCh
RECSZ equ 80
XSZ equ 832                     ;XSAVE area, 64-byte aligned
EXT equ 0CCh                    ;CONTEXT.ExtendedRegisters

section .text

global _w32_excstubs, _w32_resume, _w32_cpumode, _w32_fxbad
global _w32_cpuid, _w32_x87irq, _w32_x87probe, _w32_gpbad
global _w32_x87clr, _w32_x87ds, _w32_x87pend, _w32_x87old
global _w32_fpinit, _w32_nmbad
global _w32_x87ne, _w32_x87neclr, _w32_nebad
extern _w32_dispatch, _w32_exmode

; stub n is at _w32_excstubs + 16 * n
%macro STUB 1
        align 16
%if %1 = 7
        jmp x87nm
%else
        push dword %1
        jmp excom
%endif
%endmacro

_w32_excstubs:
%assign n 0
%rep 18
        STUB n
%assign n n + 1
%endrep

; clears MP and TS armed by _w32_x87irq (uses eax)
%macro X87OFF 0
        mov byte [_w32_x87pend], 0
        mov eax, cr0
        and al, 0F5h
        or al, [_w32_x87cr0]
        mov cr0, eax
%endmacro

; copies the saved dword [ebp + %1] to the CONTEXT field %2
%macro SAVE 2
        mov eax, [ebp + %1]
        mov [ebx + %2], eax
%endmacro

; frame after pushad: edi esi ebp esp ebx edx ecx eax (0..28),
; n 32, return eip/cs 36/40, error code 44, eip 48, cs 52,
; eflags 56, esp 60, ss 64.
; Below the faulting esp: 16 bytes scratch of w32_resume, the
; XSAVE area (mode bit 1), the CONTEXT at 4 mod 16 (FXSAVE
; needs 16-byte alignment of ExtendedRegisters) and after it a
; dword with the XSAVE area address or 0.
excom:
        pushad
        mov ebp, esp
        push ds
        push es
        mov ax, [ebp + 64]
        mov ds, ax
        mov es, ax
        cmp byte [_w32_x87pend], 0
        je .noarm
        X87OFF
        mov ax, [ebp + 64]
.noarm:
        mov ebx, [ebp + 60]
        mov cx, ss
        cmp ax, cx
        jne .top
        cmp esp, ebx
        jae .top
        mov ebx, esp
.top:
        sub ebx, 16
        xor esi, esi
        test byte [_w32_exmode], 2
        jz .noxs
        sub ebx, XSZ
        and ebx, -64
        mov esi, ebx
.noxs:
        sub ebx, CTXSZ + 4 + 12
        and ebx, -16
        add ebx, 4
        mov edi, ebx
        mov ecx, (CTXSZ + 4) / 4
        xor eax, eax
        cld
        rep stosd
        mov [ebx + CTXSZ], esi
        mov dword [ebx], 1000Fh
        test byte [_w32_exmode], 1
        jz .nofx
        or dword [ebx], 20h
        fxsave [ebx + EXT]
.nofx:
        test esi, esi
        jz .noxsv
        lea edi, [esi + 512]            ;XSAVE header: zero
        mov cl, 16
        rep stosd
        mov al, 4                       ;EDX:EAX = 0:4, YMM_Hi128
        cdq
        db 0Fh, 0AEh, 26h               ;xsave [esi]
.noxsv:
        fnsave [ebx + 1Ch]              ;FloatSave: 108 bytes
        mov eax, [ebp + 32]
        cmp eax, 16
        je .fpclean                     ;pending x87 error: init
        cmp eax, 7
        je .fpclean
        frstor [ebx + 1Ch]
.fpclean:
        mov ax, gs
        mov [ebx + 8Ch], eax
        mov ax, fs
        mov [ebx + 90h], eax
        movzx eax, word [ebp - 8]
        mov [ebx + 94h], eax
        movzx eax, word [ebp - 4]
        mov [ebx + 98h], eax
        SAVE 0, 9Ch
        SAVE 4, 0A0h
        SAVE 16, 0A4h
        SAVE 20, 0A8h
        SAVE 24, 0ACh
        SAVE 28, 0B0h
        SAVE 8, 0B4h
        SAVE 48, 0B8h
        SAVE 52, 0BCh
        SAVE 56, 0C0h
        SAVE 60, 0C4h
        SAVE 64, 0C8h
        lea edx, [ebx - RECSZ]
        lea ecx, [edx - 16]
        mov dword [ecx], 0
        mov [ecx + 4], edx
        mov [ecx + 8], ebx
        mov eax, [ebp + 32]
        mov [ecx + 12], eax
        mov [ebp + 60], ecx
        mov dword [ebp + 48], _w32_dispatch
        and dword [ebp + 56], ~(100h | 400h | 4000h)
        add esp, 8
        popad
        add esp, 4
        retf

; void __cdecl w32_resume(CONTEXT *ctx): continues at ctx->Eip
; with the registers of ctx. Everything is copied above the new
; ESP first: the CONTEXT lies below it and an IRQ may reuse it.
; XRSTOR (YMM upper halves) comes before FXRSTOR, which leaves
; them alone; FRSTOR comes last, the x87 state of FloatSave wins.
_w32_resume:
        cmp byte [_w32_x87pend], 0
        je .noarm
        mov eax, 0900h
        int 31h
        push eax
        cmp byte [_w32_x87pend], 0
        je .reint
        X87OFF
.reint:
        pop eax
        and eax, 1
        add eax, 0900h
        int 31h
.noarm:
        mov eax, [esp + 4]
        mov edx, [eax + 0C4h]
        sub edx, 16
        mov ecx, [eax + 0A8h]
        mov [edx], ecx
        mov ecx, [eax + 0B0h]
        mov [edx + 4], ecx
        mov ecx, [eax + 0C0h]
        mov [edx + 8], ecx
        mov ecx, [eax + 0B8h]
        mov [edx + 12], ecx
        mov ecx, [eax + CTXSZ]
        test ecx, ecx
        jz .noxs
        push eax
        push edx
        push 4                          ;EDX:EAX = 0:4
        pop eax
        cdq
        db 0Fh, 0AEh, 29h               ;xrstor [ecx]
        pop edx
        pop eax
.noxs:
        test byte [eax], 20h
        jz .nofx
        mov ecx, [eax + EXT + 28]       ;MXCSR_MASK
        test ecx, ecx
        jnz .mask
        mov ecx, 0FFBFh
.mask:
        and [eax + EXT + 24], ecx       ;no reserved MXCSR bits
        fxrstor [eax + EXT]
.nofx:
        fninit                  ;FRSTOR waits: drop an old error
        frstor [eax + 1Ch]
        mov edi, [eax + 9Ch]
        mov esi, [eax + 0A0h]
        mov ebx, [eax + 0A4h]
        mov ebp, [eax + 0B4h]
        mov ecx, [eax + 0ACh]
        mov esp, edx
        pop edx
        pop eax
        popfd
        ret

; int __cdecl w32_cpumode(void): bit 0 = FXSAVE works, bit 1 =
; XSAVE of the YMM halves works. CPUID needs EFLAGS.ID to
; toggle; STMXCSR is tried under the #UD handler w32_fxbad (the
; host may have left CR4.OSFXSR clear: SSE then faults, and
; flag 20h would promise state nobody can use); XGETBV runs
; only when CPUID shows OSXSAVE.
_w32_cpumode:
        push ebx
        push esi
        push edi
        push ebp
        mov ebp, esp
        xor esi, esi
        sub esp, 16
        push esp
        push 0
        push 1
        call _w32_cpuid
        add esp, 12
        test eax, eax
        jz .done
        mov edi, [esp + 8]              ;ecx
        mov edx, [esp + 12]
        and edx, 3000000h               ;FXSR and SSE
        cmp edx, 3000000h
        jne .done
        push eax
        db 0Fh, 0AEh, 1Ch, 24h          ;stmxcsr [esp]
        inc esi
        and edi, 18000000h              ;OSXSAVE and AVX
        cmp edi, 18000000h
        jne .done
        xor ecx, ecx
        db 0Fh, 01h, 0D0h               ;xgetbv
        and al, 6
        cmp al, 6
        jne .done
        or esi, 2
.done:
        mov eax, esi
        mov esp, ebp
        pop ebp
        pop edi
        pop esi
        pop ebx
        ret

; #UD handler of the probe: continue at .done
_w32_fxbad:
        mov dword [esp + 12], _w32_cpumode.done
        retf

; int __cdecl w32_cpuid(DWORD leaf, DWORD sub, DWORD *r): 0
; when EFLAGS.ID does not toggle (no CPUID), else 1 and r[0..3]
; = EAX, EBX, ECX, EDX of the leaf.
_w32_cpuid:
        push ebx
        push esi
        pushfd
        pop ecx
        mov eax, ecx
        xor eax, 200000h
        push eax
        popfd
        pushfd
        pop eax
        push ecx
        popfd
        xor eax, ecx
        and eax, 200000h
        jz .ret
        mov eax, [esp + 12]
        mov ecx, [esp + 16]
        cpuid
        mov esi, [esp + 20]
        mov [esi], eax
        mov [esi + 4], ebx
        mov [esi + 8], ecx
        mov [esi + 12], edx
        xor eax, eax
        inc eax
.ret:
        pop esi
        pop ebx
        ret

; x87 errors. CR0.NE is 0: an unmasked error comes as IRQ 13
; on the host stack, without the address of the client. The IRQ
; handler only arms CR0.MP and TS (the status word stays); the
; next x87 instruction gives exception 7 (slot 7 of the stubs)
; at the right address: excom clears them and builds the CONTEXT.
; The variables live in the code segment: the handlers read them
; with CS, the IRQ handler writes them through the data
; selector w32_x87ds (flat, the same linear addresses).
_w32_x87ds:
        dw 0
_w32_x87pend:
        db 0                            ;1 = MP and TS armed
_w32_x87cr0:
        db 0                            ;MP and TS before arming
_w32_x87old:
        dd 0                            ;previous exception 7
        dw 0
        align 4

_w32_x87irq:
        push eax
        push ds
        mov ax, [cs:_w32_x87ds]
        mov ds, ax
        xor al, al
        out 0F0h, al                    ;release the busy latch
        mov al, 20h
        out 0A0h, al                    ;EOI: slave, master
        out 20h, al
        mov eax, cr0
        cmp byte [_w32_x87pend], 0
        jne .rearm
        mov [_w32_x87cr0], al
        and byte [_w32_x87cr0], 0Ah
        mov byte [_w32_x87pend], 1
.rearm:
        or al, 0Ah
        mov cr0, eax
        pop ds
        pop eax
        iretd

; exception 7: armed by us -> x87 error, else previous handler
x87nm:
        cmp byte [cs:_w32_x87pend], 0
        je .old
        push dword 7
        jmp excom
.old:
        jmp far [cs:_w32_x87old]

; void __cdecl w32_x87clr(void): disarms MP and TS (eax)
_w32_x87clr:
        X87OFF
        ret

; int __cdecl w32_x87probe(void): 1 when an FPU exists with
; CR0.EM and TS clear and CR0 may be written (a foreign DPMI
; host may refuse; EAX only: older ZRDX hosts). Runs under the
; #GP handler w32_gpbad. FNSTCW is non-waiting: no error.
_w32_x87probe:
        push ebp
        mov ebp, esp
        xor edx, edx
        mov eax, cr0
        test al, 0Ch
        jnz .fail
        mov ecx, eax
        or al, 0Ah
        mov cr0, eax
        mov eax, cr0
        xchg eax, ecx
        mov cr0, eax
        and cl, 0Ah
        cmp cl, 0Ah
        jne .fail
        push edx
        fnstcw [esp]
        pop eax
        test ax, ax                     ;0 = no FPU
        jz .fail
        inc edx
.fail:
        mov eax, edx
        pop ebp
        ret

; #GP handler of the probe: continue at .fail
_w32_gpbad:
        mov dword [esp + 12], _w32_x87probe.fail
        retf

; void __cdecl w32_fpinit(void): Win32 x87 control word
; (027Fh), runs under the #NM handler _w32_nmbad.
_w32_fpinit:
        push dword 027Fh
        fninit
        fldcw [esp]
.done:
        pop eax
        ret

; #NM handler of the FPU init: continue at .done
_w32_nmbad:
        mov dword [esp + 12], _w32_fpinit.done
        retf

; int __cdecl w32_x87ne(void): 1 if CR0.NE is already set,
; 2 if we set CR0.NE (FPU present, CR0.EM/TS clear, CR0.NE
; sticks), 0 otherwise. Runs under #GP handler _w32_nebad.
_w32_x87ne:
        xor edx, edx
        mov eax, cr0
        test al, 0Ch
        jnz .fail
        push edx
        fnstcw [esp]
        pop ecx
        test cx, cx                     ;0 = no FPU
        jz .fail
        test al, 20h
        jnz .have
        or al, 20h
        mov cr0, eax
        mov eax, cr0
        test al, 20h
        jz .fail
        inc edx
.have:
        inc edx
.fail:
        mov eax, edx
        ret

; #GP handler of CR0.NE probe: continue at .fail
_w32_nebad:
        mov dword [esp + 12], _w32_x87ne.fail
        retf

; void __cdecl w32_x87neclr(void): clears CR0.NE (eax)
_w32_x87neclr:
        mov eax, cr0
        and al, ~20h
        mov cr0, eax
        ret
