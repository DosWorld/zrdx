;             This file is part of the ZRDX OSE project
;                     (C) 1998, Sergey Belyakov
;                     (C) 2026, Viacheslav Komenda

        SEGM Text16
;assume cs:dgroup16, ds:nothing, es:nothing, ss:nothing
;assume cs:Text16, ds:nothing, es:nothing, ss:nothing
        LLabel MouseRHandler
InitFlags: dw 0
        LWord TransferBufferPSize
        dw 0400h ;400h
        LDWord MaxXMSAllocate
        dd 0ffffffffh
        LWord MemReserve
        dw 0F000h ;0F000h
        dw 0
        LByte MouseBusyFlag
        db 1 ;mouse busy flag
        LLabel MouseRHandlerEntry
        shr byte [cs:ROffMouseBusyFlag], 1
        _ifnot jnc
        db JmpFarCode
        LDWord MouseCallbackPlace
        dw 0, 0
        mov byte [cs:ROffMouseBusyFlag], 1
        _endif
        retf
        LLabel MouseRHandlerEnd
MouseRHandlerPSize equ (ROffMouseRHandlerEnd \
        - ROffMouseRHandler + 15) / 16
MouseRHandlerSize equ MouseRHandlerPSize * 16
        LWord OldInt22
      dw 0, 0
        LDWord XMC             ;address of XMS entry point
        dd 0
        LWord XMHandle         ;handle of XMS memory block
        dw 0 ;NULL if no XMS memory allocated
        LDWord FreeXMSCount
        dd 0
        LDWord FirstFreeXMS
        dd 0
        LDWord TotalXMSPages
        dd 0
        LWord DefIDT           ;default IDT for real mode
        dw 3FFh, 0, 0
        LDWord PMCR0
        dd 0
        LDWord RMCR0
        dd 0
;protected mode IDT
        LWord IDTRSize
        dw 100h * 8 - 1 ;IDT always full
        LWord IDTRBase
        dd OffIDT ;fixed address
;protected mode GDT
        LWord GDTRSize
        dw OffGDTEnd - OffGDT - 1
        LDWord GDTRBase
        dd OffGDT ;fixed address
;pointer to current real mode stack for DPMI client
        LDWord RMStack
        dw OffRStackEnd
        dw DGROUP16
;pointer to current protected mode stack for DPMI client
        LDWord PMStack
        dd 0, 0
%ifdef NativeHost
        LDWord NativeFrameNext
        dd 0
%endif
        LLabel SwitchTable
        LDWord SwitchTableCR3
        dd 0 ;Must be set during init
SwitchTableGDT: dd OffGDTRSize
;FirstRelocR = $ - 4      ;First relocation address in module
;LastRelocR  = $
        RRT      ;place it to real mode relocation table
SwitchTableIDT: dd OffIDTRSize
        RRT      ;too
SwitchTableLDTR: dw LDTSelector ;
SwitchTableTR: dw TSSSelector
        LDWord SwitchTableEIP
        dd OffPMInit ;fixed offset of first PM entry, shell be
                               ;changed by real mode handlers
SwitchTableCS: dw Code0Selector
        LByte HasExitMessage
        db 0
%ifdef SWAP
        LWord SwapHandle
        dw 0
        LWord SwapPSP
        dw 0
        LDWord SwapInDos
        dd 0
        LWord SwapSlots
        db 0                       ;size in MB
        db 0                       ;InDOS baseline (SwapInit)
        LWord SwapNameSeg
        dw 0
%endif
int15handler:
        cmp ah, 88h
        _ifnot je
        cmp ax, 0E801h
        je Int15Unsupp
        cmp ax, 0E820h
        je Int15Unsupp
        db JmpFarCode
        LLabel OldInt15
        dd 0
        _endif
        LLabel PatchPoint_int15
        mov ax, 0
        push bp
        mov bp, sp
        and byte [bp + 6], ~(1)  ;clear carry
        pop bp
        LLabel int67Handler
        iret
Int15Unsupp:
        push bp
        mov bp, sp
        or byte [bp + 6], 1
        pop bp
        mov ah, 86h
        iret

        DPROC AllocXMSBlock
        push cs
        pop ds
        ;allocate and lock lagest available block
        mov ah, 88h
        call XMSICall@1           ;get free mem v3+
        or bl, bl
        _ifnot je
          mov ah, 8
          call XMSICall@1         ;get free mem v2-
          movzx eax, ax
        _endif
        mov ebp, [ROffMaxXMSAllocate]
        cmp ebp, eax
        _ifnot jb
          xchg ebp, eax
        _endif
        mov edx, ebp
        or edx, edx
        _ifnot je
          mov ah, 89h               ;alloc block v3+
          call XMSICall@1
          _ifnot jne
            mov ah, 9h             ;alloc block v2-
            call XMSICall@1
            jz NoXMS@1
          _endif
          mov [ROffXMHandle], dx   ;save handle
          mov ah, 0Ch
          call XMSICall@1           ;lock block
          _ifnot jnz
            mov ah, 0Ah
            mov dx, [ROffXMHandle]
            ; free not succefully locked block
            call XMSICall@1
NoXMS@1:
            xor ebp, ebp
          _endif
          shl edx, 16
          mov dx, bx               ;prepare 32 bit pointer in edx
        _endif
        mov bx, ROffFreeXMSCount
        call TranslateMemLimits
        iret

;ebp - mem size in B, edx - mem base in B
;
TranslateMemLimits:
        shl ebp, 10
        add ebp, edx
        rcr ebp, 1                 ;in case of 4G upper bound:-)
        shr ebp, 11
        add edx, 0FFFh
        shr edx, 12
        sub ebp, edx
        _ifnot jae
          xor ebp, ebp
        _endif
        mov [bx], ebp
        mov [bx + ROffTotalXMSPages - ROffFreeXMSCount], ebp
        mov [bx + ROffFirstFreeXMS - ROffFreeXMSCount], edx
        ret
XMSICall@1:
        call far [ROffXMC]
        or ax, ax
        ret
%ifdef SWAP
;delete the swap file (if one was created)
SwapRDelete:
        cmp word [cs:ROffSwapHandle], 0
        _ifnot je
%ifdef NativeHost
          mov bx, [cs:ROffSwapHandle]    ;still open here
          mov ah, 3Eh
          int 21h
%endif
          push ds
          mov ds, [cs:ROffSwapNameSeg]
          xor dx, dx
          xor si, si
          mov cx, 7                 ;any attributes
          mov ax, 7141h
          stc
          int 21h
          _ifnot jnc
            mov ah, 41h
            int 21h
          _endif
          pop ds
        _endif
        ret
%endif

;warning - this code executed after program termination
;in a free dos memory block on small and unstable stack
TerminateRHandler:
        pushf
        cli
        push ax
        push bx
        mov ax, ss
        mov bx, sp
        push cs
        pop ss
        mov sp, ROffExitStackEnd
TSFrameSize equ 8 * 4 + 4 * 2
        push ds
        push es
        push fs
        push gs
        pushad
        ; push switch code for RMS handler
        push TerminateSwitchCode + 3
        jmp RMS_RMHandlerL        ;go to PM terminate handler
;continued after DPMI host are cleaned
TerminateRHandler2:

        ; free VCPI pages with DPMI host internal code&data
        _do
          pop edx
          test dh, VCPIPageBit
          _ifnot jz
            and dx, 0F000h
            mov ax, 0DE05h
            int 67h
          _endif
        _enddo loop
ExitXMS:
        mov ah, 0Dh              ;unlock
        mov dx, [ROffXMHandle]
        or dx, dx
        _ifnot jz
          ; unlock and free XMS if handle is not null
          call far [ROffXMC]
          mov ah, 0Ah            ;free
          mov dx, [ROffXMHandle]
          call far [ROffXMC]
        _endif
        xor al, al
        ; release exactly the host's A20 reference
        call HostA20
%ifdef SWAP
        call SwapRDelete
%endif
Exit2:
        cmp byte [ROffHasExitMessage], 0
        _ifnot je
%ifndef Release
          mov ax, 3
          int 21h
%endif
        mov dx, ROffRStackStart + 4
        mov ah, 9
        int 21h        ;display exit message
        _endif
        mov sp, ROffExitStackEnd - TSFrameSize
        popad
        pop gs
        pop fs
        pop es
        pop ds
        mov ss, ax     ;restore dos stack
        mov sp, bx
        pop bx
        pop ax
        popf
        jmp far [cs:ROffOldInt22]  ;chain to next int 22 handler

        LLabel Int214C
        mov ax, 4CFFh
        int 21h
UnexpectedPMError:
        sti
        jmp $
;ESEG Text16
;Segm Text
;assume cs:Text
;ENDP

        DPROC RMSaveState
        push si
        push di
        push ds
        push es
        pushf
        cli
        mov si, ROffRMStack
        or al, al
        cld
        push cs
        _ifnot jne
          pop ds
        _else jmp
          xchg si, di
          push es
          pop ds
          pop es
        _endif
%ifdef NativeHost
%assign _statesw 8
%else
%assign _statesw 6
%endif
%rep _statesw
        movsw
%endrep
        popf
        pop es
        pop ds
        pop di
        pop si
        retf

; emulator of switch to VM86, really switch to RM with same stack
; frame
;ESeg Text
;Segm Text16
;assume cs:Text16
        DPROC RawSwitchToRM1
        LLabel L0234
        push eax
        mov ax, VCPISelector + 16
        mov ds, ax
        ; mark current TSS as FREE
        mov byte [ss:dword OffGDT + TSSSelector + 5], 80h \
                + SS_FREE_TSS3
        mov es, ax
        mov gs, ax
        mov [ROffRStackStart], ebx
        mov fs, ax
        pop ebx
        mov ss, ax
        mov esp, ROffRStackStart + 40h
        ror ebx, 4               ;convert linear to segment
        mov eax, [ROffRMCR0]
        and eax, ~(80000000h)   ;disable paging in protected mode
        mov cr0, eax
        xor eax, eax
        mov cr3, eax             ;clear cr3 in protected mode
        mov eax, cr0
        and al, ~(1)
        lidt [ROffDefIDT]
        mov cr0, eax             ;switch to real mode
        db JmpFarCode
        dw ROffL0235
        dw DGROUP16
%assign F 0
        LLabel L0235
        mov ds, bx
        shr ebx, 28
        lss esp, [bx + F + VMI_ESP]
        cmp byte [cs:ROffA20Reset], 0
        je .a20_ready
        xor al, al
        call HostA20
.a20_ready:
        mov es, [bx + F + VMI_ES]
        mov fs, [bx + F + VMI_FS]
        mov gs, [bx + F + VMI_GS]
        mov ds, [bx + F + VMI_DS]
        mov ebx, [cs:ROffRStackStart]
; this code always entered after PM to VM VCPI switch to restore
; eax, flags
;and jump to entry point
pop_eax_iret:
        pop eax
        iret


nPassups equ 20
        LLabel AutoPassupRJmps
        ; reserve space for DPMI autopassup traps
        times 5 * nPassups db 0

;RM handler for switch from VM to PM
;must be placed on bottom of
        LLabel RMS_RMHandler
RMS_RMHandlerL:
        push gs       ;save all registers, are not transferred
        push fs       ;save all registers, are not transferred
        push ds       ;save all registers, are not transferred
        push es       ;save all registers, are not transferred
        push eax       ;by VCPI
        push ebp       ;by VCPI
        push esi       ;by VCPI
        pushf
SwitchToPM:
        cli
        mov bp, ss
        shl ebp, 16
        mov bp, sp             ;store RM ss:sp to ebx
PatchPoint:
        mov esi, OffSwitchTable
        RRT
        mov ax, 0DE0Ch
        int 67h

;raw switcher to PM from RM with same format, as VCPI
RawSwitcherToPM:
        mov al, 1
        ; a flagged RM call may have released A20
        call HostA20
; -------------------------- load system tables
; ------------------------------
        push cs
        mov si, ROffSwitchTable + 12
        pop ds
; the 2-level page tables need CR4.PAE clear; SMEP and SMAP
; would stop the host (no PAE: no CR4 access)
        test byte [ROffCPUFlags], 40h
        jz .nocr4
        mov eax, cr4
        and eax, ~300020h
        mov cr4, eax
.nocr4:
        pushf                    ;set IOPL 3 and NT 0
        mov eax, [si - 12]
        mov cr3, eax
        lgdt [si + ROffGDTRSize - ROffSwitchTable - 12]
        pop ax
        ;or   ah, 30h
        and ah, ~(40h)
        push ax
        popf
        mov eax, cr0
        or eax, 80000001h      ;enable paging and PM
        lidt [si + ROffIDTRSize - ROffSwitchTable - 12]
        mov cr0, eax
        db JmpFarCode
        dw ROffRawSwitchPMEntry0
        dw VCPISelector + 8
        LLabel RawSwitchPMEntry0
        lldt [si]
        ltr [si + 2]
        jmp dword far [si + 4]
        LByte CPUFlags          ;CPUID leaf 1, EDX bits 0-7
        db 0
; State 0 needs no action (VCPI or already-enabled RAW). States
; 5/6
; name the paired XMS local enable/disable operations. AL=1
; enables.
        LByte A20State
        db 0
        LByte A20Reset
        db 0
; Private callers keep their real EAX/flags in the switch frame.
; Leave the common already-enabled path without a register
; snapshot.
HostA20:
        mov ah, 6
        sub ah, al
        cmp ah, [cs:ROffA20State]
        je .done
        cmp byte [cs:ROffA20State], 0
        je .done
        pushad
        push ds
        push es
        mov [cs:ROffA20State], ah
        call far [cs:ROffXMC]
        pop es
        pop ds
        popad
.done:  ret
; Private RAW replacements for the two XMS A20 operations only.
; Init
; selects the same port-92 or keyboard-controller method that
; succeeded.
        DPROC A20Port
        and ah, 1
        shl ah, 1
        in al, 92h
        and al, ~2
        or al, ah
        out 92h, al
        retf
        DPROC A20KBC
        mov al, 0D1h
        call A20Wait
        out 64h, al
        mov al, 0DDh
        cmp ah, 5
        jne .write
        or al, 2
.write: call A20Wait
        out 60h, al
        retf
A20Wait:
        push ax
        xor cx, cx
.wait:  in al, 64h
        test al, 2
        loopnz .wait
        pop ax
        ret
        ESEG Text16
