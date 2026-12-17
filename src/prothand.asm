;             This file is part of the ZRDX OSE project
;                     (C) 1998, Sergey Belyakov
;                     (C) 2026, Viacheslav Komenda

;Protected mode handlers for DPMI host
;handler for:
;hardware interrupts from PM                 PMHIntHand
;hardware interrupts from RM                 RMHIntHand
;default software interrupts from PM         PMSDefIntHand
;default hardware interrupts from PM         PMHDefIntHand
;iret from hardware interrupt                PMHIretHand
;iret from first hardware interrupt          PMH1IretHand
;iret form hardware interrupt to host
;retf from PM hook procedure                 PMHookHand
;iret from RM hardware interrupt redirection RMHIretHand
;iret from RM software interrupt redirection RMSIretHand
;leave RM for translation service            RMTransRetHand

;raw mode switch from RM                     RMRawSwitchHand
;comments:
;   int 31h hooked in module DPMI
; software interrupts traps points immediately to ring 3 and not
; hooked

        SEGM Text
;assume cs:DGroup, ss:DGroup, ds:DGroup, es:nothing
;assume cs:Text, ss:nothing, ds:nothing, es:nothing
;switch stack and return
;default exception handler - terminate program
        DPROC DefaultExcTrapH
        cli
%ifdef NativeHost
        cmp dword [ss:OffNativeCurrent], 0
        je .legacy
        push eax
        mov ax, [esp + 4 + CFrCS]
        cmp ax, [ss:OffNativeThunkSel]
        pop eax
        je NativeFatalClient
        cmp byte [ss:OffNativeMode], 0
        je NativeDefaultWordException
.legacy:
%endif
        mov [esp + 8], ebp
        pop ebp
        add esp, 4
        ; load redirected int number
        movzx ebp, byte [ebp + OffFirstTrap3 + 3 - 7]
        and ebp, 0Fh
        mov [esp + 4], ebp    ;save error code on the stack
%ifdef NativeHost
        cmp dword [ss:OffNativeCurrent], 0
        jne NativeDefaultExceptionRaw
%endif
        jmp FatalExc1

;return from exception - switch to
        DPROC RetFromExcTrapH
%ifdef NativeHost
        cmp byte [ss:OffNativeMode], 0
        je NativeExceptionReturn16
%endif
ExceptionReturnFrame:
        add esp, 3 * 4    ;drop return address and errcode
        ; A client-supplied context must never select an inner
        ; privilege
        ; or request a hardware task/VM86 return from this CPL0
        ; gate.
        or byte [esp + 4], 3
        or byte [esp + 16], 3
        and dword [esp + 8], ~24000h
        LLabel ExceptionReturnIret
        iretd


;Hardware interrupts gate for interrupts in 0-20h
;stack frame:
              ;esp   ;if not from 0
              ;ss
              ;eflags
              ;cs
              ;eip
              ;error code(for exceptions)
              ;int/exception number
              ;saved ebp
        DPROC PMHIntHandX

        ; the entry for exceptions without error code
        LLabel ExceptionWOCodeH
ExceptionWOCodeHL:
        push dword [esp]      ;push exception number again
        ; store 0 as error code for common format
        and dword [esp + 4], 0
        ; the entry for exceptions without error code
        LLabel ExceptionWithCodeH
ExceptionWithCodeHL:
ExceptionWithCodeH@84:
        push ebp
%ifdef SWAP
        cmp dword [esp + 4], 0Eh
        jne .noswap
        push ds
        push es
        push ss
        pop ds
        push ss
        pop es
        call SwapCheck
        jc .nosw2
        cmp esp, OffKernelStack - 10 * 4
        jne .inplace
        pop es
        pop ds
        jmp SwapToPL1
.inplace:
        call SwapService
.nosw2: pop es
        pop ds
        jc .noswap
        pop ebp
        add esp, 8
        iretd
.noswap:
%endif
        cmp esp, OffKernelStack - 8 * 4
        jne ExceptionFrom0
ExceptionFromNot0:
        ClientFrameSP 12 + IFrESP, 12 + IFrSS
%ifdef NativeHost
        cmp byte [ss:OffNativeMode], 1
        ja .ordinary
        cmp dword [ss:OffNativeCurrent], 0
        je .ordinary
        test byte [esp + 12 + IFrCS], 2
        jz .ordinary
        push eax
        push edx
        mov eax, [esp + 12]
        mov dx, [ss:eax*8 + OffClientExc + 4]
        cmp dx, Trap3Selector
        jne .system_default
        lea edx, [eax*4 + OffDefaultExcTrap3]
        cmp [ss:eax*8 + OffClientExc], edx
        je .default
        jmp short .client_handler
.system_default:
        cmp dx, [ss:OffNativeThunkSel]
        jne .client_handler
        cmp dword [ss:eax*8 + OffClientExc], NativeFatalStub \
                - NativeInt16
        jne .client_handler
.default:
        pop edx
        pop eax
        jmp NativeDefaultExceptionRaw
.client_handler:
        pop edx
        pop eax
        xor ebp, ebp
        jmp NativeLockedEvent
.ordinary:
%endif
        test byte [esp + (4 * 4)], 2  ;check rpl in return CS
        jz FatalExc
        push es
        push edi
        push esi
        push ds
        push ss
        pop ds
        mov esi, OffKernelStack - 4
        les edi, [esi - 4]  ;load client ss:esp
        sub edi, 4 + 20
        std
%rep 6
        movsd      ;move exception frame to the client stack
%endrep
        cld
        ; store to the client stack
        mov dword [es:edi], Trap3Selector
        sub edi, 4                    ;return address
        mov dword [es:edi], OffRetFromExcTrap3
        pop ds
        pop esi
        push es
        push edi
        ; Exception number * 4
        imul edi, [esp + (4 * 4) + 4], 8
        push dword [ss:edi + OffClientExc + 4]
        push dword [ss:edi + OffClientExc]
        ; restore original es:edi from kernel stack
        les edi, [esp + (4 * 4)]
        ; switch to client excepyion handler
        retf
ExceptionFrom0: ;XXX
FatalExc:
        cmp byte [esp + 4], 1
        _ifnot jne
%assign F 12
          and dword [esp + F + 1 + IFrFlags], ~(1)      ;clear TF
          pop ebp
          add esp, 8
          iretd
        _endif
FatalExc1:
%assign F 16
        ;Log
        ;hlt
        push dword [esp + 4]  ;exception number
        push dword [esp + F + IFrCS]
        push dword [esp + F + 4 + IFrSS]
        push es
        push ds

        push ss
        pop ds
        push ss
        pop es

        push dword [esp + F + 16 + IFrEIP]
        pushfd
        push ebp
        mov ebp, [esp + F + 28 + IFrESP]
        push ebp
        push edi
        push esi
        push edx
        push ecx
        push ebx
        push eax

        ;Log
%ifdef Release
        mov byte [OffHasExitMessage], 1
        RRT 1
        mov edi, OffRStackStart + 4
        RRT
%else
        mov edi, 0B8000h
%endif
        push 4
        pop ecx
        lea esi, [esp + 40]
        cld
        _do
        lodsd
        and eax, 1F8h
        push dword [eax + OffLDT]
        push dword [eax + OffLDT + 4]
        push 8
        call PrintNX
        push 8
        call PrintNX
        _enddo loop
        mov ax, 0D0Ah
        stosw
        mov cl, 8               ;the preceding LOOP left ECX zero
        _do
        push 8
        call PrintNX
        _enddo loop
        mov ax, 0D0Ah
        stosw
        mov cl, 2
        _do
        push 8
        call PrintNX
        _enddo loop
        mov cl, 5
        _do
        push 4
        call PrintNX
        _enddo loop
        ;mov  cl, 8
        ;sub  esp, 12
%ifndef Release
        push dword [OffExtraDW]
        push 8
        call PrintNX
%endif
        ;IFNDEF Release
        ;hlt
        ;ENDIF
        mov al, '$'
        stosb
        ;mov al, 20h
        ;out 20h, al
        ;out 0A0h, al
L098:
%ifndef Release
        mov byte [OffPrintToMem], 0
%endif
        ;Log
%ifdef NativeHost
        ; a live client dies alone and the root prints the
        ; dump; a fault while its exit runs (NC_Dying) takes
        ; the old exit
        mov eax, [OffNativeCurrent]
        test eax, eax
        jz .exit
        cmp byte [eax + NC_Dying], 0
        je NativeFatalClient
.exit:
%endif
        mov bx, ROffInt214C
        mov esp, ROffExitStackEnd - NExitPages * 4 - TSFrameSize
        RRT
        jmp SimpleSwitchToVM

        LLabel Exception0DHandler
        cmp esp, OffKernelStack - 6 * 4
        je near InterruptH@84
%ifdef NativeHost
        call NativeSoftwareGP
%endif
%assign F 8
        ; test [esp+F].IFrCS, 2         ;exception from
        ; kernel(CPL < 2)?
        ;jz   @@ExceptionWithCodeH
        cmp dword [esp + 4], 0
        jnz .plain
        shr byte [ss:OffException0DFlag], 1
        _ifnot jc
          mov byte [ss:OffException0DFlag], 1
          mov esp, [ss:OffException0DStack]
.plain:   jmp ExceptionWithCodeH@84
        _endif
        mov [ss:OffException0DStack], esp
        pushad
        push ds
%assign F 8 + 36
        lds esi, [esp + F + IFrEIP]             ;cs:eip
        ; Do not let the decoder's own memory access fault on a
        ; valid client #GP at the end of its code segment.
        lsl eax, word [esp + F + IFrCS]
        jnz ToCommonTrap@84
        cmp esi, eax
        ja ToCommonTrap@84
        push 1
        pop ecx                 ;instruction length
        cmp byte [esi], 0F4h    ;HLT: wakes up at once
        je ClientCRDone@84
        cmp byte [esi], 0Fh
        jne ToCommonTrap@84
        sub eax, 2
        jc ToCommonTrap@84
        cmp esi, eax
        ja ToCommonTrap@84
        mov al, [esi + 1]
        sub al, 20h
        test al, ~2
        jnz ToCommonTrap@84
        mov cl, 3
        ; EBX - control register, EDX - PUSHAD slot of the other
        movzx ebx, byte [esi + 2]
        mov edx, ebx
        shr ebx, 3
        and ebx, 7
        not edx
        and edx, 7
        cmp dl, 3               ;ESP is the client's, not here
        je ToCommonTrap@84
        cmp bl, 4
        jne .known
        ; VME, DE, PSE, TSC, MSR or PAE: CR4 exists
        test byte [ss:OffCPUFlags], 7Eh
        RRT 1
        jz ToCommonTrap@84
.known: test al, al
        jz ReadClientCR@84
        ; CR4 writes have no effect: the host has set its bits
        cmp bl, 4
        je ClientCRDone@84
        test ebx, ebx
        jnz ToCommonTrap@84
        mov eax, cr0
        xor eax, [esp + 4 + edx*4]
        test eax, ~0Eh           ;only MP/EM/TS may change
        jnz ToCommonTrap@84
        mov eax, [esp + 4 + edx*4]
        mov cr0, eax
        mov [ss:OffPMCR0], eax
        RRT
        jmp short ClientCRDone@84
ReadClientCR@84:
        mov eax, cr0
        test ebx, ebx
        jz .store
        mov eax, cr2
        cmp bl, 2
        je .store
        cmp bl, 4
        jne ToCommonTrap@84
        mov eax, cr4
.store: mov [esp + 4 + edx*4], eax
ClientCRDone@84:
        add [esp + F + IFrEIP], ecx
        pop ds
        popad
        ; drop exception number and error code
        add esp, 8
        mov byte [ss:OffException0DFlag], 1
        iretd
ToCommonTrap@84:
        pop ds
        popad
        mov byte [ss:OffException0DFlag], 1
        jmp ExceptionWithCodeH@84

        ; the entry for exceptions/interrupts in range 8-F
        LLabel ExceptionOrInterruptH
        cmp esp, OffKernelStack - 6 * 4
        jne ExceptionWithCodeH@84
        ; the entry for interrupts
        LLabel InterruptH
InterruptHL:
InterruptH@84:
%ifdef NativeHost
        cmp byte [ss:OffNativeMode], 1
        ja .ordinary
        cmp dword [ss:OffNativeCurrent], 0
        je .ordinary
        test byte [esp + 4 + IFrCS], 2
        jz .ordinary
        ; vector, then synthetic error code
        push dword [esp]
        mov dword [esp + 4], 0
        push ebp
        mov ebp, 1
        ClientFrameSP 12 + IFrESP, 12 + IFrSS
        jmp NativeLockedEvent
.ordinary:
%endif
        push ebp
;hardware interrupts from PL0 not allowed
InterruptFromNot0:
        push eax
%assign F 12 ;eax, ebp, int number
        ClientFrameSP F + IFrESP, F + IFrSS
        mov eax, [esp + F + IFrCS]    ;
        test al, 10b
        ;IFNDEF Release
        ;$ifnot jnz
        ;  pop eax eax eax
        ;  push 12
        ;  call RegDump
        ;  mov ecx, 1000000000
        ;  loop $
          ;cli
          ;jmp $
        ;  jmp @@ExceptionWithCodeH
        ;$endif
        ;ENDIF
        ; Interrupt from PL1, not from 2 or 3
        jz HIntFrom01@84
        push ds
%assign F F + 4 ;shift of interrupt frame
          sub dword [esp + F + IFrESP], 12
          mov ebp, eax
          lds eax, [esp + F + IFrESP]  ;client ss
          mov [eax + IFrCS], ebp            ;client cs
          mov ebp, [esp + F + IFrEIP]            ;
        mov [eax + IFrEIP], ebp         ;
        mov ebp, [esp + F + IFrFlags] ;
        mov [eax + 8], ebp       ;
        and ebp, ~(4300h)        ;clear  IF and TF and NT
        push ds  ;[esp+F].IFrSS    ;
        push eax                   ;push .IFrESP,
        push ebp                          ;eflags
        movzx ebp, byte [esp + 24]      ;load interrup number
        shl ebp, 3
        push dword [ebp + OffClientIDT + 4]
        push dword [ebp + OffClientIDT]
        mov ebp, [esp + 28]
        mov eax, [esp + 24]
        mov ds, [esp + 20]
        iretd

;interrupt from level 1
HIntFrom01@84:
; ----------------- save all registers in kernel stack
; ---------------------
        ;Log
        mov ebp, OffKernelStack
        mov esp, [ebp - 8]         ;get esp for level 1
                      ; exceptions & interrupts not allowed there
                      ; !
        ; eflags for interrupted server code
        mov eax, [ebp - 12]
        push eax
        push dword [ebp - 20]  ;eip,
        push edi
        push esi
        push dword [ebp - 28] ;ebp from stack
        push ebx
        push edx
        push ecx
        push dword [ebp - 32] ;eax from stack

        push ds        ;because stack0 is dropped
        push es        ;because stack0 is dropped
        push fs        ;because stack0 is dropped
        push gs        ;because stack0 is dropped
                                ; push cs not needed, cs ==
                                ; Code1Selector
        movzx ecx, byte [ebp - 24] ;get interrupt number
        mov ebp, [ss:OffTSS + TSS_ESP1]
        push ebp           ;save stack1 frame
        ;cmp  esp, XXX     ;test for stack overflow
        ;jb   KernelStack1Overflow
; --------------------------- jmp to client vector
; --------------------------
        ; IFBitMask;return to client with server flags and IF=0
        and ah, ~(43h)
        ; new frame started from there
        mov [ss:OffTSS + TSS_ESP1], esp
%ifdef NativeHost
          cmp byte [ss:OffNativeMode], 1
          ja .ordinary_stack
          cmp dword [ss:OffNativeCurrent], 0
          je .ordinary_stack
          push edx
          mov ebx, [ebp - 8]
          mov edx, [ebp - 4]
          call NativePickLockedStack
          pop edx
          jmp short .stack_ready
.ordinary_stack:
%endif
          lds ebx, [ebp - 8]          ;client ss:esp
%ifdef NativeHost
.stack_ready:
%endif
%ifdef NativeHost
          cmp byte [ss:OffNativeMode], 0
          jne .wide_trampoline
          cmp dword [ss:OffNativeCurrent], 0
          je .wide_trampoline
          sub ebx, 6
          mov word [ebx], OffIret2KernelAsincTrap3
          mov word [ebx + 2], Trap3Selector
          mov [ebx + 4], ax
          jmp short .trampoline_done
.wide_trampoline:
%endif
          sub ebx, 12
          mov dword [ebx], OffIret2KernelAsincTrap3
%ifdef NativeHost
.trampoline_done:
%endif ;address of trap
        ;Log
        push ds          ;new client ss
        push ebx         ;new client esp
        push eax         ;new client eflags
%ifdef NativeHost
        cmp byte [ss:OffNativeMode], 0
        jne .wide_frame
        cmp dword [ss:OffNativeCurrent], 0
        jne .frame_ready
.wide_frame:
%endif
        mov [ebx + 8], eax
        mov dword [ebx + 4], Trap3Selector
%ifdef NativeHost
.frame_ready:
%endif
%ifdef NativeHost
        cmp dword [ss:OffNativeCurrent], 0
        jne .active_vector
        push Trap3Selector
        lea ebp, [ecx*4 + OffDefIntTrap3]
        push ebp
        iretd
.active_vector:
%endif
        push dword [ss:ecx*8 + OffClientIDT + 4]
        push dword [ss:ecx*8 + OffClientIDT]
        iretd

;PL1 handler
;return to interrupted by hardware int place of server PL1 code
        DPROC Iret2KernelAsincTrapH
        cli
        ;Log
        add esp, 16         ;drop call gate stack frame
        ; restore level 1 stack pointer in the TSS
        pop dword [ss:OffTSS + TSS_ESP1]
        pop gs
        pop fs
        pop es
        pop ds
        pop eax
        pop ecx
        pop edx
        pop ebx
        pop ebp
        pop esi
        pop edi
        push dword [esp]         ;push eip again
        ; replace it with CS to complete simple iret frame
        mov dword [esp + 4], Code1Selector
        ;Log
        iretd                   ;from PL1 to PL1



;prepare RM stack and switch to
;rewrite return address to client stack
;save client ss:esp
NormalizeClientStack:
        pushfd
        push edx
        mov edx, [ss:eax + 4]
        lar edx, edx
        test edx, 400000h
        jnz .wide
        mov word [ss:eax + 2], 0
.wide:  pop edx
        popfd
        ret

        DPROC DefIntTrapH
        ClientFrameSP CFrESP, CFrSS
%ifdef NativeHost
        call NativeDefaultFrame
        jc NativeDefaultReturn
        cmp ah, 4Ch
        jne .reflect
        push ebp
        mov ebp, [esp + 4 + CFrEIP]
        cmp byte [ebp + OffFirstTrap3 + 3 - 7], 21h
        pop ebp
        jne .reflect
        jmp NativeClientExit
.reflect:
%endif
DefaultReflect@84:
        push ebx
        push ebp
        pushfd
        cli
        mov ebp, OffPMStack - 4
        RRT
        push eax
%assign F 4 * 4 ;ebx, eax
        ;sub  dword ptr [esp+F].CFrESP, 8
        mov eax, ds
        mov ebx, [esp + F + CFrESP]
        mov ds, [esp + F + CFrSS]
        sub ebx, 8
        mov [ebp + 4 + 4], ds
        push ss
        mov [ebp + 4 + 0], ebx
        mov [ebx + PMI_DS], ax
        mov [ebx + PMI_ES], es
        mov eax, Data1Selector
        mov ebp, [ebx + PMI_EFlags]
        mov [ebx + PMI_FS], fs
        mov [ebx + PMI_GS], gs
        pop ds

%define _rseg eax
%define _rsegw ax
%define _rdisp ebx
%define _rdispw bx
        mov _rseg, dword [OffRMStack + 0]
        RRT
        movzx _rdisp, _rsegw
        shr _rseg, 16
        dec _rdispw
        push _rseg
        sub _rdisp, VMIStruct_size - 1
        shl _rseg, 4
        add _rseg, _rdisp
        add _rdisp, VMI_EAX
%define _cs eax
        mov dword [eax + VMI_ESP], _rdisp
        ;mov  ebx, 0F000h
        xor ebx, ebx
        pop dword [eax + VMI_SS]
        mov [eax + VMI_EndFlags], bp  ;flags to real iret frame
        mov [eax + VMI_DS], ebx
        mov [eax + VMI_ES], ebx
        ; assume call from Trap3 segment
        mov ebp, [esp + F + CFrEIP]
        mov [eax + VMI_FS], ebx
        mov [eax + VMI_GS], ebx
        db 0C7h, 40h, VMI_EndIP
        dw RMIretSwitchCode, DGROUP16

        ; load redirected int number
        movzx ebx, byte [ebp + OffFirstTrap3 + OffDefIntTrap3 \
                + 3 - 7]
        bt dword [OffRIntFlags], ebx
        _ifnot jc
        ; CS:IP from current real mode vector
        mov ebx, [ebx*4]
        _else jmp
        ; CS:IP from saved real vector
        mov ebx, [ebx*4 + OffSavedRealVectors]
        _endif
        mov [eax + VMI_IP], ebx
        ; write eax for restoring after mode switch
        pop dword [eax + VMI_EAX]
        pop ebx
        ; clear IF and TF and NT for initial flags
        and bh, ~(43h)
        pop ebp
        mov [eax + VMI_Flags], bx ;write flags for restoring
        pop ebx
SwitcherToVM:
        VCPICallTrap

        DPROC PMSaveStateTrapH
        push esi
        push edi
        push ds
        push es
        pushfd
        cli
%ifdef NativeHost
        cmp byte [ss:OffNativeMode], 0
        jne .wide_pointer
        movzx edi, di
.wide_pointer:
%endif
        mov esi, OffRMStack
        RRT
        cmp al, 0
        cld
        push ss
        _ifnot jne
          pop ds
        _else jmp
          xchg esi, edi
          push es
          pop ds
          pop es
        _endif
        movsd
        movsd
        movsd
%ifdef NativeHost
        movsd
        call NativeRestoreAlias
%endif
        popfd
        pop es
        pop ds
        pop edi
        pop esi
        retf


        DPROC PMRawSwitchTrapH
        ClientFrameSP CFrESP, CFrSS
        movzx eax, ax
        push ebp
        pushfd
        cli
        mov ebp, OffPMStack
        RRT
        push eax
%assign F 12
        mov eax, [esp + F + CFrESP]
        mov [ebp], eax
        mov eax, [esp + F + CFrSS]
        mov [ebp + 4], eax
        movzx ecx, cx
        movzx edx, dx
        push edx           ;RM ss
        shl edx, 4
        movzx eax, bx      ;esp
        dec ax
        sub bx, 10
        sub ax, VMIShortStruct_size - 1
        ;jc RStackOverflow
        add eax, edx
        mov ebp, eax
        pop dword [ebp + VMI_SS]
        pop dword [ebp + VMI_DS]
        pop edx                 ;init flags
        mov [ebp + VMI_Flags], dx
        mov [ebp + VMI_CS], si
        mov [ebp + VMI_IP], di
        mov [ebp + VMI_ESP], ebx
        mov [ebp + VMI_ES], ecx
        ; EAX must retain the switch-frame address
        xor edx, edx
        mov [ebp + VMI_FS], edx
        mov [ebp + VMI_GS], edx
        pop ebp
        VCPICallTrap

        DPROC VCPICallHandler
        pushfd
        and byte [esp + 1], ~(40h)    ;clear NT in current eflags
        popfd
        mov esp, eax
        mov eax, Data0Selector
        mov ds, eax
        db PushWCode
        dw DGROUP16, 0
        mov eax, [OffRMCR0]
        RRT
        mov cr0, eax
        mov eax, 0DE0Ch
        db PushWCode
        dd pop_eax_iret
        ; mark current TSS as FREE
        mov byte [OffGDT + TSSSelector + 5], 80h + SS_FREE_TSS3
        call far [OffVCPICall]

        DPROC VCPITrapHandler
        cmp ah, 0Bh
        je near DebugService
%ifndef Release
        ;cmp  al, 5
        ;$ifnot jne
        ;  push edx
        ;  shr  edx, 12
        ;  btr  APages, edx
        ;  pop  edx
        ;  jnc  @@Err
        ;$endif
%endif
        ;cmp  al, 4
        ;pushfd
        call far [OffVCPICall]
        ;popfd
%ifndef Release
        ;$ifnot jne
        ;  push edx
        ;  shr  edx, 12
        ;  bts  APages, edx
        ;  pop  edx
        ;  jc  @@Err
        ;$endif
%endif
        retf

        ; Interrupts are disabled on entry. MOV DR uses a
        ; stack-local
        ; instruction, following the existing MOV CR emulation
        ; convention.
DebugService:
        pushad
        mov edi, [OffDebugUsed]
        test al, al
        jnz DebugHandle
        mov ebp, ebx
        shl ebp, 16
        mov bp, cx
        movzx eax, dl
        dec eax
        cmp al, 3
        ja DebugValue
        cmp al, 2
        je DebugValue
        test ebp, eax
        jnz DebugValue
        cmp dh, 2
        ja DebugValue
        test dh, dh
        jnz .type
        test eax, eax
        jnz DebugValue
.type:  mov esi, dr7
        xor ecx, ecx
.slot:  bt edi, ecx
        jc .next
        mov eax, esi
        push ecx
        shl ecx, 1
        shr eax, cl
        pop ecx
        test al, 3
        jz .found
.next:  inc ecx
        cmp ecx, 4
        jb .slot
        mov al, 16h
        jmp DebugError
.found: cmp byte [OffDebugSaved], 0
        jne .saved
        mov eax, dr0
        mov [OffSavedDebug], eax
        mov eax, dr1
        mov [OffSavedDebug + 4], eax
        mov eax, dr2
        mov [OffSavedDebug + 8], eax
        mov eax, dr3
        mov [OffSavedDebug + 12], eax
        mov eax, dr6
        mov [OffSavedDebug + 16], eax
        mov [OffSavedDebug + 20], esi
        mov byte [OffDebugSaved], 1
.saved: bts [OffDebugUsed], ecx
        mov [esp + PA_EBX], cx
        mov eax, dr6
        btr eax, ecx
        mov dr6, eax
        mov eax, ebp
        lea ebx, [ecx*4 + OffDebugMoves]
        call ebx
        movzx eax, dl
        dec eax
        shl eax, 2
        movzx ebx, dh
        cmp bl, 2
        jne .encoded
        inc ebx               ;hardware RW=3 means read/write
.encoded:
        or eax, ebx
        mov ebx, 0fh
        shl ecx, 2
        add ecx, 16
        shl ebx, cl
        not ebx
        and esi, ebx
        shl eax, cl
        or esi, eax
        sub ecx, 16
        shr ecx, 1
        ; global enable survives VCPI task switches
        mov eax, 2
        shl eax, cl
        or esi, eax
        ; reserved one + exact data traps on 386 (LE/GE)
        or esi, 700h
        mov dr7, esi
        jmp short DebugOK
        ; 4 bytes each
        LLabel DebugMoves
        mov dr0, eax
        ret
        mov dr1, eax
        ret
        mov dr2, eax
        ret
        mov dr3, eax
        ret
DebugHandle:
        movzx ecx, bx
        cmp ecx, 4
        jae DebugInvalid
        bt edi, ecx
        jnc DebugInvalid
        cmp al, 2
        jne .change
        mov eax, dr6
        bt eax, ecx
        setc al
        movzx eax, al
        mov [esp + PA_EAX], ax
        jmp short DebugOK
.change:
        cmp al, 1
        jne .reset
        btr [OffDebugUsed], ecx
        mov eax, 3
        shl ecx, 1
        shl eax, cl
        not eax
        mov ebx, dr7
        and ebx, eax
        mov dr7, ebx
        shr ecx, 1
.reset: mov eax, dr6
        btr eax, ecx
        mov dr6, eax
DebugOK:
        popad
        clc
        retf
DebugInvalid:
        mov al, 23h
        jmp short DebugError
DebugValue:
        mov al, 21h
DebugError:
        mov ah, 80h
        mov [esp + PA_EAX], ax
        popad
        stc
        retf

RestoreDebug:
        cmp byte [OffDebugSaved], 0
        je .done
        xor eax, eax
        mov dr7, eax
        mov eax, [OffSavedDebug]
        mov dr0, eax
        mov eax, [OffSavedDebug + 4]
        mov dr1, eax
        mov eax, [OffSavedDebug + 8]
        mov dr2, eax
        mov eax, [OffSavedDebug + 12]
        mov dr3, eax
        mov eax, [OffSavedDebug + 16]
        mov dr6, eax
        mov eax, [OffSavedDebug + 20]
        mov dr7, eax
.done:  ret

        DPROC LoadLDTHandler
        lldt bp
        retf

        DPROC InvalidateTLBHandler
        push eax
        mov eax, [OffSwitchTableCR3]
        RRT
        mov cr3, eax
        pop eax
        retf


        DPROC ExitDPMIHost
;Entry for PL0, switches to PL1
        LLabel TerminateHandler
        call RestoreDebug
        push Data1Selector
        pop ds
        push ds
        pop es
        push ds
        push dword [OffTSS + TSS_ESP1]
        push Code1Selector
        push OffTerminateHandler1
        retf
        LLabel TerminateHandler1
%ifdef NativeHost
        ; No client remains. Reuse the kernel dummy only during
        ; final
        ; cleanup, after its separately allocated root anchor can
        ; be freed.
        or byte [OffPage2 + (((OffKernelStack - 1) & ~0FFFh) \
                - KernelBase) / 1024], 4
        InvalidateTLB
%endif
        push Data3Selector     ;save sp for interrup handler
        push OffUserStackEnd
        db 0C7h, 05h
        dd OffRMStack
        RRT
        ; mov RealStack, dgroup16<<16+ROffExitStackEnd
        dw ROffExitStackEnd - TSFrameSize
        dw DGROUP16
; -------------------restore all RM vectors hooked by server
; --------------------
; and RM vectors hooked by client
        xor ecx, ecx
        mov edi, ecx
        dec cl        ;mov ecx, 0FFh
        mov ebx, OffDefIntTrap3 + 4 * 255
        mov esi, OffClientIDT
        _do
        mov dword [esi + ecx*8 + 4], Trap3Selector
        mov [esi + ecx*8], ebx
        btr dword [OffRIntFlags], ecx
        cmp ecx, 2Fh
        jbe AbsSet@105
        bt dword [OffPassupIntMap], ecx
        _ifnot jnc
AbsSet@105:
          mov eax, [ecx*4 + OffSavedRealVectors]
          mov [edi + ecx*4], eax
        _endif
        sub ebx, 4
        dec ecx
        _enddo jns

;free all pages, allocated by DPMI 800h
        mov ebx, [OffRootMCB + MCB_StartOffset]
        mov edx, 3FFh
        call FreeHMPages
        call CleanMemVector
        movzx eax, word [OffLDTLimit]
        add eax, OffLDT + 1
        sub eax, (OffLastInit + 0FFFh) & ~0FFFh
        _ifnot jbe
          push eax
          push (OffLastInit + 0FFFh) & ~0FFFh
          push 0
          call FreePages
        _endif
        call ReturnFreePool
;only for PL0
        mov esp, ROffExitStackEnd - NExitPages * 4 - TSFrameSize
        RRT
        cld
        mov esi, OffPage2
        mov edi, esp
        xor ecx, ecx
        mov cl, NExitPages
        mov ebp, esp
        rep movsd            ;move
        mov cl, NExitPages
        mov bx, TerminateRHandler2

;entry: esp - VM stack, ebx - VM start ip
SimpleSwitchToVM:
        db 0B8h         ;mov eax, DGROUP16
        dw DGROUP16, 0
        pushfw
        push ax
        push bx
        sub esp, 6
        push eax  ;fs gs es ds ss
        push eax  ;fs gs es ds ss
        push eax  ;fs gs es ds ss
        push eax  ;fs gs es ds ss
        push eax  ;fs gs es ds ss
        ; esp
        push (ROffExitStackEnd - NExitPages * 4 - TSFrameSize \
                - 10)
        push eax                   ;skip eflags
        mov eax, esp
        jmp SwitcherToVM


%ifndef Release
        DPROC PrintByteP
        cmp byte [cs:OffPrintToMem], 0
        _ifnot je
          stosb
        _else jmp
          mov ah, 2Fh
          stosw
        _endif
        ret
%endif

%macro PrintByte 0
%ifdef Release
        ; release diagnostics always use the RM buffer
        stosb
%else
        call PrintByteP
%endif
%endmacro
%macro CloseSeg 1
        segment %1
        %assign _csz zcat2(SegSize,%1)
%if _csz - ($ - $$) >= 0
        times _csz - ($ - $$) db 0
%else
%assign _used ($ - $$)
%error segment %1 uses _used bytes; budget _csz
%endif
%endmacro

;Digit, n
        DPROC PrintNX
        push eax
        push ecx
        pushfd
        cld
;@@Digit EQU DWORD PTR ss:[esp+12].8
;@@N     EQU DWORD PTR ss:[esp+12].4
        ;mov ax, 2F00h+' '
        mov al, ' '
        PrintByte
        ;stosw
        mov eax, [esp + 12 + 8]
        mov cl, 8
        sub cl, [esp + 12 + 4]
        shl cl, 2
        rol eax, cl
        mov ecx, [esp + 12 + 4]
        _do
        rol eax, 4
        push eax
        and al, 1111b
        add al, '0'
        cmp al, '9'
        _ifnot jbe
        add al, 'A' - '9' - 1
        _endif
        ;mov ah, 2Fh
        PrintByte
        ;stosw
        pop eax
        _enddo loop
        popfd
        pop ecx
        pop eax
        ret 8


%include "prothan2.asm"
