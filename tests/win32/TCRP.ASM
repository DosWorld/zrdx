; This file is part of the ZRDX OSE project
; (C) 2026, Viacheslav Komenda
;
; DOS test helper: sets CR4.PAE (argument P) or PAE, SMEP and
; SMAP (argument S) in real mode, as a BIOS may leave it. The
; host must clear them at its start (TESTFPU.PY).

        org 100h
        cpu 686
        mov al, [82h]
        mov ebx, 20h
        cmp al, 'S'
        jne .set
        mov ebx, 300020h
.set:   mov eax, cr4
        or eax, ebx
        mov cr4, eax
        int 20h
