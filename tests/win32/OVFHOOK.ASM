; Test hook: resident INT 21h filter. On an EXEC it clears the
; guard word 0A55Ah found below SP (the bottom of the 256-byte
; stack of NativeRootExec; other callers have none), then
; chains to the old handler.
bits 16
org 100h
start:
        mov ax, 3521h
        int 21h
        mov [old], bx
        mov [old + 2], es
        mov dx, hook
        mov ax, 2521h
        int 21h
        mov dx, (resident - start + 100h + 15) / 16
        mov ax, 3100h
        int 21h
old:    dd 0
hook:
        cmp ax, 4B00h
        jne chain
        push bx
        push cx
        mov bx, sp
        mov cx, 130
.scan:  sub bx, 2
        cmp word [ss:bx], 0A55Ah
        loopne .scan
        jne .no
        mov word [ss:bx], 0
.no:    pop cx
        pop bx
chain:  jmp far [cs:old]
resident:
