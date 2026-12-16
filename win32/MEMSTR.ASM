; This file is part of the ZRDX OSE project
; (C) 2026, Viacheslav Komenda
;
; Shared 32-bit memory and string primitives (cdecl & WINAPI)
; for KERNEL32.DLL, MSVCRT.DLL, UCRTBASE.DLL, and NTDLL.DLL.

bits 32

section .text

global _memcpy, _crt_copy, _w32_copy
global _memmove
global _memset, _w32_zero
global _memcmp, _memchr
global _strlen, _strcpy, _strncpy, _strcat
global _strcmp, _strncmp, _strchr, _strrchr
global _wcslen, _wcscpy, _wcschr
global _RtlMoveMemory@12, _RtlFillMemory@12, _RtlZeroMemory@8
global _lstrlenA@4, _lstrlenW@4
global _lstrcpyA@8, _lstrcpyW@8, _lstrcatA@8, _lstrcmpA@8

; void *__cdecl memcpy(void *dst, const void *src, DWORD n)
_memcpy:
_crt_copy:
_w32_copy:
        push edi
        push esi
        mov edi, [esp + 12]             ; dst
        mov esi, [esp + 16]             ; src
        mov ecx, [esp + 20]             ; n
        mov eax, edi                    ; return dst
        cld
        cmp ecx, 8
        jb .tail
        mov edx, edi
        neg edx
        ; leading bytes to align EDI to 4
        and edx, 3
        jz .aligned
        sub ecx, edx
        xchg ecx, edx
        rep movsb
        mov ecx, edx
.aligned:
        mov edx, ecx
        shr ecx, 2
        rep movsd
        mov ecx, edx
        and ecx, 3
.tail:
        rep movsb
        pop esi
        pop edi
        ret

; void *__cdecl memmove(void *dst, const void *src, DWORD n)
_memmove:
        mov eax, [esp + 4]              ; dst
        mov edx, [esp + 8]              ; src
        mov ecx, [esp + 12]             ; n
        test ecx, ecx
        jz .ret_dst
        cmp eax, edx
        je .ret_dst
        jb _memcpy
        ; unsigned dst - src (> 0)
        sub eax, edx
        cmp eax, ecx
        jae _memcpy
        push edi
        push esi
        mov edi, [esp + 12]             ; dst
        mov esi, [esp + 16]             ; src
        mov eax, edi                    ; return dst
        lea esi, [esi + ecx - 1]
        lea edi, [edi + ecx - 1]
        std
        cmp ecx, 8
        jb .b_tail
        lea edx, [edi + 1]
        ; trailing bytes to align (EDI + 1) to 4
        and edx, 3
        jz .b_aligned
        sub ecx, edx
        xchg ecx, edx
        rep movsb
        mov ecx, edx
.b_aligned:
        sub esi, 3
        sub edi, 3
        mov edx, ecx
        shr ecx, 2
        rep movsd
        add esi, 3
        add edi, 3
        mov ecx, edx
        and ecx, 3
.b_tail:
        rep movsb
        cld
        pop esi
        pop edi
.ret_dst:
        cld
        ret

; void __cdecl w32_zero(void *dst, DWORD n)
_w32_zero:
        push edi
        mov edi, [esp + 8]              ; dst
        mov ecx, [esp + 12]             ; n
        xor eax, eax
        jmp memset_common

; void *__cdecl memset(void *dst, int c, DWORD n)
_memset:
        push edi
        mov edi, [esp + 8]              ; dst
        movzx eax, byte [esp + 12]      ; (unsigned char)c
        mov ecx, [esp + 16]             ; n
        imul eax, eax, 01010101h
memset_common:
        push edi                        ; save dst for return
        cld
        cmp ecx, 8
        jb .tail
        mov edx, edi
        neg edx
        and edx, 3
        jz .aligned
        sub ecx, edx
        xchg ecx, edx
        rep stosb
        mov ecx, edx
.aligned:
        mov edx, ecx
        shr ecx, 2
        rep stosd
        mov ecx, edx
        and ecx, 3
.tail:
        rep stosb
        pop eax                         ; original dst
        pop edi
        ret

; int __cdecl memcmp(const void *a, const void *b, DWORD n)
_memcmp:
        push edi
        push esi
        mov esi, [esp + 12]             ; a
        mov edi, [esp + 16]             ; b
        mov ecx, [esp + 20]             ; n
        cld
        xor eax, eax
        test ecx, ecx
        jz .done
        mov edx, ecx
        shr ecx, 2
        jz .tail
        repe cmpsd
        jne .dw_diff
.tail:
        mov ecx, edx
        and ecx, 3
        jz .done
.byte_cmp:
        repe cmpsb
        je .done
        sbb eax, eax
        or eax, 1
.done:
        pop esi
        pop edi
        ret
.dw_diff:
        sub esi, 4
        sub edi, 4
        mov ecx, 4
        jmp .byte_cmp

; void *__cdecl memchr(const void *s, int c, DWORD n)
_memchr:
        push edi
        mov edi, [esp + 8]              ; s
        mov eax, [esp + 12]             ; c
        mov ecx, [esp + 16]             ; n
        cld
        test ecx, ecx
        jz .notfound
        repne scasb
        jne .notfound
        lea eax, [edi - 1]
        pop edi
        ret
.notfound:
        xor eax, eax
        pop edi
        ret

; DWORD __cdecl strlen(const char *s)
_strlen:
        push edi
        mov edi, [esp + 8]              ; s
        cld
        xor eax, eax
        mov ecx, -1
        repne scasb
        not ecx
        lea eax, [ecx - 1]
        pop edi
        ret

; char *__cdecl strcpy(char *dst, const char *src)
_strcpy:
        push edi
        push esi
        mov esi, [esp + 16]             ; src
        mov edi, esi
        cld
        xor eax, eax
        mov ecx, -1
        repne scasb
        not ecx                         ; len + 1
        mov edi, [esp + 12]             ; dst
        mov eax, edi                    ; return dst
        mov edx, ecx
        shr ecx, 2
        rep movsd
        mov ecx, edx
        and ecx, 3
        rep movsb
        pop esi
        pop edi
        ret

; char *__cdecl strncpy(char *dst, const char *src, DWORD n)
_strncpy:
        push edi
        push esi
        push ebx
        mov edi, [esp + 20]             ; src
        mov esi, edi
        mov ecx, [esp + 24]             ; n
        mov eax, [esp + 16]             ; dst
        cld
        test ecx, ecx
        jz .done
        mov ebx, ecx                    ; n
        xor eax, eax
        ; ecx = pad_len, ebx - ecx = copy_len
        repne scasb
        mov edx, ecx                    ; pad_len
        sub ebx, ecx                    ; copy_len
        mov edi, [esp + 16]             ; dst
        mov eax, edi                    ; return dst
        mov ecx, ebx
        shr ecx, 2
        rep movsd
        mov ecx, ebx
        and ecx, 3
        rep movsb
        mov ecx, edx                    ; pad_len
        test ecx, ecx
        jz .done
        xor eax, eax
        shr ecx, 2
        rep stosd
        mov ecx, edx
        and ecx, 3
        rep stosb
        mov eax, [esp + 16]             ; return dst
.done:
        pop ebx
        pop esi
        pop edi
        ret

; char *__cdecl strcat(char *dst, const char *src)
_strcat:
        push edi
        push esi
        mov edi, [esp + 12]             ; dst
        cld
        xor eax, eax
        mov ecx, -1
        repne scasb
        lea edx, [edi - 1]              ; end of dst
        mov esi, [esp + 16]             ; src
        mov edi, esi
        mov ecx, -1
        repne scasb
        not ecx                         ; len(src) + 1
        mov edi, edx
        mov edx, ecx
        shr ecx, 2
        rep movsd
        mov ecx, edx
        and ecx, 3
        rep movsb
        mov eax, [esp + 12]             ; return dst
        pop esi
        pop edi
        ret

; int __cdecl strcmp(const char *a, const char *b)
_strcmp:
        push edi
        push esi
        mov esi, [esp + 12]             ; a
        mov edi, [esp + 16]             ; b
        cld
.loop:
        mov al, [esi]
        mov dl, [edi]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq

        mov al, [esi + 1]
        mov dl, [edi + 1]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq

        mov al, [esi + 2]
        mov dl, [edi + 2]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq

        mov al, [esi + 3]
        mov dl, [edi + 3]
        cmp al, dl
        jne .diff
        add esi, 4
        add edi, 4
        test al, al
        jnz .loop
.eq:
        xor eax, eax
        pop esi
        pop edi
        ret
.diff:
        sbb eax, eax
        or eax, 1
        pop esi
        pop edi
        ret

; int __cdecl strncmp(const char *a, const char *b, DWORD n)
_strncmp:
        push edi
        push esi
        mov esi, [esp + 12]             ; a
        mov edi, [esp + 16]             ; b
        mov ecx, [esp + 20]             ; n
        cld
        cmp ecx, 4
        jb .tail
.loop4:
        mov al, [esi]
        mov dl, [edi]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq

        mov al, [esi + 1]
        mov dl, [edi + 1]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq

        mov al, [esi + 2]
        mov dl, [edi + 2]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq

        mov al, [esi + 3]
        mov dl, [edi + 3]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq

        add esi, 4
        add edi, 4
        sub ecx, 4
        cmp ecx, 4
        jae .loop4
.tail:
        test ecx, ecx
        jz .eq
.loop1:
        mov al, [esi]
        mov dl, [edi]
        cmp al, dl
        jne .diff
        test al, al
        jz .eq
        inc esi
        inc edi
        dec ecx
        jnz .loop1
.eq:
        xor eax, eax
        pop esi
        pop edi
        ret
.diff:
        sbb eax, eax
        or eax, 1
        pop esi
        pop edi
        ret

; char *__cdecl strchr(const char *s, int c)
_strchr:
        mov eax, [esp + 4]              ; s
        mov dl, [esp + 8]               ; (byte)c
        cld
.loop:
        mov cl, [eax]
        cmp cl, dl
        je .found
        test cl, cl
        jz .notfound
        inc eax

        mov cl, [eax]
        cmp cl, dl
        je .found
        test cl, cl
        jz .notfound
        inc eax

        mov cl, [eax]
        cmp cl, dl
        je .found
        test cl, cl
        jz .notfound
        inc eax

        mov cl, [eax]
        cmp cl, dl
        je .found
        test cl, cl
        jz .notfound
        inc eax
        jmp .loop
.notfound:
        xor eax, eax
.found:
        ret

; char *__cdecl strrchr(const char *s, int c)
_strrchr:
        push edi
        mov edi, [esp + 8]              ; s
        cld
        xor eax, eax
        mov ecx, -1
        repne scasb
        not ecx                         ; len + 1
        dec edi                         ; point at NUL
        std
        mov al, [esp + 12]              ; target byte
        repne scasb
        cld
        jne .notfound
        lea eax, [edi + 1]
        pop edi
        ret
.notfound:
        xor eax, eax
        pop edi
        ret

; DWORD __cdecl wcslen(const WORD *s)
_wcslen:
        push edi
        mov edi, [esp + 8]              ; s
        cld
        xor eax, eax
        mov ecx, -1
        repne scasw
        not ecx
        lea eax, [ecx - 1]
        pop edi
        ret

; WORD *__cdecl wcscpy(WORD *dst, const WORD *src)
_wcscpy:
        push edi
        push esi
        mov esi, [esp + 16]             ; src
        mov edi, esi
        cld
        xor eax, eax
        mov ecx, -1
        repne scasw
        not ecx                         ; wlen + 1 (words)
        mov edi, [esp + 12]             ; dst
        mov eax, edi                    ; return dst
        mov edx, ecx
        shr ecx, 1
        rep movsd
        mov ecx, edx
        and ecx, 1
        rep movsw
        pop esi
        pop edi
        ret

; WORD *__cdecl wcschr(const WORD *s, WORD c)
_wcschr:
        push edi
        mov edi, [esp + 8]              ; s
        cld
        xor eax, eax
        mov ecx, -1
        repne scasw
        not ecx                         ; wlen + 1
        mov edi, [esp + 8]              ; s
        mov ax, [esp + 12]              ; (WORD)c
        repne scasw
        jne .notfound
        lea eax, [edi - 2]
        pop edi
        ret
.notfound:
        xor eax, eax
        pop edi
        ret

; WINAPI (__stdcall) wrappers

_RtlMoveMemory@12:
        push dword [esp + 12]           ; len
        push dword [esp + 12]           ; src
        push dword [esp + 12]           ; dst
        call _memmove
        add esp, 12
        ret 12

_RtlFillMemory@12:
        push dword [esp + 8]            ; len
        push dword [esp + 16]           ; fill
        push dword [esp + 12]           ; dst
        call _memset
        add esp, 12
        ret 12

_RtlZeroMemory@8:
        push dword [esp + 8]            ; len
        push dword [esp + 8]            ; dst
        call _w32_zero
        add esp, 8
        ret 8

_lstrlenA@4:
        mov eax, [esp + 4]
        cld
        test eax, eax
        jz .null
        push eax
        call _strlen
        add esp, 4
.null:
        ret 4

_lstrlenW@4:
        mov eax, [esp + 4]
        cld
        test eax, eax
        jz .null
        push eax
        call _wcslen
        add esp, 4
.null:
        ret 4

_lstrcpyA@8:
        push dword [esp + 8]            ; s
        push dword [esp + 8]            ; d
        call _strcpy
        add esp, 8
        ret 8

_lstrcpyW@8:
        push dword [esp + 8]            ; s
        push dword [esp + 8]            ; d
        call _wcscpy
        add esp, 8
        ret 8

_lstrcatA@8:
        push dword [esp + 8]            ; s
        push dword [esp + 8]            ; d
        call _strcat
        add esp, 8
        ret 8

_lstrcmpA@8:
        push dword [esp + 8]            ; b
        push dword [esp + 8]            ; a
        call _strcmp
        add esp, 8
        ret 8
