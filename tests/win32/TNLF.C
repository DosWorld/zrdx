/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * DOS without LFN: GetFullPathNameA needs INT 21h AH=60h and
 * CreateFileA needs AX=6C00h (both translated by the extender).
 * Prints "NLF: ok" or "NLF: fail N".
 */
#include "tw32.h"

extern void dos_print(const char *text);
#pragma aux dos_print = \
    "mov ah, 9" \
    "int 21h" \
    parm [edx] \
    modify [eax];

void mainCRTStartup(void)
{
    char buf[300];
    char *part = 0;
    DWORD n;
    HANDLE h;
    static char fail[] = "\r\nNLF: fail 0\r\n$";

    n = GetFullPathNameA("TNLF.EXE", 300, buf, &part);
    if (n < 10 || n >= 300) {
        dos_print(fail);
        ExitProcess(1);
    }
    if (part == 0 || part[0] != 'T' || part[1] != 'N' ||
        part[2] != 'L' || part[3] != 'F') {
        fail[11] = '1';
        dos_print(fail);
        ExitProcess(1);
    }
    if (buf[1] != ':' || buf[2] != '\\') {
        fail[11] = '2';
        dos_print(fail);
        ExitProcess(1);
    }
    h = CreateFileA("TNLF.ASM", 0x80000000UL, 1, 0, 3, 0x80, 0);
    if (h == (HANDLE)-1) {
        fail[11] = '3';
        dos_print(fail);
        ExitProcess(1);
    }
    CloseHandle(h);
    dos_print("\r\nNLF: ok\r\n$");
    ExitProcess(0);
}
