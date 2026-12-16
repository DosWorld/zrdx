/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * DOS without LFN: GetFullPathNameA needs INT 21h AH=60h and
 * CreateFileA needs AX=6C00h (both translated by the extender).
 * Prints "NLF: ok" or "NLF: fail NNN".
 */
#include "tw32.h"

#define TNAME "NLF"
#include "tcheck.h"

void mainCRTStartup(void)
{
    char buf[300];
    char *part = 0;
    DWORD n;
    HANDLE h;

    n = GetFullPathNameA("TNLF.EXE", 300, buf, &part);
    CHECK(n >= 10 && n < 300);
    CHECK(part && part[0] == 'T' && part[1] == 'N' &&
          part[2] == 'L' && part[3] == 'F');
    CHECK(buf[1] == ':' && buf[2] == '\\');
    h = CreateFileA("TNLF.ASM", 0x80000000UL, 1, 0, 3, 0x80, 0);
    CHECK(h != (HANDLE)-1);
    CloseHandle(h);
    dos_print("\r\nNLF: ok\r\n$");
    ExitProcess(0);
}
