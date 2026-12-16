/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Task 211: KERNELBASE.DLL forwards to KERNEL32.DLL. The calls
 * go through the import directive of TKBS.LNK. Prints "KBS: ok"
 * or "KBS: fail NNN".
 */
#include "tw32.h"

#define TNAME "KBS"
#include "tcheck.h"

extern DWORD W KbGetLastError(void);
extern void W KbSetLastError(DWORD);
extern DWORD W KbGetCurrentProcessId(void);
extern int W KbLstrlenA(const char *);
extern HANDLE W KbGetProcessHeap(void);

void mainCRTStartup(void)
{
    KbSetLastError(0x1234);
    CHECK(KbGetLastError() == 0x1234);
    CHECK(GetLastError() == 0x1234);
    CHECK(KbGetCurrentProcessId() == GetCurrentProcessId());
    CHECK(KbLstrlenA("forward") == 7);
    CHECK(KbGetProcessHeap() == GetProcessHeap());
    dos_print("\r\nKBS: ok\r\n$");
    ExitProcess(0);
}
