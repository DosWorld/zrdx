/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * KERNEL32.DLL: process and system information.
 */
#include "W32.H"

extern void WINAPI ExitProcess(UINT code);

typedef struct SysInfo {
    WORD arch, reserved;
    DWORD pagesize, minaddr, maxaddr, mask, cpus, type;
    DWORD granularity;
    WORD level, revision;
} SysInfo;

typedef struct MemStatus {
    DWORD length, load, totalphys, availphys, totalpage;
    DWORD availpage, totalvirt, availvirt;
} MemStatus;

HANDLE WINAPI GetCurrentProcess(void)
{
    W32T("GetCurrentProcess");
    return (HANDLE) - 1L;
}

DWORD WINAPI GetCurrentProcessId(void)
{
    struct dregs r;
    W32T("GetCurrentProcessId");

    w32_zero(&r, sizeof r);
    r.eax = 0x6200;
    dos21(&r);
    return r.ebx & 0xFFFF;
}

BOOL WINAPI TerminateProcess(HANDLE h, UINT code)
{
    W32T("TerminateProcess");
    if (h != (HANDLE) - 1L) {
        w32_seterr(ERROR_INVALID_HANDLE);
        return FALSE;
    }
    ExitProcess(code);
    return TRUE;
}

BOOL WINAPI IsDebuggerPresent(void)
{
    W32T("IsDebuggerPresent");
    return FALSE;
}

extern int __cdecl w32_cpuid(DWORD leaf, DWORD sub, DWORD *r);
extern DWORD w32_exmode;

/*
 * PF_* number -> CPUID bit: reg 0 EDX and 1 ECX of leaf 1, 2 EBX
 * of leaf 7, 3 EDX of 80000001h; need 1 = SSE state enabled
 * (w32_exmode bit 0), 2 = AVX state enabled (bit 1).
 */
static const struct {
    BYTE pf, reg, bit, need;
} pftab[] = {
    {2, 0, 8, 0}, {3, 0, 23, 0}, {6, 0, 25, 1}, {7, 3, 31, 0},
    {8, 0, 4, 0}, {10, 0, 26, 1}, {13, 1, 0, 1}, {14, 1, 13, 0},
    {17, 1, 26, 2}, {36, 1, 9, 1}, {37, 1, 19, 1},
    {38, 1, 20, 1}, {39, 1, 28, 2}, {40, 2, 5, 2}
};

/* FALSE for unknown features and without CPUID */
BOOL WINAPI IsProcessorFeaturePresent(DWORD pf)
{
    static const DWORD leaf[4] = { 1, 1, 7, 0x80000001UL };
    static const BYTE rix[4] = { 3, 2, 1, 3 };
    DWORD r[4], max[4], l;
    unsigned i;
    W32T("IsProcessorFeaturePresent");

    for (i = 0; i < sizeof pftab / sizeof pftab[0]; i++) {
        if (pftab[i].pf != pf)
            continue;
        if (pftab[i].need && !(w32_exmode >> (pftab[i].need - 1)
                               & 1))
            return FALSE;
        l = leaf[pftab[i].reg];
        if (!w32_cpuid(l & 0x80000000UL, 0, max) || max[0] < l)
            return FALSE;
        w32_cpuid(l, 0, r);
        return r[rix[pftab[i].reg]] >> pftab[i].bit & 1;
    }
    return FALSE;
}

void WINAPI OutputDebugStringA(const char *text)
{
    W32T("OutputDebugStringA");
}

void WINAPI GetStartupInfoA(DWORD *si)
{
    W32T("GetStartupInfoA");
    w32_zero(si, 68);
    si[0] = 68;
}

void WINAPI GetSystemInfo(SysInfo *si)
{
    W32T("GetSystemInfo");
    w32_zero(si, sizeof(SysInfo));
    si->pagesize = 4096;
    si->minaddr = 0x10000UL;
    si->maxaddr = 0x7FFEFFFFUL;
    si->mask = 1;
    si->cpus = 1;
    si->type = 586;
    si->granularity = 0x10000UL;
    si->level = 5;
}

void WINAPI GlobalMemoryStatus(MemStatus *ms)
{
    struct dregs r;
    DWORD info[12];
    DWORD free;
    W32T("GlobalMemoryStatus");

    w32_zero(info, sizeof info);
    w32_zero(&r, sizeof r);
    r.eax = 0x0500;
    r.edi = (DWORD)info;
    dpmi31(&r);
    free = r.cf ? 0 : info[0];
    w32_zero(ms, sizeof(MemStatus));
    ms->length = sizeof(MemStatus);
    ms->availphys = free;
    ms->totalphys = free;
    ms->availvirt = free;
    ms->totalvirt = free;
    ms->availpage = free;
    ms->totalpage = free;
}
