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
    {8, 0, 4, 0}, {10, 0, 26, 1}, {13, 1, 0, 1},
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

/* 1 when EFLAGS.AC (bit 18) toggles: 486 or newer */
static int has_ac(void)
{
    DWORD f1, f2;

    __asm__ __volatile__(
        "pushfl\n\tpopl %0\n\t"
        "movl %0, %1\n\txorl $0x40000, %1\n\t"
        "pushl %1\n\tpopfl\n\t"
        "pushfl\n\tpopl %1\n\t"
        "pushl %0\n\tpopfl"
        : "=&r"(f1), "=&r"(f2) : : "cc");
    return ((f1 ^ f2) & 0x40000UL) != 0;
}

void WINAPI GetSystemInfo(SysInfo *si)
{
    DWORD r[4], fam, mod, step;
    W32T("GetSystemInfo");

    if (si == NULL)
        return;
    w32_zero(si, sizeof(SysInfo));
    si->pagesize = 4096;
    si->minaddr = 0x10000UL;
    si->maxaddr = 0x7FFEFFFFUL;
    si->mask = 1;
    si->cpus = 1;
    si->granularity = 0x10000UL;
    if (w32_cpuid(0, 0, r) && r[0] >= 1) {
        w32_cpuid(1, 0, r);
        fam = (r[0] >> 8) & 15;
        if (fam == 15)
            fam += (r[0] >> 20) & 0xFF;
        mod = (r[0] >> 4) & 15;
        if (fam == 6 || fam >= 15)
            mod |= ((r[0] >> 16) & 15) << 4;
        step = r[0] & 15;
        si->level = (WORD)fam;
        si->revision = (WORD)((mod << 8) | step);
        si->type = fam >= 5 ? 586 : 486;
    } else {
        int i486 = has_ac();

        si->level = i486 ? 4 : 3;
        si->type = i486 ? 486 : 386;
        si->revision = 0;
    }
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
