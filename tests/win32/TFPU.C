/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * MinGW test (built with -x c), run as "TFPU name mode": CRn
 * and HLT in a client, CR4 after a start with PAE set (set by
 * the batch), IsProcessorFeaturePresent against CPUID, and x87
 * errors as SEH exceptions (docs/WIN32.MD). mode[0] is the host
 * (z = ZRDX, h = HDPMI32), mode[1] tells whether the emulator
 * raises x87 errors (e) or not (n). Output: "T name ok|FAIL|
 * skip", INFO lines for details. The exit code is the failures.
 */
#include <windows.h>
#include <float.h>
#include <setjmp.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum { A_SKIP, A_FIX, A_KEEP };

static volatile DWORD g_hits, g_code, g_eip, g_addr, g_resume;
static volatile DWORD g_act, g_seq[4], g_sw;
static volatile DWORD a_op, a_next;
static int fails, hosth, noerr;
static DWORD leaf1c, leaf1d, leaf7b, leaf81d;
static int has_cpuid;

static void report(const char *name, int ok)
{
    printf("T %s %s\n", name, ok ? "ok" : "FAIL");
    if (!ok)
        printf("INFO hits=%lu code=%lX eip=%lX addr=%lX "
               "sw=%lX op=%lX next=%lX\n", g_hits, g_code,
               g_eip, g_addr, g_sw, a_op, a_next);
    fails += !ok;
}

/* one hook for faults and x87 errors (act: what to do) */
static LONG WINAPI flt(EXCEPTION_POINTERS *p)
{
    CONTEXT *c = p->ContextRecord;

    if (g_hits < 4)
        g_seq[g_hits] = p->ExceptionRecord->ExceptionCode;
    g_hits++;
    g_code = p->ExceptionRecord->ExceptionCode;
    g_addr = (DWORD)p->ExceptionRecord->ExceptionAddress;
    g_eip = c->Eip;
    g_sw = c->FloatSave.StatusWord;
    if (g_act == A_SKIP)
        c->Eip = g_resume;
    else if (g_act == A_FIX || g_hits >= 3)
        c->FloatSave.StatusWord &= ~0xFFUL;
    return -1;
}

static int dpmi_if(int ax)
{
    __asm__ __volatile__("int $0x31" : "+a"(ax) : : "memory",
                         "cc");
    return ax & 1;
}

static void cpuid(DWORD leaf, DWORD *r)
{
    r[2] = 0;
    __asm__ __volatile__("cpuid"
                         : "=a"(r[0]), "=b"(r[1]), "+c"(r[2]),
                           "=d"(r[3])
                         : "a"(leaf));
}

static int eflags_toggle(DWORD bit)
{
    DWORD a, b;

    __asm__ __volatile__("pushfl\n\t popl %0\n\t"
                         "movl %0, %1\n\t"
                         "xorl %2, %0\n\t"
                         "pushl %0\n\t popfl\n\t"
                         "pushfl\n\t popl %0\n\t"
                         "pushl %1\n\t popfl\n\t"
                         "xorl %1, %0"
                         : "=&r"(a), "=&r"(b) : "ir"(bit));
    return (a & bit) != 0;
}

static int cpuid_present(void)
{
    return eflags_toggle(0x200000UL);
}

static void read_leaves(void)
{
    DWORD r[4], max;

    has_cpuid = cpuid_present();
    if (!has_cpuid)
        return;
    cpuid(0, r);
    max = r[0];
    cpuid(1, r);
    leaf1c = r[2];
    leaf1d = r[3];
    if (max >= 7) {
        cpuid(7, r);
        leaf7b = r[1];
    }
    cpuid(0x80000000UL, r);
    if (r[0] >= 0x80000001UL && r[0] < 0x80010000UL) {
        cpuid(0x80000001UL, r);
        leaf81d = r[3];
    }
}

/* a faulting instruction continues at label 1 */
#define FAULT(code) \
    do { \
        g_hits = 0; \
        g_act = A_SKIP; \
        __asm__ __volatile__("movl $1f, %0\n\t" code "\n1:" \
                             : "=m"(g_resume) \
                             : : "eax", "ebx", "ecx", "edx", \
                                 "esi", "edi", "memory"); \
    } while (0)

/* does an SSE or AVX instruction run */
static int sse_runs(void)
{
    FAULT("xorps %%xmm0, %%xmm0");
    return !g_hits;
}

static int avx_runs(void)
{
    FAULT("vzeroupper");
    return !g_hits;
}

/* CR0, CR2, CR4 through several registers; writes */
/* a foreign host may emulate EAX only */
static void t_crn_eax(void)
{
    DWORD a, b;

    __asm__ __volatile__("movl %%cr0, %%eax" : "=a"(a));
    b = a ^ 2;
    __asm__ __volatile__("movl %1, %%eax\n\t"
                         "movl %%eax, %%cr0\n\t"
                         "movl %%cr0, %%eax\n\t"
                         "movl %2, %%eax\n\t movl %%eax, %%cr0"
                         : "=a"(b) : "m"(b), "m"(a));
    __asm__ __volatile__("movl %%cr0, %%eax" : "=a"(b));
    report("crn", b == a && (a & 1));
}

static void t_crn(void)
{
    static DWORD bp;
    DWORD a, b, c, d, s, di, w;
    int ok = 1, cr4 = (leaf1d & 0x7E) != 0;

    __asm__ __volatile__("movl %%cr0, %%eax\n\t"
                         "movl %%cr0, %%ebx\n\t"
                         "movl %%cr0, %%ecx\n\t"
                         "movl %%cr0, %%edx\n\t"
                         "movl %%cr0, %%esi\n\t"
                         "movl %%cr0, %%edi\n\t"
                         "pushl %%ebp\n\t movl %%cr0, %%ebp\n\t"
                         "movl %%ebp, %6\n\t popl %%ebp"
                         : "=a"(a), "=b"(b), "=c"(c), "=d"(d),
                           "=S"(s), "=D"(di), "=m"(bp));
    ok = a == b && a == c && a == d && a == s && a == di
        && a == bp && (a & 1);
    /* MP toggled through EBX and back through ECX */
    w = a ^ 2;
    __asm__ __volatile__("movl %1, %%ebx\n\t"
                         "movl %%ebx, %%cr0\n\t"
                         "movl %%cr0, %%edx\n\t"
                         "movl %2, %%ecx\n\t"
                         "movl %%ecx, %%cr0"
                         : "=d"(d) : "m"(w), "m"(a)
                         : "ebx", "ecx");
    ok &= d == w;
    __asm__ __volatile__("movl %%cr0, %%eax" : "=a"(b));
    ok &= b == a;
    /* CR2 */
    __asm__ __volatile__("movl %%cr2, %%esi\n\t"
                         "movl %%cr2, %%edx"
                         : "=S"(s), "=d"(d));
    ok &= s == d;
    if (cr4) {
        __asm__ __volatile__("movl %%cr4, %%edi" : "=D"(c));
        w = c ^ 0x200;
        __asm__ __volatile__("movl %0, %%ecx\n\t"
                             "movl %%ecx, %%cr4\n\t"
                             "movl %%cr4, %%edx"
                             : "=d"(d) : "m"(w) : "ecx");
        ok &= d == c;
    } else {
        FAULT("movl %%cr4, %%eax");
        ok &= g_hits == 1 && g_code == 0xC0000005UL;
    }
    report("crn", ok);
}

static void t_cr3(void)
{
    FAULT("movl %%cr3, %%eax");
    report("cr3", (g_hits == 1 && g_code == 0xC0000005UL)
           || (hosth && !g_hits));
    if (hosth)              /* HDPMI32 would load a bad CR3 */
        return;
    FAULT("movl %%eax, %%cr3");
    report("cr3w", g_hits == 1 && g_code == 0xC0000005UL);
}

static void t_hlt(void)
{
    __asm__ __volatile__("sti\n\t hlt\n\t hlt");
    report("hlt", 1);
}

/* B67: unmapped page edge + non-zero #GP OffException0DFlag */
static void t_gp_edge(void)
{
    BYTE *p1, *p2;
    DWORD a = 0;
    int ok;

    p1 = (BYTE *)VirtualAlloc(NULL, 4096, MEM_COMMIT,
                              PAGE_READWRITE);
    p2 = (BYTE *)VirtualAlloc(NULL, 4096, MEM_COMMIT,
                              PAGE_READWRITE);
    if (!p1 || !p2) {
        if (p1)
            VirtualFree(p1, 0, MEM_RELEASE);
        if (p2)
            VirtualFree(p2, 0, MEM_RELEASE);
        report("gp_edge", 0);
        return;
    }
    if ((DWORD)p2 == (DWORD)p1 + 4096) {
        VirtualFree(p2, 0, MEM_RELEASE);
        p2 = NULL;
    }
    p1[4094] = 0x0F;
    p1[4095] = 0x06;
    g_hits = 0;
    g_act = A_SKIP;
    __asm__ __volatile__("movl $1f, %0\n\t jmp *%1\n1:"
                         : "=m"(g_resume)
                         : "r"(p1 + 4094)
                         : "memory", "cc");
    ok = g_hits == 1 && g_code == 0xC0000005UL;
    VirtualFree(p1, 0, MEM_RELEASE);
    if (p2)
        VirtualFree(p2, 0, MEM_RELEASE);

    FAULT("movl $0xFFF8, %%eax\n\t movw %%ax, %%ds");
    ok &= g_hits == 1 && g_code == 0xC0000005UL;
    g_hits = 0;
    g_act = A_SKIP;
    __asm__ __volatile__("movl $1f, %0\n\t"
                         "movl %%cr0, %%eax\n1:"
                         : "=m"(g_resume), "+a"(a)
                         : : "memory");
    ok &= !g_hits && (a & 1);
    report("gp_edge", ok);
}

/* PAE, SMEP and SMAP were set before the start (raw, xms) */
static void t_pae(void)
{
    DWORD c;

    if (!(leaf1d & 0x7E)) {
        printf("T pae skip\n");
        return;
    }
    __asm__ __volatile__("movl %%cr4, %%eax" : "=a"(c));
    report("pae", !(c & 0x300020UL));
}

static const struct {
    BYTE pf, reg, bit, need;
} pftab[] = {
    {2, 0, 8, 0}, {3, 0, 23, 0}, {6, 0, 25, 1}, {7, 3, 31, 0},
    {8, 0, 4, 0}, {10, 0, 26, 1}, {13, 1, 0, 1},
    {17, 1, 26, 2}, {36, 1, 9, 1}, {37, 1, 19, 1},
    {38, 1, 20, 1}, {39, 1, 28, 2}, {40, 2, 5, 2}
};

static void t_pf(void)
{
    BOOL (WINAPI * fn)(DWORD);
    DWORD src[4], pf, want;
    unsigned i;
    int ok = 1, sse, avx;

    fn = (BOOL (WINAPI *)(DWORD))GetProcAddress(
        GetModuleHandleA("KERNEL32.DLL"),
        "IsProcessorFeaturePresent");
    if (!fn) {
        report("pf", 0);
        return;
    }
    src[0] = leaf1d;
    src[1] = leaf1c;
    src[2] = leaf7b;
    src[3] = leaf81d;
    sse = sse_runs();
    avx = avx_runs();
    for (pf = 0; pf < 64; pf++) {
        want = 0;
        for (i = 0; i < sizeof pftab / sizeof pftab[0]; i++)
            if (pftab[i].pf == pf)
                want = (src[pftab[i].reg] >> pftab[i].bit & 1)
                    && (pftab[i].need == 0
                        || (pftab[i].need == 1 ? sse : avx));
        if ((fn(pf) != 0) != (want != 0)) {
            printf("INFO pf %lu got %d want %lu\n", pf,
                   fn(pf), want);
            ok = 0;
        }
    }
    report("pf", ok);
}

/* B59: GetTickCount and QPC preserve virtual IF */
static void t_pitif(void)
{
    LARGE_INTEGER q;
    int ok = 1, s;

    for (s = 1; s >= 0; s--) {
        dpmi_if(0x900 + s);
        GetTickCount();
        ok &= dpmi_if(0x902) == s;
        ok &= QueryPerformanceCounter(&q) != 0;
        ok &= dpmi_if(0x902) == s;
    }
    dpmi_if(0x901);
    report("pitif", ok);
}

/* B63: GetSystemInfo CPU level, type, revision, NULL guard */
static void t_sysinfo(void)
{
    SYSTEM_INFO si;
    DWORD r[4], fam, mod = 0, step = 0, want_type;
    int ok = 1, got_id = 0;

    GetSystemInfo(NULL);
    memset(&si, 0xAA, sizeof si);
    GetSystemInfo(&si);
    fam = eflags_toggle(0x40000UL) ? 4 : 3;
    if (has_cpuid) {
        cpuid(0, r);
        if (r[0] >= 1) {
            cpuid(1, r);
            fam = (r[0] >> 8) & 15;
            mod = (r[0] >> 4) & 15;
            step = r[0] & 15;
            if (fam == 6 || fam >= 15)
                mod |= ((r[0] >> 16) & 15) << 4;
            if (fam == 15)
                fam += (r[0] >> 20) & 0xFF;
            got_id = 1;
        }
    }
    want_type = fam >= 5 ? 586 : fam == 4 ? 486 : 386;
    ok &= si.wProcessorLevel == fam;
    ok &= si.dwProcessorType == want_type;
    if (got_id)
        ok &= si.wProcessorRevision == ((mod << 8) | step);
    if (!ok)
        printf("INFO si lvl=%u(%lu) type=%lu(%lu) "
               "rev=%04X(%04lX)\n", si.wProcessorLevel, fam,
               si.dwProcessorType, want_type,
               si.wProcessorRevision, (mod << 8) | step);
    report("sysinfo", ok);
}

/* ---- x87 errors ---- */
static const double zero = 0.0, three = 3.0;
static const unsigned long long denorm = 1;
static const BYTE xbig[10] = { 0, 0, 0, 0, 0, 0, 0, 0x80, 0xFE,
                               0x7F };
static const BYTE xtiny[10] = { 0, 0, 0, 0, 0, 0, 0, 0x80, 1,
                                0 };

/* waiting x87 instructions: the IRQ comes a few instructions
   late on QEMU, the error is reported at one of them */
#define TAIL "nop\n\t nop\n\t fwait\n\t fwait\n\t fwait\n\t" \
    "fwait\n\t fwait\n\t fwait\n\t fwait\n\t fwait\n\t" \
    "fwait\n\t fwait\n\t fwait\n\t fwait\n\t"

/* ins: the instruction that raises, the next one reports */
#define X87(cw, pre, ins) \
    __asm__ __volatile__("fninit\n\t pushl $" #cw "\n\t" \
                         "fldcw (%%esp)\n\t addl $4, %%esp\n\t" \
                         pre "\n\t movl $0f, %0\n\t" \
                         "movl $1f, %1\n\t" \
                         "0: " ins "\n\t 1: fwait\n\t" TAIL \
                         "fninit" \
                         : "=m"(a_op), "=m"(a_next) \
                         : "m"(zero), "m"(three), \
                           "m"(denorm), "m"(xbig), "m"(xtiny) \
                         : "memory")

static void x87_op(int k)
{
    switch (k) {
    case 0: X87(0x37E, "fld1\n\t fchs", "fsqrt"); break;
    case 1: X87(0x37E, "fld1\n\t fld1\n\t fld1\n\t fld1\n\t"
                "fld1\n\t fld1\n\t fld1\n\t fld1", "fld1");
        break;
    case 2: X87(0x37D, "fld1", "faddl %4"); break;
    case 3: X87(0x37B, "fld1", "fdivl %2"); break;
    case 4: X87(0x377, "fldt %5", "fmul %%st(0), %%st"); break;
    case 5: X87(0x36F, "fldt %6", "fmul %%st(0), %%st"); break;
    default: X87(0x35F, "fld1", "fdivl %3"); break;
    }
}

static const char *const xname[7] = {
    "ie", "sf", "de", "ze", "oe", "ue", "pe"
};
static const DWORD xcode[7] = {
    0xC0000090UL, 0xC0000092UL, 0xC000008DUL, 0xC000008EUL,
    0xC0000091UL, 0xC0000093UL, 0xC000008FUL
};

/* not every emulator sets SF (QEMU TCG does not) */
static int sf_works(void)
{
    WORD sw;

    __asm__ __volatile__("fninit\n\t fld1\n\t fld1\n\t fld1\n\t"
                         "fld1\n\t fld1\n\t fld1\n\t fld1\n\t"
                         "fld1\n\t fld1\n\t fnstsw %0\n\t fninit"
                         : "=m"(sw));
    return (sw & 0x41) == 0x41;
}

static void t_x87(int k)
{
    char n[16];
    int ok;

    if (k == 1 && !sf_works()) {
        printf("T x87_sf skip\n");
        return;
    }
    g_hits = 0;
    g_act = A_FIX;
    x87_op(k);
    if (noerr)
        ok = !g_hits;
    else
        ok = g_hits == 1 && g_code == xcode[k]
            && g_eip >= a_next && g_eip < a_next + 40
            && g_addr == a_op;
    sprintf(n, "x87_%s", xname[k]);
    report(n, ok);
}

/* the context is not changed: the error comes again */
static void t_cont(void)
{
    g_hits = 0;
    g_act = A_KEEP;
    x87_op(3);
    /* QEMU keeps ignoring the restored error (IGNNE) */
    report("x87_cont", noerr ? !g_hits
           : g_hits >= 1 && g_code == xcode[3]);
}

/* an integer #DE between the IRQ and the next x87 instruction */
static void t_ts(void)
{
    g_hits = 0;
    g_act = A_FIX;
    __asm__ __volatile__("fninit\n\t pushl $0x37B\n\t"
                         "fldcw (%%esp)\n\t addl $4, %%esp\n\t"
                         "fld1\n\t fdivl %1\n\t"
                         "nop\n\t nop\n\t nop\n\t nop\n\t"
                         "movl $1f, %0\n\t"
                         "xorl %%ecx, %%ecx\n\t divl %%ecx\n"
                         "1: fwait\n\t" TAIL "fninit"
                         : "=m"(g_resume) : "m"(zero)
                         : "eax", "ecx", "edx", "memory");
    g_act = A_FIX;
    report("x87_ts", g_hits >= 1 && g_seq[0] == 0xC0000094UL
           && (g_hits == 1 || g_seq[1] == xcode[3]));
}

/* the filter above skips the #DE: needs A_SKIP first */
static LONG WINAPI flt_ts(EXCEPTION_POINTERS *p)
{
    if (p->ExceptionRecord->ExceptionCode == 0xC0000094UL) {
        g_hits++;
        g_seq[0] = 0xC0000094UL;
        p->ContextRecord->Eip = g_resume;
        return -1;
    }
    return flt(p);
}

static LONG WINAPI flt_res(EXCEPTION_POINTERS *p)
{
    if (p->ExceptionRecord->ExceptionCode == 0xC0000094UL) {
        g_hits++;
        __asm__ __volatile__("fninit\n\t pushl $0x37B\n\t"
                             "fldcw (%%esp)\n\t"
                             "addl $4, %%esp\n\t"
                             "fld1\n\t fdivl %0\n\t"
                             "nop\n\t nop\n\t nop\n\t"
                             "nop\n\t nop\n\t nop"
                             : : "m"(zero) : "memory");
        p->ContextRecord->Eip = g_resume;
        return -1;
    }
    return flt(p);
}

/* B68: pending x87 IRQ disarmed on w32_resume */
static void t_res(void)
{
    DWORD cr0;
    int ifv;

    g_hits = 0;
    __asm__ __volatile__("movl $1f, %0\n\t"
                         "xorl %%ecx, %%ecx\n\t"
                         "divl %%ecx\n1:"
                         : "=m"(g_resume) :
                         : "eax", "ecx", "edx", "memory");
    ifv = dpmi_if(0x902);
    __asm__ __volatile__("movl %%cr0, %%eax" : "=a"(cr0));
    __asm__ __volatile__("fninit");
    report("x87_res", g_hits == 1 && ifv == 1 && !(cr0 & 8));
}

static void t_xmm(void)
{
    static BYTE pat[16] = { 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11,
                            12, 13, 14, 15, 16 }, out[32];
    int sse = sse_runs();

    if (!sse) {
        printf("T x87_xmm skip\n");
        return;
    }
    g_hits = 0;
    g_act = A_FIX;
    __asm__ __volatile__("movups (%0), %%xmm3\n\t"
                         "movups (%0), %%xmm7" : : "r"(pat));
    x87_op(3);
    __asm__ __volatile__("movups %%xmm3, (%0)\n\t"
                         "movups %%xmm7, 16(%0)"
                         : : "r"(out) : "memory");
    report("x87_xmm", !memcmp(out, pat, 16)
           && !memcmp(out + 16, pat, 16)
           && (noerr || g_hits == 1));
}

static volatile int sigs;
static jmp_buf fpe_jb;

static void on_fpe(int sig)
{
    sigs++;
    _fpreset();
    longjmp(fpe_jb, 1);
}

static void t_sig(void)
{
    signal(SIGFPE, on_fpe);
    g_hits = 0;
    if (!setjmp(fpe_jb))
        x87_op(3);
    report("x87_sig", noerr ? !sigs : sigs == 1);
}

/* a masked default environment: no exception at all */
static void t_ok(void)
{
    DWORD cr0 = 0;

    if (!hosth)
        __asm__ __volatile__("movl %%cr0, %%eax" : "=a"(cr0));
    g_hits = 0;
    __asm__ __volatile__("fninit\n\t fld1\n\t fdivl %0\n\t"
                         "fwait\n\t fninit" : : "m"(zero));
    report("x87_ok", !g_hits && (hosth || !(cr0 & 8)));
}

static void t_kill(void)
{
    printf("T x87_kill start\n");
    fflush(stdout);
    __asm__ __volatile__("movl %%cr0, %%eax\n\t"
                         "orl $8, %%eax\n\t"
                         "movl %%eax, %%cr0\n\t"
                         "movl $0x4C00, %%eax\n\t"
                         "int $0x21"
                         : : : "eax");
}

static void t_exitp(void)
{
    printf("T x87_exit start\n");
    fflush(stdout);
    __asm__ __volatile__("fninit\n\t pushl $0x37B\n\t"
                         "fldcw (%%esp)\n\t addl $4, %%esp\n\t"
                         "fld1\n\t fdivl %0" : : "m"(zero));
    ExitProcess(0);
}

static void t_nest(void)
{
    int rc = system("ZRDXDPMI TFPU.EXE ok");

    t_x87(3);
    report("x87_nest", rc == 0);
}

int main(int argc, char **argv)
{
    const char *t = argc > 1 ? argv[1] : "";
    const char *m = argc > 2 ? argv[2] : "ze";
    int i;

    hosth = m[0] == 'h';
    noerr = m[1] == 'n';
    setvbuf(stdout, NULL, _IONBF, 0);
    read_leaves();
    if (strcmp(t, "sig") && strcmp(t, "die"))
        SetUnhandledExceptionFilter(
            !strcmp(t, "ts") ? flt_ts
            : !strcmp(t, "res") ? flt_res : flt);
    if (!strcmp(t, "cr")) {
        if (hosth)
            t_crn_eax();
        else
            t_crn();
        t_cr3();
        t_hlt();
        if (!hosth)
            t_gp_edge();
    } else if (!strcmp(t, "crn"))
        t_crn();
    else if (!strcmp(t, "cr3"))
        t_cr3();
    else if (!strcmp(t, "hlt"))
        t_hlt();
    else if (!strcmp(t, "pae"))
        t_pae();
    else if (!strcmp(t, "pf")) {
        t_pf();
        t_pitif();
        t_sysinfo();
    } else if (!strcmp(t, "x87")) {
        for (i = 0; i < 7; i++)
            t_x87(i);
        t_xmm();
    } else if (!strcmp(t, "ts"))
        t_ts();
    else if (!strcmp(t, "res"))
        t_res();
    else if (!strcmp(t, "cont"))
        t_cont();
    else if (!strcmp(t, "xmm"))
        t_xmm();
    else if (t[0] == 'x' && t[1] >= '0' && t[1] <= '6')
        t_x87(t[1] - '0');
    else if (!strcmp(t, "sig")) {
        t_sig();
    } else if (!strcmp(t, "die")) {
        printf("T x87_die start\n");
        x87_op(3);
        printf("T x87_die %s\n", noerr ? "ok" : "FAIL");
    } else if (!strcmp(t, "exit"))
        t_exitp();
    else if (!strcmp(t, "kill"))
        t_kill();
    else if (!strcmp(t, "nest"))
        t_nest();
    else if (!strcmp(t, "ok"))
        t_ok();
    else
        printf("T usage FAIL\n"), fails++;
    printf("DONE fails=%d\n", fails);
    return fails != 0;
}
