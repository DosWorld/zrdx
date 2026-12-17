/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * MinGW test (built with -x c): what CPUID reports against what
 * runs, and XMM/YMM/x87 state across DOS calls and hardware
 * exceptions. Results are compared, an executed instruction is
 * not enough (the DOSBox-X dynamic core runs SSE2 integer code
 * as MMX). Output lines: "CAPS ...", "RUN name=ok|fault|wrong"
 * and "T name ok|FAIL|skip". The exit code is the failures.
 * The unhandled exception filter resumes after the faulting
 * instruction; with g_mode it destroys all vector registers
 * (and the x87 state) or changes XMM3 in the CONTEXT first.
 */
#include <windows.h>
#include <stdio.h>
#include <string.h>

#define CTX_EXT 0x20UL
#define XMM(c, n) ((c)->ExtendedRegisters + 160 + 16 * (n))
#define MXCSR(c) ((DWORD *)((c)->ExtendedRegisters + 24))

enum { M_PROBE, M_DESTROY, M_MODIFY };
enum { F_MMX, F_SSE, F_SSE2, F_AVX, F_AVX2, F_3DNOW, F_COUNT };

static const char *const fname[F_COUNT] = {
    "mmx", "sse", "sse2", "avx", "avx2", "3dnow"
};
static volatile DWORD g_resume, g_hits, g_flags, g_mode, g_code;
static volatile int g_ctxok, g_avx, g_stride;
static BYTE pat[256], pat2[16], out[256];
static int fails, caps[F_COUNT], runs[F_COUNT];
static DWORD leaf1c, leaf1d, xcr0;
static int has_cpuid;

static void report(const char *name, int ok)
{
    printf("T %s %s\n", name, ok ? "ok" : "FAIL");
    if (!ok)
        printf("INFO hits=%lu code=%lX ctxok=%d\n", g_hits,
               g_code, g_ctxok);
    fails += !ok;
}

/* vector register blocks: n * stride bytes at p */
#define LD(ins, reg, st, n) \
    ins " " #n "*" #st "(%0), %%" reg #n "\n\t"
#define ST(ins, reg, st, n) \
    ins " %%" reg #n ", " #n "*" #st "(%0)\n\t"
#define ALL8(op, ins, reg, st) \
    op(ins, reg, st, 0) op(ins, reg, st, 1) \
    op(ins, reg, st, 2) op(ins, reg, st, 3) \
    op(ins, reg, st, 4) op(ins, reg, st, 5) \
    op(ins, reg, st, 6) op(ins, reg, st, 7)

static void xload(const BYTE *p)
{
    __asm__ __volatile__(ALL8(LD, "movups", "xmm", 16)
                         : : "r"(p) : "memory");
}

static void xstore(BYTE *p)
{
    __asm__ __volatile__(ALL8(ST, "movups", "xmm", 16)
                         : : "r"(p) : "memory");
}

static void yload(const BYTE *p)
{
    __asm__ __volatile__(ALL8(LD, "vmovups", "ymm", 32)
                         : : "r"(p) : "memory");
}

static void ystore(BYTE *p)
{
    __asm__ __volatile__(ALL8(ST, "vmovups", "ymm", 32)
                         "vzeroupper"
                         : : "r"(p) : "memory");
}

static void destroy(void)
{
    if (g_avx)
        __asm__ __volatile__("vzeroall");
    else if (runs[F_SSE])
        __asm__ __volatile__("xorps %xmm0, %xmm0\n\t"
                             "xorps %xmm1, %xmm1\n\t"
                             "xorps %xmm2, %xmm2\n\t"
                             "xorps %xmm3, %xmm3\n\t"
                             "xorps %xmm4, %xmm4\n\t"
                             "xorps %xmm5, %xmm5\n\t"
                             "xorps %xmm6, %xmm6\n\t"
                             "xorps %xmm7, %xmm7");
    __asm__ __volatile__("fninit\n\t fldz");
}

static LONG WINAPI flt(EXCEPTION_POINTERS *p)
{
    CONTEXT *c = p->ContextRecord;

    g_hits++;
    g_code = p->ExceptionRecord->ExceptionCode;
    g_flags = c->ContextFlags;
    if (g_mode != M_PROBE) {
        if (g_flags & CTX_EXT) {
            g_ctxok = !memcmp(XMM(c, 0), pat, 16)
                && !memcmp(XMM(c, 7), pat + 7 * g_stride, 16);
            if (g_mode == M_MODIFY) {
                memcpy(XMM(c, 3), pat2, 16);
                *MXCSR(c) |= 0xFFFF0000UL;
            }
        }
        destroy();
    }
    c->Eip = g_resume;
    return -1;
}

/* the faulting instructions (#DE, #GP: DS = bad selector);
 * execution goes on at label 1 */
static void fault_de(void)
{
    __asm__ __volatile__("movl $1f, %0\n\t"
                         "xorl %%ecx, %%ecx\n\t"
                         "divl %%ecx\n"
                         "1:"
                         : "=m"(g_resume)
                         : : "eax", "ecx", "edx", "memory");
}

static void fault_gp(void)
{
    __asm__ __volatile__("movl $1f, %0\n\t"
                         "movl $0xFFFF, %%eax\n\t"
                         "movw %%ax, %%ds\n"
                         "1:"
                         : "=m"(g_resume) : : "eax", "memory");
}

static void (*const faults[2])(void) = { fault_de, fault_gp };
static const char *const fkind[2] = { "de", "gp" };

static void cpuid(DWORD leaf, DWORD *r)
{
    r[2] = 0;
    __asm__ __volatile__("cpuid"
                         : "=a"(r[0]), "=b"(r[1]), "+c"(r[2]),
                           "=d"(r[3])
                         : "a"(leaf));
}

static int cpuid_present(void)
{
    DWORD a, b;

    __asm__ __volatile__("pushfl\n\t popl %0\n\t"
                         "movl %0, %1\n\t"
                         "xorl $0x200000, %0\n\t"
                         "pushl %0\n\t popfl\n\t"
                         "pushfl\n\t popl %0\n\t"
                         "pushl %1\n\t popfl\n\t"
                         "xorl %1, %0"
                         : "=&r"(a), "=&r"(b));
    return (a & 0x200000UL) != 0;
}

static void read_caps(void)
{
    DWORD r[4], max;

    if (!has_cpuid)
        return;
    cpuid(0, r);
    max = r[0];
    cpuid(1, r);
    leaf1c = r[2];
    leaf1d = r[3];
    caps[F_MMX] = (leaf1d >> 23) & 1;
    caps[F_SSE] = (leaf1d >> 25) & 1;
    caps[F_SSE2] = (leaf1d >> 26) & 1;
    caps[F_AVX] = (leaf1c >> 28) & 1;
    if (max >= 7) {
        cpuid(7, r);
        caps[F_AVX2] = (r[1] >> 5) & 1;
    }
    cpuid(0x80000000UL, r);
    if (r[0] >= 0x80000001UL && r[0] < 0x80010000UL) {
        cpuid(0x80000001UL, r);
        caps[F_3DNOW] = (r[3] >> 31) & 1;
    }
    if (leaf1c & 0x08000000UL)
        __asm__ __volatile__(".byte 0x0F,0x01,0xD0"
                             : "=a"(xcr0) : "c"(0) : "edx");
}

static void print_caps(void)
{
    int i;

    printf("CAPS cpuid=%d", has_cpuid);
    for (i = 0; i < F_COUNT; i++)
        printf(" %s=%d", fname[i], caps[i]);
    printf(" fxsr=%d osxsave=%d xcr0=%lX\n",
           (int)((leaf1d >> 24) & 1),
           (int)((leaf1c >> 27) & 1), xcr0);
}

/* %0 = resume address, %1 and %2 = the buffers */
#define TRY(code) \
    __asm__ __volatile__("movl $1f, %0\n\t" code "\n1:" \
                         : "=m"(g_resume) \
                         : "r"(src), "r"(r) : "memory")

/* runs one instruction and checks all result lanes */
static int try_insn(int k)
{
    static float f[8] = { 1, 2, 3, 4, 5, 6, 7, 8 };
    static DWORD d[8] = { 10, 20, 30, 40, 50, 60, 70, 80 };
    static float r[8];
    void *src = k == F_SSE || k == F_AVX || k == F_3DNOW
        ? (void *)f : (void *)d;
    DWORD *q = (DWORD *)r;
    int i, ok = 1;

    g_mode = M_PROBE;
    g_hits = 0;
    switch (k) {
    case F_MMX:
        TRY("movq (%1), %%mm0\n\t paddd %%mm0, %%mm0\n\t"
            "movq %%mm0, (%2)\n\t emms");
        ok = q[0] == 20 && q[1] == 40;
        break;
    case F_SSE:
        TRY("movups (%1), %%xmm1\n\t addps %%xmm1, %%xmm1\n\t"
            "movups %%xmm1, (%2)");
        for (i = 0; i < 4; i++)
            ok &= r[i] == 2 * f[i];
        break;
    case F_SSE2:
        TRY("movdqu (%1), %%xmm0\n\t paddq %%xmm0, %%xmm0\n\t"
            "pshufd $0x1B, %%xmm0, %%xmm0\n\t"
            "movdqu %%xmm0, (%2)");
        for (i = 0; i < 4; i++)
            ok &= q[i] == 2 * d[3 - i];
        break;
    case F_AVX:
        TRY("vmovups (%1), %%ymm1\n\t"
            "vaddps %%ymm1, %%ymm1, %%ymm1\n\t"
            "vmovups %%ymm1, (%2)\n\t vzeroupper");
        for (i = 0; i < 8; i++)
            ok &= r[i] == 2 * f[i];
        break;
    case F_AVX2:
        TRY("vmovdqu (%1), %%ymm0\n\t"
            "vpaddd %%ymm0, %%ymm0, %%ymm0\n\t"
            "vmovdqu %%ymm0, (%2)\n\t vzeroupper");
        for (i = 0; i < 8; i++)
            ok &= q[i] == 2 * d[i];
        break;
    default:
        TRY("movq (%1), %%mm0\n\t pfadd %%mm0, %%mm0\n\t"
            "movq %%mm0, (%2)\n\t femms");
        ok = r[0] == 2 && r[1] == 4;
        break;
    }
    return g_hits ? 1 : ok ? 0 : 2;
}

static void probe_runs(void)
{
    static const char *const res[3] = { "ok", "fault", "wrong" };
    int i, v;

    printf("RUN");
    for (i = 0; i < F_COUNT; i++) {
        v = try_insn(i);
        runs[i] = v == 0;
        printf(" %s=%s", fname[i], res[v]);
    }
    printf("\n");
    g_avx = runs[F_AVX];
}

/* CPUID against execution: what is reported must run */
static void test_caps(void)
{
    int i, ok = 1;

    for (i = 0; i < F_COUNT; i++)
        ok &= !caps[i] || runs[i];
    report("caps", ok);
    report("avx_xcr0", !runs[F_AVX] || (xcr0 & 6) == 6);
}

/* vectors set before DOS calls must be the same after them */
static void dos_calls(void)
{
    int i;

    for (i = 0; i < 4; i++) {
        printf("DOS call %d\n", i);
        fflush(stdout);
        GetFileAttributesA("C:\\");
        Sleep(30);
    }
}

static void vload(int ymm, const BYTE *p)
{
    g_stride = ymm ? 32 : 16;
    if (ymm)
        yload(p);
    else
        xload(p);
}

static void vstore(int ymm, BYTE *p)
{
    memset(p, 0, 256);
    if (ymm)
        ystore(p);
    else
        xstore(p);
}

static void test_dos(int ymm)
{
    vload(ymm, pat);
    dos_calls();
    vstore(ymm, out);
    report(ymm ? "ymm_dos" : "xmm_dos",
           !memcmp(out, pat, ymm ? 256 : 128));
}

/* a fault whose handler destroys the registers */
static void test_fault(int ymm, int kind)
{
    char name[16];

    sprintf(name, "%s_%s", ymm ? "ymm" : "xmm", fkind[kind]);
    g_mode = M_DESTROY;
    g_hits = 0;
    g_ctxok = 0;
    vload(ymm, pat);
    faults[kind]();
    vstore(ymm, out);
    g_mode = M_PROBE;
    report(name, g_hits == 1 && g_ctxok
           && !memcmp(out, pat, ymm ? 256 : 128));
}

/* the handler changes XMM3 and the reserved MXCSR bits */
static void test_modify(int ymm)
{
    BYTE want[256];
    DWORD mx = 0;

    memcpy(want, pat, sizeof want);
    memcpy(want + 3 * (ymm ? 32 : 16), pat2, 16);
    g_mode = M_MODIFY;
    g_hits = 0;
    vload(ymm, pat);
    fault_de();
    __asm__ __volatile__("stmxcsr %0" : "=m"(mx));
    vstore(ymm, out);
    g_mode = M_PROBE;
    report(ymm ? "ymm_mod" : "xmm_mod",
           g_hits == 1 && !(mx & 0xFFFF0000UL)
           && !memcmp(out, want, ymm ? 256 : 128));
}

/* x87: three values and a control word survive a fault */
static void test_x87(int kind)
{
    static const double v[3] = { 1.5, -2.25, 3.125 };
    static const WORD cw = 0x027F;
    double o[3] = { 0, 0, 0 };
    WORD cw2 = 0;
    char name[16];

    g_mode = M_DESTROY;
    g_hits = 0;
    __asm__ __volatile__("fninit\n\t fldcw %1\n\t"
                         "fldl 16(%0)\n\t fldl 8(%0)\n\t"
                         "fldl (%0)"
                         : : "r"(v), "m"(cw));
    faults[kind]();
    __asm__ __volatile__("fnstcw %1\n\t fstpl (%0)\n\t"
                         "fstpl 8(%0)\n\t fstpl 16(%0)"
                         : : "r"(o), "m"(cw2) : "memory");
    g_mode = M_PROBE;
    sprintf(name, "x87_%s", fkind[kind]);
    report(name, g_hits == 1 && cw2 == cw && o[0] == v[0]
           && o[1] == v[1] && o[2] == v[2]);
}

/* CONTEXT_EXTENDED_REGISTERS only when SSE state is saved */
static void test_flags(void)
{
    DWORD want = 0x1000FUL | (runs[F_SSE] ? CTX_EXT : 0);

    g_mode = M_DESTROY;
    fault_de();
    g_mode = M_PROBE;
    printf("CTXFLAGS %lX\n", g_flags);
    report("ctxflags", g_flags == want);
}

static void fill(void)
{
    int i;

    for (i = 0; i < 256; i++)
        pat[i] = (BYTE)(i * 37 + 11);
    for (i = 0; i < 16; i++)
        pat2[i] = (BYTE)(i * 53 + 0xA5);
}

int main(void)
{
    int kind, ymm;

    SetUnhandledExceptionFilter(flt);
    fill();
    has_cpuid = cpuid_present();
    read_caps();
    print_caps();
    probe_runs();
    test_caps();
    test_flags();
    for (kind = 0; kind < 2; kind++)
        test_x87(kind);
    for (ymm = 0; ymm < 2; ymm++) {
        if (!runs[ymm ? F_AVX : F_SSE])
            continue;
        test_dos(ymm);
        for (kind = 0; kind < 2; kind++)
            test_fault(ymm, kind);
        test_modify(ymm);
    }
    printf("DONE fails=%d\n", fails);
    return fails;
}
