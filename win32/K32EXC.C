/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * KERNEL32.DLL: structured exception handling (docs/WIN32.MD,
 * task 205). DPMI exceptions become EXCEPTION_RECORD + CONTEXT
 * on the faulting stack (K32EXA.ASM), the FS:[0] chain is
 * walked, RaiseException and the unhandled exception filter.
 */
#include "W32.H"

#define EXC_COUNT 18
#define CTX_SIZE 0x2CC
#define EXC_UD 6
#define EXC_NM 7
#define EXC_GP 13
#define EXC_MF 16
#define EXC_NONCONT 1
#define EXC_UNWINDING 2
#define EXC_EXIT_UNWIND 4
#define DISP_CONTINUE 0
#define DISP_SEARCH 1
#define DISP_COLLIDED 3

typedef struct ExcRecord {
    DWORD code, flags;
    struct ExcRecord *next;
    void *address;
    DWORD nparams;
    DWORD info[15];
} ExcRecord;

typedef struct Context {
    DWORD flags, dr[6], fp[28];
    DWORD gs, fs, es, ds, edi, esi, ebx, edx, ecx, eax;
    DWORD ebp, eip, cs, eflags, esp, ss;
    BYTE ext[512];
} Context;

typedef struct ExcPointers {
    ExcRecord *rec;
    Context *ctx;
} ExcPointers;

typedef struct Handler {
    DWORD sel, off;
} Handler;

typedef int (__cdecl * SehProc)(ExcRecord *, void *, Context *,
                                void *);
typedef int (WINAPI * Filter)(ExcPointers *);

extern char w32_excstubs[];
extern char w32_fxbad[];
extern void __cdecl w32_resume(Context *ctx);
extern int __cdecl w32_cpumode(void);
extern int __cdecl w32_x87probe(void);
extern void w32_gpbad(void);
extern void __cdecl w32_fpinit(void);
extern void w32_nmbad(void);
extern void w32_x87irq(void);
extern void __cdecl w32_x87clr(void);
extern int __cdecl w32_x87ne(void);
extern void __cdecl w32_x87neclr(void);
extern void w32_nebad(void);
extern volatile BYTE w32_x87pend;
extern WORD w32_x87ds;
extern struct X87Old {
    DWORD off;
    WORD sel;
} w32_x87old;

/* K32EXA.ASM: bit 0 FXSAVE, bit 1 XSAVE of the YMM halves */
DWORD w32_exmode;

static __inline__ DWORD get_cs(void)
{
    DWORD cs;

    __asm__ __volatile__("xor %0, %0\n\t"
                         "mov %%cs, %w0" : "=r"(cs));
    return cs;
}

static __inline__ DWORD get_ds(void)
{
    DWORD ds;

    __asm__ __volatile__("xor %0, %0\n\t"
                         "mov %%ds, %w0" : "=r"(ds));
    return ds;
}

/* exception number -> NT status, 0 = not hooked */
static const DWORD codes[EXC_COUNT] = {
    0xC0000094UL, 0, 0, 0, 0xC0000095UL, 0xC000008CUL,
    0xC000001DUL, 0, 0, 0, 0, 0,
    0xC00000FDUL, 0xC0000005UL, 0xC0000005UL, 0, 0xC0000090UL,
    0x80000002UL
};

/* x87 error codes by SW bit: IE, DE, ZE, OE, UE, PE */
static const DWORD fpcodes[6] = {
    0xC0000090UL, 0xC000008DUL, 0xC000008EUL, 0xC0000091UL,
    0xC0000093UL, 0xC000008FUL
};

static Filter filter;
static Handler *oldh;
static DWORD oldhandle;
static int hooked;
static DWORD irqvec;
static Handler oldirq;
static int x87ne, mf_ok;

/* DPMI vector calls: ax 2/3 exception, 4/5 interrupt */
static void getvec(DWORD ax, DWORD n, Handler *h)
{
    struct dregs r;

    w32_zero(&r, sizeof r);
    r.eax = ax;
    r.ebx = n;
    dpmi31(&r);
    h->sel = r.ecx & 0xFFFF;
    h->off = r.edx;
}

static int setvec(DWORD ax, DWORD n, DWORD sel, DWORD off)
{
    struct dregs r;

    w32_zero(&r, sizeof r);
    r.eax = ax;
    r.ebx = n;
    r.ecx = sel;
    r.edx = off;
    dpmi31(&r);
    return !r.cf;
}

/* hooks exception n; the old handler goes to *old if given */
static int exchandler(DWORD n, DWORD sel, DWORD off,
                      Handler *old)
{
    if (old)
        getvec(0x0202, n, old);
    return setvec(0x0203, n, sel, off);
}

/*
 * Sets the Win32 x87 control word (53-bit precision, masked)
 * under a temporary #NM handler in case CR0.EM is set.
 */
static void init_fpu(void)
{
    Handler h;

    exchandler(EXC_NM, get_cs(), (DWORD)w32_nmbad, &h);
    w32_fpinit();
    exchandler(EXC_NM, h.sel, h.off, NULL);
}

/*
 * Sets w32_exmode; the trial SSE instruction runs under a
 * temporary #UD handler (the host decides about CR4.OSFXSR).
 */
static void probe_cpu(void)
{
    Handler h;

    exchandler(EXC_UD, get_cs(), (DWORD)w32_fxbad, &h);
    w32_exmode = (DWORD)w32_cpumode();
    exchandler(EXC_UD, h.sel, h.off, NULL);
}

/*
 * x87 errors: prefer CR0.NE + #MF (exception 16) when EXC_MF
 * is hooked and CR0.NE sticks; else fall back to IRQ 13
 * (slave PIC base + 5) arming CR0.MP and TS for #NM (7).
 * Probes run under a temporary #GP handler.
 */
static void x87_hook(void)
{
    Handler h;
    struct dregs r;
    int ok;

    x87ne = 0;
    if (mf_ok) {
        exchandler(EXC_GP, get_cs(), (DWORD)w32_nebad, &h);
        x87ne = w32_x87ne();
        exchandler(EXC_GP, h.sel, h.off, NULL);
        if (x87ne)
            return;
    }
    exchandler(EXC_GP, get_cs(), (DWORD)w32_gpbad, &h);
    ok = w32_x87probe();
    exchandler(EXC_GP, h.sel, h.off, NULL);
    if (!ok)
        return;
    w32_zero(&r, sizeof r);
    r.eax = 0x0400;
    dpmi31(&r);
    irqvec = (r.edx & 0xFF) + 5;
    w32_x87ds = (WORD)get_ds();
    getvec(0x0202, EXC_NM, &oldh[EXC_NM]);
    w32_x87old.off = oldh[EXC_NM].off;
    w32_x87old.sel = (WORD)oldh[EXC_NM].sel;
    getvec(0x0204, irqvec, &oldirq);
    exchandler(EXC_NM, get_cs(),
               (DWORD)w32_excstubs + 16 * EXC_NM, NULL);
    setvec(0x0205, irqvec, get_cs(), (DWORD)w32_x87irq);
}

/* clears the x87 error flags, keeps the registers: FNSAVE and
   FRSTOR also reset the busy latch of an emulated FPU, FNCLEX
   alone does not on QEMU */
static void clear_flags(void)
{
    WORD env[54];

    __asm__ __volatile__("fnsave %0" : "=m"(env));
    env[2] &= ~0xFF;
    __asm__ __volatile__("frstor %0" : : "m"(env));
}

/* Restores CR0.NE or IRQ 13 / #NM and clears x87 error flags
   (so the next program does not inherit a pending error). */
static void x87_unhook(void)
{
    if (x87ne) {
        clear_flags();
        if (x87ne == 2)
            w32_x87neclr();
        x87ne = 0;
        return;
    }
    if (!irqvec)
        return;
    setvec(0x0205, irqvec, oldirq.sel, oldirq.off);
    if (w32_x87pend)
        w32_x87clr();
    clear_flags();
    exchandler(EXC_NM, oldh[EXC_NM].sel, oldh[EXC_NM].off,
               NULL);
    irqvec = 0;
}

/* the error code of the unmasked x87 flags, 0 = none */
static DWORD fpcode(const Context *c)
{
    DWORD err = c->fp[1] & ~c->fp[0] & 0x3F;
    int i = 0;

    if (err & 1 && c->fp[1] & 0x40)
        return 0xC0000092UL;
    if (!err)
        return 0;
    while (!(err >> i & 1))
        i++;
    return fpcodes[i];
}

static void hex8(char *s, DWORD v)
{
    int i;

    for (i = 0; i < 8; i++)
        s[i] = "0123456789ABCDEF"[(v >> (28 - 4 * i)) & 15];
}

/* the process ends with the exception code (low byte) */
static void die(const ExcRecord *rec)
{
    static char msg[] =
        "\r\nUnhandled exception XXXXXXXX at XXXXXXXX\r\n$";
    struct dregs r;

    hex8(msg + 22, rec->code);
    hex8(msg + 34, (DWORD)rec->address);
    w32_zero(&r, sizeof r);
    r.eax = 0x0900;
    r.edx = (DWORD)msg;
    dos21(&r);
    ExitProcess(rec->code);
}

/* returns 1 when a frame handled the exception */
static int seh_walk(ExcRecord *rec, Context *ctx)
{
    DWORD *teb = w32_tebp();
    DWORD *fr, prev = 0, dc[2];
    ExcRecord again;
    int d;

    if (teb == NULL)
        return 0;
    for (fr = (DWORD *)teb[0]; (DWORD)fr != 0xFFFFFFFFUL;
            fr = (DWORD *)fr[0]) {
        if ((DWORD)fr & 3 || (DWORD)fr <= prev ||
                (DWORD)fr < 0x1000UL || (DWORD)fr >= teb[1] ||
                fr[1] == 0)
            break;
        prev = (DWORD)fr;
        d = ((SehProc)fr[1])(rec, fr, ctx, dc);
        if (d != DISP_CONTINUE)
            continue;
        if (!(rec->flags & EXC_NONCONT))
            return 1;
        w32_zero(&again, sizeof again);
        again.code = 0xC0000025UL;
        again.flags = EXC_NONCONT;
        again.next = rec;
        again.address = rec->address;
        if (!seh_walk(&again, ctx))
            die(&again);
        die(rec);
    }
    return 0;
}

/*
 * Calls the handlers of the frames below target (all of them for
 * NULL) with EH_UNWINDING and unlinks each frame; the target
 * stays the head of the chain.
 */
void WINAPI RtlUnwind(void *target, void *ip, void *record,
                      DWORD value)
{
    ExcRecord own, again, *rec = record;
    Context ctx;
    DWORD *teb = w32_tebp(), *fr, dc[2];
    W32T("RtlUnwind");

    if (teb == NULL)
        return;
    w32_zero(&ctx, sizeof ctx);
    ctx.flags = 0x10007UL;
    ctx.eax = value;
    ctx.eip = (DWORD)ip;
    if (rec == NULL) {
        w32_zero(&own, sizeof own);
        own.code = 0xC0000027UL;
        rec = &own;
    }
    rec->flags |= EXC_UNWINDING;
    if (target == NULL)
        rec->flags |= EXC_EXIT_UNWIND;
    for (fr = (DWORD *)teb[0]; (void *)fr != target &&
            (DWORD)fr != 0xFFFFFFFFUL; fr = (DWORD *)fr[0]) {
        if (target != NULL && (DWORD)fr > (DWORD)target)
            break;
        dc[0] = 0;
        if (((SehProc)fr[1])(rec, fr, &ctx, dc) == DISP_COLLIDED)
            fr = (DWORD *)dc[0];
        teb[0] = fr[0];
    }
    if (target == NULL || (void *)fr == target)
        return;
    w32_zero(&again, sizeof again);
    again.code = 0xC0000029UL;
    again.flags = EXC_NONCONT;
    again.next = rec;
    if (!seh_walk(&again, &ctx))
        die(&again);
    die(rec);
}

/* no frame handled it: the filter decides (-1 = resume) */
static int unhandled_ends(ExcRecord *rec, Context *ctx)
{
    ExcPointers p;

    p.rec = rec;
    p.ctx = ctx;
    return UnhandledExceptionFilter(&p) != -1;
}

/* entered on the faulting stack from a K32EXA.ASM stub */
void __cdecl w32_dispatch(ExcRecord *rec, Context *ctx, DWORD n)
{
    DWORD fc;

    w32_zero(rec, sizeof *rec);
    rec->code = codes[n];
    rec->address = (void *)ctx->eip;
    if (n == EXC_NM || n == EXC_MF) {
        fc = fpcode(ctx);
        if (fc)
            rec->code = fc;
        if (!rec->code)
            w32_resume(ctx);
        if (fc && ctx->fp[3])
            rec->address = (void *)ctx->fp[3];
    }
    if (n == 13 || n == 14)
        rec->nparams = 2;
    if (!seh_walk(rec, ctx) && unhandled_ends(rec, ctx))
        die(rec);
    w32_resume(ctx);
}

void WINAPI RaiseException(DWORD code, DWORD flags, DWORD n,
                           const DWORD *args)
{
    ExcRecord rec;
    Context ctx;
    DWORD i;
    W32T("RaiseException");

    w32_zero(&rec, sizeof rec);
    w32_zero(&ctx, sizeof ctx);
    rec.code = code;
    rec.flags = flags & EXC_NONCONT;
    rec.nparams = n > 15 ? 15 : n;
    for (i = 0; i < rec.nparams && args; i++)
        rec.info[i] = args[i];
    if (!seh_walk(&rec, &ctx) && unhandled_ends(&rec, &ctx))
        die(&rec);
}

void *WINAPI SetUnhandledExceptionFilter(void *f)
{
    void *old = filter;
    W32T("SetUnhandledExceptionFilter");

    filter = (Filter)f;
    return old;
}

/* EXCEPTION_EXECUTE_HANDLER (1) ends the process */
int WINAPI UnhandledExceptionFilter(void *info)
{
    W32T("UnhandledExceptionFilter");
    return filter ? filter((ExcPointers *)info) : 1;
}

void w32_excinit(void)
{
    DWORD n;
    int r;

    init_fpu();
    oldh = w32_pages(EXC_COUNT * sizeof(Handler),
                     &oldhandle);
    if (oldh == NULL)
        return;
    hooked = 1;
    probe_cpu();
    mf_ok = 0;
    for (n = 0; n < EXC_COUNT; n++)
        if (codes[n]) {
            r = exchandler(n, get_cs(),
                           (DWORD)w32_excstubs + 16 * n,
                           &oldh[n]);
            if (n == EXC_MF)
                mf_ok = r;
        }
    x87_hook();
}

void w32_excfree(void)
{
    DWORD n;

    if (!hooked)
        return;
    x87_unhook();
    for (n = 0; n < EXC_COUNT; n++)
        if (codes[n])
            exchandler(n, oldh[n].sel, oldh[n].off, NULL);
    w32_freepages(oldhandle);
    hooked = 0;
}
