/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Common definitions of the Win32 DLLs (docs/WIN32.MD): types,
 * the calling convention, DOS and DPMI calls and the internal
 * interfaces between the modules. Built by BUILD.PY with
 * MinGW-w64 GCC, no C runtime; the DOS and DPMI calls are
 * inline asm.
 */
#ifndef W32_H
#define W32_H

#define WINAPI __stdcall
#define NULL 0

typedef unsigned long DWORD;
typedef unsigned short WORD;
typedef unsigned char BYTE;
typedef int BOOL;
typedef void *HANDLE;
typedef void *LPVOID;
typedef unsigned UINT;

#define FALSE 0
#define TRUE 1
#define INVALID_HANDLE_VALUE ((HANDLE)-1L)

#define ERROR_FILE_NOT_FOUND 2
#define ERROR_ACCESS_DENIED 5
#define ERROR_INVALID_HANDLE 6
#define ERROR_NOT_ENOUGH_MEMORY 8
#define ERROR_FILE_EXISTS 80
#define ERROR_INVALID_PARAMETER 87
#define ERROR_BUFFER_OVERFLOW 111
#define ERROR_INSUFFICIENT_BUFFER 122
#define ERROR_ALREADY_EXISTS 183
#define ERROR_INVALID_ADDRESS 487
#define ERROR_MOD_NOT_FOUND 126
#define ERROR_PROC_NOT_FOUND 127
#define ERROR_ENVVAR_NOT_FOUND 203
#define ERROR_NO_UNICODE_TRANSLATION 1113

/* registers of one INT 21h or 31h call, cf is -1 on failure */
struct dregs {
    DWORD eax, ebx, ecx, edx, esi, edi, cf;
};

/*
 * name(r): one software interrupt with the registers of r; CF
 * ends up in r->cf. PRE runs before it: for INT 21h with
 * AH = 71h (LFN) it presets CF, a DOS without the LFN API
 * leaves it set.
 */
#define DR_FUNC(name, pre, insn) \
static __inline__ void name(struct dregs *r) \
{ \
    __asm__ __volatile__( \
        "push %%ebp\n\tmov %%eax, %%ebp\n\t" \
        "mov (%%ebp), %%eax\n\tmov 4(%%ebp), %%ebx\n\t" \
        "mov 8(%%ebp), %%ecx\n\tmov 12(%%ebp), %%edx\n\t" \
        "mov 16(%%ebp), %%esi\n\tmov 20(%%ebp), %%edi\n\t" \
        pre insn "\n\t" \
        "mov %%eax, (%%ebp)\n\tmov %%ebx, 4(%%ebp)\n\t" \
        "mov %%ecx, 8(%%ebp)\n\tmov %%edx, 12(%%ebp)\n\t" \
        "mov %%esi, 16(%%ebp)\n\tmov %%edi, 20(%%ebp)\n\t" \
        "sbb %%eax, %%eax\n\tmov %%eax, 24(%%ebp)\n\t" \
        "pop %%ebp" \
        : "+a"(r) : : "ebx", "ecx", "edx", "esi", "edi", \
        "memory", "cc"); \
}

DR_FUNC(dos21, "push %%eax\n\tsub $0x71, %%ah\n\t"
        "cmp $1, %%ah\n\tpop %%eax\n\t", "int $0x21")
DR_FUNC(dpmi31, "", "int $0x31")
DR_FUNC(int10, "", "int $0x10")
DR_FUNC(int2f, "", "int $0x2F")

/* DPMI 0300h real mode call structure */
typedef struct RmRegs {
    DWORD edi, esi, ebp, rsv, ebx, edx, ecx, eax;
    WORD flags, es, ds, fs, gs, ip, cs, sp, ss;
} RmRegs;

typedef char chk_rmregs[
    (sizeof(RmRegs) >= 50 && sizeof(RmRegs) <= 52) ? 1 : -1];

/*
 * simulate INT 21h in real mode with ES:EDI = rm, -1 on
 * failure
 */
static __inline__ int dpmi_rm21(RmRegs *rm)
{
    int rc;

    __asm__ __volatile__("push %%es\n\tpush %%ds\n\tpop %%es\n\t"
                         "mov $0x300, %%eax\n\t"
                         "mov $0x21, %%ebx\n\t"
                         "xor %%ecx, %%ecx\n\tint $0x31\n\t"
                         "pop %%es\n\tsbb %%eax, %%eax"
                         : "=&a"(rc), "+D"(rm)
                         : : "ebx", "ecx", "memory", "cc");
    return rc;
}

/*
 * DPMI 0900h disables virtual interrupts and returns the old
 * IF in bit 0 of AL; 0901h re-enables them when st != 0
 * (already off when 0). POPF is not used: a DPMI client may
 * not change IF with it (the host keeps a virtual flag).
 */
static __inline__ int w32_ints_off(void)
{
    int st;

    __asm__ __volatile__("int $0x31"
                         : "=a"(st) : "0"(0x900)
                         : "memory", "cc");
    return st & 1;
}

static __inline__ void w32_ints_back(int st)
{
    if (st) {
        int ax = 0x901;

        __asm__ __volatile__("int $0x31" : "+a"(ax) :
                             : "memory", "cc");
    }
}

/*
 * Debug build (-dW32TRACE): every exported function prints its
 * name before it runs, to find where a program stops.
 */
#ifdef W32TRACE
static __inline__ void w32_trace(const char *text)
{
    __asm__ __volatile__("push %%eax\n\tmov $9, %%ah\n\t"
                         "int $0x21\n\tpop %%eax"
                         : : "d"(text) : "memory", "cc");
}
#define W32T(n) w32_trace("<" n ">$")
#define W32V(tag, v) w32_val(tag "=$", (DWORD)(v))
extern void w32_val(const char *tag, DWORD v);
#else
#define W32T(n)
#define W32V(tag, v)
#endif

/* kernel32.c */
extern void w32_seterr(DWORD error);
extern void w32_zero(void *p, DWORD bytes);
extern void w32_copy(void *dst, const void *src, DWORD bytes);
extern char *w32_psp(void);

/* k32str.c: UTF-16 path -> 270 byte buffer, FALSE + error */
extern BOOL w32_narrow(const WORD *w, char *a);

/* k32file.c: HANDLE = 4 * (DOS handle + 1), objects >= 10000h */
extern HANDLE w32_hdos(int dos);
extern int w32_dosh(HANDLE h);
extern DWORD w32_doserr(const struct dregs *r);

/* k32mem.c: zero filled DPMI blocks, handle 0 = failure */
extern void *w32_pages(DWORD bytes, DWORD *handle);
extern void w32_freepages(DWORD handle);
extern void w32_memfree(void);

/* k32obj.c: kernel objects (events) */
extern BOOL w32_objclose(HANDLE h);
extern void w32_objfree(void);

/* k32env.c: the environment block */
extern void w32_envfree(void);

/* k32fs.c: DOS call with an LFN function first, a plain one when
   the LFN API is absent (AX = 7100h); r keeps its input */
extern void w32_dos2(struct dregs *r, DWORD lfnax,
                     DWORD plainax);

/* k32cp.c (generated): upper half of a single byte code page,
   NULL for Latin-1 (and for unknown pages) */
extern const WORD *w32_cptab(DWORD cp);

/* k32str.c / k32txt.c: text */
extern DWORD w32_realcp(DWORD cp);
extern DWORD w32_upper(DWORD c);
extern DWORD w32_lower(DWORD c);

/* k32heap.c: heaps */
extern void w32_heapfree(void);

/* k32teb.c: TEB and PEB, FS */
extern DWORD *w32_tebp(void);
extern void w32_tebtls(DWORD table);
extern void WINAPI ExitProcess(UINT code);
extern int WINAPI UnhandledExceptionFilter(void *info);
extern DWORD WINAPI GetCurrentProcessId(void);
extern HANDLE WINAPI GetProcessHeap(void);
extern DWORD *w32_errp(void);
extern DWORD w32_tebinit(DWORD image, DWORD pid, DWORD heap);
extern void w32_tebfree(void);

/* k32exc.c: exceptions */
extern void w32_excinit(void);
extern void w32_excfree(void);

/* k32tls.c: TLS slots and the static TLS of the program */
extern void w32_tlsfree(void);

#endif
