/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Automated torture tests and micro-benchmarks for ZRDX
 * Win32/CRT 32-bit assembly primitives (MEMSTR.ASM), hot-path
 * optimizations (KERNEL32 heap/file/time/TLS, MSVCRT/UCRTBASE
 * stdio/float/math/SEH), and flat-memory NULL/IVT safety
 * guards.
 * Prints "OPT: ok" or "OPT: fail NNN".
 */
#define TNAME "OPT"
#include "tcheck.h"

typedef unsigned char BYTE;
typedef unsigned short WORD;
typedef unsigned short WCHAR;
typedef unsigned long DWORD;
typedef long LONG;
typedef int BOOL;
typedef void *HANDLE;

#define INVALID_HANDLE_VALUE ((HANDLE)-1L)
#define STD_OUTPUT_HANDLE 0xFFFFFFF5UL
#define GENERIC_READ 0x80000000UL
#define GENERIC_WRITE 0x40000000UL
#define CREATE_ALWAYS 2UL
#define OPEN_EXISTING 3UL
#define FILE_ATTRIBUTE_NORMAL 0x80UL
#define HEAP_ZERO_MEMORY 8UL
#define MEM_COMMIT 0x1000UL
#define MEM_RELEASE 0x8000UL
#define PAGE_READWRITE 4UL

typedef struct ULARGE_S {
    DWORD lo;
    DWORD hi;
} ULARGE_S;

typedef struct MBI_S {
    void *BaseAddress;
    void *AllocationBase;
    DWORD AllocationProtect;
    DWORD RegionSize;
    DWORD State;
    DWORD Protect;
    DWORD Type;
} MBI_S;

typedef char chk_mbi_sz[sizeof(MBI_S) == 28 ? 1 : -1];

extern HANDLE __stdcall GetStdHandle(DWORD);
extern BOOL __stdcall WriteFile(HANDLE, const void *, DWORD,
                                DWORD *, void *);
extern BOOL __stdcall ReadFile(HANDLE, void *, DWORD, DWORD *,
                               void *);
extern HANDLE __stdcall CreateFileA(const char *, DWORD, DWORD,
                                    void *,
                                    DWORD, DWORD, HANDLE);
extern BOOL __stdcall CloseHandle(HANDLE);
extern BOOL __stdcall DeleteFileA(const char *);
extern BOOL __stdcall GetFileSizeEx(HANDLE, ULARGE_S *);
extern DWORD __stdcall GetCurrentDirectoryA(DWORD, char *);
extern DWORD __stdcall GetTempPathA(DWORD, char *);
extern DWORD __stdcall GetEnvironmentVariableW(const WCHAR *,
                                               WCHAR *, DWORD);
extern BOOL __stdcall SetEnvironmentVariableW(const WCHAR *,
                                              const WCHAR *);
extern DWORD __stdcall GetLastError(void);

extern HANDLE __stdcall GetProcessHeap(void);
extern HANDLE __stdcall HeapCreate(DWORD, DWORD, DWORD);
extern BOOL __stdcall HeapDestroy(HANDLE);
extern void *__stdcall HeapAlloc(HANDLE, DWORD, DWORD);
extern void *__stdcall HeapReAlloc(HANDLE, DWORD, void *, DWORD);
extern BOOL __stdcall HeapFree(HANDLE, DWORD, void *);
extern DWORD __stdcall HeapSize(HANDLE, DWORD, const void *);
extern DWORD __stdcall HeapCompact(HANDLE, DWORD);

extern void *__stdcall VirtualAlloc(void *, DWORD, DWORD, DWORD);
extern BOOL __stdcall VirtualFree(void *, DWORD, DWORD);
extern DWORD __stdcall VirtualQuery(const void *, MBI_S *,
                                    DWORD);

extern void __stdcall InitializeCriticalSection(void *);
extern void __stdcall EnterCriticalSection(void *);
extern void __stdcall LeaveCriticalSection(void *);
extern void __stdcall DeleteCriticalSection(void *);
extern LONG __stdcall InterlockedIncrement(LONG *);
extern LONG __stdcall InterlockedDecrement(LONG *);
extern LONG __stdcall InterlockedExchange(LONG *, LONG);
extern LONG __stdcall InterlockedExchangeAdd(LONG *, LONG);
extern LONG __stdcall InterlockedCompareExchange(LONG *, LONG,
                                                 LONG);

extern BOOL __stdcall QueryPerformanceCounter(ULARGE_S *);
extern DWORD __stdcall GetTickCount(void);
extern void __stdcall Sleep(DWORD);

extern int __stdcall lstrlenA(const char *);
extern int __stdcall lstrlenW(const WCHAR *);
extern char *__stdcall lstrcpyA(char *, const char *);
extern WCHAR *__stdcall lstrcpyW(WCHAR *, const WCHAR *);
extern char *__stdcall lstrcatA(char *, const char *);
extern int __stdcall lstrcmpA(const char *, const char *);

extern void __stdcall NtFill(void *, DWORD, BYTE);
extern void __stdcall NtMove(void *, const void *, DWORD);
extern void __stdcall NtZero(void *, DWORD);

extern WCHAR **__stdcall ShArgv(const WCHAR *, int *);
extern LONG __stdcall ShFolderA(HANDLE, int, HANDLE, DWORD,
                                char *);
extern BOOL __stdcall ShSpecialA(HANDLE, char *, int, BOOL);

extern BYTE __stdcall AdRandom(void *, DWORD);
extern BOOL __stdcall AdUserA(char *, DWORD *);

extern void *__cdecl memcpy(void *, const void *, unsigned);
extern void *__cdecl memmove(void *, const void *, unsigned);
extern void *__cdecl memset(void *, int, unsigned);
extern int __cdecl memcmp(const void *, const void *, unsigned);
extern void *__cdecl memchr(const void *, int, unsigned);
extern unsigned __cdecl strlen(const char *);
extern char *__cdecl strcpy(char *, const char *);
extern char *__cdecl strncpy(char *, const char *, unsigned);
extern char *__cdecl strcat(char *, const char *);
extern int __cdecl strcmp(const char *, const char *);
extern int __cdecl strncmp(const char *, const char *, unsigned);
extern char *__cdecl strchr(const char *, int);
extern char *__cdecl strrchr(const char *, int);
extern unsigned __cdecl wcslen(const WCHAR *);
extern WCHAR *__cdecl wcscpy(WCHAR *, const WCHAR *);
extern int __cdecl wcscmp(const WCHAR *, const WCHAR *);
extern WCHAR *__cdecl wcschr(const WCHAR *, WCHAR);

extern void *__cdecl malloc(unsigned);
extern void __cdecl free(void *);
extern void *__cdecl fopen(const char *, const char *);
extern int __cdecl fclose(void *);
extern int __cdecl fflush(void *);
extern unsigned __cdecl fread(void *, unsigned, unsigned,
                              void *);
extern unsigned __cdecl fwrite(const void *, unsigned, unsigned,
                               void *);
extern int __cdecl sprintf(char *, const char *, ...);
extern int __cdecl _snprintf(char *, unsigned, const char *,
                             ...);
extern int __cdecl _snwprintf(WCHAR *, unsigned, const WCHAR *,
                              ...);
extern int __cdecl _scprintf(const char *, ...);
extern WCHAR *__cdecl _ltow(long, WCHAR *, int);
extern WCHAR *__cdecl _itow(int, WCHAR *, int);
extern double __cdecl modf(double, double *);
extern double __cdecl floor(double);
extern double __cdecl ceil(double);
extern double __cdecl sqrt(double);
extern double __cdecl tan(double);
extern int __cdecl _isnan(double);
extern int __cdecl _finite(double);
extern void __cdecl _fpreset(void);
extern unsigned __cdecl _clearfp(void);
extern int __cdecl _setjmp(DWORD *);
extern void __cdecl longjmp(DWORD *, int);

extern void *__cdecl ucrt_iob(unsigned);
extern unsigned __cdecl ucrt_fwrite(const void *, unsigned,
                                    unsigned, void *);
extern int __cdecl ucrt_fflush(void *);

extern DWORD read_eflags(void);
#pragma aux read_eflags = \
    "pushfd" \
    "pop eax" \
    value [eax];

extern DWORD fs_get0(void);
#pragma aux fs_get0 = \
    "mov eax, fs:[0]" \
    value [eax];

extern void fs_set0(DWORD v);
#pragma aux fs_set0 = \
    "mov fs:[0], eax" \
    parm [eax];

extern void fpu_stenv(DWORD *env);
#pragma aux fpu_stenv = \
    "fnstenv [eax]" \
    parm [eax];

extern void fpu_push2(void);
#pragma aux fpu_push2 = \
    "fld1" \
    "fld1";

int fltused_;
char _8087 = 3;
void * volatile opt_anchor = (void *)&opt_anchor;

static void say(const char *s)
{
    DWORD n = 0, w;

    while (s[n])
        n++;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), s, n, &w, 0);
}

static BYTE pat_byte(unsigned idx)
{
    return (BYTE)(((idx * 73U) ^ 0xA5U) + 17U);
}

static void ref_fill(BYTE *p, unsigned n, BYTE v)
{
    unsigned i;

    for (i = 0; i < n; i++)
        p[i] = v;
}

static int ref_eq(const BYTE *a, const BYTE *b, unsigned n)
{
    unsigned i;

    for (i = 0; i < n; i++) {
        if (a[i] != b[i])
            return 0;
    }
    return 1;
}

static void memstr_tests(void)
{
    BYTE src[128], dst[128], work[160], ref[160];
    char sbuf[128], sbuf2[128];
    WCHAR wbuf[64], wbuf2[64];
    unsigned da, sa, len, off, i;
    void *rv;

    /* 1. memcpy across alignments 0..7 and lengths 0..65 */
    for (i = 0; i < sizeof(src); i++)
        src[i] = pat_byte(i);
    for (da = 0; da < 8; da++) {
        for (sa = 0; sa < 8; sa++) {
            for (len = 0; len <= 65; len++) {
                ref_fill(dst, sizeof(dst), 0xCC);
                rv = memcpy(dst + 8 + da, src + 8 + sa, len);
                if (rv != (void *)(dst + 8 + da))
                    fail();
                if ((read_eflags() & 0x400UL) != 0)
                    fail();
                for (i = 0; i < 8 + da; i++)
                    if (dst[i] != 0xCC)
                        fail();
                if (!ref_eq(dst + 8 + da, src + 8 + sa, len))
                    fail();
                for (i = 8 + da + len; i < sizeof(dst); i++)
                    if (dst[i] != 0xCC)
                        fail();
            }
        }
    }
    CHECK(1);

    /* 2. memmove forward and backward overlapping copies */
    for (off = 0; off <= 13; off++) {
        for (len = 0; len <= 65; len++) {
            /* Backward overlap: dst > src */
            for (i = 0; i < sizeof(work); i++) {
                work[i] = pat_byte(i);
                ref[i] = work[i];
            }
            for (i = len; i > 0; i--)
                ref[16 + off + i - 1] = ref[16 + i - 1];
            rv = memmove(work + 16 + off, work + 16, len);
            if (rv != (void *)(work + 16 + off))
                fail();
            if ((read_eflags() & 0x400UL) != 0)
                fail();
            if (!ref_eq(work, ref, sizeof(work)))
                fail();

            /* Forward overlap: dst < src */
            for (i = 0; i < sizeof(work); i++) {
                work[i] = pat_byte(i + 31U);
                ref[i] = work[i];
            }
            for (i = 0; i < len; i++)
                ref[16 + i] = ref[16 + off + i];
            rv = memmove(work + 16, work + 16 + off, len);
            if (rv != (void *)(work + 16))
                fail();
            if ((read_eflags() & 0x400UL) != 0)
                fail();
            if (!ref_eq(work, ref, sizeof(work)))
                fail();
        }
    }
    CHECK(1);

    /*
     * 3. memset across alignments 0..7, lengths 0..65,
     * high/signed bytes
     */
    for (da = 0; da < 8; da++) {
        for (len = 0; len <= 65; len++) {
            int fill_val = (int)(0x12345600UL |
                                 (DWORD)pat_byte(da + len));
            BYTE want = (BYTE)fill_val;

            ref_fill(dst, sizeof(dst), 0x33);
            rv = memset(dst + 8 + da, fill_val, len);
            if (rv != (void *)(dst + 8 + da))
                fail();
            for (i = 0; i < 8 + da; i++)
                if (dst[i] != 0x33)
                    fail();
            for (i = 0; i < len; i++)
                if (dst[8 + da + i] != want)
                    fail();
            for (i = 8 + da + len; i < sizeof(dst); i++)
                if (dst[i] != 0x33)
                    fail();
        }
    }
    CHECK(1);

    /*
     * 4. memcmp unsigned ordering & dword-boundary differences
     */
    for (da = 0; da < 4; da++) {
        for (sa = 0; sa < 4; sa++) {
            for (len = 0; len <= 37; len++) {
                for (i = 0; i < len; i++) {
                    src[da + i] = pat_byte(i);
                    dst[sa + i] = pat_byte(i);
                }
                if (memcmp(src + da, dst + sa, len) != 0)
                    fail();
                for (i = 0; i < len; i++) {
                    src[da + i] = 0x7F;
                    dst[sa + i] = 0x80;
                    if (memcmp(src + da, dst + sa, len) >= 0)
                        fail();
                    if (memcmp(dst + sa, src + da, len) <= 0)
                        fail();
                    src[da + i] = pat_byte(i);
                    dst[sa + i] = pat_byte(i);
                }
            }
        }
    }
    CHECK(1);

    /* 5. memchr */
    for (i = 0; i < 40; i++)
        src[i] = (BYTE)(0x40 + i);
    src[19] = 0xFE;
    src[31] = 0xFE;
    CHECK(memchr(src, 0xFE, 40) == (void *)(src + 19));
    CHECK(memchr(src, 0xFE, 19) == 0);
    CHECK(memchr(src, 0x40, 0) == 0);
    CHECK(memchr(src + 1, 0x41, 1) == (void *)(src + 1));

    /*
     * 6. Narrow C strings: strlen, strcpy, strncpy, strcat,
     * strcmp, strncmp, strchr, strrchr
     */
    for (da = 0; da < 4; da++) {
        char *p = sbuf + da;

        for (len = 0; len <= 35; len++) {
            for (i = 0; i < len; i++)
                p[i] = (char)('A' + (i % 26));
            p[len] = 0;
            if (strlen(p) != len)
                fail();
        }
    }
    CHECK(strcpy(sbuf + 1, "Hello_ASM_World!") == sbuf + 1);
    CHECK(strcmp(sbuf + 1, "Hello_ASM_World!") == 0);
    CHECK(strcat(sbuf + 1, "+Tail") == sbuf + 1);
    CHECK(strcmp(sbuf + 1, "Hello_ASM_World!+Tail") == 0);

    memset(sbuf2, 0x55, 32);
    CHECK(strncpy(sbuf2, "ABCDE", 3) == sbuf2);
    CHECK(sbuf2[0] == 'A' && sbuf2[1] == 'B' &&
          sbuf2[2] == 'C' &&
          sbuf2[3] == 0x55);
    memset(sbuf2, 0x55, 32);
    CHECK(strncpy(sbuf2, "ABC", 10) == sbuf2);
    CHECK(sbuf2[0] == 'A' && sbuf2[1] == 'B' && sbuf2[2] == 'C');
    for (i = 3; i < 10; i++)
        CHECK(sbuf2[i] == 0);
    CHECK(sbuf2[10] == 0x55);

    CHECK(strcmp("abc", "abc") == 0);
    CHECK(strcmp("abc", "abd") < 0 && strcmp("abd", "abc") > 0);
    CHECK(strcmp("ab", "abc") < 0 && strcmp("abc", "ab") > 0);
    CHECK(strcmp("\x80", "\x7F") > 0 &&
          strcmp("\x7F", "\x80") < 0);

    CHECK(strncmp("abcdef", "abcXYZ", 0) == 0);
    CHECK(strncmp("abcdef", "abcXYZ", 3) == 0);
    CHECK(strncmp("abcdef", "abcXYZ", 4) > 0);
    CHECK(strncmp("ab\0def", "ab\0XYZ", 6) == 0);
    CHECK(strncmp("\x80z", "\x7Fz", 1) > 0);

    strcpy(sbuf, "abracadabra");
    CHECK(strchr(sbuf, 'a') == sbuf);
    CHECK(strchr(sbuf, 'c') == sbuf + 4);
    CHECK(strchr(sbuf, '\0') == sbuf + 11);
    CHECK(strchr(sbuf, 'z') == 0);
    CHECK(strrchr(sbuf, 'a') == sbuf + 10);
    CHECK(strrchr(sbuf, 'b') == sbuf + 8);
    CHECK(strrchr(sbuf, '\0') == sbuf + 11);
    CHECK(strrchr(sbuf, 'z') == 0);
    strcpy(sbuf, "x");
    CHECK(strrchr(sbuf, 'x') == sbuf);

    /* 7. Wide strings + KERNEL32 lstr* + NTDLL Rtl*Memory */
    CHECK(wcslen(L"") == 0 && wcslen(L"Wide_ASM_12345") == 14);
    CHECK(wcscpy(wbuf, L"Alpha_Beta_Alpha") == wbuf);
    CHECK(wcscmp(wbuf, L"Alpha_Beta_Alpha") == 0);
    CHECK(wcschr(wbuf, (WCHAR)'A') == wbuf);
    CHECK(wcschr(wbuf, (WCHAR)'B') == wbuf + 6);
    CHECK(wcschr(wbuf, 0) == wbuf + 16);
    CHECK(wcschr(wbuf, (WCHAR)'Z') == 0);
    wbuf2[0] = 0x041F;
    wbuf2[1] = 0x0440;
    wbuf2[2] = 0;
    CHECK(wcschr(wbuf2, 0x0440) == wbuf2 + 1);

    CHECK(lstrlenA(0) == 0 && lstrlenW(0) == 0);
    CHECK(lstrlenA("kern32") == 6 && lstrlenW(L"kern32w") == 7);
    CHECK(lstrcpyA(sbuf, "K32") == sbuf);
    CHECK(lstrcatA(sbuf, "_STR") == sbuf);
    CHECK(lstrcmpA(sbuf, "K32_STR") == 0);
    CHECK(lstrcpyW(wbuf, L"W32_OK") == wbuf &&
          wcscmp(wbuf, L"W32_OK") == 0);

    NtFill(dst, 64, 0xE7);
    CHECK(dst[0] == 0xE7 && dst[63] == 0xE7);
    NtZero(dst + 5, 37);
    CHECK(dst[4] == 0xE7 && dst[5] == 0 && dst[41] == 0 &&
          dst[42] == 0xE7);
    for (i = 0; i < 48; i++)
        dst[i] = (BYTE)(i + 1);
    NtMove(dst + 3, dst + 1, 29);
    CHECK(dst[3] == 2 && dst[31] == 30);
}

static void k32_hot_tests(void)
{
    volatile BYTE *ivt = (volatile BYTE *)0;
    BYTE ivt_snap[64], ubuf[32];
    MBI_S mbi;
    DWORD dw = 0, sz = 0;
    LONG v;
    HANDLE h, hh;
    BYTE *bigw, *bigr;
    BYTE *ptrs[512];
    WCHAR wenv[64];
    unsigned i;

    /*
     * 1. Snapshot real-mode IVT (0000:0000..0000:003F) before
     * NULL probes
     */
    for (i = 0; i < sizeof(ivt_snap); i++)
        ivt_snap[i] = ivt[i];

    CHECK(VirtualQuery((const void *)0x00400000UL, 0,
                       sizeof(mbi)) == 0);
    CHECK(VirtualQuery((const void *)0xF0000000UL, &mbi,
                       sizeof(mbi)) ==
          sizeof(mbi));
    CHECK(mbi.RegionSize > 0);
    CHECK(GetCurrentDirectoryA(16, 0) == 0);
    CHECK(GetTempPathA(16, 0) == 0);
    CHECK(!GetFileSizeEx(INVALID_HANDLE_VALUE, 0));
    InitializeCriticalSection(0);
    EnterCriticalSection(0);
    LeaveCriticalSection(0);
    DeleteCriticalSection(0);
    CHECK(ShArgv(L"one two", 0) == 0);
    CHECK(ShFolderA(0, 0, 0, 0, 0) < 0);
    CHECK(!ShSpecialA(0, 0, 0, 0));
    sz = sizeof(ubuf);
    CHECK(!AdUserA(0, &sz));
    CHECK(!AdUserA((char *)ubuf, 0));
    CHECK(!AdRandom(0, 16));
    CHECK(AdRandom(ubuf, 0) == 1);
    CHECK(_snprintf(0, 16, "no_ivt_%d", 123) == -1);
    CHECK(_snwprintf(0, 16, L"no_ivt_%d", 123) == -1);
    CHECK(_ltow(12345L, 0, 10) == 0);

    for (i = 0; i < sizeof(ivt_snap); i++)
        CHECK(ivt[i] == ivt_snap[i]);

    /* 2. Interlocked* lock xadd / xchg / cmpxchg */
    v = 10;
    CHECK(InterlockedIncrement(&v) == 11 && v == 11);
    CHECK(InterlockedDecrement(&v) == 10 && v == 10);
    CHECK(InterlockedExchange(&v, 99) == 10 && v == 99);
    CHECK(InterlockedExchangeAdd(&v, 25) == 99 && v == 124);
    CHECK(InterlockedCompareExchange(&v, 500, 123) == 124 &&
          v == 124);
    CHECK(InterlockedCompareExchange(&v, 500, 124) == 124 &&
          v == 500);

    /* 3. Sleep(0) fast single-yield path */
    Sleep(0);

    /*
     * 4. Large >64 KB single-call WriteFile / ReadFile (100,003
     * bytes)
     */
    bigw = (BYTE *)HeapAlloc(GetProcessHeap(), 0, 100003UL);
    bigr = (BYTE *)HeapAlloc(GetProcessHeap(), HEAP_ZERO_MEMORY,
                             100003UL);
    CHECK(bigw != 0 && bigr != 0);
    for (i = 0; i < 100003U; i++)
        bigw[i] = pat_byte(i);

    h = CreateFileA("TOPT_BIG.BIN", GENERIC_WRITE, 0, 0,
                    CREATE_ALWAYS,
                    FILE_ATTRIBUTE_NORMAL, 0);
    CHECK(h != INVALID_HANDLE_VALUE);
    CHECK(!WriteFile(h, 0, 16UL, &dw, 0));
    dw = 0;
    CHECK(WriteFile(h, bigw, 100003UL, &dw, 0) &&
          dw == 100003UL);
    CHECK(CloseHandle(h));

    h = CreateFileA("TOPT_BIG.BIN", GENERIC_READ, 0, 0,
                    OPEN_EXISTING,
                    FILE_ATTRIBUTE_NORMAL, 0);
    CHECK(h != INVALID_HANDLE_VALUE);
    CHECK(!ReadFile(h, 0, 16UL, &dw, 0));
    dw = 0;
    CHECK(ReadFile(h, bigr, 100003UL, &dw, 0) && dw == 100003UL);
    CHECK(CloseHandle(h));
    CHECK(memcmp(bigw, bigr, 100003U) == 0);
    CHECK(DeleteFileA("TOPT_BIG.BIN"));
    CHECK(HeapFree(GetProcessHeap(), 0, bigr));
    CHECK(HeapFree(GetProcessHeap(), 0, bigw));

    /*
     * 5. O(1) doubly-linked freelist & two-way prev+next
     * coalescing
     */
    hh = HeapCreate(0, 0, 0);
    CHECK(hh != 0);
    for (i = 0; i < 512; i++) {
        DWORD bsz = 24UL + (DWORD)((i * 37U) & 255U);

        ptrs[i] = (BYTE *)HeapAlloc(hh, 0, bsz);
        if (!ptrs[i] || HeapSize(hh, 0, ptrs[i]) < bsz)
            fail();
        memset(ptrs[i], (int)(i & 0xFF), (unsigned)bsz);
    }
    /*
     * Free even blocks first, then odd blocks to trigger 2-way
     * coalescing
     */
    for (i = 0; i < 512; i += 2)
        if (!HeapFree(hh, 0, ptrs[i]))
            fail();
    for (i = 1; i < 512; i += 2) {
        DWORD bsz = 24UL + (DWORD)((i * 37U) & 255U);
        unsigned k;

        for (k = 0; k < (unsigned)bsz; k++)
            if (ptrs[i][k] != (BYTE)(i & 0xFF))
                fail();
        if (!HeapFree(hh, 0, ptrs[i]))
            fail();
    }
    /*
     * Exact full-segment coalescing: 65536 - sizeof(Seg)(16) -
     * HDR(16)
     */
    CHECK(HeapCompact(hh, 0) == 65504UL);
    /*
     * Coalesced segment satisfies a full 65504-byte zeroed
     * allocation
     */
    bigw = (BYTE *)HeapAlloc(hh, HEAP_ZERO_MEMORY, 65504UL);
    CHECK(bigw != 0 && bigw[0] == 0 && bigw[32768] == 0 &&
          bigw[65503] == 0);
    bigw[0] = 0x5A;
    bigw[65503] = 0xA5;
    bigw = (BYTE *)HeapReAlloc(hh, HEAP_ZERO_MEMORY, bigw,
                               98304UL);
    CHECK(bigw != 0 && bigw[0] == 0x5A && bigw[65503] == 0xA5 &&
          bigw[98303] == 0);
    CHECK(HeapFree(hh, 0, bigw));
    CHECK(HeapDestroy(hh));

    /* 6. Codepage-aware *W environment round-trip */
    CHECK(SetEnvironmentVariableW(L"ZRDX_TOPT_WENV",
                                  L"WideEnv_987"));
    CHECK(GetEnvironmentVariableW(L"ZRDX_TOPT_WENV", wenv,
                                  64) == 11);
    CHECK(wcscmp(wenv, L"WideEnv_987") == 0);
    CHECK(SetEnvironmentVariableW(L"ZRDX_TOPT_WENV", 0));
    CHECK(GetEnvironmentVariableW(L"ZRDX_TOPT_WENV", wenv,
                                  64) == 0);
}

static volatile int jmp_stage;
static volatile DWORD jmp_orig_seh;
static DWORD jmp_buf_mem[16];

static void jmp_inner(void)
{
    DWORD fake_seh[2];

    fake_seh[0] = jmp_orig_seh;
    fake_seh[1] = 0;
    fs_set0((DWORD)fake_seh);
    CHECK(fs_get0() == (DWORD)fake_seh);
    longjmp(jmp_buf_mem, 77);
}

static void crt_ucrt_tests(void)
{
    union {
        DWORD u[2];
        double d;
    } pos_inf, neg_inf, fbits, ibits;
    double ip = 0.0, fr;
    void *uout, *fp;
    BYTE *bigw, *bigr;
    char fbuf[128], pfx[16], tail[16];
    WCHAR wbuf[64];
    unsigned i;
    int rc;

    /*
     * 1. UCRTBASE.__acrt_iob_func lazy crt_stdio_init() + bounds
     * check
     */
    CHECK(ucrt_iob(0) != 0);
    uout = ucrt_iob(1);
    CHECK(uout != 0);
    CHECK(ucrt_iob(2) != 0);
    CHECK(ucrt_iob(20) == 0 && ucrt_iob(999) == 0);
    CHECK(ucrt_fwrite("UCRT_IOB_OK\r\n", 1, 13, uout) == 13);
    CHECK(ucrt_fflush(uout) == 0);

    /*
     * 2. Direct >= BUFSIZ binary fwrite/fread bypass + overflow
     * check
     */
    bigw = (BYTE *)malloc(73728U);
    bigr = (BYTE *)malloc(73728U);
    CHECK(bigw != 0 && bigr != 0);
    for (i = 0; i < 73728U; i++)
        bigw[i] = pat_byte(i + 9U);
    memset(bigr, 0, 73728U);

    fp = fopen("TOPT_FIO.BIN", "wb");
    CHECK(fp != 0);
    CHECK(fwrite(bigw, 0x10000U, 0x20000U, fp) == 0);
    CHECK(fwrite("PREFIX!", 1, 7, fp) == 7);
    CHECK(fwrite(bigw, 1, 73728U, fp) == 73728U);
    CHECK(fwrite("TAIL!", 1, 5, fp) == 5);
    CHECK(fclose(fp) == 0);

    fp = fopen("TOPT_FIO.BIN", "rb");
    CHECK(fp != 0);
    CHECK(fread(bigr, 0x10000U, 0x20000U, fp) == 0);
    memset(pfx, 0, sizeof(pfx));
    memset(tail, 0, sizeof(tail));
    CHECK(fread(pfx, 1, 7, fp) == 7 &&
          memcmp(pfx, "PREFIX!", 7) == 0);
    CHECK(fread(bigr, 1, 73728U, fp) == 73728U);
    CHECK(memcmp(bigw, bigr, 73728U) == 0);
    CHECK(fread(tail, 1, 5, fp) == 5 &&
          memcmp(tail, "TAIL!", 5) == 0);
    CHECK(fclose(fp) == 0);
    CHECK(DeleteFileA("TOPT_FIO.BIN"));
    free(bigr);
    free(bigw);

    /*
     * 3. Base-10000 CRTFLT.C formatting (including internal
     * 0000/0005 limbs)
     */
    CHECK(sprintf(fbuf, "%.6f", 0.0) == 8 &&
          strcmp(fbuf, "0.000000") == 0);
    CHECK(sprintf(fbuf, "%.1f", 100000005.0) == 11 &&
          strcmp(fbuf, "100000005.0") == 0);
    CHECK(sprintf(fbuf, "%.6f", 10000.0005) == 12 &&
          strcmp(fbuf, "10000.000500") == 0);
    CHECK(sprintf(fbuf, "%.8f", 3.141592653589793) == 10 &&
          strcmp(fbuf, "3.14159265") == 0);
    CHECK(sprintf(fbuf, "%.4e", 12345.0) == 11 &&
          strcmp(fbuf, "1.2345e+004") == 0);
    CHECK(_scprintf("val=%d %s", 42, "ok") == 9);

    /* 4. CRTM.ASM modf(+-inf) & floor/ceil aligned CW */
    pos_inf.u[0] = 0x00000000UL;
    pos_inf.u[1] = 0x7FF00000UL;
    neg_inf.u[0] = 0x00000000UL;
    neg_inf.u[1] = 0xFFF00000UL;

    ibits.d = 123.0;
    fbits.d = modf(pos_inf.d, &ibits.d);
    CHECK(fbits.u[0] == 0UL && fbits.u[1] == 0UL);
    CHECK(ibits.u[0] == 0UL && ibits.u[1] == 0x7FF00000UL);

    ibits.d = 123.0;
    fbits.d = modf(neg_inf.d, &ibits.d);
    CHECK(fbits.u[0] == 0UL && fbits.u[1] == 0x80000000UL);
    CHECK(ibits.u[0] == 0UL && ibits.u[1] == 0xFFF00000UL);

    fr = modf(-3.75, &ip);
    CHECK(ip == -3.0 && fr == -0.75);
    CHECK(floor(-2.3) == -3.0 && ceil(2.3) == 3.0);

    /*
     * 5. CRTJMP.ASM setjmp/longjmp FS:[0] SEH chain restoration
     */
    jmp_orig_seh = fs_get0();
    jmp_stage = 0;
    rc = _setjmp(jmp_buf_mem);
    if (rc == 0) {
        CHECK(jmp_stage == 0);
        jmp_stage = 1;
        jmp_inner();
        fail();
    }
    CHECK(rc == 77 && jmp_stage == 1);
    CHECK(fs_get0() == jmp_orig_seh);

    /* 6. CRTWCS.C _ltow / _itow */
    CHECK(_ltow((long)0x80000000UL, wbuf, 10) == wbuf);
    CHECK(wcscmp(wbuf, L"-2147483648") == 0);
    CHECK(_itow(-42, wbuf, 10) == wbuf &&
          wcscmp(wbuf, L"-42") == 0);
}

static DWORD qpc_delta(const ULARGE_S *t0, const ULARGE_S *t1)
{
    return t1->lo - t0->lo;
}

static void bench_tests(void)
{
    ULARGE_S t0, t1;
    BYTE *b1, *b2;
    HANDLE hh;
    DWORD dt_set, dt_cpy, dt_len, dt_heap, dt_gtc;
    volatile DWORD sink = 0;
    char msg[160];
    unsigned i;

    b1 = (BYTE *)VirtualAlloc(0, 1048576UL, MEM_COMMIT,
                              PAGE_READWRITE);
    b2 = (BYTE *)VirtualAlloc(0, 1048576UL, MEM_COMMIT,
                              PAGE_READWRITE);
    CHECK(b1 != 0 && b2 != 0);

    QueryPerformanceCounter(&t0);
    for (i = 0; i < 64; i++)
        memset(b1, (int)i, 1048576U);
    QueryPerformanceCounter(&t1);
    dt_set = qpc_delta(&t0, &t1);

    QueryPerformanceCounter(&t0);
    for (i = 0; i < 64; i++)
        memcpy(b2, b1, 1048576U);
    QueryPerformanceCounter(&t1);
    dt_cpy = qpc_delta(&t0, &t1);
    CHECK(b2[0] == 63 && b2[1048575] == 63);

    memset(b1, 'A', 1024U);
    b1[1024] = 0;
    QueryPerformanceCounter(&t0);
    for (i = 0; i < 16384U; i++)
        sink += (DWORD)strlen((const char *)b1);
    QueryPerformanceCounter(&t1);
    dt_len = qpc_delta(&t0, &t1);
    CHECK(sink == 16384UL * 1024UL);

    hh = GetProcessHeap();
    QueryPerformanceCounter(&t0);
    for (i = 0; i < 4000U; i++) {
        void *p = HeapAlloc(hh, 0, 64UL + (DWORD)(i & 127U));
        if (!p || !HeapFree(hh, 0, p))
            fail();
    }
    QueryPerformanceCounter(&t1);
    dt_heap = qpc_delta(&t0, &t1);

    QueryPerformanceCounter(&t0);
    for (i = 0; i < 10000U; i++)
        sink += GetTickCount();
    QueryPerformanceCounter(&t1);
    dt_gtc = qpc_delta(&t0, &t1);

    CHECK(VirtualFree(b2, 0, MEM_RELEASE));
    CHECK(VirtualFree(b1, 0, MEM_RELEASE));

    sprintf(msg,
            "BENCH(1.193MHz ticks): memset64M=%lu memcpy64M=%lu "
            "strlen16M=%lu heap4k=%lu gtc10k=%lu\r\n",
            (unsigned long)dt_set, (unsigned long)dt_cpy,
            (unsigned long)dt_len, (unsigned long)dt_heap,
            (unsigned long)dt_gtc);
    say(msg);
}

static void check_fpu_clean(DWORD *e)
{
    fpu_stenv(e);
    CHECK((e[0] & 0xFFFFUL) == 0x027FUL);
    CHECK((e[1] & 0x3800UL) == 0);
    CHECK((e[2] & 0xFFFFUL) == 0xFFFFUL);
}

static void fpu_state_tests(void)
{
    DWORD e[7];
    char buf[64];
    union {
        DWORD u[2];
        double d;
    } qnan;
    volatile double vx, vr;

    /* a. Verify clean entry FPU state from W32Main fp_init() */
    fpu_stenv(e);
    CHECK((e[0] & 0xFFFFUL) == 0x027FUL);
    CHECK((e[1] & 0xFFFFUL) == 0x0000UL);
    CHECK((e[2] & 0xFFFFUL) == 0xFFFFUL);

    /*
     * b. Z8 guard: sprintf / _snprintf leave TW=0xFFFF, TOP=0,
     * CW=0x027F
     */
    CHECK(sprintf(buf, "%d", 12345) == 5 &&
          strcmp(buf, "12345") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%d", -12345) == 6 &&
          strcmp(buf, "-12345") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "-%d", 42) == 3 &&
          strcmp(buf, "-42") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%x", 0xDEAD) == 4 &&
          strcmp(buf, "dead") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%ld", -123456L) == 7 &&
          strcmp(buf, "-123456") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%u", 4000000000UL) == 10 &&
          strcmp(buf, "4000000000") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%o", 0755U) == 3 &&
          strcmp(buf, "755") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%I64d", 0UL, 0x80000000UL) == 20 &&
          strcmp(buf, "-9223372036854775808") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%s", "zrdx") == 4 &&
          strcmp(buf, "zrdx") == 0);
    check_fpu_clean(e);
    CHECK(sprintf(buf, "%c", 'Z') == 1 && strcmp(buf, "Z") == 0);
    check_fpu_clean(e);
    vx = 1.5;
    CHECK(sprintf(buf, "%f", (double)vx) == 8 &&
          strcmp(buf, "1.500000") == 0);
    check_fpu_clean(e);
    CHECK(_snprintf(buf, sizeof(buf), "%d", -77) == 3 &&
          strcmp(buf, "-77") == 0);
    check_fpu_clean(e);
    CHECK(_snprintf(buf, sizeof(buf), "%ld", 987654L) == 6 &&
          strcmp(buf, "987654") == 0);
    check_fpu_clean(e);

    /* c. sqrt(-1.0) returns NaN with no x87 stack fault */
    vx = -1.0;
    vr = sqrt(vx);
    fpu_stenv(e);
    CHECK(_isnan(vr));
    CHECK((e[2] & 0xFFFFUL) == 0xFFFFUL &&
          (e[1] & 0x3800UL) == 0 &&
          (e[1] & 0x0040UL) == 0);

    /* d. sqrt(NaN) returns NaN with no x87 stack fault */
    qnan.u[0] = 0x00000000UL;
    qnan.u[1] = 0x7FF80000UL;
    vx = qnan.d;
    vr = sqrt(vx);
    fpu_stenv(e);
    CHECK(_isnan(vr));
    CHECK((e[2] & 0xFFFFUL) == 0xFFFFUL &&
          (e[1] & 0x3800UL) == 0 &&
          (e[1] & 0x0040UL) == 0);

    /*
     * e. tan(1e20) exercises fptan C2 reduction with clean x87
     * stack
     */
    vx = 1e20;
    vr = tan(vx);
    fpu_stenv(e);
    CHECK(_finite(vr));
    CHECK((e[2] & 0xFFFFUL) == 0xFFFFUL &&
          (e[1] & 0x3800UL) == 0 &&
          (e[1] & 0x0040UL) == 0);

    /*
     * f. _fpreset() resets dirty x87 stack to 0x027F / 0x0000 /
     * 0xFFFF
     */
    fpu_push2();
    fpu_stenv(e);
    CHECK((e[2] & 0xFFFFUL) != 0xFFFFUL);
    _fpreset();
    fpu_stenv(e);
    CHECK((e[0] & 0xFFFFUL) == 0x027FUL &&
          (e[1] & 0xFFFFUL) == 0x0000UL &&
          (e[2] & 0xFFFFUL) == 0xFFFFUL);

    /*
     * g. Clear pending x87 exception flags before subsequent
     * tests
     */
    _clearfp();
}

void mainCRTStartup(void)
{
    CHECK(opt_anchor == (void *)&opt_anchor);
    fpu_state_tests();
    memstr_tests();
    k32_hot_tests();
    crt_ucrt_tests();
    bench_tests();
    dos_print("\r\nOPT: ok\r\n$");
    ExitProcess(0UL);
}
