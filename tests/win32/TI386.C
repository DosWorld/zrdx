/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Interlocked* of KERNEL32 (found by name) on a 386: return
 * values, the new value, and the interrupt flag (DPMI 0902h)
 * unchanged by each call, with interrupts on and off. Built
 * by TEST386.PY with MinGW (-march=i386, src/crt386.c as the
 * startup code), so that the program itself has no 486
 * instruction. Prints "TI386: ok" or "TI386: fail NNN" (the
 * step).
 */
#include <stdio.h>

extern void *__stdcall GetModuleHandleA(const char *);
extern void *__stdcall GetProcAddress(void *, const char *);

typedef long (__stdcall *fn1)(long *);
typedef long (__stdcall *fn2)(long *, long);
typedef long (__stdcall *fn3)(long *, long, long);
typedef unsigned long (__stdcall *fn0)(void);
typedef int (__stdcall *fnq)(unsigned long *);
typedef void (__stdcall *fns)(void *);

static fn1 InterlockedIncrement, InterlockedDecrement;
static fn2 InterlockedExchange, InterlockedExchangeAdd;
static fn3 InterlockedCompareExchange;
static fn0 pGetTickCount;
static fnq pQueryPerformanceCounter;
static fns pGetSystemInfo;

#define MAXL 0x7FFFFFFFL
#define MINL (-MAXL - 1)

static int step;

static int dpmi(int ax)
{
    __asm__ __volatile__("int $0x31" : "+a"(ax) : : "memory",
                         "cc");
    return ax & 1;
}

#define IF_OFF 0x900
#define IF_ON 0x901
#define IF_GET 0x902

#define CHECK(c) \
    do { step++; if (!(c) && !bad) bad = step; } while (0)

/* one pass of all the checks with the interrupt flag s */
static int pass(int s)
{
    long v = 5, *p = &v;
    unsigned long q[2];
    int bad = 0;

    dpmi(IF_OFF + s);
    CHECK(InterlockedIncrement(p) == 6 && v == 6);
    CHECK(dpmi(IF_GET) == s);
    CHECK(InterlockedDecrement(p) == 5 && v == 5);
    CHECK(dpmi(IF_GET) == s);
    v = -1;
    CHECK(InterlockedIncrement(p) == 0 && v == 0);
    CHECK(InterlockedDecrement(p) == -1 && v == -1);
    v = MAXL;
    CHECK(InterlockedIncrement(p) == MINL && v == MINL);
    CHECK(InterlockedDecrement(p) == MAXL && v == MAXL);
    CHECK(dpmi(IF_GET) == s);
    v = 5;
    CHECK(InterlockedExchange(p, 9) == 5 && v == 9);
    CHECK(dpmi(IF_GET) == s);
    CHECK(InterlockedExchangeAdd(p, 3) == 9 && v == 12);
    CHECK(InterlockedExchangeAdd(p, -20) == 12 && v == -8);
    CHECK(InterlockedExchangeAdd(p, MINL) == -8 &&
          v == MAXL - 7);
    CHECK(InterlockedExchangeAdd(p, 0) == MAXL - 7);
    CHECK(dpmi(IF_GET) == s);
    v = 12;
    CHECK(InterlockedCompareExchange(p, 1, 7) == 12 && v == 12);
    CHECK(dpmi(IF_GET) == s);
    CHECK(InterlockedCompareExchange(p, 1, 12) == 12 && v == 1);
    CHECK(InterlockedCompareExchange(p, 1, 1) == 1 && v == 1);
    CHECK(InterlockedCompareExchange(p, MINL, 1) == 1 &&
          v == MINL);
    CHECK(dpmi(IF_GET) == s);
    pGetTickCount();
    CHECK(dpmi(IF_GET) == s);
    CHECK(pQueryPerformanceCounter(q));
    CHECK(dpmi(IF_GET) == s);
    dpmi(IF_ON);
    return bad;
}

static int has_ac(void)
{
    unsigned long a, b;

    __asm__ __volatile__("pushfl\n\t popl %0\n\t"
                         "movl %0, %1\n\t"
                         "xorl $0x40000, %0\n\t"
                         "pushl %0\n\t popfl\n\t"
                         "pushfl\n\t popl %0\n\t"
                         "pushl %1\n\t popfl\n\t"
                         "xorl %1, %0"
                         : "=&r"(a), "=&r"(b));
    return (a & 0x40000UL) != 0;
}

static int check_sysinfo(void)
{
    unsigned long sys[9], type, level;
    int bad = 0, ac = has_ac();

    sys[6] = 0;
    sys[8] = 0;
    pGetSystemInfo(0);
    pGetSystemInfo(sys);
    type = sys[6];
    level = sys[8] & 0xFFFFUL;
    CHECK(ac ? (level >= 4 && (type == 486 || type == 586))
             : (level == 3 && type == 386));
    return bad;
}

int main(void)
{
    void *k = GetModuleHandleA("KERNEL32.DLL");
    int bad;

    InterlockedIncrement = (fn1)GetProcAddress(k,
                           "InterlockedIncrement");
    InterlockedDecrement = (fn1)GetProcAddress(k,
                           "InterlockedDecrement");
    InterlockedExchange = (fn2)GetProcAddress(k,
                          "InterlockedExchange");
    InterlockedExchangeAdd = (fn2)GetProcAddress(k,
                             "InterlockedExchangeAdd");
    InterlockedCompareExchange = (fn3)GetProcAddress(k,
                                 "InterlockedCompareExchange");
    pGetTickCount = (fn0)GetProcAddress(k, "GetTickCount");
    pQueryPerformanceCounter = (fnq)GetProcAddress(k,
                               "QueryPerformanceCounter");
    pGetSystemInfo = (fns)GetProcAddress(k, "GetSystemInfo");
    if (!InterlockedIncrement || !InterlockedDecrement ||
        !InterlockedExchange || !InterlockedExchangeAdd ||
        !InterlockedCompareExchange || !pGetTickCount ||
        !pQueryPerformanceCounter || !pGetSystemInfo) {
        puts("TI386: fail 0");
        return 1;
    }
    bad = pass(0);
    if (bad == 0)
        bad = pass(1);
    if (bad == 0)
        bad = check_sysinfo();
    if (bad == 0) {
        puts("TI386: ok");
        return 0;
    }
    printf("TI386: fail %d\n", bad);
    return 1;
}
