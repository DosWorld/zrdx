/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * KERNEL32.DLL: time. The DOS clock is the local time; the
 * time equals it (no time zone information). No 64-bit helpers
 * of a C runtime: values are 16-bit limbs.
 */
#include "W32.H"

#define TICKS_DAY 1573040UL

typedef struct SysTime {
    WORD year, month, wday, day, hour, minute, second, msec;
} SysTime;

typedef struct FileTime {
    DWORD lo, hi;
} FileTime;

/* unsigned 64-bit number: four 16-bit limbs, lowest first */
typedef struct U64 {
    DWORD l[4];
} U64;

static void u_set(U64 *u, DWORD v)
{
    u->l[0] = v & 0xFFFF;
    u->l[1] = v >> 16;
    u->l[2] = 0;
    u->l[3] = 0;
}

/* u = u * m + a */
static void u_muladd(U64 *u, DWORD m, DWORD a)
{
    DWORD m0 = m & 0xFFFF, m1 = m >> 16, r[4], t, i, j;

    for (i = 0; i < 4; i++)
        r[i] = 0;
    for (j = 0; j < 2; j++) {
        DWORD carry = 0, mj = j ? m1 : m0;

        for (i = 0; i + j < 4; i++) {
            t = u->l[i] * mj + r[i + j] + carry;
            r[i + j] = t & 0xFFFF;
            carry = t >> 16;
        }
    }
    t = r[0] + (a & 0xFFFF);
    r[0] = t & 0xFFFF;
    t = r[1] + (a >> 16) + (t >> 16);
    r[1] = t & 0xFFFF;
    t = r[2] + (t >> 16);
    r[2] = t & 0xFFFF;
    r[3] = (r[3] + (t >> 16)) & 0xFFFF;
    for (i = 0; i < 4; i++)
        u->l[i] = r[i];
}

/* u = u / d (d < 65536), returns the remainder */
static DWORD u_div(U64 *u, DWORD d)
{
    DWORD rem = 0, cur;
    int i;

    for (i = 3; i >= 0; i--) {
        cur = (rem << 16) | u->l[i];
        u->l[i] = cur / d;
        rem = cur % d;
    }
    return rem;
}

static int leap(DWORD y)
{
    return (y % 4 == 0 && y % 100 != 0) || y % 400 == 0;
}

static DWORD mdays(DWORD y, DWORD m)
{
    static const BYTE d[12] = {31, 28, 31, 30, 31, 30, 31, 31,
                               30,
                               31, 30, 31
                              };

    return m == 2 && leap(y) ? 29 : d[m - 1];
}

/* days since 1601-01-01 of a valid date */
static DWORD days_of(DWORD y, DWORD m, DWORD d)
{
    DWORD n, i, p = y - 1;

    n = (y - 1601) * 365 + p / 4 - p / 100 + p / 400 - 388;
    for (i = 1; i < m; i++)
        n += mdays(y, i);
    return n + d - 1;
}

BOOL WINAPI SystemTimeToFileTime(const SysTime *st, FileTime *ft)
{
    U64 u;
    DWORD days;
    W32T("SystemTimeToFileTime");

    if (st == NULL || ft == NULL || st->year < 1601 ||
            st->year > 30827 || st->month < 1 ||
            st->month > 12 || st->day < 1 ||
            st->day > mdays(st->year, st->month) ||
            st->hour > 23 || st->minute > 59 ||
            st->second > 59 ||
            st->msec > 999) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    days = days_of(st->year, st->month, st->day);
    u_set(&u, days);
    u_muladd(&u, 86400UL, st->hour * 3600UL + st->minute * 60UL +
             st->second);
    u_muladd(&u, 1000UL, st->msec);
    u_muladd(&u, 10000UL, 0);
    ft->lo = u.l[0] | (u.l[1] << 16);
    ft->hi = u.l[2] | (u.l[3] << 16);
    return TRUE;
}

BOOL WINAPI FileTimeToSystemTime(const FileTime *ft, SysTime *st)
{
    U64 u;
    DWORD days, y, m;
    W32T("FileTimeToSystemTime");

    if (ft == NULL || st == NULL || ft->hi >= 0x7FFFFFFFUL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    u.l[0] = ft->lo & 0xFFFF;
    u.l[1] = ft->lo >> 16;
    u.l[2] = ft->hi & 0xFFFF;
    u.l[3] = ft->hi >> 16;
    u_div(&u, 10000);
    st->msec = (WORD)u_div(&u, 1000);
    st->second = (WORD)u_div(&u, 60);
    st->minute = (WORD)u_div(&u, 60);
    st->hour = (WORD)u_div(&u, 24);
    days = u.l[0] | (u.l[1] << 16);
    st->wday = (WORD)((days + 1) % 7);
    y = 1601 + days / 365;
    while (days_of(y, 1, 1) > days)
        y--;
    while (days_of(y + 1, 1, 1) <= days)
        y++;
    days -= days_of(y, 1, 1);
    for (m = 1; days >= mdays(y, m); m++)
        days -= mdays(y, m);
    st->year = (WORD)y;
    st->month = (WORD)m;
    st->day = (WORD)(days + 1);
    return TRUE;
}

BOOL WINAPI FileTimeToLocalFileTime(const FileTime *ft,
                                    FileTime *out)
{
    DWORD lo, hi;
    W32T("FileTimeToLocalFileTime");

    if (ft == NULL || out == NULL || (ft->hi & 0x80000000UL)) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    lo = ft->lo;
    hi = ft->hi;
    out->lo = lo;
    out->hi = hi;
    return TRUE;
}

BOOL WINAPI FileTimeToDosDateTime(const FileTime *ft, WORD *date,
                                  WORD *time)
{
    FileTime r;
    SysTime st;
    W32T("FileTimeToDosDateTime");

    if (ft == NULL || date == NULL || time == NULL ||
            (ft->hi & 0x80000000UL)) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    r.lo = ft->lo + 19999999UL;
    r.hi = ft->hi + (r.lo < ft->lo ? 1UL : 0UL);
    if (!FileTimeToSystemTime(&r, &st) || st.year < 1980 ||
            st.year > 2107) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    *date = (WORD)(((st.year - 1980) << 9) | (st.month << 5) |
                   st.day);
    *time = (WORD)((st.hour << 11) | (st.minute << 5) |
                   (st.second / 2));
    return TRUE;
}

void WINAPI GetLocalTime(SysTime *st)
{
    struct dregs d, t, d2;
    W32T("GetLocalTime");

    do {
        w32_zero(&d, sizeof d);
        d.eax = 0x2A00;
        dos21(&d);
        w32_zero(&t, sizeof t);
        t.eax = 0x2C00;
        dos21(&t);
        w32_zero(&d2, sizeof d2);
        d2.eax = 0x2A00;
        dos21(&d2);
    } while ((d.edx & 0xFFFF) != (d2.edx & 0xFFFF));
    st->year = (WORD)(d.ecx & 0xFFFF);
    st->month = (WORD)((d.edx >> 8) & 0xFF);
    st->day = (WORD)(d.edx & 0xFF);
    st->wday = (WORD)(d.eax & 0xFF);
    st->hour = (WORD)((t.ecx >> 8) & 0xFF);
    st->minute = (WORD)(t.ecx & 0xFF);
    st->second = (WORD)((t.edx >> 8) & 0xFF);
    st->msec = (WORD)((t.edx & 0xFF) * 10);
}

void WINAPI GetSystemTime(SysTime *st)
{
    W32T("GetSystemTime");
    GetLocalTime(st);
}

void WINAPI GetSystemTimeAsFileTime(FileTime *ft)
{
    SysTime st;
    W32T("GetSystemTimeAsFileTime");

    GetLocalTime(&st);
    SystemTimeToFileTime(&st, ft);
}

/*
 * PIT channel 0 read-back (0xC2): returns
 * (status << 16) | count
 */
static __inline__ DWORD pit_c2(void)
{
    DWORD v;
    int st = w32_ints_off();

    __asm__ __volatile__("mov $0xC2, %%al\n\t"
                         "out %%al, $0x43\n\t"
                         "in $0x40, %%al\n\tshl $16, %%eax\n\t"
                         "mov %%eax, %%edx\n\t"
                         "in $0x40, %%al\n\tmov %%al, %%dl\n\t"
                         "in $0x40, %%al\n\tmov %%al, %%dh\n\t"
                         "mov %%edx, %%eax"
                         : "=a"(v) : : "edx", "memory", "cc");
    w32_ints_back(st);
    return v;
}

/*
 * low 32 bits of (hi:lo * 1000) / 1193182 using hardware
 * 32-bit mul/div
 */
static __inline__ DWORD qpc_to_ms(DWORD lo, DWORD hi)
{
    __asm__ __volatile__("mov $1000, %%ecx\n\tmul %%ecx\n\t"
                         "push %%eax\n\tmov %%edx, %%ebx\n\t"
                         "mov %%esi, %%eax\n\tmul %%ecx\n\t"
                         "add %%ebx, %%eax\n\tadc $0, %%edx\n\t"
                         "mov $1193182, %%ecx\n\tdiv %%ecx\n\t"
                         "pop %%eax\n\tdiv %%ecx"
                         : "+a"(lo) : "S"(hi)
                         : "ebx", "ecx", "edx", "cc");
    return lo;
}

/*
 * BDA tick count (18.2 Hz), detecting midnight wraps
 * without clearing 0040:0070h
 */
static DWORD bda_ticks(void)
{
    static DWORD wraps, prev;
    static int init;
    DWORD cur = *(volatile DWORD *)0x46CUL;

    if (init && cur + 1000UL < prev)
        wraps++;
    init = 1;
    prev = cur;
    return cur + wraps * TICKS_DAY;
}

/*
 * elapsed 1,193,182 Hz counts within current 65536-tick PIT
 * channel 0 cycle
 */
static DWORD pit_sub(void)
{
    DWORD raw = pit_c2();
    DWORD st = (raw >> 16) & 0xFFUL;
    DWORD cnt = raw & 0xFFFFUL;

    if (((st >> 1) & 3UL) == 3UL) {
        DWORD half = (cnt == 0) ? 32767UL :
                     ((65536UL - cnt) >> 1);
        return half + ((st & 0x80UL) ? 0UL : 32768UL);
    }
    return cnt == 0 ? 0UL : ((65536UL - cnt) & 0xFFFFUL);
}

/*
 * monotonic 64-bit counter at 1,193,182 Hz from BDA ticks
 * and PIT channel 0
 */
static void qpc_read(DWORD *out_lo, DWORD *out_hi)
{
    static DWORD last_b, last_sub;
    static int init;
    DWORD b1, b2, sub;
    int tries;

    for (tries = 0; tries < 4; tries++) {
        b1 = bda_ticks();
        sub = pit_sub();
        b2 = bda_ticks();
        if (b1 == b2)
            break;
    }
    if (init) {
        if (b2 == last_b && last_sub >= 49152UL && sub < 16384UL)
            b2++;
        else if (b2 + 1UL == last_b && sub < 16384UL &&
                 last_sub < 16384UL)
            b2++;
        else if (b2 == last_b + 1UL && sub >= 65400UL &&
                 last_sub >= 65000UL && sub >= last_sub)
            b2--;
        if (b2 < last_b || (b2 == last_b && sub < last_sub)) {
            b2 = last_b;
            sub = last_sub;
        }
    }
    init = 1;
    last_b = b2;
    last_sub = sub;
    *out_lo = (b2 << 16) | sub;
    *out_hi = b2 >> 16;
}

DWORD WINAPI GetTickCount(void)
{
    DWORD lo, hi;
    W32T("GetTickCount");

    qpc_read(&lo, &hi);
    return qpc_to_ms(lo, hi);
}

BOOL WINAPI QueryPerformanceFrequency(DWORD *f)
{
    W32T("QueryPerformanceFrequency");

    if (f == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    f[0] = 1193182UL;
    f[1] = 0;
    return TRUE;
}

BOOL WINAPI QueryPerformanceCounter(DWORD *c)
{
    W32T("QueryPerformanceCounter");

    if (c == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    qpc_read(&c[0], &c[1]);
    return TRUE;
}

void WINAPI Sleep(DWORD ms)
{
    DWORD start;
    struct dregs r;
    W32T("Sleep");

    if (ms == 0) {
        w32_zero(&r, sizeof r);
        r.eax = 0x1680;
        int2f(&r);
        return;
    }
    start = GetTickCount();
    while (GetTickCount() - start < ms) {
        w32_zero(&r, sizeof r);
        r.eax = 0x1680;
        int2f(&r);
    }
}
