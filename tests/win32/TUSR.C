/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Task 210: wsprintf, MessageBox, key state, system metrics
 * and the OEM conversions of USER32.DLL. The key state is
 * tested by writing the BIOS bytes 0x417, 0x418 and 0x496.
 * Prints "USR: ok" or "USR: fail NNN".
 */
#include "tw32.h"

typedef unsigned short WCH;
typedef unsigned char U8;

extern int __cdecl wsprintfA(char *, const char *, ...);
extern int __cdecl wsprintfW(WCH *, const WCH *, ...);
extern int W wvsprintfA(char *, const char *, const DWORD *);
extern int W MessageBoxA(void *, const char *, const char *,
                         unsigned);
extern int W MessageBoxW(void *, const WCH *, const WCH *,
                         unsigned);
extern short W GetKeyState(int);
extern short W GetAsyncKeyState(int);
extern int W GetSystemMetrics(int);
extern int W CharToOemA(const char *, char *);
extern int W OemToCharA(const char *, char *);
extern int W CharToOemBuffA(const char *, char *, DWORD);
extern int W CharToOemW(const WCH *, char *);
extern int W OemToCharW(const char *, WCH *);

#define TNAME "USR"
#include "tcheck.h"

extern void cli(void);
#pragma aux cli = "cli";
extern void sti(void);
#pragma aux sti = "sti";

static int same(const char *a, const char *b)
{
    while (*a && *a == *b) {
        a++;
        b++;
    }
    return *a == *b;
}

static int wsame(const WCH *a, const WCH *b)
{
    while (*a && *a == *b) {
        a++;
        b++;
    }
    return *a == *b;
}

static void fmt_tests(void)
{
    char b[1200];
    WCH w[64];
    DWORD args[2];
    int i;

    CHECK(wsprintfA(b, "%d|%5d|%-5d|%05d", -42, 7, 7, 42) == 21);
    CHECK(same(b, "-42|    7|7    |00042"));
    wsprintfA(b, "%u %x %X %#x %lu", 7, 255, 255, 255,
              3000000000UL);
    CHECK(same(b, "7 ff FF 0xff 3000000000"));
    wsprintfA(b, "%s|%10s|%-6s|%.2s", "abc", "abc", "abc",
              "abc");
    CHECK(same(b, "abc|       abc|abc   |ab"));
    wsprintfA(b, "%c%c%%%s", 'A', 'B', (char *)0);
    CHECK(same(b, "AB%(null)"));
    wsprintfA(b, "%hd %08X %p", 65535, 0xBEEF, 0x1234);
    CHECK(same(b, "-1 0000BEEF 00001234"));
    args[0] = 5;
    args[1] = (DWORD)"x";
    CHECK(wvsprintfA(b, "%d %s", args) == 3 && same(b, "5 x"));
    for (i = 0; i < 1100; i++)
        b[i] = 'z';
    b[1100] = 0;
    CHECK(wsprintfA(b + 0, "%s", "q") == 1);
    {
        static char big[1200];

        for (i = 0; i < 1100; i++)
            big[i] = 'z';
        CHECK(wsprintfA(b, "%s", big) == 1023);
    }
    CHECK(wsprintfW(w, L"%s=%d", L"ab", 12) == 5);
    CHECK(wsame(w, L"ab=12"));
    wsprintfW(w, L"%S|%c", "xy", L'W');
    CHECK(wsame(w, L"xy|W"));
}

static void misc_tests(void)
{
    char o[16], b[16];
    WCH w[16];

    CHECK(MessageBoxA(0, "text", "cap", 0) == 1);
    CHECK(MessageBoxA(0, "text", "cap", 4) == 6);
    CHECK(MessageBoxA(0, "text", "cap", 2) == 3);
    CHECK(MessageBoxA(0, "text", "cap", 5) == 4);
    CHECK(MessageBoxW(0, L"wtext", L"wcap", 1) == 1);
    CHECK(GetKeyState(0x41) == 0 && GetAsyncKeyState(0x41) == 0);
    CHECK(GetSystemMetrics(0) == 640);
    CHECK(GetSystemMetrics(1) == 400);
    CHECK(GetSystemMetrics(99) == 0);
    CHECK(CharToOemA("AbC1", o) && same(o, "AbC1"));
    CHECK(CharToOemBuffA("xyz", o, 3) && o[2] == 'z');
    b[0] = (char)0xE9;
    b[1] = 0;
    CHECK(CharToOemA(b, o) && o[0] != 0);
    CHECK(OemToCharA(o, b) && (U8)b[0] == 0xE9);
    CHECK(CharToOemW(L"Ab", o) && same(o, "Ab"));
    CHECK(OemToCharW("Ab", w) && wsame(w, L"Ab"));
}

typedef struct {
    short vk;
    U8 at, mask;
} Down;

typedef struct {
    U8 b[3];
    short neg1, neg2, zero;
} Side;

typedef struct {
    short vk;
    U8 on, down;
} Lock;

static const Down downs[13] = {
    {0x10, 0, 1}, {0x10, 0, 2}, {0x11, 0, 4}, {0x12, 0, 8},
    {0x14, 1, 0x40}, {0x90, 1, 0x20}, {0x91, 1, 0x10},
    {0xA0, 0, 2}, {0xA1, 0, 1}, {0xA2, 1, 1}, {0xA3, 2, 4},
    {0xA4, 1, 2}, {0xA5, 2, 8}
};

/* BIOS bytes of a left or right Shift, Ctrl and Alt */
static const Side sides[6] = {
    {{2, 0, 0}, 0x10, 0xA0, 0xA1}, {{1, 0, 0}, 0x10, 0xA1, 0xA0},
    {{4, 1, 0}, 0x11, 0xA2, 0xA3}, {{4, 0, 4}, 0x11, 0xA3, 0xA2},
    {{8, 2, 0}, 0x12, 0xA4, 0xA5}, {{8, 0, 8}, 0x12, 0xA5, 0xA4}
};

static const Lock locks[3] = {
    {0x14, 0x40, 0x40}, {0x90, 0x20, 0x20}, {0x91, 0x10, 0x10}
};

/* sets the bytes 417, 418, 496, calls both, restores them */
static int probe(const U8 *v, int vk, WCH key, WCH async)
{
    volatile U8 *const p[3] = {
        (volatile U8 *)0x417,
        (volatile U8 *)0x418, (volatile U8 *)0x496
    };
    U8 save[3];
    short k, a;
    int i;

    cli();
    for (i = 0; i < 3; i++) {
        save[i] = p[i][0];
        p[i][0] = v[i];
    }
    k = GetKeyState(vk);
    a = GetAsyncKeyState(vk);
    for (i = 0; i < 3; i++)
        p[i][0] = save[i];
    sti();
    return (WCH)k == key && (WCH)a == async;
}

static void key_tests(void)
{
    static const U8 none[3] = {0, 0, 0};
    static const U8 all[3] = {255, 255, 255};
    U8 v[3];
    int i, j, ok;

    for (ok = 1, i = 0; i < 13; i++) {
        v[0] = v[1] = v[2] = 0;
        v[downs[i].at] = downs[i].mask;
        ok &= probe(v, downs[i].vk, 0x8000, 0x8000);
    }
    CHECK(ok);
    for (ok = 1, i = 0; i < 13; i++)
        ok &= probe(none, downs[i].vk, 0, 0);
    CHECK(ok);
    for (ok = 1, i = 0; i < 6; i++) {
        ok &= probe(sides[i].b, sides[i].neg1, 0x8000, 0x8000);
        ok &= probe(sides[i].b, sides[i].neg2, 0x8000, 0x8000);
        ok &= probe(sides[i].b, sides[i].zero, 0, 0);
    }
    CHECK(ok);
    for (ok = 1, i = 0; i < 3; i++) {
        v[0] = locks[i].on;
        v[1] = 0;
        v[2] = 0;
        ok &= probe(v, locks[i].vk, 1, 0);
        v[1] = locks[i].down;
        ok &= probe(v, locks[i].vk, 0x8001, 0x8000);
        v[0] = 0;
        ok &= probe(v, locks[i].vk, 0x8000, 0x8000);
    }
    CHECK(ok);
    for (ok = 1, j = 0; j < 2; j++)
        ok &= probe(j ? all : none, 0x41, 0, 0);
    CHECK(ok);
}

void mainCRTStartup(void)
{
    fmt_tests();
    misc_tests();
    key_tests();
    dos_print("\r\nUSR: ok\r\n$");
    ExitProcess(0);
}
