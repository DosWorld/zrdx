/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Tests of _kbhit, _getch and _getche over redirected stdin
 * (KEYS.TXT = "abc" CR LF). At the end of a file DOS still
 * reports a key and _getch reads Ctrl-Z. Prints "GETCH: ok"
 * or "GETCH: fail NN" (NN = check number).
 */
extern int __cdecl _kbhit(void);
extern int __cdecl _getch(void);
extern int __cdecl _getche(void);
extern void __cdecl exit(int);

extern int __stdcall WriteFile(void *, const void *,
                               unsigned long,
                               unsigned long *, void *);
extern void *__stdcall GetStdHandle(unsigned long);

static void say(const char *s)
{
    unsigned long n = 0, w;

    while (s[n])
        n++;
    WriteFile(GetStdHandle(0xFFFFFFF5UL), s, n, &w, 0);
}

static int step;

static void fail(void)
{
    char t[] = "GETCH: fail 00\r\n";

    t[12] = (char)('0' + step / 10);
    t[13] = (char)('0' + step % 10);
    say(t);
    exit(step);
}

#define CHECK(c) do { step++; if (!(c)) fail(); } while (0)

void mainCRTStartup(void)
{
    CHECK(_kbhit() == 1);
    CHECK(_getch() == 'a');
    CHECK(_kbhit() == 1);
    CHECK(_getch() == 'b');
    CHECK(_getche() == 'c');
    CHECK(_getch() == 13);
    CHECK(_getch() == 10);
    say("GETCH: ok\r\n");
    exit(0);
}
