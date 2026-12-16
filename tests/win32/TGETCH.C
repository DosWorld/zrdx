/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Tests of _kbhit, _getch and _getche over redirected stdin
 * (KEYS.TXT = "abc" CR LF). At the end of a file DOS still
 * reports a key and _getch reads Ctrl-Z. Prints "GETCH: ok"
 * or "GETCH: fail NNN" (NNN = check number).
 */
#define TNAME "GETCH"
#include "tcheck.h"

extern int __cdecl _kbhit(void);
extern int __cdecl _getch(void);
extern int __cdecl _getche(void);
extern void __cdecl exit(int);

void mainCRTStartup(void)
{
    CHECK(_kbhit() == 1);
    CHECK(_getch() == 'a');
    CHECK(_kbhit() == 1);
    CHECK(_getch() == 'b');
    CHECK(_getche() == 'c');
    CHECK(_getch() == 13);
    CHECK(_getch() == 10);
    dos_print("GETCH: ok\r\n$");
    exit(0);
}
