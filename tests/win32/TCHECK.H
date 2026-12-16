/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Shared by the Win32 tests: the step counter, fail() and
 * CHECK(). Define TNAME ("USR") first. A test without tw32.h
 * gets ExitProcess here. fail() prints "TNAME: fail NNN" (the
 * step) with dos_print and exits with 1.
 */
#ifndef TCHECK_H
#define TCHECK_H

#include "dosprint.h"

#ifndef TW32_H
extern void __stdcall ExitProcess(unsigned);
#endif

static int step;

static void fail(void)
{
    static char text[] = "\r\n" TNAME ": fail 000\r\n$";
    int end = sizeof text - 5;

    text[end] = (char)('0' + step % 10);
    text[end - 1] = (char)('0' + step / 10 % 10);
    text[end - 2] = (char)('0' + step / 100 % 10);
    dos_print(text);
    ExitProcess(1);
}

#define CHECK(c) do { step++; if (!(c)) fail(); } while (0)

#endif
