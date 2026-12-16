/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * dos_print: write a '$'-terminated string to the DOS
 * standard output (INT 21h, AH=9).
 */
#ifndef DOSPRINT_H
#define DOSPRINT_H

extern void dos_print(const char *text);
#pragma aux dos_print = \
    "mov ah, 9" \
    "int 21h" \
    parm [edx] \
    modify [eax];

#endif
