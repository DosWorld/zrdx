/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Faulting client: CLTS in ring 3 raises a general protection
 * fault; the PE layer reports "Unhandled exception" and the
 * client ends with a nonzero exit code.
 */
extern unsigned long __stdcall GetVersion(void);
extern void fault(void);
#pragma aux fault = 0x0F 0x06;

void mainCRTStartup(void)
{
    GetVersion();
    fault();
}
