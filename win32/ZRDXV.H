/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * GCC wrappers of the ZRDX vendor API (the calls of
 * sdk/ZRDXAPI.H) for KERNEL32.DLL, which has no C runtime.
 * The service is a far entry found with INT 2Fh 168Ah.
 */
#ifndef ZRDXV_H
#define ZRDXV_H

static unsigned long zrdx_vp[2];

/* esi = name, ebx = far pointer storage; the call returns the
   entry selector in ES, which is restored. 0 = found */
static __inline__ unsigned zrdx_find(const char *name,
                                     unsigned long *vp)
{
    unsigned r;

    __asm__ __volatile__("push %%es\n\tmov $0x168A, %%ax\n\t"
                         "int $0x2F\n\tmov %%edi, (%%ebx)\n\t"
                         "mov %%es, 4(%%ebx)\n\tpop %%es\n\t"
                         "movzx %%al, %%eax"
                         : "=a"(r) : "S"(name), "b"(vp)
                         : "edi", "memory", "cc");
    return r;
}

/* far call of the entry, eax = 0 on failure */
static __inline__ unsigned long zrdx_cz(unsigned long fn,
                                        unsigned long ebx,
                                        const void *edx,
                                        unsigned long *vp)
{
    __asm__ __volatile__("lcall *(%%esi)\n\tsbb %%ecx, %%ecx\n\t"
                         "not %%ecx\n\tand %%ecx, %%eax"
                         : "+a"(fn)
                         : "b"(ebx), "d"(edx), "S"(vp)
                         : "ecx", "memory", "cc");
    return fn;
}

/* far call of the entry, eax as returned */
static __inline__ unsigned long zrdx_cr(unsigned long fn,
                                        unsigned long ebx,
                                        const void *edx,
                                        unsigned long *vp)
{
    __asm__ __volatile__("lcall *(%%esi)"
                         : "+a"(fn)
                         : "b"(ebx), "d"(edx), "S"(vp)
                         : "memory", "cc");
    return fn;
}

/* fn 6: path of the main program to buf, eax = its image base,
   *rec = its module handle; eax = 0 on failure */
static __inline__ unsigned long zrdx_pinfo(char *buf,
                                           unsigned long *vp,
                                           unsigned long *rec)
{
    unsigned long r;

    __asm__ __volatile__("mov $6, %%eax\n\tlcall *(%%esi)\n\t"
                         "mov %%ebx, (%%edi)\n\t"
                         "sbb %%ecx, %%ecx\n\t"
                         "not %%ecx\n\tand %%ecx, %%eax"
                         : "=&a"(r), "+D"(rec)
                         : "d"(buf), "S"(vp)
                         : "ebx", "ecx", "memory", "cc");
    return r;
}

#define ZrdxInit() zrdx_find("ZRDX", zrdx_vp)
#define ZrdxTlsTable() zrdx_cr(9, 0, 0, zrdx_vp)
#define ZrdxSetFS(sel) \
    zrdx_cr(8, 0, (const void *)(unsigned long)(sel), zrdx_vp)

#endif
