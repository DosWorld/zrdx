/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * KERNEL32.DLL: the environment. The DOS environment is copied
 * at first use into one block "A=B\0C=D\0\0" (variables of any
 * length); every change builds a new block.
 */
#include "w32.h"

#define ENVMAX 32768UL
#define PAGE 0x1000UL

extern void *WINAPI VirtualAlloc(void *, DWORD, DWORD, DWORD);
extern BOOL WINAPI VirtualFree(void *, DWORD, DWORD);
extern int WINAPI MultiByteToWideChar(UINT, DWORD, const char *,
                                      int, WORD *, int);
extern int WINAPI WideCharToMultiByte(UINT, DWORD, const WORD *,
                                      int, char *, int,
                                      const char *, BOOL *);

static char *eblk;
static DWORD ehandle;
static DWORD elen;

static DWORD slen(const char *s)
{
    DWORD n = 0;

    while (s[n])
        n++;
    return n;
}

static char up(char c)
{
    return c >= 'a' && c <= 'z' ? (char)(c - 32) : c;
}

/* name (nul ended) equals the name part of the entry at e */
static int match(const char *e, const char *name)
{
    while (*name && *e != '=' && up(*e) == up(*name)) {
        e++;
        name++;
    }
    return *name == 0 && *e == '=';
}

/* new zero filled block of at least n bytes */
static char *newblock(DWORD n, DWORD *handle)
{
    return w32_pages((n + 2 * PAGE - 1) & ~(PAGE - 1), handle);
}

static int einit(void)
{
    char *psp, *env;
    struct dregs r;
    DWORD sel, n = 0;

    if (eblk)
        return 1;
    env = NULL;
    psp = w32_psp();
    if (psp) {
        sel = *(WORD *)(psp + 0x2C);
        w32_zero(&r, sizeof r);
        r.eax = 0x0006;
        r.ebx = sel;
        dpmi31(&r);
        if (!r.cf && sel)
            env = (char *)(((r.ecx & 0xFFFF) << 16) |
                           (r.edx & 0xFFFF));
    }
    if (env)
        while (n < ENVMAX && (env[n] || env[n + 1]))
            n++;
    eblk = newblock(n + 2, &ehandle);
    if (eblk == NULL)
        return 0;
    if (env && n)
        w32_copy(eblk, env, n);
    elen = n ? n + 1 : 0;
    return 1;
}

void w32_envfree(void)
{
    if (eblk)
        w32_freepages(ehandle);
    eblk = NULL;
}

static char *find(const char *name)
{
    char *e;

    for (e = eblk; *e; e += slen(e) + 1)
        if (match(e, name))
            return e;
    return NULL;
}

DWORD WINAPI GetEnvironmentVariableA(const char *name, char *buf,
                                     DWORD size)
{
    char *e;
    DWORD n;
    W32T("GetEnvironmentVariableA");

    if (name == NULL || (size > 0 && buf == NULL) || !einit()) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    e = find(name);
    if (e == NULL) {
        w32_seterr(ERROR_ENVVAR_NOT_FOUND);
        return 0;
    }
    e += slen(name) + 1;
    n = slen(e);
    if (n >= size)
        return n + 1;
    w32_copy(buf, e, n + 1);
    return n;
}

BOOL WINAPI SetEnvironmentVariableA(const char *name,
                                    const char *value)
{
    char *nb, *e, *d;
    DWORD h, n, vl = 0;
    W32T("SetEnvironmentVariableA");

    if (name == NULL || name[0] == 0 || !einit()) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    for (n = 0; name[n]; n++)
        if (name[n] == '=') {
            w32_seterr(ERROR_INVALID_PARAMETER);
            return FALSE;
        }
    if (value)
        vl = slen(value);
    if (value == NULL && find(name) == NULL) {
        w32_seterr(ERROR_ENVVAR_NOT_FOUND);
        return FALSE;
    }
    if (elen + n + vl + 3 > ENVMAX * 2) {
        w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
        return FALSE;
    }
    nb = newblock(elen + n + vl + 3, &h);
    if (nb == NULL) {
        w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
        return FALSE;
    }
    d = nb;
    for (e = eblk; *e; e += slen(e) + 1)
        if (!match(e, name)) {
            w32_copy(d, e, slen(e) + 1);
            d += slen(e) + 1;
        }
    if (value) {
        w32_copy(d, name, n);
        d += n;
        *d++ = '=';
        w32_copy(d, value, vl + 1);
        d += vl + 1;
    }
    elen = (DWORD)(d - nb) + (d != nb);
    w32_freepages(ehandle);
    eblk = nb;
    ehandle = h;
    return TRUE;
}

DWORD WINAPI GetEnvironmentVariableW(const WORD *name, WORD *buf,
                                     DWORD size)
{
    char n[128], v[ENVMAX / 32], *big = NULL;
    const char *src;
    DWORD len, ret = 0;
    int need, wlen;
    W32T("GetEnvironmentVariableW");

    if (name == NULL || (size > 0 && buf == NULL) ||
            !WideCharToMultiByte(0, 0, name, -1, n, sizeof n,
                                  NULL, NULL)) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    len = GetEnvironmentVariableA(n, v, sizeof v);
    if (len == 0)
        return 0;
    src = v;
    if (len >= sizeof v) {
        big = VirtualAlloc(NULL, len, 0x3000UL, 4);
        if (big == NULL) {
            w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
            return 0;
        }
        GetEnvironmentVariableA(n, big, len);
        src = big;
    }
    need = MultiByteToWideChar(0, 0, src, -1, NULL, 0);
    if (need > 0) {
        if ((DWORD)need > size) {
            ret = (DWORD)need;
        } else {
            wlen = MultiByteToWideChar(0, 0, src, -1, buf, need);
            if (wlen > 0)
                ret = (DWORD)(wlen - 1);
        }
    }
    if (big)
        VirtualFree(big, 0, 0x8000UL);
    return ret;
}

BOOL WINAPI SetEnvironmentVariableW(const WORD *name,
                                    const WORD *value)
{
    char n[128], v[ENVMAX / 32];
    W32T("SetEnvironmentVariableW");

    if (name == NULL ||
            !WideCharToMultiByte(0, 0, name, -1, n, sizeof n,
                                  NULL, NULL) ||
            (value && !WideCharToMultiByte(0, 0, value, -1, v,
                                           sizeof v, NULL,
                                           NULL))) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    return SetEnvironmentVariableA(n, value ? v : NULL);
}

char *WINAPI GetEnvironmentStringsA(void)
{
    char *c;
    W32T("GetEnvironmentStringsA");

    if (!einit())
        return NULL;
    c = VirtualAlloc(NULL, elen + 2, 0x3000UL, 4);
    if (c)
        w32_copy(c, eblk, elen + 1);
    return c;
}

WORD *WINAPI GetEnvironmentStringsW(void)
{
    WORD *c, *dst;
    const char *e;
    DWORD total = 1;
    int w;
    W32T("GetEnvironmentStringsW");

    if (!einit())
        return NULL;
    for (e = eblk; *e; e += slen(e) + 1) {
        w = MultiByteToWideChar(0, 0, e, -1, NULL, 0);
        if (w <= 0)
            return NULL;
        total += (DWORD)w;
    }
    if (total == 1)
        total = 2;
    c = VirtualAlloc(NULL, total * 2, 0x3000UL, 4);
    if (c == NULL)
        return NULL;
    dst = c;
    for (e = eblk; *e; e += slen(e) + 1) {
        w = MultiByteToWideChar(0, 0, e, -1, dst,
                                (int)(total - (DWORD)(dst - c)));
        if (w <= 0) {
            VirtualFree(c, 0, 0x8000UL);
            return NULL;
        }
        dst += w;
    }
    *dst = 0;
    return c;
}

BOOL WINAPI FreeEnvironmentStringsA(char *p)
{
    W32T("FreeEnvironmentStringsA");
    return VirtualFree(p, 0, 0x8000UL);
}

BOOL WINAPI FreeEnvironmentStringsW(WORD *p)
{
    W32T("FreeEnvironmentStringsW");
    return VirtualFree(p, 0, 0x8000UL);
}
