/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * MSVCRT.DLL: general utilities (qsort, bsearch, rand, abs, the
 * environment, integer to text, path splitting).
 */
#include "crt.h"

typedef int (__cdecl * CmpFn)(const void *, const void *);

extern DWORD WINAPI GetEnvironmentVariableA(const char *, char *,
        DWORD);
extern BOOL WINAPI SetEnvironmentVariableA(const char *,
        const char *);
extern BOOL WINAPI FreeEnvironmentStringsA(char *);
extern DWORD WINAPI GetFullPathNameA(const char *, DWORD, char *,
                                     char **);
extern DWORD __cdecl strlen(const char *s);
extern char *__cdecl strcpy(char *d, const char *s);
extern char *__cdecl strchr(const char *s, int c);
extern char *__cdecl strrchr(const char *s, int c);
extern void *__cdecl memcpy(void *d, const void *s, DWORD n);
extern void *__cdecl memset(void *d, int c, DWORD n);

static unsigned long seed = 1;

typedef struct EnvCache {
    struct EnvCache *next;
    char text[1];
} EnvCache;

static EnvCache *envcache;

void crt_lib_free(void)
{
    EnvCache *c;

    while ((c = envcache) != NULL) {
        envcache = c->next;
        free(c);
    }
}

static void swap(char *a, char *b, DWORD size)
{
    char t;

    while (size--) {
        t = *a;
        *a++ = *b;
        *b++ = t;
    }
}

/* heap sort: no recursion, no extra memory */
static void sift(char *base, DWORD size, DWORD root, DWORD n,
                 CmpFn cmp)
{
    DWORD child;

    for (;;) {
        child = 2 * root + 1;
        if (child >= n)
            return;
        if (child + 1 < n && cmp(base + child * size,
                                 base + (child + 1) * size) < 0)
            child++;
        if (cmp(base + root * size, base + child * size) >= 0)
            return;
        swap(base + root * size, base + child * size, size);
        root = child;
    }
}

void __cdecl qsort(void *base, DWORD n, DWORD size, CmpFn cmp)
{
    char *b = base;
    DWORD i;

    if (n < 2 || size == 0)
        return;
    for (i = n / 2; i > 0; i--)
        sift(b, size, i - 1, n, cmp);
    for (i = n - 1; i > 0; i--) {
        swap(b, b + i * size, size);
        sift(b, size, 0, i, cmp);
    }
}

void *__cdecl bsearch(const void *key, const void *base, DWORD n,
                      DWORD size, CmpFn cmp)
{
    DWORD lo = 0, hi = n, mid;
    int r;

    while (lo < hi) {
        mid = lo + (hi - lo) / 2;
        r = cmp(key, (const char *)base + mid * size);
        if (r == 0)
            return (char *)base + mid * size;
        if (r < 0)
            hi = mid;
        else
            lo = mid + 1;
    }
    return NULL;
}

void __cdecl srand(unsigned s)
{
    seed = s;
}

int __cdecl rand(void)
{
    seed = seed * 214013UL + 2531011UL;
    return (int)((seed >> 16) & 0x7FFF);
}

int __cdecl abs(int v)
{
    return v < 0 ? -v : v;
}

long __cdecl labs(long v)
{
    return v < 0 ? -v : v;
}

char *__cdecl getenv(const char *name)
{
    char probe[2];
    DWORD n = GetEnvironmentVariableA(name, probe, 0);
    EnvCache *c;

    if (n == 0)
        return NULL;
    c = malloc(sizeof(EnvCache) + n);
    if (c == NULL)
        return NULL;
    GetEnvironmentVariableA(name, c->text, n + 1);
    c->next = envcache;
    envcache = c;
    return c->text;
}

WORD *__cdecl _wgetenv(const WORD *name)
{
    char nbuf[128], probe[2];
    DWORD n;
    char *val;
    int need;
    EnvCache *c;

    if (name == NULL || name[0] == 0)
        return NULL;
    if (WideCharToMultiByte(0, 0, name, -1, nbuf, sizeof nbuf,
                            NULL, NULL) == 0)
        return NULL;
    n = GetEnvironmentVariableA(nbuf, probe, 0);
    if (n == 0)
        return NULL;
    val = malloc(n + 1);
    if (val == NULL)
        return NULL;
    GetEnvironmentVariableA(nbuf, val, n + 1);
    need = MultiByteToWideChar(0, 0, val, -1, NULL, 0);
    if (need <= 0) {
        free(val);
        return NULL;
    }
    c = malloc(sizeof(EnvCache) + (DWORD)need * sizeof(WORD));
    if (c == NULL) {
        free(val);
        return NULL;
    }
    MultiByteToWideChar(0, 0, val, -1, (WORD *)c->text, need);
    free(val);
    c->next = envcache;
    envcache = c;
    return (WORD *)c->text;
}

int __cdecl _putenv(const char *s)
{
    char name[64];
    DWORD n = 0;

    while (s[n] && s[n] != '=' && n < 63) {
        name[n] = s[n];
        n++;
    }
    name[n] = 0;
    if (s[n] != '=' || n == 0)
        return -1;
    if (s[n + 1] == 0)
        SetEnvironmentVariableA(name, NULL);
    else if (!SetEnvironmentVariableA(name, s + n + 1))
        return -1;
    return 0;
}

typedef struct RmRegs {
    DWORD edi, esi, ebp, rsv;
    DWORD ebx, edx, ecx, eax;
    WORD flags, es, ds, fs, gs, ip, cs, sp, ss;
} RmRegs;

typedef char chk_rmregs[
    (sizeof(RmRegs) >= 50 && sizeof(RmRegs) <= 52) ? 1 : -1];

extern int dpmi_rm21(RmRegs *rm);
#pragma aux dpmi_rm21 = \
    "push es" \
    "push ds" \
    "pop es" \
    "mov eax, 0300h" \
    "mov ebx, 21h" \
    "xor ecx, ecx" \
    "int 31h" \
    "pop es" \
    "sbb eax, eax" \
    parm [edi] \
    value [eax] \
    modify [ebx ecx];

static int find_comspec(char *buf, DWORD sz)
{
    DWORD n = GetEnvironmentVariableA("COMSPEC", buf, sz);

    if (n == 0 || n >= sz)
        strcpy(buf, "C:\\COMMAND.COM");
    return GetFileAttributesA(buf) != 0xFFFFFFFFUL;
}

int __cdecl system(const char *cmd)
{
    char comspec[260];
    DWORD clen, tlen, k, env_sz, paras, err;
    char *env;
    struct dregs r;
    WORD seg, sel;
    BYTE *low;
    RmRegs rm;
    int exit_code;

    if (cmd == NULL)
        return find_comspec(comspec, sizeof comspec) ? 1 : 0;
    crt_flush_streams();
    if (!find_comspec(comspec, sizeof comspec)) {
        crt_errno = CRT_ENOENT;
        return -1;
    }
    if (cmd[0] == 0)
        return 0;
    clen = strlen(cmd);
    tlen = 4 + clen;
    if (tlen > 126) {
        crt_errno = 7;
        return -1;
    }
    env = GetEnvironmentStringsA();
    env_sz = 0;
    if (env != NULL) {
        k = 0;
        while (k < 32768UL && (env[k] || env[k + 1]))
            k++;
        env_sz = (k == 0) ? 2 : k + 2;
        if (env_sz > 32768UL)
            env_sz = 0;
    }
    paras = 32 + ((env_sz + 15) >> 4);
    memset(&r, 0, sizeof r);
    r.eax = 0x0100;
    r.ebx = paras;
    dpmi31(&r);
    if (r.cf) {
        if (env)
            FreeEnvironmentStringsA(env);
        crt_errno = CRT_ENOMEM;
        return -1;
    }
    seg = (WORD)(r.eax & 0xFFFF);
    sel = (WORD)(r.edx & 0xFFFF);
    low = (BYTE *)((DWORD)seg << 4);
    memset(low, 0, 512);
    *(WORD *)(low + 0) = env_sz ? (WORD)(seg + 32) : 0;
    *(WORD *)(low + 2) = 64;
    *(WORD *)(low + 4) = seg;
    *(WORD *)(low + 6) = 16;
    *(WORD *)(low + 8) = seg;
    *(WORD *)(low + 10) = 32;
    *(WORD *)(low + 12) = seg;
    memset(low + 17, ' ', 11);
    memset(low + 33, ' ', 11);
    low[64] = (BYTE)tlen;
    memcpy(low + 65, " /C ", 4);
    memcpy(low + 69, cmd, clen);
    low[65 + tlen] = 13;
    strcpy((char *)(low + 200), comspec);
    if (env_sz > 0)
        memcpy(low + 512, env, env_sz);
    if (env)
        FreeEnvironmentStringsA(env);
    memset(&rm, 0, sizeof rm);
    rm.eax = 0x4B00;
    rm.ds = seg;
    rm.edx = 200;
    rm.es = seg;
    rm.ebx = 0;
    rm.ss = 0;
    rm.sp = 0;
    if (dpmi_rm21(&rm) != 0 || (rm.flags & 1)) {
        err = rm.eax & 0xFFFF;
        memset(&r, 0, sizeof r);
        r.eax = 0x0101;
        r.edx = sel;
        dpmi31(&r);
        crt_seterr_win(err ? err : 2);
        return -1;
    }
    memset(&rm, 0, sizeof rm);
    rm.eax = 0x4D00;
    dpmi_rm21(&rm);
    exit_code = (int)(rm.eax & 0xFF);
    memset(&r, 0, sizeof r);
    r.eax = 0x0101;
    r.edx = sel;
    dpmi31(&r);
    return exit_code;
}

int __cdecl _wsystem(const WORD *wcmd)
{
    char cmd[260];

    if (wcmd == NULL)
        return system(NULL);
    if (WideCharToMultiByte(0, 0, wcmd, -1, cmd, sizeof cmd,
                            NULL, NULL) == 0) {
        crt_errno = CRT_EINVAL;
        return -1;
    }
    return system(cmd);
}

static const char digits[] =
    "0123456789abcdefghijklmnopqrstuvwxyz";

static char *utoa_base(unsigned long v, char *buf, int radix,
                       int neg)
{
    char tmp[34];
    int n = 0, i = 0;

    if (radix < 2 || radix > 36) {
        buf[0] = 0;
        return buf;
    }
    do {
        tmp[n++] = digits[v % radix];
        v /= radix;
    } while (v);
    if (neg)
        buf[i++] = '-';
    while (n)
        buf[i++] = tmp[--n];
    buf[i] = 0;
    return buf;
}

char *__cdecl _ultoa(unsigned long v, char *buf, int radix)
{
    return utoa_base(v, buf, radix, 0);
}

char *__cdecl _ltoa(long v, char *buf, int radix)
{
    if (v < 0 && radix == 10)
        return utoa_base(0 - (unsigned long)v, buf, radix, 1);
    return utoa_base((unsigned long)v, buf, radix, 0);
}

char *__cdecl _itoa(int v, char *buf, int radix)
{
    return _ltoa(v, buf, radix);
}

char *__cdecl _fullpath(char *buf, const char *path, DWORD size)
{
    char tmp[300];
    DWORD n = GetFullPathNameA(path, sizeof tmp, tmp, NULL);

    if (n == 0 || n >= sizeof tmp)
        return NULL;
    if (buf == NULL)
        buf = malloc(n + 1 > size ? n + 1 : size);
    else if (n >= size) {
        crt_errno = CRT_ERANGE;
        return NULL;
    }
    if (buf)
        crt_copy(buf, tmp, n + 1);
    return buf;
}

void __cdecl _splitpath(const char *path, char *drive, char *dir,
                        char *fname, char *ext)
{
    const char *p = path, *slash, *dot;
    DWORD n;

    if (drive)
        drive[0] = 0;
    if (p[0] && p[1] == ':') {
        if (drive) {
            drive[0] = p[0];
            drive[1] = ':';
            drive[2] = 0;
        }
        p += 2;
    }
    slash = strrchr(p, '\\');
    dot = strrchr(p, '/');
    if (dot > slash)
        slash = dot;
    n = slash ? (DWORD)(slash + 1 - p) : 0;
    if (dir) {
        crt_copy(dir, p, n);
        dir[n] = 0;
    }
    p += n;
    dot = strrchr(p, '.');
    n = dot ? (DWORD)(dot - p) : strlen(p);
    if (fname) {
        crt_copy(fname, p, n);
        fname[n] = 0;
    }
    if (ext)
        strcpy(ext, dot ? dot : "");
}

void __cdecl _makepath(char *path, const char *drive,
                       const char *dir,
                       const char *fname, const char *ext)
{
    DWORD n = 0, k;

    path[0] = 0;
    if (drive && drive[0]) {
        path[n++] = drive[0];
        path[n++] = ':';
    }
    if (dir && dir[0]) {
        k = strlen(dir);
        crt_copy(path + n, dir, k);
        n += k;
        if (path[n - 1] != '\\' && path[n - 1] != '/')
            path[n++] = '\\';
    }
    if (fname) {
        k = strlen(fname);
        crt_copy(path + n, fname, k);
        n += k;
    }
    if (ext && ext[0]) {
        if (ext[0] != '.')
            path[n++] = '.';
        k = strlen(ext);
        crt_copy(path + n, ext, k);
        n += k;
    }
    path[n] = 0;
}
