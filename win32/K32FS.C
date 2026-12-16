/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * KERNEL32.DLL: directories, names and attributes over DOS.
 * Every call tries the long file name function (INT 21h 71xxh)
 * first and the plain DOS function when the LFN API is absent.
 */
#include "W32.H"

#define GENERIC_WRITE 0x40000000UL

extern DWORD WINAPI GetEnvironmentVariableA(const char *, char *,
        DWORD);
extern HANDLE WINAPI CreateFileA(const char *, DWORD, DWORD,
                                 void *,
                                 DWORD, DWORD, HANDLE);
extern BOOL WINAPI CloseHandle(HANDLE);
extern BOOL WINAPI ReadFile(HANDLE, void *, DWORD, DWORD *,
                            void *);
extern BOOL WINAPI WriteFile(HANDLE, const void *, DWORD,
                             DWORD *,
                             void *);
extern DWORD WINAPI GetLastError(void);
extern DWORD WINAPI GetTickCount(void);
extern int WINAPI MultiByteToWideChar(UINT, DWORD, const char *,
                                      int, WORD *, int);

void w32_dos2(struct dregs *r, DWORD lfnax, DWORD plainax)
{
    struct dregs saved = *r;

    r->eax = lfnax;
    dos21(r);
    if (r->cf && (r->eax & 0xFFFF) == 0x7100) {
        *r = saved;
        r->eax = plainax;
        dos21(r);
    }
}

static DWORD slen(const char *s)
{
    DWORD n = 0;

    while (s[n])
        n++;
    return n;
}

/* sets the Win32 error from a failed DOS call, returns FALSE */
static BOOL dosfail(const struct dregs *r)
{
    w32_seterr(w32_doserr(r));
    return FALSE;
}

/* common shape: one name in DS:DX */
static BOOL byname(const char *name, DWORD lfnax, DWORD plainax)
{
    struct dregs r;

    if (name == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    w32_zero(&r, sizeof r);
    r.edx = (DWORD)name;
    w32_dos2(&r, lfnax, plainax);
    return r.cf ? dosfail(&r) : TRUE;
}

DWORD WINAPI GetFileAttributesA(const char *name)
{
    struct dregs r;
    W32T("GetFileAttributesA");

    if (name == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0xFFFFFFFFUL;
    }
    w32_zero(&r, sizeof r);
    r.edx = (DWORD)name;
    r.eax = 0x7143;
    r.ebx = 0;
    dos21(&r);
    if (r.cf && (r.eax & 0xFFFF) == 0x7100) {
        w32_zero(&r, sizeof r);
        r.edx = (DWORD)name;
        r.eax = 0x4300;
        dos21(&r);
    }
    if (r.cf) {
        dosfail(&r);
        return 0xFFFFFFFFUL;
    }
    return (r.ecx & 0xFFFF) ? (r.ecx & 0xFFFF) : 0x80UL;
}

BOOL WINAPI SetFileAttributesA(const char *name, DWORD attr)
{
    struct dregs r;
    W32T("SetFileAttributesA");

    if (name == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    attr &= 0x27;
    w32_zero(&r, sizeof r);
    r.edx = (DWORD)name;
    r.eax = 0x7143;
    r.ebx = 1;
    r.ecx = attr;
    dos21(&r);
    if (r.cf && (r.eax & 0xFFFF) == 0x7100) {
        w32_zero(&r, sizeof r);
        r.edx = (DWORD)name;
        r.eax = 0x4301;
        r.ecx = attr;
        dos21(&r);
    }
    return r.cf ? dosfail(&r) : TRUE;
}

DWORD WINAPI GetFileAttributesW(const WORD *name)
{
    char narrow[270];
    W32T("GetFileAttributesW");

    if (!w32_narrow(name, narrow))
        return 0xFFFFFFFFUL;
    return GetFileAttributesA(narrow);
}

BOOL WINAPI SetFileAttributesW(const WORD *name, DWORD attr)
{
    char narrow[270];
    W32T("SetFileAttributesW");

    if (!w32_narrow(name, narrow))
        return FALSE;
    return SetFileAttributesA(narrow, attr);
}

BOOL WINAPI DeleteFileA(const char *name)
{
    W32T("DeleteFileA");
    return byname(name, 0x7141, 0x4100);
}

BOOL WINAPI CreateDirectoryA(const char *name, void *sa)
{
    W32T("CreateDirectoryA");
    if (byname(name, 0x7139, 0x3900))
        return TRUE;
    if (GetFileAttributesA(name) != 0xFFFFFFFFUL)
        w32_seterr(ERROR_ALREADY_EXISTS);
    return FALSE;
}

BOOL WINAPI RemoveDirectoryA(const char *name)
{
    W32T("RemoveDirectoryA");
    return byname(name, 0x713A, 0x3A00);
}

static BOOL renamef(const char *from, const char *to)
{
    struct dregs r;

    w32_zero(&r, sizeof r);
    r.edx = (DWORD)from;
    r.edi = (DWORD)to;
    w32_dos2(&r, 0x7156, 0x5600);
    return r.cf ? dosfail(&r) : TRUE;
}

/* unused name "<dir of to>ZRnnnn.$$$" for the old target */
static BOOL freename(const char *to, char *bk)
{
    DWORD i, n = 0, k;

    for (i = 0; to[i]; i++)
        if (to[i] == '\\' || to[i] == '/' || to[i] == ':')
            n = i + 1;
    if (n > 250)
        n = 0;
    w32_copy(bk, to, n);
    for (i = 0; i < 0x1000; i++) {
        bk[n] = 'Z';
        bk[n + 1] = 'R';
        for (k = 0; k < 4; k++)
            bk[n + 2 + k] = "0123456789ABCDEF"
                            [(i >> (12 - 4 * k)) & 15];
        w32_copy(bk + n + 6, ".$$$", 5);
        if (GetFileAttributesA(bk) == 0xFFFFFFFFUL)
            return TRUE;
    }
    w32_seterr(ERROR_FILE_EXISTS);
    return FALSE;
}

BOOL WINAPI MoveFileExA(const char *from, const char *to,
                        DWORD flags)
{
    char bk[270];
    DWORD attr, err;
    W32T("MoveFileExA");

    if (from == NULL || to == NULL || (flags & ~9UL)) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    if (GetFileAttributesA(from) == 0xFFFFFFFFUL)
        return FALSE;
    attr = GetFileAttributesA(to);
    if (attr == 0xFFFFFFFFUL)
        return renamef(from, to);
    w32_seterr((attr & 0x10) ? ERROR_ACCESS_DENIED :
               ERROR_ALREADY_EXISTS);
    if ((attr & 0x10) || !(flags & 1))
        return FALSE;
    if (!freename(to, bk) || !renamef(to, bk))
        return FALSE;
    if (!renamef(from, to)) {
        err = GetLastError();
        renamef(bk, to);
        w32_seterr(err);
        return FALSE;
    }
    DeleteFileA(bk);
    return TRUE;
}

BOOL WINAPI MoveFileA(const char *from, const char *to)
{
    W32T("MoveFileA");
    return MoveFileExA(from, to, 0);
}

BOOL WINAPI MoveFileExW(const WORD *from, const WORD *to,
                        DWORD flags)
{
    char a[270], b[270];
    W32T("MoveFileExW");

    if (!w32_narrow(from, a) || !w32_narrow(to, b))
        return FALSE;
    return MoveFileExA(a, b, flags);
}

BOOL WINAPI CopyFileA(const char *from, const char *to,
                      BOOL noover)
{
    char buf[4096];
    HANDLE in, out;
    DWORD got, put;
    BOOL ok = TRUE;
    W32T("CopyFileA");

    in = CreateFileA(from, 0x80000000UL, 1, NULL, 3, 0, NULL);
    if (in == INVALID_HANDLE_VALUE)
        return FALSE;
    out = CreateFileA(to, 0x40000000UL, 0, NULL, noover ? 1 : 2,
                      0, NULL);
    if (out == INVALID_HANDLE_VALUE) {
        CloseHandle(in);
        return FALSE;
    }
    while (ok && ReadFile(in, buf, sizeof buf, &got, NULL) &&
            got)
        ok = WriteFile(out, buf, got, &put, NULL) && put == got;
    CloseHandle(in);
    CloseHandle(out);
    return ok;
}

DWORD WINAPI GetCurrentDirectoryA(DWORD size, char *buf)
{
    struct dregs r;
    char path[270];
    DWORD n;
    W32T("GetCurrentDirectoryA");

    w32_zero(&r, sizeof r);
    r.eax = 0x1900;
    dos21(&r);
    path[0] = (char)('A' + (r.eax & 0xFF));
    path[1] = ':';
    path[2] = '\\';
    w32_zero(&r, sizeof r);
    r.esi = (DWORD)path + 3;
    r.edx = 0;
    w32_dos2(&r, 0x7147, 0x4700);
    if (r.cf) {
        dosfail(&r);
        return 0;
    }
    n = slen(path);
    if (size == 0)
        return n + 1;
    if (buf == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    if (n >= size)
        return n + 1;
    w32_copy(buf, path, n + 1);
    return n;
}

BOOL WINAPI SetCurrentDirectoryA(const char *name)
{
    struct dregs r;
    W32T("SetCurrentDirectoryA");

    if (name == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    if (name[0] && name[1] == ':') {
        char d = name[0] >= 'a' ? (char)(name[0] - 32) : name[0];

        w32_zero(&r, sizeof r);
        r.eax = 0x0E00;
        r.edx = (DWORD)(d - 'A');
        dos21(&r);
    }
    return byname(name, 0x713B, 0x3B00);
}

DWORD WINAPI GetFullPathNameA(const char *name, DWORD size,
                              char *buf,
                              char **part)
{
    struct dregs r;
    char path[270];
    DWORD n, i, last;
    char *s, *d;
    W32T("GetFullPathNameA");

    if (name == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    w32_zero(&r, sizeof r);
    r.esi = (DWORD)name;
    r.edi = (DWORD)path;
    r.ecx = 0;
    w32_dos2(&r, 0x7160, 0x6000);
    if (r.cf) {
        dosfail(&r);
        return 0;
    }
    s = d = path;
    if (s[0] == '\\' && s[1] == '\\') {
        s += 2;
        d += 2;
    }
    for (; *s; s++) {
        if (*s != '\\' || d == path || d[-1] != '\\')
            *d++ = *s;
    }
    *d = 0;
    n = slen(path);
    if (size == 0)
        return n + 1;
    if (buf == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    if (n >= size)
        return n + 1;
    w32_copy(buf, path, n + 1);
    if (part) {
        last = 0;
        for (i = 0; i < n; i++)
            if (path[i] == '\\')
                last = i + 1;
        *part = last < n ? buf + last : NULL;
    }
    return n;
}

/* TMP, TEMP, else the current directory; full path, ends in \ */
DWORD WINAPI GetTempPathA(DWORD size, char *buf)
{
    char t[270], full[270];
    DWORD n;
    W32T("GetTempPathA");

    n = GetEnvironmentVariableA("TMP", t, sizeof t);
    if (n == 0 || n >= sizeof t)
        n = GetEnvironmentVariableA("TEMP", t, sizeof t);
    if (n == 0 || n >= sizeof t)
        w32_copy(t, ".", 2);
    n = GetFullPathNameA(t, sizeof full - 1, full, NULL);
    if (n == 0 || n >= sizeof full - 1)
        return 0;
    if (full[n - 1] != '\\') {
        full[n++] = '\\';
        full[n] = 0;
    }
    if (size == 0)
        return n + 1;
    if (buf == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    if (n >= size)
        return n + 1;
    w32_copy(buf, full, n + 1);
    return n;
}

DWORD WINAPI GetTempPathW(DWORD size, WORD *buf)
{
    char a[270];
    DWORD n;
    int need;
    W32T("GetTempPathW");

    if (GetTempPathA(sizeof a, a) == 0)
        return 0;
    need = MultiByteToWideChar(0, 0, a, -1, NULL, 0);
    if (need <= 0)
        return 0;
    n = (DWORD)need;
    if (size == 0 || n > size)
        return n;
    if (buf == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    MultiByteToWideChar(0, 0, a, -1, buf, need);
    return n - 1;
}

/* "<dir>\<up to 3 of prefix>hhhh.TMP" into t, hhhh = num */
static void tmpname(char *t, DWORD n, const char *prefix,
                    UINT num)
{
    DWORD i;

    for (i = 0; i < 3 && prefix[i]; i++)
        t[n++] = prefix[i];
    for (i = 0; i < 4; i++)
        t[n++] = "0123456789ABCDEF"[(num >> (12 - 4 * i)) & 15];
    w32_copy(t + n, ".TMP", 5);
}

UINT WINAPI GetTempFileNameA(const char *dir, const char *prefix,
                             UINT unique, char *name)
{
    char t[300];
    DWORD n, i, pl = 0;
    UINT num = unique & 0xFFFF;
    HANDLE h;
    W32T("GetTempFileNameA");

    if (dir == NULL || dir[0] == 0 || prefix == NULL ||
            name == NULL) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return 0;
    }
    n = slen(dir);
    while (pl < 3 && prefix[pl])
        pl++;
    if (n + 1 + pl + 8 > 259) {
        w32_seterr(ERROR_BUFFER_OVERFLOW);
        return 0;
    }
    w32_copy(t, dir, n);
    if (t[n - 1] != '\\')
        t[n++] = '\\';
    if (unique == 0) {
        num = (UINT)(GetTickCount() & 0xFFFF);
        if (num == 0)
            num = 1;
    }
    for (i = 0; i < 65535UL; i++) {
        tmpname(t, n, prefix, num);
        if (unique != 0)
            break;
        h = CreateFileA(t, GENERIC_WRITE, 0, NULL, 1, 0x80,
                        NULL);
        if (h != INVALID_HANDLE_VALUE) {
            CloseHandle(h);
            break;
        }
        if (GetLastError() != ERROR_FILE_EXISTS)
            return 0;
        num = num == 0xFFFF ? 1 : num + 1;
    }
    if (i == 65535UL) {
        w32_seterr(ERROR_FILE_EXISTS);
        return 0;
    }
    w32_copy(name, t, slen(t) + 1);
    return num;
}

UINT WINAPI GetTempFileNameW(const WORD *dir, const WORD *prefix,
                             UINT unique, WORD *name)
{
    char d[270], p[270], a[300];
    UINT num;
    W32T("GetTempFileNameW");

    if (name == NULL || !w32_narrow(dir, d) ||
            !w32_narrow(prefix, p))
        return 0;
    num = GetTempFileNameA(d, p, unique, a);
    if (num)
        MultiByteToWideChar(0, 0, a, -1, name, 260);
    return num;
}

static void mul64_step(DWORD *l, DWORD m)
{
    DWORD m0 = m & 0xFFFF, m1 = m >> 16;
    DWORD r[4], i, j, t;

    for (i = 0; i < 4; i++)
        r[i] = 0;
    for (j = 0; j < 2; j++) {
        DWORD carry = 0, mj = j ? m1 : m0;

        for (i = 0; i + j < 4; i++) {
            t = l[i] * mj + r[i + j] + carry;
            r[i + j] = t & 0xFFFF;
            carry = t >> 16;
        }
    }
    for (i = 0; i < 4; i++)
        l[i] = r[i];
}

static void mul64_3(DWORD a, DWORD b, DWORD c, DWORD *out)
{
    DWORD l[4];

    l[0] = a & 0xFFFF;
    l[1] = a >> 16;
    l[2] = 0;
    l[3] = 0;
    mul64_step(l, b);
    mul64_step(l, c);
    out[0] = l[0] | (l[1] << 16);
    out[1] = l[2] | (l[3] << 16);
}

BOOL WINAPI GetDiskFreeSpaceExA(const char *dir, DWORD *avail,
                                 DWORD *total, DWORD *freeb)
{
    char full[270];
    char root[4];
    char d;
    DWORD n, attr, spc = 0, bps = 0, ac = 0, tc = 0;
    DWORD free64[2], tot64[2];
    struct dregs dr;
    RmRegs rm;
    WORD seg, sel;
    BYTE *low;
    int rc, got7303 = 0;
    W32T("GetDiskFreeSpaceExA");

    if (dir == NULL) {
        n = GetCurrentDirectoryA(sizeof full, full);
        if (n == 0 || n >= sizeof full)
            return FALSE;
    } else if (dir[0] == 0) {
        w32_seterr(3);
        return FALSE;
    } else {
        n = GetFullPathNameA(dir, sizeof full, full, NULL);
        if (n == 0 || n >= sizeof full || full[1] != ':') {
            w32_seterr(3);
            return FALSE;
        }
        while (n > 3 &&
               (full[n - 1] == '\\' || full[n - 1] == '/'))
            full[--n] = 0;
        if (n > 3) {
            attr = GetFileAttributesA(full);
            if (attr == 0xFFFFFFFFUL || !(attr & 0x10)) {
                w32_seterr(3);
                return FALSE;
            }
        }
    }
    d = full[0] >= 'a' && full[0] <= 'z' ?
        (char)(full[0] - 32) : full[0];
    if (d < 'A' || d > 'Z') {
        w32_seterr(3);
        return FALSE;
    }
    root[0] = d;
    root[1] = ':';
    root[2] = '\\';
    root[3] = 0;

    w32_zero(&dr, sizeof dr);
    dr.eax = 0x0100;
    dr.ebx = 4;
    dpmi31(&dr);
    if (!dr.cf) {
        seg = (WORD)(dr.eax & 0xFFFF);
        sel = (WORD)(dr.edx & 0xFFFF);
        low = (BYTE *)((DWORD)seg << 4);
        w32_copy(low, root, 4);
        w32_zero(low + 16, 48);
        *(WORD *)(low + 16) = 44;
        w32_zero(&rm, sizeof rm);
        rm.eax = 0x7303;
        rm.ecx = 44;
        rm.ds = seg;
        rm.edx = 0;
        rm.es = seg;
        rm.edi = 16;
        rm.flags = 1;
        rc = dpmi_rm21(&rm);
        if (rc == 0 && !(rm.flags & 1)) {
            spc = *(DWORD *)(low + 20);
            bps = *(DWORD *)(low + 24);
            ac = *(DWORD *)(low + 28);
            tc = *(DWORD *)(low + 32);
            if (spc != 0 && bps != 0)
                got7303 = 1;
        }
        w32_zero(&dr, sizeof dr);
        dr.eax = 0x0101;
        dr.edx = sel;
        dpmi31(&dr);
    }

    if (!got7303) {
        w32_zero(&dr, sizeof dr);
        dr.eax = 0x3600;
        dr.edx = (DWORD)(d - 'A' + 1);
        dos21(&dr);
        if ((dr.eax & 0xFFFF) == 0xFFFF) {
            w32_seterr(3);
            return FALSE;
        }
        spc = dr.eax & 0xFFFF;
        ac = dr.ebx & 0xFFFF;
        bps = dr.ecx & 0xFFFF;
        tc = dr.edx & 0xFFFF;
    }

    mul64_3(spc, bps, ac, free64);
    mul64_3(spc, bps, tc, tot64);
    if (avail) {
        avail[0] = free64[0];
        avail[1] = free64[1];
    }
    if (total) {
        total[0] = tot64[0];
        total[1] = tot64[1];
    }
    if (freeb) {
        freeb[0] = free64[0];
        freeb[1] = free64[1];
    }
    return TRUE;
}
