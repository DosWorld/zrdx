/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * MSVCRT.DLL: wide filesystem wrappers, _stat/_wstat,
 * _utime/_wutime, and _chsize support (CRTWFS.C).
 */
#include "CRT.H"

typedef struct Stat32 {
    DWORD st_dev;
    WORD st_ino;
    WORD st_mode;
    short st_nlink;
    short st_uid;
    short st_gid;
    WORD pad;
    DWORD st_rdev;
    long st_size;
    long st_atime;
    long st_mtime;
    long st_ctime;
} Stat32;

typedef char chk_stat32[sizeof(Stat32) == 36 ? 1 : -1];

typedef struct UtimBuf32 {
    long actime;
    long modtime;
} UtimBuf32;

typedef struct FileTime {
    DWORD lo, hi;
} FileTime;

typedef struct SysTime {
    WORD year, month, wday, day, hour, minute, second, msec;
} SysTime;

typedef struct FindData {
    DWORD attr;
    FileTime created, accessed, written;
    DWORD sizehi, sizelo;
    DWORD reserved0, reserved1;
    char name[260];
    char alt[14];
} FindData;

extern HANDLE WINAPI FindFirstFileA(const char *, FindData *);
extern BOOL WINAPI FindClose(HANDLE);
extern BOOL WINAPI FileTimeToSystemTime(const FileTime *,
                                        SysTime *);
extern BOOL WINAPI SystemTimeToFileTime(const SysTime *,
                                        FileTime *);
extern void WINAPI GetLocalTime(SysTime *);
extern BOOL WINAPI SetFileTime(HANDLE, const FileTime *,
                               const FileTime *,
                               const FileTime *);

extern DWORD __cdecl strlen(const char *s);
extern void *__cdecl memset(void *d, int c, DWORD n);

static int w_to_a(const WORD *w, char *a, int max)
{
    int n;

    if (w == NULL) {
        crt_errno = CRT_EINVAL;
        return 0;
    }
    n = WideCharToMultiByte(0, 0, w, -1, a, max, NULL, NULL);
    if (n == 0) {
        crt_errno = CRT_EINVAL;
        return 0;
    }
    return n;
}

static WORD *a_to_wbuf(const char *a, WORD *buf, int maxlen)
{
    int need;
    DWORD alloc_n;

    need = MultiByteToWideChar(0, 0, a, -1, NULL, 0);
    if (need <= 0) {
        crt_errno = CRT_EINVAL;
        return NULL;
    }
    if (buf == NULL) {
        alloc_n = maxlen > 0 && (DWORD)maxlen > (DWORD)need ?
                  (DWORD)maxlen : (DWORD)need;
        buf = malloc(alloc_n * sizeof(WORD));
        if (buf == NULL)
            return NULL;
    } else if (maxlen < need) {
        crt_errno = CRT_ERANGE;
        return NULL;
    }
    if (MultiByteToWideChar(0, 0, a, -1, buf, need) == 0) {
        crt_errno = CRT_EINVAL;
        return NULL;
    }
    return buf;
}

static int w_call1(const WORD *path,
                   int (__cdecl *fn)(const char *))
{
    char a[270];

    if (!w_to_a(path, a, sizeof a))
        return -1;
    return fn(a);
}

int __cdecl _wopen(const WORD *path, int oflag, int pmode)
{
    char a[270];

    if (!w_to_a(path, a, sizeof a))
        return -1;
    return _open(a, oflag, pmode);
}

int __cdecl _wchdir(const WORD *path)
{
    return w_call1(path, _chdir);
}

int __cdecl _wmkdir(const WORD *path)
{
    return w_call1(path, _mkdir);
}

int __cdecl _wrmdir(const WORD *path)
{
    return w_call1(path, _rmdir);
}

int __cdecl _wremove(const WORD *path)
{
    return w_call1(path, _unlink);
}

int __cdecl _wrename(const WORD *from, const WORD *to)
{
    char a[270], b[270];

    if (!w_to_a(from, a, sizeof a) || !w_to_a(to, b, sizeof b))
        return -1;
    return rename(a, b);
}

WORD *__cdecl _wgetdcwd(int drive, WORD *buf, int maxlen)
{
    struct dregs r;
    char path[270];
    int drv;

    if (drive < 0 || drive > 26) {
        crt_errno = CRT_EINVAL;
        return NULL;
    }
    if (drive == 0) {
        memset(&r, 0, sizeof r);
        r.eax = 0x1900;
        dos21(&r);
        drv = (int)(r.eax & 0xFF) + 1;
    } else
        drv = drive;
    path[0] = (char)('A' + drv - 1);
    path[1] = ':';
    path[2] = '\\';
    path[3] = 0;
    memset(&r, 0, sizeof r);
    r.eax = 0x7147;
    r.edx = (DWORD)drv;
    r.esi = (DWORD)(path + 3);
    dos21(&r);
    if (r.cf && (r.eax & 0xFFFF) == 0x7100) {
        memset(&r, 0, sizeof r);
        r.eax = 0x4700;
        r.edx = (DWORD)drv;
        r.esi = (DWORD)(path + 3);
        dos21(&r);
    }
    if (r.cf) {
        crt_seterr_win(r.eax & 0xFFFF);
        return NULL;
    }
    return a_to_wbuf(path, buf, maxlen);
}

WORD *__cdecl _wgetcwd(WORD *buf, int maxlen)
{
    return _wgetdcwd(0, buf, maxlen);
}

WORD *__cdecl _wfullpath(WORD *buf, const WORD *path,
                         DWORD maxlen)
{
    char a[270], full[270];
    DWORD n;

    if (path == NULL || path[0] == 0)
        return _wgetcwd(buf, (int)maxlen);
    if (!w_to_a(path, a, sizeof a))
        return NULL;
    n = GetFullPathNameA(a, sizeof full, full, NULL);
    if (n == 0 || n >= sizeof full) {
        crt_seterr_win(n == 0 ? GetLastError() : 122);
        return NULL;
    }
    return a_to_wbuf(full, buf, (int)maxlen);
}

static char lowc(char c)
{
    return c >= 'A' && c <= 'Z' ? (char)(c + 32) : c;
}

static int ext_eq(const char *e, const char *pat)
{
    return lowc(e[0]) == pat[0] && lowc(e[1]) == pat[1] &&
           lowc(e[2]) == pat[2] && e[3] == 0;
}

static int is_exec_name(const char *name)
{
    const char *dot = NULL;
    DWORD i;

    for (i = 0; name[i]; i++) {
        if (name[i] == '.')
            dot = name + i;
    }
    if (dot == NULL)
        return 0;
    return ext_eq(dot + 1, "exe") || ext_eq(dot + 1, "com") ||
           ext_eq(dot + 1, "bat") || ext_eq(dot + 1, "cmd");
}

static long ft_to_time(const FileTime *ft)
{
    SysTime st;

    if (ft->lo == 0 && ft->hi == 0)
        return 0;
    if (!FileTimeToSystemTime(ft, &st))
        return 0;
    return crt_time_from_sys(&st);
}

int __cdecl _stat(const char *path, Stat32 *st)
{
    char full[270];
    FindData fd;
    HANDLE fh;
    DWORD n, len, plen, drv;
    WORD mode;
    int had_slash = 0;
    DWORD i;

    if (path == NULL || st == NULL) {
        crt_errno = CRT_EINVAL;
        return -1;
    }
    if (path[0] == 0) {
        crt_errno = CRT_ENOENT;
        return -1;
    }
    for (i = 0; path[i]; i++) {
        if (path[i] == '*' || path[i] == '?') {
            crt_errno = CRT_ENOENT;
            return -1;
        }
    }
    plen = i;
    n = GetFullPathNameA(path, sizeof full, full, NULL);
    if (n == 0 || n >= sizeof full) {
        crt_seterr_win(n == 0 ? GetLastError() : 2);
        return -1;
    }
    drv = 0;
    if (full[0] && full[1] == ':') {
        char d = lowc(full[0]);
        if (d >= 'a' && d <= 'z')
            drv = (DWORD)(d - 'a');
    }
    memset(st, 0, sizeof(Stat32));
    st->st_dev = drv;
    st->st_rdev = drv;
    st->st_nlink = 1;
    if (full[1] == ':' && full[2] == '\\' && full[3] == 0) {
        if (GetFileAttributesA(full) == 0xFFFFFFFFUL) {
            crt_seterr_win(GetLastError());
            return -1;
        }
        st->st_mode = 0x41FF;
        st->st_atime = 315532800L;
        st->st_mtime = 315532800L;
        st->st_ctime = 315532800L;
        return 0;
    }
    len = strlen(full);
    while (len > 3 &&
            (full[len - 1] == '\\' || full[len - 1] == '/')) {
        full[--len] = 0;
        had_slash = 1;
    }
    if (plen > 0 && (path[plen - 1] == '\\' ||
                     path[plen - 1] == '/'))
        had_slash = 1;
    fh = FindFirstFileA(full, &fd);
    if (fh == INVALID_HANDLE_VALUE) {
        crt_seterr_win(GetLastError());
        return -1;
    }
    FindClose(fh);
    if (had_slash && !(fd.attr & 0x10)) {
        crt_errno = CRT_ENOENT;
        return -1;
    }
    if (fd.attr & 0x10)
        mode = 0x4000 | 0x0049;
    else {
        mode = 0x8000;
        if (is_exec_name(fd.name))
            mode |= 0x0049;
    }
    mode |= 0x0124;
    if (!(fd.attr & 1))
        mode |= 0x0092;
    if (!(fd.attr & 0x10)) {
        HANDLE h = CreateFileA(full, 0x80000000UL, 3, NULL, 3, 0,
                               NULL);
        if (h != INVALID_HANDLE_VALUE) {
            GetFileTime(h, &fd.created, &fd.accessed,
                        &fd.written);
            CloseHandle(h);
        }
    }
    st->st_mode = mode;
    st->st_size = (fd.attr & 0x10) ? 0L : (long)fd.sizelo;
    st->st_mtime = ft_to_time(&fd.written);
    st->st_atime = ft_to_time(&fd.accessed);
    if (st->st_atime == 0)
        st->st_atime = st->st_mtime;
    st->st_ctime = ft_to_time(&fd.created);
    if (st->st_ctime == 0)
        st->st_ctime = st->st_mtime;
    return 0;
}

int __cdecl _wstat(const WORD *path, Stat32 *st)
{
    char a[270];

    if (path == NULL || st == NULL) {
        crt_errno = CRT_EINVAL;
        return -1;
    }
    if (!w_to_a(path, a, sizeof a))
        return -1;
    return _stat(a, st);
}

int __cdecl _utime(const char *path, const UtimBuf32 *times)
{
    SysTime sys_acc, sys_mod;
    FileTime ft_acc, ft_mod;
    HANDLE h;
    BOOL ok;
    DWORD err;

    if (path == NULL) {
        crt_errno = CRT_EINVAL;
        return -1;
    }
    if (times == NULL) {
        GetLocalTime(&sys_mod);
        sys_acc = sys_mod;
    } else {
        crt_sys_from_time(times->actime, &sys_acc);
        crt_sys_from_time(times->modtime, &sys_mod);
    }
    if (!SystemTimeToFileTime(&sys_acc, &ft_acc) ||
            !SystemTimeToFileTime(&sys_mod, &ft_mod)) {
        crt_errno = CRT_EINVAL;
        return -1;
    }
    h = CreateFileA(path, 0x40000000UL, 3, NULL, 3, 0x80, NULL);
    if (h == INVALID_HANDLE_VALUE) {
        crt_seterr_win(GetLastError());
        return -1;
    }
    ok = SetFileTime(h, NULL, &ft_acc, &ft_mod);
    err = ok ? 0 : GetLastError();
    CloseHandle(h);
    if (!ok) {
        crt_seterr_win(err);
        return -1;
    }
    return 0;
}

int __cdecl _wutime(const WORD *path, const UtimBuf32 *times)
{
    char a[270];

    if (!w_to_a(path, a, sizeof a))
        return -1;
    return _utime(a, times);
}
