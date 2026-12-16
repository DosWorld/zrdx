/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Automated tests for ZRDX Win32/CRT gap-closure exports:
 * CreateFileW, GetFileInformationByHandle, GetModuleFileNameA/W,
 * FileTimeToLocalFileTime, FileTimeToDosDateTime,
 * GetFileAttributesW, SetFileAttributesW, FindFirstFileW,
 * FindNextFileW, GetDiskFreeSpaceExA,
 * _chsize, _wmkdir, _wrmdir, _wchdir, _wgetcwd, _wgetdcwd,
 * _wfullpath, _wremove, _wrename, _wstat, _wutime, _wgetenv,
 * system, _wsystem.
 * Prints "WFS: ok" or "WFS: fail NNN".
 */
#define TNAME "WFS"
#include "tcheck.h"

typedef unsigned short WCHAR;
typedef unsigned short WORD;
typedef unsigned long DWORD;
typedef int BOOL;
typedef void *HANDLE;

#define INVALID_HANDLE_VALUE ((HANDLE)-1L)
#define STD_OUTPUT_HANDLE 0xFFFFFFF5UL
#define GENERIC_READ 0x80000000UL
#define GENERIC_WRITE 0x40000000UL
#define FILE_SHARE_READ 1UL
#define CREATE_ALWAYS 2UL
#define OPEN_EXISTING 3UL
#define FILE_ATTRIBUTE_NORMAL 0x80UL

typedef struct FILETIME_S {
    DWORD dwLowDateTime;
    DWORD dwHighDateTime;
} FILETIME_S;

typedef struct BY_HANDLE_FILE_INFORMATION_S {
    DWORD dwFileAttributes;
    FILETIME_S ftCreationTime;
    FILETIME_S ftLastAccessTime;
    FILETIME_S ftLastWriteTime;
    DWORD dwVolumeSerialNumber;
    DWORD nFileSizeHigh;
    DWORD nFileSizeLow;
    DWORD nNumberOfLinks;
    DWORD nFileIndexHigh;
    DWORD nFileIndexLow;
} BY_HANDLE_FILE_INFORMATION_S;

typedef char chk_bhfi_sz[
    sizeof(BY_HANDLE_FILE_INFORMATION_S) == 52 ? 1 : -1];

struct _stat32 {
    unsigned int st_dev;
    unsigned short st_ino;
    unsigned short st_mode;
    short st_nlink;
    short st_uid;
    short st_gid;
    short pad;
    unsigned int st_rdev;
    long st_size;
    long st_atime;
    long st_mtime;
    long st_ctime;
};

typedef char chk_sz[sizeof(struct _stat32) == 36 ? 1 : -1];

struct _utimbuf32 {
    long actime;
    long modtime;
};

typedef char chk_ut_sz[sizeof(struct _utimbuf32) == 8 ? 1 : -1];

typedef struct SYSTEMTIME_S {
    WORD wYear;
    WORD wMonth;
    WORD wDayOfWeek;
    WORD wDay;
    WORD wHour;
    WORD wMinute;
    WORD wSecond;
    WORD wMilliseconds;
} SYSTEMTIME_S;

typedef char chk_st_sz[sizeof(SYSTEMTIME_S) == 16 ? 1 : -1];

typedef struct WIN32_FIND_DATAW_S {
    DWORD dwFileAttributes;
    FILETIME_S ftCreationTime;
    FILETIME_S ftLastAccessTime;
    FILETIME_S ftLastWriteTime;
    DWORD nFileSizeHigh;
    DWORD nFileSizeLow;
    DWORD dwReserved0;
    DWORD dwReserved1;
    WCHAR cFileName[260];
    WCHAR cAlternateFileName[14];
} WIN32_FIND_DATAW_S;

typedef char chk_wfdw_sz[
    sizeof(WIN32_FIND_DATAW_S) == 592 ? 1 : -1];

typedef struct ULARGE_S {
    DWORD lo;
    DWORD hi;
} ULARGE_S;

extern HANDLE __stdcall CreateFileW(const WCHAR *, DWORD, DWORD,
                                    void *, DWORD, DWORD,
                                    HANDLE);
extern BOOL __stdcall GetFileInformationByHandle(
    HANDLE, BY_HANDLE_FILE_INFORMATION_S *);
extern BOOL __stdcall WriteFile(HANDLE, const void *, DWORD,
                                DWORD *, void *);
extern BOOL __stdcall ReadFile(HANDLE, void *, DWORD, DWORD *,
                               void *);
extern BOOL __stdcall CloseHandle(HANDLE);
extern HANDLE __stdcall GetStdHandle(DWORD);
extern DWORD __stdcall GetFileType(HANDLE);
extern DWORD __stdcall GetModuleFileNameA(HANDLE, char *, DWORD);
extern DWORD __stdcall GetModuleFileNameW(HANDLE, WCHAR *,
                                          DWORD);
extern BOOL __stdcall SystemTimeToFileTime(const SYSTEMTIME_S *,
                                           FILETIME_S *);
extern BOOL __stdcall FileTimeToLocalFileTime(const FILETIME_S *,
                                              FILETIME_S *);
extern BOOL __stdcall FileTimeToDosDateTime(const FILETIME_S *,
                                            WORD *, WORD *);
extern DWORD __stdcall GetFileAttributesW(const WCHAR *);
extern BOOL __stdcall SetFileAttributesW(const WCHAR *, DWORD);
extern HANDLE __stdcall FindFirstFileW(const WCHAR *,
                                       WIN32_FIND_DATAW_S *);
extern BOOL __stdcall FindNextFileW(HANDLE,
                                    WIN32_FIND_DATAW_S *);
extern BOOL __stdcall FindClose(HANDLE);
extern BOOL __stdcall GetDiskFreeSpaceExA(const char *,
                                          ULARGE_S *,
                                          ULARGE_S *,
                                          ULARGE_S *);
extern DWORD __stdcall GetLastError(void);
extern BOOL __stdcall QueryPerformanceCounter(ULARGE_S *);
extern BOOL __stdcall QueryPerformanceFrequency(ULARGE_S *);
extern DWORD __stdcall GetTickCount(void);

extern int __cdecl _chsize(int, long);
extern int __cdecl _wmkdir(const WCHAR *);
extern int __cdecl _wrmdir(const WCHAR *);
extern int __cdecl _wchdir(const WCHAR *);
extern WCHAR *__cdecl _wgetcwd(WCHAR *, int);
extern WCHAR *__cdecl _wgetdcwd(int, WCHAR *, int);
extern WCHAR *__cdecl _wfullpath(WCHAR *, const WCHAR *,
                                 unsigned);
extern int __cdecl _wremove(const WCHAR *);
extern int __cdecl _wrename(const WCHAR *, const WCHAR *);
extern int __cdecl _wstat(const WCHAR *, struct _stat32 *);
extern int __cdecl _wutime(const WCHAR *, struct _utimbuf32 *);
extern int __cdecl _open(const char *, int, int);
extern int __cdecl _close(int);
extern int __cdecl _read(int, void *, unsigned);
extern int __cdecl _write(int, const void *, unsigned);
extern long __cdecl _lseek(int, long, int);
extern void __cdecl free(void *);
extern void __cdecl exit(int);
extern unsigned __cdecl wcslen(const WCHAR *);
extern int __cdecl _wcsicmp(const WCHAR *, const WCHAR *);
extern int __cdecl _putenv(const char *);
extern WCHAR *__cdecl _wgetenv(const WCHAR *);
extern int __cdecl system(const char *);
extern int __cdecl _wsystem(const WCHAR *);

/* Force .reloc emission in the PE32 image. */
void * volatile wfs_anchor = (void *)&wfs_anchor;

static void say(const char *s)
{
    unsigned long n = 0, w;

    while (s[n])
        n++;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), s, n, &w, 0);
}

static int same_bytes(const char *a, const char *b, unsigned n)
{
    unsigned i;

    for (i = 0; i < n; i++) {
        if (a[i] != b[i])
            return 0;
    }
    return 1;
}

static int same_aw(const char *a, const WCHAR *w, DWORD n)
{
    DWORD i;

    for (i = 0; i <= n; i++) {
        if (w[i] != (WCHAR)(unsigned char)a[i])
            return 0;
    }
    return 1;
}

static int endswith_w_ci(const WCHAR *s, const WCHAR *tail)
{
    unsigned ns = wcslen(s);
    unsigned nt = wcslen(tail);

    if (ns < nt)
        return 0;
    if (ns > nt && s[ns - nt - 1] != (WCHAR)'\\')
        return 0;
    return _wcsicmp(s + ns - nt, tail) == 0;
}

static void zero_bytes(void *p, unsigned n)
{
    unsigned char *b = (unsigned char *)p;
    unsigned i;

    for (i = 0; i < n; i++)
        b[i] = 0;
}

static int contains_bytes(const char *hay, unsigned hlen,
                          const char *needle, unsigned nlen)
{
    unsigned i;

    if (nlen == 0)
        return 1;
    if (hlen < nlen)
        return 0;
    for (i = 0; i <= hlen - nlen; i++) {
        if (same_bytes(hay + i, needle, nlen))
            return 1;
    }
    return 0;
}

static void set_st(SYSTEMTIME_S *st, WORD y, WORD m, WORD d,
                   WORD hh, WORD mm, WORD ss)
{
    zero_bytes(st, sizeof(*st));
    st->wYear = y;
    st->wMonth = m;
    st->wDay = d;
    st->wHour = hh;
    st->wMinute = mm;
    st->wSecond = ss;
}

static void write_wfile(const WCHAR *path, const char *data,
                        DWORD len)
{
    HANDLE h;
    DWORD dw;

    h = CreateFileW(path, GENERIC_WRITE, 0, 0, CREATE_ALWAYS,
                    FILE_ATTRIBUTE_NORMAL, 0);
    CHECK(h != INVALID_HANDLE_VALUE);
    CHECK(WriteFile(h, data, len, &dw, 0) && dw == len);
    CHECK(CloseHandle(h));
}

static void module_tests(void)
{
    char bufA[300];
    WCHAR bufW[300];
    DWORD nA, nW;

    nA = GetModuleFileNameA(0, bufA, sizeof(bufA));
    CHECK(nA > 3 && bufA[1] == ':' && bufA[2] == '\\');
    nW = GetModuleFileNameW(0, bufW, 260);
    CHECK(nW == nA && bufW[1] == (WCHAR)':' &&
          bufW[2] == (WCHAR)'\\');
    CHECK(wcslen(bufW) == nW && same_aw(bufA, bufW, nA));
    say("MFN: ");
    say(bufA);
    say("\r\n");
}

static void dir_tests(WCHAR *orig_cwd)
{
    WCHAR wbuf[260], wbuf2[260], *heap_p;
    int drv;

    CHECK(_wgetcwd(orig_cwd, 260) == orig_cwd &&
          orig_cwd[1] == (WCHAR)':' &&
          orig_cwd[2] == (WCHAR)'\\');
    CHECK(_wmkdir(L"LongDir_Test") == 0);
    CHECK(_wmkdir(L"LongDir_Test") == -1);
    CHECK(_wchdir(L"LongDir_Test") == 0);
    CHECK(_wgetcwd(wbuf, 260) == wbuf);
    CHECK(endswith_w_ci(wbuf, L"LongDir_Test"));
    heap_p = _wgetcwd(0, 0);
    CHECK(heap_p != 0 && _wcsicmp(heap_p, wbuf) == 0);
    free(heap_p);
    CHECK(_wgetcwd(wbuf2, 3) == 0);
    CHECK(_wgetdcwd(0, wbuf2, 260) == wbuf2 &&
          _wcsicmp(wbuf2, wbuf) == 0);
    drv = (wbuf[0] >= (WCHAR)'a' && wbuf[0] <= (WCHAR)'z')
          ? (int)(wbuf[0] - (WCHAR)'a' + 1)
          : (int)(wbuf[0] - (WCHAR)'A' + 1);
    CHECK(_wgetdcwd(drv, wbuf2, 260) == wbuf2 &&
          _wcsicmp(wbuf2, wbuf) == 0);
    CHECK(_wchdir(L"..") == 0);
    CHECK(_wgetcwd(wbuf, 260) == wbuf &&
          _wcsicmp(wbuf, orig_cwd) == 0);

    CHECK(_wfullpath(wbuf,
                     L"LongDir_Test\\LongFile_WideTest.dat",
                     260) == wbuf);
    CHECK(wbuf[1] == (WCHAR)':' && wbuf[2] == (WCHAR)'\\' &&
          endswith_w_ci(wbuf,
                        L"LongDir_Test\\LongFile_WideTest.dat"));
    heap_p = _wfullpath(0, L"LongDir_Test", 0);
    CHECK(heap_p != 0 && heap_p[1] == (WCHAR)':' &&
          heap_p[2] == (WCHAR)'\\' &&
          endswith_w_ci(heap_p, L"LongDir_Test"));
    free(heap_p);
}

static void k32_wfile_tests(void)
{
    HANDLE h, hStd, hCon;
    DWORD dw;
    char rbuf[32];
    BY_HANDLE_FILE_INFORMATION_S bhfi;

    h = CreateFileW(L"LongDir_Test\\LongFile_WideTest.dat",
                    GENERIC_WRITE, 0, 0, CREATE_ALWAYS,
                    FILE_ATTRIBUTE_NORMAL, 0);
    CHECK(h != INVALID_HANDLE_VALUE);
    CHECK(WriteFile(h, "HELLO_WIDE!!", 12, &dw, 0) && dw == 12);
    CHECK(CloseHandle(h));

    h = CreateFileW(L"LongDir_Test\\LongFile_WideTest.dat",
                    GENERIC_READ,
                    FILE_SHARE_READ, 0, OPEN_EXISTING,
                    FILE_ATTRIBUTE_NORMAL, 0);
    CHECK(h != INVALID_HANDLE_VALUE);
    zero_bytes(&bhfi, sizeof(bhfi));
    CHECK(GetFileInformationByHandle(h, &bhfi));
    CHECK(bhfi.nFileSizeHigh == 0 && bhfi.nFileSizeLow == 12);
    CHECK(bhfi.nNumberOfLinks >= 1 &&
          bhfi.dwFileAttributes != 0);
    CHECK(bhfi.ftLastWriteTime.dwLowDateTime != 0 ||
          bhfi.ftLastWriteTime.dwHighDateTime != 0);
    CHECK(ReadFile(h, rbuf, sizeof(rbuf), &dw, 0) && dw == 12);
    CHECK(same_bytes(rbuf, "HELLO_WIDE!!", 12));
    CHECK(CloseHandle(h));

    CHECK(!GetFileInformationByHandle(INVALID_HANDLE_VALUE,
                                      &bhfi));
    hStd = GetStdHandle(STD_OUTPUT_HANDLE);
    if (GetFileType(hStd) != 1)
        CHECK(!GetFileInformationByHandle(hStd, &bhfi));
    hCon = CreateFileW(L"CONOUT$", GENERIC_READ | GENERIC_WRITE,
                       3, 0, OPEN_EXISTING, 0, 0);
    CHECK(hCon != INVALID_HANDLE_VALUE);
    CHECK(!GetFileInformationByHandle(hCon, &bhfi));
    CHECK(CloseHandle(hCon));
}

static void chsize_tests(void)
{
    int fd, i;
    char rbuf[16];

    fd = _open("CHSIZE.BIN", 0x8302, 0x180);
    CHECK(fd >= 3);
    CHECK(_write(fd, "0123456789", 10) == 10);
    CHECK(_chsize(fd, 4) == 0);
    CHECK(_lseek(fd, 0, 2) == 4);
    CHECK(_chsize(fd, 12) == 0);
    CHECK(_lseek(fd, 0, 2) == 12);
    CHECK(_lseek(fd, 0, 0) == 0);
    zero_bytes(rbuf, sizeof(rbuf));
    CHECK(_read(fd, rbuf, 12) == 12);
    CHECK(same_bytes(rbuf, "0123", 4));
    for (i = 4; i < 12; i++) {
        if (rbuf[i] != 0)
            fail();
    }
    CHECK(_close(fd) == 0);
    CHECK(_wremove(L"CHSIZE.BIN") == 0);
}

static void stat_utime_tests(const WCHAR *orig_cwd)
{
    struct _stat32 st;
    struct _utimbuf32 ut;
    WCHAR root[4];
    WCHAR full[260];

    ut.actime = 1609459200L;
    ut.modtime = 1609459200L;
    CHECK(_wutime(L"LongDir_Test\\LongFile_WideTest.dat",
                  &ut) == 0);

    zero_bytes(&st, sizeof(st));
    CHECK(_wstat(L"LongDir_Test\\LongFile_WideTest.dat",
                 &st) == 0);
    CHECK((st.st_mode & 0xF000) == 0x8000);
    CHECK(st.st_nlink == 1 && st.st_size == 12);
    CHECK(st.st_mtime == 1609459200L);

    zero_bytes(&st, sizeof(st));
    CHECK(_wstat(L"LongDir_Test", &st) == 0 &&
          (st.st_mode & 0xF000) == 0x4000);
    zero_bytes(&st, sizeof(st));
    CHECK(_wstat(L"LongDir_Test\\", &st) == 0 &&
          (st.st_mode & 0xF000) == 0x4000);

    root[0] = orig_cwd[0];
    root[1] = (WCHAR)':';
    root[2] = (WCHAR)'\\';
    root[3] = 0;
    CHECK(_wfullpath(full, root, 260) == full &&
          (full[0] | 0x20) == (root[0] | 0x20) &&
          full[1] == (WCHAR)':' && full[2] == (WCHAR)'\\' &&
          full[3] == 0);
    zero_bytes(&st, sizeof(st));
    CHECK(_wstat(root, &st) == 0 &&
          (st.st_mode & 0xF000) == 0x4000);

    CHECK(_wstat(L"NoSuch_WideTest.dat", &st) == -1);
    CHECK(_wstat(L"*.dat", &st) == -1);
    CHECK(_wstat(L"LongDir_Test\\*.dat", &st) == -1);

    CHECK(_wrename(L"LongDir_Test\\LongFile_WideTest.dat",
                   L"LongDir_Test\\Renamed_WideTest.dat") == 0);
    CHECK(_wstat(L"LongDir_Test\\LongFile_WideTest.dat",
                 &st) == -1);
    zero_bytes(&st, sizeof(st));
    CHECK(_wstat(L"LongDir_Test\\Renamed_WideTest.dat",
                 &st) == 0 &&
          st.st_size == 12);

    CHECK(_wremove(L"LongDir_Test\\Renamed_WideTest.dat") == 0);
    CHECK(_wrmdir(L"LongDir_Test") == 0);
    CHECK(_wstat(L"LongDir_Test", &st) == -1);
}

static void filetime_dos_tests(void)
{
    SYSTEMTIME_S st;
    FILETIME_S ft, lft;
    WORD dd, dt;

    set_st(&st, 2026, 12, 9, 1, 2, 0);
    CHECK(SystemTimeToFileTime(&st, &ft));
    zero_bytes(&lft, sizeof(lft));
    CHECK(FileTimeToLocalFileTime(&ft, &lft));
    CHECK(lft.dwLowDateTime == ft.dwLowDateTime &&
          lft.dwHighDateTime == ft.dwHighDateTime);
    CHECK(FileTimeToLocalFileTime(&lft, &lft));
    CHECK(lft.dwLowDateTime == ft.dwLowDateTime &&
          lft.dwHighDateTime == ft.dwHighDateTime);
    CHECK(!FileTimeToLocalFileTime(0, &lft) &&
          GetLastError() == 87UL);
    CHECK(!FileTimeToLocalFileTime(&ft, 0) &&
          GetLastError() == 87UL);

    dd = 0;
    dt = 0;
    CHECK(FileTimeToDosDateTime(&ft, &dd, &dt));
    CHECK(1980 + (dd >> 9) == 2026 && ((dd >> 5) & 15) == 12 &&
          (dd & 31) == 9);
    CHECK((dt >> 11) == 1 && ((dt >> 5) & 63) == 2 &&
          (dt & 31) * 2 == 0);

    set_st(&st, 2026, 12, 9, 1, 2, 59);
    CHECK(SystemTimeToFileTime(&st, &ft));
    dd = 0;
    dt = 0;
    CHECK(FileTimeToDosDateTime(&ft, &dd, &dt));
    CHECK(1980 + (dd >> 9) == 2026 && ((dd >> 5) & 15) == 12 &&
          (dd & 31) == 9);
    CHECK((dt >> 11) == 1 && ((dt >> 5) & 63) == 3 &&
          (dt & 31) == 0);

    set_st(&st, 1979, 12, 31, 23, 59, 58);
    CHECK(SystemTimeToFileTime(&st, &ft));
    CHECK(!FileTimeToDosDateTime(&ft, &dd, &dt) &&
          GetLastError() == 87UL);

    set_st(&st, 2108, 1, 1, 0, 0, 0);
    CHECK(SystemTimeToFileTime(&st, &ft));
    CHECK(!FileTimeToDosDateTime(&ft, &dd, &dt) &&
          GetLastError() == 87UL);

    CHECK(!FileTimeToDosDateTime(0, &dd, &dt) &&
          GetLastError() == 87UL);
    CHECK(!FileTimeToDosDateTime(&ft, 0, &dt) &&
          GetLastError() == 87UL);
    CHECK(!FileTimeToDosDateTime(&ft, &dd, 0) &&
          GetLastError() == 87UL);
}

static void wattr_wfind_disk_tests(void)
{
    DWORD attr;
    HANDLE h;
    WIN32_FIND_DATAW_S wfd;
    int count, found_alpha, found_beta;
    ULARGE_S avail, total, freeb, avail2, total2;

    CHECK(_wmkdir(L"WFind_Dir_Long") == 0);
    write_wfile(L"WFind_Dir_Long\\Alpha_Long.txt", "ALPHA", 5);
    write_wfile(L"WFind_Dir_Long\\Beta_Long.txt", "BETA_1234",
                9);
    write_wfile(L"WFind_Dir_Long\\Attr_Long.dat", "A", 1);

    attr = GetFileAttributesW(L"WFind_Dir_Long");
    CHECK(attr != 0xFFFFFFFFUL && (attr & 0x10UL) != 0);
    CHECK(GetFileAttributesW(L"NoSuch_Attr_Wide.xyz") ==
          0xFFFFFFFFUL);

    CHECK(SetFileAttributesW(L"WFind_Dir_Long\\Attr_Long.dat",
                             1UL));
    attr = GetFileAttributesW(L"WFind_Dir_Long\\Attr_Long.dat");
    CHECK(attr != 0xFFFFFFFFUL && (attr & 1UL) == 1UL);
    CHECK(SetFileAttributesW(L"WFind_Dir_Long\\Attr_Long.dat",
                             0x80UL));
    attr = GetFileAttributesW(L"WFind_Dir_Long\\Attr_Long.dat");
    CHECK(attr != 0xFFFFFFFFUL && (attr & 1UL) == 0);

    zero_bytes(&wfd, sizeof(wfd));
    h = FindFirstFileW(L"WFind_Dir_Long\\*.txt", &wfd);
    CHECK(h != INVALID_HANDLE_VALUE);
    count = 0;
    found_alpha = 0;
    found_beta = 0;
    do {
        count++;
        if (_wcsicmp(wfd.cFileName, L"Alpha_Long.txt") == 0) {
            CHECK(wfd.nFileSizeHigh == 0 &&
                  wfd.nFileSizeLow == 5);
            found_alpha++;
        } else if (_wcsicmp(wfd.cFileName,
                            L"Beta_Long.txt") == 0) {
            CHECK(wfd.nFileSizeHigh == 0 &&
                  wfd.nFileSizeLow == 9);
            found_beta++;
        }
        zero_bytes(&wfd, sizeof(wfd));
    } while (FindNextFileW(h, &wfd));
    CHECK(FindClose(h));
    CHECK(count == 2 && found_alpha == 1 && found_beta == 1);

    CHECK(FindFirstFileW(L"WFind_Dir_Long\\*.nomatch", &wfd) ==
          INVALID_HANDLE_VALUE);

    zero_bytes(&avail, sizeof(avail));
    zero_bytes(&total, sizeof(total));
    zero_bytes(&freeb, sizeof(freeb));
    CHECK(GetDiskFreeSpaceExA(0, &avail, &total, &freeb));
    CHECK(total.hi != 0 || total.lo != 0);
    CHECK(avail.lo == freeb.lo && avail.hi == freeb.hi);

    zero_bytes(&avail2, sizeof(avail2));
    zero_bytes(&total2, sizeof(total2));
    CHECK(GetDiskFreeSpaceExA("WFind_Dir_Long", &avail2,
                              &total2, 0));
    CHECK(total2.lo == total.lo && total2.hi == total.hi);

    CHECK(!GetDiskFreeSpaceExA("NoSuch_DiskDir_12345",
                               &avail2, &total2, &freeb) &&
          GetLastError() == 3UL);

    CHECK(_wremove(L"WFind_Dir_Long\\Alpha_Long.txt") == 0);
    CHECK(_wremove(L"WFind_Dir_Long\\Beta_Long.txt") == 0);
    CHECK(_wremove(L"WFind_Dir_Long\\Attr_Long.dat") == 0);
    CHECK(_wrmdir(L"WFind_Dir_Long") == 0);
}

static void wenv_wsys_tests(void)
{
    const WCHAR *v;
    int fd, n;
    char buf[128];

    CHECK(_putenv("ZRDX_WENV_KEY=WideVal_42") == 0);
    v = _wgetenv(L"ZRDX_WENV_KEY");
    CHECK(v != 0 && _wcsicmp(v, L"WideVal_42") == 0);
    CHECK(_putenv("ZRDX_WENV_KEY=") == 0);
    CHECK(_wgetenv(L"ZRDX_WENV_KEY") == 0);
    CHECK(_wgetenv(L"ZRDX_NO_SUCH_VAR") == 0);

    CHECK(system(0) != 0 && _wsystem(0) != 0);
    CHECK(_wsystem(L"echo WSYS_CHILD_77 > WSYS_OUT.TXT") == 0);

    fd = _open("WSYS_OUT.TXT", 0x8000, 0);
    CHECK(fd >= 3);
    zero_bytes(buf, sizeof(buf));
    n = _read(fd, buf, sizeof(buf) - 1);
    CHECK(n > 0);
    CHECK(contains_bytes(buf, (unsigned)n, "WSYS_CHILD_77", 13));
    CHECK(_close(fd) == 0);
    CHECK(_wremove(L"WSYS_OUT.TXT") == 0);

    CHECK(system("echo SYS_CHILD_88 > SYS_OUT.TXT") == 0);
    fd = _open("SYS_OUT.TXT", 0x8000, 0);
    CHECK(fd >= 3);
    zero_bytes(buf, sizeof(buf));
    n = _read(fd, buf, sizeof(buf) - 1);
    CHECK(n > 0);
    CHECK(contains_bytes(buf, (unsigned)n, "SYS_CHILD_88", 12));
    CHECK(_close(fd) == 0);
    CHECK(_wremove(L"SYS_OUT.TXT") == 0);
}

static void sub_u64(const ULARGE_S *a, const ULARGE_S *b,
                    DWORD *dhi, DWORD *dlo)
{
    DWORD lo = a->lo - b->lo;
    DWORD hi = a->hi - b->hi;

    if (a->lo < b->lo)
        hi--;
    *dhi = hi;
    *dlo = lo;
}

static void timer_tests(void)
{
    ULARGE_S freq, start, prev, cur;
    DWORD prev_ms, ms, dms;
    DWORD dhi, dlo, ehi, elo;
    DWORD fine_qpc, fine_ms, iters;

    CHECK(QueryPerformanceFrequency(&freq) &&
          freq.hi == 0 && freq.lo == 1193182UL);
    CHECK(!QueryPerformanceCounter(0));
    CHECK(!QueryPerformanceFrequency(0));

    CHECK(QueryPerformanceCounter(&start));
    prev.lo = start.lo;
    prev.hi = start.hi;
    prev_ms = GetTickCount();
    fine_qpc = 0;
    fine_ms = 0;
    ehi = 0;
    elo = 0;

    /*
     * Poll ~168 ms (>= 200,000 PIT counts) across 3+ 55-ms
     * BIOS ticks.
     */
    for (iters = 0; iters < 50000000UL; iters++) {
        CHECK(QueryPerformanceCounter(&cur));
        ms = GetTickCount();

        CHECK(!(cur.hi < prev.hi ||
                (cur.hi == prev.hi && cur.lo < prev.lo)));
        dms = (DWORD)(ms - prev_ms);
        CHECK(dms < 0x80000000UL);

        sub_u64(&cur, &prev, &dhi, &dlo);
        CHECK(dhi == 0 && dlo < 40000UL);

        if (dhi == 0 && dlo > 0 && dlo < 16384UL)
            fine_qpc++;
        if (dms > 0 && dms < 20UL)
            fine_ms++;

        prev.lo = cur.lo;
        prev.hi = cur.hi;
        prev_ms = ms;

        sub_u64(&cur, &start, &ehi, &elo);
        if (ehi != 0 || elo >= 200000UL)
            break;
    }

    CHECK(ehi != 0 || elo >= 200000UL);
    CHECK(fine_qpc >= 20);
    CHECK(fine_ms >= 20);
}

void mainCRTStartup(void)
{
    WCHAR orig_cwd[260];

    CHECK(wfs_anchor == (void *)&wfs_anchor);
    module_tests();
    dir_tests(orig_cwd);
    k32_wfile_tests();
    chsize_tests();
    stat_utime_tests(orig_cwd);
    filetime_dos_tests();
    wattr_wfind_disk_tests();
    wenv_wsys_tests();
    timer_tests();
    dos_print("\r\nWFS: ok\r\n$");
    exit(0);
}
