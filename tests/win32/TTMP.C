/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * Tests of MoveFileExW, GetTempPathW, GetTempFileNameW,
 * _wopen with _O_TEMPORARY and the fopen mode hints D, S, T.
 * Prints "TMP: ok" or "TMP: fail NN" (NN = check number).
 */
typedef unsigned short WCHAR;
typedef unsigned long DWORD;
typedef unsigned int UINT;
typedef int BOOL;
typedef void *HANDLE;
typedef struct FILE_S FILE_S;

#define INVALID_HANDLE_VALUE ((HANDLE)-1L)
#define NOATTR 0xFFFFFFFFUL
#define STD_OUTPUT_HANDLE 0xFFFFFFF5UL
#define GENERIC_READ 0x80000000UL
#define GENERIC_WRITE 0x40000000UL
#define CREATE_ALWAYS 2UL
#define OPEN_EXISTING 3UL
#define O_TEMP_RW 0x8742

extern HANDLE __stdcall CreateFileW(const WCHAR *, DWORD, DWORD,
                                    void *, DWORD, DWORD, HANDLE);
extern BOOL __stdcall WriteFile(HANDLE, const void *, DWORD,
                                DWORD *, void *);
extern BOOL __stdcall ReadFile(HANDLE, void *, DWORD, DWORD *,
                               void *);
extern BOOL __stdcall CloseHandle(HANDLE);
extern HANDLE __stdcall GetStdHandle(DWORD);
extern DWORD __stdcall GetFileAttributesW(const WCHAR *);
extern HANDLE __stdcall FindFirstFileW(const WCHAR *, void *);
extern BOOL __stdcall MoveFileExW(const WCHAR *, const WCHAR *,
                                  DWORD);
extern DWORD __stdcall GetTempPathW(DWORD, WCHAR *);
extern UINT __stdcall GetTempFileNameW(const WCHAR *,
                                       const WCHAR *, UINT,
                                       WCHAR *);
extern BOOL __stdcall SetEnvironmentVariableW(const WCHAR *,
        const WCHAR *);
extern DWORD __stdcall GetLastError(void);

extern int __cdecl _wmkdir(const WCHAR *);
extern int __cdecl _wrmdir(const WCHAR *);
extern int __cdecl _wremove(const WCHAR *);
extern WCHAR *__cdecl _wgetcwd(WCHAR *, int);
extern int __cdecl _wchdir(const WCHAR *);
extern int __cdecl _wopen(const WCHAR *, int, int);
extern int __cdecl _close(int);
extern FILE_S *__cdecl _fdopen(int, const char *);
extern FILE_S *__cdecl fopen(const char *, const char *);
extern FILE_S *__cdecl _wfopen(const WCHAR *, const WCHAR *);
extern int __cdecl fclose(FILE_S *);
extern DWORD __cdecl wcslen(const WCHAR *);
extern int __cdecl _wcsicmp(const WCHAR *, const WCHAR *);
extern void __cdecl exit(int);

void *volatile tmp_anchor = (void *)&tmp_anchor;
static int step;

static void say(const char *s)
{
    unsigned long n = 0, w;

    while (s[n])
        n++;
    WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), s, n, &w, 0);
}

static void fail(void)
{
    static char t[] = "\r\nTMP: fail 000\r\n";
    int n = step > 999 ? 999 : step;

    t[12] = (char)('0' + n / 100);
    t[13] = (char)('0' + (n / 10) % 10);
    t[14] = (char)('0' + n % 10);
    say(t);
    exit(1);
}

#define CHECK(c) do { step++; if (!(c)) fail(); } while (0)

static WCHAR *wide(WCHAR *d, const char *s)
{
    int i;

    for (i = 0; (d[i] = (WCHAR)(unsigned char)s[i]) != 0; i++)
        ;
    return d;
}

static int exists(const char *name)
{
    WCHAR w[300];

    return GetFileAttributesW(wide(w, name)) != NOATTR;
}

static void put(const char *name, char c)
{
    WCHAR w[300];
    DWORD n;
    HANDLE h = CreateFileW(wide(w, name), GENERIC_WRITE, 0, 0,
                           CREATE_ALWAYS, 0x80, 0);

    CHECK(h != INVALID_HANDLE_VALUE);
    WriteFile(h, &c, 1, &n, 0);
    CloseHandle(h);
}

static char get(const char *name)
{
    WCHAR w[300];
    DWORD n = 0;
    char c = 0;
    HANDLE h = CreateFileW(wide(w, name), GENERIC_READ, 1, 0,
                           OPEN_EXISTING, 0x80, 0);

    if (h != INVALID_HANDLE_VALUE) {
        ReadFile(h, &c, 1, &n, 0);
        CloseHandle(h);
    }
    return n ? c : 0;
}

static void del(const char *name)
{
    WCHAR w[300];

    _wremove(wide(w, name));
}

static int move(const char *a, const char *b, DWORD flags)
{
    WCHAR wa[300], wb[300];

    return MoveFileExW(wide(wa, a), wide(wb, b), flags);
}

static void move_tests(void)
{
    WCHAR w[300];
    char fd[600];

    del("MV_A.TXT");
    del("MV_B.TXT");
    put("MV_A.TXT", '1');
    CHECK(move("MV_A.TXT", "MV_B.TXT", 0));
    CHECK(!exists("MV_A.TXT") && get("MV_B.TXT") == '1');

    put("MV_A.TXT", '2');
    CHECK(!move("MV_A.TXT", "MV_B.TXT", 0));
    CHECK(GetLastError() == 183);
    CHECK(get("MV_A.TXT") == '2' && get("MV_B.TXT") == '1');

    CHECK(!move("MV_A.TXT", "MV_B.TXT", 2));
    CHECK(GetLastError() == 87);
    CHECK(get("MV_A.TXT") == '2' && get("MV_B.TXT") == '1');

    CHECK(move("MV_A.TXT", "MV_B.TXT", 1));
    CHECK(!exists("MV_A.TXT") && get("MV_B.TXT") == '2');
    CHECK(FindFirstFileW(wide(w, "ZR*.$$$"), fd) ==
          INVALID_HANDLE_VALUE);

    put("MV_A.TXT", '3');
    CHECK(move("MV_A.TXT", "MV_B.TXT", 9));
    CHECK(!exists("MV_A.TXT") && get("MV_B.TXT") == '3');

    CHECK(!move("MV_NONE.TXT", "MV_B.TXT", 1));
    CHECK(GetLastError() == 2);
    CHECK(get("MV_B.TXT") == '3');

    put("U:\\MV_X.TXT", '5');
    CHECK(!move("U:\\MV_X.TXT", "MV_B.TXT", 1));
    CHECK(GetLastError() == 17);
    CHECK(get("MV_B.TXT") == '3' && get("U:\\MV_X.TXT") == '5');
    CHECK(FindFirstFileW(wide(w, "ZR*.$$$"), fd) ==
          INVALID_HANDLE_VALUE);
    del("U:\\MV_X.TXT");

    put("MV_A.TXT", '4');
    CHECK(_wmkdir(wide(w, "MV_D")) == 0);
    CHECK(!move("MV_A.TXT", "MV_D", 1));
    CHECK(GetLastError() == 5);
    CHECK(get("MV_A.TXT") == '4');
    _wrmdir(w);
    del("MV_A.TXT");
    del("MV_B.TXT");
}

static void setenv2(const char *tmp, const char *temp)
{
    WCHAR a[100], b[100];

    SetEnvironmentVariableW(wide(a, "TMP"), tmp ? wide(b, tmp)
                            : 0);
    SetEnvironmentVariableW(wide(a, "TEMP"), temp ? wide(b, temp)
                            : 0);
}

static int path_is(const char *want)
{
    WCHAR got[300], w[300];
    DWORD n = GetTempPathW(300, got);

    /* want has no drive: the current one is not fixed */
    return n == wcslen(got) && n == wcslen(wide(w, want)) + 2 &&
           got[1] == ':' && _wcsicmp(got + 2, w) == 0;
}

static void path_tests(void)
{
    WCHAR got[300], cwd[300];
    DWORD n, len;

    setenv2("\\RT\\TA", "\\RT\\TB");
    CHECK(path_is("\\RT\\TA\\"));
    setenv2(0, "\\RT\\TB\\");
    CHECK(path_is("\\RT\\TB\\"));
    setenv2(0, "\\RT\\TB");
    CHECK(path_is("\\RT\\TB\\"));

    setenv2(0, 0);
    _wgetcwd(cwd, 300);
    n = GetTempPathW(300, got);
    CHECK(n > 3 && got[1] == ':' && got[2] == '\\');
    CHECK(got[n - 1] == '\\' && n == wcslen(got));
    CHECK(n == wcslen(cwd) + (cwd[wcslen(cwd) - 1] != '\\'));
    got[n - 1] = 0;
    CHECK(_wcsicmp(got, cwd) == 0);

    setenv2("\\RT\\TA", 0);
    len = GetTempPathW(0, 0);
    CHECK(len == 10);
    CHECK(GetTempPathW(3, got) == 10);
    CHECK(GetTempPathW(9, got) == 10);
    CHECK(GetTempPathW(10, got) == 9);
    setenv2(0, 0);
}

static int tfn(const char *dir, const char *pre, UINT u,
               char *out)
{
    WCHAR wd[300], wp[100], wn[300];
    UINT r;
    int i;

    r = GetTempFileNameW(wide(wd, dir), wide(wp, pre), u, wn);
    for (i = 0; (out[i] = (char)wn[i]) != 0 && r; i++)
        ;
    return (int)r;
}

static void name_tests(void)
{
    WCHAR w[300];
    char n1[300], n2[300], big[300];
    int i, a, b;

    CHECK(_wmkdir(wide(w, "TD")) == 0);
    a = tfn("TD", "abcdef", 0, n1);
    b = tfn("TD\\", "abcdef", 0, n2);
    CHECK(a != 0 && b != 0 && a != b);
    CHECK(exists(n1) && exists(n2));
    CHECK(n1[0] == 'T' && n1[1] == 'D' && n1[2] == '\\');
    CHECK(n1[3] == 'a' && n1[5] == 'c' && n1[6] != 'd');
    CHECK(wcslen(wide(w, n1)) == 14 &&
          wcslen(wide(w, n2)) == 14);
    CHECK(n1[10] == '.' && n1[11] == 'T');
    del(n1);
    del(n2);

    CHECK(tfn("TD", "xy", 0x1A2B, n1) == 0x1A2B);
    CHECK(wcslen(wide(w, n1)) == 13 && !exists(n1));
    CHECK(n1[5] == '1' && n1[6] == 'A' && n1[7] == '2' &&
          n1[8] == 'B');

    for (i = 0; i < 255; i++)
        big[i] = 'a';
    big[255] = 0;
    CHECK(tfn(big, "x", 0, n1) == 0);
    CHECK(GetLastError() == 111);
    _wrmdir(wide(w, "TD"));
}

static void temp_tests(void)
{
    WCHAR w[300], m[20];
    FILE_S *f;
    int fd;

    del("TT_T.DAT");
    fd = _wopen(wide(w, "TT_T.DAT"), O_TEMP_RW, 0x180);
    CHECK(fd >= 3 && exists("TT_T.DAT"));
    f = _fdopen(fd, "w+b");
    CHECK(f != 0 && exists("TT_T.DAT"));
    CHECK(fclose(f) == 0);
    CHECK(!exists("TT_T.DAT"));

    fd = _wopen(wide(w, "TT_T.DAT"), O_TEMP_RW, 0x180);
    CHECK(fd >= 3 && exists("TT_T.DAT"));
    CHECK(_close(fd) == 0 && !exists("TT_T.DAT"));

    /* relative name, then a directory change before close */
    _wmkdir(wide(w, "TT_CD"));
    fd = _wopen(wide(w, "TT_T.DAT"), O_TEMP_RW, 0x180);
    CHECK(fd >= 3 && _wchdir(wide(w, "TT_CD")) == 0);
    CHECK(_close(fd) == 0 && _wchdir(wide(w, "..")) == 0);
    CHECK(!exists("TT_T.DAT"));
    CHECK(_wrmdir(wide(w, "TT_CD")) == 0);

    f = fopen("TT_F.DAT", "w+bD");
    CHECK(f != 0 && exists("TT_F.DAT"));
    CHECK(fclose(f) == 0 && !exists("TT_F.DAT"));

    f = _wfopen(wide(w, "TT_F.DAT"), wide(m, "w+bD"));
    CHECK(f != 0 && exists("TT_F.DAT"));
    CHECK(fclose(f) == 0 && !exists("TT_F.DAT"));

    fd = _wopen(wide(w, "TT_N.DAT"), O_TEMP_RW & ~0x40, 0x180);
    CHECK(fd >= 3);
    f = _fdopen(fd, "w+bD");
    CHECK(f != 0 && fclose(f) == 0 && exists("TT_N.DAT"));
    del("TT_N.DAT");

    f = fopen("TT_F.DAT", "wbT");
    CHECK(f != 0 && fclose(f) == 0 && exists("TT_F.DAT"));
    f = fopen("TT_F.DAT", "rbS");
    CHECK(f != 0 && fclose(f) == 0);
    f = fopen("TT_F.DAT", "rbRN");
    CHECK(f != 0 && fclose(f) == 0);
    CHECK(fopen("TT_F.DAT", "rbQ") == 0);
    del("TT_F.DAT");
}

void mainCRTStartup(void)
{
    CHECK(tmp_anchor == (void *)&tmp_anchor);
    move_tests();
    path_tests();
    name_tests();
    temp_tests();
    say("\r\nTMP: ok\r\n");
    exit(0);
}
