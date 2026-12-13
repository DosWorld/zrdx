/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * MSVCRT.DLL and KERNEL32.DLL exports that MinGW programs
 * import: tmpnam, __p__iob, __p___mb_cur_max, __lc_codepage,
 * __setusermatherr, _lock, _unlock and VirtualProtect. Prints
 * "MSX: ok" or "MSX: fail NN".
 */
typedef struct FILE {
    char *_ptr;
    int _cnt;
    char *_base;
    int _flag;
    int _file;
    int _charbuf;
    int _bufsiz;
    char *_tmpfname;
} FILE;

extern void __cdecl exit(int);
extern unsigned __cdecl strlen(const char *);
extern int __cdecl strcmp(const char *, const char *);
extern char *__cdecl strcpy(char *, const char *);
extern FILE *__cdecl fopen(const char *, const char *);
extern int __cdecl fclose(FILE *);
extern int __cdecl remove(const char *);
extern char *__cdecl tmpnam(char *);
extern FILE *__cdecl __p__iob(void);
extern int *__cdecl __p___mb_cur_max(void);
extern int __cdecl __setusermatherr(void *);
extern void __cdecl _lock(int);
extern void __cdecl _unlock(int);
extern __declspec(dllimport) char _iob[];
extern __declspec(dllimport) unsigned int __lc_codepage;

extern int __stdcall WriteFile(void *, const void *,
                               unsigned long,
                               unsigned long *, void *);
extern void *__stdcall GetStdHandle(unsigned long);
extern int __stdcall VirtualProtect(void *, unsigned long,
                                    unsigned long,
                                    unsigned long *);
extern unsigned long __stdcall GetLastError(void);

static void say(const char *s)
{
    unsigned long n = 0, w;

    while (s[n])
        n++;
    WriteFile(GetStdHandle(0xFFFFFFF5UL), s, n, &w, 0);
}

static int step;

static void fail(void)
{
    char t[] = "\r\nMSX: fail 00\r\n";

    t[12] = (char)('0' + step / 10);
    t[13] = (char)('0' + step % 10);
    say(t);
    exit(1);
}

#define CHECK(c) do { step++; if (!(c)) fail(); } while (0)

static void tmp_tests(void)
{
    char a[16], b[16];
    char *p;
    FILE *f;

    p = tmpnam(0);
    CHECK(p != 0 && strlen(p) == 8 && p[0] == 'T');
    strcpy(a, p);
    CHECK(tmpnam(b) == b && strlen(b) == 8);
    CHECK(strcmp(a, b) != 0);
    CHECK(tmpnam(0) == p && strcmp(p, a) != 0);
    f = fopen(a, "w");
    CHECK(f != 0 && fclose(f) == 0 && remove(a) == 0);
    f = fopen(b, "w");
    CHECK(f != 0 && fclose(f) == 0 && remove(b) == 0);
}

static void data_tests(void)
{
    unsigned long old = 0;
    char page[16];

    CHECK(__p__iob() == (FILE *)_iob);
    CHECK(*__p___mb_cur_max() == 1);
    CHECK(__lc_codepage == 0);
    __setusermatherr(0);
    _lock(1);
    _unlock(1);
    CHECK(VirtualProtect(page, 16, 2, &old) && old == 4);
    CHECK(!VirtualProtect(page, 16, 2, 0)
          && GetLastError() == 87);
}

void mainCRTStartup(void)
{
    tmp_tests();
    data_tests();
    say("\r\nMSX: ok\r\n");
    exit(0);
}
