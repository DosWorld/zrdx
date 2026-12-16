/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * USER32.DLL: MessageBox (text on the console, no window),
 * key state, system metrics of the text screen and the OEM
 * character conversions (through the code pages of KERNEL32).
 */
#include "W32.H"

#define CP_ACP 0
#define CP_OEMCP 1
#define IDOK 1
#define IDCANCEL 2
#define IDABORT 3
#define IDRETRY 4
#define IDYES 6
#define SM_CXSCREEN 0
#define SM_CYSCREEN 1

extern HANDLE WINAPI GetStdHandle(DWORD id);
extern BOOL WINAPI WriteFile(HANDLE h, const void *buf, DWORD n,
                             DWORD *done, void *ov);
extern int WINAPI MultiByteToWideChar(UINT, DWORD, const char *,
                                      int, WORD *, int);
extern int WINAPI WideCharToMultiByte(UINT, DWORD, const WORD *,
                                      int, char *, int,
                                      const char *, int *);

/* default button of a MB_* type: IDOK, IDABORT, IDYES, ... */
static int first_button(UINT type)
{
    static const BYTE first[7] = {
        IDOK, IDOK, IDABORT, IDYES, IDYES, IDRETRY, IDCANCEL
    };

    return first[(type & 0xF) < 7 ? type & 0xF : 0];
}

static void out(const char *s, int n)
{
    DWORD done;

    WriteFile(GetStdHandle((DWORD) - 11), s, (DWORD)n, &done, 0);
}

static int alen(const char *s)
{
    int n = 0;

    while (s[n])
        n++;
    return n;
}

static int box(const char *text, const char *caption, UINT type)
{
    out("[", 1);
    out(caption, alen(caption));
    out("] ", 2);
    out(text, alen(text));
    out("\r\n", 2);
    return first_button(type);
}

int WINAPI MessageBoxA(HANDLE wnd, const char *text,
                       const char *caption, UINT type)
{
    return box(text ? text : "", caption ? caption : "Error",
               type);
}

int WINAPI MessageBoxExA(HANDLE wnd, const char *text,
                         const char *caption, UINT type,
                         WORD lang)
{
    return MessageBoxA(wnd, text, caption, type);
}

/* wide text to the OEM code page, at most 1023 bytes */
static void to_oem(const WORD *w, char *buf)
{
    int n = 0;

    if (w)
        n = WideCharToMultiByte(CP_OEMCP, 0, w, -1, buf, 1024, 0,
                                0);
    if (n <= 0)
        buf[0] = 0;
}

int WINAPI MessageBoxW(HANDLE wnd, const WORD *text,
                       const WORD *caption, UINT type)
{
    char t[1024], c[1024];

    to_oem(text, t);
    to_oem(caption, c);
    return box(t, caption ? c : "Error", type);
}

int WINAPI MessageBoxExW(HANDLE wnd, const WORD *text,
                         const WORD *caption, UINT type,
                         WORD lang)
{
    return MessageBoxW(wnd, text, caption, type);
}

/*
 * Keys of the BIOS data area: the byte with "down" (0x417,
 * 0x418 or 0x496), its mask, and the "on" mask in 0x417.
 */
typedef struct {
    WORD key, addr;
    BYTE down, on;
} KeyRow;

static const KeyRow key_rows[12] = {
    {0x10, 0x417, 0x03, 0x00}, {0x11, 0x417, 0x04, 0x00},
    {0x12, 0x417, 0x08, 0x00}, {0x14, 0x418, 0x40, 0x40},
    {0x90, 0x418, 0x20, 0x20}, {0x91, 0x418, 0x10, 0x10},
    {0xA0, 0x417, 0x02, 0x00}, {0xA1, 0x417, 0x01, 0x00},
    {0xA2, 0x418, 0x01, 0x00}, {0xA3, 0x496, 0x04, 0x00},
    {0xA4, 0x418, 0x02, 0x00}, {0xA5, 0x496, 0x08, 0x00}
};

/* 0x8000 if down; bit 0 if on, for GetKeyState only */
static short key_state(int key, int lock)
{
    const KeyRow *r;
    int i, s = 0;

    for (i = 0; i < 12; i++) {
        r = &key_rows[i];
        if (r->key != key)
            continue;
        if (*(volatile BYTE *)(DWORD)r->addr & r->down)
            s = 0x8000;
        if (lock && (*(volatile BYTE *)0x417 & r->on))
            s |= 1;
    }
    return (short)s;
}

short WINAPI GetKeyState(int key)
{
    return key_state(key, 1);
}

short WINAPI GetAsyncKeyState(int key)
{
    return key_state(key, 0);
}

/* the 80x25 text screen as 640x400 pixels, the rest is 0 */
int WINAPI GetSystemMetrics(int index)
{
    if (index == SM_CXSCREEN)
        return 640;
    return index == SM_CYSCREEN ? 400 : 0;
}

/* converts n bytes one by one through UTF-16 */
static void convert(const char *src, char *dst, DWORD n,
                    UINT from, UINT to)
{
    WORD w;

    while (n--) {
        if (MultiByteToWideChar(from, 0, src, 1, &w, 1) != 1 ||
                WideCharToMultiByte(to, 0, &w, 1, dst, 1, 0,
                                    0) != 1)
            *dst = *src;
        src++;
        dst++;
    }
}

BOOL WINAPI CharToOemBuffA(const char *src, char *dst, DWORD n)
{
    convert(src, dst, n, CP_ACP, CP_OEMCP);
    return TRUE;
}

BOOL WINAPI OemToCharBuffA(const char *src, char *dst, DWORD n)
{
    convert(src, dst, n, CP_OEMCP, CP_ACP);
    return TRUE;
}

BOOL WINAPI CharToOemA(const char *src, char *dst)
{
    return CharToOemBuffA(src, dst, (DWORD)alen(src) + 1);
}

BOOL WINAPI OemToCharA(const char *src, char *dst)
{
    return OemToCharBuffA(src, dst, (DWORD)alen(src) + 1);
}

BOOL WINAPI CharToOemBuffW(const WORD *src, char *dst, DWORD n)
{
    return WideCharToMultiByte(CP_OEMCP, 0, src, (int)n, dst,
                               (int)n, 0, 0) != 0 || n == 0;
}

BOOL WINAPI OemToCharBuffW(const char *src, WORD *dst, DWORD n)
{
    return MultiByteToWideChar(CP_OEMCP, 0, src, (int)n, dst,
                               (int)n) != 0 || n == 0;
}

BOOL WINAPI CharToOemW(const WORD *src, char *dst)
{
    int n = 0;

    while (src[n])
        n++;
    return CharToOemBuffW(src, dst, (DWORD)n + 1);
}

BOOL WINAPI OemToCharW(const char *src, WORD *dst)
{
    return OemToCharBuffW(src, dst, (DWORD)alen(src) + 1);
}
