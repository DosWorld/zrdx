/*
 * ZCFG: shared "ZRDX" trailer I/O and DOS LFN/SFN,
 * Win32, and POSIX low-level file operations.
 */
#if !defined(__DOS__) && !defined(_WIN32) && !defined(__NT__)
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200112L
#endif
#endif

#include <string.h>
#include "zcfg.h"

#if defined(__DOS__) && defined(__WATCOMC__)

#include <dos.h>

static int lfn_disabled = 0;

static long dos_open_lfn(unsigned seg, unsigned off, unsigned mode,
                         unsigned attr, unsigned action);
#pragma aux dos_open_lfn = \
    "push ds" \
    "push di" \
    "mov ds, ax" \
    "xor di, di" \
    "mov ax, 716Ch" \
    "stc" \
    "int 21h" \
    "sbb dx, dx" \
    "pop di" \
    "pop ds" \
    parm [ax] [si] [bx] [cx] [dx] \
    value [dx ax] \
    modify [bx cx si];

static long dos_open_sfn(unsigned seg, unsigned off, unsigned mode);
#pragma aux dos_open_sfn = \
    "push ds" \
    "mov ds, bx" \
    "mov ah, 3Dh" \
    "stc" \
    "int 21h" \
    "sbb dx, dx" \
    "pop ds" \
    parm [bx] [dx] [ax] \
    value [dx ax] \
    modify [bx cx];

static long dos_create_sfn(unsigned seg, unsigned off);
#pragma aux dos_create_sfn = \
    "push ds" \
    "mov ds, bx" \
    "mov cx, 20h" \
    "mov ah, 3Ch" \
    "stc" \
    "int 21h" \
    "sbb dx, dx" \
    "pop ds" \
    parm [bx] [dx] \
    value [dx ax] \
    modify [bx cx];

static long dos_close(int fd);
#pragma aux dos_close = \
    "mov ah, 3Eh" \
    "stc" \
    "int 21h" \
    "sbb dx, dx" \
    parm [bx] \
    value [dx ax] \
    modify [cx];

static long dos_rw(unsigned seg, unsigned off, unsigned count, int fd,
                   unsigned ax_fn);
#pragma aux dos_rw = \
    "push ds" \
    "mov ds, si" \
    "stc" \
    "int 21h" \
    "sbb dx, dx" \
    "pop ds" \
    parm [si] [dx] [cx] [bx] [ax] \
    value [dx ax] \
    modify [bx cx si];

static long dos_seek(int fd, unsigned off_hi, unsigned off_lo, int whence);
#pragma aux dos_seek = \
    "mov ah, 42h" \
    "stc" \
    "int 21h" \
    "sbb cx, cx" \
    "or ax, cx" \
    "or dx, cx" \
    parm [bx] [cx] [dx] [ax] \
    value [dx ax] \
    modify [bx cx];

static long dos_unlink(unsigned seg, unsigned off, unsigned ax_fn);
#pragma aux dos_unlink = \
    "push ds" \
    "push si" \
    "mov ds, bx" \
    "xor si, si" \
    "xor cx, cx" \
    "stc" \
    "int 21h" \
    "sbb dx, dx" \
    "pop si" \
    "pop ds" \
    parm [bx] [dx] [ax] \
    value [dx ax] \
    modify [bx cx];

static long dos_rename(unsigned old_seg, unsigned old_off,
                       unsigned new_seg, unsigned new_off,
                       unsigned ax_fn);
#pragma aux dos_rename = \
    "push ds" \
    "push es" \
    "mov ds, bx" \
    "mov es, cx" \
    "stc" \
    "int 21h" \
    "sbb dx, dx" \
    "pop es" \
    "pop ds" \
    parm [bx] [dx] [cx] [di] [ax] \
    value [dx ax] \
    modify [bx cx di];

static int dos_is_lfn_unsup(long r)
{
    return r < 0L && (((unsigned)r & 0xFF00U) == 0x7100U);
}

static void dos_map_err(long r, int *dos_err)
{
    unsigned err;

    if (dos_err == NULL)
        return;
    err = (unsigned)r;
    if (err == 2U || err == 3U)
        *dos_err = 2;
    else
        *dos_err = (err != 0U) ? (int)err : 1;
}

int zf_open(const char *path, int rw, int *dos_err)
{
    long r = -1L;
    unsigned seg, off;

    if (dos_err != NULL)
        *dos_err = 0;
    if (path == NULL) {
        if (dos_err != NULL)
            *dos_err = 1;
        return -1;
    }
    seg = FP_SEG(path);
    off = FP_OFF(path);
    if (!lfn_disabled) {
        r = dos_open_lfn(seg, off, rw ? 2U : 0U, 0U, 1U);
        if (dos_is_lfn_unsup(r))
            lfn_disabled = 1;
    }
    if (lfn_disabled)
        r = dos_open_sfn(seg, off, rw ? 2U : 0U);
    if (r < 0L) {
        dos_map_err(r, dos_err);
        return -1;
    }
    return (int)(unsigned)r;
}

int zf_create(const char *path)
{
    long r = -1L;
    unsigned seg, off;

    if (path == NULL)
        return -1;
    seg = FP_SEG(path);
    off = FP_OFF(path);
    if (!lfn_disabled) {
        r = dos_open_lfn(seg, off, 2U, 0x20U, 0x12U);
        if (dos_is_lfn_unsup(r))
            lfn_disabled = 1;
    }
    if (lfn_disabled)
        r = dos_create_sfn(seg, off);
    if (r < 0L)
        return -1;
    return (int)(unsigned)r;
}

int zf_close(int fd)
{
    if (fd < 0)
        return -1;
    return (dos_close(fd) < 0L) ? -1 : 0;
}

unsigned zf_read(int fd, void *buf, unsigned count)
{
    long r;

    if (fd < 0 || count > 0x7FFFU || (count != 0U && buf == NULL))
        return (unsigned)-1;
    if (count == 0U)
        return 0U;
    r = dos_rw(FP_SEG(buf), FP_OFF(buf), count, fd, 0x3F00U);
    return (r < 0L) ? (unsigned)-1 : (unsigned)r;
}

unsigned zf_write(int fd, const void *buf, unsigned count)
{
    long r;

    if (fd < 0 || count > 0x7FFFU || (count != 0U && buf == NULL))
        return (unsigned)-1;
    if (count == 0U)
        return 0U;
    r = dos_rw(FP_SEG(buf), FP_OFF(buf), count, fd, 0x4000U);
    return (r < 0L) ? (unsigned)-1 : (unsigned)r;
}

long zf_seek(int fd, long offset, int whence)
{
    if (fd < 0 || whence < 0 || whence > 2)
        return -1L;
    if (whence == 0 && offset < 0L)
        return -1L;
    return dos_seek(fd, (unsigned)((unsigned long)offset >> 16),
                    (unsigned)offset, whence);
}

int zf_trunc(int fd, long size)
{
    long r;
    int dummy = 0;

    if (fd < 0 || size < 0L)
        return -1;
    if (zf_seek(fd, size, 0) < 0L)
        return -1;
    r = dos_rw(FP_SEG(&dummy), FP_OFF(&dummy), 0U, fd, 0x4000U);
    return (r < 0L) ? -1 : 0;
}

int zf_unlink(const char *path, int *dos_err)
{
    long r = -1L;
    unsigned seg, off;

    if (dos_err != NULL)
        *dos_err = 0;
    if (path == NULL) {
        if (dos_err != NULL)
            *dos_err = 1;
        return -1;
    }
    seg = FP_SEG(path);
    off = FP_OFF(path);
    if (!lfn_disabled) {
        r = dos_unlink(seg, off, 0x7141U);
        if (dos_is_lfn_unsup(r))
            lfn_disabled = 1;
    }
    if (lfn_disabled)
        r = dos_unlink(seg, off, 0x4100U);
    if (r < 0L) {
        dos_map_err(r, dos_err);
        return -1;
    }
    return 0;
}

int zf_rename(const char *oldp, const char *newp)
{
    long r = -1L;
    unsigned os, oo, ns, no;

    if (oldp == NULL || newp == NULL)
        return -1;
    os = FP_SEG(oldp);
    oo = FP_OFF(oldp);
    ns = FP_SEG(newp);
    no = FP_OFF(newp);
    if (!lfn_disabled) {
        r = dos_rename(os, oo, ns, no, 0x7156U);
        if (dos_is_lfn_unsup(r))
            lfn_disabled = 1;
    }
    if (lfn_disabled)
        r = dos_rename(os, oo, ns, no, 0x5600U);
    return (r < 0L) ? -1 : 0;
}

#else

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <sys/stat.h>

#if defined(_WIN32) || defined(__NT__)
#include <io.h>
#else
#include <unistd.h>
#endif

#ifndef O_BINARY
#define O_BINARY 0
#endif

static void set_errno_dos(int *dos_err)
{
    if (dos_err == NULL)
        return;
    if (errno == ENOENT)
        *dos_err = 2;
    else
        *dos_err = (errno != 0 && errno != 2) ? errno : 1;
}

int zf_open(const char *path, int rw, int *dos_err)
{
    int fd;

    if (dos_err != NULL)
        *dos_err = 0;
    if (path == NULL) {
        if (dos_err != NULL)
            *dos_err = 1;
        return -1;
    }
    fd = open(path, (rw ? O_RDWR : O_RDONLY) | O_BINARY);
    if (fd < 0) {
        set_errno_dos(dos_err);
        return -1;
    }
    return fd;
}

int zf_create(const char *path)
{
    if (path == NULL)
        return -1;
    return open(path, O_RDWR | O_CREAT | O_TRUNC | O_BINARY, 0666);
}

int zf_close(int fd)
{
    if (fd < 0)
        return -1;
    return (close(fd) == 0) ? 0 : -1;
}

unsigned zf_read(int fd, void *buf, unsigned count)
{
    long n;

    if (fd < 0 || count > 0x7FFFU || (count != 0U && buf == NULL))
        return (unsigned)-1;
    if (count == 0U)
        return 0U;
    n = (long)read(fd, buf, count);
    return (n < 0L) ? (unsigned)-1 : (unsigned)n;
}

unsigned zf_write(int fd, const void *buf, unsigned count)
{
    long n;

    if (fd < 0 || count > 0x7FFFU || (count != 0U && buf == NULL))
        return (unsigned)-1;
    if (count == 0U)
        return 0U;
    n = (long)write(fd, buf, count);
    return (n < 0L) ? (unsigned)-1 : (unsigned)n;
}

long zf_seek(int fd, long offset, int whence)
{
    int w;

    if (fd < 0)
        return -1L;
    if (whence == 0)
        w = SEEK_SET;
    else if (whence == 1)
        w = SEEK_CUR;
    else if (whence == 2)
        w = SEEK_END;
    else
        return -1L;
    return (long)lseek(fd, offset, w);
}

int zf_trunc(int fd, long size)
{
    if (fd < 0 || size < 0L)
        return -1;
    if (zf_seek(fd, size, 0) < 0L)
        return -1;
#if defined(_WIN32) || defined(__NT__)
    return (chsize(fd, size) == 0) ? 0 : -1;
#else
    return (ftruncate(fd, (off_t)size) == 0) ? 0 : -1;
#endif
}

int zf_unlink(const char *path, int *dos_err)
{
    if (dos_err != NULL)
        *dos_err = 0;
    if (path == NULL) {
        if (dos_err != NULL)
            *dos_err = 1;
        return -1;
    }
    if (unlink(path) != 0) {
        set_errno_dos(dos_err);
        return -1;
    }
    return 0;
}

int zf_rename(const char *oldp, const char *newp)
{
    if (oldp == NULL || newp == NULL)
        return -1;
    return (rename(oldp, newp) == 0) ? 0 : -1;
}

#endif

void zcfg_defaults(struct zcfg *c)
{
    c->flags = 0;
    c->swap = 0;
    c->tbuf = 0x400;
    c->xms = 0xFFFFFFFFUL;
    c->lowmem = 0xF000;
}

int zcfg_read(int fd, struct zcfg *c, long *payload_end, int *had_trailer)
{
    unsigned char buf[14];
    long fsize;
    long pend;

    fsize = zf_seek(fd, 0L, 2);
    if (fsize < 0L)
        return -1;
    zcfg_defaults(c);
    pend = fsize;
    if (had_trailer != NULL)
        *had_trailer = 0;
    if (fsize >= ZCFG_TRAILER_SIZE) {
        if (zf_seek(fd, fsize - ZCFG_TRAILER_SIZE, 0) < 0L)
            return -1;
        if (zf_read(fd, buf, 14) != 14U)
            return -1;
        if (memcmp(buf, ZCFG_SIG, 4) == 0) {
            if (had_trailer != NULL)
                *had_trailer = 1;
            pend = fsize - ZCFG_TRAILER_SIZE;
            c->flags = buf[4];
            c->swap = buf[5];
            c->tbuf = (unsigned)buf[6] | ((unsigned)buf[7] << 8);
            c->xms = (unsigned long)buf[8] |
                     ((unsigned long)buf[9] << 8) |
                     ((unsigned long)buf[10] << 16) |
                     ((unsigned long)buf[11] << 24);
            c->lowmem = (unsigned)buf[12] | ((unsigned)buf[13] << 8);
        }
    }
    if (payload_end != NULL)
        *payload_end = pend;
    return 0;
}

int zcfg_write(int fd, const struct zcfg *c, long payload_end)
{
    unsigned char buf[14];

    if (payload_end < 0L)
        return -1;
    if (zf_seek(fd, payload_end, 0) < 0L)
        return -1;
    memcpy(buf, ZCFG_SIG, 4);
    buf[4] = (unsigned char)c->flags;
    buf[5] = (unsigned char)c->swap;
    buf[6] = (unsigned char)c->tbuf;
    buf[7] = (unsigned char)(c->tbuf >> 8);
    buf[8] = (unsigned char)c->xms;
    buf[9] = (unsigned char)(c->xms >> 8);
    buf[10] = (unsigned char)(c->xms >> 16);
    buf[11] = (unsigned char)(c->xms >> 24);
    buf[12] = (unsigned char)c->lowmem;
    buf[13] = (unsigned char)(c->lowmem >> 8);
    if (zf_write(fd, buf, 14) != 14U)
        return -1;
    if (zf_trunc(fd, payload_end + 14L) != 0)
        return -1;
    return 0;
}
