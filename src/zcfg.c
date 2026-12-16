/*
 * ZCFG: shared "ZRDX" trailer I/O and Win32 / POSIX low-level
 * file operations (DOS runs the Win32 build; KERNEL32 has LFN).
 */
#if !defined(_WIN32)
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200112L
#endif
#endif

#include <string.h>
#include "zcfg.h"

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <sys/stat.h>

#if defined(_WIN32)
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
    return open(path, O_RDWR | O_CREAT | O_TRUNC | O_BINARY,
                0666);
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

    if (fd < 0 || count > 0x7FFFU ||
        (count != 0U && buf == NULL))
        return (unsigned)-1;
    if (count == 0U)
        return 0U;
    n = (long)read(fd, buf, count);
    return (n < 0L) ? (unsigned)-1 : (unsigned)n;
}

unsigned zf_write(int fd, const void *buf, unsigned count)
{
    long n;

    if (fd < 0 || count > 0x7FFFU ||
        (count != 0U && buf == NULL))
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
#if defined(_WIN32)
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

void zcfg_defaults(struct zcfg *c)
{
    c->flags = 0;
    c->swap = 0;
    c->tbuf = 0x400;
    c->xms = 0xFFFFFFFFUL;
    c->lowmem = 0xF000;
}

int zcfg_read(int fd, struct zcfg *c, long *payload_end,
              int *had_trailer)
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
            c->lowmem = (unsigned)buf[12] |
                        ((unsigned)buf[13] << 8);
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
