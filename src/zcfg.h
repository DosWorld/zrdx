/*
 * ZCFG: shared "ZRDX" trailer and portable low-level file
 * handle API for zconf and zbind.
 */
#ifndef ZCFG_H
#define ZCFG_H

#define ZCFG_TRAILER_SIZE 14L
#define ZCFG_SIG "ZRDX"

struct zcfg {
    unsigned flags;
    unsigned swap;
    unsigned tbuf;
    unsigned long xms;
    unsigned lowmem;
};

int zf_open(const char *path, int rw, int *dos_err);
int zf_create(const char *path);
int zf_close(int fd);
unsigned zf_read(int fd, void *buf, unsigned count);
unsigned zf_write(int fd, const void *buf, unsigned count);
long zf_seek(int fd, long offset, int whence);
int zf_trunc(int fd, long size);
int zf_unlink(const char *path, int *dos_err);
int zf_rename(const char *oldp, const char *newp);

void zcfg_defaults(struct zcfg *c);
int zcfg_read(int fd, struct zcfg *c, long *payload_end,
              int *had_trailer);
int zcfg_write(int fd, const struct zcfg *c, long payload_end);

#endif
