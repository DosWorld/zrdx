/*
 * ZCONF: view or change the 14-byte "ZRDX" configuration trailer
 * at the end of a bound program.
 */
#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "zcfg.h"

static void usage(void)
{
    puts("Zurenava DOS extender setup utility v.0.54OSE");
    puts("(C) 2026, Viacheslav Komenda");
    puts("Usage:");
    puts("zconf [options] <filename>");
    puts("Where options are:");
    puts(" /X<hex number> - max. XMS/RAW memory to allocate"
         "(in kilobytes)");
    puts(" /T<hex number> - max. size of transfer buffer"
         "(in paragraphs)");
    puts(" /L<hex number> - max. low memory to reserve"
         "(in paragraphs)");
    puts(" /M<0/1> - VCPI/DPMI detection mode"
         "(0-dpmi/vcpi, 1-vcpi/dpmi)");
    puts(" /B<0/1> - display copyright message(0-no, 1-yes)");
    puts(" /S<hex number> - max. swap file size"
         "(in megabytes, 0-80, 0 is off)");
    puts(" /H or /? - display this help");
}

static void show(const struct zcfg *c)
{
    printf("  Max. of XMS/RAW memory to allocate"
           "(in kilobytes) is %lX\n",
           c->xms);
    printf("  Max. size of transfer buffer"
           "(in paragraphs) is %X\n",
           c->tbuf);
    printf("  Max. low memory to reserve(in paragraphs) is %X\n",
           c->lowmem);
    printf("  VCPI/DPMI detection mode is %s\n",
           (c->flags & 2) ? "vcpi/dpmi" : "dpmi/vcpi");
    printf("  Display copyright message is %s\n",
           (c->flags & 1) ? "no" : "yes");
    printf("  Max. swap file size(in megabytes) is %X\n",
           c->swap);
}

static int number(const char *s, int opt, unsigned long min,
                  unsigned long max, unsigned long *v)
{
    char *end;

    if (*s == 0) {
        printf("bad parameter syntax\n");
        return 1;
    }
    for (end = (char *)s; isxdigit((unsigned char)*end); end++)
        ;
    if (*end == 0 && end - s > 8)
        end = (char *)s;
    *v = strtoul(s, NULL, 16);
    if (*end != 0 || end == s) {
        printf("bad parameter syntax:\"%s\"\n", s);
        return 1;
    }
    if (*v < min || *v > max) {
        printf("\"%c\" parameter value is out of "
               "range(%lX-%lX).\n",
               opt, min, max);
        return 1;
    }
    return 0;
}

int main(int argc, char *argv[])
{
    struct zcfg cfg, old;
    const char *name = NULL, *arg;
    long payload_end;
    int fd, i, changed = 0, had_trailer = 0;
    int has_xms = 0, has_tbuf = 0, has_lowmem = 0;
    int has_mode = 0, has_banner = 0, has_swap = 0;
    unsigned long pend_xms = 0, v;
    unsigned pend_tbuf = 0, pend_lowmem = 0, pend_swap = 0;
    unsigned pend_mode = 0, pend_banner = 0;
    char opt;

    if (argc < 2) {
        usage();
        return 1;
    }
    for (i = 1; i < argc; i++) {
        if (argv[i][0] == '/' || argv[i][0] == '-') {
            opt = (char)toupper((unsigned char)argv[i][1]);
            if (opt == 'H' || opt == '?') {
                usage();
                return 0;
            }
            arg = argv[i] + 2;
            switch (opt) {
            case 'X':
                if (number(arg, opt, 0UL, 0xFFFFFFFFUL, &v))
                    return 1;
                pend_xms = v;
                has_xms = 1;
                break;
            case 'T':
                if (number(arg, opt, 0x100UL, 0x1000UL, &v))
                    return 1;
                pend_tbuf = (unsigned)v;
                has_tbuf = 1;
                break;
            case 'L':
                if (number(arg, opt, 0UL, 0xFFFFUL, &v))
                    return 1;
                pend_lowmem = (unsigned)v;
                has_lowmem = 1;
                break;
            case 'M':
                if (number(arg, opt, 0UL, 1UL, &v))
                    return 1;
                pend_mode = (unsigned)v;
                has_mode = 1;
                break;
            case 'B':
                if (number(arg, opt, 0UL, 1UL, &v))
                    return 1;
                pend_banner = (unsigned)v;
                has_banner = 1;
                break;
            case 'S':
                if (number(arg, opt, 0UL, 0x80UL, &v))
                    return 1;
                pend_swap = (unsigned)v;
                has_swap = 1;
                break;
            default:
                printf("unknown parameter\n");
                return 1;
            }
            changed = 1;
        } else if (name == NULL) {
            name = argv[i];
        } else {
            printf("unknown parameter\n");
            return 1;
        }
    }
    if (name == NULL) {
        usage();
        return 1;
    }

    fd = zf_open(name, 0, NULL);
    if (fd < 0) {
        printf("Can't open file \"%s\"\n", name);
        return 1;
    }
    if (zcfg_read(fd, &cfg, &payload_end, &had_trailer) != 0) {
        zf_close(fd);
        printf("Invalid zrdx header in \"%s\"\n", name);
        return 1;
    }
    zf_close(fd);

    if (!had_trailer) {
        puts("zrdx header not found, creating it");
        changed = 1;
    }
    old = cfg;

    if (has_xms)
        cfg.xms = pend_xms;
    if (has_tbuf)
        cfg.tbuf = pend_tbuf;
    if (has_lowmem)
        cfg.lowmem = pend_lowmem;
    if (has_mode)
        cfg.flags = (cfg.flags & ~2u) | (pend_mode ? 2u : 0u);
    if (has_banner)
        cfg.flags = (cfg.flags & ~1u) | (pend_banner ? 0u : 1u);
    if (has_swap)
        cfg.swap = pend_swap;

    if (!changed) {
        printf("Current configuration of \"%s\":\n", name);
        show(&cfg);
        return 0;
    }

    puts("Old configuration:");
    show(&old);
    fd = zf_open(name, 1, NULL);
    if (fd < 0) {
        printf("Can't write file \"%s\"\n", name);
        return 1;
    }
    if (zcfg_write(fd, &cfg, payload_end) != 0) {
        zf_close(fd);
        printf("Can't write file \"%s\"\n", name);
        return 1;
    }
    if (zf_close(fd) != 0) {
        printf("Can't write file \"%s\"\n", name);
        return 1;
    }
    puts("New configuration:");
    show(&cfg);
    return 0;
}
