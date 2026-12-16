/*
 * ZBIND: ZRDX DOS extender bind utility (dual Win32/DOS, POSIX).
 */
#include <ctype.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <conio.h>
#define READ_KEY() _getch()
#else
#define READ_KEY() getchar()
#endif

#if defined(_WIN32)
unsigned long __stdcall GetModuleFileNameA(void *mod, char *buf,
                                            unsigned long size);
#endif

#include "../zcfg.h"

#define SF_W   0x002U
#define SF_R   0x004U
#define SF_C   0x008U
#define SF_Y   0x010U
#define SF_N   0x020U
#define SF_PE  0x040U
#define SF_PMX 0x080U

#define MAX_PATH_BUF  264U
#define STUB_PATH_BUF 280U
#define HDR_BUF_SIZE  0x200U

#define U16(b, off) \
    ((unsigned)((unsigned char)(b)[(off)]) | \
     ((unsigned)((unsigned char)(b)[(off) + 1]) << 8))
#define U32(b, off) \
    ((unsigned long)((unsigned char)(b)[(off)]) | \
     ((unsigned long)((unsigned char)(b)[(off) + 1]) << 8) | \
     ((unsigned long)((unsigned char)(b)[(off) + 2]) << 16) | \
     ((unsigned long)((unsigned char)(b)[(off) + 3]) << 24))
#define PUT_U16(b, off, v) do { \
    (b)[(off)] = (unsigned char)((v) & 0xFFU); \
    (b)[(off) + 1] = (unsigned char)(((v) >> 8) & 0xFFU); \
} while (0)
#define PUT_U32(b, off, v) do { \
    (b)[(off)] = (unsigned char)((v) & 0xFFUL); \
    (b)[(off) + 1] = (unsigned char)(((v) >> 8) & 0xFFUL); \
    (b)[(off) + 2] = (unsigned char)(((v) >> 16) & 0xFFUL); \
    (b)[(off) + 3] = (unsigned char)(((v) >> 24) & 0xFFUL); \
} while (0)

static unsigned char io_buf[16384];
static unsigned char pe_hdr_buf[4096];
static char src_name[MAX_PATH_BUF];
static char dest_name[MAX_PATH_BUF];
static char temp_name[MAX_PATH_BUF];
static char stub_path[STUB_PATH_BUF];
static const char *g_argv0 = NULL;
static unsigned g_flags = 0U;
static int g_in_fd = -1;
static int g_out_fd = -1;
static int g_is_temp = 0;
static int g_rename_started = 0;

static void cleanup_and_exit(int code)
{
    signal(SIGINT, SIG_IGN);
#ifdef SIGBREAK
    signal(SIGBREAK, SIG_IGN);
#endif
    if (g_out_fd >= 0) {
        zf_close(g_out_fd);
        g_out_fd = -1;
    }
    if (temp_name[0] != '\0' && !g_rename_started) {
        zf_unlink(temp_name, NULL);
        temp_name[0] = '\0';
    }
    if (g_in_fd >= 0) {
        zf_close(g_in_fd);
        g_in_fd = -1;
    }
    exit(code);
}

static void on_sigint(int sig)
{
    (void)sig;
    printf("\nTerminated by Control-Break\n");
    cleanup_and_exit(1);
}

static void banner(void)
{
    printf("Zurenava DOS extender bind utility ver.0.54OSE. "
           "(C) 1998-1999, Sergey Belyakov\n"
           "(C) 2026, Viacheslav Komenda\n");
}

static void usage(void)
{
    puts("Usage:");
    puts("  zbind -r [-y][-n] [-pe|-pmx] "
         "<target file> [backup file]");
    puts("     replace stub in the target file and make a "
         "backup copy to backup file");
    puts("     (target name with .bak extension is default)");
    puts("     -n option: don't make backup");
    puts("     -y option: assume yes on all questions"
         "(never prompt for overwrite)");
    puts("  zbind [-c] [-y] [-pe|-pmx] "
         "<old file> <new file>");
    puts("     copy <old file> with new stub to <new file>");
    puts("  zbind -w [-y] [target file]");
    puts("     write zrdx stub to the target file"
         "(zrdx.exe is default)");
    puts("  PE only, with -r or -c:");
    puts("     -pe option: bind stub-pe.exe");
    puts("     -pmx option: bind stub-pmx.exe (DLL loading)");
    puts("     default: stub-pmx.exe for imports or a DLL"
         ", else stub-pe.exe");
    puts("  -h or /? - display this help");
}

static size_t basename_offset(const char *path)
{
    size_t i, last = 0;

    for (i = 0; path[i] != '\0'; i++) {
        if (path[i] == '\\' || path[i] == '/' || path[i] == ':')
            last = i + 1;
    }
    return last;
}

static const char *find_ext_dot(const char *path)
{
    size_t i;
    const char *dot = NULL;

    for (i = basename_offset(path); path[i] != '\0'; i++) {
        if (path[i] == '.')
            dot = path + i;
    }
    return dot;
}

static int copy_path_checked(char *dst, size_t dst_sz,
                             const char *src)
{
    size_t len = strlen(src);

    if (len >= dst_sz)
        return -1;
    memcpy(dst, src, len + 1);
    return 0;
}

static int set_default_ext(char *path, size_t buf_sz,
                           const char *ext)
{
    size_t len, ext_len;

    if (find_ext_dot(path) != NULL)
        return 0;
    len = strlen(path);
    ext_len = strlen(ext);
    if (len + ext_len >= buf_sz)
        return -1;
    memcpy(path + len, ext, ext_len + 1);
    return 0;
}

static int make_bak_name(const char *src, char *dst,
                         size_t dst_sz)
{
    const char *dot = find_ext_dot(src);
    size_t base_len = (dot != NULL) ? (size_t)(dot - src)
                                    : strlen(src);

    if (base_len + 4 >= dst_sz)
        return -1;
    memcpy(dst, src, base_len);
    memcpy(dst + base_len, ".bak", 5);
    return 0;
}

static int make_temp_name(const char *ref_path, char *out,
                          size_t out_sz)
{
    size_t prefix = basename_offset(ref_path);
    static const char tmp_tpl[] = "!z$bind!.tmp";

    if (prefix + sizeof(tmp_tpl) > out_sz)
        return -1;
    if (prefix > 0)
        memcpy(out, ref_path, prefix);
    memcpy(out + prefix, tmp_tpl, sizeof(tmp_tpl));
    return 0;
}

static void build_stub_path(const char *stub_name)
{
    const char *src = NULL;
    size_t prefix = 0, name_len;
#if defined(_WIN32)
    char mod_path[512];
    unsigned long n;

    n = GetModuleFileNameA(NULL, mod_path,
                           (unsigned long)sizeof(mod_path));
    if (n > 0UL && n < (unsigned long)sizeof(mod_path)) {
        mod_path[n] = '\0';
        src = mod_path;
    }
#endif
    if (src == NULL && g_argv0 != NULL)
        src = g_argv0;
    if (src != NULL) {
        prefix = basename_offset(src);
        if (prefix >= sizeof(stub_path))
            prefix = 0;
    }
    name_len = strlen(stub_name);
    if (prefix + name_len >= sizeof(stub_path)) {
        printf("Stub path too long\n");
        cleanup_and_exit(1);
    }
    if (prefix > 0)
        memcpy(stub_path, src, prefix);
    memcpy(stub_path + prefix, stub_name, name_len + 1);
}

static void check_overwrite(const char *path)
{
    int fd, dos_err, ch;

    fd = zf_open(path, 1, &dos_err);
    if (fd < 0) {
        if (dos_err == 2)
            return;
        printf("File \"%s\" is not accessable.\n", path);
        exit(1);
    }
    zf_close(fd);
    if (g_flags & SF_Y)
        return;
    printf("File \"%s\" already exist, do you want to "
           "overwrite it?(y/n)",
           path);
    fflush(stdout);
    for (;;) {
        ch = READ_KEY();
        if (ch == 'n' || ch == 'N' || ch == 0x1B || ch == EOF) {
            printf("\nTerminated by user answer\n");
            exit(1);
        }
        if (ch == 'y' || ch == 'Y') {
            printf("Yes\n");
            return;
        }
    }
}

static int parse_args(int argc, char *argv[],
                      const char *files[2],
                      int *file_count)
{
    int i, count = 0;
    const char *p;
    char ch;
    unsigned bit;

    files[0] = NULL;
    files[1] = NULL;
    for (i = 1; i < argc; i++) {
        if (argv[i][0] == '-' || argv[i][0] == '/') {
            p = argv[i] + 1;
            if (*p == '\0')
                return -1;
            while (*p != '\0') {
                if (*p == '-' || *p == '/') {
                    p++;
                    if (*p == '\0')
                        return -1;
                    continue;
                }
                ch = (char)tolower((unsigned char)*p);
                if (ch == 'h' || ch == '?') {
                    usage();
                    exit(0);
                }
                if (ch == 'p') {
                    if (tolower((unsigned char)p[1]) == 'e') {
                        bit = SF_PE;
                        p += 2;
                    } else if (tolower((unsigned char)p[1]) ==
                               'm' &&
                               tolower((unsigned char)p[2]) ==
                               'x') {
                        bit = SF_PMX;
                        p += 3;
                    } else {
                        return -1;
                    }
                } else {
                    switch (ch) {
                    case 'w':
                        bit = SF_W;
                        break;
                    case 'r':
                        bit = SF_R;
                        break;
                    case 'c':
                        bit = SF_C;
                        break;
                    case 'y':
                        bit = SF_Y;
                        break;
                    case 'n':
                        bit = SF_N;
                        break;
                    default:
                        return -1;
                    }
                    p++;
                }
                if (g_flags & bit)
                    return -1;
                g_flags |= bit;
            }
        } else {
            if (count >= 2)
                return -1;
            files[count++] = argv[i];
        }
    }
    *file_count = count;
    return 0;
}

static void report_write_err(int partial)
{
    const char *suffix = partial ? ", disk full ?" : "";

    if (g_is_temp)
        printf("Can't write temporary file%s\n", suffix);
    else
        printf("Can't write file \"%s\"%s\n", dest_name, suffix);
    cleanup_and_exit(1);
}

static unsigned long write_stub_file(int out_fd,
                                     const char *stub_name)
{
    int stub_fd;
    unsigned nread, nwritten;
    unsigned long total = 0UL;

    build_stub_path(stub_name);
    stub_fd = zf_open(stub_path, 0, NULL);
    if (stub_fd < 0) {
        printf("Can't open file \"%s\"\n", stub_path);
        cleanup_and_exit(1);
    }
    for (;;) {
        nread = zf_read(stub_fd, io_buf,
                        (unsigned)sizeof(io_buf));
        if (nread == (unsigned)-1) {
            zf_close(stub_fd);
            printf("Can't read file \"%s\"\n", stub_path);
            cleanup_and_exit(1);
        }
        if (nread == 0U)
            break;
        if (total == 0UL) {
            if (nread < 2U || io_buf[0] != 'M' ||
                    io_buf[1] != 'Z') {
                zf_close(stub_fd);
                printf("Invalid stub file \"%s\"\n", stub_path);
                cleanup_and_exit(1);
            }
        }
        total += (unsigned long)nread;
        nwritten = zf_write(out_fd, io_buf, nread);
        if (nwritten != nread) {
            zf_close(stub_fd);
            report_write_err(nwritten != (unsigned)-1);
        }
    }
    zf_close(stub_fd);
    if (total == 0UL || (total & 0x1FFUL) != 0UL) {
        printf("Invalid stub file \"%s\"\n", stub_path);
        cleanup_and_exit(1);
    }
    return total;
}

static void copy_payload(long start_pos, long end_pos,
                         int le_fixup, unsigned long le_delta)
{
    long remain;
    unsigned chunk, nread, nwritten;
    int first = 1;
    unsigned long val;

    if (start_pos < 0L || end_pos < start_pos ||
            zf_seek(g_in_fd, start_pos, 0) < 0L) {
        printf("Can't read file \"%s\"\n", src_name);
        cleanup_and_exit(1);
    }
    remain = end_pos - start_pos;
    while (remain > 0L) {
        chunk = (remain > (long)sizeof(io_buf)) ?
                (unsigned)sizeof(io_buf) : (unsigned)remain;
        nread = zf_read(g_in_fd, io_buf, chunk);
        if (nread == (unsigned)-1 || nread == 0U) {
            printf("Can't read file \"%s\"\n", src_name);
            cleanup_and_exit(1);
        }
        if (first && le_fixup) {
            if (nread < 0x84U) {
                printf("Bad or unsupported header in \"%s\"\n",
                       src_name);
                cleanup_and_exit(1);
            }
            val = U32(io_buf, 0x80) + le_delta;
            PUT_U32(io_buf, 0x80, val);
        }
        nwritten = zf_write(g_out_fd, io_buf, nread);
        if (nwritten != nread)
            report_write_err(nwritten != (unsigned)-1);
        remain -= (long)nread;
        first = 0;
    }
}

static const char *pick_pe_stub(const unsigned char *hdr,
                                unsigned count)
{
    int needs_pmx = 0;

    if (g_flags & SF_PMX)
        return "stub-pmx.exe";
    if (count >= 136U) {
        if ((hdr[23] & 0x20U) != 0U) {
            needs_pmx = 1;
        } else if (U32(hdr, 116) >= 2UL &&
                   (U32(hdr, 128) != 0UL ||
                    U32(hdr, 132) != 0UL)) {
            needs_pmx = 1;
        }
    }
    if (needs_pmx) {
        if (g_flags & SF_PE) {
            printf("\"%s\" needs stub-pmx.exe\n", src_name);
            cleanup_and_exit(1);
        }
        return "stub-pmx.exe";
    }
    return "stub-pe.exe";
}

static void reject_pe_flags(void)
{
    if (g_flags & (SF_PE | SF_PMX)) {
        printf("The stub does not match the format of \"%s\"\n",
               src_name);
        cleanup_and_exit(1);
    }
}

static int is_pow2_ul(unsigned long x)
{
    return x != 0UL && (x & (x - 1UL)) == 0UL;
}

static unsigned long align_up_ul(unsigned long v,
                                 unsigned long a)
{
    unsigned long rem;

    if (a == 0UL)
        return 0UL;
    rem = v % a;
    if (rem == 0UL)
        return v;
    if (v > 0xFFFFFFFFUL - (a - rem))
        return 0UL;
    return v + (a - rem);
}

static int try_bind_pe_split(const char *stub_name,
                             long inner_base,
                             unsigned long pe_off,
                             long payload_end)
{
    unsigned char stub_hdr[HDR_BUF_SIZE];
    unsigned char d_buf[4];
    int stub_fd = -1;
    long stub_fsize, delta, dbg_pos;
    unsigned nread, pe_nread, want, chunk, nwritten;
    unsigned s_r, s_n, s_hsize, mach, nsec, opt_sz, flags;
    unsigned magic, i, so;
    unsigned long stub_img_len, stub_hdr_len, inner_len;
    unsigned long pe_hdr_len;
    unsigned long sect_align, file_align, sz_img, old_sz_hdr;
    unsigned long ndirs;
    unsigned long first_va, old_raw_base, vsz, va, rsz, rptr;
    unsigned long eff_vsz;
    unsigned long new_pe_off, new_sz_hdr, stub_body_len;
    unsigned long stub_slot;
    unsigned long new_raw_base, tail_len, mz_img_end, sym_ptr;
    unsigned long dbg_out_off, dbg_count, dbg_rva, dbg_sz;
    unsigned long rem_ul, k, dp;
    int have_raw = 0;

    build_stub_path(stub_name);
    stub_fd = zf_open(stub_path, 0, NULL);
    if (stub_fd < 0) {
        printf("Can't open file \"%s\"\n", stub_path);
        cleanup_and_exit(1);
    }
    stub_fsize = zf_seek(stub_fd, 0L, 2);
    if (stub_fsize <= 0L || (stub_fsize & 0x1FFL) != 0L) {
        zf_close(stub_fd);
        printf("Invalid stub file \"%s\"\n", stub_path);
        cleanup_and_exit(1);
    }
    if (zf_seek(stub_fd, 0L, 0) < 0L) {
        zf_close(stub_fd);
        printf("Can't read file \"%s\"\n", stub_path);
        cleanup_and_exit(1);
    }
    want = (stub_fsize > (long)sizeof(stub_hdr)) ?
           (unsigned)sizeof(stub_hdr) : (unsigned)stub_fsize;
    nread = zf_read(stub_fd, stub_hdr, want);
    if (nread == (unsigned)-1) {
        zf_close(stub_fd);
        printf("Can't read file \"%s\"\n", stub_path);
        cleanup_and_exit(1);
    }
    if (nread < 0x40U || stub_hdr[0] != 'M' ||
            stub_hdr[1] != 'Z')
        goto bad_stub;
    s_r = U16(stub_hdr, 2);
    s_n = U16(stub_hdr, 4);
    s_hsize = U16(stub_hdr, 8);
    if (s_n == 0U || s_r > 512U)
        goto bad_stub;
    stub_img_len = (unsigned long)s_n * 512UL -
                   ((unsigned long)(512U - s_r) & 0x1FFUL);
    stub_hdr_len = (unsigned long)s_hsize * 16UL;
    if (U16(stub_hdr, 24) != 0x40U || stub_hdr_len < 0x40UL ||
            stub_hdr_len > 0x200UL ||
            stub_hdr_len > (unsigned long)nread ||
            stub_img_len <= stub_hdr_len ||
            stub_img_len > (unsigned long)stub_fsize)
        goto bad_stub;

    if (inner_base < 0L || payload_end <= inner_base) {
        zf_close(stub_fd);
        return -1;
    }
    inner_len = (unsigned long)(payload_end - inner_base);
    if (pe_off < 0x40UL || pe_off > inner_len ||
            inner_len - pe_off < 120UL) {
        zf_close(stub_fd);
        return -1;
    }
    if (zf_seek(g_in_fd, inner_base + (long)pe_off, 0) < 0L) {
        zf_close(stub_fd);
        printf("Can't read file \"%s\"\n", src_name);
        cleanup_and_exit(1);
    }
    want = (inner_len - pe_off >
            (unsigned long)sizeof(pe_hdr_buf)) ?
           (unsigned)sizeof(pe_hdr_buf) :
           (unsigned)(inner_len - pe_off);
    pe_nread = zf_read(g_in_fd, pe_hdr_buf, want);
    if (pe_nread == (unsigned)-1) {
        zf_close(stub_fd);
        printf("Can't read file \"%s\"\n", src_name);
        cleanup_and_exit(1);
    }
    if (pe_nread < 120U ||
            memcmp(pe_hdr_buf, "PE\0\0", 4) != 0) {
        zf_close(stub_fd);
        return -1;
    }

    mach = U16(pe_hdr_buf, 4);
    nsec = U16(pe_hdr_buf, 6);
    opt_sz = U16(pe_hdr_buf, 20);
    flags = U16(pe_hdr_buf, 22);
    if (mach != 0x014CU || nsec < 1U || opt_sz < 96U ||
            (flags & 0x0002U) == 0U || (flags & 0x2000U) != 0U) {
        zf_close(stub_fd);
        return -1;
    }
    pe_hdr_len = 24UL + (unsigned long)opt_sz +
                 (unsigned long)nsec * 40UL;
    if (pe_hdr_len > inner_len - pe_off) {
        zf_close(stub_fd);
        return -1;
    }
    if (nsec > 96U ||
            pe_hdr_len > (unsigned long)sizeof(pe_hdr_buf))
        goto cant_split;
    if (pe_hdr_len > (unsigned long)pe_nread) {
        zf_close(stub_fd);
        return -1;
    }
    magic = U16(pe_hdr_buf, 24);
    sect_align = U32(pe_hdr_buf, 24 + 32);
    file_align = U32(pe_hdr_buf, 24 + 36);
    sz_img = U32(pe_hdr_buf, 24 + 56);
    old_sz_hdr = U32(pe_hdr_buf, 24 + 60);
    ndirs = U32(pe_hdr_buf, 24 + 92);
    if (magic != 0x010BU ||
            !is_pow2_ul(sect_align) || !is_pow2_ul(file_align) ||
            file_align < 0x200UL || file_align > 0x10000UL ||
            sect_align < file_align ||
            old_sz_hdr < pe_off + pe_hdr_len ||
            sz_img < old_sz_hdr ||
            ndirs > ((unsigned long)opt_sz - 96UL) / 8UL) {
        zf_close(stub_fd);
        return -1;
    }

    first_va = sz_img;
    old_raw_base = 0UL;
    for (i = 0U; i < nsec; i++) {
        so = 24U + opt_sz + i * 40U;
        vsz = U32(pe_hdr_buf, so + 8);
        va = U32(pe_hdr_buf, so + 12);
        rsz = U32(pe_hdr_buf, so + 16);
        rptr = U32(pe_hdr_buf, so + 20);
        if (va < old_sz_hdr || va >= sz_img) {
            zf_close(stub_fd);
            return -1;
        }
        eff_vsz = (vsz >= rsz) ? vsz : rsz;
        if (eff_vsz > sz_img - va) {
            zf_close(stub_fd);
            return -1;
        }
        if (va < first_va)
            first_va = va;
        if (rsz != 0UL && rptr == 0UL) {
            zf_close(stub_fd);
            return -1;
        }
        if (rsz != 0UL) {
            if (rptr < old_sz_hdr || rptr > inner_len ||
                    rsz > inner_len - rptr) {
                zf_close(stub_fd);
                return -1;
            }
            if (!have_raw || rptr < old_raw_base) {
                old_raw_base = rptr;
                have_raw = 1;
            }
        }
    }
    if (!have_raw) {
        if (old_sz_hdr > inner_len) {
            zf_close(stub_fd);
            return -1;
        }
        old_raw_base = old_sz_hdr;
    }
    if (old_sz_hdr > first_va) {
        zf_close(stub_fd);
        return -1;
    }

    new_pe_off = (pe_off >= stub_hdr_len &&
                  (pe_off & 7UL) == 0UL) ?
                 pe_off : align_up_ul(stub_hdr_len, 16UL);
    if (old_sz_hdr >= new_pe_off + pe_hdr_len &&
            (old_sz_hdr & (file_align - 1UL)) == 0UL &&
            old_sz_hdr <= first_va) {
        new_sz_hdr = old_sz_hdr;
    } else {
        new_sz_hdr = align_up_ul(new_pe_off + pe_hdr_len,
                                 file_align);
    }
    if (new_sz_hdr == 0UL || new_sz_hdr > first_va) {
        new_pe_off = align_up_ul(stub_hdr_len, 8UL);
        new_sz_hdr = align_up_ul(new_pe_off + pe_hdr_len,
                                 file_align);
    }
    if (new_sz_hdr == 0UL || new_sz_hdr > first_va ||
            (new_sz_hdr & 15UL) != 0UL ||
            (new_sz_hdr >> 4) > 0xFFFFUL ||
            new_sz_hdr > (unsigned long)sizeof(io_buf))
        goto cant_split;

    stub_body_len = stub_img_len - stub_hdr_len;
    stub_slot = align_up_ul(stub_body_len, file_align);
    if (stub_slot == 0UL || stub_slot > 0x7FFFFFE0UL ||
            new_sz_hdr > 0x7FFFFFE0UL - stub_slot)
        goto cant_split;
    new_raw_base = new_sz_hdr + stub_slot;
    tail_len = inner_len - old_raw_base;
    if (new_raw_base > 0x7FFFFFE0UL ||
            tail_len > 0x7FFFFFE0UL - new_raw_base)
        goto cant_split;
    mz_img_end = new_sz_hdr + stub_body_len;
    if (((mz_img_end + 511UL) / 512UL) > 0xFFFFUL)
        goto cant_split;
    delta = (long)new_raw_base - (long)old_raw_base;
    sym_ptr = U32(pe_hdr_buf, 12);

    PUT_U32(pe_hdr_buf, 24 + 60, new_sz_hdr);
    PUT_U32(pe_hdr_buf, 24 + 64, 0UL);
    if (sym_ptr != 0UL) {
        if (sym_ptr >= old_raw_base && sym_ptr < inner_len) {
            PUT_U32(pe_hdr_buf, 12,
                    (unsigned long)((long)sym_ptr + delta));
        } else {
            PUT_U32(pe_hdr_buf, 12, 0UL);
            PUT_U32(pe_hdr_buf, 16, 0UL);
        }
    }
    if (ndirs > 4UL) {
        PUT_U32(pe_hdr_buf, 24 + 96 + 32, 0UL);
        PUT_U32(pe_hdr_buf, 24 + 96 + 36, 0UL);
    }

    dbg_out_off = 0UL;
    dbg_count = 0UL;
    if (ndirs > 6UL) {
        dbg_rva = U32(pe_hdr_buf, 24 + 96 + 48);
        dbg_sz = U32(pe_hdr_buf, 24 + 96 + 52);
        if (dbg_rva != 0UL && dbg_sz >= 28UL) {
            for (i = 0U; i < nsec; i++) {
                so = 24U + opt_sz + i * 40U;
                va = U32(pe_hdr_buf, so + 12);
                rsz = U32(pe_hdr_buf, so + 16);
                rptr = U32(pe_hdr_buf, so + 20);
                if (rptr >= old_raw_base && va <= dbg_rva &&
                        dbg_sz <= rsz &&
                        (dbg_rva - va) <= rsz - dbg_sz) {
                    dbg_out_off =
                        (unsigned long)((long)rptr + delta) +
                        (dbg_rva - va);
                    dbg_count = dbg_sz / 28UL;
                    break;
                }
            }
        }
    }

    for (i = 0U; i < nsec; i++) {
        so = 24U + opt_sz + i * 40U;
        rsz = U32(pe_hdr_buf, so + 16);
        rptr = U32(pe_hdr_buf, so + 20);
        if (rsz != 0UL) {
            PUT_U32(pe_hdr_buf, so + 20,
                    (unsigned long)((long)rptr + delta));
        } else if (rptr >= old_raw_base && rptr <= inner_len) {
            PUT_U32(pe_hdr_buf, so + 20,
                    (unsigned long)((long)rptr + delta));
        } else {
            PUT_U32(pe_hdr_buf, so + 20, 0UL);
        }
    }

    memset(io_buf, 0, (unsigned)new_sz_hdr);
    memcpy(io_buf, stub_hdr, (unsigned)stub_hdr_len);
    PUT_U16(io_buf, 2, (unsigned)(mz_img_end % 512UL));
    PUT_U16(io_buf, 4, (unsigned)((mz_img_end + 511UL) / 512UL));
    PUT_U16(io_buf, 8, (unsigned)(new_sz_hdr >> 4));
    PUT_U32(io_buf, 0x3C, new_pe_off);
    memcpy(io_buf + (unsigned)new_pe_off, pe_hdr_buf,
           (unsigned)pe_hdr_len);
    nwritten = zf_write(g_out_fd, io_buf, (unsigned)new_sz_hdr);
    if (nwritten != (unsigned)new_sz_hdr) {
        zf_close(stub_fd);
        report_write_err(nwritten != (unsigned)-1);
    }

    if (zf_seek(stub_fd, (long)stub_hdr_len, 0) < 0L) {
        zf_close(stub_fd);
        printf("Can't read file \"%s\"\n", stub_path);
        cleanup_and_exit(1);
    }
    rem_ul = stub_body_len;
    while (rem_ul > 0UL) {
        chunk = (rem_ul > (unsigned long)sizeof(io_buf)) ?
                (unsigned)sizeof(io_buf) : (unsigned)rem_ul;
        nread = zf_read(stub_fd, io_buf, chunk);
        if (nread == (unsigned)-1 || nread == 0U) {
            zf_close(stub_fd);
            printf("Can't read file \"%s\"\n", stub_path);
            cleanup_and_exit(1);
        }
        nwritten = zf_write(g_out_fd, io_buf, nread);
        if (nwritten != nread) {
            zf_close(stub_fd);
            report_write_err(nwritten != (unsigned)-1);
        }
        rem_ul -= (unsigned long)nread;
    }
    rem_ul = stub_slot - stub_body_len;
    if (rem_ul > 0UL) {
        chunk = (rem_ul > (unsigned long)sizeof(io_buf)) ?
                (unsigned)sizeof(io_buf) : (unsigned)rem_ul;
        memset(io_buf, 0, chunk);
        while (rem_ul > 0UL) {
            chunk = (rem_ul > (unsigned long)sizeof(io_buf)) ?
                    (unsigned)sizeof(io_buf) : (unsigned)rem_ul;
            nwritten = zf_write(g_out_fd, io_buf, chunk);
            if (nwritten != chunk) {
                zf_close(stub_fd);
                report_write_err(nwritten != (unsigned)-1);
            }
            rem_ul -= (unsigned long)chunk;
        }
    }
    zf_close(stub_fd);

    if (payload_end > inner_base + (long)old_raw_base)
        copy_payload(inner_base + (long)old_raw_base,
                     payload_end, 0, 0UL);

    if (dbg_count > 0UL && delta != 0L) {
        for (k = 0UL; k < dbg_count; k++) {
            dbg_pos = (long)(dbg_out_off + k * 28UL + 24UL);
            if (zf_seek(g_out_fd, dbg_pos, 0) < 0L ||
                    zf_read(g_out_fd, d_buf, 4U) != 4U)
                report_write_err(0);
            dp = U32(d_buf, 0);
            if (dp >= old_raw_base && dp <= inner_len) {
                PUT_U32(d_buf, 0,
                        (unsigned long)((long)dp + delta));
                if (zf_seek(g_out_fd, dbg_pos, 0) < 0L)
                    report_write_err(0);
                nwritten = zf_write(g_out_fd, d_buf, 4U);
                if (nwritten != 4U)
                    report_write_err(nwritten != (unsigned)-1);
            }
        }
        if (zf_seek(g_out_fd, 0L, 2) < 0L)
            report_write_err(0);
    }

    return 0;

bad_stub:
    zf_close(stub_fd);
    printf("Invalid stub file \"%s\"\n", stub_path);
    cleanup_and_exit(1);
    return -1;

cant_split:
    zf_close(stub_fd);
    printf("Can't build dual Win32/DOS PE header for \"%s\"\n",
           src_name);
    cleanup_and_exit(1);
    return -1;
}

static void bind_file(long payload_end)
{
    unsigned char hdr[HDR_BUF_SIZE];
    long pos = 0L, le_pos = 0L, rem;
    unsigned long prev_msize = 0UL, msize = 0UL;
    unsigned long le_prev_msize = 0UL;
    unsigned long stub_size;
    unsigned count, want;
    int le_found = 0;
    const char *stub_name;

    for (;;) {
        if (pos >= payload_end) {
            count = 0U;
        } else {
            if (zf_seek(g_in_fd, pos, 0) < 0L) {
                printf("Can't read file \"%s\"\n", src_name);
                cleanup_and_exit(1);
            }
            rem = payload_end - pos;
            want = (rem > (long)sizeof(hdr)) ?
                   (unsigned)sizeof(hdr) : (unsigned)rem;
            count = zf_read(g_in_fd, hdr, want);
            if (count == (unsigned)-1) {
                printf("Can't read file \"%s\"\n", src_name);
                cleanup_and_exit(1);
            }
        }
        if (count < 0x0EU)
            goto bad_header;

        if (hdr[0] == 'M' && hdr[1] == 'Z') {
            if (count < 0x1CU || U16(hdr, 4) == 0U ||
                    U16(hdr, 2) > 512U)
                goto bad_header;
            msize = (unsigned long)U16(hdr, 4) * 512UL -
                    ((unsigned long)(512U - U16(hdr, 2)) &
                     0x1FFUL);
            if (U16(hdr, 24) == 0x40U) {
                if (count < 0x40U)
                    goto bad_header;
                if (U32(hdr, 0x3C) != 0UL)
                    msize = U32(hdr, 0x3C);
            }
        } else if (hdr[0] == 'B' && hdr[1] == 'W') {
            if (count < 36U)
                goto bad_header;
            msize = U32(hdr, 32);
            if ((unsigned long)pos + msize != U32(hdr, 28))
                goto bad_header;
        } else if (hdr[0] == 'L' && hdr[1] == 'E') {
            if (count < 0x84U)
                goto bad_header;
            if (U32(hdr, 0x28) != 0x1000UL)
                goto bad_header;
            msize = (U32(hdr, 0x14) << 12) + U32(hdr, 0x80) -
                    ((unsigned long)((0U - U16(hdr, 0x2C)) &
                                     0xFFFU)) -
                    prev_msize;
            if (!le_found) {
                le_found = 1;
                le_pos = pos;
                le_prev_msize = prev_msize;
            }
        } else if (memcmp(hdr, "PMW1", 4) == 0) {
            if (count < 0x50U)
                goto bad_header;
            msize = U32(hdr, 0x20) + U32(hdr, 0x2C) +
                    U32(hdr, 0x44) + U32(hdr, 0x4C);
        } else if (memcmp(hdr, "PE\0\0", 4) == 0) {
            stub_name = pick_pe_stub(hdr, count);
            if (try_bind_pe_split(stub_name,
                                  pos - (long)prev_msize,
                                  prev_msize,
                                  payload_end) != 0) {
                write_stub_file(g_out_fd, stub_name);
                copy_payload(pos - (long)prev_msize, payload_end,
                             0, 0UL);
            }
            return;
        } else if (memcmp(hdr, "RDOFF2", 6) == 0) {
            reject_pe_flags();
            write_stub_file(g_out_fd, "stub-rdf.exe");
            copy_payload(pos, payload_end, 0, 0UL);
            return;
        } else {
            goto bad_header;
        }

        if (msize == 0UL || msize > 0x7FFFFFFFUL ||
                (unsigned long)pos + msize > 0x7FFFFFFFUL)
            goto bad_header;
        prev_msize = msize;
        pos += (long)msize;
    }

bad_header:
    if (le_found) {
        reject_pe_flags();
        if (payload_end - le_pos < 0x84L) {
            printf("Bad or unsupported header in \"%s\"\n",
                   src_name);
            cleanup_and_exit(1);
        }
        stub_size = write_stub_file(g_out_fd, "stub-le.exe");
        copy_payload(le_pos, payload_end, 1,
                     stub_size - le_prev_msize);
        return;
    }
    printf("Bad or unsupported header in \"%s\"\n", src_name);
    cleanup_and_exit(1);
}

static void remove_file(const char *path)
{
    int dos_err = 0;

    if (zf_unlink(path, &dos_err) != 0 && dos_err != 2) {
        printf("Can't delete file \"%s\"\n", path);
        cleanup_and_exit(1);
    }
}

static void rename_file(const char *oldp, const char *newp,
                        int is_temp)
{
    if (zf_rename(oldp, newp) != 0) {
        if (is_temp)
            printf("Can't rename temporary file to \"%s\"\n",
                   newp);
        else
            printf("Can't rename \"%s\" to \"%s\"\n", oldp,
                   newp);
        cleanup_and_exit(1);
    }
}

int main(int argc, char *argv[])
{
    struct zcfg cfg;
    const char *files[2];
    const char *temp_base;
    int file_count = 0;
    long payload_end = 0L, end_pos;

    g_argv0 = (argc > 0) ? argv[0] : NULL;
    banner();
    if (argc < 2) {
        usage();
        return 1;
    }
    if (parse_args(argc, argv, files, &file_count) != 0 ||
            (g_flags & (SF_PE | SF_PMX)) == (SF_PE | SF_PMX)) {
        usage();
        return 1;
    }

    if (g_flags & SF_W) {
        if ((g_flags & (SF_C | SF_R | SF_N | SF_PE | SF_PMX)) ||
                file_count > 1) {
            usage();
            return 1;
        }
        if (file_count == 0) {
            strcpy(dest_name, "zrdx.exe");
        } else if (copy_path_checked(dest_name,
                                     sizeof(dest_name),
                                     files[0]) != 0 ||
                   set_default_ext(dest_name, sizeof(dest_name),
                                   ".exe") != 0) {
            printf("Path too long\n");
            return 1;
        }
        check_overwrite(dest_name);
        g_out_fd = zf_create(dest_name);
        if (g_out_fd < 0) {
            printf("Can't create file \"%s\"\n", dest_name);
            return 1;
        }
        strcpy(temp_name, dest_name);
        write_stub_file(g_out_fd, "stub-le.exe");
        temp_name[0] = '\0';
        if (zf_close(g_out_fd) != 0) {
            g_out_fd = -1;
            zf_unlink(dest_name, NULL);
            report_write_err(0);
        }
        g_out_fd = -1;
        return 0;
    }

    if (file_count == 0 ||
            copy_path_checked(src_name, sizeof(src_name),
                              files[0]) != 0 ||
            set_default_ext(src_name, sizeof(src_name),
                            ".exe") != 0) {
        usage();
        return 1;
    }

    if (g_flags & SF_R) {
        if (g_flags & SF_C) {
            usage();
            return 1;
        }
        if (file_count < 2) {
            if (!(g_flags & SF_N) &&
                    make_bak_name(src_name, dest_name,
                                  sizeof(dest_name)) != 0) {
                printf("Path too long\n");
                return 1;
            }
        } else {
            if (g_flags & SF_N) {
                usage();
                return 1;
            }
            if (copy_path_checked(dest_name, sizeof(dest_name),
                                  files[1]) != 0 ||
                    set_default_ext(dest_name, sizeof(dest_name),
                                    ".bak") != 0) {
                printf("Path too long\n");
                return 1;
            }
        }
        temp_base = src_name;
        if (!(g_flags & SF_N))
            check_overwrite(dest_name);
    } else {
        if (file_count < 2 || (g_flags & SF_N)) {
            usage();
            return 1;
        }
        if (copy_path_checked(dest_name, sizeof(dest_name),
                              files[1]) != 0 ||
                set_default_ext(dest_name, sizeof(dest_name),
                                ".exe") != 0) {
            printf("Path too long\n");
            return 1;
        }
        temp_base = dest_name;
        check_overwrite(dest_name);
    }

    g_in_fd = zf_open(src_name, 0, NULL);
    if (g_in_fd < 0) {
        printf("Can't open file \"%s\"\n", src_name);
        return 1;
    }
    if (zcfg_read(g_in_fd, &cfg, &payload_end, NULL) != 0) {
        zf_close(g_in_fd);
        g_in_fd = -1;
        printf("Bad or unsupported header in \"%s\"\n",
               src_name);
        return 1;
    }

    if (make_temp_name(temp_base, temp_name,
                       sizeof(temp_name)) != 0) {
        zf_close(g_in_fd);
        g_in_fd = -1;
        printf("Path too long\n");
        return 1;
    }
    signal(SIGINT, on_sigint);
#ifdef SIGBREAK
    signal(SIGBREAK, on_sigint);
#endif
    g_is_temp = 1;
    g_out_fd = zf_create(temp_name);
    if (g_out_fd < 0) {
        temp_name[0] = '\0';
        printf("Can't create temporary file\n");
        cleanup_and_exit(1);
    }

    bind_file(payload_end);

    end_pos = zf_seek(g_out_fd, 0L, 2);
    if (end_pos < 0L || zcfg_write(g_out_fd, &cfg, end_pos) != 0)
        report_write_err(0);
    if (zf_close(g_out_fd) != 0) {
        g_out_fd = -1;
        report_write_err(0);
    }
    g_out_fd = -1;
    g_rename_started = 1;
    zf_close(g_in_fd);
    g_in_fd = -1;

    if (!(g_flags & SF_R)) {
        remove_file(dest_name);
        rename_file(temp_name, dest_name, 1);
    } else {
        if (!(g_flags & SF_N)) {
            remove_file(dest_name);
            rename_file(src_name, dest_name, 0);
        } else {
            remove_file(src_name);
        }
        rename_file(temp_name, src_name, 1);
    }
    printf("Binding complete\n");
    return 0;
}
