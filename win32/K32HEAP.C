/*
 * This file is part of the ZRDX OSE project
 * (C) 2026, Viacheslav Komenda
 *
 * KERNEL32.DLL: heaps and the Global/Local memory calls. A heap
 * is a list of segments (DPMI blocks); blocks have a 16 byte
 * header and are split and merged on demand. All segments are
 * released when the DLL detaches. Moveable Global/Local memory
 * is fixed: the handle is the address.
 */
#include "W32.H"

#define HDR 16UL
#define MIN_BLOCK 32UL
#define SEG_MIN 65536UL
#define MAGIC_USED 0xA110C8EDUL
#define MAGIC_FREE 0xF4EEF4EEUL
#define HEAP_ZERO 8UL
#define REALLOC_IN_PLACE 0x10UL

typedef struct Seg {
    struct Seg *next;
    DWORD size;
    DWORD handle;
    DWORD pad;
} Seg;

typedef struct Block {
    DWORD size;
    DWORD magic;
    /* previous physical block in the same Seg, or NULL */
    struct Block *prev;
    Seg *seg;           /* owning Seg */
} Block;

typedef struct FreeLinks {
    Block *prev;
    Block *next;
} FreeLinks;

typedef struct Heap {
    struct Heap *next;
    Seg *segs;
    DWORD flags;
    Block *freelist;
} Heap;

static Heap *heaps;
static Heap *process;

static Block *first(Seg *s)
{
    return (Block *)((char *)s + sizeof(Seg));
}

static Block *after(Block *b)
{
    return (Block *)((char *)b + b->size);
}

static int inseg(Seg *s, void *p)
{
    return (char *)p >= (char *)first(s) &&
           (char *)p < (char *)s + s->size;
}

static Heap *valid(HANDLE h)
{
    Heap *p;

    for (p = heaps; p; p = p->next)
        if (p == (Heap *)h)
            return p;
    w32_seterr(ERROR_INVALID_HANDLE);
    return NULL;
}

static FreeLinks *fl(Block *b)
{
    return (FreeLinks *)((char *)b + HDR);
}

static void free_insert(Heap *h, Block *b)
{
    FreeLinks *f = fl(b);

    f->prev = NULL;
    f->next = h->freelist;
    if (h->freelist)
        fl(h->freelist)->prev = b;
    h->freelist = b;
}

static void free_remove(Heap *h, Block *b)
{
    FreeLinks *f = fl(b);

    if (f->prev)
        fl(f->prev)->next = f->next;
    else
        h->freelist = f->next;
    if (f->next)
        fl(f->next)->prev = f->prev;
    f->prev = NULL;
    f->next = NULL;
}

/* new segment with room for need bytes of blocks */
static Seg *newseg(Heap *h, DWORD need)
{
    Seg *s;
    Block *b;
    DWORD total, handle;

    total = need + sizeof(Seg) + (h->segs == NULL ? sizeof(
                                      Heap) : 0);
    if (total < SEG_MIN)
        total = SEG_MIN;
    total = (total + 4095) & ~4095UL;
    s = w32_pages(total, &handle);
    if (s == NULL)
        return NULL;
    s->size = total;
    s->handle = handle;
    s->next = h->segs;
    h->segs = s;
    b = first(s);
    if (s->next == NULL)
        b = (Block *)((char *)b + sizeof(Heap));
    b->size = (DWORD)((char *)s + total - (char *)b);
    b->magic = MAGIC_FREE;
    b->prev = NULL;
    b->seg = s;
    return s;
}

/*
 * coalesces free block b (not in freelist) with neighbours
 * and inserts it
 */
static void coalesce(Heap *h, Seg *s, Block *b)
{
    Block *n, *nn, *p;
    char *end = (char *)s + s->size;

    for (n = after(b); (char *)n < end && n->magic == MAGIC_FREE;
            n = after(b)) {
        free_remove(h, n);
        b->size += n->size;
        nn = after(b);
        if ((char *)nn < end)
            nn->prev = b;
    }
    if (b->prev != NULL && b->prev->magic == MAGIC_FREE) {
        p = b->prev;
        free_remove(h, p);
        p->size += b->size;
        nn = after(p);
        if ((char *)nn < end)
            nn->prev = p;
        b = p;
    }
    free_insert(h, b);
}

static void *take(Heap *h, Block *b, DWORD need, DWORD zero)
{
    DWORD rest = b->size - need;
    char *u;

    free_remove(h, b);
    if (rest >= HDR + MIN_BLOCK) {
        Block *r = (Block *)((char *)b + need);
        Block *nn;

        r->size = rest;
        r->magic = MAGIC_FREE;
        r->prev = b;
        r->seg = b->seg;
        b->size = need;
        nn = after(r);
        if ((char *)nn < (char *)b->seg + b->seg->size)
            nn->prev = r;
        free_insert(h, r);
    }
    b->magic = MAGIC_USED;
    u = (char *)b + HDR;
    if (zero)
        w32_zero(u, b->size - HDR);
    return u;
}

static void *halloc(Heap *h, DWORD size, DWORD zero)
{
    Seg *s;
    Block *b;
    DWORD need;

    if (size > 0x7FFFF000UL) {
        w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
        return NULL;
    }
    need = ((size + 15) & ~15UL) + HDR;
    if (need < HDR + MIN_BLOCK)
        need = HDR + MIN_BLOCK;
    for (b = h->freelist; b; b = fl(b)->next)
        if (b->size >= need)
            return take(h, b, need, zero);
    s = newseg(h, need);
    if (s == NULL) {
        w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
        return NULL;
    }
    b = first(s);
    if (s->next == NULL)
        b = (Block *)((char *)b + sizeof(Heap));
    free_insert(h, b);
    return take(h, b, need, zero);
}

/* the used block of user pointer p in heap h, or NULL */
static Block *lookup(Heap *h, void *p)
{
    Seg *s;
    Block *b;

    if (p != NULL) {
        b = (Block *)((char *)p - HDR);
        if (((DWORD)b & 15) == 0) {
            for (s = h->segs; s; s = s->next)
                if (inseg(s, b)) {
                    if (b->seg == s && b->magic == MAGIC_USED)
                        return b;
                    break;
                }
        }
    }
    w32_seterr(ERROR_INVALID_PARAMETER);
    return NULL;
}

HANDLE WINAPI HeapCreate(DWORD flags, DWORD initial, DWORD max)
{
    Heap *h;
    Seg *s;
    Heap tmp;
    Block *b;
    W32T("HeapCreate");

    tmp.segs = NULL;
    tmp.freelist = NULL;
    s = newseg(&tmp, initial);
    if (s == NULL) {
        w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
        return NULL;
    }
    h = (Heap *)((char *)first(s));
    h->segs = s;
    h->flags = flags;
    h->freelist = NULL;
    b = (Block *)((char *)first(s) + sizeof(Heap));
    free_insert(h, b);
    h->next = heaps;
    heaps = h;
    return h;
}

HANDLE WINAPI GetProcessHeap(void)
{
    W32T("GetProcessHeap");
    if (process == NULL)
        process = (Heap *)HeapCreate(0, 0, 0);
    return process;
}

void *WINAPI HeapAlloc(HANDLE heap, DWORD flags, DWORD size)
{
    Heap *h = valid(heap);
    W32T("HeapAlloc");

    return h ? halloc(h, size, flags & HEAP_ZERO) : NULL;
}

BOOL WINAPI HeapFree(HANDLE heap, DWORD flags, void *p)
{
    Heap *h = valid(heap);
    Block *b;
    W32T("HeapFree");

    if (h == NULL || p == NULL)
        return h != NULL;
    b = lookup(h, p);
    if (b == NULL)
        return FALSE;
    b->magic = MAGIC_FREE;
    coalesce(h, b->seg, b);
    return TRUE;
}

DWORD WINAPI HeapSize(HANDLE heap, DWORD flags, const void *p)
{
    Heap *h = valid(heap);
    Block *b = h ? lookup(h, (void *)p) : NULL;
    W32T("HeapSize");

    return b ? b->size - HDR : 0xFFFFFFFFUL;
}

void *WINAPI HeapReAlloc(HANDLE heap, DWORD flags, void *p,
                         DWORD size)
{
    Heap *h = valid(heap);
    Block *b, *n, *nn;
    Seg *s;
    DWORD need, have;
    char *q, *end;
    W32T("HeapReAlloc");

    if (h == NULL || p == NULL || (b = lookup(h, p)) == NULL)
        return NULL;
    if (size > 0x7FFFF000UL) {
        w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
        return NULL;
    }
    have = b->size - HDR;
    need = ((size + 15) & ~15UL) + HDR;
    if (need < HDR + MIN_BLOCK)
        need = HDR + MIN_BLOCK;
    s = b->seg;
    end = (char *)s + s->size;
    if (need > b->size) {
        n = after(b);
        if ((char *)n < end && n->magic == MAGIC_FREE &&
                b->size + n->size >= need) {
            free_remove(h, n);
            b->size += n->size;
            nn = after(b);
            if ((char *)nn < end)
                nn->prev = b;
        }
    }
    if (need <= b->size) {
        if (b->size - need >= HDR + MIN_BLOCK) {
            n = (Block *)((char *)b + need);
            n->size = b->size - need;
            n->magic = MAGIC_FREE;
            n->prev = b;
            n->seg = s;
            b->size = need;
            nn = after(n);
            if ((char *)nn < end)
                nn->prev = n;
            coalesce(h, s, n);
        }
        if ((flags & HEAP_ZERO) && size > have)
            w32_zero((char *)p + have, size - have);
        return p;
    }
    if (flags & REALLOC_IN_PLACE) {
        w32_seterr(ERROR_NOT_ENOUGH_MEMORY);
        return NULL;
    }
    q = halloc(h, size, flags & HEAP_ZERO);
    if (q == NULL)
        return NULL;
    w32_copy(q, p, have);
    HeapFree(heap, 0, p);
    return q;
}

BOOL WINAPI HeapDestroy(HANDLE heap)
{
    Heap *h = valid(heap), **pp;
    Seg *s, *n;
    W32T("HeapDestroy");

    if (h == NULL || h == process) {
        w32_seterr(ERROR_INVALID_PARAMETER);
        return FALSE;
    }
    for (pp = &heaps; *pp != h; pp = &(*pp)->next)
        ;
    *pp = h->next;
    for (s = h->segs; s; s = n) {
        n = s->next;
        w32_freepages(s->handle);
    }
    return TRUE;
}

BOOL WINAPI HeapValidate(HANDLE heap, DWORD flags, const void *p)
{
    Heap *h = valid(heap);
    W32T("HeapValidate");

    return h && (p == NULL || lookup(h, (void *)p) != NULL);
}

DWORD WINAPI HeapCompact(HANDLE heap, DWORD flags)
{
    Heap *h = valid(heap);
    Block *b;
    DWORD best = 0;
    W32T("HeapCompact");

    if (h == NULL)
        return 0;
    for (b = h->freelist; b; b = fl(b)->next)
        if (b->size - HDR > best)
            best = b->size - HDR;
    return best;
}

BOOL WINAPI HeapLock(HANDLE heap)
{
    W32T("HeapLock");
    return valid(heap) != NULL;
}

BOOL WINAPI HeapSetInformation(HANDLE heap, DWORD cls,
                               void *info,
                               DWORD len)
{
    W32T("HeapSetInformation");
    return TRUE;
}

void w32_heapfree(void)
{
    Heap *h, *n;
    Seg *s, *sn;

    for (h = heaps; h; h = n) {
        n = h->next;
        for (s = h->segs; s; s = sn) {
            sn = s->next;
            w32_freepages(s->handle);
        }
    }
    heaps = NULL;
    process = NULL;
}

/* Global and Local memory: fixed blocks of the process heap */
HANDLE WINAPI GlobalAlloc(DWORD flags, DWORD size)
{
    Heap *h = (Heap *)GetProcessHeap();
    W32T("GlobalAlloc");
    return h ? halloc(h, size, flags & 0x40UL) : NULL;
}

HANDLE WINAPI GlobalFree(HANDLE h)
{
    W32T("GlobalFree");
    return HeapFree(GetProcessHeap(), 0, h) ? NULL : h;
}

DWORD WINAPI GlobalSize(HANDLE h)
{
    DWORD n;
    W32T("GlobalSize");

    n = HeapSize(GetProcessHeap(), 0, h);
    return n == 0xFFFFFFFFUL ? 0 : n;
}

HANDLE WINAPI GlobalReAlloc(HANDLE h, DWORD size, DWORD flags)
{
    W32T("GlobalReAlloc");
    if (flags & 0x80UL)
        return h;
    return HeapReAlloc(GetProcessHeap(),
                       flags & 0x40UL ? HEAP_ZERO : 0,
                       h, size);
}

void *WINAPI GlobalLock(HANDLE h)
{
    W32T("GlobalLock");
    return HeapValidate(GetProcessHeap(), 0, h) ? h : NULL;
}

BOOL WINAPI GlobalUnlock(HANDLE h)
{
    W32T("GlobalUnlock");
    w32_seterr(0);
    return FALSE;
}

HANDLE WINAPI GlobalHandle(const void *p)
{
    W32T("GlobalHandle");
    return (HANDLE)p;
}
