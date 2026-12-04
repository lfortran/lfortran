// Utilities of the parser generator: memory, lists, strings, hash maps,
// sets of ints and symbols.

#include "llgen.h"

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void *xmalloc(size_t n)
{
    void *p = malloc(n ? n : 1);
    if (!p) {
        fprintf(stderr, "llgen: out of memory\n");
        exit(1);
    }
    return p;
}

void *xcalloc(size_t n, size_t size)
{
    void *p = calloc(n ? n : 1, size ? size : 1);
    if (!p) {
        fprintf(stderr, "llgen: out of memory\n");
        exit(1);
    }
    return p;
}

void *xrealloc(void *p, size_t n)
{
    p = realloc(p, n ? n : 1);
    if (!p) {
        fprintf(stderr, "llgen: out of memory\n");
        exit(1);
    }
    return p;
}

char *xstrndup(const char *s, size_t n)
{
    char *r = xmalloc(n + 1);
    memcpy(r, s, n);
    r[n] = 0;
    return r;
}

char *xstrdup(const char *s)
{
    return xstrndup(s, strlen(s));
}

static char *vsfmt(const char *fmt, va_list ap)
{
    va_list ap2;
    va_copy(ap2, ap);
    int n = vsnprintf(NULL, 0, fmt, ap2);
    va_end(ap2);
    char *s = xmalloc((size_t)n + 1);
    vsnprintf(s, (size_t)n + 1, fmt, ap);
    return s;
}

char *sfmt(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    char *s = vsfmt(fmt, ap);
    va_end(ap);
    return s;
}

void die(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    char *s = vsfmt(fmt, ap);
    va_end(ap);
    fflush(stdout);
    fprintf(stderr, "%s\n", s);
    exit(1);
}

void error_at(int line, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    char *s = vsfmt(fmt, ap);
    va_end(ap);
    die("llgen: line %d: %s", line, s);
}

void ilist_push(IntList *l, int x)
{
    if (l->n == l->cap) {
        l->cap = l->cap ? 2 * l->cap : 8;
        l->a = xrealloc(l->a, (size_t)l->cap * sizeof(int));
    }
    l->a[l->n++] = x;
}

bool ilist_has(const IntList *l, int x)
{
    for (int i = 0; i < l->n; i++) {
        if (l->a[i] == x) return true;
    }
    return false;
}

void plist_push(PtrList *l, void *x)
{
    if (l->n == l->cap) {
        l->cap = l->cap ? 2 * l->cap : 8;
        l->a = xrealloc(l->a, (size_t)l->cap * sizeof(void *));
    }
    l->a[l->n++] = x;
}

static void str_reserve(Str *b, size_t n)
{
    if (b->n + n + 1 > b->cap) {
        size_t cap = b->cap ? 2 * b->cap : 64;
        while (cap < b->n + n + 1) cap *= 2;
        b->s = xrealloc(b->s, cap);
        b->cap = cap;
    }
}

void str_addn(Str *b, const char *s, size_t n)
{
    str_reserve(b, n);
    memcpy(b->s + b->n, s, n);
    b->n += n;
    b->s[b->n] = 0;
}

void str_add(Str *b, const char *s)
{
    str_addn(b, s, strlen(s));
}

void str_addc(Str *b, char c)
{
    str_addn(b, &c, 1);
}

void str_addf(Str *b, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    char *s = vsfmt(fmt, ap);
    va_end(ap);
    str_add(b, s);
    free(s);
}

char *str_take(Str *b)
{
    if (!b->s) return xstrdup("");
    char *s = b->s;
    b->s = NULL;
    b->n = b->cap = 0;
    return s;
}

// ----------------------------------------------------------------------------
// Hash maps

static uint32_t hash_ints(const int *key, int len)
{
    uint32_t h = 2166136261u ^ (uint32_t)len;
    for (int i = 0; i < len; i++) {
        uint32_t x = (uint32_t)key[i];
        x *= 0xcc9e2d51u;
        x = (x << 15) | (x >> 17);
        x *= 0x1b873593u;
        h ^= x;
        h = (h << 13) | (h >> 19);
        h = h * 5 + 0xe6546b64u;
    }
    h ^= h >> 16;
    h *= 0x85ebca6bu;
    h ^= h >> 13;
    return h;
}

// Keys live in large blocks that are never freed
static int *key_block;
static size_t key_left;

static int *store_key(const int *key, int len)
{
    if ((size_t)len > key_left) {
        size_t n = len > 65536 ? (size_t)len : 65536;
        key_block = xmalloc(n * sizeof(int));
        key_left = n;
    }
    int *k = key_block;
    if (len) memcpy(k, key, (size_t)len * sizeof(int));
    key_block += len;
    key_left -= (size_t)len;
    return k;
}

static bool key_eq(const IEntry *e, uint32_t h, const int *key, int len)
{
    return e->hash == h && e->len == len
        && (len == 0 || memcmp(e->key, key, (size_t)len * sizeof(int)) == 0);
}

intptr_t *imap_find(const IMap *m, const int *key, int len)
{
    if (!m->cap) return NULL;
    uint32_t h = hash_ints(key, len);
    int mask = m->cap - 1;
    for (int i = (int)(h & (uint32_t)mask);; i = (i + 1) & mask) {
        IEntry *e = &m->t[i];
        if (e->len < 0) return NULL;
        if (key_eq(e, h, key, len)) return &e->val;
    }
}

static void imap_grow(IMap *m)
{
    int cap = m->cap ? 2 * m->cap : 64;
    IEntry *t = xmalloc((size_t)cap * sizeof(IEntry));
    for (int i = 0; i < cap; i++) t[i].len = -1;
    for (int i = 0; i < m->cap; i++) {
        IEntry *e = &m->t[i];
        if (e->len < 0) continue;
        int j = (int)(e->hash & (uint32_t)(cap - 1));
        while (t[j].len >= 0) j = (j + 1) & (cap - 1);
        t[j] = *e;
    }
    free(m->t);
    m->t = t;
    m->cap = cap;
}

intptr_t *imap_insert(IMap *m, const int *key, int len, bool *created)
{
    if (2 * (m->count + 1) > m->cap) imap_grow(m);
    uint32_t h = hash_ints(key, len);
    int mask = m->cap - 1;
    for (int i = (int)(h & (uint32_t)mask);; i = (i + 1) & mask) {
        IEntry *e = &m->t[i];
        if (e->len < 0) {
            e->hash = h;
            e->len = len;
            e->key = store_key(key, len);
            e->val = 0;
            m->count++;
            if (created) *created = true;
            return &e->val;
        }
        if (key_eq(e, h, key, len)) {
            if (created) *created = false;
            return &e->val;
        }
    }
}

// ----------------------------------------------------------------------------
// Sets of ints

static int cmp_int(const void *a, const void *b)
{
    int x = *(const int *)a, y = *(const int *)b;
    return x < y ? -1 : x > y;
}

ISet iset_of(const int *a, int n)
{
    ISet s;
    s.a = xmalloc((size_t)n * sizeof(int));
    if (n) memcpy(s.a, a, (size_t)n * sizeof(int));
    qsort(s.a, (size_t)n, sizeof(int), cmp_int);
    int m = 0;
    for (int i = 0; i < n; i++) {
        if (m == 0 || s.a[m-1] != s.a[i]) s.a[m++] = s.a[i];
    }
    s.n = m;
    return s;
}

bool iset_has(ISet s, int x)
{
    int lo = 0, hi = s.n;
    while (lo < hi) {
        int mid = (lo + hi) / 2;
        if (s.a[mid] < x) lo = mid + 1;
        else hi = mid;
    }
    return lo < s.n && s.a[lo] == x;
}

ISet iset_union(ISet a, ISet b)
{
    if (b.n == 0) return a;
    if (a.n == 0) return b;
    ISet s;
    s.a = xmalloc((size_t)(a.n + b.n) * sizeof(int));
    int i = 0, j = 0, n = 0;
    while (i < a.n || j < b.n) {
        int x;
        if (j >= b.n || (i < a.n && a.a[i] < b.a[j])) x = a.a[i++];
        else if (i >= a.n || b.a[j] < a.a[i]) x = b.a[j++];
        else {
            x = a.a[i++];
            j++;
        }
        s.a[n++] = x;
    }
    s.n = n;
    return s;
}

bool iset_eq(ISet a, ISet b)
{
    return a.n == b.n
        && (a.n == 0 || memcmp(a.a, b.a, (size_t)a.n * sizeof(int)) == 0);
}

void isetb_add(ISetB *b, int x)
{
    ilist_push(&b->l, x);
}

void isetb_addset(ISetB *b, ISet s)
{
    for (int i = 0; i < s.n; i++) ilist_push(&b->l, s.a[i]);
}

ISet isetb_done(ISetB *b)
{
    ISet s = iset_of(b->l.a, b->l.n);
    free(b->l.a);
    b->l.a = NULL;
    b->l.n = b->l.cap = 0;
    return s;
}

// ----------------------------------------------------------------------------
// Symbols

SymInfo *syms;
int nsyms;
static int sym_cap;
static IMap sym_map;

int S_END, S_ANY, S_NAME, S_SEP, S_EOF, S_NESTED, S_TK_NAME, S_TK_NEWLINE;

static int *chars_key(const char *s, size_t n, int *len)
{
    // The key: the bytes of the name, four to an int
    int m = (int)((n + 3) / 4);
    int *k = xcalloc((size_t)m + 1, sizeof(int));
    memcpy(k, s, n);
    *len = m;
    return k;
}

int sym_find(const char *s)
{
    int len;
    int *k = chars_key(s, strlen(s), &len);
    k[len] = (int)strlen(s);
    intptr_t *v = imap_find(&sym_map, k, len + 1);
    free(k);
    return v ? (int)*v : -1;
}

int symn(const char *s, size_t n)
{
    int len;
    int *k = chars_key(s, n, &len);
    k[len] = (int)n;
    bool created;
    intptr_t *v = imap_insert(&sym_map, k, len + 1, &created);
    free(k);
    if (!created) return (int)*v;
    if (nsyms == sym_cap) {
        sym_cap = sym_cap ? 2 * sym_cap : 512;
        syms = xrealloc(syms, (size_t)sym_cap * sizeof(SymInfo));
    }
    SymInfo *si = &syms[nsyms];
    memset(si, 0, sizeof(*si));
    si->name = xstrndup(s, n);
    si->tok = -1;
    si->base = -1;
    si->ext_order = -1;
    *v = nsyms;
    return nsyms++;
}

int sym(const char *s)
{
    return symn(s, strlen(s));
}

bool is_sep_token(int s)
{
    const char *n = syms[s].name;
    return strcmp(n, "TK_NEWLINE") == 0 || strcmp(n, "TK_COMMENT") == 0
        || strcmp(n, "TK_EOLCOMMENT") == 0 || strcmp(n, "TK_SEMICOLON") == 0;
}
