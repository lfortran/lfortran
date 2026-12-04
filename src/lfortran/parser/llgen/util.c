// Utilities of the parser generator: strings, messages, hash maps of int
// arrays, sets of ints and symbols. Memory, lists and string buffers come
// from corec.

#include "llgen.h"

#include <base/exit.h>
#include <base/io.h>
#include <base/regex.h>
#include <base/stdarg.h>

Arena *perm;

char *xstrndup(const char *s, size_t n)
{
    return str_to_cstr_copy(perm, (string){(char *)s, n});
}

void *new_array(size_t n, size_t size)
{
    return arena_alloc(perm, (n ? n : 1) * size);
}

void *new_array_zero(size_t n, size_t size)
{
    return arena_alloc_zero(perm, (n ? n : 1) * size);
}

char *xstrdup(const char *s)
{
    return xstrndup(s, base_strlen(s));
}

string strv(const char *s, int len)
{
    return (string){(char *)s, (uint64_t)len};
}

char *sb_cstr(strbuf *b)
{
    strbuf_append_char(perm, b, '\0');
    b->size--;
    return b->str;
}

char *vsfmt(const char *fmt, va_list ap)
{
    strbuf b = {0};
    strbuf_vprintf(perm, &b, strv(fmt, (int)base_strlen(fmt)), ap);
    return sb_cstr(&b);
}

char *sfmt(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    char *s = vsfmt(fmt, ap);
    va_end(ap);
    return s;
}

static void vdie(const char *prefix, const char *fmt, va_list ap)
{
    fd_printf(PLATFORM_STDERR_FD, str_lit("%s%s\n"), prefix, vsfmt(fmt, ap));
    base_exit(1);
}

void die(const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    vdie("", fmt, ap);
    va_end(ap);
}

void error_at(int line, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    vdie(sfmt("llgen: line %d: ", line), fmt, ap);
    va_end(ap);
}

char *re_group(const char *s, const int *caps, int g)
{
    if (caps[2*g] < 0) return NULL;
    return xstrndup(s + caps[2*g], (size_t)(caps[2*g+1] - caps[2*g]));
}

bool ilist_has(const IntList *l, int x)
{
    for (size_t i = 0; i < l->size; i++) {
        if (l->data[i] == x) return true;
    }
    return false;
}

// ----------------------------------------------------------------------------
// Hash maps of int arrays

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

size_t IMap_HASH(IKey k)
{
    return k.hash;
}

bool IMap_EQUAL(IKey a, IKey b)
{
    return a.hash == b.hash && a.len == b.len
        && (a.len == 0
            || base_memcmp(a.key, b.key, (size_t)a.len * sizeof(int)) == 0);
}

intptr_t *imap_find(IMap *m, const int *key, int len)
{
    return IMap_get(m, (IKey){key, len, hash_ints(key, len)});
}

intptr_t *imap_insert(IMap *m, const int *key, int len, bool *created)
{
    return imap_insert_in(perm, m, key, len, created);
}

intptr_t *imap_insert_in(Arena *arena, IMap *m, const int *key, int len,
    bool *created)
{
    IKey k = {key, len, hash_ints(key, len)};
    intptr_t *v = IMap_get(m, k);
    if (created) *created = !v;
    if (v) return v;
    // The map keeps its own copy of the key
    int *copy = arena_new_array(arena, int, (len ? len : 1));
    if (len) base_memcpy(copy, key, (size_t)len * sizeof(int));
    k.key = copy;
    return IMap_insert(arena, m, k, 0);
}

// ----------------------------------------------------------------------------
// Sets of ints

static int cmp_int(const void *a, const void *b)
{
    int x = *(const int *)a, y = *(const int *)b;
    return x < y ? -1 : x > y;
}

// Sorts the ints in place and removes duplicates
static ISet iset_in_place(int *a, int n)
{
    ISet s = {a, n};
    base_sort(s.a, (size_t)n, sizeof(int), cmp_int);
    int m = 0;
    for (int i = 0; i < n; i++) {
        if (m == 0 || s.a[m-1] != s.a[i]) s.a[m++] = s.a[i];
    }
    s.n = m;
    return s;
}

ISet iset_of(const int *a, int n)
{
    int *c = new_array(n, sizeof(int));
    if (n) base_memcpy(c, a, (size_t)n * sizeof(int));
    return iset_in_place(c, n);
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
    s.a = new_array(a.n + b.n, sizeof(int));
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
        && (a.n == 0 || base_memcmp(a.a, b.a, (size_t)a.n * sizeof(int)) == 0);
}

void isetb_addset(ISetB *b, ISet s)
{
    for (int i = 0; i < s.n; i++) IntList_push_back(perm, b, s.a[i]);
}

ISet isetb_done(ISetB *b)
{
    ISet s = iset_in_place(b->data, (int)b->size);
    *b = (ISetB){0};
    return s;
}

// ----------------------------------------------------------------------------
// Symbols

DEFINE_VECTOR_FOR_TYPE(SymInfo, SymVec)

static size_t SymMap_HASH(string s)
{
    return str_hash(s);
}

static bool SymMap_EQUAL(string a, string b)
{
    return str_eq(a, b);
}

DEFINE_HASHTABLE_FOR_TYPES(string, int, SymMap)

SymInfo *syms;
int nsyms;
static SymVec sym_vec;
static SymMap sym_map;

int S_END, S_ANY, S_NAME, S_SEP, S_EOF, S_NESTED, S_TK_NAME, S_TK_NEWLINE;

int sym_find(const char *s)
{
    int *v = SymMap_get(&sym_map, (string){(char *)s, base_strlen(s)});
    return v ? *v : -1;
}

int symn(const char *s, size_t n)
{
    int *v = SymMap_get(&sym_map, (string){(char *)s, n});
    if (v) return *v;
    SymInfo si = {0};
    si.name = xstrndup(s, n);
    si.tok = -1;
    si.base = -1;
    si.ext_order = -1;
    SymVec_push_back(perm, &sym_vec, si);
    syms = sym_vec.data;
    SymMap_insert(perm, &sym_map, (string){si.name, n}, nsyms);
    return nsyms++;
}

int sym(const char *s)
{
    return symn(s, base_strlen(s));
}

bool is_sep_token(int s)
{
    const char *n = syms[s].name;
    return base_strcmp(n, "TK_NEWLINE") == 0
        || base_strcmp(n, "TK_COMMENT") == 0
        || base_strcmp(n, "TK_EOLCOMMENT") == 0
        || base_strcmp(n, "TK_SEMICOLON") == 0;
}
