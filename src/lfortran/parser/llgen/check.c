// The check of the grammar. A test of the generated code (its token
// sequences and predicates) is an automaton over sets of tokens; a search
// finds whether a part of the grammar, followed by what can follow it, can
// take tokens that the automaton accepts. See `Checking the grammar` in
// llgen.c.

#include "llgen.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum { FULL = -1 };     // in a set of states: all of the tokens were taken
// Ret(s): the state in which the rule returned (`=>`) from inside a group
static int RET(int s) { return -2 - s; }
static bool is_ret(int x) { return x <= -2; }
static int unret1(int x) { return x <= -2 ? -2 - x : x; }

enum { MODE_ALL = 0, MODE_NAMES = 1 };   // "names": a keyword is not a name
enum { ACCEPT = 0, FAIL = 1 };           // deeper: what NESTED does past
                                         // MAX_NESTED
static int mode;

// ----------------------------------------------------------------------------
// Token sets: every symbol has a bit; a set is interned, and named by an int

static int W;
static uint64_t *LW;
static int nlabels, cap_labels;
static IMap label_map, label_ops;
static int L_ALL;
static int *toksets[2];

static int label_intern(const uint64_t *w)
{
    int *key = xmalloc((size_t)(2 * W) * sizeof(int));
    for (int k = 0; k < W; k++) {
        key[2*k] = (int)(uint32_t)w[k];
        key[2*k+1] = (int)(uint32_t)(w[k] >> 32);
    }
    bool created;
    intptr_t *v = imap_insert(&label_map, key, 2 * W, &created);
    free(key);
    if (!created) return (int)*v;
    if (nlabels == cap_labels) {
        cap_labels = cap_labels ? 2 * cap_labels : 1024;
        LW = xrealloc(LW, (size_t)cap_labels * (size_t)W * sizeof(uint64_t));
    }
    memcpy(LW + (size_t)nlabels * (size_t)W, w, (size_t)W * sizeof(uint64_t));
    *v = nlabels;
    return nlabels++;
}

static const uint64_t *lw(int l)
{
    return LW + (size_t)l * (size_t)W;
}

static int label_op(int op, int a, int b)
{
    int key[3] = {op, a, b};
    intptr_t *v = imap_find(&label_ops, key, 3);
    if (v) return (int)*v;
    uint64_t *w = xmalloc((size_t)W * sizeof(uint64_t));
    const uint64_t *x = lw(a), *y = lw(b);
    for (int k = 0; k < W; k++) {
        w[k] = op == 0 ? x[k] & y[k] : op == 1 ? x[k] & ~y[k] : x[k] | y[k];
    }
    int r = label_intern(w);
    free(w);
    *imap_insert(&label_ops, key, 3, NULL) = r;
    return r;
}

static int L_and(int a, int b)
{
    if (a == b) return a;
    if (a == 0 || b == 0) return 0;
    return a < b ? label_op(0, a, b) : label_op(0, b, a);
}

static int L_minus(int a, int b)
{
    if (a == 0 || b == 0) return a;
    if (a == b) return 0;
    return label_op(1, a, b);
}

static int L_or(int a, int b)
{
    if (a == b || b == 0) return a;
    if (a == 0) return b;
    return a < b ? label_op(2, a, b) : label_op(2, b, a);
}

static bool L_meets(int a, int b)
{
    if (a == 0 || b == 0) return false;
    const uint64_t *x = lw(a), *y = lw(b);
    for (int k = 0; k < W; k++) {
        if (x[k] & y[k]) return true;
    }
    return false;
}

static bool L_sub(int a, int b)
{
    const uint64_t *x = lw(a), *y = lw(b);
    for (int k = 0; k < W; k++) {
        if (x[k] & ~y[k]) return false;
    }
    return true;
}

static bool L_has(int a, int s)
{
    return (lw(a)[s / 64] >> (s % 64)) & 1;
}

static int label_of_syms(const int *s, int n)
{
    uint64_t *w = xcalloc((size_t)W, sizeof(uint64_t));
    for (int k = 0; k < n; k++) w[s[k] / 64] |= (uint64_t)1 << (s[k] % 64);
    int r = label_intern(w);
    free(w);
    return r;
}

static int tokset_m(int t, int m)
{
    if (toksets[m][t] >= 0) return toksets[m][t];
    int r;
    if (t == S_ANY || t == S_END) {
        r = L_ALL;
    } else if (t == S_NAME) {
        if (m == MODE_NAMES) {
            r = label_of_syms(&S_TK_NAME, 1);
        } else {
            IntList l = {0};
            for (int s = 0; s < nsyms; s++) {
                if (syms[s].is_name) ilist_push(&l, s);
            }
            r = label_of_syms(l.a, l.n);
        }
    } else if (t == S_SEP) {
        IntList l = {0};
        for (int s = 0; s < nsyms; s++) {
            if (is_sep_token(s)) ilist_push(&l, s);
        }
        r = label_of_syms(l.a, l.n);
    } else {
        IntList l = {0};
        ilist_push(&l, t);
        for (int v = 0; v < syms[t].nvalue; v++) ilist_push(&l, syms[t].value[v]);
        r = label_of_syms(l.a, l.n);
    }
    toksets[m][t] = r;
    return r;
}

static int tokset(int t)
{
    return tokset_m(t, mode);
}

// ----------------------------------------------------------------------------
// Sets of search states (sorted ints: Ret(s) < FULL < plain states)

static ISet set1(int x)
{
    ISet s;
    s.a = xmalloc(sizeof(int));
    s.a[0] = x;
    s.n = 1;
    return s;
}

static ISet set0(void)
{
    ISet s = {NULL, 0};
    return s;
}

static ISet plain(ISet s)
{
    int k = 0;
    while (k < s.n && s.a[k] < 0) k++;
    ISet r = {s.a + k, s.n - k};
    return r;
}

static ISet done_part(ISet s)
{
    int k = 0;
    while (k < s.n && s.a[k] < 0) k++;
    ISet r = {s.a, k};
    return r;
}

static bool has_full(ISet s)
{
    return iset_has(s, FULL);
}

static ISet without_full(ISet s)
{
    if (!has_full(s)) return s;
    ISetB b = {0};
    for (int k = 0; k < s.n; k++) {
        if (s.a[k] != FULL) isetb_add(&b, s.a[k]);
    }
    return isetb_done(&b);
}

static ISet unret(ISet s)
{
    ISetB b = {0};
    for (int k = 0; k < s.n; k++) isetb_add(&b, unret1(s.a[k]));
    return isetb_done(&b);
}

// ----------------------------------------------------------------------------
// Automata

typedef struct { int label, next; } Trans;

typedef enum { K_CHAIN, K_PRODUCT, K_UNION, K_COMPLEMENT, K_SHIFTED, K_LOOK,
    K_NEG, K_CONST } AutoKind;

typedef struct {
    int n;
    int *toks;
    int *kids;
    bool end;
} ChainNode;

typedef struct Auto Auto;
struct Auto {
    int key;
    AutoKind kind;
    int start;
    bool dead;          // a complement that accepts nothing (start None)
    IMap smap;
    int nstates, scap;
    int **enc;
    int *enclen;
    Trans **tr;
    int *ntr;
    signed char *acc;
    // K_CHAIN
    int mode;
    ChainNode *nodes;
    int nnodes;
    // K_PRODUCT, K_UNION, K_COMPLEMENT
    Auto **parts;
    int nparts;
    // K_SHIFTED
    int shift;
    Auto *B;
    // K_LOOK
    int deeper;
    int root;           // the id of the root sequence
    int opens, closes, stops, eof;
    // K_NEG
    int nneg;
    int **negalts;
    int *neglens;
};

static int nkeys;

static Auto *new_auto(AutoKind kind)
{
    Auto *A = xcalloc(1, sizeof(Auto));
    A->kind = kind;
    A->key = ++nkeys;
    return A;
}

static int state_id(Auto *A, const int *enc, int len)
{
    bool created;
    intptr_t *v = imap_insert(&A->smap, enc, len, &created);
    if (!created) return (int)*v;
    if (A->nstates == A->scap) {
        A->scap = A->scap ? 2 * A->scap : 16;
        A->enc = xrealloc(A->enc, (size_t)A->scap * sizeof(int *));
        A->enclen = xrealloc(A->enclen, (size_t)A->scap * sizeof(int));
        A->tr = xrealloc(A->tr, (size_t)A->scap * sizeof(Trans *));
        A->ntr = xrealloc(A->ntr, (size_t)A->scap * sizeof(int));
        A->acc = xrealloc(A->acc, (size_t)A->scap);
    }
    int s = A->nstates++;
    A->enc[s] = xmalloc((size_t)(len ? len : 1) * sizeof(int));
    if (len) memcpy(A->enc[s], enc, (size_t)len * sizeof(int));
    A->enclen[s] = len;
    A->tr[s] = NULL;
    A->ntr[s] = -1;
    A->acc[s] = -1;
    *v = s;
    return s;
}

static const Trans *trans(Auto *A, int s, int *n);
static bool accepting(Auto *A, int s);

// A list of transitions that is being built
typedef struct {
    Trans *a;
    int n, cap;
} TList;

static void tl_add(TList *l, int label, int next)
{
    if (label == 0) return;     // no token takes it
    if (l->n == l->cap) {
        l->cap = l->cap ? 2 * l->cap : 8;
        l->a = xrealloc(l->a, (size_t)l->cap * sizeof(Trans));
    }
    l->a[l->n].label = label;
    l->a[l->n++].next = next;
}

// The regions: the partition of the tokens of `allt` by the `labels`
static IntList regions(int allt, const IntList *labels)
{
    IntList r = {0};
    if (allt) ilist_push(&r, allt);
    for (int k = 0; k < labels->n; k++) {
        IntList nr = {0};
        for (int j = 0; j < r.n; j++) {
            int x = L_and(r.a[j], labels->a[k]);
            int y = L_minus(r.a[j], labels->a[k]);
            if (x) ilist_push(&nr, x);
            if (y) ilist_push(&nr, y);
        }
        free(r.a);
        r = nr;
    }
    return r;
}

static int cmp_pair(const void *a, const void *b)
{
    const int *x = a, *y = b;
    if (x[0] != y[0]) return x[0] < y[0] ? -1 : 1;
    return x[1] < y[1] ? -1 : x[1] > y[1];
}

// Sorted pairs without duplicates
static void norm_pairs(IntList *l)
{
    int n = l->n / 2;
    if (n > 1) qsort(l->a, (size_t)n, 2 * sizeof(int), cmp_pair);
    int m = 0;
    for (int k = 0; k < n; k++) {
        if (m > 0 && l->a[2*(m-1)] == l->a[2*k]
                && l->a[2*(m-1)+1] == l->a[2*k+1]) {
            continue;
        }
        l->a[2*m] = l->a[2*k];
        l->a[2*m+1] = l->a[2*k+1];
        m++;
    }
    l->n = 2 * m;
}

// The transitions of a union (`complement` false) or a complement
static void union_trans(Auto *A, const int *S, int len, TList *out,
    bool complement)
{
    IntList labels = {0};
    int allt = 0;
    for (int p = 0; p < len; p += 2) {
        int n;
        const Trans *t = trans(A->parts[S[p]], S[p+1], &n);
        for (int k = 0; k < n; k++) {
            ilist_push(&labels, t[k].label);
            allt = L_or(allt, t[k].label);
        }
    }
    IntList rs = regions(allt, &labels);
    for (int j = 0; j < rs.n; j++) {
        int r = rs.a[j];
        IntList nxt = {0};
        bool passed = false;
        for (int p = 0; p < len; p += 2) {
            Auto *T = A->parts[S[p]];
            int n;
            const Trans *t = trans(T, S[p+1], &n);
            for (int k = 0; k < n; k++) {
                if (!L_sub(r, t[k].label)) continue;
                if (accepting(T, t[k].next)) passed = true;
                ilist_push(&nxt, S[p]);
                ilist_push(&nxt, t[k].next);
            }
        }
        norm_pairs(&nxt);
        if (!complement) {
            if (passed) {
                int acc = -1;
                tl_add(out, r, state_id(A, &acc, 1));
            } else if (nxt.n) {
                tl_add(out, r, state_id(A, nxt.a, nxt.n));
            }
        } else if (!passed) {
            tl_add(out, r, state_id(A, nxt.a, nxt.n));
        }
        free(nxt.a);
    }
    if (complement) {
        // The tokens that no transition takes fail every test
        tl_add(out, L_minus(L_ALL, allt), state_id(A, NULL, 0));
    }
    free(labels.a);
    free(rs.a);
}

static int product_norm(Auto *A, IntList *t)
{
    for (int i = 0; i < A->nparts; i++) {
        if (t->a[i] != -1 && accepting(A->parts[i], t->a[i])) t->a[i] = -1;
    }
    return state_id(A, t->a, t->n);
}

static void product_trans(Auto *A, const int *S, TList *out)
{
    // The partial tuples, with their labels (-1: none yet)
    PtrList tuples = {0};
    IntList labels = {0};
    IntList *t0 = xcalloc(1, sizeof(IntList));
    plist_push(&tuples, t0);
    ilist_push(&labels, -1);
    for (int i = 0; i < A->nparts; i++) {
        int s = S[i];
        if (s == -1) {
            for (int k = 0; k < tuples.n; k++) ilist_push(tuples.a[k], -1);
            continue;
        }
        int n;
        const Trans *tr = trans(A->parts[i], s, &n);
        PtrList nt = {0};
        IntList nl = {0};
        for (int k = 0; k < tuples.n; k++) {
            IntList *t = tuples.a[k];
            for (int m = 0; m < n; m++) {
                int l3 = labels.a[k] == -1 ? tr[m].label
                    : L_and(labels.a[k], tr[m].label);
                if (!l3) continue;
                IntList *u = xcalloc(1, sizeof(IntList));
                for (int j = 0; j < t->n; j++) ilist_push(u, t->a[j]);
                ilist_push(u, tr[m].next);
                plist_push(&nt, u);
                ilist_push(&nl, l3);
            }
        }
        tuples = nt;
        labels = nl;
    }
    for (int k = 0; k < tuples.n; k++) {
        if (labels.a[k] == -1) continue;
        tl_add(out, labels.a[k], product_norm(A, tuples.a[k]));
    }
}

static void neg_trans(Auto *A, const int *S, int len, TList *out)
{
    IntList rs = {0};
    ilist_push(&rs, L_ALL);
    for (int p = 0; p < len; p += 2) {
        IntList one = {0};
        ilist_push(&one, A->negalts[S[p]][S[p+1]]);
        IntList nr = {0};
        for (int j = 0; j < rs.n; j++) {
            int x = L_and(rs.a[j], one.a[0]);
            int y = L_minus(rs.a[j], one.a[0]);
            if (x) ilist_push(&nr, x);
            if (y) ilist_push(&nr, y);
        }
        rs = nr;
    }
    for (int j = 0; j < rs.n; j++) {
        int r = rs.a[j];
        IntList nxt = {0};
        bool matched = false;
        for (int p = 0; p < len; p += 2) {
            int k = S[p], pos = S[p+1];
            if (L_sub(r, A->negalts[k][pos])) {
                if (pos + 1 == A->neglens[k]) {
                    matched = true;
                } else {
                    ilist_push(&nxt, k);
                    ilist_push(&nxt, pos + 1);
                }
            }
        }
        if (!matched) {
            norm_pairs(&nxt);
            tl_add(out, r, state_id(A, nxt.a, nxt.n));
        }
        free(nxt.a);
    }
}

// ---- The automaton of a %lookahead. A state is the stack of what is left
// to match, the innermost first: a frame is a sequence and a position
// (id * 4096 + pos) or a NESTED of a depth (-depth).

static LookSeq *look_seq(int id)
{
    return G.lookseqs.a[id];
}

static int frame_seq(int id, int pos)
{
    return id * 4096 + pos;
}

static void look_norm(IntList *st, int from, IntList *outst)
{
    int k = from;
    while (k < st->n && st->a[k] >= 0
            && st->a[k] % 4096 >= look_seq(st->a[k] / 4096)->n) {
        k++;
    }
    outst->n = 0;
    for (int j = k; j < st->n; j++) ilist_push(outst, st->a[j]);
}

static int look_first(Auto *A, LookItem *item)
{
    switch (item->kind) {
        case LK_TOK:
            return item->tok == S_ANY ? L_minus(L_ALL, A->eof)
                : tokset_m(item->tok, A->mode);
        case LK_NOT: {
            int r = L_minus(L_ALL, A->eof);
            for (int k = 0; k < item->ntoks; k++) {
                r = L_minus(r, tokset_m(item->toks[k], A->mode));
            }
            return r;
        }
        case LK_NESTED:
            return A->opens;
        default: {
            int r = 0;
            for (int k = 0; k < item->nalts; k++) {
                r = L_or(r, look_first(A, &item->alts[k]->items[0]));
            }
            return r;
        }
    }
}

typedef struct {
    int label;
    IntList st;
} LTrans;

typedef struct {
    LTrans *a;
    int n, cap;
} LList;

static void ll_add(LList *l, int label, const IntList *st)
{
    if (l->n == l->cap) {
        l->cap = l->cap ? 2 * l->cap : 8;
        l->a = xrealloc(l->a, (size_t)l->cap * sizeof(LTrans));
    }
    l->a[l->n].label = label;
    memset(&l->a[l->n].st, 0, sizeof(IntList));
    for (int k = 0; k < st->n; k++) ilist_push(&l->a[l->n].st, st->a[k]);
    l->n++;
}

static void look_trans(Auto *A, IntList *stack, LList *out);

static void cons(IntList *out, int frame, const IntList *rest, int from)
{
    out->n = 0;
    ilist_push(out, frame);
    for (int k = from; k < rest->n; k++) ilist_push(out, rest->a[k]);
}

// The transitions of `item` from its beginning; `cont` is what is left
// after it
static void look_start(Auto *A, LookItem *item, IntList *cont, LList *out)
{
    IntList st = {0};
    if (item->kind == LK_TOK || item->kind == LK_NOT) {
        look_norm(cont, 0, &st);
        ll_add(out, look_first(A, item), &st);
        return;
    }
    if (item->kind == LK_NESTED) {
        cons(&st, -1, cont, 0);
        ll_add(out, A->opens, &st);
        return;
    }
    if (item->nalts == 1) {
        // A sequence; its first item can be repeated or optional
        IntList tmp = {0};
        cons(&tmp, frame_seq(item->alts[0]->id, 0), cont, 0);
        look_norm(&tmp, 0, &st);
        if (st.n) {
            look_trans(A, &st, out);
        } else {
            ll_add(out, L_ALL, &st);
        }
        return;
    }
    int taken = 0;
    for (int k = 0; k < item->nalts; k++) {
        LookSeq *alt = item->alts[k];
        int f = look_first(A, &alt->items[0]);
        int region = L_minus(f, taken);
        taken = L_or(taken, f);
        IntList c2 = {0};
        cons(&c2, frame_seq(alt->id, 1), cont, 0);
        LList sub = {0};
        look_start(A, &alt->items[0], &c2, &sub);
        for (int j = 0; j < sub.n; j++) {
            int l = L_and(sub.a[j].label, region);
            if (!l) continue;
            IntList nst = {0};
            look_norm(&sub.a[j].st, 0, &nst);
            ll_add(out, l, &nst);
        }
    }
}

static void look_trans(Auto *A, IntList *stack, LList *out)
{
    if (stack->n == 0) return;
    int top = stack->a[0];
    IntList st = {0};
    if (top < 0) {
        int d = -top;
        if (d == 1) {
            look_norm(stack, 1, &st);
        } else {
            cons(&st, -(d - 1), stack, 1);
        }
        LList tmp = {0};
        ll_add(&tmp, A->closes, &st);
        ll_add(&tmp, L_minus(L_minus(L_minus(L_ALL, A->opens), A->closes),
            A->stops), stack);
        if (d < MAX_NESTED) {
            cons(&st, -(d + 1), stack, 1);
            ll_add(&tmp, A->opens, &st);
        } else if (A->deeper == ACCEPT) {
            st.n = 0;
            ll_add(&tmp, A->opens, &st);
        }
        for (int k = 0; k < tmp.n; k++) {
            if (tmp.a[k].label) ll_add(out, tmp.a[k].label, &tmp.a[k].st);
        }
        return;
    }
    int sid = top / 4096, pos = top % 4096;
    LookItem *item = &look_seq(sid)->items[pos];
    IntList after = {0};
    cons(&after, frame_seq(sid, pos + 1), stack, 1);
    if (!item->suffix) {
        look_start(A, item, &after, out);
        return;
    }
    int F = look_first(A, item);
    LList sub = {0};
    look_start(A, item, item->suffix == '*' ? stack : &after, &sub);
    for (int k = 0; k < sub.n; k++) {
        int l = L_and(sub.a[k].label, F);
        if (l) ll_add(out, l, &sub.a[k].st);
    }
    IntList an = {0};
    look_norm(&after, 0, &an);
    if (an.n == 0) {
        ll_add(out, L_minus(L_ALL, F), &an);
    } else {
        LList rest = {0};
        look_trans(A, &an, &rest);
        for (int k = 0; k < rest.n; k++) {
            int l = L_minus(rest.a[k].label, F);
            if (l) ll_add(out, l, &rest.a[k].st);
        }
    }
}

static const Trans *trans(Auto *A, int s, int *n)
{
    if (A->ntr[s] >= 0) {
        *n = A->ntr[s];
        return A->tr[s];
    }
    int len = A->enclen[s];
    int *S = xmalloc((size_t)(len ? len : 1) * sizeof(int));
    if (len) memcpy(S, A->enc[s], (size_t)len * sizeof(int));
    TList out = {0};
    switch (A->kind) {
        case K_CHAIN: {
            ChainNode *node = &A->nodes[S[0]];
            for (int k = 0; k < node->n; k++) {
                int kid = node->kids[k];
                tl_add(&out, tokset_m(node->toks[k], A->mode),
                    state_id(A, &kid, 1));
            }
            break;
        }
        case K_PRODUCT:
            product_trans(A, S, &out);
            break;
        case K_UNION:
            if (!(len == 1 && S[0] == -1)) union_trans(A, S, len, &out, false);
            else tl_add(&out, L_ALL, s);
            break;
        case K_COMPLEMENT:
            if (!A->dead) union_trans(A, S, len, &out, true);
            break;
        case K_SHIFTED:
            if (S[0] < A->shift) {
                int e[2] = {S[0] + 1, S[1]};
                tl_add(&out, L_ALL, state_id(A, e, 2));
            } else {
                int bn;
                const Trans *bt = trans(A->B, S[1], &bn);
                for (int k = 0; k < bn; k++) {
                    int e[2] = {A->shift, bt[k].next};
                    tl_add(&out, bt[k].label, state_id(A, e, 2));
                }
            }
            break;
        case K_LOOK: {
            IntList st = {0};
            for (int k = 0; k < len; k++) ilist_push(&st, S[k]);
            LList l = {0};
            look_trans(A, &st, &l);
            for (int k = 0; k < l.n; k++) {
                tl_add(&out, l.a[k].label, state_id(A, l.a[k].st.a,
                    l.a[k].st.n));
            }
            break;
        }
        case K_NEG:
            neg_trans(A, S, len, &out);
            break;
        case K_CONST:
            tl_add(&out, L_ALL, s);
            break;
    }
    free(S);
    A->tr[s] = out.a;
    A->ntr[s] = out.n;
    *n = out.n;
    return out.a;
}

static bool accepting(Auto *A, int s)
{
    if (A->acc[s] >= 0) return A->acc[s];
    const int *S = A->enc[s];
    int len = A->enclen[s];
    bool r = false;
    switch (A->kind) {
        case K_CHAIN:
            r = A->nodes[S[0]].end;
            break;
        case K_PRODUCT:
            r = true;
            for (int k = 0; k < len; k++) r = r && S[k] == -1;
            break;
        case K_UNION:
            r = len == 1 && S[0] == -1;
            break;
        case K_COMPLEMENT:
            r = !A->dead && len == 0;
            break;
        case K_SHIFTED:
            r = S[0] == A->shift && accepting(A->B, S[1]);
            break;
        case K_LOOK:
        case K_NEG:
            r = len == 0;
            break;
        case K_CONST:
            r = true;
            break;
    }
    A->acc[s] = r;
    return r;
}

// ---- Constructors

static Auto *const_accept(void)
{
    Auto *A = new_auto(K_CONST);
    int acc = -1;
    A->start = state_id(A, &acc, 1);
    return A;
}

typedef struct CTrie CTrie;
struct CTrie {
    int n;
    int *keys;
    CTrie **subs;
    bool end;
};

static int chain_add(Auto *A, CTrie *t)
{
    int me = A->nnodes++;
    A->nodes = xrealloc(A->nodes, (size_t)A->nnodes * sizeof(ChainNode));
    memset(&A->nodes[me], 0, sizeof(ChainNode));
    A->nodes[me].end = t->end;
    int *toks = xmalloc((size_t)(t->n ? t->n : 1) * sizeof(int));
    int *kids = xmalloc((size_t)(t->n ? t->n : 1) * sizeof(int));
    for (int k = 0; k < t->n; k++) {
        toks[k] = t->keys[k];
        kids[k] = chain_add(A, t->subs[k]);
    }
    A->nodes[me].n = t->n;
    A->nodes[me].toks = toks;
    A->nodes[me].kids = kids;
    return me;
}

// The automaton of a set of token sequences, each of which is followed by
// anything
static Auto *chain(SeqSet seqs, int m)
{
    CTrie *root = xcalloc(1, sizeof(CTrie));
    for (int j = 0; j < seqs.n; j++) {
        CTrie *cur = root;
        for (int p = 0; p < seqs.a[j].len; p++) {
            int e = seqs.a[j].e[p];
            if (e == S_END) break;
            CTrie *next = NULL;
            for (int k = 0; k < cur->n; k++) {
                if (cur->keys[k] == e) next = cur->subs[k];
            }
            if (!next) {
                cur->keys = xrealloc(cur->keys, (size_t)(cur->n + 1)
                    * sizeof(int));
                cur->subs = xrealloc(cur->subs, (size_t)(cur->n + 1)
                    * sizeof(CTrie *));
                next = xcalloc(1, sizeof(CTrie));
                cur->keys[cur->n] = e;
                cur->subs[cur->n++] = next;
            }
            cur = next;
        }
        cur->end = true;
    }
    Auto *A = new_auto(K_CHAIN);
    A->mode = m;
    chain_add(A, root);
    int zero = 0;
    A->start = state_id(A, &zero, 1);
    return A;
}

static Auto *chain1(const Seq *seq, int m)
{
    SeqSet s = {(Seq *)seq, 1};
    return chain(s, m);
}

// Accepts once each of the automata `parts` has accepted
static Auto *product(Auto **parts, int n)
{
    Auto *A = new_auto(K_PRODUCT);
    A->parts = xmalloc((size_t)n * sizeof(Auto *));
    memcpy(A->parts, parts, (size_t)n * sizeof(Auto *));
    A->nparts = n;
    IntList t = {0};
    for (int k = 0; k < n; k++) ilist_push(&t, parts[k]->start);
    A->start = product_norm(A, &t);
    return A;
}

static Auto *product2(Auto *a, Auto *b)
{
    Auto *p[2] = {a, b};
    return product(p, 2);
}

// Accepts once one of the automata `tests` has accepted
static Auto *union_of(Auto **tests, int n)
{
    for (int k = 0; k < n; k++) {
        if (accepting(tests[k], tests[k]->start)) {
            Auto *A = new_auto(K_UNION);
            int acc = -1;
            A->start = state_id(A, &acc, 1);
            return A;
        }
    }
    Auto *A = new_auto(K_UNION);
    A->parts = xmalloc((size_t)(n ? n : 1) * sizeof(Auto *));
    if (n > 0) memcpy(A->parts, tests, (size_t)n * sizeof(Auto *));
    A->nparts = n;
    IntList S = {0};
    for (int k = 0; k < n; k++) {
        ilist_push(&S, k);
        ilist_push(&S, tests[k]->start);
    }
    norm_pairs(&S);
    A->start = state_id(A, S.a, S.n);
    return A;
}

// `B` after any `k` tokens
static Auto *shifted(Auto *B, int k)
{
    if (k == 0) return B;
    Auto *A = new_auto(K_SHIFTED);
    A->B = B;
    A->shift = k;
    int e[2] = {0, B->start};
    A->start = state_id(A, e, 2);
    return A;
}

// Accepts when none of the automata `tests` can accept any more: the
// tokens have failed every test. Dead if a test accepts at once.
static Auto *complement(Auto **tests, int n)
{
    Auto *A = new_auto(K_COMPLEMENT);
    for (int k = 0; k < n; k++) {
        if (accepting(tests[k], tests[k]->start)) {
            A->dead = true;
            A->start = state_id(A, NULL, 0);
            return A;
        }
    }
    A->parts = xmalloc((size_t)(n ? n : 1) * sizeof(Auto *));
    if (n > 0) memcpy(A->parts, tests, (size_t)n * sizeof(Auto *));
    A->nparts = n;
    IntList S = {0};
    for (int k = 0; k < n; k++) {
        ilist_push(&S, k);
        ilist_push(&S, tests[k]->start);
    }
    norm_pairs(&S);
    A->start = state_id(A, S.a, S.n);
    return A;
}

static Auto *complement1(Auto *B)
{
    return complement(&B, 1);
}

// The automaton that accepts when the tokens match none of the token
// patterns
static Auto *negation(Pattern **patterns, int npatterns, int m)
{
    Auto *A = new_auto(K_NEG);
    IntList S = {0};
    for (int p = 0; p < npatterns; p++) {
        for (int a = 0; a < patterns[p]->nalts; a++) {
            int k = A->nneg++;
            A->negalts = xrealloc(A->negalts, (size_t)A->nneg * sizeof(int *));
            A->neglens = xrealloc(A->neglens, (size_t)A->nneg * sizeof(int));
            int len = patterns[p]->lens[a];
            A->negalts[k] = xmalloc((size_t)(len ? len : 1) * sizeof(int));
            for (int j = 0; j < len; j++) {
                A->negalts[k][j] = tokset_m(patterns[p]->alts[a][j], m);
            }
            A->neglens[k] = len;
            ilist_push(&S, k);
            ilist_push(&S, 0);
        }
    }
    A->start = state_id(A, S.a, S.n);
    return A;
}

static IMap look_cache, start_cache, neg_cache, pattern_cache;

static Auto *look_automaton(Lookahead *la, int deeper, int m)
{
    int key[3] = {m, la->name, deeper};
    intptr_t *v = imap_find(&look_cache, key, 3);
    if (v) return (Auto *)*v;
    Auto *A = new_auto(K_LOOK);
    A->mode = m;
    A->deeper = deeper;
    A->eof = tokset_m(S_EOF, m);
    A->opens = label_of_syms(G.nested[0].a, G.nested[0].n);
    A->closes = label_of_syms(G.nested[1].a, G.nested[1].n);
    A->stops = label_of_syms(G.nested[2].a, G.nested[2].n);
    // The root: a sequence of one group with the alternatives
    LookSeq *root = xcalloc(1, sizeof(LookSeq));
    root->id = G.nlookseqs++;
    plist_push(&G.lookseqs, root);
    root->items = xcalloc(1, sizeof(LookItem));
    root->items[0].kind = LK_GROUP;
    root->items[0].alts = la->alts;
    root->items[0].nalts = la->nalts;
    root->n = 1;
    A->root = root->id;
    IntList st = {0}, ns = {0};
    ilist_push(&st, frame_seq(root->id, 0));
    look_norm(&st, 0, &ns);
    A->start = state_id(A, ns.a, ns.n);
    *imap_insert(&look_cache, key, 3, NULL) = (intptr_t)A;
    return A;
}

static Auto *test_automaton(const Seq *seq, Alt *alt, bool negative_too,
    int deeper, int m);

static int cmp_seq_q(const void *a, const void *b)
{
    return seq_cmp(a, b);
}

// The tests that the generated code makes
static Decision *tests_of(Alt **alts, int nalts, const char *where, int line)
{
    bool p = precise;
    precise = false;
    Decision *d = decide(alts, nalts, where, line);
    precise = p;
    return d;
}

// The test of the generated code whether the rule starts (`&rule`): one of
// the tests of its alternatives
static Auto *start_automaton(int name, int deeper, int m)
{
    int key[4] = {0, name, deeper, m};
    intptr_t *v = imap_find(&start_cache, key, 4);
    if (v) return (Auto *)*v;
    // A placeholder while it is built, for a rule whose test uses its own
    *imap_insert(&start_cache, key, 4, NULL) = (intptr_t)const_accept();
    Rule *r = syms[name].rule;
    Decision *d = tests_of(r->alts, r->nalts, sfmt("rule %s",
        syms[name].name), r->line);
    PtrList tests = {0};
    for (int a = 0; a < r->nalts; a++) {
        SeqSet seqs = d[a].seqs;
        for (int x = 0; x < seqs.n; x++) {
            Auto *T = test_automaton(&seqs.a[x], r->alts[a], true, deeper, m);
            int fname, fpos;
            if (null_start(r->alts[a], &fname, &fpos)) {
                T = product2(T, shifted(start_automaton(fname, deeper, m),
                    fpos));
            }
            plist_push(&tests, T);
        }
    }
    Auto *A = union_of((Auto **)tests.a, tests.n);
    *imap_insert(&start_cache, key, 4, NULL) = (intptr_t)A;
    return A;
}

static Auto *pattern_chain(Item *pred, int m)
{
    int key[2] = {pred->id, m};
    intptr_t *v = imap_find(&pattern_cache, key, 2);
    if (v) return (Auto *)*v;
    Seq *seqs = xmalloc((size_t)pred->pattern->nalts * sizeof(Seq));
    int n = 0;
    for (int a = 0; a < pred->pattern->nalts; a++) {
        Seq s;
        memset(&s, 0, sizeof(s));
        int len = pred->pattern->lens[a];
        for (int j = 0; j < len && j < MAX_LOOKAHEAD; j++) {
            s.e[s.len++] = (short)pred->pattern->alts[a][j];
        }
        seqs[n++] = s;
    }
    qsort(seqs, (size_t)n, sizeof(Seq), cmp_seq_q);
    int u = 0;
    for (int k = 0; k < n; k++) {
        if (u == 0 || seq_cmp(&seqs[u-1], &seqs[k]) != 0) seqs[u++] = seqs[k];
    }
    SeqSet ss = {seqs, u};
    Auto *A = chain(ss, m);
    *imap_insert(&pattern_cache, key, 2, NULL) = (intptr_t)A;
    return A;
}

// The automaton of a positive predicate, or NULL if it is written by hand
static Auto *pred_automaton(Item *pred, int deeper, int m)
{
    if (pred->pattern) return pattern_chain(pred, m);
    if (syms[pred->name].la) return look_automaton(syms[pred->name].la, deeper, m);
    if (syms[pred->name].rule) return start_automaton(pred->name, deeper, m);
    return NULL;
}

static Auto *negation_of(Item *pred)
{
    int key[2] = {pred->id, mode};
    intptr_t *v = imap_find(&neg_cache, key, 2);
    if (v) return (Auto *)*v;
    Auto *B = negation(&pred->pattern, 1, mode);
    *imap_insert(&neg_cache, key, 2, NULL) = (intptr_t)B;
    return B;
}

// The test of `alt` that `seq` (one of its token sequences) is a part of,
// with the predicates at the beginning of the alternative
static Auto *test_automaton(const Seq *seq, Alt *alt, bool negative_too,
    int deeper, int m)
{
    PtrList parts = {0};
    plist_push(&parts, chain1(seq, m));
    // The negative patterns, by position
    IntList npos = {0};
    PtrList npats = {0};
    int pos = 0;
    for (int j = 0; j < alt->n; j++) {
        Item *it = alt->items[j];
        if (it->kind == IT_MARK) continue;
        if (it->kind == IT_TOK && !it->optional) {
            pos++;
            continue;
        }
        if (it->kind != IT_PRED) break;
        if (it->neg) {
            if (it->pattern) {
                int k = 0;
                while (k < npos.n && npos.a[k] != pos) k++;
                if (k == npos.n) {
                    ilist_push(&npos, pos);
                    plist_push(&npats, xcalloc(1, sizeof(PtrList)));
                }
                plist_push(npats.a[k], it->pattern);
            } else if (negative_too) {
                Auto *B = pred_automaton(it, FAIL, m);
                if (B) plist_push(&parts, shifted(complement1(B), pos));
            }
        } else if (pos == 0 || !(it->pattern && !has_value(it))) {
            Auto *B = pred_automaton(it, deeper, m);
            if (B) plist_push(&parts, shifted(B, pos));
        }
    }
    if (negative_too) {
        // Sorted by position
        for (int a = 1; a < npos.n; a++) {
            for (int b = a; b > 0 && npos.a[b-1] > npos.a[b]; b--) {
                int t = npos.a[b];
                npos.a[b] = npos.a[b-1];
                npos.a[b-1] = t;
                void *p = npats.a[b];
                npats.a[b] = npats.a[b-1];
                npats.a[b-1] = p;
            }
        }
        for (int k = 0; k < npos.n; k++) {
            PtrList *pl = npats.a[k];
            plist_push(&parts, shifted(negation((Pattern **)pl->a, pl->n, m),
                npos.a[k]));
        }
    }
    return product((Auto **)parts.a, parts.n);
}

// ----------------------------------------------------------------------------
// The search

typedef struct Path Path;
struct Path {
    Alt *items;
    int n;
    Path *next;
};
static Path PATH_RULE_V;
static Path *const PATH_RULE = &PATH_RULE_V;

static Path *cons_path(Alt *items, int n, Path *next)
{
    Path *p = xmalloc(sizeof(Path));
    p->items = items;
    p->n = n;
    p->next = next;
    return p;
}

typedef struct {
    int owner;
    Path *after;
    Path *exit;         // NULL: none; PATH_RULE: the rule is null
    Item **preds;       // the predicates right before the call
    int npreds;
} Site;

typedef struct {
    Site *a;
    int n, cap;
} Sites;

static Sites *sites;    // by name
static IMap sep_tails;

static ISet ends_seq(Alt *items, int n, Auto *A, int s);
static ISet ends_item(Item *it, Auto *A, int s);
static ISet ends_name(int name, Auto *A, int s);
static bool follows(int name, Auto *A, int s, int kind);

// One step: the states after a token of the set `y`; FULL if accepted
static ISet step(Auto *A, int s, int y)
{
    int n;
    const Trans *t = trans(A, s, &n);
    ISetB b = {0};
    for (int k = 0; k < n; k++) {
        if (L_meets(t[k].label, y)) {
            isetb_add(&b, accepting(A, t[k].next) ? FULL : t[k].next);
        }
    }
    return isetb_done(&b);
}

typedef ISet (*StepFn)(void *ctx, int j);

// All the states that applying `f` from `start` reaches
static ISet closure(StepFn f, void *ctx, ISet start)
{
    ISetB seen = {0};
    IntList todo = {0};
    ISet p = plain(start);
    // `seen` as a hash set of the plain states
    IMap seenmap = {0};
    for (int k = 0; k < p.n; k++) {
        *imap_insert(&seenmap, &p.a[k], 1, NULL) = 1;
        ilist_push(&todo, p.a[k]);
        isetb_add(&seen, p.a[k]);
    }
    isetb_addset(&seen, done_part(start));
    while (todo.n) {
        int j = todo.a[--todo.n];
        ISet r = f(ctx, j);
        for (int k = 0; k < r.n; k++) {
            int x = r.a[k];
            if (x < 0) {
                isetb_add(&seen, x);
            } else {
                bool created;
                imap_insert(&seenmap, &x, 1, &created);
                if (created) {
                    isetb_add(&seen, x);
                    ilist_push(&todo, x);
                }
            }
        }
    }
    free(todo.a);
    free(seenmap.t);
    return isetb_done(&seen);
}

typedef struct {
    Auto *A;
    int label;
} StepCtx;

static ISet step_fn(void *ctx, int j)
{
    StepCtx *c = ctx;
    return step(c->A, j, c->label);
}

// The states after any tokens (at least one of `first`, if given)
static ISet reach(Auto *A, int s, int first)
{
    ISet start = first >= 0 ? step(A, s, first) : set1(s);
    StepCtx c = {A, L_ALL};
    return closure(step_fn, &c, start);
}

// ---- Memoization: the values grow to a fixed point (see `query`)

typedef struct {
    ISet val;
    bool final, busy;
    int done_epoch, approx_epoch;
    ISet approx;
} Memo;

static Memo *memos;
static int nmemos, cap_memos;
static IMap memo_map;
static int epoch;
static bool changed;
static IntList run_done;

static int memo_index(const int *key, int len)
{
    bool created;
    intptr_t *v = imap_insert(&memo_map, key, len, &created);
    if (!created) return (int)*v;
    if (nmemos == cap_memos) {
        cap_memos = cap_memos ? 2 * cap_memos : 1024;
        memos = xrealloc(memos, (size_t)cap_memos * sizeof(Memo));
    }
    memset(&memos[nmemos], 0, sizeof(Memo));
    memos[nmemos].done_epoch = -1;
    memos[nmemos].approx_epoch = -1;
    *v = nmemos;
    return nmemos++;
}

// Starts a memoized computation: true and the value if it is known
static bool memo_begin(int m, ISet *val)
{
    Memo *e = &memos[m];
    if (e->final || e->done_epoch == epoch) {
        *val = e->val;
        return true;
    }
    if (e->busy) {
        e->approx = e->val;
        e->approx_epoch = epoch;
        *val = e->val;
        return true;
    }
    e->busy = true;
    return false;
}

static ISet memo_end(int m, ISet v)
{
    Memo *e = &memos[m];
    v = iset_union(v, e->val);
    e->busy = false;
    if (e->approx_epoch == epoch && !iset_eq(e->approx, v)) changed = true;
    e->val = v;
    e->done_epoch = epoch;
    ilist_push(&run_done, m);
    return v;
}

typedef bool (*QueryFn)(void *ctx);

static bool query(QueryFn fn, void *ctx)
{
    for (;;) {
        changed = false;
        epoch++;
        run_done.n = 0;
        bool r = fn(ctx);
        if (!changed) {
            for (int k = 0; k < run_done.n; k++) memos[run_done.a[k]].final = true;
            return r;
        }
    }
}

// ---- The states in which a part of the grammar can end

ISet ends_seq(Alt *items, int n, Auto *A, int s)
{
    ISet cur = set1(s);
    ISetB out = {0};
    for (int k = n; k < items->n; k++) {
        Item *it = items->items[k];
        if (it->kind == IT_RESULT) {
            // The rule returns
            for (int j = 0; j < cur.n; j++) isetb_add(&out, RET(cur.a[j]));
            return isetb_done(&out);
        }
        ISetB nxt = {0};
        for (int j = 0; j < cur.n; j++) isetb_addset(&nxt, ends_item(it, A, cur.a[j]));
        ISet nx = isetb_done(&nxt);
        isetb_addset(&out, done_part(nx));
        cur = plain(nx);
        if (cur.n == 0) break;
    }
    isetb_addset(&out, cur);
    return isetb_done(&out);
}

typedef struct {
    Item *g;
    Auto *A;
} GroupCtx;

static ISet group_one(void *ctx, int j)
{
    GroupCtx *c = ctx;
    ISetB b = {0};
    for (int a = 0; a < c->g->nalts; a++) {
        isetb_addset(&b, ends_seq(c->g->alts[a], 0, c->A, j));
    }
    return isetb_done(&b);
}

typedef struct {
    int name;
    Auto *A;
    int sep;
} NameCtx;

static ISet name_one(void *ctx, int j)
{
    NameCtx *c = ctx;
    return ends_name(c->name, c->A, j);
}

static ISet sep_more(void *ctx, int j)
{
    NameCtx *c = ctx;
    ISet st = step(c->A, j, c->sep);
    ISetB b = {0};
    for (int k = 0; k < st.n; k++) {
        if (st.a[k] == FULL) isetb_add(&b, FULL);
        else isetb_addset(&b, ends_name(c->name, c->A, st.a[k]));
    }
    return isetb_done(&b);
}

static bool allows(Item *pred, Auto *A, int s);

ISet ends_item(Item *it, Auto *A, int s)
{
    switch (it->kind) {
        case IT_MARK:
            return set1(s);
        case IT_PRED:
            return allows(it, A, s) ? set1(s) : set0();
        case IT_TOK: {
            ISet r = step(A, s, tokset(it->name));
            if (it->optional) r = iset_union(r, set1(s));
            return r;
        }
        case IT_GROUP: {
            GroupCtx c = {it, A};
            if (it->suffix == '*') return closure(group_one, &c, set1(s));
            ISet r = group_one(&c, s);
            if (it->suffix == '?') r = iset_union(r, set1(s));
            return r;
        }
        default:
            break;
    }
    ISet r = ends_name(it->name, A, s);
    NameCtx c = {it->name, A, 0};
    if (it->suffix == '?') {
        r = iset_union(r, set1(s));
    } else if (it->suffix == '*') {
        r = closure(name_one, &c, set1(s));
    } else if (it->suffix == '+') {
        r = closure(name_one, &c, r);
    } else if (it->suffix == '%') {
        c.sep = tokset(it->sep);
        r = closure(sep_more, &c, r);
    }
    return r;
}

static int *first1_sets[2];
static bool *first1_empty[2];

// The first tokens of `name`, and whether it can take no tokens
static int first1(int name, bool *empty)
{
    if (!first1_sets[mode]) {
        first1_sets[mode] = xmalloc((size_t)nsyms * sizeof(int));
        first1_empty[mode] = xcalloc((size_t)nsyms, sizeof(bool));
        for (int k = 0; k < nsyms; k++) first1_sets[mode][k] = -1;
    }
    if (first1_sets[mode][name] < 0) {
        const SeqSet *f = first_table_get(1, name);
        int toks = 0;
        bool e = false;
        for (int k = 0; k < f->n; k++) {
            if (f->a[k].len == 0) e = true;
            else toks = L_or(toks, tokset(f->a[k].e[0]));
        }
        first1_sets[mode][name] = toks;
        first1_empty[mode][name] = e;
    }
    *empty = first1_empty[mode][name];
    return first1_sets[mode][name];
}

static int ext_first_label(Extern *ext)
{
    int r = 0;
    for (int k = 0; k < ext->nfirst; k++) r = L_or(r, tokset(ext->first[k]));
    return r;
}

ISet ends_name(int name, Auto *A, int s)
{
    Extern *ext = syms[name].ext;
    if (syms[name].rule || ext->has_alts) {
        bool empty;
        int toks = first1(name, &empty);
        if (!empty) {
            int n;
            const Trans *t = trans(A, s, &n);
            bool any = false;
            for (int k = 0; k < n && !any; k++) any = L_meets(t[k].label, toks);
            if (!any) return set0();
        }
        int key[5] = {mode, A->key, 0, name, s};
        int m = memo_index(key, 5);
        ISet v;
        if (memo_begin(m, &v)) return v;
        int nalts;
        Alt **alts = body_alts(name, &nalts);
        ISetB b = {0};
        for (int a = 0; a < nalts; a++) isetb_addset(&b, ends_seq(alts[a], 0, A, s));
        return memo_end(m, unret(isetb_done(&b)));
    }
    // Written by hand and not described: what `first` or `token` says
    if (!ext->has_first) return reach(A, s, -1);
    int first = ext_first_label(ext);
    if (ext->single) return step(A, s, first);
    return reach(A, s, first);
}

// Can the automaton, from `s`, accept tokens that the predicate does not
// reject?
static bool allows(Item *pred, Auto *A, int s)
{
    Auto *B;
    if (pred->neg) {
        if (!pred->pattern) return true;
        B = negation_of(pred);
    } else if (pred->name >= 0 && syms[pred->name].rule) {
        return ends_name(pred->name, A, s).n > 0;
    } else {
        B = pred_automaton(pred, ACCEPT, mode);
    }
    if (!B) return true;
    // Within a few tokens; further on, the predicate is taken to allow
    // anything
    IntList cur = {0};
    ilist_push(&cur, s);
    ilist_push(&cur, B->start);
    for (int round = 0; round < MAX_LOOKAHEAD; round++) {
        IntList nxt = {0};
        for (int p = 0; p < cur.n; p += 2) {
            int an, bn;
            const Trans *at = trans(A, cur.a[p], &an);
            for (int x = 0; x < an; x++) {
                const Trans *bt = trans(B, cur.a[p+1], &bn);
                for (int y = 0; y < bn; y++) {
                    if (!L_meets(at[x].label, bt[y].label)) continue;
                    if (accepting(A, at[x].next) || accepting(B, bt[y].next)) {
                        return true;
                    }
                    ilist_push(&nxt, at[x].next);
                    ilist_push(&nxt, bt[y].next);
                }
            }
        }
        norm_pairs(&nxt);
        if (nxt.n == 0) return false;
        cur = nxt;
    }
    return true;
}

// Can the continuation `path` in `owner`, from one of the `states`, take
// tokens that the automaton accepts?
static bool cont_full(int owner, Path *path, Auto *A, ISet states)
{
    ISet js = states;
    ISetB rets = {0};
    for (Path *p = path; p; p = p->next) {
        if (has_full(js)) return true;
        for (int k = 0; k < js.n; k++) {
            if (is_ret(js.a[k])) isetb_add(&rets, unret1(js.a[k]));
        }
        ISetB nxt = {0};
        ISet pl = plain(js);
        for (int k = 0; k < pl.n; k++) {
            isetb_addset(&nxt, ends_seq(p->items, p->n, A, pl.a[k]));
        }
        js = isetb_done(&nxt);
    }
    if (has_full(js)) return true;
    ISet all = iset_union(unret(js), isetb_done(&rets));
    for (int k = 0; k < all.n; k++) {
        if (follows(owner, A, all.a[k], 1)) return true;
    }
    return false;
}

static IMap auto_cache;     // with_preds, constrained, null_start

// The automaton that takes what `A` takes from the state `s` and the
// predicates `preds` allow, with its start
static Auto *with_preds(Auto *A, int s, Item **preds, int npreds, int *t)
{
    PtrList parts = {0};
    for (int k = 0; k < npreds; k++) {
        Item *p = preds[k];
        Auto *B;
        if (p->neg) {
            if (!p->pattern) continue;
            B = negation_of(p);
        } else {
            B = pred_automaton(p, ACCEPT, mode);
            if (!B) continue;
        }
        plist_push(&parts, B);
    }
    if (parts.n == 0) {
        *t = s;
        return A;
    }
    IntList key = {0};
    ilist_push(&key, 2);
    ilist_push(&key, A->key);
    for (int k = 0; k < parts.n; k++) ilist_push(&key, ((Auto *)parts.a[k])->key);
    intptr_t *v = imap_find(&auto_cache, key.a, key.n);
    Auto *P;
    if (v) {
        P = (Auto *)*v;
    } else {
        PtrList all = {0};
        plist_push(&all, A);
        for (int k = 0; k < parts.n; k++) plist_push(&all, parts.a[k]);
        P = product((Auto **)all.a, all.n);
        *imap_insert(&auto_cache, key.a, key.n, NULL) = (intptr_t)P;
    }
    IntList st = {0};
    ilist_push(&st, s);
    for (int k = 0; k < parts.n; k++) {
        Auto *B = parts.a[k];
        ilist_push(&st, accepting(B, B->start) ? -1 : B->start);
    }
    *t = state_id(P, st.a, st.n);
    return P;
}

// Can what follows the rule `name` (kind 1), or what comes where it is
// called if it takes no tokens (kind 2), take, from state `s`, tokens that
// the automaton accepts?
bool follows(int name, Auto *A, int s, int kind)
{
    int key[5] = {mode, A->key, kind, name, s};
    int m = memo_index(key, 5);
    ISet v;
    if (memo_begin(m, &v)) return v.n > 0;
    bool full = false;
    if (syms[name].start && has_full(step(A, s, tokset(S_EOF)))) full = true;
    Sites *ss = &sites[name];
    for (int k = 0; k < ss->n && !full; k++) {
        Site *site = &sites[name].a[k];
        Path *path = kind == 1 ? site->after : site->exit;
        Rule *owner_rule = syms[site->owner].rule;
        if (kind == 2 && site->npreds) {
            int t;
            Auto *B = with_preds(A, s, site->preds, site->npreds, &t);
            if (path == PATH_RULE) {
                if (follows(site->owner, B, t, owner_rule->nullable ? 2 : 1)) {
                    full = true;
                }
            } else if (path && cont_full(site->owner, path, B, set1(t))) {
                full = true;
            }
            continue;
        }
        if (path == PATH_RULE) {
            if (follows(site->owner, A, s, owner_rule->nullable ? 2 : 1)) {
                full = true;
            }
        } else if (path && cont_full(site->owner, path, A, set1(s))) {
            full = true;
        }
    }
    v = memo_end(m, full ? set1(FULL) : set0());
    return v.n > 0;
}

// `A`, and the predicates at the beginning of the alternative, after its
// leading tokens: the tokens that the alternative can take
static Auto *constrained(Auto *A, Alt *alt)
{
    int key[3] = {1, A->key, alt->id};
    intptr_t *v = imap_find(&auto_cache, key, 3);
    if (v) return (Auto *)*v;
    PtrList parts = {0};
    int pos = 0;
    for (int j = 0; j < alt->n; j++) {
        Item *it = alt->items[j];
        if (it->kind == IT_MARK) continue;
        if (it->kind == IT_TOK && !it->optional) {
            pos++;
            continue;
        }
        if (it->kind != IT_PRED) break;
        Auto *B;
        if (it->neg && it->pattern) {
            B = negation_of(it);
        } else if (it->neg) {
            B = pred_automaton(it, FAIL, mode);
            if (B) B = complement1(B);
        } else {
            B = pred_automaton(it, ACCEPT, mode);
        }
        if (B) plist_push(&parts, shifted(B, pos));
    }
    Auto *P = A;
    if (parts.n) {
        PtrList all = {0};
        plist_push(&all, A);
        for (int k = 0; k < parts.n; k++) plist_push(&all, parts.a[k]);
        P = product((Auto **)all.a, all.n);
    }
    *imap_insert(&auto_cache, key, 3, NULL) = (intptr_t)P;
    return P;
}

// ----------------------------------------------------------------------------
// Continuations and the choices to compare with

typedef enum { C_FOLLOW, C_EXIT, C_PATH } ContKind;

typedef struct {
    ContKind kind;
    int name;           // C_FOLLOW, C_EXIT: the rule; C_PATH: the owner
    Path *path;
} Cont;

// Can what follows the choice take tokens that A accepts, from `js`?
static bool cont_call(const Cont *c, Auto *A, ISet js)
{
    if (c->kind == C_FOLLOW) {
        ISet u = unret(js);
        for (int k = 0; k < u.n; k++) {
            if (follows(c->name, A, u.a[k], 1)) return true;
        }
        return false;
    }
    if (c->kind == C_EXIT) {
        for (int k = 0; k < js.n; k++) {
            if (follows(c->name, A, js.a[k], 2)) return true;
        }
        return false;
    }
    return cont_full(c->name, c->path, A, js);
}

typedef enum { NM_ALT, NM_EXIT, NM_EXIT_NULL } NamedKind;

typedef struct {
    char *what;
    NamedKind kind;
    Alt *alt;
    Cont cont;
    int fname, fpos;
} Named;

typedef struct {
    Named *nm;
    Auto *A;
} NamedCtx;

static bool named_test(void *ctx)
{
    NamedCtx *c = ctx;
    Named *nm = c->nm;
    Auto *A = c->A;
    if (nm->kind == NM_ALT) {
        // Only tokens that its own predicates allow
        Auto *P = constrained(A, nm->alt);
        ISet js = ends_seq(nm->alt, 0, P, P->start);
        return has_full(js) || cont_call(&nm->cont, P, without_full(js));
    }
    if (nm->kind == NM_EXIT) return cont_call(&nm->cont, A, set1(A->start));
    // If the rule that the alternative starts with is null, so is the
    // alternative: what follows is compared with the test of that rule too
    int key[4] = {3, A->key, nm->fname, nm->fpos};
    intptr_t *v = imap_find(&auto_cache, key, 4);
    Auto *P;
    if (v) {
        P = (Auto *)*v;
    } else {
        P = product2(A, shifted(start_automaton(nm->fname, ACCEPT, mode),
            nm->fpos));
        *imap_insert(&auto_cache, key, 4, NULL) = (intptr_t)P;
    }
    return cont_call(&nm->cont, P, set1(P->start));
}

// ----------------------------------------------------------------------------
// The classification

static int count_tokens, count_keyword, count_predicate, count_hand,
    count_ordered, count_preferred, count_order, count_name;
static PtrList conflicts, listed;

static bool has_preds(Alt *alt)
{
    for (int j = 0; j < alt->n; j++) {
        Item *it = alt->items[j];
        if (it->kind == IT_PRED) return true;
        if (it->kind != IT_MARK && !(it->kind == IT_TOK && !it->optional)) {
            return false;
        }
    }
    return false;
}

// Does the alternative start with a function written by hand that decides
// itself whether it starts?
static bool by_hand(Alt *alt)
{
    for (int j = 0; j < alt->n; j++) {
        Item *it = alt->items[j];
        if (it->kind == IT_MARK || it->kind == IT_PRED) continue;
        if (it->kind == IT_CALL && syms[it->name].ext) {
            Extern *ext = syms[it->name].ext;
            return !ext->has_first && !ext->generated;
        }
        return false;
    }
    return false;
}

typedef struct {
    const char *what;
    char *tokens;
} Collision;

// The first choice of `named` that can take tokens that the test of `alt`
// accepts, with those tokens. The modes are those of the test and of the
// other choices.
static bool collide(SeqSet seqs, Alt *alt, Named *named, int nnamed,
    int test_mode, int other_mode, Collision *out)
{
    for (int x = 0; x < seqs.n; x++) {
        Auto *A = test_automaton(&seqs.a[x], alt, true, FAIL, test_mode);
        mode = other_mode;
        bool hit = false;
        for (int k = 0; k < nnamed && !hit; k++) {
            NamedCtx c = {&named[k], A};
            // A test that accepts at once takes whatever comes
            if (accepting(A, A->start) || query(named_test, &c)) {
                Str b = {0};
                bool any = false;
                for (int j = 0; j < seqs.a[x].len; j++) {
                    if (seqs.a[x].e[j] == S_END) continue;
                    if (any) str_addc(&b, ' ');
                    str_add(&b, syms[seqs.a[x].e[j]].name);
                    any = true;
                }
                out->what = named[k].what;
                out->tokens = any ? str_take(&b) : xstrdup("anything");
                hit = true;
            }
        }
        mode = MODE_ALL;
        if (hit) return true;
    }
    return false;
}

// How the test of `alt` is told apart from the other choices: "tokens"
// (NULL), "predicate", "keyword", "name", "preferred", "hand" or "order"
static const char *classify(SeqSet seqs, Alt *alt, Named *named, int nnamed,
    Collision *c)
{
    if (!collide(seqs, alt, named, nnamed, MODE_ALL, MODE_ALL, c)) {
        return has_preds(alt) ? "predicate" : NULL;
    }
    const char *kind = "order";
    Collision n2;
    if (!collide(seqs, alt, named, nnamed, MODE_NAMES, MODE_NAMES, &n2)) {
        // Only where a keyword is also a name: fine if the keyword wins,
        // but not if a name of the test takes a keyword that another choice
        // needs
        Collision n3;
        if (!collide(seqs, alt, named, nnamed, MODE_ALL, MODE_NAMES, &n3)) {
            return "keyword";
        }
        kind = "name";
        *c = n3;
    }
    if (alt->prefer) return "preferred";
    if (strcmp(kind, "order") == 0 && by_hand(alt) && !has_preds(alt)) {
        return "hand";
    }
    return kind;
}

static void note(const char *kind, Collision *c, const char *where, int line,
    const char *what)
{
    if (!kind) count_tokens++;
    else if (!strcmp(kind, "keyword")) count_keyword++;
    else if (!strcmp(kind, "predicate")) count_predicate++;
    else if (!strcmp(kind, "hand")) count_hand++;
    else if (!strcmp(kind, "ordered")) count_ordered++;
    else if (!strcmp(kind, "preferred")) count_preferred++;
    else if (!strcmp(kind, "order")) count_order++;
    else if (!strcmp(kind, "name")) count_name++;
    if (!kind) return;
    if (!strcmp(kind, "order") || !strcmp(kind, "name")
            || !strcmp(kind, "hand") || !strcmp(kind, "preferred")
            || !strcmp(kind, "keyword")) {
        char *msg = sfmt("%s (line %d): %s or %s: %s", where, line, what,
            c->what, c->tokens);
        if (!strcmp(kind, "name")) {
            plist_push(&conflicts, sfmt("%s (a name of the first takes a "
                "keyword of the second)", msg));
        } else if (!strcmp(kind, "order")) {
            plist_push(&conflicts, msg);
        } else {
            plist_push(&listed, sfmt("%s, by %s", msg, kind));
        }
    } else if (!strcmp(kind, "predicate") || !strcmp(kind, "ordered")) {
        plist_push(&listed, sfmt("%s (line %d): %s, by %s", where, line, what,
            kind));
    }
}

// ----------------------------------------------------------------------------
// Witnesses: tokens that take the search from one state to another

typedef struct {
    bool none;
    IntList w;          // token symbols
} Wit;

static IMap wit_memo;

static Wit *wit_none(void)
{
    Wit *w = xcalloc(1, sizeof(Wit));
    w->none = true;
    return w;
}

static Wit *wit_of(const IntList *l)
{
    Wit *w = xcalloc(1, sizeof(Wit));
    for (int k = 0; l && k < l->n; k++) ilist_push(&w->w, l->a[k]);
    return w;
}

static Wit *wit_cat(Wit *a, Wit *b)
{
    Wit *w = wit_of(&a->w);
    for (int k = 0; k < b->w.n; k++) ilist_push(&w->w, b->w.a[k]);
    return w;
}

static int token_of(int label, int name)
{
    if (name >= 0 && name != S_ANY && name != S_NAME && name != S_SEP
            && name != S_END && L_has(label, name)) {
        return name;
    }
    if (L_has(label, S_TK_NAME)) return S_TK_NAME;
    if (L_has(label, S_TK_NEWLINE)) return S_TK_NEWLINE;
    int best = -1;
    for (int s = 0; s < nsyms; s++) {
        if (L_has(label, s) && (best < 0 || sym_cmp(s, best) < 0)) best = s;
    }
    return best;
}

// The order of `sorted(states, key=str)`
static char *state_str(int x)
{
    if (is_ret(x)) return sfmt("Ret(%d)", unret1(x));
    return sfmt("%d", x);
}

static int cmp_state_str(const void *a, const void *b)
{
    char *x = state_str(*(const int *)a), *y = state_str(*(const int *)b);
    int r = strcmp(x, y);
    free(x);
    free(y);
    return r;
}

static int *sorted_states(ISet s)
{
    int *a = xmalloc((size_t)(s.n ? s.n : 1) * sizeof(int));
    if (s.n) memcpy(a, s.a, (size_t)s.n * sizeof(int));
    qsort(a, (size_t)s.n, sizeof(int), cmp_state_str);
    return a;
}

typedef ISet (*WStepFn)(void *ctx, int j);
typedef Wit *(*WitFn)(void *ctx, int j, int k, int budget);

// Tokens through repeated steps `f` (one step: `wit(j, k)`) from `s` to `t`
static Wit *wit_steps(WStepFn f, WitFn wit, void *ctx, int s, int t,
    int budget)
{
    IMap prev = {0};
    *imap_insert(&prev, &s, 1, NULL) = INTPTR_MIN;
    IntList todo = {0};
    ilist_push(&todo, s);
    for (int head = 0; head < todo.n; head++) {
        int j = todo.a[head];
        ISet r = f(ctx, j);
        for (int k = 0; k < r.n; k++) {
            bool created;
            intptr_t *v = imap_insert(&prev, &r.a[k], 1, &created);
            if (created) {
                *v = j;
                ilist_push(&todo, r.a[k]);
            }
        }
    }
    if (!imap_find(&prev, &t, 1)) return wit_none();
    IntList path = {0};
    ilist_push(&path, t);
    for (;;) {
        intptr_t p = *imap_find(&prev, &path.a[path.n-1], 1);
        if (p == INTPTR_MIN) break;
        ilist_push(&path, (int)p);
    }
    Wit *out = wit_of(NULL);
    for (int k = path.n - 1; k > 0; k--) {
        Wit *w = wit(ctx, path.a[k], path.a[k-1], budget);
        if (w->none) return w;
        out = wit_cat(out, w);
    }
    return out;
}

static Wit *wit_seq(Alt *items, int n, Auto *A, int s, int t, int budget);
static Wit *wit_item(Item *it, Auto *A, int s, int t, int budget);
static Wit *wit_name(int name, Auto *A, int s, int t, int budget);

static Wit *wit_seq1(Alt *items, int n, Auto *A, int s, int t, int budget)
{
    if (n >= items->n || items->items[n]->kind == IT_RESULT) {
        if (n < items->n) return t == RET(s) ? wit_of(NULL) : wit_none();
        return s == t ? wit_of(NULL) : wit_none();
    }
    Item *it = items->items[n];
    ISet ends = ends_item(it, A, s);
    int *order = sorted_states(ends);
    for (int k = 0; k < ends.n; k++) {
        int m = order[k];
        if (is_ret(m)) {
            if (m == t) {
                Wit *w = wit_item(it, A, s, m, budget);
                if (!w->none) return w;
            }
            continue;
        }
        if (m == FULL) {
            if (t == FULL) {
                Wit *w = wit_item(it, A, s, FULL, budget);
                if (!w->none) return w;
            }
            continue;
        }
        ISet rest = ends_seq(items, n + 1, A, m);
        if (!iset_has(rest, t)) continue;
        Wit *w1 = wit_item(it, A, s, m, budget);
        if (w1->none) continue;
        Wit *w2 = wit_seq(items, n + 1, A, m, t, budget);
        if (!w2->none) return wit_cat(w1, w2);
    }
    return wit_none();
}

static Wit *wit_seq(Alt *items, int n, Auto *A, int s, int t, int budget)
{
    int key[6] = {0, items->id, n, s, t, budget};
    intptr_t *v = imap_find(&wit_memo, key, 6);
    if (v) return (Wit *)*v;
    // No witness through a cycle
    *imap_insert(&wit_memo, key, 6, NULL) = (intptr_t)wit_none();
    Wit *w = wit_seq1(items, n, A, s, t, budget);
    *imap_insert(&wit_memo, key, 6, NULL) = (intptr_t)w;
    return w;
}

typedef struct {
    Item *it;
    Auto *A;
    int sep;            // the token of a list
} WCtx;

static ISet wgroup_f(void *ctx, int j)
{
    WCtx *c = ctx;
    if (j == FULL) return set0();
    ISetB b = {0};
    for (int a = 0; a < c->it->nalts; a++) {
        isetb_addset(&b, ends_seq(c->it->alts[a], 0, c->A, j));
    }
    return isetb_done(&b);
}

static Wit *wgroup_one(void *ctx, int j, int k, int budget)
{
    WCtx *c = ctx;
    for (int a = 0; a < c->it->nalts; a++) {
        if (iset_has(ends_seq(c->it->alts[a], 0, c->A, j), k)) {
            Wit *w = wit_seq(c->it->alts[a], 0, c->A, j, k, budget);
            if (!w->none) return w;
        }
    }
    return wit_none();
}

static ISet wname_f(void *ctx, int j)
{
    WCtx *c = ctx;
    if (j == FULL) return set0();
    return ends_name(c->it->name, c->A, j);
}

static Wit *wname_one(void *ctx, int j, int k, int budget)
{
    WCtx *c = ctx;
    return wit_name(c->it->name, c->A, j, k, budget);
}

static ISet wsep_f(void *ctx, int j)
{
    WCtx *c = ctx;
    if (j == FULL) return set0();
    ISet st = step(c->A, j, c->sep);
    ISetB b = {0};
    for (int k = 0; k < st.n; k++) {
        if (st.a[k] == FULL) isetb_add(&b, FULL);
        else isetb_addset(&b, ends_name(c->it->name, c->A, st.a[k]));
    }
    return isetb_done(&b);
}

static Wit *wit_tok(int tok, bool optional, Auto *A, int s, int t)
{
    if (optional && s == t) return wit_of(NULL);
    int n;
    const Trans *tr = trans(A, s, &n);
    int ts = tokset(tok);
    for (int k = 0; k < n; k++) {
        int y = L_and(tr[k].label, ts);
        int u = accepting(A, tr[k].next) ? FULL : tr[k].next;
        if (y && u == t) {
            IntList l = {0};
            ilist_push(&l, token_of(y, tok));
            return wit_of(&l);
        }
    }
    return wit_none();
}

static Wit *wsep_two(void *ctx, int j, int k, int budget)
{
    WCtx *c = ctx;
    ISet st = step(c->A, j, c->sep);
    for (int m = 0; m < st.n; m++) {
        int u = st.a[m];
        if (u == FULL && k == FULL) return wit_tok(c->it->sep, false, c->A, j, FULL);
        if (u != FULL && iset_has(ends_name(c->it->name, c->A, u), k)) {
            Wit *w = wit_name(c->it->name, c->A, u, k, budget);
            if (!w->none) {
                return wit_cat(wit_tok(c->it->sep, false, c->A, j, u), w);
            }
        }
    }
    return wit_none();
}

static Wit *wit_item(Item *it, Auto *A, int s, int t, int budget)
{
    if (it->kind == IT_MARK || it->kind == IT_PRED) {
        return s == t ? wit_of(NULL) : wit_none();
    }
    if (it->kind == IT_TOK) return wit_tok(it->name, it->optional, A, s, t);
    WCtx c = {it, A, 0};
    if (it->kind == IT_GROUP) {
        if ((it->suffix == '?' || it->suffix == '*') && s == t) return wit_of(NULL);
        if (it->suffix == '*') return wit_steps(wgroup_f, wgroup_one, &c, s, t, budget);
        return wgroup_one(&c, s, t, budget);
    }
    if ((it->suffix == '?' || it->suffix == '*') && s == t) return wit_of(NULL);
    if (it->suffix == '*' || it->suffix == '%' || it->suffix == '+') {
        if (it->suffix == '*') return wit_steps(wname_f, wname_one, &c, s, t, budget);
        if (it->suffix == '+') {
            ISet f = wname_f(&c, s);
            int *order = sorted_states(f);
            for (int k = 0; k < f.n; k++) {
                int u = order[k];
                Wit *w1 = wname_one(&c, s, u, budget);
                if (w1->none) continue;
                if (u == t) return w1;
                if (u == FULL) continue;
                Wit *w2 = wit_steps(wname_f, wname_one, &c, u, t, budget);
                if (!w2->none) return wit_cat(w1, w2);
            }
            return wit_none();
        }
        c.sep = tokset(it->sep);
        ISet ms = ends_name(it->name, A, s);
        for (int k = 0; k < ms.n; k++) {
            int m = ms.a[k];
            Wit *w = wit_name(it->name, A, s, m, budget);
            if (w->none) continue;
            if (m == t) return w;
            if (m != FULL) {
                Wit *w2 = wit_steps(wsep_f, wsep_two, &c, m, t, budget);
                if (!w2->none) return wit_cat(w, w2);
            }
        }
        return wit_none();
    }
    return wit_name(it->name, A, s, t, budget);
}

typedef struct {
    Auto *A;
    int first;
} WAny;

static ISet wany_f(void *ctx, int j)
{
    WAny *c = ctx;
    if (j == FULL) return set0();
    return step(c->A, j, L_ALL);
}

static Wit *wany_one(void *ctx, int j, int k, int budget)
{
    WAny *c = ctx;
    (void)budget;
    int n;
    const Trans *tr = trans(c->A, j, &n);
    for (int m = 0; m < n; m++) {
        int u = accepting(c->A, tr[m].next) ? FULL : tr[m].next;
        if (L_meets(tr[m].label, L_ALL) && u == k) {
            IntList l = {0};
            ilist_push(&l, token_of(L_and(tr[m].label, L_ALL), -1));
            return wit_of(&l);
        }
    }
    return wit_none();
}

static Wit *wit_name1(int name, Auto *A, int s, int t, int budget)
{
    Extern *ext = syms[name].ext;
    if (syms[name].rule || ext->has_alts) {
        int nalts;
        Alt **alts = body_alts(name, &nalts);
        for (int a = 0; a < nalts; a++) {
            ISet ends = ends_seq(alts[a], 0, A, s);
            int us[2] = {t, RET(t)};
            int nu = t != FULL ? 2 : 1;
            for (int k = 0; k < nu; k++) {
                if (iset_has(ends, us[k])) {
                    Wit *w = wit_seq(alts[a], 0, A, s, us[k], budget);
                    if (!w->none) return w;
                }
            }
        }
        return wit_none();
    }
    // A function written by hand that is not described
    int first = ext->has_first ? ext_first_label(ext) : L_ALL;
    int n;
    const Trans *tr = trans(A, s, &n);
    if (ext->single) {
        for (int k = 0; k < n; k++) {
            int u = accepting(A, tr[k].next) ? FULL : tr[k].next;
            if (L_meets(tr[k].label, first) && u == t) {
                IntList l = {0};
                ilist_push(&l, token_of(L_and(tr[k].label, first), -1));
                return wit_of(&l);
            }
        }
        return wit_none();
    }
    for (int k = 0; k < n; k++) {
        int u = accepting(A, tr[k].next) ? FULL : tr[k].next;
        if (!L_meets(tr[k].label, first)) continue;
        IntList l = {0};
        ilist_push(&l, token_of(L_and(tr[k].label, first), -1));
        Wit *w = wit_of(&l);
        if (u == t) return w;
        if (u != FULL) {
            WAny c = {A, L_ALL};
            Wit *w2 = wit_steps(wany_f, wany_one, &c, u, t, budget);
            if (!w2->none) return wit_cat(w, w2);
        }
    }
    return wit_none();
}

static Wit *wit_name(int name, Auto *A, int s, int t, int budget)
{
    if (budget <= 0) return wit_none();
    budget--;
    int key[5] = {1, name, s, t, budget};
    intptr_t *v = imap_find(&wit_memo, key, 5);
    if (v) return (Wit *)*v;
    *imap_insert(&wit_memo, key, 5, NULL) = (intptr_t)wit_none();
    Wit *w = wit_name1(name, A, s, t, budget);
    *imap_insert(&wit_memo, key, 5, NULL) = (intptr_t)w;
    return w;
}

// Tokens as they could be written
static char *spell(Wit *w)
{
    Str b = {0};
    for (int k = 0; k < w->w.n; k++) {
        int t = w->w.a[k];
        if (k) str_addc(&b, ' ');
        if (t < 0) {
            str_add(&b, "...");
            continue;
        }
        if (syms[t].base >= 0) t = syms[t].base;
        const char *name = syms[t].name;
        int alias = alias_of_sym(t);
        if (!strcmp(name, "TK_NAME")) str_add(&b, "a");
        else if (!strcmp(name, "TK_INTEGER")) str_add(&b, "1");
        else if (!strcmp(name, "TK_REAL")) str_add(&b, "1.0");
        else if (!strcmp(name, "TK_STRING")) str_add(&b, "'s'");
        else if (!strcmp(name, "TK_NEWLINE")) str_add(&b, "\\n");
        else if (!strcmp(name, "TK_LABEL")) str_add(&b, "10");
        else if (!strcmp(name, "TK_DEF_OP")) str_add(&b, ".op.");
        else if (!strcmp(name, "END_OF_FILE")) str_add(&b, "<end>");
        else if (alias >= 0) str_add(&b, G.alias_text[alias]);
        else if (!strncmp(name, "KW_", 3)) {
            for (const char *p = name + 3; *p; p++) {
                char ch = *p;
                if (ch >= 'A' && ch <= 'Z') ch = (char)(ch - 'A' + 'a');
                str_addc(&b, ch);
            }
        } else {
            str_add(&b, name);
        }
    }
    return str_take(&b);
}

typedef struct {
    Alt *alt;
    Auto *A;
    const Cont *cont;
    Wit *result;
} WitnessCtx;

// Tokens of `alt` that the automaton accepts; "..." if what follows the
// alternative is needed
static bool witness(void *ctx)
{
    WitnessCtx *c = ctx;
    Auto *A = c->A;
    ISet js = ends_seq(c->alt, 0, A, A->start);
    static const int budgets[] = {3, 6, 12, 24, 48};
    for (int b = 0; b < 5; b++) {
        free(wit_memo.t);
        memset(&wit_memo, 0, sizeof(wit_memo));
        if (has_full(js)) {
            Wit *w = wit_seq(c->alt, 0, A, A->start, FULL, budgets[b]);
            if (!w->none) {
                c->result = w;
                return true;
            }
            continue;
        }
        ISet rest = without_full(js);
        int *order = sorted_states(rest);
        for (int k = 0; k < rest.n; k++) {
            int j = order[k];
            if (cont_call(c->cont, A, set1(j))) {
                Wit *w = wit_seq(c->alt, 0, A, A->start, j, budgets[b]);
                if (!w->none) {
                    IntList dots = {0};
                    ilist_push(&dots, -1);
                    c->result = wit_cat(w, wit_of(&dots));
                    return true;
                }
            }
        }
    }
    c->result = NULL;
    return false;
}

// Is the predicate `alt[n]` `&rule` right before a call of that rule? It is
// the test of the rule, which every input of the rule passes.
static bool own_test(Alt *alt, int n)
{
    Item *p = alt->items[n];
    if (p->name < 0 || !syms[p->name].rule) return false;
    for (int j = n + 1; j < alt->n; j++) {
        Item *it = alt->items[j];
        if (it->kind == IT_MARK) continue;
        return it->kind == IT_CALL && it->name == p->name && !it->suffix;
    }
    return false;
}

typedef struct {
    Alt *alt;
    Auto *C;
    const Cont *cont;
} CompleteCtx;

static bool complete_test(void *ctx)
{
    CompleteCtx *c = ctx;
    ISet js = ends_seq(c->alt, 0, c->C, c->C->start);
    return has_full(js) || cont_call(c->cont, c->C, without_full(js));
}

// Does every input that `alt` (followed by `cont`) can take pass its test,
// or the test of another alternative of the choice? Only the predicates can
// make it fail.
static void complete(SeqSet seqs, Alt *alt, Alt **alts, Decision *decisions,
    int nalts, int self, const Cont *cont, const char *where, int line,
    const char *what)
{
    bool any = false;
    if (has_preds(alt)) {
        for (int n = 0; n < alt->n && !any; n++) {
            Item *it = alt->items[n];
            any = it->kind == IT_PRED && !it->neg && !own_test(alt, n);
        }
    }
    if (!any) return;
    // A negative pattern says which tokens the alternative leaves to the
    // other choices
    PtrList tests = {0};
    for (int x = 0; x < seqs.n; x++) {
        plist_push(&tests, test_automaton(&seqs.a[x], alt, false, ACCEPT, mode));
    }
    for (int m = 0; m < nalts; m++) {
        if (m == self) continue;
        SeqSet xs = decisions[m].seqs;
        for (int x = 0; x < xs.n; x++) {
            plist_push(&tests, test_automaton(&xs.a[x], alts[m], true, ACCEPT,
                mode));
        }
    }
    Auto *C = complement((Auto **)tests.a, tests.n);
    CompleteCtx cc = {alt, C, cont};
    if (!C->dead && query(complete_test, &cc)) {
        WitnessCtx wc = {alt, C, cont, NULL};
        query(witness, &wc);
        plist_push(&conflicts, sfmt("%s (line %d): %s can take tokens that "
            "its test rejects: %s", where, line, what,
            wc.result && wc.result->w.n ? spell(wc.result) : "?"));
    }
}

static int alt_line(Alt *alt, int line)
{
    for (int j = 0; j < alt->n; j++) {
        if (alt->items[j]->line) return alt->items[j]->line;
    }
    return line;
}

// The alternatives `alts`, in order; `cont`: can what follows the choice
// take tokens; `exit`: the same if none of them is taken (NULL if one has
// to be)
static void check_choice(Alt **alts, int nalts, const Cont *cont,
    const Cont *exit, const char *where, int line)
{
    Decision *decisions = tests_of(alts, nalts, where, line);
    for (int n = 0; n < nalts; n++) {
        Alt *alt = alts[n];
        Decision *d = &decisions[n];
        Named *named = xcalloc((size_t)nalts + 1, sizeof(Named));
        int nnamed = 0;
        bool cond = condition(d->seqs, d->preds, d->npreds) != NULL;
        if (cond) {
            for (int m = n + 1; m < nalts; m++) {
                Named *nm = &named[nnamed++];
                nm->what = sfmt("alternative %d", m + 1);
                nm->kind = NM_ALT;
                nm->alt = alts[m];
                nm->cont = *cont;
            }
        }
        if (exit) {
            Named *nm = &named[nnamed++];
            nm->what = "what follows";
            nm->cont = *exit;
            if (null_start(alt, &nm->fname, &nm->fpos)) nm->kind = NM_EXIT_NULL;
            else nm->kind = NM_EXIT;
        }
        const char *kind = NULL;
        Collision c = {NULL, NULL};
        if (nnamed) kind = classify(d->seqs, alt, named, nnamed, &c);
        if (alt->prefer && (!kind || strcmp(kind, "preferred") != 0)) {
            error_at(alt_line(alt, line), "%s: alternative %d has %%prefer, "
                "but no later choice can take what it takes", where, n + 1);
        }
        char *what = sfmt("alternative %d", n + 1);
        note(kind, &c, where, alt_line(alt, line), what);
        if (cond) {
            complete(d->seqs, alt, alts, decisions, nalts, n, cont, where,
                alt_line(alt, line), what);
        }
    }
}

static SeqSet single_seqs(int t, bool with_end)
{
    SeqSet s;
    s.a = xcalloc(1, sizeof(Seq));
    s.a[0].e[s.a[0].len++] = (short)t;
    if (with_end) s.a[0].e[s.a[0].len++] = (short)S_END;
    s.n = 1;
    return s;
}

static void check_items(Alt *items, Path *path, int owner, const char *where)
{
    for (int n = 0; n < items->n; n++) {
        Item *it = items->items[n];
        if (it->kind == IT_RESULT) break;
        Path *rest = cons_path(items, n + 1, path);
        Cont after = {C_PATH, owner, rest};
        Named named;
        memset(&named, 0, sizeof(named));
        named.what = "what follows";
        named.kind = NM_EXIT;
        named.cont = after;
        Alt empty;
        memset(&empty, 0, sizeof(empty));
        empty.id = -1;
        Collision c = {NULL, NULL};
        if (it->kind == IT_TOK && it->optional) {
            const char *kind = classify(single_seqs(it->name, false), &empty,
                &named, 1, &c);
            note(kind, &c, where, it->line, syms[it->name].name);
        } else if (it->kind == IT_CALL && it->suffix == '%') {
            const char *kind = classify(single_seqs(it->sep, false), &empty,
                &named, 1, &c);
            note(kind, &c, where, it->line, sfmt("%s %% %s",
                syms[it->name].name, syms[it->sep].name));
        } else if (it->kind == IT_CALL && it->suffix == '?'
                && syms[it->name].ext && syms[it->name].ext->has_first) {
            Extern *ext = syms[it->name].ext;
            SeqSet seqs;
            seqs.a = xcalloc((size_t)(ext->nfirst ? ext->nfirst : 1), sizeof(Seq));
            seqs.n = 0;
            for (int k = 0; k < ext->nfirst; k++) {
                Seq s;
                memset(&s, 0, sizeof(s));
                s.e[s.len++] = (short)ext->first[k];
                s.e[s.len++] = (short)S_END;
                bool dup = false;
                for (int m = 0; m < seqs.n; m++) dup = dup || seq_cmp(&seqs.a[m], &s) == 0;
                if (!dup) seqs.a[seqs.n++] = s;
            }
            qsort(seqs.a, (size_t)seqs.n, sizeof(Seq), cmp_seq_q);
            const char *kind = classify(seqs, &empty, &named, 1, &c);
            note(kind, &c, where, it->line, sfmt("%s?", syms[it->name].name));
        } else if (it->kind == IT_GROUP) {
            Path *inner = cons_path(items, it->suffix == '*' ? n : n + 1, path);
            Cont cont = {C_PATH, owner, inner};
            if (it->ordered) {
                note("ordered", NULL, where, it->line, "( A / B )");
            } else {
                check_choice(it->alts, it->nalts, &cont, it->suffix ? &after
                    : NULL, sfmt("%s, group", where), it->line);
            }
            for (int a = 0; a < it->nalts; a++) {
                check_items(it->alts[a], inner, owner, where);
            }
        }
    }
}

// ----------------------------------------------------------------------------
// The sites: the calls of each rule, with what follows them

static void add_site(int name, int owner, Path *after, Path *exit,
    Item **preds, int npreds)
{
    Sites *ss = &sites[name];
    if (ss->n == ss->cap) {
        ss->cap = ss->cap ? 2 * ss->cap : 4;
        ss->a = xrealloc(ss->a, (size_t)ss->cap * sizeof(Site));
    }
    Site *s = &ss->a[ss->n++];
    s->owner = owner;
    s->after = after;
    s->exit = exit;
    s->preds = preds;
    s->npreds = npreds;
}

// The calls in `items`, with their continuations; `loop` is the
// continuation after the repeated group whose alternative `items` is
static void find_sites(Alt *items, Path *path, int owner, Path *loop)
{
    int nconsuming = 0;
    Item *only = NULL;
    for (int j = 0; j < items->n; j++) {
        ItemKind k = items->items[j]->kind;
        if (k != IT_MARK && k != IT_PRED && k != IT_RESULT) {
            nconsuming++;
            only = items->items[j];
        }
    }
    bool alone_possible = nconsuming == 1;
    for (int n = 0; n < items->n; n++) {
        Item *it = items->items[n];
        if (it->kind == IT_RESULT) break;
        if (it->kind == IT_CALL) {
            Path *after;
            if (it->suffix == '+') {
                // The first one has to be there; the others are `x*`
                add_site(it->name, owner, cons_path(items, n, path), NULL,
                    NULL, 0);
                after = cons_path(items, n, path);
            } else if (it->suffix == '*') {
                after = cons_path(items, n, path);
            } else if (it->suffix == '%') {
                int key[2] = {items->id, n};
                intptr_t *v = imap_find(&sep_tails, key, 2);
                Alt *tail;
                if (v) {
                    tail = (Alt *)*v;
                } else {
                    tail = new_alt();
                    Item *g = new_item(IT_GROUP, it->line);
                    g->suffix = '*';
                    Alt *ga = new_alt();
                    Item *tok = new_item(IT_TOK, it->line);
                    tok->name = it->sep;
                    Item *call = new_item(IT_CALL, it->line);
                    call->name = it->name;
                    call->args = it->args;
                    alt_push(ga, tok);
                    alt_push(ga, call);
                    g->alts = xmalloc(sizeof(Alt *));
                    g->alts[0] = ga;
                    g->nalts = 1;
                    alt_push(tail, g);
                    for (int j = n + 1; j < items->n; j++) {
                        alt_push(tail, items->items[j]);
                    }
                    *imap_insert(&sep_tails, key, 2, NULL) = (intptr_t)tail;
                }
                after = cons_path(tail, 0, path);
            } else {
                after = cons_path(items, n + 1, path);
            }
            bool alone = alone_possible && only == it;
            Path *exit;
            if (it->required) {
                // If the call takes no tokens, it is an error
                exit = NULL;
            } else if (loop && alone) {
                exit = loop;
            } else if (!path && (alone || it->propagate)
                    && syms[owner].rule) {
                // Null if the call is: the rule is null
                exit = PATH_RULE;
            } else if (!syms[owner].rule && !it->suffix
                    && !syms[owner].ext->generated) {
                // If the call takes no tokens, the function written by hand
                // goes on as it decides
                exit = NULL;
            } else {
                exit = cons_path(items, n + 1, path);
            }
            // The predicates right before the call, which the tokens of its
            // null exit have to pass too
            PtrList preds = {0};
            for (int j = n - 1; j >= 0; j--) {
                Item *p = items->items[j];
                if (p->kind == IT_PRED) plist_push(&preds, p);
                else if (p->kind != IT_MARK) break;
            }
            add_site(it->name, owner, after, exit,
                preds.n && exit ? (Item **)preds.a : NULL,
                preds.n && exit ? preds.n : 0);
        } else if (it->kind == IT_GROUP) {
            Path *inner, *lp;
            if (it->suffix == '*') {
                inner = cons_path(items, n, path);
                lp = cons_path(items, n + 1, path);
            } else {
                inner = cons_path(items, n + 1, path);
                lp = NULL;
            }
            for (int a = 0; a < it->nalts; a++) {
                find_sites(it->alts[a], inner, owner, lp);
            }
        }
    }
}

// ----------------------------------------------------------------------------

int check_grammar(void)
{
    precise = true;
    W = (nsyms + 63) / 64;
    uint64_t *zero = xcalloc((size_t)W, sizeof(uint64_t));
    label_intern(zero);     // 0: the empty set
    IntList all = {0};
    for (int k = 0; k < G.ntokens; k++) ilist_push(&all, G.token_syms[k]);
    for (int v = 0; v < value_bases.n; v++) {
        SymInfo *b = &syms[value_bases.a[v]];
        for (int k = 0; k < b->nvalue; k++) ilist_push(&all, b->value[k]);
    }
    L_ALL = label_of_syms(all.a, all.n);
    for (int m = 0; m < 2; m++) {
        toksets[m] = xmalloc((size_t)nsyms * sizeof(int));
        for (int k = 0; k < nsyms; k++) toksets[m][k] = -1;
    }
    mode = MODE_ALL;
    sites = xcalloc((size_t)nsyms, sizeof(Sites));
    for (int r = 0; r < G.rules.n; r++) {
        Rule *rule = G.rules.a[r];
        for (int a = 0; a < rule->nalts; a++) {
            find_sites(rule->alts[a], NULL, rule->name, NULL);
        }
    }
    for (int e = 0; e < G.externs.n; e++) {
        Extern *ext = syms[G.externs.a[e]].ext;
        if (!ext->has_alts) continue;
        for (int a = 0; a < ext->nalts; a++) {
            find_sites(ext->alts[a], NULL, G.externs.a[e], NULL);
        }
    }
    int nbodies = G.rules.n + G.externs.n;
    for (int b = 0; b < nbodies; b++) {
        int name;
        Alt **alts;
        int nalts;
        const char *where;
        if (b < G.rules.n) {
            Rule *rule = G.rules.a[b];
            name = rule->name;
            alts = rule->alts;
            nalts = rule->nalts;
        } else {
            name = G.externs.a[b - G.rules.n];
            Extern *ext = syms[name].ext;
            if (!ext->has_alts) continue;
            alts = ext->alts;
            nalts = ext->nalts;
        }
        if (syms[name].rule) {
            Rule *r = syms[name].rule;
            where = sfmt("rule %s", syms[name].name);
            Cont cont = {C_FOLLOW, name, NULL};
            Cont exit = {C_EXIT, name, NULL};
            check_choice(alts, nalts, &cont, r->nullable ? &exit : NULL, where,
                r->line);
        } else if (syms[name].ext->generated) {
            where = sfmt("operators %s", syms[name].name);
        } else {
            // The choices of a function written by hand
            continue;
        }
        for (int a = 0; a < nalts; a++) check_items(alts[a], NULL, name, where);
    }
    precise = false;
    return conflicts.n;
}

void print_conflicts(void)
{
    for (int k = 0; k < conflicts.n; k++) {
        fprintf(stderr, "llgen: %s\n", (char *)conflicts.a[k]);
    }
}

void print_listed(void)
{
    for (int k = 0; k < listed.n; k++) printf("%s\n", (char *)listed.a[k]);
    // The counts, by the name of the kind
    struct { const char *name; int n; } counts[] = {
        {"hand", count_hand}, {"keyword", count_keyword},
        {"name", count_name}, {"order", count_order},
        {"ordered", count_ordered}, {"predicate", count_predicate},
        {"preferred", count_preferred}, {"tokens", count_tokens},
    };
    printf("choices: ");
    bool any = false;
    for (size_t k = 0; k < sizeof(counts) / sizeof(counts[0]); k++) {
        if (!counts[k].n) continue;
        if (any) printf(", ");
        printf("%d %s", counts[k].n, counts[k].name);
        any = true;
    }
    printf("\n");
}
