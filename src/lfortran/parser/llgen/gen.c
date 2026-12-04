// The generator: the token sequences that the alternatives start with, the
// tests that choose between them, and the generated C++ code

#include "llgen.h"
#include <base/regex.h>

#include <base/stdarg.h>

bool precise;
IntList value_bases;

static Regex *re_value, *re_at, *re_hook_at, *re_args_at, *re_size_t_s;

// ----------------------------------------------------------------------------
// Names

bool is_rule(int name)
{
    return syms[name].rule != NULL;
}

bool body_has_alts(int name)
{
    return syms[name].rule || (syms[name].ext && syms[name].ext->has_alts);
}

Alt **body_alts(int name, int *nalts)
{
    if (syms[name].rule) {
        *nalts = syms[name].rule->nalts;
        return syms[name].rule->alts;
    }
    *nalts = syms[name].ext->nalts;
    return syms[name].ext->alts;
}

const char *call_type(int name)
{
    if (syms[name].rule) return syms[name].rule->type;
    return syms[name].ext->type;
}

static bool is_nullable_rule(int name)
{
    return syms[name].rule && syms[name].rule->nullable;
}

static bool is_pure_pattern(const Item *it)
{
    return it->kind == IT_PRED && it->pattern && !it->neg && !has_value(it);
}

// ----------------------------------------------------------------------------
// The order of the symbols: by their names

static int *rank;
static int nranked;

static int cmp_names(const void *a, const void *b)
{
    return base_strcmp(syms[*(const int *)a].name, syms[*(const int *)b].name);
}

static void compute_ranks(void)
{
    int *order = arena_new_array(perm, int, nsyms);
    for (int k = 0; k < nsyms; k++) order[k] = k;
    base_sort(order, (size_t)nsyms, sizeof(int), cmp_names);
    rank = arena_new_array(perm, int, nsyms);
    for (int k = 0; k < nsyms; k++) rank[order[k]] = k;
    nranked = nsyms;
}

int sym_cmp(int a, int b)
{
    if (a == b) return 0;
    if (nranked != nsyms) compute_ranks();
    return rank[a] < rank[b] ? -1 : 1;
}

// ----------------------------------------------------------------------------
// Sets of token sequences

int seq_cmp(const Seq *a, const Seq *b)
{
    int n = a->len < b->len ? a->len : b->len;
    for (int k = 0; k < n; k++) {
        int c = sym_cmp(a->e[k], b->e[k]);
        if (c) return c;
    }
    return (int)a->len - (int)b->len;
}

int seq_qcmp(const void *a, const void *b)
{
    return seq_cmp(a, b);
}

DEFINE_VECTOR_FOR_TYPE(Seq, SeqBuf)

static void sb_addset(SeqBuf *b, SeqSet s)
{
    for (int k = 0; k < s.n; k++) SeqBuf_push_back(perm, b, s.a[k]);
}

static SeqSet sb_done(SeqBuf *b)
{
    SeqSet s;
    if (b->size) base_sort(b->data, (size_t)b->size, sizeof(Seq), seq_qcmp);
    int m = 0;
    for (int k = 0; k < (int)b->size; k++) {
        if (m == 0 || seq_cmp(&b->data[m-1], &b->data[k]) != 0) b->data[m++] = b->data[k];
    }
    s.a = b->data;
    s.n = m;
    b->data = NULL;
    b->size = b->max = 0;
    return s;
}

bool seqset_eq(SeqSet a, SeqSet b)
{
    if (a.n != b.n) return false;
    for (int k = 0; k < a.n; k++) {
        if (seq_cmp(&a.a[k], &b.a[k]) != 0) return false;
    }
    return true;
}

static bool seqset_has(SeqSet s, const Seq *x)
{
    int lo = 0, hi = s.n;
    while (lo < hi) {
        int mid = (lo + hi) / 2;
        if (seq_cmp(&s.a[mid], x) < 0) lo = mid + 1;
        else hi = mid;
    }
    return lo < s.n && seq_cmp(&s.a[lo], x) == 0;
}

static Seq seq1(int e)
{
    Seq s;
    base_memset(&s, 0, sizeof(s));
    s.len = 1;
    s.e[0] = (short)e;
    return s;
}

static Seq seq0(void)
{
    Seq s;
    base_memset(&s, 0, sizeof(s));
    return s;
}

// (t, END)[:k]
static Seq seq_tok_end(int t, int k)
{
    Seq s = seq0();
    s.e[s.len++] = (short)t;
    if (k > 1) s.e[s.len++] = (short)S_END;
    return s;
}

// ----------------------------------------------------------------------------
// The token sequences that an item, a sequence or a rule can start with. A
// sequence shorter than `k` that does not end with END was cut by the end
// of the rule: what follows is not known either.

static IMap first_memo;     // (name, k, precise) -> index in first_store
static IMap first_busy;
static SeqSet *first_store;
static int nfirst_store;
static SeqSet *first_fix[MAX_LOOKAHEAD + 1];     // by name
static bool *in_fix[MAX_LOOKAHEAD + 1];

static SeqSet first_item(Item *it, int k);
static void first_table(int k);

static SeqSet first_rule(int name, int k)
{
    if (precise && body_has_alts(name)) {
        first_table(k);
        return first_fix[k][name];
    }
    int key[3] = {name, k, precise};
    intptr_t *v = imap_find(&first_memo, key, 3);
    if (v) return first_store[*v];
    intptr_t *b = imap_find(&first_busy, key, 3);
    if (b && *b) {
        SeqBuf sb = {0};
        Seq e = seq1(S_END);
        SeqBuf_push_back(perm, &sb, e);
        return sb_done(&sb);
    }
    *imap_insert(&first_busy, key, 3, NULL) = 1;
    SeqBuf sb = {0};
    if (syms[name].rule || (precise && syms[name].ext->has_alts)) {
        int nalts;
        Alt **alts = body_alts(name, &nalts);
        for (int a = 0; a < nalts; a++) sb_addset(&sb, first_seq(alts[a], k));
    } else {
        Extern *ext = syms[name].ext;
        if (!ext->has_first) {
            Seq e = seq1(S_END);
            SeqBuf_push_back(perm, &sb, e);
        } else if (ext->single) {
            for (int t = 0; t < ext->nfirst; t++) {
                Seq e = seq1(ext->first[t]);
                SeqBuf_push_back(perm, &sb, e);
            }
        } else {
            for (int t = 0; t < ext->nfirst; t++) {
                Seq e = seq_tok_end(ext->first[t], k);
                SeqBuf_push_back(perm, &sb, e);
            }
        }
    }
    SeqSet f = sb_done(&sb);
    *imap_insert(&first_busy, key, 3, NULL) = 0;
    first_store = arena_realloc(perm, first_store,
        (size_t)nfirst_store * sizeof(SeqSet),
        (size_t)(nfirst_store + 1) * sizeof(SeqSet));
    first_store[nfirst_store] = f;
    *imap_insert(&first_memo, key, 3, NULL) = nfirst_store++;
    return f;
}

// The set of sequences; an empty sequence means that the item can be absent
static SeqSet first_item(Item *it, int k)
{
    SeqBuf sb = {0};
    if (it->kind == IT_TOK) {
        Seq s = seq1(it->name);
        SeqBuf_push_back(perm, &sb, s);
        if (it->optional) {
            s = seq0();
            SeqBuf_push_back(perm, &sb, s);
        }
        return sb_done(&sb);
    }
    if (it->kind == IT_CALL) {
        SeqSet f = first_rule(it->name, k);
        if (it->suffix == '%' || it->suffix == '+') {
            for (int j = 0; j < f.n; j++) {
                Seq t = f.a[j];
                if (!(t.len >= k || (t.len > 0 && t.e[t.len-1] == S_END))) {
                    t.e[t.len++] = (short)S_END;
                }
                SeqBuf_push_back(perm, &sb, t);
            }
            return sb_done(&sb);
        }
        sb_addset(&sb, f);
        if (it->suffix) {
            Seq s = seq0();
            SeqBuf_push_back(perm, &sb, s);
        }
        return sb_done(&sb);
    }
    if (it->kind == IT_GROUP) {
        for (int a = 0; a < it->nalts; a++) {
            sb_addset(&sb, first_seq(it->alts[a], k));
        }
        if (it->suffix) {
            Seq s = seq0();
            SeqBuf_push_back(perm, &sb, s);
        }
        return sb_done(&sb);
    }
    if (it->kind == IT_PRED && it->pattern && !it->neg) {
        // What follows has to match the pattern
        for (int a = 0; a < it->pattern->nalts; a++) {
            Seq s = seq0();
            int n = it->pattern->lens[a];
            for (int j = 0; j <= n && s.len < k; j++) {
                s.e[s.len++] = (short)(j < n ? it->pattern->alts[a][j] : S_END);
            }
            SeqBuf_push_back(perm, &sb, s);
        }
        return sb_done(&sb);
    }
    Seq s = seq0();
    SeqBuf_push_back(perm, &sb, s);
    return sb_done(&sb);
}

SeqSet first_seq(Alt *items, int k)
{
    SeqBuf partial = {0}, done = {0};
    Seq empty = seq0();
    SeqBuf_push_back(perm, &partial, empty);
    SeqSet part = sb_done(&partial);
    for (int n = 0; n < items->n; n++) {
        Item *it = items->items[n];
        if (it->kind == IT_RESULT) break;
        if (it->kind == IT_MARK || (it->kind == IT_PRED
                && !is_pure_pattern(it))) {
            continue;
        }
        SeqSet f = first_item(it, k);
        SeqBuf nw = {0};
        for (int a = 0; a < part.n; a++) {
            for (int b = 0; b < f.n; b++) {
                const Seq *t = &part.a[a], *u = &f.a[b];
                if (u->len == 0) {
                    SeqBuf_push_back(perm, &nw, *t);
                    continue;
                }
                Seq v = *t;
                for (int j = 0; j < u->len && v.len < k; j++) {
                    v.e[v.len++] = u->e[j];
                }
                if (v.len >= k || v.e[v.len-1] == S_END) SeqBuf_push_back(perm, &done, v);
                else SeqBuf_push_back(perm, &nw, v);
            }
        }
        part = sb_done(&nw);
        if (it->kind == IT_PRED || part.n == 0) {
            // A pattern says what follows; nothing more to add
            sb_addset(&done, part);
            part.n = 0;
            break;
        }
    }
    sb_addset(&done, part);
    return sb_done(&done);
}

// The first `k` tokens of every rule and described function, as the least
// fixed point (precise mode)
static void first_table(int k)
{
    if (first_fix[k]) return;
    first_fix[k] = arena_new_array_zero(perm, SeqSet, nsyms);
    in_fix[k] = arena_new_array_zero(perm, bool, nsyms);
    IntList names = {0};
    for (int r = 0; r < (int)G.rules.size; r++) {
        IntList_push_back(perm, &names, ((Rule *)G.rules.data[r])->name);
    }
    for (int e = 0; e < (int)G.externs.size; e++) {
        if (syms[G.externs.data[e]].ext->has_alts) {
            IntList_push_back(perm, &names, G.externs.data[e]);
        }
    }
    for (int j = 0; j < (int)names.size; j++) in_fix[k][names.data[j]] = true;
    bool changed = true;
    while (changed) {
        changed = false;
        for (int j = 0; j < (int)names.size; j++) {
            int name = names.data[j];
            int nalts;
            Alt **alts;
            if (j < (int)G.rules.size) {
                Rule *r = G.rules.data[j];
                alts = r->alts;
                nalts = r->nalts;
            } else {
                alts = body_alts(name, &nalts);
            }
            SeqBuf sb = {0};
            for (int a = 0; a < nalts; a++) sb_addset(&sb, first_seq(alts[a], k));
            SeqSet f = sb_done(&sb);
            SeqSet cur = first_fix[k][name];
            bool sub = true;
            for (int x = 0; x < f.n && sub; x++) sub = seqset_has(cur, &f.a[x]);
            if (!sub) {
                SeqBuf u = {0};
                sb_addset(&u, cur);
                sb_addset(&u, f);
                first_fix[k][name] = sb_done(&u);
                changed = true;
            }
        }
    }
}

const SeqSet *first_table_get(int k, int name)
{
    first_table(k);
    return &first_fix[k][name];
}

// ----------------------------------------------------------------------------
// Choosing an alternative

static bool compatible(int a, int b)
{
    if (a == b || a == S_ANY || a == S_END || b == S_ANY || b == S_END) {
        return true;
    }
    for (int r = 0; r < 2; r++) {
        int x = r ? b : a, y = r ? a : b;
        if (x == S_NAME && syms[y].is_name) return true;
        if (x == S_SEP && is_sep_token(y)) return true;
    }
    return false;
}

static bool overlap(SeqSet s1, SeqSet s2)
{
    for (int i = 0; i < s1.n; i++) {
        for (int j = 0; j < s2.n; j++) {
            const Seq *a = &s1.a[i], *b = &s2.a[j];
            int n = a->len < b->len ? a->len : b->len;
            bool ok = true;
            for (int m = 0; m < n; m++) {
                if (a->e[m] == S_END || b->e[m] == S_END) break;
                if (!compatible(a->e[m], b->e[m])) {
                    ok = false;
                    break;
                }
            }
            if (ok) return true;
        }
    }
    return false;
}

static int literal_prefix(Alt *items)
{
    int n = 0;
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_MARK || it->kind == IT_PRED) continue;
        if (it->kind == IT_TOK && !it->optional) n++;
        else break;
    }
    return n;
}

// How far the token patterns at the beginning of an alternative look
static int pattern_depth(Alt *items)
{
    int pos = 0, depth = 0;
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_TOK && !it->optional) {
            pos++;
        } else if (is_pure_pattern(it)) {
            int m = 0;
            for (int a = 0; a < it->pattern->nalts; a++) {
                if (it->pattern->lens[a] > m) m = it->pattern->lens[a];
            }
            if (pos + m > depth) depth = pos + m;
            break;
        } else if (it->kind == IT_MARK || it->kind == IT_PRED) {
            continue;
        } else {
            break;
        }
    }
    return depth;
}

// Does the alternative start with a positive token pattern, or with `&rule`?
static bool starts_with_pattern(Alt *items)
{
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_MARK) continue;
        return it->kind == IT_PRED && !it->neg && ((it->pattern
            && !has_value(it)) || (it->name >= 0 && is_rule(it->name)));
    }
    return false;
}

// The predicates that are part of the test of an alternative, with their
// positions
static PredPos *leading_preds(Alt *items, int *n)
{
    PredPos *preds = NULL;
    int np = 0, pos = 0;
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_PRED) {
            if (!is_pure_pattern(it)) {
                preds = arena_realloc(perm, preds, (size_t)np * sizeof(PredPos),
                    (size_t)(np + 1) * sizeof(PredPos));
                preds[np].pred = it;
                preds[np++].pos = pos;
            }
        } else if (it->kind == IT_TOK && !it->optional) {
            pos++;
        } else if (it->kind != IT_MARK) {
            break;
        }
    }
    *n = np;
    return preds;
}

Decision *decide(Alt **alts, int nalts, const char *where, int line)
{
    Decision *res = arena_new_array_zero(perm, Decision, nalts);
    for (int n = 0; n < nalts; n++) {
        Alt *alt = alts[n];
        int npreds;
        PredPos *preds = leading_preds(alt, &npreds);
        // An alternative that starts with a token pattern or `&rule` is
        // tested by that and its other leading predicates
        int later = starts_with_pattern(alt) ? nalts : n + 1;
        int depth = 0;
        for (int k = 1; k <= MAX_LOOKAHEAD; k++) {
            SeqSet f = first_seq(alt, k);
            bool any = false;
            for (int m = later; m < nalts && !any; m++) {
                any = overlap(f, first_seq(alts[m], k));
            }
            if (!any) {
                depth = k;
                break;
            }
        }
        if (depth == 0) {
            // Not told apart from a later alternative: test all the tokens
            // that this alternative is known to start with
            SeqSet best = first_seq(alt, 1);
            depth = 1;
            for (int k = 2; k <= MAX_LOOKAHEAD; k++) {
                SeqSet f = first_seq(alt, k);
                if (f.n > MAX_SEQUENCES) break;
                if (!seqset_eq(f, best)) {
                    best = f;
                    depth = k;
                }
            }
        }
        int lp = literal_prefix(alt);
        if (lp > 2) lp = 2;
        int pd = pattern_depth(alt);
        if (pd > MAX_LOOKAHEAD) pd = MAX_LOOKAHEAD;
        if (lp > depth) depth = lp;
        if (pd > depth) depth = pd;
        SeqSet seqs = first_seq(alt, depth);
        if (npreds == 0) {
            for (int m = 0; m < n; m++) {
                if (res[m].npreds == 0 && seqset_eq(res[m].seqs, seqs)) {
                    error_at(line, "%s: alternatives %d and %d start with the "
                        "same tokens, so the second one can never be taken",
                        where, m + 1, n + 1);
                }
            }
        }
        res[n].seqs = seqs;
        res[n].preds = preds;
        res[n].npreds = npreds;
    }
    return res;
}

bool null_start(Alt *alt, int *name, int *pos_out)
{
    int pos = 0;
    int nconsuming = 0;
    Item *only = NULL;
    for (int j = 0; j < alt->n; j++) {
        ItemKind k = alt->items[j]->kind;
        if (k != IT_MARK && k != IT_PRED && k != IT_RESULT) {
            nconsuming++;
            only = alt->items[j];
        }
    }
    for (int j = 0; j < alt->n; j++) {
        Item *it = alt->items[j];
        if (it->kind == IT_MARK || it->kind == IT_PRED) continue;
        if (it->kind == IT_TOK && !it->optional) {
            pos++;
            continue;
        }
        if (it->kind == IT_CALL && pos == 0 && !it->suffix
                && is_nullable_rule(it->name)
                && (it->propagate || (nconsuming == 1 && only == it))) {
            *name = it->name;
            *pos_out = pos;
            return true;
        }
        return false;
    }
    return false;
}

// ----------------------------------------------------------------------------
// Initialization

static void collect_value_tokens(Alt *items)
{
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_PRED && it->pattern) {
            for (int a = 0; a < it->pattern->nalts; a++) {
                for (int m = 0; m < it->pattern->lens[a]; m++) {
                    int t = it->pattern->alts[a][m];
                    int base = syms[t].base;
                    if (base < 0) continue;
                    if (syms[base].nvalue == 0) IntList_push_back(perm, &value_bases, base);
                    bool has = false;
                    for (int v = 0; v < syms[base].nvalue; v++) {
                        has = has || syms[base].value[v] == t;
                    }
                    if (!has) {
                        syms[base].value = arena_realloc(perm, syms[base].value,
                            (size_t)syms[base].nvalue * sizeof(int),
                            (size_t)(syms[base].nvalue + 1) * sizeof(int));
                        syms[base].value[syms[base].nvalue++] = t;
                    }
                }
            }
        } else if (it->kind == IT_GROUP) {
            for (int a = 0; a < it->nalts; a++) collect_value_tokens(it->alts[a]);
        }
    }
}

static void check_seq(Alt *items)
{
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_CALL) {
            if (!syms[it->name].rule && !syms[it->name].ext) {
                error_at(it->line, "unknown rule `%s`", syms[it->name].name);
            }
        } else if (it->kind == IT_PRED && it->name >= 0) {
            if (!syms[it->name].predicate && !syms[it->name].rule) {
                error_at(it->line, "unknown predicate `%s`",
                    syms[it->name].name);
            }
        } else if (it->kind == IT_GROUP) {
            for (int a = 0; a < it->nalts; a++) check_seq(it->alts[a]);
        }
    }
}

static void mark_required(Alt *items, bool top, bool loop, bool rule_top)
{
    int nconsuming = 0;
    Item *firstc = NULL, *only = NULL;
    bool has_result = false;
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_RESULT) has_result = true;
        if (it->kind != IT_MARK && it->kind != IT_PRED
                && it->kind != IT_RESULT) {
            if (!firstc) firstc = it;
            only = it;
            nconsuming++;
        }
    }
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_CALL) {
            bool optional = is_nullable_rule(it->name) && !it->suffix;
            bool alone = (rule_top || loop) && nconsuming == 1 && only == it
                && !has_result;
            it->propagate = optional && top && !alone && firstc == it;
            it->required = optional && !alone && !it->propagate;
        } else if (it->kind == IT_GROUP) {
            for (int a = 0; a < it->nalts; a++) {
                mark_required(it->alts[a], false, it->suffix == '*', false);
            }
        }
    }
}

void gen_init(void)
{
    re_value = regex_compile(perm, "\\$(\\w+)");
    re_at = regex_compile(perm, "@(\\w+)");
    re_hook_at = regex_compile(perm, "(\\(|,\\s*)@(?=\\s*(,|\\)))");
    re_args_at = regex_compile(perm, "(^|,\\s*)@(?=\\s*(,|$))");
    re_size_t_s = regex_compile(perm, "\\bsize_t s\\b");
    for (int o = 0; o < (int)G.operators.size; o++) {
        OpTable *t = G.operators.data[o];
        Extern *ext = arena_new_zero(perm, Extern);
        ext->type = xstrdup("ast_t*");
        // The tokens of an expression: prefix operators, an operand, and
        // then binary operators, each with its operand
        Item *pre = new_item(IT_GROUP, 0);
        pre->suffix = '*';
        Item *binary = new_item(IT_GROUP, 0);
        binary->suffix = '*';
        PtrList pre_alts = {0}, bin_alts = {0};
        for (int k = 0; k < t->nops; k++) {
            Op *op = &t->ops[k];
            Alt *a = new_alt();
            Item *tok = new_item(IT_TOK, 0);
            tok->name = op->tok;
            alt_push(a, tok);
            if (op->assoc == 'p') {
                PtrList_push_back(perm, &pre_alts, a);
            } else {
                alt_push(a, pre);
                Item *call = new_item(IT_CALL, 0);
                call->name = t->operand;
                call->args = xstrdup("");
                alt_push(a, call);
                PtrList_push_back(perm, &bin_alts, a);
            }
        }
        pre->alts = (Alt **)pre_alts.data;
        pre->nalts = pre_alts.size;
        binary->alts = (Alt **)bin_alts.data;
        binary->nalts = bin_alts.size;
        Alt *a = new_alt();
        alt_push(a, pre);
        Item *call = new_item(IT_CALL, 0);
        call->name = t->operand;
        call->args = xstrdup("");
        alt_push(a, call);
        alt_push(a, binary);
        ext->has_alts = true;
        ext->alts = arena_new(perm, Alt *);
        ext->alts[0] = a;
        ext->nalts = 1;
        ext->generated = true;
        if (!syms[t->name].ext) {
            syms[t->name].ext_order = G.externs.size;
            IntList_push_back(perm, &G.externs, t->name);
        }
        syms[t->name].ext = ext;
    }
    for (int r = 0; r < (int)G.rules.size; r++) {
        Rule *rule = G.rules.data[r];
        for (int a = 0; a < rule->nalts; a++) collect_value_tokens(rule->alts[a]);
    }
    for (int e = 0; e < (int)G.externs.size; e++) {
        Extern *ext = syms[G.externs.data[e]].ext;
        if (!ext->has_alts) continue;
        for (int a = 0; a < ext->nalts; a++) collect_value_tokens(ext->alts[a]);
    }
    for (int v = 0; v < (int)value_bases.size; v++) {
        SymInfo *b = &syms[value_bases.data[v]];
        if (b->nvalue > 1) {
            strbuf s = {0};
            for (int k = 0; k < b->nvalue; k++) {
                if (k) strbuf_append_cstr(perm, &s, ", ");
                strbuf_append_cstr(perm, &s, syms[b->value[k]].name);
            }
            error_at(0, "the token %s has more than one condition: %s",
                b->name, strbuf_to_cstr(perm, &s));
        }
    }
    for (int r = 0; r < (int)G.rules.size; r++) {
        Rule *rule = G.rules.data[r];
        for (int a = 0; a < rule->nalts; a++) check_seq(rule->alts[a]);
    }
    for (int e = 0; e < (int)G.externs.size; e++) {
        Extern *ext = syms[G.externs.data[e]].ext;
        if (!ext->has_alts) continue;
        for (int a = 0; a < ext->nalts; a++) check_seq(ext->alts[a]);
    }
    for (int s = 0; s < (int)G.start.size; s++) {
        int name = G.start.data[s];
        if (!syms[name].rule && !syms[name].ext) {
            error_at(0, "unknown %%start `%s`", syms[name].name);
        }
        syms[name].start = true;
    }
    for (int r = 0; r < (int)G.rules.size; r++) {
        Rule *rule = G.rules.data[r];
        for (int a = 0; a < rule->nalts; a++) {
            mark_required(rule->alts[a], rule->nullable, false, true);
        }
    }
    compute_ranks();
}

// ----------------------------------------------------------------------------
// Conditions

static Trie *trie_child(Trie *t, int e)
{
    for (int k = 0; k < t->n; k++) {
        if (t->keys[k] == e) return t->subs[k];
    }
    t->keys = arena_realloc(perm, t->keys, (size_t)t->n * sizeof(int),
        (size_t)(t->n + 1) * sizeof(int));
    t->subs = arena_realloc(perm, t->subs, (size_t)t->n * sizeof(Trie *),
        (size_t)(t->n + 1) * sizeof(Trie *));
    t->keys[t->n] = e;
    t->subs[t->n] = arena_new_zero(perm, Trie);
    return t->subs[t->n++];
}

Trie *trie(SeqSet seqs)
{
    Trie *root = arena_new_zero(perm, Trie);
    for (int j = 0; j < seqs.n; j++) {
        Trie *cur = root;
        for (int m = 0; m < seqs.a[j].len; m++) {
            if (seqs.a[j].e[m] == S_END) break;
            cur = trie_child(cur, seqs.a[j].e[m]);
        }
        // Anything can follow the tokens of the sequence
        cur->end = true;
    }
    return root;
}

// The position of the tests after `i`: a number, or a parameter
static int base_int;
static char *base_str;
static IntList starts;

// The index of the token at `pos` from the position `base`
static char *index_of(int pos)
{
    if (!base_str) {
        return base_int + pos == 0 ? xstrdup("i")
            : sfmt("i+%d", base_int + pos);
    }
    return pos == 0 ? sfmt("i+%s", base_str) : sfmt("i+%s+%d", base_str, pos);
}

// The position `pos` from `base`, as an argument
static char *offset_of(int pos)
{
    if (!base_str) {
        return base_int + pos == 0 ? xstrdup("") : sfmt("%d", base_int + pos);
    }
    return pos == 0 ? xstrdup(base_str) : sfmt("%s+%d", base_str, pos);
}

static char *replace_all(const char *s, const char *from, const char *to)
{
    strbuf b = {0};
    size_t n = base_strlen(from);
    const char *p = s;
    for (;;) {
        const char *q = base_strstr(p, from);
        if (!q) break;
        strbuf_append_bytes(perm, &b, p, (size_t)(q - p));
        strbuf_append_cstr(perm, &b, to);
        p = q + n;
    }
    strbuf_append_cstr(perm, &b, p);
    return strbuf_to_cstr(perm, &b);
}

static char *test(int e, int pos)
{
    char *j = index_of(pos);
    char *k = sfmt("K[%s]", j);
    if (e == S_NAME) return sfmt("is_name(%s)", k);
    if (e == S_SEP) return sfmt("is_sep(%s)", k);
    if (syms[e].base >= 0) {
        const char *name = syms[e].name;
        const char *b = base_strchr(name, '{');
        char *cond = xstrndup(b + 1, base_strlen(b + 1) - 1);
        char *v = sfmt("V[%s]", j);
        return sfmt("(%s == %s && %s)", k, syms[syms[e].base].name,
            replace_all(cond, "$", v));
    }
    return sfmt("%s == %s", k, syms[e].name);
}

static int cmp_sym_q(const void *a, const void *b)
{
    return sym_cmp(*(const int *)a, *(const int *)b);
}

static bool streq_null(const char *a, const char *b)
{
    if (!a || !b) return a == b;
    return base_strcmp(a, b) == 0;
}

// The C++ condition for a trie of token sequences; NULL if it is always
// true
static char *trie_cond(Trie *node, int pos)
{
    if (node->end || node->n == 0) return NULL;
    // Sorted, so that the output does not depend on the order of sets
    int *order = arena_new_array(perm, int, node->n);
    for (int k = 0; k < node->n; k++) order[k] = k;
    for (int a = 1; a < node->n; a++) {
        for (int b = a; b > 0 && sym_cmp(node->keys[order[b-1]],
                node->keys[order[b]]) > 0; b--) {
            int t = order[b];
            order[b] = order[b-1];
            order[b-1] = t;
        }
    }
    int ngroups = 0;
    char **gconds = arena_new_array(perm, char *, node->n);
    IntList *gelems = arena_new_array_zero(perm, IntList, node->n);
    for (int k = 0; k < node->n; k++) {
        int e = node->keys[order[k]];
        char *c = trie_cond(node->subs[order[k]], pos + 1);
        int g = 0;
        while (g < ngroups && !streq_null(gconds[g], c)) g++;
        if (g == ngroups) gconds[ngroups++] = c;
        IntList_push_back(perm, &gelems[g], e);
    }
    PtrList parts = {0};
    for (int g = 0; g < ngroups; g++) {
        char *c = gconds[g];
        IntList *elems = &gelems[g];
        if (ilist_has(elems, S_ANY)) {
            if (!c) return NULL;
            PtrList_push_back(perm, &parts, c);
            continue;
        }
        bool has_name = ilist_has(elems, S_NAME);
        IntList kept = {0};
        for (int m = 0; m < (int)elems->size; m++) {
            int e = elems->data[m];
            if (!(has_name && e != S_NAME && syms[e].is_name)) {
                IntList_push_back(perm, &kept, e);
            }
        }
        base_sort(kept.data, (size_t)kept.size, sizeof(int), cmp_sym_q);
        strbuf t = {0};
        if (kept.size > 1) strbuf_append_char(perm, &t, '(');
        for (int m = 0; m < (int)kept.size; m++) {
            if (m) strbuf_append_cstr(perm, &t, " || ");
            strbuf_append_cstr(perm, &t, test(kept.data[m], pos));
        }
        if (kept.size > 1) strbuf_append_char(perm, &t, ')');
        char *ts = strbuf_to_cstr(perm, &t);
        PtrList_push_back(perm, &parts, c ? sfmt("(%s && %s)", ts, c) : ts);
    }
    if (parts.size == 1) return parts.data[0];
    strbuf r = {0};
    strbuf_append_char(perm, &r, '(');
    for (int k = 0; k < (int)parts.size; k++) {
        if (k) strbuf_append_cstr(perm, &r, " || ");
        strbuf_append_cstr(perm, &r, parts.data[k]);
    }
    strbuf_append_char(perm, &r, ')');
    return strbuf_to_cstr(perm, &r);
}

static char *pattern_cond(Pattern *pattern)
{
    PtrList alts = {0};
    for (int a = 0; a < pattern->nalts; a++) {
        strbuf t = {0};
        bool any = false;
        for (int n = 0; n < pattern->lens[a]; n++) {
            int e = pattern->alts[a][n];
            if (e == S_ANY) continue;
            if (any) strbuf_append_cstr(perm, &t, " && ");
            strbuf_append_cstr(perm, &t, test(e, n));
            any = true;
        }
        PtrList_push_back(perm, &alts, any ? strbuf_to_cstr(perm, &t) : xstrdup("true"));
    }
    if (alts.size == 1) return alts.data[0];
    strbuf r = {0};
    for (int k = 0; k < (int)alts.size; k++) {
        if (k) strbuf_append_cstr(perm, &r, " || ");
        strbuf_printf(perm, &r, "(%s)", (char *)alts.data[k]);
    }
    return strbuf_to_cstr(perm, &r);
}

static void starts_add(int name)
{
    if (!ilist_has(&starts, name)) IntList_push_back(perm, &starts, name);
}

static char *pred_cond1(Item *p)
{
    if (p->name >= 0 && is_rule(p->name)) {
        // The test of the rule, which has to be `rule NAME?`
        starts_add(p->name);
        char *o = offset_of(0);
        char *c = sfmt("starts_%s(%s)", syms[p->name].name, o[0] ? o : "0");
        return p->neg ? sfmt("!%s", c) : c;
    }
    if (p->name >= 0) {
        char *c = sfmt("%s(%s)", syms[p->name].name, offset_of(0));
        return p->neg ? sfmt("!%s", c) : c;
    }
    char *c = pattern_cond(p->pattern);
    if (p->neg) return sfmt("!(%s)", c);
    // No parentheses around a single comparison: Clang warns about them
    return (base_strstr(c, "&&") || base_strstr(c, "||")) ? sfmt("(%s)", c) : c;
}

// The condition of the predicate `p` at the position `pos`
static char *pred_cond(Item *p, int pos)
{
    int bi = base_int;
    char *bs = base_str;
    if (pos) {
        if (!bs) base_int = bi + pos;
        else base_str = sfmt("%s+%d", bs, pos);
    }
    char *c = pred_cond1(p);
    base_int = bi;
    base_str = bs;
    return c;
}

char *condition(SeqSet seqs, PredPos *preds, int npreds)
{
    strbuf b = {0};
    bool any = false;
    char *c = trie_cond(trie(seqs), 0);
    if (c) {
        strbuf_append_cstr(perm, &b, c);
        any = true;
    }
    for (int k = 0; k < npreds; k++) {
        if (any) strbuf_append_cstr(perm, &b, " && ");
        strbuf_append_cstr(perm, &b, pred_cond(preds[k].pred, preds[k].pos));
        any = true;
    }
    if (!any) return NULL;
    return strbuf_to_cstr(perm, &b);
}

// ----------------------------------------------------------------------------
// Lookaheads

static PtrList out;

static void emit(int indent, const char *text)
{
    strbuf b = {0};
    for (int k = 0; k < indent; k++) strbuf_append_cstr(perm, &b, "    ");
    strbuf_append_cstr(perm, &b, text);
    PtrList_push_back(perm, &out, strbuf_to_cstr(perm, &b));
}

static void emitf(int indent, const char *fmt, ...)
{
    va_list ap;
    va_start(ap, fmt);
    char *s = str_vprintf(perm, fmt, ap).str;
    va_end(ap);
    emit(indent, s);
}

static char *look_test(int e)
{
    return replace_all(test(e, 0), "K[i]", "K[j]");
}

static char *join(PtrList *l, const char *sep)
{
    strbuf b = {0};
    for (int k = 0; k < (int)l->size; k++) {
        if (k) strbuf_append_cstr(perm, &b, sep);
        strbuf_append_cstr(perm, &b, l->data[k]);
    }
    return strbuf_to_cstr(perm, &b);
}

static char *any_of(PtrList *conds)
{
    // No parentheses around a single comparison: Clang warns about them
    if (conds->size == 1) return conds->data[0];
    return sfmt("(%s)", join(conds, " || "));
}

static char *look_first_seq(LookSeq *seq, int line);

// The condition on K[j] with which the item starts
static char *look_first(LookItem *item, int line)
{
    if (item->kind == LK_TOK) {
        return item->tok == S_ANY ? xstrdup("K[j] != END_OF_FILE")
            : look_test(item->tok);
    }
    if (item->kind == LK_NOT) {
        PtrList l = {0};
        for (int k = 0; k < item->ntoks; k++) {
            PtrList_push_back(perm, &l, look_test(item->toks[k]));
        }
        PtrList_push_back(perm, &l, xstrdup("K[j] == END_OF_FILE"));
        return sfmt("!(%s)", join(&l, " || "));
    }
    if (item->kind == LK_NESTED) {
        if (!G.has_nested) error_at(line, "NESTED needs a %%nested declaration");
        PtrList l = {0};
        for (int k = 0; k < (int)G.nested[0].size; k++) {
            PtrList_push_back(perm, &l, look_test(G.nested[0].data[k]));
        }
        return any_of(&l);
    }
    PtrList l = {0};
    for (int k = 0; k < item->nalts; k++) {
        PtrList_push_back(perm, &l, look_first_seq(item->alts[k], line));
    }
    return any_of(&l);
}

static char *look_first_seq(LookSeq *seq, int line)
{
    if (seq->n == 0 || seq->items[0].suffix) {
        error_at(line, "a repetition, an option or an alternative of a "
            "lookahead has to start with a token that is always there");
    }
    return look_first(&seq->items[0], line);
}

static void gen_look_item(LookItem *item, int ind, int line, bool checked);

static void gen_look_seq(LookItem *items, int n, int ind, int line)
{
    for (int k = 0; k < n; k++) {
        LookItem *item = &items[k];
        if (item->suffix) {
            emitf(ind, "%s (%s) {", item->suffix == '*' ? "while" : "if",
                look_first(item, line));
            gen_look_item(item, ind + 1, line, true);
            emit(ind, "}");
        } else {
            gen_look_item(item, ind, line, false);
        }
    }
}

static void emit_tokens_or(int ind, const char *fmt, IntList *toks)
{
    strbuf b = {0};
    for (int k = 0; k < (int)toks->size; k++) {
        if (k) strbuf_append_cstr(perm, &b, " || ");
        strbuf_printf(perm, &b, "t == %s", syms[toks->data[k]].name);
    }
    emitf(ind, fmt, strbuf_to_cstr(perm, &b));
}

static void gen_look_item(LookItem *item, int ind, int line, bool checked)
{
    if (item->kind == LK_TOK || item->kind == LK_NOT) {
        if (!checked) {
            emitf(ind, "if (!(%s)) return false;", look_first(item, line));
        }
        emit(ind, "j++;");
    } else if (item->kind == LK_NESTED) {
        if (!checked) {
            emitf(ind, "if (!(%s)) return false;", look_first(item, line));
        }
        emit(ind, "for (int depth = 0;;) {");
        emit(ind + 1, "int t = K[j];");
        emit_tokens_or(ind + 1, "if (%s) {", &G.nested[0]);
        emit(ind + 2, "depth++;");
        emit_tokens_or(ind + 1, "} else if (%s) {", &G.nested[1]);
        emit(ind + 2, "depth--;");
        emit_tokens_or(ind + 1, "} else if (%s) {", &G.nested[2]);
        emit(ind + 2, "return false;");
        emit(ind + 1, "}");
        emit(ind + 1, "j++;");
        emit(ind + 1, "if (depth == 0) break;");
        emit(ind, "}");
    } else if (item->nalts == 1) {
        gen_look_seq(item->alts[0]->items, item->alts[0]->n, ind, line);
    } else {
        for (int n = 0; n < item->nalts; n++) {
            LookSeq *alt = item->alts[n];
            emitf(ind, "%sif (%s) {", n ? "} else " : "",
                look_first_seq(alt, line));
            if (alt->items[0].kind == LK_TOK || alt->items[0].kind == LK_NOT) {
                emit(ind + 1, "j++;");
            } else {
                gen_look_item(&alt->items[0], ind + 1, line, true);
            }
            gen_look_seq(alt->items + 1, alt->n - 1, ind + 1, line);
        }
        emit(ind, "} else {");
        emit(ind + 1, "return false;");
        emit(ind, "}");
    }
}

static void gen_lookahead(Lookahead *la)
{
    emitf(1, "bool %s(size_t o = 0) const {", syms[la->name].name);
    emit(2, "size_t j = i + o;");
    LookItem root;
    base_memset(&root, 0, sizeof(root));
    root.kind = LK_GROUP;
    root.alts = la->alts;
    root.nalts = la->nalts;
    gen_look_item(&root, 2, la->line, false);
    emit(2, "(void)j;");
    emit(2, "return true;");
    emit(1, "}");
    emit(0, "");
}

// ----------------------------------------------------------------------------
// Captures

typedef struct {
    int n;
    char **names;
    char **types;
    int *toks;          // the token of a token capture, or -1
} Caps;

static Caps *cur_caps;

static int caps_find(Caps *c, const char *name)
{
    for (int k = 0; k < c->n; k++) {
        if (base_strcmp(c->names[k], name) == 0) return k;
    }
    return -1;
}

static char *list_type(const char *t, bool *deref)
{
    size_t n = base_strlen(t);
    *deref = false;
    if (base_strcmp(t, "ast_t*") == 0) return xstrdup("Vec<ast_t*>");
    if (n && t[n-1] == '*') {
        *deref = true;
        char *inner = xstrndup(t, n - 1);
        size_t m = base_strlen(inner);
        while (m && regex_is_space((unsigned char)inner[m-1])) inner[--m] = 0;
        char *p = inner;
        while (*p && regex_is_space((unsigned char)*p)) p++;
        return sfmt("Vec<%s>", p);
    }
    return sfmt("Vec<%s>", t);
}

static void add_capture(Caps *caps, const char *name, const char *type,
    Item *it)
{
    int k = caps_find(caps, name);
    if (k >= 0 && base_strcmp(caps->types[k], type) != 0) {
        error_at(it->line, "`%s` has two types: %s and %s", name,
            caps->types[k], type);
    }
    int tok = it->kind == IT_TOK ? it->name : -1;
    if (k >= 0 && it->kind == IT_TOK && caps->toks[k] != it->name) {
        tok = -1;
    }
    if (k < 0) {
        k = caps->n++;
        caps->names = arena_realloc(perm, caps->names, (size_t)k * sizeof(char *),
            (size_t)caps->n * sizeof(char *));
        caps->types = arena_realloc(perm, caps->types, (size_t)k * sizeof(char *),
            (size_t)caps->n * sizeof(char *));
        caps->toks = arena_realloc(perm, caps->toks, (size_t)k * sizeof(int),
            (size_t)caps->n * sizeof(int));
        caps->names[k] = xstrdup(name);
    }
    caps->types[k] = xstrdup(type);
    caps->toks[k] = tok;
}

// The call of an alternative of `x=( A | B )*`
static Item *group_call(Alt *alt, int line)
{
    Item *call = NULL;
    int n = 0;
    for (int k = 0; k < alt->n; k++) {
        Item *it = alt->items[k];
        if (it->kind == IT_MARK || it->kind == IT_PRED) continue;
        n++;
        call = it;
    }
    if (n != 1 || call->kind != IT_CALL || call->suffix || call->cap) {
        error_at(line, "an alternative of `x=( ... )*` is a call");
    }
    return call;
}

// The type of `x` in `x=( A | B )*`: the list of the values
static char *group_list_type(Item *g)
{
    char *elem = NULL;
    for (int a = 0; a < g->nalts; a++) {
        const char *t0 = call_type(group_call(g->alts[a], g->line)->name);
        char *t;
        if (base_strncmp(t0, "Vec<", 4) == 0) {
            char *in = xstrndup(t0 + 4, base_strlen(t0) - 5);
            size_t m = base_strlen(in);
            while (m && regex_is_space((unsigned char)in[m-1])) in[--m] = 0;
            char *p = in;
            while (*p && regex_is_space((unsigned char)*p)) p++;
            t = p;
        } else {
            t = xstrdup(t0);
        }
        if (elem && base_strcmp(t, elem) != 0) {
            error_at(g->line, "the alternatives of `%s=( ... )*` have the "
                "types %s and %s", g->cap, elem, t);
        }
        elem = t;
    }
    return sfmt("Vec<%s>", elem);
}

static void captures(Alt *items, Caps *caps)
{
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_TOK && it->cap) {
            add_capture(caps, it->cap, it->optional ? "bool" : "size_t", it);
        } else if (it->kind == IT_CALL && it->cap) {
            const char *t = call_type(it->name);
            bool deref;
            if (it->suffix == '*' || it->suffix == '%' || it->suffix == '+') {
                t = list_type(t, &deref);
            }
            add_capture(caps, it->cap, t, it);
        } else if (it->kind == IT_GROUP) {
            if (it->cap && it->suffix == '*') {
                add_capture(caps, it->cap, group_list_type(it), it);
                continue;
            }
            if (it->cap) add_capture(caps, it->cap, "bool", it);
            for (int a = 0; a < it->nalts; a++) captures(it->alts[a], caps);
        }
    }
}

// ----------------------------------------------------------------------------
// Code generation

typedef char *(*SubFn)(const char *s, const int *caps, void *data);

static char *re_sub(Regex *re, const char *s, SubFn fn, void *data)
{
    int len = (int)base_strlen(s);
    int caps[16];
    strbuf b = {0};
    int pos = 0;
    while (pos <= len && regex_search(re, s, len, pos, caps)) {
        strbuf_append_bytes(perm, &b, s + pos, (size_t)(caps[0] - pos));
        strbuf_append_cstr(perm, &b, fn(s, caps, data));
        if (caps[1] == caps[0]) {
            if (caps[1] < len) strbuf_append_char(perm, &b, s[caps[1]]);
            pos = caps[1] + 1;
        } else {
            pos = caps[1];
        }
    }
    if (pos < len) strbuf_append_cstr(perm, &b, s + pos);
    return strbuf_to_cstr(perm, &b);
}

typedef struct {
    Caps *caps;
    int line;
} ValueData;

static char *sub_value(const char *s, const int *rc, void *data)
{
    ValueData *d = data;
    char *name = re_group(s, rc, 1);
    int k = caps_find(d->caps, name);
    if (k < 0 || d->caps->toks[k] < 0) {
        error_at(d->line, "`$%s` is not a token", name);
    }
    const char *field = syms[d->caps->toks[k]].member;
    if (!field) error_at(d->line, "the token of `$%s` has no value", name);
    return sfmt("V[%s].%s", name, field);
}

// Replaces `$x` (the value of the token `x`) in an expression
static char *values(const char *expr, Caps *caps, int line)
{
    ValueData d = {caps, line};
    return re_sub(re_value, expr, sub_value, &d);
}

static char *sub_l(const char *s, const int *rc, void *data)
{
    (void)data;
    return sfmt("l_%s", re_group(s, rc, 1));
}

static char *sub_s(const char *s, const int *rc, void *data)
{
    (void)data;
    return sfmt("%s_s", re_group(s, rc, 1));
}

// Replaces `$x`, `@x`, `@$` and `@^` in an expression
static char *expand(const char *expr0, Caps *caps, int line, int indent)
{
    char *expr = values(expr0, caps, line);
    if (base_strstr(expr, "@$")) {
        emit(indent, "l = span(_s);");
        expr = replace_all(expr, "@$", "l");
    }
    expr = replace_all(expr, "@^", "lm");
    int len = (int)base_strlen(expr);
    int rc[4];
    PtrList seen = {0};
    int pos = 0;
    while (pos <= len && regex_search(re_at, expr, len, pos, rc)) {
        char *name = re_group(expr, rc, 1);
        bool dup = false;
        for (int k = 0; k < (int)seen.size; k++) {
            dup = dup || base_strcmp(seen.data[k], name) == 0;
        }
        if (!dup) PtrList_push_back(perm, &seen, name);
        pos = rc[1];
    }
    for (int k = 0; k < (int)seen.size; k++) {
        char *name = seen.data[k];
        int c = caps_find(caps, name);
        if (c < 0 || base_strcmp(caps->types[c], "size_t") != 0) {
            error_at(line, "`@%s` is not a token", name);
        }
        emitf(indent, "Location l_%s = Lc[%s];", name, name);
    }
    return re_sub(re_at, expr, sub_l, NULL);
}

// The call of the `else:` function of a rule; `@` is the token at which the
// rule starts
static char *hook(Rule *r)
{
    char *h = base_strchr(r->hook, '(') ? xstrdup(r->hook) : sfmt("%s()", r->hook);
    return re_sub(re_hook_at, h, sub_s, NULL);
}

static char *call_expr(Item *it)
{
    char *args = re_sub(re_args_at, it->args, sub_s, NULL);
    if (base_strchr(args, '$')) args = values(args, cur_caps, it->line);
    return sfmt("%s(%s)", syms[it->name].name, args);
}

static bool gen_seq(Item **items, int nitems, int indent, bool known_first,
    Rule *r, Caps *caps);
static void gen_group(Item *g, int indent, Rule *r, Caps *caps);

static char *resume_call(Rule *callee)
{
    return base_strchr(callee->resume, '(') ? xstrdup(callee->resume)
        : sfmt("%s()", callee->resume);
}

static void gen_call(Item *it, int indent, Rule *r)
{
    char *call = call_expr(it);
    if (it->suffix == '?') {
        Extern *ext = syms[it->name].ext;
        char *cond = NULL;
        if (syms[it->name].rule) {
            if (!syms[it->name].rule->nullable) {
                error_at(it->line, "`%s?` needs `rule %s?`",
                    syms[it->name].name, syms[it->name].name);
            }
        } else if (ext->has_first) {
            SeqBuf sb = {0};
            for (int t = 0; t < ext->nfirst; t++) {
                Seq s = seq0();
                s.e[s.len++] = (short)ext->first[t];
                s.e[s.len++] = (short)S_END;
                SeqBuf_push_back(perm, &sb, s);
            }
            cond = condition(sb_done(&sb), NULL, 0);
        }
        char *pre = it->cap ? sfmt("%s = ", it->cap) : xstrdup("");
        if (cond) emitf(indent, "if (%s) %s%s;", cond, pre, call);
        else emitf(indent, "%s%s;", pre, call);
    } else if (it->suffix == '*' || it->suffix == '%' || it->suffix == '+') {
        bool deref;
        list_type(call_type(it->name), &deref);
        const char *v = it->cap ? it->cap : "_v";
        if (!it->cap) {
            // The values are not kept
            if (it->suffix != '*' || !is_nullable_rule(it->name)) {
                error_at(it->line, "a list needs a name: `x=%s%c`",
                    syms[it->name].name, it->suffix);
            }
            emitf(indent, "while (%s) {}", call);
            return;
        }
        emitf(indent, "list_new(m_a, %s);", v);
        const char *elem = deref ? "*_e" : "_e";
        if (it->suffix == '%') {
            emit(indent, "do {");
            emitf(indent + 1, "auto _e = %s;", call);
            emitf(indent + 1, "%s.push_back(m_a, %s);", v, elem);
            emitf(indent, "} while (accept(%s));", syms[it->sep].name);
        } else {
            if (syms[it->name].rule && !syms[it->name].rule->nullable) {
                error_at(it->line, "`%s%c` needs `rule %s?`",
                    syms[it->name].name, it->suffix, syms[it->name].name);
            }
            if (it->suffix == '+') {
                emit(indent, "{");
                emitf(indent + 1, "auto _e = %s;", call);
                emitf(indent + 1, "if (!_e) unsup(%d);", it->line);
                emitf(indent + 1, "%s.push_back(m_a, %s);", v, elem);
                emit(indent, "}");
            }
            emit(indent, "for (;;) {");
            emitf(indent + 1, "auto _e = %s;", call);
            emit(indent + 1, "if (!_e) break;");
            emitf(indent + 1, "%s.push_back(m_a, %s);", v, elem);
            emit(indent, "}");
        }
    } else if (it->required || it->propagate) {
        const char *v = it->cap ? it->cap : "_r";
        emitf(indent, "%s%s = %s;", it->cap ? "" : "auto ", v, call);
        if (it->required) {
            emitf(indent, "if (!%s) unsup(%d);", v, it->line);
        } else {
            emitf(indent, "if (!%s) return %s;", v, r->hook ? hook(r) : "{}");
        }
    } else if (it->cap) {
        emitf(indent, "%s = %s;", it->cap, call);
    } else {
        emitf(indent, "%s;", call);
    }
}

static bool gen_seq(Item **items, int nitems, int indent, bool known_first,
    Rule *r, Caps *caps)
{
    bool first = true;
    bool returned = false;
    cur_caps = caps;
    // Still among the tokens and predicates that the test of the
    // alternative has checked
    bool leading = known_first;
    for (int n = 0; n < nitems; n++) {
        Item *it = items[n];
        if (it->kind != IT_MARK && it->kind != IT_PRED
                && !(it->kind == IT_TOK && !it->optional)) {
            leading = false;
        }
        if (it->kind == IT_RESULT) {
            char *expr = expand(it->expr, caps, it->line, indent);
            if (base_strcmp(r->type, "void") == 0) {
                emitf(indent, "%s;", expr);
                emit(indent, "return;");
            } else {
                emitf(indent, "return %s;", expr);
            }
            returned = true;
            break;
        }
        if (it->kind == IT_MARK) {
            emit(indent, "lm = span(_s);");
            continue;
        }
        if (it->kind == IT_PRED) {
            // The test has checked the predicates that it has in full; a
            // token pattern only as far as its depth
            bool tested = leading && !is_pure_pattern(it);
            if (!first && !tested) {
                emitf(indent, "if (!(%s)) unsup(%d);", pred_cond(it, 0),
                    it->line);
            }
            continue;
        }
        if (it->kind == IT_TOK) {
            if (it->optional) {
                if (it->cap) {
                    emitf(indent, "%s = accept(%s);", it->cap,
                        syms[it->name].name);
                } else {
                    emitf(indent, "accept(%s);", syms[it->name].name);
                }
            } else {
                if (it->cap) emitf(indent, "%s = i;", it->cap);
                if (first && known_first) {
                    emit(indent, "i++;");
                } else {
                    emitf(indent, "expect_(%s, %d);", syms[it->name].name,
                        it->line);
                }
            }
        } else if (it->kind == IT_CALL) {
            if (n == nitems - 1 && !it->cap && !it->suffix
                    && base_strcmp(r->type, "void") != 0) {
                if (r->hook && is_nullable_rule(it->name)) {
                    emit(indent, "{");
                    emitf(indent + 1, "auto _r = %s;", call_expr(it));
                    emitf(indent + 1, "if (!_r) return %s;", hook(r));
                    emit(indent + 1, "return _r;");
                    emit(indent, "}");
                } else {
                    emitf(indent, "return %s;", call_expr(it));
                }
                returned = true;
                break;
            }
            gen_call(it, indent, r);
            Rule *callee = syms[it->name].rule;
            if (callee && callee->resume && it->cap && !it->suffix) {
                // Error recovery: after `resume`, more of the list, and the
                // rest again
                emit(indent, "for (;;) {");
                emit(indent + 1, "try {");
                returned = gen_seq(items + n + 1, nitems - n - 1, indent + 2,
                    false, r, caps);
                emit(indent + 1, "} catch (const LLUnsupported &) {");
                emitf(indent + 2, "if (!(%s)) throw;", resume_call(callee));
                emitf(indent + 2, "auto _v = %s;", call_expr(it));
                emitf(indent + 2, "for (size_t _k = 0; _k < _v.size(); _k++) "
                    "%s.push_back(m_a, _v[_k]);", it->cap);
                emit(indent + 2, "continue;");
                emit(indent + 1, "}");
                emit(indent + 1, "break;");
                emit(indent, "}");
                break;
            }
        } else if (it->kind == IT_GROUP) {
            gen_group(it, indent, r, caps);
        }
        first = false;
    }
    return returned;
}

// True if the alternative starts with one given token, which the condition
// has checked
static bool single_token(Alt *items)
{
    for (int j = 0; j < items->n; j++) {
        Item *it = items->items[j];
        if (it->kind == IT_PRED || it->kind == IT_MARK) continue;
        return it->kind == IT_TOK && !it->optional;
    }
    return false;
}

static void gen_chain(Item *g, Decision *decisions, char **conds,
    int indent, const char *otherwise, Rule *r, Caps *caps, int line,
    const char *flag)
{
    bool closed = false;
    for (int n = 0; n < g->nalts; n++) {
        Alt *alt = g->alts[n];
        char *cond = conds[n];
        if (!cond) {
            if (n != g->nalts - 1) {
                error_at(line, "alternative %d can never be taken (rule %s)",
                    n + 2, syms[r->name].name);
            }
            emit(indent, n == 0 ? "{" : "} else {");
            if (flag) emitf(indent + 1, "%s = true;", flag);
            gen_seq(alt->items, alt->n, indent + 1, false, r, caps);
            closed = true;
            break;
        }
        emitf(indent, "%s (%s) {", n == 0 ? "if" : "} else if", cond);
        if (flag) emitf(indent + 1, "%s = true;", flag);
        gen_seq(alt->items, alt->n, indent + 1, single_token(alt), r, caps);
    }
    (void)decisions;
    if (!closed && otherwise) {
        emit(indent, "} else {");
        emit(indent + 1, otherwise);
    }
    emit(indent, "}");
}

// `( A / B )`: A; if it does not parse, B from the same token
static void gen_ordered(Item *g, int indent, Rule *r, Caps *caps)
{
    Alt *a = g->alts[0], *b = g->alts[1];
    emit(indent, "{");
    int k = indent + 1;
    emit(k, "size_t _b = i, _f = SIZE_MAX, _t = try_start;");
    emit(k, "try_start = i;");
    emit(k, "try {");
    Item *only = NULL;
    int nrest = 0;
    for (int j = 0; j < a->n; j++) {
        if (a->items[j]->kind == IT_MARK || a->items[j]->kind == IT_PRED) {
            continue;
        }
        nrest++;
        only = a->items[j];
    }
    if (nrest == 1 && only->kind == IT_CALL && !only->cap && !only->suffix
            && is_nullable_rule(only->name)) {
        // A null value is a failure too
        emitf(k + 1, "auto _r = %s;", call_expr(only));
        emit(k + 1, "if (_r) {");
        emit(k + 2, "try_start = _t;");
        emit(k + 2, "return _r;");
        emit(k + 1, "}");
    } else {
        int mark = out.size;
        if (!gen_seq(a->items, a->n, k + 1, false, r, caps)) {
            error_at(g->line, "the first alternative of `( A / B )` has to "
                "return the value");
        }
        // Before each `return` of A: the choice is over
        for (int j = mark; j < (int)out.size; j++) {
            char *line = out.data[j];
            char *p = line;
            while (*p && regex_is_space((unsigned char)*p)) p++;
            if (base_strncmp(p, "return ", 7) == 0) {
                out.data[j] = sfmt("%.*stry_start = _t;\n%s", (int)(p - line),
                    line, line);
            }
        }
    }
    emit(k, "} catch (const LLUnsupported &) {");
    emit(k + 1, "_f = i;");
    emit(k, "}");
    emit(k, "try_start = _t;");
    emit(k, "i = _b;");
    emit(k, "try {");
    if (!gen_seq(b->items, b->n, k + 1, false, r, caps)) {
        error_at(g->line, "the second alternative of `( A / B )` has to "
            "return the value");
    }
    emit(k, "} catch (const LLUnsupported &) {");
    emit(k + 1, "if (_f != SIZE_MAX && i < _f) i = _f;");
    emit(k + 1, "throw;");
    emit(k, "}");
    emit(indent, "}");
}

static void list_end(Item *g, int k)
{
    if (g->otherwise) emitf(k, "%s;", g->otherwise);
    emit(k, "break;");
}

// `x=( A | B )*`, with `recover:` and `else:`
static void gen_list_group(Item *g, char **conds0, int indent)
{
    char **conds = arena_new_array(perm, char *, g->nalts);
    base_memcpy(conds, conds0, (size_t)g->nalts * sizeof(char *));
    emitf(indent, "list_new(m_a, %s);", g->cap);
    emit(indent, "for (;;) {");
    int k = indent + 1;
    if (g->recover) {
        emit(k, "try {");
        k++;
    }
    Alt *lastalt = g->alts[g->nalts - 1];
    Item *last = group_call(lastalt, g->line);
    bool has_pred = false;
    for (int j = 0; j < lastalt->n; j++) {
        has_pred = has_pred || lastalt->items[j]->kind == IT_PRED;
    }
    if (is_nullable_rule(last->name) && !syms[last->name].rule->hook
            && !has_pred) {
        // The last alternative tests itself: it is null if it does not
        // start
        conds[g->nalts - 1] = NULL;
    }
    for (int n = 0; n < g->nalts; n++) {
        Item *call = group_call(g->alts[n], g->line);
        char *cond = conds[n];
        if (!cond) {
            if (n != g->nalts - 1) {
                error_at(g->line, "alternative %d can never be taken", n + 2);
            }
            emit(k, n == 0 ? "{" : "} else {");
        } else {
            emitf(k, "%s (%s) {", n == 0 ? "if" : "} else if", cond);
        }
        emitf(k + 1, "auto _e = %s;", call_expr(call));
        const char *t = call_type(call->name);
        if (base_strncmp(t, "Vec<", 4) == 0) {
            emitf(k + 1, "for (size_t _k = 0; _k < _e.size(); _k++) "
                "%s.push_back(m_a, _e[_k]);", g->cap);
        } else {
            if (is_nullable_rule(call->name)) {
                emit(k + 1, "if (!_e) {");
                list_end(g, k + 2);
                emit(k + 1, "}");
            }
            emitf(k + 1, "%s.push_back(m_a, _e);", g->cap);
        }
    }
    if (conds[g->nalts - 1]) {
        emit(k, "} else {");
        list_end(g, k + 1);
    }
    emit(k, "}");
    if (g->recover) {
        emit(indent + 1, "} catch (const LLUnsupported &) {");
        emitf(indent + 2, "if (!(%s)) throw;", g->recover);
        emit(indent + 1, "}");
    }
    emit(indent, "}");
}

static void gen_group(Item *g, int indent, Rule *r, Caps *caps)
{
    char *where = sfmt("rule %s, group", syms[r->name].name);
    Decision *decisions = decide(g->alts, g->nalts, where, g->line);
    char **conds = arena_new_array(perm, char *, g->nalts);
    for (int n = 0; n < g->nalts; n++) {
        conds[n] = condition(decisions[n].seqs, decisions[n].preds,
            decisions[n].npreds);
    }
    if (g->cap && !g->suffix) {
        error_at(g->line, "`%s=( ... )` without `?` or `*` is always true",
            g->cap);
    }
    if (g->ordered) {
        gen_ordered(g, indent, r, caps);
        return;
    }
    if (g->suffix == '*' && g->cap) {
        gen_list_group(g, conds, indent);
        return;
    }
    if (g->suffix == '*' && (g->recover || g->otherwise)) {
        error_at(g->line, "`recover:` and `else:` need `x=( ... )*`");
    }
    if (g->suffix == '*') {
        if (g->nalts == 1) {
            if (!conds[0]) error_at(g->line, "a repeated group needs a condition");
            emitf(indent, "while (%s) {", conds[0]);
            if (g->cap) emitf(indent + 1, "%s = true;", g->cap);
            gen_seq(g->alts[0]->items, g->alts[0]->n, indent + 1,
                single_token(g->alts[0]), r, caps);
            emit(indent, "}");
            return;
        }
        emit(indent, "for (;;) {");
        gen_chain(g, decisions, conds, indent + 1, "break;", r, caps, g->line,
            g->cap);
        emit(indent, "}");
    } else if (g->suffix == '?') {
        gen_chain(g, decisions, conds, indent, NULL, r, caps, g->line, g->cap);
    } else {
        gen_chain(g, decisions, conds, indent, sfmt("unsup(%d);", g->line), r,
            caps, g->line, NULL);
    }
}

static void declare(Caps *caps, int indent)
{
    for (int k = 0; k < caps->n; k++) {
        const char *type = caps->types[k], *name = caps->names[k];
        if (base_strncmp(type, "Vec<", 4) == 0) {
            emitf(indent, "%s %s;", type, name);
            emitf(indent, "%s.from_pointer_n(nullptr, 0);", name);
        } else {
            emitf(indent, "%s %s{};", type, name);
        }
        emitf(indent, "(void)%s;", name);
    }
}

static void finish_alt(Rule *r, bool returned)
{
    if (!returned) {
        if (base_strcmp(r->type, "void") != 0) emitf(3, "unsup(%d);", r->line);
        else emit(3, "return;");
    }
}

// A switch on the current token that jumps to the first alternative (in the
// order of the grammar) which can start with the next tokens and whose
// predicates hold
static void gen_switch(Rule *r, Decision *decisions, Caps *all_caps,
    const char *none)
{
    int nalts = r->nalts;
    Trie **tries = arena_new_array(perm, Trie *, nalts);
    IntList toks = {0};
    bool any_sep = false;
    for (int n = 0; n < nalts; n++) {
        tries[n] = trie(decisions[n].seqs);
        for (int k = 0; k < tries[n]->n; k++) {
            int e = tries[n]->keys[k];
            if (e == S_SEP) any_sep = true;
            if (e != S_ANY && e != S_NAME && e != S_SEP && !ilist_has(&toks, e)) {
                IntList_push_back(perm, &toks, e);
            }
        }
    }
    if (any_sep) {
        const char *seps[] = {"TK_COMMENT", "TK_EOLCOMMENT", "TK_NEWLINE",
            "TK_SEMICOLON"};
        for (int k = 0; k < 4; k++) {
            int s = sym(seps[k]);
            if (!ilist_has(&toks, s)) IntList_push_back(perm, &toks, s);
        }
    }
    base_sort(toks.data, (size_t)toks.size, sizeof(int), cmp_sym_q);
    bool *used = arena_new_array_zero(perm, bool, nalts);
    // The jumps for a token (-1: the default case)
    int ncases = 0;
    PtrList *case_lines = arena_new_array_zero(perm, PtrList, toks.size + 1);
    bool *case_final = arena_new_array_zero(perm, bool, toks.size + 1);
    IntList *case_toks = arena_new_array_zero(perm, IntList, toks.size + 1);
    for (int ti = 0; ti <= (int)toks.size; ti++) {
        int tok = ti < (int)toks.size ? toks.data[ti] : -1;
        PtrList lines = {0};
        bool final = false;
        for (int n = 0; n < nalts && !final; n++) {
            Trie *t = tries[n];
            PtrList subs = {0};
            bool always = t->end;
            const char *extra = NULL;
            if (t->end) {
                Trie *endnode = arena_new_zero(perm, Trie);
                PtrList_push_back(perm, &subs, endnode);
            }
            for (int k = 0; k < t->n; k++) {
                int e = t->keys[k];
                Trie *sub = t->subs[k];
                if (e == S_ANY) {
                    PtrList_push_back(perm, &subs, sub);
                } else if (tok < 0) {
                    if (e == S_NAME) {
                        extra = "is_name(K[i])";
                        PtrList_push_back(perm, &subs, sub);
                    }
                } else if (e == tok || (e == S_NAME && syms[tok].is_name)
                        || (e == S_SEP && is_sep_token(tok))) {
                    PtrList_push_back(perm, &subs, sub);
                }
            }
            if (subs.size == 0) continue;
            PtrList parts = {0};
            if (extra && !always) PtrList_push_back(perm, &parts, (void *)extra);
            if (!always) {
                PtrList cs = {0};
                bool has_none = false;
                for (int k = 0; k < (int)subs.size; k++) {
                    char *c = trie_cond(subs.data[k], 1);
                    if (!c) has_none = true;
                    bool dup = false;
                    for (int m = 0; m < (int)cs.size && c; m++) {
                        dup = dup || base_strcmp(cs.data[m], c) == 0;
                    }
                    if (c && !dup) PtrList_push_back(perm, &cs, c);
                }
                if (!has_none) {
                    PtrList_push_back(perm, &parts, cs.size == 1 ? cs.data[0]
                        : sfmt("(%s)", join(&cs, " || ")));
                }
            }
            for (int k = 0; k < decisions[n].npreds; k++) {
                PtrList_push_back(perm, &parts, pred_cond(decisions[n].preds[k].pred,
                    decisions[n].preds[k].pos));
            }
            used[n] = true;
            if (parts.size) {
                PtrList_push_back(perm, &lines, sfmt("if (%s) goto _alt%d;",
                    join(&parts, " && "), n));
            } else {
                PtrList_push_back(perm, &lines, sfmt("goto _alt%d;", n));
                final = true;
            }
        }
        if (tok < 0) {
            case_lines[toks.size] = lines;
            case_final[toks.size] = final;
            break;
        }
        int c = 0;
        for (; c < ncases; c++) {
            if (case_final[c] != final || case_lines[c].size != lines.size) continue;
            bool same = true;
            for (int k = 0; k < (int)lines.size && same; k++) {
                same = base_strcmp(case_lines[c].data[k], lines.data[k]) == 0;
            }
            if (same) break;
        }
        if (c == ncases) {
            case_lines[c] = lines;
            case_final[c] = final;
            ncases++;
        }
        IntList_push_back(perm, &case_toks[c], tok);
    }
    emit(2, "switch (K[i]) {");
    for (int c = 0; c < ncases; c++) {
        IntList *ts = &case_toks[c];
        for (int k = 0; k < (int)ts->size; k += 4) {
            strbuf b = {0};
            for (int m = k; m < k + 4 && m < (int)ts->size; m++) {
                if (m > k) strbuf_append_char(perm, &b, ' ');
                strbuf_printf(perm, &b, "case %s:", syms[ts->data[m]].name);
            }
            emit(3, strbuf_to_cstr(perm, &b));
        }
        for (int k = 0; k < (int)case_lines[c].size; k++) emit(4, case_lines[c].data[k]);
        if (!case_final[c]) emit(4, "break;");
    }
    emit(3, "default:");
    for (int k = 0; k < (int)case_lines[toks.size].size; k++) {
        emit(4, case_lines[toks.size].data[k]);
    }
    if (!case_final[toks.size]) emit(4, "break;");
    emit(2, "}");
    emit(2, none);
    for (int n = 0; n < nalts; n++) {
        Alt *alt = r->alts[n];
        if (!used[n]) {
            error_at(r->line, "alternative %d of rule %s can never be taken",
                n + 1, syms[r->name].name);
        }
        emitf(2, "_alt%d: {", n);
        declare(&all_caps[n], 3);
        Trie *t = tries[n];
        bool special = t->end;
        for (int k = 0; k < t->n; k++) {
            int e = t->keys[k];
            special = special || e == S_ANY || e == S_NAME || e == S_SEP;
        }
        bool known = single_token(alt) && !special;
        bool returned = gen_seq(alt->items, alt->n, 3, known, r, &all_caps[n]);
        finish_alt(r, returned);
        emit(2, "}");
    }
}

static char *pystrip(const char *s)
{
    size_t a = 0, n = base_strlen(s);
    while (a < n && regex_is_space((unsigned char)s[a])) a++;
    while (n > a && regex_is_space((unsigned char)s[n-1])) n--;
    return xstrndup(s + a, n - a);
}

static void gen_rule(Rule *r)
{
    char *params = pystrip(r->params);
    emitf(1, "%s %s(%s) {", r->type, syms[r->name].name, params);
    int rc[2];
    if (regex_search(re_size_t_s, params, (int)base_strlen(params), 0, rc)) {
        emit(2, "size_t _s = s;");
    } else {
        emit(2, "size_t _s = i;");
    }
    emit(2, "(void)_s;");
    emit(2, "Location l, lm;");
    emit(2, "(void)l; (void)lm;");
    char *none;
    if (r->nullable) {
        none = r->hook ? sfmt("return %s;", hook(r)) : xstrdup("return {};");
    } else {
        none = sfmt("unsup(%d);", r->line);
    }
    char *where = sfmt("rule %s", syms[r->name].name);
    Decision *decisions = decide(r->alts, r->nalts, where, r->line);
    char **conds = arena_new_array(perm, char *, r->nalts);
    for (int n = 0; n < r->nalts; n++) {
        conds[n] = condition(decisions[n].seqs, decisions[n].preds,
            decisions[n].npreds);
    }
    Caps *all_caps = arena_new_array_zero(perm, Caps, r->nalts);
    for (int a = 0; a < r->nalts; a++) captures(r->alts[a], &all_caps[a]);
    if (r->nalts == 1 && !r->nullable) {
        declare(&all_caps[0], 2);
        bool returned = gen_seq(r->alts[0]->items, r->alts[0]->n, 2, false, r,
            &all_caps[0]);
        if (!returned && base_strcmp(r->type, "void") != 0) {
            emitf(2, "unsup(%d);", r->line);
        }
    } else if (r->nalts <= 4) {
        // if / else if chain; each alternative in its own block
        bool closed = false;
        for (int n = 0; n < r->nalts; n++) {
            Alt *alt = r->alts[n];
            char *cond = conds[n];
            if (!cond) {
                if (n != r->nalts - 1) {
                    error_at(r->line, "alternative %d of rule %s can never be "
                        "taken", n + 2, syms[r->name].name);
                }
                emit(2, n == 0 ? "{" : "} else {");
                closed = true;
            } else {
                emitf(2, "%s (%s) {", n == 0 ? "if" : "} else if", cond);
            }
            declare(&all_caps[n], 3);
            bool returned = gen_seq(alt->items, alt->n, 3, cond
                && single_token(alt), r, &all_caps[n]);
            finish_alt(r, returned);
        }
        if (!closed) {
            emit(2, "} else {");
            emit(3, none);
        }
        emit(2, "}");
    } else {
        gen_switch(r, decisions, all_caps, none);
    }
    emit(1, "}");
    emit(0, "");
}

static int cmp_prec(const void *a, const void *b)
{
    int x = *(const int *)a, y = *(const int *)b;
    return x < y ? -1 : x > y;
}

static void gen_operators(OpTable *t)
{
    const char *name = syms[t->name].name;
    emitf(1, "static int %s_precedence(int t) {", name);
    emit(2, "switch (t) {");
    IntList precs = {0};
    for (int k = 0; k < t->nops; k++) {
        if (t->ops[k].assoc != 'p' && !ilist_has(&precs, t->ops[k].prec)) {
            IntList_push_back(perm, &precs, t->ops[k].prec);
        }
    }
    base_sort(precs.data, (size_t)precs.size, sizeof(int), cmp_prec);
    for (int p = 0; p < (int)precs.size; p++) {
        strbuf b = {0};
        bool any = false;
        for (int k = 0; k < t->nops; k++) {
            if (t->ops[k].assoc == 'p' || t->ops[k].prec != precs.data[p]) continue;
            if (any) strbuf_append_char(perm, &b, ' ');
            strbuf_printf(perm, &b, "case %s:", syms[t->ops[k].tok].name);
            any = true;
        }
        strbuf_printf(perm, &b, " return %d;", precs.data[p]);
        emit(3, strbuf_to_cstr(perm, &b));
    }
    emit(3, "default: return 0;");
    emit(2, "}");
    emit(1, "}");
    emit(0, "");
    IntList right = {0};
    for (int k = 0; k < t->nops; k++) {
        if (t->ops[k].assoc == 'r' && !ilist_has(&right, t->ops[k].prec)) {
            IntList_push_back(perm, &right, t->ops[k].prec);
        }
    }
    base_sort(right.data, (size_t)right.size, sizeof(int), cmp_prec);
    emitf(1, "ast_t* %s(int min_prec = 1) {", name);
    emit(2, "size_t _s = i;");
    emit(2, "ast_t *x;");
    emit(2, "switch (K[i]) {");
    for (int k = 0; k < t->nops; k++) {
        Op *op = &t->ops[k];
        if (op->assoc != 'p') continue;
        const char *member = syms[op->tok].member;
        char *action = replace_all(op->action, "@$", "l");
        action = replace_all(action, "$op", sfmt("V[_s].%s",
            member ? member : "None"));
        emitf(3, "case %s: {", syms[op->tok].name);
        emit(4, "i++;");
        emitf(4, "x = %s(%d);", name, op->prec);
        emit(4, "Location l = span(_s);");
        emitf(4, "x = %s;", action);
        emit(4, "break;");
        emit(3, "}");
    }
    emitf(3, "default: x = %s();", syms[t->operand].name);
    emit(2, "}");
    emit(2, "for (;;) {");
    emit(3, "int t = K[i];");
    emitf(3, "int prec = %s_precedence(t);", name);
    emit(3, "if (prec == 0 || prec < min_prec) return x;");
    emit(3, "size_t op = i;");
    emit(3, "(void)op;");
    emit(3, "i++;");
    if (right.size) {
        strbuf b = {0};
        for (int k = 0; k < (int)right.size; k++) {
            if (k) strbuf_append_cstr(perm, &b, " || ");
            strbuf_printf(perm, &b, "prec == %d", right.data[k]);
        }
        emitf(3, "ast_t *y = %s((%s) ? prec : prec + 1);", name, strbuf_to_cstr(perm, &b));
    } else {
        emitf(3, "ast_t *y = %s(prec + 1);", name);
    }
    emit(3, "Location l = span(_s);");
    emit(3, "switch (t) {");
    for (int k = 0; k < t->nops; k++) {
        Op *op = &t->ops[k];
        if (op->assoc == 'p') continue;
        const char *member = syms[op->tok].member;
        char *action = replace_all(op->action, "@$", "l");
        if (base_strstr(action, "$op")) {
            action = replace_all(action, "$op", sfmt("V[op].%s",
                member ? member : "None"));
        }
        emitf(4, "case %s: x = %s; break;", syms[op->tok].name, action);
    }
    emit(4, "default: break;");
    emit(3, "}");
    emit(2, "}");
    emit(1, "}");
    emit(0, "");
}

// `starts_NAME(o)`: does the rule start at the token `i+o`, by the test of
// the generated code? (the predicate `&NAME`)
static void gen_starts(Rule *r)
{
    if (!r->nullable) {
        error_at(r->line, "`&%s` needs `rule %s?`", syms[r->name].name,
            syms[r->name].name);
    }
    base_str = "o";
    char *where = sfmt("rule %s", syms[r->name].name);
    Decision *d = decide(r->alts, r->nalts, where, r->line);
    PtrList conds = {0};
    bool any_none = false;
    for (int n = 0; n < r->nalts; n++) {
        char *c = condition(d[n].seqs, d[n].preds, d[n].npreds);
        int fname, fpos;
        if (null_start(r->alts[n], &fname, &fpos)) {
            // Null if the rule that it starts with is
            starts_add(fname);
            char *o = offset_of(fpos);
            char *c2 = sfmt("starts_%s(%s)", syms[fname].name, o[0] ? o : "0");
            c = c ? sfmt("%s && %s", c, c2) : c2;
        }
        if (!c) any_none = true;
        PtrList_push_back(perm, &conds, c);
    }
    base_str = NULL;
    base_int = 0;
    if (any_none) {
        error_at(r->line, "`&%s`: the rule can start with any token",
            syms[r->name].name);
    }
    emitf(1, "bool starts_%s(size_t o) const {", syms[r->name].name);
    strbuf b = {0};
    for (int k = 0; k < (int)conds.size; k++) {
        if (k) strbuf_append_cstr(perm, &b, "\n            || ");
        strbuf_printf(perm, &b, "(%s)", (char *)conds.data[k]);
    }
    emitf(2, "return %s;", strbuf_to_cstr(perm, &b));
    emit(1, "}");
    emit(0, "");
}

char *generate(const char *source)
{
    emitf(0, "// Generated by llgen from %s; do not edit.", source);
    emit(0, "// Member functions of the parser, one per rule.");
    emit(0, "");
    emit(1, "// The token at which the first alternative of the innermost "
        "`( A / B )`");
    emit(1, "// started, if any");
    emit(1, "size_t try_start = SIZE_MAX;");
    emit(0, "");
    emit(1, "// A name: TK_NAME or a keyword that can be a name (%keyword)");
    emit(1, "static bool is_name(int t) {");
    emit(2, "switch (t) {");
    IntList names = {0};
    for (int s = 0; s < nsyms; s++) {
        if (syms[s].is_name) IntList_push_back(perm, &names, s);
    }
    base_sort(names.data, (size_t)names.size, sizeof(int), cmp_sym_q);
    for (int k = 0; k < (int)names.size; k += 4) {
        strbuf b = {0};
        for (int m = k; m < k + 4 && m < (int)names.size; m++) {
            if (m > k) strbuf_append_char(perm, &b, ' ');
            strbuf_printf(perm, &b, "case %s:", syms[names.data[m]].name);
        }
        emit(3, strbuf_to_cstr(perm, &b));
    }
    emit(4, "return true;");
    emit(3, "default: return false;");
    emit(2, "}");
    emit(1, "}");
    emit(0, "");
    for (int k = 0; k < (int)G.lookaheads.size; k++) gen_lookahead(G.lookaheads.data[k]);
    for (int k = 0; k < (int)G.operators.size; k++) gen_operators(G.operators.data[k]);
    for (int k = 0; k < (int)G.rules.size; k++) gen_rule(G.rules.data[k]);
    IntList done = {0};
    for (;;) {
        int next = -1;
        for (int k = 0; k < (int)starts.size; k++) {
            int s = starts.data[k];
            if (ilist_has(&done, s)) continue;
            if (next < 0 || sym_cmp(s, next) < 0) next = s;
        }
        if (next < 0) break;
        IntList_push_back(perm, &done, next);
        gen_starts(syms[next].rule);
    }
    strbuf b = {0};
    for (int k = 0; k < (int)out.size; k++) {
        strbuf_append_cstr(perm, &b, out.data[k]);
        strbuf_append_char(perm, &b, '\n');
    }
    return strbuf_to_cstr(perm, &b);
}
