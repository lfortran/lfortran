// Reading the grammar: the tokens and the rules

#include "llgen.h"
#include "regex.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

Grammar G;

Item *new_item(ItemKind kind, int line)
{
    Item *it = xcalloc(1, sizeof(Item));
    it->kind = kind;
    it->line = line;
    it->id = G.nitems++;
    it->name = -1;
    it->sep = -1;
    return it;
}

Alt *new_alt(void)
{
    Alt *a = xcalloc(1, sizeof(Alt));
    a->id = G.nalts++;
    return a;
}

void alt_push(Alt *a, Item *it)
{
    a->items = xrealloc(a->items, (size_t)(a->n + 1) * sizeof(Item *));
    a->items[a->n++] = it;
}

bool has_value(const Item *pred)
{
    if (!pred->pattern) return false;
    for (int a = 0; a < pred->pattern->nalts; a++) {
        for (int k = 0; k < pred->pattern->lens[a]; k++) {
            if (syms[pred->pattern->alts[a][k]].base >= 0) return true;
        }
    }
    return false;
}

// The text of the file; "\r\n" and "\r" are new lines
static char *read_text(const char *filename)
{
    FILE *f = fopen(filename, "rb");
    if (!f) die("llgen: cannot open %s", filename);
    Str b = {0};
    char buf[65536];
    size_t n;
    while ((n = fread(buf, 1, sizeof(buf), f)) > 0) str_addn(&b, buf, n);
    fclose(f);
    char *s = str_take(&b);
    size_t j = 0;
    for (size_t i = 0; s[i]; i++) {
        if (s[i] == '\r') {
            s[j++] = '\n';
            if (s[i+1] == '\n') i++;
        } else {
            s[j++] = s[i];
        }
    }
    s[j] = 0;
    return s;
}

// The text without the white space at both ends
static char *strip(const char *s, size_t n)
{
    size_t a = 0;
    while (a < n && py_isspace((unsigned char)s[a])) a++;
    while (n > a && py_isspace((unsigned char)s[n-1])) n--;
    return xstrndup(s + a, n - a);
}

// The words separated by white space
static char **split_words(const char *s, int *count)
{
    PtrList w = {0};
    size_t i = 0, n = strlen(s);
    while (i < n) {
        while (i < n && py_isspace((unsigned char)s[i])) i++;
        if (i >= n) break;
        size_t j = i;
        while (j < n && !py_isspace((unsigned char)s[j])) j++;
        plist_push(&w, xstrndup(s + i, j - i));
        i = j;
    }
    *count = w.n;
    return (char **)w.a;
}

static char *join_words(const char *s)
{
    int n;
    char **w = split_words(s, &n);
    Str b = {0};
    for (int k = 0; k < n; k++) {
        if (k) str_addc(&b, ' ');
        str_add(&b, w[k]);
    }
    return str_take(&b);
}

static bool starts_with(const char *s, const char *prefix)
{
    return strncmp(s, prefix, strlen(prefix)) == 0;
}

// ----------------------------------------------------------------------------
// Tokens

static void add_alias(const char *text, int s)
{
    for (int k = 0; k < G.nalias; k++) {
        if (strcmp(G.alias_text[k], text) == 0) {
            G.alias_sym[k] = s;
            return;
        }
    }
    G.alias_text = xrealloc(G.alias_text, (size_t)(G.nalias + 1)
        * sizeof(char *));
    G.alias_sym = xrealloc(G.alias_sym, (size_t)(G.nalias + 1) * sizeof(int));
    G.alias_text[G.nalias] = xstrdup(text);
    G.alias_sym[G.nalias++] = s;
}

static int find_alias(const char *text, size_t n)
{
    for (int k = 0; k < G.nalias; k++) {
        if (strlen(G.alias_text[k]) == n
                && strncmp(G.alias_text[k], text, n) == 0) {
            return G.alias_sym[k];
        }
    }
    return -1;
}

int alias_of_sym(int s)
{
    int r = -1;
    for (int k = 0; k < G.nalias; k++) {
        if (G.alias_sym[k] == s) r = k;
    }
    return r;
}

void read_tokens(const char *filename)
{
    S_END = sym("...");
    S_ANY = sym("_");
    S_NAME = sym("NAME");
    S_SEP = sym("SEP");
    S_EOF = sym("END_OF_FILE");
    S_NESTED = sym("NESTED");
    S_TK_NAME = sym("TK_NAME");
    S_TK_NEWLINE = sym("TK_NEWLINE");
    syms[S_TK_NAME].is_name = true;
    Regex *re = re_compile("%(token|keyword)\\s+(?:<(\\w+)>\\s+)?(\\w+)"
        "(?:\\s+\"([^\"]+)\")?(?:\\s+(\\d+))?\\s*$");
    int caps[12];
    char *text = read_text(filename);
    char *p = text;
    while (*p) {
        char *e = strchr(p, '\n');
        size_t n = e ? (size_t)(e - p) + 1 : strlen(p);
        if (re_match(re, p, (int)n, 0, caps)) {
            int t = sym(re_group(p, caps, 3));
            G.token_syms = xrealloc(G.token_syms, (size_t)(G.ntokens + 1)
                * sizeof(int));
            G.token_values = xrealloc(G.token_values, (size_t)(G.ntokens + 1)
                * sizeof(char *));
            G.token_syms[G.ntokens] = t;
            G.token_values[G.ntokens++] = re_group(p, caps, 5);
            syms[t].token = true;
            syms[t].member = re_group(p, caps, 2);
            char *alias = re_group(p, caps, 4);
            if (alias) add_alias(alias, t);
            if (p[1] == 'k') syms[t].is_name = true;
        } else if (starts_with(p, "%token") || starts_with(p, "%keyword")) {
            die("%s: bad token declaration: %s", filename, xstrndup(p, n));
        }
        p += n;
    }
}

char *tokens_header(const char *source)
{
    Str b = {0};
    str_addf(&b, "// Generated by llgen from %s, do not edit\n\n", source);
    str_add(&b, "#ifndef LFORTRAN_PARSER_TOKENS_H\n");
    str_add(&b, "#define LFORTRAN_PARSER_TOKENS_H\n\n");
    str_add(&b, "enum yytokentype {\n");
    int n = 258;
    for (int k = 0; k < G.ntokens; k++) {
        if (G.token_values[k]) {
            str_addf(&b, "    %s = %s,\n", syms[G.token_syms[k]].name,
                G.token_values[k]);
        } else {
            str_addf(&b, "    %s = %d,\n", syms[G.token_syms[k]].name, n++);
        }
    }
    str_add(&b, "    // One more than the last token\n");
    str_addf(&b, "    TOKEN_END = %d,\n", n);
    str_add(&b, "};\n\n#endif\n");
    return str_take(&b);
}

// ----------------------------------------------------------------------------
// The parser of the bodies of rules, descriptions and lookaheads

typedef struct {
    const char *s;
    int len;
    int i;
    int line;
    bool ordered;
} BP;

static Regex *re_word, *re_group_cap, *re_hook, *re_cap, *re_tok;

static BP bp_new(const char *s, int line)
{
    BP p = {s, (int)strlen(s), 0, line, false};
    return p;
}

static char bp_at(const BP *p, int i)
{
    return i >= 0 && i < p->len ? p->s[i] : 0;
}

static void bp_skip(BP *p)
{
    while (p->i < p->len) {
        char c = p->s[p->i];
        if (c == '\n') {
            p->line++;
            p->i++;
        } else if (py_isspace((unsigned char)c)) {
            p->i++;
        } else if (c == '/' && bp_at(p, p->i + 1) == '/') {
            while (p->i < p->len && p->s[p->i] != '\n') p->i++;
        } else {
            break;
        }
    }
}

static bool bp_startswith(const BP *p, const char *text)
{
    size_t n = strlen(text);
    return (size_t)(p->len - p->i) >= n && strncmp(p->s + p->i, text, n) == 0;
}

static bool bp_peek(BP *p, const char *text)
{
    bp_skip(p);
    return bp_startswith(p, text);
}

static bool bp_take(BP *p, const char *text)
{
    if (bp_peek(p, text)) {
        p->i += (int)strlen(text);
        return true;
    }
    return false;
}

static int bp_index(const BP *p, char c, int from, int line)
{
    for (int j = from; j < p->len; j++) {
        if (p->s[j] == c) return j;
    }
    error_at(line, "a string without the final `\"`");
    return -1;
}

// A token name or an alias in quotes, at the current position
static int bp_token(BP *p)
{
    bp_skip(p);
    if (p->i >= p->len) error_at(p->line, "expected a token");
    if (p->s[p->i] == '"') {
        int j = bp_index(p, '"', p->i + 1, p->line);
        int t = find_alias(p->s + p->i + 1, (size_t)(j - p->i - 1));
        if (t < 0) {
            error_at(p->line, "unknown token \"%s\"", xstrndup(p->s + p->i + 1,
                (size_t)(j - p->i - 1)));
        }
        p->i = j + 1;
        return t;
    }
    int caps[2];
    if (!re_match(re_word, p->s, p->len, p->i, caps)) {
        error_at(p->line, "expected a token");
    }
    p->i = caps[1];
    return symn(p->s + caps[0], (size_t)(caps[1] - caps[0]));
}

static bool known_token(int t)
{
    return t == S_ANY || t == S_NAME || t == S_SEP || syms[t].token;
}

static LookSeq **bp_look_alts(BP *p, int *n);

// A list of items, each a token, a negation `~[...]`, NESTED or a group
static LookSeq *bp_look_seq(BP *p)
{
    LookSeq *seq = xcalloc(1, sizeof(LookSeq));
    seq->id = G.nlookseqs++;
    plist_push(&G.lookseqs, seq);
    for (;;) {
        bp_skip(p);
        if (p->i >= p->len || p->s[p->i] == '|' || p->s[p->i] == ')') {
            return seq;
        }
        LookItem item;
        memset(&item, 0, sizeof(item));
        if (bp_take(p, "(")) {
            item.kind = LK_GROUP;
            item.alts = bp_look_alts(p, &item.nalts);
            if (!bp_take(p, ")")) error_at(p->line, "expected )");
        } else if (bp_take(p, "~[")) {
            IntList toks = {0};
            ilist_push(&toks, bp_token(p));
            while (bp_take(p, "|")) ilist_push(&toks, bp_token(p));
            if (!bp_take(p, "]")) error_at(p->line, "expected ]");
            item.kind = LK_NOT;
            item.toks = toks.a;
            item.ntoks = toks.n;
        } else {
            int t = bp_token(p);
            if (t == S_NESTED) {
                item.kind = LK_NESTED;
            } else {
                if (!known_token(t)) {
                    error_at(p->line, "unknown token %s", syms[t].name);
                }
                item.kind = LK_TOK;
                item.tok = t;
            }
        }
        if (p->i < p->len && (p->s[p->i] == '*' || p->s[p->i] == '?')) {
            item.suffix = p->s[p->i++];
        }
        seq->items = xrealloc(seq->items, (size_t)(seq->n + 1)
            * sizeof(LookItem));
        seq->items[seq->n++] = item;
    }
}

static LookSeq **bp_look_alts(BP *p, int *n)
{
    PtrList alts = {0};
    plist_push(&alts, bp_look_seq(p));
    while (bp_take(p, "|")) plist_push(&alts, bp_look_seq(p));
    *n = alts.n;
    return (LookSeq **)alts.a;
}

static Alt *bp_seq(BP *p);

// The alternatives, separated by `|`, or by `/` for an ordered choice
// (then `p->ordered` is true)
static Alt **bp_alts(BP *p, int *n)
{
    PtrList alts = {0};
    plist_push(&alts, bp_seq(p));
    bool ordered = false;
    for (;;) {
        if (bp_take(p, "|")) {
            if (ordered) error_at(p->line, "`|` and `/` in one choice");
            plist_push(&alts, bp_seq(p));
        } else if (bp_take(p, "/")) {
            if (alts.n > 1 && !ordered) {
                error_at(p->line, "`|` and `/` in one choice");
            }
            ordered = true;
            plist_push(&alts, bp_seq(p));
        } else {
            p->ordered = ordered;
            *n = alts.n;
            return (Alt **)alts.a;
        }
    }
}

static Item *bp_item(BP *p);

static Alt *bp_seq(BP *p)
{
    Alt *a = new_alt();
    if (bp_take(p, "%prefer")) a->prefer = true;
    for (;;) {
        bp_skip(p);
        if (p->i >= p->len || strchr("|)/", p->s[p->i])) return a;
        Item *it = bp_item(p);
        alt_push(a, it);
        if (it->kind == IT_RESULT) {
            bp_skip(p);
            if (p->i < p->len && !strchr("|)/", p->s[p->i])) {
                error_at(p->line, "nothing can follow `=> ...`");
            }
            return a;
        }
    }
}

// The text up to the matching `close`; the position is after the `open`
static char *bp_balanced(BP *p, char open, char close)
{
    int depth = 1;
    int j = p->i;
    while (depth > 0) {
        if (j >= p->len) error_at(p->line, "unbalanced %c", open);
        char c = p->s[j];
        if (c == open) depth++;
        else if (c == close) depth--;
        else if (c == '"') j = bp_index(p, '"', j + 1, p->line);
        j++;
    }
    char *text = xstrndup(p->s + p->i, (size_t)(j - 1 - p->i));
    for (char *c = text; *c; c++) {
        if (*c == '\n') p->line++;
    }
    p->i = j;
    return text;
}

static Pattern *bp_pattern(BP *p)
{
    char *text = bp_balanced(p, '[', ']');
    BP q = bp_new(text, p->line);
    Pattern *pat = xcalloc(1, sizeof(Pattern));
    IntList cur = {0};
    PtrList alts = {0};
    IntList lens = {0};
    for (;;) {
        bp_skip(&q);
        if (q.i >= q.len) break;
        if (bp_take(&q, "|")) {
            plist_push(&alts, cur.a);
            ilist_push(&lens, cur.n);
            memset(&cur, 0, sizeof(cur));
        } else {
            int t = bp_token(&q);
            if (!known_token(t)) {
                error_at(p->line, "unknown token %s", syms[t].name);
            }
            bp_skip(&q);
            if (bp_startswith(&q, "{")) {
                if (t == S_ANY || t == S_NAME || t == S_SEP) {
                    error_at(p->line, "a condition needs a token: %s",
                        syms[t].name);
                }
                q.i++;
                char *cond = join_words(bp_balanced(&q, '{', '}'));
                int base = t;
                t = sym(sfmt("%s{%s}", syms[t].name, cond));
                syms[t].base = base;
            }
            ilist_push(&cur, t);
        }
    }
    plist_push(&alts, cur.a);
    ilist_push(&lens, cur.n);
    pat->nalts = alts.n;
    pat->alts = (int **)alts.a;
    pat->lens = lens.a;
    return pat;
}

// The expression after `=>`: to the end of the line on which its
// parentheses are balanced
static char *bp_result(BP *p)
{
    bp_skip(p);
    int j = p->i;
    int depth = 0;
    while (j < p->len) {
        char c = p->s[j];
        if (c == '(' || c == '[' || c == '{') {
            depth++;
        } else if (c == ')' || c == ']' || c == '}') {
            if (depth == 0) break;
            depth--;
        } else if (c == '"') {
            j = bp_index(p, '"', j + 1, p->line);
        } else if (c == '\n' && depth == 0) {
            break;
        } else if (c == '|' && depth == 0
                && bp_at(p, j - 1 >= 0 ? j - 1 : p->len - 1) != '|'
                && bp_at(p, j + 1) != '|') {
            break;
        }
        j++;
    }
    char *text = strip(p->s + p->i, (size_t)(j - p->i));
    for (int k = p->i; k < j; k++) {
        if (p->s[k] == '\n') p->line++;
    }
    p->i = j;
    return join_words(text);
}

static Item *bp_item(BP *p)
{
    bp_skip(p);
    int line = p->line;
    int caps[8];
    if (bp_take(p, "=>")) {
        Item *it = new_item(IT_RESULT, line);
        it->expr = bp_result(p);
        return it;
    }
    if (bp_take(p, "^")) return new_item(IT_MARK, line);
    if (bp_startswith(p, "&[") || bp_startswith(p, "![")) {
        bool neg = p->s[p->i] == '!';
        p->i += 2;
        Item *it = new_item(IT_PRED, line);
        it->neg = neg;
        it->pattern = bp_pattern(p);
        return it;
    }
    if (bp_at(p, p->i) == '&' || bp_at(p, p->i) == '!') {
        bool neg = p->s[p->i] == '!';
        p->i++;
        if (!re_match(re_word, p->s, p->len, p->i, caps)) {
            error_at(line, "expected a predicate");
        }
        p->i = caps[1];
        Item *it = new_item(IT_PRED, line);
        it->neg = neg;
        it->name = symn(p->s + caps[0], (size_t)(caps[1] - caps[0]));
        return it;
    }
    char *group_cap = NULL;
    if (re_match(re_group_cap, p->s, p->len, p->i, caps)) {
        group_cap = re_group(p->s, caps, 1);
        p->i = caps[1] - 1;
    }
    if (bp_take(p, "(")) {
        Item *g = new_item(IT_GROUP, line);
        g->alts = bp_alts(p, &g->nalts);
        bool ordered = p->ordered;
        if (!bp_take(p, ")")) error_at(p->line, "expected )");
        if (bp_startswith(p, "?") || bp_startswith(p, "*")) {
            g->suffix = p->s[p->i++];
        }
        g->cap = group_cap;
        g->ordered = ordered;
        if (ordered && (g->suffix || group_cap || g->nalts != 2)) {
            error_at(line, "an ordered choice is `( A / B )`");
        }
        while (g->suffix == '*') {
            bp_skip(p);
            if (!re_match(re_hook, p->s, p->len, p->i, caps)) break;
            p->i = caps[1];
            char *kind = re_group(p->s, caps, 1);
            char *call = re_group(p->s, caps, 2);
            if (bp_startswith(p, "(")) {
                p->i++;
                call = sfmt("%s(%s)", call, bp_balanced(p, '(', ')'));
            } else {
                call = sfmt("%s()", call);
            }
            if (strcmp(kind, "recover") == 0) g->recover = call;
            else g->otherwise = call;
        }
        return g;
    }
    char *cap = NULL;
    if (re_match(re_cap, p->s, p->len, p->i, caps)) {
        cap = re_group(p->s, caps, 1);
        p->i = caps[1];
    }
    if (bp_at(p, p->i) == '"' || re_match(re_tok, p->s, p->len, p->i, caps)) {
        int t = bp_token(p);
        if (!syms[t].token) error_at(line, "unknown token %s", syms[t].name);
        Item *it = new_item(IT_TOK, line);
        it->name = t;
        it->cap = cap;
        if (bp_startswith(p, "?")) {
            p->i++;
            it->optional = true;
        }
        return it;
    }
    if (!re_match(re_word, p->s, p->len, p->i, caps)) {
        int n = p->len - p->i < 10 ? p->len - p->i : 10;
        error_at(line, "unexpected `%s`", xstrndup(p->s + p->i, (size_t)n));
    }
    p->i = caps[1];
    Item *it = new_item(IT_CALL, line);
    it->name = symn(p->s + caps[0], (size_t)(caps[1] - caps[0]));
    it->args = xstrdup("");
    if (bp_startswith(p, "(")) {
        p->i++;
        it->args = bp_balanced(p, '(', ')');
    }
    it->cap = cap;
    char c = bp_at(p, p->i);
    if (p->i < p->len && (c == '?' || c == '*' || c == '+')) {
        it->suffix = c;
        p->i++;
    } else if (bp_peek(p, "%")) {
        p->i++;
        it->suffix = '%';
        it->sep = bp_token(p);
    }
    return it;
}

// ----------------------------------------------------------------------------
// The declarations

typedef struct {
    char **lines;
    int n;
} Lines;

static Lines split_lines(char *text)
{
    Lines L = {0};
    PtrList l = {0};
    char *p = text;
    for (;;) {
        char *e = strchr(p, '\n');
        if (!e) {
            plist_push(&l, xstrdup(p));
            break;
        }
        plist_push(&l, xstrndup(p, (size_t)(e - p)));
        p = e + 1;
    }
    L.lines = (char **)l.a;
    L.n = l.n;
    return L;
}

static char *join_lines(Lines *L, int from, int to)
{
    Str b = {0};
    for (int k = from; k < to; k++) {
        if (k > from) str_addc(&b, '\n');
        str_add(&b, L->lines[k]);
    }
    return str_take(&b);
}

static char *stripped(Lines *L, int k)
{
    return strip(L->lines[k], strlen(L->lines[k]));
}

static int *read_token_list(const char *text, int line, int *n)
{
    BP p = bp_new(text, line);
    IntList l = {0};
    for (;;) {
        bp_skip(&p);
        if (p.i >= p.len) break;
        ilist_push(&l, bp_token(&p));
    }
    *n = l.n;
    return l.a ? l.a : xmalloc(sizeof(int));
}

static int second_word(const char *s, int line)
{
    int n;
    char **w = split_words(s, &n);
    if (n < 2) error_at(line, "a name is missing");
    return sym(w[1]);
}

void read_grammar(const char *filename)
{
    re_word = re_compile("\\w+");
    re_group_cap = re_compile("(\\w+)=\\(");
    re_hook = re_compile("(recover|else):\\s*(\\w+)");
    re_cap = re_compile("(\\w+)=(?![>=])");
    re_tok = re_compile("(TK_|KW_)\\w+|END_OF_FILE\\b");
    Regex *re_extern = re_compile("%extern\\s+(\\w+)\\s*->\\s*(.+?)"
        "(?:\\s+(first|token):\\s*(.*))?$");
    Regex *re_nested = re_compile(
        "%nested\\s+(.+?)\\s*:\\s*(.+?)\\s+until\\s+(.+)$");
    Regex *re_op = re_compile(
        "\\s*(left|right|prefix)\\s+(\\d+)\\s+(\\S+)\\s+=>\\s*(.*)$");
    Regex *re_rule = re_compile(
        "rule\\s+(\\w+)(\\?)?\\s*(?:\\((.*)\\))?\\s*->\\s*(.+)$");
    Regex *re_type = re_compile(
        "(.*?)(?:\\s+else:\\s*(\\S+))?(?:\\s+resume:\\s*(\\S+))?$");
    int caps[16];
    Lines L = split_lines(read_text(filename));
    int i = 0;
    while (i < L.n) {
        char *s = stripped(&L, i);
        int slen = (int)strlen(s);
        if (s[0] == 0 || starts_with(s, "//")) {
            i++;
        } else if (starts_with(s, "%extern ")) {
            if (!re_match(re_extern, s, slen, 0, caps)) {
                error_at(i + 1, "bad %%extern");
            }
            int name = sym(re_group(s, caps, 1));
            Extern *ext = xcalloc(1, sizeof(Extern));
            char *type = re_group(s, caps, 2);
            ext->type = strip(type, strlen(type));
            char *first = re_group(s, caps, 4);
            if (first) {
                ext->has_first = true;
                ext->first = read_token_list(first, i + 1, &ext->nfirst);
            }
            char *kind = re_group(s, caps, 3);
            ext->single = kind && strcmp(kind, "token") == 0;
            if (!syms[name].ext) {
                syms[name].ext_order = G.externs.n;
                ilist_push(&G.externs, name);
            }
            syms[name].ext = ext;
            int j = i + 1;
            while (j < L.n && starts_with(stripped(&L, j), "//")) j++;
            if (j < L.n && starts_with(stripped(&L, j), ":")) {
                // The description: alternatives as in a rule
                int k = j;
                while (strcmp(stripped(&L, k), ";") != 0) {
                    k++;
                    if (k >= L.n) {
                        error_at(i + 1, "a description without the final "
                            "`;` line");
                    }
                }
                char *body = join_lines(&L, j, k);
                char *c = strchr(body, ':');
                BP p = bp_new(c + 1, j + 1);
                ext->has_alts = true;
                ext->alts = bp_alts(&p, &ext->nalts);
                bp_skip(&p);
                if (p.i != p.len) {
                    error_at(p.line, "unexpected `%c`", p.s[p.i]);
                }
                for (int a = 0; a < ext->nalts; a++) {
                    for (int m = 0; m < ext->alts[a]->n; m++) {
                        if (ext->alts[a]->items[m]->kind == IT_RESULT) {
                            error_at(j + 1, "a description has no `=>`");
                        }
                    }
                }
                i = k + 1;
            } else {
                i++;
            }
        } else if (starts_with(s, "%start ")) {
            ilist_push(&G.start, second_word(s, i + 1));
            i++;
        } else if (starts_with(s, "%token ") || starts_with(s, "%keyword ")) {
            i++;
        } else if (starts_with(s, "%predicate ")) {
            int p = second_word(s, i + 1);
            syms[p].predicate = true;
            i++;
        } else if (starts_with(s, "%nested ")) {
            if (!re_match(re_nested, s, slen, 0, caps)) {
                error_at(i + 1, "bad %%nested");
            }
            G.has_nested = true;
            for (int g = 0; g < 3; g++) {
                memset(&G.nested[g], 0, sizeof(IntList));
                int n;
                int *toks = read_token_list(re_group(s, caps, g + 1), i + 1,
                    &n);
                for (int k = 0; k < n; k++) ilist_push(&G.nested[g], toks[k]);
            }
            i++;
        } else if (starts_with(s, "%lookahead ")) {
            int name = second_word(s, i + 1);
            int j = i + 1;
            while (j >= L.n || strcmp(stripped(&L, j), ";") != 0) {
                j++;
                if (j >= L.n) {
                    error_at(i + 1, "lookahead without the final `;` line");
                }
            }
            char *body = join_lines(&L, i + 1, j);
            char *b = body;
            while (*b && py_isspace((unsigned char)*b)) b++;
            if (*b != ':') error_at(i + 2, "a lookahead starts with `:`");
            *strchr(body, ':') = ' ';
            BP p = bp_new(body, i + 2);
            Lookahead *la = xcalloc(1, sizeof(Lookahead));
            la->name = name;
            la->alts = bp_look_alts(&p, &la->nalts);
            la->line = i + 1;
            bp_skip(&p);
            if (p.i < p.len) error_at(p.line, "unexpected `%c`", p.s[p.i]);
            plist_push(&G.lookaheads, la);
            if (!syms[name].la) syms[name].la = la;
            syms[name].predicate = true;
            i = j + 1;
        } else if (starts_with(s, "%operators ")) {
            int n;
            char **w = split_words(s, &n);
            if (n != 3) error_at(i + 1, "bad %%operators");
            OpTable *t = xcalloc(1, sizeof(OpTable));
            t->name = sym(w[1]);
            t->operand = sym(w[2]);
            int j = i + 1;
            for (;;) {
                if (j >= L.n) error_at(i + 1, "%%operators without %%end");
                if (strcmp(stripped(&L, j), "%end") == 0) break;
                char *l = L.lines[j];
                if (!re_match(re_op, l, (int)strlen(l), 0, caps)) {
                    error_at(j + 1, "bad operator line");
                }
                BP p = bp_new(re_group(l, caps, 3), j + 1);
                Op op;
                op.assoc = re_group(l, caps, 1)[0];
                op.prec = atoi(re_group(l, caps, 2));
                op.tok = bp_token(&p);
                char *action = re_group(l, caps, 4);
                op.action = strip(action, strlen(action));
                t->ops = xrealloc(t->ops, (size_t)(t->nops + 1) * sizeof(Op));
                t->ops[t->nops++] = op;
                j++;
            }
            plist_push(&G.operators, t);
            i = j + 1;
        } else if (starts_with(s, "rule ")) {
            if (!re_match(re_rule, s, slen, 0, caps)) {
                error_at(i + 1, "bad rule header");
            }
            char *rname = re_group(s, caps, 1);
            bool nullable = caps[4] >= 0;
            char *params = re_group(s, caps, 3);
            char *rest = re_group(s, caps, 4);
            int j = i + 1;
            while (j >= L.n || strcmp(stripped(&L, j), ";") != 0) {
                j++;
                if (j >= L.n) {
                    error_at(i + 1, "rule without the final `;` line");
                }
            }
            char *body = join_lines(&L, i + 1, j);
            char *b = body;
            while (*b && py_isspace((unsigned char)*b)) b++;
            if (*b != ':') {
                error_at(i + 2, "the alternatives of a rule start with `:`");
            }
            char *c = strchr(body, ':');
            int nl = 0;
            for (char *x = body; x < c; x++) nl += *x == '\n';
            BP p = bp_new(c + 1, i + 2 + nl);
            Rule *r = xcalloc(1, sizeof(Rule));
            r->alts = bp_alts(&p, &r->nalts);
            if (p.ordered) {
                error_at(i + 1, "an ordered choice is a group, `( A / B )`");
            }
            bp_skip(&p);
            if (p.i != p.len) error_at(p.line, "unexpected `%c`", p.s[p.i]);
            int tcaps[8];
            re_match(re_type, rest, (int)strlen(rest), 0, tcaps);
            char *type = re_group(rest, tcaps, 1);
            char *hook = re_group(rest, tcaps, 2);
            char *resume = re_group(rest, tcaps, 3);
            if (hook && !nullable) {
                error_at(i + 1, "`else:` needs `rule %s?`", rname);
            }
            if (resume && !starts_with(type, "Vec<")) {
                error_at(i + 1, "`resume:` needs a list");
            }
            r->name = sym(rname);
            r->params = params ? params : xstrdup("");
            r->type = strip(type, strlen(type));
            r->nullable = nullable;
            r->line = i + 1;
            r->hook = hook;
            r->resume = resume;
            plist_push(&G.rules, r);
            syms[r->name].rule = r;
            i = j + 1;
        } else {
            error_at(i + 1, "unexpected line: %s", s);
        }
    }
}
