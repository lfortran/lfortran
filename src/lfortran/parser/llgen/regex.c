// A small backtracking regular expression matcher (leftmost match, the
// alternatives in order) for the patterns that the generator uses: literals,
// `.`, classes `[...]`, `\s \S \w \d \b`, groups `( )` `(?: )`, lookaheads
// `(?= )` `(?! )`, alternation, `* + ?` (greedy or lazy) and the anchors
// `^ $`. The text is ASCII: other bytes are neither space nor word
// characters.

#include "regex.h"

#include <stdlib.h>
#include <string.h>

enum {
    N_SET,      // one character of a set
    N_GROUP,    // a group with alternatives; `group` is its number or -1
    N_REP,      // a repetition of `body`
    N_BOL,
    N_EOL,
    N_WORDB,
    N_LOOK      // a lookahead
};

typedef struct Node Node;
struct Node {
    int type;
    unsigned char set[256];
    Node **alts;        // N_GROUP, N_LOOK: the sequences
    int nalts;
    int group;
    Node *body;         // N_REP
    int min, max;
    bool greedy;
    bool neg;           // N_LOOK
    Node *next;         // the next node of the sequence
};

struct Regex {
    Node *root;
    int ngroups;
};

bool py_isspace(int c)
{
    return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v'
        || c == '\f' || (c >= 0x1c && c <= 0x1f);
}

bool py_isword(int c)
{
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c == '_';
}

static Node *new_node(int type)
{
    Node *n = xcalloc(1, sizeof(Node));
    n->type = type;
    n->group = -1;
    return n;
}

typedef struct {
    const char *p;
    int ngroups;
} Parser;

static void class_escape(unsigned char *set, char c)
{
    for (int x = 0; x < 256; x++) {
        bool in;
        switch (c) {
            case 's': in = py_isspace(x); break;
            case 'S': in = !py_isspace(x); break;
            case 'w': in = py_isword(x); break;
            case 'W': in = !py_isword(x); break;
            case 'd': in = x >= '0' && x <= '9'; break;
            case 'D': in = !(x >= '0' && x <= '9'); break;
            default: in = x == (unsigned char)c; break;
        }
        if (in) set[x] = 1;
    }
}

static Node *parse_alts(Parser *ps, int group);

static Node *parse_atom(Parser *ps)
{
    char c = *ps->p++;
    Node *n;
    if (c == '(') {
        if (ps->p[0] == '?' && ps->p[1] == ':') {
            ps->p += 2;
            n = parse_alts(ps, -1);
        } else if (ps->p[0] == '?' && (ps->p[1] == '=' || ps->p[1] == '!')) {
            bool neg = ps->p[1] == '!';
            ps->p += 2;
            n = parse_alts(ps, -1);
            n->type = N_LOOK;
            n->neg = neg;
        } else {
            n = parse_alts(ps, ++ps->ngroups);
        }
        if (*ps->p++ != ')') die("llgen: bad regular expression");
        return n;
    }
    n = new_node(N_SET);
    if (c == '.') {
        for (int x = 0; x < 256; x++) n->set[x] = x != '\n';
    } else if (c == '[') {
        bool neg = false;
        if (*ps->p == '^') {
            neg = true;
            ps->p++;
        }
        while (*ps->p != ']') {
            if (!*ps->p) die("llgen: bad regular expression");
            if (*ps->p == '\\') {
                class_escape(n->set, ps->p[1]);
                ps->p += 2;
            } else {
                n->set[(unsigned char)*ps->p++] = 1;
            }
        }
        ps->p++;
        if (neg) {
            for (int x = 0; x < 256; x++) n->set[x] = !n->set[x];
        }
    } else if (c == '^') {
        n->type = N_BOL;
    } else if (c == '$') {
        n->type = N_EOL;
    } else if (c == '\\') {
        c = *ps->p++;
        if (c == 'b') n->type = N_WORDB;
        else class_escape(n->set, c);
    } else {
        n->set[(unsigned char)c] = 1;
    }
    return n;
}

static Node *parse_seq(Parser *ps)
{
    Node *head = NULL, *tail = NULL;
    while (*ps->p && *ps->p != '|' && *ps->p != ')') {
        Node *n = parse_atom(ps);
        char q = *ps->p;
        if (q == '*' || q == '+' || q == '?') {
            ps->p++;
            Node *r = new_node(N_REP);
            r->body = n;
            r->min = q == '+' ? 1 : 0;
            r->max = q == '?' ? 1 : -1;
            r->greedy = true;
            if (*ps->p == '?') {
                r->greedy = false;
                ps->p++;
            }
            n = r;
        }
        if (tail) tail->next = n;
        else head = n;
        tail = n;
    }
    return head;
}

static Node *parse_alts(Parser *ps, int group)
{
    Node *g = new_node(N_GROUP);
    g->group = group;
    PtrList alts = {0};
    plist_push(&alts, parse_seq(ps));
    while (*ps->p == '|') {
        ps->p++;
        plist_push(&alts, parse_seq(ps));
    }
    g->alts = (Node **)alts.a;
    g->nalts = alts.n;
    return g;
}

Regex *re_compile(const char *pattern)
{
    Parser ps = {pattern, 0};
    Regex *re = xcalloc(1, sizeof(Regex));
    re->root = parse_alts(&ps, 0);
    if (*ps.p) die("llgen: bad regular expression");
    re->ngroups = ps.ngroups;
    return re;
}

int re_ngroups(const Regex *re)
{
    return re->ngroups;
}

// The matching: `mt` matches the node `n` and what follows it, then the
// frames, which say how to go on where a sequence ends

enum { F_GROUP, F_REP, F_LOOK };

typedef struct Frame Frame;
struct Frame {
    int kind;
    Node *node;
    int count, start;
    Frame *up;
};

typedef struct {
    const char *s;
    int len;
    int *caps;
    int ncaps;
} Matcher;

static bool mt(Matcher *m, Node *n, int i, Frame *f);

static bool try_rep(Matcher *m, Node *r, int count, int i, Frame *up)
{
    bool more = r->max < 0 || count < r->max;
    bool stop = count >= r->min;
    Frame body = {F_REP, r, count, i, up};
    if (r->greedy) {
        if (more && mt(m, r->body, i, &body)) return true;
        return stop && mt(m, r->next, i, up);
    }
    if (stop && mt(m, r->next, i, up)) return true;
    return more && mt(m, r->body, i, &body);
}

static bool pop(Matcher *m, int i, Frame *f)
{
    if (!f) {
        m->caps[1] = i;
        return true;
    }
    switch (f->kind) {
        case F_GROUP: {
            Node *g = f->node;
            if (g->group < 0) return mt(m, g->next, i, f->up);
            int old = m->caps[2*g->group+1];
            m->caps[2*g->group+1] = i;
            if (mt(m, g->next, i, f->up)) return true;
            m->caps[2*g->group+1] = old;
            return false;
        }
        case F_REP:
            // An iteration that takes nothing does not go on
            if (i == f->start) return false;
            return try_rep(m, f->node, f->count + 1, i, f->up);
        default:
            return true;
    }
}

static bool mt(Matcher *m, Node *n, int i, Frame *f)
{
    if (!n) return pop(m, i, f);
    switch (n->type) {
        case N_SET:
            if (i < m->len && n->set[(unsigned char)m->s[i]]) {
                return mt(m, n->next, i + 1, f);
            }
            return false;
        case N_BOL:
            return i == 0 && mt(m, n->next, i, f);
        case N_EOL:
            if (i == m->len || (i == m->len - 1 && m->s[i] == '\n')) {
                return mt(m, n->next, i, f);
            }
            return false;
        case N_WORDB: {
            bool a = i > 0 && py_isword((unsigned char)m->s[i-1]);
            bool b = i < m->len && py_isword((unsigned char)m->s[i]);
            return a != b && mt(m, n->next, i, f);
        }
        case N_REP:
            return try_rep(m, n, 0, i, f);
        case N_LOOK: {
            int *saved = xmalloc((size_t)m->ncaps * sizeof(int));
            memcpy(saved, m->caps, (size_t)m->ncaps * sizeof(int));
            Frame look = {F_LOOK, n, 0, i, NULL};
            bool ok = false;
            for (int k = 0; k < n->nalts && !ok; k++) {
                ok = mt(m, n->alts[k], i, &look);
            }
            if (ok == n->neg || n->neg) {
                memcpy(m->caps, saved, (size_t)m->ncaps * sizeof(int));
            }
            free(saved);
            return ok != n->neg && mt(m, n->next, i, f);
        }
        default: {     // N_GROUP
            Frame end = {F_GROUP, n, 0, i, f};
            int old = 0;
            if (n->group > 0) {
                old = m->caps[2*n->group];
                m->caps[2*n->group] = i;
            }
            for (int k = 0; k < n->nalts; k++) {
                if (mt(m, n->alts[k], i, &end)) return true;
            }
            if (n->group > 0) m->caps[2*n->group] = old;
            return false;
        }
    }
}

bool re_match(const Regex *re, const char *s, int len, int pos, int *caps)
{
    Matcher m = {s, len, caps, 2 * (re->ngroups + 1)};
    for (int k = 0; k < m.ncaps; k++) caps[k] = -1;
    caps[0] = pos;
    // The root is group 0: its end is the end of the match
    Node *root = re->root;
    for (int k = 0; k < root->nalts; k++) {
        Frame end = {F_GROUP, root, 0, pos, NULL};
        Node tmp = *root;
        tmp.group = -1;
        tmp.next = NULL;
        end.node = &tmp;
        if (mt(&m, root->alts[k], pos, &end)) return true;
    }
    for (int k = 0; k < m.ncaps; k++) caps[k] = -1;
    return false;
}

bool re_search(const Regex *re, const char *s, int len, int pos, int *caps)
{
    for (int i = pos; i <= len; i++) {
        if (re_match(re, s, len, i, caps)) return true;
    }
    return false;
}

char *re_group(const char *s, const int *caps, int g)
{
    if (caps[2*g] < 0) return NULL;
    return xstrndup(s + caps[2*g], (size_t)(caps[2*g+1] - caps[2*g]));
}
