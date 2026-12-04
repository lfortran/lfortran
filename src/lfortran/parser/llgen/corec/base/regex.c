// A small backtracking regular expression matcher; see regex.h for the
// syntax. The pattern is compiled into a graph of nodes: each node points to
// the next node of its sequence, and groups and repetitions to the sequences
// in them.

#include <base/regex.h>
#include <base/assert.h>
#include <base/mem.h>
#include <base/scratch.h>
#include <base/vector.h>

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

DEFINE_VECTOR_FOR_TYPE(Node *, NodeVec)

struct Regex {
    Node *root;
    int ngroups;
};

bool regex_is_space(int c) {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v'
        || c == '\f' || (c >= 0x1c && c <= 0x1f);
}

bool regex_is_word(int c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c == '_';
}

static Node *new_node(Arena *arena, int type) {
    Node *n = arena_new(arena, Node);
    base_memset(n, 0, sizeof(Node));
    n->type = type;
    n->group = -1;
    return n;
}

typedef struct {
    Arena *arena;
    string pat;
    uint64_t i;         // the position in `pat`
    int ngroups;
    bool bad;
} Parser;

// The character `k` places ahead, or -1 past the end of the pattern
static int peek(const Parser *ps, uint64_t k) {
    return ps->i + k < ps->pat.size ? (unsigned char)ps->pat.str[ps->i + k] : -1;
}

static void class_escape(unsigned char *set, int c) {
    for (int x = 0; x < 256; x++) {
        bool in;
        switch (c) {
            case 's': in = regex_is_space(x); break;
            case 'S': in = !regex_is_space(x); break;
            case 'w': in = regex_is_word(x); break;
            case 'W': in = !regex_is_word(x); break;
            case 'd': in = x >= '0' && x <= '9'; break;
            case 'D': in = !(x >= '0' && x <= '9'); break;
            default: in = x == c; break;
        }
        if (in) set[x] = 1;
    }
}

static Node *parse_alts(Parser *ps, int group);

static Node *parse_atom(Parser *ps) {
    int c = peek(ps, 0);
    ps->i++;
    Node *n;
    if (c == '(') {
        if (peek(ps, 0) == '?' && peek(ps, 1) == ':') {
            ps->i += 2;
            n = parse_alts(ps, -1);
        } else if (peek(ps, 0) == '?' && (peek(ps, 1) == '=' || peek(ps, 1) == '!')) {
            bool neg = peek(ps, 1) == '!';
            ps->i += 2;
            n = parse_alts(ps, -1);
            n->type = N_LOOK;
            n->neg = neg;
        } else {
            n = parse_alts(ps, ++ps->ngroups);
        }
        if (peek(ps, 0) != ')') {
            ps->bad = true;
            return n;
        }
        ps->i++;
        return n;
    }
    n = new_node(ps->arena, N_SET);
    if (c == '.') {
        for (int x = 0; x < 256; x++) n->set[x] = x != '\n';
    } else if (c == '[') {
        bool neg = false;
        if (peek(ps, 0) == '^') {
            neg = true;
            ps->i++;
        }
        while (peek(ps, 0) != ']') {
            if (peek(ps, 0) < 0 || (peek(ps, 0) == '\\' && peek(ps, 1) < 0)) {
                ps->bad = true;
                return n;
            }
            if (peek(ps, 0) == '\\') {
                class_escape(n->set, peek(ps, 1));
                ps->i += 2;
            } else if (peek(ps, 1) == '-' && peek(ps, 2) >= 0 && peek(ps, 2) != ']') {
                // A range `a-z`
                for (int x = peek(ps, 0); x <= peek(ps, 2); x++) {
                    n->set[x] = 1;
                }
                ps->i += 3;
            } else {
                n->set[peek(ps, 0)] = 1;
                ps->i++;
            }
        }
        ps->i++;
        if (neg) {
            for (int x = 0; x < 256; x++) n->set[x] = !n->set[x];
        }
    } else if (c == '^') {
        n->type = N_BOL;
    } else if (c == '$') {
        n->type = N_EOL;
    } else if (c == '\\') {
        c = peek(ps, 0);
        if (c < 0) {
            ps->bad = true;
            return n;
        }
        ps->i++;
        if (c == 'b') n->type = N_WORDB;
        else class_escape(n->set, c);
    } else {
        n->set[c] = 1;
    }
    return n;
}

static Node *parse_seq(Parser *ps) {
    Node *head = NULL, *tail = NULL;
    while (!ps->bad && peek(ps, 0) >= 0 && peek(ps, 0) != '|' && peek(ps, 0) != ')') {
        Node *n = parse_atom(ps);
        int q = peek(ps, 0);
        if (q == '*' || q == '+' || q == '?') {
            ps->i++;
            Node *r = new_node(ps->arena, N_REP);
            r->body = n;
            r->min = q == '+' ? 1 : 0;
            r->max = q == '?' ? 1 : -1;
            r->greedy = true;
            if (peek(ps, 0) == '?') {
                r->greedy = false;
                ps->i++;
            }
            n = r;
        }
        if (tail) tail->next = n;
        else head = n;
        tail = n;
    }
    return head;
}

static Node *parse_alts(Parser *ps, int group) {
    Node *g = new_node(ps->arena, N_GROUP);
    g->group = group;
    NodeVec alts = {0};
    NodeVec_push_back(ps->arena, &alts, parse_seq(ps));
    while (!ps->bad && peek(ps, 0) == '|') {
        ps->i++;
        NodeVec_push_back(ps->arena, &alts, parse_seq(ps));
    }
    g->alts = alts.data;
    g->nalts = (int)alts.size;
    return g;
}

Regex *regex_compile(Arena *arena, string pattern) {
    Parser ps = {arena, pattern, 0, 0, false};
    Regex *re = arena_new(arena, Regex);
    re->root = parse_alts(&ps, 0);
    if (ps.bad || ps.i < pattern.size) return NULL;
    re->ngroups = ps.ngroups;
    return re;
}

int regex_ngroups(const Regex *re) {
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
    string s;
    int len;            // s.size
    int *caps;
    int ncaps;
} Matcher;

static bool mt(Matcher *m, Node *n, int i, Frame *f);

static bool try_rep(Matcher *m, Node *r, int count, int i, Frame *up) {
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

static bool pop(Matcher *m, int i, Frame *f) {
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

static bool mt(Matcher *m, Node *n, int i, Frame *f) {
    if (!n) return pop(m, i, f);
    switch (n->type) {
        case N_SET:
            if (i < m->len && n->set[(unsigned char)m->s.str[i]]) {
                return mt(m, n->next, i + 1, f);
            }
            return false;
        case N_BOL:
            return i == 0 && mt(m, n->next, i, f);
        case N_EOL:
            if (i == m->len || (i == m->len - 1 && m->s.str[i] == '\n')) {
                return mt(m, n->next, i, f);
            }
            return false;
        case N_WORDB: {
            bool a = i > 0 && regex_is_word((unsigned char)m->s.str[i-1]);
            bool b = i < m->len && regex_is_word((unsigned char)m->s.str[i]);
            return a != b && mt(m, n->next, i, f);
        }
        case N_REP:
            return try_rep(m, n, 0, i, f);
        case N_LOOK: {
            Scratch scratch = scratch_begin();
            int *saved = arena_new_array(scratch.arena, int, m->ncaps);
            base_memcpy(saved, m->caps, (size_t)m->ncaps * sizeof(int));
            Frame look = {F_LOOK, n, 0, i, NULL};
            bool ok = false;
            for (int k = 0; k < n->nalts && !ok; k++) {
                ok = mt(m, n->alts[k], i, &look);
            }
            if (ok == n->neg || n->neg) {
                base_memcpy(m->caps, saved, (size_t)m->ncaps * sizeof(int));
            }
            scratch_end(scratch);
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

bool regex_match(const Regex *re, string s, int pos, int *caps) {
    assert(s.size <= INT32_MAX);
    Matcher m = {s, (int)s.size, caps, 2 * (re->ngroups + 1)};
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

bool regex_search(const Regex *re, string s, int pos, int *caps) {
    for (int i = pos; i <= (int)s.size; i++) {
        if (regex_match(re, s, i, caps)) return true;
    }
    return false;
}

string regex_group(string s, const int *caps, int g) {
    if (caps[2*g] < 0) return (string){NULL, 0};
    return (string){s.str + caps[2*g], (uint64_t)(caps[2*g+1] - caps[2*g])};
}
