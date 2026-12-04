// The parser generator: declarations shared by its files. See llgen.c for
// the format of the grammar and what the generator does.

#pragma once

#include <base/arena.h>
#include <base/hashtable.h>
#include <base/mem.h>
#include <base/sort.h>
#include <base/strbuf.h>
#include <base/string.h>
#include <base/vector.h>

enum {
    MAX_LOOKAHEAD = 5,
    MAX_SEQUENCES = 64,     // of tokens, in the test of one alternative
    MAX_NESTED = 8          // in the check: the depth of NESTED that is followed
};

// ----------------------------------------------------------------------------
// Utilities (util.c)

// Everything that the generator allocates lives in this arena until it
// exits
extern Arena *perm;

// An array of `n` elements of `size` bytes, uninitialized or zeroed. corec
// does not allocate 0 bytes: an empty array gets room for one element.
void *new_array(size_t n, size_t size);
void *new_array_zero(size_t n, size_t size);
char *xstrdup(const char *s);
char *xstrndup(const char *s, size_t n);
// A view of `len` bytes at `s`
string strv(const char *s, int len);
// The contents of the buffer, NUL-terminated (the NUL is not counted in its
// size)
char *sb_cstr(strbuf *b);
// Formatted string, like base_snprintf()
char *sfmt(const char *fmt, ...);
char *vsfmt(const char *fmt, va_list ap);
// Prints the message to stderr and exits with 1
void die(const char *fmt, ...);
// "llgen: line LINE: MESSAGE"
void error_at(int line, const char *fmt, ...);
// The text of a group of a regex match, NULL if it did not take part
char *re_group(const char *s, const int *caps, int g);

DEFINE_VECTOR_FOR_TYPE(int, IntList)
DEFINE_VECTOR_FOR_TYPE(void *, PtrList)
DEFINE_VECTOR_FOR_TYPE(char *, StrList)
bool ilist_has(const IntList *l, int x);

// A hash map from arrays of ints to a value
typedef struct {
    const int *key;
    int len;
    uint32_t hash;
} IKey;
size_t IMap_HASH(IKey k);
bool IMap_EQUAL(IKey a, IKey b);
DEFINE_HASHTABLE_FOR_TYPES(IKey, intptr_t, IMap)
intptr_t *imap_find(IMap *m, const int *key, int len);
// The slot of the key, added with the value 0 if it is not there
intptr_t *imap_insert(IMap *m, const int *key, int len, bool *created);
// The same, with the map in `arena` instead of `perm`
intptr_t *imap_insert_in(Arena *arena, IMap *m, const int *key, int len,
    bool *created);

// Sorted sets of ints, as arrays
typedef struct { int *a; int n; } ISet;
ISet iset_of(const int *a, int n);      // sorts and removes duplicates
bool iset_has(ISet s, int x);
ISet iset_union(ISet a, ISet b);
bool iset_eq(ISet a, ISet b);
// A set that is being built: add, then iset_done
typedef IntList ISetB;
ISet isetb_done(ISetB *b);
void isetb_addset(ISetB *b, ISet s);

// ----------------------------------------------------------------------------
// Symbols: the names of tokens, rules, predicates and the like, interned

typedef struct Rule Rule;
typedef struct Extern Extern;
typedef struct Lookahead Lookahead;

typedef struct {
    char *name;
    // Tokens
    bool token;         // declared with %token or %keyword
    char *member;       // the member of YYSTYPE with its value, or NULL
    bool is_name;       // a name: TK_NAME or a %keyword
    int tok;            // its bit in the token sets of the check, or -1
    // The grammar
    Rule *rule;
    Extern *ext;
    int ext_order;      // the position of the %extern, for the order of
                        // G.externs
    Lookahead *la;
    bool predicate;     // %predicate or %lookahead
    bool start;         // %start
    IntList values;     // the token conditions `T{...}` of the token
    int base;           // for `T{...}`: T, else -1
} SymInfo;

extern SymInfo *syms;
extern int nsyms;
int sym(const char *s);
int symn(const char *s, size_t n);
int sym_find(const char *s);    // -1 if not interned
// The order of the names of the symbols (by their bytes)
int sym_cmp(int a, int b);

extern int S_END, S_ANY, S_NAME, S_SEP, S_EOF, S_NESTED, S_TK_NAME,
    S_TK_NEWLINE;
bool is_sep_token(int s);

// ----------------------------------------------------------------------------
// The grammar (grammar.c)

typedef enum { IT_TOK, IT_CALL, IT_GROUP, IT_PRED, IT_MARK, IT_RESULT } ItemKind;

typedef struct Alt Alt;
typedef struct Item Item;
DEFINE_VECTOR_FOR_TYPE(Item *, ItemList)
// A token pattern `&[ A B | C ]`: alternatives of symbols
typedef struct { int nalts; int **alts; int *lens; } Pattern;

struct Item {
    ItemKind kind;
    int line;
    int id;
    char *cap;          // Tok, Call, Group: the name of the value
    int name;           // Tok: the token; Call: the rule; Pred: the
                        // predicate or -1
    bool optional;      // Tok
    char *args;         // Call
    char suffix;        // Call: 0 ? * + %; Group: 0 ? *
    int sep;            // Call with %: the token
    bool required, propagate;   // Call
    Alt **alts;         // Group
    int nalts;
    char *recover, *otherwise;
    bool ordered;
    bool neg;           // Pred
    Pattern *pattern;
    char *expr;         // Result
};

struct Alt {
    ItemList items;
    bool prefer;
    int id;
};

struct Rule {
    int name;
    char *params, *type;
    bool nullable;
    Alt **alts;
    int nalts;
    int line;
    char *hook;         // `else:`
    char *resume;       // `resume:`
};

struct Extern {
    char *type;
    bool has_first;
    int *first;
    int nfirst;
    bool single;
    bool has_alts;      // the description
    Alt **alts;
    int nalts;
    bool generated;     // by the generator (%operators)
};

typedef enum { LK_TOK, LK_NOT, LK_NESTED, LK_GROUP } LookKind;
typedef struct LookSeq LookSeq;
typedef struct {
    LookKind kind;
    int tok;            // LK_TOK
    int *toks;          // LK_NOT
    int ntoks;
    LookSeq **alts;     // LK_GROUP
    int nalts;
    char suffix;        // 0 * ?
} LookItem;
DEFINE_VECTOR_FOR_TYPE(LookItem, LookItemList)
struct LookSeq {
    LookItemList items;
    int id;
};

struct Lookahead {
    int name;
    LookSeq **alts;
    int nalts;
    int line;
};

typedef struct {
    char assoc;         // 'l', 'r', 'p'
    int prec;
    int tok;
    char *action;
} Op;
DEFINE_VECTOR_FOR_TYPE(Op, OpList)
typedef struct {
    int name, operand;
    OpList ops;
} OpTable;

// A %token or %keyword: the token and its number (or NULL)
typedef struct {
    int sym;
    char *value;
} TokenDecl;
DEFINE_VECTOR_FOR_TYPE(TokenDecl, TokenDeclList)

// An alias: "(" -> TK_LPAREN
typedef struct {
    char *text;
    int sym;
} Alias;
DEFINE_VECTOR_FOR_TYPE(Alias, AliasList)

typedef struct {
    char *source;       // the file name, for messages
    TokenDeclList tokens;   // %token and %keyword, in order
    AliasList aliases;
    PtrList rules;      // Rule*, in order
    IntList externs;    // the %extern names, in order
    IntList predicates;
    PtrList lookaheads; // Lookahead*
    bool has_nested;
    IntList nested[3];  // opens, closes, stops
    PtrList operators;  // OpTable*
    IntList start;
    int nitems, nalts, nlookseqs;
    PtrList lookseqs;   // LookSeq*, by id
} Grammar;

extern Grammar G;
void read_tokens(const char *filename);
void read_grammar(const char *filename);
char *tokens_header(const char *source);
int alias_of_sym(int s);    // the index of an alias of the token, or -1
bool has_value(const Item *pred);

Item *new_item(ItemKind kind, int line);
Alt *new_alt(void);
void alt_push(Alt *a, Item *it);

// ----------------------------------------------------------------------------
// Token sequences (gen.c)

typedef struct {
    unsigned char len;
    short e[MAX_LOOKAHEAD];
} Seq;

// A set of sequences: sorted (by the names of the tokens), without
// duplicates
typedef struct {
    Seq *a;
    int n;
} SeqSet;

int seq_cmp(const Seq *a, const Seq *b);
int seq_qcmp(const void *a, const void *b);     // seq_cmp, for base_sort
bool seqset_eq(SeqSet a, SeqSet b);

typedef struct {
    Item *pred;
    int pos;
} PredPos;

typedef struct {
    SeqSet seqs;
    PredPos *preds;
    int npreds;
} Decision;

// The tokens of a set of sequences as a tree
typedef struct Trie Trie;
DEFINE_VECTOR_FOR_TYPE(Trie *, TrieList)
struct Trie {
    IntList keys;       // the symbols of the children, in order
    TrieList subs;
    bool end;           // END: anything can follow
};
Trie *trie(SeqSet seqs);

// The generator (gen.c)
extern bool precise;
void gen_init(void);
char *generate(const char *source);
Decision *decide(Alt **alts, int nalts, const char *where, int line);
SeqSet first_seq(Alt *items, int k);
const SeqSet *first_table_get(int k, int name);
char *condition(SeqSet seqs, PredPos *preds, int npreds);
bool null_start(Alt *alt, int *name, int *pos);
const char *call_type(int name);
bool is_rule(int name);
bool body_has_alts(int name);
Alt **body_alts(int name, int *nalts);
extern IntList value_bases;     // the tokens with conditions, in order

// The check (check.c)
int check_grammar(void);        // the number of conflicts
void print_conflicts(void);
void print_listed(void);
