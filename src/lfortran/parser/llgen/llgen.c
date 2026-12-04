// Generates a recursive descent parser in C++ from an LL grammar with
// predicates.
//
//     llgen grammar.ll rules.h tokens.h [--check]
//
// The output is a list of member functions, one per rule, to be included in the
// class of the parser, which is written by hand (ll_parser.cpp) and provides the
// tokens, the predicates and the functions that the grammar declares as
// `%extern`. The second output is the header with the enumeration of the
// tokens.
//
// Declarations
// ------------
//
//     %token [<MEMBER>] NAME ["ALIAS"] [NUMBER]
//     %keyword [<MEMBER>] NAME
//         A token; MEMBER is the member of YYSTYPE with its value and ALIAS
//         another name for it in the rules ("(" for TK_LPAREN). A %keyword is
//         a token that is also a name.
//
//     %extern NAME -> TYPE [first: T...] [token: T]
//         A function written by hand that the rules can call. `first` lists
//         the tokens it can start with (NAME is any name, SEP any separator);
//         `token` says that it takes exactly one token of that kind. Without
//         them, it can start with anything.
//
//     %extern NAME -> TYPE ...
//         : ALTERNATIVE
//         | ALTERNATIVE
//         ;
//         The same, with a description of what the function parses, written
//         as the alternatives of a rule without `=>`. The parser does not use
//         it; the check of the grammar does (see below).
//
//     %start NAME
//         A rule or function that parses the whole input, for the check.
//         There can be several.
//
//     %predicate NAME
//         A condition written by hand, to be used as `&NAME` or `!NAME`.
//
//     %nested OPEN... : CLOSE... until STOP...
//         The tokens that open and close a bracketed group, for NESTED below.
//         A group that reaches one of the STOP tokens is not closed.
//
//     %lookahead NAME
//         : PATTERN
//         ;
//         A condition on the tokens that follow, to be used as `&NAME` or
//         `!NAME`, written as a regular expression over tokens:
//
//             T           a token, or one of the classes NAME, SEP, `_` (any)
//             ~[ T | T ]  any token that is not one of these
//             NESTED      a bracketed group with all that is in it
//             A B         A and then B
//             A | B       A or B
//             ( A )       grouping; ( A )* any number of times, ( A )? optional
//
//         It is matched from left to right without going back: the next token
//         alone decides whether a repetition goes on and which alternative is
//         taken, so the cost is one pass over the tokens it matches.
//
//     %operators NAME OPERAND
//         left 8 "+" => ADD(x, y, @$)
//         right 11 "**" => POW(x, y, @$)
//         prefix 11 "-" => UNARY_MINUS(x, @$)
//     %end
//         A function NAME(min_prec = 1) that parses expressions by precedence
//         climbing; the operands are parsed by OPERAND. An action combines the
//         operands `x` and `y`; `$op` is the value of the operator token. The
//         operand `x` of a prefix operator is NAME(its precedence): all that
//         binds at least that tightly.
//
// Rules
// -----
//
//     rule NAME -> TYPE
//         : ALTERNATIVE
//         | ALTERNATIVE
//         ;
//
//     rule NAME?(PARAMETERS) -> TYPE      `?`: the value is null if the rule
//                                         does not start at the current token
//     rule NAME? -> TYPE else: F(ARGS)    if the rule does not start, the value
//                                         is F(ARGS) (`@`: the token at which
//                                         the rule starts), which can report a
//                                         syntax error instead
//     rule NAME -> Vec<T> resume: F(ARGS) error recovery: where the value of
//                                         the rule is kept (`x=NAME`) and what
//                                         follows in the calling rule does not
//                                         parse, F(ARGS) is called. If it
//                                         returns true (it has reported the
//                                         error and skipped tokens), the rule
//                                         is called again, its value is added
//                                         to `x`, and what follows is parsed
//                                         again.
//
// A call of a `rule NAME?` (without `?`, `*`, `+` or `%`) has to take tokens:
// it is an error if the rule is null, unless the call is all that an
// alternative of a rule takes (the rule is then null too) or all that an
// alternative of a repeated group takes (the repetition ends).
//
// An alternative can start with `%prefer` (see below).
//
// An alternative is a sequence of:
//
//     KW_X  TK_X  "("     a token
//     name  name(args)    a call of a rule or of an %extern function; the
//                         argument `@` passes the start of the calling rule,
//                         to a parameter `size_t s` of the called rule, which
//                         then continues the construct of the caller
//     x=ITEM              keeps the value of a call in `x`, or the token:
//                         `$x` is then its value and `@x` its location
//     ITEM?               optional: `x` is null (or false, for a token) if it
//                         is absent
//     ITEM*               repeated, a rule or function with `?` semantics: `x`
//                         is the list of the values (without `x=`, a `rule
//                         NAME?` whose values are not kept)
//     ITEM+               the same, at least once
//     ITEM % ","          a list of one or more ITEMs separated by a token
//     ( A | B )           a choice; with `?` optional, with `*` repeated
//     x=( A | B )?        the same; `x` is true if the group was taken
//     ( A / B )           an ordered choice, with backtracking: A, or if it
//                         does not parse (or is a null call of a `rule
//                         NAME?`), B from the same token. If B does not parse
//                         either, the error is the one further in the input.
//                         The check does not compare A and B. The member
//                         `try_start` is the token where A started, for
//                         hand-written code to skip work on an error that the
//                         choice can discard.
//     x=( A | B )*        `x` is the list of the values of the alternatives,
//                         each a call: one whose value is a list adds its
//                         elements. After `*`:
//         recover: F(ARGS)    error recovery: if an iteration does not parse,
//                             F(ARGS) is called; if it returns true (it has
//                             reported the error and skipped tokens), the
//                             repetition goes on
//         else: F(ARGS)       called where the repetition ends (no
//                             alternative starts, or a call of a `rule NAME?`
//                             is null); it can report a syntax error
//     &[ T1 T2 | T3 ]     a predicate on the next tokens: T1 then T2, or T3;
//                         `_` is any token, NAME any name, SEP any separator
//     &[ T{COND} ]        the token T whose value meets the C++ condition
//                         COND, in which `$` is the value (`$.n == lab`). A
//                         token can have one condition in the whole grammar;
//                         for the check, T{COND} is a token of its own.
//     ![ ... ]            the negation
//     &name  !name        a %predicate or %lookahead, or its negation
//     &rule  !rule        does the `rule NAME?` start here, by the test of its
//                         generated code?
//     ^                   marks the end of the location `@^`
//     => EXPRESSION       the value of the rule: a C++ expression, usually a
//                         call of a macro of semantics.h. `@$` is the location
//                         from the first token of the rule to the last token
//                         consumed, `@^` the same up to the mark `^`.
//
// An alternative that ends with a call (and has no `=>`) has the value of
// that call. In a `rule NAME?`, an alternative that starts with a call of a
// `rule NAME?` (after its leading tokens, or alone) is null if that call is.
// Any other call of a `rule NAME?` without a suffix has to take tokens.
//
// Choosing an alternative
// -----------------------
//
// The alternatives are tried in the order they are written. The generator
// computes the sequences of tokens that each alternative can start with, as
// far as needed (at most MAX_LOOKAHEAD tokens) to tell it apart from the
// alternatives after it, and tests those tokens, together with the predicates
// at the beginning of the alternative, or right after its leading tokens (they
// test the tokens that follow them). An alternative that starts with a token
// pattern, `&[ ... ]`, or with `&rule`, is tested by that and its other
// leading predicates only. An alternative that can never be taken is an error.
//
// Checking the grammar
// --------------------
//
// The parser makes a choice between the alternatives of a rule or a group,
// and whether to take an optional or repeated item, an optional token, or one
// more item of a list. For every choice the generator checks that the test of
// the code it generates is right: that no other choice (a later alternative,
// or what follows the choice if it is optional) can take tokens that the test
// accepts, and that every input that the alternative can take passes its test
// or the test of another alternative. A choice that only the order of the
// alternatives decides is an error. That is the counterpart for this parser of
// an LALR(1) grammar without conflicts.
//
// The check follows the tokens, together with the predicates: a test is an
// automaton over sets of tokens (the token sequences, the %lookahead and token
// patterns, the negations), and a search finds whether a part of the grammar,
// followed by what can follow it, can take tokens that the automaton accepts.
// What follows a rule comes from the places where it is called, in the rules
// and in the descriptions of the functions written by hand, up to %start.
// A %lookahead is followed exactly as the generated code takes it, with the
// depth of NESTED up to MAX_NESTED: the check covers the inputs that nest at
// most that deep in a lookahead.
//
// The result is one of, for each alternative or optional item:
//
//     tokens      the tokens tell it apart
//     keyword     a collision that is only there because a keyword is also a
//                 name, and the keyword wins. Taking the keywords out of NAME
//                 removes it: it is the non-essential conflict of the Bison
//                 grammar that this parser replaced. If instead a name in a
//                 test takes a keyword that another choice needs, it is an
//                 error.
//     predicate   a predicate tells it apart
//     hand        the alternative starts with a function written by hand,
//                 which decides itself whether it takes the tokens
//     ordered     `( A / B )`: A is tried first, with backtracking
//     preferred   the alternative starts with `%prefer`: where it and a later
//                 choice can both take the tokens, it wins, on purpose. It
//                 wins in every such collision, so `--check` lists them, with
//                 the tokens. A %prefer where nothing collides is an error.
//
// With `--check`, the generator prints the choices that are not decided by the
// tokens, and the count of each kind.

#include "llgen.h"

#include <base/io.h>
#include <platform/platform.h>

static void write_text(const char *path, const char *text)
{
    if (!write_file(str_from_cstr_view((char *)path),
            str_from_cstr_view((char *)text))) {
        die("llgen: cannot write %s", path);
    }
}

int main(int argc, char **argv)
{
    platform_init(argc, argv, NULL);
    perm = arena_create(1 << 20);
    const char *args[3];
    int nargs = 0;
    bool check = false;
    for (int k = 1; k < argc; k++) {
        if (base_strncmp(argv[k], "--", 2) == 0) {
            if (base_strcmp(argv[k], "--check") == 0) check = true;
            continue;
        }
        if (nargs < 3) args[nargs] = argv[k];
        nargs++;
    }
    if (nargs != 3) {
        die("usage: llgen grammar.ll rules.h tokens.h [--check]\n"
            "See the comment at the top of llgen.c for the format of the "
            "grammar.");
    }
    read_tokens(args[0]);
    read_grammar(args[0]);
    gen_init();
    const char *name = args[0];
    for (const char *p = args[0]; *p; p++) {
        if (*p == '/' || *p == '\\') name = p + 1;
    }
    char *text = generate(name);
    int nconflicts = check_grammar();
    if (nconflicts) {
        print_conflicts();
        die("llgen: %d choices fail the check of the grammar; see "
            "`Checking the grammar` in llgen.c", nconflicts);
    }
    write_text(args[2], tokens_header(name));
    write_text(args[1], text);
    if (check) print_listed();
    return 0;
}
