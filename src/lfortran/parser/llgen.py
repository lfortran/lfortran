#!/usr/bin/env python3
"""
Generates a recursive descent parser in C++ from an LL grammar with
predicates.

    llgen.py grammar.ll rules.h tokens.h [--check]

The output is a list of member functions, one per rule, to be included in the
class of the parser, which is written by hand (ll_parser.cpp) and provides the
tokens, the predicates and the functions that the grammar declares as
`%extern`. The second output is the header with the enumeration of the
tokens.

Declarations
------------

    %token [<MEMBER>] NAME ["ALIAS"] [NUMBER]
    %keyword [<MEMBER>] NAME
        A token; MEMBER is the member of YYSTYPE with its value and ALIAS
        another name for it in the rules ("(" for TK_LPAREN). A %keyword is
        a token that is also a name.

    %extern NAME -> TYPE [first: T...] [token: T]
        A function written by hand that the rules can call. `first` lists
        the tokens it can start with (NAME is any name, SEP any separator);
        `token` says that it takes exactly one token of that kind. Without
        them, it can start with anything.

    %extern NAME -> TYPE ...
        : ALTERNATIVE
        | ALTERNATIVE
        ;
        The same, with a description of what the function parses, written
        as the alternatives of a rule without `=>`. The parser does not use
        it; the check of the grammar does (see below).

    %start NAME
        A rule or function that parses the whole input, for the check.
        There can be several.

    %predicate NAME
        A condition written by hand, to be used as `&NAME` or `!NAME`.

    %nested OPEN... : CLOSE... until STOP...
        The tokens that open and close a bracketed group, for NESTED below.
        A group that reaches one of the STOP tokens is not closed.

    %lookahead NAME
        : PATTERN
        ;
        A condition on the tokens that follow, to be used as `&NAME` or
        `!NAME`, written as a regular expression over tokens:

            T           a token, or one of the classes NAME, SEP, `_` (any)
            ~[ T | T ]  any token that is not one of these
            NESTED      a bracketed group with all that is in it
            A B         A and then B
            A | B       A or B
            ( A )       grouping; ( A )* any number of times, ( A )? optional

        It is matched from left to right without going back: the next token
        alone decides whether a repetition goes on and which alternative is
        taken, so the cost is one pass over the tokens it matches.

    %operators NAME OPERAND
        left 8 "+" => ADD(x, y, @$)
        right 11 "**" => POW(x, y, @$)
        prefix 11 "-" => UNARY_MINUS(x, @$)
    %end
        A function NAME(min_prec = 1) that parses expressions by precedence
        climbing; the operands are parsed by OPERAND. An action combines the
        operands `x` and `y`; `$op` is the value of the operator token. The
        operand `x` of a prefix operator is NAME(its precedence): all that
        binds at least that tightly.

Rules
-----

    rule NAME -> TYPE
        : ALTERNATIVE
        | ALTERNATIVE
        ;

    rule NAME?(PARAMETERS) -> TYPE      `?`: the value is null if the rule
                                        does not start at the current token
    rule NAME? -> TYPE else: F(ARGS)    if the rule does not start, the value
                                        is F(ARGS) (`@`: the token at which
                                        the rule starts), which can report a
                                        syntax error instead
    rule NAME -> Vec<T> resume: F(ARGS) error recovery: where the value of
                                        the rule is kept (`x=NAME`) and what
                                        follows in the calling rule does not
                                        parse, F(ARGS) is called. If it
                                        returns true (it has reported the
                                        error and skipped tokens), the rule
                                        is called again, its value is added
                                        to `x`, and what follows is parsed
                                        again.

A call of a `rule NAME?` (without `?`, `*`, `+` or `%`) has to take tokens:
it is an error if the rule is null, unless the call is all that an
alternative of a rule takes (the rule is then null too) or all that an
alternative of a repeated group takes (the repetition ends).

An alternative can start with `%prefer` (see below).

An alternative is a sequence of:

    KW_X  TK_X  "("     a token
    name  name(args)    a call of a rule or of an %extern function; the
                        argument `@` passes the start of the calling rule,
                        to a parameter `size_t s` of the called rule, which
                        then continues the construct of the caller
    x=ITEM              keeps the value of a call in `x`, or the token:
                        `$x` is then its value and `@x` its location
    ITEM?               optional: `x` is null (or false, for a token) if it
                        is absent
    ITEM*               repeated, a rule or function with `?` semantics: `x`
                        is the list of the values (without `x=`, a `rule
                        NAME?` whose values are not kept)
    ITEM+               the same, at least once
    ITEM % ","          a list of one or more ITEMs separated by a token
    ( A | B )           a choice; with `?` optional, with `*` repeated
    x=( A | B )?        the same; `x` is true if the group was taken
    ( A / B )           an ordered choice, with backtracking: A, or if it
                        does not parse (or is a null call of a `rule
                        NAME?`), B from the same token. If B does not parse
                        either, the error is the one further in the input.
                        The check does not compare A and B. The member
                        `try_start` is the token where A started, for
                        hand-written code to skip work on an error that the
                        choice can discard.
    x=( A | B )*        `x` is the list of the values of the alternatives,
                        each a call: one whose value is a list adds its
                        elements. After `*`:
        recover: F(ARGS)    error recovery: if an iteration does not parse,
                            F(ARGS) is called; if it returns true (it has
                            reported the error and skipped tokens), the
                            repetition goes on
        else: F(ARGS)       called where the repetition ends (no
                            alternative starts, or a call of a `rule NAME?`
                            is null); it can report a syntax error
    &[ T1 T2 | T3 ]     a predicate on the next tokens: T1 then T2, or T3;
                        `_` is any token, NAME any name, SEP any separator
    &[ T{COND} ]        the token T whose value meets the C++ condition
                        COND, in which `$` is the value (`$.n == lab`). A
                        token can have one condition in the whole grammar;
                        for the check, T{COND} is a token of its own.
    ![ ... ]            the negation
    &name  !name        a %predicate or %lookahead, or its negation
    &rule  !rule        does the `rule NAME?` start here, by the test of its
                        generated code?
    ^                   marks the end of the location `@^`
    => EXPRESSION       the value of the rule: a C++ expression, usually a
                        call of a macro of semantics.h. `@$` is the location
                        from the first token of the rule to the last token
                        consumed, `@^` the same up to the mark `^`.

An alternative that ends with a call (and has no `=>`) has the value of
that call. In a `rule NAME?`, an alternative that starts with a call of a
`rule NAME?` (after its leading tokens, or alone) is null if that call is.
Any other call of a `rule NAME?` without a suffix has to take tokens.

Choosing an alternative
-----------------------

The alternatives are tried in the order they are written. The generator
computes the sequences of tokens that each alternative can start with, as
far as needed (at most MAX_LOOKAHEAD tokens) to tell it apart from the
alternatives after it, and tests those tokens, together with the predicates
at the beginning of the alternative, or right after its leading tokens (they
test the tokens that follow them). An alternative that starts with a token
pattern, `&[ ... ]`, or with `&rule`, is tested by that and its other
leading predicates only. An alternative that can never be taken is an error.

Checking the grammar
--------------------

The parser makes a choice between the alternatives of a rule or a group,
and whether to take an optional or repeated item, an optional token, or one
more item of a list. For every choice the generator checks that the test of
the code it generates is right: that no other choice (a later alternative,
or what follows the choice if it is optional) can take tokens that the test
accepts, and that every input that the alternative can take passes its test
or the test of another alternative. A choice that only the order of the
alternatives decides is an error. That is the counterpart for this parser of
an LALR(1) grammar without conflicts.

The check follows the tokens, together with the predicates: a test is an
automaton over sets of tokens (the token sequences, the %lookahead and token
patterns, the negations), and a search finds whether a part of the grammar,
followed by what can follow it, can take tokens that the automaton accepts.
What follows a rule comes from the places where it is called, in the rules
and in the descriptions of the functions written by hand, up to %start.
A %lookahead is followed exactly as the generated code takes it, with the
depth of NESTED up to MAX_NESTED: the check covers the inputs that nest at
most that deep in a lookahead.

The result is one of, for each alternative or optional item:

    tokens      the tokens tell it apart
    keyword     a collision that is only there because a keyword is also a
                name, and the keyword wins. Taking the keywords out of NAME
                removes it: it is the non-essential conflict of the Bison
                grammar that this parser replaced. If instead a name in a
                test takes a keyword that another choice needs, it is an
                error.
    predicate   a predicate tells it apart
    hand        the alternative starts with a function written by hand,
                which decides itself whether it takes the tokens
    ordered     `( A / B )`: A is tried first, with backtracking
    preferred   the alternative starts with `%prefer`: where it and a later
                choice can both take the tokens, it wins, on purpose. It
                wins in every such collision, so `--check` lists them, with
                the tokens. A %prefer where nothing collides is an error.

With `--check`, the generator prints the choices that are not decided by the
tokens, and the count of each kind.
"""

import re
import sys

MAX_LOOKAHEAD = 5
MAX_SEQUENCES = 64    # of tokens, in the test of one alternative
END = "..."         # in a token sequence: anything can follow
FULL = -1           # in the check: all of the tokens were taken
MAX_NESTED = 8      # in the check: the depth of NESTED that is followed
SEP_TOKENS = {"TK_NEWLINE", "TK_COMMENT", "TK_EOLCOMMENT", "TK_SEMICOLON"}


def alt_line(alt, line):
    for it in alt:
        if hasattr(it, "line") and it.line:
            return it.line
    return line


def error(line, msg):
    sys.exit("llgen: line %d: %s" % (line, msg))


# ----------------------------------------------------------------------------
# Tokens

class Tokens:
    def __init__(self, filename):
        self.order = []     # (token, value or None), as declared
        self.type = {}      # token -> the member of YYSTYPE with its value
        self.alias = {}     # "(" -> TK_LPAREN
        self.names = {"TK_NAME"}    # the tokens that are names
        for l in open(filename, encoding="utf-8"):
            m = re.match(r'%(token|keyword)\s+(?:<(\w+)>\s+)?(\w+)'
                r'(?:\s+"([^"]+)")?(?:\s+(\d+))?\s*$', l)
            if m:
                self.order.append((m.group(3), m.group(5)))
                self.type[m.group(3)] = m.group(2)
                if m.group(4):
                    self.alias[m.group(4)] = m.group(3)
                if m.group(1) == "keyword":
                    self.names.add(m.group(3))
            elif l.startswith(("%token", "%keyword")):
                sys.exit("%s: bad token declaration: %s" % (filename, l))

    # The header with `enum yytokentype`. The numbers start at 258, as they
    # did when Bison generated the header.
    def header(self, source):
        out = ["// Generated by llgen.py from %s, do not edit" % source, "",
            "#ifndef LFORTRAN_PARSER_TOKENS_H",
            "#define LFORTRAN_PARSER_TOKENS_H", "",
            "enum yytokentype {"]
        n = 258
        for name, value in self.order:
            if value is None:
                value = n
                n += 1
            out.append("    %s = %s," % (name, value))
        out.append("    // One more than the last token")
        out.append("    TOKEN_END = %d," % n)
        out += ["};", "", "#endif", ""]
        return "\n".join(out)

    def is_name(self, t):
        return t in self.names


# ----------------------------------------------------------------------------
# Grammar items

class Alt(list):
    """The items of an alternative; `prefer`: marked with %prefer"""
    prefer = False


class Tok:
    def __init__(self, name, line):
        self.name, self.line = name, line
        self.cap = None
        self.optional = False


class Call:
    def __init__(self, name, args, line):
        self.name, self.args, self.line = name, args, line
        self.cap = None
        self.suffix = ""        # "", "?", "*", "+" or "%"
        self.sep = None
        # A call of a `rule NAME?` that has to take tokens, or one that
        # makes the calling rule null if it is (see mark_required)
        self.required = False
        self.propagate = False


class Group:
    def __init__(self, alts, suffix, line):
        self.alts, self.suffix, self.line = alts, suffix, line
        self.cap = None
        # `recover:` and `else:` of a repetition
        self.recover = self.otherwise = None
        # `( A / B )`
        self.ordered = False


class Pred:
    def __init__(self, neg, name, pattern, line):
        self.neg, self.name, self.pattern, self.line = neg, name, pattern, line


class Mark:
    def __init__(self, line):
        self.line = line


class Result:
    def __init__(self, expr, line):
        self.expr, self.line = expr, line


class Rule:
    def __init__(self, name, params, type, nullable, alts, line, hook=None):
        self.name, self.params, self.type = name, params, type
        self.nullable, self.alts, self.line = nullable, alts, line
        # `else: FUNCTION`: called if the rule does not start
        self.hook = hook
        # `resume: FUNCTION`: error recovery after a call of the rule
        self.resume = None


class Lookahead:
    def __init__(self, name, alts, line):
        self.name, self.alts, self.line = name, alts, line


class Extern:
    def __init__(self, type, first, single):
        self.type, self.first, self.single = type, first, single
        self.alts = None        # the description, for the check
        self.generated = False  # by the generator: its choices are checked


class Automaton:
    """For the check of the grammar: `transitions(state)` is a list of
    (set of tokens, next state); a test is passed once a state is
    `accepting`."""
    def __init__(self, key, start, transitions, accepting):
        self.key, self.start = key, start
        self._transitions, self.accepting = transitions, accepting
        self.cache = {}

    def transitions(self, s):
        r = self.cache.get(s)
        if r is None:
            r = self.cache[s] = self._transitions(s)
        return r


ACC = "accepted"


class Ret:
    """In the check: the state in which the rule returned (`=>`) from
    inside a group, so that what follows the group is skipped"""
    def __init__(self, s):
        self.s = s

    def __eq__(self, other):
        return isinstance(other, Ret) and other.s == self.s

    def __hash__(self):
        return hash(("Ret", self.s))

    def __repr__(self):
        return "Ret(%r)" % (self.s,)


def has_value(pred):
    """A token pattern with a condition on the value of a token"""
    return bool(pred.pattern) and any("{" in t for alt in pred.pattern
        for t in alt)


def plain(states):
    return {s for s in states if s != FULL and not isinstance(s, Ret)}


def done(states):
    """FULL and the returns"""
    return {s for s in states if s == FULL or isinstance(s, Ret)}


def unret(states):
    return {s.s if isinstance(s, Ret) else s for s in states}


def product(key, parts):
    """Accepts once each of the automata `parts` has accepted"""
    def norm(states):
        return tuple(ACC if s == ACC or A.accepting(s) else s
            for A, s in zip(parts, states))
    def transitions(states):
        out = [(None, ())]
        for A, s in zip(parts, states):
            if s == ACC:
                out = [(label, t + (ACC,)) for label, t in out]
                continue
            new = []
            for label, t in out:
                for l2, s2 in A.transitions(s):
                    l3 = l2 if label is None else label & l2
                    if l3:
                        new.append((l3, t + (s2,)))
            out = new
        return [(label, norm(t)) for label, t in out if label is not None]
    return Automaton(key, norm(tuple(A.start for A in parts)), transitions,
        lambda states: all(s == ACC for s in states))


def union(key, tests):
    """Accepts once one of the automata `tests` has accepted"""
    every = lambda S: [(ALL_TOKENS[0], ACC)]
    if any(A.accepting(A.start) for A in tests):
        return Automaton(key, ACC, every, lambda S: S == ACC)
    def transitions(S):
        if S == ACC:
            return every(S)
        labels = [label for i, s in S for label, _ in tests[i].transitions(s)]
        allt = frozenset().union(*labels) if labels else frozenset()
        regions = [allt] if allt else []
        for label in labels:
            regions = [r for x in regions for r in (x & label, x - label) if r]
        out = []
        for r in regions:
            nxt, passed = set(), False
            for i, s in S:
                for label, t in tests[i].transitions(s):
                    if r <= label:
                        if tests[i].accepting(t):
                            passed = True
                        nxt.add((i, t))
            if passed:
                out.append((r, ACC))
            elif nxt:
                out.append((r, frozenset(nxt)))
        return out
    return Automaton(key, frozenset((i, A.start) for i, A in
        enumerate(tests)), transitions, lambda S: S == ACC)


def shifted(key, B, k):
    """`B` after any `k` tokens"""
    if k == 0:
        return B
    def transitions(st):
        n, b = st
        if n < k:
            return [(ALL_TOKENS[0], (n + 1, b))]
        return [(label, (k, b2)) for label, b2 in B.transitions(b)]
    return Automaton(key, (0, B.start), transitions,
        lambda st: st[0] == k and B.accepting(st[1]))


def complement(key, tests):
    """Accepts when none of the automata `tests` can accept any more: the
    tokens have failed every test. The start is None if a test accepts
    at once."""
    if any(A.accepting(A.start) for A in tests):
        return Automaton(key, None, lambda S: [], lambda S: False)
    def transitions(S):
        regions = [None]
        labels = [label for i, s in S for label, _ in tests[i].transitions(s)]
        allt = frozenset().union(*labels) if labels else frozenset()
        regions = [allt] if allt else []
        for label in labels:
            regions = [r for x in regions for r in (x & label, x - label) if r]
        out = []
        for r in regions:
            nxt, passed = set(), False
            for i, s in S:
                for label, t in tests[i].transitions(s):
                    if r <= label:
                        if tests[i].accepting(t):
                            passed = True
                        nxt.add((i, t))
            if not passed:
                out.append((r, frozenset(nxt)))
        # The tokens that no transition takes fail every test
        out.append((ALL_TOKENS[0] - allt, frozenset()))
        return [(r, n) for r, n in out if r]
    return Automaton(key, frozenset((i, A.start) for i, A in
        enumerate(tests)), transitions, lambda S: not S)


ALL_TOKENS = [frozenset()]


# ----------------------------------------------------------------------------
# Reading the grammar

class BodyParser:
    def __init__(self, text, line, tokens):
        self.s, self.line, self.tokens = text, line, tokens
        self.i = 0

    def skip(self):
        s = self.s
        while self.i < len(s):
            c = s[self.i]
            if c == "\n":
                self.line += 1
                self.i += 1
            elif c.isspace():
                self.i += 1
            elif s.startswith("//", self.i):
                while self.i < len(s) and s[self.i] != "\n":
                    self.i += 1
            else:
                break

    def peek(self, text):
        self.skip()
        return self.s.startswith(text, self.i)

    def take(self, text):
        if self.peek(text):
            self.i += len(text)
            return True
        return False

    def token(self):
        """A token name or an alias in quotes, at the current position"""
        self.skip()
        s = self.s
        if s[self.i] == '"':
            j = s.index('"', self.i + 1)
            lit = s[self.i+1:j]
            if lit not in self.tokens.alias:
                error(self.line, 'unknown token "%s"' % lit)
            self.i = j + 1
            return self.tokens.alias[lit]
        m = re.compile(r"\w+").match(s, self.i)
        if not m:
            error(self.line, "expected a token")
        self.i = m.end()
        return m.group(0)

    def look_alts(self):
        alts = [self.look_seq()]
        while self.take("|"):
            alts.append(self.look_seq())
        return alts

    def look_seq(self):
        """A list of (kind, value, suffix), where kind is one of: tok, not,
        nested, group"""
        items = []
        while True:
            self.skip()
            if self.i >= len(self.s) or self.s[self.i] in "|)":
                return items
            if self.take("("):
                item = ["group", self.look_alts(), ""]
                if not self.take(")"):
                    error(self.line, "expected )")
            elif self.take("~["):
                toks = [self.token()]
                while self.take("|"):
                    toks.append(self.token())
                if not self.take("]"):
                    error(self.line, "expected ]")
                item = ["not", toks, ""]
            else:
                t = self.token()
                if t == "NESTED":
                    item = ["nested", None, ""]
                else:
                    if t not in ("_", "NAME", "SEP") \
                            and t not in self.tokens.type:
                        error(self.line, "unknown token %s" % t)
                    item = ["tok", t, ""]
            if self.i < len(self.s) and self.s[self.i] in "*?":
                item[2] = self.s[self.i]
                self.i += 1
            items.append(tuple(item))

    def alts(self):
        """The alternatives, separated by `|`, or by `/` for an ordered
        choice (then `self.ordered` is true)"""
        alts = [self.seq()]
        ordered = False
        while True:
            if self.take("|"):
                if ordered:
                    error(self.line, "`|` and `/` in one choice")
                alts.append(self.seq())
            elif self.take("/"):
                if len(alts) > 1 and not ordered:
                    error(self.line, "`|` and `/` in one choice")
                ordered = True
                alts.append(self.seq())
            else:
                self.ordered = ordered
                return alts

    def seq(self):
        items = Alt()
        if self.take("%prefer"):
            items.prefer = True
        while True:
            self.skip()
            if self.i >= len(self.s) or self.s[self.i] in "|)/":
                return items
            items.append(self.item())
            if isinstance(items[-1], Result):
                self.skip()
                if self.i < len(self.s) and self.s[self.i] not in "|)/":
                    error(self.line, "nothing can follow `=> ...`")
                return items

    def balanced(self, open, close):
        """The text up to the matching `close`; the position is after the
        `open`"""
        s = self.s
        depth = 1
        j = self.i
        while depth > 0:
            if j >= len(s):
                error(self.line, "unbalanced " + open)
            if s[j] == open:
                depth += 1
            elif s[j] == close:
                depth -= 1
            elif s[j] == '"':
                j = s.index('"', j + 1)
            j += 1
        text = s[self.i:j-1]
        self.line += text.count("\n")
        self.i = j
        return text

    def pattern(self):
        text = self.balanced("[", "]")
        p = BodyParser(text, self.line, self.tokens)
        alts = []
        cur = []
        while True:
            p.skip()
            if p.i >= len(text):
                break
            if p.take("|"):
                alts.append(cur)
                cur = []
            else:
                t = p.token()
                if t not in ("_", "NAME", "SEP") and t not in self.tokens.type:
                    error(self.line, "unknown token %s" % t)
                p.skip()
                if p.s.startswith("{", p.i):
                    if t in ("_", "NAME", "SEP"):
                        error(self.line, "a condition needs a token: %s" % t)
                    p.i += 1
                    cond = " ".join(p.balanced("{", "}").split())
                    t = "%s{%s}" % (t, cond)
                cur.append(t)
        alts.append(cur)
        return alts

    def result(self):
        """The expression after `=>`: to the end of the line on which its
        parentheses are balanced"""
        s = self.s
        self.skip()
        j = self.i
        depth = 0
        while j < len(s):
            c = s[j]
            if c in "([{":
                depth += 1
            elif c in ")]}":
                if depth == 0:
                    break
                depth -= 1
            elif c == '"':
                j = s.index('"', j + 1)
            elif c == "\n" and depth == 0:
                break
            elif c == "|" and depth == 0 and s[j-1] != "|" \
                    and s[j+1:j+2] != "|":
                break
            j += 1
        text = s[self.i:j].strip()
        self.line += s.count("\n", self.i, j)
        self.i = j
        return " ".join(text.split())

    def item(self):
        self.skip()
        s = self.s
        line = self.line
        if self.take("=>"):
            return Result(self.result(), line)
        if self.take("^"):
            return Mark(line)
        if s.startswith("&[", self.i) or s.startswith("![", self.i):
            neg = s[self.i] == "!"
            self.i += 2
            return Pred(neg, None, self.pattern(), line)
        if s[self.i] in "&!":
            neg = s[self.i] == "!"
            self.i += 1
            m = re.compile(r"\w+").match(s, self.i)
            self.i = m.end()
            return Pred(neg, m.group(0), None, line)
        group_cap = None
        m = re.compile(r"(\w+)=\(").match(s, self.i)
        if m:
            group_cap = m.group(1)
            self.i = m.end() - 1
        if self.take("("):
            alts = self.alts()
            ordered = self.ordered
            if not self.take(")"):
                error(self.line, "expected )")
            suffix = ""
            if s.startswith("?", self.i) or s.startswith("*", self.i):
                suffix = s[self.i]
                self.i += 1
            g = Group(alts, suffix, line)
            g.cap = group_cap
            g.ordered = ordered
            if ordered and (suffix or group_cap or len(alts) != 2):
                error(line, "an ordered choice is `( A / B )`")
            while suffix == "*":
                self.skip()
                m = re.compile(r"(recover|else):\s*(\w+)").match(s, self.i)
                if not m:
                    break
                self.i = m.end()
                call = m.group(2)
                if s.startswith("(", self.i):
                    self.i += 1
                    call += "(" + self.balanced("(", ")") + ")"
                else:
                    call += "()"
                if m.group(1) == "recover":
                    g.recover = call
                else:
                    g.otherwise = call
            return g
        cap = None
        m = re.compile(r"(\w+)=(?![>=])").match(s, self.i)
        if m:
            cap = m.group(1)
            self.i = m.end()
        if s[self.i] == '"' or re.compile(r"(TK_|KW_)\w+|END_OF_FILE\b").match(
                s, self.i):
            t = self.token()
            if t not in self.tokens.type:
                error(line, "unknown token %s" % t)
            it = Tok(t, line)
            it.cap = cap
            if s.startswith("?", self.i):
                self.i += 1
                it.optional = True
            return it
        m = re.compile(r"\w+").match(s, self.i)
        if not m:
            error(line, "unexpected `%s`" % s[self.i:self.i+10])
        self.i = m.end()
        args = ""
        if s.startswith("(", self.i):
            self.i += 1
            args = self.balanced("(", ")")
        it = Call(m.group(0), args, line)
        it.cap = cap
        if s[self.i:self.i+1] in ("?", "*", "+"):
            it.suffix = s[self.i]
            self.i += 1
        elif self.peek("%"):
            self.i += 1
            it.suffix = "%"
            it.sep = self.token()
        return it


def read_grammar(filename, tokens):
    lines = open(filename, encoding="utf-8").read().split("\n")
    rules = []
    externs = {}
    predicates = set()
    lookaheads = []
    nested = None
    operators = []
    start = []
    i = 0
    while i < len(lines):
        s = lines[i].strip()
        if s == "" or s.startswith("//"):
            i += 1
        elif s.startswith("%extern "):
            m = re.match(r"%extern\s+(\w+)\s*->\s*(.+?)"
                r"(?:\s+(first|token):\s*(.*))?$", s)
            if not m:
                error(i + 1, "bad %extern")
            first = None
            if m.group(4) is not None:
                p = BodyParser(m.group(4), i + 1, tokens)
                first = []
                while True:
                    p.skip()
                    if p.i >= len(p.s):
                        break
                    first.append(p.token())
            ext = Extern(m.group(2).strip(), first, m.group(3) == "token")
            externs[m.group(1)] = ext
            j = i + 1
            while j < len(lines) and lines[j].strip().startswith("//"):
                j += 1
            if j < len(lines) and lines[j].strip().startswith(":"):
                # The description: alternatives as in a rule
                k = j
                while lines[k].strip() != ";":
                    k += 1
                    if k >= len(lines):
                        error(i + 1, "a description without the final `;` "
                            "line")
                body = "\n".join(lines[j:k])
                c = body.index(":")
                p = BodyParser(body[c+1:], j + 1, tokens)
                ext.alts = p.alts()
                p.skip()
                if p.i != len(p.s):
                    error(p.line, "unexpected `%s`" % p.s[p.i])
                for alt in ext.alts:
                    if any(isinstance(it, Result) for it in alt):
                        error(j + 1, "a description has no `=>`")
                i = k + 1
            else:
                i += 1
        elif s.startswith("%start "):
            start.append(s.split()[1])
            i += 1
        elif s.startswith(("%token ", "%keyword ")):
            i += 1
        elif s.startswith("%predicate "):
            predicates.add(s.split()[1])
            i += 1
        elif s.startswith("%nested "):
            m = re.match(r"%nested\s+(.+?)\s*:\s*(.+?)\s+until\s+(.+)$", s)
            if not m:
                error(i + 1, "bad %nested")
            nested = []
            for part in m.groups():
                p = BodyParser(part, i + 1, tokens)
                toks = []
                while True:
                    p.skip()
                    if p.i >= len(p.s):
                        break
                    toks.append(p.token())
                nested.append(toks)
            i += 1
        elif s.startswith("%lookahead "):
            name = s.split()[1]
            j = i + 1
            while lines[j].strip() != ";":
                j += 1
                if j >= len(lines):
                    error(i + 1, "lookahead without the final `;` line")
            body = "\n".join(lines[i+1:j])
            if not body.lstrip().startswith(":"):
                error(i + 2, "a lookahead starts with `:`")
            p = BodyParser(body.replace(":", " ", 1), i + 2, tokens)
            alts = p.look_alts()
            p.skip()
            if p.i < len(p.s):
                error(p.line, "unexpected `%s`" % p.s[p.i])
            lookaheads.append(Lookahead(name, alts, i + 1))
            predicates.add(name)
            i = j + 1
        elif s.startswith("%operators "):
            _, name, operand = s.split()
            ops = []
            j = i + 1
            while lines[j].strip() != "%end":
                m = re.match(r'\s*(left|right|prefix)\s+(\d+)\s+(\S+)\s+=>\s*(.*)$',
                    lines[j])
                if not m:
                    error(j + 1, "bad operator line")
                t = BodyParser(m.group(3), j + 1, tokens).token()
                ops.append((m.group(1), int(m.group(2)), t, m.group(4).strip()))
                j += 1
            operators.append((name, operand, ops))
            i = j + 1
        elif s.startswith("rule "):
            m = re.match(r"rule\s+(\w+)(\?)?\s*(?:\((.*)\))?\s*->\s*(.+)$", s)
            if not m:
                error(i + 1, "bad rule header")
            j = i + 1
            while lines[j].strip() != ";":
                j += 1
                if j >= len(lines):
                    error(i + 1, "rule without the final `;` line")
            body = "\n".join(lines[i+1:j])
            if not body.lstrip().startswith(":"):
                error(i + 2, "the alternatives of a rule start with `:`")
            k = body.index(":")
            p = BodyParser(body[k+1:], i + 2 + body.count("\n", 0, k), tokens)
            alts = p.alts()
            if p.ordered:
                error(i + 1, "an ordered choice is a group, `( A / B )`")
            p.skip()
            if p.i != len(p.s):
                error(p.line, "unexpected `%s`" % p.s[p.i])
            h = re.match(r"(.*?)(?:\s+else:\s*(\S+))?(?:\s+resume:\s*(\S+))?$",
                m.group(4))
            type, hook, resume = h.group(1), h.group(2), h.group(3)
            if hook and not m.group(2):
                error(i + 1, "`else:` needs `rule %s?`" % m.group(1))
            if resume and not type.startswith("Vec<"):
                error(i + 1, "`resume:` needs a list")
            rule = Rule(m.group(1), m.group(3) or "", type.strip(),
                bool(m.group(2)), alts, i + 1, hook)
            rule.resume = resume
            rules.append(rule)
            i = j + 1
        else:
            error(i + 1, "unexpected line: " + s)
    return rules, externs, predicates, operators, lookaheads, nested, start


# ----------------------------------------------------------------------------
# The generator

class Generator:
    def __init__(self, rules, externs, predicates, operators, tokens,
            lookaheads=(), nested=None, start=()):
        self.lookaheads, self.nested = lookaheads, nested
        self.start = list(start)
        self.precise = False
        # Generation: the position of the tests after `i`; the rules whose
        # test a predicate `&rule` uses
        self.base = 0
        self.starts = set()
        self.rule_list = rules
        self.rules = {r.name: r for r in rules}
        self.externs = externs
        self.predicates = predicates
        self.operators = operators
        self.tokens = tokens
        for name, operand, ops in operators:
            ext = Extern("ast_t*", None, False)
            # The tokens of an expression: prefix operators, an operand,
            # and then binary operators, each with its operand
            pre = Group([[Tok(t, 0)] for a, p, t, c in ops
                if a == "prefix"], "*", 0)
            binary = Group([[Tok(t, 0), pre, Call(operand, "", 0)]
                for a, p, t, c in ops if a != "prefix"], "*", 0)
            ext.alts = [[pre, Call(operand, "", 0), binary]]
            ext.generated = True
            self.externs[name] = ext
        self.memo = {}
        self.busy = set()
        self.out = []
        self.value_tokens = {}
        for name, alts in self.bodies():
            for alt in alts:
                self.collect_value_tokens(alt)
        for vs in self.value_tokens.values():
            if len(vs) > 1:
                error(0, "the token %s has more than one condition: %s"
                    % (vs[0].split("{")[0], ", ".join(vs)))
        self.check()
        for r in self.rule_list:
            for alt in r.alts:
                self.mark_required(alt, r.nullable, False, True)

    def mark_required(self, items, top, loop, rule_top=False):
        """A call of a `rule NAME?` without a suffix has to take tokens,
        unless it is all that an alternative of a rule takes (then the rule
        is null too) or of a repeated group (then the repetition ends), or
        it is the first item of an alternative of a `rule NAME?` (then that
        rule is null too)"""
        consuming = [it for it in items
            if not isinstance(it, (Mark, Pred, Result))]
        for it in items:
            if isinstance(it, Call):
                r = self.rules.get(it.name)
                optional = r is not None and r.nullable and not it.suffix
                alone = (rule_top or loop) and consuming == [it] \
                    and not any(isinstance(x, Result) for x in items)
                it.propagate = optional and top and not alone \
                    and consuming[:1] == [it]
                it.required = optional and not alone and not it.propagate
            elif isinstance(it, Group):
                for alt in it.alts:
                    self.mark_required(alt, False, it.suffix == "*")

    def null_start(self, alt):
        """The `rule NAME?` that the alternative starts with, after its
        leading tokens, if the alternative is null when that rule is; with
        the number of the tokens"""
        pos = 0
        consuming = [it for it in alt
            if not isinstance(it, (Mark, Pred, Result))]
        for it in alt:
            if isinstance(it, (Mark, Pred)):
                continue
            if isinstance(it, Tok) and not it.optional:
                pos += 1
                continue
            if isinstance(it, Call) and pos == 0 and not it.suffix \
                    and it.name in self.rules and self.rules[it.name].nullable \
                    and (it.propagate or consuming == [it]):
                return it.name, pos
            return None
        return None

    def check(self):
        for r in self.rule_list:
            for alt in r.alts:
                self.check_seq(alt, r)
        for name, ext in self.externs.items():
            for alt in ext.alts or []:
                self.check_seq(alt, None)
        for name in self.start:
            if name not in self.rules and name not in self.externs:
                error(0, "unknown %%start `%s`" % name)

    def check_seq(self, items, r):
        for it in items:
            if isinstance(it, Call):
                if it.name not in self.rules and it.name not in self.externs:
                    error(it.line, "unknown rule `%s`" % it.name)
            elif isinstance(it, Pred) and it.name:
                if it.name not in self.predicates \
                        and it.name not in self.rules:
                    error(it.line, "unknown predicate `%s`" % it.name)
            elif isinstance(it, Group):
                for alt in it.alts:
                    self.check_seq(alt, r)

    def call_type(self, name):
        if name in self.rules:
            return self.rules[name].type
        return self.externs[name].type

    # ------------------------------------------------------------------
    # Token sequences that an item, a sequence or a rule can start with.
    # A sequence shorter than `k` that does not end with END was cut by the
    # end of the rule: what follows is not known either.

    def first_rule(self, name, k):
        if self.precise and (name in self.rules
                or self.externs[name].alts is not None):
            return self.first_table(k)[name]
        key = (name, k, self.precise)
        if key in self.memo:
            return self.memo[key]
        if key in self.busy:
            return {(END,)}
        self.busy.add(key)
        alts = None
        if name in self.rules:
            alts = self.rules[name].alts
        elif self.precise and self.externs[name].alts is not None:
            alts = self.externs[name].alts
        if alts is not None:
            f = set()
            for alt in alts:
                f |= self.first_seq(alt, k)
        else:
            ext = self.externs[name]
            if ext.first is None:
                f = {(END,)}
            elif ext.single:
                f = {(t,) for t in ext.first}
            else:
                f = {(t, END)[:k] for t in ext.first}
        self.busy.discard(key)
        self.memo[key] = f
        return f

    def first_item(self, it, k):
        """The set of sequences; an empty sequence means that the item can
        be absent"""
        if isinstance(it, Tok):
            f = {(it.name,)}
            if it.optional:
                f.add(())
            return f
        if isinstance(it, Call):
            f = set(self.first_rule(it.name, k))
            if it.suffix in ("%", "+"):
                f = {t if (len(t) >= k or t[-1:] == (END,)) else t + (END,)
                    for t in f}
            elif it.suffix:
                f.add(())
            return f
        if isinstance(it, Group):
            f = set()
            for alt in it.alts:
                f |= self.first_seq(alt, k)
            if it.suffix:
                f.add(())
            return f
        if isinstance(it, Pred) and it.pattern and not it.neg:
            # What follows has to match the pattern
            return {tuple(alt + [END])[:k] for alt in it.pattern}
        return {()}

    def first_seq(self, items, k):
        partial = {()}
        done = set()
        for it in items:
            if isinstance(it, Result):
                break
            if isinstance(it, Mark) or (isinstance(it, Pred)
                    and not (it.pattern and not it.neg and not has_value(it))):
                continue
            f = self.first_item(it, k)
            new = set()
            for t in partial:
                for u in f:
                    if u == ():
                        new.add(t)
                        continue
                    v = (t + u)[:k]
                    if len(v) >= k or v[-1] == END:
                        done.add(v)
                    else:
                        new.add(v)
            partial = new
            if isinstance(it, Pred) or not partial:
                # A pattern says what follows; nothing more to add
                done |= partial
                partial = set()
                break
        return done | partial

    def compatible(self, a, b):
        """Can a token be both `a` and `b`?"""
        if a == b or a in ("_", END) or b in ("_", END):
            return True
        for x, y in ((a, b), (b, a)):
            if x == "NAME" and self.tokens.is_name(y):
                return True
            if x == "SEP" and y in SEP_TOKENS:
                return True
        return False

    def witness(self, s1, s2):
        """Tokens that both a sequence of `s1` and one of `s2` start with"""
        for a in s1:
            for b in s2:
                w = []
                for x, y in zip(a, b):
                    if x == END or y == END:
                        break
                    if not self.compatible(x, y):
                        w = None
                        break
                    w.append(y if x in ("_", "NAME", "SEP") else x)
                if w is not None:
                    return " ".join(w) or "anything"
        return None

    def overlap(self, s1, s2):
        for a in s1:
            for b in s2:
                ok = True
                for x, y in zip(a, b):
                    if x == END or y == END:
                        break
                    if not self.compatible(x, y):
                        ok = False
                        break
                if ok:
                    return True
        return False

    def literal_prefix(self, items):
        n = 0
        for it in items:
            if isinstance(it, (Mark, Pred)):
                continue
            if isinstance(it, Tok) and not it.optional:
                n += 1
            else:
                break
        return n

    def pattern_depth(self, items):
        """How far the token patterns at the beginning of an alternative
        look"""
        pos = 0
        depth = 0
        for it in items:
            if isinstance(it, Tok) and not it.optional:
                pos += 1
            elif isinstance(it, Pred) and it.pattern and not it.neg \
                    and not has_value(it):
                depth = max(depth, pos + max(len(a) for a in it.pattern))
                break
            elif isinstance(it, (Mark, Pred)):
                continue
            else:
                break
        return depth

    def starts_with_pattern(self, items):
        """Does the alternative start with a positive token pattern, or with
        `&rule`?"""
        for it in items:
            if isinstance(it, Mark):
                continue
            return isinstance(it, Pred) and not it.neg and (it.pattern
                and not has_value(it) or it.name in self.rules)
        return False

    def leading_preds(self, items):
        """The predicates that are part of the test of an alternative, with
        their positions: those before its first item that takes tokens, or
        after leading tokens. Positive token patterns are in its token
        sequences instead."""
        preds = []
        pos = 0
        for it in items:
            if isinstance(it, Pred):
                if not (it.pattern and not it.neg and not has_value(it)):
                    preds.append((it, pos))
            elif isinstance(it, Tok) and not it.optional:
                pos += 1
            elif not isinstance(it, Mark):
                break
        return preds

    def decide(self, alts, where, line):
        """For each alternative: the token sequences to test and its leading
        predicates"""
        res = []
        for n, alt in enumerate(alts):
            preds = self.leading_preds(alt)
            # An alternative that starts with a token pattern or `&rule` is
            # tested by that and its other leading predicates
            later = [] if self.starts_with_pattern(alt) else alts[n+1:]
            depth = None
            for k in range(1, MAX_LOOKAHEAD + 1):
                f = self.first_seq(alt, k)
                if not any(self.overlap(f, self.first_seq(a, k)) for a in later):
                    depth = k
                    break
            if depth is None:
                # Not told apart from a later alternative: test all the
                # tokens that this alternative is known to start with
                best = self.first_seq(alt, 1)
                depth = 1
                for k in range(2, MAX_LOOKAHEAD + 1):
                    f = self.first_seq(alt, k)
                    if len(f) > MAX_SEQUENCES:
                        break
                    if f != best:
                        best = f
                        depth = k
            depth = max(depth, min(2, self.literal_prefix(alt)),
                min(MAX_LOOKAHEAD, self.pattern_depth(alt)))
            seqs = self.first_seq(alt, depth)
            if not preds:
                for m, (prev, prev_preds) in enumerate(res):
                    if not prev_preds and prev == seqs:
                        error(line, "%s: alternatives %d and %d start with "
                            "the same tokens, so the second one can never "
                            "be taken" % (where, m + 1, n + 1))
            res.append((seqs, preds))
        return res

    # ------------------------------------------------------------------
    # The check of the grammar
    #
    # The parser chooses between the alternatives of a rule or a group, and
    # whether to take an optional or repeated item or to go on with a list,
    # by testing the tokens (and the predicates) that `decide` gives. Here
    # each test is compared with the tokens that can come at that place if
    # a later alternative, or nothing, is the right choice: the first tokens
    # of the later alternatives and what can follow the choice. For what a
    # rule written by hand can start with and what it calls, the check uses
    # its description in the grammar.

    def bodies(self):
        for r in self.rule_list:
            yield r.name, r.alts
        for name, ext in self.externs.items():
            if ext.alts is not None:
                yield name, ext.alts

    def first_table(self, k):
        """The first `k` tokens of every rule and described function, as the
        least fixed point (precise mode)"""
        table = self.first_fix.get(k)
        if table is not None:
            return table
        table = self.first_fix[k] = {name: set() for name, _ in self.bodies()}
        changed = True
        while changed:
            changed = False
            for name, alts in self.bodies():
                f = set()
                for alt in alts:
                    f |= self.first_seq(alt, k)
                if not f <= table[name]:
                    table[name] |= f
                    changed = True
        return table

    # ------------------------------------------------------------------
    # Token sets. In the check a token of the grammar is the set of the
    # tokens that it can be: NAME the names, SEP the separators, `_` all.

    def all_tokens(self):
        return frozenset([t for t, _ in self.tokens.order]
            + [v for vs in self.value_tokens.values() for v in vs])

    def collect_value_tokens(self, items):
        """The tokens with a condition on their value (`T{...}`) in the
        patterns: for the check, each is a token of its own, and `T` is
        the token whose value meets none of the conditions"""
        for it in items:
            if isinstance(it, Pred) and it.pattern:
                for alt in it.pattern:
                    for t in alt:
                        if "{" in t:
                            vs = self.value_tokens.setdefault(t.split("{")[0],
                                [])
                            if t not in vs:
                                vs.append(t)
            elif isinstance(it, Group):
                for alt in it.alts:
                    self.collect_value_tokens(alt)

    def tokset(self, t, mode=None):
        """In the mode "names" a keyword is not a name"""
        mode = self.mode if mode is None else mode
        key = (mode, t)
        r = self.toksets.get(key)
        if r is None:
            if t in ("_", END):
                r = self.all_tokens()
            elif t == "NAME":
                r = frozenset(["TK_NAME"] if mode == "names"
                    else self.tokens.names)
            elif t == "SEP":
                r = frozenset(SEP_TOKENS)
            else:
                r = frozenset([t] + self.value_tokens.get(t, []))
            self.toksets[key] = r
        return r

    def first1(self, name):
        """The first tokens of `name`, and whether it can take no tokens"""
        key = (self.mode, name)
        r = self.first1_sets.get(key)
        if r is None:
            toks, empty = set(), False
            for x in self.first_table(1)[name]:
                if x == ():
                    empty = True
                else:
                    toks |= self.tokset(x[0])
            r = self.first1_sets[key] = (frozenset(toks), empty)
        return r

    # ------------------------------------------------------------------
    # The search. A test (the tokens of `decide`, with the predicates) is an
    # automaton over token sets; the search finds whether a part of the
    # grammar, followed by what can follow it, can take tokens that the
    # automaton accepts. The states of the automaton play the role that the
    # positions in a list of tokens would.

    def find_sites(self, items, path, owner, loop):
        """The calls in `items`, with their continuations; `loop` is the
        continuation after the repeated group whose alternative `items` is.
        A continuation is a list of (items, n), the innermost first: the
        items from `n` on, then the next one, and at the end what follows
        the rule."""
        consuming = [it for it in items
            if not isinstance(it, (Mark, Pred, Result))]
        for n, it in enumerate(items):
            if isinstance(it, Result):
                break
            if isinstance(it, Call):
                if it.suffix == "+":
                    # The first one has to be there; the others are `x*`
                    self.sites[it.name].append((owner, [(items, n)] + path,
                        None))
                    after = [(items, n)] + path
                elif it.suffix == "*":
                    after = [(items, n)] + path
                elif it.suffix == "%":
                    key = (id(items), n)
                    tail = self.sep_tails.get(key)
                    if tail is None:
                        tail = self.sep_tails[key] = [Group([[Tok(it.sep,
                            it.line), Call(it.name, it.args, it.line)]], "*",
                            it.line)] + items[n+1:]
                    after = [(tail, 0)] + path
                else:
                    after = [(items, n + 1)] + path
                if it.required:
                    # If the call takes no tokens, it is an error
                    exit = None
                elif loop is not None and consuming == [it]:
                    exit = loop
                elif not path and (consuming == [it] or it.propagate) \
                        and owner in self.rules:
                    # Null if the call is: the rule is null
                    exit = "rule"
                elif owner not in self.rules and not it.suffix \
                        and not self.externs[owner].generated:
                    # If the call takes no tokens, the function written by
                    # hand goes on as it decides
                    exit = None
                else:
                    exit = [(items, n + 1)] + path
                # The predicates right before the call, which the tokens of
                # its null exit have to pass too
                preds = []
                for p in reversed(items[:n]):
                    if isinstance(p, Pred):
                        preds.append(p)
                    elif not isinstance(p, Mark):
                        break
                self.sites[it.name].append((owner, after, exit))
                if preds and exit is not None:
                    self.site_preds[(it.name, len(self.sites[it.name]) - 1)] \
                        = preds
            elif isinstance(it, Group):
                if it.suffix == "*":
                    inner, lp = [(items, n)] + path, [(items, n + 1)] + path
                else:
                    inner, lp = [(items, n + 1)] + path, None
                for alt in it.alts:
                    self.find_sites(alt, inner, owner, lp)

    def step(self, A, s, y):
        """The states after a token of the set `y`; FULL if accepted"""
        r = set()
        for label, t in A.transitions(s):
            if label & y:
                r.add(FULL if A.accepting(t) else t)
        return r

    def reach(self, A, s, first=None):
        """The states after any tokens (at least one of `first`, if given)"""
        start = self.step(A, s, first) if first is not None else {s}
        return self.closure(lambda t: self.step(A, t, self.all_tokens()),
            start)

    def closure(self, f, start):
        """All the states that applying `f` from `start` reaches"""
        seen, todo, out = plain(start), list(plain(start)), done(start)
        while todo:
            j = todo.pop()
            for k in f(j):
                if k == FULL or isinstance(k, Ret):
                    out.add(k)
                elif k not in seen:
                    seen.add(k)
                    todo.append(k)
        return seen | out

    def ends_seq(self, items, n, A, s):
        """The states in which items[n:] can end, from state `s`; FULL if
        the automaton accepts on the way"""
        cur, out = {s}, set()
        for it in items[n:]:
            if isinstance(it, Result):
                # The rule returns
                return out | {Ret(j) for j in cur}
            nxt = set()
            for j in cur:
                nxt |= self.ends_item(it, A, j)
            out |= done(nxt)
            cur = plain(nxt)
            if not cur:
                break
        return out | cur

    def ends_item(self, it, A, s):
        if isinstance(it, Mark):
            return {s}
        if isinstance(it, Pred):
            return {s} if self.allows(it, A, s) else set()
        if isinstance(it, Tok):
            r = self.step(A, s, self.tokset(it.name))
            if it.optional:
                r.add(s)
            return r
        if isinstance(it, Group):
            one = lambda j: set().union(*[self.ends_seq(alt, 0, A, j)
                for alt in it.alts])
            if it.suffix == "*":
                return self.closure(one, {s})
            r = one(s)
            if it.suffix == "?":
                r.add(s)
            return r
        r = self.ends_name(it.name, A, s)
        if it.suffix == "?":
            r = r | {s}
        elif it.suffix == "*":
            r = self.closure(lambda j: self.ends_name(it.name, A, j), {s})
        elif it.suffix == "+":
            r = self.closure(lambda j: self.ends_name(it.name, A, j), r)
        elif it.suffix == "%":
            sep = self.tokset(it.sep)
            def more(j):
                r = set()
                for t in self.step(A, j, sep):
                    r |= {FULL} if t == FULL else self.ends_name(it.name, A, t)
                return r
            r = self.closure(more, r)
        return r

    def ends_name(self, name, A, s):
        ext = self.externs.get(name)
        if name in self.rules or ext.alts is not None:
            toks, empty = self.first1(name)
            if not empty and not any(label & toks
                    for label, _ in A.transitions(s)):
                return set()
            alts = self.rules[name].alts if name in self.rules else ext.alts
            return self.memo_get((self.mode, A.key, "ends", name, s),
                lambda: unret(set().union(*[self.ends_seq(alt, 0, A, s)
                    for alt in alts])))
        # Written by hand and not described: what `first` or `token` says
        if ext.first is None:
            return self.reach(A, s)
        first = frozenset().union(*[self.tokset(t) for t in ext.first])
        if ext.single:
            return self.step(A, s, first)
        return self.reach(A, s, first)

    def allows(self, pred, A, s):
        """Can the automaton, from `s`, accept tokens that the predicate
        `pred` does not reject?"""
        if pred.neg:
            if not pred.pattern:
                return True
            key = (id(pred), self.mode)
            B = self.negations.get(key)
            if B is None:
                B = self.negations[key] = self.negation([pred.pattern])
        elif pred.name in self.rules:
            return bool(self.ends_name(pred.name, A, s))
        else:
            B = self.pred_automaton(pred)
        if B is None:
            return True
        # Within a few tokens; further on, the predicate is taken to allow
        # anything
        cur = {(s, B.start)}
        for _ in range(MAX_LOOKAHEAD):
            nxt = set()
            for a, b in cur:
                for la, a2 in A.transitions(a):
                    for lb, b2 in B.transitions(b):
                        if la & lb:
                            if A.accepting(a2) or B.accepting(b2):
                                return True
                            nxt.add((a2, b2))
            if not nxt:
                return False
            cur = nxt
        return True

    def memo_get(self, key, compute):
        """`compute()` memoized; the values grow to a fixed point (see
        `query`)"""
        if key in self.final or key in self.run_done:
            return self.mval[key]
        if key in self.busy:
            v = self.mval.get(key, frozenset())
            self.approx[key] = v
            return v
        self.busy.add(key)
        v = frozenset(compute()) | self.mval.get(key, frozenset())
        self.busy.discard(key)
        if key in self.approx and self.approx[key] != v:
            self.changed = True
        self.mval[key] = v
        self.run_done.add(key)
        return v

    def query(self, fn):
        while True:
            self.changed = False
            self.run_done, self.busy, self.approx = set(), set(), {}
            r = fn()
            if not self.changed:
                self.final |= self.run_done
                return r

    def cont_full(self, owner, path, A, states):
        """Can the continuation `path` in `owner`, from one of the `states`,
        take tokens that the automaton accepts?"""
        js = set(states)
        rets = set()
        for items, n in path:
            if FULL in js:
                return True
            rets |= {j.s for j in js if isinstance(j, Ret)}
            nxt = set()
            for j in plain(js):
                nxt |= self.ends_seq(items, n, A, j)
            js = nxt
        if FULL in js:
            return True
        return any(self.follows(owner, A, j) for j in unret(js) | rets)

    def follows(self, name, A, s, kind="follow"):
        """Can what follows the rule `name` (or, with "exit", what comes
        where it is called if it takes no tokens) take, from state `s`,
        tokens that the automaton accepts?"""
        def compute():
            if name in self.start and self.step(A, s,
                    self.tokset("END_OF_FILE")) & {FULL}:
                return {FULL}
            for k, (owner, after, exit) in enumerate(self.sites[name]):
                path = after if kind == "follow" else exit
                preds = self.site_preds.get((name, k)) if kind == "exit" \
                    else None
                if preds:
                    B, t = self.with_preds(A, s, preds)
                    if B is None:
                        continue
                    if path == "rule":
                        if self.follows(owner, B, t, "exit"
                                if self.rules[owner].nullable else "follow"):
                            return {FULL}
                    elif path is not None and self.cont_full(owner, path, B,
                            {t}):
                        return {FULL}
                    continue
                if path == "rule":
                    if self.follows(owner, A, s, "exit"
                            if self.rules[owner].nullable else "follow"):
                        return {FULL}
                elif path is not None and self.cont_full(owner, path, A,
                        {s}):
                    return {FULL}
            return set()
        return bool(self.memo_get((self.mode, A.key, kind, name, s), compute))

    def constrained(self, A, alt):
        """`A`, and the predicates at the beginning of the alternative, after
        its leading tokens: the tokens that the alternative can take"""
        key = ("constrained", A.key, id(alt))
        P = self.start_automata.get(key)
        if P is not None:
            return P
        parts = []
        pos = 0
        for it in alt:
            if isinstance(it, Mark):
                continue
            if isinstance(it, Tok) and not it.optional:
                pos += 1
                continue
            if not isinstance(it, Pred):
                break
            if it.neg and it.pattern:
                k = (id(it), self.mode)
                B = self.negations.get(k)
                if B is None:
                    B = self.negations[k] = self.negation([it.pattern])
            elif it.neg:
                B = self.pred_automaton(it, "fail")
                if B is not None:
                    B = complement(self.new_key(), [B])
            else:
                B = self.pred_automaton(it, "accept")
            if B is not None:
                parts.append(shifted(self.new_key(), B, pos))
        P = A if not parts else product(self.new_key(), [A] + parts)
        self.start_automata[key] = P
        return P

    def with_preds(self, A, s, preds):
        """The automaton that takes what `A` takes from the state `s` and
        the predicates `preds` allow, with its start; (None, None) if the
        predicates are not on the tokens"""
        parts = []
        for p in preds:
            if p.neg:
                if not p.pattern:
                    continue
                key = (id(p), self.mode)
                B = self.negations.get(key)
                if B is None:
                    B = self.negations[key] = self.negation([p.pattern])
            else:
                B = self.pred_automaton(p)
                if B is None:
                    continue
            parts.append(B)
        if not parts:
            return A, s
        key = ("with_preds", A.key) + tuple(B.key for B in parts)
        P = self.start_automata.get(key)
        if P is None:
            P = self.start_automata[key] = product(self.new_key(), [A] + parts)
        t = tuple([s] + [ACC if B.accepting(B.start) else B.start
            for B in parts])
        return P, t

    # ------------------------------------------------------------------
    # The automata of the tests

    def new_key(self):
        self.keys += 1
        return self.keys

    def chain(self, seqs, mode=None):
        """The automaton of a set of token sequences, each of which is
        followed by anything"""
        mode = self.mode if mode is None else mode
        nodes = []
        def number(node):
            nodes.append(node)
            n = len(nodes) - 1
            nodes[n] = {t: number(sub) for t, sub in node.items()
                if t != END}, END in node
            return n
        number(self.trie(seqs))
        return Automaton(self.new_key(), 0,
            lambda n: [(self.tokset(t, mode), m)
                for t, m in nodes[n][0].items()],
            lambda n: nodes[n][1])

    def pred_automaton(self, pred, deeper="accept", mode=None):
        """The automaton of a positive predicate, or None if it is written
        by hand"""
        if pred.pattern:
            return self.chain({tuple(alt) for alt in pred.pattern}, mode)
        for la in self.lookaheads:
            if la.name == pred.name:
                return self.look_automaton(la, deeper, mode)
        if pred.name in self.rules:
            return self.start_automaton(pred.name, deeper, mode)
        return None

    def start_automaton(self, name, deeper, mode):
        """The test of the generated code whether the rule starts (`&rule`):
        one of the tests of its alternatives"""
        mode = self.mode if mode is None else mode
        key = ("starts", name, deeper, mode)
        A = self.start_automata.get(key)
        if A is None:
            # A placeholder while it is built, for a rule whose test uses
            # its own
            self.start_automata[key] = Automaton(self.new_key(), ACC,
                lambda S: [(ALL_TOKENS[0], ACC)], lambda S: True)
            r = self.rules[name]
            tests = []
            for alt, (seqs, _) in zip(r.alts, self.tests(r.alts,
                    "rule " + name, r.line)):
                for x in sorted(seqs):
                    T = self.test_automaton(x, alt, True, deeper, mode)
                    first = self.null_start(alt)
                    if first is not None:
                        T = product(self.new_key(), [T, shifted(self.new_key(),
                            self.start_automaton(first[0], deeper, mode),
                            first[1])])
                    tests.append(T)
            A = self.start_automata[key] = union(self.new_key(), tests)
        return A

    def look_automaton(self, la, deeper, mode=None):
        """The automaton of a %lookahead, which takes the same path as the
        generated code: the next token decides whether a repetition goes on
        and which alternative is taken. A state is the stack of what is
        left to match, the innermost first. NESTED counts its depth up to
        MAX_NESTED; a token that opens a group deeper than that makes the
        automaton accept if `deeper` is "accept", else fail."""
        mode = self.mode if mode is None else mode
        key = (mode, la.name, deeper)
        A = self.look_cache.get(key)
        if A is not None:
            return A
        seqs = {}
        def sid(seq):
            seqs[id(seq)] = seq
            return id(seq)
        ALL = self.all_tokens()
        EOF = self.tokset("END_OF_FILE", mode)
        opens, closes, stops = [frozenset(x) for x in self.nested]
        def norm(stack):
            while stack and stack[0][0] == "seq" \
                    and stack[0][2] >= len(seqs[stack[0][1]]):
                stack = stack[1:]
            return stack
        def first(item):
            kind, val, _ = item
            if kind == "tok":
                return ALL - EOF if val == "_" else self.tokset(val, mode)
            if kind == "not":
                return ALL - EOF - frozenset().union(*[self.tokset(t, mode)
                    for t in val])
            if kind == "nested":
                return opens
            return frozenset().union(*[first(alt[0]) for alt in val])
        def start(item, cont):
            """The transitions of `item` from its beginning; `cont` is what
            is left after it"""
            kind, val, _ = item
            if kind in ("tok", "not"):
                return [(first(item), norm(cont))]
            if kind == "nested":
                return [(opens, (("nested", 1),) + cont)]
            if len(val) == 1:
                # A sequence; its first item can be repeated or optional
                stack = norm((("seq", sid(val[0]), 0),) + cont)
                return transitions(stack) if stack else [(ALL, ())]
            out, taken = [], frozenset()
            for alt in val:
                region = first(alt[0]) - taken
                taken |= first(alt[0])
                for label, nxt in start(alt[0], (("seq", sid(alt), 1),)
                        + cont):
                    if label & region:
                        out.append((label & region, norm(nxt)))
            return out
        def transitions(stack):
            if not stack:
                return []
            top, rest = stack[0], stack[1:]
            if top[0] == "nested":
                d = top[1]
                out = [(closes, norm(rest) if d == 1
                        else (("nested", d - 1),) + rest),
                    (ALL - opens - closes - stops, stack)]
                if d < MAX_NESTED:
                    out.append((opens, (("nested", d + 1),) + rest))
                elif deeper == "accept":
                    out.append((opens, ()))
                return [(l, n) for l, n in out if l]
            item = seqs[top[1]][top[2]]
            after = (("seq", top[1], top[2] + 1),) + rest
            if not item[2]:
                return start(item, after)
            F = first(item)
            out = [(l & F, n) for l, n in start(item,
                stack if item[2] == "*" else after) if l & F]
            after = norm(after)
            if not after:
                out.append((ALL - F, ()))
            else:
                out += [(l - F, n) for l, n in transitions(after) if l - F]
            return out
        root = [("group", la.alts, "")]
        A = Automaton(self.new_key(), norm((("seq", sid(root), 0),)),
            transitions, lambda stack: not stack)
        self.look_cache[key] = A
        return A

    def negation(self, patterns, mode=None):
        """The automaton that accepts when the tokens match none of the
        token patterns (each a list of alternatives)"""
        alts = [tuple(self.tokset(t, mode) for t in alt) for p in patterns
            for alt in p]
        def transitions(alive):
            regions = [self.all_tokens()]
            for k, pos in alive:
                label = alts[k][pos]
                regions = [r for x in regions for r in (x & label, x - label)
                    if r]
            out = []
            for r in regions:
                nxt = set()
                matched = False
                for k, pos in alive:
                    if r <= alts[k][pos]:
                        if pos + 1 == len(alts[k]):
                            matched = True
                        else:
                            nxt.add((k, pos + 1))
                if not matched:
                    out.append((r, frozenset(nxt)))
            return out
        return Automaton(self.new_key(), frozenset((k, 0)
            for k in range(len(alts))), transitions, lambda alive: not alive)

    def test_automaton(self, seq, alt, negative_too=True, deeper="fail",
            mode=None):
        """The test of `alt` that `seq` (one of its token sequences) is a
        part of, with the predicates at the beginning of the alternative"""
        parts = [self.chain({seq}, mode)]
        negative = {}
        pos = 0
        for it in alt:
            if isinstance(it, Mark):
                continue
            if isinstance(it, Tok) and not it.optional:
                pos += 1
                continue
            if not isinstance(it, Pred):
                break
            if it.neg:
                if it.pattern:
                    negative.setdefault(pos, []).append(it.pattern)
                elif negative_too:
                    B = self.pred_automaton(it, "fail", mode)
                    if B is not None:
                        parts.append(shifted(self.new_key(),
                            complement(self.new_key(), [B]), pos))
            elif pos == 0 or not (it.pattern and not has_value(it)):
                B = self.pred_automaton(it, deeper, mode)
                if B is not None:
                    parts.append(shifted(self.new_key(), B, pos))
        if negative_too:
            for pos, patterns in sorted(negative.items()):
                parts.append(shifted(self.new_key(),
                    self.negation(patterns, mode), pos))
        return product(self.new_key(), parts)

    # ------------------------------------------------------------------
    # The classification

    def tests(self, alts, where, line):
        """The tests that the generated code makes"""
        precise = self.precise
        self.precise = False
        res = self.decide(alts, where, line)
        self.precise = precise
        return res

    def by_hand(self, alt):
        """Does the alternative start with a function written by hand that
        decides itself whether it starts (and returns null if not)?"""
        for it in alt:
            if isinstance(it, (Mark, Pred)):
                continue
            if isinstance(it, Call) and it.name in self.externs:
                ext = self.externs[it.name]
                return ext.first is None and not ext.generated
            return False
        return False

    def has_preds(self, alt):
        """Is the test of the alternative made with predicates too?"""
        for it in alt:
            if isinstance(it, Pred):
                return True
            if not isinstance(it, Mark) and not (isinstance(it, Tok)
                    and not it.optional):
                return False
        return False

    def collide(self, seqs, alt, named, test_mode="", mode=""):
        """The first choice of `named` (what, test(A)) that can take tokens
        that the test of `alt` accepts, with those tokens. The modes are
        those of the test and of the other choices."""
        r = None
        for x in sorted(seqs):
            A = self.test_automaton(x, alt, mode=test_mode)
            self.mode = mode
            for what, test in named:
                # A test that accepts at once takes whatever comes
                if A.accepting(A.start) or self.query(lambda: test(A)):
                    toks = [t for t in x if t != END]
                    r = what, " ".join(toks) or "anything"
                    break
            self.mode = ""
            if r:
                break
        return r

    def classify(self, seqs, alt, named):
        """How the test of `alt` (its sequences `seqs` and predicates) is
        told apart from the other choices `named`; with the colliding choice
        and tokens"""
        c = self.collide(seqs, alt, named)
        if c is None:
            return (("predicate" if self.has_preds(alt) else None), None)
        kind = "order"
        if self.collide(seqs, alt, named, "names", "names") is None:
            # Only where a keyword is also a name: fine if the keyword wins,
            # but not if a name of the test takes a keyword that another
            # choice needs
            n = self.collide(seqs, alt, named, "", "names")
            if n is None:
                return "keyword", c
            kind, c = "name", n
        if getattr(alt, "prefer", False):
            return "preferred", c
        if kind == "order" and self.by_hand(alt) and not self.has_preds(alt):
            return "hand", c
        return kind, c

    # ------------------------------------------------------------------
    # Witnesses: tokens that take the search from one state to another

    def token_of(self, label, name=None):
        if name and name not in ("_", "NAME", "SEP", END) and name in label:
            return name
        for t in ("TK_NAME", "TK_NEWLINE"):
            if t in label:
                return t
        return sorted(label)[0]

    def wit_steps(self, f, wit, s, t, budget):
        """Tokens through repeated steps `f` (one step: `wit(j, k)`) from
        `s` to `t`"""
        prev, todo = {s: None}, [s]
        while todo:
            j = todo.pop(0)
            for k in f(j):
                if k not in prev:
                    prev[k] = j
                    todo.append(k)
        if t not in prev:
            return None
        path = [t]
        while prev[path[-1]] is not None:
            path.append(prev[path[-1]])
        path.reverse()
        out = []
        for a, b in zip(path, path[1:]):
            w = wit(a, b, budget)
            if w is None:
                return None
            out += w
        return out

    def wit_seq(self, items, n, A, s, t, budget):
        key = ("seq", id(items), n, s, t, budget)
        if key in self.wit_memo:
            return self.wit_memo[key]
        self.wit_memo[key] = None       # no witness through a cycle
        w = self.wit_seq1(items, n, A, s, t, budget)
        self.wit_memo[key] = w
        return w

    def wit_seq1(self, items, n, A, s, t, budget):
        if n >= len(items) or isinstance(items[n], Result):
            if isinstance(items[n:n+1] and items[n], Result):
                return [] if t == Ret(s) else None
            return [] if s == t else None
        it = items[n]
        for m in sorted(self.ends_item(it, A, s), key=str):
            if isinstance(m, Ret):
                if m == t:
                    w = self.wit_item(it, A, s, m, budget)
                    if w is not None:
                        return w
                continue
            if m == FULL:
                if t == FULL:
                    w = self.wit_item(it, A, s, FULL, budget)
                    if w is not None:
                        return w
                continue
            rest = self.ends_seq(items, n + 1, A, m)
            if t not in rest:
                continue
            w1 = self.wit_item(it, A, s, m, budget)
            if w1 is None:
                continue
            w2 = self.wit_seq(items, n + 1, A, m, t, budget)
            if w2 is not None:
                return w1 + w2
        return None

    def wit_item(self, it, A, s, t, budget):
        if isinstance(it, (Mark, Pred)):
            return [] if s == t else None
        if isinstance(it, Tok):
            if it.optional and s == t:
                return []
            for label, u in A.transitions(s):
                y = label & self.tokset(it.name)
                if y and (FULL if A.accepting(u) else u) == t:
                    return [self.token_of(y, it.name)]
            return None
        if isinstance(it, Group):
            def one(j, k, budget):
                for alt in it.alts:
                    if k in self.ends_seq(alt, 0, A, j):
                        w = self.wit_seq(alt, 0, A, j, k, budget)
                        if w is not None:
                            return w
                return None
            if it.suffix in ("?", "*") and s == t:
                return []
            if it.suffix == "*":
                return self.wit_steps(lambda j: set().union(*[self.ends_seq(
                    alt, 0, A, j) for alt in it.alts]) if j != FULL else (),
                    one, s, t, budget)
            return one(s, t, budget)
        if it.suffix in ("?", "*") and s == t:
            return []
        if it.suffix in ("*", "%", "+"):
            one = lambda j, k, budget: self.wit_name(it.name, A, j, k, budget)
            f = lambda j: self.ends_name(it.name, A, j) if j != FULL else ()
            if it.suffix == "*":
                return self.wit_steps(f, one, s, t, budget)
            if it.suffix == "+":
                for u in sorted(f(s), key=str):
                    w1 = one(s, u, budget)
                    if w1 is None:
                        continue
                    if u == t:
                        return w1
                    if u == FULL:
                        continue
                    w2 = self.wit_steps(f, one, u, t, budget)
                    if w2 is not None:
                        return w1 + w2
                return None
            sep = Tok(it.sep, it.line)
            def g(j):
                r = set()
                for u in self.ends_item(sep, A, j) if j != FULL else ():
                    r |= {FULL} if u == FULL else self.ends_name(it.name, A, u)
                return r
            def two(j, k, budget):
                for u in self.ends_item(sep, A, j):
                    if u == FULL and k == FULL:
                        return self.wit_item(sep, A, j, FULL, budget)
                    if u != FULL and k in self.ends_name(it.name, A, u):
                        w = self.wit_name(it.name, A, u, k, budget)
                        if w is not None:
                            return self.wit_item(sep, A, j, u, budget) + w
                return None
            for m in self.ends_name(it.name, A, s):
                w = self.wit_name(it.name, A, s, m, budget)
                if w is None:
                    continue
                if m == t:
                    return w
                if m != FULL:
                    w2 = self.wit_steps(g, two, m, t, budget)
                    if w2 is not None:
                        return w + w2
            return None
        return self.wit_name(it.name, A, s, t, budget)

    def wit_name(self, name, A, s, t, budget):
        if budget <= 0:
            return None
        budget -= 1
        key = ("name", name, s, t, budget)
        if key in self.wit_memo:
            return self.wit_memo[key]
        self.wit_memo[key] = None
        w = self.wit_name1(name, A, s, t, budget)
        self.wit_memo[key] = w
        return w

    def wit_name1(self, name, A, s, t, budget):
        ext = self.externs.get(name)
        if name in self.rules or ext.alts is not None:
            alts = self.rules[name].alts if name in self.rules else ext.alts
            for alt in alts:
                ends = self.ends_seq(alt, 0, A, s)
                for u in (t, Ret(t)) if t != FULL else (t,):
                    if u in ends:
                        w = self.wit_seq(alt, 0, A, s, u, budget)
                        if w is not None:
                            return w
            return None
        # A function written by hand that is not described
        first = self.all_tokens() if ext.first is None else \
            frozenset().union(*[self.tokset(x) for x in ext.first])
        def one(j, k, budget, first=first):
            for label, u in A.transitions(j):
                if label & first and (FULL if A.accepting(u) else u) == k:
                    return [self.token_of(label & first)]
            return None
        if ext.single:
            return one(s, t, budget)
        def any_tokens(j, k, budget):
            return one(j, k, budget, self.all_tokens())
        for label, u in A.transitions(s):
            u = FULL if A.accepting(u) else u
            if label & first:
                w = [self.token_of(label & first)]
                if u == t:
                    return w
                if u != FULL:
                    w2 = self.wit_steps(lambda j: self.step(A, j,
                        self.all_tokens()) if j != FULL else (), any_tokens,
                        u, t, budget)
                    if w2 is not None:
                        return w + w2
        return None

    def spell(self, tokens):
        """Tokens as they could be written"""
        alias = {t: a for a, t in self.tokens.alias.items()}
        names = {"TK_NAME": "a", "TK_INTEGER": "1", "TK_REAL": "1.0",
            "TK_STRING": "'s'", "TK_NEWLINE": "\\n", "TK_LABEL": "10",
            "TK_DEF_OP": ".op.", "END_OF_FILE": "<end>"}
        out = []
        for t in tokens:
            t = t.split("{")[0]
            if t in names:
                out.append(names[t])
            elif t in alias:
                out.append(alias[t])
            elif t.startswith("KW_"):
                out.append(t[3:].lower())
            else:
                out.append(t)
        return " ".join(out)

    def witness(self, alt, A, cont):
        """Tokens of `alt` that the automaton accepts; "..." if what follows
        the alternative is needed"""
        js = self.ends_seq(alt, 0, A, A.start)
        # The rules nested at most `budget` deep, for a short witness
        for budget in (3, 6, 12, 24, 48):
            self.wit_memo = {}
            if FULL in js:
                w = self.wit_seq(alt, 0, A, A.start, FULL, budget)
                if w is not None:
                    return w
                continue
            for j in sorted(js - {FULL}, key=str):
                if cont(A, {j}):
                    w = self.wit_seq(alt, 0, A, A.start, j, budget)
                    if w is not None:
                        return w + ["..."]
        return None

    def own_test(self, alt, n):
        """Is the predicate `alt[n]` `&rule` right before a call of that
        rule? It is the test of the rule, which every input of the rule
        passes (its choices are checked where it is defined)."""
        p = alt[n]
        if p.name not in self.rules:
            return False
        for it in alt[n+1:]:
            if isinstance(it, Mark):
                continue
            return isinstance(it, Call) and it.name == p.name \
                and not it.suffix
        return False

    def complete(self, seqs, alt, others, cont, where, line, what):
        """Does every input that `alt` (followed by `cont`) can take pass
        its test, or the test of another alternative of the choice
        (`others`: their alternatives and token sequences)? Only the
        predicates can make it fail."""
        if not any(isinstance(it, Pred) and not it.neg
                and not self.own_test(alt, n) for n, it in enumerate(alt)
                if self.has_preds(alt)):
            return
        # A negative pattern says which tokens the alternative leaves to the
        # other choices
        tests = [self.test_automaton(x, alt, False, "accept") for x in seqs]
        for a, xs in others:
            tests += [self.test_automaton(x, a, True, "accept") for x in xs]
        C = complement(self.new_key(), tests)
        def test():
            js = self.ends_seq(alt, 0, C, C.start)
            return FULL in js or cont(C, js - {FULL})
        if C.start is not None and self.query(test):
            w = self.query(lambda: self.witness(alt, C, cont))
            self.conflicts.append("%s (line %d): %s can take tokens that its "
                "test rejects: %s" % (where, line, what,
                self.spell(w) if w else "?"))

    def note(self, kind, c, where, line, what):
        self.count[kind or "tokens"] += 1
        if kind in ("order", "name", "hand", "preferred", "keyword"):
            msg = "%s (line %d): %s or %s: %s" % (where, line, what, c[0],
                c[1])
            if kind == "name":
                self.conflicts.append(msg + " (a name of the first takes a "
                    "keyword of the second)")
            elif kind == "order":
                self.conflicts.append(msg)
            else:
                self.listed.append("%s, by %s" % (msg, kind))
        elif kind in ("predicate", "ordered"):
            self.listed.append("%s (line %d): %s, by %s"
                % (where, line, what, kind))

    def check_choice(self, alts, cont, exit, where, line):
        """The alternatives `alts`, in order; `cont(A, states)`: can what
        follows the choice take tokens that A accepts; `exit`: the same if
        none of them is taken (None if one has to be)"""
        decisions = self.tests(alts, where, line)
        for n, (alt, (seqs, preds)) in enumerate(zip(alts, decisions)):
            named = []
            if self.condition(seqs, preds) is not None:
                for m, a in enumerate(alts[n+1:]):
                    def test(A, a=a):
                        # Only tokens that its own predicates allow
                        A = self.constrained(A, a)
                        js = self.ends_seq(a, 0, A, A.start)
                        return FULL in js or cont(A, js - {FULL})
                    named.append(("alternative %d" % (n + m + 2), test))
            if exit is not None:
                first = self.null_start(alt)
                if first is None:
                    named.append(("what follows",
                        lambda A: exit(A, {A.start})))
                else:
                    # If the rule that the alternative starts with is null,
                    # so is the alternative: what follows is compared with
                    # the test of that rule too
                    def after(A, first=first):
                        key = ("null_start", A.key, first)
                        P = self.start_automata.get(key)
                        if P is None:
                            P = self.start_automata[key] = product(
                                self.new_key(), [A, shifted(self.new_key(),
                                self.start_automaton(first[0], "accept", None),
                                first[1])])
                        return exit(P, {P.start})
                    named.append(("what follows", after))
            kind, c = self.classify(seqs, alt, named) if named \
                else (None, None)
            if getattr(alt, "prefer", False) and kind != "preferred":
                error(alt_line(alt, line), "%s: alternative %d has %%prefer, "
                    "but no later choice can take what it takes" % (where,
                    n + 1))
            what = "alternative %d" % (n + 1)
            self.note(kind, c, where, alt_line(alt, line), what)
            if self.condition(seqs, preds) is not None:
                others = [(alts[m], decisions[m][0]) for m in range(len(alts))
                    if m != n]
                self.complete(seqs, alt, others, cont, where,
                    alt_line(alt, line), what)

    def check_items(self, items, path, owner, where):
        for n, it in enumerate(items):
            if isinstance(it, Result):
                break
            rest = [(items, n + 1)] + path
            after = lambda A, js, rest=rest: self.cont_full(owner, rest, A,
                js)
            named = [("what follows", lambda A: after(A, {A.start}))]
            if isinstance(it, Tok) and it.optional:
                kind, c = self.classify({(it.name,)}, [], named)
                self.note(kind, c, where, it.line, it.name)
            elif isinstance(it, Call) and it.suffix == "%":
                kind, c = self.classify({(it.sep,)}, [], named)
                self.note(kind, c, where, it.line, "%s %% %s" % (it.name,
                    it.sep))
            elif isinstance(it, Call) and it.suffix == "?" \
                    and it.name in self.externs \
                    and self.externs[it.name].first is not None:
                seqs = {(t, END) for t in self.externs[it.name].first}
                kind, c = self.classify(seqs, [], named)
                self.note(kind, c, where, it.line, it.name + "?")
            elif isinstance(it, Group):
                inner = [(items, n if it.suffix == "*" else n + 1)] + path
                cont = lambda A, js, inner=inner: self.cont_full(owner, inner,
                    A, js)
                if it.ordered:
                    self.note("ordered", None, where, it.line, "( A / B )")
                else:
                    self.check_choice(it.alts, cont, after if it.suffix
                        else None, where + ", group", it.line)
                for alt in it.alts:
                    self.check_items(alt, inner, owner, where)

    def check_grammar(self):
        """Classifies every choice of the parser; returns the choices that
        only the order of the alternatives decides"""
        import collections
        self.precise = True
        ALL_TOKENS[0] = self.all_tokens()
        self.first_fix, self.first1_sets, self.toksets = {}, {}, {}
        self.look_cache = {}
        self.mode = ""
        self.keys = 0
        self.mval, self.final = {}, set()
        self.count = collections.Counter()
        self.conflicts, self.listed = [], []
        self.negations, self.start_automata = {}, {}
        self.site_preds = {}
        self.sites = {name: [] for name in list(self.rules)
            + list(self.externs)}
        self.sep_tails = {}
        for name, alts in self.bodies():
            for alt in alts:
                self.find_sites(alt, [], name, None)
        for name, alts in list(self.bodies()):
            if name in self.rules:
                r = self.rules[name]
                where = "rule %s" % name
                cont = lambda A, js, name=name: any(self.follows(name, A, j)
                    for j in unret(js))
                exit = (lambda A, js, name=name: any(self.follows(name, A, j,
                    "exit") for j in js)) if r.nullable else None
                self.check_choice(alts, cont, exit, where, r.line)
            elif self.externs[name].generated:
                where = "operators %s" % name
            else:
                # The choices of a function written by hand
                continue
            for alt in alts:
                self.check_items(alt, [], name, where)
        self.precise = False
        return self.conflicts

    # ------------------------------------------------------------------
    # Conditions

    def trie(self, seqs):
        root = {}
        for t in seqs:
            cur = root
            for e in t:
                if e == END:
                    break
                cur = cur.setdefault(e, {})
            # Anything can follow the tokens of the sequence
            cur[END] = {}
        return root

    # ------------------------------------------------------------------
    # Lookaheads

    def look_test(self, e):
        return self.test(e, 0).replace("K[i]", "K[j]")

    def look_first(self, item, line):
        """The condition on K[j] with which the item starts"""
        kind, value, _ = item
        if kind == "tok":
            return "K[j] != END_OF_FILE" if value == "_" \
                else self.look_test(value)
        if kind == "not":
            return "!(%s)" % " || ".join(
                [self.look_test(t) for t in value] + ["K[j] == END_OF_FILE"])
        if kind == "nested":
            if self.nested is None:
                error(line, "NESTED needs a %nested declaration")
            return self.any_of([self.look_test(t) for t in self.nested[0]])
        return self.any_of([self.look_first_seq(alt, line) for alt in value])

    def any_of(self, conds):
        # No parentheses around a single comparison: Clang warns about them
        return conds[0] if len(conds) == 1 else "(%s)" % " || ".join(conds)

    def look_first_seq(self, seq, line):
        if not seq or seq[0][2]:
            error(line, "a repetition, an option or an alternative of a "
                "lookahead has to start with a token that is always there")
        return self.look_first(seq[0], line)

    def gen_look_seq(self, seq, ind, line):
        for item in seq:
            kind, value, suffix = item
            if suffix:
                self.emit(ind, "%s (%s) {" % ("while" if suffix == "*"
                    else "if", self.look_first(item, line)))
                self.gen_look_item(item, ind + 1, line, True)
                self.emit(ind, "}")
            else:
                self.gen_look_item(item, ind, line, False)

    def gen_look_item(self, item, ind, line, checked):
        kind, value, _ = item
        if kind in ("tok", "not"):
            if not checked:
                self.emit(ind, "if (!(%s)) return false;"
                    % self.look_first(item, line))
            self.emit(ind, "j++;")
        elif kind == "nested":
            if not checked:
                self.emit(ind, "if (!(%s)) return false;"
                    % self.look_first(item, line))
            opens, closes, stops = self.nested
            self.emit(ind, "for (int depth = 0;;) {")
            self.emit(ind + 1, "int t = K[j];")
            self.emit(ind + 1, "if (%s) {" % " || ".join(
                "t == %s" % t for t in opens))
            self.emit(ind + 2, "depth++;")
            self.emit(ind + 1, "} else if (%s) {" % " || ".join(
                "t == %s" % t for t in closes))
            self.emit(ind + 2, "depth--;")
            self.emit(ind + 1, "} else if (%s) {" % " || ".join(
                "t == %s" % t for t in stops))
            self.emit(ind + 2, "return false;")
            self.emit(ind + 1, "}")
            self.emit(ind + 1, "j++;")
            self.emit(ind + 1, "if (depth == 0) break;")
            self.emit(ind, "}")
        elif len(value) == 1:
            self.gen_look_seq(value[0], ind, line)
        else:
            for n, alt in enumerate(value):
                self.emit(ind, "%sif (%s) {" % ("} else " if n else "",
                    self.look_first_seq(alt, line)))
                self.emit(ind + 1, "j++;") if alt[0][0] in ("tok", "not") \
                    else self.gen_look_item(alt[0], ind + 1, line, True)
                self.gen_look_seq(alt[1:], ind + 1, line)
            self.emit(ind, "} else {")
            self.emit(ind + 1, "return false;")
            self.emit(ind, "}")

    def gen_lookahead(self, la):
        self.emit(1, "bool %s(size_t o = 0) const {" % la.name)
        self.emit(2, "size_t j = i + o;")
        self.gen_look_item(("group", la.alts, ""), 2, la.line, False)
        self.emit(2, "(void)j;")
        self.emit(2, "return true;")
        self.emit(1, "}")
        self.emit(0, "")

    def index(self, pos):
        """The index of the token at `pos` from the position `self.base`
        (a number, or the name of a parameter) after `i`"""
        b = self.base
        if isinstance(b, int):
            return "i" if b + pos == 0 else "i+%d" % (b + pos)
        return "i+%s" % b if pos == 0 else "i+%s+%d" % (b, pos)

    def offset(self, pos):
        """The position `pos` from `self.base`, as an argument"""
        b = self.base
        if isinstance(b, int):
            return "" if b + pos == 0 else str(b + pos)
        return b if pos == 0 else "%s+%d" % (b, pos)

    def test(self, e, pos):
        j = self.index(pos)
        k = "K[%s]" % j
        if e == "NAME":
            return "is_name(%s)" % k
        if e == "SEP":
            return "is_sep(%s)" % k
        if "{" in e:
            t, cond = e[:-1].split("{", 1)
            return "(%s == %s && %s)" % (k, t, cond.replace("$", "V[%s]" % j))
        return "%s == %s" % (k, e)

    def trie_cond(self, node, pos):
        """The C++ condition for a trie of token sequences; None if it is
        always true"""
        if END in node or not node:
            return None
        groups = {}
        # Sorted, so that the output does not depend on the order of sets
        for e, sub in sorted(node.items()):
            c = self.trie_cond(sub, pos + 1)
            groups.setdefault(c, []).append(e)
        parts = []
        for c, elems in groups.items():
            if "_" in elems:
                if c is None:
                    return None
                parts.append(c)
                continue
            elems = [e for e in elems if not ("NAME" in elems
                and e != "NAME" and self.tokens.is_name(e))]
            tests = [self.test(e, pos) for e in sorted(elems)]
            t = tests[0] if len(tests) == 1 else "(" + " || ".join(tests) + ")"
            parts.append(t if c is None else "(%s && %s)" % (t, c))
        if len(parts) == 1:
            return parts[0]
        return "(" + " || ".join(parts) + ")"

    def pattern_cond(self, pattern):
        alts = []
        for alt in pattern:
            tests = [self.test(e, n) for n, e in enumerate(alt) if e != "_"]
            alts.append(" && ".join(tests) if tests else "true")
        if len(alts) == 1:
            return alts[0]
        return " || ".join("(%s)" % a for a in alts)

    def pred_cond(self, p, pos=0):
        """The condition of the predicate `p` at the position `pos`"""
        base = self.base
        if pos:
            self.base = base + pos if isinstance(base, int) else \
                "%s+%d" % (base, pos)
        try:
            return self.pred_cond1(p)
        finally:
            self.base = base

    def pred_cond1(self, p):
        if p.name in self.rules:
            # The test of the rule, which has to be `rule NAME?`
            self.starts.add(p.name)
            c = "starts_%s(%s)" % (p.name, self.offset(0) or "0")
            return "!" + c if p.neg else c
        if p.name:
            c = "%s(%s)" % (p.name, self.offset(0))
            return "!" + c if p.neg else c
        c = self.pattern_cond(p.pattern)
        if p.neg:
            return "!(%s)" % c
        # No parentheses around a single comparison: Clang warns about them
        return "(%s)" % c if ("&&" in c or "||" in c) else c

    def condition(self, seqs, preds):
        parts = []
        c = self.trie_cond(self.trie(seqs), 0)
        if c is not None:
            parts.append(c)
        parts += [self.pred_cond(p, pos) for p, pos in preds]
        if not parts:
            return None
        return " && ".join(parts)

    # ------------------------------------------------------------------
    # Captures

    def list_type(self, t):
        if t == "ast_t*":
            return "Vec<ast_t*>", False
        if t.endswith("*"):
            return "Vec<%s>" % t[:-1].strip(), True
        return "Vec<%s>" % t, False

    def captures(self, items, caps):
        for it in items:
            if isinstance(it, Tok) and it.cap:
                self.add_capture(caps, it.cap,
                    "bool" if it.optional else "size_t", it)
            elif isinstance(it, Call) and it.cap:
                t = self.call_type(it.name)
                if it.suffix in ("*", "%", "+"):
                    t = self.list_type(t)[0]
                self.add_capture(caps, it.cap, t, it)
            elif isinstance(it, Group):
                if it.cap and it.suffix == "*":
                    self.add_capture(caps, it.cap, self.group_list_type(it),
                        it)
                    continue
                if it.cap:
                    self.add_capture(caps, it.cap, "bool", it)
                for alt in it.alts:
                    self.captures(alt, caps)

    def group_call(self, alt, line):
        """The call of an alternative of `x=( A | B )*`"""
        rest = [it for it in alt if not isinstance(it, (Mark, Pred))]
        if len(rest) != 1 or not isinstance(rest[0], Call) or rest[0].suffix \
                or rest[0].cap:
            error(line, "an alternative of `x=( ... )*` is a call")
        return rest[0]

    def group_list_type(self, g):
        """The type of `x` in `x=( A | B )*`: the list of the values"""
        elem = None
        for alt in g.alts:
            t = self.call_type(self.group_call(alt, g.line).name)
            if t.startswith("Vec<"):
                t = t[4:-1].strip()
            if elem is not None and t != elem:
                error(g.line, "the alternatives of `%s=( ... )*` have the "
                    "types %s and %s" % (g.cap, elem, t))
            elem = t
        return "Vec<%s>" % elem

    def add_capture(self, caps, name, type, it):
        if name in caps and caps[name][0] != type:
            error(it.line, "`%s` has two types: %s and %s"
                % (name, caps[name][0], type))
        if name in caps and isinstance(it, Tok) \
                and caps[name][1] != it.name:
            caps[name] = (type, None)
        else:
            caps[name] = (type, it.name if isinstance(it, Tok) else None)

    # ------------------------------------------------------------------
    # Code generation

    def emit(self, indent, text):
        self.out.append("    " * indent + text)

    def values(self, expr, caps, line):
        """Replaces `$x` (the value of the token `x`) in an expression"""
        def value(m):
            name = m.group(1)
            if name not in caps or caps[name][1] is None:
                error(line, "`$%s` is not a token" % name)
            field = self.tokens.type[caps[name][1]]
            if field is None:
                error(line, "the token of `$%s` has no value" % name)
            return "V[%s].%s" % (name, field)
        return re.sub(r"\$(\w+)", value, expr)

    def expand(self, expr, caps, line, indent):
        """Replaces `$x`, `@x`, `@$` and `@^` in an expression"""
        expr = self.values(expr, caps, line)
        if "@$" in expr:
            self.emit(indent, "l = span(_s);")
            expr = expr.replace("@$", "l")
        expr = expr.replace("@^", "lm")
        for name in set(re.findall(r"@(\w+)", expr)):
            if name not in caps or caps[name][0] != "size_t":
                error(line, "`@%s` is not a token" % name)
            self.emit(indent, "Location l_%s = Lc[%s];" % (name, name))
        expr = re.sub(r"@(\w+)", r"l_\1", expr)
        return expr

    def hook(self, r):
        """The call of the `else:` function of a rule; `@` is the token at
        which the rule starts"""
        h = r.hook if "(" in r.hook else r.hook + "()"
        return re.sub(r"(\(|,\s*)@(?=\s*(,|\)))", r"\1_s", h)

    def call_expr(self, it):
        args = re.sub(r"(^|,\s*)@(?=\s*(,|$))", r"\1_s", it.args)
        if "$" in args:
            args = self.values(args, self.caps, it.line)
        return "%s(%s)" % (it.name, args)

    def gen_seq(self, items, indent, known_first, r, caps):
        first = True
        returned = False
        self.caps = caps
        # Still among the tokens and predicates that the test of the
        # alternative has checked
        leading = known_first
        for n, it in enumerate(items):
            if not isinstance(it, (Mark, Pred)) and not (isinstance(it, Tok)
                    and not it.optional):
                leading = False
            if isinstance(it, Result):
                expr = self.expand(it.expr, caps, it.line, indent)
                if r.type == "void":
                    self.emit(indent, "%s;" % expr)
                    self.emit(indent, "return;")
                else:
                    self.emit(indent, "return %s;" % expr)
                returned = True
                break
            if isinstance(it, Mark):
                self.emit(indent, "lm = span(_s);")
                continue
            if isinstance(it, Pred):
                # The test has checked the predicates that it has in full;
                # a token pattern only as far as its depth
                tested = leading and not (it.pattern and not it.neg
                    and not has_value(it))
                if not first and not tested:
                    self.emit(indent, "if (!(%s)) unsup(%d);"
                        % (self.pred_cond(it), it.line))
                continue
            if isinstance(it, Tok):
                if it.optional:
                    if it.cap:
                        self.emit(indent, "%s = accept(%s);" % (it.cap, it.name))
                    else:
                        self.emit(indent, "accept(%s);" % it.name)
                else:
                    if it.cap:
                        self.emit(indent, "%s = i;" % it.cap)
                    if first and known_first:
                        self.emit(indent, "i++;")
                    else:
                        self.emit(indent, "expect_(%s, %d);" % (it.name, it.line))
            elif isinstance(it, Call):
                if n == len(items) - 1 and not it.cap and not it.suffix \
                        and r.type != "void":
                    if r.hook and it.name in self.rules \
                            and self.rules[it.name].nullable:
                        self.emit(indent, "{")
                        self.emit(indent + 1, "auto _r = %s;"
                            % self.call_expr(it))
                        self.emit(indent + 1, "if (!_r) return %s;"
                            % self.hook(r))
                        self.emit(indent + 1, "return _r;")
                        self.emit(indent, "}")
                    else:
                        self.emit(indent, "return %s;" % self.call_expr(it))
                    returned = True
                    break
                self.gen_call(it, indent, r)
                callee = self.rules.get(it.name)
                if callee is not None and callee.resume and it.cap \
                        and not it.suffix:
                    # Error recovery: after `resume`, more of the list, and
                    # the rest again
                    self.emit(indent, "for (;;) {")
                    self.emit(indent + 1, "try {")
                    returned = self.gen_seq(items[n+1:], indent + 2, False,
                        r, caps)
                    self.emit(indent + 1, "} catch (const LLUnsupported &) {")
                    resume = callee.resume if "(" in callee.resume \
                        else callee.resume + "()"
                    self.emit(indent + 2, "if (!(%s)) throw;" % resume)
                    self.emit(indent + 2, "auto _v = %s;" % self.call_expr(it))
                    self.emit(indent + 2, "for (size_t _k = 0; _k < _v.size(); "
                        "_k++) %s.push_back(m_a, _v[_k]);" % it.cap)
                    self.emit(indent + 2, "continue;")
                    self.emit(indent + 1, "}")
                    self.emit(indent + 1, "break;")
                    self.emit(indent, "}")
                    break
            elif isinstance(it, Group):
                self.gen_group(it, indent, r, caps)
            first = False
        return returned

    def gen_call(self, it, indent, r=None):
        call = self.call_expr(it)
        if it.suffix == "?":
            ext = self.externs.get(it.name)
            if it.name in self.rules:
                if not self.rules[it.name].nullable:
                    error(it.line, "`%s?` needs `rule %s?`" % (it.name, it.name))
                cond = None
            elif ext.first is not None:
                cond = self.condition({(t, END) for t in ext.first}, [])
            else:
                cond = None
            pre = "%s = " % it.cap if it.cap else ""
            if cond:
                self.emit(indent, "if (%s) %s%s;" % (cond, pre, call))
            else:
                self.emit(indent, "%s%s;" % (pre, call))
        elif it.suffix in ("*", "%", "+"):
            deref = self.list_type(self.call_type(it.name))[1]
            v = it.cap or "_v"
            if not it.cap:
                # The values are not kept
                if it.suffix != "*" or it.name not in self.rules \
                        or not self.rules[it.name].nullable:
                    error(it.line, "a list needs a name: `x=%s%s`"
                        % (it.name, it.suffix))
                self.emit(indent, "while (%s) {}" % call)
                return
            self.emit(indent, "list_new(m_a, %s);" % v)
            elem = "*_e" if deref else "_e"
            if it.suffix == "%":
                self.emit(indent, "do {")
                self.emit(indent + 1, "auto _e = %s;" % call)
                self.emit(indent + 1, "%s.push_back(m_a, %s);" % (v, elem))
                self.emit(indent, "} while (accept(%s));" % it.sep)
            else:
                if it.name in self.rules and not self.rules[it.name].nullable:
                    error(it.line, "`%s%s` needs `rule %s?`" % (it.name,
                        it.suffix, it.name))
                if it.suffix == "+":
                    self.emit(indent, "{")
                    self.emit(indent + 1, "auto _e = %s;" % call)
                    self.emit(indent + 1, "if (!_e) unsup(%d);" % it.line)
                    self.emit(indent + 1, "%s.push_back(m_a, %s);" % (v, elem))
                    self.emit(indent, "}")
                self.emit(indent, "for (;;) {")
                self.emit(indent + 1, "auto _e = %s;" % call)
                self.emit(indent + 1, "if (!_e) break;")
                self.emit(indent + 1, "%s.push_back(m_a, %s);" % (v, elem))
                self.emit(indent, "}")
        elif it.required or it.propagate:
            v = it.cap or "_r"
            self.emit(indent, "%s%s = %s;" % ("" if it.cap else "auto ", v,
                call))
            if it.required:
                self.emit(indent, "if (!%s) unsup(%d);" % (v, it.line))
            else:
                self.emit(indent, "if (!%s) return %s;" % (v, self.hook(r)
                    if r.hook else "{}"))
        elif it.cap:
            self.emit(indent, "%s = %s;" % (it.cap, call))
        else:
            self.emit(indent, call + ";")

    def single_token(self, seqs, items):
        """True if the alternative starts with one given token, which the
        condition has checked"""
        for it in items:
            if isinstance(it, (Pred, Mark)):
                continue
            return isinstance(it, Tok) and not it.optional
        return False

    def gen_group(self, g, indent, r, caps):
        where = "rule %s, group" % r.name
        decisions = self.decide(g.alts, where, g.line)
        conds = [self.condition(s, p) for s, p in decisions]
        if g.cap and not g.suffix:
            error(g.line, "`%s=( ... )` without `?` or `*` is always true"
                % g.cap)
        if g.ordered:
            self.gen_ordered(g, indent, r, caps)
            return
        if g.suffix == "*" and g.cap:
            self.gen_list_group(g, decisions, conds, indent)
            return
        if g.suffix == "*" and (g.recover or g.otherwise):
            error(g.line, "`recover:` and `else:` need `x=( ... )*`")
        if g.suffix == "*":
            if len(g.alts) == 1:
                if conds[0] is None:
                    error(g.line, "a repeated group needs a condition")
                self.emit(indent, "while (%s) {" % conds[0])
                if g.cap:
                    self.emit(indent + 1, "%s = true;" % g.cap)
                self.gen_seq(g.alts[0], indent + 1,
                    self.single_token(decisions[0][0], g.alts[0]), r, caps)
                self.emit(indent, "}")
                return
            self.emit(indent, "for (;;) {")
            self.gen_chain(g.alts, decisions, conds, indent + 1, "break;", r,
                caps, g.line, g.cap)
            self.emit(indent, "}")
        elif g.suffix == "?":
            self.gen_chain(g.alts, decisions, conds, indent, None, r, caps,
                g.line, g.cap)
        else:
            self.gen_chain(g.alts, decisions, conds, indent,
                "unsup(%d);" % g.line, r, caps, g.line)

    def gen_ordered(self, g, indent, r, caps):
        """`( A / B )`: A; if it does not parse, B from the same token"""
        a, b = g.alts
        self.emit(indent, "{")
        k = indent + 1
        self.emit(k, "size_t _b = i, _f = SIZE_MAX, _t = try_start;")
        self.emit(k, "try_start = i;")
        self.emit(k, "try {")
        rest = [it for it in a if not isinstance(it, (Mark, Pred))]
        if len(rest) == 1 and isinstance(rest[0], Call) and not rest[0].cap \
                and not rest[0].suffix and rest[0].name in self.rules \
                and self.rules[rest[0].name].nullable:
            # A null value is a failure too
            self.emit(k + 1, "auto _r = %s;" % self.call_expr(rest[0]))
            self.emit(k + 1, "if (_r) {")
            self.emit(k + 2, "try_start = _t;")
            self.emit(k + 2, "return _r;")
            self.emit(k + 1, "}")
        else:
            mark = len(self.out)
            if not self.gen_seq(a, k + 1, False, r, caps):
                error(g.line, "the first alternative of `( A / B )` has to "
                    "return the value")
            # Before each `return` of A: the choice is over
            for j in range(mark, len(self.out)):
                line = self.out[j]
                if line.lstrip().startswith("return "):
                    pad = line[:len(line) - len(line.lstrip())]
                    self.out[j] = pad + "try_start = _t;\n" + line
        self.emit(k, "} catch (const LLUnsupported &) {")
        self.emit(k + 1, "_f = i;")
        self.emit(k, "}")
        self.emit(k, "try_start = _t;")
        self.emit(k, "i = _b;")
        self.emit(k, "try {")
        if not self.gen_seq(b, k + 1, False, r, caps):
            error(g.line, "the second alternative of `( A / B )` has to "
                "return the value")
        self.emit(k, "} catch (const LLUnsupported &) {")
        self.emit(k + 1, "if (_f != SIZE_MAX && i < _f) i = _f;")
        self.emit(k + 1, "throw;")
        self.emit(k, "}")
        self.emit(indent, "}")

    def gen_list_group(self, g, decisions, conds, indent):
        """`x=( A | B )*`, with `recover:` and `else:`"""
        def end(k):
            if g.otherwise:
                self.emit(k, "%s;" % g.otherwise)
            self.emit(k, "break;")
        self.emit(indent, "list_new(m_a, %s);" % g.cap)
        self.emit(indent, "for (;;) {")
        k = indent + 1
        if g.recover:
            self.emit(k, "try {")
            k += 1
        last = self.group_call(g.alts[-1], g.line)
        if last.name in self.rules and self.rules[last.name].nullable \
                and not self.rules[last.name].hook \
                and not any(isinstance(it, Pred) for it in g.alts[-1]):
            # The last alternative tests itself: it is null if it does not
            # start
            conds = conds[:-1] + [None]
        for n, (alt, cond) in enumerate(zip(g.alts, conds)):
            call = self.group_call(alt, g.line)
            if cond is None:
                if n != len(g.alts) - 1:
                    error(g.line, "alternative %d can never be taken" % (n + 2))
                self.emit(k, "{" if n == 0 else "} else {")
            else:
                self.emit(k, "%s (%s) {" % ("if" if n == 0 else "} else if",
                    cond))
            self.emit(k + 1, "auto _e = %s;" % self.call_expr(call))
            t = self.call_type(call.name)
            if t.startswith("Vec<"):
                self.emit(k + 1, "for (size_t _k = 0; _k < _e.size(); _k++) "
                    "%s.push_back(m_a, _e[_k]);" % g.cap)
            else:
                if call.name in self.rules and self.rules[call.name].nullable:
                    self.emit(k + 1, "if (!_e) {")
                    end(k + 2)
                    self.emit(k + 1, "}")
                self.emit(k + 1, "%s.push_back(m_a, _e);" % g.cap)
        if conds[-1] is not None:
            self.emit(k, "} else {")
            end(k + 1)
        self.emit(k, "}")
        if g.recover:
            self.emit(indent + 1, "} catch (const LLUnsupported &) {")
            self.emit(indent + 2, "if (!(%s)) throw;" % g.recover)
            self.emit(indent + 1, "}")
        self.emit(indent, "}")

    def gen_chain(self, alts, decisions, conds, indent, otherwise, r, caps,
            line, flag=None):
        closed = False
        for n, (alt, cond) in enumerate(zip(alts, conds)):
            if cond is None:
                if n != len(alts) - 1:
                    error(line, "alternative %d can never be taken (rule %s)"
                        % (n + 2, r.name))
                if n == 0:
                    self.emit(indent, "{")
                else:
                    self.emit(indent, "} else {")
                if flag:
                    self.emit(indent + 1, "%s = true;" % flag)
                self.gen_seq(alt, indent + 1, False, r, caps)
                closed = True
                break
            self.emit(indent, "%s (%s) {" % ("if" if n == 0 else "} else if",
                cond))
            if flag:
                self.emit(indent + 1, "%s = true;" % flag)
            self.gen_seq(alt, indent + 1,
                self.single_token(decisions[n][0], alt), r, caps)
        if not closed and otherwise:
            self.emit(indent, "} else {")
            self.emit(indent + 1, otherwise)
        self.emit(indent, "}")

    def declare(self, caps, indent):
        for name, (type, _) in caps.items():
            if type.startswith("Vec<"):
                self.emit(indent, "%s %s;" % (type, name))
                self.emit(indent, "%s.from_pointer_n(nullptr, 0);" % name)
            else:
                self.emit(indent, "%s %s{};" % (type, name))
            self.emit(indent, "(void)%s;" % name)

    def gen_rule(self, r):
        params = r.params.strip()
        self.emit(1, "%s %s(%s) {" % (r.type, r.name, params))
        if re.search(r"\bsize_t s\b", params):
            self.emit(2, "size_t _s = s;")
        else:
            self.emit(2, "size_t _s = i;")
        self.emit(2, "(void)_s;")
        self.emit(2, "Location l, lm;")
        self.emit(2, "(void)l; (void)lm;")
        none = ("return %s;" % self.hook(r) if r.hook else "return {};") \
            if r.nullable else "unsup(%d);" % r.line
        decisions = self.decide(r.alts, "rule %s" % r.name, r.line)
        conds = [self.condition(s, p) for s, p in decisions]
        all_caps = []
        for alt in r.alts:
            caps = {}
            self.captures(alt, caps)
            all_caps.append(caps)
        if len(r.alts) == 1 and not r.nullable:
            self.declare(all_caps[0], 2)
            returned = self.gen_seq(r.alts[0], 2, False, r, all_caps[0])
            if not returned and r.type != "void":
                self.emit(2, "unsup(%d);" % r.line)
        elif len(r.alts) <= 4:
            # if / else if chain; each alternative in its own block
            closed = False
            for n, alt in enumerate(r.alts):
                cond = conds[n]
                if cond is None:
                    if n != len(r.alts) - 1:
                        error(r.line, "alternative %d of rule %s can never "
                            "be taken" % (n + 2, r.name))
                    self.emit(2, "{" if n == 0 else "} else {")
                    closed = True
                else:
                    self.emit(2, "%s (%s) {" % ("if" if n == 0
                        else "} else if", cond))
                self.declare(all_caps[n], 3)
                returned = self.gen_seq(alt, 3, cond is not None
                    and self.single_token(decisions[n][0], alt), r,
                    all_caps[n])
                if not returned:
                    if r.type != "void":
                        self.emit(3, "unsup(%d);" % r.line)
                    else:
                        self.emit(3, "return;")
            if not closed:
                self.emit(2, "} else {")
                self.emit(3, none)
            self.emit(2, "}")
        else:
            self.gen_switch(r, decisions, all_caps, none)
        self.emit(1, "}")
        self.emit(0, "")

    def gen_switch(self, r, decisions, all_caps, none):
        """A switch on the current token that jumps to the first alternative
        (in the order of the grammar) which can start with the next tokens
        and whose predicates hold"""
        tries = [self.trie(s) for s, p in decisions]
        tokens = sorted(set(e for t in tries for e in t
            if e not in (END, "_", "NAME", "SEP")) | (SEP_TOKENS
            if any("SEP" in t for t in tries) else set()))
        used = set()

        def jumps(tok):
            lines = []
            for n, (t, (seqs, preds)) in enumerate(zip(tries, decisions)):
                subs = []
                always = False
                extra = None
                for e, sub in t.items():
                    if e in (END, "_"):
                        if e == END:
                            always = True
                        subs.append(sub)
                    elif tok is None:
                        if e == "NAME":
                            extra = "is_name(K[i])"
                            subs.append(sub)
                    elif e == tok or (e == "NAME" and self.tokens.is_name(tok)) \
                            or (e == "SEP" and tok in SEP_TOKENS):
                        subs.append(sub)
                if not subs:
                    continue
                parts = []
                if extra and not always:
                    parts.append(extra)
                if not always:
                    cs = [self.trie_cond(s, 1) for s in subs]
                    if None not in cs:
                        cs = list(dict.fromkeys(cs))
                        parts.append(cs[0] if len(cs) == 1
                            else "(" + " || ".join(cs) + ")")
                parts += [self.pred_cond(p, pos) for p, pos in preds]
                used.add(n)
                if parts:
                    lines.append("if (%s) goto _alt%d;"
                        % (" && ".join(parts), n))
                else:
                    lines.append("goto _alt%d;" % n)
                    return lines, True
            return lines, False

        cases = {}
        for t in tokens:
            lines, final = jumps(t)
            cases.setdefault((tuple(lines), final), []).append(t)
        self.emit(2, "switch (K[i]) {")
        for (lines, final), toks in cases.items():
            for k in range(0, len(toks), 4):
                self.emit(3, " ".join("case %s:" % t for t in toks[k:k+4]))
            for x in lines:
                self.emit(4, x)
            if not final:
                self.emit(4, "break;")
        lines, final = jumps(None)
        self.emit(3, "default:")
        for x in lines:
            self.emit(4, x)
        if not final:
            self.emit(4, "break;")
        self.emit(2, "}")
        self.emit(2, none)
        for n, alt in enumerate(r.alts):
            if n not in used:
                error(r.line, "alternative %d of rule %s can never be taken"
                    % (n + 1, r.name))
            self.emit(2, "_alt%d: {" % n)
            self.declare(all_caps[n], 3)
            t = tries[n]
            known = self.single_token(decisions[n][0], alt) \
                and not (set(t) & {END, "_", "NAME", "SEP"})
            returned = self.gen_seq(alt, 3, known, r, all_caps[n])
            if not returned:
                if r.type != "void":
                    self.emit(3, "unsup(%d);" % r.line)
                else:
                    self.emit(3, "return;")
            self.emit(2, "}")

    def gen_operators(self, name, operand, all_ops):
        ops = [op for op in all_ops if op[0] != "prefix"]
        prefix = [op for op in all_ops if op[0] == "prefix"]
        self.emit(1, "static int %s_precedence(int t) {" % name)
        self.emit(2, "switch (t) {")
        by_prec = {}
        for assoc, prec, tok, action in ops:
            by_prec.setdefault(prec, []).append(tok)
        for prec, toks in sorted(by_prec.items()):
            self.emit(3, " ".join("case %s:" % t for t in toks)
                + " return %d;" % prec)
        self.emit(3, "default: return 0;")
        self.emit(2, "}")
        self.emit(1, "}")
        self.emit(0, "")
        right = sorted(set(p for a, p, t, c in ops if a == "right"))
        self.emit(1, "ast_t* %s(int min_prec = 1) {" % name)
        self.emit(2, "size_t _s = i;")
        self.emit(2, "ast_t *x;")
        self.emit(2, "switch (K[i]) {")
        for assoc, prec, tok, action in prefix:
            action = action.replace("@$", "l").replace("$op",
                "V[_s].%s" % self.tokens.type[tok])
            self.emit(3, "case %s: {" % tok)
            self.emit(4, "i++;")
            self.emit(4, "x = %s(%d);" % (name, prec))
            self.emit(4, "Location l = span(_s);")
            self.emit(4, "x = %s;" % action)
            self.emit(4, "break;")
            self.emit(3, "}")
        self.emit(3, "default: x = %s();" % operand)
        self.emit(2, "}")
        self.emit(2, "for (;;) {")
        self.emit(3, "int t = K[i];")
        self.emit(3, "int prec = %s_precedence(t);" % name)
        self.emit(3, "if (prec == 0 || prec < min_prec) return x;")
        self.emit(3, "size_t op = i;")
        self.emit(3, "(void)op;")
        self.emit(3, "i++;")
        if right:
            test = " || ".join("prec == %d" % p for p in right)
            self.emit(3, "ast_t *y = %s((%s) ? prec : prec + 1);" % (name, test))
        else:
            self.emit(3, "ast_t *y = %s(prec + 1);" % name)
        self.emit(3, "Location l = span(_s);")
        self.emit(3, "switch (t) {")
        for assoc, prec, tok, action in ops:
            field = self.tokens.type[tok]
            action = action.replace("@$", "l")
            if "$op" in action:
                action = action.replace("$op", "V[op].%s" % field)
            self.emit(4, "case %s: x = %s; break;" % (tok, action))
        self.emit(4, "default: break;")
        self.emit(3, "}")
        self.emit(2, "}")
        self.emit(1, "}")
        self.emit(0, "")

    def generate(self, source):
        self.emit(0, "// Generated by llgen.py from %s; do not edit." % source)
        self.emit(0, "// Member functions of the parser, one per rule.")
        self.emit(0, "")
        self.emit(1, "// The token at which the first alternative of the innermost "
            "`( A / B )`")
        self.emit(1, "// started, if any")
        self.emit(1, "size_t try_start = SIZE_MAX;")
        self.emit(0, "")
        self.emit(1, "// A name: TK_NAME or a keyword that can be a name (%keyword)")
        self.emit(1, "static bool is_name(int t) {")
        self.emit(2, "switch (t) {")
        names = sorted(self.tokens.names)
        for k in range(0, len(names), 4):
            self.emit(3, " ".join("case %s:" % t for t in names[k:k+4]))
        self.emit(4, "return true;")
        self.emit(3, "default: return false;")
        self.emit(2, "}")
        self.emit(1, "}")
        self.emit(0, "")
        for la in self.lookaheads:
            self.gen_lookahead(la)
        for op in self.operators:
            self.gen_operators(*op)
        for r in self.rule_list:
            self.gen_rule(r)
        done = set()
        while self.starts - done:
            name = sorted(self.starts - done)[0]
            done.add(name)
            self.gen_starts(self.rules[name])
        return "\n".join(self.out) + "\n"

    def gen_starts(self, r):
        """`starts_NAME(o)`: does the rule start at the token `i+o`, by the
        test of the generated code? (the predicate `&NAME`)"""
        if not r.nullable:
            error(r.line, "`&%s` needs `rule %s?`" % (r.name, r.name))
        self.base = "o"
        conds = []
        for alt, (seqs, preds) in zip(r.alts, self.decide(r.alts,
                "rule %s" % r.name, r.line)):
            c = self.condition(seqs, preds)
            first = self.null_start(alt)
            if first is not None:
                # Null if the rule that it starts with is
                self.starts.add(first[0])
                c2 = "starts_%s(%s)" % (first[0], self.offset(first[1]) or "0")
                c = c2 if c is None else "%s && %s" % (c, c2)
            conds.append(c)
        self.base = 0
        if None in conds:
            error(r.line, "`&%s`: the rule can start with any token" % r.name)
        self.emit(1, "bool starts_%s(size_t o) const {" % r.name)
        self.emit(2, "return %s;" % "\n            || ".join(
            "(%s)" % c for c in conds))
        self.emit(1, "}")
        self.emit(0, "")


def main():
    args = [a for a in sys.argv[1:] if not a.startswith("--")]
    if len(args) != 3:
        sys.exit(__doc__)
    tokens = Tokens(args[0])
    rules, externs, predicates, operators, lookaheads, nested, start \
        = read_grammar(args[0], tokens)
    g = Generator(rules, externs, predicates, operators, tokens, lookaheads,
        nested, start)
    name = args[0].replace("\\", "/").split("/")[-1]
    text = g.generate(name)
    conflicts = g.check_grammar()
    if conflicts:
        for c in conflicts:
            sys.stderr.write("llgen: %s\n" % c)
        sys.exit("llgen: %d choices fail the check of the grammar; see "
            "`Checking the grammar` in llgen.py" % len(conflicts))
    with open(args[2], "w", encoding="utf-8") as f:
        f.write(tokens.header(name))
    with open(args[1], "w", encoding="utf-8") as f:
        f.write(text)
    if "--check" in sys.argv:
        for c in g.listed:
            print(c)
        print("choices: " + ", ".join("%d %s" % (v, k)
            for k, v in sorted(g.count.items())))


if __name__ == "__main__":
    main()
