#pragma once

#include <base/types.h>
#include <base/arena.h>
#include <base/string.h>

#ifdef __cplusplus
extern "C" {
#endif

// Regular expressions: a small backtracking matcher with the semantics of
// Python's `re` module (leftmost match, alternatives tried in order) for a
// subset of its syntax:
//
//   * literals, `.` (any character except a newline), classes `[...]` and
//     `[^...]` (with ranges `a-z` and escapes such as `\w` inside),
//   * `\s \S \w \W \d \D` and the word boundary `\b`,
//   * groups `( )`, non-capturing groups `(?: )`, lookaheads `(?= )` and
//     `(?! )`, alternation `|`,
//   * `* + ?`, greedy or lazy (`*? +? ??`), and the anchors `^ $` (`$` also
//     matches before a final newline).
//
// The text is bytes: `\w` is `[A-Za-z0-9_]` and `\s` is the ASCII space
// characters that Python counts as space (" \t\n\r\v\f" and 0x1c-0x1f).

typedef struct Regex Regex;

// Compiles the pattern into the arena. Returns NULL if the pattern is not
// valid.
Regex *regex_compile(Arena *arena, const char *pattern);

// The number of capturing groups
int regex_ngroups(const Regex *re);

// Matches at `pos` of the text `s` of length `len`. `caps` must have room
// for 2 * (regex_ngroups(re) + 1) ints: it gets the start and the end of the
// match (group 0) and of each group, or -1 for a group that did not take
// part.
bool regex_match(const Regex *re, const char *s, int len, int pos, int *caps);

// The first match at `pos` or after it
bool regex_search(const Regex *re, const char *s, int len, int pos, int *caps);

// A view of the text of group `g` after a match; `str` is NULL if the group
// did not take part.
string regex_group(const char *s, const int *caps, int g);

// The character classes of `\s` and `\w`
bool regex_is_space(int c);
bool regex_is_word(int c);

#ifdef __cplusplus
}
#endif
