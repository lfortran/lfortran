// Regular expressions, a subset of the usual syntax (regex.c)

#pragma once

#include "llgen.h"

typedef struct Regex Regex;

Regex *re_compile(const char *pattern);
int re_ngroups(const Regex *re);
// Matches at `pos`; `caps` (2 * (groups + 1) ints) gets the start and the
// end of each group, -1 if it did not take part
bool re_match(const Regex *re, const char *s, int len, int pos, int *caps);
// The first match at `pos` or after it
bool re_search(const Regex *re, const char *s, int len, int pos, int *caps);
// The text of a group, NULL if it did not take part
char *re_group(const char *s, const int *caps, int g);

bool py_isspace(int c);
bool py_isword(int c);
