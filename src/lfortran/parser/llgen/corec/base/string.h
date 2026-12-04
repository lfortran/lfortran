#pragma once

#include <base/types.h>
#include <base/arena.h>
#include <base/stdarg.h>

#ifdef __cplusplus
extern "C" {
#endif

// Non-null-terminated string, represented by a pointer and a length.

// The string is typically owned by the Arena, so `string` can be seen as a
// "view" of the string.

typedef struct {
    char *str;
    uint64_t size;
} string;

#define str_lit(S)  str_from_cstr_len_view_const(S, sizeof(S)-1)

string str_from_cstr_view(char *cstr);
string str_from_cstr_len_view(char *cstr, uint64_t size);
string str_from_cstr_len_view_const(const char *cstr, uint64_t size);
char *str_to_cstr_copy(Arena *arena, string str);
bool str_eq(string a, string b);
string str_substr(string str, uint64_t min, uint64_t max);

string int_to_string(Arena *arena, int64_t value);
string uint_to_string(Arena *arena, uint64_t value);
string double_to_string(Arena *arena, double value, int precision);
string char_to_string(Arena *arena, char c);
string str_concat(Arena *arena, string a, string b);
string str_copy(Arena *arena, string a);
uint32_t str_hash(string str);

// Formats like base_snprintf() into a new string in the arena. The result is
// also NUL-terminated (the NUL is not counted in `size`), so `result.str` can
// be used as a C string.
string str_printf(Arena *arena, const char *fmt, ...);
string str_vprintf(Arena *arena, const char *fmt, va_list ap);



#ifdef __cplusplus
}
#endif
