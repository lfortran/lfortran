/*
 * lfortran_int128.h
 *
 * Portable pure-C99 128-bit signed integer library for LFortran.
 * Used at compile time (constant folding, literal parsing, ASR formatting)
 * and at run time (division, remainder, exponentiation, float conversions,
 * decimal/radix formatting and parsing) across all targets (MSVC, GCC, Clang,
 * Emscripten/WASM) without relying on __int128.
 */

#ifndef LFORTRAN_INT128_H
#define LFORTRAN_INT128_H

#include <stddef.h>
#include <stdint.h>
#include "lfortran_float128_llvm.h"

#ifndef LFORTRAN_API
#ifdef _WIN32
#define LFORTRAN_API __declspec(dllexport)
#elif defined(__linux__)
#define LFORTRAN_API __attribute__((visibility("default")))
#else
#define LFORTRAN_API
#endif
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* Little-endian two's-complement 128-bit integer:
 * bytes[0..7] = low 64 bits LE, bytes[8..15] = high 64 bits LE. */
typedef struct { uint8_t bytes[16]; } lf_int128;

/* Construction and extraction */
lf_int128 lf_i128_from_words(uint64_t lo, uint64_t hi);
uint64_t lf_i128_lo(lf_int128 v);
uint64_t lf_i128_hi(lf_int128 v);
lf_int128 lf_i128_from_i64(int64_t x);
lf_int128 lf_i128_from_u64(uint64_t x);
int64_t lf_i128_to_i64(lf_int128 v);
uint64_t lf_i128_to_u64(lf_int128 v);
lf_int128 lf_i128_zero(void);
lf_int128 lf_i128_one(void);
lf_int128 lf_i128_min(void);
lf_int128 lf_i128_max(void);

/* Arithmetic */
lf_int128 lf_i128_add(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_sub(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_neg(lf_int128 a);
lf_int128 lf_i128_abs(lf_int128 a);
lf_int128 lf_i128_mul(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_sdiv(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_srem(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_udiv(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_urem(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_mod(lf_int128 a, lf_int128 p);
lf_int128 lf_i128_modulo(lf_int128 a, lf_int128 p);
lf_int128 lf_i128_pow(lf_int128 a, lf_int128 b);

/* Bitwise operations, shifts, and bit counts */
lf_int128 lf_i128_and(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_or(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_xor(lf_int128 a, lf_int128 b);
lf_int128 lf_i128_not(lf_int128 a);
lf_int128 lf_i128_shl(lf_int128 v, int shift);
lf_int128 lf_i128_lshr(lf_int128 v, int shift);
lf_int128 lf_i128_ashr(lf_int128 v, int shift);
int lf_i128_clz(lf_int128 v);
int lf_i128_ctz(lf_int128 v);
int lf_i128_popcnt(lf_int128 v);

/* Comparisons and predicates */
int lf_i128_cmp(lf_int128 a, lf_int128 b);
int lf_i128_ucmp(lf_int128 a, lf_int128 b);
int lf_i128_eq(lf_int128 a, lf_int128 b);
int lf_i128_is_zero(lf_int128 v);
int lf_i128_is_neg(lf_int128 v);

/* Floating-point conversions */
float lf_i128_to_f32(lf_int128 v);
double lf_i128_to_f64(lf_int128 v);
long double lf_i128_to_ld(lf_int128 v);
lf_float128 lf_i128_to_f128(lf_int128 v);
lf_int128 lf_i128_from_f32(float x);
lf_int128 lf_i128_from_f64(double x);
lf_int128 lf_i128_from_ld(long double x);
lf_int128 lf_i128_from_f128(lf_float128 x);

/* Decimal and radix string formatting / parsing */
int lf_i128_from_decimal(const char *s, size_t len, lf_int128 *out);
int lf_i128_to_decimal(char *buf, size_t buf_size, lf_int128 v);
int lf_i128_to_hex(char *buf, size_t buf_size, lf_int128 v, int uppercase);
int lf_i128_to_oct(char *buf, size_t buf_size, lf_int128 v);
int lf_i128_to_bin(char *buf, size_t buf_size, lf_int128 v);
int lf_i128_from_base(const char *s, size_t len, int base, lf_int128 *out);

/* Pointer-based runtime entry points (called from generated LLVM IR) */
LFORTRAN_API void _lfortran_i128_sdiv(const uint8_t *a, const uint8_t *b, uint8_t *out);
LFORTRAN_API void _lfortran_i128_srem(const uint8_t *a, const uint8_t *b, uint8_t *out);
LFORTRAN_API void _lfortran_i128_udiv(const uint8_t *a, const uint8_t *b, uint8_t *out);
LFORTRAN_API void _lfortran_i128_urem(const uint8_t *a, const uint8_t *b, uint8_t *out);
LFORTRAN_API void _lfortran_i128_pow(const uint8_t *a, const uint8_t *b, uint8_t *out);
LFORTRAN_API float _lfortran_i128_to_f32(const uint8_t *a);
LFORTRAN_API double _lfortran_i128_to_f64(const uint8_t *a);
LFORTRAN_API long double _lfortran_i128_to_ld(const uint8_t *a);
LFORTRAN_API void _lfortran_i128_to_f128(const uint8_t *a, uint8_t *out);
LFORTRAN_API void _lfortran_f32_to_i128(float x, uint8_t *out);
LFORTRAN_API void _lfortran_f64_to_i128(double x, uint8_t *out);
LFORTRAN_API void _lfortran_ld_to_i128(long double x, uint8_t *out);
LFORTRAN_API void _lfortran_f128_to_i128(const uint8_t *a, uint8_t *out);

#ifdef __cplusplus
}
#endif

#endif /* LFORTRAN_INT128_H */
