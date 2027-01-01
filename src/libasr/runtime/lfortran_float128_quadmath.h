/*
 * lfortran_float128_quadmath.h
 *
 * Functions called directly by LFortran's own C/C++ code:
 *   - lfortran_intrinsics.c  (_lfortran_format_float128_fortran, _lfortran_f128_to_double)
 *   - asr_to_llvm.cpp        (_lfortran_float128_to_str, _lfortran_float128_from_str)
 *
 * API mirrors libquadmath so that on Linux (LFORTRAN_HAVE_REAL128=1) we
 * delegate to the system quadmath functions, and on macOS/Windows/WASM
 * we use our own portable implementations from lfortran_float128.c.
 *
 * Mapping to quadmath equivalents:
 *   _lfortran_float128_from_str     ←→  strtoflt128
 *   _lfortran_float128_to_str       ←→  quadmath_snprintf("%.33Qe")
 *   _lfortran_format_float128_fortran  ←→  quadmath_snprintf (with Fortran E formatting)
 *   _lfortran_f128_to_double        ←→  (double) cast
 *   _lfortran_f128_from_double      ←→  (__float128) cast
 *   _lfortran_f128_sqrt             ←→  sqrtq
 *   _lfortran_f128_exp              ←→  expq
 *   _lfortran_f128_expm1            ←→  expm1q
 *   _lfortran_f128_exp2             ←→  exp2q
 *   _lfortran_f128_log              ←→  logq
 *   _lfortran_f128_log10            ←→  log10q
 *   _lfortran_f128_sin              ←→  sinq
 *   _lfortran_f128_cos              ←→  cosq
 *   _lfortran_f128_tan              ←→  tanq
 *   _lfortran_f128_asin             ←→  asinq
 *   _lfortran_f128_acos             ←→  acosq
 *   _lfortran_f128_atan             ←→  atanq
 *   _lfortran_f128_atan2            ←→  atan2q
 *   _lfortran_f128_sinh             ←→  sinhq
 *   _lfortran_f128_cosh             ←→  coshq
 *   _lfortran_f128_tanh             ←→  tanhq
 *   _lfortran_f128_asinh            ←→  asinhq
 *   _lfortran_f128_acosh            ←→  acoshq
 *   _lfortran_f128_atanh            ←→  atanhq
 *   _lfortran_f128_abs              ←→  fabsq
 *   _lfortran_f128_floor            ←→  floorq
 *   _lfortran_f128_ceiling          ←→  ceilq
 *   _lfortran_f128_mod              ←→  fmodq
 *   _lfortran_f128_pow              ←→  powq
 */

#ifndef LFORTRAN_FLOAT128_QUADMATH_H
#define LFORTRAN_FLOAT128_QUADMATH_H

#include <stdint.h>
#include "lfortran_float128_llvm.h"   /* for lf_float128 type */

#ifdef __cplusplus
extern "C" {
#endif

/* ── Formatting and parsing ─────────────────────────────────────────────── */

/*
 * _lfortran_float128_to_str — binary128 → decimal string, 34 significant digits.
 * buf must be >= 48 bytes.
 * Output format: [-]d.ddd...dddE±eee
 * Uses quadmath_snprintf on Linux, Dragon4 elsewhere.
 */
void _lfortran_float128_to_str(char *buf, const uint8_t bytes[16]);

/* The same with `ndigits` (at most 40) significant digits; buf must hold
 * ndigits + 12 bytes. */
void _lfortran_float128_to_str_digits(char *buf, const uint8_t bytes[16], int ndigits);

/*
 * _lfortran_float128_from_str — decimal string → binary128.
 * Accepts Fortran/C notation: E/e/D/d/Q/q exponent letters.
 * Uses strtoflt128 on Linux, big-integer parser elsewhere.
 */
lf_float128 _lfortran_float128_from_str(const char *s);

/*
 * _lfortran_format_float128_fortran — format for Fortran PRINT *.
 * Output: [-]d.dddddddddddddddddddddddddddddddddE+eeee  (34 sig digits)
 * buf must be >= 64 bytes.
 */
void _lfortran_format_float128_fortran(char *result, lf_float128 val);

/* Convenience inline: struct → string */
static inline void _lfortran_f128_to_str(char *buf, lf_float128 v) {
    _lfortran_float128_to_str(buf, v.bytes);
}

/* ── Conversions ─────────────────────────────────────────────────────────── */
lf_float128 _lfortran_f128_from_double(double d);
lf_float128 _lfortran_f128_from_int64(int64_t i);
double       _lfortran_f128_to_double(lf_float128 v);
/* Host long double (kind 10): exact widening, correctly rounded narrowing */
lf_float128 _lfortran_f128_from_long_double(long double v);
long double  _lfortran_f128_to_long_double(lf_float128 v);

/* ── Basic arithmetic (kind-aware compile-time folding) ──────────────────── */
lf_float128 _lfortran_f128_add(lf_float128 a, lf_float128 b);
lf_float128 _lfortran_f128_sub(lf_float128 a, lf_float128 b);
lf_float128 _lfortran_f128_mul(lf_float128 a, lf_float128 b);
lf_float128 _lfortran_f128_div(lf_float128 a, lf_float128 b);
lf_float128 _lfortran_f128_neg(lf_float128 a);
lf_float128 _lfortran_f128_fma(lf_float128 a, lf_float128 b, lf_float128 c);
lf_float128 _lfortran_f128_nextafter(lf_float128 x, lf_float128 y);

/* ── Predicates ──────────────────────────────────────────────────────────── */
int _lfortran_f128_isnan  (lf_float128 v);
int _lfortran_f128_isinf  (lf_float128 v);
int _lfortran_f128_signbit(lf_float128 v);
int _lfortran_f128_cmp    (lf_float128 a, lf_float128 b);
int _lfortran_f128_eq     (lf_float128 a, lf_float128 b);

/* ── Math (mirrors libquadmath API) ─────────────────────────────────────── */
lf_float128 _lfortran_f128_abs    (lf_float128 a);           /* fabsq   */
lf_float128 _lfortran_f128_sqrt   (lf_float128 a);           /* sqrtq   */
lf_float128 _lfortran_f128_floor  (lf_float128 a);           /* floorq  */
lf_float128 _lfortran_f128_ceiling(lf_float128 a);           /* ceilq   */
lf_float128 _lfortran_f128_mod    (lf_float128 a, lf_float128 b); /* fmodq  */
lf_float128 _lfortran_f128_pow    (lf_float128 a, lf_float128 b); /* powq   */
lf_float128 _lfortran_f128_exp    (lf_float128 a);           /* expq    */
lf_float128 _lfortran_f128_expm1  (lf_float128 a);           /* expm1q  */
lf_float128 _lfortran_f128_exp2   (lf_float128 a);           /* exp2q   */
lf_float128 _lfortran_f128_log    (lf_float128 a);           /* logq    */
lf_float128 _lfortran_f128_log10  (lf_float128 a);           /* log10q  */
lf_float128 _lfortran_f128_log2   (lf_float128 a);           /* log2q   */
lf_float128 _lfortran_f128_sin    (lf_float128 a);           /* sinq    */
lf_float128 _lfortran_f128_cos    (lf_float128 a);           /* cosq    */
lf_float128 _lfortran_f128_tan    (lf_float128 a);           /* tanq    */
lf_float128 _lfortran_f128_asin   (lf_float128 a);           /* asinq   */
lf_float128 _lfortran_f128_acos   (lf_float128 a);           /* acosq   */
lf_float128 _lfortran_f128_atan   (lf_float128 a);           /* atanq   */
lf_float128 _lfortran_f128_atan2  (lf_float128 y, lf_float128 x); /* atan2q */
lf_float128 _lfortran_f128_sinh   (lf_float128 a);           /* sinhq   */
lf_float128 _lfortran_f128_cosh   (lf_float128 a);           /* coshq   */
lf_float128 _lfortran_f128_tanh   (lf_float128 a);           /* tanhq   */
lf_float128 _lfortran_f128_asinh  (lf_float128 a);           /* asinhq  */
lf_float128 _lfortran_f128_acosh  (lf_float128 a);           /* acoshq  */
lf_float128 _lfortran_f128_atanh  (lf_float128 a);           /* atanhq  */
lf_float128 _lfortran_f128_erf    (lf_float128 a);           /* erfq    */
lf_float128 _lfortran_f128_erfc   (lf_float128 a);           /* erfcq   */
lf_float128 _lfortran_f128_tgamma (lf_float128 a);           /* tgammaq */
lf_float128 _lfortran_f128_lgamma (lf_float128 a);           /* lgammaq */
lf_float128 _lfortran_f128_hypot  (lf_float128 a, lf_float128 b); /* hypotq */
lf_float128 _lfortran_f128_j0     (lf_float128 a);           /* j0q     */
lf_float128 _lfortran_f128_j1     (lf_float128 a);           /* j1q     */
lf_float128 _lfortran_f128_y0     (lf_float128 a);           /* y0q     */
lf_float128 _lfortran_f128_jn     (int n, lf_float128 a);    /* jnq     */
lf_float128 _lfortran_f128_y1     (lf_float128 a);           /* y1q     */
lf_float128 _lfortran_f128_yn     (int n, lf_float128 a);    /* ynq     */
/* 1 and *out set when the binary128 value is the Bessel function.
   0 when the power series is unstable and Miller's recurrence will
   not run. The caller must leave that expression unfolded. */
int _lfortran_f128_jn_try(int n, lf_float128 a, lf_float128 *out);
lf_float128 _lfortran_f128_erfc_scaled(lf_float128 a);
/* Trigonometric functions in degrees (Fortran 2023 sind, ...) */
lf_float128 _lfortran_f128_sind   (lf_float128 a);
lf_float128 _lfortran_f128_cosd   (lf_float128 a);
lf_float128 _lfortran_f128_tand   (lf_float128 a);
lf_float128 _lfortran_f128_asind  (lf_float128 a);
lf_float128 _lfortran_f128_acosd  (lf_float128 a);
lf_float128 _lfortran_f128_atand  (lf_float128 a);
lf_float128 _lfortran_f128_atan2d (lf_float128 y, lf_float128 x);
/* atan2(y, x)/pi (Fortran 2023 atan2pi) */
lf_float128 _lfortran_f128_atan2pi(lf_float128 y, lf_float128 x);
/* Trigonometric functions in half revolutions (Fortran 2023 sinpi, ...) */
lf_float128 _lfortran_f128_sinpi  (lf_float128 a);
lf_float128 _lfortran_f128_cospi  (lf_float128 a);
lf_float128 _lfortran_f128_tanpi  (lf_float128 a);
lf_float128 _lfortran_f128_asinpi (lf_float128 a);
lf_float128 _lfortran_f128_acospi (lf_float128 a);
lf_float128 _lfortran_f128_atanpi (lf_float128 a);

#ifdef __cplusplus
}
#endif

#endif /* LFORTRAN_FLOAT128_QUADMATH_H */