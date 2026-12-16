/*
 * lfortran_int128.c
 *
 * Pure C99 128-bit signed integer implementation for LFortran.
 * Contains no __int128 / __uint128_t extensions so it compiles identically on
 * MSVC, GCC, Clang, and Emscripten/WASM.
 */

#include "lfortran_int128.h"
#include <float.h>
#include <math.h>
#include <string.h>

/* ========================================================================
 * Internal byte-order-independent helpers
 * ======================================================================== */

static inline uint64_t lf_i128_read_u64_le(const uint8_t *p) {
    return ((uint64_t)p[0])
         | ((uint64_t)p[1] << 8)
         | ((uint64_t)p[2] << 16)
         | ((uint64_t)p[3] << 24)
         | ((uint64_t)p[4] << 32)
         | ((uint64_t)p[5] << 40)
         | ((uint64_t)p[6] << 48)
         | ((uint64_t)p[7] << 56);
}

static inline void lf_i128_write_u64_le(uint8_t *p, uint64_t v) {
    p[0] = (uint8_t)(v);
    p[1] = (uint8_t)(v >> 8);
    p[2] = (uint8_t)(v >> 16);
    p[3] = (uint8_t)(v >> 24);
    p[4] = (uint8_t)(v >> 32);
    p[5] = (uint8_t)(v >> 40);
    p[6] = (uint8_t)(v >> 48);
    p[7] = (uint8_t)(v >> 56);
}

static inline int lf_i128_clz64(uint64_t x) {
    int n = 0;
    if (x == 0) return 64;
    if ((x & UINT64_C(0xFFFFFFFF00000000)) == 0) { n += 32; x <<= 32; }
    if ((x & UINT64_C(0xFFFF000000000000)) == 0) { n += 16; x <<= 16; }
    if ((x & UINT64_C(0xFF00000000000000)) == 0) { n += 8;  x <<= 8;  }
    if ((x & UINT64_C(0xF000000000000000)) == 0) { n += 4;  x <<= 4;  }
    if ((x & UINT64_C(0xC000000000000000)) == 0) { n += 2;  x <<= 2;  }
    if ((x & UINT64_C(0x8000000000000000)) == 0) { n += 1; }
    return n;
}

static inline int lf_i128_ctz64(uint64_t x) {
    int n = 0;
    if (x == 0) return 64;
    if ((x & UINT64_C(0x00000000FFFFFFFF)) == 0) { n += 32; x >>= 32; }
    if ((x & UINT64_C(0x000000000000FFFF)) == 0) { n += 16; x >>= 16; }
    if ((x & UINT64_C(0x00000000000000FF)) == 0) { n += 8;  x >>= 8;  }
    if ((x & UINT64_C(0x000000000000000F)) == 0) { n += 4;  x >>= 4;  }
    if ((x & UINT64_C(0x0000000000000003)) == 0) { n += 2;  x >>= 2;  }
    if ((x & UINT64_C(0x0000000000000001)) == 0) { n += 1; }
    return n;
}

static inline int lf_i128_popcnt64(uint64_t x) {
    x = x - ((x >> 1) & UINT64_C(0x5555555555555555));
    x = (x & UINT64_C(0x3333333333333333)) + ((x >> 2) & UINT64_C(0x3333333333333333));
    x = (x + (x >> 4)) & UINT64_C(0x0F0F0F0F0F0F0F0F);
    return (int)((x * UINT64_C(0x0101010101010101)) >> 56);
}

static inline int lf_i128_is_space(char c) {
    return c == ' ' || c == '\t' || c == '\r' || c == '\n';
}

static inline lf_int128 lf_i128_load_bytes(const uint8_t *p) {
    lf_int128 v;
    memcpy(v.bytes, p, 16);
    return v;
}

static inline void lf_i128_store_bytes(uint8_t *p, lf_int128 v) {
    memcpy(p, v.bytes, 16);
}

static inline int lf_i128_write_buf(char *buf, size_t buf_size,
        const char *src, size_t len) {
    if (!buf || buf_size == 0) {
        return 0;
    }
    size_t to_copy = len < (buf_size - 1) ? len : (buf_size - 1);
    if (to_copy > 0) {
        memcpy(buf, src, to_copy);
    }
    buf[to_copy] = '\0';
    return (int)to_copy;
}

/* ========================================================================
 * Construction and extraction
 * ======================================================================== */

lf_int128 lf_i128_from_words(uint64_t lo, uint64_t hi) {
    lf_int128 r;
    lf_i128_write_u64_le(r.bytes, lo);
    lf_i128_write_u64_le(r.bytes + 8, hi);
    return r;
}

uint64_t lf_i128_lo(lf_int128 v) {
    return lf_i128_read_u64_le(v.bytes);
}

uint64_t lf_i128_hi(lf_int128 v) {
    return lf_i128_read_u64_le(v.bytes + 8);
}

lf_int128 lf_i128_from_i64(int64_t x) {
    uint64_t lo = (uint64_t)x;
    uint64_t hi = (x < 0) ? UINT64_C(0xFFFFFFFFFFFFFFFF) : UINT64_C(0);
    return lf_i128_from_words(lo, hi);
}

lf_int128 lf_i128_from_u64(uint64_t x) {
    return lf_i128_from_words(x, UINT64_C(0));
}

int64_t lf_i128_to_i64(lf_int128 v) {
    uint64_t lo = lf_i128_lo(v);
    int64_t r;
    memcpy(&r, &lo, sizeof(r));
    return r;
}

uint64_t lf_i128_to_u64(lf_int128 v) {
    return lf_i128_lo(v);
}

lf_int128 lf_i128_zero(void) {
    return lf_i128_from_words(UINT64_C(0), UINT64_C(0));
}

lf_int128 lf_i128_one(void) {
    return lf_i128_from_words(UINT64_C(1), UINT64_C(0));
}

lf_int128 lf_i128_min(void) {
    return lf_i128_from_words(UINT64_C(0), UINT64_C(0x8000000000000000));
}

lf_int128 lf_i128_max(void) {
    return lf_i128_from_words(UINT64_C(0xFFFFFFFFFFFFFFFF), UINT64_C(0x7FFFFFFFFFFFFFFF));
}

/* ========================================================================
 * Comparisons and predicates
 * ======================================================================== */

int lf_i128_is_zero(lf_int128 v) {
    return lf_i128_lo(v) == 0 && lf_i128_hi(v) == 0;
}

int lf_i128_is_neg(lf_int128 v) {
    return (lf_i128_hi(v) >> 63) != 0;
}

int lf_i128_eq(lf_int128 a, lf_int128 b) {
    return lf_i128_lo(a) == lf_i128_lo(b) && lf_i128_hi(a) == lf_i128_hi(b);
}

int lf_i128_ucmp(lf_int128 a, lf_int128 b) {
    uint64_t ahi = lf_i128_hi(a), bhi = lf_i128_hi(b);
    if (ahi != bhi) return ahi < bhi ? -1 : 1;
    uint64_t alo = lf_i128_lo(a), blo = lf_i128_lo(b);
    if (alo != blo) return alo < blo ? -1 : 1;
    return 0;
}

int lf_i128_cmp(lf_int128 a, lf_int128 b) {
    uint64_t sign_bit = UINT64_C(0x8000000000000000);
    uint64_t ahi = lf_i128_hi(a) ^ sign_bit;
    uint64_t bhi = lf_i128_hi(b) ^ sign_bit;
    if (ahi != bhi) return ahi < bhi ? -1 : 1;
    uint64_t alo = lf_i128_lo(a), blo = lf_i128_lo(b);
    if (alo != blo) return alo < blo ? -1 : 1;
    return 0;
}

/* ========================================================================
 * Bitwise operations, shifts, and bit counts
 * ======================================================================== */

lf_int128 lf_i128_and(lf_int128 a, lf_int128 b) {
    return lf_i128_from_words(lf_i128_lo(a) & lf_i128_lo(b),
                              lf_i128_hi(a) & lf_i128_hi(b));
}

lf_int128 lf_i128_or(lf_int128 a, lf_int128 b) {
    return lf_i128_from_words(lf_i128_lo(a) | lf_i128_lo(b),
                              lf_i128_hi(a) | lf_i128_hi(b));
}

lf_int128 lf_i128_xor(lf_int128 a, lf_int128 b) {
    return lf_i128_from_words(lf_i128_lo(a) ^ lf_i128_lo(b),
                              lf_i128_hi(a) ^ lf_i128_hi(b));
}

lf_int128 lf_i128_not(lf_int128 a) {
    return lf_i128_from_words(~lf_i128_lo(a), ~lf_i128_hi(a));
}

lf_int128 lf_i128_shl(lf_int128 v, int shift) {
    if (shift <= 0) return v;
    if (shift >= 128) return lf_i128_zero();
    uint64_t lo = lf_i128_lo(v);
    uint64_t hi = lf_i128_hi(v);
    if (shift >= 64) {
        return lf_i128_from_words(UINT64_C(0), lo << (shift - 64));
    }
    return lf_i128_from_words(lo << shift, (hi << shift) | (lo >> (64 - shift)));
}

lf_int128 lf_i128_lshr(lf_int128 v, int shift) {
    if (shift <= 0) return v;
    if (shift >= 128) return lf_i128_zero();
    uint64_t lo = lf_i128_lo(v);
    uint64_t hi = lf_i128_hi(v);
    if (shift >= 64) {
        return lf_i128_from_words(hi >> (shift - 64), UINT64_C(0));
    }
    return lf_i128_from_words((lo >> shift) | (hi << (64 - shift)), hi >> shift);
}

lf_int128 lf_i128_ashr(lf_int128 v, int shift) {
    if (shift <= 0) return v;
    uint64_t lo = lf_i128_lo(v);
    uint64_t hi = lf_i128_hi(v);
    uint64_t fill = (hi >> 63) ? UINT64_C(0xFFFFFFFFFFFFFFFF) : UINT64_C(0);
    if (shift >= 128) {
        return lf_i128_from_words(fill, fill);
    }
    if (shift >= 64) {
        int s = shift - 64;
        uint64_t rlo = (s == 0) ? hi : ((hi >> s) | (fill << (64 - s)));
        return lf_i128_from_words(rlo, fill);
    }
    uint64_t rlo = (lo >> shift) | (hi << (64 - shift));
    uint64_t rhi = (hi >> shift) | (fill << (64 - shift));
    return lf_i128_from_words(rlo, rhi);
}

int lf_i128_clz(lf_int128 v) {
    uint64_t hi = lf_i128_hi(v);
    if (hi != 0) return lf_i128_clz64(hi);
    return 64 + lf_i128_clz64(lf_i128_lo(v));
}

int lf_i128_ctz(lf_int128 v) {
    uint64_t lo = lf_i128_lo(v);
    if (lo != 0) return lf_i128_ctz64(lo);
    return 64 + lf_i128_ctz64(lf_i128_hi(v));
}

int lf_i128_popcnt(lf_int128 v) {
    return lf_i128_popcnt64(lf_i128_lo(v)) + lf_i128_popcnt64(lf_i128_hi(v));
}

/* ========================================================================
 * Arithmetic
 * ======================================================================== */

lf_int128 lf_i128_add(lf_int128 a, lf_int128 b) {
    uint64_t alo = lf_i128_lo(a), ahi = lf_i128_hi(a);
    uint64_t blo = lf_i128_lo(b), bhi = lf_i128_hi(b);
    uint64_t lo = alo + blo;
    uint64_t hi = ahi + bhi + (lo < alo ? UINT64_C(1) : UINT64_C(0));
    return lf_i128_from_words(lo, hi);
}

lf_int128 lf_i128_sub(lf_int128 a, lf_int128 b) {
    uint64_t alo = lf_i128_lo(a), ahi = lf_i128_hi(a);
    uint64_t blo = lf_i128_lo(b), bhi = lf_i128_hi(b);
    uint64_t lo = alo - blo;
    uint64_t hi = ahi - bhi - (alo < blo ? UINT64_C(1) : UINT64_C(0));
    return lf_i128_from_words(lo, hi);
}

lf_int128 lf_i128_neg(lf_int128 a) {
    return lf_i128_sub(lf_i128_zero(), a);
}

lf_int128 lf_i128_abs(lf_int128 a) {
    return lf_i128_is_neg(a) ? lf_i128_neg(a) : a;
}

lf_int128 lf_i128_mul(lf_int128 a, lf_int128 b) {
    uint64_t alo = lf_i128_lo(a), ahi = lf_i128_hi(a);
    uint64_t blo = lf_i128_lo(b), bhi = lf_i128_hi(b);

    uint64_t a0 = alo & UINT64_C(0xFFFFFFFF);
    uint64_t a1 = alo >> 32;
    uint64_t b0 = blo & UINT64_C(0xFFFFFFFF);
    uint64_t b1 = blo >> 32;

    uint64_t p0 = a0 * b0;
    uint64_t p1 = a0 * b1;
    uint64_t p2 = a1 * b0;
    uint64_t p3 = a1 * b1;

    uint64_t mid = (p0 >> 32)
                 + (p1 & UINT64_C(0xFFFFFFFF))
                 + (p2 & UINT64_C(0xFFFFFFFF));

    uint64_t lo = (mid << 32) | (p0 & UINT64_C(0xFFFFFFFF));
    uint64_t hi = p3 + (p1 >> 32) + (p2 >> 32) + (mid >> 32)
                + alo * bhi + ahi * blo;
    return lf_i128_from_words(lo, hi);
}

static void lf_i128_udivmod(lf_int128 a, lf_int128 b,
        lf_int128 *q_out, lf_int128 *r_out) {
    if (lf_i128_is_zero(b)) {
        if (q_out) *q_out = lf_i128_zero();
        if (r_out) *r_out = lf_i128_zero();
        return;
    }
    int cmp = lf_i128_ucmp(a, b);
    if (cmp < 0) {
        if (q_out) *q_out = lf_i128_zero();
        if (r_out) *r_out = a;
        return;
    }
    if (cmp == 0) {
        if (q_out) *q_out = lf_i128_one();
        if (r_out) *r_out = lf_i128_zero();
        return;
    }
    uint64_t ahi = lf_i128_hi(a), bhi = lf_i128_hi(b);
    if (ahi == 0 && bhi == 0) {
        uint64_t alo = lf_i128_lo(a), blo = lf_i128_lo(b);
        if (q_out) *q_out = lf_i128_from_u64(alo / blo);
        if (r_out) *r_out = lf_i128_from_u64(alo % blo);
        return;
    }

    int shift = lf_i128_clz(b) - lf_i128_clz(a);
    lf_int128 denom = lf_i128_shl(b, shift);
    lf_int128 rem = a;
    uint64_t qlo = 0, qhi = 0;

    for (int i = shift; i >= 0; i--) {
        if (lf_i128_ucmp(rem, denom) >= 0) {
            rem = lf_i128_sub(rem, denom);
            if (i >= 64) {
                qhi |= UINT64_C(1) << (i - 64);
            } else {
                qlo |= UINT64_C(1) << i;
            }
        }
        denom = lf_i128_lshr(denom, 1);
    }

    if (q_out) *q_out = lf_i128_from_words(qlo, qhi);
    if (r_out) *r_out = rem;
}

lf_int128 lf_i128_udiv(lf_int128 a, lf_int128 b) {
    lf_int128 q;
    lf_i128_udivmod(a, b, &q, NULL);
    return q;
}

lf_int128 lf_i128_urem(lf_int128 a, lf_int128 b) {
    lf_int128 r;
    lf_i128_udivmod(a, b, NULL, &r);
    return r;
}

lf_int128 lf_i128_sdiv(lf_int128 a, lf_int128 b) {
    if (lf_i128_is_zero(b)) return lf_i128_zero();
    int neg_a = lf_i128_is_neg(a);
    int neg_b = lf_i128_is_neg(b);
    lf_int128 ua = neg_a ? lf_i128_neg(a) : a;
    lf_int128 ub = neg_b ? lf_i128_neg(b) : b;
    lf_int128 uq;
    lf_i128_udivmod(ua, ub, &uq, NULL);
    return (neg_a != neg_b) ? lf_i128_neg(uq) : uq;
}

lf_int128 lf_i128_srem(lf_int128 a, lf_int128 b) {
    if (lf_i128_is_zero(b)) return lf_i128_zero();
    int neg_a = lf_i128_is_neg(a);
    int neg_b = lf_i128_is_neg(b);
    lf_int128 ua = neg_a ? lf_i128_neg(a) : a;
    lf_int128 ub = neg_b ? lf_i128_neg(b) : b;
    lf_int128 ur;
    lf_i128_udivmod(ua, ub, NULL, &ur);
    return neg_a ? lf_i128_neg(ur) : ur;
}

lf_int128 lf_i128_mod(lf_int128 a, lf_int128 p) {
    return lf_i128_srem(a, p);
}

lf_int128 lf_i128_modulo(lf_int128 a, lf_int128 p) {
    if (lf_i128_is_zero(p)) return lf_i128_zero();
    lf_int128 r = lf_i128_srem(a, p);
    if (!lf_i128_is_zero(r) && (lf_i128_is_neg(r) != lf_i128_is_neg(p))) {
        r = lf_i128_add(r, p);
    }
    return r;
}

lf_int128 lf_i128_pow(lf_int128 a, lf_int128 b) {
    if (lf_i128_is_zero(b)) {
        return lf_i128_one();
    }
    if (lf_i128_is_neg(b)) {
        if (lf_i128_eq(a, lf_i128_one())) {
            return lf_i128_one();
        }
        lf_int128 neg_one = lf_i128_from_i64(-1);
        if (lf_i128_eq(a, neg_one)) {
            return (lf_i128_lo(b) & UINT64_C(1)) ? neg_one : lf_i128_one();
        }
        return lf_i128_zero();
    }

    lf_int128 res = lf_i128_one();
    lf_int128 base = a;
    lf_int128 exp = b;
    while (!lf_i128_is_zero(exp)) {
        if (lf_i128_lo(exp) & UINT64_C(1)) {
            res = lf_i128_mul(res, base);
        }
        exp = lf_i128_lshr(exp, 1);
        if (!lf_i128_is_zero(exp)) {
            base = lf_i128_mul(base, base);
        }
    }
    return res;
}

/* ========================================================================
 * Floating-point conversions
 * ======================================================================== */

float lf_i128_to_f32(lf_int128 v) {
    if (lf_i128_is_zero(v)) return 0.0f;
    int neg = lf_i128_is_neg(v);
    lf_int128 mag = neg ? lf_i128_neg(v) : v;
    int msb = 127 - lf_i128_clz(mag);
    uint32_t m32;
    if (msb <= 23) {
        m32 = (uint32_t)(lf_i128_lo(mag) << (23 - msb));
    } else {
        int shift = msb - 23;
        lf_int128 q = lf_i128_lshr(mag, shift);
        lf_int128 rem = lf_i128_sub(mag, lf_i128_shl(q, shift));
        lf_int128 half = lf_i128_shl(lf_i128_one(), shift - 1);
        int c = lf_i128_ucmp(rem, half);
        m32 = (uint32_t)lf_i128_lo(q);
        if (c > 0 || (c == 0 && (m32 & 1u))) {
            m32++;
            if (m32 == (1u << 24)) {
                m32 >>= 1;
                msb++;
            }
        }
    }
    uint32_t bits = ((uint32_t)neg << 31)
                  | ((uint32_t)(msb + 127) << 23)
                  | (m32 & 0x7FFFFFu);
    float r;
    memcpy(&r, &bits, sizeof(r));
    return r;
}

double lf_i128_to_f64(lf_int128 v) {
    if (lf_i128_is_zero(v)) return 0.0;
    int neg = lf_i128_is_neg(v);
    lf_int128 mag = neg ? lf_i128_neg(v) : v;
    int msb = 127 - lf_i128_clz(mag);
    uint64_t m64;
    if (msb <= 52) {
        m64 = lf_i128_lo(mag) << (52 - msb);
    } else {
        int shift = msb - 52;
        lf_int128 q = lf_i128_lshr(mag, shift);
        lf_int128 rem = lf_i128_sub(mag, lf_i128_shl(q, shift));
        lf_int128 half = lf_i128_shl(lf_i128_one(), shift - 1);
        int c = lf_i128_ucmp(rem, half);
        m64 = lf_i128_lo(q);
        if (c > 0 || (c == 0 && (m64 & UINT64_C(1)))) {
            m64++;
            if (m64 == (UINT64_C(1) << 53)) {
                m64 >>= 1;
                msb++;
            }
        }
    }
    uint64_t bits = ((uint64_t)neg << 63)
                  | ((uint64_t)(msb + 1023) << 52)
                  | (m64 & UINT64_C(0x000FFFFFFFFFFFFF));
    double r;
    memcpy(&r, &bits, sizeof(r));
    return r;
}

lf_float128 lf_i128_to_f128(lf_int128 v) {
    lf_float128 out;
    memset(out.bytes, 0, sizeof(out.bytes));
    if (lf_i128_is_zero(v)) return out;
    int neg = lf_i128_is_neg(v);
    lf_int128 mag = neg ? lf_i128_neg(v) : v;
    int msb = 127 - lf_i128_clz(mag);
    lf_int128 m128;
    if (msb <= 112) {
        m128 = lf_i128_shl(mag, 112 - msb);
    } else {
        int shift = msb - 112;
        lf_int128 q = lf_i128_lshr(mag, shift);
        lf_int128 rem = lf_i128_sub(mag, lf_i128_shl(q, shift));
        lf_int128 half = lf_i128_shl(lf_i128_one(), shift - 1);
        int c = lf_i128_ucmp(rem, half);
        m128 = q;
        if (c > 0 || (c == 0 && (lf_i128_lo(m128) & UINT64_C(1)))) {
            m128 = lf_i128_add(m128, lf_i128_one());
            if (lf_i128_hi(m128) == (UINT64_C(1) << (113 - 64))) {
                m128 = lf_i128_lshr(m128, 1);
                msb++;
            }
        }
    }
    uint64_t lo = lf_i128_lo(m128);
    uint64_t hi_frac = lf_i128_hi(m128) & UINT64_C(0x0000FFFFFFFFFFFF);
    uint64_t hi = ((uint64_t)neg << 63)
                | ((uint64_t)(msb + 16383) << 48)
                | hi_frac;
    lf_i128_write_u64_le(out.bytes, lo);
    lf_i128_write_u64_le(out.bytes + 8, hi);
    return out;
}

long double lf_i128_to_ld(lf_int128 v) {
#if LDBL_MANT_DIG == 53
    return (long double)lf_i128_to_f64(v);
#elif LDBL_MANT_DIG == 64
    if (lf_i128_is_zero(v)) return 0.0L;
    int neg = lf_i128_is_neg(v);
    lf_int128 mag = neg ? lf_i128_neg(v) : v;
    int msb = 127 - lf_i128_clz(mag);
    if (msb <= 63) {
        long double r = (long double)lf_i128_lo(mag);
        return neg ? -r : r;
    }
    int shift = msb - 63;
    lf_int128 q = lf_i128_lshr(mag, shift);
    lf_int128 rem = lf_i128_sub(mag, lf_i128_shl(q, shift));
    lf_int128 half = lf_i128_shl(lf_i128_one(), shift - 1);
    int c = lf_i128_ucmp(rem, half);
    uint64_t m64 = lf_i128_lo(q);
    if (c > 0 || (c == 0 && (m64 & UINT64_C(1)))) {
        m64++;
        if (m64 == 0) {
            long double r = ldexpl(1.0L, msb + 1);
            return neg ? -r : r;
        }
    }
    long double r = ldexpl((long double)m64, shift);
    return neg ? -r : r;
#elif LDBL_MANT_DIG == 113
    lf_float128 f = lf_i128_to_f128(v);
    if (sizeof(long double) == 16) {
        long double r;
        memcpy(&r, f.bytes, 16);
        return r;
    }
    return (long double)lf_i128_to_f64(v);
#else
    if (lf_i128_is_zero(v)) return 0.0L;
    int neg = lf_i128_is_neg(v);
    lf_int128 mag = neg ? lf_i128_neg(v) : v;
    long double r = ldexpl((long double)lf_i128_hi(mag), 64)
                  + (long double)lf_i128_lo(mag);
    return neg ? -r : r;
#endif
}

lf_int128 lf_i128_from_f32(float x) {
    uint32_t bits;
    memcpy(&bits, &x, sizeof(bits));
    int sign = (int)(bits >> 31);
    int bexp = (int)((bits >> 23) & 0xFFu);
    uint32_t frac = bits & 0x7FFFFFu;
    if (bexp == 0xFF) {
        if (frac != 0) return lf_i128_zero();
        return sign ? lf_i128_min() : lf_i128_max();
    }
    int exp = bexp - 127;
    if (exp < 0) return lf_i128_zero();
    if (exp >= 127) {
        return sign ? lf_i128_min() : lf_i128_max();
    }
    uint64_t sig = (uint64_t)(frac | (1u << 23));
    lf_int128 mag = (exp >= 23)
        ? lf_i128_shl(lf_i128_from_u64(sig), exp - 23)
        : lf_i128_from_u64(sig >> (23 - exp));
    return sign ? lf_i128_neg(mag) : mag;
}

lf_int128 lf_i128_from_f64(double x) {
    uint64_t bits;
    memcpy(&bits, &x, sizeof(bits));
    int sign = (int)(bits >> 63);
    int bexp = (int)((bits >> 52) & 0x7FFu);
    uint64_t frac = bits & UINT64_C(0x000FFFFFFFFFFFFF);
    if (bexp == 0x7FF) {
        if (frac != 0) return lf_i128_zero();
        return sign ? lf_i128_min() : lf_i128_max();
    }
    int exp = bexp - 1023;
    if (exp < 0) return lf_i128_zero();
    if (exp >= 127) {
        return sign ? lf_i128_min() : lf_i128_max();
    }
    uint64_t sig = frac | (UINT64_C(1) << 52);
    lf_int128 mag = (exp >= 52)
        ? lf_i128_shl(lf_i128_from_u64(sig), exp - 52)
        : lf_i128_from_u64(sig >> (52 - exp));
    return sign ? lf_i128_neg(mag) : mag;
}

lf_int128 lf_i128_from_f128(lf_float128 x) {
    uint64_t lo = lf_i128_read_u64_le(x.bytes);
    uint64_t hi = lf_i128_read_u64_le(x.bytes + 8);
    int sign = (int)(hi >> 63);
    int bexp = (int)((hi >> 48) & 0x7FFFu);
    uint64_t hi_frac = hi & UINT64_C(0x0000FFFFFFFFFFFF);
    if (bexp == 0x7FFF) {
        if (hi_frac != 0 || lo != 0) return lf_i128_zero();
        return sign ? lf_i128_min() : lf_i128_max();
    }
    int exp = bexp - 16383;
    if (exp < 0) return lf_i128_zero();
    if (exp >= 127) {
        return sign ? lf_i128_min() : lf_i128_max();
    }
    lf_int128 sig = lf_i128_from_words(lo, hi_frac | (UINT64_C(1) << 48));
    lf_int128 mag = (exp >= 112)
        ? lf_i128_shl(sig, exp - 112)
        : lf_i128_lshr(sig, 112 - exp);
    return sign ? lf_i128_neg(mag) : mag;
}

lf_int128 lf_i128_from_ld(long double x) {
    if (isnan(x)) return lf_i128_zero();
    int sign = (x < 0.0L) ? 1 : 0;
    if (isinf(x)) {
        return sign ? lf_i128_min() : lf_i128_max();
    }
    long double ax = sign ? -x : x;
    if (ax < 1.0L) return lf_i128_zero();
    int e = 0;
    (void)frexpl(ax, &e);
    if (e >= 128) {
        return sign ? lf_i128_min() : lf_i128_max();
    }
    ax = truncl(ax);
    long double two64 = ldexpl(1.0L, 64);
    long double hi_ld = floorl(ax / two64);
    uint64_t hi = (uint64_t)hi_ld;
    long double rem = ax - hi_ld * two64;
    uint64_t lo = (uint64_t)rem;
    lf_int128 mag = lf_i128_from_words(lo, hi);
    return sign ? lf_i128_neg(mag) : mag;
}

/* ========================================================================
 * Decimal and radix string formatting / parsing
 * ======================================================================== */

int lf_i128_from_decimal(const char *s, size_t len, lf_int128 *out) {
    if (!s) return -1;
    size_t i = 0;
    while (i < len && lf_i128_is_space(s[i])) {
        i++;
    }
    int neg = 0;
    if (i < len && (s[i] == '+' || s[i] == '-')) {
        neg = (s[i] == '-');
        i++;
    }
    size_t dig_start = i;
    while (i < len && s[i] >= '0' && s[i] <= '9') {
        i++;
    }
    size_t dig_end = i;
    if (dig_end == dig_start) {
        return -1;
    }
    while (i < len && lf_i128_is_space(s[i])) {
        i++;
    }
    if (i != len) {
        return -1;
    }

    /* 2^127 / 10 = 0x0CCCCCCCCCCCCCCC_CCCCCCCCCCCCCCCC, remainder 8. */
    lf_int128 limit_div10 = lf_i128_from_words(
        UINT64_C(0xCCCCCCCCCCCCCCCC), UINT64_C(0x0CCCCCCCCCCCCCCC));
    lf_int128 mag = lf_i128_zero();
    int overflow = 0;
    for (size_t k = dig_start; k < dig_end; k++) {
        uint64_t d = (uint64_t)(s[k] - '0');
        if (!overflow) {
            int c = lf_i128_ucmp(mag, limit_div10);
            if (c > 0 || (c == 0 && d > 8)) {
                overflow = 1;
            } else {
                lf_int128 times10 = lf_i128_add(lf_i128_shl(mag, 3),
                                                lf_i128_shl(mag, 1));
                mag = lf_i128_add(times10, lf_i128_from_u64(d));
            }
        }
    }
    if (overflow) {
        return 2;
    }
    lf_int128 two127 = lf_i128_min();
    if (lf_i128_eq(mag, two127)) {
        if (out) *out = two127;
        return neg ? 0 : 1;
    }
    if (out) {
        *out = neg ? lf_i128_neg(mag) : mag;
    }
    return 0;
}

int lf_i128_to_decimal(char *buf, size_t buf_size, lf_int128 v) {
    if (lf_i128_is_zero(v)) {
        return lf_i128_write_buf(buf, buf_size, "0", 1);
    }
    int neg = lf_i128_is_neg(v);
    lf_int128 mag = neg ? lf_i128_neg(v) : v;

    uint64_t lo = lf_i128_lo(mag);
    uint64_t hi = lf_i128_hi(mag);
    uint32_t w[4];
    w[0] = (uint32_t)(hi >> 32);
    w[1] = (uint32_t)(hi & UINT64_C(0xFFFFFFFF));
    w[2] = (uint32_t)(lo >> 32);
    w[3] = (uint32_t)(lo & UINT64_C(0xFFFFFFFF));

    char rev[48];
    size_t pos = 0;
    while (w[0] || w[1] || w[2] || w[3]) {
        uint64_t rem = 0;
        for (int k = 0; k < 4; k++) {
            uint64_t cur = (rem << 32) | (uint64_t)w[k];
            w[k] = (uint32_t)(cur / UINT64_C(1000000000));
            rem = cur % UINT64_C(1000000000);
        }
        int more = (w[0] || w[1] || w[2] || w[3]) ? 1 : 0;
        if (more) {
            for (int d = 0; d < 9; d++) {
                rev[pos++] = (char)('0' + (rem % 10));
                rem /= 10;
            }
        } else {
            while (rem > 0) {
                rev[pos++] = (char)('0' + (rem % 10));
                rem /= 10;
            }
        }
    }
    if (neg) {
        rev[pos++] = '-';
    }

    char out_tmp[48];
    for (size_t k = 0; k < pos; k++) {
        out_tmp[k] = rev[pos - 1 - k];
    }
    return lf_i128_write_buf(buf, buf_size, out_tmp, pos);
}

int lf_i128_to_hex(char *buf, size_t buf_size, lf_int128 v, int uppercase) {
    if (lf_i128_is_zero(v)) {
        return lf_i128_write_buf(buf, buf_size, "0", 1);
    }
    const char *digits = uppercase ? "0123456789ABCDEF" : "0123456789abcdef";
    uint64_t hi = lf_i128_hi(v);
    uint64_t lo = lf_i128_lo(v);
    char out_tmp[32];
    size_t pos = 0;
    int started = 0;
    for (int nib = 31; nib >= 0; nib--) {
        uint64_t word = (nib >= 16) ? hi : lo;
        int shift = (nib >= 16) ? ((nib - 16) * 4) : (nib * 4);
        unsigned d = (unsigned)((word >> shift) & UINT64_C(0xF));
        if (d != 0 || started) {
            started = 1;
            out_tmp[pos++] = digits[d];
        }
    }
    return lf_i128_write_buf(buf, buf_size, out_tmp, pos);
}

int lf_i128_to_oct(char *buf, size_t buf_size, lf_int128 v) {
    if (lf_i128_is_zero(v)) {
        return lf_i128_write_buf(buf, buf_size, "0", 1);
    }
    char rev[44];
    size_t pos = 0;
    lf_int128 cur = v;
    while (!lf_i128_is_zero(cur)) {
        rev[pos++] = (char)('0' + (lf_i128_lo(cur) & UINT64_C(7)));
        cur = lf_i128_lshr(cur, 3);
    }
    char out_tmp[44];
    for (size_t k = 0; k < pos; k++) {
        out_tmp[k] = rev[pos - 1 - k];
    }
    return lf_i128_write_buf(buf, buf_size, out_tmp, pos);
}

int lf_i128_to_bin(char *buf, size_t buf_size, lf_int128 v) {
    if (lf_i128_is_zero(v)) {
        return lf_i128_write_buf(buf, buf_size, "0", 1);
    }
    int msb = 127 - lf_i128_clz(v);
    uint64_t hi = lf_i128_hi(v);
    uint64_t lo = lf_i128_lo(v);
    char out_tmp[128];
    size_t pos = 0;
    for (int b = msb; b >= 0; b--) {
        unsigned bit = (b >= 64)
            ? (unsigned)((hi >> (b - 64)) & UINT64_C(1))
            : (unsigned)((lo >> b) & UINT64_C(1));
        out_tmp[pos++] = bit ? '1' : '0';
    }
    return lf_i128_write_buf(buf, buf_size, out_tmp, pos);
}

int lf_i128_from_base(const char *s, size_t len, int base, lf_int128 *out) {
    if (!s || (base != 2 && base != 8 && base != 16)) {
        return -1;
    }
    int bits = (base == 2) ? 1 : (base == 8) ? 3 : 4;
    size_t i = 0;
    while (i < len && lf_i128_is_space(s[i])) {
        i++;
    }
    size_t dig_start = i;
    while (i < len) {
        char c = s[i];
        int val = -1;
        if (c >= '0' && c <= '9') {
            val = c - '0';
        } else if (c >= 'a' && c <= 'f') {
            val = 10 + (c - 'a');
        } else if (c >= 'A' && c <= 'F') {
            val = 10 + (c - 'A');
        }
        if (val < 0 || val >= base) {
            break;
        }
        i++;
    }
    size_t dig_end = i;
    if (dig_end == dig_start) {
        return -1;
    }
    while (i < len && lf_i128_is_space(s[i])) {
        i++;
    }
    if (i != len) {
        return -1;
    }

    lf_int128 acc = lf_i128_zero();
    int overflow = 0;
    for (size_t k = dig_start; k < dig_end; k++) {
        char c = s[k];
        unsigned d = (c >= '0' && c <= '9') ? (unsigned)(c - '0')
                   : (c >= 'a' && c <= 'f') ? (unsigned)(10 + (c - 'a'))
                   : (unsigned)(10 + (c - 'A'));
        if (!overflow) {
            if ((lf_i128_hi(acc) >> (64 - bits)) != 0) {
                overflow = 1;
            } else {
                acc = lf_i128_or(lf_i128_shl(acc, bits),
                                 lf_i128_from_u64((uint64_t)d));
            }
        }
    }
    if (overflow) {
        return 1;
    }
    if (out) {
        *out = acc;
    }
    return 0;
}

/* ========================================================================
 * Pointer-based runtime entry points (called from LLVM IR)
 * ======================================================================== */

LFORTRAN_API void _lfortran_i128_sdiv(const uint8_t *a, const uint8_t *b, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_sdiv(lf_i128_load_bytes(a), lf_i128_load_bytes(b)));
}

LFORTRAN_API void _lfortran_i128_srem(const uint8_t *a, const uint8_t *b, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_srem(lf_i128_load_bytes(a), lf_i128_load_bytes(b)));
}

LFORTRAN_API void _lfortran_i128_udiv(const uint8_t *a, const uint8_t *b, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_udiv(lf_i128_load_bytes(a), lf_i128_load_bytes(b)));
}

LFORTRAN_API void _lfortran_i128_urem(const uint8_t *a, const uint8_t *b, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_urem(lf_i128_load_bytes(a), lf_i128_load_bytes(b)));
}

LFORTRAN_API void _lfortran_i128_pow(const uint8_t *a, const uint8_t *b, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_pow(lf_i128_load_bytes(a), lf_i128_load_bytes(b)));
}

LFORTRAN_API float _lfortran_i128_to_f32(const uint8_t *a) {
    return lf_i128_to_f32(lf_i128_load_bytes(a));
}

LFORTRAN_API double _lfortran_i128_to_f64(const uint8_t *a) {
    return lf_i128_to_f64(lf_i128_load_bytes(a));
}

LFORTRAN_API long double _lfortran_i128_to_ld(const uint8_t *a) {
    return lf_i128_to_ld(lf_i128_load_bytes(a));
}

LFORTRAN_API void _lfortran_i128_to_f128(const uint8_t *a, uint8_t *out) {
    lf_float128 r = lf_i128_to_f128(lf_i128_load_bytes(a));
    memcpy(out, r.bytes, 16);
}

LFORTRAN_API void _lfortran_f32_to_i128(float x, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_from_f32(x));
}

LFORTRAN_API void _lfortran_f64_to_i128(double x, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_from_f64(x));
}

LFORTRAN_API void _lfortran_ld_to_i128(long double x, uint8_t *out) {
    lf_i128_store_bytes(out, lf_i128_from_ld(x));
}

LFORTRAN_API void _lfortran_f128_to_i128(const uint8_t *a, uint8_t *out) {
    lf_float128 f;
    memcpy(f.bytes, a, 16);
    lf_i128_store_bytes(out, lf_i128_from_f128(f));
}
