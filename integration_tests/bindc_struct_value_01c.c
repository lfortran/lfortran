/*
 * C side of bindc_struct_value_01: interoperable derived types passed by
 * value (VALUE dummies of bind(c) procedures) in both directions. The
 * structures cover the classes of the C ABIs of x86-64 (System V and
 * Windows) and AArch64: small integer and floating point aggregates, mixed
 * eightbytes, homogeneous floating point aggregates, and aggregates passed
 * in memory.
 */
#include <stdint.h>

typedef struct { double a, b; } s16_t;
typedef struct { double a, b, c; } s24_t;
typedef struct { int i, j; double a, b; } s24i_t;
typedef struct { int i; float f; } sif_t;
typedef struct { int32_t i; } si4_t;
typedef struct { signed char a; short b; signed char c; } s6_t;
typedef struct { float x, y, z; } sf3_t;
typedef struct { double a, b, c, d; } sd4_t;
typedef struct { int64_t n; double a, b, c, d; } s40_t;
typedef struct { float x, y; } sf2_t;
typedef struct { sf2_t p; float z; } snest_t;
typedef struct { float v[2]; int n; } sarr_t;
typedef struct { double v[3]; } sdarr_t;
typedef struct { float a, b; double c; } sfd_t;
typedef struct { long long x, y; } sll_t;
typedef int (*int_fn_t)(int);

/* Checksums of the values received: sum of (field position) * value */
double c_s16(s16_t s) { return s.a + 2*s.b; }
double c_s24(s24_t s) { return s.a + 2*s.b + 3*s.c; }
double c_s24i(s24i_t s) { return s.i + 2*s.j + 3*s.a + 4*s.b; }
double c_sif(sif_t s) { return s.i + 2*s.f; }
double c_si4(si4_t s) { return s.i; }
double c_s6(s6_t s) { return s.a + 2*s.b + 3*s.c; }
double c_sf3(sf3_t s) { return s.x + 2*s.y + 3*s.z; }
double c_sd4(sd4_t s) { return s.a + 2*s.b + 3*s.c + 4*s.d; }
double c_s40(s40_t s) { return s.n + 2*s.a + 3*s.b + 4*s.c + 5*s.d; }
double c_snest(snest_t s) { return s.p.x + 2*s.p.y + 3*s.z; }
double c_sarr(sarr_t s) { return s.v[0] + 2*s.v[1] + 3*s.n; }
double c_sdarr(sdarr_t s) { return s.v[0] + 2*s.v[1] + 3*s.v[2]; }
double c_sfd(sfd_t s) { return s.a + 2*s.b + 3*s.c; }

/* Several structures and scalars: the registers run out part way, so
 * later arguments are passed in memory. Returns the number of wrong values. */
int c_mix(int a, s16_t x, double b, s24i_t y, sf3_t z, s16_t w, int c,
          s16_t v, sif_t p, double d, sif_t q, s6_t r, int64_t e, sif_t t,
          s16_t u, double f, sd4_t g, int h)
{
    int n = 0;
    n += a != 1;
    n += x.a != 2 || x.b != 3;
    n += b != 4;
    n += y.i != 5 || y.j != 6 || y.a != 7 || y.b != 8;
    n += z.x != 9 || z.y != 10 || z.z != 11;
    n += w.a != 12 || w.b != 13;
    n += c != 14;
    n += v.a != 15 || v.b != 16;
    n += p.i != 17 || p.f != 18;
    n += d != 19;
    n += q.i != 20 || q.f != 21;
    n += r.a != 22 || r.b != 23 || r.c != 24;
    n += e != 25;
    n += t.i != 26 || t.f != 27;
    n += u.a != 28 || u.b != 29;
    n += f != 30;
    n += g.a != 31 || g.b != 32 || g.c != 33 || g.d != 34;
    n += h != 35;
    return n;
}

/* A callback and four integers take five of the six System V integer
 * registers, so the 16-byte integer structure is passed in memory. Returns
 * the number of wrong values. */
int c_cb(int_fn_t cb, int a, int b, int c, int d, sll_t s)
{
    int n = 0;
    n += cb(7) != 14;
    n += a != 1 || b != 2 || c != 3 || d != 4;
    n += s.x != 5 || s.y != 6;
    return n;
}

int c_twice(int i) { return 2*i; }

/* Implemented in Fortran: they return the same checksums and then modify
 * their dummy argument, which must not change the actual argument */
double f_s16(s16_t s);
double f_s24(s24_t s);
double f_s24i(s24i_t s);
double f_sif(sif_t s);
double f_si4(si4_t s);
double f_s6(s6_t s);
double f_sf3(sf3_t s);
double f_sd4(sd4_t s);
double f_s40(s40_t s);
double f_snest(snest_t s);
double f_sarr(sarr_t s);
double f_sdarr(sdarr_t s);
double f_sfd(sfd_t s);
int f_mix(int a, s16_t x, double b, s24i_t y, sf3_t z, s16_t w, int c,
          s16_t v, sif_t p, double d, sif_t q, s6_t r, int64_t e, sif_t t,
          s16_t u, double f, sd4_t g, int h);
int f_cb(int_fn_t cb, int a, int b, int c, int d, sll_t s);

/* Calls the Fortran procedures by value; returns the number of errors */
int c_call_fortran(void)
{
    int n = 0;
    s16_t s16 = {1, 2};
    s24_t s24 = {1, 2, 3};
    s24i_t s24i = {1, 2, 3, 4};
    sif_t sif = {1, 2};
    si4_t si4 = {7};
    s6_t s6 = {1, 2, 3};
    sf3_t sf3 = {1, 2, 3};
    sd4_t sd4 = {1, 2, 3, 4};
    s40_t s40 = {1, 2, 3, 4, 5};
    snest_t snest = {{1, 2}, 3};
    sarr_t sarr = {{1, 2}, 3};
    sdarr_t sdarr = {{1, 2, 3}};
    sfd_t sfd = {1, 2, 3};
    s16_t x = {2, 3}, w = {12, 13}, v = {15, 16}, u = {28, 29};
    s24i_t y = {5, 6, 7, 8};
    sf3_t z = {9, 10, 11};
    sif_t p = {17, 18}, q = {20, 21}, t = {26, 27};
    s6_t r = {22, 23, 24};
    sd4_t g = {31, 32, 33, 34};
    sll_t sll = {5, 6};

    n += f_s16(s16) != 5;
    n += f_s24(s24) != 14;
    n += f_s24i(s24i) != 30;
    n += f_sif(sif) != 5;
    n += f_si4(si4) != 7;
    n += f_s6(s6) != 14;
    n += f_sf3(sf3) != 14;
    n += f_sd4(sd4) != 30;
    n += f_s40(s40) != 55;
    n += f_snest(snest) != 14;
    n += f_sarr(sarr) != 14;
    n += f_sdarr(sdarr) != 14;
    n += f_sfd(sfd) != 14;
    n += f_mix(1, x, 4, y, z, w, 14, v, p, 19, q, r, 25, t, u, 30, g, 35);
    n += f_cb(c_twice, 1, 2, 3, 4, sll);

    /* The Fortran procedures modified their copies only */
    n += s16.a != 1 || s16.b != 2;
    n += s24.a != 1 || s24.b != 2 || s24.c != 3;
    n += s24i.i != 1 || s24i.j != 2 || s24i.a != 3 || s24i.b != 4;
    n += sif.i != 1 || sif.f != 2;
    n += si4.i != 7;
    n += s6.a != 1 || s6.b != 2 || s6.c != 3;
    n += sf3.x != 1 || sf3.y != 2 || sf3.z != 3;
    n += sd4.a != 1 || sd4.d != 4;
    n += s40.n != 1 || s40.d != 5;
    n += snest.p.x != 1 || snest.z != 3;
    n += sarr.v[0] != 1 || sarr.n != 3;
    n += sdarr.v[0] != 1 || sdarr.v[2] != 3;
    n += sfd.a != 1 || sfd.c != 3;
    n += x.a != 2 || g.d != 34 || r.c != 24 || u.b != 29;
    n += sll.x != 5 || sll.y != 6;
    return n;
}
