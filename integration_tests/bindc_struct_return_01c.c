/*
 * C side of bindc_struct_return_01: interoperable derived types returned by
 * value from bind(c) functions in both directions. Covers the return classes
 * of the x86-64 (System V and Windows) and AArch64 C ABIs: single-field
 * pointer/scalar structs, non-power-of-two small structs, mixed 8- and
 * 16-byte aggregates, homogeneous floating-point aggregates, and large
 * aggregates returned via sret (including combined with VALUE struct args).
 */
#include <stdint.h>

int bsr01_banana[2] = { 23, 42 };

typedef struct { void *p; } sptr_t;
typedef struct { signed char a; } si1_t;
typedef struct { short a; } si2_t;
typedef struct { signed char a, b, c; } s3_t;
typedef struct { int32_t a; } si4_t;
typedef struct { signed char a; short b; signed char c; } s6_t;
typedef struct { int64_t a; } si8_t;
typedef struct { int32_t i; float f; } sif_t;
typedef struct { float a; } sf1_t;
typedef struct { float x, y; } sf2_t;
typedef struct { float x, y, z; } sf3_t;
typedef struct { sf2_t o; float w, h; } srect_t;
typedef struct { float a, b, c, d, e; } sf5_t;
typedef struct { double a; } sd1_t;
typedef struct { double a, b; } sd2_t;
typedef struct { double v[3]; } sd3_t;
typedef struct { double a, b, c, d; } sd4_t;
typedef struct { double a, b, c, d, e; } sd5_t;
typedef struct { int32_t a, b, c; } si3_t;
typedef struct { double a; int32_t b; } sdi_t;
typedef struct { int32_t a; double b; } sid_t;
typedef struct { float a, b; double c; } sfd_t;
typedef struct { int64_t a, b; } sll2_t;
typedef struct { int64_t a, b, c; } sll3_t;

sptr_t bsr01_c_ptr(int idx, int ofs) {
    sptr_t r = { bsr01_banana + idx - ofs };
    return r;
}

si1_t bsr01_c_i1(signed char a) { si1_t r = { a }; return r; }
si2_t bsr01_c_i2(short a) { si2_t r = { a }; return r; }
s3_t bsr01_c_s3(signed char a, signed char b, signed char c) {
    s3_t r = { a, b, c };
    return r;
}
si4_t bsr01_c_i4(int32_t a) { si4_t r = { a }; return r; }
s6_t bsr01_c_s6(signed char a, short b, signed char c) {
    s6_t r = { a, b, c };
    return r;
}
si8_t bsr01_c_i8(int64_t a) { si8_t r = { a }; return r; }
sif_t bsr01_c_if(int32_t i, float f) { sif_t r = { i, f }; return r; }
sf1_t bsr01_c_f1(float a) { sf1_t r = { a }; return r; }
sf2_t bsr01_c_f2(float x, float y) { sf2_t r = { x, y }; return r; }
sf3_t bsr01_c_f3(float x, float y, float z) { sf3_t r = { x, y, z }; return r; }
srect_t bsr01_c_rect(float ox, float oy, float w, float h) {
    srect_t r = { { ox, oy }, w, h };
    return r;
}
sf5_t bsr01_c_f5(float a, float b, float c, float d, float e) {
    sf5_t r = { a, b, c, d, e };
    return r;
}
sd1_t bsr01_c_d1(double a) { sd1_t r = { a }; return r; }
sd2_t bsr01_c_d2(double a, double b) { sd2_t r = { a, b }; return r; }
sd3_t bsr01_c_d3(double a, double b, double c) {
    sd3_t r = { { a, b, c } };
    return r;
}
sd4_t bsr01_c_d4(double a, double b, double c, double d) {
    sd4_t r = { a, b, c, d };
    return r;
}
sd5_t bsr01_c_d5(double a, double b, double c, double d, double e) {
    sd5_t r = { a, b, c, d, e };
    return r;
}
si3_t bsr01_c_i3(int32_t a, int32_t b, int32_t c) {
    si3_t r = { a, b, c };
    return r;
}
sdi_t bsr01_c_di(double a, int32_t b) { sdi_t r = { a, b }; return r; }
sid_t bsr01_c_id(int32_t a, double b) { sid_t r = { a, b }; return r; }
sfd_t bsr01_c_fd(float a, float b, double c) { sfd_t r = { a, b, c }; return r; }
sll2_t bsr01_c_ll2(int64_t a, int64_t b) { sll2_t r = { a, b }; return r; }
sll3_t bsr01_c_ll3(int64_t a, int64_t b, int64_t c) {
    sll3_t r = { a, b, c };
    return r;
}

sf2_t bsr01_c_add_f2(sf2_t a, sf2_t b) {
    sf2_t r = { a.x + b.x, a.y + b.y };
    return r;
}

/* sret return combined with 4 int args and a 16-byte VALUE struct arg:
 * on x86-64 System V, sret takes rdi leaving 5 int regs, so after 4 ints
 * only 1 int reg remains and sll2_t (needing 2) must be passed byval. */
sll3_t bsr01_c_sret_with_val(int a, int b, int c, int d, sll2_t s) {
    sll3_t r = { (int64_t)(a + b) + s.a, (int64_t)(c + d) + s.b, s.a * s.b };
    return r;
}

/* Fortran bind(c) implementations called from C */
sptr_t bsr01_f_ptr(int idx, int ofs);
si1_t bsr01_f_i1(signed char a);
s3_t bsr01_f_s3(signed char a, signed char b, signed char c);
s6_t bsr01_f_s6(signed char a, short b, signed char c);
sif_t bsr01_f_if(int32_t i, float f);
sf1_t bsr01_f_f1(float a);
sf3_t bsr01_f_f3(float x, float y, float z);
srect_t bsr01_f_rect(float ox, float oy, float w, float h);
sf5_t bsr01_f_f5(float a, float b, float c, float d, float e);
sd1_t bsr01_f_d1(double a);
sd2_t bsr01_f_d2(double a, double b);
sd3_t bsr01_f_d3(double a, double b, double c);
sd4_t bsr01_f_d4(double a, double b, double c, double d);
sd5_t bsr01_f_d5(double a, double b, double c, double d, double e);
si3_t bsr01_f_i3(int32_t a, int32_t b, int32_t c);
sdi_t bsr01_f_di(double a, int32_t b);
sid_t bsr01_f_id(int32_t a, double b);
sfd_t bsr01_f_fd(float a, float b, double c);
sll2_t bsr01_f_ll2(int64_t a, int64_t b);
sll3_t bsr01_f_ll3(int64_t a, int64_t b, int64_t c);
sll3_t bsr01_f_sret_with_val(int a, int b, int c, int d, sll2_t s);

int bsr01_c_call_fortran(void) {
    int n = 0;

    sptr_t sp = bsr01_f_ptr(2, 1);
    n += (sp.p != (void *)(bsr01_banana + 1));

    si1_t i1 = bsr01_f_i1(-7);
    n += (i1.a != -7);

    s3_t s3 = bsr01_f_s3(1, -2, 3);
    n += (s3.a != 1 || s3.b != -2 || s3.c != 3);

    s6_t s6 = bsr01_f_s6(5, 1024, -9);
    n += (s6.a != 5 || s6.b != 1024 || s6.c != -9);

    sif_t sif = bsr01_f_if(11, 2.5f);
    n += (sif.i != 11 || sif.f != 2.5f);

    sf1_t f1 = bsr01_f_f1(3.25f);
    n += (f1.a != 3.25f);

    sf3_t f3 = bsr01_f_f3(1.0f, 2.0f, 3.0f);
    n += (f3.x != 1.0f || f3.y != 2.0f || f3.z != 3.0f);

    srect_t rect = bsr01_f_rect(1.0f, 2.0f, 10.0f, 5.0f);
    n += (rect.o.x != 1.0f || rect.o.y != 2.0f || rect.w != 10.0f || rect.h != 5.0f);

    sf5_t f5 = bsr01_f_f5(1.0f, 2.0f, 3.0f, 4.0f, 5.0f);
    n += (f5.a != 1.0f || f5.b != 2.0f || f5.c != 3.0f || f5.d != 4.0f || f5.e != 5.0f);

    sd1_t d1 = bsr01_f_d1(7.5);
    n += (d1.a != 7.5);

    sd2_t d2 = bsr01_f_d2(1.5, 2.5);
    n += (d2.a != 1.5 || d2.b != 2.5);

    sd3_t d3 = bsr01_f_d3(1.0, 2.0, 3.0);
    n += (d3.v[0] != 1.0 || d3.v[1] != 2.0 || d3.v[2] != 3.0);

    sd4_t d4 = bsr01_f_d4(1.0, 2.0, 3.0, 4.0);
    n += (d4.a != 1.0 || d4.b != 2.0 || d4.c != 3.0 || d4.d != 4.0);

    sd5_t d5 = bsr01_f_d5(1.0, 2.0, 3.0, 4.0, 5.0);
    n += (d5.a != 1.0 || d5.b != 2.0 || d5.c != 3.0 || d5.d != 4.0 || d5.e != 5.0);

    si3_t i3 = bsr01_f_i3(10, 20, 30);
    n += (i3.a != 10 || i3.b != 20 || i3.c != 30);

    sdi_t di = bsr01_f_di(4.5, 99);
    n += (di.a != 4.5 || di.b != 99);

    sid_t id = bsr01_f_id(88, 6.25);
    n += (id.a != 88 || id.b != 6.25);

    sfd_t fd = bsr01_f_fd(1.5f, 2.5f, 3.5);
    n += (fd.a != 1.5f || fd.b != 2.5f || fd.c != 3.5);

    sll2_t ll2 = bsr01_f_ll2(10000000000LL, -20000000000LL);
    n += (ll2.a != 10000000000LL || ll2.b != -20000000000LL);

    sll3_t ll3 = bsr01_f_ll3(100, 200, 300);
    n += (ll3.a != 100 || ll3.b != 200 || ll3.c != 300);

    sll2_t sv = { 5, 6 };
    sll3_t r = bsr01_f_sret_with_val(1, 2, 3, 4, sv);
    n += (r.a != 8 || r.b != 13 || r.c != 30);

    return n;
}
