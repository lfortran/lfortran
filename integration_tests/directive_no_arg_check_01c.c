#include <stdint.h>
#include <stddef.h>
#include <string.h>

typedef struct {
    int32_t a;
    double b;
} c_pair_t;

float sum_f32_c(const void *buf, int32_t n) {
    const float *p = (const float *)buf;
    float s = 0.0f;
    for (int32_t i = 0; i < n; i++) s += p[i];
    return s;
}

double sum_f64_c(const void *buf, int32_t n) {
    const double *p = (const double *)buf;
    double s = 0.0;
    for (int32_t i = 0; i < n; i++) s += p[i];
    return s;
}

int32_t sum_i32_c(const void *buf, int32_t n) {
    const int32_t *p = (const int32_t *)buf;
    int32_t s = 0;
    for (int32_t i = 0; i < n; i++) s += p[i];
    return s;
}

int64_t sum_i64_c(const void *buf, int32_t n) {
    const int64_t *p = (const int64_t *)buf;
    int64_t s = 0;
    for (int32_t i = 0; i < n; i++) s += p[i];
    return s;
}

void scale_f64_c(void *buf, int32_t n, double factor) {
    double *p = (double *)buf;
    for (int32_t i = 0; i < n; i++) p[i] *= factor;
}

void fill_f64_c(void *buf, int32_t n, double base) {
    double *p = (double *)buf;
    for (int32_t i = 0; i < n; i++) p[i] = base + (double)(i + 1);
}

int32_t check_chars_c(const void *buf, int32_t n) {
    const unsigned char *p = (const unsigned char *)buf;
    int32_t s = 0;
    for (int32_t i = 0; i < n; i++) s += (int32_t)p[i];
    return s;
}

void modify_chars_c(void *buf, int32_t n) {
    unsigned char *p = (unsigned char *)buf;
    for (int32_t i = 0; i < n; i++) p[i] = (unsigned char)(p[i] + 1);
}

double sum_c_pair_c(const void *buf, int32_t n) {
    const c_pair_t *p = (const c_pair_t *)buf;
    double s = 0.0;
    for (int32_t i = 0; i < n; i++) s += (double)p[i].a + p[i].b;
    return s;
}

c_pair_t make_c_pair_c(const void *buf) {
    const c_pair_t *p = (const c_pair_t *)buf;
    c_pair_t out;
    out.a = p->a + 10;
    out.b = p->b * 2.0;
    return out;
}

int32_t opt_check_c(const void *buf) {
    if (buf == NULL) return 0;
    return (int32_t)(*((const double *)buf));
}

int32_t check_flat_str_struct_c(const void *buf) {
    const unsigned char *p = (const unsigned char *)buf;
    int32_t tag = 0;
    memcpy(&tag, p, sizeof(int32_t));
    int32_t sum = tag;
    for (int i = 0; i < 4; i++) {
        sum += (int32_t)p[4 + i];
    }
    return sum;
}

void modify_flat_str_struct_c(void *buf) {
    unsigned char *p = (unsigned char *)buf;
    int32_t tag = 0;
    memcpy(&tag, p, sizeof(int32_t));
    tag += 5;
    memcpy(p, &tag, sizeof(int32_t));
    for (int i = 0; i < 4; i++) {
        p[4 + i] = (unsigned char)(p[4 + i] + 1);
    }
}
