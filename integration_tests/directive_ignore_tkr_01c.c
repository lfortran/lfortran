#include <ISO_Fortran_binding.h>
#include <stdint.h>

void check_cfi_elem_len_and_sum_c(CFI_cdesc_t *desc, int32_t *out_elem_len,
        int32_t *out_rank, double *out_sum) {
    *out_elem_len = (int32_t)desc->elem_len;
    *out_rank = (int32_t)desc->rank;
    double s = 0.0;
    if (desc->elem_len == 8 && desc->rank == 2) {
        const char *base = (const char *)desc->base_addr;
        for (CFI_index_t j = 0; j < desc->dim[1].extent; j++) {
            for (CFI_index_t i = 0; i < desc->dim[0].extent; i++) {
                const double *p = (const double *)(base + i * desc->dim[0].sm
                    + j * desc->dim[1].sm);
                s += *p;
            }
        }
    }
    *out_sum = s;
}

int32_t sum_bytes_c(const void *buf, int32_t n) {
    const unsigned char *p = (const unsigned char *)buf;
    int32_t s = 0;
    for (int32_t i = 0; i < n; i++) s += (int32_t)p[i];
    return s;
}

double sum_f64_tkr_c(const void *buf, int32_t n) {
    const double *p = (const double *)buf;
    double s = 0.0;
    for (int32_t i = 0; i < n; i++) s += p[i];
    return s;
}

int32_t sum_i32_tkr_c(const void *buf, int32_t n) {
    const int32_t *p = (const int32_t *)buf;
    int32_t s = 0;
    for (int32_t i = 0; i < n; i++) s += p[i];
    return s;
}

void fill_f64_tkr_c(void *buf, int32_t n, double base) {
    double *p = (double *)buf;
    for (int32_t i = 0; i < n; i++) p[i] = base + (double)(i + 1);
}

int32_t check_cfi_opt_tk_c(CFI_cdesc_t *desc, int32_t *out_elem_len, double *out_sum) {
    if (!desc) {
        *out_elem_len = -1;
        *out_sum = 0.0;
        return 0;
    }
    *out_elem_len = (int32_t)desc->elem_len;
    double s = 0.0;
    if (desc->elem_len == 8 && desc->rank == 2 && desc->base_addr) {
        const char *base = (const char *)desc->base_addr;
        for (CFI_index_t j = 0; j < desc->dim[1].extent; j++) {
            for (CFI_index_t i = 0; i < desc->dim[0].extent; i++) {
                const double *p = (const double *)(base + i * desc->dim[0].sm
                    + j * desc->dim[1].sm);
                s += *p;
            }
        }
    }
    *out_sum = s;
    return 1;
}

int32_t opt_check_tkr_c(const void *buf) {
    if (!buf) return 0;
    return (int32_t)(*(const double *)buf);
}
