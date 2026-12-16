#include <stddef.h>
#include <ISO_Fortran_binding.h>

/* Verify C descriptor fields and sum the elements (rank 0, 1, or 2,
   int or double). Returns 1 on success, or a negative error code. */
int assumed_type_bindc_desc_02_probe(const CFI_cdesc_t *d, const void *expected,
    size_t elem_len, int rank, const CFI_index_t *extent,
    const CFI_index_t *sm, double *out_sum)
{
    if (!d) return -1;
    if (d->base_addr != expected) return -2;
    if (d->elem_len != elem_len) return -3;
    if (d->rank != rank) return -4;
    for (int i = 0; i < rank; i++) {
        if (d->dim[i].extent != extent[i]) return -10 - i;
        if (d->dim[i].sm != sm[i]) return -20 - i;
    }

    double s = 0.0;
    if (rank == 0) {
        if (elem_len == sizeof(double)) {
            s = *(const double *) d->base_addr;
        } else {
            s = *(const int *) d->base_addr;
        }
    } else {
        CFI_index_t n1 = d->dim[0].extent;
        CFI_index_t sm1 = d->dim[0].sm;
        CFI_index_t n2 = rank > 1 ? d->dim[1].extent : 1;
        CFI_index_t sm2 = rank > 1 ? d->dim[1].sm : 0;
        for (CFI_index_t j = 0; j < n2; j++) {
            for (CFI_index_t i = 0; i < n1; i++) {
                const char *p = (const char *) d->base_addr + i * sm1 + j * sm2;
                if (elem_len == sizeof(double)) {
                    s += *(const double *) p;
                } else {
                    s += *(const int *) p;
                }
            }
        }
    }
    *out_sum = s;
    return 1;
}

/* Fortran bind(c) callees with type(*), dimension(..) dummies. */
int assumed_type_bindc_desc_02_check_c(const CFI_cdesc_t *d, const void *expected,
    int exp_rank, int exp_size, int exp_contig, int exp_first);
int assumed_type_bindc_desc_02_fwd_c(const CFI_cdesc_t *d, const void *expected,
    size_t elem_len, int rank, const CFI_index_t *extent,
    const CFI_index_t *sm, double *out_sum);
int assumed_type_bindc_desc_02_opt_c(const CFI_cdesc_t *d, const void *expected);

int assumed_type_bindc_desc_02_from_c(void)
{
    static int scalar_val = 42;
    static int v[12];
    for (int i = 0; i < 12; i++) v[i] = i + 1;
    static double dv[3] = {1.5, 2.5, 3.5};

    /* Rank 0 scalar */
    CFI_CDESC_T(0) d0;
    CFI_cdesc_t *p0 = (CFI_cdesc_t *) &d0;
    if (CFI_establish(p0, &scalar_val, CFI_attribute_other, CFI_type_int,
            sizeof(int), 0, NULL) != CFI_SUCCESS) return -1;
    if (assumed_type_bindc_desc_02_check_c(p0, &scalar_val, 0, 1, 1, 42) != 1) return -2;
    double sum = 0.0;
    CFI_index_t dummy_ext[1] = {0}, dummy_sm[1] = {0};
    if (assumed_type_bindc_desc_02_fwd_c(p0, &scalar_val, sizeof(int), 0,
            dummy_ext, dummy_sm, &sum) != 1 || sum != 42.0) return -3;

    /* Rank 1 whole array and strided section */
    CFI_CDESC_T(1) d1, s1;
    CFI_cdesc_t *p1 = (CFI_cdesc_t *) &d1, *q1 = (CFI_cdesc_t *) &s1;
    CFI_index_t e1[1] = {12};
    CFI_index_t sm1[1] = {(CFI_index_t) sizeof(int)};
    if (CFI_establish(p1, v, CFI_attribute_other, CFI_type_int, sizeof(int),
            1, e1) != CFI_SUCCESS) return -4;
    if (assumed_type_bindc_desc_02_check_c(p1, v, 1, 12, 1, 1) != 1) return -5;
    if (assumed_type_bindc_desc_02_fwd_c(p1, v, sizeof(int), 1, e1, sm1, &sum) != 1
            || sum != 78.0) return -6;

    /* v[1]=2, v[4]=5, v[7]=8, v[10]=11 -> sum = 26 */
    CFI_index_t lb1[1] = {1}, ub1[1] = {10}, st1[1] = {3};
    CFI_index_t se1[1] = {4}, ssm1[1] = {3 * (CFI_index_t) sizeof(int)};
    if (CFI_establish(q1, NULL, CFI_attribute_other, CFI_type_int,
            sizeof(int), 1, NULL) != CFI_SUCCESS) return -7;
    if (CFI_section(q1, p1, lb1, ub1, st1) != CFI_SUCCESS) return -8;
    if (assumed_type_bindc_desc_02_check_c(q1, &v[1], 1, 4, 0, 0) != 1) return -9;
    if (assumed_type_bindc_desc_02_fwd_c(q1, &v[1], sizeof(int), 1, se1, ssm1, &sum) != 1
            || sum != 26.0) return -10;

    /* Rank 2 whole 3x4 array and non-contiguous 2x2 section */
    CFI_CDESC_T(2) d2, s2;
    CFI_cdesc_t *p2 = (CFI_cdesc_t *) &d2, *q2 = (CFI_cdesc_t *) &s2;
    CFI_index_t e2[2] = {3, 4};
    CFI_index_t sm2[2] = {(CFI_index_t) sizeof(int), 3 * (CFI_index_t) sizeof(int)};
    if (CFI_establish(p2, v, CFI_attribute_other, CFI_type_int, sizeof(int),
            2, e2) != CFI_SUCCESS) return -11;
    if (assumed_type_bindc_desc_02_check_c(p2, v, 2, 12, 1, 1) != 1) return -12;
    if (assumed_type_bindc_desc_02_fwd_c(p2, v, sizeof(int), 2, e2, sm2, &sum) != 1
            || sum != 78.0) return -13;

    /* Rows 1:2 of columns 0 and 2 -> v[1]=2, v[2]=3, v[7]=8, v[8]=9 -> sum = 22 */
    CFI_index_t lb2[2] = {1, 0}, ub2[2] = {2, 3}, st2[2] = {1, 2};
    CFI_index_t se2[2] = {2, 2};
    CFI_index_t ssm2[2] = {(CFI_index_t) sizeof(int), 6 * (CFI_index_t) sizeof(int)};
    if (CFI_establish(q2, NULL, CFI_attribute_other, CFI_type_int,
            sizeof(int), 2, NULL) != CFI_SUCCESS) return -14;
    if (CFI_section(q2, p2, lb2, ub2, st2) != CFI_SUCCESS) return -15;
    if (assumed_type_bindc_desc_02_check_c(q2, &v[1], 2, 4, 0, 0) != 1) return -16;
    if (assumed_type_bindc_desc_02_fwd_c(q2, &v[1], sizeof(int), 2, se2, ssm2, &sum) != 1
            || sum != 22.0) return -17;

    /* Double array (elem_len = sizeof(double)) */
    CFI_CDESC_T(1) dd;
    CFI_cdesc_t *pd = (CFI_cdesc_t *) &dd;
    CFI_index_t ed[1] = {3}, smd[1] = {(CFI_index_t) sizeof(double)};
    if (CFI_establish(pd, dv, CFI_attribute_other, CFI_type_double,
            sizeof(double), 1, ed) != CFI_SUCCESS) return -18;
    if (assumed_type_bindc_desc_02_fwd_c(pd, dv, sizeof(double), 1, ed, smd, &sum) != 1
            || sum != 7.5) return -19;

    /* Optional absent (NULL) and present */
    if (assumed_type_bindc_desc_02_opt_c(NULL, NULL) != 0) return -20;
    if (assumed_type_bindc_desc_02_opt_c(p1, v) != 1) return -21;

    return 1;
}
