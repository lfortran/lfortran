#include <stddef.h>
#include <ISO_Fortran_binding.h>

/* 1 if d describes the data at `first` with the given elem_len, rank,
   extents and byte strides (sm), 0 otherwise. */
int assumed_type_bindc_desc_01_check(const CFI_cdesc_t *d, const void *first,
    size_t elem_len, int rank, const CFI_index_t *extent,
    const CFI_index_t *sm)
{
    if (d->base_addr != first) return 0;
    if (d->elem_len != elem_len || d->rank != rank) return 0;
    for (int i = 0; i < rank; i++) {
        if (d->dim[i].extent != extent[i] || d->dim[i].sm != sm[i]) return 0;
    }
    return 1;
}

/* The sum of the elements of a rank-1 or rank-2 int or double array. */
double assumed_type_bindc_desc_01_sum(const CFI_cdesc_t *d)
{
    CFI_index_t n2 = d->rank > 1 ? d->dim[1].extent : 1;
    CFI_index_t sm2 = d->rank > 1 ? d->dim[1].sm : 0;
    double s = 0;
    for (CFI_index_t j = 0; j < n2; j++) {
        for (CFI_index_t i = 0; i < d->dim[0].extent; i++) {
            const char *p = (const char *) d->base_addr
                + i * d->dim[0].sm + j * sm2;
            if (d->elem_len == sizeof(double)) {
                s += *(const double *) p;
            } else {
                s += *(const int *) p;
            }
        }
    }
    return s;
}

/* Calls the Fortran bind(c) procedure assumed_type_bindc_desc_01_sum_c with a C
   descriptor of the C array {2, 3, 4}. */
int assumed_type_bindc_desc_01_sum_c(const CFI_cdesc_t *d);

int assumed_type_bindc_desc_01_from_c(void)
{
    static int v[3] = {2, 3, 4};
    CFI_CDESC_T(1) d;
    CFI_index_t extent[1] = {3};
    CFI_cdesc_t *dp = (CFI_cdesc_t *) &d;
    if (CFI_establish(dp, v, CFI_attribute_other, CFI_type_int, sizeof(int),
            1, extent) != CFI_SUCCESS) return -1;
    return assumed_type_bindc_desc_01_sum_c(dp);
}

/* Fortran bind(c) procedures with type(*) assumed-shape dummies:
   1000 * the first element + 10 * the extents (100 * the first one for
   rank 2), plus 1 if contiguous; assumed_type_bindc_desc_01_info_opt gives -1 for an
   absent (NULL) argument. */
int assumed_type_bindc_desc_01_info1(const CFI_cdesc_t *d);
int assumed_type_bindc_desc_01_info2(const CFI_cdesc_t *d);
int assumed_type_bindc_desc_01_info_opt(const CFI_cdesc_t *d);

/* Calls them with C descriptors of the C array v = {1, ..., 12}, as a whole
   (rank 1 and as a 3 x 4 matrix) and as sections made by CFI_section.
   Returns 1 if all results are right, else a negative error code. */
int assumed_type_bindc_desc_01_info_from_c(void)
{
    static int v[12];
    for (int i = 0; i < 12; i++) v[i] = i + 1;

    CFI_CDESC_T(1) d1, s1;
    CFI_cdesc_t *p1 = (CFI_cdesc_t *) &d1, *q1 = (CFI_cdesc_t *) &s1;
    CFI_index_t e1[1] = {12};
    if (CFI_establish(p1, v, CFI_attribute_other, CFI_type_int, sizeof(int),
            1, e1) != CFI_SUCCESS) return -1;
    /* v[1], v[4], v[7], v[10] */
    CFI_index_t lb1[1] = {1}, ub1[1] = {10}, st1[1] = {3};
    if (CFI_establish(q1, NULL, CFI_attribute_other, CFI_type_int,
            sizeof(int), 1, NULL) != CFI_SUCCESS) return -2;
    if (CFI_section(q1, p1, lb1, ub1, st1) != CFI_SUCCESS) return -3;
    if (assumed_type_bindc_desc_01_info1(p1) != 1121) return -4;
    if (assumed_type_bindc_desc_01_info1(q1) != 2040) return -5;

    CFI_CDESC_T(2) d2, s2, c2;
    CFI_cdesc_t *p2 = (CFI_cdesc_t *) &d2, *q2 = (CFI_cdesc_t *) &s2,
        *r2 = (CFI_cdesc_t *) &c2;
    CFI_index_t e2[2] = {3, 4};
    if (CFI_establish(p2, v, CFI_attribute_other, CFI_type_int, sizeof(int),
            2, e2) != CFI_SUCCESS) return -6;
    /* Rows 1:2 of columns 0 and 2 */
    CFI_index_t lb2[2] = {1, 0}, ub2[2] = {2, 3}, st2[2] = {1, 2};
    if (CFI_establish(q2, NULL, CFI_attribute_other, CFI_type_int,
            sizeof(int), 2, NULL) != CFI_SUCCESS) return -7;
    if (CFI_section(q2, p2, lb2, ub2, st2) != CFI_SUCCESS) return -8;
    /* Columns 1:2, contiguous */
    CFI_index_t lb3[2] = {0, 1}, ub3[2] = {2, 2}, st3[2] = {1, 1};
    if (CFI_establish(r2, NULL, CFI_attribute_other, CFI_type_int,
            sizeof(int), 2, NULL) != CFI_SUCCESS) return -9;
    if (CFI_section(r2, p2, lb3, ub3, st3) != CFI_SUCCESS) return -10;
    if (assumed_type_bindc_desc_01_info2(p2) != 1341) return -11;
    if (assumed_type_bindc_desc_01_info2(q2) != 2220) return -12;
    if (assumed_type_bindc_desc_01_info2(r2) != 4321) return -13;

    if (assumed_type_bindc_desc_01_info_opt(NULL) != -1) return -14;
    if (assumed_type_bindc_desc_01_info_opt(q1) != 2040) return -15;
    return 1;
}
