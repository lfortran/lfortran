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
