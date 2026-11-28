#include <ISO_Fortran_binding.h>
#include <stddef.h>

int select_rank_57_sum3(CFI_cdesc_t *x);

int select_rank_57_c_shape(CFI_cdesc_t *x)
{
    int rank = x->rank;
    int first = (int)x->dim[0].extent;
    int shape = 100 * rank + (rank > 1 ? first : -1);
    return x->dim[rank - 1].extent == -1 ? shape : -shape;
}

int select_rank_57_c_call(void)
{
    static int a[3] = {8, 9, 10};
    CFI_CDESC_T(1) d;
    CFI_cdesc_t *x = (CFI_cdesc_t *)&d;
    CFI_index_t extents[1] = {-1};
    if (CFI_establish(x, a, CFI_attribute_other, CFI_type_int, 0, 1,
            extents) != CFI_SUCCESS) return -3;
    return select_rank_57_sum3(x);
}
