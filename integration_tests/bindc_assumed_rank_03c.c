#include "ISO_Fortran_binding.h"
#include <stddef.h>
#include <stdlib.h>

void bindc_assumed_rank_03_callee_int(CFI_cdesc_t *x, int erank, int esize,
                                      const int *eshape, const int *evals);
void bindc_assumed_rank_03_callee_ts(CFI_cdesc_t *x, int erank, int esize,
                                     const int *eshape);

void bindc_assumed_rank_03_drive(void)
{
    /* 1. Contiguous rank-1 descriptor via CFI_establish */
    {
        static int a[3] = {8, 9, 10};
        CFI_CDESC_T(1) d;
        CFI_index_t ext[1] = {3};
        int eshape[1] = {3};
        if (CFI_establish((CFI_cdesc_t *)&d, a, CFI_attribute_other,
                          CFI_type_int, 0, 1, ext) != CFI_SUCCESS) {
            exit(101);
        }
        bindc_assumed_rank_03_callee_int((CFI_cdesc_t *)&d, 1, 3, eshape, a);
        bindc_assumed_rank_03_callee_ts((CFI_cdesc_t *)&d, 1, 3, eshape);
    }

    /* 2. Contiguous rank-2 descriptor via CFI_establish */
    {
        static int a[6] = {1, 2, 3, 4, 5, 6};
        CFI_CDESC_T(2) d;
        CFI_index_t ext[2] = {2, 3};
        int eshape[2] = {2, 3};
        if (CFI_establish((CFI_cdesc_t *)&d, a, CFI_attribute_other,
                          CFI_type_int, 0, 2, ext) != CFI_SUCCESS) {
            exit(102);
        }
        bindc_assumed_rank_03_callee_int((CFI_cdesc_t *)&d, 2, 6, eshape, a);
        bindc_assumed_rank_03_callee_ts((CFI_cdesc_t *)&d, 2, 6, eshape);
    }

    /* 3. Strided rank-1 section via CFI_section */
    {
        static int a[6] = {8, 0, 9, 0, 10, 0};
        static int expected[3] = {8, 9, 10};
        CFI_CDESC_T(1) d, s;
        CFI_index_t ext[1] = {6};
        CFI_index_t lb[1] = {0}, ub[1] = {4}, st[1] = {2};
        int eshape[1] = {3};
        if (CFI_establish((CFI_cdesc_t *)&d, a, CFI_attribute_other,
                          CFI_type_int, 0, 1, ext) != CFI_SUCCESS) {
            exit(103);
        }
        if (CFI_establish((CFI_cdesc_t *)&s, NULL, CFI_attribute_other,
                          CFI_type_int, 0, 1, NULL) != CFI_SUCCESS) {
            exit(104);
        }
        if (CFI_section((CFI_cdesc_t *)&s, (CFI_cdesc_t *)&d,
                        lb, ub, st) != CFI_SUCCESS) {
            exit(105);
        }
        bindc_assumed_rank_03_callee_int((CFI_cdesc_t *)&s, 1, 3, eshape, expected);
        bindc_assumed_rank_03_callee_ts((CFI_cdesc_t *)&s, 1, 3, eshape);
    }

    /* 4. Strided rank-2 section via CFI_section */
    {
        static int a[12] = {1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12};
        static int expected[4] = {4, 6, 10, 12};
        CFI_CDESC_T(2) d, s;
        CFI_index_t ext[2] = {3, 4};
        CFI_index_t lb[2] = {0, 1}, ub[2] = {2, 3}, st[2] = {2, 2};
        int eshape[2] = {2, 2};
        if (CFI_establish((CFI_cdesc_t *)&d, a, CFI_attribute_other,
                          CFI_type_int, 0, 2, ext) != CFI_SUCCESS) {
            exit(106);
        }
        if (CFI_establish((CFI_cdesc_t *)&s, NULL, CFI_attribute_other,
                          CFI_type_int, 0, 2, NULL) != CFI_SUCCESS) {
            exit(107);
        }
        if (CFI_section((CFI_cdesc_t *)&s, (CFI_cdesc_t *)&d,
                        lb, ub, st) != CFI_SUCCESS) {
            exit(108);
        }
        bindc_assumed_rank_03_callee_int((CFI_cdesc_t *)&s, 2, 4, eshape, expected);
        bindc_assumed_rank_03_callee_ts((CFI_cdesc_t *)&s, 2, 4, eshape);
    }
}
