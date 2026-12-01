#include <stdlib.h>
#include "ISO_Fortran_binding.h"

void check1(CFI_cdesc_t *d, int first, int n);
void check2(CFI_cdesc_t *d, int n1, int n2);

/* C descriptors made by CFI_establish have lower bounds 0 */
void call_from_c(void) {
    int x[4] = {21, 22, 23, 24};
    int y[6] = {0, 0, 0, 0, 0, 0};
    CFI_CDESC_T(1) d1;
    CFI_CDESC_T(2) d2;
    CFI_index_t e1[1] = {4};
    CFI_index_t e2[2] = {2, 3};
    CFI_establish((CFI_cdesc_t *)&d1, x, CFI_attribute_other, CFI_type_int,
        sizeof(int), 1, e1);
    check1((CFI_cdesc_t *)&d1, 21, 4);
    CFI_establish((CFI_cdesc_t *)&d2, y, CFI_attribute_other, CFI_type_int,
        sizeof(int), 2, e2);
    check2((CFI_cdesc_t *)&d2, 2, 3);
    if (y[0] != -1 || y[5] != -2) exit(20);
}
