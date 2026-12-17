#include <stddef.h>
#include <string.h>
#include "ISO_Fortran_binding.h"

typedef struct { double x; int i; char s[3]; } rec_t;

/* The elem_len argument is ignored for a non-character part: the result
   keeps the element size of its type, sizeof(int). */
int select_int_part(CFI_cdesc_t *a) {
    CFI_CDESC_T(1) part_raw;
    CFI_cdesc_t *part = (CFI_cdesc_t *) &part_raw;
    if (CFI_establish(part, NULL, CFI_attribute_other, CFI_type_int, 0, 1,
            NULL) != CFI_SUCCESS) return 1;
    if (part->elem_len != sizeof(int)) return 2;
    if (CFI_select_part(part, a, offsetof(rec_t, i), 0) != CFI_SUCCESS)
        return 3;
    if (part->elem_len != sizeof(int)) return 4;
    if (part->dim[0].extent != 3) return 5;
    if (part->dim[0].sm != (CFI_index_t) sizeof(rec_t)) return 6;
    for (CFI_index_t k = 0; k < 3; k++) {
        CFI_index_t sub[1] = {part->dim[0].lower_bound + k};
        if (*(int *) CFI_address(part, sub) != 8 + k) return 7;
    }
    return 0;
}

/* Same for a double part, with a nonzero elem_len argument that differs
   from sizeof(double). */
int select_double_part(CFI_cdesc_t *a) {
    CFI_CDESC_T(1) part_raw;
    CFI_cdesc_t *part = (CFI_cdesc_t *) &part_raw;
    if (CFI_establish(part, NULL, CFI_attribute_other, CFI_type_double, 0, 1,
            NULL) != CFI_SUCCESS) return 1;
    if (CFI_select_part(part, a, offsetof(rec_t, x), 1) != CFI_SUCCESS)
        return 2;
    if (part->elem_len != sizeof(double)) return 3;
    for (CFI_index_t k = 0; k < 3; k++) {
        CFI_index_t sub[1] = {part->dim[0].lower_bound + k};
        if (*(double *) CFI_address(part, sub) != 1.5 + k) return 4;
    }
    return 0;
}

/* For a character part the elem_len argument gives the element length. */
int select_char_part(CFI_cdesc_t *a) {
    static const char *expected[3] = {"abc", "def", "ghi"};
    CFI_CDESC_T(1) part_raw;
    CFI_cdesc_t *part = (CFI_cdesc_t *) &part_raw;
    if (CFI_establish(part, NULL, CFI_attribute_other, CFI_type_char, 1, 1,
            NULL) != CFI_SUCCESS) return 1;
    if (CFI_select_part(part, a, offsetof(rec_t, s), 3) != CFI_SUCCESS)
        return 2;
    if (part->elem_len != 3) return 3;
    for (CFI_index_t k = 0; k < 3; k++) {
        CFI_index_t sub[1] = {part->dim[0].lower_bound + k};
        if (memcmp(CFI_address(part, sub), expected[k], 3) != 0) return 4;
    }
    return 0;
}
