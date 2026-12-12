#include <ISO_Fortran_binding.h>
#include <stdint.h>
#include <string.h>

/* Check a 1D integer C descriptor: attribute, lower_bound, extent, and
   first/last elements accessed via CFI_address using lower_bound-relative
   subscripts. Returns 0 on success, nonzero error code on mismatch. */
static int check_i32_1d(CFI_cdesc_t *d, CFI_attribute_t expected_attr,
        CFI_index_t expected_lb, CFI_index_t expected_ext,
        int32_t expected_first, int32_t expected_last) {
    if (d == NULL) return 1;
    if (d->rank != 1) return 2;
    if (d->attribute != expected_attr) return 3;
    if (d->dim[0].lower_bound != expected_lb) return 4;
    if (d->dim[0].extent != expected_ext) return 5;
    if (expected_ext > 0) {
        CFI_index_t sub[1];
        sub[0] = expected_lb;
        int32_t *first = (int32_t *)CFI_address(d, sub);
        if (first == NULL || *first != expected_first) return 6;
        sub[0] = expected_lb + expected_ext - 1;
        int32_t *last = (int32_t *)CFI_address(d, sub);
        if (last == NULL || *last != expected_last) return 7;
    }
    return 0;
}

int clbz01_check_shape_1d(CFI_cdesc_t *d, int32_t ext, int32_t first, int32_t last) {
    return check_i32_1d(d, CFI_attribute_other, 0, ext, first, last);
}

int clbz01_check_rank_1d(CFI_cdesc_t *d, int32_t ext, int32_t first, int32_t last) {
    return check_i32_1d(d, CFI_attribute_other, 0, ext, first, last);
}

int clbz01_check_typestar_1d(CFI_cdesc_t *d, int32_t ext, int32_t first, int32_t last) {
    return check_i32_1d(d, CFI_attribute_other, 0, ext, first, last);
}

int clbz01_check_shape_2d(CFI_cdesc_t *d, int32_t ext0, int32_t ext1,
        int32_t v00, int32_t v20, int32_t v12) {
    if (d == NULL) return 1;
    if (d->rank != 2) return 2;
    if (d->attribute != CFI_attribute_other) return 3;
    if (d->dim[0].lower_bound != 0 || d->dim[1].lower_bound != 0) return 4;
    if (d->dim[0].extent != ext0 || d->dim[1].extent != ext1) return 5;
    CFI_index_t sub[2];
    sub[0] = 0; sub[1] = 0;
    if (*(int32_t *)CFI_address(d, sub) != v00) return 6;
    sub[0] = 2; sub[1] = 0;
    if (*(int32_t *)CFI_address(d, sub) != v20) return 7;
    sub[0] = 1; sub[1] = 2;
    if (*(int32_t *)CFI_address(d, sub) != v12) return 8;
    return 0;
}

int clbz01_check_rank_2d(CFI_cdesc_t *d, int32_t ext0, int32_t ext1,
        int32_t v00, int32_t v20, int32_t v12) {
    return clbz01_check_shape_2d(d, ext0, ext1, v00, v20, v12);
}

static int check_char_1d(CFI_cdesc_t *d, CFI_index_t expected_ext,
        const char *expected_first, const char *expected_last) {
    if (d == NULL) return 1;
    if (d->rank != 1) return 2;
    if (d->attribute != CFI_attribute_other) return 3;
    if (d->dim[0].lower_bound != 0) return 4;
    if (d->dim[0].extent != expected_ext) return 5;
    if (d->elem_len != 2) return 6;
    CFI_index_t sub[1];
    sub[0] = 0;
    if (memcmp(CFI_address(d, sub), expected_first, 2) != 0) return 7;
    sub[0] = expected_ext - 1;
    if (memcmp(CFI_address(d, sub), expected_last, 2) != 0) return 8;
    return 0;
}

int clbz01_check_char_shape(CFI_cdesc_t *d, int32_t ext) {
    return check_char_1d(d, ext, "ab", "ef");
}

int clbz01_check_char_rank(CFI_cdesc_t *d, int32_t ext) {
    return check_char_1d(d, ext, "ab", "ef");
}

int clbz01_check_alloc_shape(CFI_cdesc_t *d, int32_t expected_lb, int32_t ext,
        int32_t first, int32_t last) {
    return check_i32_1d(d, CFI_attribute_allocatable, expected_lb, ext, first, last);
}

int clbz01_check_alloc_rank(CFI_cdesc_t *d, int32_t expected_lb, int32_t ext,
        int32_t first, int32_t last) {
    return check_i32_1d(d, CFI_attribute_allocatable, expected_lb, ext, first, last);
}

int clbz01_check_ptr_shape(CFI_cdesc_t *d, int32_t expected_lb, int32_t ext,
        int32_t first, int32_t last) {
    return check_i32_1d(d, CFI_attribute_pointer, expected_lb, ext, first, last);
}

int clbz01_check_ptr_rank(CFI_cdesc_t *d, int32_t expected_lb, int32_t ext,
        int32_t first, int32_t last) {
    return check_i32_1d(d, CFI_attribute_pointer, expected_lb, ext, first, last);
}

extern int flbz01_check_rank_from_c(CFI_cdesc_t *d, int32_t first, int32_t last);

int clbz01_call_fortran_rank(void) {
    int32_t data[4] = {101, 202, 303, 404};
    CFI_CDESC_T(1) desc;
    CFI_index_t ext[1] = {4};
    if (CFI_establish((CFI_cdesc_t *)&desc, data, CFI_attribute_other,
            CFI_type_int32_t, sizeof(int32_t), 1, ext) != CFI_SUCCESS) {
        return 1;
    }
    return flbz01_check_rank_from_c((CFI_cdesc_t *)&desc, 101, 404);
}
