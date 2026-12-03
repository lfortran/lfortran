#include <ISO_Fortran_binding.h>
#include <string.h>

void bcal03_f_two(CFI_cdesc_t *s);
void bcal03_f_size(CFI_cdesc_t *s);
void bcal03_f_n(CFI_cdesc_t *s, int n);
void bcal03_f_default(CFI_cdesc_t *s);

/* Checks the rank-1 or rank-2 C descriptor `s` of a contiguous
   character(len=*) array of element length `len` holding `data`. An
   extent `ext` of -1 marks an assumed-size last dimension, which gfortran
   15 describes with the extent of the actual argument `actual` instead. */
static int check(CFI_cdesc_t *s, int rank, size_t len, const CFI_index_t *ext,
        const CFI_index_t *actual, const char *data) {
    size_t n = 1;
    if (s == NULL) return 1;
    if (s->rank != rank) return 2;
    if (s->type != CFI_type_char) return 3;
    if (s->elem_len != len) return 4;
    for (int d = 0; d < rank; d++) {
        if (s->dim[d].lower_bound != 0) return 5;
        if (s->dim[d].extent != ext[d] &&
                !(ext[d] == -1 && s->dim[d].extent == actual[d])) return 6;
        if (s->dim[d].sm != (CFI_index_t) (len * n)) return 7;
        n *= actual[d];
    }
    if (memcmp(s->base_addr, data, n * len) != 0) return 8;
    return 0;
}

/* character(kind=c_char, len=*) :: s(2) */
int bcal03_c_two(CFI_cdesc_t *s) {
    CFI_index_t ext[1] = {2};
    int r = check(s, 1, 4, ext, ext, "abcdefgh");
    if (r == 0) ((char *) s->base_addr)[4] = 'E';
    return r;
}

/* character(kind=c_char, len=*) :: s(n) */
int bcal03_c_n(CFI_cdesc_t *s, int n) {
    CFI_index_t ext[1] = {n};
    return check(s, 1, 3, ext, ext, "abcdefghi");
}

/* integer(c_int) :: n; character(kind=c_char, len=*) :: s(n - 1) */
int bcal03_c_nref(int *n, CFI_cdesc_t *s) {
    CFI_index_t ext[1] = {*n - 1};
    if (*n != 3) return 9;
    return check(s, 1, 3, ext, ext, "abcdef");
}

/* character(kind=c_char, len=*) :: s(*) */
int bcal03_c_size(CFI_cdesc_t *s) {
    CFI_index_t ext[1] = {-1}, actual[1] = {3};
    return check(s, 1, 2, ext, actual, "abcdef");
}

/* character(kind=c_char, len=*) :: s(2, *) */
int bcal03_c_size2(CFI_cdesc_t *s) {
    CFI_index_t ext[2] = {2, -1}, actual[2] = {2, 2};
    return check(s, 2, 1, ext, actual, "wxyz");
}

/* character(len=*) :: s(2) */
int bcal03_c_default(CFI_cdesc_t *s) {
    CFI_index_t ext[1] = {2};
    return check(s, 1, 5, ext, ext, "hellothere");
}

/* Calls the Fortran bind(c) procedures with C descriptors made here. */
int bcal03_c_drive(void) {
    char two[9] = "abcdefgh", size[7] = "abcdef", n3[10] = "abcdefghi";
    char def[11] = "hellothere";
    CFI_CDESC_T(1) d;
    CFI_index_t ext[1] = {2};
    CFI_establish((CFI_cdesc_t *) &d, two, CFI_attribute_other,
        CFI_type_char, 4, 1, ext);
    bcal03_f_two((CFI_cdesc_t *) &d);
    if (memcmp(two, "abcdWXYZ", 8) != 0) return 1;

    ext[0] = 3;
    CFI_establish((CFI_cdesc_t *) &d, size, CFI_attribute_other,
        CFI_type_char, 2, 1, ext);
    d.dim[0].extent = -1;
    bcal03_f_size((CFI_cdesc_t *) &d);

    ext[0] = 3;
    CFI_establish((CFI_cdesc_t *) &d, n3, CFI_attribute_other,
        CFI_type_char, 3, 1, ext);
    bcal03_f_n((CFI_cdesc_t *) &d, 3);

    ext[0] = 2;
    CFI_establish((CFI_cdesc_t *) &d, def, CFI_attribute_other,
        CFI_type_char, 5, 1, ext);
    bcal03_f_default((CFI_cdesc_t *) &d);
    return 0;
}
