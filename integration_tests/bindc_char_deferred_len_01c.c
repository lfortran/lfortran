#include <ISO_Fortran_binding.h>
#include <string.h>

int bcdl01_f_ptr(CFI_cdesc_t *s);
void bcdl01_f_alloc(CFI_cdesc_t *s);
int bcdl01_f_opt_alloc(CFI_cdesc_t *s);
int bcdl01_f_opt_ptr(CFI_cdesc_t *s);

/* Checks a rank-0 C descriptor of a deferred-length character pointer
   (alloc == 0) or allocatable (alloc == 1): disassociated or unallocated if
   expect is NULL, otherwise describing the characters of expect. */
int bcdl01_c_check(CFI_cdesc_t *s, int alloc, const char *expect) {
    if (s == NULL) return 1;
    if (s->rank != 0) return 2;
    if (s->type != CFI_type_char) return 3;
    if (s->attribute != (alloc ? CFI_attribute_allocatable
            : CFI_attribute_pointer)) return 4;
    if (expect == NULL) return s->base_addr == NULL ? 0 : 5;
    if (s->base_addr == NULL) return 6;
    if (s->elem_len != strlen(expect)) return 7;
    if (memcmp(s->base_addr, expect, s->elem_len) != 0) return 8;
    return 0;
}

int bcdl01_c_ptr_in(CFI_cdesc_t *s) {
    if (bcdl01_c_check(s, 0, "abcdefghijklmnop") == 0) return 16;
    if (bcdl01_c_check(s, 0, NULL) == 0) return -1;
    return 0;
}

/* Associates a pointer with a C buffer, or nullifies it. */
static char xyz[3] = {'x', 'y', 'z'};
void bcdl01_c_ptr_set(CFI_cdesc_t *s, int nullify) {
    if (bcdl01_c_check(s, 0, "abcd") != 0) return;
    if (nullify) {
        s->base_addr = NULL;
    } else {
        s->base_addr = xyz;
        s->elem_len = 3;
    }
}

int bcdl01_c_alloc_in(CFI_cdesc_t *s) {
    if (bcdl01_c_check(s, 1, "Hello") == 0) return 5;
    if (bcdl01_c_check(s, 1, NULL) == 0) return -1;
    return 0;
}

/* Allocates an unallocated allocatable and fills it. */
void bcdl01_c_alloc_set(CFI_cdesc_t *s) {
    if (bcdl01_c_check(s, 1, NULL) != 0) return;
    if (CFI_allocate(s, NULL, NULL, 2) != CFI_SUCCESS) return;
    memcpy(s->base_addr, "ok", 2);
}

/* Calls Fortran procedures with C descriptors made here. */
int bcdl01_c_drive(void) {
    static char abcd[4] = {'a', 'b', 'c', 'd'};
    CFI_CDESC_T(0) p, a;
    int r;
    if (CFI_establish((CFI_cdesc_t *) &p, abcd, CFI_attribute_pointer,
            CFI_type_char, 4, 0, NULL) != CFI_SUCCESS) return 1;
    r = bcdl01_f_ptr((CFI_cdesc_t *) &p);
    if (r != 4) return 2;
    if (bcdl01_c_check((CFI_cdesc_t *) &p, 0, "qrstuv") != 0) return 3;
    if (CFI_establish((CFI_cdesc_t *) &p, NULL, CFI_attribute_pointer,
            CFI_type_char, 0, 0, NULL) != CFI_SUCCESS) return 4;
    r = bcdl01_f_ptr((CFI_cdesc_t *) &p);
    if (r != -1) return 5;
    if (bcdl01_c_check((CFI_cdesc_t *) &p, 0, "qrstuv") != 0) return 6;

    if (CFI_establish((CFI_cdesc_t *) &a, NULL, CFI_attribute_allocatable,
            CFI_type_char, 3, 0, NULL) != CFI_SUCCESS) return 7;
    if (CFI_allocate((CFI_cdesc_t *) &a, NULL, NULL, 3) != CFI_SUCCESS)
        return 8;
    memcpy(a.base_addr, "abc", 3);
    bcdl01_f_alloc((CFI_cdesc_t *) &a);
    if (bcdl01_c_check((CFI_cdesc_t *) &a, 1, "a longer string") != 0)
        return 9;
    if (CFI_deallocate((CFI_cdesc_t *) &a) != CFI_SUCCESS) return 10;
    return 0;
}

/* Calls Fortran procedures with optional dummies: absent (NULL), and an
   unallocated allocatable and a disassociated pointer, which are present. */
int bcdl01_c_drive_opt(void) {
    CFI_CDESC_T(0) p, a;
    if (bcdl01_f_opt_alloc(NULL) != 0) return 1;
    if (bcdl01_f_opt_ptr(NULL) != 0) return 2;
    if (CFI_establish((CFI_cdesc_t *) &a, NULL, CFI_attribute_allocatable,
            CFI_type_char, 0, 0, NULL) != CFI_SUCCESS) return 3;
    if (bcdl01_f_opt_alloc((CFI_cdesc_t *) &a) != 1) return 4;
    if (bcdl01_c_check((CFI_cdesc_t *) &a, 1, "made") != 0) return 5;
    if (CFI_deallocate((CFI_cdesc_t *) &a) != CFI_SUCCESS) return 9;
    if (CFI_establish((CFI_cdesc_t *) &p, NULL, CFI_attribute_pointer,
            CFI_type_char, 0, 0, NULL) != CFI_SUCCESS) return 6;
    if (bcdl01_f_opt_ptr((CFI_cdesc_t *) &p) != 1) return 7;
    if (bcdl01_c_check((CFI_cdesc_t *) &p, 0, "qrstuv") != 0) return 8;
    return 0;
}
