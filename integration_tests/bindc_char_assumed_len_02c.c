#include <ISO_Fortran_binding.h>
#include <string.h>

int bcal02_f_len(CFI_cdesc_t *s);
int bcal02_f_len_default(CFI_cdesc_t *s);
int bcal02_f_opt(CFI_cdesc_t *s);
void bcal02_f_out(CFI_cdesc_t *s);

static const char *expected[] = {"", "abcdefghijklmnop", "text/html",
    "abc!", "cde"};

int bcal02_c_check(CFI_cdesc_t *s, int id) {
    size_t n = strlen(expected[id]);
    if (s == NULL) return 1;
    if (s->rank != 0) return 2;
    if (s->type != CFI_type_char) return 3;
    if (s->attribute != CFI_attribute_other) return 4;
    if (s->elem_len != n) return 5;
    if (memcmp(s->base_addr, expected[id], n) != 0) return 6;
    return 0;
}

void bcal02_c_fill(CFI_cdesc_t *s) {
    char *p = (char *) s->base_addr;
    size_t i;
    for (i = 0; i < s->elem_len; i++) p[i] = (char) ('A' + i);
}

static int establish(CFI_cdesc_t *d, char *base, size_t len) {
    return CFI_establish(d, base, CFI_attribute_other, CFI_type_char, len, 0,
        NULL);
}

int bcal02_c_drive(void) {
    char abcd[4] = {'a', 'b', 'c', 'd'};
    char out[5] = {'?', '?', '?', '?', '?'};
    CFI_CDESC_T(0) d;
    if (establish((CFI_cdesc_t *) &d, abcd, 4) != CFI_SUCCESS) return 1;
    if (bcal02_f_len_default((CFI_cdesc_t *) &d) != 4) return 2;
    if (bcal02_f_len((CFI_cdesc_t *) &d) != 4) return 3;
    if (abcd[0] != 'X') return 4;
    if (bcal02_f_opt((CFI_cdesc_t *) &d) != 4) return 5;
    if (bcal02_f_opt(NULL) != -1) return 6;
    if (establish((CFI_cdesc_t *) &d, out, 5) != CFI_SUCCESS) return 7;
    bcal02_f_out((CFI_cdesc_t *) &d);
    if (memcmp(out, "xyz  ", 5) != 0) return 8;
    return 0;
}
