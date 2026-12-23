#include <stddef.h>

typedef struct {
    int x;
    int y;
} pair_t;

void check_opt_scalars_(int *a, double *b, int *c,
                        int *out_a, int *out_b, int *out_c) {
    *out_a = (a != 0) ? *a : -1;
    *out_b = (b != 0) ? (int)(*b) : -1;
    *out_c = (c != 0) ? (*c ? 1 : 0) : -1;
}

void check_opt_struct_(pair_t *d, int *out_sum) {
    *out_sum = (d != 0) ? (d->x + d->y) : -1;
}

void check_opt_arrays_(int *arr, int *arr3, int *out_a, int *out_a3) {
    *out_a = (arr != 0) ? (arr[0] + arr[1] + arr[2]) : -1;
    *out_a3 = (arr3 != 0) ? (arr3[0] + arr3[1] + arr3[2]) : -1;
}

void check_opt_chars_(char *str, char *fstr,
                      int *out_s, int *out_fs,
                      size_t str_len, size_t fstr_len) {
    if (str != 0) {
        *out_s = (int)str_len * 1000 + (int)(unsigned char)str[0];
    } else {
        *out_s = (str_len == 0) ? -1 : -2;
    }
    if (fstr != 0) {
        *out_fs = (int)fstr_len * 1000 + (int)(unsigned char)fstr[0];
    } else {
        *out_fs = (fstr_len == 0) ? -1 : -2;
    }
}

int check_opt_fn_(int *a) {
    return (a != 0) ? *a : -1;
}
