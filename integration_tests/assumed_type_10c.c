#include <string.h>

/* kind 1: n ints, kind 2: n doubles; the sum is stored through res */
void at10_csum(int n, int kind, const void *buf, void *res)
{
    if (kind == 1) {
        int s = 0;
        for (int i = 0; i < n; i++) s += ((const int *) buf)[i];
        *(int *) res = s;
    } else {
        double s = 0.0;
        for (int i = 0; i < n; i++) s += ((const double *) buf)[i];
        *(double *) res = s;
    }
}

void at10_set_int(void *res) { *(int *) res = 42; }

void at10_set_chars(void *res) { memcpy(res, "xyz", 3); }

void at10_set_pair(void *res) { ((int *) res)[0] = 7; ((int *) res)[1] = 8; }

/* Returns 1 if res is absent (NULL), otherwise sets it and returns 0 */
int at10_set_opt(void *res)
{
    if (res == NULL) return 1;
    *(int *) res = 5;
    return 0;
}

/* Fortran-defined bind(c) procedures, called from C */
void at10_f_cloc(void *res);
void at10_f_forward(void *res);

int at10_c_drive(void)
{
    int a = 0, b = 0;
    at10_f_cloc(&a);
    at10_f_forward(&b);
    return a * 1000 + b;
}
