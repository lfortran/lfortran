#include <stddef.h>

void f_in(void **p, int *r);
void f_out(void **p, void *q);
void f_swap(void **p, void **q);
void f_optional(void **p, void **q, int *r);
void f_array(int n, void **a, int *r);
void f_apply(void (**f)(void **, int *), void **p, int *r);

void c_in(void **p, int *r) { *r = *(int *)*p; }

void c_optional(void **p, void **q, int *r) { f_optional(p, q, r); }

void c_apply(void (**f)(void **, int *), void **p, int *r) { (*f)(p, r); }

/* Calls the Fortran procedures; returns the number of the first error */
int c_check(void) {
    int a = 3, b = 4, r = 0;
    void *p = &a, *q = &b, *v[2] = {&a, &b}, *none = NULL;
    void (*f)(void **, int *) = f_in;
    f_in(&p, &r);
    if (r != 3) return 1;
    f_out(&p, &b);
    if (p != &b) return 2;
    f_out(&p, &a);
    f_swap(&p, &q);
    if (p != &b || q != &a) return 3;
    f_optional(&p, NULL, &r);
    if (r != 4) return 4;
    f_optional(NULL, &none, &r);
    if (r != 1000) return 5;
    f_optional(NULL, NULL, &r);
    if (r != 0) return 6;
    f_array(2, v, &r);
    if (r != 34) return 7;
    f_apply(&f, &q, &r);
    if (r != 3) return 8;
    f = c_in;
    f_apply(&f, &p, &r);
    if (r != 4) return 9;
    return 0;
}
