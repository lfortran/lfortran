#include <stddef.h>

int f_deref(void **p);
int f_deref_any(void **p);
int forward_bindc(void **p);

int c_deref(void **p) {
    return *p == NULL ? -1 : *(int *)*p;
}

int c_deref_optional(void **p) {
    return p == NULL ? -2 : c_deref(p);
}

int c_deref_value(void *p) {
    return *(int *)p;
}

int c_call_fortran(void *p) {
    return f_deref(&p) + f_deref_any(&p) + forward_bindc(&p);
}

int c_call(int (**f)(int), int x) {
    return (*f)(x);
}
