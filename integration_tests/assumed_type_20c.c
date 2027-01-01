#include <ISO_Fortran_binding.h>

/* Store 42 in the scalar that the assumed-rank descriptor describes */
void at20_set(CFI_cdesc_t *a)
{
    *(int *) a->base_addr = 42;
}
