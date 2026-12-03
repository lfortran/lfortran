#include "ISO_Fortran_binding.h"

/* The lower bound of dimension dim of x, or -100 when x does not have rank r,
   the given extent in dimension dim, or first as the element whose subscripts
   are the lower bounds */
int lb_int(CFI_cdesc_t *x, int r, int dim, int extent, int first) {
    CFI_index_t sub[CFI_MAX_RANK];
    if (x->rank != r || x->dim[dim].extent != extent) return -100;
    for (int i = 0; i < r; i++) sub[i] = x->dim[i].lower_bound;
    if (*(int *)CFI_address(x, sub) != first) return -100;
    if (*(int *)x->base_addr != first) return -100;
    return (int)x->dim[dim].lower_bound;
}

/* The lower bound of a rank 1 character array, or -100 */
int lb_char(CFI_cdesc_t *x, int extent) {
    if (x->rank != 1 || x->dim[0].extent != extent || x->elem_len != 2) return -100;
    if (((char *)x->base_addr)[0] != 'a') return -100;
    return (int)x->dim[0].lower_bound;
}
