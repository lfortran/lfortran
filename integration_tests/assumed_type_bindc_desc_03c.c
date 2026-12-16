#include <stddef.h>
#include <ISO_Fortran_binding.h>

/* Verify C descriptor elem_len, rank, dim[i].extent, dim[i].sm, base_addr,
   and first element when an assumed-rank dummy is forwarded to a bind(c)
   dimension(..) dummy (#17174). Returns 1 on success, negative on mismatch. */
int assumed_type_bindc_desc_03_probe(const CFI_cdesc_t *d, const void *expected,
    size_t elem_len, int rank, const CFI_index_t *extent,
    const CFI_index_t *sm, int expected_first, int expected_sum)
{
    if (!d) return -1;
    if (d->base_addr != expected) return -2;
    if (d->elem_len != elem_len) return -3;
    if (d->rank != rank) return -4;
    for (int i = 0; i < rank; i++) {
        if (d->dim[i].extent != extent[i]) return -10 - i;
        if (d->dim[i].sm != sm[i]) return -20 - i;
    }
    if (*(const int *) d->base_addr != expected_first) return -30;

    int s = 0;
    if (rank == 0) {
        s = *(const int *) d->base_addr;
    } else {
        CFI_index_t n1 = d->dim[0].extent;
        CFI_index_t sm1 = d->dim[0].sm;
        CFI_index_t n2 = rank > 1 ? d->dim[1].extent : 1;
        CFI_index_t sm2 = rank > 1 ? d->dim[1].sm : 0;
        for (CFI_index_t j = 0; j < n2; j++) {
            for (CFI_index_t i = 0; i < n1; i++) {
                const char *p = (const char *) d->base_addr + i * sm1 + j * sm2;
                s += *(const int *) p;
            }
        }
    }
    if (s != expected_sum) return -40;
    return 1;
}
