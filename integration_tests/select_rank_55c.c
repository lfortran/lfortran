#include <ISO_Fortran_binding.h>

void select_rank_55_star(CFI_cdesc_t *x, int *which, int *s);
void select_rank_55_no_star(CFI_cdesc_t *x, int *which);
void select_rank_55_star_assoc(CFI_cdesc_t *x, int *s);

/* An extent of -1 in the last dimension marks an assumed-size array. */
void select_rank_55_c_star(int rank, int last_extent, int *which, int *s)
{
    static int a[6] = {1, 2, 3, 4, 5, 6};
    CFI_CDESC_T(2) d;
    CFI_index_t extents[2] = {2, 2};
    extents[rank - 1] = last_extent;
    if (CFI_establish((CFI_cdesc_t *)&d, a, CFI_attribute_other, CFI_type_int,
            0, (CFI_rank_t)rank, extents) != CFI_SUCCESS) {
        *which = -1;
        return;
    }
    select_rank_55_star((CFI_cdesc_t *)&d, which, s);
}

int select_rank_55_c_no_star(void)
{
    static int a[3] = {1, 2, 3};
    CFI_CDESC_T(1) d;
    CFI_index_t extents[1] = {-1};
    int which = -1;
    if (CFI_establish((CFI_cdesc_t *)&d, a, CFI_attribute_other, CFI_type_int,
            0, 1, extents) != CFI_SUCCESS) return -1;
    select_rank_55_no_star((CFI_cdesc_t *)&d, &which);
    return which;
}

int select_rank_55_c_star_assoc(int *s)
{
    static int a[3] = {1, 2, 3};
    CFI_CDESC_T(1) d;
    CFI_index_t extents[1] = {-1};
    if (CFI_establish((CFI_cdesc_t *)&d, a, CFI_attribute_other, CFI_type_int,
            0, 1, extents) != CFI_SUCCESS) return -1;
    select_rank_55_star_assoc((CFI_cdesc_t *)&d, s);
    return a[2];
}
