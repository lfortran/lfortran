#include "ISO_Fortran_binding.h"

/* 1 if the version member of the C descriptor equals CFI_VERSION of the
   ISO_Fortran_binding.h of the Fortran processor (F2023 18.5.3 p2), else 0 */
static int version_ok(CFI_cdesc_t *d) { return d->version == CFI_VERSION; }

int ver_int_shape(CFI_cdesc_t *x) { return version_ok(x); }
int ver_int_rank(CFI_cdesc_t *x) { return version_ok(x); }
int ver_type_star_rank(CFI_cdesc_t *x) { return version_ok(x); }
int ver_int_allocatable(CFI_cdesc_t *x) { return version_ok(x); }
int ver_int_pointer(CFI_cdesc_t *x) { return version_ok(x); }
int ver_scalar_allocatable(CFI_cdesc_t *x) { return version_ok(x); }
int ver_scalar_pointer(CFI_cdesc_t *x) { return version_ok(x); }
int ver_char_scalar(CFI_cdesc_t *x) { return version_ok(x); }
int ver_char_shape(CFI_cdesc_t *x) { return version_ok(x); }
