#include <string.h>

void at11_read_int_(const void *ctx, int *out)
{
    *out = *(const int *)ctx;
}

void at11_write_int_(void *ctx, const int *val)
{
    *(int *)ctx = *val;
}

void at11_read_double_(const void *ctx, double *out)
{
    *out = *(const double *)ctx;
}

void at11_write_chars_(void *ctx)
{
    memcpy(ctx, "xyz", 3);
}
