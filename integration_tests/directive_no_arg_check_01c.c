#include <stdint.h>
#include <stddef.h>
#include <string.h>

/*
 * dtype codes:
 *   1 = float (real32)
 *   2 = double (real64)
 *   3 = int32
 *   4 = int64
 */
int32_t tf_scale_and_sum(const void *input, void *output, void *loss_val,
                         size_t n, int32_t dtype) {
    if (dtype == 1) {
        const float *in = (const float *)input;
        float *out = (float *)output;
        float sum = 0.0f;
        for (size_t i = 0; i < n; i++) {
            out[i] = in[i] * 2.0f + 1.0f;
            sum += out[i];
        }
        *(float *)loss_val = sum;
        return 10;
    } else if (dtype == 2) {
        const double *in = (const double *)input;
        double *out = (double *)output;
        double sum = 0.0;
        for (size_t i = 0; i < n; i++) {
            out[i] = in[i] * 3.0 + 0.5;
            sum += out[i];
        }
        *(double *)loss_val = sum;
        return 20;
    } else if (dtype == 3) {
        const int32_t *in = (const int32_t *)input;
        int32_t *out = (int32_t *)output;
        int32_t sum = 0;
        for (size_t i = 0; i < n; i++) {
            out[i] = in[i] * 4 + 2;
            sum += out[i];
        }
        *(int32_t *)loss_val = sum;
        return 30;
    } else if (dtype == 4) {
        const int64_t *in = (const int64_t *)input;
        int64_t *out = (int64_t *)output;
        int64_t sum = 0;
        for (size_t i = 0; i < n; i++) {
            out[i] = in[i] * 5 + 3;
            sum += out[i];
        }
        *(int64_t *)loss_val = sum;
        return 40;
    }
    return -1;
}

void tf_inplace_add_c(void *buf, int32_t n, int32_t dtype) {
    if (dtype == 1) {
        float *p = (float *)buf;
        for (int32_t i = 0; i < n; i++) p[i] += 10.0f;
    } else if (dtype == 2) {
        double *p = (double *)buf;
        for (int32_t i = 0; i < n; i++) p[i] += 100.0;
    } else if (dtype == 4) {
        int64_t *p = (int64_t *)buf;
        for (int32_t i = 0; i < n; i++) p[i] += 1000;
    }
}

int32_t tf_check_chars_c(const void *buf, int32_t n) {
    const char *s = (const char *)buf;
    int32_t sum = 0;
    for (int32_t i = 0; i < n; i++) {
        sum += (unsigned char)s[i];
    }
    return sum;
}

/* Non-bind(C) Fortran-ABI C entry points (Open MPI style) */
void ompi_buf_add_one_(void *buf, const int32_t *n, const int32_t *dtype) {
    int32_t count = *n;
    if (*dtype == 2) {
        double *p = (double *)buf;
        for (int32_t i = 0; i < count; i++) p[i] += 1.25;
    } else if (*dtype == 4) {
        int64_t *p = (int64_t *)buf;
        for (int32_t i = 0; i < count; i++) p[i] += 7;
    }
}

void ompi_buf_add_one(void *buf, const int32_t *n, const int32_t *dtype) {
    ompi_buf_add_one_(buf, n, dtype);
}

void ompi_scalar_buf_read_(const void *buf, const int32_t *n,
                           const int32_t *dtype, int64_t *out_sum) {
    int32_t count = *n;
    int64_t sum = 0;
    if (*dtype == 2) {
        const double *p = (const double *)buf;
        for (int32_t i = 0; i < count; i++) sum += (int64_t)p[i];
    } else if (*dtype == 5) {
        const char *p = (const char *)buf;
        for (int32_t i = 0; i < count; i++) sum += (unsigned char)p[i];
    }
    *out_sum = sum;
}

void ompi_scalar_buf_read(const void *buf, const int32_t *n,
                          const int32_t *dtype, int64_t *out_sum) {
    ompi_scalar_buf_read_(buf, n, dtype, out_sum);
}
