#include <stdint.h>
#include <stddef.h>

int32_t tkr_train_c(const void *input, void *output, void *loss_val,
                    size_t n, int32_t dtype) {
    if (dtype == 1) {
        const float *in = (const float *)input;
        float *out = (float *)output;
        float sum = 0.0f;
        for (size_t i = 0; i < n; i++) {
            out[i] = in[i] + 1.0f;
            sum += out[i];
        }
        *(float *)loss_val = sum;
        return 1;
    } else if (dtype == 2) {
        const double *in = (const double *)input;
        double *out = (double *)output;
        double sum = 0.0;
        for (size_t i = 0; i < n; i++) {
            out[i] = in[i] + 2.0;
            sum += out[i];
        }
        *(double *)loss_val = sum;
        return 2;
    }
    return -1;
}

int64_t tkr_sum_any_c(const void *data_arr, size_t n, int32_t dtype) {
    if (dtype == 1) {
        const float *p = (const float *)data_arr;
        float s = 0.0f;
        for (size_t i = 0; i < n; i++) s += p[i];
        return (int64_t)s;
    } else if (dtype == 2) {
        const double *p = (const double *)data_arr;
        double s = 0.0;
        for (size_t i = 0; i < n; i++) s += p[i];
        return (int64_t)s;
    } else if (dtype == 3) {
        const int32_t *p = (const int32_t *)data_arr;
        int64_t s = 0;
        for (size_t i = 0; i < n; i++) s += p[i];
        return s;
    } else if (dtype == 4) {
        const int64_t *p = (const int64_t *)data_arr;
        int64_t s = 0;
        for (size_t i = 0; i < n; i++) s += p[i];
        return s;
    }
    return -1;
}
