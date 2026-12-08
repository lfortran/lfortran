#include <stdint.h>

void parameter_40_init_(void (*cb)(const int32_t *));

static const int32_t *held_cb = 0;
static const int32_t *held_ref = 0;

static void save_cb(const int32_t *p) { held_cb = p; }

void parameter_40_call_init(void) {
    parameter_40_init_(save_cb);
}

void parameter_40_save_ref(const int32_t *p) {
    held_ref = p;
}

int32_t parameter_40_by_val(int32_t x) {
    return x;
}

int32_t parameter_40_check(void) {
    if (held_cb == 0 || *held_cb != 100) return 1;
    if (held_ref == 0 || *held_ref != 100) return 2;
    return 0;
}
