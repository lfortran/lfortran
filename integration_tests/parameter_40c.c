#include <stddef.h>
#include <stdint.h>

void parameter_40_init_(void (*cb)(const int32_t *));
void parameter_40_init_cptr_(void (*cb)(void * const *));

static const int32_t *held_cb = 0;
static const int32_t *held_ref = 0;
static int32_t cptr_cb_ok = 0;
static int32_t cptr_ref_ok = 0;

static void save_cb(const int32_t *p) { held_cb = p; }
static void check_cptr_cb(void * const *pp) {
    cptr_cb_ok = (pp != NULL && *pp == NULL) ? 1 : 0;
}

void parameter_40_call_init(void) {
    parameter_40_init_(save_cb);
    parameter_40_init_cptr_(check_cptr_cb);
}

void parameter_40_save_ref(const int32_t *p) {
    held_ref = p;
}

void parameter_40_save_cptr_ref(void * const *pp) {
    cptr_ref_ok = (pp != NULL && *pp == NULL) ? 1 : 0;
}

int32_t parameter_40_by_val(int32_t x) {
    return x;
}

int32_t parameter_40_cptr_val(void *p) {
    return p == NULL ? 0 : 1;
}

int32_t parameter_40_target_fn(void) {
    return 42;
}

int32_t parameter_40_check(void) {
    if (held_cb == 0 || *held_cb != 100) return 1;
    if (held_ref == 0 || *held_ref != 100) return 2;
    if (!cptr_cb_ok) return 3;
    if (!cptr_ref_ok) return 4;
    return 0;
}
