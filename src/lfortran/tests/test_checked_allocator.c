#include <stddef.h>
#include <libasr/runtime/lfortran_intrinsics.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#if !defined(_WIN32)
#include <sys/wait.h>
#include <unistd.h>
#endif

typedef struct {
    int64_t last_alloc_size;
    int64_t last_realloc_size;
    int alloc_calls;
    int realloc_calls;
    int dealloc_calls;
    bool fail_next;
} mock_state_t;

static void* mock_alloc(void* context, int64_t size) {
    mock_state_t* st = (mock_state_t*)context;
    st->alloc_calls++;
    st->last_alloc_size = size;
    if (st->fail_next) return NULL;
    return malloc((size_t)size);
}

static void* mock_realloc(void* context, void* ptr, int64_t size) {
    mock_state_t* st = (mock_state_t*)context;
    st->realloc_calls++;
    st->last_realloc_size = size;
    if (st->fail_next) return NULL;
    return realloc(ptr, (size_t)size);
}

static void mock_dealloc(void* context, void* ptr) {
    mock_state_t* st = (mock_state_t*)context;
    st->dealloc_calls++;
    free(ptr);
}

static int failures = 0;

static void check(bool cond, const char* msg) {
    if (!cond) {
        fprintf(stderr, "FAIL: %s\n", msg);
        failures++;
    }
}

#if !defined(_WIN32)
static bool expect_runtime_error(void (*fn)(lfortran_allocator_t*, mock_state_t*)) {
    fflush(stdout);
    fflush(stderr);
    pid_t pid = fork();
    if (pid < 0) return false;
    if (pid == 0) {
        if (!freopen("/dev/null", "w", stderr)) _exit(2);
        mock_state_t st = {0, 0, 0, 0, 0, false};
        lfortran_allocator_t base = {mock_alloc, mock_realloc, mock_dealloc, &st};
        lfortran_allocator_t proxy;
        _lcompilers_init_checked_allocator(&proxy, &base);
        fn(&proxy, &st);
        _exit(0);
    }
    int status = 0;
    if (waitpid(pid, &status, 0) < 0) return false;
    return (WIFEXITED(status) && WEXITSTATUS(status) != 0) || WIFSIGNALED(status);
}

static void trigger_negative_alloc(lfortran_allocator_t* proxy, mock_state_t* st) {
    (void)st;
    (void)ALLOCATOR_ALLOC(proxy, -1);
}

static void trigger_negative_realloc(lfortran_allocator_t* proxy, mock_state_t* st) {
    (void)st;
    void* p = ALLOCATOR_ALLOC(proxy, 4);
    (void)ALLOCATOR_REALLOC(proxy, p, -8);
}

static void trigger_null_alloc(lfortran_allocator_t* proxy, mock_state_t* st) {
    st->fail_next = true;
    (void)ALLOCATOR_ALLOC(proxy, 16);
}

static void trigger_null_realloc(lfortran_allocator_t* proxy, mock_state_t* st) {
    void* p = ALLOCATOR_ALLOC(proxy, 4);
    st->fail_next = true;
    (void)ALLOCATOR_REALLOC(proxy, p, 32);
}
#endif

int main(void) {
    mock_state_t st = {0, 0, 0, 0, 0, false};
    lfortran_allocator_t base = {mock_alloc, mock_realloc, mock_dealloc, &st};
    lfortran_allocator_t proxy;
    _lcompilers_init_checked_allocator(&proxy, &base);

    // Positive size alloc / realloc / dealloc forwarding
    void* p = ALLOCATOR_ALLOC(&proxy, 16);
    check(p != NULL, "alloc(16) returns non-NULL");
    check(st.alloc_calls == 1 && st.last_alloc_size == 16, "alloc(16) forwards size 16");

    p = ALLOCATOR_REALLOC(&proxy, p, 64);
    check(p != NULL, "realloc(64) returns non-NULL");
    check(st.realloc_calls == 1 && st.last_realloc_size == 64, "realloc(64) forwards size 64");

    // Zero size is normalized to 1 byte
    void* z = ALLOCATOR_ALLOC(&proxy, 0);
    check(z != NULL, "alloc(0) returns non-NULL");
    check(st.alloc_calls == 2 && st.last_alloc_size == 1, "alloc(0) forwards size 1");

    z = ALLOCATOR_REALLOC(&proxy, z, 0);
    check(z != NULL, "realloc(0) returns non-NULL");
    check(st.realloc_calls == 2 && st.last_realloc_size == 1, "realloc(0) forwards size 1");

    ALLOCATOR_DEALLOC(&proxy, p);
    ALLOCATOR_DEALLOC(&proxy, z);
    check(st.dealloc_calls == 2, "dealloc forwards twice");

#if !defined(_WIN32)
    check(expect_runtime_error(trigger_negative_alloc), "alloc(-1) triggers runtime error");
    check(expect_runtime_error(trigger_negative_realloc), "realloc(-8) triggers runtime error");
    check(expect_runtime_error(trigger_null_alloc), "NULL alloc triggers runtime error");
    check(expect_runtime_error(trigger_null_realloc), "NULL realloc triggers runtime error");
#endif

    return failures ? 1 : 0;
}
