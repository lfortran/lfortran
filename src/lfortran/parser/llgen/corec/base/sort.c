#include <base/sort.h>
#include <base/mem.h>
#include <base/scratch.h>

// Runs shorter than this are sorted by insertion
#define SORT_RUN 16

static void insertion_sort(char *a, size_t n, size_t size, char *tmp,
        int (*cmp)(const void *, const void *)) {
    for (size_t i = 1; i < n; i++) {
        size_t j = i;
        if (cmp(a + (j - 1) * size, a + j * size) <= 0) continue;
        base_memcpy(tmp, a + i * size, size);
        while (j > 0 && cmp(a + (j - 1) * size, tmp) > 0) {
            base_memcpy(a + j * size, a + (j - 1) * size, size);
            j--;
        }
        base_memcpy(a + j * size, tmp, size);
    }
}

void base_sort(void *base, size_t n, size_t size,
        int (*cmp)(const void *a, const void *b)) {
    if (n < 2 || size == 0) return;
    char *a = (char *)base;
    Scratch scratch = scratch_begin();
    char *tmp = arena_new_array(scratch.arena, char, size);
    for (size_t i = 0; i < n; i += SORT_RUN) {
        size_t m = n - i < SORT_RUN ? n - i : SORT_RUN;
        insertion_sort(a + i * size, m, size, tmp, cmp);
    }
    if (n > SORT_RUN) {
        // Bottom-up merges between `a` and `b`, ending in `a`
        char *b = arena_new_array(scratch.arena, char, n * size);
        char *src = a, *dst = b;
        for (size_t width = SORT_RUN; width < n; width *= 2) {
            for (size_t lo = 0; lo < n; lo += 2 * width) {
                size_t mid = lo + width < n ? lo + width : n;
                size_t hi = lo + 2 * width < n ? lo + 2 * width : n;
                size_t i = lo, j = mid, k = lo;
                // Equal elements are taken from the left run first
                while (i < mid && j < hi) {
                    if (cmp(src + j * size, src + i * size) < 0) {
                        base_memcpy(dst + k++ * size, src + j++ * size, size);
                    } else {
                        base_memcpy(dst + k++ * size, src + i++ * size, size);
                    }
                }
                if (i < mid) {
                    base_memcpy(dst + k * size, src + i * size, (mid - i) * size);
                    k += mid - i;
                }
                if (j < hi) {
                    base_memcpy(dst + k * size, src + j * size, (hi - j) * size);
                }
            }
            char *t = src;
            src = dst;
            dst = t;
        }
        if (src != a) base_memcpy(a, src, n * size);
    }
    scratch_end(scratch);
}
