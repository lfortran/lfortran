#pragma once

#include <base/types.h>

#ifdef __cplusplus
extern "C" {
#endif

// Sorts `n` elements of `size` bytes at `base` in place, in the order given
// by `cmp` (negative, zero or positive, as for qsort). The sort is stable:
// elements that compare equal keep their order. It is a merge sort, with a
// temporary buffer in a scratch arena.
void base_sort(void *base, size_t n, size_t size,
        int (*cmp)(const void *a, const void *b));

#ifdef __cplusplus
}
#endif
