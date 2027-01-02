#include <stddef.h>

int c_sizeof_long(void) {
    return (int)sizeof(long);
}

int c_sizeof_size_t(void) {
    return (int)sizeof(size_t);
}

int c_sizeof_long_long(void) {
    return (int)sizeof(long long);
}

long c_add_long(long a, long b) {
    return a + b;
}
