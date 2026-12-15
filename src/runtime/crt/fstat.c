#include "glibc_nonshared.h"

extern int __fxstat(int, int, struct stat *);

int __attribute__((weak, visibility("hidden"))) fstat(int fd, struct stat *buf) {
    return __fxstat(stat_version, fd, buf);
}
