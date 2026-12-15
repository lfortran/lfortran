#include "glibc_nonshared.h"

extern int __fxstat64(int, int, struct stat64 *);

int __attribute__((weak, visibility("hidden"))) fstat64(int fd, struct stat64 *buf) {
    return __fxstat64(stat_version, fd, buf);
}
