#include "glibc_nonshared.h"

extern int __fxstatat(int, int, const char *, struct stat *, int);

int __attribute__((weak, visibility("hidden")))
fstatat(int fd, const char *path, struct stat *buf, int flags) {
    return __fxstatat(stat_version, fd, path, buf, flags);
}
