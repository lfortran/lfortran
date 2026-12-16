#include "glibc_nonshared.h"

extern int __fxstatat64(int, int, const char *, struct stat64 *, int);

int __attribute__((weak, visibility("hidden")))
fstatat64(int fd, const char *path, struct stat64 *buf, int flags) {
    return __fxstatat64(stat_version, fd, path, buf, flags);
}
