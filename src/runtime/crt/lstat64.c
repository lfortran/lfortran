#include "glibc_nonshared.h"

extern int __lxstat64(int, const char *, struct stat64 *);

int __attribute__((weak, visibility("hidden"))) lstat64(const char *path, struct stat64 *buf) {
    return __lxstat64(stat_version, path, buf);
}
