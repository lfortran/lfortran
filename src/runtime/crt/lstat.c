#include "glibc_nonshared.h"

extern int __lxstat(int, const char *, struct stat *);

int __attribute__((weak, visibility("hidden"))) lstat(const char *path, struct stat *buf) {
    return __lxstat(stat_version, path, buf);
}
