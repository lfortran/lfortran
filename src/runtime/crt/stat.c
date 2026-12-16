#include "glibc_nonshared.h"

extern int __xstat(int, const char *, struct stat *);

int __attribute__((weak, visibility("hidden"))) stat(const char *path, struct stat *buf) {
    return __xstat(stat_version, path, buf);
}
