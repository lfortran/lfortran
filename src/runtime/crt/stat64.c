#include "glibc_nonshared.h"

extern int __xstat64(int, const char *, struct stat64 *);

int __attribute__((weak, visibility("hidden"))) stat64(const char *path, struct stat64 *buf) {
    return __xstat64(stat_version, path, buf);
}
