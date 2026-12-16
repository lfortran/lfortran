#include <sys/types.h>

#include "glibc_nonshared.h"

extern int __xmknodat(int, int, const char *, mode_t, dev_t *);

int __attribute__((weak, visibility("hidden")))
mknodat(int fd, const char *path, mode_t mode, dev_t dev) {
    return __xmknodat(mknod_version, fd, path, mode, &dev);
}
