#include <sys/types.h>

#include "glibc_nonshared.h"

extern int __xmknod(int, const char *, mode_t, dev_t *);

int __attribute__((weak, visibility("hidden"))) mknod(const char *path, mode_t mode, dev_t dev) {
    return __xmknod(mknod_version, path, mode, &dev);
}
