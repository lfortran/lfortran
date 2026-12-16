/* Provide atexit() for mixed C objects when linking directly against libc.so.6
 * without glibc's libc_nonshared.a.
 *
 * In glibc, atexit() is a thin wrapper around __cxa_atexit() passing the
 * current module's hidden __dso_handle.
 */

#if defined(__linux__) && defined(__ELF__)

extern void *__dso_handle __attribute__((visibility("hidden")));
extern int __cxa_atexit(void (*func)(void *), void *arg, void *dso_handle);

int __attribute__((visibility("hidden"))) atexit(void (*func)(void)) {
    return __cxa_atexit((void (*)(void *))func, (void *)0, __dso_handle);
}

#endif
