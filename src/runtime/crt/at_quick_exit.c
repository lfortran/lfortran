/* Provide at_quick_exit() for direct libc.so.6 links without libc_nonshared.a. */

#if defined(__linux__) && defined(__ELF__)

extern void *__dso_handle __attribute__((visibility("hidden")));
extern int __cxa_at_quick_exit(void (*func)(void *), void *dso_handle);

int __attribute__((visibility("hidden"))) at_quick_exit(void (*func)(void)) {
    return __cxa_at_quick_exit((void (*)(void *))func, __dso_handle);
}

#endif
