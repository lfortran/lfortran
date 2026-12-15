/* Provide pthread_atfork() for mixed C objects on older glibc (< 2.34) when
 * linking directly against libc.so.6 without libc_nonshared.a.
 */

#if defined(__linux__) && defined(__ELF__)

extern void *__dso_handle __attribute__((visibility("hidden")));
extern int __register_atfork(void (*prepare)(void), void (*parent)(void),
                             void (*child)(void), void *dso_handle);

int __attribute__((visibility("hidden")))
pthread_atfork(void (*prepare)(void), void (*parent)(void), void (*child)(void)) {
    return __register_atfork(prepare, parent, child, __dso_handle);
}

#endif
