/* ELF links with LLD 10-15, dynamic or static, use PT_GNU_EH_FRAME for
 * unwinding. Compiler-rt's crtbegin also registers .eh_frame by address,
 * which those linkers can relocate past the section start. Keep DSO
 * finalization without that registration. Other objects remain free to use
 * libgcc's frame registry. */
void *__dso_handle __attribute__((visibility("hidden"))) = &__dso_handle;

extern void __cxa_finalize(void *) __attribute__((weak));

static void __attribute__((destructor)) finalize_dso(void) {
    if (__cxa_finalize) {
        __cxa_finalize(__dso_handle);
    }
}
