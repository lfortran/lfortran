/* Minimal ELF program startup (_start) for self-sufficient Linux linking.
 *
 * Compiled with -fPIC -fno-stack-protector -fno-asynchronous-unwind-tables so
 * a single object works for both PIE and non-PIE executables without depending
 * on glibc's crt1.o / Scrt1.o, runs the selected DT_INIT (where supported)
 * and .init_array constructors on both pre-2.34 and 2.34+ glibc, and marks
 * the return address undefined in CFI so stack unwinders (_Unwind_Backtrace)
 * stop cleanly at _start.
 */

#if defined(__linux__) && defined(__ELF__)

#include <elf.h>
#include <sys/auxv.h>

typedef void (*lf_init_fn)(int, char **, char **);

extern lf_init_fn __init_array_start[] __attribute__((weak, visibility("hidden")));
extern lf_init_fn __init_array_end[] __attribute__((weak, visibility("hidden")));

extern int main(int argc, char **argv, char **envp);

/* Match glibc's crt1.o ABI for C objects that reference either spelling. */
void *__data_start __attribute__((section(".data"))) = (void *)0;
extern void *data_start __attribute__((weak, alias("__data_start")));

extern const Elf64_Dyn _DYNAMIC[] __attribute__((visibility("hidden")));

static void run_executable_init(int argc, char **argv, char **envp) {
    /* The linker can select a different DT_INIT with --init. Use the
     * dynamic segment's load bias, even for PIE with a nonzero image base. */
    for (const Elf64_Dyn *entry = _DYNAMIC; entry->d_tag != DT_NULL; ++entry) {
        if (entry->d_tag != DT_INIT) continue;
        const Elf64_Phdr *phdr = (const Elf64_Phdr *)getauxval(AT_PHDR);
        unsigned long count = getauxval(AT_PHNUM);
        for (unsigned long i = 0; i < count; ++i) {
            if (phdr[i].p_type == PT_DYNAMIC) {
                Elf64_Addr bias = (Elf64_Addr)_DYNAMIC - phdr[i].p_vaddr;
                ((lf_init_fn)(bias + entry->d_un.d_ptr))(argc, argv, envp);
                return;
            }
        }
    }
}

static void __attribute__((used))
_lfortran_csu_init(int argc, char **argv, char **envp) {
    /* The dynamic loader has already run the executable's .preinit_array.
     * It runs neither DT_INIT nor .init_array of the executable itself. */
    run_executable_init(argc, argv, envp);
    for (lf_init_fn *fn = __init_array_start; fn < __init_array_end; ++fn) {
        (*fn)(argc, argv, envp);
    }
}

#if defined(__x86_64__)
__asm__(
    ".text\n"
    ".global _start\n"
    ".type _start, @function\n"
    "_start:\n"
    "    .cfi_startproc\n"
    "    .byte 0xf3, 0x0f, 0x1e, 0xfa\n" /* endbr64 */
    "    .cfi_undefined %rip\n"
    "    xorl %ebp, %ebp\n"
    "    movq %rdx, %r9\n"               /* rtld_fini */
    "    popq %rsi\n"                    /* argc */
    "    movq %rsp, %rdx\n"              /* argv */
    "    andq $-16, %rsp\n"              /* 16-byte stack alignment */
    "    pushq %rax\n"                   /* alignment padding */
    "    pushq %rsp\n"                   /* stack_end */
    "    xorl %r8d, %r8d\n"              /* fini = NULL */
    "    leaq _lfortran_csu_init(%rip), %rcx\n" /* init */
    "    movq main@GOTPCREL(%rip), %rdi\n"
    "    call __libc_start_main@PLT\n"
    "    hlt\n"
    "    .cfi_endproc\n"
    ".size _start, .-_start\n"
);
#elif defined(__powerpc64__) && defined(__LITTLE_ENDIAN__)
struct _lfortran_ppc_startup_info {
    void *sda_base;
    int (*main_fn)(int, char **, char **);
    void (*init_fn)(int, char **, char **);
    void (*fini_fn)(void);
};

static const struct _lfortran_ppc_startup_info _lfortran_ppc_stinfo
    __attribute__((used)) = {
    (void *)0,
    main,
    _lfortran_csu_init,
    (void (*)(void))0
};

__asm__(
    ".text\n"
    ".global _start\n"
    ".type _start, @function\n"
    "_start:\n"
    "    .cfi_startproc\n"
    "    addis 2, 12, .TOC.-_start@ha\n"
    "    addi 2, 2, .TOC.-_start@l\n"
    "    .localentry _start, .-_start\n"
    "    mr 9, 1\n"                      /* stack_on_entry */
    "    rldicr 1, 1, 0, 59\n"           /* 16-byte align stack */
    "    li 0, 0\n"
    "    stdu 0, -32(1)\n"               /* minimal ELF v2 stack frame */
    "    addis 8, 2, _lfortran_ppc_stinfo@toc@ha\n"
    "    addi 8, 8, _lfortran_ppc_stinfo@toc@l\n"
    "    bl __libc_start_main\n"
    "    nop\n"
    "    trap\n"
    "    .cfi_endproc\n"
    ".size _start, .-_start\n"
);
#elif defined(__aarch64__) || (defined(__riscv) && (__riscv_xlen == 64))

extern int __libc_start_main(
    int (*main_fn)(int, char **, char **),
    int argc,
    char **argv,
    void (*init)(int, char **, char **),
    void (*fini)(void),
    void (*rtld_fini)(void),
    void *stack_end);

static void __attribute__((used, noreturn))
_lfortran_start_c(long *sp, void (*rtld_fini)(void)) {
    int argc = (int)sp[0];
    char **argv = (char **)(sp + 1);
    __libc_start_main(main, argc, argv,
                      _lfortran_csu_init, (void (*)(void))0,
                      rtld_fini, (void *)sp);
    __builtin_trap();
}

#if defined(__aarch64__)
__asm__(
    ".text\n"
    ".global _start\n"
    ".type _start, @function\n"
    "_start:\n"
    "    .cfi_startproc\n"
    "    .cfi_undefined x30\n"
    "    mov x29, #0\n"
    "    mov x30, #0\n"
    "    mov x1, x0\n"
    "    mov x0, sp\n"
    "    bl _lfortran_start_c\n"
    "    brk #0\n"
    "    .cfi_endproc\n"
    ".size _start, .-_start\n"
);
#elif defined(__riscv) && (__riscv_xlen == 64)
/* The loader runs executable preinitializers before _start. The CRT is
 * linked first so relaxed accesses in the following callbacks can use gp. */
__asm__(
    ".pushsection .preinit_array,\"aw\",@preinit_array\n"
    ".p2align 3\n"
    ".quad .Lload_gp\n"
    ".popsection\n"
    ".text\n"
    ".Lload_gp:\n"
    "    .option push\n"
    "    .option norelax\n"
    "    lla gp, __global_pointer$\n"
    "    .option pop\n"
    "    ret\n"
    ".global _start\n"
    ".type _start, @function\n"
    "_start:\n"
    "    .cfi_startproc\n"
    "    .cfi_undefined ra\n"
    "    call .Lload_gp\n"
    "    mv a1, a0\n"
    "    mv a0, sp\n"
    "    andi sp, sp, -16\n"
    "    call _lfortran_start_c\n"
    "    unimp\n"
    "    .cfi_endproc\n"
    ".size _start, .-_start\n"
);
#endif

#endif /* arch selection */

#endif /* defined(__linux__) && defined(__ELF__) */
