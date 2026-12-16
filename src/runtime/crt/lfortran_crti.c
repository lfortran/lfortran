/* Prologues of the legacy ELF .init and .fini functions, linked before every
 * other input in self-sufficient Linux links. Code that objects place in the
 * .init or .fini sections follows, and lfortran_crtn.o ends both functions.
 * Defining _init and _fini also makes the linker emit DT_INIT and DT_FINI,
 * which the dynamic loader uses for shared libraries and for the finalization
 * of executables. RISC-V glibc has no legacy .init/.fini support. */

#if defined(__linux__) && defined(__ELF__)

#if defined(__x86_64__)
__asm__(
    ".section .init,\"ax\",@progbits\n"
    ".p2align 2\n"
    ".globl _init\n"
    ".hidden _init\n"
    ".type _init, @function\n"
    "_init:\n"
    "    .byte 0xf3, 0x0f, 0x1e, 0xfa\n" /* endbr64 */
    "    subq $8, %rsp\n"
    ".section .fini,\"ax\",@progbits\n"
    ".p2align 2\n"
    ".globl _fini\n"
    ".hidden _fini\n"
    ".type _fini, @function\n"
    "_fini:\n"
    "    .byte 0xf3, 0x0f, 0x1e, 0xfa\n" /* endbr64 */
    "    subq $8, %rsp\n"
    ".text\n"
);
#elif defined(__aarch64__)
__asm__(
    ".section .init,\"ax\",%progbits\n"
    ".p2align 2\n"
    ".globl _init\n"
    ".hidden _init\n"
    ".type _init, %function\n"
    "_init:\n"
    "    hint #34\n"                     /* bti c */
    "    stp x29, x30, [sp, #-16]!\n"
    "    mov x29, sp\n"
    ".section .fini,\"ax\",%progbits\n"
    ".p2align 2\n"
    ".globl _fini\n"
    ".hidden _fini\n"
    ".type _fini, %function\n"
    "_fini:\n"
    "    hint #34\n"                     /* bti c */
    "    stp x29, x30, [sp, #-16]!\n"
    "    mov x29, sp\n"
    ".text\n"
);
#elif defined(__powerpc64__) && defined(__LITTLE_ENDIAN__)
/* ELFv2: set up the TOC at the global entry point, save the link register
 * and allocate a frame with a parameter save area for the calls that follow. */
__asm__(
    ".section .init,\"ax\",@progbits\n"
    ".p2align 2\n"
    ".globl _init\n"
    ".hidden _init\n"
    ".type _init, @function\n"
    "_init:\n"
    "    addis 2, 12, .TOC.-_init@ha\n"
    "    addi 2, 2, .TOC.-_init@l\n"
    "    .localentry _init, .-_init\n"
    "    mflr 0\n"
    "    std 0, 16(1)\n"
    "    stdu 1, -96(1)\n"
    ".section .fini,\"ax\",@progbits\n"
    ".p2align 2\n"
    ".globl _fini\n"
    ".hidden _fini\n"
    ".type _fini, @function\n"
    "_fini:\n"
    "    addis 2, 12, .TOC.-_fini@ha\n"
    "    addi 2, 2, .TOC.-_fini@l\n"
    "    .localentry _fini, .-_fini\n"
    "    mflr 0\n"
    "    std 0, 16(1)\n"
    "    stdu 1, -96(1)\n"
    ".text\n"
);
#endif

#endif /* defined(__linux__) && defined(__ELF__) */
