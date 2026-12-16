/* Epilogues of the legacy ELF .init and .fini functions started by
 * lfortran_crti.o, linked after every other input. */

#if defined(__linux__) && defined(__ELF__)

#if defined(__x86_64__)
__asm__(
    ".section .init,\"ax\",@progbits\n"
    "    addq $8, %rsp\n"
    "    ret\n"
    ".section .fini,\"ax\",@progbits\n"
    "    addq $8, %rsp\n"
    "    ret\n"
    ".text\n"
);
#elif defined(__aarch64__)
__asm__(
    ".section .init,\"ax\",%progbits\n"
    "    ldp x29, x30, [sp], #16\n"
    "    ret\n"
    ".section .fini,\"ax\",%progbits\n"
    "    ldp x29, x30, [sp], #16\n"
    "    ret\n"
    ".text\n"
);
#elif defined(__powerpc64__) && defined(__LITTLE_ENDIAN__)
__asm__(
    ".section .init,\"ax\",@progbits\n"
    "    addi 1, 1, 96\n"
    "    ld 0, 16(1)\n"
    "    mtlr 0\n"
    "    blr\n"
    ".section .fini,\"ax\",@progbits\n"
    "    addi 1, 1, 96\n"
    "    ld 0, 16(1)\n"
    "    mtlr 0\n"
    "    blr\n"
    ".text\n"
);
#endif

#endif /* defined(__linux__) && defined(__ELF__) */
