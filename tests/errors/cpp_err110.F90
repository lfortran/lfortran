! Directive lines produced by macro expansion are left by the C preprocessor
! and ignored by the tokenizer: the warnings must not suggest `--cpp`.
#define D #define X 1
#define I #include "x.h"
#define IFD #ifdef X
#define ELI #elif X
#define ELS #else
#define ENI #endif
program cpp_err110
D
I
IFD
ELI
ELS
ENI
print *, 1
end program
