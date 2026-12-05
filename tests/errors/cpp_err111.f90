! Without `--cpp` the tokenizer ignores directive lines and suggests `--cpp`.
program cpp_err111
#define X 1
#include "x.h"
#ifdef X
#elif X
#else
#endif
print *, 1
end program
