#ifndef LIBASR_CODEGEN_LLVM_STARTUP_CONSTANTS_H
#define LIBASR_CODEGEN_LLVM_STARTUP_CONSTANTS_H

#include <vector>

namespace llvm {
    class GlobalVariable;
    class Module;
}

namespace LCompilers {

    // The initial value of an array is static data, which takes its full size
    // in the object file and the executable. For a numeric or logical array of
    // more than 1 MB that is zero except for a few runs of equal elements, keep
    // only the runs there: the array starts as zero, which takes no space, and
    // a static constructor of `module` stores the runs. It runs before main(),
    // and before the constructors of default priority in the same object file,
    // among them the initializers of Fortran modules. Where object files have
    // constructor priorities (not in Mach-O) this holds for those of other
    // object files too.
    //
    // `arrays` are the candidates, variables that `module` defines. It must
    // not contain one that code of another language can define or read without
    // running static constructors. The others are left as they are.
    void store_large_constants_at_startup(llvm::Module &module,
        const std::vector<llvm::GlobalVariable*> &arrays);

} // namespace LCompilers

#endif // LIBASR_CODEGEN_LLVM_STARTUP_CONSTANTS_H
