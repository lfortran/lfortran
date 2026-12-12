#ifndef LIBASR_PASS_REPLACE_OPENMP
#define LIBASR_PASS_REPLACE_OPENMP

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_replace_openmp(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Whether this pass can give each thread of a parallel loop a copy of
    // its own of the variable `v` (`private`, `firstprivate`), which is
    // what the pass that decides locality (parallel_locality.h) asks before
    // it makes a variable of a loop assigned to the host threads private.
    bool openmp_private_copy_supported(const ASR::Variable_t &v);

} // namespace LCompilers

#endif // LIBASR_PASS_REPLACE_OPENMP
