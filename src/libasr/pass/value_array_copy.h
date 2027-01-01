#ifndef LIBASR_PASS_VALUE_ARRAY_COPY_H
#define LIBASR_PASS_VALUE_ARRAY_COPY_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    // Copy non-bind(C) array dummy arguments with the VALUE attribute into
    // local allocatable copies on procedure entry, and rewrite body
    // references to use those local copies so mutations inside the callee
    // never modify the caller's actual argument (F2018 15.5.2.3).
    void pass_value_array_copy(Allocator &al, ASR::TranslationUnit_t &unit,
                               const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_VALUE_ARRAY_COPY_H
