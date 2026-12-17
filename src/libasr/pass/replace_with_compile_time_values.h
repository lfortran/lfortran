#ifndef LIBASR_PASS_REPLACE_WITH_COMPILE_TIME_VALUES_H
#define LIBASR_PASS_REPLACE_WITH_COMPILE_TIME_VALUES_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_replace_with_compile_time_values(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Puts compile-time values in place of the expressions of `function`,
    // and of the procedures it contains, that have them, as
    // pass_replace_with_compile_time_values does for a whole unit.
    void replace_with_compile_time_values_in_function(Allocator &al,
        ASR::Function_t &function);

} // namespace LCompilers

#endif // LIBASR_PASS_REPLACE_WITH_COMPILE_TIME_VALUES_H
