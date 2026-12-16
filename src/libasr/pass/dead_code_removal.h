#ifndef LIBASR_PASS_DEAD_CODE_REMOVAL_H
#define LIBASR_PASS_DEAD_CODE_REMOVAL_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_dead_code_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Removes only the branches of an IF and the cases of a SELECT CASE
    // that a condition or selector decided at compile time does not take,
    // when it references no function, and nothing whose removal drops a
    // function reference.
    void pass_dead_branch_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                                  const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_DEAD_CODE_REMOVAL_H
