#ifndef LIBASR_PASS_DEAD_CODE_REMOVAL_H
#define LIBASR_PASS_DEAD_CODE_REMOVAL_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_dead_code_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Removes only the statements under a condition, or the cases of a
    // SELECT CASE, that are never taken because the condition or the
    // selector is constant, and none whose removal depends on judging an
    // expression free of side effects.
    void pass_dead_branch_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                                  const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_DEAD_CODE_REMOVAL_H
