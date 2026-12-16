#ifndef LIBASR_PASS_DEAD_CODE_REMOVAL_H
#define LIBASR_PASS_DEAD_CODE_REMOVAL_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_dead_code_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Folds IF and SELECT CASE constructs whose condition or selector is
    // known at compile time, as pass_dead_code_removal does, and removes
    // nothing else. It folds no condition or selector that references a
    // function the program defines, and drops no such reference.
    void pass_dead_branch_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                                  const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_DEAD_CODE_REMOVAL_H
