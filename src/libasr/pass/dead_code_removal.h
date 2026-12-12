#ifndef LIBASR_PASS_DEAD_CODE_REMOVAL_H
#define LIBASR_PASS_DEAD_CODE_REMOVAL_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_dead_code_removal(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Removes the dead code of the statement list `body`, as
    // pass_dead_code_removal does for a whole unit, and returns whether it
    // removed any. The caller then updates the dependencies, which can name
    // a procedure only removed code called.
    bool dead_code_removal_in_statements(Allocator &al, ASR::stmt_t **&body,
                                size_t &n_body);

} // namespace LCompilers

#endif // LIBASR_PASS_DEAD_CODE_REMOVAL_H
