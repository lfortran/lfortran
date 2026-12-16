#ifndef LIBASR_PASS_NESTED_VARS_H
#define LIBASR_PASS_NESTED_VARS_H

#include <libasr/asr.h>
#include <libasr/utils.h>
#include <set>

namespace LCompilers {

    void pass_nested_vars(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Lower host frames only for the specified top-level host procedures or
    // programs (and their nested internal procedures).
    void pass_nested_vars_for_hosts(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options,
                                const std::set<ASR::symbol_t*> &hosts);

} // namespace LCompilers

#endif // LIBASR_PASS_NESTED_VARS_H
