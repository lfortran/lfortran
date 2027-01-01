#ifndef LIBASR_PASS_REPLACE_IMPLIED_DO_LOOPS_H
#define LIBASR_PASS_REPLACE_IMPLIED_DO_LOOPS_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    void pass_replace_implied_do_loops(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Lowers the array constructors and constants in `stmts`, new statements
    // of `scope`, in the same way. The names of the temporaries start with
    // `name_prefix` and contain `counter`, which is increased for each one.
    void replace_implied_do_loops(Allocator &al, SymbolTable *scope,
        Vec<ASR::stmt_t*> &stmts, const std::string &name_prefix, int &counter,
        const PassOptions &pass_options);

} // namespace LCompilers

#endif // LIBASR_PASS_REPLACE_IMPLIED_DO_LOOPS_H
