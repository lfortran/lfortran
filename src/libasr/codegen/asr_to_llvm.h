#ifndef LFORTRAN_ASR_TO_LLVM_H
#define LFORTRAN_ASR_TO_LLVM_H

#include <libasr/asr.h>
#include <libasr/codegen/evaluator.h>
#include <libasr/pass/pass_manager.h>

namespace LCompilers {

    Result<std::unique_ptr<LLVMModule>> asr_to_llvm(ASR::TranslationUnit_t &asr,
            diag::Diagnostics &diagnostics,
            llvm::LLVMContext &context,
            const LLVMTargetConfig &target_config, Allocator &al,
            LCompilers::PassManager& pass_manager,
            CompilerOptions &compiler_options,
            const std::string &run_fn,
            const std::string &/*global_underscore*/,
            const std::string &infile,
            LocationManager &lm);

    // The name of the global symbol for the variable or procedure `member`
    // of module `m` in the object file that defines `m`, as `visit_Module`
    // of the LLVM backend names it; empty if the backend emits no global of
    // its own for `member` there (a named constant, an interface)
    std::string llvm_module_member_name(const ASR::Module_t &m,
        const ASR::symbol_t &member, const CompilerOptions &compiler_options);

    // The name of the module that `m` belongs to: the root ancestor of a
    // submodule, `m` itself for a module
    std::string module_root_name(const ASR::Module_t &m);

} // namespace LCompilers

#endif // LFORTRAN_ASR_TO_LLVM_H
