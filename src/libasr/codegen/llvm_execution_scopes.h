#ifndef LFORTRAN_LLVM_EXECUTION_SCOPES_H
#define LFORTRAN_LLVM_EXECUTION_SCOPES_H

#include <llvm/IR/Function.h>
#include <llvm/IR/Metadata.h>
#include <llvm/IR/Module.h>
#if LLVM_VERSION_MAJOR >= 17
#include <llvm/Passes/PassBuilder.h>
#endif

namespace LCompilers {

    /*
    Alias scopes that hold for one execution of a procedure.

    The rules for dummy arguments, such as that `x` and `y` do not share
    storage that is modified, hold while the procedure runs. In

        do l = 1, n
            call step(a(3-c)%k, a(c)%k)
            c = 3 - c
        end do

    the storage of the first argument in one iteration is that of the second
    one in the next. If LLVM inlines `step`, its scopes describe the accesses
    of the whole loop, and optimizations that look across iterations, such as
    GVN, read a value before it is stored.

    These scopes are therefore in a domain of their own, and every
    !alias.scope list with one of them also has the guard, a scope that is in
    no !noalias list. LLVM only concludes that two accesses do not alias if the
    !noalias list of one has all scopes of the other in some domain, so the
    guard makes the scopes ineffective. It is only removed while the body of
    the procedure is optimized and not inlined: in the function simplification
    pipeline, which runs before the procedure can be inlined into its callers,
    and after all inlining. The inliner gives the copy of an access scopes in a
    new domain, so that it keeps the guard.

    The guard is never removed in a procedure that may call itself, directly or
    through others, also by an indirect call: LLVM can turn a call of itself into a loop, or move a load of
    the called procedure to the call, so that the body describes several
    executions.
    */

    // Declares `guard` as the guard of the execution scopes of `f`.
    void set_execution_scope_guard(llvm::Function &f, llvm::MDNode *guard);

    // Removes the guard, which makes the execution scopes of `f` effective, or
    // adds it again.
    void activate_execution_scopes(llvm::Function &f);
    void deactivate_execution_scopes(llvm::Function &f);

#if LLVM_VERSION_MAJOR >= 17
    // Adds the passes that do the above to the default pipeline of `pb`, which
    // leaves the execution scopes active. With other versions of LLVM they are
    // never effective.
    void register_execution_scope_passes(llvm::PassBuilder &pb);
#endif

} // namespace LCompilers

#endif // LFORTRAN_LLVM_EXECUTION_SCOPES_H
