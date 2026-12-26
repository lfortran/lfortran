#ifndef LIBASR_PASS_INTENT_OUT_DEALLOCATE_H
#define LIBASR_PASS_INTENT_OUT_DEALLOCATE_H

#include <libasr/asr.h>
#include <libasr/utils.h>

namespace LCompilers {

    // The name of the type-bound procedure through which a scalar polymorphic
    // intent(out) dummy is finalized, cleaned up and default-initialized by
    // its dynamic type. No Fortran name starts with an underscore.
    inline constexpr const char* intent_out_reset_binding_name =
        "__libasr_intent_out_reset";

    // Select step 1 of finalization (F2018 7.5.6.2): an exact-rank FINAL,
    // otherwise an elemental FINAL. A nonelemental scalar never handles arrays.
    ASR::Function_t *select_final_procedure(ASR::Struct_t *st, int rank);

    void pass_intent_out_deallocate(Allocator &al, ASR::TranslationUnit_t &unit,
                                const PassOptions &pass_options);

    // Put at the start of the body of `fn` what its intent(out) dummy
    // argument `fn.m_args[i]` gets on entry: its finalization, the
    // deallocation of it or of its allocatable components, and its default
    // initialization. pass_intent_out_deallocate does this for every dummy
    // argument; this is for a dummy argument that a later pass makes.
    void apply_intent_out_on_entry(Allocator &al, ASR::Function_t &fn,
                                   size_t i);

    // Give the dummy argument `result` of `fn`, which holds what used to be
    // the result of a function (see subroutine_from_function), the state a
    // function result starts out in: its default-initialized components are
    // defined and its allocatable components are unallocated. Unlike an
    // intent(out) dummy argument, it is not finalized on entry (F2018
    // 7.5.6.3 finalizes a function result after the statement that references
    // the function, not when the function is invoked). The statements are
    // put at the start of the body of `fn`.
    void initialize_function_result_on_entry(Allocator &al,
                                ASR::Function_t &fn, ASR::expr_t *result);

    // Append to `out` the statements that finalize `entity`, a nonpolymorphic
    // scalar of derived type (F2018 7.5.6.2): the final subroutines of its
    // type, then its finalizable components, then its parent component, as
    // for an intent(out) dummy argument on entry to a procedure.
    void finalize_entity(Allocator &al, ASR::expr_t *entity,
                         SymbolTable *scope, Vec<ASR::stmt_t*> &out);

    // Append to `out` the statements that apply the default initialization
    // of its type to `entity`, a nonpolymorphic scalar or array of derived
    // type, as for an intent(out) dummy argument on entry to a procedure.
    // Nothing is appended when the type has no default initialization.
    void default_initialize_entity(Allocator &al, ASR::expr_t *entity,
                                   SymbolTable *scope, Vec<ASR::stmt_t*> &out);

} // namespace LCompilers

#endif // LIBASR_PASS_INTENT_OUT_DEALLOCATE_H
