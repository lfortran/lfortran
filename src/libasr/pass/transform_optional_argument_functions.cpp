#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/transform_optional_argument_functions.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/symbol_expr_substitution.h>

#include <vector>
#include <string>
#include <set>

/*
Need for the pass
==================

Since LLVM IR does not directly support optional arguments, this ASR pass converts optional
arguments of a function/subroutine and function call or subroutine call to two
non-optional arguments, the first argument is same as the original argument and the second
boolean argument to denote the presence of the original optional argument (i.e. `is_var_present_`).

Transformation by the pass
==========================

Consider a function named 'square' with one integer argument 'x' and 'integer(4)' return type,
and with call made to it, it's Fortran code before this pass would look like:

```fortran
integer(4) function square(x)
    integer(4), intent(in), optional :: x   ! one optional argument
    if (present(x)) then
        square = x*x
    else
        square = 1
    end if
end function square

print *, square(4)                          ! function call with present optional argument '4'
```

and after `transform_optional_argument_functions` pass it would look like:

```fortran
integer(4) function square(x, is_x_present_)
    logical(4), intent(in) :: is_x_present_     ! boolean non-optional argument
    integer(4), intent(in) :: x             ! optional argument 'x' is now non-optional argument
    if (is_x_present_) then
        square = x*x
    else
        square = 1
    end if
end function square

print *, square(4, .true.)                  ! function call with second boolean argument set to .true.
```

This same change is done for every optional argument(s) present in the function/subroutine.
*/
namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

class ReplacePresentCalls: public ASR::BaseExprReplacer<ReplacePresentCalls> {

    private:

    Allocator& al;
    ASR::Function_t* f;

    public:

    ReplacePresentCalls(Allocator& al_, ASR::Function_t* f_) : al{al_}, f{f_}
    {}

    void replace_IntrinsicElementalFunction(ASR::IntrinsicElementalFunction_t* x) {
        if (x->m_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present)) {
            if (!ASR::is_a<ASR::Var_t>(*x->m_args[0])) {
                return;
            }
            ASR::symbol_t* present_arg = ASR::down_cast<ASR::Var_t>(x->m_args[0])->m_v;
            size_t i;
            for( i = 0; i < f->n_args; i++ ) {
                if( ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v ) {
                    if( ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v == present_arg ) {
                        i++;
                        break;
                    }
                }
            }

            if (i < f->n_args) {
                *current_expr = ASRUtils::EXPR(ASR::make_Var_t(al, x->base.base.loc,
                                    ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v));
                return;
            }
        }
        for (size_t i = 0; i < x->n_args; i++) {
            ASR::expr_t** current_expr_copy_12 = current_expr;
            current_expr = &(x->m_args[i]);
            replace_expr(x->m_args[i]);
            current_expr = current_expr_copy_12;
        }
        replace_ttype(x->m_type);
        ASR::expr_t** current_expr_copy_13 = current_expr;
        current_expr = &(x->m_value);
        replace_expr(x->m_value);
        current_expr = current_expr_copy_13;
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        ASR::symbol_t* x_sym = x->m_name;
        bool replace_func_call = false;
        if( ASR::is_a<ASR::ExternalSymbol_t>(*x_sym) ) {
            ASR::ExternalSymbol_t* x_ext_sym = ASR::down_cast<ASR::ExternalSymbol_t>(x_sym);
            if( std::string(x_ext_sym->m_module_name) == "lfortran_intrinsic_builtin" &&
                std::string(x_ext_sym->m_name) == "present" ) {
                replace_func_call = true;
            }
        }

        if( !replace_func_call ) {
            return ;
        }

        ASR::symbol_t* present_arg = ASR::down_cast<ASR::Var_t>(x->m_args[0].m_value)->m_v;
        size_t i;
        for( i = 0; i < f->n_args; i++ ) {
            if( ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v == present_arg ) {
                i++;
                break;
            }
        }

        *current_expr = ASRUtils::EXPR(ASR::make_Var_t(al, x->base.base.loc,
                            ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v));
    }

};


class ReplacePresentCallsVisitor : public ASR::CallReplacerOnExpressionsVisitor<ReplacePresentCallsVisitor>
{
    private:

        ReplacePresentCalls replacer;

    public:

        ReplacePresentCallsVisitor(Allocator& al_,
            ASR::Function_t* f_) : replacer(al_, f_) {}

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.replace_expr(*current_expr);
        }

};

class TransformFunctionsWithOptionalArguments:
    public ASR::BaseWalkVisitor<TransformFunctionsWithOptionalArguments> {

    public:

        Allocator& al;
        std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx;

        TransformFunctionsWithOptionalArguments(Allocator &al_,
            std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx_) :
        al(al_), sym2optionalargidx(sym2optionalargidx_) {}

        void transform_functions_with_optional_arguments(ASR::Function_t* s) {
            Vec<ASR::expr_t*> new_args;
            Vec<ASR::ttype_t*> new_arg_types;
            new_arg_types.reserve(al, s->n_args);
            new_args.reserve(al, s->n_args);
            ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, s->base.base.loc, 4));
            for( size_t i = 0; i < s->n_args; i++ ) {
                ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(s->m_args[i])->m_v;
                new_args.push_back(al, s->m_args[i]);
                new_arg_types.push_back(al, ASRUtils::get_FunctionType(*s)->m_arg_types[i]);
                if( is_presence_optional(arg_sym, true) ) {
                    sym2optionalargidx[&(s->base)].push_back(checked_integer_cast<int32_t>(new_args.size() - 1));
                    std::string presence_bit_arg_name = "__libasr_is_present_" + std::string(ASRUtils::symbol_name(arg_sym));
                    presence_bit_arg_name = s->m_symtab->get_unique_name(presence_bit_arg_name, false);
                    ASR::expr_t* presence_bit_arg = PassUtils::create_auxiliary_variable(
                                                        arg_sym->base.loc, presence_bit_arg_name,
                                                        al, s->m_symtab, logical_type, ASR::intentType::In);
                    new_args.push_back(al, presence_bit_arg);
                    new_arg_types.push_back(al, logical_type);
                }
            }

            ASR::FunctionType_t* function_type = ASRUtils::get_FunctionType(*s);
            function_type->m_arg_types = new_arg_types.p;
            function_type->n_arg_types = new_arg_types.size();
            s->m_args = new_args.p;
            s->n_args = new_args.size();
            ReplacePresentCallsVisitor present_replacer(al, s);
            present_replacer.visit_Function(*s);
        }

        bool is_presence_optional(ASR::symbol_t* sym, bool set_presence_to_required=false) {
            if( ASR::is_a<ASR::Variable_t>(*sym) ) {
                ASR::Variable_t* sym_ = ASR::down_cast<ASR::Variable_t>(sym);
                if (sym_->m_presence == ASR::presenceType::Optional) {
                    if( set_presence_to_required ) {
                        sym_->m_presence = ASR::presenceType::Required;
                    }
                    return true;
                }
            }
            return false;
        }

        bool is_optional_argument_present(ASR::Function_t* s) {
            // bind(C) functions use NULL for absent optional arguments
            // per the Fortran standard; no is_present parameter needed.
            if (ASRUtils::get_FunctionType(s)->m_abi == ASR::abiType::BindC) {
                return false;
            }
            for( size_t i = 0; i < s->n_args; i++ ) {
                ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(s->m_args[i])->m_v;
                if( is_presence_optional(arg_sym) ) {
                    return true;
                }
            }
            return false;
        }

        void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
            // In interactive mode each cell is a TranslationUnit chained to
            // the previous one. A procedure declared in an earlier cell was
            // transformed when that cell was compiled, and this cell's calls
            // to it have to be transformed the same way, so visit the earlier
            // cells too. Transforming is idempotent: once a procedure takes a
            // presence flag instead of an optional argument, there is nothing
            // left for is_optional_argument_present() to find.
            for (SymbolTable *s = x.m_symtab->parent; s != nullptr; s = s->parent) {
                if( !ASRUtils::is_tu_scope(s) ) continue;
                for (auto &item : s->get_scope()) {
                    this->visit_symbol(*item.second);
                }
            }

            ASR::BaseWalkVisitor<TransformFunctionsWithOptionalArguments>
                ::visit_TranslationUnit(x);
        }

        void visit_Function(const ASR::Function_t &x) {
            auto *function = const_cast<ASR::Function_t*>(&x);
            if (is_optional_argument_present(function)) {
                transform_functions_with_optional_arguments(function);
            }
            ASR::BaseWalkVisitor<TransformFunctionsWithOptionalArguments>
                ::visit_Function(x);
        }

};

// A pointer dummy given a nonpointer array target becomes associated with
// it through a temporary pointer, as array_struct_temporary does. When the
// target is itself an optional dummy that may be absent, the temporary
// must not make the pointer dummy present, so `call_arg`, bound to the
// optional pointer dummy `dummy`, is replaced by a temporary pointer that
// is associated with the target only when it is present:
//     if (is_present) then
//         tmp => x
//     else
//         nullify(tmp)
//     end if
// (with no `nullify` for an assumed-rank `x`) and `is_present`, the
// presence of the target, is passed for it as well.
// The association depends only on the target, which a nonpointer dummy
// keeps for the whole procedure, so it can precede the statement, even one
// that evaluates the call several times or under a mask.
void associate_maybe_absent_target_with_pointer(Allocator& al,
        ASR::call_arg_t& call_arg, ASR::Variable_t* dummy,
        ASR::expr_t* is_present, SymbolTable* scope,
        Vec<ASR::stmt_t*>& pass_result) {
    if( call_arg.m_value == nullptr || !ASRUtils::is_pointer(dummy->m_type) ) {
        return;
    }
    ASR::expr_t* target = ASRUtils::get_past_array_physical_cast(call_arg.m_value);
    // Only an array target is handled. A scalar one may be wrapped in
    // another cast, such as the physical cast of a character dummy of a
    // bind(C) procedure, and the pointer dummy is associated with it as is.
    ASR::ttype_t* target_type = ASRUtils::expr_type(target);
    if( !ASRUtils::is_array(target_type) || ASRUtils::is_pointer(target_type) ||
            ASRUtils::is_allocatable(target_type) ) {
        return;
    }
    // `is_present` is the presence of the optional dummy the actual names
    LCOMPILERS_ASSERT(ASR::is_a<ASR::Var_t>(*target));
    const Location& loc = call_arg.loc;
    // An assumed-length `character(len=*)` target gives the local temporary
    // a deferred length instead
    ASR::ttype_t* pointer_type = normalize_string_temporary_type(al, loc,
        get_pointer_type_for_target(al, target, loc));
    std::string pointer_name = scope->get_unique_name(
        "__libasr_created_optional_target_pointer_");
    ASR::expr_t* pointer_variable = PassUtils::create_auxiliary_variable(loc,
        pointer_name, al, scope, pointer_type, ASR::intentType::Local,
        ASRUtils::EXPR2VAR(target)->m_type_declaration, target);
    ASRUtils::ASRBuilder builder(al, loc);
    std::vector<ASR::stmt_t*> absent_body;
    // NULLIFY does not take an assumed-rank pointer; the callee never reads an absent one
    if( !ASRUtils::is_assumed_rank_array(target_type) ) {
        Vec<ASR::expr_t*> nullify_vars; nullify_vars.reserve(al, 1);
        nullify_vars.push_back(al, pointer_variable);
        absent_body.push_back(ASRUtils::STMT(ASR::make_Nullify_t(al, loc,
            nullify_vars.p, nullify_vars.size())));
    }
    pass_result.push_back(al, builder.If(is_present,
        {ASRUtils::STMT(ASR::make_Associate_t(al, loc, pointer_variable, target,
            ASR::pointer_bounds_formType::NoPointerBounds))},
        absent_body));
    call_arg.m_value = pointer_variable;
}

// Creates the local variable that stands in for an absent argument. It is not
// a Fortran entity, so its type's FINAL subroutines are not called for it.
ASR::expr_t* create_absent_argument_placeholder(Allocator& al, const Location& loc,
        std::string& name, SymbolTable* scope, ASR::ttype_t* type,
        ASR::symbol_t* type_declaration, ASR::expr_t* dummy) {
    ASR::expr_t* placeholder = PassUtils::create_auxiliary_variable(loc, name, al,
        scope, type, ASR::intentType::Local, type_declaration, dummy);
    if( ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type)) ) {
        ASRUtils::EXPR2VAR(placeholder)->m_storage =
            ASR::storage_typeType::TemporaryValue;
    }
    return placeholder;
}

// An absent optional dummy of a bind(C) procedure is a null pointer, and
// there is no storage behind it. A scalar dummy that the call reads by value
// (a VALUE dummy, or an intent(in) type(c_ptr) dummy without TARGET of a
// procedure that is not bind(C)) would be read through that pointer before
// the call, so `call_arg`, which names
// the optional dummy of the bind(C) procedure, is replaced by a temporary
// pointer that is associated with it when it is present and with a local
// placeholder otherwise:
//     if (is_present) then
//         tmp => x
//     else
//         tmp => placeholder
//     end if
// The call reads `x` through `tmp` at each evaluation. As in
// associate_maybe_absent_target_with_pointer, the association depends only
// on `x`, so it can precede the statement, even one that evaluates the call
// several times, such as a DO WHILE whose condition calls it. The callee
// does not reference the placeholder when the dummy is absent.
void associate_maybe_absent_bindc_dummy_for_value(Allocator& al,
        ASR::call_arg_t& call_arg, ASR::Variable_t* dummy,
        ASR::expr_t* is_present, SymbolTable* scope,
        Vec<ASR::stmt_t*>& pass_result) {
    ASR::ttype_t* dummy_type = dummy->m_type;
    bool is_read_by_value = dummy->m_value_attr ||
        (ASR::is_a<ASR::CPtr_t>(*dummy_type) &&
         dummy->m_intent == ASR::intentType::In && !dummy->m_target_attr &&
         dummy->m_abi != ASR::abiType::BindC);
    if( call_arg.m_value == nullptr || !is_read_by_value ||
            ASRUtils::is_array(dummy_type) || ASRUtils::is_pointer(dummy_type) ||
            ASRUtils::is_allocatable(dummy_type) ||
            !ASR::is_a<ASR::Var_t>(*call_arg.m_value) ) {
        return;
    }
    ASR::expr_t* target = call_arg.m_value;
    ASR::ttype_t* target_type = ASRUtils::expr_type(target);
    if( ASRUtils::is_array(target_type) || ASRUtils::is_pointer(target_type) ||
            ASRUtils::is_allocatable(target_type) ||
            ASRUtils::is_character(*target_type) ) {
        return;
    }
    const Location& loc = call_arg.loc;
    ASR::symbol_t* type_declaration = ASRUtils::EXPR2VAR(target)->m_type_declaration;
    std::string pointer_name = scope->get_unique_name(
        "__libasr_created_optional_value_pointer_");
    ASR::expr_t* pointer_variable = PassUtils::create_auxiliary_variable(loc,
        pointer_name, al, scope, ASRUtils::make_Pointer_t_util(al, loc,
            ASRUtils::duplicate_type(al, target_type)),
        ASR::intentType::Local, type_declaration, target);
    std::string placeholder_name = scope->get_unique_name(
        "__libasr_created_optional_value_placeholder_");
    ASR::expr_t* placeholder = create_absent_argument_placeholder(al, loc,
        placeholder_name, scope, ASRUtils::duplicate_type(al, target_type),
        type_declaration, target);
    ASRUtils::ASRBuilder builder(al, loc);
    pass_result.push_back(al, builder.If(is_present,
        {ASRUtils::STMT(ASR::make_Associate_t(al, loc, pointer_variable, target,
            ASR::pointer_bounds_formType::NoPointerBounds))},
        {ASRUtils::STMT(ASR::make_Associate_t(al, loc, pointer_variable, placeholder,
            ASR::pointer_bounds_formType::NoPointerBounds))}));
    call_arg.m_value = pointer_variable;
}

template <typename T>
ASR::symbol_t *optional_call_symbol(const T &x) {
    return x.m_name;
}

ASR::symbol_t *optional_call_symbol(const ASR::GpuKernelLaunch_t &x) {
    return x.m_kernel;
}

template <typename T>
ASR::symbol_t *optional_call_original_symbol(const T &x) {
    return x.m_original_name;
}

ASR::symbol_t *optional_call_original_symbol(const ASR::GpuKernelLaunch_t &) {
    return nullptr;
}

ASR::expr_t* forwarded_optional_base(ASR::expr_t* expr) {
    while (expr) {
        if (ASR::is_a<ASR::BufferCast_t>(*expr)) {
            expr = ASR::down_cast<ASR::BufferCast_t>(expr)->m_arg;
            continue;
        }
        if (ASR::is_a<ASR::StringPhysicalCast_t>(*expr)) {
            expr = ASR::down_cast<ASR::StringPhysicalCast_t>(expr)->m_arg;
            continue;
        }
        // A dummy procedure that is passed on to a dummy with another
        // interface
        if (ASR::is_a<ASR::FunctionPointerCast_t>(*expr)) {
            expr = ASR::down_cast<ASR::FunctionPointerCast_t>(expr)->m_arg;
            continue;
        }
        ASR::expr_t* past = ASRUtils::get_past_array_physical_cast(expr);
        if (past != expr) {
            expr = past;
            continue;
        }
        if (ASRUtils::is_stringToArray_cast(expr)) {
            expr = ASR::down_cast<ASR::Cast_t>(expr)->m_arg;
            continue;
        }
        break;
    }
    return expr;
}

ASR::expr_t* rewrap_forwarded_optional(Allocator& al, ASR::expr_t* original,
        ASR::expr_t* replacement) {
    if (ASR::is_a<ASR::BufferCast_t>(*original)) {
        ASR::BufferCast_t* bc = ASR::down_cast<ASR::BufferCast_t>(original);
        return ASRUtils::EXPR(ASR::make_BufferCast_t(
            al, original->base.loc,
            rewrap_forwarded_optional(al, bc->m_arg, replacement),
            bc->m_type, nullptr));
    }
    if (ASR::is_a<ASR::StringPhysicalCast_t>(*original)) {
        ASR::StringPhysicalCast_t* sc = ASR::down_cast<ASR::StringPhysicalCast_t>(original);
        return ASRUtils::EXPR(ASR::make_StringPhysicalCast_t(
            al, original->base.loc,
            rewrap_forwarded_optional(al, sc->m_arg, replacement),
            sc->m_old, sc->m_new, sc->m_type, nullptr));
    }
    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*original)) {
        ASR::ArrayPhysicalCast_t* cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(original);
        return ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
            al, original->base.loc,
            rewrap_forwarded_optional(al, cast->m_arg, replacement),
            ASR::is_a<ASR::Var_t>(*cast->m_arg)
                ? ASR::array_physical_typeType::DescriptorArray : cast->m_old,
            cast->m_new, cast->m_type, nullptr));
    }
    if (ASR::is_a<ASR::FunctionPointerCast_t>(*original)) {
        ASR::FunctionPointerCast_t* cast =
            ASR::down_cast<ASR::FunctionPointerCast_t>(original);
        return ASRUtils::EXPR(ASR::make_FunctionPointerCast_t(
            al, original->base.loc,
            rewrap_forwarded_optional(al, cast->m_arg, replacement),
            cast->m_to, cast->m_type, nullptr));
    }
    if (ASRUtils::is_stringToArray_cast(original)) {
        ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(original);
        return ASRUtils::EXPR(ASR::make_Cast_t(al, original->base.loc,
            rewrap_forwarded_optional(al, cast->m_arg, replacement),
            cast->m_kind, cast->m_type, cast->m_value, cast->m_dest));
    }
    LCOMPILERS_ASSERT(ASR::is_a<ASR::Var_t>(*original));
    return replacement;
}

// A bind(C) or implicit-interface procedure receives NULL for an absent
// optional argument, as it has no presence argument. When the actual argument
// is an optional dummy of an owning function, it is replaced by a temporary
// pointer that is associated with the dummy only when it is present:
//     if (is_present) then
//         tmp => x
//     else
//         nullify(tmp)
//     end if
// as an absent dummy would otherwise be passed as the address of the
// placeholder that its caller made for it.
template <typename T>
bool pass_absent_optional_as_null(Allocator& al, const T& x, ASR::Function_t* func,
        bool is_implicit_interface,
        const std::vector<ASR::Function_t*>& owning_functions,
        std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx,
        SymbolTable* scope, Vec<ASR::call_arg_t>& new_args, Vec<ASR::stmt_t*>& pass_result) {
    bool replaced = false;
    new_args.reserve(al, x.n_args);
    for( size_t i = 0; i < x.n_args; i++ ) {
        ASR::call_arg_t arg = x.m_args[i];
        ASR::expr_t* actual = forwarded_optional_base(arg.m_value);
        bool dummy_is_optional = is_implicit_interface ||
            (i < func->n_args &&
             ASR::is_a<ASR::Variable_t>(*ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v) &&
             ASRUtils::EXPR2VAR(func->m_args[i])->m_presence == ASR::presenceType::Optional);
        if( dummy_is_optional && actual && ASR::is_a<ASR::Var_t>(*actual) &&
                !ASRUtils::is_pointer(ASRUtils::expr_type(actual)) &&
                !ASRUtils::is_allocatable(ASRUtils::expr_type(actual)) ) {
            ASR::expr_t* is_present = nullptr;
            for( ASR::Function_t* owning_function: owning_functions ) {
                std::vector<int32_t>& optional_idx = sym2optionalargidx[&(owning_function->base)];
                for( int32_t k: optional_idx ) {
                    if( ASR::down_cast<ASR::Var_t>(owning_function->m_args[k])->m_v ==
                            ASR::down_cast<ASR::Var_t>(actual)->m_v ) {
                        is_present = owning_function->m_args[k + 1];
                        break;
                    }
                }
                if( is_present ) {
                    break;
                }
            }
            ASR::ttype_t* target_type = ASRUtils::expr_type(actual);
            // The extent of an assumed-size array is unknown, so a pointer
            // cannot be associated with it.
            bool is_assumed_size = ASRUtils::is_array(target_type) &&
                ASRUtils::extract_physical_type(target_type) ==
                    ASR::array_physical_typeType::UnboundedPointerArray;
            if( is_present && !is_assumed_size ) {
                const Location& loc = arg.loc;
                // An assumed-rank target has zero static dimensions, but its
                // pointer must still carry the descriptor and dynamic rank.
                ASR::ttype_t* pointer_type = normalize_string_temporary_type(al,
                    loc, ASRUtils::make_Pointer_t_util(al, loc, target_type));
                if( is_implicit_interface && ASRUtils::is_string_only(pointer_type) ) {
                    // Use DeferredLength so hidden string length arguments
                    // read the descriptor length (0 when nullified, actual
                    // length when present) instead of folding a fixed length.
                    pointer_type = ASRUtils::with_changed<ASR::String_t>(al,
                        pointer_type, [&](ASR::String_t& s) {
                            s.m_len = nullptr;
                            s.m_len_kind = ASR::DeferredLength;
                        });
                }
                LCOMPILERS_ASSERT(!ASRUtils::is_assumed_rank_array(target_type) ||
                    ASRUtils::is_assumed_rank_array(pointer_type));
                std::string pointer_name = scope->get_unique_name(
                    "__libasr_created_optional_target_pointer_");
                ASR::expr_t* pointer_variable = PassUtils::create_auxiliary_variable(loc,
                    pointer_name, al, scope, pointer_type, ASR::intentType::Local,
                    ASRUtils::EXPR2VAR(actual)->m_type_declaration, actual);
                ASRUtils::ASRBuilder builder(al, loc);
                Vec<ASR::expr_t*> nullify_vars; nullify_vars.reserve(al, 1);
                nullify_vars.push_back(al, pointer_variable);
                pass_result.push_back(al, builder.If(is_present,
                    {ASRUtils::STMT(ASR::make_Associate_t(al, loc, pointer_variable, actual,
                        ASR::pointer_bounds_formType::NoPointerBounds))},
                    {ASRUtils::STMT(ASR::make_Nullify_t(al, loc, nullify_vars.p,
                        nullify_vars.size()))}));
                arg.m_value = rewrap_forwarded_optional(al, arg.m_value, pointer_variable);
                replaced = true;
            }
        }
        new_args.push_back(al, arg);
    }
    return replaced;
}

template <typename T>
bool fill_new_args(Vec<ASR::call_arg_t>& new_args, Allocator& al,
    const T& x, SymbolTable* scope, std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx, Vec<ASR::stmt_t*>& pass_result) {
    // The procedure containing the call and the procedures that host it.
    // An actual argument can be an optional dummy of any of them, the
    // latter by host association.
    std::vector<ASR::Function_t*> owning_functions;
    {
        SymbolTable* s = scope;
        while( s && s->asr_owner && ASR::is_a<ASR::symbol_t>(*s->asr_owner) ) {
            ASR::symbol_t* owner_sym = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
            if( ASR::is_a<ASR::Function_t>(*owner_sym) ) {
                owning_functions.push_back(ASR::down_cast<ASR::Function_t>(owner_sym));
            } else if( !ASR::is_a<ASR::Block_t>(*owner_sym) &&
                    !ASR::is_a<ASR::AssociateBlock_t>(*owner_sym) ) {
                break;
            }
            s = s->parent;
        }
    }

    ASR::symbol_t* func_sym = ASRUtils::symbol_get_past_external(
        optional_call_symbol(x));
    if (ASR::is_a<ASR::Variable_t>(*func_sym)) {
        // possible it is a `procedure(cb) :: call_back`
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(func_sym);
        LCOMPILERS_ASSERT(ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(v->m_type)));
        func_sym = ASRUtils::symbol_get_past_external(v->m_type_declaration);
        ASR::ttype_t* new_type = ASRUtils::import_procedure_type(al,
            ASRUtils::ExprStmtDuplicator(al).duplicate_ttype(ASR::down_cast<ASR::Function_t>(
                func_sym)->m_function_signature), v->m_parent_symtab);
        if (ASR::is_a<ASR::Pointer_t>(*v->m_type)) {
            new_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, v->base.base.loc, new_type));
        }
        v->m_type = new_type;
    }
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*func_sym)) {
        ASR::StructMethodDeclaration_t* class_proc = ASR::down_cast<ASR::StructMethodDeclaration_t>(func_sym);
        func_sym = ASRUtils::symbol_get_past_external(class_proc->m_proc);
    }

    if (!ASR::is_a<ASR::Function_t>(*func_sym)) {
        return false;
    }

    ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(func_sym);
    bool replace_func_call = false;
    for( size_t i = 0; i < func->n_args; i++ ) {
        if (std::find(sym2optionalargidx[func_sym].begin(),
                      sym2optionalargidx[func_sym].end(), i)
            != sym2optionalargidx[func_sym].end()) {
            replace_func_call = true;
            break ;
        }
    }

    if( !replace_func_call ) {
        bool is_implicit_iface = ASRUtils::is_implicit_interface_call(
            func, optional_call_original_symbol(x));
        if( ASRUtils::get_FunctionType(func)->m_abi == ASR::abiType::BindC ||
                is_implicit_iface ) {
            return pass_absent_optional_as_null(al, x, func, is_implicit_iface,
                owning_functions, sym2optionalargidx, scope, new_args, pass_result);
        }
        return false;
    }

    // Self is now explicitly in call args, so no offset is needed.
    // The first argument (i=0) for method calls is self.

    new_args.reserve(al, func->n_args);
    for( int i = 0, j = 0; j < (int)func->n_args; j++, i++ ) {
        if( std::find(sym2optionalargidx[func_sym].begin(),
                      sym2optionalargidx[func_sym].end(), j)
            != sym2optionalargidx[func_sym].end() ) {
            ASR::Variable_t* func_arg_j = ASRUtils::EXPR2VAR(func->m_args[j]);
            if( (i >= (int)x.n_args || x.m_args[i].m_value == nullptr) &&
                    ASR::is_a<ASR::FunctionType_t>(*func_arg_j->m_type) ) {
                // An absent procedure is never called, so it is a null of the
                // opaque procedure type. Its interface can name symbols that
                // are local to `func`.
                ASR::call_arg_t null_arg;
                null_arg.loc = x.m_args[i].loc;
                null_arg.m_value = ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                    al, null_arg.loc, ASRUtils::make_opaque_procedure_type(
                        al, null_arg.loc, nullptr), nullptr));
                new_args.push_back(al, null_arg);
            } else if( i >= (int)x.n_args || x.m_args[i].m_value == nullptr ) {
                std::string m_arg_i_name = scope->get_unique_name("__libasr_created_variable_");
                ASR::ttype_t* arg_type = ASRUtils::duplicate_type(al, func_arg_j->m_type);
                if(ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(arg_type))){// Create String type with dummy len info.
                    ASR::String_t* str = ASR::down_cast<ASR::String_t>(
                        ASRUtils::extract_type(arg_type));
                    // The absent argument is represented by a local, which
                    // cannot inherit an assumed length from the dummy.
                    if( str->m_len_kind == ASR::AssumedLength ||
                        (str->m_len && !ASR::is_a<ASR::IntegerConstant_t>(*str->m_len))){
                        ASR::expr_t* zero = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arg_type->base.loc, 0,
                            ASRUtils::TYPE(ASR::make_Integer_t(al, arg_type->base.loc, 4))));
                        arg_type = ASRUtils::with_changed<ASR::String_t>(al, arg_type,
                            [&](ASR::String_t &s) {
                                s.m_len = zero;
                                s.m_len_kind = ASR::ExpressionLength;
                            });
                    }
                }
                ASR::symbol_t* arg_decl = func_arg_j->m_type_declaration;
                if( ASR::is_a<ASR::Array_t>(*arg_type) &&
                    ASR::down_cast<ASR::Array_t>(arg_type)->m_physical_type ==
                        ASR::array_physical_typeType::AssumedRankArray ) {
                    // An assumed-rank dummy has no rank to copy dimensions
                    // from, and assumed rank is only meaningful on a dummy
                    // argument anyway. This placeholder stands in for an
                    // argument that is absent, so it is never accessed and
                    // the element type is enough.
                    arg_type = ASRUtils::duplicate_type(al,
                        ASR::down_cast<ASR::Array_t>(arg_type)->m_type);
                } else if( ASR::is_a<ASR::Array_t>(*arg_type) ) { // Create dummy array dims
                    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(arg_type);
                    ASR::ttype_t* element_type = array_t->m_type;
                    if( ASRUtils::is_class_type(element_type) &&
                            !ASRUtils::is_unlimited_polymorphic_type(element_type) ) {
                        // ASR verification requires a struct-typed variable
                        // to have a type declaration
                        LCOMPILERS_ASSERT(arg_decl != nullptr);
                        ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(arg_decl);
                        // A local non-allocatable polymorphic array has no
                        // dynamic type, so the placeholder is an array of
                        // the declared type instead. An abstract declared
                        // type cannot have such an array, so its placeholder
                        // keeps the dummy's type. Like a scalar class
                        // placeholder, its class wrapper is then initialized
                        // with the declared type and no data.
                        if( ASR::is_a<ASR::Struct_t>(*struct_sym) &&
                                !ASR::down_cast<ASR::Struct_t>(struct_sym)->m_is_abstract ) {
                            element_type = ASRUtils::make_StructType_t_util(al,
                                element_type->base.loc, arg_decl, true);
                        }
                    }
                    Vec<ASR::dimension_t> dims;
                    dims.reserve(al, array_t->n_dims);
                    for( int i = 0; i < (int)array_t->n_dims; i++ ) {
                        ASR::dimension_t dim;
                        dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arg_type->base.loc, 1,
                                            ASRUtils::TYPE(ASR::make_Integer_t(al, arg_type->base.loc, 4))));
                        dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arg_type->base.loc, 1,
                                            ASRUtils::TYPE(ASR::make_Integer_t(al, arg_type->base.loc, 4))));
                        dim.loc = arg_type->base.loc;
                        dims.push_back(al, dim);
                    }
                    arg_type = ASRUtils::TYPE(ASR::make_Array_t(al, arg_type->base.loc,
                                element_type, dims.p, dims.size(),
                                (ASRUtils::is_character(*element_type) || ASRUtils::is_class_type(element_type))
                                    ? ASR::PointerArray : ASR::FixedSizeArray, ASR::memory_spaceType::Global));
                }
                ASR::expr_t* m_arg_i = create_absent_argument_placeholder(al,
                    x.m_args[i].loc, m_arg_i_name, scope, arg_type, arg_decl, func->m_args[j]);
                arg_type = ASRUtils::expr_type(m_arg_i);
                if( ASRUtils::is_array(arg_type) &&
                    ASRUtils::extract_physical_type(arg_type) !=
                    ASRUtils::extract_physical_type(func_arg_j->m_type)) {
                    ASR::ttype_t* m_type = ASRUtils::duplicate_type(al, arg_type, nullptr,
                        ASRUtils::extract_physical_type(func_arg_j->m_type), true);
                    m_arg_i = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                        al, m_arg_i->base.loc, m_arg_i, ASRUtils::extract_physical_type(arg_type),
                        ASRUtils::extract_physical_type(func_arg_j->m_type), m_type, nullptr));
                }
                ASR::call_arg_t m_call_arg_i;
                m_call_arg_i.loc = x.m_args[i].loc;
                m_call_arg_i.m_value = m_arg_i;
                new_args.push_back(al, m_call_arg_i);
            } else {
                new_args.push_back(al, x.m_args[i]);
            }
            ASR::ttype_t* logical_t = ASRUtils::TYPE(ASR::make_Logical_t(al,
                                        x.m_args[i].loc, 4));
            ASR::expr_t* is_present = nullptr;
            // Whether `is_present` is the presence of an optional dummy of
            // an owning function, which the actual names
            bool is_present_of_owning_dummy = false;
            // Whether that dummy is an optional dummy of a bind(C) procedure
            bool is_present_of_bindc_dummy = false;
            if( i >= (int)x.n_args || x.m_args[i].m_value == nullptr ) {
                is_present = ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                    al, x.m_args[0].loc, false, logical_t));
            } else {
                for( ASR::Function_t* owning_function: owning_functions ) {
                    size_t k;
                    bool k_found = false;
                    ASR::expr_t* original_expr =
                        forwarded_optional_base(x.m_args[i].m_value);
                    // A character dummy of a bind(C) procedure is passed on
                    // to a character dummy of another procedure through a
                    // physical cast
                    if( ASR::is_a<ASR::StringPhysicalCast_t>(*original_expr) ) {
                        original_expr = ASR::down_cast<ASR::StringPhysicalCast_t>(
                            original_expr)->m_arg;
                    }
                    for( k = 0; k < owning_function->n_args; k++ ) {
                        if( ASR::is_a<ASR::Var_t>(*original_expr) && ASR::down_cast<ASR::Var_t>(owning_function->m_args[k])->m_v ==
                            ASR::down_cast<ASR::Var_t>(original_expr)->m_v ) {
                            k_found = true;
                            break ;
                        }
                    }

                    if( k_found && std::find(sym2optionalargidx[&(owning_function->base)].begin(),
                            sym2optionalargidx[&(owning_function->base)].end(), k)
                                != sym2optionalargidx[&(owning_function->base)].end() ) {
                        is_present = owning_function->m_args[k + 1];
                        is_present_of_owning_dummy = true;
                    } else if( k_found &&
                            ASRUtils::get_FunctionType(owning_function)->m_abi ==
                                ASR::abiType::BindC &&
                            ASR::is_a<ASR::Variable_t>(*ASR::down_cast<ASR::Var_t>(
                                owning_function->m_args[k])->m_v) &&
                            ASRUtils::EXPR2VAR(owning_function->m_args[k])->m_presence ==
                                ASR::presenceType::Optional ) {
                        // An optional dummy of a bind(c) procedure has no
                        // presence argument: it is absent when its pointer
                        // is null, which present() checks.
                        Vec<ASR::expr_t*> present_args;
                        present_args.reserve(al, 1);
                        present_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al,
                            x.m_args[i].loc, ASR::down_cast<ASR::Var_t>(
                                owning_function->m_args[k])->m_v)));
                        is_present = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                            al, x.m_args[i].loc,
                            static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present),
                            present_args.p, present_args.n, 0, logical_t, nullptr));
                        is_present_of_owning_dummy = true;
                        is_present_of_bindc_dummy = true;
                    }
                    if( k_found ) {
                        break;
                    }
                }

                if( is_present == nullptr ) {
                    ASR::expr_t* arg_i = x.m_args[i].m_value;
                    const Location& loc = arg_i->base.loc;
                    LCOMPILERS_ASSERT(arg_i != nullptr);
                    ASR::expr_t* unwrapped_arg_i = arg_i;
                    if (ASR::is_a<ASR::BufferCast_t>(*unwrapped_arg_i)) {
                        unwrapped_arg_i = ASR::down_cast<ASR::BufferCast_t>(unwrapped_arg_i)->m_arg;
                    }
                    if (ASR::is_a<ASR::StringPhysicalCast_t>(*unwrapped_arg_i)) {
                        unwrapped_arg_i = ASR::down_cast<ASR::StringPhysicalCast_t>(unwrapped_arg_i)->m_arg;
                    }
                    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*unwrapped_arg_i)) {
                        unwrapped_arg_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(unwrapped_arg_i)->m_arg;
                    }
                    if (ASR::is_a<ASR::FunctionPointerCast_t>(*unwrapped_arg_i)) {
                        unwrapped_arg_i = ASR::down_cast<ASR::FunctionPointerCast_t>(unwrapped_arg_i)->m_arg;
                    }
                    bool is_dummy_pointer = ASRUtils::is_pointer(func_arg_j->m_type);
                    bool is_data_pointer = ASRUtils::is_pointer(ASRUtils::expr_type(unwrapped_arg_i));
                    bool is_proc_pointer = ASR::is_a<ASR::FunctionType_t>(
                        *ASRUtils::expr_type(arg_i)) &&
                        ASR::is_a<ASR::Var_t>(*arg_i) &&
                        ASR::is_a<ASR::Variable_t>(
                            *ASR::down_cast<ASR::Var_t>(arg_i)->m_v) &&
                        ASRUtils::EXPR2VAR(arg_i)->m_intent == ASR::intentType::Local;
                    if( !is_dummy_pointer && (is_data_pointer || is_proc_pointer) ) {
                        ASR::ttype_t* associated_type_ = ASRUtils::TYPE(
                            ASR::make_Logical_t(al, loc, 4));
                        is_present = ASRUtils::EXPR(ASR::make_PointerAssociated_t(
                            al, loc, is_data_pointer ? unwrapped_arg_i : arg_i, nullptr, associated_type_, nullptr));
                    } else {
                        is_present = ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                            al, loc, true, logical_t));
                    }
                }
            }
            if( is_present_of_owning_dummy ) {
                associate_maybe_absent_target_with_pointer(al, new_args.p[new_args.n - 1],
                    func_arg_j, is_present, scope, pass_result);
            }
            if( is_present_of_bindc_dummy ) {
                associate_maybe_absent_bindc_dummy_for_value(al, new_args.p[new_args.n - 1],
                    func_arg_j, is_present, scope, pass_result);
            }
            ASR::call_arg_t present_arg;
            present_arg.loc = x.m_args[i].loc;
            ASR::expr_t* raw_arg_val = (i < (int)x.n_args) ? x.m_args[i].m_value : nullptr;
            ASR::BufferCast_t* unwrapped_buf_cast = nullptr;
            ASR::ArrayPhysicalCast_t* unwrapped_arr_cast = nullptr;
            ASR::StringPhysicalCast_t* unwrapped_str_cast = nullptr;
            if (raw_arg_val && ASR::is_a<ASR::BufferCast_t>(*raw_arg_val)) {
                unwrapped_buf_cast = ASR::down_cast<ASR::BufferCast_t>(raw_arg_val);
                raw_arg_val = unwrapped_buf_cast->m_arg;
            }
            if (raw_arg_val && ASR::is_a<ASR::ArrayPhysicalCast_t>(*raw_arg_val)) {
                unwrapped_arr_cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(raw_arg_val);
                raw_arg_val = unwrapped_arr_cast->m_arg;
            }
            if (raw_arg_val && ASR::is_a<ASR::StringPhysicalCast_t>(*raw_arg_val)) {
                unwrapped_str_cast = ASR::down_cast<ASR::StringPhysicalCast_t>(raw_arg_val);
                raw_arg_val = unwrapped_str_cast->m_arg;
            }
            // The value of an allocatable variable is not an allocatable
            // actual argument, which would be absent when it is unallocated.
            // `func` has the presence arguments already, `x` does not.
            bool is_copied_by_caller = raw_arg_val && !x.m_args[i].m_by_reference &&
                ASRUtils::can_pass_by_reference(x.m_args[i].m_value, func_arg_j,
                    ASRUtils::get_FunctionType(func)->m_elemental);
            if( raw_arg_val && !is_copied_by_caller &&
                ASRUtils::is_allocatable(raw_arg_val) &&
                !ASRUtils::is_allocatable(func_arg_j->m_type) ) {
                ASR::expr_t* arg_expr = raw_arg_val;
                ASR::ttype_t* arg_expr_type = ASRUtils::expr_type(arg_expr);
                // Create a temporary variable if arg_expr is a FunctionCall
                // This is to avoid calling the function more than once
                if (ASR::is_a<ASR::FunctionCall_t>(*arg_expr)) {
                    std::string dummy_variable_name = scope->get_unique_name("__libasr_created_dummy_variable_functioncall_");
                    ASR::symbol_t* arg_expr_decl = nullptr;
                    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_expr_type))) {
                        arg_expr_decl = ASRUtils::import_struct_sym_as_external(
                            al, arg_expr, scope);
                    }
                    ASR::expr_t* dummy_variable = PassUtils::create_auxiliary_variable(
                        x.m_args[i].loc, dummy_variable_name, al, scope,
                        arg_expr_type, ASR::intentType::Local, arg_expr_decl);
                    ASR::stmt_t* assignment = ASRUtils::STMT(
                            ASRUtils::make_Assignment_t_util(al, x.m_args[i].loc, dummy_variable,
                                arg_expr, nullptr, false, ASRUtils::is_array(arg_expr_type)));
                    pass_result.push_back(al, assignment);
                    arg_expr = dummy_variable;
                }
                Vec<ASR::expr_t*> arg_expr_vec;
                arg_expr_vec.reserve(al, 1);
                arg_expr_vec.push_back(al, arg_expr);
                ASR::expr_t* is_allocated = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(
                    al, x.m_args[i].loc, static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                    arg_expr_vec.p, arg_expr_vec.n, 0, logical_t, nullptr));
                is_present = ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, x.m_args[i].loc,
                    is_allocated, ASR::logicalbinopType::And, is_present, logical_t, nullptr));

                // If the argument is allocated then pass in the actual argument
                // else pass in a dummy variable allocated on the stack
                // This is to prevent passing in unallocated arguments when non-allocatable arguments are expected by the procedure
                ASR::symbol_t* arg_decl = func_arg_j->m_type_declaration;
                ASR::ttype_t* dummy_variable_type = ASRUtils::duplicate_type(al, func_arg_j->m_type);
                ASR::expr_t* dummy_decl_var = func->m_args[j];

                // The pointer variable has the type of the actual argument, so
                // for a derived type actual it must also take its declaration
                // from the actual argument, not from the (possibly polymorphic
                // or parent type) dummy argument
                ASR::symbol_t* pointer_decl = arg_decl;
                ASR::expr_t* pointer_decl_var = func->m_args[j];
                bool is_struct_actual = ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::extract_type(arg_expr_type));
                if (is_struct_actual) {
                    pointer_decl = nullptr;
                    pointer_decl_var = arg_expr;
                }

                if (unwrapped_buf_cast != nullptr) {
                    // Under BufferCast, the actual's element type/rank may differ
                    // from the formal's. Build dummy_variable_type from the actual's
                    // type so Associate(pointer_variable, dummy_variable) stays
                    // strictly well-typed in ASR.
                    dummy_variable_type = ASRUtils::duplicate_type(
                        al, ASRUtils::type_get_past_allocatable_pointer(arg_expr_type));
                    arg_decl = pointer_decl;
                    dummy_decl_var = pointer_decl_var;
                }
                // We make dummy variable allocatable if class type because 
                // local class variable should be llvm pointer
                if (ASRUtils::is_class_type(dummy_variable_type)) {
                    dummy_variable_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(
                        al, dummy_variable_type->base.loc, dummy_variable_type));
                }
                if (arg_decl && ASRUtils::is_unlimited_polymorphic_type(arg_decl)) {
                    dummy_variable_type = ASRUtils::duplicate_type(al, ASRUtils::type_get_past_allocatable_pointer(arg_expr_type));
                    if (is_struct_actual) {
                        arg_decl = nullptr;
                        dummy_decl_var = arg_expr;
                    }
                }
                {
                    ASR::ttype_t* formal_t = func_arg_j->m_type;
                    if (ASR::is_a<ASR::Array_t>(*formal_t) &&
                        ASR::down_cast<ASR::Array_t>(formal_t)->m_physical_type
                            == ASR::array_physical_typeType::AssumedRankArray) {
                        dummy_variable_type = ASRUtils::duplicate_type(al,
                            ASRUtils::type_get_past_allocatable_pointer(arg_expr_type));
                    }
                }
                ASR::ttype_t* pointer_variable_type = ASRUtils::duplicate_type(al, ASRUtils::type_get_past_allocatable_pointer(arg_expr_type));
                // Don't declare AssumedLength strings, they are only arguments
                if (ASRUtils::is_string_only(dummy_variable_type) || ASRUtils::is_array_of_strings(dummy_variable_type)) {
                    ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, dummy_variable_type->base.loc, 4));
                    ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, dummy_variable_type->base.loc, 1, int_type));
                    dummy_variable_type = ASRUtils::with_changed<ASR::String_t>(al,
                        dummy_variable_type, [&](ASR::String_t &s) {
                            s.m_len_kind = ASR::ExpressionLength;
                            s.m_len = one;
                        });
                }
                // Pass in a FixedSizeArray matching pointer_variable_type's rank when a
                // non-allocatable array is expected (including explicit-shape PointerArray
                // dummies whose extents belong to the callee scope or whose rank differs
                // from the actual argument via sequence association).
                if (ASRUtils::is_array(dummy_variable_type) &&
                    !ASRUtils::is_allocatable(dummy_variable_type) &&
                    !ASRUtils::is_assumed_rank_array(dummy_variable_type)) {
                    size_t n_dims = ASRUtils::is_array(pointer_variable_type)
                        ? ASRUtils::extract_n_dims_from_ttype(pointer_variable_type)
                        : ASRUtils::extract_n_dims_from_ttype(dummy_variable_type);
                    Vec<ASR::dimension_t> dims;
                    dims.reserve(al, n_dims);
                    for (size_t i = 0; i < n_dims; i++) {
                        ASR::dimension_t dim;
                        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, dummy_variable_type->base.loc, 4));
                        ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, dummy_variable_type->base.loc, 1, int_type));
                        dim.loc = dummy_variable_type->base.loc;
                        dim.m_start = one;
                        dim.m_length = one;
                        dims.push_back(al, dim);
                    }
                    ASR::array_physical_typeType phy_type = ASR::array_physical_typeType::FixedSizeArray;
                    if (ASRUtils::is_string_only(ASRUtils::extract_type(dummy_variable_type))) {
                        phy_type = ASR::array_physical_typeType::PointerArray;
                    }
                    dummy_variable_type = ASRUtils::TYPE(
                            ASR::make_Array_t(
                                al, dummy_variable_type->base.loc, ASRUtils::extract_type(dummy_variable_type), dims.p, n_dims, phy_type, ASR::memory_spaceType::Global));
                }
                if (ASRUtils::is_assumed_rank_array(func_arg_j->m_type) &&
                    !ASRUtils::is_allocatable(func_arg_j->m_type)) {
                    ASR::ttype_t* arg_no_alloc = ASRUtils::type_get_past_allocatable_pointer(arg_expr_type);
                    ASR::ttype_t* elem_type = ASRUtils::duplicate_type(
                        al, ASRUtils::extract_type(arg_no_alloc));
                    if (ASR::is_a<ASR::String_t>(*elem_type)) {
                        ASR::String_t* str = ASR::down_cast<ASR::String_t>(elem_type);
                        if (str->m_len_kind != ASR::ExpressionLength ||
                                str->m_len == nullptr) {
                            ASR::ttype_t* int_type = ASRUtils::TYPE(
                                ASR::make_Integer_t(al, elem_type->base.loc, 4));
                            ASR::expr_t* one = ASRUtils::EXPR(
                                ASR::make_IntegerConstant_t(al, elem_type->base.loc, 1, int_type));
                            elem_type = ASRUtils::TYPE(ASR::make_String_t(al,
                                elem_type->base.loc, str->m_kind, one,
                                ASR::ExpressionLength, str->m_physical_type));
                        }
                    }
                    if (ASRUtils::is_array(arg_no_alloc)) {
                        size_t n_dims_actual = ASRUtils::extract_n_dims_from_ttype(arg_no_alloc);
                        Vec<ASR::dimension_t> dims;
                        dims.reserve(al, n_dims_actual);
                        for (size_t d = 0; d < n_dims_actual; d++) {
                            ASR::dimension_t dim;
                            ASR::ttype_t* int_type = ASRUtils::TYPE(
                                ASR::make_Integer_t(al, dummy_variable_type->base.loc, 4));
                            ASR::expr_t* one = ASRUtils::EXPR(
                                ASR::make_IntegerConstant_t(al, dummy_variable_type->base.loc, 1, int_type));
                            dim.loc = dummy_variable_type->base.loc;
                            dim.m_start = one;
                            dim.m_length = one;
                            dims.push_back(al, dim);
                        }
                        ASR::array_physical_typeType phy_type = ASR::array_physical_typeType::FixedSizeArray;
                        if (ASRUtils::is_string_only(elem_type)) {
                            phy_type = ASR::array_physical_typeType::PointerArray;
                        }
                        dummy_variable_type = ASRUtils::TYPE(
                            ASR::make_Array_t(al, dummy_variable_type->base.loc,
                                elem_type, dims.p, n_dims_actual, phy_type, ASR::memory_spaceType::Global));
                    } else {
                        // Scalar actual argument
                        dummy_variable_type = elem_type;
                    }
                }
                std::string pointer_name = scope->get_unique_name("__libasr_created_variable_pointer_");
                pointer_variable_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, pointer_variable_type->base.loc, pointer_variable_type));
                ASR::expr_t* pointer_variable = PassUtils::create_auxiliary_variable(
                    x.m_args[i].loc, pointer_name, al, scope, pointer_variable_type, ASR::intentType::Local, pointer_decl, pointer_decl_var);
                // The pointer points to the allocated actual, an allocatable
                // array, or to the local placeholder below, an explicit-shape
                // array: both are contiguous. Declaring it CONTIGUOUS keeps a
                // CONTIGUOUS dummy from checking and copying it at every call.
                if (ASRUtils::is_array(pointer_variable_type)) {
                    ASRUtils::EXPR2VAR(pointer_variable)->m_contiguous_attr = true;
                }

                ASRUtils::ASRBuilder builder(al, x.base.base.loc);

                std::vector<ASR::stmt_t*> if_body, else_body;
                if_body.push_back(ASRUtils::STMT(ASR::make_Associate_t(al, dummy_variable_type->base.loc, pointer_variable, arg_expr, ASR::pointer_bounds_formType::NoPointerBounds)));
                bool is_elemental_actual = ASRUtils::is_array(arg_expr_type) &&
                    !ASRUtils::is_array(func_arg_j->m_type);
                if (is_elemental_actual || (ASRUtils::is_array(dummy_variable_type) &&
                        ASRUtils::is_class_type(ASRUtils::extract_type(dummy_variable_type)))) {
                    // A local non-allocatable polymorphic array has no dynamic
                    // type, so there is no dummy to point to. Neither is there
                    // one for an array passed to a scalar dummy of an elemental
                    // procedure. The argument is passed as absent and never
                    // accessed, so pass a disassociated pointer instead.
                    Vec<ASR::expr_t*> nullify_vars;
                    nullify_vars.reserve(al, 1);
                    nullify_vars.push_back(al, pointer_variable);
                    else_body.push_back(ASRUtils::STMT(ASR::make_Nullify_t(al,
                        dummy_variable_type->base.loc, nullify_vars.p, nullify_vars.size())));
                } else {
                    std::string dummy_variable_name = scope->get_unique_name("__libasr_created_dummy_variable_");
                    ASR::expr_t* dummy_variable = create_absent_argument_placeholder(al,
                        x.m_args[i].loc, dummy_variable_name, scope, dummy_variable_type, arg_decl, dummy_decl_var);
                    else_body.push_back(ASRUtils::STMT(ASR::make_Associate_t(al, dummy_variable_type->base.loc, pointer_variable, dummy_variable, ASR::pointer_bounds_formType::NoPointerBounds)));
                }

                pass_result.push_back(al, builder.If(is_allocated, if_body, else_body));

                ASR::call_arg_t replaced_arg;
                replaced_arg.loc = x.m_args[i].loc;
                ASR::expr_t* replaced_val = pointer_variable;
                if (unwrapped_str_cast) {
                    replaced_val = ASRUtils::EXPR(ASR::make_StringPhysicalCast_t(
                        al, x.m_args[i].loc, replaced_val,
                        unwrapped_str_cast->m_old,
                        unwrapped_str_cast->m_new,
                        unwrapped_str_cast->m_type,
                        nullptr));
                }
                if (unwrapped_arr_cast) {
                    replaced_val = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                        al, x.m_args[i].loc, replaced_val,
                        ASRUtils::extract_physical_type(ASRUtils::expr_type(replaced_val)),
                        unwrapped_arr_cast->m_new,
                        unwrapped_arr_cast->m_type,
                        nullptr));
                }
                if (unwrapped_buf_cast) {
                    replaced_val = ASRUtils::EXPR(ASR::make_BufferCast_t(
                        al, unwrapped_buf_cast->base.base.loc, replaced_val,
                        unwrapped_buf_cast->m_type, nullptr));
                }
                replaced_arg.m_value = replaced_val;
                new_args.p[new_args.n - 1] = replaced_arg;
            }
            present_arg.m_value = is_present;
            new_args.push_back(al, present_arg);
            j++;
        } else {
            new_args.push_back(al, x.m_args[i]);
        }
    }
    LCOMPILERS_ASSERT(func->n_args == new_args.size());
    return true;
}

class ReplaceFunctionCallsWithOptionalArguments: public ASR::BaseExprReplacer<ReplaceFunctionCallsWithOptionalArguments> {

    private:

    Allocator& al;
    std::set<ASR::expr_t*> new_func_calls;
    Vec<ASR::stmt_t*>& pass_result;

    public:

    std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx;
    SymbolTable* current_scope;

    ReplaceFunctionCallsWithOptionalArguments(Allocator& al_,
        std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx_, Vec<ASR::stmt_t*>& pass_result_) :
        al(al_), pass_result(pass_result_), sym2optionalargidx(sym2optionalargidx_), current_scope(nullptr)
    {}

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        if( new_func_calls.find(*current_expr) != new_func_calls.end() ) {
            return ;
        }
        Vec<ASR::call_arg_t> new_args;
        if( !fill_new_args(new_args, al, *x, current_scope, sym2optionalargidx, pass_result) ) {
            return ;
        }
        *current_expr = ASRUtils::EXPR(ASRUtils::make_FunctionCall_t_util(al,
                            x->base.base.loc, x->m_name, x->m_original_name,
                            new_args.p, new_args.size(), x->m_type, x->m_value,
                            x->m_dt));
        new_func_calls.insert(*current_expr);
    }

};


class ReplaceFunctionCallsWithOptionalArgumentsVisitor : public ASR::CallReplacerOnExpressionsVisitor<ReplaceFunctionCallsWithOptionalArgumentsVisitor>
{
    private:

        Allocator& al;
        ReplaceFunctionCallsWithOptionalArguments replacer;
        Vec<ASR::stmt_t*> pass_result;
        Vec<ASR::stmt_t*>* parent_body;
        // The body that holds the outermost WHERE being visited, if any. A
        // WHERE construct contains assignments only, so the statements made
        // for the calls in it go before it instead. This keeps the pointer
        // association of associate_maybe_absent_target_with_pointer valid,
        // as it depends only on a dummy. Other statements, such as one
        // evaluating a function result into a temporary, are then evaluated
        // before the construct, as they already are for calls without
        // optional arguments (see #14901).
        Vec<ASR::stmt_t*>* where_parent_body;

    public:

        ReplaceFunctionCallsWithOptionalArgumentsVisitor(Allocator& al_,
            std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx_) :
        al(al_), replacer(al_, sym2optionalargidx_, pass_result), parent_body(nullptr),
        where_parent_body(nullptr) {
            pass_result.n = 0;
            pass_result.reserve(al_, 0);
        }

        void visit_Where(const ASR::Where_t& x) {
            if( where_parent_body != nullptr ) {
                ASR::CallReplacerOnExpressionsVisitor<
                    ReplaceFunctionCallsWithOptionalArgumentsVisitor>::visit_Where(x);
                return;
            }
            where_parent_body = parent_body;
            ASR::CallReplacerOnExpressionsVisitor<
                ReplaceFunctionCallsWithOptionalArgumentsVisitor>::visit_Where(x);
            where_parent_body = nullptr;
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);
            for (size_t i = 0; i < n_body; i++) {
                body.push_back(al, m_body[i]);
            }
            Vec<ASR::stmt_t*>* hoisted_body = where_parent_body ?
                where_parent_body : parent_body;
            if( hoisted_body ) {
                for (size_t j=0; j < pass_result.size(); j++) {
                    hoisted_body->push_back(al, pass_result[j]);
                }
            }
            // pass_result can contain FunctionCalls which need to be replaced
            // Run the pass till no more statements are added to body
            bool converge = false;
            const int NUM_TRIES = 10;
            for (size_t k = 0; k < NUM_TRIES; k++) {
                Vec<ASR::stmt_t*> new_body;
                new_body.reserve(al, body.n);
                for (size_t i = 0; i < body.n; i++) {
                    pass_result.n = 0;
                    pass_result.reserve(al, 1);
                    Vec<ASR::stmt_t*>* parent_body_copy = parent_body;
                    parent_body = &new_body;
                    visit_stmt(*body[i]);
                    parent_body = parent_body_copy;
                    Vec<ASR::stmt_t*>& stmt_body = where_parent_body ?
                        *where_parent_body : new_body;
                    for (size_t j=0; j < pass_result.size(); j++) {
                        stmt_body.push_back(al, pass_result[j]);
                    }
                    new_body.push_back(al, body[i]);
                }
                if (body.n == new_body.n) {
                    converge = true;
                    break;
                }
                body.n = new_body.n;
                body.p = new_body.p;
            }
            if (!converge) {
                throw LCompilersException("FunctionCall nesting is too high, didn't converge in " + std::to_string(NUM_TRIES) + " tries.");
            }
            m_body = body.p;
            n_body = body.size();
            pass_result.n = 0;
        }

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.current_scope = current_scope;
            replacer.replace_expr(*current_expr);
        }

};

class ReplaceSubroutineCallsWithOptionalArgumentsVisitor : public PassUtils::PassVisitor<ReplaceSubroutineCallsWithOptionalArgumentsVisitor>
{

    public:

        std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx;

        ReplaceSubroutineCallsWithOptionalArgumentsVisitor(Allocator& al_,
            std::map<ASR::symbol_t*, std::vector<int32_t>>& sym2optionalargidx_):
        PassVisitor(al_, nullptr), sym2optionalargidx(sym2optionalargidx_)
        {
            pass_result.reserve(al, 1);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            Vec<ASR::call_arg_t> new_args;
            if( !fill_new_args(new_args, al, x, current_scope, sym2optionalargidx, pass_result) ) {
                return ;
            }
            pass_result.push_back(al, ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(al,
                                    x.base.base.loc, x.m_name, x.m_original_name,
                                    new_args.p, new_args.size(), x.m_dt,
                                    nullptr, false)));
        }

        void visit_GpuKernelLaunch(const ASR::GpuKernelLaunch_t &x) {
            Vec<ASR::call_arg_t> args;
            if (!fill_new_args(args, al, x, current_scope,
                    sym2optionalargidx, pass_result)) {
                return;
            }
            const Location &loc = x.base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            std::map<ASR::symbol_t*, ASR::expr_t*> captures;
            std::set<size_t> presence_args;
            size_t inserted = 0;
            for (int32_t index : sym2optionalargidx[x.m_kernel]) {
                ASR::expr_t *actual = ASRUtils::get_past_array_physical_cast(
                    args[index].m_value);
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Var_t>(*actual));
                ASR::ttype_t *type = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(actual));
                ASR::expr_t *present = args[index + 1].m_value;
                ASR::expr_t *capture;
                ASR::symbol_t *type_decl =
                    ASRUtils::EXPR2VAR(actual)->m_type_declaration;
                if (ASRUtils::is_array(type) || ASRUtils::is_struct(*type)) {
                    // Measure and transfer the view, not an absent descriptor.
                    // Its empty backing storage does not change presence.
                    ASR::ttype_t *target_type = ASRUtils::is_array(type)
                        ? ASRUtils::duplicate_type_with_empty_dims(al, type)
                        : ASRUtils::duplicate_type(al, type);
                    capture = b.Variable(current_scope,
                        current_scope->get_unique_name("__gpu_optional"),
                        ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, target_type)),
                        ASR::intentType::Local, type_decl);
                    ASRUtils::EXPR2VAR(capture)->m_contiguous_attr =
                        ASRUtils::is_simply_contiguous(actual);
                    ASR::ttype_t *empty_type = ASRUtils::is_array(type)
                        ? b.Array(std::vector<int64_t>(
                            ASRUtils::extract_n_dims_from_ttype(type), 0),
                            ASRUtils::duplicate_type(al,
                                ASRUtils::extract_type(type)))
                        : ASRUtils::duplicate_type(al, type);
                    ASR::expr_t *empty = b.Variable(current_scope,
                        current_scope->get_unique_name("__gpu_absent"),
                        empty_type, ASR::intentType::Local, type_decl);
                    auto associate = [&](ASR::expr_t *target) {
                        return ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                            capture, target,
                            ASR::pointer_bounds_formType::NoPointerBounds));
                    };
                    pass_result.push_back(al, b.If(present,
                        {associate(actual)}, {associate(empty)}));
                } else {
                    capture = b.Variable(current_scope,
                        current_scope->get_unique_name("__gpu_optional"),
                        ASRUtils::duplicate_type(al, type),
                        ASR::intentType::Local);
                    // A by-value ABI slot needs initialized storage even when
                    // the separate presence bit forbids device access to it.
                    pass_result.push_back(al, b.If(present,
                        {b.Assignment(capture, actual)},
                        {b.Assignment(capture,
                            ASRUtils::get_constant_zero_with_given_type(al, type))}));
                }
                captures[ASR::down_cast<ASR::Var_t>(actual)->m_v] = capture;
                ASR::expr_t *original = ASRUtils::get_past_array_physical_cast(
                    x.m_args[index - inserted].m_value);
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Var_t>(*original));
                captures[ASR::down_cast<ASR::Var_t>(original)->m_v] = capture;
                presence_args.insert(index + 1);
                inserted++;
            }
            AssociateVarResolver replace(al, captures);
            for (size_t i = 0; i < args.n; i++) {
                if (presence_args.count(i)) continue;
                replace.current_expr = &args.p[i].m_value;
                replace.replace_expr(args.p[i].m_value);
            }
            ASR::GpuKernelLaunch_t &launch =
                const_cast<ASR::GpuKernelLaunch_t&>(x);
            ASRUtils::set_launch_by_reference(args.p, args.n);
            launch.m_args = args.p;
            launch.n_args = args.n;
            pass_result.push_back(al, &launch.base);
        }
};

// A `procedure(iface)` entity holds a copy of the interface's FunctionType
// rather than sharing it, so transforming the interface leaves the entity
// declaring the argument list the procedure no longer has. A call through it
// is then checked against a signature nothing has.
class UpdateProcedureEntityTypes:
    public ASR::BaseWalkVisitor<UpdateProcedureEntityTypes> {

    public:

        Allocator& al;
        std::map<ASR::symbol_t*, std::vector<int32_t>>& transformed;
        std::set<ASR::symbol_t*> retyped;

        UpdateProcedureEntityTypes(Allocator& al_,
            std::map<ASR::symbol_t*, std::vector<int32_t>>& transformed_) :
            al{al_}, transformed{transformed_} {}

        void adopt_null_type(ASR::expr_t* expr, ASR::ttype_t* type) {
            if( expr == nullptr || type == nullptr ||
                !ASR::is_a<ASR::PointerNullConstant_t>(*expr) ) {
                return;
            }
            ASR::down_cast<ASR::PointerNullConstant_t>(expr)->m_type = type;
        }

        ASR::ttype_t* updated_procedure_type(ASR::Variable_t* var,
                ASR::ttype_t* current_type, const Location& loc) {
            if( var == nullptr || var->m_type_declaration == nullptr ||
                current_type == nullptr ) {
                return nullptr;
            }
            ASR::symbol_t* decl = ASRUtils::symbol_get_past_external(
                var->m_type_declaration);
            if( decl == nullptr || !ASR::is_a<ASR::Function_t>(*decl) ||
                transformed.find(decl) == transformed.end() ) {
                return nullptr;
            }
            if( !ASR::is_a<ASR::FunctionType_t>(
                    *ASRUtils::type_get_past_pointer(current_type)) ) {
                return nullptr;
            }
            ASR::ttype_t* signature = ASR::down_cast<ASR::Function_t>(
                decl)->m_function_signature;
            if( ASRUtils::is_pointer(current_type) ) {
                return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, signature));
            }
            return signature;
        }

        void visit_Variable(const ASR::Variable_t& x) {
            ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
            ASR::ttype_t* new_type = updated_procedure_type(
                &xx, xx.m_type, xx.base.base.loc);
            if( new_type == nullptr ) {
                return;
            }
            xx.m_type = new_type;
            // `=> null()` on the declaration stores its own copy of the type.
            adopt_null_type(xx.m_value, xx.m_type);
            adopt_null_type(xx.m_symbolic_value, xx.m_type);
            retyped.insert((ASR::symbol_t*) &xx);
        }

        // A cast of a procedure to a transformed interface takes the
        // interface's new signature, the same way.
        void visit_FunctionPointerCast(const ASR::FunctionPointerCast_t& x) {
            ASR::BaseWalkVisitor<UpdateProcedureEntityTypes>::visit_FunctionPointerCast(x);
            if( x.m_to == nullptr ) {
                return;
            }
            ASR::symbol_t* to = ASRUtils::symbol_get_past_external(x.m_to);
            if( to == nullptr || !ASR::is_a<ASR::Function_t>(*to) ||
                transformed.find(to) == transformed.end() ) {
                return;
            }
            const_cast<ASR::FunctionPointerCast_t&>(x).m_type =
                ASR::down_cast<ASR::Function_t>(to)->m_function_signature;
        }

        // `null()` stores the procedure type it is disassociated from. The
        // reference it names is updated first, and the constant has to follow
        // when that procedure's argument list changed. Copying the procedure's
        // own signature otherwise plants its bound expressions, which name
        // symbols of the procedure, into the scope that contains the constant.
        void visit_PointerNullConstant(const ASR::PointerNullConstant_t& x) {
            ASR::BaseWalkVisitor<UpdateProcedureEntityTypes>::visit_PointerNullConstant(x);
            if( x.m_var_expr == nullptr ) {
                return;
            }
            // A null that names the interface procedure itself carries a copy
            // of that procedure's type. Leave the copy alone unless this pass
            // changed the procedure: the procedure's signature names symbols
            // of its own scope, and the constant may live in another one.
            if( ASR::is_a<ASR::Var_t>(*x.m_var_expr) ) {
                ASR::symbol_t* target = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x.m_var_expr)->m_v);
                if( target != nullptr && ASR::is_a<ASR::Function_t>(*target) &&
                        transformed.find(target) == transformed.end() ) {
                    return;
                }
            }
            ASR::ttype_t* var_type = ASRUtils::expr_type(x.m_var_expr);
            if( var_type == nullptr || !ASR::is_a<ASR::FunctionType_t>(
                    *ASRUtils::type_get_past_pointer(var_type)) ) {
                return;
            }
            const_cast<ASR::PointerNullConstant_t&>(x).m_type = var_type;
        }

        // A component reference stores its own copy of the procedure type.
        // Reloading a module gives that copy a different allocation from the
        // interface, so changing the interface does not change the reference.
        void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
            ASR::BaseWalkVisitor<UpdateProcedureEntityTypes>::visit_StructInstanceMember(x);
            ASR::symbol_t* member = ASRUtils::symbol_get_past_external(x.m_m);
            if( member == nullptr || !ASR::is_a<ASR::Variable_t>(*member) ) {
                return;
            }
            ASR::ttype_t* new_type = updated_procedure_type(
                ASR::down_cast<ASR::Variable_t>(member),
                x.m_type, x.base.base.loc);
            if( new_type != nullptr ) {
                const_cast<ASR::StructInstanceMember_t&>(x).m_type = new_type;
            }
        }

        // A call to a function returning a procedure pointer stores its own
        // copy of the return type. After reloading a module, transforming the
        // returned procedure's interface leaves the call expression on the old
        // argument list.
        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            ASR::BaseWalkVisitor<UpdateProcedureEntityTypes>::visit_FunctionCall(x);
            if( x.m_type == nullptr || !ASR::is_a<ASR::FunctionType_t>(
                    *ASRUtils::type_get_past_pointer(x.m_type)) ) {
                return;
            }
            ASR::symbol_t* func_sym = ASRUtils::symbol_get_past_external(x.m_name);
            if( func_sym != nullptr && ASR::is_a<ASR::Variable_t>(*func_sym) ) {
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(func_sym);
                func_sym = v->m_type_declaration != nullptr
                    ? ASRUtils::symbol_get_past_external(v->m_type_declaration)
                    : nullptr;
            }
            if( func_sym != nullptr &&
                ASR::is_a<ASR::StructMethodDeclaration_t>(*func_sym) ) {
                func_sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::StructMethodDeclaration_t>(func_sym)->m_proc);
            }
            if( func_sym == nullptr || !ASR::is_a<ASR::Function_t>(*func_sym) ) {
                return;
            }
            ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(func_sym);
            if( func->m_return_var == nullptr ||
                !ASR::is_a<ASR::Var_t>(*func->m_return_var) ) {
                return;
            }
            ASR::symbol_t* ret_sym = ASR::down_cast<ASR::Var_t>(
                func->m_return_var)->m_v;
            if( ret_sym == nullptr || !ASR::is_a<ASR::Variable_t>(*ret_sym) ) {
                return;
            }
            ASR::ttype_t* new_type = updated_procedure_type(
                ASR::down_cast<ASR::Variable_t>(ret_sym),
                x.m_type, x.base.base.loc);
            if( new_type != nullptr ) {
                const_cast<ASR::FunctionCall_t&>(x).m_type = new_type;
            }
        }

        void visit_Function(const ASR::Function_t& x) {
            ASR::BaseWalkVisitor<UpdateProcedureEntityTypes>::visit_Function(x);
            // The signature repeats each dummy's type and the return variable's
            // type, so any that just changed leave the two disagreeing. Only
            // those: every other type belongs to the signature as it is.
            ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(x);
            if( ft->n_arg_types == x.n_args ) {
                for( size_t i = 0; i < x.n_args; i++ ) {
                    if( !ASR::is_a<ASR::Var_t>(*x.m_args[i]) ) {
                        continue;
                    }
                    ASR::symbol_t* arg = ASR::down_cast<ASR::Var_t>(
                        x.m_args[i])->m_v;
                    if( arg == nullptr || retyped.find(arg) == retyped.end() ) {
                        continue;
                    }
                    ft->m_arg_types[i] = ASR::down_cast<ASR::Variable_t>(
                        arg)->m_type;
                }
            }
            if( x.m_return_var != nullptr &&
                ASR::is_a<ASR::Var_t>(*x.m_return_var) ) {
                ASR::symbol_t* ret = ASR::down_cast<ASR::Var_t>(
                    x.m_return_var)->m_v;
                if( ret != nullptr && retyped.find(ret) != retyped.end() ) {
                    ft->m_return_var_type = ASR::down_cast<ASR::Variable_t>(
                        ret)->m_type;
                }
            }
        }
};

void pass_transform_optional_argument_functions(
    Allocator &al, ASR::TranslationUnit_t &unit,
    const LCompilers::PassOptions& /*pass_options*/) {
    std::map<ASR::symbol_t*, std::vector<int32_t>> sym2optionalargidx;
    TransformFunctionsWithOptionalArguments v(al, sym2optionalargidx);
    v.visit_TranslationUnit(unit);
    UpdateProcedureEntityTypes u(al, sym2optionalargidx);
    u.visit_TranslationUnit(unit);
    ReplaceFunctionCallsWithOptionalArgumentsVisitor w(al, sym2optionalargidx);
    w.visit_TranslationUnit(unit);
    ReplaceSubroutineCallsWithOptionalArgumentsVisitor y(al, sym2optionalargidx);
    y.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor x(al);
    x.visit_TranslationUnit(unit);
}


} // namespace LFortran
