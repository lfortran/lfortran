#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/pdt_len_arguments.h>

#include <map>
#include <set>
#include <string>
#include <vector>

/*
Assumed length type parameters of allocatable and pointer dummies
=================================================================

An object of a derived type with length type parameters carries their values
in its own header (they are integer members, see `get_len_type_params`). An
allocatable or pointer dummy argument can have an assumed (`*`) length type
parameter (15.5.2.6): the actual is then allocatable or a pointer with the
same parameter nondeferred, and the dummy's value is the actual's declared
value. That value is needed even while the actual is unallocated or
disassociated, when there is no header to read it from: an ALLOCATE of the
dummy with an asterisk in its type-spec creates an object with that value
(C939, 9.7.1.1), and an inquiry `x%n` of the dummy gives it.

Such values are passed in hidden arguments, as the lengths of character
dummies are (string_length_arguments.cpp):

```fortran
subroutine make(x)
    type(buf(*)), allocatable :: x
    allocate(buf(*) :: x)
    print *, x%n
end subroutine

type(buf(3)), allocatable :: a
call make(a)
```

becomes

```fortran
subroutine make(x, __libasr_pdt_len_x_n)
    integer, value, intent(in) :: __libasr_pdt_len_x_n
    type(buf(__libasr_pdt_len_x_n)), allocatable :: x
    allocate(buf(__libasr_pdt_len_x_n) :: x)
    print *, __libasr_pdt_len_x_n
end subroutine

call make(a, 3)
```

Every such dummy gets one hidden `value` dummy for each of its assumed length
type parameters, appended after the other dummies in the order of the dummies
and of the parameters, and the parameter's value in the dummy's declared type
becomes that hidden dummy. Every call passes the declared value of the
actual: the value of its declared type, which for an actual that is itself
such a dummy is its own hidden dummy, or for a component, the value of its
declaration with the parameters of the object it is a component of. An absent
actual passes 0.

An asterisk in the type-spec of an ALLOCATE stands for the declared value of
the allocate-object, and an inquiry of an assumed parameter of such a dummy
(or of an element of it) is its hidden dummy, so the code generators see
explicit values only.

The pass runs before the passes that lower procedures and calls (nested_vars
in particular, so that an internal procedure that uses such a dummy of its
host also uses the hidden dummy of its host), and after the .mod files are
written, so they keep the argument lists as declared: every translation unit
applies it to the procedures it reads from them.
*/
namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

namespace {

// A hidden dummy: the value of the length type parameter `param` (an index
// into `get_len_type_params`) of the dummy `dummy` (an index of the dummies).
struct HiddenLen {
    size_t dummy;
    size_t param;
};

struct TransformedProcedure {
    // The number of dummies before the pass.
    size_t n_args;
    std::vector<HiddenLen> hidden;
};

typedef std::map<ASR::symbol_t*, TransformedProcedure> TransformedProcedures;

// For each transformed dummy, the hidden dummy of each of its length type
// parameters, or null for one that is not assumed.
typedef std::map<ASR::symbol_t*, std::vector<ASR::symbol_t*>> HiddenDummies;

ASR::StructType_t* struct_type_of(ASR::ttype_t *t) {
    t = ASRUtils::type_get_past_array(
        ASRUtils::type_get_past_allocatable_pointer(t));
    return is_a<ASR::StructType_t>(*t) ? down_cast<ASR::StructType_t>(t)
        : nullptr;
}

ASR::Struct_t* struct_of(ASR::symbol_t *type_declaration) {
    if (type_declaration == nullptr) return nullptr;
    ASR::symbol_t *s = ASRUtils::symbol_get_past_external(type_declaration);
    return is_a<ASR::Struct_t>(*s) ? down_cast<ASR::Struct_t>(s) : nullptr;
}

// A copy of the type `t` (an array, pointer or allocatable of a derived
// type) whose derived type has the length type parameter values `values`.
ASR::ttype_t* with_len_values(Allocator &al, ASR::ttype_t *t,
        ASR::type_param_value_t *values, size_t n_values) {
    const Location &loc = t->base.loc;
    switch (t->type) {
        case ASR::ttypeType::Allocatable: {
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc,
                with_len_values(al, down_cast<ASR::Allocatable_t>(t)->m_type,
                    values, n_values)));
        }
        case ASR::ttypeType::Pointer: {
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                with_len_values(al, down_cast<ASR::Pointer_t>(t)->m_type,
                    values, n_values)));
        }
        case ASR::ttypeType::Array: {
            ASR::Array_t *a = down_cast<ASR::Array_t>(t);
            return ASRUtils::TYPE(ASR::make_Array_t(al, loc,
                with_len_values(al, a->m_type, values, n_values),
                a->m_dims, a->n_dims, a->m_physical_type, a->m_memory_space));
        }
        case ASR::ttypeType::StructType: {
            ASR::StructType_t *st = down_cast<ASR::StructType_t>(t);
            return ASRUtils::TYPE(ASR::make_StructType_t(al, loc,
                st->m_data_member_types, st->n_data_member_types,
                st->m_member_function_types, st->n_member_function_types,
                st->m_is_cstruct, st->m_is_unlimited_polymorphic,
                values, n_values));
        }
        default: {
            LCOMPILERS_ASSERT(false);
            return t;
        }
    }
}

// The derived type of the allocatable or pointer dummy `arg` of `fn`, if it
// has an assumed length type parameter.
ASR::Struct_t* assumed_len_dummy_struct(const ASR::Function_t &fn,
        ASR::expr_t *arg) {
    if (arg == nullptr || !is_a<ASR::Var_t>(*arg)) return nullptr;
    ASR::symbol_t *sym = down_cast<ASR::Var_t>(arg)->m_v;
    if (!is_a<ASR::Variable_t>(*sym)) return nullptr;
    ASR::Variable_t *v = down_cast<ASR::Variable_t>(sym);
    if (!ASRUtils::is_arg_dummy(v->m_intent)) return nullptr;
    if (!ASRUtils::is_allocatable(v->m_type) &&
            !ASRUtils::is_pointer(v->m_type)) {
        return nullptr;
    }
    if (ASRUtils::get_FunctionType(fn)->m_abi == ASR::abiType::BindC) {
        return nullptr;
    }
    ASR::StructType_t *st = struct_type_of(v->m_type);
    ASR::Struct_t *s = struct_of(v->m_type_declaration);
    if (st == nullptr || s == nullptr) return nullptr;
    if (st->n_len_values != ASRUtils::get_len_type_params(s).size()) {
        return nullptr;
    }
    for (size_t i = 0; i < st->n_len_values; i++) {
        if (st->m_len_values[i].m_kind ==
                ASR::string_length_kindType::AssumedLength) {
            return s;
        }
    }
    return nullptr;
}

// Replaces each inquiry, in the signature of a transformed procedure, of an
// assumed length type parameter of one of its dummies with the hidden dummy
// of that parameter, as in the extent of a result `r(x%n)`.
class ReplaceSignatureInquiries: public ASR::BaseExprReplacer<ReplaceSignatureInquiries> {
public:
    Allocator &al;
    const ASR::Function_t &fn;
    const TransformedProcedure &tp;

    ReplaceSignatureInquiries(Allocator &al_, const ASR::Function_t &fn_,
        const TransformedProcedure &tp_): al{al_}, fn{fn_}, tp{tp_} {}

    void replace_StructInstanceMember(ASR::StructInstanceMember_t *x) {
        ASR::expr_t *base = x->m_v;
        if (is_a<ASR::ArrayItem_t>(*base)) {
            base = down_cast<ASR::ArrayItem_t>(base)->m_v;
        }
        if (is_a<ASR::FunctionParam_t>(*base)) {
            size_t i = down_cast<ASR::FunctionParam_t>(base)->m_param_number;
            std::string name = ASRUtils::symbol_name(
                ASRUtils::symbol_get_past_external(x->m_m));
            for (size_t h = 0; h < tp.hidden.size(); h++) {
                if (tp.hidden[h].dummy != i) continue;
                ASR::Variable_t *hidden = ASRUtils::EXPR2VAR(
                    fn.m_args[tp.n_args + h]);
                ASR::Variable_t *dummy = ASRUtils::EXPR2VAR(fn.m_args[i]);
                auto params = ASRUtils::get_len_type_params(
                    struct_of(dummy->m_type_declaration));
                if (name != params[tp.hidden[h].param].second->m_name) {
                    continue;
                }
                const Location &loc = x->base.base.loc;
                ASR::expr_t *value = ASRUtils::EXPR(ASR::make_FunctionParam_t(
                    al, loc, tp.n_args + h, hidden->m_type, nullptr));
                if (ASRUtils::extract_kind_from_ttype_t(hidden->m_type)
                        != ASRUtils::extract_kind_from_ttype_t(x->m_type)) {
                    value = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, value,
                        ASR::cast_kindType::IntegerToInteger, x->m_type,
                        nullptr, nullptr));
                }
                *current_expr = value;
                return;
            }
        }
        ASR::BaseExprReplacer<ReplaceSignatureInquiries>::replace_StructInstanceMember(x);
    }
};

// Gives each allocatable or pointer dummy of `fn` with assumed length type
// parameters a hidden `value` dummy for each of them, appended after all the
// other dummies, and makes it the parameter's value in the dummy's type.
void add_hidden_len_dummies(Allocator &al, ASR::Function_t *fn,
        TransformedProcedures &transformed, HiddenDummies &hidden_dummies) {
    ASR::symbol_t *fn_sym = &fn->base;
    if (transformed.find(fn_sym) != transformed.end()) return;
    ASR::FunctionType_t *ft = ASRUtils::get_FunctionType(fn);
    if (ft->n_arg_types != fn->n_args) return;
    TransformedProcedure tp;
    tp.n_args = fn->n_args;
    Vec<ASR::expr_t*> args;
    args.reserve(al, fn->n_args);
    Vec<ASR::ttype_t*> arg_types;
    arg_types.reserve(al, fn->n_args);
    for (size_t i = 0; i < fn->n_args; i++) {
        args.push_back(al, fn->m_args[i]);
        arg_types.push_back(al, ft->m_arg_types[i]);
    }
    for (size_t i = 0; i < tp.n_args; i++) {
        ASR::Struct_t *s = assumed_len_dummy_struct(*fn, fn->m_args[i]);
        if (s == nullptr) continue;
        ASR::Variable_t *v = ASRUtils::EXPR2VAR(fn->m_args[i]);
        ASR::StructType_t *st = struct_type_of(v->m_type);
        auto params = ASRUtils::get_len_type_params(s);
        Vec<ASR::type_param_value_t> values;
        values.reserve(al, st->n_len_values);
        Vec<char*> deps;
        deps.reserve(al, v->n_dependencies + 1);
        for (size_t j = 0; j < v->n_dependencies; j++) {
            deps.push_back(al, v->m_dependencies[j]);
        }
        std::vector<ASR::symbol_t*> hidden_of_dummy(st->n_len_values, nullptr);
        for (size_t k = 0; k < st->n_len_values; k++) {
            ASR::type_param_value_t value = st->m_len_values[k];
            if (value.m_kind != ASR::string_length_kindType::AssumedLength) {
                values.push_back(al, value);
                continue;
            }
            const Location &loc = v->base.base.loc;
            ASR::ttype_t *type = ASRUtils::duplicate_type(al,
                params[k].second->m_type);
            std::string name = fn->m_symtab->get_unique_name(
                "__libasr_pdt_len_" + std::string(v->m_name) + "_" +
                std::string(params[k].second->m_name), false);
            ASR::symbol_t *hidden = down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, fn->m_symtab,
                    s2c(al, name), nullptr, 0, ASR::intentType::In, nullptr,
                    nullptr, ASR::storage_typeType::Default, type, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, true));
            fn->m_symtab->add_symbol(name, hidden);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, hidden)));
            arg_types.push_back(al, ASRUtils::duplicate_type(al, type));
            tp.hidden.push_back({i, k});
            hidden_of_dummy[k] = hidden;
            value.m_kind = ASR::string_length_kindType::ExpressionLength;
            value.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, hidden));
            values.push_back(al, value);
            deps.push_back(al, s2c(al, name));
        }
        v->m_type = with_len_values(al, v->m_type, values.p, values.size());
        v->m_dependencies = deps.p;
        v->n_dependencies = deps.size();
        hidden_dummies[&v->base] = hidden_of_dummy;
    }
    if (tp.hidden.empty()) return;
    fn->m_args = args.p;
    fn->n_args = args.size();
    // The signature is changed in place: expressions such as a procedure
    // pointer component share it rather than holding a copy.
    ft->m_arg_types = arg_types.p;
    ft->n_arg_types = arg_types.size();
    ReplaceSignatureInquiries r(al, *fn, tp);
    r.replace_ttype(fn->m_function_signature);
    transformed[fn_sym] = tp;
}

// Every procedure that is not a template.
void collect_procedures(SymbolTable *symtab,
        std::vector<ASR::Function_t*> &procedures) {
    for (auto &item : symtab->get_scope()) {
        ASR::symbol_t *sym = item.second;
        switch (sym->type) {
            case ASR::symbolType::Function: {
                ASR::Function_t *fn = down_cast<ASR::Function_t>(sym);
                procedures.push_back(fn);
                collect_procedures(fn->m_symtab, procedures);
                break;
            }
            case ASR::symbolType::Program:
            case ASR::symbolType::Module:
            case ASR::symbolType::Struct:
            case ASR::symbolType::Block:
            case ASR::symbolType::AssociateBlock: {
                collect_procedures(ASRUtils::symbol_symtab(sym), procedures);
                break;
            }
            default: {
                break;
            }
        }
    }
}

// Replaces each inquiry of an assumed length type parameter of a transformed
// dummy (or of an element of it) with the parameter's hidden dummy.
class ReplaceLenInquiries: public ASR::BaseExprReplacer<ReplaceLenInquiries> {
public:
    Allocator &al;
    const HiddenDummies &hidden_dummies;

    ReplaceLenInquiries(Allocator &al_, const HiddenDummies &hidden_dummies_):
        al{al_}, hidden_dummies{hidden_dummies_} {}

    ASR::symbol_t* hidden_dummy(const ASR::StructInstanceMember_t &x) {
        ASR::expr_t *base = x.m_v;
        if (is_a<ASR::ArrayItem_t>(*base)) {
            base = down_cast<ASR::ArrayItem_t>(base)->m_v;
        }
        if (!is_a<ASR::Var_t>(*base)) return nullptr;
        ASR::symbol_t *dummy = down_cast<ASR::Var_t>(base)->m_v;
        auto it = hidden_dummies.find(dummy);
        if (it == hidden_dummies.end()) return nullptr;
        ASR::Struct_t *s = struct_of(
            down_cast<ASR::Variable_t>(dummy)->m_type_declaration);
        ASR::symbol_t *m = ASRUtils::symbol_get_past_external(x.m_m);
        auto params = ASRUtils::get_len_type_params(s);
        for (size_t k = 0; k < params.size() && k < it->second.size(); k++) {
            if (std::string(params[k].second->m_name) ==
                    ASRUtils::symbol_name(m)) {
                return it->second[k];
            }
        }
        return nullptr;
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t *x) {
        if (ASR::symbol_t *hidden = hidden_dummy(*x)) {
            ASR::expr_t *value = ASRUtils::EXPR(ASR::make_Var_t(al,
                x->base.base.loc, hidden));
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(value))
                    != ASRUtils::extract_kind_from_ttype_t(x->m_type)) {
                value = ASRUtils::EXPR(ASR::make_Cast_t(al, x->base.base.loc,
                    value, ASR::cast_kindType::IntegerToInteger, x->m_type,
                    nullptr, nullptr));
            }
            *current_expr = value;
            return;
        }
        ASR::BaseExprReplacer<ReplaceLenInquiries>::replace_StructInstanceMember(x);
    }
};

// Applies ReplaceLenInquiries everywhere, and gives an asterisk in the
// type-spec of an ALLOCATE the declared value of the allocate-object.
class ReplaceAssumedValues: public ASR::CallReplacerOnExpressionsVisitor<ReplaceAssumedValues> {
public:
    Allocator &al;
    ReplaceLenInquiries replacer;

    ReplaceAssumedValues(Allocator &al_, const HiddenDummies &hidden_dummies):
        al{al_}, replacer{al_, hidden_dummies} {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    void visit_Allocate(const ASR::Allocate_t &x) {
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::alloc_arg_t &arg = x.m_args[i];
            if (arg.m_type == nullptr) continue;
            ASR::StructType_t *spec = struct_type_of(arg.m_type);
            ASR::StructType_t *decl = struct_type_of(
                ASRUtils::expr_type(arg.m_a));
            if (spec == nullptr || decl == nullptr ||
                    spec->n_len_values != decl->n_len_values) {
                continue;
            }
            bool replaced = false;
            Vec<ASR::type_param_value_t> values;
            values.reserve(al, spec->n_len_values);
            for (size_t k = 0; k < spec->n_len_values; k++) {
                ASR::type_param_value_t value = spec->m_len_values[k];
                if (value.m_kind == ASR::string_length_kindType::AssumedLength
                        && decl->m_len_values[k].m_kind ==
                            ASR::string_length_kindType::ExpressionLength) {
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    value.m_value = duplicator.duplicate_expr(
                        decl->m_len_values[k].m_value);
                    value.m_kind = ASR::string_length_kindType::ExpressionLength;
                    replaced = true;
                }
                values.push_back(al, value);
            }
            if (replaced) {
                arg.m_type = with_len_values(al, arg.m_type, values.p,
                    values.size());
            }
        }
        ASR::CallReplacerOnExpressionsVisitor<ReplaceAssumedValues>::visit_Allocate(x);
    }
};

// Appends the declared values of the actuals' assumed length type parameters
// to every call of a procedure that got hidden dummies.
class AddHiddenLenActuals: public ASR::ASRPassBaseWalkVisitor<AddHiddenLenActuals> {
public:
    Allocator &al;
    const TransformedProcedures &transformed;

    AddHiddenLenActuals(Allocator &al_,
        const TransformedProcedures &transformed_):
        al{al_}, transformed{transformed_} {}

    // The procedure a call goes to, if the pass transformed it.
    ASR::Function_t* callee(ASR::symbol_t *name) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(name);
        if (is_a<ASR::Variable_t>(*s)) {
            s = down_cast<ASR::Variable_t>(s)->m_type_declaration;
        } else if (is_a<ASR::StructMethodDeclaration_t>(*s)) {
            s = down_cast<ASR::StructMethodDeclaration_t>(s)->m_proc;
        }
        if (s == nullptr) return nullptr;
        s = ASRUtils::symbol_get_past_external(s);
        if (!is_a<ASR::Function_t>(*s) ||
                transformed.find(s) == transformed.end()) {
            return nullptr;
        }
        return down_cast<ASR::Function_t>(s);
    }

    // The object whose header holds the parameters of `actual`: the actual
    // itself, or its first element.
    ASR::expr_t* header_object(ASR::expr_t *actual) {
        ASR::ttype_t *t = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(actual));
        if (!ASRUtils::is_array(t)) return actual;
        const Location &loc = actual->base.loc;
        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        size_t rank = ASRUtils::extract_n_dims_from_ttype(t);
        Vec<ASR::array_index_t> indices;
        indices.reserve(al, rank);
        for (size_t d = 0; d < rank; d++) {
            ASR::array_index_t ai;
            ai.loc = loc;
            ai.m_left = nullptr;
            ai.m_right = ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc, actual,
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, d + 1,
                    int_type, ASR::integerbozType::Decimal)),
                int_type, ASR::arrayboundType::LBound, nullptr));
            ai.m_step = nullptr;
            indices.push_back(al, ai);
        }
        return ASRUtils::EXPR(ASR::make_ArrayItem_t(al, loc, actual, indices.p,
            indices.size(), ASRUtils::extract_type(t),
            ASR::arraystorageType::ColMajor, nullptr, true));
    }

    // The declared value of the length type parameter `k` of the actual
    // `actual`, or null if it is not known.
    ASR::expr_t* declared_value(ASR::expr_t *actual, size_t k) {
        ASR::StructType_t *st = struct_type_of(ASRUtils::expr_type(actual));
        if (st && k < st->n_len_values && st->m_len_values[k].m_kind ==
                ASR::string_length_kindType::ExpressionLength &&
                st->m_len_values[k].m_value) {
            ASR::expr_t *value = st->m_len_values[k].m_value;
            int64_t constant = 0;
            if (ASRUtils::extract_value(ASRUtils::expr_value(value),
                    constant)) {
                return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                    actual->base.loc, constant, ASRUtils::expr_type(value),
                    ASR::integerbozType::Decimal));
            }
            ASRUtils::ExprStmtDuplicator duplicator(al);
            duplicator.allow_procedure_calls = true;
            return duplicator.duplicate_expr(value);
        }
        // A component whose declared type depends on the length type
        // parameters of the object it is a component of.
        if (is_a<ASR::StructInstanceMember_t>(*actual)) {
            ASR::StructInstanceMember_t *m =
                down_cast<ASR::StructInstanceMember_t>(actual);
            // Values that do not depend on the parameters of the object are
            // those of the component's declaration, which are constants.
            ASR::symbol_t *member = ASRUtils::symbol_get_past_external(m->m_m);
            if (is_a<ASR::Variable_t>(*member)) {
                ASR::StructType_t *mt = struct_type_of(
                    down_cast<ASR::Variable_t>(member)->m_type);
                int64_t constant = 0;
                if (mt && k < mt->n_len_values && mt->m_len_values[k].m_kind ==
                        ASR::string_length_kindType::ExpressionLength &&
                        mt->m_len_values[k].m_value &&
                        ASRUtils::extract_value(ASRUtils::expr_value(
                            mt->m_len_values[k].m_value), constant)) {
                    return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                        actual->base.loc, constant,
                        ASRUtils::expr_type(mt->m_len_values[k].m_value),
                        ASR::integerbozType::Decimal));
                }
            }
            ASR::symbol_t *owner_sym =
                ASRUtils::get_struct_sym_from_struct_expr(m->m_v);
            ASR::Struct_t *owner = struct_of(owner_sym);
            if (owner == nullptr) return nullptr;
            ASR::len_member_t *lm = ASRUtils::get_len_member(owner,
                ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(m->m_m)));
            if (lm == nullptr) return nullptr;
            ASR::StructType_t *decl = struct_type_of(lm->m_type);
            if (decl == nullptr || k >= decl->n_len_values ||
                    decl->m_len_values[k].m_kind !=
                        ASR::string_length_kindType::ExpressionLength) {
                return nullptr;
            }
            std::map<ASR::symbol_t*, ASR::expr_t*> subs;
            ASR::expr_t *owner_object = header_object(m->m_v);
            for (auto &param : ASRUtils::get_len_type_params(owner)) {
                subs[&param.second->base] = ASRUtils::EXPR(
                    ASRUtils::getStructInstanceMember_t(al, actual->base.loc,
                        (ASR::asr_t*) owner_object, nullptr,
                        &param.second->base, current_scope));
            }
            return ASRUtils::substitute_vars(al, decl->m_len_values[k].m_value,
                subs);
        }
        return nullptr;
    }

    // The value of the length type parameter `k` of `s` to pass for the
    // actual `actual`, of the type `type`.
    ASR::expr_t* actual_value(ASR::expr_t *actual, ASR::Struct_t *s, size_t k,
            ASR::ttype_t *type, const Location &loc) {
        if (actual == nullptr) {
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                type, ASR::integerbozType::Decimal));
        }
        while (is_a<ASR::ArrayPhysicalCast_t>(*actual)) {
            actual = down_cast<ASR::ArrayPhysicalCast_t>(actual)->m_arg;
        }
        ASR::expr_t *value = declared_value(actual, k);
        if (value == nullptr) {
            // Not known from the declaration: read from the object itself.
            auto params = ASRUtils::get_len_type_params(s);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            duplicator.allow_procedure_calls = true;
            ASR::expr_t *object = header_object(
                duplicator.duplicate_expr(actual));
            value = ASRUtils::EXPR(ASRUtils::getStructInstanceMember_t(al,
                loc, (ASR::asr_t*) object, nullptr, &params[k].second->base,
                current_scope));
        }
        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(value))
                != ASRUtils::extract_kind_from_ttype_t(type)) {
            value = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, value,
                ASR::cast_kindType::IntegerToInteger, type, nullptr, nullptr));
        }
        return value;
    }

    template <typename T>
    void add_actuals(T &x) {
        ASR::Function_t *fn = callee(x.m_name);
        if (fn == nullptr) return;
        const TransformedProcedure &tp = transformed.at(&fn->base);
        if (x.n_args > tp.n_args) return;  // Already has them.
        Vec<ASR::call_arg_t> args;
        args.reserve(al, fn->n_args);
        for (size_t i = 0; i < tp.n_args; i++) {
            ASR::call_arg_t arg;
            arg.loc = x.base.base.loc;
            arg.m_value = nullptr;
            if (i < x.n_args) arg = x.m_args[i];
            args.push_back(al, arg);
        }
        for (size_t h = 0; h < tp.hidden.size(); h++) {
            const HiddenLen &hl = tp.hidden[h];
            ASR::Variable_t *dummy = ASRUtils::EXPR2VAR(fn->m_args[hl.dummy]);
            ASR::Variable_t *hidden = ASRUtils::EXPR2VAR(
                fn->m_args[tp.n_args + h]);
            ASR::call_arg_t arg;
            arg.loc = args[hl.dummy].loc;
            arg.m_value = actual_value(args[hl.dummy].m_value,
                struct_of(dummy->m_type_declaration), hl.param,
                hidden->m_type, arg.loc);
            args.push_back(al, arg);
        }
        LCOMPILERS_ASSERT(args.size() == fn->n_args);
        x.m_args = args.p;
        x.n_args = args.size();
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        ASR::ASRPassBaseWalkVisitor<AddHiddenLenActuals>::visit_SubroutineCall(x);
        add_actuals(const_cast<ASR::SubroutineCall_t&>(x));
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        ASR::ASRPassBaseWalkVisitor<AddHiddenLenActuals>::visit_FunctionCall(x);
        add_actuals(const_cast<ASR::FunctionCall_t&>(x));
    }
};

} // namespace

void pass_pdt_len_arguments(Allocator &al, ASR::TranslationUnit_t &unit,
        const LCompilers::PassOptions &/*pass_options*/) {
    // In interactive mode each cell is a TranslationUnit chained to copies of
    // the earlier cells, which no pass has seen (see string_length_arguments).
    std::vector<SymbolTable*> scopes;
    for (SymbolTable *s = unit.m_symtab; s != nullptr; s = s->parent) {
        if (ASRUtils::is_tu_scope(s)) scopes.push_back(s);
    }
    std::vector<ASR::Function_t*> procedures;
    for (SymbolTable *s : scopes) {
        collect_procedures(s, procedures);
    }
    TransformedProcedures transformed;
    HiddenDummies hidden_dummies;
    // A signature is changed in place, so a procedure that shares its
    // signature object with another one first gets a copy of its own.
    std::map<ASR::ttype_t*, size_t> signatures;
    for (ASR::Function_t *fn : procedures) {
        signatures[fn->m_function_signature]++;
    }
    for (ASR::Function_t *fn : procedures) {
        bool has_assumed = false;
        for (size_t i = 0; i < fn->n_args && !has_assumed; i++) {
            has_assumed = assumed_len_dummy_struct(*fn, fn->m_args[i]) != nullptr;
        }
        if (!has_assumed) continue;
        if (signatures[fn->m_function_signature] > 1) {
            signatures[fn->m_function_signature]--;
            ASR::FunctionType_t *ft = ASRUtils::get_FunctionType(fn);
            fn->m_function_signature = ASRUtils::TYPE(ASR::make_FunctionType_t(
                al, ft->base.base.loc, ft->m_arg_types, ft->n_arg_types,
                ft->m_return_var_type, ft->m_abi, ft->m_deftype,
                ft->m_bindc_name, ft->m_elemental, ft->m_pure, ft->m_module,
                ft->m_inline, ft->m_static, ft->m_restrictions,
                ft->n_restrictions, ft->m_is_restriction, ft->m_exec_space));
        }
        add_hidden_len_dummies(al, fn, transformed, hidden_dummies);
    }
    if (transformed.empty()) return;

    ReplaceAssumedValues r(al, hidden_dummies);
    r.visit_TranslationUnit(unit);
    AddHiddenLenActuals a(al, transformed);
    a.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor d(al);
    d.visit_TranslationUnit(unit);
}

} // namespace LCompilers
