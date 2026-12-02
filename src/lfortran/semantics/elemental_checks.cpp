#include <lfortran/semantics/elemental_checks.h>
#include <lfortran/semantics/semantic_exception.h>
#include <libasr/asr_utils.h>
#include <libasr/utils.h>

#include <set>

namespace LCompilers::LFortran {

void ElementalChecks::check_procedure(const ASR::Function_t &f,
        const std::string &proc_name, diag::Diagnostics &diag,
        const CompilerOptions &compiler_options) {
    bool elemental = ASRUtils::get_FunctionType(f)->m_elemental;
    bool ok = true;
    for (size_t i = 0; i < f.n_args; i++) {
        if (!ASR::is_a<ASR::Var_t>(*f.m_args[i])) continue;
        ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(f.m_args[i])->m_v;
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            if (!elemental) continue;
            const ASR::Variable_t &v = *ASR::down_cast<ASR::Variable_t>(sym);
            ok = dummy_not_procedure(*sym, proc_name, diag) && ok;
            ok = dummy_scalar(v, proc_name, diag) && ok;
            ok = dummy_not_allocatable(v, proc_name, diag) && ok;
            ok = dummy_not_pointer(v, proc_name, diag) && ok;
            ok = dummy_not_coarray(v, proc_name, diag) && ok;
            ok = no_alternate_return(v, proc_name, diag) && ok;
            ok = dummy_intent_given(v, proc_name, diag) && ok;
        } else if (ASR::is_a<ASR::Function_t>(*sym)) {
            const ASR::Function_t &dummy = *ASR::down_cast<ASR::Function_t>(sym);
            ok = not_dummy_interface(dummy.m_name, dummy.m_function_signature,
                false, sym->base.loc, diag) && ok;
            if (!elemental) continue;
            ok = dummy_not_procedure(*sym, proc_name, diag) && ok;
        } else if (elemental) {
            throw LCompilersException("unexpected kind of dummy argument '" +
                std::string(ASRUtils::symbol_name(sym)) +
                "' of elemental procedure '" + proc_name + "'");
        }
    }
    if (elemental && f.m_return_var && ASR::is_a<ASR::Var_t>(*f.m_return_var)) {
        ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(f.m_return_var)->m_v;
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            const ASR::Variable_t &r = *ASR::down_cast<ASR::Variable_t>(sym);
            ok = result_scalar(r, proc_name, diag) && ok;
            ok = result_not_allocatable(r, proc_name, diag) && ok;
            ok = result_not_pointer(r, proc_name, diag) && ok;
            ok = result_type_params(f, r, proc_name, diag) && ok;
            ok = result_derived_type_params(f, r, proc_name, diag) && ok;
        }
    }
    if (!ok && !compiler_options.continue_compilation) {
        throw SemanticAbort();
    }
}

class ElementalChecks::BodyWalk : public ASR::BaseWalkVisitor<BodyWalk> {
public:
    bool ok = true;

    BodyWalk(const SymbolTable &scope, diag::Diagnostics &diag,
            const CompilerOptions &compiler_options)
        : scope(scope), diag(diag), compiler_options(compiler_options) {
        visit_compile_time_value = false;
    }

    // Contained procedures and interface bodies are checked on their own.
    void visit_Function(const ASR::Function_t &) {}

    void visit_Variable(const ASR::Variable_t &x) {
        ok = not_pointer_target(x.m_symbolic_value, diag) && ok;
        BaseWalkVisitor<BodyWalk>::visit_Variable(x);
    }

    void visit_Associate(const ASR::Associate_t &x) {
        ok = not_pointer_target(x.m_value, diag) && ok;
        BaseWalkVisitor<BodyWalk>::visit_Associate(x);
    }

    void visit_StructConstructor(const ASR::StructConstructor_t &x) {
        check_component_values(x.m_args, x.n_args);
        BaseWalkVisitor<BodyWalk>::visit_StructConstructor(x);
    }

    void visit_StructConstant(const ASR::StructConstant_t &x) {
        check_component_values(x.m_args, x.n_args);
        BaseWalkVisitor<BodyWalk>::visit_StructConstant(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        check_call(*x.m_name, x.m_args, x.n_args, x.base.base.loc);
        BaseWalkVisitor<BodyWalk>::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        check_call(*x.m_name, x.m_args, x.n_args, x.base.base.loc);
        BaseWalkVisitor<BodyWalk>::visit_SubroutineCall(x);
    }

private:
    const SymbolTable &scope;
    diag::Diagnostics &diag;
    const CompilerOptions &compiler_options;

    void check_component_values(ASR::call_arg_t *args, size_t n_args) {
        for (size_t i = 0; i < n_args; i++) {
            ok = not_pointer_target(args[i].m_value, diag) && ok;
        }
    }

    void check_call(ASR::symbol_t &name, ASR::call_arg_t *args,
            size_t n_args, const Location &loc) {
        for (size_t i = 0; i < n_args; i++) {
            ok = not_actual_argument(args[i].m_value, diag) && ok;
        }
        // An interactive cell calls the procedures of earlier cells.
        if (!compiler_options.interactive) {
            ok = explicit_interface(name, scope, loc, diag) && ok;
        }
        const ASR::Function_t *f = elemental_procedure(name);
        if (f == nullptr) return;
        for (size_t i = 0; i < n_args && i < f->n_args; i++) {
            if (args[i].m_value == nullptr) continue;
            if (!ASR::is_a<ASR::Var_t>(*f->m_args[i])) continue;
            ASR::symbol_t *dummy = ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v;
            if (!ASR::is_a<ASR::Variable_t>(*dummy)) continue;
            const ASR::Variable_t &v = *ASR::down_cast<ASR::Variable_t>(dummy);
            if (v.m_intent != ASR::intentType::Out
                    && v.m_intent != ASR::intentType::InOut) continue;
            ok = output_no_repeated_vector_subscript(args[i].m_value, v, diag)
                && ok;
        }
    }

    // The called procedure if it is elemental, else nullptr.
    static const ASR::Function_t *elemental_procedure(ASR::symbol_t &name) {
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(&name);
        if (ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
            sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructMethodDeclaration_t>(sym)->m_proc);
        }
        if (!ASR::is_a<ASR::Function_t>(*sym)) return nullptr;
        const ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(sym);
        return ASRUtils::get_FunctionType(*f)->m_elemental ? f : nullptr;
    }
};

void ElementalChecks::check_body(const ASR::Function_t &f,
        diag::Diagnostics &diag, const CompilerOptions &compiler_options) {
    check_scope(*f.m_symtab, f.m_body, f.n_body, diag, compiler_options);
}

void ElementalChecks::check_body(const ASR::Program_t &p,
        diag::Diagnostics &diag, const CompilerOptions &compiler_options) {
    check_scope(*p.m_symtab, p.m_body, p.n_body, diag, compiler_options);
}

void ElementalChecks::check_body(const ASR::Module_t &m,
        diag::Diagnostics &diag, const CompilerOptions &compiler_options) {
    check_scope(*m.m_symtab, nullptr, 0, diag, compiler_options);
}

void ElementalChecks::check_scope(const SymbolTable &scope,
        ASR::stmt_t **body, size_t n_body, diag::Diagnostics &diag,
        const CompilerOptions &compiler_options) {
    BodyWalk walk(scope, diag, compiler_options);
    for (auto &a : scope.get_scope()) {
        walk.visit_symbol(*a.second);
    }
    for (size_t i = 0; i < n_body; i++) {
        walk.visit_stmt(*body[i]);
    }
    if (!walk.ok && !compiler_options.continue_compilation) {
        throw SemanticAbort();
    }
}

bool ElementalChecks::dummy_not_allocatable(const ASR::Variable_t &v,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (!ASRUtils::is_allocatable(v.m_type)) return true;
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(v.m_name) +
        "' of elemental procedure '" + proc_name + "' cannot be allocatable",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool ElementalChecks::dummy_scalar(const ASR::Variable_t &v,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (!ASRUtils::is_array(v.m_type)) return true;
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(v.m_name) +
        "' of elemental procedure '" + proc_name + "' must be scalar",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool ElementalChecks::dummy_not_pointer(const ASR::Variable_t &v,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (!ASRUtils::is_pointer(v.m_type)) return true;
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(v.m_name) +
        "' of elemental procedure '" + proc_name + "' cannot be a pointer",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool ElementalChecks::dummy_not_coarray(const ASR::Variable_t &v,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (v.n_codims == 0) return true;
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(v.m_name) +
        "' of elemental procedure '" + proc_name + "' cannot be a coarray",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool ElementalChecks::dummy_not_procedure(const ASR::symbol_t &sym,
        const std::string &proc_name, diag::Diagnostics &diag) {
    bool is_procedure = ASR::is_a<ASR::Function_t>(sym);
    if (ASR::is_a<ASR::Variable_t>(sym)) {
        ASR::ttype_t *type = ASR::down_cast<ASR::Variable_t>(&sym)->m_type;
        is_procedure = ASR::is_a<ASR::FunctionType_t>(
            *ASRUtils::type_get_past_pointer(type));
    }
    if (!is_procedure) return true;
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(ASRUtils::symbol_name(&sym)) +
        "' of elemental procedure '" + proc_name + "' cannot be a procedure",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {sym.base.loc})}));
    return false;
}

bool ElementalChecks::no_alternate_return(const ASR::Variable_t &v,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (std::string(v.m_name) != "__lfortran_alt_ret") return true;
    diag.add(diag::Diagnostic(
        "elemental procedure '" + proc_name +
        "' cannot have an alternate return dummy argument '*'",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool ElementalChecks::dummy_intent_given(const ASR::Variable_t &v,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (v.m_intent != ASR::intentType::Unspecified || v.m_value_attr
            || ASR::is_a<ASR::FunctionType_t>(
                *ASRUtils::type_get_past_pointer(v.m_type))) {
        return true;
    }
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(v.m_name) +
        "' of elemental procedure '" + proc_name +
        "' must have an explicit intent or the value attribute",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool ElementalChecks::result_scalar(const ASR::Variable_t &r,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (!ASRUtils::is_array(r.m_type)) return true;
    diag.add(diag::Diagnostic(
        "result of elemental function '" + proc_name + "' must be scalar",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {r.base.base.loc})}));
    return false;
}

bool ElementalChecks::result_not_allocatable(const ASR::Variable_t &r,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (!ASRUtils::is_allocatable(r.m_type)) return true;
    diag.add(diag::Diagnostic(
        "result of elemental function '" + proc_name +
        "' cannot be allocatable",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {r.base.base.loc})}));
    return false;
}

bool ElementalChecks::result_not_pointer(const ASR::Variable_t &r,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (!ASRUtils::is_pointer(r.m_type)) return true;
    diag.add(diag::Diagnostic(
        "result of elemental function '" + proc_name +
        "' cannot be a pointer",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {r.base.base.loc})}));
    return false;
}

namespace {

// Finds a dummy of `f` used other than as the base object of an inquiry.
class DummyOutsideInquiry : public ASR::BaseWalkVisitor<DummyOutsideInquiry> {
public:
    const ASR::Function_t &f;
    std::set<const ASR::Var_t*> allowed;
    const ASR::Var_t *found = nullptr;

    explicit DummyOutsideInquiry(const ASR::Function_t &f) : f(f) {}

    void allow(const ASR::expr_t *subject) {
        if (const ASR::Var_t *v = base_var(subject)) allowed.insert(v);
    }

    void visit_ttype(const ASR::ttype_t &) {}

    void visit_Var(const ASR::Var_t &x) {
        if (!found && allowed.count(&x) == 0
                && ASRUtils::is_dummy_argument(f, x.m_v)) {
            found = &x;
        }
    }

    void visit_StringLen(const ASR::StringLen_t &x) {
        allow(x.m_arg);
        BaseWalkVisitor<DummyOutsideInquiry>::visit_StringLen(x);
    }

    void visit_ArraySize(const ASR::ArraySize_t &x) {
        allow(x.m_v);
        BaseWalkVisitor<DummyOutsideInquiry>::visit_ArraySize(x);
    }

    void visit_ArrayBound(const ASR::ArrayBound_t &x) {
        allow(x.m_v);
        BaseWalkVisitor<DummyOutsideInquiry>::visit_ArrayBound(x);
    }

    void visit_ArrayRank(const ASR::ArrayRank_t &x) {
        allow(x.m_v);
        BaseWalkVisitor<DummyOutsideInquiry>::visit_ArrayRank(x);
    }

    void visit_TypeInquiry(const ASR::TypeInquiry_t &x) {
        if (x.m_arg) allow(x.m_arg);
        BaseWalkVisitor<DummyOutsideInquiry>::visit_TypeInquiry(x);
    }

    // A type parameter inquiry `x%n` (9.4.5) is a specification inquiry.
    void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
        ASR::symbol_t *m = ASRUtils::symbol_get_past_external(x.m_m);
        if (ASR::is_a<ASR::Variable_t>(*m)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(m);
            ASR::asr_t *owner = v->m_parent_symtab->asr_owner;
            if (owner && ASR::is_a<ASR::symbol_t>(*owner)
                    && ASR::is_a<ASR::Struct_t>(*ASR::down_cast<ASR::symbol_t>(owner))) {
                ASR::Struct_t *s = ASR::down_cast<ASR::Struct_t>(
                    ASR::down_cast<ASR::symbol_t>(owner));
                if (v->m_storage == ASR::storage_typeType::Parameter
                        || ASRUtils::is_len_type_param(s, v->m_name)) {
                    allow(x.m_v);
                }
            }
        }
        BaseWalkVisitor<DummyOutsideInquiry>::visit_StructInstanceMember(x);
    }

private:
    // The Var at the bottom of a designator such as x%a(i)(j:k), or nullptr.
    static const ASR::Var_t *base_var(const ASR::expr_t *e) {
        while (true) {
            switch (e->type) {
                case ASR::exprType::Var:
                    return ASR::down_cast<ASR::Var_t>(e);
                case ASR::exprType::StructInstanceMember:
                    e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
                    break;
                case ASR::exprType::ArrayItem:
                    e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
                    break;
                case ASR::exprType::ArraySection:
                    e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
                    break;
                case ASR::exprType::StringItem:
                    e = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
                    break;
                case ASR::exprType::StringSection:
                    e = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
                    break;
                default:
                    return nullptr;
            }
        }
    }
};

} // namespace

bool ElementalChecks::result_type_params(const ASR::Function_t &f,
        const ASR::Variable_t &r, const std::string &proc_name,
        diag::Diagnostics &diag) {
    ASR::ttype_t *type = ASRUtils::extract_type(r.m_type);
    if (!ASR::is_a<ASR::String_t>(*type)) return true;
    ASR::expr_t *len = ASR::down_cast<ASR::String_t>(type)->m_len;
    if (len == nullptr) return true;
    DummyOutsideInquiry v(f);
    v.visit_expr(*len);
    if (v.found == nullptr) return true;
    std::string dummy = ASRUtils::symbol_name(v.found->m_v);
    diag.add(diag::Diagnostic(
        "result length of elemental function '" + proc_name +
        "' can use dummy argument '" + dummy +
        "' only as the argument of an inquiry function such as len",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.found->base.base.loc})}));
    return false;
}

bool ElementalChecks::result_derived_type_params(const ASR::Function_t &f,
        const ASR::Variable_t &r, const std::string &proc_name,
        diag::Diagnostics &diag) {
    ASR::ttype_t *type = ASRUtils::extract_type(r.m_type);
    if (!ASR::is_a<ASR::StructType_t>(*type)) return true;
    ASR::StructType_t *st = ASR::down_cast<ASR::StructType_t>(type);
    bool ok = true;
    for (size_t i = 0; i < st->n_len_values; i++) {
        ASR::expr_t *value = st->m_len_values[i].m_value;
        if (value == nullptr) continue;
        DummyOutsideInquiry v(f);
        v.visit_expr(*value);
        if (v.found == nullptr) continue;
        std::string dummy = ASRUtils::symbol_name(v.found->m_v);
        diag.add(diag::Diagnostic(
            "a length type parameter of the result of elemental function '"
            + proc_name + "' can use dummy argument '" + dummy +
            "' only as the argument of an inquiry function such as size",
            diag::Level::Error, diag::Stage::Semantic, {
                diag::Label("", {v.found->base.base.loc})}));
        ok = false;
    }
    return ok;
}

bool ElementalChecks::is_nonintrinsic_elemental(ASR::symbol_t *sym) {
    if (sym == nullptr) return false;
    sym = ASRUtils::symbol_get_past_external(sym);
    return ASR::is_a<ASR::Function_t>(*sym)
        && !ASRUtils::is_intrinsic_symbol(sym)
        && ASRUtils::get_FunctionType(
            ASR::down_cast<ASR::Function_t>(sym))->m_elemental;
}

bool ElementalChecks::not_pointer_target(ASR::expr_t *value,
        diag::Diagnostics &diag) {
    if (value == nullptr || !ASR::is_a<ASR::Var_t>(*value)) return true;
    ASR::symbol_t *target = ASR::down_cast<ASR::Var_t>(value)->m_v;
    if (!is_nonintrinsic_elemental(target)) return true;
    diag.add(diag::Diagnostic(
        "nonintrinsic elemental procedure '"
        + std::string(ASRUtils::symbol_name(target))
        + "' cannot be a procedure pointer target",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("a procedure pointer target shall not be a "
                "nonintrinsic elemental procedure", {value->base.loc})}));
    return false;
}

bool ElementalChecks::not_actual_argument(ASR::expr_t *actual,
        diag::Diagnostics &diag) {
    if (actual == nullptr || !ASR::is_a<ASR::Var_t>(*actual)) return true;
    ASR::symbol_t *proc = ASR::down_cast<ASR::Var_t>(actual)->m_v;
    if (!is_nonintrinsic_elemental(proc)) return true;
    diag.add(diag::Diagnostic(
        "nonintrinsic elemental procedure '"
        + std::string(ASRUtils::symbol_name(proc))
        + "' cannot be an actual argument",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("a nonintrinsic elemental procedure shall not be "
                "used as an actual argument", {actual->base.loc})}));
    return false;
}

bool ElementalChecks::explicit_interface(const ASR::symbol_t &proc,
        const SymbolTable &scope, const Location &loc, diag::Diagnostics &diag) {
    if (!ASR::is_a<ASR::Function_t>(proc)) return true;
    const ASR::Function_t &f = *ASR::down_cast<ASR::Function_t>(&proc);
    if (!ASRUtils::get_FunctionType(f)->m_elemental) return true;
    // Only a call through an implicit interface names an external procedure.
    if (!ASRUtils::is_tu_scope(f.m_symtab->parent)) return true;
    for (const SymbolTable *s = &scope; s != nullptr; s = s->parent) {
        if (s == f.m_symtab) return true;
    }
    diag.add(diag::Diagnostic(
        "elemental procedure '" + std::string(f.m_name)
        + "' needs an explicit interface",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("put '" + std::string(f.m_name) + "' in a module or "
                "declare it in an interface block", {loc})}));
    return false;
}

bool ElementalChecks::output_no_repeated_vector_subscript(
        ASR::expr_t *actual, const ASR::Variable_t &dummy,
        diag::Diagnostics &diag) {
    ASR::array_index_t *indices = nullptr;
    size_t n_indices = 0;
    if (ASR::is_a<ASR::ArrayItem_t>(*actual)) {
        ASR::ArrayItem_t *item = ASR::down_cast<ASR::ArrayItem_t>(actual);
        indices = item->m_args;
        n_indices = item->n_args;
    } else if (ASR::is_a<ASR::ArraySection_t>(*actual)) {
        ASR::ArraySection_t *section = ASR::down_cast<ASR::ArraySection_t>(actual);
        indices = section->m_args;
        n_indices = section->n_args;
    }
    for (size_t i = 0; i < n_indices; i++) {
        ASR::expr_t *subscript = indices[i].m_right;
        if (indices[i].m_left != nullptr || indices[i].m_step != nullptr
                || subscript == nullptr
                || !ASRUtils::is_array(ASRUtils::expr_type(subscript))) {
            continue;
        }
        ASR::expr_t *value = ASRUtils::expr_value(subscript);
        if (value == nullptr || !ASR::is_a<ASR::ArrayConstant_t>(*value)) {
            continue;
        }
        ASR::ArrayConstant_t *values = ASR::down_cast<ASR::ArrayConstant_t>(value);
        std::set<std::string> seen;
        int64_t n = ASRUtils::get_fixed_size_of_array(values->m_type);
        for (int64_t k = 0; k < n; k++) {
            if (seen.insert(ASRUtils::fetch_ArrayConstant_value(values, k)).second) {
                continue;
            }
            diag.add(diag::Diagnostic(
                "array section with a repeated vector subscript value cannot "
                "be associated with intent(" + std::string(
                    dummy.m_intent == ASR::intentType::Out ? "out" : "inout")
                + ") dummy argument '" + std::string(dummy.m_name)
                + "' of an elemental subroutine",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("a vector subscript with repeated values "
                        "makes the section not definable", {subscript->base.loc})}));
            return false;
        }
    }
    return true;
}

bool ElementalChecks::not_dummy_interface(const std::string &name,
        ASR::ttype_t *type, bool is_pointer, const Location &loc,
        diag::Diagnostics &diag) {
    ASR::ttype_t *proc_type = ASRUtils::type_get_past_pointer(type);
    if (!ASR::is_a<ASR::FunctionType_t>(*proc_type)) return true;
    if (!ASR::down_cast<ASR::FunctionType_t>(proc_type)->m_elemental) {
        return true;
    }
    diag.add(diag::Diagnostic(
        std::string(is_pointer ? "procedure pointer '" : "dummy procedure '")
        + name + "' cannot have an elemental interface",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {loc})}));
    return false;
}

} // namespace LCompilers::LFortran
