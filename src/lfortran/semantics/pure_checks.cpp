#include <lfortran/semantics/pure_checks.h>
#include <lfortran/semantics/semantic_exception.h>
#include <libasr/asr_side_effect.h>
#include <libasr/asr_utils.h>
#include <libasr/utils.h>

namespace LCompilers::LFortran {

void PureChecks::check_declaration(const ASR::Function_t &f,
        const std::string &proc_name, diag::Diagnostics &diag,
        const CompilerOptions &compiler_options) {
    if (!ASRUtils::get_FunctionType(f)->m_pure) return;
    bool is_function = f.m_return_var != nullptr;
    bool ok = true;
    for (size_t i = 0; i < f.n_args; i++) {
        if (!ASR::is_a<ASR::Var_t>(*f.m_args[i])) continue;
        ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(f.m_args[i])->m_v;
        if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
        const ASR::Variable_t &v = *ASR::down_cast<ASR::Variable_t>(sym);
        ok = intent_out_not_polymorphic(v, proc_name, diag) && ok;
        if (is_function) {
            ok = function_dummy_intent_in(f, v, diag) && ok;
        } else {
            ok = subroutine_dummy_intent_given(f, v, diag) && ok;
        }
    }
    if (is_function) {
        ok = result_not_polymorphic_allocatable(f, proc_name, diag) && ok;
    }
    if (!ok && !compiler_options.continue_compilation) {
        throw SemanticAbort();
    }
}

void PureChecks::check_definition(const ASR::Function_t &f,
        diag::Diagnostics &diag, const CompilerOptions &compiler_options,
        const std::map<const ASR::symbol_t*, ASR::symbol_t*>
            &implicit_interface_procedures) {
    if (!ASRUtils::get_FunctionType(f)->m_pure) return;
    bool ok = body_has_no_side_effects(f, diag, implicit_interface_procedures);
    ok = locals_not_saved(f, *f.m_symtab, diag) && ok;
    if (!ok && !compiler_options.continue_compilation) {
        throw SemanticAbort();
    }
}

bool PureChecks::body_has_no_side_effects(const ASR::Function_t &f,
        diag::Diagnostics &diag,
        const std::map<const ASR::symbol_t*, ASR::symbol_t*>
            &implicit_interface_procedures) {
    ASR::SideEffectFinder finder;
    finder.implicit_interface_procedures = &implicit_interface_procedures;
    for (size_t i = 0; i < f.n_body && !finder.found; i++) {
        finder.visit_stmt(*f.m_body[i]);
    }
    if (!finder.found) return true;
    diag.add(diag::Diagnostic(
        finder.description + " is not allowed inside a PURE procedure",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {finder.loc})}));
    return false;
}

bool PureChecks::function_dummy_intent_in(const ASR::Function_t &f,
        const ASR::Variable_t &v, diag::Diagnostics &diag) {
    // C1583 is about nonpointer dummy data objects only.
    if (ASRUtils::is_pointer(v.m_type) || ASR::is_a<ASR::FunctionType_t>(
            *ASRUtils::type_get_past_pointer(v.m_type))) {
        return true;
    }
    if (v.m_intent == ASR::intentType::In || v.m_value_attr) return true;
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(v.m_name) + "' of pure function '" +
        ASRUtils::strip_genericprocedure_suffix(f.m_name) +
        "' must be intent(in) or have the value attribute",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool PureChecks::subroutine_dummy_intent_given(const ASR::Function_t &f,
        const ASR::Variable_t &v, diag::Diagnostics &diag) {
    // C1585 is about nonpointer dummy data objects only.
    if (ASRUtils::is_pointer(v.m_type) || ASR::is_a<ASR::FunctionType_t>(
            *ASRUtils::type_get_past_pointer(v.m_type))) {
        return true;
    }
    if (v.m_intent != ASR::intentType::Unspecified || v.m_value_attr) return true;
    diag.add(diag::Diagnostic(
        "dummy argument '" + std::string(v.m_name) + "' of pure subroutine '" +
        ASRUtils::strip_genericprocedure_suffix(f.m_name) +
        "' must have an explicit intent or the value attribute",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool PureChecks::locals_not_saved(const ASR::Function_t &f,
        const SymbolTable &scope, diag::Diagnostics &diag) {
    bool ok = true;
    // An associate name takes the storage of its selector, it is not saved.
    bool associate_names = scope.asr_owner != nullptr
        && ASR::is_a<ASR::symbol_t>(*scope.asr_owner)
        && ASR::is_a<ASR::AssociateBlock_t>(*ASR::down_cast<ASR::symbol_t>(scope.asr_owner));
    for (auto &item : scope.get_scope()) {
        if (ASR::is_a<ASR::Block_t>(*item.second)) {
            ok = locals_not_saved(f, *ASR::down_cast<ASR::Block_t>(
                item.second)->m_symtab, diag) && ok;
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
            ok = locals_not_saved(f, *ASR::down_cast<ASR::AssociateBlock_t>(
                item.second)->m_symtab, diag) && ok;
        } else if (!associate_names && ASR::is_a<ASR::Variable_t>(*item.second)) {
            // The dummies are checked by check_declaration.
            if (ASRUtils::is_dummy_argument(f, item.second)) continue;
            ok = local_not_saved(f, *ASR::down_cast<ASR::Variable_t>(
                item.second), diag) && ok;
        }
    }
    return ok;
}

bool PureChecks::local_not_saved(const ASR::Function_t &f,
        const ASR::Variable_t &v, diag::Diagnostics &diag) {
    if (v.m_intent != ASR::intentType::Local
            || (v.m_storage != ASR::storage_typeType::Save
                && v.m_storage != ASR::storage_typeType::Threadprivate)
            || v.m_common_block != nullptr) {
        return true;
    }
    std::string msg = "local variable '" + std::string(v.m_name) +
        "' of pure procedure '" +
        ASRUtils::strip_genericprocedure_suffix(f.m_name) + "' cannot ";
    msg += v.m_symbolic_value
        ? "have an initial value, because it implies the save attribute"
        : "have the save attribute";
    diag.add(diag::Diagnostic(msg,
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

SymbolTable *PureChecks::pure_procedure_scope(SymbolTable *scope) {
    for (; scope; scope = scope->parent) {
        ASR::asr_t *owner = scope->asr_owner;
        if (owner && ASR::is_a<ASR::symbol_t>(*owner) &&
                ASR::is_a<ASR::Function_t>(*ASR::down_cast<ASR::symbol_t>(owner))) {
            ASR::Function_t *procedure = ASR::down_cast<ASR::Function_t>(
                ASR::down_cast<ASR::symbol_t>(owner));
            return ASRUtils::get_FunctionType(procedure)->m_pure ? scope : nullptr;
        }
    }
    return nullptr;
}

void PureChecks::check_wait_statement(SymbolTable *scope, const Location &loc,
        diag::Diagnostics &diag) {
    if (!pure_procedure_scope(scope)) return;
    diag.add(diag::Diagnostic(
        "WAIT statement is not allowed inside a PURE procedure",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {loc})}));
    throw SemanticAbort();
}

void PureChecks::check_assignment_target(ASR::symbol_t *base,
        SymbolTable *scope, const Location &loc, diag::Diagnostics &diag,
        const CompilerOptions &compiler_options) {
    SymbolTable *procedure_scope = pure_procedure_scope(scope);
    if (!procedure_scope || !base) return;
    if (!assignment_target_is_local(*base, procedure_scope, scope, loc, diag)
            && !compiler_options.continue_compilation) {
        throw SemanticAbort();
    }
}

bool PureChecks::assignment_target_is_local(ASR::symbol_t &base,
        SymbolTable *procedure_scope, SymbolTable *scope, const Location &loc,
        diag::Diagnostics &diag) {
    ASR::symbol_t *resolved = ASRUtils::symbol_get_past_external(&base);
    if (!ASR::is_a<ASR::Variable_t>(*resolved)) return true;
    ASR::Variable_t *variable = ASR::down_cast<ASR::Variable_t>(resolved);
    // BLOCK locals and the procedure's own result are local definitions.
    for (SymbolTable *s = scope; s; s = s->parent) {
        if (s == variable->m_parent_symtab) return true;
        if (s == procedure_scope) break;
    }
    std::string association = ASR::is_a<ASR::ExternalSymbol_t>(base)
        ? "use-associated" : "host-associated";
    diag.add(diag::Diagnostic(
        "cannot assign to " + association + " variable '" +
        std::string(variable->m_name) + "' in a pure procedure",
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {loc})}));
    return false;
}

bool PureChecks::intent_out_not_polymorphic(const ASR::Variable_t &v,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (v.m_intent != ASR::intentType::Out) return true;
    ASR::ttype_t *type = ASRUtils::extract_type(v.m_type);
    if (!ASR::is_a<ASR::StructType_t>(*type)) return true;
    std::string msg = "intent(out) dummy argument '" + std::string(v.m_name) +
        "' of pure procedure '" + proc_name + "' cannot ";
    if (ASRUtils::is_class_type(type)) {
        msg += "be polymorphic";
    } else {
        std::set<ASR::symbol_t*> visited;
        if (!has_polymorphic_allocatable_ultimate_component(
                v.m_type_declaration, visited)) {
            return true;
        }
        msg += "have a polymorphic allocatable ultimate component";
    }
    diag.add(diag::Diagnostic(msg,
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

bool PureChecks::result_not_polymorphic_allocatable(const ASR::Function_t &f,
        const std::string &proc_name, diag::Diagnostics &diag) {
    if (!ASR::is_a<ASR::Var_t>(*f.m_return_var)) return true;
    ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(f.m_return_var)->m_v;
    if (!ASR::is_a<ASR::Variable_t>(*sym)) return true;
    const ASR::Variable_t &v = *ASR::down_cast<ASR::Variable_t>(sym);
    ASR::ttype_t *type = ASRUtils::extract_type(v.m_type);
    if (!ASR::is_a<ASR::StructType_t>(*type)) return true;
    std::string msg = "result '" + std::string(v.m_name) +
        "' of pure function '" + proc_name + "' cannot ";
    if (ASRUtils::is_class_type(type)) {
        if (!ASRUtils::is_allocatable(v.m_type)) return true;
        msg += "be both polymorphic and allocatable";
    } else {
        std::set<ASR::symbol_t*> visited;
        if (!has_polymorphic_allocatable_ultimate_component(
                v.m_type_declaration, visited)) {
            return true;
        }
        msg += "have a polymorphic allocatable ultimate component";
    }
    diag.add(diag::Diagnostic(msg,
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label("", {v.base.base.loc})}));
    return false;
}

// Ultimate components are reached through nonpointer, nonallocatable components and the parent.
bool PureChecks::has_polymorphic_allocatable_ultimate_component(
        ASR::symbol_t *struct_sym, std::set<ASR::symbol_t*> &visited) {
    if (!struct_sym) return false;
    struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
    if (!ASR::is_a<ASR::Struct_t>(*struct_sym) ||
            !visited.insert(struct_sym).second) {
        return false;
    }
    ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(struct_sym);
    if (has_polymorphic_allocatable_ultimate_component(st->m_parent, visited)) {
        return true;
    }
    for (auto &item: st->m_symtab->get_scope()) {
        if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
        ASR::Variable_t *comp = ASR::down_cast<ASR::Variable_t>(item.second);
        if (ASRUtils::is_pointer(comp->m_type)) continue;
        ASR::ttype_t *comp_type = ASRUtils::extract_type(comp->m_type);
        if (!ASR::is_a<ASR::StructType_t>(*comp_type)) continue;
        if (ASRUtils::is_allocatable(comp->m_type)) {
            if (ASRUtils::is_class_type(comp_type)) return true;
        } else if (has_polymorphic_allocatable_ultimate_component(
                comp->m_type_declaration, visited)) {
            return true;
        }
    }
    return false;
}

} // namespace LCompilers::LFortran
