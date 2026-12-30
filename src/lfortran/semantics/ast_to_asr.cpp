#include <fstream>
#include <map>
#include <set>
#include <string>
#include <cmath>
#include <unordered_map>
#include <vector>

#include <lfortran/ast.h>
#include <libasr/asr.h>
#include <libasr/asr_side_effect.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <lfortran/semantics/asr_implicit_cast_rules.h>
#include <lfortran/semantics/ast_common_visitor.h>
#include <lfortran/semantics/ast_to_asr.h>
#include <lfortran/semantics/comptime_eval.h>
#include <lfortran/parser/parser_stype.h>
#include <libasr/string_utils.h>
#include <lfortran/utils.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/codegen/asr_to_fortran.h>
#include <libasr/pickle.h>

namespace LCompilers::LFortran {

Result<ASR::asr_t*> symbol_table_visitor(Allocator &al, AST::TranslationUnit_t &ast,
        diag::Diagnostics &diagnostics,
        SymbolTable *symbol_table,
        CompilerOptions &compiler_options,
        std::map<uint64_t, std::map<std::string, ASR::ttype_t*>>& implicit_mapping,
        std::map<uint64_t, std::vector<std::string>>& external_procedures_mapping,
        std::map<uint32_t, std::set<std::string>> &procedure_references,
        std::map<uint64_t, std::vector<std::string>>& explicit_intrinsic_procedures_mapping,
        std::map<uint32_t, std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>>> &instantiate_types,
        std::map<uint32_t, std::map<std::string, ASR::symbol_t*>> &instantiate_symbols,
        std::map<std::string, std::map<std::string, std::vector<AST::decl_stmt_t*>>> &entry_functions,
        std::map<std::string, std::vector<int>> &entry_function_arguments_mapping,
        std::map<uint32_t, std::vector<ASR::stmt_t*>> &data_structure,
        std::set<ASR::symbol_t*> &getter_functions,
        std::map<ASR::Variable_t*, EquivalenceAlias> &equivalence_aliases,
        LCompilers::LocationManager &lm,
        const std::map<std::string, ASR::ttype_t*> *interactive_implicit_types);

Result<ASR::TranslationUnit_t*> body_visitor(Allocator &al,
        AST::TranslationUnit_t &ast,
        diag::Diagnostics &diagnostics,
        ASR::asr_t *unit,
        CompilerOptions &compiler_options,
        std::map<uint64_t, std::map<std::string, ASR::ttype_t*>>& implicit_mapping,
        std::map<uint64_t, std::vector<std::string>>& external_procedures_mapping,
        std::map<uint32_t, std::set<std::string>> &procedure_references,
        std::map<uint64_t, std::vector<std::string>>& explicit_intrinsic_procedures_mapping,
        std::map<uint32_t, std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>>> &instantiate_types,
        std::map<uint32_t, std::map<std::string, ASR::symbol_t*>> &instantiate_symbols,
        std::map<std::string, std::map<std::string, std::vector<AST::decl_stmt_t*>>> &entry_functions,
        std::map<std::string, std::vector<int>> &entry_function_arguments_mapping,
        std::map<uint32_t, std::vector<ASR::stmt_t*>> &data_structure,
        std::set<ASR::symbol_t*> &getter_functions,
        std::map<ASR::Variable_t*, EquivalenceAlias> &equivalence_aliases,
        LCompilers::LocationManager &lm);

void load_rtlib() {
    const std::string m_builtin = "lfortran_intrinsic_builtin";
    const std::string m_ieee_arithmetic = "lfortran_intrinsic_ieee_arithmetic";
}

namespace {

bool is_inside_symtab(const SymbolTable *st, const SymbolTable *root) {
    while (st != nullptr) {
        if (st == root) return true;
        st = st->parent;
    }
    return false;
}

bool is_mutable_nonlocal_var(const ASR::Variable_t *v,
        const SymbolTable *fn_symtab) {
    if (v->m_storage == ASR::storage_typeType::Parameter) {
        return false;
    }
    return !is_inside_symtab(v->m_parent_symtab, fn_symtab) ||
        v->m_storage == ASR::storage_typeType::Save ||
        v->m_storage == ASR::storage_typeType::Threadprivate ||
        v->m_common_block != nullptr;
}

ASR::Var_t *unwrap_target_var(ASR::expr_t *e) {
    while (e != nullptr) {
        switch (e->type) {
            case ASR::exprType::Var:
                return ASR::down_cast<ASR::Var_t>(e);
            case ASR::exprType::ArrayItem:
                e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
                break;
            case ASR::exprType::ArraySection:
                e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
                break;
            case ASR::exprType::ArrayPhysicalCast:
                e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
                break;
            case ASR::exprType::StructInstanceMember:
                e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
                break;
            case ASR::exprType::UnionInstanceMember:
                e = ASR::down_cast<ASR::UnionInstanceMember_t>(e)->m_v;
                break;
            case ASR::exprType::StringSection:
                e = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
                break;
            case ASR::exprType::StringItem:
                e = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
                break;
            case ASR::exprType::ComplexRe:
                e = ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg;
                break;
            case ASR::exprType::ComplexIm:
                e = ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg;
                break;
            default:
                return nullptr;
        }
    }
    return nullptr;
}

bool has_persistent_local_vars(const SymbolTable *st) {
    if (st == nullptr) return false;
    for (auto &item : st->get_scope()) {
        if (ASR::is_a<ASR::Variable_t>(*item.second)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            if (v->m_storage == ASR::storage_typeType::Save ||
                    v->m_storage == ASR::storage_typeType::Threadprivate ||
                    v->m_common_block != nullptr) {
                return true;
            }
        } else if (ASR::is_a<ASR::Block_t>(*item.second)) {
            if (has_persistent_local_vars(
                    ASR::down_cast<ASR::Block_t>(item.second)->m_symtab)) {
                return true;
            }
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
            if (has_persistent_local_vars(
                    ASR::down_cast<ASR::AssociateBlock_t>(item.second)->m_symtab)) {
                return true;
            }
        }
    }
    return false;
}

// Whether finalizing an object of type `type` (declared by `type_decl`) may
// call a FINAL procedure, directly or through a parent type or a
// non-pointer component. A polymorphic object may have any extension of its
// declared type as dynamic type, so it may always need finalization.
bool may_call_final_procedure(ASR::ttype_t *type, ASR::symbol_t *type_decl,
        std::set<ASR::Struct_t*> &visited) {
    if (ASRUtils::is_class_type(ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(type)))) {
        return true;
    }
    if (!ASR::is_a<ASR::StructType_t>(*ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(type))) ||
            type_decl == nullptr) {
        return false;
    }
    ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(type_decl);
    if (!ASR::is_a<ASR::Struct_t>(*sym)) return false;
    for (ASR::Struct_t *level = ASR::down_cast<ASR::Struct_t>(sym);
            level != nullptr; ) {
        if (!visited.insert(level).second) return false;
        if (level->n_member_functions > 0) return true;
        for (auto &m : level->m_symtab->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*m.second)) continue;
            ASR::Variable_t *member = ASR::down_cast<ASR::Variable_t>(m.second);
            if (!ASRUtils::is_pointer(member->m_type) &&
                    may_call_final_procedure(member->m_type,
                        member->m_type_declaration, visited)) {
                return true;
            }
        }
        if (level->m_parent == nullptr) break;
        ASR::symbol_t *parent = ASRUtils::symbol_get_past_external(
            level->m_parent);
        level = ASR::is_a<ASR::Struct_t>(*parent)
            ? ASR::down_cast<ASR::Struct_t>(parent) : nullptr;
    }
    return false;
}

// Whether calling the procedure finalizes a variable implicitly: a local
// variable at its end, an INTENT(OUT) dummy argument on entry, or the result
// after the statement of the caller that uses it. The backend and later passes
// emit these FINAL procedure calls, so they are not in the body that
// FunctionPurityAnalyzer visits.
bool has_implicitly_finalized_vars(const SymbolTable *st) {
    if (st == nullptr) return false;
    for (auto &item : st->get_scope()) {
        if (ASR::is_a<ASR::Variable_t>(*item.second)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            if ((v->m_intent == ASR::intentType::Local ||
                    v->m_intent == ASR::intentType::ReturnVar ||
                    v->m_intent == ASR::intentType::Out) &&
                    !ASRUtils::is_pointer(v->m_type)) {
                std::set<ASR::Struct_t*> visited;
                if (may_call_final_procedure(v->m_type,
                        v->m_type_declaration, visited)) {
                    return true;
                }
            }
        } else if (ASR::is_a<ASR::Block_t>(*item.second)) {
            if (has_implicitly_finalized_vars(
                    ASR::down_cast<ASR::Block_t>(item.second)->m_symtab)) {
                return true;
            }
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
            if (has_implicitly_finalized_vars(
                    ASR::down_cast<ASR::AssociateBlock_t>(item.second)->m_symtab)) {
                return true;
            }
        }
    }
    return false;
}

class FunctionPurityAnalyzer
    : public ASRUtils::BlockBodyWalkVisitor<FunctionPurityAnalyzer> {
public:
    const SymbolTable *fn_symtab;
    bool det = true;
    bool sef = true;
    std::vector<ASR::Function_t*> callees;

    explicit FunctionPurityAnalyzer(const SymbolTable *st) : fn_symtab(st) {}

    void mark_impure() {
        det = false;
        sef = false;
    }

    void check_write_target(ASR::expr_t *target) {
        if (target == nullptr) return;
        ASR::Var_t *rv = unwrap_target_var(target);
        if (rv == nullptr) {
            mark_impure();
            return;
        }
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(rv->m_v);
        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
            mark_impure();
            return;
        }
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
        if (is_mutable_nonlocal_var(v, fn_symtab)) {
            mark_impure();
        }
    }

    void handle_call(ASR::symbol_t *name, ASR::expr_t *dt,
            ASR::call_arg_t *args, size_t n_args) {
        if (dt != nullptr) {
            mark_impure();
            return;
        }
        ASR::symbol_t *callee_sym = ASRUtils::symbol_get_past_external(name);
        if (callee_sym == nullptr || !ASR::is_a<ASR::Function_t>(*callee_sym)) {
            mark_impure();
            return;
        }
        ASR::Function_t *callee = ASR::down_cast<ASR::Function_t>(callee_sym);
        callees.push_back(callee);
        for (size_t i = 0; i < n_args; i++) {
            ASR::expr_t *actual = args[i].m_value;
            if (actual == nullptr) continue;
            bool dummy_is_intent_in = false;
            if (i < callee->n_args && callee->m_args[i] &&
                    ASR::is_a<ASR::Var_t>(*callee->m_args[i])) {
                ASR::symbol_t *dsym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(callee->m_args[i])->m_v);
                if (dsym && ASR::is_a<ASR::Variable_t>(*dsym)) {
                    ASR::Variable_t *dv = ASR::down_cast<ASR::Variable_t>(dsym);
                    dummy_is_intent_in = dv->m_intent == ASR::intentType::In
                        && !ASRUtils::is_pointer(dv->m_type);
                }
            }
            if (!dummy_is_intent_in) {
                if (ASR::Var_t *rv = unwrap_target_var(actual)) {
                    ASR::symbol_t *sym =
                        ASRUtils::symbol_get_past_external(rv->m_v);
                    if (sym && ASR::is_a<ASR::Variable_t>(*sym) &&
                            is_mutable_nonlocal_var(
                                ASR::down_cast<ASR::Variable_t>(sym),
                                fn_symtab)) {
                        mark_impure();
                    }
                }
            }
        }
    }

    void visit_Print(const ASR::Print_t &) { mark_impure(); }
    void visit_FileOpen(const ASR::FileOpen_t &) { mark_impure(); }
    void visit_FileClose(const ASR::FileClose_t &) { mark_impure(); }
    void visit_FileRead(const ASR::FileRead_t &) { mark_impure(); }
    void visit_FileWrite(const ASR::FileWrite_t &) { mark_impure(); }
    void visit_FileBackspace(const ASR::FileBackspace_t &) { mark_impure(); }
    void visit_FileRewind(const ASR::FileRewind_t &) { mark_impure(); }
    void visit_FileEndfile(const ASR::FileEndfile_t &) { mark_impure(); }
    void visit_FileInquire(const ASR::FileInquire_t &) { mark_impure(); }
    void visit_Flush(const ASR::Flush_t &) { mark_impure(); }
    void visit_Stop(const ASR::Stop_t &) { mark_impure(); }
    void visit_ErrorStop(const ASR::ErrorStop_t &) { mark_impure(); }
    void visit_Allocate(const ASR::Allocate_t &) { mark_impure(); }
    void visit_ExplicitDeallocate(const ASR::ExplicitDeallocate_t &) { mark_impure(); }
    void visit_ImplicitDeallocate(const ASR::ImplicitDeallocate_t &) { mark_impure(); }
    void visit_OMPRegion(const ASR::OMPRegion_t &) { mark_impure(); }
    void visit_GpuKernelLaunch(const ASR::GpuKernelLaunch_t &) { mark_impure(); }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t &x) {
        det = false;
        if (ASRUtils::IntrinsicImpureFunctionRegistry::has_side_effects(
                x.m_impure_intrinsic_id)) {
            sef = false;
        }
        BlockBodyWalkVisitor::visit_IntrinsicImpureFunction(x);
    }

    void visit_IntrinsicImpureSubroutine(const ASR::IntrinsicImpureSubroutine_t &x) {
        if (!ASR::is_side_effect_free_intrinsic_impure_subroutine(
                x.m_sub_intrinsic_id) ||
                x.m_sub_intrinsic_id == static_cast<int64_t>(
                    ASRUtils::IntrinsicImpureSubroutines::MoveAlloc)) {
            mark_impure();
        } else {
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i]) {
                    if (ASR::Var_t *rv = unwrap_target_var(x.m_args[i])) {
                        ASR::symbol_t *s =
                            ASRUtils::symbol_get_past_external(rv->m_v);
                        if (s && ASR::is_a<ASR::Variable_t>(*s) &&
                                is_mutable_nonlocal_var(
                                    ASR::down_cast<ASR::Variable_t>(s),
                                    fn_symtab)) {
                            mark_impure();
                        }
                    }
                }
            }
        }
        BlockBodyWalkVisitor::visit_IntrinsicImpureSubroutine(x);
    }

    void visit_Var(const ASR::Var_t &x) {
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(x.m_v);
        if (sym == nullptr) {
            mark_impure();
            return;
        }
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
            if (is_mutable_nonlocal_var(v, fn_symtab)) {
                det = false;
            }
        }
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        check_write_target(x.m_target);
        BlockBodyWalkVisitor::visit_Assignment(x);
    }

    void visit_Associate(const ASR::Associate_t &x) {
        check_write_target(x.m_target);
        if (x.m_value) {
            if (ASR::Var_t *rv = unwrap_target_var(x.m_value)) {
                ASR::symbol_t *sym =
                    ASRUtils::symbol_get_past_external(rv->m_v);
                if (sym && ASR::is_a<ASR::Variable_t>(*sym) &&
                        is_mutable_nonlocal_var(
                            ASR::down_cast<ASR::Variable_t>(sym),
                            fn_symtab)) {
                    mark_impure();
                }
            }
        }
        BlockBodyWalkVisitor::visit_Associate(x);
    }

    void visit_Nullify(const ASR::Nullify_t &x) {
        for (size_t i = 0; i < x.n_vars; i++) {
            check_write_target(x.m_vars[i]);
        }
        BlockBodyWalkVisitor::visit_Nullify(x);
    }

    void visit_DoLoop(const ASR::DoLoop_t &x) {
        if (x.m_head.m_v) {
            check_write_target(x.m_head.m_v);
        }
        BlockBodyWalkVisitor::visit_DoLoop(x);
    }

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
        if (x.m_var) {
            check_write_target(x.m_var);
        }
        BlockBodyWalkVisitor::visit_ImpliedDoLoop(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        handle_call(x.m_name, x.m_dt, x.m_args, x.n_args);
        BlockBodyWalkVisitor::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        handle_call(x.m_name, x.m_dt, x.m_args, x.n_args);
        BlockBodyWalkVisitor::visit_SubroutineCall(x);
    }
};

void collect_tu_functions(SymbolTable *st,
        std::vector<ASR::Function_t*> &functions) {
    if (st == nullptr) return;
    for (auto &item : st->get_scope()) {
        ASR::symbol_t *sym = item.second;
        if (ASR::is_a<ASR::Module_t>(*sym)) {
            ASR::Module_t *mod = ASR::down_cast<ASR::Module_t>(sym);
            if (!mod->m_loaded_from_mod) {
                collect_tu_functions(mod->m_symtab, functions);
            }
        } else if (ASR::is_a<ASR::Program_t>(*sym)) {
            collect_tu_functions(
                ASR::down_cast<ASR::Program_t>(sym)->m_symtab, functions);
        } else if (ASR::is_a<ASR::Function_t>(*sym)) {
            ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(sym);
            functions.push_back(fn);
            collect_tu_functions(fn->m_symtab, functions);
        } else if (ASR::is_a<ASR::Block_t>(*sym)) {
            collect_tu_functions(
                ASR::down_cast<ASR::Block_t>(sym)->m_symtab, functions);
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
            collect_tu_functions(
                ASR::down_cast<ASR::AssociateBlock_t>(sym)->m_symtab, functions);
        } else if (ASR::is_a<ASR::Template_t>(*sym)) {
            collect_tu_functions(
                ASR::down_cast<ASR::Template_t>(sym)->m_symtab, functions);
        } else if (ASR::is_a<ASR::Requirement_t>(*sym)) {
            collect_tu_functions(
                ASR::down_cast<ASR::Requirement_t>(sym)->m_symtab, functions);
        }
    }
}

void compute_function_purity_flags(ASR::TranslationUnit_t &tu) {
    std::vector<ASR::Function_t*> all_functions;
    collect_tu_functions(tu.m_symtab, all_functions);

    std::vector<ASR::Function_t*> analyzed_functions;
    std::unordered_map<ASR::Function_t*, std::vector<ASR::Function_t*>> direct_callees;

    for (ASR::Function_t *fn : all_functions) {
        ASR::FunctionType_t *ftype = ASRUtils::get_FunctionType(*fn);
        if (ftype->m_deftype != ASR::deftypeType::Implementation ||
                ftype->m_abi != ASR::abiType::Source ||
                fn->n_body == 0) {
            if (ftype->m_is_restriction) {
                continue;
            }
            fn->m_deterministic = false;
            fn->m_side_effect_free = (ftype->m_pure || ftype->m_elemental);
            continue;
        }

        FunctionPurityAnalyzer analyzer(fn->m_symtab);
        if (has_persistent_local_vars(fn->m_symtab) ||
                has_implicitly_finalized_vars(fn->m_symtab)) {
            analyzer.mark_impure();
        }
        for (size_t i = 0; i < fn->n_body; i++) {
            analyzer.visit_stmt(*fn->m_body[i]);
        }
        fn->m_deterministic = analyzer.det;
        fn->m_side_effect_free = analyzer.sef;
        analyzed_functions.push_back(fn);
        if (!analyzer.callees.empty()) {
            direct_callees[fn] = std::move(analyzer.callees);
        }
    }

    bool changed = true;
    while (changed) {
        changed = false;
        for (ASR::Function_t *fn : analyzed_functions) {
            auto it = direct_callees.find(fn);
            if (it == direct_callees.end()) continue;
            for (ASR::Function_t *callee : it->second) {
                if (fn->m_deterministic && !callee->m_deterministic) {
                    fn->m_deterministic = false;
                    changed = true;
                }
                if (fn->m_side_effect_free && !callee->m_side_effect_free) {
                    fn->m_side_effect_free = false;
                    changed = true;
                }
            }
        }
    }
}

} // namespace

void analyze_function_purity_local(ASR::Function_t &fn) {
    ASR::FunctionType_t *ftype = ASRUtils::get_FunctionType(fn);
    if (ftype->m_deftype != ASR::deftypeType::Implementation ||
            ftype->m_abi != ASR::abiType::Source ||
            fn.n_body == 0) {
        if (ftype->m_is_restriction) {
            return;
        }
        fn.m_deterministic = false;
        fn.m_side_effect_free = (ftype->m_pure || ftype->m_elemental);
        return;
    }
    FunctionPurityAnalyzer analyzer(fn.m_symtab);
    if (has_persistent_local_vars(fn.m_symtab) ||
            has_implicitly_finalized_vars(fn.m_symtab)) {
        analyzer.mark_impure();
    }
    for (size_t i = 0; i < fn.n_body; i++) {
        analyzer.visit_stmt(*fn.m_body[i]);
    }
    fn.m_deterministic = analyzer.det;
    fn.m_side_effect_free = analyzer.sef;
}

Result<ASR::TranslationUnit_t*> ast_to_asr(Allocator &al,
    AST::TranslationUnit_t &ast, diag::Diagnostics &diagnostics,
    SymbolTable *symbol_table, bool symtab_only,
    CompilerOptions &compiler_options, LCompilers::LocationManager &lm,
    std::map<std::string, ASR::ttype_t*> *interactive_implicit_types)
{
    std::map<uint64_t, std::map<std::string, ASR::ttype_t*>> implicit_mapping;
    std::map<uint64_t, std::vector<std::string>> external_procedures_mapping;
    std::map<uint32_t, std::set<std::string>> procedure_references;
    std::map<uint64_t, std::vector<std::string>> explicit_intrinsic_procedures_mapping;
    std::map<uint32_t, std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>>> instantiate_types;
    std::map<uint32_t, std::map<std::string, ASR::symbol_t*>> instantiate_symbols;
    std::map<std::string, std::map<std::string, std::vector<AST::decl_stmt_t*>>> entry_functions;
    std::map<std::string, std::vector<int>> entry_function_arguments_mapping;
    std::map<uint32_t, std::vector<ASR::stmt_t*>> data_structure;
    std::set<ASR::symbol_t*> getter_functions;
    std::map<ASR::Variable_t*, EquivalenceAlias> equivalence_aliases;
    ASR::asr_t *unit;
    // selected_real_kind folds constants here and instantiates the runtime
    // call later; both must see this compilation's long double kind.
    set_active_c_long_double_kind(compiler_options.po.c_long_double_kind);
    auto res = symbol_table_visitor(al, ast, diagnostics, symbol_table,
        compiler_options, implicit_mapping,
        external_procedures_mapping, procedure_references, explicit_intrinsic_procedures_mapping, instantiate_types,
        instantiate_symbols, entry_functions, entry_function_arguments_mapping, data_structure,
        getter_functions, equivalence_aliases, lm,
        interactive_implicit_types);
    // `--warnings-as-errors` can turn the warnings into errors
    diagnostics.apply_warning_controls(compiler_options.warning_controls);
    if (res.ok) {
        unit = res.result;
    } else {
        return res.error;
    }
    // Some errors are reported without aborting, so that the rest of the
    // code is still checked. Without --continue-compilation, any reported
    // error must still fail the compilation.
    if (!compiler_options.continue_compilation && diagnostics.has_error()) {
        return Error();
    }
    ASR::TranslationUnit_t *tu = ASR::down_cast2<ASR::TranslationUnit_t>(unit);
    if (compiler_options.po.dump_all_passes) {
        std::ofstream outfile ("pass_00_initial_asr_01.clj");
        outfile << ";; ASR after SymbolTable Visitor\n" << LCompilers::pickle(*tu, false, true, compiler_options.po.with_intrinsic_mods) << "\n";
        outfile.close();
    }
    if (compiler_options.po.dump_fortran) {
        LCompilers::Result<std::string> fortran_code = LCompilers::asr_to_fortran(*tu, diagnostics, false, 4);
        if (!fortran_code.ok) {
            LCOMPILERS_ASSERT(diagnostics.has_error());
            throw LCompilersException("Fortran code could not be generated after symbol_table_visitor");
        }
        std::ofstream outfile ("pass_fortran_00_initial_code_01.f90");
        outfile << "! Fortran code after SymbolTable Visitor\n" << fortran_code.result << "\n";
        outfile.close();
    }
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(*tu);
#if defined(WITH_LFORTRAN_ASSERT)
    // After a reported error the ASR can hold the bad code, so skip verify.
    if (!diagnostics.has_error() && !asr_verify(*tu, true, diagnostics)) {
        return Error();
    };
#endif
    if (!symtab_only) {
        auto res = body_visitor(
            al, ast, diagnostics, unit, compiler_options,
            implicit_mapping,
            external_procedures_mapping, procedure_references, explicit_intrinsic_procedures_mapping, instantiate_types,
            instantiate_symbols, entry_functions, entry_function_arguments_mapping,
            data_structure, getter_functions, equivalence_aliases, lm
        );
        diagnostics.apply_warning_controls(compiler_options.warning_controls);
        if (res.ok) {
            tu = res.result;
        } else {
            return res.error;
        }
        if (!compiler_options.continue_compilation && diagnostics.has_error()) {
            return Error();
        }
        compute_function_purity_flags(*tu);
        if (compiler_options.rtlib) load_rtlib();
        if (compiler_options.continue_compilation && diagnostics.has_error()) {
            // Recovery can discard a call after recording its dependencies.
            // Retain only dependencies of the surviving declarations and body.
            u.visit_TranslationUnit(*tu);
        }
        if (compiler_options.po.dump_all_passes) {
            std::ofstream outfile ("pass_00_initial_asr_02.clj");
            outfile << ";; Initial ASR after Body Visitor\n" << LCompilers::pickle(*tu, false, true, compiler_options.po.with_intrinsic_mods) << "\n";
            outfile.close();
        }
        if (compiler_options.po.dump_fortran) {
            LCompilers::Result<std::string> fortran_code = LCompilers::asr_to_fortran(*tu, diagnostics, false, 4);
            if (!fortran_code.ok) {
                LCOMPILERS_ASSERT(diagnostics.has_error());
                throw LCompilersException("Fortran code could not be generated after body_visitor");
            }
            std::ofstream outfile ("pass_fortran_00_initial_code_02.f90");
            outfile << "! Fortran code after Body Visitor\n" << fortran_code.result << "\n";
            outfile.close();
        }
#if defined(WITH_LFORTRAN_ASSERT)
        if (!diagnostics.has_error() && !asr_verify(*tu, true, diagnostics)) {
            return Error();
        };
#endif
    }
    if (interactive_implicit_types) {
        *interactive_implicit_types = implicit_mapping[get_hash(&tu->base.base)];
    }
    return tu;
}

} // namespace LCompilers::LFortran
